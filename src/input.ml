(* Turns the UTF-8 input into a string with one byte per code point, so the parsing rules
   can be written over ASCII:
   - decimal digits of other scripts become bytes 0x80 + digit: they count as digits
     everywhere (libphonenumber reads any \p{Nd}), but, as in libphonenumber, a number read
     from a phone keypad (three letters or more) keeps only its ASCII digits;
   - every non-ASCII character that libphonenumber's rules name (full-width plus, dashes,
     spaces, extension labels...) becomes its own control byte, listed below;
   - other non-ASCII characters become [other_word] (letters, numbers) or [other_symbol];
   - ASCII control characters, which never take part in a number, become [other_symbol]. *)

let dash = '\x01' (* U+2010-2015, U+2212, U+30FC, U+FF0D *)
let fw_full_stop = '\x02' (* U+FF0E *)
let fw_slash = '\x03' (* U+FF0F *)
let nbsp = '\x04' (* U+00A0 *)
let other_punct = '\x05' (* U+00AD, U+200B, U+2060, U+3000, U+FF08, U+FF09, U+FF3B, U+FF3D *)
let tilde_like = '\x06' (* U+2053, U+223C *)
let fw_tilde = '\x0e' (* U+FF5E *)
let fw_plus = '\x0f' (* U+FF0B *)
let fw_x = '\x10' (* U+FF58, U+FF38 *)
let fw_e = '\x11' (* U+FF45, U+FF25 *)
let fw_t = '\x12' (* U+FF54, U+FF34 *)
let fw_n = '\x13' (* U+FF4E, U+FF2E *)
let fw_i = '\x14' (* U+FF49, U+FF29 *)
let fw_hash = '\x15' (* U+FF03 *)
let combining_acute = '\x16' (* U+0301 *)
let o_acute = '\x17' (* U+00F3, U+00D3 *)
let cyr_de = '\x18' (* U+0434, U+0414 *)
let cyr_o = '\x19' (* U+043E, U+041E *)
let cyr_be = '\x1a' (* U+0431, U+0411 *)
let other_word = '\x1b'
let other_symbol = '\x1c'

let digit_zeros =
  [ 0x0660; 0x06F0; 0x07C0; 0x0966; 0x09E6; 0x0A66; 0x0AE6; 0x0B66; 0x0BE6; 0x0C66; 0x0CE6; 0x0D66;
    0x0DE6; 0x0E50; 0x0ED0; 0x0F20; 0x1040; 0x1090; 0x17E0; 0x1810; 0x1946; 0x19D0; 0x1A80; 0x1A90;
    0x1B50; 0x1BB0; 0x1C40; 0x1C50; 0xA620; 0xA8D0; 0xA900; 0xA9D0; 0xA9F0; 0xAA50; 0xABF0; 0xFF10 ]

let digit_of u = List.find_map (fun z -> if u >= z && u <= z + 9 then Some (u - z) else None) digit_zeros

let in_ranges u ranges = List.exists (fun (lo, hi) -> u >= lo && u <= hi) ranges

(* Non-ASCII characters that are neither letters nor numbers: libphonenumber strips them from
   the end of the input. Approximated by blocks of punctuation and symbols. *)
let symbol_ranges =
  [ (0x0080, 0x00A9); (0x00AB, 0x00B1); (0x00B4, 0x00B4); (0x00B6, 0x00B8); (0x00BB, 0x00BB);
    (0x00BF, 0x00BF); (0x00D7, 0x00D7); (0x00F7, 0x00F7); (0x0300, 0x036F); (0x2000, 0x206F);
    (0x20A0, 0x20FF); (0x2190, 0x245F); (0x2500, 0x2BFF); (0x2E00, 0x2E7F); (0x3000, 0x3004);
    (0x3008, 0x3020); (0x3030, 0x3030); (0xE000, 0xF8FF); (0xFE30, 0xFE4F); (0xFF01, 0xFF0F);
    (0xFF1A, 0xFF20); (0xFF3B, 0xFF40); (0xFF5B, 0xFF65); (0x1F000, 0x1FAFF) ]

let map_code_point u =
  if u < 0x80 then
    if u = 0x09 || u >= 0x20 && u < 0x7F then Char.chr u else other_symbol
  else
    match digit_of u with
    | Some d -> Char.chr (0x80 + d)
    | None -> (
        match u with
        | 0x2010 | 0x2011 | 0x2012 | 0x2013 | 0x2014 | 0x2015 | 0x2212 | 0x30FC | 0xFF0D -> dash
        | 0xFF0E -> fw_full_stop
        | 0xFF0F -> fw_slash
        | 0x00A0 -> nbsp
        | 0x00AD | 0x200B | 0x2060 | 0x3000 | 0xFF08 | 0xFF09 | 0xFF3B | 0xFF3D -> other_punct
        | 0x2053 | 0x223C -> tilde_like
        | 0xFF5E -> fw_tilde
        | 0xFF0B -> fw_plus
        | 0xFF58 | 0xFF38 -> fw_x
        | 0xFF45 | 0xFF25 -> fw_e
        | 0xFF54 | 0xFF34 -> fw_t
        | 0xFF4E | 0xFF2E -> fw_n
        | 0xFF49 | 0xFF29 -> fw_i
        | 0xFF03 -> fw_hash
        | 0x0301 -> combining_acute
        | 0x00F3 | 0x00D3 -> o_acute
        | 0x0434 | 0x0414 -> cyr_de
        | 0x043E | 0x041E -> cyr_o
        | 0x0431 | 0x0411 -> cyr_be
        | _ -> if in_ranges u symbol_ranges then other_symbol else other_word)

(** The input with one byte per code point; invalid UTF-8 counts as symbols. *)
let canonical s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i < n then begin
      let d = String.get_utf_8_uchar s i in
      let u = if Uchar.utf_decode_is_valid d then Uchar.to_int (Uchar.utf_decode_uchar d) else 0xFFFD in
      Buffer.add_char b (if Uchar.utf_decode_is_valid d then map_code_point u else other_symbol);
      go (i + Uchar.utf_decode_length d)
    end
  in
  go 0;
  Buffer.contents b

let is_ascii_digit c = c >= '0' && c <= '9'
let is_other_digit c = c >= '\x80' && c <= '\x89'
let is_digit c = is_ascii_digit c || is_other_digit c

(** The ASCII digit of any digit byte. *)
let ascii_digit c = if is_other_digit c then Char.chr (Char.code c - 0x80 + Char.code '0') else c

let ascii_digits s = String.map ascii_digit s
let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let is_plus c = c = '+' || c = fw_plus

(* Characters Python's \w (with #) keeps at the end of the input. *)
let is_kept_at_end c =
  is_digit c || is_alpha c || c = '#'
  || (c >= fw_x && c <= fw_i)
  || (c >= o_acute && c <= other_word)
