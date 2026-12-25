module T = Metadata_types

type t = { country_code : int; national_number : string; extension : string option }

type error = Invalid_country_code | Not_a_number | Too_short_after_idd | Too_short_nsn | Too_long

type number_type =
  | Fixed_line
  | Mobile
  | Fixed_line_or_mobile
  | Toll_free
  | Premium_rate
  | Shared_cost
  | Voip
  | Personal_number
  | Pager
  | Uan
  | Voicemail
  | Unknown

type format = E164 | International | National | Rfc3966

let metadata_version = Metadata_data.version

(* ---------- Metadata lookups ---------- *)

let non_geo_region = "001"

let by_region : (string, T.territory) Hashtbl.t = Hashtbl.create 256
let non_geo : (int, T.territory) Hashtbl.t = Hashtbl.create 16
let regions_by_code : (int, string list) Hashtbl.t = Hashtbl.create 256

let () =
  Array.iter
    (fun (t : T.territory) ->
      if t.id = non_geo_region then Hashtbl.replace non_geo t.country_code t
      else Hashtbl.replace by_region t.id t;
      let current = Option.value ~default:[] (Hashtbl.find_opt regions_by_code t.country_code) in
      (* The main country comes first, then the others in the metadata's (alphabetical) order. *)
      let updated = if t.main_country then t.id :: current else current @ [ t.id ] in
      Hashtbl.replace regions_by_code t.country_code updated)
    Metadata_data.territories

let supported_regions () =
  Hashtbl.fold (fun id _ acc -> id :: acc) by_region [] |> List.sort compare

let supported_country_codes () =
  Hashtbl.fold (fun cc _ acc -> cc :: acc) regions_by_code [] |> List.sort compare

let is_valid_region region = Hashtbl.mem by_region region
let regions_for_country_code cc = Option.value ~default:[] (Hashtbl.find_opt regions_by_code cc)

let main_region_for_country_code cc =
  match Hashtbl.find_opt regions_by_code cc with Some (r :: _) -> Some r | _ -> None

let country_code_for_region region =
  Option.map (fun (t : T.territory) -> t.country_code) (Hashtbl.find_opt by_region region)

let metadata_for cc region =
  if region = non_geo_region then Hashtbl.find_opt non_geo cc else Hashtbl.find_opt by_region region

(* ---------- Matching ---------- *)

let match_national (number : string) (d : T.desc) = Regex.full_match d.pattern number

let matches_desc number = function
  | None -> false
  | Some (d : T.desc) ->
      (d.lengths = [] || List.mem (String.length number) d.lengths) && match_national number d

let type_in (m : T.territory) nsn =
  if not (matches_desc nsn (Some m.general)) then Unknown
  else if matches_desc nsn m.premium_rate then Premium_rate
  else if matches_desc nsn m.toll_free then Toll_free
  else if matches_desc nsn m.shared_cost then Shared_cost
  else if matches_desc nsn m.voip then Voip
  else if matches_desc nsn m.personal_number then Personal_number
  else if matches_desc nsn m.pager then Pager
  else if matches_desc nsn m.uan then Uan
  else if matches_desc nsn m.voicemail then Voicemail
  else if matches_desc nsn m.fixed_line then
    if m.same_mobile_and_fixed_line_pattern || matches_desc nsn m.mobile then Fixed_line_or_mobile
    else Fixed_line
  else if (not m.same_mobile_and_fixed_line_pattern) && matches_desc nsn m.mobile then Mobile
  else Unknown

type length_check = Possible | Possible_local_only | Too_short | Too_long_length | Invalid_length

let test_length nsn (m : T.territory) =
  let len = String.length nsn in
  if List.mem len m.general.local_lengths then Possible_local_only
  else
    match m.general.lengths with
    | [] -> Invalid_length
    | first :: _ as lengths ->
        let last = List.nth lengths (List.length lengths - 1) in
        if len = first then Possible
        else if first > len then Too_short
        else if last < len then Too_long_length
        else if List.mem len lengths then Possible
        else Invalid_length

(* ---------- Numbers ---------- *)

let region number =
  match regions_for_country_code number.country_code with
  | [] -> None
  | [ r ] -> Some r
  | regions ->
      List.find_opt
        (fun r ->
          match Hashtbl.find_opt by_region r with
          | None -> false
          | Some m -> (
              match m.leading_digits with
              | Some ld -> Regex.prefix_matches ld number.national_number
              | None -> type_in m number.national_number <> Unknown))
        regions

(* As in libphonenumber, this one function accepts lower-case region codes. *)
let is_valid_for_region number region =
  let region = String.uppercase_ascii region in
  match metadata_for number.country_code region with
  | None -> false
  | Some m ->
      (region = non_geo_region || m.country_code = number.country_code)
      && type_in m number.national_number <> Unknown

let is_valid number =
  match region number with None -> false | Some r -> is_valid_for_region number r

let number_type number =
  match region number with
  | None -> Unknown
  | Some r -> (
      match metadata_for number.country_code r with
      | None -> Unknown
      | Some m -> type_in m number.national_number)

let is_possible number =
  match main_region_for_country_code number.country_code with
  | None -> false
  | Some r -> (
      match metadata_for number.country_code r with
      | None -> false
      | Some m -> (
          match test_length number.national_number m with
          | Possible | Possible_local_only -> true
          | _ -> false))

(* ---------- Formatting ---------- *)

let choose_format formats nsn =
  List.find_opt
    (fun (f : T.number_format) ->
      (match f.leading_digits with None -> true | Some ld -> Regex.prefix_matches ld nsn)
      && Regex.full_match f.pattern nsn)
    formats

(* Puts the national prefix rule in place of the first group of the format, as libphonenumber
   does: in "0$1", "$1" stands for whichever group comes first in the format. *)
let with_national_prefix format rule =
  let n = String.length format in
  let rec find i =
    if i + 1 >= n then None
    else if format.[i] = '$' && format.[i + 1] >= '0' && format.[i + 1] <= '9' then Some i
    else find (i + 1)
  in
  match find 0 with
  | None -> format
  | Some i ->
      let token = String.sub format i 2 in
      let rule = Re.replace_string (Re.compile (Re.str "$1")) ~by:token rule in
      String.sub format 0 i ^ rule ^ String.sub format (i + 2) (n - i - 2)

let separator = Re.compile (Re.rep1 (Re.set "-x ().[]/~"))
let leading_separator = Re.compile (Re.seq [ Re.bos; Re.rep1 (Re.set "-x ().[]/~") ])

let format_nsn (m : T.territory) fmt nsn =
  let formats = if m.intl_formats = [] || fmt = National then m.formats else m.intl_formats in
  match choose_format formats nsn with
  | None -> nsn
  | Some f -> (
      let template =
        match (fmt, f.national_prefix_rule) with
        | National, Some rule when rule <> "" -> with_national_prefix f.format rule
        | _ -> f.format
      in
      match Regex.full_groups f.pattern nsn with
      | None -> nsn
      | Some g ->
          let out = Regex.expand template g in
          if fmt = Rfc3966 then
            let out =
              match Re.exec_opt leading_separator out with
              | Some lead -> String.sub out (Re.Group.stop lead 0) (String.length out - Re.Group.stop lead 0)
              | None -> out
            in
            Re.replace_string separator ~by:"-" out
          else out)

let format fmt number =
  let cc = string_of_int number.country_code in
  let nsn = number.national_number in
  match fmt with
  | E164 -> "+" ^ cc ^ nsn
  | _ -> (
      match main_region_for_country_code number.country_code with
      | None -> nsn
      | Some r -> (
          match metadata_for number.country_code r with
          | None -> nsn
          | Some m ->
              let formatted = format_nsn m fmt nsn in
              let formatted =
                match number.extension with
                | None -> formatted
                | Some ext ->
                    if fmt = Rfc3966 then formatted ^ ";ext=" ^ ext
                    else formatted ^ Option.value ~default:" ext. " m.preferred_extn_prefix ^ ext
              in
              match fmt with
              | International -> "+" ^ cc ^ " " ^ formatted
              | Rfc3966 -> "tel:+" ^ cc ^ "-" ^ formatted
              | _ -> formatted))

let to_e164 = format E164

(* ---------- Parsing ---------- *)

exception Parse_error of error

let fail e = raise (Parse_error e)
let min_nsn = 2
let max_nsn = 17
let max_input = 250

module P = struct
  open Re

  let digit = alt [ rg '0' '9'; rg '\x80' '\x89' ]
  let digits_upto n = group (repn digit 1 (Some n))
  let plus = set ("+" ^ String.make 1 Input.fw_plus)

  let punct =
    set
      (String.concat ""
         [ "-x ().[]/~";
           String.make 1 Input.dash;
           String.make 1 Input.prolonged_sound_mark;
           String.make 1 Input.fw_full_stop;
           String.make 1 Input.fw_slash;
           String.make 1 Input.nbsp;
           String.make 1 Input.other_punct;
           String.make 1 Input.tilde_like;
           String.make 1 Input.fw_tilde ])

  let alpha = alt [ rg 'a' 'z'; rg 'A' 'Z' ]
  let c = char

  (* The ways libphonenumber recognises an extension, in its order. Each alternative holds
     one group: the extension digits. *)
  let extension =
    let seps = rep (alt [ set " \t,"; c Input.nbsp ]) in
    let after_label =
      seq [ opt (alt [ set ":."; c Input.fw_full_stop ]); rep (alt [ set " \t,-"; c Input.nbsp ]) ]
    in
    let explicit_labels =
      alt
        [ seq [ opt (c 'e'); str "xt"; opt (seq [ str "ensi"; alt [ seq [ c 'o'; opt (c Input.combining_acute) ]; c Input.o_acute ] ]); opt (c 'n') ];
          seq [ opt (c Input.fw_e); c Input.fw_x; c Input.fw_t; opt (c Input.fw_n) ];
          seq [ c Input.cyr_de; c Input.cyr_o; c Input.cyr_be ];
          str "anexo" ]
    in
    let ambiguous_labels =
      alt
        [ alt [ set "x#~"; c Input.fw_x; c Input.fw_hash; c Input.fw_tilde ];
          str "int";
          seq [ c Input.fw_i; c Input.fw_n; c Input.fw_t ] ]
    in
    let no_comma_seps = rep (alt [ set " \t"; c Input.nbsp ]) in
    alt
      [ seq [ str ";ext="; digits_upto 20 ];
        seq [ seps; explicit_labels; after_label; digits_upto 20; opt (c '#') ];
        seq [ seps; ambiguous_labels; after_label; digits_upto 9; opt (c '#') ];
        seq [ rep1 (set "- "); digits_upto 6; c '#' ];
        seq [ no_comma_seps; alt [ str ",,"; c ';' ]; after_label; digits_upto 15; opt (c '#') ];
        seq [ no_comma_seps; rep1 (c ','); after_label; digits_upto 9; opt (c '#') ] ]

  let extension_at_end = compile (no_case (seq [ extension; eos ]))

  (* As in libphonenumber, "|" binds loosest: two bare digits, or a longer number that may
     end with an extension. *)
  let valid_number =
    compile
      (no_case
         (whole_string
            (alt
               [ repn digit 2 (Some 2);
                 seq
                   [ rep plus;
                     repn (seq [ rep (alt [ punct; c '*' ]); digit ]) 3 None;
                     rep (alt [ punct; c '*'; alpha; digit ]);
                     opt extension ] ])))

  let second_number = compile (seq [ set "\\/"; rep (c ' '); c 'x' ])
  let leading_plus = compile (seq [ bos; rep1 plus ])

  let global_number =
    let phone_digit = alt [ digit; set "-.()" ] in
    compile (whole_string (seq [ c '+'; rep phone_digit; digit; rep phone_digit ]))

  let domain_name =
    let alnum = alt [ alpha; digit ] in
    let label = seq [ rep1 alnum; rep (seq [ rep1 (c '-'); rep1 alnum ]) ] in
    let top = seq [ alpha; rep alnum; rep (seq [ rep1 (c '-'); rep1 alnum ]) ] in
    compile (whole_string (seq [ rep (seq [ label; c '.' ]); top; opt (c '.') ]))
end

let find_sub s sub =
  let n = String.length sub and len = String.length s in
  let rec go i = if i + n > len then -1 else if String.sub s i n = sub then i else go (i + 1) in
  go 0

let drop n s = String.sub s n (String.length s - n)
let take n s = String.sub s 0 n
let starts_with ~prefix s = String.length s >= String.length prefix && take (String.length prefix) s = prefix

let extract_possible_number s =
  let n = String.length s in
  let rec start i =
    if i >= n then None else if Input.is_digit s.[i] || Input.is_plus s.[i] then Some i else start (i + 1)
  in
  match start 0 with
  | None -> ""
  | Some i ->
      let s = drop i s in
      let rec trim j = if j > 0 && not (Input.is_kept_at_end s.[j - 1]) then trim (j - 1) else j in
      let s = take (trim (String.length s)) s in
      match Re.exec_opt P.second_number s with Some g -> take (Re.Group.start g 0) s | None -> s

let phone_context_marker = ";phone-context="

let national_number_for_parsing s =
  let idx = find_sub s phone_context_marker in
  let context =
    if idx < 0 then None
    else
      let start = idx + String.length phone_context_marker in
      if start >= String.length s then Some ""
      else
        let rest = drop start s in
        match String.index_opt rest ';' with Some j -> Some (take j rest) | None -> Some rest
  in
  (match context with
  | None -> ()
  | Some "" -> fail Not_a_number
  | Some c -> if not (Re.execp P.global_number c || Re.execp P.domain_name c) then fail Not_a_number);
  let number =
    match context with
    | Some c ->
        let tel = find_sub s "tel:" in
        let from = if tel >= 0 then tel + 4 else 0 in
        (if c.[0] = '+' then c else "") ^ if idx > from then String.sub s from (idx - from) else ""
    | None -> extract_possible_number s
  in
  let isub = find_sub number ";isub=" in
  if isub > 0 then take isub number else number

let is_viable s = String.length s >= min_nsn && Re.execp P.valid_number s

let strip_extension s =
  match Re.exec_opt P.extension_at_end s with
  | Some g ->
      let before = take (Re.Group.start g 0) s in
      if is_viable before then
        let rec first k = if k > 6 then None else match Re.Group.get_opt g k with Some e when e <> "" -> Some e | _ -> first (k + 1) in
        match first 1 with Some e -> (Some (Input.ascii_digits e), before) | None -> (None, s)
      else (None, s)
  | None -> (None, s)

let keypad c =
  match Char.uppercase_ascii c with
  | 'A' | 'B' | 'C' -> '2'
  | 'D' | 'E' | 'F' -> '3'
  | 'G' | 'H' | 'I' -> '4'
  | 'J' | 'K' | 'L' -> '5'
  | 'M' | 'N' | 'O' -> '6'
  | 'P' | 'Q' | 'R' | 'S' -> '7'
  | 'T' | 'U' | 'V' -> '8'
  | _ -> '9'

(* Keeps the digits, as ASCII. With three letters or more, reads letters from a phone keypad
   (E.161) and, as libphonenumber does, keeps only ASCII digits. *)
let normalize s =
  let letters = String.fold_left (fun n c -> if Input.is_alpha c then n + 1 else n) 0 s in
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      if letters >= 3 then (
        if Input.is_ascii_digit c then Buffer.add_char b c
        else if Input.is_alpha c then Buffer.add_char b (keypad c))
      else if Input.is_digit c then Buffer.add_char b (Input.ascii_digit c))
    s;
  Buffer.contents b

let known_country_code cc = Hashtbl.mem regions_by_code cc

let extract_country_code s =
  if s = "" || s.[0] = '0' then (0, s)
  else
    let rec go i =
      if i > min 3 (String.length s) then (0, s)
      else
        let cc = int_of_string (take i s) in
        if known_country_code cc then (cc, drop i s) else go (i + 1)
    in
    go 1

type source = With_plus | With_idd | Default_country

let strip_international_prefix s idd =
  match Re.exec_opt P.leading_plus s with
  | Some g -> (With_plus, normalize (drop (Re.Group.stop g 0) s))
  | None -> (
      let s = normalize s in
      match Option.bind idd (fun p -> Regex.prefix_match p s) with
      | None -> (Default_country, s)
      | Some g ->
          let rest = drop (Re.Group.stop g 0) s in
          (* An IDD followed by 0 is not an IDD: no country code starts with 0. *)
          if rest <> "" && rest.[0] = '0' then (Default_country, s) else (With_idd, rest))

let strip_national_prefix (m : T.territory) number =
  match m.national_prefix_for_parsing with
  | None | Some "" -> number
  | _ when number = "" -> number
  | Some prefix -> (
      match Regex.prefix_match prefix number with
      | None -> number
      | Some g ->
          let viable_original = match_national number m.general in
          let groups = Re.Group.nb_groups g - 1 in
          let rest = drop (Re.Group.stop g 0) number in
          let last_group = if groups > 0 then Re.Group.get_opt g groups else None in
          match m.national_prefix_transform_rule with
          | Some rule when rule <> "" && last_group <> None ->
              let transformed = Regex.expand rule g ^ rest in
              if viable_original && not (match_national transformed m.general) then number else transformed
          | _ -> if viable_original && not (match_national rest m.general) then number else rest)

let maybe_extract_country_code s (meta : T.territory option) =
  if s = "" then (0, "")
  else
    let idd = Option.bind meta (fun (m : T.territory) -> m.international_prefix) in
    match strip_international_prefix s idd with
    | (With_plus | With_idd), full ->
        if String.length full <= min_nsn then fail Too_short_after_idd;
        let cc, rest = extract_country_code full in
        if cc = 0 then fail Invalid_country_code;
        (cc, rest)
    | Default_country, full -> (
        match meta with
        | None -> (0, "")
        | Some m ->
            let code = string_of_int m.country_code in
            if starts_with ~prefix:code full then
              let potential = strip_national_prefix m (drop (String.length code) full) in
              if
                ((not (match_national full m.general)) && match_national potential m.general)
                || test_length full m = Too_long_length
              then (m.country_code, potential)
              else (0, "")
            else (0, ""))

let parse_exn ?region input =
  (* A code point takes at most 4 bytes: longer inputs are too long without decoding them. *)
  if String.length input > 4 * max_input then fail Too_long;
  let s = Input.canonical input in
  if String.length s > max_input then fail Too_long;
  let number = national_number_for_parsing s in
  if not (is_viable number) then fail Not_a_number;
  let region_ok = match region with Some r -> is_valid_region r | None -> false in
  if (not region_ok) && not (number <> "" && Input.is_plus number.[0]) then fail Invalid_country_code;
  let extension, number = strip_extension number in
  let meta = Option.bind region (fun r -> Hashtbl.find_opt by_region (String.uppercase_ascii r)) in
  let cc, nsn =
    try maybe_extract_country_code number meta
    with Parse_error Invalid_country_code when Re.execp P.leading_plus number -> (
      let g = Option.get (Re.exec_opt P.leading_plus number) in
      match maybe_extract_country_code (drop (Re.Group.stop g 0) number) meta with
      | 0, _ -> fail Invalid_country_code
      | r -> r)
  in
  let cc, nsn, meta =
    if cc <> 0 then
      let number_region = Option.value ~default:"ZZ" (main_region_for_country_code cc) in
      let meta = if Some number_region <> region then metadata_for cc number_region else meta in
      (cc, nsn, meta)
    else
      let nsn = nsn ^ normalize number in
      match meta with Some m when region <> None -> (m.country_code, nsn, meta) | _ -> (0, nsn, meta)
  in
  if String.length nsn < min_nsn then fail Too_short_nsn;
  let nsn =
    match meta with
    | None -> nsn
    | Some m -> (
        let potential = strip_national_prefix m nsn in
        match test_length potential m with
        | Too_short | Possible_local_only | Invalid_length -> nsn
        | Possible | Too_long_length -> potential)
  in
  if String.length nsn < min_nsn then fail Too_short_nsn;
  if String.length nsn > max_nsn then fail Too_long;
  { country_code = cc; national_number = nsn; extension }

let parse ?region input = try Ok (parse_exn ?region input) with Parse_error e -> Error e

(* ---------- The rest of the API ---------- *)

let error_to_string = function
  | Invalid_country_code -> "Missing or invalid country code"
  | Not_a_number -> "Not a phone number"
  | Too_short_after_idd -> "Too short after the international prefix"
  | Too_short_nsn -> "Too short to be a phone number"
  | Too_long -> "Too long to be a phone number"

let number_type_to_string = function
  | Fixed_line -> "fixed_line"
  | Mobile -> "mobile"
  | Fixed_line_or_mobile -> "fixed_line_or_mobile"
  | Toll_free -> "toll_free"
  | Premium_rate -> "premium_rate"
  | Shared_cost -> "shared_cost"
  | Voip -> "voip"
  | Personal_number -> "personal_number"
  | Pager -> "pager"
  | Uan -> "uan"
  | Voicemail -> "voicemail"
  | Unknown -> "unknown"

let make ~country_code ~national_number ?extension () =
  if country_code <= 0 then invalid_arg "Phonenumber.make: country_code must be positive";
  if national_number = "" || not (String.for_all Input.is_ascii_digit national_number) then
    invalid_arg "Phonenumber.make: national_number must be digits";
  (match extension with
  | Some e when e = "" || not (String.for_all Input.is_ascii_digit e) ->
      invalid_arg "Phonenumber.make: extension must be digits"
  | _ -> ());
  { country_code; national_number; extension }

let country_code n = n.country_code
let national_number n = n.national_number
let extension n = n.extension

let desc_for (m : T.territory) = function
  | Fixed_line | Fixed_line_or_mobile -> m.fixed_line
  | Mobile -> m.mobile
  | Toll_free -> m.toll_free
  | Premium_rate -> m.premium_rate
  | Shared_cost -> m.shared_cost
  | Voip -> m.voip
  | Personal_number -> m.personal_number
  | Pager -> m.pager
  | Uan -> m.uan
  | Voicemail -> m.voicemail
  | Unknown -> None

let example_number ?(number_type = Fixed_line) region =
  match Hashtbl.find_opt by_region region with
  | None -> None
  | Some m -> (
      match desc_for m number_type with
      | Some { example = Some e; _ } -> Some { country_code = m.country_code; national_number = e; extension = None }
      | _ -> None)

let equal a b = a = b
let compare = Stdlib.compare
let pp ppf n = Format.pp_print_string ppf (format International n)
