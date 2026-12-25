(* Reads Google's PhoneNumberMetadata.xml and prints an OCaml module with the same data,
   prepared the way libphonenumber's own build tool prepares it:
   - whitespace is removed from every pattern;
   - $NP and $FG are replaced in national prefix formatting rules;
   - nationalPrefixForParsing falls back to nationalPrefix;
   - the general description's lengths are the union of every number type's lengths
     (noInternationalDialling excluded);
   - international formats are kept only if the territory defines at least one, and
     "NA" removes a format from them. *)

type node = El of string * (string * string) list * node list | Data of string

let read_tree file =
  let ic = open_in_bin file in
  let input = Xmlm.make_input ~strip:false (`Channel ic) in
  let rec element name attrs acc =
    match Xmlm.input input with
    | `El_start ((_, child), child_attrs) ->
        let child_attrs = List.map (fun ((_, k), v) -> (k, v)) child_attrs in
        let node = element child child_attrs [] in
        element name attrs (node :: acc)
    | `El_end -> El (name, attrs, List.rev acc)
    | `Data d -> element name attrs (Data d :: acc)
    | `Dtd _ -> element name attrs acc
  in
  let rec root () =
    match Xmlm.input input with
    | `Dtd _ | `Data _ -> root ()
    | `El_start ((_, name), attrs) ->
        element name (List.map (fun ((_, k), v) -> (k, v)) attrs) []
    | `El_end -> failwith "unexpected end"
  in
  let tree = root () in
  close_in ic;
  tree

let children name = function
  | El (_, _, kids) ->
      List.filter_map (function El (n, _, _) as e when n = name -> Some e | _ -> None) kids
  | Data _ -> []

let child name node = match children name node with [] -> None | e :: _ -> Some e
let attr name = function El (_, attrs, _) -> List.assoc_opt name attrs | Data _ -> None

let text = function
  | El (_, _, kids) ->
      String.concat "" (List.filter_map (function Data d -> Some d | El _ -> None) kids)
  | Data d -> d

let strip_ws s =
  let b = Buffer.create (String.length s) in
  String.iter (function ' ' | '\n' | '\r' | '\t' -> () | c -> Buffer.add_char b c) s;
  Buffer.contents b

(* "[6-9],11" -> [6; 7; 8; 9; 11] *)
let parse_lengths s =
  let s = strip_ws s in
  if s = "" || s = "-1" then []
  else
    String.split_on_char ',' s
    |> List.concat_map (fun part ->
           if String.length part > 0 && part.[0] = '[' then
             let inner = String.sub part 1 (String.length part - 2) in
             match String.split_on_char '-' inner with
             | [ lo; hi ] ->
                 let lo = int_of_string lo and hi = int_of_string hi in
                 List.init (hi - lo + 1) (fun i -> lo + i)
             | _ -> failwith ("bad length range " ^ part)
           else [ int_of_string part ])
    |> List.sort_uniq compare

module Re_free = struct
  (* Replaces every occurrence of a literal [sub]. *)
  let replace_all ~sub ~by s =
    let n = String.length sub and len = String.length s in
    let b = Buffer.create len in
    let rec go i =
      if i >= len then ()
      else if i + n <= len && String.sub s i n = sub then (Buffer.add_string b by; go (i + n))
      else (Buffer.add_char b s.[i]; go (i + 1))
    in
    go 0;
    Buffer.contents b
end

(* String.replace_first, as Java's replaceFirst with a literal needle. *)
let replace_first ~sub ~by s =
  let n = String.length sub and len = String.length s in
  let rec find i = if i + n > len then None else if String.sub s i n = sub then Some i else find (i + 1) in
  match find 0 with
  | None -> s
  | Some i -> String.sub s 0 i ^ by ^ String.sub s (i + n) (len - i - n)

let np_rule ~national_prefix rule =
  rule |> replace_first ~sub:"$NP" ~by:national_prefix |> replace_first ~sub:"$FG" ~by:"$1"

type desc = { pattern : string; lengths : int list; local : int list; example : string option }

let read_desc node =
  let pattern = match child "nationalNumberPattern" node with Some p -> strip_ws (text p) | None -> "" in
  let lengths, local =
    match child "possibleLengths" node with
    | Some pl ->
        ( parse_lengths (Option.value ~default:"" (attr "national" pl)),
          parse_lengths (Option.value ~default:"" (attr "localOnly" pl)) )
    | None -> ([], [])
  in
  let example = Option.map (fun e -> String.trim (text e)) (child "exampleNumber" node) in
  { pattern; lengths; local; example }

let types =
  [ ("fixedLine", "fixed_line"); ("mobile", "mobile"); ("pager", "pager"); ("tollFree", "toll_free");
    ("premiumRate", "premium_rate"); ("sharedCost", "shared_cost"); ("personalNumber", "personal_number");
    ("voip", "voip"); ("uan", "uan"); ("voicemail", "voicemail") ]

let q s = Printf.sprintf "%S" s
let q_opt = function None -> "None" | Some s -> "Some " ^ q s
let ints l = "[" ^ String.concat "; " (List.map string_of_int l) ^ "]"

let print_desc (d : desc) =
  Printf.sprintf "{ pattern = %s; lengths = %s; local_lengths = %s; example = %s }" (q d.pattern)
    (ints d.lengths) (ints d.local) (q_opt d.example)

let print_format (pattern, format, leading, rule) =
  Printf.sprintf "{ pattern = %s; format = %s; leading_digits = %s; national_prefix_rule = %s }" (q pattern)
    (q format) (q_opt leading) (q_opt rule)

(* Xmlm trims attribute values, but preferredExtnPrefix keeps its spaces (" x"): read it from
   the raw opening tags, in document order. *)
let raw_extn_prefixes file =
  let ic = open_in_bin file in
  let raw = really_input_string ic (in_channel_length ic) in
  close_in ic;
  (* Comments may mention territories: drop them first. *)
  let b = Buffer.create (String.length raw) in
  let rec uncomment i =
    if i >= String.length raw then ()
    else if i + 4 <= String.length raw && String.sub raw i 4 = "<!--" then
      let rec close j = if j + 3 > String.length raw then String.length raw else if String.sub raw j 3 = "-->" then j + 3 else close (j + 1) in
      uncomment (close (i + 4))
    else (
      Buffer.add_char b raw.[i];
      uncomment (i + 1))
  in
  uncomment 0;
  let s = Buffer.contents b in
  let decode v =
    List.fold_left
      (fun v (entity, c) -> Re_free.replace_all ~sub:entity ~by:c v)
      v [ ("&lt;", "<"); ("&gt;", ">"); ("&quot;", "\""); ("&apos;", "'"); ("&amp;", "&") ]
  in
  let tag = "<territory " and key = "preferredExtnPrefix=\"" in
  let rec find_from sub i =
    if i + String.length sub > String.length s then None
    else if String.sub s i (String.length sub) = sub then Some i
    else find_from sub (i + 1)
  in
  let rec go i acc =
    match find_from tag i with
    | None -> List.rev acc
    | Some start ->
        let stop = String.index_from s start '>' in
        let opening = String.sub s start (stop - start) in
        let value =
          match
            let rec f j =
              if j + String.length key > String.length opening then None
              else if String.sub opening j (String.length key) = key then Some j
              else f (j + 1)
            in
            f 0
          with
          | None -> None
          | Some j ->
              let v0 = j + String.length key in
              let v1 = String.index_from opening v0 '"' in
              Some (decode (String.sub opening v0 (v1 - v0)))
        in
        go stop (value :: acc)
  in
  go 0 []

let territory buf extn_prefix t =
  let a name = attr name t in
  let id = Option.get (a "id") in
  let national_prefix = a "nationalPrefix" in
  let np = Option.value ~default:"" national_prefix in
  let for_parsing =
    match a "nationalPrefixForParsing" with
    | Some p -> Some (strip_ws p)
    | None -> national_prefix
  in
  let default_rule = Option.map (np_rule ~national_prefix:np) (a "nationalPrefixFormattingRule") in
  let formats, intl, explicit_intl =
    match child "availableFormats" t with
    | None -> ([], [], false)
    | Some af ->
        List.fold_left
          (fun (formats, intl, explicit) nf ->
            let pattern = strip_ws (Option.get (attr "pattern" nf)) in
            let leading =
              match List.rev (children "leadingDigits" nf) with
              | [] -> None
              | last :: _ -> Some (strip_ws (text last))
            in
            let rule =
              match attr "nationalPrefixFormattingRule" nf with
              | Some r -> Some (np_rule ~national_prefix:np r)
              | None -> default_rule
            in
            let format = String.trim (text (Option.get (child "format" nf))) in
            let national = (pattern, format, leading, rule) in
            let intl, explicit =
              match child "intlFormat" nf with
              | None -> ((pattern, format, leading, None) :: intl, explicit)
              | Some i ->
                  let f = String.trim (text i) in
                  if f = "NA" then (intl, true) else ((pattern, f, leading, None) :: intl, true)
            in
            (national :: formats, intl, explicit))
          ([], [], false) (children "numberFormat" af)
  in
  let formats = List.rev formats in
  let intl = if explicit_intl then List.rev intl else [] in
  let general = read_desc (Option.get (child "generalDesc" t)) in
  let descs = List.map (fun (tag, field) -> (field, Option.map read_desc (child tag t))) types in
  let all = List.filter_map snd descs in
  let lengths = List.sort_uniq compare (List.concat_map (fun d -> d.lengths) all) in
  let local =
    List.sort_uniq compare (List.concat_map (fun d -> d.local) all)
    |> List.filter (fun l -> not (List.mem l lengths))
  in
  let general = { general with lengths; local } in
  let same =
    match (List.assoc "fixed_line" descs, List.assoc "mobile" descs) with
    | Some f, Some m -> f.pattern = m.pattern
    | _ -> false
  in
  let p fmt = Printf.bprintf buf fmt in
  p "  {\n    id = %s;\n    country_code = %s;\n    main_country = %b;\n" (q id)
    (Option.get (a "countryCode")) (a "mainCountryForCode" = Some "true");
  p "    leading_digits = %s;\n" (q_opt (Option.map strip_ws (a "leadingDigits")));
  p "    international_prefix = %s;\n" (q_opt (Option.map strip_ws (a "internationalPrefix")));
  p "    national_prefix = %s;\n" (q_opt national_prefix);
  p "    national_prefix_for_parsing = %s;\n" (q_opt for_parsing);
  p "    national_prefix_transform_rule = %s;\n" (q_opt (a "nationalPrefixTransformRule"));
  p "    preferred_extn_prefix = %s;\n" (q_opt extn_prefix);
  p "    general = %s;\n" (print_desc general);
  List.iter
    (fun (field, d) ->
      p "    %s = %s;\n" field (match d with None -> "None" | Some d -> "Some " ^ print_desc d))
    descs;
  p "    same_mobile_and_fixed_line_pattern = %b;\n" same;
  p "    formats = [\n%s\n    ];\n" (String.concat ";\n" (List.map (fun f -> "      " ^ print_format f) formats));
  p "    intl_formats = [\n%s\n    ];\n  }" (String.concat ";\n" (List.map (fun f -> "      " ^ print_format f) intl))

let () =
  let xml = Sys.argv.(1) and version_file = Sys.argv.(2) in
  let version =
    let ic = open_in_bin version_file in
    let v = String.trim (input_line ic) in
    close_in ic;
    v
  in
  let tree = read_tree xml in
  let territories =
    match child "territories" tree with Some t -> children "territory" t | None -> failwith "no territories"
  in
  let buf = Buffer.create (4 * 1024 * 1024) in
  Printf.bprintf buf "(* Generated from PhoneNumberMetadata.xml %s by gen/gen_metadata.ml. Do not edit. *)\n\n" version;
  Printf.bprintf buf "open Metadata_types\n\nlet version = %S\n\nlet territories : territory array = [|\n" version;
  let prefixes = raw_extn_prefixes xml in
  if List.length prefixes <> List.length territories then failwith "territory count mismatch";
  List.iteri
    (fun i (t, prefix) ->
      if i > 0 then Buffer.add_string buf ";\n";
      territory buf prefix t)
    (List.combine territories prefixes);
  Buffer.add_string buf "\n|]\n";
  print_string (Buffer.contents buf)
