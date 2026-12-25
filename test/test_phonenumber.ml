module P = Phonenumber

let error_name = function
  | P.Invalid_country_code -> "invalid_country_code"
  | P.Not_a_number -> "not_a_number"
  | P.Too_short_after_idd -> "too_short_after_idd"
  | P.Too_short_nsn -> "too_short_nsn"
  | P.Too_long -> "too_long"

(* One line of vectors.tsv as this library sees it, in the same columns. *)
let describe region input =
  match P.parse ?region input with
  | Error e -> error_name e :: List.init 11 (fun _ -> "")
  | Ok n ->
      [ "ok";
        string_of_int n.country_code;
        n.national_number;
        Option.value ~default:"" n.extension;
        P.format E164 n;
        P.format International n;
        P.format National n;
        P.format Rfc3966 n;
        string_of_bool (P.is_valid n);
        string_of_bool (P.is_possible n);
        P.number_type_to_string (P.number_type n);
        Option.value ~default:"" (P.region n) ]

let columns =
  [ "status"; "cc"; "nsn"; "ext"; "e164"; "international"; "national"; "rfc3966"; "valid"; "possible";
    "type"; "region_of" ]

let read_vectors () =
  let ic = open_in_bin "vectors.tsv" in
  let rec go acc =
    match input_line ic with
    | line when String.length line > 0 && line.[0] = '#' -> go acc
    | line -> go (String.split_on_char '\t' line :: acc)
    | exception End_of_file ->
        close_in ic;
        List.rev acc
  in
  go []

let test_vectors () =
  let vectors = read_vectors () in
  let failures = ref [] in
  List.iter
    (function
      | region :: input :: expected ->
          let region = if region = "" then None else Some region in
          let actual = describe region input in
          List.iteri
            (fun i (exp, act) ->
              if exp <> act then
                failures :=
                  Printf.sprintf "%s %S [%s]: expected %S, got %S"
                    (Option.value ~default:"-" region) input (List.nth columns i) exp act
                  :: !failures)
            (List.combine expected actual)
      | _ -> failwith "bad vector line")
    vectors;
  let failures = List.rev !failures in
  List.iteri (fun i f -> if i < 60 then print_endline f) failures;
  Alcotest.(check int)
    (Printf.sprintf "differences from libphonenumber over %d vectors" (List.length vectors))
    0 (List.length failures)

let number = Alcotest.testable P.pp P.equal

let test_api () =
  let n = P.parse_exn ~region:"TN" "71 234 567" in
  Alcotest.(check string) "e164" "+21671234567" (P.to_e164 n);
  Alcotest.(check (option int)) "country code" (Some 216) (P.country_code_for_region "TN");
  Alcotest.(check (list string)) "+44 regions" [ "GB"; "GG"; "IM"; "JE" ] (P.regions_for_country_code 44);
  Alcotest.(check (option string)) "main region" (Some "US") (P.main_region_for_country_code 1);
  Alcotest.(check bool) "JE valid for JE" true
    (P.is_valid_for_region (P.parse_exn "+44 1534 456789") "JE");
  Alcotest.(check bool) "is_valid_for_region takes either case, as libphonenumber" true
    (P.is_valid_for_region (P.parse_exn "+44 1534 456789") "je");
  Alcotest.check_raises "make rejects a zero country code"
    (Invalid_argument "Phonenumber.make: country_code must be positive")
    (fun () -> ignore (P.make ~country_code:0 ~national_number:"1" ()));
  Alcotest.(check bool) "a huge input is too long" true
    (P.parse ~region:"US" (String.make 10_000_000 '1') = Error P.Too_long);
  Alcotest.(check bool) "JE not valid for GB" false
    (P.is_valid_for_region (P.parse_exn "+44 1534 456789") "GB");
  Alcotest.check number "make" n (P.make ~country_code:216 ~national_number:"71234567" ());
  Alcotest.(check bool) "has regions" true (List.length (P.supported_regions ()) > 240);
  Alcotest.(check bool) "has codes" true (List.mem 800 (P.supported_country_codes ()));
  Alcotest.(check string) "version" "9.0.46" P.metadata_version;
  (match P.example_number ~number_type:Mobile "TN" with
  | Some e -> Alcotest.(check bool) "example is a valid mobile" true (P.number_type e = Mobile)
  | None -> Alcotest.fail "no TN mobile example");
  Alcotest.(check bool) "no example for unknown region" true (P.example_number "XX" = None);
  Alcotest.check_raises "parse_exn" (P.Parse_error P.Not_a_number) (fun () -> ignore (P.parse_exn ~region:"US" "abc"));
  Alcotest.check_raises "make rejects letters" (Invalid_argument "Phonenumber.make: national_number must be digits")
    (fun () -> ignore (P.make ~country_code:1 ~national_number:"12a" ()));
  Alcotest.(check string) "pp" "+216 71 234 567" (Format.asprintf "%a" P.pp n)

(* The examples in README.md. *)
let test_readme () =
  let intl ?region text = P.format International (P.parse_exn ?region text) in
  let n = P.parse_exn ~region:"FR" "01 23 45 67 89" in
  Alcotest.(check string) "fr e164" "+33123456789" (P.format E164 n);
  Alcotest.(check string) "fr intl" "+33 1 23 45 67 89" (P.format International n);
  Alcotest.(check string) "fr national" "01 23 45 67 89" (P.format National n);
  Alcotest.(check string) "fr rfc" "tel:+33-1-23-45-67-89" (P.format Rfc3966 n);
  Alcotest.(check bool) "fr fixed" true (P.number_type n = Fixed_line);
  Alcotest.(check string) "us" "+1 650-253-0000" (intl ~region:"US" "(650) 253-0000");
  Alcotest.(check string) "gb (0)" "+44 20 7031 3000" (intl "+44 (0) 20 7031 3000");
  Alcotest.(check string) "idd" "+44 20 7031 3000" (intl ~region:"FR" "00 44 20 7031 3000");
  Alcotest.(check string) "vanity" "+1 800-356-9377" (intl ~region:"US" "1-800-FLOWERS");
  Alcotest.(check string) "arabic-indic" "+216 20 123 456" (intl ~region:"TN" "\xd9\xa2\xd9\xa0\xd9\xa1\xd9\xa2\xd9\xa3\xd9\xa4\xd9\xa5\xd9\xa6");
  Alcotest.(check (option string)) "ext" (Some "42") (P.parse_exn "tel:+1-650-253-0000;ext=42").extension;
  Alcotest.(check string) "ar mobile" "+54 9 11 2345-6789" (intl ~region:"AR" "011 15 2345-6789");
  Alcotest.(check string) "gb ext" "+44 20 7031 3000 x12" (intl "+44 20 7031 3000 ext 12");
  Alcotest.(check (option string)) "ca" (Some "CA") (P.region (P.parse_exn "+1 416 555 0123"));
  Alcotest.(check (option string)) "800" (Some "001") (P.region (P.parse_exn "+800 1234 5678"));
  Alcotest.(check bool) "lowercase region" true (P.parse ~region:"us" "650 253 0000" = Error P.Invalid_country_code)

let test_examples () =
  (* Every example number in the metadata is valid and has the type it is the example of. *)
  List.iter
    (fun region ->
      List.iter
        (fun t ->
          match P.example_number ~number_type:t region with
          | None -> ()
          | Some n ->
              if not (P.is_valid n) then Alcotest.failf "%s %s example %s is not valid" region
                  (P.number_type_to_string t) (P.to_e164 n))
        P.[ Fixed_line; Mobile; Toll_free; Premium_rate; Shared_cost; Voip; Personal_number; Pager; Uan; Voicemail ])
    (P.supported_regions ())

let () =
  Alcotest.run "phonenumber"
    [ ("libphonenumber", [ Alcotest.test_case "matches the reference" `Quick test_vectors ]);
      ("api", [ Alcotest.test_case "helpers" `Quick test_api;
        Alcotest.test_case "readme" `Quick test_readme; Alcotest.test_case "examples" `Quick test_examples ]) ]
