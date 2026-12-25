# ocaml-libphonenumber

![ocaml-libphonenumber: parse, validate and format phone numbers in pure OCaml](https://raw.githubusercontent.com/NassimBenNsib/ocaml-libphonenumber/main/assets/banner.png)

Parse, validate and format phone numbers in OCaml.

A pure OCaml port of the core of Google's [libphonenumber](https://github.com/google/libphonenumber), using its numbering plan metadata for every country. No C bindings and no runtime data files: the metadata is compiled in at build time.

```ocaml
let () =
  match Phonenumber.parse ~region:"FR" "01 23 45 67 89" with
  | Ok n ->
      print_endline (Phonenumber.format E164 n);          (* +33123456789 *)
      print_endline (Phonenumber.format International n); (* +33 1 23 45 67 89 *)
      print_endline (Phonenumber.format National n);      (* 01 23 45 67 89 *)
      print_endline (Phonenumber.format Rfc3966 n);       (* tel:+33-1-23-45-67-89 *)
      assert (Phonenumber.is_valid n);
      assert (Phonenumber.number_type n = Fixed_line)
  | Error e -> prerr_endline (Phonenumber.error_to_string e)
```

> Not affiliated with Google. The metadata and the algorithms come from libphonenumber (Apache-2.0); see [NOTICE](NOTICE).

- [Installation](#installation)
- [Usage](#usage)
- [What it covers](#what-it-covers)
- [How it is tested](#how-it-is-tested)
- [Updating the metadata](#updating-the-metadata)
- [Limitations](#limitations)

## Installation

The package is not on opam yet. Pin it from GitHub:

```sh
opam pin add libphonenumber https://github.com/NassimBenNsib/ocaml-libphonenumber.git
```

Then add `libphonenumber` to the `libraries` of your dune file; the module is `Phonenumber`. Requires OCaml 4.14 or newer and depends on [`re`](https://github.com/ocaml/ocaml-re) (and on `xmlm` at build time only).

## Usage

### Parsing

`parse ?region text` reads a number written in any common way. `region` is where the number was written or will be dialled from; it is needed only when the text has no country code.

```ocaml
Phonenumber.parse ~region:"US" "(650) 253-0000"       (* +1 650-253-0000 *)
Phonenumber.parse "+44 (0) 20 7031 3000"              (* the (0) is dropped *)
Phonenumber.parse ~region:"FR" "00 44 20 7031 3000"   (* France's international prefix *)
Phonenumber.parse ~region:"US" "1-800-FLOWERS"        (* +1 800-356-9377 *)
Phonenumber.parse ~region:"TN" "٢٠١٢٣٤٥٦"             (* Arabic-Indic digits: +216 20 123 456 *)
Phonenumber.parse "tel:+1-650-253-0000;ext=42"        (* extension "42" *)
Phonenumber.parse ~region:"AR" "011 15 2345-6789"     (* Argentine mobile: +54 9 11 2345-6789 *)
```

It returns `Ok number` or `Error e`, where `e` is one of `Invalid_country_code`, `Not_a_number`, `Too_short_after_idd`, `Too_short_nsn` or `Too_long`. `parse_exn` raises `Parse_error e` instead.

A number is a record of `country_code`, `national_number` (digits, without national prefix) and `extension`.

### Checking

Parsing does not check that a number is real. Use:

| Function | Answers |
|---|---|
| `is_valid n` | Is it in a number range used in its region? |
| `is_possible n` | Does it have a length used in its country? (looser and faster) |
| `number_type n` | `Fixed_line`, `Mobile`, `Fixed_line_or_mobile`, `Toll_free`, `Premium_rate`, `Shared_cost`, `Voip`, `Personal_number`, `Pager`, `Uan`, `Voicemail`, or `Unknown` when not valid |
| `region n` | `Some "CA"` for +1 416…, `Some "001"` for non-geographic numbers such as +800 |
| `is_valid_for_region n "JE"` | Is it valid for that region? (+44 1534… is valid for Jersey, not for GB) |

Valid means the number fits the numbering plan, not that the line exists.

### Formatting

`format fmt n` with `E164`, `International`, `National` or `Rfc3966`. Extensions are added as ` ext. 123` (or the region's own way, such as ` x123` in the UK) and as `;ext=123` in RFC 3966; E.164 leaves them out. `to_e164 n` is a shortcut, and `pp` prints the international format.

### Regions and examples

```ocaml
Phonenumber.country_code_for_region "TN"      (* Some 216 *)
Phonenumber.regions_for_country_code 44       (* ["GB"; "GG"; "IM"; "JE"] *)
Phonenumber.main_region_for_country_code 1    (* Some "US" *)
Phonenumber.example_number ~number_type:Mobile "TN"
Phonenumber.supported_regions ()
Phonenumber.metadata_version                  (* "9.0.46" *)
```

Region codes are upper-case ISO 3166-1 codes. As in libphonenumber, `parse ~region:"us"` is refused (unless the number has its own `+` country code) and `country_code_for_region "us"` is `None`; only `is_valid_for_region` also accepts lower case.

## What it covers

This is the core of libphonenumber's `PhoneNumberUtil`, for every region in its metadata:

- **Parsing:** finding the number in the text (ignoring punctuation of any script around it), `+` and international prefixes, the country code of the default region written without `+`, national prefixes and their transform rules (Argentina, Mexico…), extensions in libphonenumber's formats, RFC 3966 `tel:` URIs with `phone-context` and `isub`, keypad letters, and the decimal digits of every script in Unicode (Arabic-Indic, Devanagari, full-width, Adlam…).
- **Validation:** possible lengths (including local-only lengths), number types, regions sharing a country code (NANPA, +44, +7…), non-geographic numbers.
- **Formatting:** E.164, international, national (with national prefix rules) and RFC 3966.

## How it is tested

The tests compare this library with the reference: [`test/vectors.tsv`](test/vectors.tsv) holds 11,639 inputs with the results of the Python port of libphonenumber ([`phonenumbers`](https://pypi.org/project/phonenumbers/)) at the same metadata version. For each input the test compares the parse result or error, country code, national number, extension, the four formats, validity, possibility, type and region. They all match.

The inputs are:

- every example number in the metadata (every region, every number type), written as the bare national number, in national format, in international format and as a `tel:` URI;
- the same numbers with a digit removed or added;
- hand-picked inputs: punctuation, prefixes, extensions, URIs, digits and punctuation of other scripts, and error cases;
- 5,000 seeded random inputs mixing all of the above.

A run with 40,000 more random inputs also matched. CI regenerates the vectors with `phonenumbers` and fails if they change, so the expected results always come from the reference.

```sh
dune build
dune test
```

## Updating the metadata

1. Replace `data/PhoneNumberMetadata.xml` with the file from a libphonenumber release (`resources/PhoneNumberMetadata.xml` at a `vX.Y.Z` tag) and write the version to `data/VERSION`.
2. Regenerate the expected results with the matching Python port and check that the tests still pass:

```sh
pip install "phonenumbers==$(cat data/VERSION)"
python tools/gen_vectors.py
dune test
```

## Limitations

Not ported yet: as-you-type formatting, short numbers and emergency numbers, carrier and geocoding data, time zones, finding numbers in free text, number matching, formatting for dialling from another country, carrier codes, and keeping the raw input.

Other differences:

- Extensions are returned with ASCII digits.
- Unicode digits and letters come from tables generated from Unicode 16.0 (`tools/gen_unicode.py`). The reference uses the Unicode version of its Python, so characters added in later versions may be read differently.
- Compiled patterns are cached as they are used, so the library is not thread-safe: serialise calls from several threads or domains.

## License

[Apache-2.0](LICENSE), like libphonenumber, whose metadata this package includes. See [NOTICE](NOTICE).
