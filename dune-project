(lang dune 3.0)

(name libphonenumber)

(version 0.1.0)

(generate_opam_files true)

(source
 (github NassimBenNsib/ocaml-libphonenumber))

(authors "NassimBenNsib <nassim.bennsib@hotmail.com>")

(maintainers "NassimBenNsib <nassim.bennsib@hotmail.com>")

(license Apache-2.0)

(documentation "https://github.com/NassimBenNsib/ocaml-libphonenumber")

(package
 (name libphonenumber)
 (synopsis "Parse, validate and format phone numbers, using Google's libphonenumber metadata")
 (description
  "A pure OCaml port of the core of Google's libphonenumber: parse phone numbers written in any common way, check whether they are possible and valid, find their type and region, and format them as E.164, international, national or RFC 3966. Uses Google's numbering plan metadata, compiled in at build time.")
 (depends
  (ocaml (>= 4.14))
  (re (>= 1.10))
  (xmlm (and :build (>= 1.3)))
  (alcotest (and :with-test (>= 1.5))))
 (tags (phone phonenumber libphonenumber e164 validation)))
