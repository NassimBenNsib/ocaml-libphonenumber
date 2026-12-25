(** Parse, validate and format phone numbers.

    A pure OCaml port of the core of Google's
    {{:https://github.com/google/libphonenumber} libphonenumber}, using its numbering plan
    metadata (version {!metadata_version}).

    {[
      match Phonenumber.parse ~region:"FR" "01 23 45 67 89" with
      | Ok n ->
          print_endline (Phonenumber.format E164 n);          (* +33123456789 *)
          print_endline (Phonenumber.format International n); (* +33 1 23 45 67 89 *)
          assert (Phonenumber.is_valid n)
      | Error e -> prerr_endline (Phonenumber.error_to_string e)
    ]}

    Region codes are upper-case ISO 3166-1 alpha-2 codes, such as ["US"] or ["TN"]; as in
    libphonenumber, only {!is_valid_for_region} also accepts lower case. ["001"]
    stands for non-geographic numbers (such as +800 numbers) in results; it cannot be used as
    the region to parse from.

    The library fills a cache of compiled patterns as it goes: it is not thread-safe, so
    serialise calls from several threads or domains. *)

(** A phone number: country calling code, national significant number and extension. *)
type t = private {
  country_code : int;  (** Such as [33] for France. *)
  national_number : string;
      (** The national significant number: digits only, without national prefix. Leading zeros
          that belong to the number (as in Italy) are kept. *)
  extension : string option;  (** Digits dialled after the call connects. *)
}

type error =
  | Invalid_country_code
      (** The country calling code is unknown, or there is none and no valid region was given. *)
  | Not_a_number  (** The text does not look like a phone number. *)
  | Too_short_after_idd  (** An international prefix was found, with too few digits after it. *)
  | Too_short_nsn  (** Too few digits to be a phone number. *)
  | Too_long  (** Too many digits (more than 17), or a text longer than 250 characters. *)

exception Parse_error of error

type number_type =
  | Fixed_line
  | Mobile
  | Fixed_line_or_mobile  (** Where fixed and mobile numbers cannot be told apart, as in the US. *)
  | Toll_free
  | Premium_rate
  | Shared_cost
  | Voip
  | Personal_number
  | Pager
  | Uan  (** Universal access number: a company number routed to any of its offices. *)
  | Voicemail
  | Unknown  (** Not a valid number. *)

type format =
  | E164  (** ["+33123456789"] *)
  | International  (** ["+33 1 23 45 67 89"] *)
  | National  (** ["01 23 45 67 89"] *)
  | Rfc3966  (** ["tel:+33-1-23-45-67-89"] *)

val metadata_version : string
(** The libphonenumber metadata version compiled in, such as ["9.0.46"]. *)

(** {1 Parsing} *)

val parse : ?region:string -> string -> (t, error) result
(** [parse ?region text] reads a phone number written in any common way: with or without
    a [+] and country code, with the international prefix of [region] (such as ["00"] or
    ["011"]), with its national prefix (such as the leading ["0"] in France), with spaces,
    dashes, dots or parentheses, as a [tel:] URI, in full-width or Arabic-Indic digits, or
    with letters as on a phone keypad (["1-800-FLOWERS"]). An extension written as
    ["ext. 123"], ["x123"], [";ext=123"] and similar is kept apart.

    [region] is where the number is written or dialled from; it is needed only when the
    text has no country code. Parsing does not check that the number is valid: use
    {!is_valid}. *)

val parse_exn : ?region:string -> string -> t
(** Like {!parse}. @raise Parse_error *)

val error_to_string : error -> string

(** {1 Checking} *)

val is_valid : t -> bool
(** Whether the number matches a number range in use for its region. It does not tell
    whether the line exists. *)

val is_valid_for_region : t -> string -> bool
(** Whether the number is valid for this region. A number from Jersey (["JE"]) is valid,
    but not valid for ["GB"], although they share +44. As in libphonenumber, the region code
    may be in either case here. *)

val is_possible : t -> bool
(** Whether the number has a length used in its country. Faster and looser than
    {!is_valid}: it also accepts numbers that can only be dialled locally. *)

val number_type : t -> number_type
(** The type of a valid number; [Unknown] when the number is not valid. *)

val region : t -> string option
(** The region the number belongs to, such as ["CA"] for +1 416..., or ["001"] for
    non-geographic numbers. [None] when the country code is unknown, or the region cannot
    be told for an invalid number that shares its country code with other regions. *)

(** {1 Formatting} *)

val format : format -> t -> string
(** Formats the number. E.164 leaves the extension out; the other formats add it (as
    [" ext. 123"], or the region's own way, or [";ext=123"] for RFC 3966). *)

val to_e164 : t -> string
(** [to_e164 n] is [format E164 n]. *)

val pp : Format.formatter -> t -> unit
(** Prints the international format. *)

(** {1 Numbers and regions} *)

val make : country_code:int -> national_number:string -> ?extension:string -> unit -> t
(** Builds a number from its parts.
    @raise Invalid_argument if [country_code] is not positive, or [national_number] or
    [extension] is not ASCII digits. *)

val country_code : t -> int
val national_number : t -> string
val extension : t -> string option
val equal : t -> t -> bool
val compare : t -> t -> int

val example_number : ?number_type:number_type -> string -> t option
(** An example number of this type (default [Fixed_line]) for a region, from the metadata. *)

val country_code_for_region : string -> int option
(** [country_code_for_region "TN"] is [Some 216]. *)

val regions_for_country_code : int -> string list
(** The regions sharing a country code, main region first: [regions_for_country_code 44]
    is [["GB"; "GG"; "IM"; "JE"]]. *)

val main_region_for_country_code : int -> string option

val supported_regions : unit -> string list
(** Every region with metadata, sorted. *)

val supported_country_codes : unit -> int list

val number_type_to_string : number_type -> string
(** Such as ["fixed_line"] or ["toll_free"]. *)
