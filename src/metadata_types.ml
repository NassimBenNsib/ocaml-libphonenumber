(* The numbering plan of one territory, as read from Google's PhoneNumberMetadata.xml.
   Regular expressions are kept as strings and compiled on first use. *)

type desc = {
  pattern : string;  (** nationalNumberPattern, whitespace removed *)
  lengths : int list;  (** possible national lengths, sorted *)
  local_lengths : int list;  (** lengths only diallable locally, sorted *)
  example : string option;
}

type number_format = {
  pattern : string;
  format : string;  (** with $1, $2... *)
  leading_digits : string option;  (** the last (most precise) leadingDigits pattern *)
  national_prefix_rule : string option;  (** $NP and $FG already replaced: e.g. "0$1" *)
}

type territory = {
  id : string;
  country_code : int;
  main_country : bool;
  leading_digits : string option;
  international_prefix : string option;
  national_prefix : string option;
  national_prefix_for_parsing : string option;
  national_prefix_transform_rule : string option;
  preferred_extn_prefix : string option;
  general : desc;
  fixed_line : desc option;
  mobile : desc option;
  pager : desc option;
  toll_free : desc option;
  premium_rate : desc option;
  shared_cost : desc option;
  personal_number : desc option;
  voip : desc option;
  uan : desc option;
  voicemail : desc option;
  same_mobile_and_fixed_line_pattern : bool;
  formats : number_format list;
  intl_formats : number_format list;
}
