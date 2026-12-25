(* Metadata patterns, compiled on first use and cached. Patterns use the Java/Perl syntax of
   libphonenumber's metadata (groups, classes, \d and counted repeats), which Re.Perl reads. *)

let cache_full : (string, Re.re) Hashtbl.t = Hashtbl.create 1024
let cache_prefix : (string, Re.re) Hashtbl.t = Hashtbl.create 1024

let compiled cache build pattern =
  match Hashtbl.find_opt cache pattern with
  | Some re -> re
  | None ->
      let re = Re.compile (build (Re.Perl.re pattern)) in
      Hashtbl.add cache pattern re;
      re

(** Whether [pattern] matches the whole of [s]. An empty pattern matches nothing. *)
let full_match pattern s =
  pattern <> "" && Re.execp (compiled cache_full Re.whole_string pattern) s

(** The match of [pattern] at the start of [s], if any (Java's lookingAt). *)
let prefix_match pattern s =
  if pattern = "" then None
  else Re.exec_opt (compiled cache_prefix (fun r -> Re.seq [ Re.bos; r ]) pattern) s

let prefix_matches pattern s = Option.is_some (prefix_match pattern s)

(** The groups of the full match of [pattern] on [s]. *)
let full_groups pattern s =
  if pattern = "" then None else Re.exec_opt (compiled cache_full Re.whole_string pattern) s

(** Expands "$1", "$2"... in [template] with the groups of [g]; a group that did not take
    part in the match expands to nothing. *)
let expand template g =
  let b = Buffer.create (String.length template + 16) in
  let n = String.length template in
  let rec go i =
    if i >= n then ()
    else if template.[i] = '$' && i + 1 < n && template.[i + 1] >= '0' && template.[i + 1] <= '9' then (
      let k = Char.code template.[i + 1] - Char.code '0' in
      (match Re.Group.get_opt g k with Some s -> Buffer.add_string b s | None -> ());
      go (i + 2))
    else (
      Buffer.add_char b template.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents b
