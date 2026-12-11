open! Core

(* Nanoseconds since midnight, as carried in every ITCH message header. *)
type t = int [@@deriving compare, equal]

let to_string t =
  let secs = t / 1_000_000_000 in
  sprintf
    "%02d:%02d:%02d.%09d"
    (secs / 3600)
    (secs / 60 mod 60)
    (secs mod 60)
    (t mod 1_000_000_000)
;;

let sexp_of_t t = Sexp.Atom (to_string t)

(* Parses [HH:MM:SS] with an optional fraction of up to 9 digits. *)
let of_string s =
  let fail () = raise_s [%message "expected HH:MM:SS[.fraction]" s] in
  match String.split s ~on:':' with
  | [ h; m; sec ] ->
    let whole, frac =
      match String.lsplit2 sec ~on:'.' with
      | None -> sec, ""
      | Some (whole, frac) -> whole, frac
    in
    let n = String.length frac in
    if n > 9 then fail ();
    let num x = try Int.of_string x with _ -> fail () in
    ((((num h * 60) + num m) * 60) + num whole) * 1_000_000_000
    + if n = 0 then 0 else num (frac ^ String.make (9 - n) '0')
  | _ -> fail ()
;;
