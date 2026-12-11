open! Core

(* ITCH prices are unsigned integers with four implied decimal places, so
   [1_923_400] is $192.34. *)
type t = int [@@deriving compare, equal]

let scale = 10_000
let to_string t = sprintf "%d.%04d" (t / scale) (t mod scale)
let sexp_of_t t = Sexp.Atom (to_string t)

let of_string s =
  match String.lsplit2 s ~on:'.' with
  | None -> Int.of_string s * scale
  | Some (whole, frac) ->
    let n = String.length frac in
    if n > 4 then raise_s [%message "Price.of_string: more than 4 decimals" s];
    (Int.of_string whole * scale) + Int.of_string (frac ^ String.make (4 - n) '0')
;;
