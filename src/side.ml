open! Core

type t =
  | Buy
  | Sell
[@@deriving sexp, compare, equal, quickcheck]

let of_char = function
  | 'B' -> Buy
  | 'S' -> Sell
  | c -> raise_s [%message "invalid ITCH side indicator" (c : char)]
;;

let to_char = function
  | Buy -> 'B'
  | Sell -> 'S'
;;
