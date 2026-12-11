open! Core

(** The straightforward order book: a [Hashtbl] of orders and an immutable [Map] of
    price levels per side. Easy to convince yourself it is correct, which is its job:
    [Book] is tested against it. *)

type t

(** Track only [symbols] if given; otherwise every symbol in the feed. *)
val create : ?symbols:string list -> unit -> t

include Book_intf.S with type t := t
