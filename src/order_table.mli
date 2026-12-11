open! Core

(** A hash table from order reference to (locate, side, price, shares), laid out as
    parallel [int array]s and using open addressing with linear probing.

    Lookups, updates and removals never allocate. Inserts allocate only when the
    table grows, which it does at a load factor of 1/2. Removal uses backward-shift
    deletion, so there are no tombstones and probe sequences stay short.

    Operations work on slots. A slot is valid until the next [add_exn] or
    [remove_slot], either of which may move entries. *)

type t

(** [capacity] is the number of orders expected; the table grows past it. *)
val create : ?capacity:int -> unit -> t

val length : t -> int

(** Raises if the reference is negative or already present. *)
val add_exn
  :  t
  -> order_ref:int
  -> locate:int
  -> side:Side.t
  -> price:int
  -> shares:int
  -> unit

(** The slot holding [order_ref], or -1. *)
val find : t -> int -> int

val order_ref : t -> int -> int
val locate : t -> int -> int
val side : t -> int -> Side.t
val price : t -> int -> int
val shares : t -> int -> int
val set_shares : t -> int -> int -> unit
val remove_slot : t -> int -> unit

(** Empties the table, keeping its storage. *)
val clear : t -> unit

val iter
  :  t
  -> f:(order_ref:int -> locate:int -> side:Side.t -> price:int -> shares:int -> unit)
  -> unit

(** Raises unless every entry is reachable from its home slot and [length] is right. *)
val invariant : t -> unit
