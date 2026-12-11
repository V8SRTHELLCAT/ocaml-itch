open! Core

module Stats = struct
  type t =
    { trades : int
    ; volume : int
    ; vwap : Price.t option
    ; last : Price.t option
    }
  [@@deriving sexp_of, compare]
end

(** What every order book implementation offers once created. *)
module type S = sig
  type t

  (** Apply the message whose type byte is at [pos], reading fields straight out of
      the buffer without building a [Message.t]. *)
  val apply_raw : t -> bytes -> pos:int -> unit

  (** Same as [apply_raw], for an already-decoded message. *)
  val apply : t -> Message.t -> unit

  (** Stock locates being tracked, in increasing order. *)
  val tracked : t -> int list

  val symbol : t -> locate:int -> string
  val locate_of_symbol : t -> string -> int option

  (** Up to [n] [(price, shares)] levels, best first. *)
  val levels : t -> locate:int -> Side.t -> n:int -> (Price.t * int) list

  val best_bid : t -> locate:int -> (Price.t * int) option
  val best_ask : t -> locate:int -> (Price.t * int) option

  (** Printable executions, non-cross trades and crosses seen for the symbol. *)
  val stats : t -> locate:int -> Stats.t

  (** A depth ladder: bids on the left, asks on the right. *)
  val ladder : t -> locate:int -> depth:int -> string

  val open_orders : t -> int
  val messages : t -> int

  (** Raises unless every price level equals the sum of its open orders. *)
  val invariant : t -> unit
end
