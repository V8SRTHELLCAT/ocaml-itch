open! Core

(** Iterates over a NASDAQ ITCH binary file: a sequence of messages, each preceded by a
    2-byte big-endian length.

    [f buf ~pos ~len] is called once per message, with the message-type byte at
    [buf.[pos]]. [buf] is reused: copy anything you need to keep. *)

type callback := bytes -> pos:int -> len:int -> unit

(** [read buf ~pos ~len] fills up to [len] bytes and returns how many it read, 0 at end
    of input. Messages may straddle reads. Raises if the input ends mid-message. *)
val iter
  :  ?buf_size:int (** default 1 MiB *)
  -> read:(bytes -> pos:int -> len:int -> int)
  -> f:callback
  -> unit
  -> unit

val iter_channel : ?buf_size:int -> In_channel.t -> f:callback -> unit

(** For a feed that is already in memory. *)
val iter_bytes : bytes -> f:callback -> unit
