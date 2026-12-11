(** Encodes [Message.t] back to ITCH 5.0 wire format. Used to generate synthetic feeds
    and for round-trip tests. *)

(** The message bytes, without the 2-byte length prefix. *)
val encode : Message.t -> bytes

(** Writes the length prefix and the message. *)
val output : out_channel -> Message.t -> unit

(** Length-prefixed concatenation, as in a NASDAQ binary file. *)
val frame_all : Message.t list -> bytes
