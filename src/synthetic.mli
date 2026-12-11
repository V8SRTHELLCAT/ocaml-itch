(** Generates a plausible ITCH 5.0 session: directory and trading-state messages, then
    [n] random adds, cancels, executions, replaces, deletes and hidden trades around a
    fixed mid price per symbol. Bids always sit below the mid and asks above, so books
    never cross. Deterministic for a given [seed].

    It exercises the message semantics, not real market microstructure: executions
    hit random resting orders, not just the top of the book. *)

val generate
  :  ?seed:int
  -> symbols:string list
  -> n:int
  -> f:(Message.t -> unit)
  -> unit
  -> unit
