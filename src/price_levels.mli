(** One side of one symbol's book: total shares per price level, as two parallel
    [int array]s sorted by key, best level last.

    Keys are prices for bids and negated prices for asks, so for both sides the best
    level has the largest key and sits at the end of the array, where most activity
    happens and inserts and removes shift the fewest elements. Updates never allocate
    except when the arrays grow. *)

type t

val create : unit -> t
val length : t -> int

(** Adds [delta] shares (which may be negative) at [key], creating or removing the
    level as needed. Raises if a level would go negative or a missing level is
    reduced. *)
val add : t -> int -> int -> unit

(** [nth_key t 0] is the best level's key. *)
val nth_key : t -> int -> int

val nth_shares : t -> int -> int
val clear : t -> unit
val iter : t -> f:(key:int -> shares:int -> unit) -> unit
