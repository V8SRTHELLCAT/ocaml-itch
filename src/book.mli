open! Core

(** Rebuilds per-symbol, price-level order books from ITCH 5.0 order messages,
    without allocating on the hot path.

    Orders live in an {!Order_table} (open addressing, parallel int arrays) and each
    side of each book is a {!Price_levels} (sorted int arrays, best level last). Once
    the tables have grown to fit the feed, [apply_raw] allocates nothing per message,
    except for the symbol string of Stock Directory messages. *)

module Stats = Book_intf.Stats

type t

(** Track only [symbols] if given (they must appear in Stock Directory messages);
    otherwise track every symbol in the feed. [expected_orders] presizes the order
    table, which grows past it. *)
val create : ?symbols:string list -> ?expected_orders:int -> unit -> t

(** Forgets all orders, levels and trades but keeps the symbols and all allocated
    storage, so replaying a feed of the same size allocates nothing. *)
val reset : t -> unit

include Book_intf.S with type t := t
