open! Core

let empty = -1

type t =
  { mutable keys : int array
  ; mutable meta : int array (* (locate lsl 1) lor side bit *)
  ; mutable prices : int array
  ; mutable shares : int array
  ; mutable mask : int
  ; mutable shift : int (* 63 - log2 (number of slots) *)
  ; mutable length : int
  }

(* Fibonacci hashing: order references arrive nearly sequentially, and multiplying
   by an odd constant near 2^63 / golden ratio spreads them across the high bits. *)
let[@inline] home t key = (key * 0x4F1B_BCDC_BFA5_3E0B) lsr t.shift

let[@inline] side_bit (side : Side.t) =
  match side with
  | Buy -> 0
  | Sell -> 1
;;

let make_storage slots =
  let bits = Int.ceil_log2 slots in
  { keys = Array.create ~len:slots empty
  ; meta = Array.create ~len:slots 0
  ; prices = Array.create ~len:slots 0
  ; shares = Array.create ~len:slots 0
  ; mask = slots - 1
  ; shift = 63 - bits
  ; length = 0
  }
;;

let create ?(capacity = 1024) () = make_storage (Int.ceil_pow2 (Int.max 16 (2 * capacity)))
let length t = t.length

(* Top-level recursive functions rather than local closures, so probing never
   allocates. *)
let rec probe_find keys mask key i =
  let k = keys.(i) in
  if k = key then i else if k = empty then -1 else probe_find keys mask key ((i + 1) land mask)
;;

let find t key = if key < 0 then -1 else probe_find t.keys t.mask key (home t key)

let rec probe_insert keys mask key i =
  let k = keys.(i) in
  if k = empty
  then i
  else if k = key
  then raise_s [%message "duplicate order reference" ~order_ref:(key : int)]
  else probe_insert keys mask key ((i + 1) land mask)
;;

let write t i ~key ~meta ~price ~shares =
  t.keys.(i) <- key;
  t.meta.(i) <- meta;
  t.prices.(i) <- price;
  t.shares.(i) <- shares
;;

let insert_raw t ~key ~meta ~price ~shares =
  let i = probe_insert t.keys t.mask key (home t key) in
  write t i ~key ~meta ~price ~shares;
  t.length <- t.length + 1
;;

let grow t =
  let old = { t with length = 0 } in
  let bigger = make_storage (2 * Array.length t.keys) in
  t.keys <- bigger.keys;
  t.meta <- bigger.meta;
  t.prices <- bigger.prices;
  t.shares <- bigger.shares;
  t.mask <- bigger.mask;
  t.shift <- bigger.shift;
  t.length <- 0;
  Array.iteri old.keys ~f:(fun i key ->
    if key <> empty
    then
      insert_raw t ~key ~meta:old.meta.(i) ~price:old.prices.(i) ~shares:old.shares.(i))
;;

let add_exn t ~order_ref ~locate ~side ~price ~shares =
  if order_ref < 0 then raise_s [%message "negative order reference" (order_ref : int)];
  if 2 * (t.length + 1) > Array.length t.keys then grow t;
  insert_raw t ~key:order_ref ~meta:((locate lsl 1) lor side_bit side) ~price ~shares
;;

let[@inline] order_ref t i = t.keys.(i)
let[@inline] locate t i = t.meta.(i) lsr 1
let[@inline] side t i : Side.t = if t.meta.(i) land 1 = 0 then Buy else Sell
let[@inline] price t i = t.prices.(i)
let[@inline] shares t i = t.shares.(i)
let[@inline] set_shares t i n = t.shares.(i) <- n

(* Backward-shift deletion. [hole] is empty; walk forward from it and pull back any
   entry whose probe sequence passes through the hole, until an empty slot. *)
let rec shift_back t hole j =
  let j = (j + 1) land t.mask in
  let key = t.keys.(j) in
  if key = empty
  then t.keys.(hole) <- empty
  else (
    let h = home t key in
    (* The entry at [j] must stay put if its home lies cyclically in (hole, j]. *)
    let stays = if hole <= j then hole < h && h <= j else hole < h || h <= j in
    if stays
    then shift_back t hole j
    else (
      write t hole ~key ~meta:t.meta.(j) ~price:t.prices.(j) ~shares:t.shares.(j);
      shift_back t j j))
;;

let remove_slot t i =
  shift_back t i i;
  t.length <- t.length - 1
;;

let clear t =
  Array.fill t.keys ~pos:0 ~len:(Array.length t.keys) empty;
  t.length <- 0
;;

let iter t ~f =
  Array.iteri t.keys ~f:(fun i key ->
    if key <> empty
    then f ~order_ref:key ~locate:(locate t i) ~side:(side t i) ~price:t.prices.(i) ~shares:t.shares.(i))
;;

let invariant t =
  let count = ref 0 in
  Array.iteri t.keys ~f:(fun i key ->
    if key <> empty
    then (
      incr count;
      let rec walk j =
        if j <> i
        then (
          if t.keys.(j) = empty
          then raise_s [%message "entry unreachable from its home slot" (key : int) (i : int)];
          walk ((j + 1) land t.mask))
      in
      walk (home t key)));
  if !count <> t.length
  then raise_s [%message "wrong length" ~length:(t.length : int) ~entries:(!count : int)]
;;
