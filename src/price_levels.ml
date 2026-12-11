open! Core

type t =
  { mutable keys : int array
  ; mutable shares : int array
  ; mutable len : int
  }

let create () = { keys = Array.create ~len:16 0; shares = Array.create ~len:16 0; len = 0 }
let length t = t.len

(* Index of the first element with key >= [key] in [lo, hi). *)
let rec lower_bound keys key lo hi =
  if lo >= hi
  then lo
  else (
    let mid = (lo + hi) lsr 1 in
    if keys.(mid) < key then lower_bound keys key (mid + 1) hi else lower_bound keys key lo mid)
;;

let grow t =
  let cap = 2 * Array.length t.keys in
  let keys = Array.create ~len:cap 0 in
  let shares = Array.create ~len:cap 0 in
  Array.blit ~src:t.keys ~src_pos:0 ~dst:keys ~dst_pos:0 ~len:t.len;
  Array.blit ~src:t.shares ~src_pos:0 ~dst:shares ~dst_pos:0 ~len:t.len;
  t.keys <- keys;
  t.shares <- shares
;;

let insert_at t i key shares =
  if t.len = Array.length t.keys then grow t;
  let n = t.len - i in
  Array.blit ~src:t.keys ~src_pos:i ~dst:t.keys ~dst_pos:(i + 1) ~len:n;
  Array.blit ~src:t.shares ~src_pos:i ~dst:t.shares ~dst_pos:(i + 1) ~len:n;
  t.keys.(i) <- key;
  t.shares.(i) <- shares;
  t.len <- t.len + 1
;;

let remove_at t i =
  let n = t.len - i - 1 in
  Array.blit ~src:t.keys ~src_pos:(i + 1) ~dst:t.keys ~dst_pos:i ~len:n;
  Array.blit ~src:t.shares ~src_pos:(i + 1) ~dst:t.shares ~dst_pos:i ~len:n;
  t.len <- t.len - 1
;;

let add t key delta =
  let i = lower_bound t.keys key 0 t.len in
  if i < t.len && t.keys.(i) = key
  then (
    let q = t.shares.(i) + delta in
    if q > 0
    then t.shares.(i) <- q
    else if q = 0
    then remove_at t i
    else raise_s [%message "price level went negative" (key : int) (q : int)])
  else if delta > 0
  then insert_at t i key delta
  else if delta < 0
  then raise_s [%message "reducing a missing price level" (key : int) (delta : int)]
;;

let nth_key t n = t.keys.(t.len - 1 - n)
let nth_shares t n = t.shares.(t.len - 1 - n)
let clear t = t.len <- 0

let iter t ~f =
  for i = 0 to t.len - 1 do
    f ~key:t.keys.(i) ~shares:t.shares.(i)
  done
;;
