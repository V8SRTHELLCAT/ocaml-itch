open! Core

let default_buf_size = 1 lsl 20

(* Calls [f] on every complete message in [buf.[pos .. stop)] and returns the offset
   of the first byte not consumed. *)
let rec consume buf ~f pos stop =
  if pos + 2 > stop
  then pos
  else (
    let len = Wire.u16 buf pos in
    if pos + 2 + len > stop
    then pos
    else (
      f buf ~pos:(pos + 2) ~len;
      consume buf ~f (pos + 2 + len) stop))
;;

let truncated ~trailing_bytes =
  raise_s [%message "ITCH feed ends in the middle of a message" (trailing_bytes : int)]
;;

let iter ?(buf_size = default_buf_size) ~read ~f () =
  let buf = Bytes.create buf_size in
  (* [buf.[0 .. stop)] holds bytes read but not yet consumed. *)
  let rec fill stop =
    let n = read buf ~pos:stop ~len:(buf_size - stop) in
    if n = 0
    then (if stop > 0 then truncated ~trailing_bytes:stop)
    else (
      let stop = stop + n in
      let pos = consume buf ~f 0 stop in
      let rest = stop - pos in
      if rest = buf_size
      then raise_s [%message "ITCH message larger than read buffer" (buf_size : int)];
      Bytes.blit ~src:buf ~src_pos:pos ~dst:buf ~dst_pos:0 ~len:rest;
      fill rest)
  in
  fill 0
;;

let iter_channel ?buf_size ic ~f =
  iter ?buf_size ~read:(fun buf ~pos ~len -> In_channel.input ic ~buf ~pos ~len) ~f ()
;;

let iter_bytes buf ~f =
  let stop = Bytes.length buf in
  let pos = consume buf ~f 0 stop in
  if pos <> stop then truncated ~trailing_bytes:(stop - pos)
;;
