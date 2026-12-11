open! Core
open Itch

let messages () =
  let ms = Queue.create () in
  Synthetic.generate ~seed:7 ~symbols:[ "AAPL"; "MSFT" ] ~n:2_000 ~f:(Queue.enqueue ms) ();
  Queue.to_list ms
;;

(* A reader that hands out the input in random short chunks, so messages straddle
   reads and the buffer boundary. *)
let chunked_reader data =
  let st = Random.State.make [| 0 |] in
  let pos = ref 0 in
  fun buf ~pos:dst_pos ~len ->
    let n = Int.min len (Int.min (Bytes.length data - !pos) (1 + Random.State.int st 37)) in
    Bytes.blit ~src:data ~src_pos:!pos ~dst:buf ~dst_pos ~len:n;
    pos := !pos + n;
    n
;;

let decode_all ?buf_size data =
  let out = Queue.create () in
  Feed.iter ?buf_size ~read:(chunked_reader data) () ~f:(fun buf ~pos ~len ->
    Queue.enqueue out (Message.of_bytes buf ~pos ~len));
  Queue.to_list out
;;

let%expect_test "messages split across short reads and a small buffer" =
  let ms = messages () in
  let data = Writer.frame_all ms in
  [%test_result: Message.t list] (decode_all ~buf_size:64 data) ~expect:ms;
  printf "%d messages, %d bytes\n" (List.length ms) (Bytes.length data);
  [%expect {| 2010 messages, 62911 bytes |}]
;;

let%expect_test "truncated input is an error" =
  let data = Writer.frame_all (messages ()) in
  let data = Bytes.sub data ~pos:0 ~len:(Bytes.length data - 3) in
  print_s
    [%sexp (Or_error.try_with (fun () -> decode_all data) : Message.t list Or_error.t)];
  [%expect {| (Error ("ITCH feed ends in the middle of a message" (trailing_bytes 11))) |}];
  print_s
    [%sexp
      (Or_error.try_with (fun () -> Feed.iter_bytes data ~f:(fun _ ~pos:_ ~len:_ -> ()))
       : unit Or_error.t)];
  [%expect {| (Error ("ITCH feed ends in the middle of a message" (trailing_bytes 11))) |}]
;;
