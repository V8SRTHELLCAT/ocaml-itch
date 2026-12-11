open! Core
open Core_bench
open Itch

let add_order =
  Writer.encode
    { stock_locate = 1
    ; tracking_number = 0
    ; timestamp = 34_200_000_000_000
    ; body =
        Add_order
          { order_ref = 1234567
          ; side = Buy
          ; shares = 100
          ; stock = "AAPL"
          ; price = 1_923_400
          ; attribution = None
          }
    }
;;

let feed =
  let ms = Queue.create () in
  Synthetic.generate ~symbols:[ "AAPL"; "MSFT"; "NVDA"; "AMZN"; "GOOGL" ] ~n:10_000
    ~f:(Queue.enqueue ms) ();
  Writer.frame_all (Queue.to_list ms)
;;

let () =
  Command_unix.run
    (Bench.make_command
       [ Bench.Test.create ~name:"Message.of_bytes Add_order" (fun () ->
           Sys.opaque_identity (Message.of_bytes add_order ~pos:0 ~len:36))
       ; Bench.Test.create ~name:"raw field reads Add_order" (fun () ->
           Sys.opaque_identity
             (Wire.u16 add_order 1
              + Wire.u48 add_order 5
              + Wire.u64 add_order 11
              + Wire.u32 add_order 20
              + Wire.u32 add_order 32))
       ; Bench.Test.create ~name:"frame scan 10k msgs" (fun () ->
           let n = ref 0 in
           Feed.iter_bytes feed ~f:(fun _ ~pos:_ ~len:_ -> incr n);
           Sys.opaque_identity !n)
       ; Bench.Test.create ~name:"Reference_book 10k msgs" (fun () ->
           let book = Reference_book.create () in
           Feed.iter_bytes feed ~f:(fun buf ~pos ~len:_ ->
             Reference_book.apply_raw book buf ~pos);
           Sys.opaque_identity book)
       ; (let book = Book.create () in
          Bench.Test.create ~name:"Book 10k msgs (warm, reset)" (fun () ->
            Book.reset book;
            Feed.iter_bytes feed ~f:(fun buf ~pos ~len:_ -> Book.apply_raw book buf ~pos);
            Sys.opaque_identity book))
       ])
;;
