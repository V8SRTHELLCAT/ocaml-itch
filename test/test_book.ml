open! Core
open Itch

let msg body = { Message.stock_locate = 1; tracking_number = 0; timestamp = 0; body }
let px = Price.of_string

let add order_ref side shares price =
  msg
    (Add_order
       { order_ref; side; shares; stock = "AAPL"; price = px price; attribution = None })
;;

let show book =
  print_endline (Book.ladder book ~locate:1 ~depth:5);
  print_s [%sexp (Book.stats book ~locate:1 : Book.Stats.t)];
  Book.invariant book
;;

let%expect_test "adds, executions, cancels, replaces and deletes" =
  let book = Book.create () in
  List.iter
    ~f:(Book.apply book)
    [ msg
        (Stock_directory
           { stock = "AAPL"; market_category = 'Q'; financial_status = 'N'; round_lot_size = 100 })
    ; add 1 Buy 100 "99.98"
    ; add 2 Buy 200 "99.99"
    ; add 3 Buy 300 "99.99"
    ; add 4 Sell 100 "100.01"
    ; add 5 Sell 500 "100.02"
    ];
  show book;
  [%expect {|
       bid qty        bid | ask        ask qty
           500    99.9900 | 100.0100   100
           100    99.9800 | 100.0200   500
    ((trades 0) (volume 0) (vwap ()) (last ()))
    |}];
  (* A buyer lifts the whole 100.01 offer. *)
  Book.apply book (msg (Order_executed { order_ref = 4; executed_shares = 100; match_number = 1 }));
  (* Order 3 cancels 100 of its 300. *)
  Book.apply book (msg (Order_cancel { order_ref = 3; cancelled_shares = 100 }));
  show book;
  [%expect {|
       bid qty        bid | ask        ask qty
           400    99.9900 | 100.0200   500
           100    99.9800 |
    ((trades 1) (volume 100) (vwap (100.0100)) (last (100.0100)))
    |}];
  (* Order 2 moves up to 100.00 for 250 shares, under a new reference. *)
  Book.apply
    book
    (msg
       (Order_replace
          { original_order_ref = 2; new_order_ref = 6; shares = 250; price = px "100.00" }));
  Book.apply book (msg (Order_delete { order_ref = 1 }));
  (* 50 shares of order 5 execute at a price different from its display price. *)
  Book.apply
    book
    (msg
       (Order_executed_with_price
          { order_ref = 5
          ; executed_shares = 50
          ; match_number = 2
          ; printable = true
          ; price = px "100.015"
          }));
  show book;
  printf "open orders: %d\n" (Book.open_orders book);
  [%expect {|
       bid qty        bid | ask        ask qty
           250   100.0000 | 100.0200   450
           200    99.9900 |
    ((trades 2) (volume 150) (vwap (100.0116)) (last (100.0150)))
    open orders: 3
    |}]
;;

let%expect_test "untracked symbols are ignored" =
  let book = Book.create ~symbols:[ "MSFT" ] () in
  List.iter
    ~f:(Book.apply book)
    [ msg
        (Stock_directory
           { stock = "AAPL"; market_category = 'Q'; financial_status = 'N'; round_lot_size = 100 })
    ; add 1 Buy 100 "99.98"
    ; msg (Order_delete { order_ref = 1 })
    ];
  print_s [%sexp (Book.tracked book : int list), (Book.open_orders book : int)];
  [%expect {| (() 0) |}]
;;

let synthetic ?seed ~n () =
  let ms = Queue.create () in
  Synthetic.generate ?seed ~symbols:[ "AAPL"; "MSFT"; "NVDA" ] ~n ~f:(Queue.enqueue ms) ();
  Queue.to_list ms
;;

let%expect_test "raw and decoded paths agree on a synthetic feed" =
  let ms = synthetic ~n:50_000 () in
  let decoded = Book.create () in
  List.iter ms ~f:(Book.apply decoded);
  let raw = Book.create () in
  Feed.iter_bytes (Writer.frame_all ms) ~f:(fun buf ~pos ~len:_ -> Book.apply_raw raw buf ~pos);
  Book.invariant decoded;
  Book.invariant raw;
  let summary book =
    List.map (Book.tracked book) ~f:(fun locate ->
      Book.symbol book ~locate, Book.stats book ~locate, Book.ladder book ~locate ~depth:10)
  in
  [%test_result: (string * Book.Stats.t * string) list]
    (summary raw)
    ~expect:(summary decoded);
  printf "%d messages, %d open orders\n\n" (Book.messages raw) (Book.open_orders raw);
  let locate = Option.value_exn (Book.locate_of_symbol raw "NVDA") in
  print_endline (Book.ladder raw ~locate ~depth:5);
  [%expect {|
    50012 messages, 4855 open orders

       bid qty        bid | ask        ask qty
        38,639   206.9900 | 207.0100   37,177
        36,620   206.9800 | 207.0200   38,781
        32,196   206.9700 | 207.0300   40,641
        32,052   206.9600 | 207.0400   41,054
        33,673   206.9500 | 207.0500   36,905
    |}]
;;

(* Everything observable about a book, at full depth. *)
let snapshot (type a) (module B : Book_intf.S with type t = a) (book : a) =
  ( B.open_orders book
  , B.messages book
  , List.map (B.tracked book) ~f:(fun locate ->
      ( B.symbol book ~locate
      , B.stats book ~locate
      , B.levels book ~locate Buy ~n:Int.max_value
      , B.levels book ~locate Sell ~n:Int.max_value )) )
;;

type snapshot =
  int * int * (string * Book.Stats.t * (Price.t * int) list * (Price.t * int) list) list
[@@deriving sexp_of, compare]

let%expect_test "matches the reference implementation" =
  List.iter [ 1; 2; 3; 4; 5 ] ~f:(fun seed ->
    let ms = synthetic ~seed ~n:30_000 () in
    let feed = Writer.frame_all ms in
    (* A tiny order table, so the run also exercises growth. *)
    let fast = Book.create ~expected_orders:1 () in
    Feed.iter_bytes feed ~f:(fun buf ~pos ~len:_ -> Book.apply_raw fast buf ~pos);
    let reference = Reference_book.create () in
    List.iter ms ~f:(Reference_book.apply reference);
    Book.invariant fast;
    Reference_book.invariant reference;
    [%test_result: snapshot]
      (snapshot (module Book) fast)
      ~expect:(snapshot (module Reference_book) reference));
  [%expect {| |}]
;;

let%expect_test "symbol filter matches the reference implementation" =
  let ms = synthetic ~n:20_000 () in
  let fast = Book.create ~symbols:[ "MSFT" ] () in
  let reference = Reference_book.create ~symbols:[ "MSFT" ] () in
  List.iter ms ~f:(fun m ->
    Book.apply fast m;
    Reference_book.apply reference m);
  Book.invariant fast;
  [%test_result: snapshot]
    (snapshot (module Book) fast)
    ~expect:(snapshot (module Reference_book) reference);
  print_s [%sexp (Book.tracked fast : int list)];
  [%expect {| (2) |}]
;;

let%expect_test "reset then replay gives the same book" =
  let feed = Writer.frame_all (synthetic ~seed:9 ~n:20_000 ()) in
  let run book = Feed.iter_bytes feed ~f:(fun buf ~pos ~len:_ -> Book.apply_raw book buf ~pos) in
  let book = Book.create () in
  run book;
  let first = snapshot (module Book) book in
  Book.reset book;
  print_s [%sexp (snapshot (module Book) book : snapshot)];
  run book;
  Book.invariant book;
  [%test_result: snapshot] (snapshot (module Book) book) ~expect:first;
  [%expect {|
    (0 0
     ((AAPL ((trades 0) (volume 0) (vwap ()) (last ())) () ())
      (MSFT ((trades 0) (volume 0) (vwap ()) (last ())) () ())
      (NVDA ((trades 0) (volume 0) (vwap ()) (last ())) () ())))
    |}]
;;
