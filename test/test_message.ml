open! Core
open Itch

let of_hex fields =
  let s = String.concat fields |> String.filter ~f:(Fn.non Char.is_whitespace) in
  Bytes.init (String.length s / 2) ~f:(fun i ->
    Char.of_int_exn (Int.of_string ("0x" ^ String.sub s ~pos:(2 * i) ~len:2)))
;;

let%expect_test "decode a hand-assembled Add Order" =
  let b =
    of_hex
      [ "41" (* type 'A' *)
      ; "00 01" (* stock locate *)
      ; "00 00" (* tracking number *)
      ; "1f 1a ce d9 f0 7b" (* timestamp: 09:30:00.000000123 *)
      ; "00 00 00 00 00 12 d6 87" (* order ref 1234567 *)
      ; "42" (* side 'B' *)
      ; "00 00 00 64" (* shares 100 *)
      ; "41 41 50 4c 20 20 20 20" (* "AAPL    " *)
      ; "00 1d 59 48" (* price 1923400 = $192.34 *)
      ]
  in
  print_s [%sexp (Message.of_bytes b ~pos:0 ~len:(Bytes.length b) : Message.t)];
  [%expect {|
    ((stock_locate 1) (tracking_number 0) (timestamp 09:30:00.000000123)
     (body
      (Add_order (order_ref 1234567) (side Buy) (shares 100) (stock AAPL)
       (price 192.3400) (attribution ()))))
    |}]
;;

let%expect_test "wrong length is rejected" =
  let b = of_hex [ "44 0001 0000 000000000000 0000000000000001" ] in
  print_s
    [%sexp
      (Or_error.try_with (fun () -> Message.of_bytes b ~pos:0 ~len:(Bytes.length b - 1))
       : Message.t Or_error.t)];
  [%expect {| (Error ("ITCH message has the wrong length" (typ D) (len 18) (expected 19))) |}]
;;

let%expect_test "every type has a name" =
  List.iter [ 'A'; 'E'; 'U'; 'Q'; 'h'; 'z' ] ~f:(fun c ->
    printf "%c  %s\n" c (Message.type_name c));
  [%expect {|
    A  Add Order
    E  Order Executed
    U  Order Replace
    Q  Cross Trade
    h  Operational Halt
    z  Unknown
    |}]
;;

(* Generators for messages that survive the wire format: unsigned fields within
   their widths, alphanumeric fields without trailing padding. *)
module Gen = struct
  open Quickcheck.Generator.Let_syntax

  let uint bits = Int.gen_uniform_incl 0 ((1 lsl bits) - 1)
  let u64 = Int.gen_uniform_incl 0 Int.max_value
  let char = Char.gen_print

  let alpha ~min ~max =
    let%bind len = Int.gen_uniform_incl min max in
    String.gen_with_length len Char.gen_uppercase
  ;;

  let stock = alpha ~min:1 ~max:8

  let body : Message.body Quickcheck.Generator.t =
    Quickcheck.Generator.union
      [ (let%map event_code = char in
         Message.System_event { event_code })
      ; (let%map stock
         and market_category = char
         and financial_status = char
         and round_lot_size = uint 32 in
         Message.Stock_directory
           { stock; market_category; financial_status; round_lot_size })
      ; (let%map stock
         and trading_state = char
         and reason = alpha ~min:0 ~max:4 in
         Message.Trading_action { stock; trading_state; reason })
      ; (let%map order_ref = u64
         and side = Side.quickcheck_generator
         and shares = uint 32
         and stock
         and price = uint 32
         and attribution = Option.quickcheck_generator (alpha ~min:1 ~max:4) in
         Message.Add_order { order_ref; side; shares; stock; price; attribution })
      ; (let%map order_ref = u64
         and executed_shares = uint 32
         and match_number = u64 in
         Message.Order_executed { order_ref; executed_shares; match_number })
      ; (let%map order_ref = u64
         and executed_shares = uint 32
         and match_number = u64
         and printable = Bool.quickcheck_generator
         and price = uint 32 in
         Message.Order_executed_with_price
           { order_ref; executed_shares; match_number; printable; price })
      ; (let%map order_ref = u64
         and cancelled_shares = uint 32 in
         Message.Order_cancel { order_ref; cancelled_shares })
      ; (let%map order_ref = u64 in
         Message.Order_delete { order_ref })
      ; (let%map original_order_ref = u64
         and new_order_ref = u64
         and shares = uint 32
         and price = uint 32 in
         Message.Order_replace { original_order_ref; new_order_ref; shares; price })
      ; (let%map order_ref = u64
         and side = Side.quickcheck_generator
         and shares = uint 32
         and stock
         and price = uint 32
         and match_number = u64 in
         Message.Trade { order_ref; side; shares; stock; price; match_number })
      ; (let%map shares = u64
         and stock
         and cross_price = uint 32
         and match_number = u64
         and cross_type = char in
         Message.Cross_trade { shares; stock; cross_price; match_number; cross_type })
      ; (let%map match_number = u64 in
         Message.Broken_trade { match_number })
      ; (let%map message_type =
           Quickcheck.Generator.of_list [ 'Y'; 'L'; 'V'; 'W'; 'K'; 'J'; 'h'; 'I'; 'N'; 'O' ]
         and raw =
           let%bind len = Int.gen_uniform_incl 0 40 in
           String.gen_with_length len Char.quickcheck_generator
         in
         Message.Other { message_type; raw })
      ]
  ;;

  let message =
    let%map stock_locate = uint 16
    and tracking_number = uint 16
    and timestamp = uint 48
    and body in
    { Message.stock_locate; tracking_number; timestamp; body }
  ;;
end

let%expect_test "decode (encode m) = m" =
  Quickcheck.test Gen.message ~trials:20_000 ~sexp_of:[%sexp_of: Message.t] ~f:(fun m ->
    let b = Writer.encode m in
    [%test_result: Message.t] (Message.of_bytes b ~pos:0 ~len:(Bytes.length b)) ~expect:m);
  [%expect {| |}]
;;

let%expect_test "timestamps parse and print" =
  List.iter [ "09:30:00"; "12:00:00.5"; "15:59:59.000000123" ] ~f:(fun s ->
    print_endline (Timestamp.to_string (Timestamp.of_string s)));
  print_s [%sexp (Or_error.try_with (fun () -> Timestamp.of_string "9:30") : int Or_error.t)];
  [%expect {|
    09:30:00.000000000
    12:00:00.500000000
    15:59:59.000000123
    (Error ("expected HH:MM:SS[.fraction]" 9:30))
    |}]
;;
