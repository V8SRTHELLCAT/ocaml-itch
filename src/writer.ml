(* Deliberately written against Stdlib, not Core, for its big-endian setters. *)

let set_u16 b i v = Bytes.set_uint16_be b i v
let set_u32 b i v = Bytes.set_int32_be b i (Int32.of_int v)

let set_u48 b i v =
  set_u16 b i (v lsr 32);
  set_u32 b (i + 2) (v land 0xFFFF_FFFF)
;;

let set_u64 b i v = Bytes.set_int64_be b i (Int64.of_int v)

let set_alpha b i n s =
  let len = String.length s in
  if len > n then invalid_arg (Printf.sprintf "ITCH field %S is longer than %d" s n);
  Bytes.fill b i n ' ';
  Bytes.blit_string s 0 b i len
;;

let encode ({ stock_locate; tracking_number; timestamp; body } : Message.t) =
  let typ, len =
    match body with
    | System_event _ -> 'S', 12
    | Stock_directory _ -> 'R', 39
    | Trading_action _ -> 'H', 25
    | Add_order { attribution = None; _ } -> 'A', 36
    | Add_order { attribution = Some _; _ } -> 'F', 40
    | Order_executed _ -> 'E', 31
    | Order_executed_with_price _ -> 'C', 36
    | Order_cancel _ -> 'X', 23
    | Order_delete _ -> 'D', 19
    | Order_replace _ -> 'U', 35
    | Trade _ -> 'P', 44
    | Cross_trade _ -> 'Q', 40
    | Broken_trade _ -> 'B', 19
    | Other { message_type; raw } -> message_type, Message.header_length + String.length raw
  in
  let b = Bytes.make len ' ' in
  Bytes.set b 0 typ;
  set_u16 b 1 stock_locate;
  set_u16 b 3 tracking_number;
  set_u48 b 5 timestamp;
  let o = Message.header_length in
  (match body with
   | System_event { event_code } -> Bytes.set b o event_code
   | Stock_directory { stock; market_category; financial_status; round_lot_size } ->
     set_alpha b o 8 stock;
     Bytes.set b (o + 8) market_category;
     Bytes.set b (o + 9) financial_status;
     set_u32 b (o + 10) round_lot_size;
     (* Fields we don't model, filled with plausible defaults: round lots only,
        issue classification, issue subtype, authenticity, short sale threshold,
        IPO flag, LULD tier, ETP flag, ETP leverage factor, inverse indicator. *)
     Bytes.blit_string "NCZ PNN1N" 0 b (o + 14) 9;
     set_u32 b (o + 23) 0;
     Bytes.set b (o + 27) 'N'
   | Trading_action { stock; trading_state; reason } ->
     set_alpha b o 8 stock;
     Bytes.set b (o + 8) trading_state;
     set_alpha b (o + 10) 4 reason
   | Add_order { order_ref; side; shares; stock; price; attribution } ->
     set_u64 b o order_ref;
     Bytes.set b (o + 8) (Side.to_char side);
     set_u32 b (o + 9) shares;
     set_alpha b (o + 13) 8 stock;
     set_u32 b (o + 21) price;
     Option.iter (set_alpha b (o + 25) 4) attribution
   | Order_executed { order_ref; executed_shares; match_number } ->
     set_u64 b o order_ref;
     set_u32 b (o + 8) executed_shares;
     set_u64 b (o + 12) match_number
   | Order_executed_with_price
       { order_ref; executed_shares; match_number; printable; price } ->
     set_u64 b o order_ref;
     set_u32 b (o + 8) executed_shares;
     set_u64 b (o + 12) match_number;
     Bytes.set b (o + 20) (if printable then 'Y' else 'N');
     set_u32 b (o + 21) price
   | Order_cancel { order_ref; cancelled_shares } ->
     set_u64 b o order_ref;
     set_u32 b (o + 8) cancelled_shares
   | Order_delete { order_ref } -> set_u64 b o order_ref
   | Order_replace { original_order_ref; new_order_ref; shares; price } ->
     set_u64 b o original_order_ref;
     set_u64 b (o + 8) new_order_ref;
     set_u32 b (o + 16) shares;
     set_u32 b (o + 20) price
   | Trade { order_ref; side; shares; stock; price; match_number } ->
     set_u64 b o order_ref;
     Bytes.set b (o + 8) (Side.to_char side);
     set_u32 b (o + 9) shares;
     set_alpha b (o + 13) 8 stock;
     set_u32 b (o + 21) price;
     set_u64 b (o + 25) match_number
   | Cross_trade { shares; stock; cross_price; match_number; cross_type } ->
     set_u64 b o shares;
     set_alpha b (o + 8) 8 stock;
     set_u32 b (o + 16) cross_price;
     set_u64 b (o + 20) match_number;
     Bytes.set b (o + 28) cross_type
   | Broken_trade { match_number } -> set_u64 b o match_number
   | Other { raw; _ } -> Bytes.blit_string raw 0 b o (String.length raw));
  b
;;

let output oc m =
  let b = encode m in
  let len = Bytes.length b in
  output_byte oc (len lsr 8);
  output_byte oc (len land 0xFF);
  output_bytes oc b
;;

let frame_all ms =
  let buf = Buffer.create 4096 in
  List.iter
    (fun m ->
      let b = encode m in
      Buffer.add_uint16_be buf (Bytes.length b);
      Buffer.add_bytes buf b)
    ms;
  Buffer.to_bytes buf
;;
