open! Core

(* A decoded ITCH 5.0 message. Message types that matter for book building are
   modelled field by field; the rest are kept as raw bytes in [Other]. *)

type body =
  | System_event of { event_code : char }
  | Stock_directory of
      { stock : string
      ; market_category : char
      ; financial_status : char
      ; round_lot_size : int
      }
  | Trading_action of
      { stock : string
      ; trading_state : char
      ; reason : string
      }
  | Add_order of
      { order_ref : int
      ; side : Side.t
      ; shares : int
      ; stock : string
      ; price : Price.t
      ; attribution : string option (** [Some mpid] for type 'F' *)
      }
  | Order_executed of
      { order_ref : int
      ; executed_shares : int
      ; match_number : int
      }
  | Order_executed_with_price of
      { order_ref : int
      ; executed_shares : int
      ; match_number : int
      ; printable : bool
      ; price : Price.t
      }
  | Order_cancel of
      { order_ref : int
      ; cancelled_shares : int
      }
  | Order_delete of { order_ref : int }
  | Order_replace of
      { original_order_ref : int
      ; new_order_ref : int
      ; shares : int
      ; price : Price.t
      }
  | Trade of
      { order_ref : int
      ; side : Side.t
      ; shares : int
      ; stock : string
      ; price : Price.t
      ; match_number : int
      }
  | Cross_trade of
      { shares : int
      ; stock : string
      ; cross_price : Price.t
      ; match_number : int
      ; cross_type : char
      }
  | Broken_trade of { match_number : int }
  | Other of
      { message_type : char
      ; raw : string (** everything after the 11-byte header *)
      }
[@@deriving sexp_of, compare, equal]

type t =
  { stock_locate : int
  ; tracking_number : int
  ; timestamp : Timestamp.t
  ; body : body
  }
[@@deriving sexp_of, compare, equal]

let header_length = 11

let type_name = function
  | 'S' -> "System Event"
  | 'R' -> "Stock Directory"
  | 'H' -> "Stock Trading Action"
  | 'Y' -> "Reg SHO Restriction"
  | 'L' -> "Market Participant Position"
  | 'V' -> "MWCB Decline Level"
  | 'W' -> "MWCB Status"
  | 'K' -> "IPO Quoting Period Update"
  | 'J' -> "LULD Auction Collar"
  | 'h' -> "Operational Halt"
  | 'A' -> "Add Order"
  | 'F' -> "Add Order (MPID)"
  | 'E' -> "Order Executed"
  | 'C' -> "Order Executed With Price"
  | 'X' -> "Order Cancel"
  | 'D' -> "Order Delete"
  | 'U' -> "Order Replace"
  | 'P' -> "Trade (non-cross)"
  | 'Q' -> "Cross Trade"
  | 'B' -> "Broken Trade"
  | 'I' -> "NOII"
  | 'N' -> "Retail Price Improvement"
  | 'O' -> "Direct Listing Price Discovery"
  | _ -> "Unknown"
;;

(* [pos] is the offset of the message-type byte; [len] the message length from the
   2-byte frame prefix. *)
let of_bytes b ~pos ~len =
  let typ = Wire.char b pos in
  let check expected =
    if len <> expected
    then
      raise_s
        [%message "ITCH message has the wrong length" (typ : char) (len : int) (expected : int)]
  in
  let o = pos + header_length in
  let body =
    match typ with
    | 'S' ->
      check 12;
      System_event { event_code = Wire.char b o }
    | 'R' ->
      check 39;
      Stock_directory
        { stock = Wire.alpha b o 8
        ; market_category = Wire.char b (o + 8)
        ; financial_status = Wire.char b (o + 9)
        ; round_lot_size = Wire.u32 b (o + 10)
        }
    | 'H' ->
      check 25;
      Trading_action
        { stock = Wire.alpha b o 8
        ; trading_state = Wire.char b (o + 8)
        ; reason = Wire.alpha b (o + 10) 4
        }
    | 'A' | 'F' ->
      let with_mpid = Char.equal typ 'F' in
      check (if with_mpid then 40 else 36);
      Add_order
        { order_ref = Wire.u64 b o
        ; side = Side.of_char (Wire.char b (o + 8))
        ; shares = Wire.u32 b (o + 9)
        ; stock = Wire.alpha b (o + 13) 8
        ; price = Wire.u32 b (o + 21)
        ; attribution = (if with_mpid then Some (Wire.alpha b (o + 25) 4) else None)
        }
    | 'E' ->
      check 31;
      Order_executed
        { order_ref = Wire.u64 b o
        ; executed_shares = Wire.u32 b (o + 8)
        ; match_number = Wire.u64 b (o + 12)
        }
    | 'C' ->
      check 36;
      Order_executed_with_price
        { order_ref = Wire.u64 b o
        ; executed_shares = Wire.u32 b (o + 8)
        ; match_number = Wire.u64 b (o + 12)
        ; printable = Char.equal (Wire.char b (o + 20)) 'Y'
        ; price = Wire.u32 b (o + 21)
        }
    | 'X' ->
      check 23;
      Order_cancel { order_ref = Wire.u64 b o; cancelled_shares = Wire.u32 b (o + 8) }
    | 'D' ->
      check 19;
      Order_delete { order_ref = Wire.u64 b o }
    | 'U' ->
      check 35;
      Order_replace
        { original_order_ref = Wire.u64 b o
        ; new_order_ref = Wire.u64 b (o + 8)
        ; shares = Wire.u32 b (o + 16)
        ; price = Wire.u32 b (o + 20)
        }
    | 'P' ->
      check 44;
      Trade
        { order_ref = Wire.u64 b o
        ; side = Side.of_char (Wire.char b (o + 8))
        ; shares = Wire.u32 b (o + 9)
        ; stock = Wire.alpha b (o + 13) 8
        ; price = Wire.u32 b (o + 21)
        ; match_number = Wire.u64 b (o + 25)
        }
    | 'Q' ->
      check 40;
      Cross_trade
        { shares = Wire.u64 b o
        ; stock = Wire.alpha b (o + 8) 8
        ; cross_price = Wire.u32 b (o + 16)
        ; match_number = Wire.u64 b (o + 20)
        ; cross_type = Wire.char b (o + 28)
        }
    | 'B' ->
      check 19;
      Broken_trade { match_number = Wire.u64 b o }
    | message_type ->
      if len < header_length
      then raise_s [%message "ITCH message shorter than header" (typ : char) (len : int)];
      Other { message_type; raw = Stdlib.Bytes.sub_string b o (len - header_length) }
  in
  { stock_locate = Wire.u16 b (pos + 1)
  ; tracking_number = Wire.u16 b (pos + 3)
  ; timestamp = Wire.u48 b (pos + 5)
  ; body
  }
;;
