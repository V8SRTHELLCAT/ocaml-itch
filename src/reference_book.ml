open! Core

type order =
  { locate : int
  ; side : Side.t
  ; price : Price.t
  ; mutable shares : int
  }

type symbol_book =
  { mutable symbol : string
  ; mutable bids : int Map.M(Int).t (* price -> total shares *)
  ; mutable asks : int Map.M(Int).t
  ; mutable trades : int
  ; mutable volume : int
  ; mutable notional : int (* sum of price * shares, in ITCH price units *)
  ; mutable last : int (* -1 until the first trade, to avoid allocating options *)
  }

type t =
  { orders : (int, order) Hashtbl.t
  ; books : symbol_book option array (* indexed by stock locate *)
  ; only : String.Set.t option
  ; mutable messages : int
  }

let create ?symbols () =
  { orders = Hashtbl.create (module Int)
  ; books = Array.create ~len:65_536 None
  ; only = Option.map symbols ~f:String.Set.of_list
  ; messages = 0
  }
;;

let new_book symbol =
  { symbol
  ; bids = Map.empty (module Int)
  ; asks = Map.empty (module Int)
  ; trades = 0
  ; volume = 0
  ; notional = 0
  ; last = -1
  }
;;

let on_directory t ~locate ~symbol =
  let wanted =
    match t.only with
    | None -> true
    | Some set -> Set.mem set symbol
  in
  if wanted
  then (
    match t.books.(locate) with
    | Some book -> book.symbol <- symbol
    | None -> t.books.(locate) <- Some (new_book symbol))
;;

(* When tracking everything, a book is created on the first add even if the feed had
   no Stock Directory message for that locate. *)
let book_for_add t locate =
  match t.books.(locate) with
  | Some _ as book -> book
  | None ->
    (match t.only with
     | Some _ -> None
     | None ->
       let book = Some (new_book "") in
       t.books.(locate) <- book;
       book)
;;

let change_level book (side : Side.t) price delta =
  let f = function
    | None when delta > 0 -> Some delta
    | None -> raise_s [%message "reducing a missing price level" (price : Price.t)]
    | Some q ->
      let q = q + delta in
      if q > 0
      then Some q
      else if q = 0
      then None
      else raise_s [%message "price level went negative" (price : Price.t) (q : int)]
  in
  match side with
  | Buy -> book.bids <- Map.change book.bids price ~f
  | Sell -> book.asks <- Map.change book.asks price ~f
;;

let insert t book ~locate ~order_ref ~side ~shares ~price =
  if shares > 0
  then (
    Hashtbl.add_exn t.orders ~key:order_ref ~data:{ locate; side; price; shares };
    change_level book side price shares)
;;

let add t ~locate ~order_ref ~side ~shares ~price =
  match book_for_add t locate with
  | None -> ()
  | Some book -> insert t book ~locate ~order_ref ~side ~shares ~price
;;

let reduce t book ~order_ref ~by =
  let o = Hashtbl.find_exn t.orders order_ref in
  if by > o.shares
  then
    raise_s
      [%message
        "reduction exceeds open shares" (order_ref : int) (by : int) ~open_:(o.shares : int)];
  o.shares <- o.shares - by;
  change_level book o.side o.price (-by);
  if o.shares = 0 then Hashtbl.remove t.orders order_ref;
  o
;;

let record_trade book ~price ~shares =
  book.trades <- book.trades + 1;
  book.volume <- book.volume + shares;
  book.notional <- book.notional + (price * shares);
  book.last <- price
;;

let execute t book ~order_ref ~shares =
  let o = reduce t book ~order_ref ~by:shares in
  record_trade book ~price:o.price ~shares
;;

(* Non-printable executions are excluded from volume, as the spec asks, so they are
   not double counted with the cross that prints them. *)
let execute_with_price t book ~order_ref ~shares ~printable ~price =
  ignore (reduce t book ~order_ref ~by:shares : order);
  if printable then record_trade book ~price ~shares
;;

let cancel t book ~order_ref ~shares = ignore (reduce t book ~order_ref ~by:shares : order)

let delete t book ~order_ref =
  let o = Hashtbl.find_exn t.orders order_ref in
  ignore (reduce t book ~order_ref ~by:o.shares : order)
;;

(* A replace cancels the original order and adds a new one on the same side, losing
   time priority. *)
let replace t book ~locate ~original_order_ref ~new_order_ref ~shares ~price =
  let o = Hashtbl.find_exn t.orders original_order_ref in
  let side = o.side in
  ignore (reduce t book ~order_ref:original_order_ref ~by:o.shares : order);
  insert t book ~locate ~order_ref:new_order_ref ~side ~shares ~price
;;

let apply_raw t b ~pos =
  t.messages <- t.messages + 1;
  let locate = Wire.u16 b (pos + 1) in
  let o = pos + Message.header_length in
  match Wire.char b pos with
  | 'R' -> on_directory t ~locate ~symbol:(Wire.alpha b o 8)
  | 'A' | 'F' ->
    add
      t
      ~locate
      ~order_ref:(Wire.u64 b o)
      ~side:(Side.of_char (Wire.char b (o + 8)))
      ~shares:(Wire.u32 b (o + 9))
      ~price:(Wire.u32 b (o + 21))
  | ('E' | 'C' | 'X' | 'D' | 'U' | 'P' | 'Q') as typ ->
    (match t.books.(locate) with
     | None -> ()
     | Some book ->
       (match typ with
        | 'E' -> execute t book ~order_ref:(Wire.u64 b o) ~shares:(Wire.u32 b (o + 8))
        | 'C' ->
          execute_with_price
            t
            book
            ~order_ref:(Wire.u64 b o)
            ~shares:(Wire.u32 b (o + 8))
            ~printable:(Char.equal (Wire.char b (o + 20)) 'Y')
            ~price:(Wire.u32 b (o + 21))
        | 'X' -> cancel t book ~order_ref:(Wire.u64 b o) ~shares:(Wire.u32 b (o + 8))
        | 'D' -> delete t book ~order_ref:(Wire.u64 b o)
        | 'U' ->
          replace
            t
            book
            ~locate
            ~original_order_ref:(Wire.u64 b o)
            ~new_order_ref:(Wire.u64 b (o + 8))
            ~shares:(Wire.u32 b (o + 16))
            ~price:(Wire.u32 b (o + 20))
        | 'P' -> record_trade book ~price:(Wire.u32 b (o + 21)) ~shares:(Wire.u32 b (o + 9))
        | 'Q' ->
          let shares = Wire.u64 b o in
          if shares > 0 then record_trade book ~price:(Wire.u32 b (o + 16)) ~shares
        | _ -> assert false))
  | _ -> ()
;;

let apply t (m : Message.t) =
  t.messages <- t.messages + 1;
  let locate = m.stock_locate in
  match m.body with
  | Stock_directory { stock; _ } -> on_directory t ~locate ~symbol:stock
  | Add_order { order_ref; side; shares; price; _ } ->
    add t ~locate ~order_ref ~side ~shares ~price
  | body ->
    (match t.books.(locate) with
     | None -> ()
     | Some book ->
       (match body with
        | Order_executed { order_ref; executed_shares; _ } ->
          execute t book ~order_ref ~shares:executed_shares
        | Order_executed_with_price { order_ref; executed_shares; printable; price; _ } ->
          execute_with_price t book ~order_ref ~shares:executed_shares ~printable ~price
        | Order_cancel { order_ref; cancelled_shares } ->
          cancel t book ~order_ref ~shares:cancelled_shares
        | Order_delete { order_ref } -> delete t book ~order_ref
        | Order_replace { original_order_ref; new_order_ref; shares; price } ->
          replace t book ~locate ~original_order_ref ~new_order_ref ~shares ~price
        | Trade { shares; price; _ } -> record_trade book ~price ~shares
        | Cross_trade { shares; cross_price; _ } ->
          if shares > 0 then record_trade book ~price:cross_price ~shares
        | System_event _
        | Stock_directory _
        | Trading_action _
        | Add_order _
        | Broken_trade _
        | Other _ -> ()))
;;

let tracked t =
  Array.filter_mapi t.books ~f:(fun locate book -> Option.map book ~f:(fun _ -> locate))
  |> Array.to_list
;;

let symbol t ~locate =
  match t.books.(locate) with
  | Some { symbol; _ } when not (String.is_empty symbol) -> symbol
  | _ -> sprintf "locate:%d" locate
;;

let locate_of_symbol t sym =
  Array.find_mapi t.books ~f:(fun locate book ->
    match book with
    | Some { symbol; _ } when String.equal symbol sym -> Some locate
    | _ -> None)
;;

let levels t ~locate (side : Side.t) ~n =
  match t.books.(locate) with
  | None -> []
  | Some book ->
    let seq =
      match side with
      | Buy -> Map.to_sequence book.bids ~order:`Decreasing_key
      | Sell -> Map.to_sequence book.asks ~order:`Increasing_key
    in
    Sequence.to_list (Sequence.take seq n)
;;

let best_bid t ~locate = List.hd (levels t ~locate Buy ~n:1)
let best_ask t ~locate = List.hd (levels t ~locate Sell ~n:1)

module Stats = Book_intf.Stats

let stats t ~locate : Stats.t =
  match t.books.(locate) with
  | None -> { trades = 0; volume = 0; vwap = None; last = None }
  | Some book ->
    { trades = book.trades
    ; volume = book.volume
    ; vwap = (if book.volume = 0 then None else Some (book.notional / book.volume))
    ; last = (if book.last < 0 then None else Some book.last)
    }
;;

let ladder t ~locate ~depth =
  Ladder.render ~bids:(levels t ~locate Buy ~n:depth) ~asks:(levels t ~locate Sell ~n:depth)
;;

let open_orders t = Hashtbl.length t.orders
let messages t = t.messages

let invariant t =
  let from_orders = Hashtbl.Poly.create () in
  Hashtbl.iteri t.orders ~f:(fun ~key:order_ref ~data:o ->
    if o.shares <= 0 then raise_s [%message "open order with no shares" (order_ref : int)];
    Hashtbl.update from_orders (o.locate, o.side, o.price) ~f:(fun q ->
      Option.value q ~default:0 + o.shares));
  let num_levels = ref 0 in
  Array.iteri t.books ~f:(fun locate book ->
    Option.iter book ~f:(fun book ->
      let check side levels =
        Map.iteri levels ~f:(fun ~key:price ~data:shares ->
          incr num_levels;
          let from_orders = Hashtbl.find from_orders (locate, side, price) in
          if not ([%equal: int option] from_orders (Some shares))
          then
            raise_s
              [%message
                "price level disagrees with its orders"
                  (locate : int)
                  (side : Side.t)
                  (price : Price.t)
                  (shares : int)
                  (from_orders : int option)])
      in
      check Side.Buy book.bids;
      check Sell book.asks));
  if !num_levels <> Hashtbl.length from_orders
  then
    raise_s
      [%message
        "orders on price levels missing from the book"
          ~levels_in_book:(!num_levels : int)
          ~levels_from_orders:(Hashtbl.length from_orders : int)]
;;
