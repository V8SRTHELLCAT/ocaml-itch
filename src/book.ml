open! Core
module Stats = Book_intf.Stats

type symbol_book =
  { mutable symbol : string
  ; bids : Price_levels.t (* keyed by price *)
  ; asks : Price_levels.t (* keyed by -price, so the best ask has the largest key *)
  ; mutable trades : int
  ; mutable volume : int
  ; mutable notional : int (* sum of price * shares, in ITCH price units *)
  ; mutable last : int (* -1 until the first trade *)
  }

type t =
  { orders : Order_table.t
  ; books : symbol_book option array (* indexed by stock locate *)
  ; only : String.Set.t option
  ; mutable messages : int
  }

let create ?symbols ?(expected_orders = 1024) () =
  { orders = Order_table.create ~capacity:expected_orders ()
  ; books = Array.create ~len:65_536 None
  ; only = Option.map symbols ~f:String.Set.of_list
  ; messages = 0
  }
;;

let new_book symbol =
  { symbol
  ; bids = Price_levels.create ()
  ; asks = Price_levels.create ()
  ; trades = 0
  ; volume = 0
  ; notional = 0
  ; last = -1
  }
;;

let reset t =
  Order_table.clear t.orders;
  t.messages <- 0;
  Array.iter t.books ~f:(function
    | None -> ()
    | Some book ->
      Price_levels.clear book.bids;
      Price_levels.clear book.asks;
      book.trades <- 0;
      book.volume <- 0;
      book.notional <- 0;
      book.last <- -1)
;;

let[@inline] key (side : Side.t) price =
  match side with
  | Buy -> price
  | Sell -> -price
;;

let[@inline] side_levels book (side : Side.t) =
  match side with
  | Buy -> book.bids
  | Sell -> book.asks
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

let insert t book ~locate ~order_ref ~side ~shares ~price =
  if shares > 0
  then (
    Order_table.add_exn t.orders ~order_ref ~locate ~side ~price ~shares;
    Price_levels.add (side_levels book side) (key side price) shares)
;;

let add t ~locate ~order_ref ~side ~shares ~price =
  match book_for_add t locate with
  | None -> ()
  | Some book -> insert t book ~locate ~order_ref ~side ~shares ~price
;;

let find_exn t order_ref =
  let slot = Order_table.find t.orders order_ref in
  if slot < 0 then raise_s [%message "unknown order reference" (order_ref : int)];
  slot
;;

(* Takes [by] shares off the order in [slot] and its price level, removing the order
   when nothing is left. Returns the order's price. *)
let reduce_slot t book slot ~by =
  let orders = t.orders in
  let open_ = Order_table.shares orders slot in
  if by > open_
  then
    raise_s
      [%message
        "reduction exceeds open shares"
          ~order_ref:(Order_table.order_ref orders slot : int)
          (by : int)
          (open_ : int)];
  let side = Order_table.side orders slot in
  let price = Order_table.price orders slot in
  Price_levels.add (side_levels book side) (key side price) (-by);
  if by = open_
  then Order_table.remove_slot orders slot
  else Order_table.set_shares orders slot (open_ - by);
  price
;;

let record_trade book ~price ~shares =
  book.trades <- book.trades + 1;
  book.volume <- book.volume + shares;
  book.notional <- book.notional + (price * shares);
  book.last <- price
;;

let execute t book ~order_ref ~shares =
  let price = reduce_slot t book (find_exn t order_ref) ~by:shares in
  record_trade book ~price ~shares
;;

(* Non-printable executions are excluded from volume, as the spec asks, so they are
   not double counted with the cross that prints them. *)
let execute_with_price t book ~order_ref ~shares ~printable ~price =
  ignore (reduce_slot t book (find_exn t order_ref) ~by:shares : int);
  if printable then record_trade book ~price ~shares
;;

let cancel t book ~order_ref ~shares =
  ignore (reduce_slot t book (find_exn t order_ref) ~by:shares : int)
;;

let delete t book ~order_ref =
  let slot = find_exn t order_ref in
  ignore (reduce_slot t book slot ~by:(Order_table.shares t.orders slot) : int)
;;

(* A replace cancels the original order and adds a new one on the same side, losing
   time priority. *)
let replace t book ~locate ~original_order_ref ~new_order_ref ~shares ~price =
  let slot = find_exn t original_order_ref in
  let side = Order_table.side t.orders slot in
  ignore (reduce_slot t book slot ~by:(Order_table.shares t.orders slot) : int);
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
    let levels = side_levels book side in
    List.init
      (Int.min n (Price_levels.length levels))
      ~f:(fun i -> key side (Price_levels.nth_key levels i), Price_levels.nth_shares levels i)
;;

let best_bid t ~locate = List.hd (levels t ~locate Buy ~n:1)
let best_ask t ~locate = List.hd (levels t ~locate Sell ~n:1)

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

let open_orders t = Order_table.length t.orders
let messages t = t.messages

let invariant t =
  Order_table.invariant t.orders;
  let from_orders = Hashtbl.Poly.create () in
  Order_table.iter t.orders ~f:(fun ~order_ref ~locate ~side ~price ~shares ->
    if shares <= 0 then raise_s [%message "open order with no shares" (order_ref : int)];
    if Option.is_none t.books.(locate)
    then raise_s [%message "order for an untracked locate" (order_ref : int) (locate : int)];
    Hashtbl.update from_orders (locate, side, price) ~f:(fun q ->
      Option.value q ~default:0 + shares));
  let num_levels = ref 0 in
  Array.iteri t.books ~f:(fun locate book ->
    Option.iter book ~f:(fun book ->
      let check (side : Side.t) levels =
        let prev = ref Int.min_value in
        Price_levels.iter levels ~f:(fun ~key:k ~shares ->
          if k <= !prev then raise_s [%message "price levels out of order" (locate : int)];
          prev := k;
          incr num_levels;
          let price = key side k in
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
      check Buy book.bids;
      check Sell book.asks));
  if !num_levels <> Hashtbl.length from_orders
  then
    raise_s
      [%message
        "orders on price levels missing from the book"
          ~levels_in_book:(!num_levels : int)
          ~levels_from_orders:(Hashtbl.length from_orders : int)]
;;
