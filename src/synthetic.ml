open! Core

let tick = 100 (* one cent in ITCH price units *)

type order =
  { locate : int
  ; side : Side.t
  ; price : Price.t
  ; mutable shares : int
  }

(* A set of ints that supports picking a uniformly random element in O(1). *)
module Bag = struct
  type t =
    { mutable items : int array
    ; mutable len : int
    ; index : (int, int) Hashtbl.t
    }

  let create () = { items = Array.create ~len:1024 0; len = 0; index = Hashtbl.create (module Int) }
  let length t = t.len

  let add t x =
    if t.len = Array.length t.items
    then (
      let items = Array.create ~len:(2 * t.len) 0 in
      Array.blit ~src:t.items ~src_pos:0 ~dst:items ~dst_pos:0 ~len:t.len;
      t.items <- items);
    t.items.(t.len) <- x;
    Hashtbl.set t.index ~key:x ~data:t.len;
    t.len <- t.len + 1
  ;;

  let remove t x =
    let i = Hashtbl.find_exn t.index x in
    let last = t.items.(t.len - 1) in
    t.items.(i) <- last;
    Hashtbl.set t.index ~key:last ~data:i;
    Hashtbl.remove t.index x;
    t.len <- t.len - 1
  ;;

  let random t st = t.items.(Random.State.int st t.len)
end

let generate ?(seed = 42) ~symbols ~n ~f () =
  let st = Random.State.make [| seed |] in
  let rand bound = Random.State.int st bound in
  let symbols = Array.of_list symbols in
  let num_symbols = Array.length symbols in
  if num_symbols = 0 || num_symbols > 65_535
  then raise_s [%message "need between 1 and 65535 symbols" (num_symbols : int)];
  let timestamp = ref (34_200 * 1_000_000_000) (* 09:30 *) in
  let tracking = ref 0 in
  let emit ~locate (body : Message.body) =
    timestamp := !timestamp + 1 + rand 20_000;
    tracking := (!tracking + 1) land 0xFFFF;
    f
      { Message.stock_locate = locate
      ; tracking_number = !tracking
      ; timestamp = !timestamp
      ; body
      }
  in
  let mids = Array.map symbols ~f:(fun _ -> (20 + rand 480) * Price.scale) in
  emit ~locate:0 (System_event { event_code = 'O' });
  Array.iteri symbols ~f:(fun i stock ->
    emit
      ~locate:(i + 1)
      (Stock_directory
         { stock; market_category = 'Q'; financial_status = 'N'; round_lot_size = 100 }));
  emit ~locate:0 (System_event { event_code = 'S' });
  Array.iteri symbols ~f:(fun i stock ->
    emit ~locate:(i + 1) (Trading_action { stock; trading_state = 'T'; reason = "" }));
  emit ~locate:0 (System_event { event_code = 'Q' });
  let orders = Hashtbl.create (module Int) in
  let live = Bag.create () in
  let next_ref = ref 0 in
  let next_match = ref 0 in
  let fresh counter =
    incr counter;
    !counter
  in
  let quote i (side : Side.t) =
    let offset = (1 + rand 10) * tick in
    match side with
    | Buy -> mids.(i) - offset
    | Sell -> mids.(i) + offset
  in
  let round_lots k = 100 * (1 + rand k) in
  let open_order ~locate ~side ~price ~shares =
    let order_ref = fresh next_ref in
    Hashtbl.add_exn orders ~key:order_ref ~data:{ locate; side; price; shares };
    Bag.add live order_ref;
    order_ref
  in
  let close_order order_ref =
    Hashtbl.remove orders order_ref;
    Bag.remove live order_ref
  in
  for _ = 1 to n do
    let roll = rand 100 in
    if Bag.length live < 50 || roll < 40
    then (
      let i = rand num_symbols in
      let side = if Random.State.bool st then Side.Buy else Sell in
      let price = quote i side in
      let shares = round_lots 10 in
      let order_ref = open_order ~locate:(i + 1) ~side ~price ~shares in
      emit
        ~locate:(i + 1)
        (Add_order { order_ref; side; shares; stock = symbols.(i); price; attribution = None }))
    else (
      let order_ref = Bag.random live st in
      let o = Hashtbl.find_exn orders order_ref in
      let locate = o.locate in
      let take () =
        let k = 1 + rand o.shares in
        o.shares <- o.shares - k;
        if o.shares = 0 then close_order order_ref;
        k
      in
      if roll < 70
      then (
        close_order order_ref;
        emit ~locate (Order_delete { order_ref }))
      else if roll < 80
      then (
        let cancelled_shares = take () in
        emit ~locate (Order_cancel { order_ref; cancelled_shares }))
      else if roll < 88
      then (
        let executed_shares = take () in
        emit
          ~locate
          (Order_executed { order_ref; executed_shares; match_number = fresh next_match }))
      else if roll < 92
      then (
        let executed_shares = take () in
        emit
          ~locate
          (Order_executed_with_price
             { order_ref
             ; executed_shares
             ; match_number = fresh next_match
             ; printable = true
             ; price = o.price
             }))
      else if roll < 98
      then (
        close_order order_ref;
        let price = quote (locate - 1) o.side in
        let shares = round_lots 10 in
        let new_order_ref = open_order ~locate ~side:o.side ~price ~shares in
        emit
          ~locate
          (Order_replace { original_order_ref = order_ref; new_order_ref; shares; price }))
      else
        emit
          ~locate
          (Trade
             { order_ref = 0
             ; side = Buy
             ; shares = round_lots 5
             ; stock = symbols.(locate - 1)
             ; price = mids.(locate - 1)
             ; match_number = fresh next_match
             }))
  done;
  List.iter [ 'M'; 'E'; 'C' ] ~f:(fun event_code ->
    emit ~locate:0 (System_event { event_code }))
;;
