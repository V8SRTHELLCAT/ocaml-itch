open! Core

let render ~bids ~asks =
  let cell = function
    | None -> "", ""
    | Some (price, shares) -> Price.to_string price, Int.to_string_hum ~delimiter:',' shares
  in
  let row bid_qty bid ask ask_qty =
    String.rstrip (sprintf "%10s %10s | %-10s %s" bid_qty bid ask ask_qty)
  in
  let rows =
    List.init
      (Int.max (List.length bids) (List.length asks))
      ~f:(fun i ->
        let bid, bid_qty = cell (List.nth bids i) in
        let ask, ask_qty = cell (List.nth asks i) in
        row bid_qty bid ask ask_qty)
  in
  String.concat ~sep:"\n" (row "bid qty" "bid" "ask" "ask qty" :: rows)
;;
