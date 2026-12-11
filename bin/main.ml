open! Core
open Itch

let with_input path ~f =
  if String.equal path "-"
  then f In_channel.stdin
  else if String.is_suffix path ~suffix:".gz"
  then (
    let ic = Core_unix.open_process_in ("gzip -dc " ^ Filename.quote path) in
    Exn.protect
      ~f:(fun () -> f ic)
      ~finally:(fun () ->
        ignore (Core_unix.close_process_in ic : Core_unix.Exit_or_signal.t)))
  else In_channel.with_file path ~binary:true ~f
;;

let timed f =
  let start = Time_ns.now () in
  let result = f () in
  result, Time_ns.Span.to_sec (Time_ns.diff (Time_ns.now ()) start)
;;

let file = Command.Param.(anon ("FILE" %: string))
let commas n = Int.to_string_hum ~delimiter:',' n

let stats =
  Command.basic
    ~summary:"Count messages by type and measure parse throughput"
    (let%map_open.Command path = file
     and decode =
       flag "decode" no_arg ~doc:" also decode every message into a Message.t (allocates)"
     in
     fun () ->
       let counts = Array.create ~len:256 0 in
       let bytes = ref 0 in
       let (), secs =
         timed (fun () ->
           with_input path ~f:(fun ic ->
             Feed.iter_channel ic ~f:(fun buf ~pos ~len ->
               let c = Char.to_int (Bytes.get buf pos) in
               counts.(c) <- counts.(c) + 1;
               bytes := !bytes + len + 2;
               if decode then ignore (Message.of_bytes buf ~pos ~len : Message.t))))
       in
       let total = Array.sum (module Int) counts ~f:Fn.id in
       Array.iteri counts ~f:(fun c n ->
         if n > 0
         then (
           let c = Char.of_int_exn c in
           printf
             "%c  %-32s %14s  %5.1f%%\n"
             c
             (Message.type_name c)
             (commas n)
             (100. *. Float.of_int n /. Float.of_int total)));
       printf
         "\n%s messages, %.1f MB in %.2fs: %.1fM msg/s, %.0f MB/s\n"
         (commas total)
         (Float.of_int !bytes /. 1e6)
         secs
         (Float.of_int total /. secs /. 1e6)
         (Float.of_int !bytes /. secs /. 1e6))
;;

let show_price = Option.value_map ~default:"-" ~f:Price.to_string

exception Done

let report
  (type book)
  (module B : Book_intf.S with type t = book)
  (book : book)
  ~path
  ~symbols
  ~depth
  ~top
  ~at
  =
  let stop_at = Option.value_map at ~default:Int.max_value ~f:Timestamp.of_string in
  let (), secs =
    timed (fun () ->
      try
        with_input path ~f:(fun ic ->
          Feed.iter_channel ic ~f:(fun buf ~pos ~len:_ ->
            if Wire.u48 buf (pos + 5) >= stop_at then raise_notrace Done;
            B.apply_raw book buf ~pos))
      with
      | Done -> ())
  in
  Option.iter at ~f:(fun _ -> printf "book as of %s\n" (Timestamp.to_string stop_at));
  let n = B.messages book in
  printf
    "%s messages in %.2fs (%.1fM msg/s), %s orders still open\n\n"
    (commas n)
    secs
    (Float.of_int n /. secs /. 1e6)
    (commas (B.open_orders book));
  let volume locate = (B.stats book ~locate).volume in
  let locates =
    B.tracked book
    |> List.sort ~compare:(Comparable.lift Int.descending ~f:volume)
    |> fun l -> if List.is_empty symbols then List.take l top else l
  in
  List.iter locates ~f:(fun locate ->
    let s = B.stats book ~locate in
    printf
      "%s  trades %s  volume %s  vwap %s  last %s\n%s\n\n"
      (B.symbol book ~locate)
      (commas s.trades)
      (commas s.volume)
      (show_price s.vwap)
      (show_price s.last)
      (B.ladder book ~locate ~depth))
;;

let book =
  Command.basic
    ~summary:"Rebuild order books and print their final state"
    (let%map_open.Command path = file
     and symbols =
       flag "symbol" (listed string) ~doc:"SYM track only this symbol (repeatable)"
     and depth =
       flag "depth" (optional_with_default 5 int) ~doc:"N price levels per side (default 5)"
     and top =
       flag
         "top"
         (optional_with_default 5 int)
         ~doc:"N without -symbol, show the N symbols with the most volume (default 5)"
     and at =
       flag
         "at"
         (optional string)
         ~doc:"HH:MM:SS stop replaying at this time and show the book as it stood"
     and reference =
       flag "reference" no_arg ~doc:" use the simple Map/Hashtbl book, for comparison"
     in
     fun () ->
       let only = if List.is_empty symbols then None else Some symbols in
       if reference
       then
         report
           (module Reference_book)
           (Reference_book.create ?symbols:only ())
           ~path
           ~symbols
           ~depth
           ~top
           ~at
       else
         report
           (module Book)
           (Book.create ?symbols:only ~expected_orders:1_000_000 ())
           ~path
           ~symbols
           ~depth
           ~top
           ~at)
;;

let dump =
  Command.basic
    ~summary:"Print decoded messages as s-expressions"
    (let%map_open.Command path = file
     and limit =
       flag "limit" (optional_with_default 20 int) ~doc:"N stop after N messages (default 20)"
     and types =
       flag "type" (optional string) ~doc:"CHARS only these message types, e.g. AEXDU"
     in
     fun () ->
       let shown = ref 0 in
       try
         with_input path ~f:(fun ic ->
           Feed.iter_channel ic ~f:(fun buf ~pos ~len ->
             let wanted =
               match types with
               | None -> true
               | Some types -> String.mem types (Bytes.get buf pos)
             in
             if wanted
             then (
               print_s [%sexp (Message.of_bytes buf ~pos ~len : Message.t)];
               incr shown;
               if !shown >= limit then raise_notrace Done)))
       with
       | Done -> ())
;;

let gen =
  Command.basic
    ~summary:"Write a synthetic ITCH 5.0 feed"
    (let%map_open.Command path = anon ("OUT" %: string)
     and n =
       flag
         "n"
         (optional_with_default 1_000_000 int)
         ~doc:"N number of order events (default 1,000,000)"
     and seed = flag "seed" (optional_with_default 42 int) ~doc:"N random seed (default 42)"
     and symbols =
       flag
         "symbols"
         (optional_with_default
            [ "AAPL"; "MSFT"; "NVDA"; "AMZN"; "GOOGL" ]
            (Command.Arg_type.comma_separated string))
         ~doc:"SYMS comma-separated tickers (default AAPL,MSFT,NVDA,AMZN,GOOGL)"
     in
     fun () ->
       Out_channel.with_file path ~binary:true ~f:(fun oc ->
         Synthetic.generate ~seed ~symbols ~n ~f:(Writer.output oc) ()))
;;

let () =
  Command.group
    ~summary:"NASDAQ TotalView-ITCH 5.0 tools"
    [ "stats", stats; "book", book; "dump", dump; "gen", gen ]
  |> Command_unix.run
;;
