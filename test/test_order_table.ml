open! Core
open Itch

type op =
  | Add of int
  | Remove of int
  | Set_shares of int * int
[@@deriving sexp_of]

(* Keys from a small range so the table sees repeated keys, long probe runs and
   removals in the middle of clusters. *)
let gen_ops =
  let open Quickcheck.Generator.Let_syntax in
  let key = Int.gen_uniform_incl 0 400 in
  List.gen_with_length
    3_000
    (let%bind roll = Int.gen_uniform_incl 0 9 in
     if roll < 5
     then key >>| fun k -> Add k
     else if roll < 8
     then key >>| fun k -> Remove k
     else
       let%map k = key
       and n = Int.gen_uniform_incl 1 1_000 in
       Set_shares (k, n))
;;

let check_against_model table model =
  Order_table.invariant table;
  [%test_result: int] (Order_table.length table) ~expect:(Hashtbl.length model);
  for k = 0 to 400 do
    let slot = Order_table.find table k in
    match Hashtbl.find model k with
    | None -> [%test_result: int] slot ~expect:(-1)
    | Some shares ->
      [%test_result: int] (Order_table.order_ref table slot) ~expect:k;
      [%test_result: int] (Order_table.locate table slot) ~expect:(k % 9);
      [%test_result: Side.t] (Order_table.side table slot) ~expect:(if k % 2 = 0 then Buy else Sell);
      [%test_result: int] (Order_table.price table slot) ~expect:(3 * k);
      [%test_result: int] (Order_table.shares table slot) ~expect:shares
  done
;;

let%expect_test "behaves like a Hashtbl, from a 16-slot start" =
  Quickcheck.test gen_ops ~trials:200 ~sexp_of:[%sexp_of: op list] ~f:(fun ops ->
    let table = Order_table.create ~capacity:1 () in
    let model = Hashtbl.create (module Int) in
    List.iter ops ~f:(fun op ->
      (match op with
       | Add k ->
         if not (Hashtbl.mem model k)
         then (
           Order_table.add_exn
             table
             ~order_ref:k
             ~locate:(k % 9)
             ~side:(if k % 2 = 0 then Buy else Sell)
             ~price:(3 * k)
             ~shares:(k + 1);
           Hashtbl.set model ~key:k ~data:(k + 1))
       | Remove k ->
         let slot = Order_table.find table k in
         if slot >= 0
         then (
           Order_table.remove_slot table slot;
           Hashtbl.remove model k)
       | Set_shares (k, n) ->
         let slot = Order_table.find table k in
         if slot >= 0
         then (
           Order_table.set_shares table slot n;
           Hashtbl.set model ~key:k ~data:n));
      Order_table.invariant table);
    check_against_model table model;
    Order_table.clear table;
    Hashtbl.clear model;
    check_against_model table model);
  [%expect {| |}]
;;

let%expect_test "duplicate and negative references are rejected" =
  let table = Order_table.create () in
  let add order_ref =
    Or_error.try_with (fun () ->
      Order_table.add_exn table ~order_ref ~locate:1 ~side:Buy ~price:1 ~shares:1)
  in
  List.iter [ 5; 5; -1 ] ~f:(fun order_ref -> print_s [%sexp (add order_ref : unit Or_error.t)]);
  [%expect {|
    (Ok ())
    (Error ("duplicate order reference" (order_ref 5)))
    (Error ("negative order reference" (order_ref -1)))
    |}]
;;
