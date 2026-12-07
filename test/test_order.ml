(* Tests for order.ml:

   Covers checks for which items spawn, that process only moves items forward
   one step, burger parts, can_assemble (any order, extra items, each missing
   part, wrong prep state), to_string, and that every item has its own emoji. *)

open OUnit2
open Cs3110_g7

(* ---------- helpers ---------- *)

let raw_lettuce = Order.Ingredient (Order.Lettuce, Order.Raw)
let raw_tomato = Order.Ingredient (Order.Tomato, Order.Raw)
let raw_patty = Order.Ingredient (Order.Patty, Order.Raw)
let bun = Order.Ingredient (Order.Bun, Order.Raw)
let chopped_lettuce = Order.Ingredient (Order.Lettuce, Order.Chopped)
let chopped_tomato = Order.Ingredient (Order.Tomato, Order.Chopped)
let cooked_patty = Order.Ingredient (Order.Patty, Order.Cooked)

(* Every item that can appear in a game. *)
let all_items =
  [
    raw_lettuce;
    raw_tomato;
    raw_patty;
    bun;
    chopped_lettuce;
    chopped_tomato;
    cooked_patty;
    Order.Burger;
  ]

let string_of_item_opt = function
  | None -> "None"
  | Some it -> "Some " ^ Order.to_string it

let string_of_items items = String.concat ", " (List.map Order.to_string items)

(* [same_items a b] is true if [a] and [b] have the same items in any order. *)
let same_items a b = List.sort compare a = List.sort compare b

(* ---------- spawnable ---------- *)

let spawnable_tests =
  [
    ( "spawnable is exactly the four raw items" >:: fun _ ->
      assert_equal ~cmp:same_items ~printer:string_of_items
        [ raw_lettuce; raw_tomato; raw_patty; bun ]
        Order.spawnable );
    ( "no prepared item or burger spawns" >:: fun _ ->
      List.iter
        (fun it ->
          assert_bool (Order.to_string it) (not (List.mem it Order.spawnable)))
        [ chopped_lettuce; chopped_tomato; cooked_patty; Order.Burger ] );
  ]

(* ---------- process ---------- *)

let process_test name input expected =
  name >:: fun _ ->
  assert_equal ~printer:string_of_item_opt expected (Order.process input)

let process_tests =
  [
    process_test "raw lettuce is chopped" raw_lettuce (Some chopped_lettuce);
    process_test "raw tomato is chopped" raw_tomato (Some chopped_tomato);
    process_test "raw patty is cooked" raw_patty (Some cooked_patty);
    process_test "bun needs no work" bun None;
    process_test "chopped lettuce can't be processed again" chopped_lettuce None;
    process_test "chopped tomato can't be processed again" chopped_tomato None;
    process_test "cooked patty can't be processed again" cooked_patty None;
    process_test "burger can't be processed" Order.Burger None;
    process_test "lettuce is never cooked"
      (Order.Ingredient (Order.Lettuce, Order.Cooked))
      None;
    process_test "patty is never chopped"
      (Order.Ingredient (Order.Patty, Order.Chopped))
      None;
    ( "processing only goes one step forward" >:: fun _ ->
      List.iter
        (fun it ->
          match Order.process it with
          | None -> ()
          | Some out ->
              assert_equal ~printer:string_of_item_opt None (Order.process out))
        Order.spawnable );
  ]

(* ---------- burger_parts and is_burger_part ---------- *)

let parts_tests =
  [
    ( "burger_parts is the four prepared parts" >:: fun _ ->
      assert_equal ~cmp:same_items ~printer:string_of_items
        [ chopped_lettuce; chopped_tomato; cooked_patty; bun ]
        Order.burger_parts );
    ( "every burger part is a burger part" >:: fun _ ->
      List.iter
        (fun it -> assert_bool (Order.to_string it) (Order.is_burger_part it))
        Order.burger_parts );
    ( "raw lettuce, tomato, patty and burgers are not parts" >:: fun _ ->
      List.iter
        (fun it ->
          assert_bool (Order.to_string it) (not (Order.is_burger_part it)))
        [ raw_lettuce; raw_tomato; raw_patty; Order.Burger ] );
  ]

(* ---------- can_assemble ---------- *)

let can_assemble_tests =
  [
    ( "all four parts" >:: fun _ ->
      assert_bool "should assemble" (Order.can_assemble Order.burger_parts) );
    ( "all four parts in a different order" >:: fun _ ->
      assert_bool "should assemble"
        (Order.can_assemble
           [ bun; cooked_patty; chopped_tomato; chopped_lettuce ]) );
    ( "extra items are ignored" >:: fun _ ->
      assert_bool "should assemble"
        (Order.can_assemble (raw_lettuce :: Order.Burger :: Order.burger_parts))
    );
    ( "empty list" >:: fun _ ->
      assert_bool "should not assemble" (not (Order.can_assemble [])) );
    ( "missing any one part" >:: fun _ ->
      List.iter
        (fun missing ->
          let rest = List.filter (fun it -> it <> missing) Order.burger_parts in
          assert_bool
            ("missing " ^ Order.to_string missing)
            (not (Order.can_assemble rest)))
        Order.burger_parts );
    ( "raw tomato instead of chopped" >:: fun _ ->
      assert_bool "should not assemble"
        (not
           (Order.can_assemble
              [ chopped_lettuce; raw_tomato; cooked_patty; bun ])) );
  ]

(* ---------- to_string and emoji ---------- *)

let to_string_tests =
  List.map
    (fun (it, expected) ->
      expected >:: fun _ ->
      assert_equal ~printer:Fun.id expected (Order.to_string it))
    [
      (raw_lettuce, "raw lettuce");
      (chopped_lettuce, "chopped lettuce");
      (raw_tomato, "raw tomato");
      (chopped_tomato, "chopped tomato");
      (raw_patty, "raw patty");
      (cooked_patty, "cooked patty");
      (bun, "bun");
      (Order.Burger, "burger");
    ]

let emoji_tests =
  [
    ( "every item has an emoji" >:: fun _ ->
      List.iter
        (fun it -> assert_bool (Order.to_string it) (Order.emoji it <> ""))
        all_items );
    ( "no two items share an emoji" >:: fun _ ->
      let emojis = List.map Order.emoji all_items in
      assert_equal ~printer:string_of_int (List.length emojis)
        (List.length (List.sort_uniq compare emojis)) );
  ]

(* ---------- run everything ---------- *)

let suite =
  "order tests"
  >::: spawnable_tests @ process_tests @ parts_tests @ can_assemble_tests
       @ to_string_tests @ emoji_tests

let () = run_test_tt_main suite
