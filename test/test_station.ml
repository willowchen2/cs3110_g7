(* Test suite style and formatting done with the help of ClaudeAI *)

open OUnit2
open Cs3110_g7

(* ---------- helpers ---------- *)

(* The first station of the given kind on the map. *)
let info_of kind = List.find (fun s -> s.Display.kind = kind) Display.stations

(* A brand new, empty station of the given kind. *)
let fresh kind = Station.create (info_of kind)

(* Ingredients *)
let raw_lettuce = Order.Ingredient (Order.Lettuce, Order.Raw)
let raw_tomato = Order.Ingredient (Order.Tomato, Order.Raw)
let raw_patty = Order.Ingredient (Order.Patty, Order.Raw)
let raw_bun = Order.Ingredient (Order.Bun, Order.Raw)
let chopped_lettuce = Order.Ingredient (Order.Lettuce, Order.Chopped)
let chopped_tomato = Order.Ingredient (Order.Tomato, Order.Chopped)
let cooked_patty = Order.Ingredient (Order.Patty, Order.Cooked)

(* Press [n] times. *)
let press_n s n =
  for i = 1 to n do
    Station.add_press s
  done

let string_of_item_opt = function
  | None -> "None"
  | Some item -> "Some " ^ Order.to_string item

let string_of_kind = function
  | Display.Lettucer -> "Lettucer"
  | Display.Tomatoer -> "Tomatoer"
  | Display.Griller -> "Griller"
  | Display.Assembler -> "Assembler"

let string_of_pos (x, y) = Printf.sprintf "(%d, %d)" x y

(* ---------- create, kind, position ---------- *)

let create_tests =
  [
    ( "new station is empty" >:: fun _ ->
      assert_equal None
        (Station.slot (fresh Display.Lettucer))
        ~printer:string_of_item_opt );
    ( "new station has 0 presses" >:: fun _ ->
      assert_equal 0
        (Station.presses (fresh Display.Lettucer))
        ~printer:string_of_int );
    ( "kind matches the Display station" >:: fun _ ->
      assert_equal Display.Griller
        (Station.kind (fresh Display.Griller))
        ~printer:string_of_kind );
    ( "position matches the Display station" >:: fun _ ->
      let info = info_of Display.Tomatoer in
      assert_equal info.Display.pos
        (Station.position (Station.create info))
        ~printer:string_of_pos );
    ( "presses_needed is 5" >:: fun _ ->
      assert_equal 5 Station.presses_needed ~printer:string_of_int );
  ]

(* ---------- put ---------- *)

let put_tests =
  [
    ( "put into empty slot returns true" >:: fun _ ->
      assert_equal true
        (Station.put (fresh Display.Lettucer) raw_lettuce)
        ~printer:string_of_bool );
    ( "put fills the slot" >:: fun _ ->
      let s = fresh Display.Lettucer in
      let _ = Station.put s raw_lettuce in
      assert_equal (Some raw_lettuce) (Station.slot s)
        ~printer:string_of_item_opt );
    ( "put into a full slot returns false" >:: fun _ ->
      let s = fresh Display.Lettucer in
      let _ = Station.put s raw_lettuce in
      assert_equal false (Station.put s raw_tomato) ~printer:string_of_bool );
    ( "put into an empty slot with wrong item still returns true" >:: fun _ ->
      let s = fresh Display.Tomatoer in
      assert_equal true (Station.put s raw_lettuce) ~printer:string_of_bool );
    ( "put into an empty slot with wrong item fills slot" >:: fun _ ->
      let s = fresh Display.Griller in
      let _ = Station.put s raw_tomato in
      assert_equal (Some raw_tomato) (Station.slot s) ~printer:string_of_item_opt );
    ( "failed put leaves the slot unchanged" >:: fun _ ->
      let s = fresh Display.Assembler in
      let _ = Station.put s chopped_lettuce in
      let _ = Station.put s raw_patty in
      assert_equal (Some chopped_lettuce) (Station.slot s)
        ~printer:string_of_item_opt );
    ( "failed put does not reset presses" >:: fun _ ->
      let s = fresh Display.Tomatoer in
      let _ = Station.put s raw_tomato in
      press_n s 2;
      let _ = Station.put s chopped_tomato in
      assert_equal 2 (Station.presses s) ~printer:string_of_int );
    ( "put starts the job at 0 presses" >:: fun _ ->
      let s = fresh Display.Lettucer in
      let _ = Station.put s raw_lettuce in
      assert_equal 0 (Station.presses s) ~printer:string_of_int );
    ( "put works again after clear" >:: fun _ ->
      let s = fresh Display.Griller in
      let _ = Station.put s raw_patty in
      Station.clear s;
      assert_equal true (Station.put s raw_patty) ~printer:string_of_bool );
  ]

(* ---------- add_press and is_last_press ---------- *)

let press_tests =
  [
    ( "one press counts" >:: fun _ ->
      let s = fresh Display.Lettucer in
      let _ = Station.put s raw_lettuce in
      Station.add_press s;
      assert_equal 1 (Station.presses s) ~printer:string_of_int );
    ( "not last press at the start" >:: fun _ ->
      let s = fresh Display.Assembler in
      let _ = Station.put s chopped_lettuce in
      assert_equal false (Station.is_last_press s) ~printer:string_of_bool );
    ( "not last press after N-2 presses" >:: fun _ ->
      let s = fresh Display.Griller in
      let _ = Station.put s raw_patty in
      press_n s (Station.presses_needed - 2);
      assert_equal false (Station.is_last_press s) ~printer:string_of_bool );
    ( "last press after N-1 presses" >:: fun _ ->
      let s = fresh Display.Lettucer in
      let _ = Station.put s raw_lettuce in
      press_n s (Station.presses_needed - 1);
      assert_equal true (Station.is_last_press s) ~printer:string_of_bool );
    ( "presses stops at N-1" >:: fun _ ->
      let s = fresh Display.Tomatoer in
      let _ = Station.put s raw_tomato in
      press_n s (Station.presses_needed - 1);
      assert_equal
        (Station.presses_needed - 1)
        (Station.presses s) ~printer:string_of_int );
    ( "extra presses past N-1 change nothing" >:: fun _ ->
      let s = fresh Display.Assembler in
      let _ = Station.put s cooked_patty in
      press_n s 20;
      assert_equal
        (Station.presses_needed - 1)
        (Station.presses s) ~printer:string_of_int );
    ( "pressing an empty station does nothing" >:: fun _ ->
      let s = fresh Display.Lettucer in
      press_n s 3;
      assert_equal 0 (Station.presses s) ~printer:string_of_int );
    ( "pressing does not change the slot" >:: fun _ ->
      let s = fresh Display.Lettucer in
      let _ = Station.put s raw_lettuce in
      press_n s 3;
      assert_equal (Some raw_lettuce) (Station.slot s)
        ~printer:string_of_item_opt );
  ]

(* ---------- output ---------- *)

let output_test name kind item expected =
  name >:: fun _ ->
  let s = fresh kind in
  let _ = Station.put s item in
  assert_equal expected (Station.output s) ~printer:string_of_item_opt

let output_tests =
  [
    ( "empty station has no output" >:: fun _ ->
      assert_equal None (Station.output (fresh Display.Lettucer)) ~printer:string_of_item_opt
    );
    output_test "raw lettuce becomes chopped lettuce" Display.Lettucer raw_lettuce
      (Some chopped_lettuce);
    output_test "raw tomato becomes chopped tomato" Display.Tomatoer raw_tomato
      (Some chopped_tomato);
    output_test "raw patty becomes cooked patty" Display.Griller raw_patty (Some cooked_patty);
    output_test "bun needs no work" Display.Griller raw_bun None;
    output_test "burger needs no work" Display.Assembler Order.Burger None;
    output_test "already chopped lettuce needs no work" Display.Lettucer chopped_lettuce None;
    ( "output does not change the slot" >:: fun _ ->
      let s = fresh Display.Lettucer in
      let _ = Station.put s raw_lettuce in
      let _ = Station.output s in
      assert_equal (Some raw_lettuce) (Station.slot s)
        ~printer:string_of_item_opt );
  ]

(* ---------- clear ---------- *)

let clear_tests =
  [
    ( "clear empties the slot" >:: fun _ ->
      let s = fresh Display.Lettucer in
      let _ = Station.put s raw_lettuce in
      Station.clear s;
      assert_equal None (Station.slot s) ~printer:string_of_item_opt );
    ( "clear resets presses" >:: fun _ ->
      let s = fresh Display.Tomatoer in
      let _ = Station.put s raw_tomato in
      press_n s 3;
      Station.clear s;
      assert_equal 0 (Station.presses s) ~printer:string_of_int );
    ( "clear on an empty station is fine" >:: fun _ ->
      let s = fresh Display.Griller in
      Station.clear s;
      assert_equal None (Station.slot s) ~printer:string_of_item_opt );
  ]

(* ---------- a whole job, the way Game runs it ---------- *)

let job_tests =
  [
    ( "full job: put, press until last, read output, clear" >:: fun _ ->
      let s = fresh Display.Griller in
      let _ = Station.put s raw_patty in
      press_n s (Station.presses_needed - 1);
      assert_equal true (Station.is_last_press s) ~printer:string_of_bool;
      assert_equal (Some cooked_patty) (Station.output s)
        ~printer:string_of_item_opt;
      Station.clear s;
      assert_equal None (Station.slot s) ~printer:string_of_item_opt;
      assert_equal 0 (Station.presses s) ~printer:string_of_int );
    ( "two stations do not share state" >:: fun _ ->
      let a = fresh Display.Lettucer in
      let b = fresh Display.Tomatoer in
      let _ = Station.put a raw_lettuce in
      press_n a 2;
      assert_equal None (Station.slot b) ~printer:string_of_item_opt;
      assert_equal 0 (Station.presses b) ~printer:string_of_int );
  ]

(* ---------- run everything ---------- *)

let suite =
  "station tests"
  >::: create_tests @ put_tests @ press_tests @ output_tests @ clear_tests
       @ job_tests

let () = run_test_tt_main suite
