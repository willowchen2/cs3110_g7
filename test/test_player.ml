(* Test suite style and formatting done with the help of ClaudeAI *)

open OUnit2
open Cs3110_g7

(* A starting player: Chopper at (5, 5). *)
let p = Player.create "alice" Player.Lettucer (5, 5)

(* Helper so failed tests print positions nicely. *)
let string_of_pos (x, y) = Printf.sprintf "(%d, %d)" x y

(* ---------- create and getters ---------- *)

let create_tests =
  [
    ("name" >:: fun _ -> assert_equal "alice" (Player.name p) ~printer:Fun.id);
    ("role" >:: fun _ -> assert_equal Player.Lettucer (Player.role p));
    ( "position" >:: fun _ ->
      assert_equal (5, 5) (Player.position p) ~printer:string_of_pos );
  ]

(* ---------- move ---------- *)

let move_test name dir expected =
  name >:: fun _ ->
  assert_equal expected
    (Player.position (Player.move p dir))
    ~printer:string_of_pos

let move_tests =
  [
    move_test "up decreases y" Player.Up (5, 4);
    move_test "down increases y" Player.Down (5, 6);
    move_test "left decreases x" Player.Left (4, 5);
    move_test "right increases x" Player.Right (6, 5);
    ( "two moves in a row" >:: fun _ ->
      let p2 = Player.move (Player.move p Player.Right) Player.Down in
      assert_equal (6, 6) (Player.position p2) ~printer:string_of_pos );
    ( "move keeps name and role" >:: fun _ ->
      let p2 = Player.move p Player.Up in
      assert_equal "alice" (Player.name p2) ~printer:Fun.id;
      assert_equal Player.Lettucer (Player.role p2) );
    ( "move does not change the original" >:: fun _ ->
      let _ = Player.move p Player.Up in
      assert_equal (5, 5) (Player.position p) ~printer:string_of_pos );
  ]

(* ---------- avatar ---------- *)

let avatar_test name role expected =
  name >:: fun _ ->
  let player = Player.create "x" role (0, 0) in
  assert_equal expected (Player.avatar player) ~printer:(String.make 1)

let avatar_tests =
  [
    avatar_test "lettucer" Player.Lettucer 'L';
    avatar_test "tomatoer" Player.Tomatoer 'T';
    avatar_test "griller" Player.Griller 'G';
    avatar_test "assembler" Player.Assembler 'A';
  ]

(* ---------- role_to_string ---------- *)

let role_string_tests =
  [
    ( "dishwasher" >:: fun _ ->
      assert_equal "Lettucer"
        (Player.role_to_string Player.Lettucer)
        ~printer:Fun.id );
    ( "chopper" >:: fun _ ->
      assert_equal "Tomatoer"
        (Player.role_to_string Player.Tomatoer)
        ~printer:Fun.id );
    ( "fryer" >:: fun _ ->
      assert_equal "Griller"
        (Player.role_to_string Player.Griller)
        ~printer:Fun.id );
    ( "assembler" >:: fun _ ->
      assert_equal "Assembler"
        (Player.role_to_string Player.Assembler)
        ~printer:Fun.id );
  ]

(* ---------- next_role ---------- *)

let next_role_tests =
  [
    ( "nobody has a role: first is Dishwasher" >:: fun _ ->
      assert_equal (Some Player.Lettucer) (Player.next_role []) );
    ( "skips taken roles" >:: fun _ ->
      assert_equal (Some Player.Tomatoer) (Player.next_role [ Player.Lettucer ])
    );
    ( "finds a gap in the middle" >:: fun _ ->
      assert_equal (Some Player.Tomatoer)
        (Player.next_role [ Player.Lettucer; Player.Griller ]) );
    ( "order of taken list does not matter" >:: fun _ ->
      assert_equal (Some Player.Assembler)
        (Player.next_role [ Player.Griller; Player.Tomatoer; Player.Lettucer ])
    );
    ( "all four taken: None" >:: fun _ ->
      assert_equal None
        (Player.next_role
           [
             Player.Lettucer; Player.Tomatoer; Player.Griller; Player.Assembler;
           ]) );
  ]

(* ---------- can_pick_up ---------- *)

let raw_lettuce = Order.Ingredient (Order.Lettuce, Order.Raw)
let raw_tomato = Order.Ingredient (Order.Tomato, Order.Raw)
let raw_patty = Order.Ingredient (Order.Patty, Order.Raw)
let raw_bun = Order.Ingredient (Order.Bun, Order.Raw)
let chopped_lettuce = Order.Ingredient (Order.Lettuce, Order.Chopped)
let chopped_tomato = Order.Ingredient (Order.Tomato, Order.Chopped)
let cooked_patty = Order.Ingredient (Order.Patty, Order.Cooked)

let pick_test name role item expected =
  name >:: fun _ ->
  assert_equal expected (Player.can_pick_up role item) ~printer:string_of_bool

let can_pick_up_tests =
  [
    (* each prep role may take its own raw ingredient *)
    pick_test "lettucer takes raw lettuce" Player.Lettucer raw_lettuce true;
    pick_test "tomatoer takes raw tomato" Player.Tomatoer raw_tomato true;
    pick_test "griller takes raw patty" Player.Griller raw_patty true;
    (* ...and is refused the others' ingredients *)
    pick_test "lettucer refuses raw tomato" Player.Lettucer raw_tomato false;
    pick_test "lettucer refuses raw patty" Player.Lettucer raw_patty false;
    pick_test "tomatoer refuses raw lettuce" Player.Tomatoer raw_lettuce false;
    pick_test "tomatoer refuses raw patty" Player.Tomatoer raw_patty false;
    pick_test "griller refuses raw lettuce" Player.Griller raw_lettuce false;
    pick_test "griller refuses raw tomato" Player.Griller raw_tomato false;
    (* prep roles refuse bun, processed items, and burgers *)
    pick_test "lettucer refuses raw bun" Player.Lettucer raw_bun false;
    pick_test "lettucer refuses chopped lettuce" Player.Lettucer chopped_lettuce
      false;
    pick_test "tomatoer refuses chopped tomato" Player.Tomatoer chopped_tomato
      false;
    pick_test "griller refuses cooked patty" Player.Griller cooked_patty false;
    pick_test "griller refuses burger" Player.Griller Order.Burger false;
    (* assembler takes exactly the four burger parts *)
    pick_test "assembler takes chopped lettuce" Player.Assembler chopped_lettuce
      true;
    pick_test "assembler takes chopped tomato" Player.Assembler chopped_tomato
      true;
    pick_test "assembler takes cooked patty" Player.Assembler cooked_patty true;
    pick_test "assembler takes raw bun" Player.Assembler raw_bun true;
    pick_test "assembler refuses raw lettuce" Player.Assembler raw_lettuce false;
    pick_test "assembler refuses raw tomato" Player.Assembler raw_tomato false;
    pick_test "assembler refuses raw patty" Player.Assembler raw_patty false;
    pick_test "assembler refuses burger" Player.Assembler Order.Burger false;
  ]

(* ---------- run everything ---------- *)

let suite =
  "player tests"
  >::: create_tests @ move_tests @ avatar_tests @ role_string_tests
       @ next_role_tests @ can_pick_up_tests

let () = run_test_tt_main suite
