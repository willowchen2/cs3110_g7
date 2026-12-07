(* Tests for game.ml:

   Positions are (x, y) on the kitchen map in display.ml, with y growing
   downward. Useful tiles on that map: - stations: Lettucer (4, 2), Tomatoer
   (10, 2), Griller (16, 2), assembly sections (25, 2) (26, 2) (27, 2) (28, 2) -
   each station's interact tile is directly below it, e.g. (4, 3) - (5, 5) is
   open floor in the middle of the kitchen - (0, 5) is the left wall; (5, 11) is
   the bottom row of floor - with nothing on the map, the first free tile in row
   order is (1, 1) *)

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

(* Always picks the first option, so placement is predictable. *)
let first _ = 0
let string_of_pos (x, y) = Printf.sprintf "(%d, %d)" x y

let string_of_floor floor =
  String.concat ", "
    (List.map
       (fun (it, p) -> Order.to_string it ^ " at " ^ string_of_pos p)
       floor)

let string_of_items items = String.concat ", " (List.map Order.to_string items)
let same_items a b = List.sort compare a = List.sort compare b

(* [player role pos] is a test player with role [role] standing at [pos]. *)
let player role pos = Player.create "test" role pos

(* [game_with players] is a new full-length game containing [players]. *)
let game_with ?time_left players =
  let g = Game.init ?time_left () in
  List.iter (fun p -> assert_bool "add_player" (Game.add_player g p)) players;
  g

(* [pos_of g role] is the current position of the player with [role] in [g]. *)
let pos_of g role =
  Player.position (List.find (fun p -> Player.role p = role) g.Game.players)

(* [station_of g kind] is the (first) station of [kind] in [g]. *)
let station_of g kind =
  List.find (fun s -> Station.kind s = kind) g.Game.stations

let assembly_sections g =
  List.filter (fun s -> Station.kind s = Display.Assembler) g.Game.stations

(* [put g kind it] places [it] directly in the station of [kind]. *)
let put g kind it =
  assert_bool "Station.put" (Station.put (station_of g kind) it)

(* [fill_floor g] covers every free tile in [g] with a bun. *)
let fill_floor g =
  g.Game.floor <-
    g.Game.floor @ List.map (fun p -> (bun, p)) (Game.free_tiles g)

(* [press g p n] presses the interact key [n] times for [p], placing any
   finished item on the first free tile, and returns the results. *)
let press g p n = List.init n (fun _ -> Game.interact ~choose:first g p)

(* ---------- init and simple getters ---------- *)

let init_tests =
  [
    ( "default round length" >:: fun _ ->
      assert_equal ~printer:string_of_int Game.round_length
        (Game.init ()).Game.time_left );
    ( "custom time_left" >:: fun _ ->
      assert_equal ~printer:string_of_int 7
        (Game.init ~time_left:7 ()).Game.time_left );
    ( "starts empty with score 0" >:: fun _ ->
      let g = Game.init () in
      assert_equal 0 (List.length g.Game.players);
      assert_equal 0 (List.length g.Game.floor);
      assert_equal ~printer:string_of_int 0 g.Game.score );
    ( "one station per station tile on the map" >:: fun _ ->
      assert_equal ~printer:string_of_int
        (List.length Display.stations)
        (List.length (Game.init ()).Game.stations) );
    ( "stations start empty with no progress" >:: fun _ ->
      let g = Game.init () in
      assert_equal 0 (List.length (Game.station_items g));
      assert_equal 0 (List.length (Game.station_progress g)) );
    ( "not over at the start" >:: fun _ ->
      assert_bool "is_over" (not (Game.is_over (Game.init ()))) );
    ( "over when no time is left" >:: fun _ ->
      assert_bool "is_over" (Game.is_over (Game.init ~time_left:0 ())) );
    ( "each init is a separate game" >:: fun _ ->
      let g1 = Game.init () in
      ignore (Game.add_player g1 (player Player.Lettucer (5, 5)));
      assert_equal 0 (List.length (Game.init ()).Game.players) );
  ]

(* ---------- add_player and remove_player ---------- *)

let player_tests =
  [
    ( "add a player" >:: fun _ ->
      let g = Game.init () in
      assert_bool "added" (Game.add_player g (player Player.Lettucer (5, 5)));
      assert_equal 1 (List.length g.Game.players) );
    ( "all four roles can join, in order" >:: fun _ ->
      let roles =
        [ Player.Lettucer; Player.Tomatoer; Player.Griller; Player.Assembler ]
      in
      let g = game_with (List.mapi (fun i r -> player r (5 + i, 5)) roles) in
      assert_equal roles (List.map Player.role g.Game.players) );
    ( "duplicate role is refused" >:: fun _ ->
      let g = game_with [ player Player.Griller (5, 5) ] in
      assert_bool "refused"
        (not (Game.add_player g (player Player.Griller (6, 5))));
      assert_equal 1 (List.length g.Game.players) );
    ( "remove frees the role" >:: fun _ ->
      let g = game_with [ player Player.Tomatoer (5, 5) ] in
      Game.remove_player g (player Player.Tomatoer (0, 0));
      assert_equal 0 (List.length g.Game.players);
      assert_bool "re-added" (Game.add_player g (player Player.Tomatoer (5, 5)))
    );
    ( "removing a missing role does nothing" >:: fun _ ->
      let g = game_with [ player Player.Tomatoer (5, 5) ] in
      Game.remove_player g (player Player.Griller (0, 0));
      assert_equal 1 (List.length g.Game.players) );
  ]

(* ---------- free_tiles and spawn_item ---------- *)

let spawn_tests =
  [
    ( "free tiles are floor with floor below, never an interact tile"
    >:: fun _ ->
      List.iter
        (fun ((x, y) as p) ->
          assert_bool (string_of_pos p) (Display.is_walkable p);
          assert_bool (string_of_pos p) (Display.is_walkable (x, y + 1));
          assert_bool (string_of_pos p) (Display.station_at_interact p = None))
        (Game.free_tiles (Game.init ())) );
    ( "specific tiles" >:: fun _ ->
      let free = Game.free_tiles (Game.init ()) in
      assert_bool "open floor (5, 5)" (List.mem (5, 5) free);
      assert_bool "wall (0, 5)" (not (List.mem (0, 5) free));
      assert_bool "station (4, 2)" (not (List.mem (4, 2) free));
      assert_bool "interact tile (4, 3)" (not (List.mem (4, 3) free));
      assert_bool "bottom row (5, 11)" (not (List.mem (5, 11) free)) );
    ( "tiles with a player or item aren't free" >:: fun _ ->
      let g = game_with [ player Player.Lettucer (5, 5) ] in
      g.Game.floor <- [ (bun, (6, 5)) ];
      let free = Game.free_tiles g in
      assert_bool "player tile" (not (List.mem (5, 5) free));
      assert_bool "item tile" (not (List.mem (6, 5) free)) );
    ( "spawn uses the tile picked by choose" >:: fun _ ->
      let g = Game.init () in
      assert_bool "spawned" (Game.spawn_item ~choose:first g raw_lettuce);
      assert_equal ~printer:string_of_floor
        [ (raw_lettuce, (1, 1)) ]
        g.Game.floor );
    ( "a second spawn goes to a different tile" >:: fun _ ->
      let g = Game.init () in
      ignore (Game.spawn_item ~choose:first g raw_lettuce);
      ignore (Game.spawn_item ~choose:first g raw_tomato);
      assert_equal ~printer:string_of_floor
        [ (raw_lettuce, (1, 1)); (raw_tomato, (2, 1)) ]
        g.Game.floor );
    ( "random spawn lands on a free tile" >:: fun _ ->
      let g = Game.init () in
      let free = Game.free_tiles g in
      assert_bool "spawned" (Game.spawn_item g bun);
      match g.Game.floor with
      | [ (_, p) ] -> assert_bool (string_of_pos p) (List.mem p free)
      | _ -> assert_failure "expected exactly one item" );
    ( "no free tiles: spawn fails and nothing changes" >:: fun _ ->
      let g = Game.init () in
      fill_floor g;
      let before = g.Game.floor in
      assert_bool "refused" (not (Game.spawn_item g raw_patty));
      assert_equal (List.length before) (List.length g.Game.floor) );
  ]

(* ---------- movement (process_move with w/a/s/d) ---------- *)

let move_test name key expected =
  name >:: fun _ ->
  let p = player Player.Lettucer (5, 5) in
  let g = game_with [ p ] in
  assert_bool "moved" (Game.process_move g p key);
  assert_equal ~printer:string_of_pos expected (pos_of g Player.Lettucer)

(* [blocked name setup key] checks that [key] doesn't move the player [p] in the
   game [g], where [(g, p) = setup ()]. *)
let blocked name setup key =
  name >:: fun _ ->
  let g, p = setup () in
  let before = pos_of g (Player.role p) in
  assert_bool "should not move" (not (Game.process_move g p key));
  assert_equal ~printer:string_of_pos before (pos_of g (Player.role p))

let move_tests =
  [
    move_test "w moves up" "w" (5, 4);
    move_test "s moves down" "s" (5, 6);
    move_test "a moves left" "a" (4, 5);
    move_test "d moves right" "d" (6, 5);
    move_test "surrounding whitespace is ignored" " d\n" (6, 5);
    ( "repeated moves use the current position, not the old copy" >:: fun _ ->
      let p = player Player.Lettucer (5, 5) in
      let g = game_with [ p ] in
      ignore (Game.process_move g p "d");
      ignore (Game.process_move g p "d");
      assert_equal ~printer:string_of_pos (7, 5) (pos_of g Player.Lettucer) );
    blocked "into a wall"
      (fun () ->
        let p = player Player.Lettucer (1, 5) in
        (game_with [ p ], p))
      "a";
    blocked "onto a station"
      (fun () ->
        let p = player Player.Lettucer (4, 3) in
        (game_with [ p ], p))
      "w";
    blocked "onto another player"
      (fun () ->
        let p = player Player.Lettucer (5, 5) in
        (game_with [ p; player Player.Tomatoer (6, 5) ], p))
      "d";
    blocked "onto an item"
      (fun () ->
        let p = player Player.Lettucer (5, 5) in
        let g = game_with [ p ] in
        g.Game.floor <- [ (bun, (6, 5)) ];
        (g, p))
      "d";
    blocked "unknown key"
      (fun () ->
        let p = player Player.Lettucer (5, 5) in
        (game_with [ p ], p))
      "x";
    blocked "after the round is over"
      (fun () ->
        let p = player Player.Lettucer (5, 5) in
        (game_with ~time_left:0 [ p ], p))
      "d";
    ( "a player not in the game can't move" >:: fun _ ->
      let g = Game.init () in
      assert_bool "refused"
        (not (Game.process_move g (player Player.Lettucer (5, 5)) "d")) );
  ]

(* ---------- picking up (interact key below an item) ---------- *)

let pick_up_tests =
  [
    ( "e below an allowed item moves it to the station" >:: fun _ ->
      let p = player Player.Lettucer (5, 6) in
      let g = game_with [ p ] in
      g.Game.floor <- [ (raw_lettuce, (5, 5)) ];
      assert_bool "picked up" (Game.process_move g p Game.interact_key);
      assert_equal 0 (List.length g.Game.floor);
      assert_equal [ (raw_lettuce, (4, 2)) ] (Game.station_items g) );
    ( "wrong role can't pick it up" >:: fun _ ->
      let p = player Player.Tomatoer (5, 6) in
      let g = game_with [ p ] in
      g.Game.floor <- [ (raw_lettuce, (5, 5)) ];
      assert_bool "refused" (not (Game.interact g p));
      assert_equal 1 (List.length g.Game.floor) );
    ( "item must be directly above, not beside" >:: fun _ ->
      let p = player Player.Lettucer (5, 5) in
      let g = game_with [ p ] in
      g.Game.floor <- [ (raw_lettuce, (6, 5)) ];
      assert_bool "refused" (not (Game.interact g p));
      assert_equal 1 (List.length g.Game.floor) );
    ( "full station slot refuses a second item" >:: fun _ ->
      let p = player Player.Lettucer (5, 6) in
      let g = game_with [ p ] in
      put g Display.Lettucer raw_lettuce;
      g.Game.floor <- [ (raw_lettuce, (5, 5)) ];
      assert_bool "refused" (not (Game.interact g p));
      assert_equal 1 (List.length g.Game.floor) );
    ( "assembler parts go to their own sections" >:: fun _ ->
      let p = player Player.Assembler (5, 6) in
      let g = game_with [ p ] in
      g.Game.floor <- [ (chopped_tomato, (5, 5)) ];
      assert_bool "tomato" (Game.interact g p);
      g.Game.floor <- [ (bun, (5, 5)) ];
      assert_bool "bun" (Game.interact g p);
      assert_equal ~cmp:same_items ~printer:string_of_items
        [ chopped_tomato; bun ]
        (List.map fst (Game.station_items g));
      assert_equal
        (Some (26, 2))
        (List.assoc_opt chopped_tomato (Game.station_items g));
      assert_equal (Some (28, 2)) (List.assoc_opt bun (Game.station_items g)) );
    ( "assembler can't pick up a raw ingredient" >:: fun _ ->
      let p = player Player.Assembler (5, 6) in
      let g = game_with [ p ] in
      g.Game.floor <- [ (raw_tomato, (5, 5)) ];
      assert_bool "refused" (not (Game.interact g p)) );
    ( "nothing above and not at a station does nothing" >:: fun _ ->
      let p = player Player.Lettucer (5, 5) in
      assert_bool "refused" (not (Game.interact (game_with [ p ]) p)) );
  ]

(* ---------- working at a station (interact key on the interact tile)
   ---------- *)

let work_test name role kind tile raw cooked =
  name >:: fun _ ->
  let p = player role tile in
  let g = game_with [ p ] in
  put g kind raw;
  let station_pos = Station.position (station_of g kind) in
  (* every press but the last only counts up *)
  for i = 1 to Station.presses_needed - 1 do
    assert_bool "press counted" (Game.interact ~choose:first g p);
    assert_equal
      [ (station_pos, i, Station.presses_needed) ]
      (Game.station_progress g)
  done;
  assert_equal 0 (List.length g.Game.floor);
  (* the last press finishes the job *)
  assert_bool "last press" (Game.interact ~choose:first g p);
  assert_equal ~printer:string_of_floor [ (cooked, (1, 1)) ] g.Game.floor;
  assert_equal 0 (List.length (Game.station_items g));
  assert_equal 0 (List.length (Game.station_progress g))

let assemble g =
  List.iter2
    (fun s it -> assert_bool "put" (Station.put s it))
    (assembly_sections g) Order.burger_parts

let work_tests =
  [
    work_test "lettucer chops lettuce" Player.Lettucer Display.Lettucer (4, 3)
      raw_lettuce chopped_lettuce;
    work_test "tomatoer chops tomato" Player.Tomatoer Display.Tomatoer (10, 3)
      raw_tomato chopped_tomato;
    work_test "griller cooks patty" Player.Griller Display.Griller (16, 3)
      raw_patty cooked_patty;
    ( "pressing at an empty station does nothing" >:: fun _ ->
      let p = player Player.Lettucer (4, 3) in
      assert_bool "refused" (not (Game.interact (game_with [ p ]) p)) );
    ( "can't work at another role's station" >:: fun _ ->
      let p = player Player.Tomatoer (4, 3) in
      let g = game_with [ p ] in
      put g Display.Lettucer raw_lettuce;
      assert_bool "refused" (not (Game.interact g p)) );
    ( "can't work from away from the station" >:: fun _ ->
      let p = player Player.Lettucer (5, 5) in
      let g = game_with [ p ] in
      put g Display.Lettucer raw_lettuce;
      assert_bool "refused" (not (Game.interact g p)) );
    ( "no free tile: last press fails and the item stays" >:: fun _ ->
      let p = player Player.Lettucer (4, 3) in
      let g = game_with [ p ] in
      put g Display.Lettucer raw_lettuce;
      ignore (press g p (Station.presses_needed - 1));
      fill_floor g;
      assert_bool "refused" (not (Game.interact g p));
      assert_equal [ (raw_lettuce, (4, 2)) ] (Game.station_items g) );
    ( "can't work after the round is over" >:: fun _ ->
      let p = player Player.Lettucer (4, 3) in
      let g = game_with ~time_left:0 [ p ] in
      put g Display.Lettucer raw_lettuce;
      assert_bool "refused" (not (Game.interact g p)) );
    ( "assembling a burger adds 1 to the score" >:: fun _ ->
      let p = player Player.Assembler (25, 3) in
      let g = game_with [ p ] in
      assemble g;
      List.iter
        (fun ok -> assert_bool "press counted" ok)
        (press g p (Station.presses_needed - 1));
      assert_equal ~printer:string_of_int 0 g.Game.score;
      assert_bool "last press" (Game.interact g p);
      assert_equal ~printer:string_of_int 1 g.Game.score;
      assert_equal 0 (List.length (Game.station_items g));
      assert_equal 0 (List.length g.Game.floor) );
    ( "any assembly section's tile works" >:: fun _ ->
      let p = player Player.Assembler (27, 3) in
      let g = game_with [ p ] in
      assemble g;
      ignore (press g p Station.presses_needed);
      assert_equal ~printer:string_of_int 1 g.Game.score );
    ( "assembling needs all four parts" >:: fun _ ->
      let p = player Player.Assembler (25, 3) in
      let g = game_with [ p ] in
      List.iteri
        (fun i it -> ignore (Station.put (List.nth (assembly_sections g) i) it))
        [ chopped_lettuce; chopped_tomato; cooked_patty ];
      assert_bool "refused" (not (Game.interact g p));
      assert_equal ~printer:string_of_int 0 g.Game.score );
    ( "full round trip using only keys" >:: fun _ ->
      let p = player Player.Lettucer (5, 6) in
      let g = game_with [ p ] in
      g.Game.floor <- [ (raw_lettuce, (5, 5)) ];
      List.iter
        (fun k -> assert_bool k (Game.process_move g p k))
        [ "e"; "a"; "w"; "w"; "w" ];
      assert_equal ~printer:string_of_pos (4, 3) (pos_of g Player.Lettucer);
      List.iter
        (fun ok -> assert_bool "press" ok)
        (List.init Station.presses_needed (fun _ ->
             Game.process_move g p Game.interact_key));
      assert_equal ~printer:string_of_items [ chopped_lettuce ]
        (List.map fst g.Game.floor) );
  ]

(* ---------- tick ---------- *)

let tick_tests =
  [
    ( "a tick takes one second off the clock" >:: fun _ ->
      let g = Game.init () in
      Game.tick ~choose:first g;
      assert_equal ~printer:string_of_int (Game.round_length - 1)
        g.Game.time_left );
    ( "a tick puts one of each raw item on the floor" >:: fun _ ->
      let g = Game.init () in
      Game.tick ~choose:first g;
      assert_equal ~cmp:same_items ~printer:string_of_items Order.spawnable
        (List.map fst g.Game.floor) );
    ( "items already on the floor aren't duplicated early on" >:: fun _ ->
      let g = Game.init () in
      for _ = 1 to 10 do
        Game.tick ~choose:first g
      done;
      assert_equal ~printer:string_of_int 4 (List.length g.Game.floor) );
    ( "a missing item is replaced" >:: fun _ ->
      let g = Game.init () in
      Game.tick ~choose:first g;
      g.Game.floor <- List.filter (fun (it, _) -> it <> raw_patty) g.Game.floor;
      Game.tick ~choose:first g;
      assert_bool "patty back" (List.mem_assoc raw_patty g.Game.floor) );
    ( "the round ends when time runs out" >:: fun _ ->
      let g = Game.init ~time_left:2 () in
      Game.tick ~choose:first g;
      assert_bool "not over yet" (not (Game.is_over g));
      Game.tick ~choose:first g;
      assert_bool "over" (Game.is_over g) );
    ( "ticking after the end changes nothing" >:: fun _ ->
      let g = Game.init ~time_left:0 () in
      Game.tick ~choose:first g;
      assert_equal ~printer:string_of_int 0 g.Game.time_left;
      assert_equal 0 (List.length g.Game.floor) );
    ( "the last second of a round spawns an extra item" >:: fun _ ->
      let g = Game.init ~time_left:1 () in
      Game.tick ~choose:first g;
      assert_equal ~printer:string_of_int 5 (List.length g.Game.floor) );
    ( "a full round spawns round_length / 6 extra items" >:: fun _ ->
      let g = Game.init () in
      for _ = 1 to Game.round_length do
        Game.tick ~choose:first g
      done;
      assert_equal ~printer:string_of_int
        (4 + (Game.round_length / 6))
        (List.length g.Game.floor) );
  ]

(* ---------- run everything ---------- *)

let suite =
  "game tests"
  >::: init_tests @ player_tests @ spawn_tests @ move_tests @ pick_up_tests
       @ work_tests @ tick_tests

let () = run_test_tt_main suite
