type pos = int * int

type station_kind =
  | Lettucer
  | Tomatoer
  | Griller
  | Assembler

type station = {
  kind : station_kind;
  pos : pos;
  interact_tile : pos;
  symbol : char;
}

let kitchen_map =
  [
    "__________________________________";
    "|  ___   ___   ___      ______   |";
    "|  |L|   |T|   |G|      |AAAA|   |";
    "|  | |   | |   | |      |    |   |";
    "|                                |";
    "|                                |";
    "|                                |";
    "|                                |";
    "|                                |";
    "|                                |";
    "|                                |";
    "|                                |";
    "|________________________________|";
  ]

let height = List.length kitchen_map
let width = String.length (List.hd kitchen_map)

(* Every cell renders as 2 terminal columns so walls and emojis stay aligned *)
let tile_to_emoji = function
  | '_' -> "__"
  | '|' -> "| "
  | 'L' -> "🔪"
  | 'T' -> "🪓"
  | 'G' -> "🔥"
  | 'A' -> "🥣"
  | ' ' -> "  "
  | c -> String.make 1 c ^ " "

let gen_map () =
  kitchen_map
  |> List.map (fun row ->
      Array.init (String.length row) (fun x -> tile_to_emoji row.[x]))
  |> Array.of_list

(*helper function to check boundaries*)
let in_bounds (x, y) = x >= 0 && y >= 0 && x < width && y < height
let char_at (x, y) = (List.nth kitchen_map y).[x]

let kind_of_char = function
  | 'L' -> Some Lettucer
  | 'T' -> Some Tomatoer
  | 'G' -> Some Griller
  | 'A' -> Some Assembler
  | _ -> None

(* Extract stations and their standing interact tiles (x, y + 1) from
   kitchen_map *)
let stations : station list =
  let acc = ref [] in
  for y = 0 to height - 1 do
    for x = 0 to width - 1 do
      let sym = char_at (x, y) in
      match kind_of_char sym with
      | Some kind ->
          acc :=
            { kind; pos = (x, y); interact_tile = (x, y + 1); symbol = sym }
            :: !acc
      | None -> ()
    done
  done;
  List.rev !acc

let station_at (p : pos) : station option =
  List.find_opt (fun s -> s.pos = p) stations

let station_at_interact (p : pos) : station option =
  List.find_opt (fun s -> s.interact_tile = p) stations

let is_walkable ((x, y) as p) = in_bounds p && char_at (x, y) = ' '

let start_pos = function
  | Lettucer -> (4, 5)
  | Tomatoer -> (10, 5)
  | Griller -> (16, 5)
  | Assembler -> (25, 5)

let avatar_to_emoji c =
  match Char.lowercase_ascii c with
  | 'l' | 'd' -> "👩‍🌾"
  | 't' | 'c' -> "👨‍🎨"
  | 'g' | 'f' -> "👩‍🍳"
  | 'a' -> "🤖"
  | _ -> String.make 1 c ^ " "

let update_map ?(station_items = []) ?(floor_items = []) avatars =
  let grid = gen_map () in
  let draw items =
    List.iter
      (fun (glyph, ((x, y) as p)) -> if in_bounds p then grid.(y).(x) <- glyph)
      items
  in
  draw station_items;
  draw floor_items;
  draw (List.map (fun (c, p) -> (avatar_to_emoji c, p)) avatars);
  grid |> Array.to_list
  |> List.map (fun row -> String.concat "" (Array.to_list row))
  |> String.concat "\n"

let render_hud ~time_left ~score ~tickets =
  let top_bar =
    Printf.sprintf "⏱️  Time: %ds   |   🍔 Burgers Made: %d" time_left score
  in
  let ticket_bar =
    if tickets = [] then "📋 Orders: None"
    else "📋 Orders: " ^ String.concat " | " tickets
  in
  top_bar ^ "\n" ^ ticket_bar

let render_game_over ~score =
  Printf.sprintf
    "\027[H\027[2J\027[3J==================================\n\
    \           🏁 GAME OVER! 🏁        \n\
     ==================================\n\
     🍔 Final Burgers Made: %d\n\n\
     Press Ctrl+C to exit.\n"
    score

let game_title =
  "====================================================================\n\
  \                         🐪🍔  CamlChefs  🍔🐪                        \n\
   ====================================================================\n"

let instructions_banner =
  game_title
  ^ "\n\
     Welcome to CamlChefs! Work together to prep & assemble burgers before the \
     clock runs out:\n\
     • Move: WASD | Interact/Pick up/Drop: E, do it x5 at your station | Quit: \
     Q or Ctrl+C\n\
     • Roles: 👩‍🌾 Lettucer (🔪), 👨‍🎨 Tomatoer (🪓), 👩‍🍳 Griller (🔥), 🤖 Assembler (🥣)\n\
     ----------------------------------------------------------------------------------------------"

let render_screen ?(station_items = []) ?(floor_items = []) ?(hud = "") avatars
    =
  print_string "\027[H\027[2J\027[3J";
  print_endline game_title;
  print_string (update_map ~station_items ~floor_items avatars);
  print_newline ();
  if hud <> "" then print_endline hud;
  flush stdout

let enable_raw_mode () =
  let old = Unix.tcgetattr Unix.stdin in
  Unix.tcsetattr Unix.stdin Unix.TCSANOW
    { old with Unix.c_icanon = false; c_echo = false };
  at_exit (fun () -> Unix.tcsetattr Unix.stdin Unix.TCSANOW old)

let read_key () = input_char stdin
