(* The shared state of one round; Connects all the players, items on the floor,
   what each station holds, number of burgers made, and time left. The server
   owns one [Game.t] and changes it in response to player input and the passing
   of time. *)

type station_state = {
  station : Display.station;
  mutable slot : Order.item option;
  mutable presses : int;
}
(** [station_state] keeps track of what kind of station it is, the item sitting
    in it (potentially none), and how many times the interact key has been
    pressed on the current job*)

type t = {
  mutable players : Player.t list;
  mutable floor : (Order.item * Display.pos) list;
  stations : station_state list;
  mutable score : int;
  mutable time_left : int;
}
(** [t] is the state of one round. *)

(** [round_length] is the default length of a round, in seconds (300). *)
let round_length = 300
(** [interact_key] is the key that picks up items and works at a station, currently "e". *)
let interact_key = "e"

(** [presses_needed] is how many interact presses a station needs to finish one
    job, currently 5. *)
let presses_needed = 5 

(* ---------- private helpers (not in game.mli) ---------- *)

(* [direction_of_key key] returns the one square change in position as (dx, dy)
   for a movement key, or [None] if [key] isn't a movement key. *)
let direction_of_key = function
  | "w" -> Some Player.Up
  | "s" -> Some Player.Down
  | "a" -> Some Player.Left
  | "d" -> Some Player.Right
  | _ -> None

(* [station_kind_of_role r] is the station a player with role [r] works at.
   TEMPORARY: remove once Player's roles are renamed to match the stations. *)
let station_kind_of_role = function
  | Player.Lettucer -> Display.Lettucer
  | Player.Tomatoer -> Display.Tomatoer
  | Player.Griller -> Display.Griller
  | Player.Assembler -> Display.Assembler

(* [same_player p q] is true if [p] and [q] have the same role, i.e. they are
   the same player in the game. *)
let same_player p q = Player.role p = Player.role q

(* [find_player game p] is the current record of the player in [game] with the
   same role as [p], or [None] if there is none. The record in [game] is used
   rather than [p] because [p] may be an outdated copy. *)
let find_player game p = List.find_opt (same_player p) game.players

(* [item_at game pos] is true if some item is lying on the floor at [pos]. *)
let item_at game pos = List.exists (fun (_, q) -> q = pos) game.floor

(* [occupied game pos] returns true if the given [pos] coordinates are already
   occupied by a different player in the [game].*)
let occupied game pos =
  List.exists (fun q -> Player.position q = pos) game.players


(* [remove_floor_item game pos] removes the floor item at [pos], if any. *)
let remove_floor_item game pos =
  game.floor <- List.filter (fun (_, q) -> q <> pos) game.floor

(* [assembly_sections game] is the assembly station's sections, left to right
   (the order they appear in [Display.stations]). *)
let assembly_sections game =
  List.filter (fun s -> s.station.Display.kind = Display.Assembler) game.stations

(* [section_for game it] is the assembly section that holds burger part [it]:
   the i-th section holds the i-th item of [Order.burger_parts]. [None] if
   [it] is not a burger part. *)
let section_for game it =
  let rec index i = function
    | [] -> None
    | part :: rest -> if part = it then Some i else index (i + 1) rest
  in
  match index 0 Order.burger_parts with
  | None -> None
  | Some i -> List.nth_opt (assembly_sections game) i

(* [can_pick_up kind it] is true if a player at a station of kind [kind] may
   pick up [it]. TEMPORARY until Gurnoor's pick-up rules exist. *)
let can_pick_up kind it =
  match (kind, it) with
  | Display.Lettucer, Order.Ingredient (Order.Lettuce, Order.Raw)
  | Display.Tomatoer, Order.Ingredient (Order.Tomato, Order.Raw)
  | Display.Griller, Order.Ingredient (Order.Patty, Order.Raw) ->
      true
  | Display.Assembler, _ -> Order.is_burger_part it
  | _ -> false

(* [destination game kind it] is the station slot that [it] goes to when a
   player at a station of kind [kind] picks it up, or [None] if they can't. *)
let destination game kind it =
  if not (can_pick_up kind it) then None
  else
    match kind with
    | Display.Assembler -> section_for game it
    | _ ->
        List.find_opt (fun s -> s.station.Display.kind = kind) game.stations

(* ---------- functions in game.mli ---------- *)

(** [init ?time_left ()] is a new round with no players, nothing on the floor,
    empty stations, a score of 0, and OPTIONAL [time_left] seconds remaining
    (used mostly for testing purposes; normally leave out to default to
    [round_length]). Requires: [time_left >= 0]. *)
let init ?(time_left = round_length) () =
  { players = []; floor = [];     stations =
      List.map
        (fun st -> { station = st; slot = None; presses = 0 })
        Display.stations; score = 0; time_left }

(** [station_items game] is every item held in a
    station slot in [game], paired with the position of the station tile it
    belongs to. For the assembly station, each part is paired with the position
    of its own section. *)
let station_items (game : t) =   List.filter_map
    (fun s -> Option.map (fun it -> (it, s.station.Display.pos)) s.slot)
    game.stations

(** [station_progress game] is [(pos, presses, needed)] for every station in
    [game] whose current job has been started, where [pos] is the station tile,
    [presses] is the number of presses so far, and [needed] is needed to
    complete the action. *)
let station_progress game =
  List.filter_map
    (fun s ->
      if s.presses > 0 then
        Some
          ( s.station.Display.pos,
            s.presses,
            presses_needed )
      else None)
    game.stations

(** [is_over game] is [true] if [time_left game = 0], and [false] otherwise. *)
let is_over (game : t) = game.time_left = 0

(** [add_player game p] returns true if the player [p] was added successful to
    the end of the player list in the [game]. A player can't be added if [game]
    already has 4 players or a player with the same role as [p] already exists,
    in that case [game] is unchanged and it returns false. *)
let add_player (game : t) (p : Player.t) =
  if List.length game.players >= 4 then false
  else if List.exists (same_player p) game.players then false
  else begin
    game.players <- game.players @ [ p ];
    true
  end

(** [remove_player game p] removes the player with the same role as [p] from
    [game], so that role can be chosen again. Items on the floor and in stations
    are not changed. Does nothing if no player in [game] has that role. *)
let remove_player (game : t) (p : Player.t) =
  game.players <- List.filter (fun q -> not (same_player q p)) game.players

(** [free_tiles game] is every position in [game] where an item can be placed:
    walkable floor with walkable floor below it, not a station's interact
    tile, and with no player or item on it. *)
let free_tiles (game : t) =
  List.init Display.height (fun y -> List.init Display.width (fun x -> (x, y)))
  |> List.concat
  |> List.filter (fun (x, y) ->
      Display.is_walkable (x, y)
      && Display.is_walkable (x, y + 1)
      && Display.station_at_interact (x, y) = None
      && (not (occupied game (x, y)))
      && not (item_at game (x, y)))

(** [spawn_item ?choose game it] places [it] on a random free tile (using
    [List.nth tiles (choose (List.length tiles))]) and returns [true]. Returns
    [false] and leaves [game] unchanged if there are no free tiles.

    [?choose] is optional and is a tile for the item is chosen. If left out, the
    tile is chosen randomly. Tests can pass a fixed function such as
    [(fun _ -> 0)] to make placement predictable. *)
let spawn_item ?(choose = Random.int) (game : t) (it : Order.item) =
  match free_tiles game with
  | [] -> false
  | tiles ->
      let pos = List.nth tiles (choose (List.length tiles)) in
      game.floor <- game.floor @ [ (it, pos) ];
      true

(* [move_player game p key] moves the player with [p]'s role one tile in the
   direction of [key] ("w", "a", "s", "d") if that tile is free. Returns
   whether the player moved. *)
let move_player (game : t) (p : Player.t) (key : string) =
  if is_over game then false
  else
    match (find_player game p, direction_of_key (String.trim key)) with
    | Some cur, Some dir ->
        let moved = Player.move cur dir in
        let target = Player.position moved in
        if
          Display.is_walkable target
          && (not (occupied game target))
          && not (item_at game target)
        then begin
          (* records are immutable, so replace this player's record in
             game.players with the moved copy *)
          game.players <-
            List.map
              (fun q -> if same_player q p then moved else q)
              game.players;
          true
        end
        else false
    | _ -> false



(* [try_pick_up game kind (x, y)] tries to move the floor item directly above
   (x, y) into the matching slot of a station of kind [kind]. *)
let try_pick_up game kind (x, y) =
  let above = (x, y - 1) in
  match List.find_opt (fun (_, q) -> q = above) game.floor with
  | None -> false
  | Some (it, _) -> (
      match destination game kind it with
      | Some s when s.slot = None ->
          remove_floor_item game above;
          s.slot <- Some it;
          s.presses <- 0;
          true
      | _ -> false)

(* [work_prep ~choose game s] presses once at Lettucer/Tomatoer/Griller station
   [s]. On the last press, the processed item is placed on the floor and the
   slot is emptied. *)
let work_prep ~choose game s =
  match s.slot with
  | None -> false
  | Some it -> (
      match Order.process it with
      | None -> false
      | Some out ->
          if s.presses + 1 < presses_needed then begin
            s.presses <- s.presses + 1;
            true
          end
          else if spawn_item ~choose game out then begin
            s.slot <- None;
            s.presses <- 0;
            true
          end
          else false)

(* [work_assembly ~choose game] presses once at the assembly station. Only
   counts when all four sections are filled; the count is kept on the first
   section. On the last press, a burger is placed on the floor, every section
   is emptied, and the score goes up by 1. *)
let work_assembly ~choose game =
  let sections = assembly_sections game in
  let parts = List.filter_map (fun s -> s.slot) sections in
  match sections with
  | [] -> false
  | counter :: _ ->
      if not (Order.can_assemble parts) then false
      else if counter.presses + 1 < presses_needed then begin
        counter.presses <- counter.presses + 1;
        true
      end
      else if spawn_item ~choose game Order.Burger then begin
        List.iter
          (fun s ->
            s.slot <- None;
            s.presses <- 0)
          sections;
        game.score <- game.score + 1;
        true
      end
      else false

(* [try_work ~choose game kind pos] presses once at the station whose interact
   tile is [pos], if that station is of kind [kind]. *)
let try_work ~choose game kind pos =
  match Display.station_at_interact pos with
  | Some st when st.Display.kind = kind -> (
      match kind with
      | Display.Assembler -> work_assembly ~choose game
      | _ -> (
          match
            List.find_opt
              (fun s -> s.station.Display.pos = st.Display.pos)
              game.stations
          with
          | Some s -> work_prep ~choose game s
          | None -> false))
  | _ -> false

(** [interact ?choose game p] does the interact action for the player with
    [p]'s role. If an item they're allowed to pick up is directly above them
    and their station's slot for it is empty, it moves to that slot. Otherwise,
    if they're on their station's interact tile with a job to do, it adds one
    press; on the last press, the finished item is placed on a free tile (a
    burger also adds 1 to the score). [?choose] picks that tile; random if left
    out. Returns [true] if anything happened, [false] otherwise. *)
  let interact ?(choose = Random.int) game p =
  if is_over game then false
  else
    match find_player game p with
    | None -> false
    | Some cur ->
        let kind = station_kind_of_role (Player.role cur) in
        let x, y = Player.position cur in
        if item_at game (x, y - 1) then try_pick_up game kind (x, y)
        else try_work ~choose game kind (x, y)

(** [process_move game p key] handles one keypress from the player with [p]'s
    role (valid keys: "w,a,s,d" for movmement or "e" for interact). Returns true
    if [game] changed, otherwise an invalid key was pressed and false is
    returned. *)
let process_move (game: t) (p: Player.t) (key : string) =
  if String.trim key = interact_key then interact game p
  else move_player game p key

(** [extra_spawns_by elapsed] is how many extra items have spawned [elapsed]
   seconds into a round. The spawn rate grows steadily from 0 at the start to
   1 item every 3 seconds at the end, so halfway it is half that speed. *)
let extra_spawns_by elapsed = elapsed * elapsed / (6 * round_length)

(** [tick ?choose game] advances [game] by one second: [time_left] decreases
    by 1, any raw item missing from the floor is replaced, and extra random raw
    items spawn at a rate that grows from none at the start to one every 3
    seconds at the end of a [round_length] round. [?choose] picks tiles and
    which extra items spawn; random if left out. Does nothing if the round is
    over. *)
let tick ?(choose = Random.int) game =
  if not (is_over game) then begin
    let before = extra_spawns_by (max 0 (round_length - game.time_left)) in
    game.time_left <- game.time_left - 1;
    let after = extra_spawns_by (max 0 (round_length - game.time_left)) in
    (* keep at least one of each raw item on the floor *)
    List.iter
      (fun it ->
        if not (List.exists (fun (i, _) -> i = it) game.floor) then
          ignore (spawn_item ~choose game it))
      Order.spawnable;
    (* extra random raw items, more and more often as the round goes on *)
    for _ = 1 to after - before do
      let it =
        List.nth Order.spawnable (choose (List.length Order.spawnable))
      in
      ignore (spawn_item ~choose game it)
    done
  end