(* The shared state of one round; Connects all the players, items on the floor,
   what each station holds, number of burgers made, and time left. The server
   owns one [Game.t] and changes it in response to player input and the passing
   of time. *)

type t = {
  mutable players : Player.t list;
  mutable floor : (Order.item * Display.pos) list;
  (* mutable stations : Station.t list; add once Gurnoor's station.mli exists *)
  mutable score : int;
  mutable time_left : int;
}
(** [t] is the state of one round. *)

(** [round_length] is the default length of a round, in seconds (300). *)
let round_length = 300

(** [direction_of_key key] returns the one square change in position as (dx, dy)
    for a movement key, or [None] if [key] isn't a movement key. *)
let direction_of_key = function
  | "w" -> Some Player.Up
  | "s" -> Some Player.Down
  | "a" -> Some Player.Left
  | "d" -> Some Player.Right
  | _ -> None

(** [same_player p q] is true if [p] and [q] have the same role, i.e. they are
    the same player in the game. *)
let same_player p q = Player.role p = Player.role q

(** [occupied game pos] returns true if the given [pos] coordinates are already
    occupied by a different player in the [game].*)
let occupied game pos =
  List.exists (fun q -> Player.position q = pos) game.players

(** [init ?time_left ()] is a new round with no players, nothing on the floor,
    empty stations, a score of 0, and OPTIONAL [time_left] seconds remaining
    (used mostly for testing purposes; normally leave out to default to
    [round_length]). Requires: [time_left >= 0]. *)
let init ?(time_left = round_length) () =
  { players = []; floor = []; score = 0; time_left = 300 }

(** [station_items game] is every item held in a station slot in [game], paired
    with the position of the station tile it belongs to. For the assembly
    station, each part is paired with the position of its own section. *)
let station_items (game : t) = []

(** [is_over game] is [true] if [time_left game = 0], and [false] otherwise. *)
let is_over (game : t) = false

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
let remove_player (game : t) (p : Player.t) = ()

(** [free_tiles game] is every positioin in [game] that is walkable floor and
    has not player and no item on it. *)
let free_tiles (game : t) = []

(** [spawn_item ?choose game it] places [it] on a random free tile (using
    [List.nth tiles (choose (List.length tiles))]) and returns [true]. Returns
    [false] and leaves [game] unchanged if there are no free tiles.

    [?choose] is optional and is a tile for the item is chosen. If left out, the
    tile is chosen randomly. Tests can pass a fixed function such as
    [(fun _ -> 0)] to make placement predictable. *)

let spawn_item ?choose:_ (game : t) (it : Order.item) = false

(** [process_move game p key] returns true if [key] is a valid keyboard
    character: "w","a","s","d" for movemment or "c","f","a","PLACEHOLDER" for
    the appropriate task based on the role of the [player]. If valid, the
    respective move (one square in the direction) or task of the player in the
    [game] is completed. Other keys are ignored and false is returned. Note
    their current position is read from game.plaers, not from [p] because of
    mutability complications. *)
let process_move (game : t) (p : Player.t) (key : string) =
  match List.find_opt (same_player p) game.players with
  (* gets the current player based on game.players rather because mutability may
     mess it up. identifies the player within game.players based on the role. *)
  | None -> false
  | Some cur -> (
      match String.trim key with
      | k -> (
          match direction_of_key k with
          | None -> false
          | Some dir ->
              let moved = Player.move cur dir in
              let target = Player.position moved in
              if Display.is_walkable target && not (occupied game target) then begin
                (* records are immutable, so replace this player's record in
                   game.players with an updated copy *)
                game.players <-
                  List.map
                    (fun q -> if same_player q p then moved else q)
                    game.players;
                true
                (* note a newly created player must be added to game.players
                   because records are immutable. *)
              end
              else false))

(** [interact ?choose game p] performs the interact action for the player in
    [game] with the same role as [p], based on where that player is standing:

    - Pick up if an item applicable to their role lies on the tile directly
      above the player and they don't have it already at their station.
    - Work if the player is at their station with an ingredient to work on.

    [?choose] is optional and only matters when a job finishes to choose the
    tile for the finished item. If it is left out, the tile is chosen randomly.

    Returns [true] if action is performed. Returns [false] and leaves [game]
    unchanged if not performed, if no player in [game] has [p]'s role, if the
    round is over, or if a finished item has no free tile to be placed on. *)
let interact ?choose:_ (game : t) (p : Player.t) = false

(** [tick ?choose game] advances [game] by one second: [time_left] decreases by
    1, and each item in [Order.spawnable] that is not currently on the floor is
    placed based on [?choose] which is an optional way to choose the tiles and
    if left out, tiles are randomly chosen. Does nothing if the round is already
    over. *)
let tick ?choose:_ (game : t) = ()
