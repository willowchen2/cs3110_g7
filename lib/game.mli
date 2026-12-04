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

val round_length : int
(** [round_length] is the default length of a round, in seconds (300). *)

val init : ?time_left:int -> unit -> t
(** [init ?time_left ()] is a new round with no players, nothing on the floor,
    empty stations, a score of 0, and OPTIONAL [time_left] seconds remaining
    (used mostly for testing purposes; normally leave out to default to
    [round_length]). Requires: [time_left >= 0]. *)

val station_items : t -> (Order.item * Display.pos) list
(** [station_items game] is every item held in a station slot in [game], paired
    with the position of the station tile it belongs to. For the assembly
    station, each part is paired with the position of its own section. *)

val is_over : t -> bool
(** [is_over game] is [true] if [time_left game = 0], and [false] otherwise. *)

val add_player : t -> Player.t -> bool
(** [add_player game p] returns true if the player [p] was added successful to
    the end of the player list in the [game]. A player can't be added if [game]
    already has 4 players or a player with the same role as [p] already exists,
    in that case [game] is unchanged and it returns false. *)

val remove_player : t -> Player.t -> unit
(** [remove_player game p] removes the player with the same role as [p] from
    [game], so that role can be chosen again. Items on the floor and in stations
    are not changed. Does nothing if no player in [game] has that role. *)

val free_tiles : t -> Display.pos list
(** [free_tiles game] is every positioin in [game] that is walkable floor and
    has not player and no item on it. *)

val spawn_item : ?choose:(int -> int) -> t -> Order.item -> bool
(** [spawn_item ?choose game it] places [it] on a random free tile (using
    [List.nth tiles (choose (List.length tiles))]) and returns [true]. Returns
    [false] and leaves [game] unchanged if there are no free tiles.

    [?choose] is optional and is a tile for the item is chosen. If left out, the
    tile is chosen randomly. Tests can pass a fixed function such as
    [(fun _ -> 0)] to make placement predictable. *)

val process_move : t -> Player.t -> string -> bool
(** [process_move game p key] returns true if [key] is a valid keyboard
    character: "w","a","s","d" for movemment or "c","f","a","PLACEHOLDER" for
    the appropriate task based on the role of the [player]. If valid, the
    respective move (one square in the direction) or task of the player in the
    [game] is completed. Other keys are ignored and false is returned. Note
    their current position is read from game.plaers, not from [p] because of
    mutability complications. *)

val interact : ?choose:(int -> int) -> t -> Player.t -> bool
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

val tick : ?choose:(int -> int) -> t -> unit
(** [tick ?choose game] advances [game] by one second: [time_left] decreases by
    1, and each item in [Order.spawnable] that is not currently on the floor is
    placed based on [?choose] which is an optional way to choose the tiles and
    if left out, tiles are randomly chosen. Does nothing if the round is already
    over. *)
