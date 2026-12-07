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

val round_length : int
(** [round_length] is the default length of a round, in seconds (300). *)

val interact_key : string
(** [interact_key] is the key that picks up items and works at a station,
    currently "e". *)

val presses_needed : int
(** [presses_needed] is how many interact presses a station needs to finish one
    job, currently 5. *)

val init : ?time_left:int -> unit -> t
(** [init ?time_left ()] is a new round with no players, nothing on the floor,
    empty stations, a score of 0, and OPTIONAL [time_left] seconds remaining
    (used mostly for testing purposes; normally leave out to default to
    [round_length]). Requires: [time_left >= 0]. *)

val station_items : t -> (Order.item * Display.pos) list
(** [station_items game] is every item held in a station slot in [game], paired
    with the position of the station tile it belongs to. For the assembly
    station, each part is paired with the position of its own section. *)

val station_progress : t -> (Display.pos * int * int) list
(** [station_progress game] is [(pos, presses, needed)] for every station in
    [game] whose current job has been started, where [pos] is the station tile,
    [presses] is the number of presses so far, and [needed] is needed to
    complete the action. *)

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
    has not player, not a station, and no item on it. *)

val spawn_item : ?choose:(int -> int) -> t -> Order.item -> bool
(** [spawn_item ?choose game it] places [it] on a random free tile (using
    [List.nth tiles (choose (List.length tiles))]) and returns [true]. Returns
    [false] and leaves [game] unchanged if there are no free tiles.

    [?choose] is optional and is a tile for the item is chosen. If left out, the
    tile is chosen randomly. Tests can pass a fixed function such as
    [(fun _ -> 0)] to make placement predictable. *)

val process_move : t -> Player.t -> string -> bool
(** [process_move game p key] handles one keypress from the player with [p]'s
    role (valid keys: "w,a,s,d" for movmement or "e" for interact). Returns true
    if [game] changed, otherwise an invalid key was pressed and false is
    returned. *)

val interact : ?choose:(int -> int) -> t -> Player.t -> bool
(** [interact ?choose game p] does the interact action for the player with [p]'s
    role. If an item they're allowed to pick up is directly above them and their
    station's slot for it is empty, it moves to that slot. Otherwise, if they're
    on their station's interact tile with a job to do, it adds one press; on the
    last press, the finished item is placed on a free tile (a burger also adds 1
    to the score). [?choose] picks that tile; random if left out. Returns [true]
    if anything happened, [false] otherwise. *)

val tick : ?choose:(int -> int) -> t -> unit
(** [tick ?choose game] advances [game] by one second: [time_left] decreases by
    1, any raw item missing from the floor is replaced, and extra random raw
    items spawn at a rate that grows from none at the start to one every 3
    seconds at the end of a [round_length] round. [?choose] picks tiles and
    which extra items spawn; random if left out. Does nothing if the round is
    over. *)
