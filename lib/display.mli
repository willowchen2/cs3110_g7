(** Terminal rendering, map layout, and station lookup utilities for CamlChefs.
*)

type pos = int * int
(** [pos] represents the grid position using [(x, y)] integer coordinates. *)

type station_kind =
  | Lettucer
  | Tomatoer
  | Griller
  | Assembler
      (** [station_kind] represents the type of station based on the 4 possible
          ones. *)

type station = {
  kind : station_kind;
  pos : pos;
  interact_tile : pos;
  symbol : char;
}
(** [station] stores a workstation's [kind], its grid coordinate [pos], the
    adjacent standing tile [interact_tile] required to use it, and its base map
    character [symbol]. *)

val avatar_to_emoji : char -> string
(**[avatar_to_emoji] match selected avatar/player to the representative emoji*)


val instructions_banner : string
(**[instructions_banner] exposes the game instruction banner for use outside of this module*)
val game_title : string
(**[game_title] exposes the title string for use outside of this module*)

val kitchen_map : string list
(** [kitchen_map] is a list of strings (one per row) representing the kitchen
    map. *)

val width : int
(** [width] is the width of the kitchen, exposed to allow for bounds checking.
*)

val height : int
(** [height] is the height of the kitchen, exposed to allow for bounds checking.
*)

val stations : station list
(** [stations] is the list containing all workstations of type [station]. *)

val in_bounds : pos -> bool
(** [in_bounds p] returns [true] if [p] is within the grid boundaries, and
    [false] otherwise. *)

val is_walkable : pos -> bool
(** [is_walkable p] checks the in-bounds and open-floor invariant of a position
    and returns [true] if a player can walk onto [p]. *)

val station_at : pos -> station option
(** [station_at p] returns [Some s] if a station occupies [p], and [None]
    otherwise. *)

val station_at_interact : pos -> station option
(** [station_at_interact p] returns [Some s] if [p] is the standing interaction
    tile for station [s], and [None] otherwise. *)

val start_pos : station_kind -> pos
(** [start_pos kind] returns the starting floor coordinate for the player role
    corresponding to [kind]. *)

val gen_map : unit -> string array array
(** [gen_map ()] returns a fresh 2D array of 2-column UTF-8 tile strings
    generated from [kitchen_map]. *)

val update_map :
  ?station_items:(string * pos) list ->
  ?floor_items:(string * pos) list ->
  (char * pos) list ->
  string
(** [update_map ?station_items ?floor_items avatars] renders the kitchen grid as
    a newline-separated string by layering [station_items], [floor_items], and
    player [avatars] (converted to chef emojis) onto [gen_map ()]. Out-of-bounds
    positions are ignored. *)

val render_hud : time_left:int -> score:int -> tickets:string list -> string
(** [render_hud ~time_left ~score ~tickets] formats the top status bar
    displaying remaining round time in seconds, total burgers completed, and
    active order [tickets]. *)

val render_screen :
  ?station_items:(string * pos) list ->
  ?floor_items:(string * pos) list ->
  ?hud:string ->
  (char * pos) list ->
  unit
(** [render_screen ?station_items ?floor_items ?hud avatars] clears the terminal
    and prints the optional [hud] header followed by the updated kitchen grid.
*)

val render_game_over : score:int -> string
(** [render_game_over ~score] returns the formatted end-of-round summary screen
    displaying the final burger [score]. *)

val enable_raw_mode : unit -> unit
(** [enable_raw_mode ()] switches the terminal so keypresses register
    immediately without pressing Enter. *)

val read_key : unit -> char
(** [read_key ()] reads and returns the next character typed from [stdin]. *)
