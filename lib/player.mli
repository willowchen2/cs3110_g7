(** A player in the game: a name, a role, and a position on the map. *)

type role =
  | Lettucer
  | Tomatoer
  | Griller
  | Assembler

type direction =
  | Up
  | Down
  | Left
  | Right

type t

val create : string -> role -> int * int -> t
(** [create name role pos] is a new player called [name] with role [role],
    standing at position [pos] = (x, y). *)

val name : t -> string
(** [name p] is the name of player [p]. *)

val role : t -> role
(** [role p] is the role of player [p]. *)

val position : t -> int * int
(** [position p] is the (x,y) position of player [p]. *)

val move : t -> direction -> t
(** [move p dir] is [p] moved one tile in direction [dir]. It does not check for
    walls or other players. *)

val avatar : t -> char
(** [avatar p] is the character drawn on screen for [p], based on its role: 'D',
    'C', 'F', or 'A'. *)

val role_to_string : role -> string
(** [role_to_string r] is the name of role [r] as a string, e.g. "Chopper". *)

val next_role : role list -> role option
(** [next_role taken] is [Some r] where [r] is the first role not in [taken], or
    [None] if all four roles are taken. *)

val can_pick_up : role -> Order.item -> bool
(** [can_pick_up r it] is [true] if a player with role [r] may pick up [it]:
    Lettucer takes raw lettuce, Tomatoer raw tomato, Griller raw patty, and
    Assembler any burger part. *)