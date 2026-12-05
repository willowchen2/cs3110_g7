(* Definitions of the ingredients, their prep states, items, and the burger
   recipe. *)

type ingredient =
  | Lettuce
  | Tomato
  | Patty
  | Bun

type prep =
  | Raw
  | Chopped
  | Cooked

(** An item is either an [Ingredient (i, p)]: the ingredient [i] in preperation
    state [p] or a [Burger]: a finished burger. *)
type item =
  | Ingredient of ingredient * prep
  | Burger

val emoji : item -> string
(** [emoji it] is the emoji drawn on the map for the given item [it]. *)

val spawnable : item list
(** [spawnable] is the items that are appear on the floor at random (raw versions of all ingredients). ]*)

val process : item -> item option
(** [process it] is the item that [it] becomes when a station finishes working
    on it. Returns [None] for a bun and finished burger since the item doesn't
    need any prep. Otherwise, returns Some ingredient. For example, raw lettuce
    becomes [Some (Ingredient (Lettuce, Chopped))]*)

val burger_parts : item list
(** [burger_parts] defines the four items a burger needs (including the correct
    prep state) *)

val is_burger_part : item -> bool
(** [is_burger_part it] is [true] if [it] is one of [burger_parts], and [false]
    otherwise. *)

val can_assemble : item list -> bool
(** [can_assemble items] is [true] if every item in [burger_parts] appears in
    [items] at least once, and [false] otherwise. The order of [items] does not
    matter. *)

val to_string : item -> string
(** [to_string it] is a short lowercase description of [it], such as
    ["raw lettuce"], ["chopped tomato"], ["cooked patty"], ["bun"], or
    ["burger"]. Used for messages and as a test printer. *)
