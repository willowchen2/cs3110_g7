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

(*TO-DO: implement functions required by order.mli !!!!!!!!!!!!*)

(** [spawnable] is the items that appear on the floor at random. For example:
    [ [Ingredient (Lettuce, Raw)], [Ingredient (Tomato, Chopped)] ]*)
let spawnable : item list = []

(** [process it] is the item that [it] becomes when a station finishes working
    on it. Returns [None] for a bun and finished burger since the item doesn't
    need any prep. Otherwise, returns Some ingredient. For example, raw lettuce
    becomes [Some (Ingredient (Lettuce, Chopped))]*)
let process (it : item) : item option = None

(** [burger_parts] defines the four items a burger needs (including the correct
    prep state): [Ingredient (Lettuce, Chopped)],
    [Ingredient (Tomato, Chopped)], [Ingredient (Patty, Cooked)], and
    [Ingredient (Bun, Raw)]. *)
let burger_parts : item list = []

(** [is_burger_part it] is [true] if [it] is one of [burger_parts], and [false]
    otherwise. *)
let is_burger_part (it : item) : bool = false

(** [can_assemble items] is [true] if every item in [burger_parts] appears in
    [items] at least once, and [false] otherwise. The order of [items] does not
    matter. *)
let can_assemble (items : item list) : bool = false

(** [to_string it] is a short lowercase description of [it], such as
    ["raw lettuce"], ["chopped tomato"], ["cooked patty"], ["bun"], or
    ["burger"]. Used for messages and as a test printer. *)
let to_string (it : item) : string = "not implemented"
