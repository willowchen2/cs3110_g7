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

let emoji = function
  | Ingredient (Lettuce, Raw) -> "🥗"
  | Ingredient (Lettuce, _) -> "🥬"
  | Ingredient (Tomato, Raw) -> "🍅"
  | Ingredient (Tomato, _) -> "🔴"
  | Ingredient (Patty, Raw) -> "🥩"
  | Ingredient (Patty, _) -> "🍖"
  | Ingredient (Bun, _) -> "🍞"
  | Burger -> "🍔"

(** [spawnable] is the items that are appear on the floor at random (raw versions of all ingredients). ]*)
let spawnable : item list =
  [
    Ingredient (Lettuce, Raw);
    Ingredient (Tomato, Raw);
    Ingredient (Patty, Raw);
    Ingredient (Bun, Raw);
  ]

(** [process it] is the item that [it] becomes when a station finishes working
    on it. Returns [None] for a bun and finished burger since the item doesn't
    need any prep. Otherwise, returns Some ingredient. For example, raw lettuce
    becomes [Some (Ingredient (Lettuce, Chopped))]*)
let process = function
  | Ingredient (Lettuce, Raw) -> Some (Ingredient (Lettuce, Chopped))
  | Ingredient (Tomato, Raw) -> Some (Ingredient (Tomato, Chopped))
  | Ingredient (Patty, Raw) -> Some (Ingredient (Patty, Cooked))
  | _ -> None

(** [burger_parts] defines the four items a burger needs (including the correct
    prep state) *)
let burger_parts : item list =
  [
    Ingredient (Lettuce, Chopped);
    Ingredient (Tomato, Chopped);
    Ingredient (Patty, Cooked);
    Ingredient (Bun, Raw);
  ]

(** [is_burger_part it] is [true] if [it] is one of [burger_parts], and [false]
    otherwise. *)
let is_burger_part (it : item) : bool = List.mem it burger_parts

(** [can_assemble items] is [true] if every item in [burger_parts] appears in
    [items] at least once, and [false] otherwise. The order of [items] does not
    matter. *)
let can_assemble (items : item list) : bool =
  List.for_all (fun part -> List.mem part items) burger_parts

(* [string_of_ingredient i] is the lowercase name of ingredient [i]. *)
let string_of_ingredient = function
  | Lettuce -> "lettuce"
  | Tomato -> "tomato"
  | Patty -> "patty"
  | Bun -> "bun"

(* [string_of_prep p] is the lowercase name of preparation state [p]. *)
let string_of_prep = function
  | Raw -> "raw"
  | Chopped -> "chopped"
  | Cooked -> "cooked"

(** [to_string it] is a short lowercase description of [it], such as
    ["raw lettuce"], ["chopped tomato"], ["cooked patty"], ["bun"], or
    ["burger"]. Used for messages and as a test printer. *)
let to_string = function
  | Burger -> "burger"
  | Ingredient (Bun, _) -> "bun"
  | Ingredient (i, p) -> string_of_prep p ^ " " ^ string_of_ingredient i
