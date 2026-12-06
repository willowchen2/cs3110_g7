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

type t = {
  name : string;
  role : role;
  pos : int * int;
}

let create name role pos = { name; role; pos }
let name p = p.name
let role p = p.role
let position p = p.pos

let move p dir =
  let x, y = p.pos in
  let pos =
    match dir with
    | Up -> (x, y - 1)
    | Down -> (x, y + 1)
    | Left -> (x - 1, y)
    | Right -> (x + 1, y)
  in
  { p with pos }

let avatar p =
  match p.role with
  | Lettucer -> 'L'
  | Tomatoer -> 'T'
  | Griller -> 'G'
  | Assembler -> 'A'

let role_to_string = function
  | Lettucer -> "Lettucer"
  | Tomatoer -> "Tomatoer"
  | Griller -> "Griller"
  | Assembler -> "Assembler"

let next_role taken =
  if not (List.mem Lettucer taken) then Some Lettucer
  else if not (List.mem Tomatoer taken) then Some Tomatoer
  else if not (List.mem Griller taken) then Some Griller
  else if not (List.mem Assembler taken) then Some Assembler
  else None

let can_pick_up role item =
  match (role, item) with
  | Lettucer, Order.Ingredient (Order.Lettuce, Order.Raw) -> true
  | Tomatoer, Order.Ingredient (Order.Tomato, Order.Raw) -> true
  | Griller, Order.Ingredient (Order.Patty, Order.Raw) -> true
  | Assembler, _ -> Order.is_burger_part item
  | _ -> false
