type t = {
  info : Display.station;
  mutable slot : Order.item option;
  mutable presses : int;
}

let presses_needed = 5

let create kind = { info = kind; slot = None; presses = 0 }

let kind s = s.info.Display.kind

let position s = s.info.Display.pos

let slot s = s.slot

let presses s = s.presses

let put s it =
  match s.slot with
  | Some _ -> false
  | None -> s.slot <- Some it; s.presses <- 0; true

let output s = 
  match s.slot with
  | None -> None
  | Some item -> Order.process item

let is_last_press s = s.presses + 1 >= presses_needed

let add_press s =
  if s.slot <> None && not (is_last_press s) then s.presses <- s.presses + 1

let clear s = s.slot <- None; s.presses <- 0