(** One workstation in the kitchen: which kind it is, where it is, the item
    sitting in it (if any), and how many presses the current job has had. *)

type t
(** [t] is a station. It is mutable: [put], [add_press], and [clear] change it
    in place. *)

val presses_needed : int
(** [presses_needed] is how many interact presses a station needs to finish one
    job, currently 5. *)

val create : Display.station -> t
(** [create info] is a new station described by [info], with an empty slot and
    0 presses. *)

val kind : t -> Display.station_kind
(** [kind s] is the kind of station [s], e.g. [Display.Griller]. *)

val position : t -> Display.pos
(** [position s] is the map position of [s]. *)

val slot : t -> Order.item option
(** [slot s] is [Some it] if [s] currently holds [it], and [None] if it is
    empty. *)

val presses : t -> int
(** [presses s] is the number of presses the item in [s] has had so far. It is
    0 for an empty station and never more than [presses_needed - 1]. *)

val put : t -> Order.item -> bool
(** [put s it] places [it] in the slot of [s] and resets its presses to 0, then
    returns [true]. Returns [false] and leaves [s] unchanged if the slot is
    occupied. Does not check for correct item going to the correct station. *)

val output : t -> Order.item option
(** [output s] is the item that [s] will produce when its job finishes:
    [Order.process] of the item in the slot. It is [None] if the slot is empty
    or the item needs no work (a bun or a burger). *)

val is_last_press : t -> bool
(** [is_last_press s] is [true] if one more press would finish the job, i.e.
    [presses s + 1 >= presses_needed]. *)

val add_press : t -> unit
(** [add_press s] adds one press to [s]. It does nothing if the slot is empty or
    if [is_last_press s] is already [true], so presses never reach 
    [presses_needed]. *)

val clear : t -> unit
(** [clear s] empties the slot of [s] and resets its presses to 0. *)