(** Favourite places: kept in the browser ([localStorage], one list for every
    map), starred on the map, and listed in a drawer. A place is identified by
    its position, rounded to 5 decimals (about a metre). *)

type place = { name : string; lon : float; lat : float }
type t

val create :
  cam:Camera.t ->
  frame:Map_format.Map_pack.frame ->
  on_open:(place -> unit) ->
  on_change:(unit -> unit) ->
  t
(** [on_open]: a place chosen in the drawer. [on_change]: the list changed (here
    or in another tab). *)

val is_empty : t -> bool
val find : t -> lon:float -> lat:float -> place option

val save : t -> place -> bool
(** Adds the place, or renames it; [false] if the browser refused to store it.
*)

val remove : t -> lon:float -> lat:float -> bool

val pick : t -> float * float -> place option
(** The star at a point of the screen. *)

val update : t -> unit
(** Each frame: moves the stars with the camera. *)

val toggle_drawer : t -> unit
