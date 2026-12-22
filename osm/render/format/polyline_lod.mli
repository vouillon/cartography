(** Long lines (GPS traces) for drawing at any zoom: simplified versions of
    them, and in each the parts that a view may show. *)

type t

val create : Map_pack.float32s -> points:int -> t
(** From points x, y, of lines separated by {!Map_pack.break} points. *)

val size : t -> int
(** The points of all the versions, one after the other, a break after each. *)

val length : t -> float
(** Of the longest line, in the unit of the coordinates. *)

val write :
  t -> xy:Map_pack.float32s -> distances:Map_pack.float32s -> first:int -> unit
(** Writes the {!size} points from point [first] on; the distances are (from the
    start, length of the line) for each point, along the whole line in every
    version. *)

val runs :
  t ->
  min_x:float ->
  min_y:float ->
  max_x:float ->
  max_y:float ->
  tolerance:float ->
  (int * int) list
(** The points to draw for this view, as (first, count) among those written: of
    the simplest version nowhere further than [tolerance] from the line. What is
    out of the view is mostly left out. *)
