(** Display alignment of a planner polyline with independently stored map ways.
*)

type roads
type t

val roads :
  Map_pack.float32s ->
  source_first:int ->
  source_count:int ->
  first:int ->
  count:int ->
  roads option
(** Copy the drawn points of one road group and locate the original vertices in
    it. The decoder's input and output buffers can then be recycled. *)

val bytes : roads -> int

val create : Map_pack.float32s -> points:int -> Map_pack.float32s -> t option
(** Original route and its independently smoothed fallback. *)

val add_chunk :
  t -> index:int -> origin_x:float -> origin_y:float -> roads list -> bool
(** Match each original segment in either direction. A chunk is inspected at
    most once per route. Returns true if the displayed path changed. *)

val matched : t -> int

val endpoint : t -> int -> (float * float) option
(** Displayed marker coordinate, if the adjacent segment was matched. *)

val polyline : t -> Map_pack.float32s * Map_pack.float32s
(** A continuous line in the original route frame and direction, and its
    distances as {!Dash.arc_lengths} gives them, but measured on the fallback: a
    place on the route keeps its distance when segments are matched, so that
    what is drawn along the line does not move. *)
