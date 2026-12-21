(** The elevation profile of the route: the heights along it, their ascent and
    descent, and a chart for the route panel. Pointing at the chart (or the
    arrow keys on it) gives the distance, height and slope there, and marks the
    place on the map.

    Heights come from the terrain tiles in memory, which change with the view:
    each sample keeps the finest height seen for it while the route lasts. *)

open Js_of_ocaml

type t

val create : Camera.t -> t

val element : t -> Dom_html.divElement Js.t
(** To put in the route panel. *)

val set_route :
  t ->
  key:int * int * float ->
  length_m:float ->
  (unit -> (float * float) list) ->
  unit
(** The route's points at equal steps (frame coordinates), asked for only when
    [key] is not that of the last route. *)

val clear : t -> unit

val sample : t -> (fx:float -> fy:float -> (float * int) option) -> unit
(** Looks the heights up again (with their level: finer replaces coarser) and
    redraws the chart if some changed. *)

val climb : t -> (float * float) option
(** Ascent and descent in metres, changes under 3 m left out, when the height of
    most of the route is known. *)

val update : t -> visible:bool -> unit
(** Each frame: the place pointed at, on the map. *)
