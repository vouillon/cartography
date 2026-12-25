(** The elevation profile of a route or a track: the heights along it, their
    ascent and descent, and a chart for the route panel. Pointing at the chart
    (or the arrow keys on it) gives the distance, height and slope there, and
    marks the place on the map.

    Heights come from the terrain tiles in memory, which change with the view:
    each sample keeps the finest height seen for it while the route lasts. *)

open Js_of_ocaml

type t

val create : Camera.t -> Marks.t -> t

val element : t -> Dom_html.divElement Js.t
(** To put in the route panel. *)

val resample :
  int -> (int -> float * float * float) -> (float * float * float) list
(** [resample n point]: the line of the points 0 to [n - 1] (frame coordinates
    and height, nan if unknown; a {!Map_format.Map_pack.break} between segments)
    at equal steps of about 30 units, or 4,000 steps if long, both ends
    included. *)

val set_route :
  ?scale:float array ->
  t ->
  key:int * int * float ->
  length_m:float ->
  (unit -> (float * float * float) list) ->
  unit
(** The line {!resample}d, asked for only when [key] is not that of the last.
    Heights known are kept; the others are for {!sample} to find. With [scale]
    ({!climb_scale}; default empty), the climbs show in colour, with a key. *)

val climb_scale : profile:string -> float array
(** The slopes, in %, from which a climb has the first, second and third colour
    for a routing profile; empty by car. *)

val clear : t -> unit

val climb_colour : int -> (int * int * int) option
(** Of a level of {!climbs}; none for 0: flat, downhill or unknown. *)

val climbs : t -> int array
(** The level of steepness at each sample, in blocks long enough to be seen;
    empty for a route without [scale]. *)

val sample : t -> (fx:float -> fy:float -> (float * int) option) -> bool
(** Whether some changed. Looks the heights up again (with their level: finer
    replaces coarser) and redraws the chart if some changed. *)

val redraw : t -> unit
(** The panel was shown: its width may differ. *)

val format_distance : float -> string

val climb : t -> (float * float) option
(** Ascent and descent in metres, changes under 3 m left out, when the height of
    most of the route is known. *)

val put : t -> visible:bool -> unit
(** Each frame: the place pointed at, on the map. *)
