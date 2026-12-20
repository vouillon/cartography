(** Routing on the map: origin and destination markers, the profile, the route
    drawn as an overlay, and what the HUD and the test hook report. Calls
    {!Routing} synchronously (the main thread: a snap and a route take well
    under a frame, see web/README.md).

    Every route computed is logged in a preallocated ring (the last 4096), with
    what the native reference ([cch route]) needs to recompute it: the metric
    and the two query points (frame coordinates, exact [f64]), and what came
    out. *)

open Js_of_ocaml

type t

val create :
  ?dx:float ->
  ?dy:float ->
  ?prefetch:bool ->
  ?on_change:(unit -> unit) ->
  Overlay.t ->
  Routing.t ->
  profile:int ->
  t
(** Customises the profile's metric now; the others when first selected. On a
    cell pack, the skeleton of the profile's group (and its customisation) waits
    for the first point placed (M10: at country scale it is megabytes, not to be
    fetched with the map's first view), unless [prefetch] (default [false]):
    fetched now. *)

val routing : t -> Routing.t
val profile : t -> int
val profile_names : t -> string array

val set_profile : t -> int -> unit
(** Customises if needed, snaps both points again for this profile and routes.
*)

val set_point : t -> int -> float -> float -> unit
(** [set_point t slot x y]: snaps the point (frame coordinates; slot 0 origin, 1
    destination) and routes if both are set. Updates the overlays. *)

val click : t -> float -> float -> unit
(** The origin if not set, else the destination. *)

val clear : t -> unit

val clear_point : t -> int -> unit
(** Clears slot 0 (origin) or slot 1 (destination) and the active route. *)

val swap : t -> unit
(** Swaps origin and destination and reroutes if both are set. *)

val status : t -> int
(** Status of the last route: [0] found, [1] no route, [2] incomplete or
    fetching, [< 0] error. *)

val pending : t -> int
(** Number of in-flight routing cell fetches. *)

val distance_m : t -> float option
(** Route length in metres when [status = 0]. *)

val duration_s : t -> float option
(** Estimated travel duration in seconds when [status = 0]. *)

val point : t -> int -> (float * float) option
(** Query coordinates [(qx, qy)] of slot 0 or 1, if set. *)

val route_bounds : t -> (float * float * float * float) option
(** [(min_x, min_y, max_x, max_y)] in frame metres of the active route polyline
    (or of any set origin/destination points). *)

val elevation_stats :
  t -> (fx:float -> fy:float -> float option) -> (float * float) option
(** Samples the active route polyline against a DEM elevation lookup, returning
    [Some (ascent_m, descent_m)] with 3 m hysteresis smoothing when most of the
    route is covered by resident DEM tiles. *)

val marker_at : t -> Camera.t -> float * float -> int option
(** The marker under a screen position (CSS pixels), within its radius plus a
    margin; the destination first. *)

val hud_lines : t -> string list

(** {1 Test hook} *)

val log_fields : int
(** Values per log entry: metric, x0, y0, x1, y1 (query points), then the 16
    values of a [cch route] line (statuses, cost, length, points, arcs, kind,
    edges and segments of the snaps, snapped points). *)

val log : t -> Typed_array.float64Array Js.t
(** A copy of the entries logged since {!clear_log}, oldest first. *)

val clear_log : t -> unit

val state : t -> Js.Unsafe.any
(** Profile, the two points (query and snapped), the last route, timings,
    whether the views were made once ([viewsMade]) and the runtime uses the pack
    in place ([zeroCopy]). *)

val route_many : t -> Js.Unsafe.any -> Js.Unsafe.any
(** [route_many t queries]: [queries] is a JS array of
    [[metric, x0, y0, x1, y1, max_dist]]; runs each through {!Routing} (snap,
    snap, route) and returns
    [{ results: Float64Array (16 per query, as a cch route line), routes,
     sumCost, sumLength, snapMs, routeMs, viewsMade, memoryBytes }]. Leaves the
    markers as they were (snaps them again). *)

val timings : t -> Js.Unsafe.any -> runs:int -> Js.Unsafe.any
(** [timings t queries ~runs]: mean times over the queries (as for
    {!route_many}), each measured as one block to avoid the coarse clock, the
    minimum of [runs] blocks: snapping (per point), the CCH queries alone (cost
    only), unpacking and polyline (the difference with a full route); and the
    customisation of each metric, the minimum of [runs]. Returns
    [{ snapUs, queryUs, unpackUs, routeUs, customizeMs: [...], count }]. *)
