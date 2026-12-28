(** Routing on the map: an origin, a destination and up to 8 stops between them,
    in order, their markers, the profile, the route drawn as an overlay, and
    what the HUD and the test hook report. Calls {!Routing} synchronously (the
    main thread: a snap and a route take well under a frame, see web/README.md).

    Every route computed is logged in a preallocated ring (the last 4096), with
    what the native reference ([cch route]) needs to recompute it: the metric
    and the two query points (frame coordinates, exact [f64]), and what came
    out. *)

open Js_of_ocaml

type t

val create :
  ?dx:float ->
  ?dy:float ->
  ?slopes:bool ->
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

(** {1 Stops}

    Numbered from 0, the origin, to {!last}, the destination; there are always
    these two places, set or not. The route is computed one leg at a time, and
    the legs between stops that did not change are kept. *)

val last : t -> int

val set_point :
  ?label:string -> ?delay_ms:float -> t -> int -> float -> float -> unit
(** [set_point t i x y]: moves stop [i] (frame coordinates), and routes if every
    stop is set. Updates the overlays. [delay_ms]: how long before the
    alternatives are looked for. *)

val set_stops : t -> (float * float) list -> unit
(** Replaces all stops in one update (at least 2 points, capped at max stops). *)

val follow : t -> float -> float -> unit
(** Moves the origin to where the user now is. An alternative that was selected
    is kept as it is while they are near it or its start. The alternatives are
    looked for only once they stay in place. *)

val click : t -> float -> float -> unit
(** The origin if not set, else the destination. *)

val clear : t -> unit

val clear_point : t -> int -> unit
(** Removes a stop; of the last two, only empties its place. *)

val swap : t -> unit
(** The stops in the other order. *)

val move_earlier : t -> int -> unit
(** Exchanges a stop with the one before it. *)

val can_add_stop : t -> bool
(** The origin and the destination are set, and there is room. *)

val insert_stop : ?label:string -> t -> int -> float -> float -> unit
(** [insert_stop t i x y]: a new stop [i], before the one of that number (from 1
    to {!last}). *)

val best_place : t -> float -> float -> int
(** Where to insert this stop for the shortest detour, as the crow flies. *)

val leg_at : t -> Camera.t -> float * float -> int option
(** The leg of the route under a screen position, if a stop can be added to it.
*)

(** {1 Alternatives}

    Between two stops, at most two other ways, looked for once the route has not
    changed for a moment and drawn in grey under it. Any change of the stops or
    of the profile starts again with the best route. *)

val alternative_at : t -> Camera.t -> touch:bool -> float * float -> int option
(** The one under a screen position, a little farther from it for a finger;
    [None] on the route, which is over them. *)

val select_alternative : t -> int -> unit
(** Makes it the route: nothing is computed, and the former route takes its
    place among the alternatives. *)

val status : t -> int
(** Status of the last route: [0] found, [1] no route, [2] incomplete or
    fetching, [< 0] error. *)

val pending : t -> int
(** Number of in-flight routing cell fetches, but those for the alternatives. *)

val distance_m : t -> float option
(** Route length in metres when [status = 0]. *)

val duration_to : t -> int -> float option
(** Travel duration in seconds from the origin to a stop, when [status = 0]. *)

val failed_leg : t -> int option
(** The first leg without a route, when [status = 1]. *)

val duration_s : t -> float option
(** Estimated travel duration in seconds when [status = 0]. *)

val point : t -> int -> (float * float) option
(** Query coordinates [(qx, qy)] of a stop, if set. *)

val label : t -> int -> string option
(** The name it was set with. *)

val route_bounds : t -> (float * float * float * float) option
(** [(min_x, min_y, max_x, max_y)] in frame metres of the active route polyline
    (or of any set origin/destination points). *)

val route_key : t -> int * int * float
(** Differs from one route computed to the next. *)

val climb_scale : t -> float array
(** {!Elevation_profile.climb_scale} of the profile; empty too with
    [slopes:false] at {!create}. *)

val set_climbs : t -> int array -> unit
(** Colours the climbs, from their levels ({!Elevation_profile.climbs}) at the
    {!samples}. *)

val samples : t -> (float * float * float) list
(** The route for {!Elevation_profile.set_route}; empty without a route. *)

val polyline : t -> (float * float) list
(** Its points, in frame coordinates. *)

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
    in place ([zeroCopy]); the searches for alternatives so far ([searches]),
    whether one is in progress ([searching]) and the longest time the last one
    held the page ([searchMs]). *)

val alternatives : t -> Js.Unsafe.any
(** The best route, then its alternatives:
    [[{ selected, cost, time, lengthDm, xy }]] (deciseconds; [xy] in frame
    coordinates). Empty without alternatives. *)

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
