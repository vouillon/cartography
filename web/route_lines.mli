(** How a route and its alternatives, under it, are drawn and touched. *)

open Map_format

type colours = { inline : Map_pack.colour; casing : Map_pack.colour }
type batches = (Map_pack.colour * float * Overlay.style) list

val route_colours : colours
(** Those of the viewer: violet. *)

val alternative_colours : colours
(** Grey. *)

val route : colours -> batches
(** For {!Overlay.set_route}. *)

val alternative : colours -> batches

val on_route : Camera.t -> Polyline.t -> float * float -> (int * float) option
(** At this point of the screen: as {!Polyline.nearest}. The line is in the
    frame of the map. *)

val alternative_at :
  Camera.t ->
  touch:bool ->
  route:Polyline.t ->
  ('a * Polyline.t) list ->
  float * float ->
  'a option
(** The alternative at this point of the screen: none on the route. [touch]: a
    finger is less precise. *)
