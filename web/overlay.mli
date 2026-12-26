(** Dynamic polylines drawn on top of the map (a route, markers), with
    {!Line_program}: each layer is a points texture of fixed capacity, filled
    from a typed array ([texSubImage2D] of the rows used, from the array itself:
    no copy), and a list of batches of its points, drawn like stroke batches (a
    break point separates lines; a segment of length 0 is a disc). Points are in
    frame coordinates. *)

open Js_of_ocaml

type t
(** The layers of one map, drawn in creation order. *)

type layer

type style =
  | Stroke
  | Shadow of float
  | Chevrons of float
  | Ramp  (** As [Stroke], in the colours of {!set_ramp} if any. *)

type batch = {
  first : int;
  count : int;
  colour : Map_format.Map_pack.colour;
  width_px : float;
  style : style;
}
(** Points [first .. first + count - 1]; [width_px] in CSS pixels. *)

val create : ?smoother:Tri_wasm.t -> Gl.ctx -> t

val layer : t -> capacity:int -> layer
(** A new layer, drawn after those created before, with a texture for [capacity]
    points. *)

val set_points :
  t -> layer -> Typed_array.float32Array Js.t -> points:int -> unit
(** Uploads the first [points] points (x, y interleaved) of the array. Above the
    capacity, the texture is replaced by one twice as large (or of [points]
    points). *)

val set_lines :
  t ->
  layer ->
  Typed_array.float32Array Js.t ->
  Typed_array.float32Array Js.t ->
  points:int ->
  unit
(** As {!set_points}, with the distances that chevrons need: (from the start,
    length of the line) per point. *)

val set_route :
  t ->
  layer ->
  Typed_array.float32Array Js.t ->
  points:int ->
  smooth:bool ->
  on_align:(unit -> unit) ->
  int
(** Upload a route, optionally smoothing it and measuring distances for
    chevrons. Returns the point count for the drawing batches. *)

val set_ramp : t -> layer -> Typed_array.uint8Array Js.t option -> unit
(** RGBA colours at equal steps along the line, for the batches of style [Ramp].
*)

val set_batches : layer -> batch list -> unit

type view = {
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
  px_per_unit : float;  (** CSS pixels. *)
}

val set_select : layer -> (view -> batch list) -> unit
(** The batches chosen at each frame, for what it shows. *)

val endpoint : layer -> int -> (float * float) option
(** Display position of a marker on the matched curve. *)

val matched : layer -> int
(** Number of planner segments currently using the map geometry. *)

val align :
  t ->
  ((index:int ->
   origin_x:float ->
   origin_y:float ->
   Map_format.Route_alignment.roads list ->
   unit) ->
  unit) ->
  unit
(** Supply visible roads before drawing. Refresh the route and chevrons once if
    newly loaded chunks supplied additional matches. *)

val has_content : t -> bool
(** True if any overlay layer currently has batches or a dynamic selector. *)

val draw :
  t ->
  Line_program.t ->
  Camera.t ->
  ppu:float ->
  w:float ->
  h:float ->
  int * int
(** Draws every layer in the view: returns the draw calls and the segments.
    Leaves the line program current. *)

val draw_3d :
  t ->
  Camera.t ->
  tilt:Perspective.t ->
  ppu:float ->
  w:float ->
  h:float ->
  int * int
(** Draws every overlay layer draped directly over the 3D terrain mesh with
    depth testing against ridges and crisp native-resolution screen widths. *)
