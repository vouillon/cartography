(** On-demand terrain for one or more regional packs. The frame update protects
    visible tiles in the GPU LRU, uploads up to four decoded slices and requests
    missing tiles. The draw pass can sample resident ancestors meanwhile. *)

type t

val create :
  ?atmosphere:bool ->
  Gl.ctx ->
  labels:bool ->
  store:Store.t option ->
  urls:string list ->
  capacity:int ->
  on_change:(unit -> unit) ->
  t

val directory : t -> Dem_stack.t option Js_of_ocaml.Promise.t
val settled : t -> bool
val ready : t -> bool

val covered : t -> bool
(** Heights are there for the whole view of the last {!update}, perhaps coarser
    ones. *)

val covered_in : t -> Map_format.Map_pack.frame -> Camera.t -> bool
(** Same as {!covered}, restricted to tiles meeting the given sub-view. *)

val update :
  ?reserve:bool ->
  ?shift:int ->
  t ->
  Map_format.Map_pack.frame ->
  Camera.t ->
  unit
(** [reserve]: for the pictures of a tilted view: keeps some coarser tiles, and
    its level when the zoom changes a little; [shift] levels coarser. *)

val stats : t -> labels:int -> Js_of_ocaml.Js.Unsafe.any

type contour = {
  x : float;
  y : float;
  tx : float;
  ty : float;
  metres : int;
  span : float;  (** Straight half-span in CSS pixels. *)
  priority : int;
  blended : bool;
  major : bool;
}
(** Position in frame metres and upright tangent in screen space. *)

val contour_step : Camera.t -> int
(** Minor contour elevation step in metres at the camera zoom (0 below z9). *)

val contours : t -> Map_format.Map_pack.frame -> Camera.t -> contour list

val set_gaps : t -> (contour * float) list -> unit
(** Cut contour strokes under the labels in the current layout. Widths are half
    the text image width in CSS pixels. *)

val shade_glsl : string
(** [vec4 shade(vec3 normal, float elevation, float contrast, out float light)],
    premultiplied; after {!light_glsl}. *)

val light_glsl : string
(** [light_delta(n)]: the light of a slope less that of flat ground, [n] being
    its normal turned to the screen. *)

val cliffs_glsl : string
(** [cliffs(slope)]: how much the contour lines are left out by {!draw} without
    [cliffs]. [line_ink]: their colour. *)

val interval : t -> Camera.t -> float
(** Between the contour lines {!draw} would draw, metres; 0 for none. *)

val draw :
  ?cliffs:bool ->
  ?shade:bool ->
  ?slopes:bool ->
  t ->
  Map_format.Map_pack.frame ->
  dark:bool ->
  ?depth:float ->
  Camera.t ->
  int
(** Draw the visible tiles, returning the number of draws. Expects premultiplied
    blending. Changes the program, VAO and texture units 0 and 1. [dark]: the
    contour ink is for a dark map. [depth]: NDC z (default 0.) for Early-Z
    rejection against closer opaque layers. Without [cliffs], no contour lines
    on the steep sides; without [shade], these lines alone. [slopes]: instead of
    all this, the way down towards the east and the north, as steep as it is
    shaded; without blending. *)

val contrast : t -> zoom:float -> float
(** For [shade_glsl]. *)

val exaggeration : t -> zoom:float -> float
(** Slope exaggeration factor used by {!draw} with [~slopes:true]. *)

type shown

val same_shown : shown -> shown -> bool

val shown_in : t -> Map_format.Map_pack.frame -> Camera.t -> shown list
(** What there is to draw, of the last {!update}, that meets another view. *)

val stamp : t -> int
(** Another number when {!draw_heights} may draw something else for the same
    view. *)

val draw_heights :
  t -> Map_format.Map_pack.frame -> Camera.t -> h0:float -> unit
(** The heights above [h0], metres, of the tiles of the last {!update}, in a
    target of floats. *)

val elevation_level_at :
  t -> Map_format.Map_pack.frame -> fx:float -> fy:float -> (float * int) option
(** {!elevation_at} with the zoom level of the tile it comes from. *)

val elevation_at :
  t -> Map_format.Map_pack.frame -> fx:float -> fy:float -> float option
(** Bilinearly interpolates the elevation in metres at map-frame coordinates
    [(fx, fy)] from the finest resident DEM tile covering it, if available. *)

val elevation_nan :
  t -> Map_format.Map_pack.frame -> fx:float -> fy:float -> float
(** Allocation-free {!elevation_at}: returns [Float.nan] when no resident tile
    covers [(fx, fy)]. *)

val elevation_above_nan :
  floor:float -> t -> Map_format.Map_pack.frame -> fx:float -> fy:float -> float
(** Like {!elevation_nan}, but if the covering tile's maximum elevation is at
    most [floor], returns that upper bound without bilinearly sampling the tile.
*)

val max_elevation : t -> float
(** Maximum elevation in metres across currently resident DEM tiles, or
    [Float.neg_infinity] when none are resident. *)

val min_elevation : t -> float
(** Minimum elevation in metres across currently resident DEM tiles, or
    [Float.infinity] when none are resident. *)

val has_steep : t -> Map_format.Map_pack.frame -> Camera.t -> bool
(** Whether any visible resident tile may have a slope steep enough for cliff
    contours, side textures, or cast mountain shadows. *)
