(** The stroke program, shared by the M6a renderer, the chunked renderer and the
    overlays: vertex pulling from a points texture (RG32F, [width] texels per
    row; break points, {!Map_format.Map_pack.break}, separate polylines). A draw
    of [count] points from [first] issues [6 (count - 1)] vertices with no
    attribute: vertex [k] reads the endpoints of segment [first + k / 6] with
    [texelFetch] and becomes corner [k mod 6] of a quad around it, in device
    pixels, half a width plus one pixel of margin on each side and past each
    end; the fragment shader keeps the pixels within half a width of the segment
    (a capsule), with one pixel of antialiasing. Consecutive capsules overlap
    into round joins and caps. *)

open Js_of_ocaml

type t
type pending

val start : Gl.ctx -> pending
val finish : Gl.ctx -> pending -> t
val create : Gl.ctx -> t
val quads : t -> Quads.t

type solid_prog

val create_solid :
  Gl.ctx -> name:string -> shade:string -> solid_prog * WebGL.program Js.t
(** A variant for plain round-cap strokes. [shade] defines the GLSL function
    [vec4 stroke_colour(vec4 colour)] applied before edge antialiasing. The
    returned WebGL program allows looking up its extra uniforms. *)

val use :
  ?solid:solid_prog ->
  t ->
  ppu:float ->
  rotation:float * float ->
  w:float ->
  h:float ->
  unit
(** Makes it current (program, its empty vertex array, texture unit 0) for a
    drawing buffer of [w] by [h] device pixels at [ppu] device pixels per
    Mercator metre, the map turned by a bearing (its cosine and sine,
    {!Camera.rotation}). With [solid], binds that variant for setting its
    uniforms and drawing solid strokes until the next [use]. *)

val bind_points : t -> texture:WebGL.texture Js.t -> width:int -> unit

val bind_distances : t -> texture:WebGL.texture Js.t -> width:int -> unit
(** The texture of distances along the lines (RG32F, [width] texels wide,
    {!distances_width}: per point, the distance from its polyline's first point
    and the polyline's length, {!Map_format.Dash.arc_lengths}) for dashed draws,
    on texture unit 1 ({!use} binds an empty one there). *)

val invalidate_tex1 : t -> unit
(** Marks texture unit 1 dirty after another pass binds a different texture
    there, so the next {!use} rebinds the empty placeholder. *)

val distances_width : int -> int
(** The width of a texture of distances for [n] points: the least power of 2
    whose square holds them (its last row wastes less than [2 sqrt n] texels,
    where the points' width of 1024 wasted up to 1023 per chunk). *)

val set_centre : t -> float -> float -> unit
(** The view centre in the coordinates of the bound points (float32 on the GPU:
    pass small differences). *)

type dash = {
  period : float;
      (** Device pixels at the current zoom ({!Map_format.Dash.period}). *)
  fraction : float;  (** {!Map_format.Dash.fraction}. *)
  round : bool;
  fit : bool;  (** A whole number of periods per polyline. *)
}

val draw :
  ?butt:bool ->
  ?wrapped:bool ->
  ?arrows:float * float ->
  ?double_arrows:bool ->
  ?arrow_shift:int ->
  ?chevrons:float * float ->
  ?portals:float ->
  ?bridge_shadow:float ->
  ?hedge:bool ->
  ?crossing:float ->
  ?dash:dash * int ->
  ?ramp:bool ->
  ?offset:float ->
  ?depth:float ->
  t ->
  first:int ->
  count:int ->
  colour:Map_format.Map_pack.colour ->
  half_width:float ->
  unit
(** [half_width] in device pixels; [count >= 2]. With [~ramp:true], the colours
    are those of the texture of unit 4, a row stretched along the line (by the
    bound distances), instead of [colour]. With [~hedge:true], a hedge from
    above: uneven edges and leaves (an opaque [colour]). With [~crossing:dpr],
    each polyline is one segment along a road of [half_width]: a pedestrian
    crossing there, stripes of [colour] over the road's width and darker ground
    between them. With [~butt:true], the ends of the polylines (next to a break
    point) are cut square at the end point instead of rounded (joins stay
    round); every polyline must then be followed by a break point. With
    [~wrapped:true], the range is a single closed ring whose ghost neighbour
    vertices sit at [first - 1] and [first + count], so the start/end vertex
    forms a seamless offset miter join and bisector clip identical to interior
    vertices. With [~arrows:(spacing, dpr)] (spacing in device pixels), one-way
    arrows instead of the stroke: within a road of [half_width] (half a CSS
    pixel of road left on each side of the head), in the direction of the
    points, 10 to 15 CSS pixels long, at the middle of each segment, then its
    quarters, its eighths... so that they are 0.6 to 1.2 [spacing] (at least 8
    lengths) apart: zooming never moves them, the new ones fade in between the
    others (none on segments under 0.4 [spacing]: arrows are placed per segment,
    in the fragment shader, so the cost is that of a stroke). With
    [~arrow_shift:shift], arrows are spaced along the whole polyline using the
    bound distances at [i + shift]. With [~chevrons:(spacing, dpr)], chevrons at
    fixed distances from the polyline's start (always the bound distances),
    every other one fading out when they get closer than about [spacing] device
    pixels: from 0.7 to 1.4 [spacing] apart at any zoom. With [~dash:(d, shift)]
    (and no arrows), the stroke dashed ({!Map_format.Dash}): the distances of
    point [i] are texel [i + shift] of the bound distances ({!bind_distances});
    the pattern is evaluated at the along coordinate clamped to the segment, so
    the round join at a vertex is drawn when the vertex is in a dash, not
    otherwise. With [~offset:o] (device pixels, not with arrows), the stroke [o]
    pixels to the left of the line (to the right when negative), its segments
    meeting on the bisectors of the joins (miters at most [2 o] away; at an
    inner corner, a segment shortened by at most half its length and its
    neighbour's, so no spike), each polyline's ends square to its last segment;
    a dash pattern follows the line's lengths (scaled per segment), so that it
    stays continuous and in step with the line's. *)

val premultiplied : Map_format.Map_pack.colour -> float * float * float * float

val set_colour :
  Gl.ctx ->
  [ `vec4 ] WebGL.uniformLocation Js.t ->
  Map_format.Map_pack.colour ->
  unit
(** Premultiplied. *)

(** {1 Points textures} *)

val max_width : Gl.ctx -> int
(** Largest power of two at most [min 4096 MAX_TEXTURE_SIZE]. *)

val storage : Gl.ctx -> width:int -> capacity:int -> WebGL.texture Js.t
(** An RG32F texture for [capacity] points, left bound. *)

val upload : Gl.ctx -> width:int -> Typed_array.float32Array Js.t -> int -> unit
(** [upload gl ~width view n]: the first [n] points of [view] (x, y interleaved)
    into the bound texture, row by row from the same typed array (srcOffset: no
    copy). *)

val texture :
  Gl.ctx -> width:int -> Map_format.Map_pack.float32s -> WebGL.texture Js.t
(** A texture holding exactly these points. *)

val texture_of_view :
  Gl.ctx ->
  width:int ->
  Typed_array.float32Array Js.t ->
  int ->
  WebGL.texture Js.t
(** [texture_of_view gl ~width view n]: a texture holding the first [n] points
    of [view] (uploaded from it: a view of the wasm decoder's memory, say). *)

val texture_bytes : width:int -> points:int -> int
(** GPU bytes of such a texture. *)

val width_shift : int -> int
(** The log2 of the width of a texture of points.
    @raise Invalid_argument if it is not a power of 2. *)
