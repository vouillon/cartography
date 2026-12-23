(** The map pack of M6a: one file holding a whole extract, ready to draw.

    A {!Container} with magic ["OSMPACK\000"], version 1, and these sections:

    {v
    name         type  elements   contents
    frame        f64   8          origin_x, origin_y, min_x, min_y, max_x, max_y,
                                  units_per_metre, 0
    background   f32   4          r, g, b, a of the land (nothing drawn)
    class_names  u8    bytes      style class names, each followed by '\n'
    batches      i32   8 per      class, kind, pass, z, first, count, 0, 0
                       batch
    paints       f32   12 per     r, g, b, a, width_m, min_px, max_px, extra_px,
                       batch      min_zoom, fade_zoom, 0, 0
    fill_xy      f32   2 per      fill vertices (x, y)
                       vertex
    fill_idx     u32   3 per      triangles: indices into fill_xy
                       triangle
    line_xy      f32   2 per      polylines (x, y); consecutive lines are separated
                       point      by one break point ({!break})
    v}

    {b Coordinates.} Web Mercator metres ({!Mercator}) relative to the origin
    [(origin_x, origin_y)], the rounded centre of the frame's extent, stored as
    [float32]. The farthest coordinates of the slice's extracts are 34 km from
    the origin (the maritime boundary of Monaco) and 61 km (the Rhine, north of
    Liechtenstein; [osmq render-pack] prints this figure): below 2{^ 16} m, so
    the float32 spacing is at most [2{^16-24}] m = 3.9 mm, a fortieth of a pixel
    at zoom 20 (0.15 Mercator metre per pixel), and finer near the origin, where
    the data is. The client keeps the camera relative to the same origin in
    float64 and passes only differences of the order of the extent to the GPU.
    Larger regions (M6b) need one origin per chunk; the origin of their frame is
    not the centre but a round place near it
    ([Osm_render.Build.frame_of_extent]).

    {b Batches} are the draw calls, in drawing order (increasing [z], each one a
    layer of a style class): the style table compiled to what the client needs,
    so that the client has no style of its own.
    - [kind] 0 (triangles): indices [first .. first + count - 1] of [fill_idx].
    - [kind] 1 (segments): points [first .. first + count - 1] of [line_xy],
      drawn as the [count - 1] segments between consecutive points; a segment
      touching a break point is not drawn. The stroke is [width_px] wide
      ({!width_px}) with round joins and caps.
    - [pass]: 0 fill, 1 outline (a stroke along the rings of an area class), 2
      casing, 3 inline (road casing: the same lines drawn twice, wider and
      darker first; the style puts every road casing below every road inline, so
      junctions merge).
    - [pass] 4 (arrows, chunked maps only, {!Map_manifest}): one-way arrows
      along the lines of a layer; never in a pack.
    - [min_zoom]: the batch is not drawn below this zoom; with [fade_zoom] above
      it, it fades in between ({!opacity}). [fade_zoom] was 0 in packs built
      before it (no fade).

    All batches of a class share its geometry: its triangles and its lines are
    contiguous ranges, and features are in Hilbert order within a class. *)

type colour = { r : float; g : float; b : float; a : float }
(** Components in [[0, 1]], not premultiplied. *)

type width = {
  metres : float;  (** Ground metres; 0 for a constant pixel width. *)
  min_px : float;
  max_px : float;
}

type kind = Triangles | Segments
type pass = Fill | Outline | Casing | Inline | Arrows

type dash = {
  dash_px : float;
      (** The length of a dash, CSS pixels at an integer zoom ({!Dash}); 0 with
          [round]: dots. *)
  gap_px : float;  (** The gap between two dashes, [> 0]. *)
  dash_w : float;
      (** The least length of a dash, in widths of the stroke ({!Dash.lengths}):
          the dash is [max dash_px (dash_w * width)], so that it stays a dash on
          a wide stroke; 0: [dash_px] alone (a pattern in pixels). *)
  gap_w : float;  (** The least gap, likewise, in widths; 0: [gap_px] alone. *)
  round : bool;  (** Dashes end in half discs (dots), else square. *)
  ornament : bool;
      (** The layer exists only as dashes over another stroke of its class (the
          ties of a railway, the ticks of an aerialway): a client that draws no
          dashes leaves it out, instead of drawing it solid. *)
}
(** A dash pattern along a stroke (chunked maps of manifest version 10, with
    [dash_w] and [gap_w] version 11, {!Map_manifest}; drawn by the client,
    {!Dash}). *)

type pattern_kind =
  | Hatch
      (** Parallel lines [size_px] thick, [spacing_px] apart, at [angle]. *)
  | Dots  (** Discs [size_px] across, on a grid. *)
  | Bars
      (** Short bars along [angle], [size_px] long and [thickness_px] thick, on
          a grid (wetland tufts). *)
  | Crosses
      (** Latin crosses [size_px] tall, [thickness_px] thick, on a grid. *)

type pattern = {
  kind : pattern_kind;
  spacing_px : float;
      (** CSS pixels at an integer zoom ({!Pattern}): between the lines of a
          hatch (across them), between the columns of a grid. *)
  row_px : float;  (** Between the rows of a grid; unused by a hatch. *)
  size_px : float;
  thickness_px : float;  (** Of bars and crosses; unused otherwise. *)
  angle : float;
      (** Degrees, counter-clockwise from east: the direction of the lines of a
          hatch, of bars. *)
  stagger : bool;
      (** A grid's odd rows shifted by half a column (a quincunx). *)
}
(** An area pattern (chunked maps of manifest version 13, {!Map_manifest}; drawn
    by the client, {!Pattern}): marks of the paint's colour drawn over a fill,
    anchored on the ground. *)

type offset = {
  ref_width : width;
      (** A width, clamped as a stroke's ({!width_px} without [extra_px]): that
          of the line the stroke goes along (a road's), CSS pixels. *)
  ref_k : float;
      (** Times [ref_width]: 0.5 puts the stroke's centre on the edge of a line
          of that width. *)
  px : float;  (** Added, CSS pixels. *)
}
(** A stroke drawn parallel to its line, at [ref_k * ref_width + px] CSS pixels
    to its left (to the right when negative), the left of the line's direction
    (from its first point to its last; for the rings of an area, its inside when
    the outer rings are counter-clockwise). Chunked maps of manifest version 13
    ({!Map_manifest}); drawn by the client (the line program's offset joins). *)

type paint = {
  colour : colour;
  width : width;  (** Unused by fills. *)
  extra_px : float;  (** Added to the clamped width: a casing's two borders. *)
  min_zoom : float;
  fade_zoom : float;
      (** The zoom at which the layer is fully opaque: its opacity ramps from 0
          at [min_zoom] (buildings fade in instead of popping); at or below
          [min_zoom], none. *)
  dash : dash option;
      (** [None]: a solid stroke. Never in a pack ({!to_bytes} refuses it, and
          {!read} gives [None]): packs are drawn solid. *)
  pattern : pattern option;
      (** A fill layer that draws only this pattern over the fills below it (the
          base fill of its class, a layer before it at the same [z]); [None]: a
          plain fill. Never in a pack, as [dash]. *)
  offset : offset option;
      (** A stroke drawn beside its line; [None]: on it. Never in a pack, as
          [dash]. *)
}

type batch = {
  cls : int;
  kind : kind;
  pass : pass;
  z : int;
  first : int;
  count : int;
  paint : paint;
}

type frame = {
  origin_x : float;
  origin_y : float;
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
      (** The extent of the bulk of the data, relative to the origin: what the
          client frames initially. Features may lie outside it (the build trims
          the outermost 0.1% of the filled areas, see
          [Osm_render.Build.extent]). *)
  units_per_metre : float;
      (** {!Mercator.units_per_metre} at the middle of the extent. *)
}

type float32s = Container.float32s
type int32s = Container.int32s

type t = {
  frame : frame;
  background : colour;
  classes : string array;
  batches : batch array;
  fill_xy : float32s;
  fill_idx : int32s;
  line_xy : float32s;
}

val magic : string
val version : int

val break : float
(** The coordinates of a break point in [line_xy]: [1e30] (both). *)

val is_break : float -> bool
(** [abs x > 1e29]. *)

val x_of_lon : frame -> int -> float
(** A longitude in 10{^ -7} degree (OSM fixed point) to [x] in the frame:
    Mercator metres from the origin. The one projection of the build side: the
    map pack and the routing pack ({!Route_pack}) both use it, so a route
    overlays the map exactly. *)

val y_of_lat : frame -> int -> float
val project : frame -> lon:int -> lat:int -> float * float

val frame_floats : frame -> float array
(** The 8 values of the [frame] section. *)

val frame_of_floats :
  (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t -> frame
(** @raise Container.Format_error if fewer than 7 values. *)

val width_px : frame -> paint -> zoom:float -> float
(** The width of a stroke in CSS pixels: [metres] converted to pixels at the
    zoom (or 0 when [metres = 0]), clamped to [[min_px, max_px]], plus
    [extra_px]. *)

val offset_px : frame -> offset -> zoom:float -> float
(** The distance of an offset stroke from its line, CSS pixels, positive to the
    left: [ref_k] times [ref_width] at the zoom, clamped, plus [px]. *)

val opacity : paint -> zoom:float -> float
(** The fade factor at a zoom (at or above [min_zoom]): 1 without a fade. *)

val to_bytes : t -> bytes
(** @raise Invalid_argument if a batch has a dash or a pattern. *)

val read : ?indices:bool -> Container.source -> t
(** Reads and {!check}s a pack (with [?indices] as for {!check}). The arrays are
    those of the source (in place when the source allows it).
    @raise Container.Format_error *)

val check : ?indices:bool -> t -> unit
(** Section sizes, triangle indices within [fill_xy] (unless [~indices:false]: a
    WebGL client may skip that scan, since WebGL itself rejects out-of-range
    indices at draw time), batch ranges within their buffers, class ids within
    [classes], batches sorted by [z], the casing of a class before its inline.
    @raise Container.Format_error otherwise. *)

val triangles : t -> int

val segments : t -> int
(** Drawable segments of [line_xy] (not touching a break point). *)

val kind_code : kind -> int
val pass_code : pass -> int
val pass_name : pass -> string
