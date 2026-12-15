(** Dashed strokes ({!Map_pack.dash}): the distance along the lines and the
    pattern, as the client draws them ([web/line_program.ml] runs the same
    arithmetic in its shaders; this module is its reference, tested natively).

    {b Distance along a line.} Chunks store no arc length: the client computes
    it when it uploads a chunk ({!arc_lengths}), for the groups of the classes
    with a dashed layer only, from the points it draws (the same for both
    decoders, so the same pixels). Each polyline of a group (between break
    points) gets, at each of its points, the distance from its first point [s]
    and its whole length [l], in the points' units (Mercator metres).

    {b The pattern} is given in CSS pixels at an integer zoom, each of the dash
    and the gap with a least length in widths of the stroke ([dash_w], [gap_w]:
    {!lengths}), so that a dash on a wide stroke is still longer than wide
    rather than a square or a dot. Its length on the ground is fixed within each
    zoom step (the zooms within half a level of an integer, {!step_zoom}): the
    lengths are those of the stroke's width at the step's integer zoom, drawn
    [2{^ (zoom - round zoom)}] times their size ({!scale}), between 0.71 and
    1.41 times, so that dashes stay put on the ground while zooming, and split
    in two (or merge) at the half levels, instead of sliding along the lines.
    Where the width follows the ground (metres, between its least and greatest
    pixels) a pattern in widths is the same on both sides of a half level: no
    split there, the dashes grow with the line. Where the width is fixed in
    pixels, a dash is between 0.71 and 1.41 times [dash_w] widths long (before
    fitting).

    {b Fitting} ([fit]): each polyline is given a whole number of periods,
    [n = max 1 (round (l / period))], the period stretched or shrunk to [l / n];
    the dashes are centred on the multiples of that period. So every polyline
    starts and ends with half a dash: a line drawn in pieces (a joined line cut
    into runs at its ways' junctions, a long line cut on the shattering cells of
    its tier: {!Osm_render.Tiers}) shows a whole dash across each cut, with no
    phase jump, and a line's ends (junctions with other lines) are drawn.
    Without fitting, the pattern starts at each polyline's first point with half
    a dash and is cut wherever the polyline ends. *)

val arc_lengths :
  Map_pack.float32s ->
  first:int ->
  count:int ->
  Map_pack.float32s ->
  pos:int ->
  unit
(** [arc_lengths xy ~first ~count out ~pos]: for the points
    [first .. first + count - 1] of [xy] (pairs x, y; break points,
    {!Map_pack.is_break}, between polylines), writes the pairs [(s, l)] at
    [pos .. pos + count - 1] of [out] (pairs too): [s] the distance from the
    polyline's first point, [l] the polyline's length, summed in float64; a
    break point gets [(0, 0)].
    @raise Invalid_argument if a range is outside its array. *)

val scale : zoom:float -> float
(** [2{^ (zoom - round zoom)}]: the size of the pattern on the screen relative
    to its nominal size, so that its size on the ground is that of the nearest
    integer zoom. *)

val step_zoom : float -> float
(** The integer zoom of a zoom's step: [round zoom]. *)

val lengths : Map_pack.dash -> width:float -> float * float
(** The dash and the gap, CSS pixels, on a stroke [width] CSS pixels wide (its
    drawn width, [Map_pack.width_px], extra pixels included):
    [(max dash_px (dash_w * width), max gap_px (gap_w * width))]. *)

val pattern :
  Map_pack.dash ->
  width:(float -> float) ->
  dpr:float ->
  zoom:float ->
  float * float
(** [pattern d ~width ~dpr ~zoom]: the nominal period in device pixels at
    [zoom], and the dash's share of it. The {!lengths} at
    [width (step_zoom zoom)] (the stroke's width in CSS pixels at a zoom; not
    called for a pattern in pixels alone, [dash_w = gap_w = 0]), their sum times
    [dpr] and {!scale}. *)

val fitted : period:float -> length:float -> float
(** The period of a polyline of [length] (both in device pixels) with fitting:
    [length / n], [n = max 1 (round (length / period))]; [period] itself for a
    length under a thousandth of a pixel. *)

val coverage :
  period:float ->
  fraction:float ->
  round:bool ->
  half_width:float ->
  float ->
  float
(** [coverage ~period ~fraction ~round ~half_width u]: the pattern's share of
    the pixel at [u] device pixels along a polyline, on its centre line (the
    stroke's own antialiasing across the line apart). Dashes of
    [fraction * period] are centred on the multiples of [period]: square ends
    with one pixel of antialiasing; with [round], half discs of [half_width]
    past each end (a dot of [fraction = 0] is a disc). *)
