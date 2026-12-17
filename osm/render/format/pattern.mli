(** Area patterns ({!Map_pack.pattern}): hatching, dots, bars and crosses drawn
    over a fill, as the client draws them ([web/chunk_renderer.ml] runs the same
    arithmetic in its pattern shader; this module is its reference, tested
    natively).

    {b On the ground, in pixels.} A pattern is given in CSS pixels at an integer
    zoom. Within a zoom step (the zooms within half a level of an integer, as
    {!Dash.step_zoom}) it is fixed on the ground: drawn [2{^ (zoom - step)}]
    times its size ({!Dash.scale}, 0.71 to 1.41), so that it does not swim while
    zooming, and it keeps its size on the screen from one step to the next. Its
    marks are anchored on the Web Mercator plane itself, not on a chunk or a
    polygon: the lines of a hatch are where [n . q] is a multiple of the
    spacing, the marks of a grid at the multiples of the spacing and the row
    (odd rows shifted half a column when staggered), [q] being the position in
    CSS pixels at the step's zoom from the plane's origin ({!phase}). So a
    pattern is continuous across chunks, cells and separate polygons, and the
    marks of a step are among those of the next one (where the period on the
    ground halves): at a half level, half of them stay put while the others
    appear between them (or go).

    {b Half levels.} Within [band] of a half level, both steps are drawn, their
    coverages mixed ({!steps}): a crossfade over [2 * band] levels instead of a
    jump; [band = 0]: a jump (as dashes).

    {b Coverage} ({!coverage}) is that of a pixel's box filter across each line,
    bar or disc, in device pixels: marks thinner than a pixel are fainter, not
    dropped, and the same pattern draws alike at any pixel ratio. *)

val default_band : float
(** 0.1 level. *)

val steps : ?band:float -> float -> (float * float) list
(** [steps zoom]: the zoom steps drawn and their weights, summing to 1: one step
    [(round zoom, 1)], or within [band] of a half level [k + 0.5], [(k, 1 - w)]
    and [(k + 1, w)], [w] rising smoothly from 0 to 1 across the band
    ([smoothstep]). *)

val phase : Map_pack.pattern -> ppu:float -> x:float -> y:float -> float * float
(** [phase p ~ppu ~x ~y]: the pattern position of the view centre, [x] and [y]
    in Mercator metres from the plane's origin (float64), [ppu] CSS pixels per
    Mercator metre at the step's zoom, reduced by a period of the pattern (small
    numbers, for float32): for a hatch, [phi * n] with
    [phi = (n . (x, y) * ppu) mod spacing], [n] the normal of its lines; for a
    grid, [(x * ppu) mod spacing] and [(y * ppu) mod (2 * row)]. *)

val coverage : Map_pack.pattern -> k:float -> float * float -> float
(** [coverage p ~k q]: the pattern's share of a pixel centred at [q] (pattern
    position, CSS pixels at the step's zoom), [k] device pixels per such pixel
    ([dpr * 2{^ (zoom - step)}]). *)

val at :
  ?band:float ->
  Map_pack.pattern ->
  dpr:float ->
  zoom:float ->
  x:float ->
  y:float ->
  float * float ->
  float
(** [at p ~dpr ~zoom ~x ~y f]: the coverage of the pixel at [f], device pixels
    from the viewport's centre (y up), with the view centred on [(x, y)]
    (Mercator metres from the plane's origin): the coverages of {!steps} mixed,
    at [q = f / k + phase]. What the shader draws. *)
