(** Clipping of lines and polygons to an axis-aligned rectangle, to shatter
    oversized geometries on a grid.

    {1 Cut points}

    Where an edge crosses a side of the rectangle, the cut point has the side's
    coordinate exactly and the other coordinate rounded to the nearest integer
    (exact rational rounding when the intermediate product fits in 62 bits, i.e.
    edges shorter than about 214 degrees, floating point otherwise). The cut
    point is a function of the {e original} input edge and of the side's line
    only ({!crossing_x}, {!crossing_y}, with the edge's endpoints put in a
    canonical order), so two cells of a grid that share a side compute
    bit-identical cut points: pieces of a shattered line meet exactly, and
    pieces of a shattered polygon share their cut vertices. A rounded cut point
    is within half a unit (5 mm at the equator) of the true crossing, so the
    pieces' total area and length differ from the original's by at most that
    rounding.

    {1 Lines}

    Exact segment-by-segment clipping (Liang–Barsky with exact rational
    parameters): a line entering and leaving the rectangle several times gives
    several pieces, in order. Pieces reduced to a single point (a line touching
    the rectangle at a corner or vertex) are dropped; consecutive duplicate
    vertices are removed.

    {1 Polygons}

    Sutherland–Hodgman, ring by ring, against the four sides in turn (left,
    right, bottom, top). Artefacts, inherent to the method:
    - a concave polygon whose intersection with the rectangle has several parts
      comes out as {e one} ring whose parts are joined by zero-width "bridges"
      running along the rectangle's border (edges traversed in both directions);
    - rings are clipped independently: a hole crossing the border is clipped to
      a ring that runs along the border, overlapping the outer ring's border
      edges;
    - a polygon containing the whole rectangle yields the rectangle, possibly
      with extra collinear vertices on its sides. These rings have the right
      signed area (area is additive over a grid of cells, up to the cut-point
      rounding) and render correctly with even-odd or non-zero filling, but they
      are not OGC-valid; triangulating them works (the zero-width parts produce
      no or degenerate triangles), but for rare pieces whose hole has a vertex
      on the outer ring's overlapping border edges ({!Triangulate}, "Degenerate
      input"). Consecutive duplicate vertices are removed; rings left with fewer
      than 3 vertices or zero area are dropped. *)

type rect = { xmin : int; ymin : int; xmax : int; ymax : int }
(** Closed rectangle, [xmin <= xmax], [ymin <= ymax]. *)

val crossing_x : int -> int -> int -> int -> int -> int
(** [crossing_x ax ay bx by x]: the rounded [y] where the segment [(a, b)]
    crosses the vertical line at [x]. Symmetric in [a] and [b]. Requires
    [ax <> bx]. *)

val crossing_y : int -> int -> int -> int -> int -> int
(** Same for the horizontal line at [y], returning [x]. Requires [ay <> by]. *)

val line : rect -> Geom.Coords.t -> Geom.Builder.t -> unit
(** Appends the pieces of the line inside the rectangle, each as a finished
    part. *)

val line_arrays :
  rect -> int array -> int array -> pos:int -> len:int -> Geom.Builder.t -> unit
(** Same as {!line}, reading directly from OCaml int arrays at
    [pos .. pos + len - 1] without Bigarray conversion. *)

val ring : rect -> Geom.Coords.t -> Geom.Builder.t -> bool
(** Appends the clipped ring as a finished part (same orientation as the input);
    [false] if it is empty or degenerate. *)

val polygon : rect -> Geom.Polygon.t -> Geom.Builder.t -> bool
(** Appends the clipped polygon (outer ring, then the surviving holes) as one
    polygon of the builder; [false], adding nothing, if the outer ring vanishes.
*)

(** {1 A polygon over the cells of a grid column}

    The left and right passes depend only on the rectangle's [xmin] and [xmax]:
    they are done once per ring for a column of cells (and only for rings that
    reach a cell), then each cell of the column does the bottom and top passes.
*)

type column

val column : xmin:int -> xmax:int -> Geom.Polygon.t -> column

val polygon_in_column : rect -> column -> Geom.Builder.t -> bool
(** [polygon_in_column r (column ~xmin:r.xmin ~xmax:r.xmax p) b] is
    [polygon r p b] (same output, same result). Not thread-safe (the column
    caches its passes). *)
