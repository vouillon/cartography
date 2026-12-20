(** Polygon triangulation by ear clipping, for build-time tessellation (the
    index buffer is uploaded to WebGL as is).

    The algorithm is Mapbox's earcut (v3), re-implemented on integer coordinates
    with the exact predicates of {!Predicates}:
    - holes are merged into the outer ring by bridges (David Eberly's method:
      from the leftmost vertex of each hole, left to right, to the nearest
      visible outer vertex);
    - rings that pass through a point more than once, or meet other rings at a
      vertex (OSM rings touching at a point, and {!Clip}'s pieces, whose rings
      run along the cell's border and through its corners several times): when
      the polygon has holes, a spike (the ring going to a point and back the
      same way, such as a bridge of {!Clip} along the border) is removed first,
      which changes no area; a hole whose leftmost vertex is a vertex of the
      outer ring (or of a hole already merged) is spliced in there, at a pass of
      each ring chosen so that the hole's sector at the point lies in the outer
      ring's; and a bridge ending at a point the outer ring passes several times
      ends at the pass whose sector holds it. Sectors are compared by exact
      orientation tests; a polygon without holes, or whose rings are simple and
      do not meet, is triangulated as before;
    - ears are clipped in order; above 80 vertices, the "is there a vertex
      inside this ear" test only scans vertices whose z-order (Morton) key lies
      in the ear's bounding-box range, through a z-sorted linked list, which
      makes typical inputs run in near O(n log n);
    - when no ear is found, three fallbacks in turn: drop duplicate and
      collinear vertices; cut off small local self-intersections; split the
      remaining polygon in two along a valid diagonal and recurse.

    All orientation, in-triangle, in-sector and segment-intersection tests are
    exact. One comparison is in floating point: choosing, among outer edges
    crossed by the leftward ray from a hole, the nearest one (as in earcut). It
    can only pick the wrong edge when two edges cross that ray less than about
    1e-6 unit apart without sharing a vertex.

    {1 Output}

    Indices of vertices of the polygon (position in its [coords], plus
    [offset]), three per triangle, whatever the orientation of the input rings.
    For a simple polygon whose holes are inside the outer ring and do not
    overlap each other (touching at vertices is fine), every triangle is
    counter-clockwise (y up) and non-degenerate, and the triangles partition the
    polygon: their areas sum to its area exactly. Collinear and repeated
    vertices are fine too.

    {1 Degenerate input}

    Collinear and duplicate vertices, zero-area rings, holes touching the outer
    ring or each other, self-intersecting rings: the function always terminates
    and never raises, and indices are always valid; the result may then cover
    the polygon only partly (fewer triangles), or cover some of it twice, and
    the self-intersection fallback may emit degenerate or clockwise triangles.
    Measured (December 2026): rings touching at points only are covered exactly
    (985 polygons of land cover, rounded to 1e-7 degree); of 425,015 pieces of
    them clipped by {!Clip} on square grids, all but 3 are covered exactly, the
    3 with a hole's vertex on overlapping border edges of the outer ring. The
    diagonal search of the last fallback is quadratic per attempt, so it runs
    under a global work budget ([200 n + 100,000] segment tests); when the
    budget is spent, the remaining part is left untriangulated rather than
    taking cubic time. *)

val polygon : ?offset:int -> Geom.Polygon.t -> Geom.Ints.t -> unit
(** Appends the triangles of the polygon to the index builder. *)

val polygon_sub :
  ?offset:int ->
  xs:Geom.int32s ->
  ys:Geom.int32s ->
  base:int ->
  len:int ->
  rings:int array ->
  Geom.Ints.t ->
  unit
(** Same as {!polygon}, reading vertices [base .. base + len - 1] directly from
    reusable coordinate buffers without allocating a [Bigarray.Array1.sub] view.
*)

val indices : Geom.Polygon.t -> int array
(** Convenience: the triangles as a fresh array. *)

val single_ring_i32 :
  xs:Geom.int32s ->
  ys:Geom.int32s ->
  base:int ->
  len:int ->
  out:Geom.int32s ->
  pos:int ->
  int
(** Triangulates a single-ring polygon [xs/ys[base .. base + len - 1]] directly
    into [out] starting at [pos], returning indices written (>= 0) or [-needed]
    if [out] lacks capacity (in which case resize and call {!drain_i32}). *)

val drain_i32 : out:Geom.int32s -> pos:int -> int
(** Drains buffered triangles from {!single_ring_i32} into [out] at [pos]. *)

val row_error_tagged :
  int array -> int array -> int array -> int array -> int
(** Triangulates a fill row (tagged [xs], [ys], [parts], [polygons]) in Rust
    without allocating OCaml triangle arrays and returns its exact coverage
    error [|got - want| + 2 * cw], or [-1] if any coordinate exceeds [i32] or
    the error overflows OCaml [int]. *)
