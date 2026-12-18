(** Douglas–Peucker simplification of lines and rings.

    The tolerance is a distance in coordinate units (1e-7 degree; no latitude
    correction). A vertex is dropped when it lies within the tolerance of the
    segment joining the vertices kept around it (distance to the {e segment},
    not to the infinite line, so a spike reaching beyond the segment's ends is
    kept). Every result is a subsequence of the input, and every dropped vertex
    is within the tolerance of the simplified line (for rings, except under the
    [Keep_minimum] policy below, whose third vertex is added after the fact).
    The recursion is iterative (explicit stack): no stack overflow on long
    inputs. Worst case O(n{^ 2}), typically O(n log n).

    Distances are compared in floating point. Tolerance [0.] is special: a
    vertex is then dropped only if it lies {e exactly} on the segment (exact
    integer test), so [0.] removes repeated vertices and vertices exactly
    collinear and between their kept neighbours, and nothing else.

    {1 Limits}

    - Topology is not preserved: the result may self-intersect, and two features
      sharing a boundary (adjacent landuse polygons, a road and the area it
      bounds) are simplified independently, so their shared parts drift apart
      and gaps or overlaps appear (the "shared nodes" artefact noted in the old
      [surfaces.ml]). Topology-preserving simplification (simplifying shared
      chains once, between shared nodes) is out of scope here; it needs node
      identities this module does not see.
    - No latitude scaling: at latitude phi, the tolerance is [cos phi] times
      tighter east-west than north-south in metres. *)

val line : tolerance:float -> Geom.Coords.t -> int array
(** Indices of the kept vertices, increasing. The first and last vertices are
    always kept (a line of one vertex gives [[|0|]], an empty one [[||]]). *)

val line_arrays :
  tolerance:float -> int array -> int array -> off:int -> len:int -> int array
(** Same as {!line}, reading directly from OCaml int arrays at
    [off .. off + len - 1] without Bigarray allocation. *)

type small_ring = Keep_minimum | Drop

val ring : ?small:small_ring -> tolerance:float -> Geom.Coords.t -> int array
(** Indices of the kept vertices of a ring (no closing vertex), increasing.
    Vertex 0 and the vertex farthest from it are always kept, and the two halves
    between them are simplified as lines. The result never has fewer than 3
    vertices: it is either at least 3 indices, or [[||]] (ring dropped).

    When simplification would leave only the two anchors, or a zero-area ring
    (vertices all on one line: the ring is folded flat within the tolerance; or
    a balanced figure eight), [small] decides: [Keep_minimum] (the default)
    returns the triangle made of the anchors and the vertex farthest from the
    line through them (non-zero area); [Drop] returns [[||]]. A ring with fewer
    than 3 vertices or zero signed area (all vertices collinear included) is
    always dropped. Every non-empty result has a non-zero signed area. Holes and
    outer rings simplified separately may cross each other. *)

val ring_arrays :
  ?small:small_ring ->
  tolerance:float ->
  int array ->
  int array ->
  off:int ->
  len:int ->
  int array
(** Same as {!ring}, reading directly from OCaml int arrays at
    [off .. off + len - 1] without Bigarray allocation. *)

val line_into : tolerance:float -> Geom.Coords.t -> Geom.Builder.t -> unit
(** Appends the simplified line as a finished part. *)

val polygon :
  ?small:small_ring ->
  tolerance:float ->
  Geom.Polygon.t ->
  Geom.Builder.t ->
  bool
(** Simplifies every ring and appends the polygon (outer ring then the surviving
    holes) as one polygon of the builder. Returns [false], adding nothing, if
    the outer ring is dropped. *)
