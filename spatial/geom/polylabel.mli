(** Label anchor of a polygon: an approximation of the pole of inaccessibility
    (the interior point farthest from the boundary, holes included), by Mapbox's
    polylabel algorithm.

    The bounding box is covered with square cells; cells are refined best first
    (priority: the cell's centre distance plus its half-diagonal, an upper bound
    of the distance reachable inside the cell), and a cell is dropped when it
    cannot beat the best point found by more than [precision]. The area centroid
    ({!Measure.centroid}) and the bounding box centre are the first candidates,
    so the result is never closer to the boundary than the centroid (when the
    centroid is inside), up to the final rounding.

    Distances are planar, in coordinate units (no latitude correction), computed
    in floating point. The result is rounded to integer coordinates and then
    checked with the exact {!Predicates.point_in_polygon}; if rounding put it on
    the boundary or outside (polygons thinner than a unit), the neighbouring
    integer points are tried. *)

type label = { x : int; y : int; distance : float }
(** [distance]: from [(x, y)] to the nearest ring, in coordinate units; [0.]
    when no interior integer point was found (degenerate polygons), in which
    case [(x, y)] is the rounded centroid or, failing that, the first vertex. *)

val polygon : ?precision:float -> Geom.Polygon.t -> label
(** [precision] defaults to 1/1000 of the larger side of the bounding box, and
    at least 1 unit. *)

val polygon_tagged :
  ?precision:float ->
  int array ->
  int array ->
  int array ->
  r0:int ->
  r1:int ->
  label
(** Like {!polygon}, reading a polygon's rings [\[r0, r1)] directly from OCaml
    [int array] vertex coordinates and ring offsets without allocating
    {!Geom.Coords.t} Bigarrays. Bit-identical to {!polygon}. *)

val distance_to_boundary : Geom.Polygon.t -> float -> float -> float
(** Signed planar distance from a point to the polygon's boundary: positive
    inside, negative outside or in a hole (floating-point even-odd test). *)
