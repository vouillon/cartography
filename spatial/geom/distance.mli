(** Planar distances from a point to geometries, for nearest-feature search.

    {1 Units}

    Coordinates are the fixed-point integers of {!Geom} (10{^ -7} degree).
    Distances are Euclidean in the plane where [x] is multiplied by [kx] (and
    [y] is not): with [kx = cos latitude] near the query point, this is a local
    equirectangular projection, in which both axes have the same ground scale,
    so one unit is about 1.1 cm. With [kx = 1] they are plain coordinate units.
    They are not geodesic: use them to rank features near a point, not to
    measure long distances ({!Measure.distance_m} does that).

    Every function returns the {e squared} distance, as a float. Each is a fixed
    sequence of float operations, so the same arguments always give the same
    result (an oracle computing distances with these functions agrees bit for
    bit).

    {1 Lower bounds}

    [point_box2 ~kx x y b] is at most the distance from [(x, y)] to any point of
    the box [b], in exact arithmetic. The computed values may differ from the
    exact ones by a relative error of a few units in 10{^ -16}, so a search that
    prunes with box distances must allow a small margin (see {!lower_bound}). *)

val point_point2 : kx:float -> int -> int -> int -> int -> float
(** [point_point2 ~kx x y x' y']. *)

val point_box2 : kx:float -> int -> int -> Predicates.bbox -> float
(** 0 when the point is in the (closed) box. *)

val lower_bound : float -> float
(** [lower_bound d] is slightly below [d] (by a relative 10{^ -9}), to compare a
    box distance with feature distances computed with rounding. *)

val point_segment2 : kx:float -> int -> int -> int -> int -> int -> int -> float
(** [point_segment2 ~kx px py ax ay bx by]: to the closed segment [(a, b)]. *)

val point_line2 : kx:float -> int -> int -> Geom.Coords.t -> float
(** To a line (its segments; a single vertex is a point).
    @raise Invalid_argument on an empty line. *)

val point_ring_boundary2 : kx:float -> int -> int -> Geom.Coords.t -> float
(** To the boundary of a ring (stored without closing vertex, see {!Geom}).
    @raise Invalid_argument on an empty ring. *)

val point_polygon2 : kx:float -> int -> int -> Geom.Polygon.t -> float
(** 0 when the point is in the polygon or on its boundary
    ({!Predicates.point_in_polygon}), otherwise the distance to its rings. *)

val point_multi_polygon2 :
  kx:float -> int -> int -> Geom.Multi_polygon.t -> float
(** The smallest distance to its polygons; [infinity] when there is none. *)
