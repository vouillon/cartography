(** Metric measures on the WGS84 ellipsoid, and planar centroids.

    {1 Area}

    Formula: rings are mapped to the {e authalic sphere} (same total area as
    the WGS84 ellipsoid, radius [R{_q} ~ 6,371,007.2 m]) by replacing the
    geodetic latitude with the authalic latitude [beta], which preserves
    areas exactly. The area of the image is the spherical excess of a polygon
    with great-circle edges, summed edge by edge as the signed area of the
    spherical trapezoid between the edge and the equator:
    [E = 2 atan2 (tan (dlambda/2) (tan (beta1/2) + tan (beta2/2)),
    1 + tan (beta1/2) tan (beta2/2))].
    The only approximation is the shape of the edges: great circles on the
    authalic sphere instead of ellipsoidal geodesics, a difference of order
    [e{^2}] times the sagitta of the edge (about 1e-5 m on a 700 m edge).
    Measured against GDAL's [GeodesicArea] (GeographicLib on WGS84) on the
    Monaco and Liechtenstein extracts (about 26,000 closed-way polygons and
    380 multipolygons): typically a few 1e-9 relative, worst 4.5e-8 on
    multipolygons; 3 of 23,983 Liechtenstein polygons exceed 1e-6 relative
    (at most 1.4e-6), all long thin strips (700 m x 5 m) where edge shape
    dominates. Below about 20 m{^2}, GDAL itself has an absolute error near
    1e-5 m{^2} (checked by hand: this module agrees to 1e-9 with a local
    [M N cos phi] computation on 3 m{^2} buildings, GDAL is 3e-6 off). A
    plain sphere would be off by up to 3e-3.

    Rings crossing the antimeridian are not handled (longitudes are not
    unwrapped).

    {1 Length}

    {!length_m} uses Vincenty's inverse formula on WGS84 (sub-millimetre
    accuracy), falling back to the haversine formula on the mean radius for
    the rare nearly antipodal pairs where Vincenty does not converge. *)

val ring_area_m2 : Geom.Coords.t -> float
(** Signed area in square metres (positive when CCW). *)

val polygon_area_m2 : Geom.Polygon.t -> float
(** [|outer| - sum |holes|], whatever the orientation of the rings. *)

val multi_polygon_area_m2 : Geom.Multi_polygon.t -> float

val distance_m : int -> int -> int -> int -> float
(** [distance_m x1 y1 x2 y2]: ellipsoidal (Vincenty) distance in metres. *)

val haversine_m : int -> int -> int -> int -> float
(** Great-circle distance on the sphere of mean radius 6,371,008.8 m. Faster,
    up to 0.5% off. *)

val length_m : Geom.Coords.t -> float
(** Length of a line (sum of {!distance_m} over its segments). *)

val ring_length_m : Geom.Coords.t -> float
(** Perimeter, including the closing edge. *)

val centroid : Geom.Polygon.t -> float * float
(** Planar area centroid in coordinate units, holes subtracted. Falls back to
    the vertex average for a zero-area polygon. *)
