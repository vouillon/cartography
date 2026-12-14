(** Screen tiles touched by a triangle, and its shape: the binning work of a
    tile-based GPU, as a geometric proxy (no GPU is measured). A measurement
    tool ([osmq map-sizes --triangles]).

    Coordinates are pixels (floats). Tiles are the squares
    [\[i s, (i + 1) s) x \[j s, (j + 1) s)] of side [s]. *)

val exact : float -> float -> float -> float -> float -> float -> float -> int
(** [exact s ax ay bx by cx cy]: tiles of side [s] the triangle overlaps. Per
    row of tiles the triangle meets, its part in the row's band is convex, so
    the tiles it meets there are those whose columns meet that part's x extent:
    the count is exact up to the rounding of the band's edge intersections, and
    a tile touched only along its border is counted on one side. A degenerate
    triangle counts the tiles of its segment. *)

val bbox : float -> float -> float -> float -> float -> float -> float -> int
(** Tiles of side [s] that the triangle's bounding box overlaps (same border
    rule). *)

val brute : float -> float -> float -> float -> float -> float -> float -> int
(** The tiles of side [s] whose square meets the triangle's inside, by clipping
    the triangle to each tile of its bounding box (Sutherland–Hodgman) and
    keeping those of positive area. Slow: the oracle of {!exact} in the tests.
*)

type shape = {
  min_angle : float;  (** Degrees. *)
  aspect : float;
      (** Longest edge over its height: [l{^2} / (2 area)]; infinite at zero
          area. *)
  perimeter : float;
  area : float;  (** Unsigned. *)
}

val shape : float -> float -> float -> float -> float -> float -> shape
