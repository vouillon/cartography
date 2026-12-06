(** Exact planar predicates and planar measures on fixed-point coordinates.

    {1 Exactness and overflow}

    Inputs are 32-bit coordinates. A coordinate difference is below [2{^32}]
    in magnitude (below [2{^33}] for the doubled coordinates used for edge
    midpoints), so a product of two differences reaches [2{^64}] to [2{^66}]:
    {e above} the native int range ([max_int = 2{^62} - 1]). The full-range
    case is real: [orient (-180e7,-90e7) (180e7,90e7) (-180e7,90e7)] has
    products of about [6.5e18 > 4.6e18].

    Every predicate goes through {!det_sign}, which is exact for operands
    below [2{^53}] whose products stay below [2{^70}]:
    - fast path: all operands below [2{^30}], so both products are below
      [2{^60}] and their difference below [2{^61}]: plain native ints;
    - otherwise, the difference is computed twice: in native ints, which
      wrap modulo [2{^63}] and are therefore exact whenever the true result
      lies in [\[-2{^62}, 2{^62})], and in floating point, whose absolute
      error is below [2{^-52}(|ab| + |cd|) < 2{^19}]. If the float result is
      below [2{^61}] in magnitude, the true result is below
      [2{^61} + 2{^19} < 2{^62}], so the wrapped int is exact; otherwise
      the true result is at least [2{^61} - 2{^19}] in magnitude and has the
      sign of the float.

    The same "exact modulo [2{^63}] plus a float estimate" argument makes
    {!ring_sign} exact for any ring of fewer than [2{^24}] vertices.
    {!signed_area2} returns the doubled area as an int: exact when its
    magnitude is below [2{^61}] (any ring whose bounding box is below
    [2{^60}] square units, about 11,500 square degrees, e.g. 107 x 107
    degrees), and raising [Invalid_argument] otherwise rather than returning
    a wrapped value. *)

val det_sign : int -> int -> int -> int -> int
(** [det_sign a b c d] is the sign (-1, 0 or 1) of [a*b - c*d]. Exact under
    the bounds above. *)

val orient : int -> int -> int -> int -> int -> int -> int
(** [orient ax ay bx by cx cy] is [1] if [a, b, c] turn counter-clockwise,
    [-1] if clockwise, [0] if collinear. Exact for 32-bit (and doubled
    32-bit) coordinates. *)

val signed_area2 : Geom.Coords.t -> int
(** Twice the signed area of a ring (positive when CCW). Exact.
    @raise Invalid_argument if the magnitude reaches [2{^61}] (see above). *)

val signed_area2_float : Geom.Coords.t -> float
(** Same in floating point (relative to the first vertex, so accurate for
    small rings far from the origin). *)

val ring_sign : Geom.Coords.t -> int
(** Sign of {!signed_area2}, exact for any ring of fewer than [2{^24}]
    vertices: [1] for CCW, [-1] for CW, [0] for zero area. *)

val ring_sign_arrays : int array -> int array -> int -> int
(** Same as {!ring_sign}, directly on prefix [0 .. n - 1] of parallel [int array]s. *)

val polygon_area2 : Geom.Polygon.t -> int
(** Twice the area of a polygon: [|outer| - sum |holes|], whatever the
    orientation of the rings. Exact under the bounds of {!signed_area2}. *)

type bbox = { xmin : int; ymin : int; xmax : int; ymax : int }

val bbox : Geom.Coords.t -> bbox
(** @raise Invalid_argument on an empty sequence. *)

val bbox_contains : bbox -> bbox -> bool
(** [bbox_contains outer inner]: closed containment. *)

val bbox_intersects : bbox -> bbox -> bool

type location = Outside | Boundary | Inside

val point_in_ring : Geom.Coords.t -> int -> int -> location
(** Exact classification of a point against a ring (crossing number with
    exact orientation tests; points on an edge or vertex are [Boundary]).
    Self-intersecting rings use the even-odd rule. *)

val midpoint_in_ring : Geom.Coords.t -> int -> int -> int -> int -> location
(** [midpoint_in_ring r ax ay bx by] classifies the midpoint of [(a, b)]
    exactly (computed on doubled coordinates, no rounding). *)

val point_in_polygon : Geom.Polygon.t -> int -> int -> location
(** [Inside] means inside the outer ring and strictly outside every hole;
    a point on any ring is [Boundary]. *)

val on_segment : int -> int -> int -> int -> int -> int -> bool
(** [on_segment px py ax ay bx by]: [p] lies on the closed segment [(a, b)]. *)

val segments_intersect :
  int -> int -> int -> int -> int -> int -> int -> int -> bool
(** [segments_intersect ax ay bx by cx cy dx dy]: the closed segments
    [(a, b)] and [(c, d)] share at least one point (touching and collinear
    overlap included). *)

val segments_cross :
  int -> int -> int -> int -> int -> int -> int -> int -> bool
(** Proper crossing: the segments intersect in exactly one point that is
    interior to both. *)

val ring_self_intersects : ?budget:int -> Geom.Coords.t -> bool option
(** Detects a self-intersecting ring: two non-adjacent edges that share a
    point (crossing or touching, including a repeated vertex), or two
    adjacent edges that overlap (a spike). Sweep over edges sorted by
    [xmin], comparing only edges with overlapping x ranges; usually close to
    O(n log n). [Some b] is the answer; [None] means the work [budget]
    (pairs examined, default [64 * n + 1024]) ran out before a decision.
    Consecutive duplicate vertices are ignored (they are not an
    intersection). *)

val ring_self_intersects_arrays : ?budget:int -> int array -> int array -> int -> bool option
(** Same as {!ring_self_intersects}, directly on prefix [0 .. n - 1] of parallel
    [int array]s (which must already have consecutive duplicates removed). *)
