(** Lawson edge flips on a polygon's triangulation: the constrained Delaunay
    triangulation of the same vertices, reached from any triangulation by
    flipping interior edges. A measurement tool ([osmq map-sizes --triangles]),
    not used by the build.

    Coordinates are integers (the quantised chunk coordinates of map chunk v3).
    The predicates are exact as long as every coordinate difference within one
    call is below [2{^24}] in magnitude ({!max_span}); {!flip} checks its input
    and raises otherwise.

    {b Which edges flip.} An edge [(a, b)] is flipped when it is the edge of two
    triangles, [(a, b, c)] in one and [(b, a, d)] in the other (each directed
    half-edge in exactly one triangle of the input), both triangles are strictly
    counter-clockwise (y up), the quadrilateral [a, d, b, c] is strictly convex
    (both new triangles [(a, d, c)] and [(d, b, c)] strictly counter-clockwise),
    the edge [(c, d)] is not already in another triangle (overlapping input),
    [constrained a b] is false, and [d] is strictly inside the circle through
    [a, b, c] ({!incircle} [> 0]). An edge used by one triangle only (the
    polygon's rings, the cuts of a shattered piece) never flips; nor does an
    edge whose half-edges appear twice (overlapping input), nor an edge next to
    a clockwise or degenerate triangle. Strictness makes the process terminate
    (each flip lowers the triangulation in the lifting order) and leaves
    cocircular quadrilaterals as they are. *)

val max_span : int
(** [2{^24}]: the coordinate differences {!orient} and {!incircle} are exact
    for. *)

val orient : int -> int -> int -> int -> int -> int -> int
(** [orient ax ay bx by cx cy]: [1] counter-clockwise, [-1] clockwise, [0]
    collinear. *)

val incircle : int -> int -> int -> int -> int -> int -> int -> int -> int
(** [incircle ax ay bx by cx cy dx dy]: for [a, b, c] counter-clockwise, [1] if
    [d] is strictly inside their circumcircle, [-1] strictly outside, [0] on it.
    Exact (wrapped native integers checked against a floating-point estimate
    with an error bound).
    @raise Invalid_argument if a difference [p - d] is [max_span] or more. *)

type stats = {
  mutable flips : int;  (** Edges flipped. *)
  mutable skipped_orientation : int;
      (** Shared edges next to a triangle that is not strictly counter-clockwise
          (never flipped). *)
  mutable skipped_overlap : int;
      (** Half-edges present twice in the input (never flipped). *)
}

val stats : unit -> stats

val flip :
  ?constrained:(int -> int -> bool) ->
  ?stats:stats ->
  xs:int array ->
  ys:int array ->
  int array ->
  int
(** [flip ~xs ~ys tris] flips the triangles [tris] (three vertex indices each,
    into [xs] and [ys]) in place until every flippable edge is locally Delaunay,
    and returns the number of flips. Triangles keep their slots in [tris]; a
    flipped pair gets the new triangles [(a, d, c)] and [(d, b, c)] in the old
    slots of [(a, b, c)] and [(b, a, d)]. [constrained a b] (default: never)
    marks more edges that must not flip (called with both orders).
    @raise Invalid_argument
      if the vertices of the triangles span [max_span] or more on an axis. *)

val violations : xs:int array -> ys:int array -> int array -> int
(** The edges of the triangles that {!flip} would still flip (0 after {!flip}
    without constraints). For tests. *)
