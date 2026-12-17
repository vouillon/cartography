(** Strokes beside their line ({!Map_pack.offset}: cycle lanes, a cliff's ticks,
    a band inside an area): the joins of the offset polyline, as the client's
    line program computes them in its vertex shader ([web/line_program.ml],
    [offset_join]); this module is their reference, tested natively.

    Each segment of a polyline is drawn on its own (a capsule). Moved [o] pixels
    to its left, a segment ends on a point that it computes from the vertex and
    its two neighbours alone, as does the segment on the other side of the
    vertex: so both end on the same point and the offset polyline stays joined
    (and its dashes continuous). That point is on the bisector of the two
    normals, at [o / cos (turn / 2)] from the vertex (a miter: moved
    [o tan (turn / 2)] along each segment), but moved along them by at most
    [tan 60 o] (so at most [2 o] away: a turn of more than 120 degrees is cut
    shorter, a bevel) and by at most half the shorter segment (at an inner
    corner between short segments, no spike past their other ends); a clamped
    point is nearer the line than [o]. At a U-turn (opposite directions), the
    vertex itself. At the ends of a polyline (and where a chunk or a run cuts
    it: the neighbour is not there), the point is at [o] along the last
    segment's normal: square to it.

    Coordinates are pixels with [y] up; the left of a direction [(x, y)] is
    [(-y, x)]. *)

val join :
  float * float ->
  float * float ->
  float ->
  float * float ->
  float ->
  float ->
  float * float
(** [join q tin lin tout lout o]: the point of the offset polyline at vertex [q]
    between the incoming direction [tin] (a unit vector, from the vertex before,
    [lin] away) and the outgoing one [tout] (to the vertex after, [lout] away),
    [o] pixels to the left (to the right when negative). *)

val polyline : (float * float) array -> float -> (float * float) array
(** The offset polyline of a polyline ([o] to the left): its vertices through
    {!join}, its ends square to the end segments; zero-length segments are not
    allowed (raises [Invalid_argument]). *)
