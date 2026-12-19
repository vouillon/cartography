(** Fill polygons kept valid by the tiers ({!Tiers}).

    A polygon here is its rings, the outer ring first, each without its closing
    vertex. It is {e valid} in the strict (OGC) sense used throughout the tiers:
    every ring has at least 3 distinct vertices and neither crosses nor touches
    itself (no spike), no two rings touch or cross, every hole lies inside the
    outer ring and outside every other hole. Exact integer predicates
    ({!Spatial_geom.Predicates}). *)

type ring = int array * int array

val valid : ring array -> bool
(** Whether the polygon is valid. Consecutive repeated vertices (and a closing
    one) are ignored. The tests that have a work budget ({!rings_meet},
    {!Spatial_geom.Predicates.ring_self_intersects_arrays}) count as invalid
    when they give up. Each hole's first vertex is located against the outer
    ring and the holes whose box holds it, through the edges and boxes bucketed
    in bands of [y]: near linear, not the number of holes times the vertices. *)

val rings_meet : ring array -> bool option
(** Two different rings touching or crossing; [None]: undecided within the work
    budget ([64 n + 1024] pairs of edges for [n] edges). A sweep on [x]. *)

(** {1 Rings sharing edges}

    OSM allows the rings of a multipolygon to share a stretch of edge (two
    clearings of a wood drawn side by side, on the same nodes) or to touch at a
    point. Such a polygon is not valid in the sense above. Edges shared by two
    rings are removed here: the polygon's rings are oriented with the polygon on
    their left (as assembly makes them), an edge [a -> b] of one ring cancels
    the edge [b -> a] of another one, and the edges left are joined into rings.
    Holes sharing edges become one hole (chains of several included); a hole
    sharing edges with the outer ring becomes a notch of it. The area is
    unchanged exactly, and no vertex moves.

    Point contacts are left as they are, and the polygon then stays invalid
    (simplified as before by the tiers). Where the rings left meet at a vertex,
    the edges are joined so that each ring follows the boundary of one region
    outside the polygon (a hole, or the outside): two holes meeting at a point
    stay two rings touching there (as assembly outputs rings touching at a
    node); a merged hole whose region touches itself at a point (a C closing on
    itself), or an outer ring pinched by a merged notch, is one ring touching
    itself there. Either way no ring crosses or overlaps another or itself. *)

type merge =
  | Unchanged
      (** No edge shared by two rings (point contacts are left as they are). *)
  | Merged of ring array  (** The polygon's new rings, outer first. *)
  | Refused
      (** Left as it is: an edge in two rings in the same direction (rings
          overlapping), an edge walked there and back by one ring, a ring of
          zero area, or a merge that would give an island inside a merged hole
          or split the outer ring in two. *)

val merge_shared_edges : ring array -> merge
(** The rings left unmerged are returned as given; merged rings start at the
    first vertex left of the lowest-numbered ring of their group. Cost: a sort
    of the vertices when the polygon has two rings or more; hash tables of the
    edges only when two rings share a vertex. *)

(** {1 Validity on a grid}

    Format v3 snaps every vertex to a grid and then cleans each ring
    ({!clean_ring}). What the triangulator and the coverage oracle need of the
    result is weaker than validity in the strict sense: rings may meet at a
    point that is a vertex of both (or a ring pass twice through one of its
    vertices), as long as they do not cross there (earcut covers such polygons
    exactly; {!Tri_codec} sees point indices, not coordinates). A polygon is
    {e valid on the grid} when, its rings cleaned:
    - every ring has at least 3 vertices and a non-zero area (a ring that has
      not is dropped by the tiers, and left out here);
    - no two segments cross, overlap along a stretch of positive length (two
      consecutive ones folding back included), or meet at a point that is a
      vertex of one and inside the other (a T-junction);
    - at every point where vertices coincide, no two passes of the rings cross
      (each separating the other's two directions);
    - the midpoint of each hole's first segment is strictly inside the outer
      ring and outside the other holes. *)

val clean_ring : int array -> int array -> int array
(** [clean_ring xs ys]: the vertices of a ring kept (indices, increasing): a
    vertex equal to the previous one is dropped, and so is the tip of a spike (a
    vertex whose two neighbours are equal), again until none is left, across the
    ring's closing too. *)

val is_clean_ring : int array -> int array -> bool
(** [is_clean_ring xs ys]: [true] when every vertex of the ring would be kept by
    {!clean_ring} (no consecutive repeated vertices or back-and-forth spikes).
*)

val clean_ring_opt : int array -> int array -> int array option
(** [clean_ring_opt xs ys]: [None] when every vertex is kept (zero allocation),
    else [Some kept] as {!clean_ring}. *)

val clean_ring_into : int array -> int array -> int array * int array
(** [clean_ring_into xs ys]: [(kept, into)], [kept] as {!clean_ring} gives it,
    and for every vertex [i] of the ring the position in [kept] of the vertex it
    stands for: its own when kept; when dropped, the kept vertex it was merged
    into, following the cleanup — a repeated vertex into the one it repeats, a
    spike's tip and the vertex closing the spike into the spike's base (a vertex
    at the same grid point as the closing one), again for nested spikes. Every
    dropped vertex between two consecutive kept ones maps to one of those two.
    ([[||]] when nothing is kept.) *)

type grid_defect =
  | Degenerate of int
      (** Ring [r]: fewer than 3 vertices or no area. Left out of the rest. *)
  | Cross of int * int * int * int
      (** Segment [j] of ring [r] crosses segment [i] of ring [q]. *)
  | Overlap of int * int * int * int
      (** The same, overlapping along a stretch. *)
  | T_junction of int * int * int * int
      (** The same, an end of one inside the other. *)
  | Interleave of int * int * int * int
      (** Vertex [j] of ring [r] and vertex [i] of ring [q] coincide, and the
          rings cross there. *)
  | Nesting of int * int * int * int
      (** Hole [h] is on the wrong side of ring [q] (the outer ring when
          [q = 0]), at its test point (doubled coordinates [x2], [y2]). Only
          when nothing else is wrong. *)
  | Contact of int * int * int * int
      (** Coinciding vertices, not crossing: allowed. *)

val grid_defects :
  int array -> int array -> int array array -> (grid_defect -> unit) -> unit
(** [grid_defects xs ys rings f]: [f] for every defect of the polygon whose
    rings are [rings.(r)] (vertex indices into [xs], [ys], outer first; cleaned:
    no vertex equal to the next, closing included), and for every contact. A
    pair may be reported more than once for contacts. Exact; near linear (a
    uniform grid of the segments, the vertices sorted, the holes located through
    bands). *)

val valid_on_grid : ring array -> bool
(** Whether the polygon, each ring cleaned by {!clean_ring}, is valid on the
    grid. A ring cleaned to fewer than 3 vertices or to no area is left out (the
    tiers drop it): not an error. *)

val valid_on_grid_clean_defects : int array -> int array -> bool
(** Grid-defect check for a single already-clean ring that failed the fast
    non-self-intersecting test (avoids re-running {!is_clean_ring} and
    {!Spatial_geom.Predicates.ring_self_intersects_arrays}). *)

val valid_on_grid_unclean : int array -> int array -> bool
(** Grid-validity check for a single ring already known to fail
    {!is_clean_ring}. *)

(** {1 Repairing a simplified polygon}

    A polygon simplified ring by ring (Douglas–Peucker) can come out invalid
    although its source is valid: a ring crossing itself, a hole crossing the
    outer ring or another hole, a hole jumped over by a segment (left outside
    the outer ring). [repair] adds back dropped vertices of the offending
    segments until the polygon is valid (in the manner of Saalfeld's
    topologically consistent simplification): for every segment in conflict
    (touching or crossing another one, folding back onto its neighbour, part of
    a ring of fewer than 3 vertices, or replacing a stretch whose box holds the
    test vertex of a hole found on the wrong side of the ring), the dropped
    vertex farthest from it is kept and the two stretches are simplified again
    with the tolerance; repeated until there is no conflict. Every vertex added
    is a source vertex; each stretch keeps every dropped vertex within the
    tolerance of its segment. It terminates: each round keeps at least one more
    vertex, and the source itself has no conflict. *)

type polygon = {
  rings : int array;
      (** Ring [k] is vertices [rings.(k)] to [rings.(k + 1) - 1]. *)
  px : int array;
  py : int array;  (** Coordinates of the simplification (its distances). *)
  ox : int array;
  oy : int array;
      (** Coordinates of the result (its validity): those emitted. Consecutive
          vertices of a ring must differ there. *)
}

type outcome =
  | Valid  (** Nothing to repair. *)
  | Repaired of int  (** Valid after keeping this many more vertices. *)
  | Source_invalid
      (** The source (every vertex kept) has a conflict: nothing changed. *)
  | Stuck  (** Conflicts left that no vertex can remove (never expected). *)

val repair :
  ?on_grid:bool ->
  ?check_source:bool ->
  ?max_rounds:int ->
  polygon ->
  tolerance:float ->
  bool array ->
  outcome
(** [repair t ~tolerance keep] repairs the vertices kept, [keep] (one per
    vertex, the first vertex of each ring kept), in place. [tolerance] is in the
    units of [px], [py].

    [~on_grid:true]: [ox], [oy] are grid points, consecutive vertices may be
    equal there, and the result is to be valid on the grid ({!valid_on_grid}):
    each ring of the kept vertices is cleaned ({!clean_ring}) before it is
    checked, and a segment in conflict refines every segment of kept vertices it
    stands for (those the cleanup removed included). A ring that the cleanup
    leaves with fewer than 3 vertices or no area is not a conflict (the tiers
    drop it). When no segment marked can be refined (the cleanup removed a spike
    whose segments are all edges of the source), the neighbouring segments are
    refined, then every segment of the rings concerned; [Stuck] if that adds
    nothing either. The source is all the vertices, cleaned likewise;
    [Source_invalid] when it is not valid on the grid.

    [~check_source:false]: the repair is tried without checking the source (it
    may then end [Stuck]); [~max_rounds]: [Stuck] after so many rounds of
    refinement. *)
