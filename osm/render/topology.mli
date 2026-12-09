(** Fill polygons kept valid by the tiers ({!Tiers}).

    A polygon here is its rings, the outer ring first, each without its closing vertex.
    It is {e valid} in the strict (OGC) sense used throughout the tiers: every ring has at
    least 3 distinct vertices and neither crosses nor touches itself (no spike), no two
    rings touch or cross, every hole lies inside the outer ring and outside every other
    hole. Exact integer predicates ({!Spatial_geom.Predicates}). *)

type ring = int array * int array

val valid : ring array -> bool
(** Whether the polygon is valid. Consecutive repeated vertices (and a closing one) are
    ignored. The tests that have a work budget ({!rings_meet},
    {!Spatial_geom.Predicates.ring_self_intersects_arrays}) count as invalid when they
    give up. Each hole's first vertex is located against the outer ring and the holes
    whose box holds it, through the edges and boxes bucketed in bands of [y]: near
    linear, not the number of holes times the vertices. *)

val rings_meet : ring array -> bool option
(** Two different rings touching or crossing; [None]: undecided within the work budget
    ([64 n + 1024] pairs of edges for [n] edges). A sweep on [x]. *)

(** {1 Rings sharing edges}

    OSM allows the rings of a multipolygon to share a stretch of edge (two clearings of a
    wood drawn side by side, on the same nodes) or to touch at a point. Such a polygon is
    not valid in the sense above. Edges shared by two rings are removed here: the
    polygon's rings are oriented with the polygon on their left (as assembly makes them),
    an edge [a -> b] of one ring cancels the edge [b -> a] of another one, and the edges
    left are joined into rings. Holes sharing edges become one hole (chains of several
    included); a hole sharing edges with the outer ring becomes a notch of it. The area
    is unchanged exactly, and no vertex moves.

    Point contacts are left as they are, and the polygon then stays invalid (simplified
    as before by the tiers). Where the rings left meet at a vertex, the edges are joined
    so that each ring follows the boundary of one region outside the polygon (a hole, or
    the outside): two holes meeting at a point stay two rings touching there (as assembly
    outputs rings touching at a node); a merged hole whose region touches itself at a
    point (a C closing on itself), or an outer ring pinched by a merged notch, is one ring
    touching itself there. Either way no ring crosses or overlaps another or itself. *)

type merge =
  | Unchanged  (** No edge shared by two rings (point contacts are left as they are). *)
  | Merged of ring array  (** The polygon's new rings, outer first. *)
  | Refused
      (** Left as it is: an edge in two rings in the same direction (rings overlapping), an
          edge walked there and back by one ring, a ring of zero area, or a merge that
          would give an island inside a merged hole or split the outer ring in two. *)

val merge_shared_edges : ring array -> merge
(** The rings left unmerged are returned as given; merged rings start at the first
    vertex left of the lowest-numbered ring of their group. Cost: a sort of the vertices
    when the polygon has two rings or more; hash tables of the edges only when two rings
    share a vertex. *)

(** {1 Repairing a simplified polygon}

    A polygon simplified ring by ring (Douglas–Peucker) can come out invalid although its
    source is valid: a ring crossing itself, a hole crossing the outer ring or another
    hole, a hole jumped over by a segment (left outside the outer ring). [repair] adds
    back dropped vertices of the offending segments until the polygon is valid (in the
    manner of Saalfeld's topologically consistent simplification): for every segment in
    conflict (touching or crossing another one, folding back onto its neighbour, part of
    a ring of fewer than 3 vertices, or replacing a stretch whose box holds the test
    vertex of a hole found on the wrong side of the ring), the dropped vertex farthest
    from it is kept and the two stretches are simplified again with the tolerance;
    repeated until there is no conflict. Every vertex added is a source vertex; each
    stretch keeps every dropped vertex within the tolerance of its segment. It
    terminates: each round keeps at least one more vertex, and the source itself has no
    conflict. *)

type polygon = {
  rings : int array;  (** Ring [k] is vertices [rings.(k)] to [rings.(k + 1) - 1]. *)
  px : int array;
  py : int array;  (** Coordinates of the simplification (its distances). *)
  ox : int array;
  oy : int array;
      (** Coordinates of the result (its validity): those emitted. Consecutive vertices of a
          ring must differ there. *)
}

type outcome =
  | Valid  (** Nothing to repair. *)
  | Repaired of int  (** Valid after keeping this many more vertices. *)
  | Source_invalid  (** The source (every vertex kept) has a conflict: nothing changed. *)
  | Stuck  (** Conflicts left that no vertex can remove (never expected). *)

val repair : polygon -> tolerance:float -> bool array -> outcome
(** [repair t ~tolerance keep] repairs the vertices kept, [keep] (one per vertex, the first
    vertex of each ring kept), in place. [tolerance] is in the units of [px], [py]. *)
