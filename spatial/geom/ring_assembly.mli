(** Multipolygon assembly: stitch member ways into rings, nest the rings,
    output polygons with holes.

    This is the algorithm of the relation-assembly aggregate (Stage 2 of the
    design note): the input is one relation's way members, the output its
    polygons plus structured diagnostics. It never raises on bad data.

    {1 Stitching}

    - A member whose first and last node ids are equal is a closed way and
      becomes a ring by itself.
    - Open members are edges of a graph whose vertices are their endpoint
      node ids; rings are closed trails of that graph. Ways are reversed as
      needed. A walk starts from each node in a fixed order (first the nodes
      of odd degree, then all nodes, each in order of first appearance in the
      member list). At each node it takes the unused incident way with the
      smallest member index, preferring a way whose role equals the role of
      the way it arrived by. Whenever the walk reaches a node already on its
      current path, the loop is cut off as a ring. Hence no ring passes twice
      through the same way endpoint: rings touching at a node (figure-eight,
      inner touching outer) come out as separate rings, whatever the order of
      the members. Where several pairings are possible (more than two ways
      meeting at a node), the result is deterministic but depends on member
      order and roles.
    - What remains when a walk gets stuck is an open chain: reported as
      {!Unclosed_chain} (its ways are not used). No attempt is made to close
      gaps geometrically.
    - Ring coordinates are the ways' coordinates in walk order, with the
      shared vertex between consecutive ways kept once, the closing vertex
      dropped, and consecutive duplicate vertices removed. A ring with fewer
      than 3 distinct vertices or zero area is {!Degenerate_ring} and
      dropped.
    - A member listed twice (same way id) is used once ({!Duplicate_member}).

    {1 Nesting, roles, winding}

    Geometry decides, roles are only checked. Rings are sorted by decreasing
    area; the parent of a ring is the smallest larger ring that contains it
    (bounding-box prefilter, then an exact point-in-ring test on the first
    vertex of the ring that is not on the candidate's boundary, or failing
    that the first edge midpoint not on it). Depth parity gives the kind:
    even depth is an outer ring, odd depth a hole of its parent; an island in
    a lake in an island is a new polygon. Outer rings are made CCW, holes CW.
    Each ring whose members carry a role ([Outer]/[Inner]) different from the
    geometric one is reported as {!Role_mismatch}; [Unknown] (empty or other)
    roles are never reported. This matches what GDAL and osmium do (they
    also nest by geometry), and is robust to the common tagging errors
    (missing roles, swapped roles). Roles still matter in one place: as a
    tie-break when choosing a way at a branching node.

    Containment is decided by one test point, which is exact for properly
    nested rings, including rings touching at vertices or sharing edges.
    Rings that cross each other get an unspecified (but deterministic)
    nesting; crossings are only detected within a ring (see below), not
    between rings. Two rings with identical vertex sets are reported as
    {!Coincident_rings} and are both kept as siblings.

    {1 Validity}

    Each ring is checked with {!Predicates.ring_self_intersects} (crossing or
    touching edges, spikes); a positive answer is reported as
    {!Self_intersecting_ring} but the ring is kept. No repair is attempted.

    {1 Cost}

    Stitching is linear in the number of members (hash tables on node ids).
    Nesting is quadratic in the number of rings for the bounding-box tests
    plus one point-in-ring test (linear in the candidate's size) per
    bbox-compatible pair. *)

type role = Outer | Inner | Unknown

val role_of_string : string -> role
(** ["outer"] and ["inner"]; anything else (including [""]) is [Unknown]. *)

type member =
  { way_id : int  (** for duplicate detection only *)
  ; first_node : int
  ; last_node : int
  ; coords : Geom.Coords.t  (** all the way's vertices, both ends included *)
  ; role : role
  }

type diagnostic =
  | Empty_member of { member : int }  (** fewer than 2 vertices *)
  | Duplicate_member of { member : int; duplicate_of : int }
  | Unclosed_chain of { members : int list; start_node : int; end_node : int }
      (** members in chain order *)
  | Degenerate_ring of { members : int list }
  | Self_intersecting_ring of { ring : int }  (** index into {!result.rings} *)
  | Coincident_rings of { ring : int; other : int }
  | Role_mismatch of { ring : int; members : int list; expected : role }
      (** [members] are the ones whose role is not [expected] *)

type ring_info =
  { members : int array  (** member indices, in ring order *)
  ; outer : bool  (** geometric kind *)
  }

type result =
  { polygons : Geom.Multi_polygon.t
      (** largest outer ring first; each polygon's holes by decreasing area *)
  ; rings : ring_info array  (** indexed like the rings of [polygons] *)
  ; diagnostics : diagnostic list  (** in order of discovery *)
  }

val assemble : member array -> result
(** Member indices in diagnostics and [ring_info] refer to this array. *)

val pp_diagnostic : Format.formatter -> diagnostic -> unit
