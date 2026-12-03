(** Sea polygons from coastline ways, inside a rectangle (the region an extract covers).

    OSM coastlines are directed: {e land on the left, water on the right}. This module
    turns the [natural=coastline] ways of an extract into the polygons of the water
    inside a rectangle, the way osmcoastline does, without any external data. It is pure
    geometry on fixed-point coordinates ({!Geom}) and never raises on bad data: what it
    cannot make sense of is reported as a {!diagnostic}.

    {1 Stitching}

    Ways are chained by their endpoint node ids, {e in their own direction} (a way is
    never reversed): a way ending at node [n] is followed by a way starting at [n]. A
    node where more than one way starts, or more than one way ends, is a data error
    ({!Branching_node}); the walk then takes the way with the smallest id and the
    others start chains of their own. Chains start at ways whose first node no way ends
    at, then at the remaining nodes where more ways start than end, then (cycles) at the
    smallest unused way id. A chain ending at its own start node is {e closed}. A way
    listed twice (same id) is used once ({!Duplicate_way}); a way with fewer than 2
    vertices is ignored ({!Short_way}). Consecutive duplicate vertices are removed.

    {1 Closed chains (rings)}

    A closed chain with every vertex in the closed rectangle is a ring. A
    counter-clockwise ring (land on the left = inside) is an island or a continent: a
    hole in the sea. A clockwise ring is water enclosed by land (a lake mapped as
    coastline, rare): a sea polygon of its own. A closed chain with a vertex outside the
    rectangle is cut open at a vertex outside and treated as an open chain.

    {1 Open chains: clipping and the border walk}

    Open chains are clipped to the rectangle ({!Clip.line}, same cut points as
    {!Clip.polygon}); each piece inside enters the rectangle at a border point and
    leaves it at another one. A piece that ends (or starts) strictly inside the
    rectangle is a chain end that does not reach the border: {e dangling}. Fallback: the
    end is extended by a straight segment to the border, perpendicular to a side: the
    nearest side whose segment meets no coastline segment and no earlier extension
    (sides by distance; ties: left, right, bottom, top), reported as {!Dangling_end}.
    When every side's segment meets something, the nearest is taken and
    {!Crossing_extension} is reported too. On an extract this is the normal case: an
    extract's coastline stops at the extract's boundary (a polygon), not at its
    bounding box.

    The border points are sorted along the perimeter, clockwise from the top-left
    corner; points at the same place are ordered by the direction of the piece there
    (the angle from the border's backward direction). Cut points are rounded, so two
    crossings less than a unit apart can share a point (and a direction, for a spike
    poking a unit into the rectangle): within a group of events at the same point that
    does not alternate entry/exit with the event before it, entries and exits are
    interleaved (each kind in its order); such pieces bound no area there. Water lies on the right of every piece, so from a piece's exit the water
    continues clockwise along the border, up to the next entry: each exit is joined to
    the next entry clockwise, through the corners in between. Following these links
    from piece to piece closes rings of water (clockwise; stored counter-clockwise).
    An exit followed by another exit is a data error ({!Unmatched_exit}); the links
    then form a functional graph whose cycles are the rings, and the pieces on no cycle
    are dropped ({!Broken_walk}). A ring with no area is dropped.

    {1 Islands, lakes, nesting}

    Rings are nested by containment (bounding-box prefilter, then an exact
    point-in-ring test on the first vertex, or edge midpoint, not on the candidate's
    boundary); the parent of a closed ring is the smallest ring containing it. An island
    must lie in water (a border-walk ring, the whole rectangle, or a lake) and becomes a
    hole of it; otherwise {!Island_on_land}, dropped. A lake must lie on land (inside an
    island, or outside every water ring); otherwise {!Water_in_water}, dropped.

    {1 No crossing}

    When no chain reaches into the rectangle (no piece), the rectangle is all land or
    all water, apart from the rings inside it. Decided at a corner of the rectangle
    that lies on no coastline: inside the smallest closed chain containing it (land if
    counter-clockwise, water if clockwise); otherwise on the side of the nearest
    coastline segment (left: land, right: water). No coastline at all: land, and no
    sea (an extract without coastline, Liechtenstein or Luxembourg, is not in the sea;
    no attempt is made to detect an all-water extract).

    {1 Limits}

    - Only the rectangle is covered: the result depends on it (a coastline cut by the
      extract's boundary is closed by the dangling-end fallback, which may run over land
      or sea that the extract does not contain).
    - Rings are not checked for self-intersection, and crossings between different
      chains are not detected (except for extensions). A way whose direction is wrong
      shows up as branching nodes and dangling ends, never repaired.
    - Nesting is quadratic in the number of rings (bounding-box tests).
    - Planar, in degrees: no antimeridian handling.

    {1 Grid split}

    {!split} cuts the result on a grid ({!Clip.polygon}, recursive bisection along grid
    lines, so each vertex is clipped about [log2] of the number of cells times). The
    cuts are interior edges of the pieces: invisible in fills, visible if the rings are
    stroked. Cut points are rounded (half a unit, see {!Clip}), and a piece cut twice
    is cut from already rounded edges, so adjacent pieces may differ by about a unit (1
    cm) along a cut, and the total area by the rounding of the cut points. *)

type way = {
  id : int;
  first_node : int;
  last_node : int;
  coords : Geom.Coords.t;  (** All the way's vertices, both ends included. *)
}

type side = Left | Right | Bottom | Top

type diagnostic =
  | Invalid_rectangle  (** [xmin >= xmax] or [ymin >= ymax]: no sea. *)
  | Duplicate_way of { way : int }
  | Short_way of { way : int }
  | Branching_node of { node : int; incoming : int list; outgoing : int list }
      (** Way ids ending ([incoming]) and starting ([outgoing]) at the node. *)
  | Dangling_end of { node : int; at_start : bool; x : int; y : int; side : side; distance : int }
      (** A chain end strictly inside the rectangle, extended to [side] over [distance]
          units. [at_start]: the chain's first node. *)
  | Crossing_extension of { node : int }
      (** The extension of that dangling end meets another coastline segment (or
          extension) whichever side it goes to. *)
  | Unmatched_exit of { x : int; y : int }
      (** Two exits in a row along the border (no entry between). *)
  | Broken_walk of { x : int; y : int }
      (** A piece (entering at this point) on no closed walk: dropped. *)
  | Walk_orientation of { x : int; y : int }
      (** A border-walk ring (through this point) that is counter-clockwise, so encloses
          no water (crossing coastlines): dropped. *)
  | Degenerate_ring of { node : int }
      (** A closed chain with fewer than 3 distinct vertices or no area: dropped. *)
  | Island_on_land of { node : int }
  | Water_in_water of { node : int }

val kind : diagnostic -> string
(** ["invalid-rectangle"], ["duplicate-way"], ["short-way"], ["branching-node"],
    ["dangling-end"], ["crossing-extension"], ["unmatched-exit"], ["broken-walk"],
    ["walk-orientation"], ["degenerate-ring"], ["island-on-land"], ["water-in-water"]. *)

val pp_diagnostic : Format.formatter -> diagnostic -> unit

type background = Walk  (** Pieces cross the rectangle. *) | Sea | Land

type stats = {
  ways : int;  (** Used (after duplicates and short ways). *)
  chains : int;
  closed : int;  (** Closed chains (with a vertex outside the rectangle or not). *)
  rings : int;  (** Closed chains inside the rectangle (islands and lakes). *)
  outside : int;  (** Chains with no piece inside the rectangle and not rings. *)
  pieces : int;
  crossings : int;  (** Border points of pieces that are not dangling ends. *)
  dangling : int;
  walk_rings : int;
  islands : int;  (** Holes. *)
  lakes : int;
  background : background;
}

type result = {
  sea : Geom.Multi_polygon.t;
      (** Outer rings counter-clockwise, holes clockwise; every vertex in the rectangle. *)
  stats : stats;
  diagnostics : diagnostic list;  (** In order of discovery. *)
}

val sea : Clip.rect -> way array -> result

val split : cell:int -> Geom.Multi_polygon.t -> ((int * int) * Geom.Multi_polygon.t) list
(** [split ~cell mp]: the pieces of [mp] in the cells of the grid of step [cell] units
    anchored at 0 (cell [(i, j)] is [[i cell, (i+1) cell] x [j cell, (j+1) cell]]), one
    multipolygon per non-empty cell, sorted by [(j, i)].
    @raise Invalid_argument if [cell <= 0]. *)

val area2 : Geom.Multi_polygon.t -> int
(** Twice the area ({!Predicates.polygon_area2} summed). *)
