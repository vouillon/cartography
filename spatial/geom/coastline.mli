(** Sea polygons from coastline ways, inside a rectangle (the region an extract
    covers).

    OSM coastlines are directed: {e land on the left, water on the right}. This
    module turns the [natural=coastline] ways of an extract into the polygons of
    the water inside a rectangle, the way osmcoastline does, without any
    external data. It is pure geometry on fixed-point coordinates ({!Geom}) and
    never raises on bad data: what it cannot make sense of is reported as a
    {!diagnostic}.

    {1 Stitching}

    Ways are chained by their endpoint node ids, {e in their own direction} (a
    way is never reversed): a way ending at node [n] is followed by a way
    starting at [n]. A node where more than one way starts, or more than one way
    ends, is a data error ({!Branching_node}); the walk then takes the way with
    the smallest id and the others start chains of their own. Chains start at
    ways whose first node no way ends at, then at the remaining nodes where more
    ways start than end, then (cycles) at the smallest unused way id. A chain
    ending at its own start node is {e closed}. A way listed twice (same id) is
    used once ({!Duplicate_way}); a way with fewer than 2 vertices is ignored
    ({!Short_way}). Consecutive duplicate vertices are removed.

    {1 Closed chains (rings)}

    A closed chain with every vertex in the closed rectangle is a ring. A
    counter-clockwise ring (land on the left = inside) is an island or a
    continent: a hole in the sea. A clockwise ring is water enclosed by land (a
    lake mapped as coastline, rare): a sea polygon of its own. A closed chain
    with a vertex outside the rectangle is cut open at a vertex outside and
    treated as an open chain.

    {1 Open chains: clipping and the border walk}

    Open chains are clipped to the rectangle ({!Clip.line}, same cut points as
    {!Clip.polygon}); each piece inside enters the rectangle at a border point
    and leaves it at another one. A piece that ends (or starts) strictly inside
    the rectangle is a chain end that does not reach the border: {e dangling}.
    Fallback: the end is extended by a straight segment to the border,
    perpendicular to a side: the nearest side whose segment meets no coastline
    segment and no earlier extension (sides by distance; ties: left, right,
    bottom, top), reported as {!Dangling_end}. When every side's segment meets
    something, the nearest is taken and {!Crossing_extension} is reported too.
    On an extract this is the normal case: an extract's coastline stops at the
    extract's boundary (a polygon), not at its bounding box.

    The border points are sorted along the perimeter, clockwise from the
    top-left corner; points at the same place are ordered by the direction of
    the piece there (the angle from the border's backward direction). Cut points
    are rounded, so two crossings less than a unit apart can share a point (and
    a direction, for a spike poking a unit into the rectangle): within a group
    of events at the same point that does not alternate entry/exit with the
    event before it, entries and exits are interleaved (each kind in its order);
    such pieces bound no area there. Water lies on the right of every piece, so
    from a piece's exit the water continues clockwise along the border, up to
    the next entry: each exit is joined to the next entry clockwise, through the
    corners in between. Following these links from piece to piece closes rings
    of water (clockwise; stored counter-clockwise). An exit followed by another
    exit is a data error ({!Unmatched_exit}); the links then form a functional
    graph whose cycles are the rings, and the pieces on no cycle are dropped
    ({!Broken_walk}). A ring with no area is dropped.

    {1 Islands, lakes, nesting}

    Rings are nested by containment (bounding-box prefilter, then an exact
    point-in-ring test on the first vertex, or edge midpoint, not on the
    candidate's boundary); the parent of a closed ring is the smallest ring
    containing it. An island must lie in water (a border-walk ring, the whole
    rectangle, or a lake) and becomes a hole of it; otherwise {!Island_on_land},
    dropped. A lake must lie on land (inside an island, or outside every water
    ring); otherwise {!Water_in_water}, dropped.

    {1 No crossing}

    When no chain reaches into the rectangle (no piece), the rectangle is all
    land or all water, apart from the rings inside it. Decided at a corner of
    the rectangle that lies on no coastline: inside the smallest closed chain
    containing it (land if counter-clockwise, water if clockwise); otherwise on
    the side of the nearest coastline segment (left: land, right: water). No
    coastline at all: land, and no sea (an extract without coastline,
    Liechtenstein or Luxembourg, is not in the sea; no attempt is made to detect
    an all-water extract).

    {1 Limits}

    - Only the rectangle is covered: the result depends on it (a coastline cut
      by the extract's boundary is closed by the dangling-end fallback, which
      may run over land or sea that the extract does not contain).
    - Rings are not checked for self-intersection, and crossings between
      different chains are not detected (except for extensions). A way whose
      direction is wrong shows up as branching nodes and dangling ends, never
      repaired.
    - Nesting is quadratic in the number of rings (bounding-box tests).
    - Planar, in degrees: no antimeridian handling.

    {1 Grid split}

    {!split} cuts the result on a grid ({!Clip.polygon}, recursive bisection
    along grid lines, so each vertex is clipped about [log2] of the number of
    cells times). The cuts are interior edges of the pieces: invisible in fills,
    visible if the rings are stroked. Cut points are rounded (half a unit, see
    {!Clip}), and a piece cut twice is cut from already rounded edges, so
    adjacent pieces may differ by about a unit (1 cm) along a cut, and the total
    area by the rounding of the cut points. *)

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
  | Dangling_end of {
      node : int;
      at_start : bool;
      x : int;
      y : int;
      side : side;
      distance : int;
    }
      (** A chain end strictly inside the rectangle, extended to [side] over
          [distance] units. [at_start]: the chain's first node. *)
  | Crossing_extension of { node : int }
      (** The extension of that dangling end meets another coastline segment (or
          extension) whichever side it goes to. *)
  | Unmatched_exit of { x : int; y : int }
      (** Two exits in a row along the border (no entry between). *)
  | Broken_walk of { x : int; y : int }
      (** A piece (entering at this point) on no closed walk: dropped. *)
  | Walk_orientation of { x : int; y : int }
      (** A border-walk ring (through this point) that is counter-clockwise, so
          encloses no water (crossing coastlines): dropped. *)
  | Degenerate_ring of { node : int }
      (** A closed chain with fewer than 3 distinct vertices or no area:
          dropped. *)
  | Island_on_land of { node : int }
  | Water_in_water of { node : int }

val kind : diagnostic -> string
(** ["invalid-rectangle"], ["duplicate-way"], ["short-way"], ["branching-node"],
    ["dangling-end"], ["crossing-extension"], ["unmatched-exit"],
    ["broken-walk"], ["walk-orientation"], ["degenerate-ring"],
    ["island-on-land"], ["water-in-water"]. *)

val pp_diagnostic : Format.formatter -> diagnostic -> unit

type background = Walk  (** Pieces cross the rectangle. *) | Sea | Land

type stats = {
  ways : int;  (** Used (after duplicates and short ways). *)
  chains : int;
  closed : int;
      (** Closed chains (with a vertex outside the rectangle or not). *)
  rings : int;  (** Closed chains inside the rectangle (islands and lakes). *)
  outside : int;
      (** Chains with no piece inside the rectangle and not rings. *)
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
      (** Outer rings counter-clockwise, holes clockwise; every vertex in the
          rectangle. *)
  stats : stats;
  diagnostics : diagnostic list;  (** In order of discovery. *)
}

val sea : ?background:bool -> Clip.rect -> way array -> result
(** [~background]: when no piece crosses the rectangle, water ([true]) or land
    around the rings, instead of deciding it from the coastline (see "No
    crossing"). *)

val split :
  cell:int -> Geom.Multi_polygon.t -> ((int * int) * Geom.Multi_polygon.t) list
(** [split ~cell mp]: the pieces of [mp] in the cells of the grid of step [cell]
    units anchored at 0 (cell [(i, j)] is
    [[i cell, (i+1) cell] x [j cell, (j+1) cell]]), one multipolygon per
    non-empty cell, sorted by [(j, i)].
    @raise Invalid_argument if [cell <= 0]. *)

val area2 : Geom.Multi_polygon.t -> int
(** Twice the area ({!Predicates.polygon_area2} summed). *)

(** {1 Grid assembly}

    {!sea} holds every coastline of the rectangle at once (and {!split} the
    whole result): its memory grows with the coastline. The grid assembly
    computes the same water cell by cell of the grid of {!split}, so that only
    the coastline of one cell is held at a time (osmcoastline works the same way
    over the planet):

    + {b Chain ends} ({!summary}, {!ends}): the ways are stitched by their end
      nodes only (as in {!sea}, from one {!summary} per way: its end vertices,
      not its geometry), which gives the chain ends strictly inside the
      rectangle: the dangling ends.
    + {b Extensions} ({!blocked}, {!extend}): each dangling end is extended to
      the rectangle's border exactly as {!sea} does (same sides, same order,
      same tests against the coastline segments and the earlier extensions). The
      test against the coastline runs way by way ({!blocked}); the choice
      ({!extend}) on the few ends. The extensions become two-vertex ways
      ({!extension_way}).
    + {b Fragments} ({!fragments}): each way (extensions included) is cut into
      the runs of its consecutive segments meeting a cell (closed rectangles: a
      segment on a grid line belongs to both cells). A run keeps the way's node
      id at a way end and gets a node id of its own at a cut (outside the cell,
      so never dangling, and never stitched). Fragments are named after their
      way and first vertex, so they sort like their ways.
    + {b Cells} ({!cell_sea}): {!sea} on the cell's rectangle (the grid cell
      clipped to the extract's rectangle) with the cell's fragments. Pieces
      enter and leave at the cell's border; cut points are those of {!Clip}, the
      same in the two cells sharing a side. The water status along each side is
      kept. A cell that no piece crosses (its coastline only touches it, or
      rings inside it) is decided like a cell without coastline, from its
      neighbours (its own coastline, cut out of context, cannot tell): both
      variants are kept, water and land around its rings.
    + {b Cells without coastline} ({!fill}): a cell meeting no fragment is all
      water or all land, like the sides it shares with its neighbours (no
      coastline meets them). Within a row, a run of such cells takes the status
      of the east side of the cell with coastline before it (of the west side of
      the first one for the run at the start of the row); a row without crossed
      cell the status of the nearest row with coastline below it (above it
      otherwise), at the line between them. Without any cell with coastline, the
      side of the coastline segment nearest to the rectangle's lower left corner
      ([fallback]; land without coastline).

    Differences with {!sea} then {!split}: cut points are rounded at each cell
    border rather than once on the global result (adjacent cells still share
    them); a ring inside a cell is decided by that cell's coastline only; data
    errors (branching nodes, crossings, wrong directions) are dealt with cell by
    cell, so their effect stays in the cells where they are. On consistent data
    the water is the same up to the rounding of cut points. Memory: the global
    steps hold a few integers per way and per dangling end; the cells, one
    cell's coastline at a time; {!fill}, three booleans per cell with coastline.
*)

type grid = {
  rect : Clip.rect;
  cell : int;
  i0 : int;
  j0 : int;
  i1 : int;
  j1 : int;
}
(** The cells of step [cell] (as in {!split}) meeting the rectangle with a
    positive area: [i0..i1] x [j0..j1], inclusive. *)

val grid : Clip.rect -> cell:int -> grid
(** @raise Invalid_argument if [cell <= 0]. *)

val cell_rect : grid -> int -> int -> Clip.rect
(** The cell [(i, j)] clipped to the rectangle. *)

val split_antimeridian : way -> way list
(** Splits any segment jumping across the antimeridian
    ([|bx - ax| > 1_800_000_000]) at [±1_800_000_000] (interpolating latitude),
    returning [[ w ]] unchanged when no segment crosses. *)

val fragments : grid -> way -> ((int * int) * way) list
(** The runs of the way in the cells [(i, j)] its segments meet, in [(j, i)]
    order then by position along the way. A way with fewer than 2 vertices gives
    none.
    @raise Invalid_argument for a way of more than [2{^20}] vertices. *)

val way_of_fragment : int -> int
(** The way id of a fragment id. *)

type summary = {
  sid : int;
  sfirst : int;
  slast : int;
  vertices : int;
  fx : int;  (** First vertex (0 without vertex). *)
  fy : int;
  lx : int;  (** Last vertex. *)
  ly : int;
  any_inside : bool;  (** A vertex in the closed rectangle. *)
  any_outside : bool;
  near_d : float;
      (** Squared distance from the rectangle's lower left corner to the way's
          nearest segment ([infinity] without segment). *)
  near_side : int;
      (** The corner is on that segment's water side: 1, land side: 0; -1
          undecided. *)
  near_end : int;
      (** 1 (2): the nearest point is the way's first (last) vertex, so that the
          side depends on the adjacent way of the chain; 0 otherwise. *)
  sx : int;  (** Second vertex. *)
  sy : int;
  px : int;  (** Penultimate vertex. *)
  py : int;
}
(** What the global step needs of a way. *)

val summary : Clip.rect -> way -> summary

val summary_arrays :
  Clip.rect ->
  id:int ->
  first_node:int ->
  last_node:int ->
  int array ->
  int array ->
  int ->
  summary
(** Like {!summary}, directly on prefix [\[0, len)] of parallel coordinate
    arrays without allocating a {!Geom.Coords.t}. *)

type dangling = {
  node : int;
  at_start : bool;
  x : int;
  y : int;
  feet : (int * side * int * int) list;
}
(** A chain end strictly inside the rectangle, with the feet of its
    perpendiculars on the four sides (distance, side, point), nearest first. *)

type ends = {
  erect : Clip.rect;
  e_ways : int;  (** Ways used (after duplicates and short ways). *)
  e_chains : int;
  e_closed : int;
  e_outside : int;  (** Chains with no vertex in the rectangle. *)
  crosses : bool;
      (** A chain has vertices inside and outside the rectangle, or a dangling
          end. *)
  dangling : dangling array;  (** In the order {!sea} meets them. *)
  fallback : bool;
      (** Water at the lower left corner, by the nearest segment. *)
  ediagnostics : diagnostic list;
      (** Of the stitching: duplicate and short ways, branching nodes. *)
}

val ends : Clip.rect -> summary array -> ends

val blocked : ends -> way -> (int * int) list
(** The pairs (dangling end, foot) whose segment meets a segment of the way not
    incident to the end. *)

type blocker
(** Spatial index over the axis-aligned feet of {!ends.dangling} for O(log n)
    blocking queries. *)

val make_blocker : ends -> blocker

val blocker_may_hit :
  blocker -> xmin:int -> ymin:int -> xmax:int -> ymax:int -> bool
(** [true] iff the bounding box overlaps at least one dangling end's foot. *)

val blocked_indexed : blocker -> way -> (int * int) list
(** Same set of [(dangling_index, foot_index)] pairs as {!blocked}, using the
    indexed axis-aligned feet. *)

type extension = {
  dnode : int;
  dat_start : bool;
  dx : int;
  dy : int;
  side : side;
  distance : int;
  bx : int;  (** The foot on the border. *)
  by : int;
  crossing : bool;  (** No free side: the nearest, meeting a coastline. *)
}

val extend : ends -> (int * int) list -> extension list * diagnostic list
(** The extension of each dangling end given every blocked pair: the nearest
    side not blocked and meeting no earlier extension. Diagnostics
    {!Dangling_end} and {!Crossing_extension}, in order. *)

val extension_way : int -> extension -> way
(** The [k]-th extension as a way (id [-(k + 1)]) from the border to the chain's
    start, or from the chain's end to the border. *)

type cell_result = {
  crossed : bool;  (** A piece crosses the cell. *)
  water : Geom.Multi_polygon.t;
      (** As {!result.sea}, in the cell's rectangle; for a cell no piece crosses
          (its coastline only touches it, or rings inside), with water around.
      *)
  water_on_land : Geom.Multi_polygon.t;
      (** A cell no piece crosses, with land around. *)
  sides : bool array;
      (** Water along the west, east, south and north sides (at least two of the
          points at a quarter, half and three quarters; meaningful for a side
          that no coastline meets). *)
  cstats : stats;
  cdiagnostics : diagnostic list;
      (** Without those of the stitching (reported once by {!ends}); of the
          variant with water around for a cell no piece crosses. *)
  land_diagnostics : diagnostic list;  (** Of the variant with land around. *)
}

val cell_sea : grid -> int -> int -> way array -> cell_result
(** [cell_sea g i j fragments]. *)

val fill :
  grid ->
  cells:(int * int * bool array) array ->
  background:bool ->
  (int * int * int) list * bool
(** [fill g ~cells ~background], [cells] the cells with coastline
    [(i, j, sides)] sorted by [(j, i)], [background] the status without any: the
    runs [(j, i_first, i_last)] of water cells without coastline, in [(j, i)]
    order, and the water status of the rectangle's lower left corner. *)

val cell_ring : grid -> int -> int -> Geom.Multi_polygon.t
(** The whole cell (clipped to the rectangle), counter-clockwise. *)

type grid_stats = {
  gways : int;
  gchains : int;
  gclosed : int;
  goutside : int;
  gdangling : int;
  cells : int;  (** Cells with coastline. *)
  filled : int;  (** Water cells without coastline. *)
  gpieces : int;  (** Sums over the cells with coastline of {!stats}. *)
  gcrossings : int;
  gwalk_rings : int;
  grings : int;
  gislands : int;
  glakes : int;
  gbackground : background;
      (** [Walk] if a chain crosses the rectangle's border, else the status of
          the lower left corner. *)
}

type grid_result = {
  cells_water : ((int * int) * Geom.Multi_polygon.t) list;
      (** Non-empty, sorted by [(j, i)]. *)
  gstats : grid_stats;
  gdiagnostics : diagnostic list;
      (** Of {!ends}, {!extend}, then of the cells in [(j, i)] order. *)
}

val sea_grid : Clip.rect -> cell:int -> way array -> grid_result
(** The grid assembly in memory, in one call: the reference of the engine's
    version ({!Osm_geometry.Coast}). *)
