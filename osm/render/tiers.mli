(** Zoom tiers (M6b, design note §8.1): the map stored several times, each copy
    holding what is drawn over a range of zooms, with geometry simplified to
    that range. Built by engine queries into one feature table per tier, sorted
    by a Hilbert key in Web Mercator ({!Feature.hilbert}).

    {b Contents.} Tier [t], drawn at zooms [\[min_zoom, max_zoom)], holds the
    features of the classes visible somewhere in that range: a class is in the
    tier when its smallest [min_zoom] (over its layers, {!Style}) is below
    [max_zoom]. The last tier (from zoom 14) holds every class, with the
    geometry unchanged.

    {b Simplification} of the other tiers, at the scale of [max_zoom] (the most
    detailed zoom the tier is drawn at), where a pixel is
    [p = 2 pi R / 256 / 2{^ max_zoom}] Mercator metres:
    + every line and ring is simplified ({!Spatial_geom.Simplify},
      Douglas-Peucker) with a tolerance of [tolerance_px * p], on projected
      coordinates (longitude, and Mercator [y] in the same units), so that the
      tolerance is the same in every direction; the kept vertices keep their
      exact coordinates. Rings that would fold to nothing or lose their area are
      dropped ([~small:Drop]), so no ring has fewer than 3 vertices, and a
      polygon whose outer ring is dropped is dropped. With [snap] (off by
      default), the kept vertices are then moved to a grid of the tolerance and
      consecutive duplicates removed, as the old renderer did ([surfaces.ml]):
      measured on Luxembourg, it removes 0.3% of the coarse tiers' bytes, and
      the float32 chunks gain nothing from small integers;
    + filled areas smaller than [min_area_px] square pixels are dropped (8, as
      the old renderer's area threshold), except the pieces of the sea
      (geometry/sea, cut on a grid: dropping the small pieces along the coast
      would leave holes); lines and outlines whose box is smaller than [drop_px]
      pixels on both axes are dropped. {b Fill polygons} are kept valid
      ({!Topology}; since 2026-12-09): first, in every tier, rings of a polygon
      sharing a stretch of edge (two holes drawn side by side on the same nodes,
      which OSM allows) are merged into one ring, the shared edges removed (no
      vertex moves, the area is the same); then, where Douglas-Peucker makes a
      polygon whose source is valid invalid (a ring crossing or touching itself,
      two rings meeting, a hole left outside the outer ring or inside another
      hole), dropped vertices are kept back until it is valid
      ({!Topology.repair}; the tolerance still holds). A polygon invalid in its
      source (rings touching at a point, which OSM allows too, included) is
      simplified as before. Lines and outline-only areas are not concerned.
      Simplification is per feature: two features sharing a boundary (adjacent
      landuse, an administrative boundary and the next one) are simplified
      apart, and their shared parts may drift apart by up to the tolerance (gaps
      and overlaps of at most [tolerance_px] pixels at [max_zoom]).

    {b Oversized features} (box wider or taller than [grid_px] pixels at the
    tier's grid zoom) are shattered on a grid of cells of that size
    ({!Spatial_geom.Clip}, aligned on the origin of longitudes and latitudes, in
    1e-7 degree units): each non-empty cell gives one row ([piece] 1, 2, ... in
    cell order; 0 for a whole feature). Pieces of a line meet exactly; pieces of
    a polygon share their cut vertices. Rings of an area class without fill
    (administrative boundaries, drawn by their outline) are cut as lines, so
    that the grid is never stroked. Classes with both a fill and an outline
    (buildings) are never shattered.

    {b Joined lines} ({!Line_merge}) are cut first, in a tier with a finite
    [chain_px] (the last: 256 pixels at zoom 16, 611 m), at their ways'
    junctions into runs no larger than that (or than their largest way), each a
    feature named by its smallest way; bridges and the lines of classes with a
    stroke beside them ({!Layering.beside}) are left whole ({!Line_merge.runs}).
    The coarse tiers keep the whole chains. A run larger than [grid_px] is then
    shattered like any line.

    {b Layering}: see {!Layering}; the bucket is a column.

    {b The grid of format v3} (with [~grid], [osmq render-chunks --format-v3]):
    after simplification and the size tests (unchanged, on the source
    coordinates), every vertex is projected to the map's frame
    ({!Map_format.Map_pack.x_of_lon}) and rounded to the nearest multiple of the
    tier's quantum ([round (x / q)], an integer: the same grid in every chunk),
    then cleaned ({!snap}); the shapes are then shattered on square cells of
    [round (grid_m / q)] grid units ([grid_px] pixels at the tier's detail zoom
    at any latitude; {!grid_cell}), aligned on the grid point nearest to the
    Mercator origin (their sides on the grid; {!grid_cell_origin}), whose cut
    points are grid points too ({!Spatial_geom.Clip} rounds them to integers)
    shared by both cells, and the chunk builder triangulates the grid points
    themselves: what is triangulated, stored and drawn are the same points. The
    tier table's [lons] and [lats] then hold the grid coordinates (its box stays
    in 1e-7 degree, and its key is computed from that box as in format 2:
    {!Feature.hilbert}).

    {b Fill polygons on the grid} (since 2026-12-09): a simplified polygon
    (after the repair in 1e-7 degree above) is also checked on the grid points
    it will have, cleaned ({!Topology.valid_on_grid}: no crossing, overlap or
    T-junction, point contacts at shared vertices allowed); when it is not valid
    there, dropped vertices are kept back until it is ({!Topology.repair}
    [~on_grid]), as long as its whole source, snapped and cleaned the same way,
    is valid on the grid; when it is not, the repair is tried all the same for a
    few rounds and kept only if it succeeds. Otherwise the polygon is the one of
    the 1e-7 degree repair, as without the grid, and goes to the fallback
    ({!snap_full}). The tier that is not simplified (the last) is not concerned.
*)

open Engine

type tier = {
  min_zoom : float;
  max_zoom : float;  (** [infinity] for the last tier. *)
  detail_zoom : float;
      (** The zoom of the pixel size below: [max_zoom], or 16 for the last tier.
      *)
  tolerance_px : float;  (** 0: no simplification. *)
  drop_px : float;  (** Lines and outlines: 0, nothing dropped. *)
  min_area_px : float;
      (** Filled areas: in square pixels; 0, nothing dropped. *)
  snap : bool;  (** Snap the simplified vertices to a grid of the tolerance. *)
  grid_px : float;
  chain_px : float;
      (** Joined lines larger than this (pixels at [detail_zoom], on either
          axis) are cut into runs at their members' junctions
          ({!Line_merge.runs}); [infinity]: never. *)
}

val defaults : tier array
(** [\[0, 7)], [\[7, 10)], [\[10, 12)], [\[12, 14)], [\[14, inf)]; tolerance 0.5
    pixel, drop below 1 pixel, except the last tier (neither); grid of 1024
    pixels (at zoom 16 for the last tier: 2.4 km); joined lines cut into runs of
    256 pixels in the last tier only (611 m), whole in the others. *)

val pixel_m : float -> float
(** Mercator metres per pixel at a zoom. *)

val tolerance_m : tier -> float
val grid_m : tier -> float
val chain_m : tier -> float

val class_min_zoom : int -> float
(** The smallest [min_zoom] of the layers of a class. *)

val in_tier : tier -> int -> bool
(** The class is drawn at the zooms of the tier. The lines of the long rivers
    ({!Style.long_river}) are only in the tiers below {!Style.river_zoom}, those
    of {!Style.low_tunnel} below {!Style.tunnel_zoom}. *)

(** The tier tables: one row per feature or piece. *)
module Feature : sig
  val def : Table.def
  val cls : int E.t
  val bucket : int E.t

  val osm_type : string E.t
  (** ["way"], ["relation"], or ["sea"] (geometry/sea). *)

  val osm_id : int E.t

  val piece : int E.t
  (** 0: the whole feature; 1, 2, ...: pieces of a shattered one. *)

  val closed : bool E.t
  (** The parts are rings (stored without closing vertex, grouped into
      polygons); else open polylines. *)

  val lons : int list E.t
  val lats : int list E.t

  val parts : int list E.t
  (** Offsets of the parts (rings or polylines) into the vertices, with the
      final one. *)

  val polygons : int list E.t
  (** Of rings: offsets of the polygons into the parts, with the final one (as
      {!Osm_geometry.Feature_tables.Polygons.polygons}); [[0]] for polylines. *)

  val min_lon : int E.t
  val min_lat : int E.t
  val max_lon : int E.t
  val max_lat : int E.t

  val hilbert : int E.t
  (** The key the table is sorted by: {!Spatial.Hilbert.of_mercator} of the
      centre of the row's box in Web Mercator (the midpoint of [x] and of [y] of
      its corners), computed for every row here, not the source table's
      [hilbert] (in 1e-7 degree, {!Spatial.Hilbert.of_lon_lat}): the curve's
      cells are squares on the screen at every latitude. The chunk builder cuts
      the table in this order. *)

  val fallback : int list E.t
  (** Format v3: the triangles of a row with a polygon that snapping made
      invalid ({!snap_full}), as indices into its vertices; [[]] otherwise (and
      always in format 2): the chunk builder triangulates the row. *)
end

val directed : tier -> bool
(** The tier draws one-way arrows ([max_zoom] above {!Layering.arrow_zoom}): its
    lines are those joined with one-way keys ({!Line_merge.materialize}), the
    others' those joined without (but for {!Layering.sided} classes, joined head
    to tail in both). *)

val sources : ?lines:Table.t -> ?tier:tier -> Build.tables -> Q.t list
(** The classified features of every source table, in the schema of the tier
    tables without [piece] (one query per table: polygons, lines, coastlines,
    sea). A new source table is one more element of this list. With [~lines]
    ([render/lines], bound to {!Line_merge.Joined}), the lines and coastlines
    are taken from it, joined end to end (one row per chain, named by its
    smallest way; with [~tier] of finite [chain_px], one row per run of the
    chain, named by its smallest way); else from the feature tables, one row per
    way. With [~tier], buckets are {!Layering.tier_bucket} of the tier's
    [max_zoom]. *)

val classified : ?lines:Table.t -> ?tier:tier -> Build.tables -> Q.t
(** The union of {!sources}. *)

type shape = bool * int array * int array * int array * int array
(** [closed], [lons], [lats], [parts], [polygons], as the columns of {!Feature}.
*)

(** {1 The grid of format v3} *)

type grid = {
  frame : Map_format.Map_pack.frame;
  quantum : float;  (** Metres. *)
}

val grid_x : grid -> int -> int
(** [grid_x g lon]: the grid coordinate of a longitude (1e-7 degree):
    [round (Map_pack.x_of_lon frame lon /. quantum)]. *)

val grid_y : grid -> int -> int

val lon_of_grid : grid -> int -> int
(** Back to 1e-7 degree (rounded): for boxes and Hilbert keys. *)

val lat_of_grid : grid -> int -> int

val grid_cell : grid -> tier -> int
(** The side of the tier's shattering cells on the grid, in grid units: square,
    [round (grid_m tier /. quantum)], that is [grid_m] Mercator metres
    ([grid_px] screen pixels at the tier's detail zoom) up to half a quantum,
    whatever the frame (cells in 1e-7 degree, without a grid, are [grid_m] wide
    and [1 / cos lat] times as tall). *)

val grid_cell_origin : grid -> int * int
(** A corner of the cells on the grid: the grid point nearest to the Mercator
    origin, [(- round (origin_x /. quantum), - round (origin_y /. quantum))].
    Cell [(i, j)] is [x0 + i * side <= x <= x0 + (i + 1) * side], and the same
    in [y]. *)

type snap_stats = {
  rings : int array;
      (** Per class: rings snapped (of fills and of outlines). *)
  rings_dropped : int array;
      (** Outer rings (and outlines) collapsed: their polygon dropped with its
          holes. *)
  holes_dropped : int array;  (** Holes collapsed (dropped alone). *)
  line_parts : int array;
  line_parts_dropped : int array;
      (** Line parts left with fewer than 2 points. *)
  features_dropped : int array;  (** Features (or pieces) with nothing left. *)
  vertices_removed : int array;
      (** Repeated vertices and spike tips removed. *)
  self_intersecting : int array;
      (** Rings of fill left that cross or touch themselves on the grid and did
          not before snapping (the whole source ring tested). *)
  self_intersecting_before : int array;
      (** The same, already so before snapping. *)
  undecided : int array;
      (** A self-intersection or rings-meeting test ran out of its work budget.
      *)
  rings_meet : int array;
      (** Polygons of a fill whose rings (outer ring and holes, or holes) touch
          or cross each other on the grid and did not before snapping (the whole
          rings tested, every vertex before the cleanup). *)
  rings_meet_before : int array;  (** The same, already so before snapping. *)
  invalid_before : int array;
      (** Polygons invalid on the grid (a ring crossing or touching itself, or
          two rings meeting) whose source was invalid already: neither the rings
          of the vertices kept at their positions before snapping nor the whole
          rings before snapping simple and apart. Triangulated on the grid, as
          before. *)
  invalid_before_made : int array;
      (** Of those, the polygons with a ring that snapping made cross or touch
          itself (or two rings that snapping made meet), the whole rings before
          snapping tested: not flagged either, as the polygon was invalid before
          snapping (rings of another kind, say a hole crossing the outer ring).
      *)
  fallback : int array;
      (** Polygons invalid on the grid whose source was valid: flagged for the
          fallback (see {!snap_full}). *)
  fallback_whole : int array;
      (** Of those, the polygons whose source is valid only with every vertex
          before the cleanup: the rings of the vertices kept, at their positions
          before snapping, cross or meet (the cleanup dropped vertices whose
          absence makes them); the fallback triangulates the whole rings (see
          {!snap_full}). *)
  fallback_pieces : int array;
      (** Pieces (rows) of shattered flagged polygons that use it. *)
  fallback_inexact : int array;
      (** Flagged polygons or pieces where the triangulation before snapping
          does not cover it exactly: triangulated on the grid instead. *)
  fallback_unmatched : int array;
      (** Piece polygons with a vertex inside the cell matching no source
          vertex: triangulated on the grid instead. *)
  fallback_dropped : int array;
      (** Fallback triangles of zero area on the grid, dropped. *)
  fallback_flipped : int array;
      (** Fallback triangles wound clockwise on the grid (kept: the coverage is
          then not exact, by at most their area). *)
  fallback_flipped_area2 : int array;
      (** Twice their area, in grid units squared. *)
  fallback_earcut_exact : int array;
      (** Flagged polygons or pieces that earcut on the grid points covers
          exactly: its triangles kept. *)
  grid_invalid : int array;
      (** Polygons of a fill invalid on the grid in the sense of
          {!Topology.valid_on_grid} (crossing, overlapping, a T-junction: not
          only point contacts), flagged or not. *)
  grid_contacts : int array;
      (** Polygons that cross or touch on the grid in the strict sense of the
          flag but are valid on the grid ({!Topology.valid_on_grid}: point
          contacts only). *)
  grid_valid_inexact : int array;
      (** Of those, the polygons that earcut on the grid does not cover exactly
          (never expected). *)
  pieces_inexact : int array;
      (** Shattered fill features with a piece that its triangles (earcut on the
          grid, or the fallback's) do not cover exactly. *)
  kept_whole : int array;
      (** Of those, the features kept whole: covered better so (see
          {!transform_full}). *)
  kept_whole_too_big : int array;
      (** Of those, the features that would have been kept whole but for their
          size (more points than a chunk holds): shattered all the same. *)
  mutable diagnostic_ns : int;
      (** Time in the self-intersection and rings-meeting tests. *)
  mutable fallback_ns : int;  (** Time triangulating rows with the fallback. *)
  mutable pieces_ns : int;  (** Time checking the coverage of fill pieces. *)
}

val new_snap_stats : unit -> snap_stats

val clean_ring : int array -> int array -> int array
(** [clean_ring xs ys]: the vertices of a ring kept (indices, increasing): a
    vertex equal to the previous one is dropped, and so is the tip of a spike (a
    vertex whose two neighbours are equal), again until there is none, across
    the ring's closing too; of a run of equal vertices, the first is kept. *)

val self_intersects : int array -> int array -> bool option
(** [self_intersects xs ys]: whether a ring crosses or touches itself
    ({!Spatial_geom.Predicates.ring_self_intersects_arrays}; [None]: undecided
    within its work budget), consecutive repeated vertices removed first, and a
    last vertex equal to the first. *)

val ring_area2 : int array -> int array -> int -> int -> int
(** [ring_area2 xs ys a n]: twice the signed area of the ring of vertices
    [a .. a + n - 1], exactly. *)

type whole_src = {
  wx : int array;
      (** The polygon's rings before snapping, every vertex (1e-7 degree). *)
  wy : int array;
  wrings : int array;
      (** Where each ring starts in [wx], [wy], then their length. *)
  into : int array;
      (** Per vertex, the vertex of the snapped polygon it stands for (an index
          from the polygon's first vertex): its own, or for a vertex the cleanup
          dropped, the one it was merged into ({!Topology.clean_ring_into}). *)
}

type snapped = {
  shape : shape;
  src_x : int array;
      (** The positions before snapping (1e-7 degree) of the shape's vertices,
          one to one; [[||]] when no polygon is flagged. *)
  src_y : int array;
  flagged : bool array;  (** Per polygon of the shape: it gets the fallback. *)
  whole_src : whole_src option array;
      (** Per polygon: for a polygon flagged on its whole rings only
          ({!snap_stats.fallback_whole}), those rings. *)
}

val snap_full : grid -> snap_stats -> cls:int -> shape -> snapped option
(** {!snap}, with the fallback's inputs. A polygon of a fill is flagged when it
    is invalid on the grid (one of its rings crosses or touches itself, or two
    of its rings meet) and was valid before snapping: each ring of its kept
    vertices, at their positions before snapping, simple, and no two of them
    meeting; or, when they are not, its rings before snapping with every vertex
    (those the cleanup dropped too) simple and apart ([whole_src]). A polygon
    that was invalid before keeps the triangulation on the grid (as format 2
    triangulates it as it is).

    {b The fallback}, for a flagged polygon that earcut on the grid points does
    not cover exactly (a triangle clockwise, or the triangles' area other than
    the polygon's; when it does, its triangles are kept): the polygon before
    snapping (the kept vertices at their positions before snapping) is
    triangulated ({!Build.triangles}), and its triangles are used on the grid
    points, those of zero area there dropped. The stored points stay the grid
    points; only the triangles change. A triangulation of a polygon is a sum of
    triangles whose interior edges cancel: on any positions of the vertices, the
    triangles' signed winding numbers add up to the rings' — every point inside
    the snapped rings (winding number not zero) is covered, and only triangles
    turned clockwise by snapping (each vertex moving by half a quantum at most)
    cover a sliver twice or outside. When the triangulation before snapping is
    not exact (counted), the grid's is kept.

    {b On the whole rings} ([whole_src]): the cleanup can drop vertices (a
    spike's tip, a vertex repeated on the grid) whose absence makes the rings of
    the vertices kept cross at their positions before snapping, while the rings
    with every vertex do not. Those whole rings are triangulated, and each of
    their vertices stands for a vertex of the snapped polygon: its own grid
    point, or for a vertex dropped, the kept vertex it was merged into (the one
    it repeats, or the base of the spike). A triangle with two vertices standing
    for the same one has zero area and is dropped. Each dropped vertex between
    two consecutive kept ones stands for one of those two, so each ring's image,
    walked in order, is the cleaned ring with repeats and back-and-forth steps
    along its own edges: the triangles' signed sum is still the rings' signed
    area. The bound of half a quantum per vertex does not hold for a spike's tip
    (it moves to the spike's base): only the sum is kept, and the triangles
    turned clockwise are counted as above. The pieces of such a polygon are
    matched to the positions before snapping of the vertices kept (below), which
    may cross: their triangulation before snapping is then inexact (counted) and
    the grid's is kept, unless the feature is kept whole ({!transform_full}).

    {b Pieces}: the decision is taken on the whole polygon, before shattering,
    and the fallback applied to each piece of a flagged polygon after it: a
    piece's vertices are the polygon's grid points inside the cell, whose
    positions before snapping are known (matched by grid point and order along
    the ring), and points on the cell's border (cut points, corners): those are
    grid points ({!Spatial_geom.Clip} rounds the cut points to integers, the
    cells' sides are on the grid), shared with the next cell, and snapping
    leaves them where they are, so every vertex of the piece is again within
    half a quantum of its position before snapping and the argument above holds
    piece by piece. *)

val snap : grid -> snap_stats -> cls:int -> shape -> shape option
(** A shape on the grid ([grid_x], [grid_y]), cleaned: in each ring
    {!clean_ring}, in each line the repeated vertices removed; a ring left with
    fewer than 3 vertices or zero area is dropped (an outer ring with its holes:
    polygons stay outer ring first), a line part left with fewer than 2 vertices
    too; [None] if nothing is left. Counted in the stats under the class. *)

type topo_stats = {
  merged : int array;  (** Polygons whose rings sharing edges were merged. *)
  merged_rings : int array;  (** Rings fewer after merging. *)
  merged_outer : int array;
      (** Of the polygons merged, those with a hole merged into the outer ring.
      *)
  merge_refused : int array;
      (** Rings sharing edges left as they are ({!Topology.Refused}). *)
  simplified : int array;  (** Polygons simplified, outer ring kept. *)
  invalid_dp : int array;  (** Of which invalid after Douglas-Peucker... *)
  source_invalid : int array;
      (** ... with an invalid source: left as Douglas-Peucker made them; *)
  repaired : int array;  (** ... repaired; *)
  undecided : int array;  (** ... valid after all (the quick test gave up); *)
  stuck : int array;
      (** ... not repaired ({!Topology.Stuck}, or repeated vertices in the
          source). *)
  added : int array;  (** Vertices kept back by the repairs. *)
  grid_invalid : int array;
      (** On a grid (format v3): polygons not valid on the grid
          ({!Topology.valid_on_grid}, on the grid points they will have) after
          the repair in 1e-7 degree... *)
  grid_repaired : int array;
      (** ... repaired on the grid ({!Topology.repair} [~on_grid]); *)
  grid_added : int array;  (** Vertices kept back by those. *)
  grid_stuck : int array;
      (** ... not repaired although their source is valid on the grid; *)
  grid_source_invalid : int array;
      (** ... with a source not valid on the grid; *)
  grid_anyway : int array;
      (** of those, repaired all the same (the repair tried without the source
          checked, for a few rounds, and kept only when the result is valid on
          the grid). *)
  grid_anyway_added : int array;  (** Vertices kept back by those. *)
  grid_inconsistent : int array;
      (** The check and the repair disagreeing (never expected). *)
  mutable merge_ns : int;
  mutable check_ns : int;
  mutable repair_ns : int;
  mutable grid_check_ns : int;
  mutable grid_repair_ns : int;
}
(** Fill polygons kept valid, per class (summed over domains). *)

val new_topo_stats : unit -> topo_stats

type stats = {
  input : int;  (** Features of the tier's classes. *)
  dropped : int;  (** Removed by simplification or as too small. *)
  shattered : int;  (** Features cut into pieces. *)
  rows : int;  (** Rows of the tier table. *)
  vertices_in : int;
  vertices_out : int;
  class_vertices : int array;  (** Vertices kept, per class. *)
  snap : snap_stats;  (** With a grid; zeros without. *)
  topo : topo_stats;
}

val coarse_polygons_path : string
(** Database path ([render/polygons_coarse]) of the temporary coarse-tier
    polygon extract built by {!materialize_coarse_polygons}. *)

val materialize_coarse_polygons :
  Db.t -> Build.tables -> tier array -> Table.t option
(** Extracts the polygons belonging to any tier strictly before the last into
    {!coarse_polygons_path} so coarse tiers (0 .. n-2) scan ~10% of rows instead
    of re-decoding all detail-only buildings on every tier. Returns [None] when
    there are fewer than two tiers or the polygon table is small. *)

val roofs : Build.tables -> Building_parts.t -> tier -> Q.t
(** Only the pieces of the roofs, as {!query} gives them. *)

val query :
  ?shared_routes:bool ->
  ?coarse_polygons:Table.t ->
  ?lines:Table.t ->
  ?grid:grid ->
  Build.tables ->
  tier ->
  Q.t * (unit -> stats)
(** The sorted tier query of {!build} (without materialising
    [render/tier<index>] to disk), together with a function that finalises the
    per-tier statistics once the query has been consumed. With [shared_routes],
    split runs when route membership changes and omit the standalone route
    lines. *)

val build :
  ?shared_routes:bool ->
  ?coarse_polygons:Table.t ->
  ?lines:Table.t ->
  ?grid:grid ->
  Db.t ->
  Build.tables ->
  index:int ->
  tier ->
  Table.t * stats
(** Builds the table [render/tier<index>] of a database, sorted by [hilbert],
    [osm_type], [osm_id], [piece] (a total order: the table does not depend on
    the engine's memory budget or domains), and returns it. [~lines]: as for
    {!sources}. [~grid]: the vertices snapped to the grid (format v3, see
    above). *)

val box_key : int -> int -> int -> int -> int
(** [box_key min_lon min_lat max_lon max_lat] (1e-7 degree): the key of a box,
    {!Feature.hilbert}; the label chunks' order too ({!Labels.build}). *)

val transform_full :
  ?grid:grid * snap_stats ->
  ?topo:topo_stats ->
  tier ->
  cls:int ->
  shape ->
  (shape * int array) list * bool
(** {!transform}, each shape with its fallback triangles ([[||]]: none).

    With [~grid], a fill (without outline) is shattered unless that covers it
    worse: each piece's triangles (those the chunk builder will use: the
    fallback's, or earcut on the grid points) are checked against the piece;
    when one is not exact, the whole feature's are too, and the feature is kept
    whole when its error (twice the area by which the signed sum of its
    triangles misses its polygons', plus twice the area of its clockwise
    triangles) is smaller than the pieces' together and it fits a chunk
    ({!Map_format.Map_chunk.max_u16_points}). Clipping on the grid can make a
    piece invalid where the polygon is not: a cut point rounded to the grid
    moves an edge across a vertex less than a unit from it, a vertex on the
    cell's border meets the border edge of its own piece (a T-junction), or the
    pieces of a polygon that snapping made invalid have no valid source for the
    fallback. *)

val transform :
  ?grid:grid * snap_stats ->
  ?topo:topo_stats ->
  tier ->
  cls:int ->
  shape ->
  shape list * bool
(** [transform tier ~cls shape]: the row function of {!build}, for tests: the
    shapes one feature becomes (none if dropped; one for the last tier when not
    shattered, unchanged but for a fill's rings sharing edges, merged), and
    whether it was shattered. [~topo]: where the fill polygons kept valid are
    counted. With [~grid], snapped to it ({!snap}, the shapes in grid
    coordinates) and shattered on the grid. *)

val clip_lines :
  cell:int ->
  Spatial_geom.Geom.Coords.t list ->
  Spatial_geom.Geom.Multi_line.t list
(** [clip_lines ~cell lines]: the pieces of the polylines in each cell of the
    grid of [cell] units within their bounding box, one multi-line per cell that
    has pieces, by rows of cells from the bottom, each from the left: the same
    as {!Spatial_geom.Clip.line} on every line, cell after cell, but in time
    proportional to the cells that each segment's bounding box covers, not to
    cells × vertices (how lines and outlines are shattered). *)
