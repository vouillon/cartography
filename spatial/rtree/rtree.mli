(** Static packed Hilbert R-trees over tables.

    The indexed table is expected in a spatially coherent order (by Hilbert key,
    as the feature tables are), but any order gives exact results. The table
    itself is the bottom of the tree: a {e leaf page} is [leaf_rows] consecutive
    rows (256 by default), and the index stores the bounding box of each leaf
    page, then levels of boxes, each bounding [fanout] consecutive boxes of the
    level below, up to a root of at most [fanout] boxes. Levels are stored in 4
    KB pages of 256 boxes ({!Boxes}), in one file ({!Index_file}).

    {b Oversized features.} A feature much larger than a leaf page would inflate
    its page's box, and every query near any part of it would read the page.
    Features whose extent ([max (width, height)] of their box) exceeds a
    threshold are therefore left out of the leaf pages' boxes and indexed in a
    few separate {e tiers} of growing extent bounds, each a small tree over
    explicit feature boxes and row ids. The threshold is a factor times the
    median extent of the leaf pages' boxes.

    {b Queries} are exact on the boxes of the rows (read from the table's box
    columns), and {!nearest} and {!at} are exact on the geometry. A box is valid
    when [min <= max] on both axes; a row with an invalid or null box is in no
    result.

    {b Reading rows.} A query reads the box columns (and the geometry columns
    for {!nearest} and {!at}, of the candidate rows only) of the leaf pages it
    touches, by row group: only the row groups holding them are decoded, each
    once per query (the last 8 decoded are kept during a query).

    Example, the polygons around a point and the lines in a box, with their
    tags:
    {[
    let polygons = Rtree.load db "geometry/polygons" ~def:Polygons.def in
    let lines = Rtree.load db "geometry/lines" ~def:Lines.def in
    let ids = Rtree.at polygons (95_210_000, 471_400_000) in
    Rtree.within lines { min_x; min_y; max_x; max_y }
    |> Q.select [ Lines.osm_id; Lines.tag_keys; Lines.tag_values ]
    |> Q.to_rows
    ]} *)

open Engine

(** {1 Description of a table} *)

(** The [int] columns holding each row's box. *)
type box_columns =
  | Box of { min_x : string; min_y : string; max_x : string; max_y : string }
  | Point of { x : string; y : string }  (** A point is its own box. *)

(** The [int] or [int list] columns holding each row's geometry. *)
type geometry =
  | Points of { x : string; y : string }
  | Lines of { xs : string; ys : string }  (** Two [int list] columns. *)
  | Polygons of { xs : string; ys : string; rings : string; polygons : string }
      (** A multipolygon ({!Spatial_geom.Geom.Multi_polygon}): vertices, ring
          offsets into the vertices, polygon offsets into the rings, as
          [int list] columns. *)

type box = { min_x : int; min_y : int; max_x : int; max_y : int }
(** Closed. *)

(** {1 Building} *)

type oversize =
  | No_tiers  (** Every feature is in the leaf pages. *)
  | Tiers of { factor : float; ratio : int; count : int }
      (** Features of extent above [factor] times the median extent of the leaf
          pages go to [count] tiers (1 to 7): the first holds extents up to
          [ratio] times the threshold, the next up to [ratio{^ 2}] times, ...,
          the last the rest. *)

val default_oversize : oversize
(** [Tiers { factor = 4.; ratio = 16; count = 2 }]. *)

type info = {
  rows : int;
  leaf_rows : int;
  fanout : int;
  threshold : int;  (** Largest extent of a feature in the leaf pages. *)
  tiers : (int * int list) array;
      (** For each tier: number of features (tier 0: the rows not in another
          tier), number of boxes of each level, bottom-up. *)
  bytes : int;  (** Size of the index file. *)
}

val build :
  ?leaf_rows:int ->
  ?fanout:int ->
  ?oversize:oversize ->
  file:string ->
  Table.t ->
  box:box_columns ->
  geometry:geometry ->
  info
(** Builds the index of a table into a file, with [leaf_rows] rows per leaf page
    (default 256, at least 1) and the given fanout (default 16; a power of 2
    from 2 to 256). Reads the box columns once ({!No_tiers}) or twice.
    @raise Invalid_argument
      on a bad parameter, unknown columns, or more than 2{^ 31} rows. *)

(** {1 Opening} *)

type t

exception Invalid_index of string
(** The index file is missing, truncated, corrupted, or not the index of this
    table. *)

val open_ : file:string -> Table.t -> t
(** @raise Invalid_index
      if the file is not a valid index of a table of this length with these
      columns. *)

val table : t -> Table.t

val columns : t -> box_columns * geometry
(** As given to {!build}. *)

val info : t -> info

val level : t -> tier:int -> int -> box array
(** [level t ~tier l]: the boxes of level [l] (0 at the bottom) of a tier (empty
    boxes have [min_x > max_x]). *)

(** {2 Indexes stored with a table of a database}

    The file is attached to the table ({!Engine.Db.attachment}), named ["rtree"]
    by default: replacing the table removes its index. *)

val build_in_db :
  ?leaf_rows:int ->
  ?fanout:int ->
  ?oversize:oversize ->
  ?name:string ->
  Db.t ->
  string ->
  box:box_columns ->
  geometry:geometry ->
  info

val load : ?def:Table.def -> ?name:string -> Db.t -> string -> t
(** [load ~def db path]: the table (bound to [def], see {!Engine.Db.table}) with
    its index. *)

(** {1 Queries} *)

type stats = {
  mutable nodes : int;  (** Nodes scanned (calls of the node kernel). *)
  mutable boxes : int;  (** Index boxes tested. *)
  mutable index_pages : int;  (** Distinct 4 KB index pages read, per query. *)
  mutable leaf_pages : int;
      (** Leaf pages whose rows were read from the table. *)
  mutable rows_scanned : int;  (** Rows whose box was tested. *)
  mutable features : int;  (** Rows whose geometry was read. *)
  mutable row_groups : int;
      (** Row groups decoded: of the box columns, plus of the geometry columns
          (only those holding candidate rows); each at most once per query. *)
  mutable results : int;
}
(** Work done by queries, accumulated (for measurements). *)

val stats : unit -> stats

val search : ?stats:stats -> t -> box -> int array
(** The rows whose box intersects the query box, in increasing order. *)

val leaf_pages : ?stats:stats -> t -> box -> int array * int array
(** The tree traversal of {!search} alone, reading nothing from the table: the
    leaf pages whose box intersects the query box, and the rows of the other
    tiers that do. *)

val rows : t -> int array -> Table.t
(** [rows t ids]: the table restricted to these rows (increasing), as a table of
    the same declaration (see {!Engine.Table.slice}). *)

val within : ?stats:stats -> t -> box -> Q.t
(** [Q.scan (rows t (search t box))]: the rows whose box intersects, as a query,
    to select columns, join, ... *)

(** {2 Geometry} *)

type feature =
  | Point_feature of int * int
  | Line_feature of Spatial_geom.Geom.Coords.t
  | Polygon_feature of Spatial_geom.Geom.Multi_polygon.t

val distance2 : kx:float -> int -> int -> feature -> float
(** The squared planar distance from a point ({!Spatial_geom.Distance}): 0
    inside a polygon or on its boundary; [infinity] for an empty geometry. *)

val nearest :
  ?stats:stats ->
  ?kx:float ->
  ?distance:(int -> int -> feature -> float) ->
  t ->
  k:int ->
  int * int ->
  (int * float) list
(** [nearest t ~k (x, y)]: the [k] rows nearest to the point (fewer if the table
    has fewer valid rows), as [(row, squared distance)], by increasing distance,
    then row. Distances are {!distance2} with [kx] (default 1; [cos latitude]
    gives a local equirectangular metric). Best-first search: index boxes, rows
    and features in one priority queue keyed by distance. An index box, or a row
    of a leaf page, is keyed by the (slightly lowered,
    {!Spatial_geom.Distance.lower_bound}) distance to its box; a row's geometry
    is read and its exact distance computed only when it comes first.

    [~distance x y f] replaces {!distance2}; it must never be below the planar
    distance (with [kx]) from the point to the row's box, or the result is not
    exact. *)

val at : ?stats:stats -> t -> int * int -> int array
(** The rows whose geometry contains the point: polygons containing it (inside
    or on the boundary, {!Spatial_geom.Predicates.point_in_polygon}), lines
    through it, points at it. In increasing order. *)

val feature : t -> int -> feature
(** The geometry of a row (reads its row group). *)
