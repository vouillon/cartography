(** The routing graph, extracted from the base tables by queries.

    Stages, each a query over the base tables and the previous stages,
    materialised as a table of {!Route_tables}:
    + [ways]: the routable ways (see {!Profile.routable}) with their speeds per
      profile and direction, by one aggregate over the way's tags;
    + [points]: the way nodes of routable ways, located (joined with the nodes),
      with their flags, neighbours along the way (window), whether the way is
      cut there, and the number of the edge they belong to (running count of
      cuts);
    + [vertices]: the nodes where edges start or end, with dense ids in Hilbert
      order and the busiest road passing through;
    + [edges]: runs of hops between consecutive cuts of a way, with length,
      per-profile travel times and shape;
    + [restrictions]: the turn restrictions of the car, as sequences of edges
      ({!Restriction}).

    Rules. A way is cut at a node used twice or more by routable ways (counting
    repeats in one way), at its ends, at barrier nodes, and next to nodes
    missing from the extract. A hop joins two consecutive nodes of a way that
    are both present and distinct (consecutive duplicate references are
    skipped). An edge is the run of hops from one cut to the next. Length:
    haversine over the shape ({!Geo.length_dm}). Travel time: from the way's
    speed ({!Profile.time_ds}), plus the delays at the nodes ({!Delay}; a light
    inside an edge counts in its time and does not cut the way) and, given the
    heights, what the slopes add ({!Slope}). Cost of each metric: from it, the
    stress of the way, less along a signed cycle route (a [route=bicycle]
    relation), and the crossings ({!Profile.cost_ds}); null (closed) where the
    way is closed for the profile in that direction or where either end is a
    barrier blocking it. *)

open Engine

type base = {
  nodes : Table.t;
  node_tags : Table.t;
  way_nodes : Table.t;
  way_tags : Table.t;
  rel_tags : Table.t;
  rel_members : Table.t;
}
(** The base tables used (bound to the {!Osm_base} declarations). *)

val base_of_db : Db.t -> base

type store = path:string -> Table.def -> Q.t -> Table.t
(** Materialises a query as the table of a declaration. *)

val in_db : Db.t -> store
(** Stores into the database at [path] ({!Db.materialize}). *)

val in_memory : store
(** Keeps the table in memory ({!Q.to_table}). *)

(** {1 The queries} *)

val ways : base -> Q.t
val points : base -> ways:Table.t -> Q.t
val vertices : ways:Table.t -> points:Table.t -> Q.t

type heights = unit -> lon:int -> lat:int -> float
(** Makes a function giving the height of a place (1e-7 degree) in metres, nan
    if unknown: {!Dem.reader}. Each is used by one domain at a time. *)

val edges :
  ?heights:heights ->
  ways:Table.t ->
  points:Table.t ->
  vertices:Table.t ->
  unit ->
  Q.t
(** With [heights], the times by bicycle and on foot take the slopes into
    account ({!Slope}). *)

val restrictions : base -> edges:Table.t -> Q.t
(** {!Route_tables.Restrictions}. *)

(** {1 All stages} *)

type result = {
  ways : Table.t;
  points : Table.t;
  vertices : Table.t;
  edges : Table.t;
  restrictions : Table.t;
}

val run :
  ?stage:(string -> (unit -> Table.t) -> Table.t) ->
  ?heights:heights ->
  store ->
  base ->
  result
(** Runs the stages in order; [stage name f] wraps each (e.g. to time it). *)

type compact_result = {
  ways : Table.t;
  vertices : Table.t;
  edges : Table.t;
  restrictions : Table.t;
}

val run_compact :
  ?stage:(string -> (unit -> Table.t) -> Table.t) ->
  ?explain:(string -> Q.t -> unit) ->
  ?drop:(string -> unit) ->
  ?heights:heights ->
  store ->
  base ->
  compact_result
(** Compact extraction producing bit-for-bit identical [ways], [vertices], and
    [edges] (then [restrictions] from them) without materialising the 115M-row
    [routing/points] table: collapses each way directly into raw edges
    (computing shape lists and [length_dm] in one pass), extracts vertices from
    raw-edge endpoints, and releases/drops the temporary [routing/raw_edges]
    table via [drop] (if given) as soon as [edges] is built. *)
