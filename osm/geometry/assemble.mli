(** Geometry assembly: the feature tables of {!Feature_tables}, built from the
    base tables by queries.

    Stages, each a query over the base tables and the previous stages,
    materialised as a table:
    + [way_shapes]: every way with its nodes located (a left join, so missing
      nodes are detected), as coordinate lists;
    + [ways]: the ways that are features, with their stored tags and shape,
      classified as line, area or coastline ({!Rules.way_kind});
    + [relations]: the multipolygon and boundary relations, with their tags
      (old-style tags lifted from the outer ways, {!Rules.lift});
    + [areas]: every area (relation, or closed area way) assembled from its
      member ways by {!Shapes.assemble};
    + [absorbed]: the outer member ways, without independent tags, of the
      relations that are emitted (a polygon and a significant tag): not emitted
      on their own;
    + [polygons], [lines], [coastlines], [points]: the feature tables, with
      bounding box and Hilbert key, sorted by it;
    + [sea_cells], [sea_assembly], [sea]: the water inside the extract's
      rectangle, from the coastlines, cell by cell of a grid ({!Coast}).

    Rules: see {!Rules}. Members of relations that are relations
    (super-relations) or nodes are ignored. *)

open Engine

type base = {
  nodes : Table.t;
  node_tags : Table.t;
  way_nodes : Table.t;
  way_tags : Table.t;
  rel_members : Table.t;
  rel_tags : Table.t;
}
(** The base tables used (bound to the {!Osm_base} declarations). *)

val base_of_db : Db.t -> base

type store = path:string -> Table.def -> Q.t -> Table.t
(** Materialises a query as the table of a declaration. *)

val in_db : ?row_group_size:int -> Db.t -> store
(** [?row_group_size] (default 65,536) applies to the feature tables (points,
    lines, polygons, coastlines): smaller row groups make reading a few rows by
    position (a spatial index's leaf page) cheaper, since a read decodes whole
    row groups. *)

val in_memory : store

(** {1 The queries} *)

val way_endpoints : base -> Q.t
val way_shapes : base -> endpoints:Table.t -> Q.t
val ways : base -> shapes:Table.t -> Q.t
val relations : base -> ways:Table.t -> Q.t
val areas : base -> shapes:Table.t -> Q.t
val absorbed : base -> ways:Table.t -> relations:Table.t -> areas:Table.t -> Q.t

val polygons :
  areas:Table.t ->
  shapes:Table.t ->
  ways:Table.t ->
  relations:Table.t ->
  absorbed:Table.t ->
  Q.t

val lines : ways:Table.t -> shapes:Table.t -> absorbed:Table.t -> Q.t
val coastlines : ways:Table.t -> shapes:Table.t -> Q.t
val points : base -> Q.t

val area_relations : base -> Q.t
(** The ids ([rel]) of the multipolygon and boundary relations (one row per
    [type] tag). *)

val relation_members_ignored : base -> Q.t
(** The members of type relation of the multipolygon and boundary relations
    ({!Osm_base.Rel_members} columns). *)

(** {1 All stages} *)

type result = {
  way_endpoints : Table.t;
  way_shapes : Table.t;
  ways : Table.t;
  relations : Table.t;
  areas : Table.t;
  absorbed : Table.t;
  polygons : Table.t;
  lines : Table.t;
  coastlines : Table.t;
  sea_cells : Table.t;
  sea_assembly : Table.t;
  sea : Table.t;
  points : Table.t;
}

val run :
  ?stage:(string -> (unit -> Table.t) -> Table.t) ->
  ?drop:(string -> unit) ->
  ?db:Db.t ->
  ?extract:Spatial_geom.Clip.rect ->
  ?sea_cell:int ->
  store ->
  base ->
  result
(** Runs the stages in order; [stage name f] wraps each (e.g. to time it).
    [drop path], when given, is called on each table of {!intermediate_paths} as
    soon as its last consumer finishes, so disk space is reclaimed before later
    stages run. [?extract] is the rectangle of the sea polygons, normally the
    PBF header's bounding box ({!Coast.extract_of_header}); without it the sea
    table is empty. [?sea_cell]: the grid step of the sea pieces (default
    {!Coast.default_cell}). *)

val intermediate_paths : string list
(** The tables of {!run} that only feed later stages: [way_shapes], [ways],
    [areas] and [sea_cells] (what [osmq assemble --drop-intermediate] drops
    afterwards). The feature tables (points, lines, polygons, coastlines, sea),
    [relations], [absorbed] and [sea_assembly] (its diagnostics) are kept. *)
