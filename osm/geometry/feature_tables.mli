(** The tables of assembled geometry, stored under [geometry/].

    Conventions shared by all of them:
    - Coordinates are integers in 1e-7 degree, as in the base tables. A line or
      ring is two parallel lists [lons], [lats].
    - Tags are the element's stored tags (all but the discarded keys, see
      {!Rules}) as two parallel lists [tag_keys], [tag_values], sorted by key.
      This is a CSR layout (the list offsets, then key and value codes in the
      database dictionary), one row per feature, so a style rule is a function
      of the row: see {!Rules.tag}.
    - A feature has a bounding box [min_lon], [min_lat], [max_lon], [max_lat] (a
      point is its own box: [lon], [lat]) and a [hilbert] key,
      {!Spatial.Hilbert.of_lon_lat} of the centre of the box. The feature tables
      are sorted by [hilbert], then the OSM id.
    - [complete] is false when some node or member way referenced by the feature
      is missing from the extract (the geometry is then built from what is
      present).

    Feature tables: {!Points}, {!Lines}, {!Polygons}, {!Coastlines}, {!Sea}.
    Intermediate stages, kept for inspection and validation: {!Way_shapes},
    {!Ways}, {!Relations}, {!Absorbed}, {!Areas}, {!Sea_cells}, {!Sea_assembly}.
*)

open Engine

(** {1 Intermediate stages} *)

module Way_endpoints : sig
  (** The first and last node references of every way. Sorted by [way], unique.
  *)

  val path : string
  val def : Table.def
  val way : int E.t
  val first_node : int E.t
  val last_node : int E.t
  val table : Db.t -> Table.t
end

module Way_shapes : sig
  (** Every way with nodes, its nodes located. Sorted by [way], unique. *)

  val path : string
  val def : Table.def
  val way : int E.t
  val lons : int list E.t

  val lats : int list E.t
  (** The located nodes, in way order (missing nodes are skipped). *)

  val first_node : int E.t

  val last_node : int E.t
  (** The first and last node references (located or not). *)

  val closed : bool E.t
  (** [first_node = last_node] and at least 4 node references. *)

  val complete : bool E.t
  (** Every referenced node is present. *)

  val table : Db.t -> Table.t
end

module Ways : sig
  (** The ways that are features (a significant tag), with their stored tags and
      what they are (geometry stays in {!Way_shapes}). Sorted by [way], unique.
  *)

  val path : string
  val def : Table.def
  val way : int E.t
  val tag_keys : string list E.t
  val tag_values : string list E.t

  val kind : string E.t
  (** ["line"], ["area"] or ["coastline"]: {!Rules.way_kind}. *)

  val table : Db.t -> Table.t
end

module Relations : sig
  (** The relations assembled as areas ([type=multipolygon] or [type=boundary])
      that have way members, with their tags ({!Rules.lift}). Sorted by [rel],
      unique. *)

  val path : string
  val def : Table.def
  val rel : int E.t
  val tag_keys : string list E.t
  val tag_values : string list E.t

  val old_style : bool E.t
  (** The tags were lifted from the outer ways. *)

  val table : Db.t -> Table.t
end

module Absorbed : sig
  (** Member ways absorbed by a relation (see {!Rules}) that is emitted (it gave
      a polygon and has a significant tag): not emitted on their own. Sorted by
      [way], unique. *)

  val path : string
  val def : Table.def
  val way : int E.t
  val table : Db.t -> Table.t
end

module Areas : sig
  (** Assembled relation areas (the relations of {!Relations}), whether or not
      they gave a polygon. Way areas stream directly into {!Polygons}. Sorted by
      [osm_type], [osm_id], unique. *)

  val path : string
  val def : Table.def

  val osm_type : string E.t
  (** ["way"] or ["relation"]. *)

  val osm_id : int E.t
  val lons : int list E.t

  val lats : int list E.t
  (** The vertices of every ring, without closing vertex; outer rings
      counter-clockwise, holes clockwise. *)

  val rings : int list E.t
  (** Ring offsets into the vertices: ring [k] is vertices [rings[k]] to
      [rings[k+1] - 1] ([number of rings + 1] offsets, from 0). *)

  val polygons : int list E.t
  (** Polygon offsets into the rings: polygon [p] is rings [polygons[p]] to
      [polygons[p+1] - 1], the first being its outer ring. Together,
      {!Geom.Multi_polygon} ([of_arrays lons lats], [rings], [polygons]). No
      polygon: [[0]]. *)

  val complete : bool E.t

  val diagnostics : string E.t
  (** The kinds of {!Spatial_geom.Ring_assembly.diagnostic} reported, sorted,
      separated by commas (["unclosed,role-mismatch"]); [""] when none. Kinds:
      [empty-member], [duplicate-member], [unclosed], [degenerate],
      [self-intersection], [coincident], [role-mismatch]. *)

  val table : Db.t -> Table.t
end

(** {1 Features} *)

module Points : sig
  (** Nodes that are features: a significant tag ({!Rules}). Sorted by
      [hilbert], [osm_id]. *)

  val path : string
  val def : Table.def
  val osm_id : int E.t
  val lon : int E.t
  val lat : int E.t
  val tag_keys : string list E.t
  val tag_values : string list E.t
  val hilbert : int E.t
  val table : Db.t -> Table.t
end

(** The columns of {!Lines} and {!Coastlines}. *)
module type LINES = sig
  val path : string
  val def : Table.def

  val osm_id : int E.t
  (** Way id. *)

  val lons : int list E.t

  val lats : int list E.t
  (** At least 2 located nodes (ways with fewer are not emitted). *)

  val first_node : int E.t
  val last_node : int E.t
  val complete : bool E.t
  val tag_keys : string list E.t
  val tag_values : string list E.t
  val min_lon : int E.t
  val min_lat : int E.t
  val max_lon : int E.t
  val max_lat : int E.t
  val hilbert : int E.t
  val table : Db.t -> Table.t
end

module Lines : LINES
(** Ways that are features and not areas: open ways, and closed ways that are
    not areas ({!Rules}), except coastlines and absorbed member ways. Sorted by
    [hilbert], [osm_id]. *)

module Coastlines : LINES
(** [natural=coastline] ways (closed or not). The water they bound is {!Sea}.
    Sorted by [hilbert], [osm_id]. *)

(** The columns of {!Polygons} and {!Sea}. *)
module type POLYGONS = sig
  val path : string
  val def : Table.def
  val osm_type : string E.t
  val osm_id : int E.t
  val lons : int list E.t
  val lats : int list E.t
  val rings : int list E.t

  val polygons : int list E.t
  (** As in {!Areas}. *)

  val complete : bool E.t
  val diagnostics : string E.t
  val tag_keys : string list E.t
  val tag_values : string list E.t
  val min_lon : int E.t
  val min_lat : int E.t
  val max_lon : int E.t
  val max_lat : int E.t
  val hilbert : int E.t
  val table : Db.t -> Table.t
end

module Polygons : POLYGONS
(** Areas that gave at least one polygon and are features: closed area ways (not
    absorbed) and multipolygon or boundary relations with a significant tag
    (after lifting). One row per OSM element, holding a multipolygon. Sorted by
    [hilbert], [osm_type], [osm_id]. *)

module Sea : POLYGONS
(** The water inside the extract's rectangle, built from {!Coastlines} (see
    {!Sea_assembly} and {!Spatial_geom.Coastline}), cut on a grid: one row per
    grid cell holding water, with the layout of {!Polygons} so that it is drawn
    and indexed like any polygon table. [osm_type] is ["sea"], [osm_id] a
    synthetic id, a function of the cell ([1 + (j - j0) * columns + (i - i0)] on
    the grid [i0..], [j0..] of {!Spatial_geom.Coastline.grid}: increasing by row
    from the south, then from the west; the id of a cell does not depend on the
    other cells), the tags are [natural=sea], [diagnostics] are the kinds
    reported by the assembly (the same on every row), [complete] is false when a
    coastline way has a missing node. Sorted by [hilbert], [osm_type], [osm_id].
    Empty without coastline in the rectangle (or without rectangle). *)

module Sea_cells : sig
  (** The water of each grid cell that some coastline meets (sorted by [j], [i],
      unique), before the cells without coastline are decided ({!Sea_assembly}):
      see the grid assembly of {!Spatial_geom.Coastline}. *)

  val path : string
  val def : Table.def
  val j : int E.t

  val i : int E.t
  (** The cell: [[i cell, (i + 1) cell] x [j cell, (j + 1) cell]], clipped to
      the rectangle. *)

  val crossed : bool E.t
  (** A piece of coastline crosses the cell. Otherwise (its coastline only
      touches it, or rings inside it) it is water or land around its rings like
      a cell without coastline, decided by the fill. *)

  val lons : int list E.t
  val lats : int list E.t
  val rings : int list E.t

  val polygons : int list E.t
  (** The water (as in {!Areas}); of a cell not crossed, with water around. *)

  val land_lons : int list E.t
  val land_lats : int list E.t
  val land_rings : int list E.t

  val land_polygons : int list E.t
  (** Of a cell not crossed, the water with land around (lakes); empty
      otherwise. *)

  val west : bool E.t
  val east : bool E.t
  val south : bool E.t

  val north : bool E.t
  (** Water along each side. *)

  val pieces : int E.t
  val crossings : int E.t
  val walk_rings : int E.t
  val inner_rings : int E.t
  val islands : int E.t

  val lakes : int E.t
  (** {!Spatial_geom.Coastline.stats} of the cell. *)

  val kinds : string list E.t

  val messages : string list E.t
  (** The cell's diagnostics (kind and line), of the variant with water around
      for a cell not crossed. *)

  val land_kinds : string list E.t

  val land_messages : string list E.t
  (** Of the variant with land around. *)

  val table : Db.t -> Table.t
end

module Sea_assembly : sig
  (** One row: what the sea assembly found, and the runs of water cells without
      coastline ({!Spatial_geom.Coastline.fill}). *)

  val path : string
  val def : Table.def
  val min_lon : int E.t
  val min_lat : int E.t
  val max_lon : int E.t

  val max_lat : int E.t
  (** The rectangle; null when none was given. *)

  val cell : int E.t
  (** The grid step. *)

  val complete : bool E.t
  (** Every coastline way has all its nodes. *)

  val ways : int E.t
  val chains : int E.t
  val closed_chains : int E.t

  val outside_chains : int E.t
  (** Chains with no vertex in the rectangle. *)

  val dangling : int E.t
  (** Chain ends strictly inside the rectangle, extended to its border. *)

  val cells : int E.t
  (** Cells some coastline meets ({!Sea_cells}). *)

  val crossed_cells : int E.t

  val filled : int E.t
  (** Water cells decided by the fill: without coastline, or not crossed. *)

  val inner_rings : int E.t
  val pieces : int E.t
  val crossings : int E.t
  val walk_rings : int E.t
  val islands : int E.t

  val lakes : int E.t
  (** Sums over the cells with coastline (of the variant kept for cells not
      crossed). *)

  val background : string E.t
  (** ["walk"] (coastlines cross the rectangle's border), ["sea"] or ["land"]
      (they do not: the status of the rectangle's lower left corner). *)

  val diagnostics : string E.t
  (** The kinds of {!Spatial_geom.Coastline.diagnostic} reported, sorted,
      separated by commas; [""] when none. Also ["no-rectangle"] when there are
      coastline ways but no rectangle was given. *)

  val messages : string list E.t
  (** One line per diagnostic (at most 1000): of the chain ends, then of the
      cells. *)

  val run_j : int list E.t
  val run_first : int list E.t

  val run_last : int list E.t
  (** The runs of water cells decided by the fill: row [j], cells [i] from
      [first] to [last]. *)

  val table : Db.t -> Table.t
end
