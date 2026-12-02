(** The normalised base layer: the OSM data of a PBF file as eight tables.

    {[
    open Engine
    open Osm_base

    let highways db =
      Q.scan (Way_tags.table db)
      |> Q.filter E.(Way_tags.key = string "highway")
    ]}

    Every reference (tag owner, way node, relation member) is an OSM id, not a row index:
    tables are sorted by id, so the planner joins them by merge without sorting, and ids
    stay meaningful outside the database. Coordinates are integers in units of 1e-7
    degree, as in the PBF format. Tag order within an element carries no meaning; tags are
    stored sorted by key.

    Stored order and unique keys, verified when loading:
    {v
    table        sorted by        unique
    nodes        id               id
    node_tags    node, key        -
    ways         id               id
    way_nodes    way, seq         way, seq
    way_tags     way, key         -
    relations    id               id
    rel_members  rel, seq         rel, seq
    rel_tags     rel, key         -
    v}
    Tag keys are not declared unique per element: the OSM API forbids duplicate keys, but
    the PBF format does not, and a file breaking the rule should still load. *)

open Engine

include module type of Tables
(** @inline

    Each table module gives [table db], the stored table bound to the module's
    descriptors ([Q.scan (Nodes.table db)], then [Nodes.id] in expressions). *)

(** {1 Loading} *)

exception Load_error of string
(** The PBF file cannot be loaded as it is (it is not sorted). *)

type stats = Load.stats = {
  header : Osm_pbf.Header.t;
  blocks : int;
  nodes : int;
  node_tags : int;
  ways : int;
  way_nodes : int;
  way_tags : int;
  relations : int;
  rel_members : int;
  rel_tags : int;
}
(** Rows written to each table. *)

val load : ?domains:int -> Db.t -> string -> stats
(** [load db file] reads a PBF file (decoding blocks on [domains] domains, see
    {!Osm_pbf.Reader.iter}) and writes the eight tables, replacing them if they exist.
    Each table is written atomically; they are committed together at the end.

    The file must be sorted by type then id (the [Sort.Type_then_ID] convention, which is
    verified, whether the header announces it or not).
    @raise Load_error if it is not.
    @raise Osm_pbf.Wire.Malformed if it is not a valid PBF file. *)
