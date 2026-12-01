(** The normalised base layer: the OSM data of a PBF file as eight tables.

    {[
    open Engine
    open Osm_base

    let highways db =
      Q.scan (Db.table db Way_tags.path ~def:Way_tags.def)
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
(** @inline *)

(** {1 Tables of a database} *)

(** The descriptors of each table, with [table], the stored table of a database. *)
module type TABLES = sig
  module Nodes : sig
    include module type of Nodes

    val table : Table.t
  end

  module Node_tags : sig
    include module type of Node_tags

    val table : Table.t
  end

  module Ways : sig
    include module type of Ways

    val table : Table.t
  end

  module Way_nodes : sig
    include module type of Way_nodes

    val table : Table.t
  end

  module Way_tags : sig
    include module type of Way_tags

    val table : Table.t
  end

  module Relations : sig
    include module type of Relations

    val table : Table.t
  end

  module Rel_members : sig
    include module type of Rel_members

    val table : Table.t
  end

  module Rel_tags : sig
    include module type of Rel_tags

    val table : Table.t
  end
end

(** [module Base = Osm_base.Bind (struct let db = db end)]: then [Base.Nodes.table] is the
    stored table and [Base.Nodes.id] the same descriptor as [Osm_base.Nodes.id].
    @raise Storage_error if a table is missing or does not match its declaration. *)
module Bind (_ : sig
  val db : Db.t
end) : TABLES

val tables : Db.t -> (module TABLES)
(** {!Bind}, as a first-class module. *)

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
