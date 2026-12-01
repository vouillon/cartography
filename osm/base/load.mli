(** See {!Osm_base.load}. *)

exception Error of string

type stats = {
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

val load : ?domains:int -> Engine.Db.t -> string -> stats
