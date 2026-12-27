include Tables

exception Load_error = Load.Error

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

let load = Load.load
let header = Load.header

module Access = Access
