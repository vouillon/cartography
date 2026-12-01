open Engine
include Tables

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

module Bind (D : sig
  val db : Db.t
end) =
struct
  let open_ path def = Db.table D.db path ~def

  module Nodes = struct
    include Nodes

    let table = open_ path def
  end

  module Node_tags = struct
    include Node_tags

    let table = open_ path def
  end

  module Ways = struct
    include Ways

    let table = open_ path def
  end

  module Way_nodes = struct
    include Way_nodes

    let table = open_ path def
  end

  module Way_tags = struct
    include Way_tags

    let table = open_ path def
  end

  module Relations = struct
    include Relations

    let table = open_ path def
  end

  module Rel_members = struct
    include Rel_members

    let table = open_ path def
  end

  module Rel_tags = struct
    include Rel_tags

    let table = open_ path def
  end
end

let tables db =
  (module Bind (struct
    let db = db
  end) : TABLES)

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
