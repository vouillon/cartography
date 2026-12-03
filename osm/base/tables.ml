open Engine

module Nodes = struct
  let path = "base/nodes"
  let def = Table.define "nodes"
  let table db = Db.table db path ~def
  let id = Table.int def "id"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
end

module Node_tags = struct
  let path = "base/node_tags"
  let def = Table.define "node_tags"
  let table db = Db.table db path ~def
  let node = Table.int def "node"
  let key = Table.string def "key"
  let value = Table.string def "value"
end

module Ways = struct
  let path = "base/ways"
  let def = Table.define "ways"
  let table db = Db.table db path ~def
  let id = Table.int def "id"
end

module Way_nodes = struct
  let path = "base/way_nodes"
  let def = Table.define "way_nodes"
  let table db = Db.table db path ~def
  let way = Table.int def "way"
  let seq = Table.int def "seq"
  let node = Table.int def "node"
end

module Way_tags = struct
  let path = "base/way_tags"
  let def = Table.define "way_tags"
  let table db = Db.table db path ~def
  let way = Table.int def "way"
  let key = Table.string def "key"
  let value = Table.string def "value"
end

module Relations = struct
  let path = "base/relations"
  let def = Table.define "relations"
  let table db = Db.table db path ~def
  let id = Table.int def "id"
end

module Rel_members = struct
  let path = "base/rel_members"
  let def = Table.define "rel_members"
  let table db = Db.table db path ~def
  let rel = Table.int def "rel"
  let seq = Table.int def "seq"
  let member_type = Table.string def "member_type"
  let member = Table.int def "member"
  let role = Table.string def "role"
end

module Rel_tags = struct
  let path = "base/rel_tags"
  let def = Table.define "rel_tags"
  let table db = Db.table db path ~def
  let rel = Table.int def "rel"
  let key = Table.string def "key"
  let value = Table.string def "value"
end

module Header = struct
  let path = "base/header"
  let def = Table.define "header"
  let table db = Db.table db path ~def
  let left = Table.int def "left"
  let bottom = Table.int def "bottom"
  let right = Table.int def "right"
  let top = Table.int def "top"
  let source = Table.string def "source"
  let writing_program = Table.string def "writing_program"
  let replication_timestamp = Table.int def "replication_timestamp"
  let replication_sequence_number = Table.int def "replication_sequence_number"
  let replication_base_url = Table.string def "replication_base_url"
  let required_features = Table.list def Type.string "required_features"
  let optional_features = Table.list def Type.string "optional_features"
end
