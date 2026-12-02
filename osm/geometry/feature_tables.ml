open Engine

let strings = Type.(list string)
let ints = Type.(list int)

module Way_shapes = struct
  let path = "geometry/way_shapes"
  let def = Table.define "way_shapes"
  let way = Table.int def "way"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
  let closed = Table.bool def "closed"
  let complete = Table.bool def "complete"
  let table db = Db.table db path ~def
end

module Ways = struct
  let path = "geometry/ways"
  let def = Table.define "ways"
  let way = Table.int def "way"
  let tag_keys = Table.column def strings "tag_keys"
  let tag_values = Table.column def strings "tag_values"
  let kind = Table.string def "kind"
  let lons = Table.column def ints "lons"
  let lats = Table.column def ints "lats"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
  let complete = Table.bool def "complete"
  let table db = Db.table db path ~def
end

module Relations = struct
  let path = "geometry/relations"
  let def = Table.define "relations"
  let rel = Table.int def "rel"
  let tag_keys = Table.column def strings "tag_keys"
  let tag_values = Table.column def strings "tag_values"
  let old_style = Table.bool def "old_style"
  let table db = Db.table db path ~def
end

module Absorbed = struct
  let path = "geometry/absorbed"
  let def = Table.define "absorbed"
  let way = Table.int def "way"
  let table db = Db.table db path ~def
end

module Areas = struct
  let path = "geometry/areas"
  let def = Table.define "areas"
  let osm_type = Table.string def "osm_type"
  let osm_id = Table.int def "osm_id"
  let lons = Table.column def ints "lons"
  let lats = Table.column def ints "lats"
  let rings = Table.column def ints "rings"
  let polygons = Table.column def ints "polygons"
  let complete = Table.bool def "complete"
  let diagnostics = Table.string def "diagnostics"
  let table db = Db.table db path ~def
end

module Points = struct
  let path = "geometry/points"
  let def = Table.define "points"
  let osm_id = Table.int def "osm_id"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
  let tag_keys = Table.column def strings "tag_keys"
  let tag_values = Table.column def strings "tag_values"
  let hilbert = Table.int def "hilbert"
  let table db = Db.table db path ~def
end

module type LINES = sig
  val path : string
  val def : Table.def
  val osm_id : int E.t
  val lons : int list E.t
  val lats : int list E.t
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

module Make_lines (N : sig
  val name : string
end) : LINES = struct
  let path = "geometry/" ^ N.name
  let def = Table.define N.name
  let osm_id = Table.int def "osm_id"
  let lons = Table.column def ints "lons"
  let lats = Table.column def ints "lats"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
  let complete = Table.bool def "complete"
  let tag_keys = Table.column def strings "tag_keys"
  let tag_values = Table.column def strings "tag_values"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
  let table db = Db.table db path ~def
end

module Lines = Make_lines (struct
  let name = "lines"
end)

module Coastlines = Make_lines (struct
  let name = "coastlines"
end)

module Polygons = struct
  let path = "geometry/polygons"
  let def = Table.define "polygons"
  let osm_type = Table.string def "osm_type"
  let osm_id = Table.int def "osm_id"
  let lons = Table.column def ints "lons"
  let lats = Table.column def ints "lats"
  let rings = Table.column def ints "rings"
  let polygons = Table.column def ints "polygons"
  let complete = Table.bool def "complete"
  let diagnostics = Table.string def "diagnostics"
  let tag_keys = Table.column def strings "tag_keys"
  let tag_values = Table.column def strings "tag_values"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
  let table db = Db.table db path ~def
end
