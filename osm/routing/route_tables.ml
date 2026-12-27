open Engine

let dir_name = function Profile.Forward -> "fwd" | Profile.Backward -> "bwd"

let dir_equal a b =
  match (a, b) with
  | Profile.Forward, Profile.Forward | Profile.Backward, Profile.Backward ->
      true
  | _ -> false

(* One descriptor per profile and direction, named [<profile>_<dir>_<suffix>]. *)
let per_direction def suffix =
  let cols =
    List.concat_map
      (fun (p : Profile.t) ->
        List.map
          (fun d ->
            ( (p.name, d),
              Table.int def (p.name ^ "_" ^ dir_name d ^ "_" ^ suffix) ))
          [ Profile.Forward; Profile.Backward ])
      Profile.all
  in
  fun (p : Profile.t) d ->
    match
      List.find_opt
        (fun ((n, d'), _) -> String.equal n p.name && dir_equal d' d)
        cols
    with
    | Some (_, c) -> c
    | None -> raise Not_found

let per_metric def suffix =
  let cols =
    List.concat_map
      (fun (m : Profile.metric) ->
        List.map
          (fun d ->
            ( (m.metric, d),
              Table.int def (m.metric ^ "_" ^ dir_name d ^ "_" ^ suffix) ))
          [ Profile.Forward; Profile.Backward ])
      Profile.metrics
  in
  fun (m : Profile.metric) d ->
    match
      List.find_opt
        (fun ((n, d'), _) -> String.equal n m.metric && dir_equal d' d)
        cols
    with
    | Some (_, c) -> c
    | None -> raise Not_found

let per_profile def suffix =
  let cols =
    List.map
      (fun (p : Profile.t) -> (p.name, Table.bool def (p.name ^ "_" ^ suffix)))
      Profile.all
  in
  fun (p : Profile.t) ->
    match List.find_opt (fun (n, _) -> String.equal n p.name) cols with
    | Some (_, c) -> c
    | None -> raise Not_found

module Ways = struct
  let path = "routing/ways"
  let def = Table.define "ways"
  let table db = Db.table db path ~def
  let way = Table.int def "way"
  let speed = per_direction def "speed"
  let traffic = Table.int def "traffic"
  let flow = Table.int def "flow"
  let slope = Table.int def "slope"
  let stress_fwd = Table.int def "stress_fwd"
  let stress_bwd = Table.int def "stress_bwd"

  let stress = function
    | Profile.Forward -> stress_fwd
    | Profile.Backward -> stress_bwd
end

module Points = struct
  let path = "routing/points"
  let def = Table.define "points"
  let table db = Db.table db path ~def
  let way = Table.int def "way"
  let seq = Table.int def "seq"
  let node = Table.int def "node"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
  let is_vertex = Table.bool def "is_vertex"
  let piece = Table.int def "piece"
  let next_node = Table.int def "next_node"
  let next_lon = Table.int def "next_lon"
  let next_lat = Table.int def "next_lat"
  let flags = Table.int def "flags"
  let next_flags = Table.int def "next_flags"
  let hop_out = Table.bool def "hop_out"
  let hop_in = Table.bool def "hop_in"
  let blocked = per_profile def "blocked"
end

module Vertices = struct
  let path = "routing/vertices"
  let def = Table.define "vertices"
  let table db = Db.table db path ~def
  let vertex = Table.int def "vertex"
  let node = Table.int def "node"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
  let blocked = per_profile def "blocked"
  let crossing = Table.int def "crossing"
  let approaches = Table.int def "approaches"
end

module Edges = struct
  let path = "routing/edges"
  let def = Table.define "edges"
  let table db = Db.table db path ~def
  let source = Table.int def "source"
  let target = Table.int def "target"
  let way = Table.int def "way"
  let piece = Table.int def "piece"
  let source_node = Table.int def "source_node"
  let target_node = Table.int def "target_node"
  let length_dm = Table.int def "length_dm"
  let cost = per_metric def "ds"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
end

module Restrictions = struct
  let path = "routing/restrictions"
  let def = Table.define "restrictions"
  let table db = Db.table db path ~def
  let relation = Table.int def "relation"
  let number = Table.int def "number"
  let only = Table.bool def "only"
  let ways = Table.list def Type.int "ways"
  let pieces = Table.list def Type.int "pieces"
  let reversed = Table.list def Type.int "reversed"
end
