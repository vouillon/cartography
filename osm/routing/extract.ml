open Engine
open Osm_base
open Route_tables

type base = {
  nodes : Table.t;
  node_tags : Table.t;
  way_nodes : Table.t;
  way_tags : Table.t;
}

let base_of_db db =
  {
    nodes = Nodes.table db;
    node_tags = Node_tags.table db;
    way_nodes = Way_nodes.table db;
    way_tags = Way_tags.table db;
  }

type store = path:string -> Table.def -> Q.t -> Table.t

let in_db db ~path def q =
  Db.materialize db path (Q.bind def q);
  Db.table db path ~def

let in_memory ~path:_ def q = Q.to_table ~def q

(* ---- Profiles as aggregates over the tags of an element ---- *)

let tags g key value =
  let k = Group.column g key and v = Group.column g value in
  List.init (Group.length g) (fun i -> (Slice.get k i, Slice.get v i))

let dir_name = function Profile.Forward -> "fwd" | Profile.Backward -> "bwd"

module Way_speeds = struct
  let def = Table.define "way_speeds"

  let mk_cols (p : Profile.t) =
    ( Table.int def (p.name ^ "_" ^ dir_name Profile.Forward ^ "_kmh"),
      Table.int def (p.name ^ "_" ^ dir_name Profile.Backward ^ "_kmh") )

  let car_fwd, car_bwd = mk_cols Profile.car
  let bike_fwd, bike_bwd = mk_cols Profile.bicycle
  let foot_fwd, foot_bwd = mk_cols Profile.foot
end

(* Compact open-addressed code->slot map sized to Profile.way_keys (O(|way_keys|), not
   O(|Dict|)), and holding only dict_key (not chunk Bigarrays) in DLS. *)
let way_key_ht_size =
  let need = max 64 (4 * Array.length Profile.way_keys) in
  let rec p2 x = if x >= need then x else p2 (x * 2) in
  p2 64

type key_map_cache = {
  mutable last_dict : Slice.String_codes.dict_key option;
  mutable last_dict_size : int;
  ht_codes : int array;
  ht_slots : int array;
  slots : string option array;
  touched : int array;
}

let way_key_cache =
  Domain.DLS.new_key (fun () ->
      {
        last_dict = None;
        last_dict_size = 0;
        ht_codes = Array.make way_key_ht_size (-1);
        ht_slots = Array.make way_key_ht_size 0;
        slots = Array.make (Array.length Profile.way_keys) None;
        touched = Array.make (Array.length Profile.way_keys) 0;
      })

let refresh_way_slot_table cache (kc : Slice.String_codes.codes) =
  let sz = Slice.String_codes.dict_size kc in
  match cache.last_dict with
  | Some prev
    when Slice.String_codes.same_dict_key prev kc && cache.last_dict_size = sz
    ->
      ()
  | _ ->
      let mask = way_key_ht_size - 1 in
      Array.fill cache.ht_codes 0 way_key_ht_size (-1);
      Array.iteri
        (fun idx k ->
          let c = Slice.String_codes.find_code kc k in
          if c >= 0 then begin
            let p = ref (((c * 0x9e3779b9) lsr 16) land mask) in
            while Array.unsafe_get cache.ht_codes !p >= 0 do
              p := (!p + 1) land mask
            done;
            Array.unsafe_set cache.ht_codes !p c;
            Array.unsafe_set cache.ht_slots !p (idx + 1)
          end)
        Profile.way_keys;
      cache.last_dict <- Some (Slice.String_codes.dict_key kc);
      cache.last_dict_size <- sz

let[@inline always] lookup_way_slot (ht_codes : int array)
    (ht_slots : int array) (c : int) =
  let mask = way_key_ht_size - 1 in
  let rec probe p =
    let k = Array.unsafe_get ht_codes p in
    if k = c then Array.unsafe_get ht_slots p
    else if k < 0 then 0
    else probe ((p + 1) land mask)
  in
  probe (((c * 0x9e3779b9) lsr 16) land mask)

(* All profile speeds (both directions) computed together once per way via dictionary-code
   dispatch (skipping non-routing tags without string allocation or linear scans). *)
let way_speeds =
  Agg.udf_record "way_speeds" Way_speeds.def [ Way_tags.key; Way_tags.value ]
    (fun g out ->
      let cache = Domain.DLS.get way_key_cache in
      let kc = Slice.String_codes.of_slice (Group.column g Way_tags.key) in
      let vc = Slice.String_codes.of_slice (Group.column g Way_tags.value) in
      refresh_way_slot_table cache kc;
      let ht_codes = cache.ht_codes and ht_slots = cache.ht_slots in
      let slots = cache.slots and touched = cache.touched in
      let nt = ref 0 in
      let n = Group.length g in
      for i = 0 to n - 1 do
        let slot =
          lookup_way_slot ht_codes ht_slots (Slice.String_codes.code kc i)
        in
        if slot > 0 then begin
          let idx = slot - 1 in
          let v =
            Slice.String_codes.get_string vc (Slice.String_codes.code vc i)
          in
          match Array.unsafe_get slots idx with
          | None ->
              Array.unsafe_set slots idx (Some v);
              Array.unsafe_set touched !nt idx;
              incr nt
          | Some v' ->
              if String.compare v v' < 0 then
                Array.unsafe_set slots idx (Some v)
        end
      done;
      let car_sp, bike_sp, foot_sp = Profile.way_from_slots slots in
      for i = 0 to !nt - 1 do
        Array.unsafe_set slots (Array.unsafe_get touched i) None
      done;
      Record.set_opt out Way_speeds.car_fwd car_sp.forward;
      Record.set_opt out Way_speeds.car_bwd car_sp.backward;
      Record.set_opt out Way_speeds.bike_fwd bike_sp.forward;
      Record.set_opt out Way_speeds.bike_bwd bike_sp.backward;
      Record.set_opt out Way_speeds.foot_fwd foot_sp.forward;
      Record.set_opt out Way_speeds.foot_bwd foot_sp.backward)

module Node_blocks = struct
  let def = Table.define "node_blocks"

  let cols =
    List.map
      (fun (p : Profile.t) -> (p, Table.bool def (p.name ^ "_blocked")))
      Profile.all
end

(* Whether a node blocks each profile, computed together once per barrier node. *)
let node_blocks_all =
  Agg.udf_record "node_blocks" Node_blocks.def
    [ Node_tags.key; Node_tags.value ] (fun g out ->
      let ts = tags g Node_tags.key Node_tags.value in
      List.iter
        (fun ((p : Profile.t), col) -> Record.set out col (p.blocks ts))
        Node_blocks.cols)

let both_directions f = [ f Profile.Forward; f Profile.Backward ]

(* ---- Routable ways ---- *)

let ways base =
  let candidates =
    Q.scan base.way_tags
    |> Q.filter
         E.(
           Way_tags.key = string "highway"
           || (Way_tags.key = string "route" && Way_tags.value = string "ferry"))
  in
  let open_somewhere =
    List.concat_map
      (fun p -> both_directions (fun d -> E.(not (is_null (Ways.speed p d)))))
      Profile.all
    |> function
    | [] -> E.bool false
    | c :: cs -> List.fold_left (fun a b -> E.(a || b)) c cs
  in
  Q.scan base.way_tags
  |> Q.semi_join
       ~on:[ (Way_tags.way, Way_tags.way) ]
       (candidates |> Q.alias "candidate")
  |> Q.group_by [ Way_tags.way ] [ way_speeds ]
  |> Q.bind Ways.def |> Q.filter open_somewhere

(* ---- Points: the way nodes, flagged where ways are cut ---- *)

let barriers base =
  Q.scan base.node_tags
  |> Q.semi_join
       ~on:[ (Node_tags.node, Node_tags.node) ]
       (Q.scan base.node_tags
       |> Q.filter E.(Node_tags.key = string "barrier")
       |> Q.alias "barrier")
  |> Q.group_by [ Node_tags.node ] [ node_blocks_all ]

let points base ~ways =
  let blocked (p : Profile.t) =
    let name = p.name ^ "_blocked" in
    E.(coalesce (col name) (bool false)) |> as_ name
  in
  Q.scan base.way_nodes
  |> Q.semi_join ~on:[ (Way_nodes.way, Ways.way) ] (Q.scan ways)
  (* Sort once by node: mark junctions (has_peers <=> uses >= 2), then stream merge-join
     nodes in node order and sort only the 6 core columns back to (way, seq). *)
  |> Q.window ~within:[ Way_nodes.node ] ~order_by:[] [ Win.has_peers ]
  |> Q.left_join ~on:[ (Way_nodes.node, Nodes.id) ] (Q.scan base.nodes)
  |> Q.select
       [
         Way_nodes.way;
         Way_nodes.seq;
         Way_nodes.node;
         Nodes.lon;
         Nodes.lat;
         col "has_peers";
       ]
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]
  (* Barriers is small (~0.1% of nodes): an in-memory lookup join here preserves (way, seq)
     order while keeping barrier/profile flags out of the (way, seq) external sort. *)
  |> Q.left_join ~on:[ (Way_nodes.node, Node_tags.node) ] (barriers base)
  |> Q.with_column "located" E.(not (is_null Nodes.lon))
  |> Q.with_column "cut_node"
       E.(col "has_peers" || not (is_null Node_tags.node))
  (* Neighbours along the way. *)
  |> Q.window ~within:[ Way_nodes.way ] ~order_by:[ Way_nodes.seq ]
       [
         Win.is_first;
         Win.is_last;
         Win.lag (col "located") |> as_ "prev_located";
         Win.lead (col "located") |> as_ "next_located";
         Win.lag Way_nodes.node |> as_ "prev_node";
         Win.lead Way_nodes.node |> as_ "next_node";
         Win.lead Nodes.lon |> as_ "next_lon";
         Win.lead Nodes.lat |> as_ "next_lat";
       ]
  (* A way is cut at junctions, ends, barriers and next to missing nodes
     ([prev_located] is null only on the first row, which is a vertex anyway). *)
  |> Q.with_column "is_vertex"
       E.(
         col "located"
         && (col "cut_node" || col "is_first" || col "is_last"
            || (not (col "prev_located"))
            || not (col "next_located")))
  (* The k-th edge of a way starts at its k-th vertex. *)
  |> Q.window ~within:[ Way_nodes.way ] ~order_by:[ Way_nodes.seq ]
       [ Win.running_count (col "is_vertex") |> as_ "piece" ]
  |> Q.filter (col "located")
  |> Q.select
       (Exprs.of_list
          ([
             E.Any Way_nodes.way;
             E.Any Way_nodes.seq;
             E.Any Way_nodes.node;
             E.Any Nodes.lon;
             E.Any Nodes.lat;
             E.Any (col "is_vertex");
             E.Any (col "piece");
             E.Any (col "next_node");
             E.Any (col "next_lon");
             E.Any (col "next_lat");
             (* A hop joins two consecutive, located, distinct nodes. *)
             E.Any
               (E.(
                  coalesce (col "next_located") (bool false)
                  && Way_nodes.node <> col "next_node")
               |> as_ "hop_out");
             E.Any
               (E.(
                  coalesce (col "prev_located") (bool false)
                  && Way_nodes.node <> col "prev_node")
               |> as_ "hop_in");
           ]
          @ List.map (fun p -> E.Any (blocked p)) Profile.all))

(* ---- Vertices: the ends of edges, numbered in Hilbert order ---- *)

let vertices ~points =
  Q.scan points
  |> Q.filter E.(Points.is_vertex && (Points.hop_in || Points.hop_out))
  |> Q.group_by [ Points.node ]
       (Exprs.of_list
          ([ E.Any (Agg.first Points.lon); E.Any (Agg.first Points.lat) ]
          @ List.map (fun p -> E.Any (Agg.first (Points.blocked p))) Profile.all
          ))
  |> Q.with_column "hilbert" (Spatial.Hilbert.expr (col "lon") (col "lat"))
  |> Q.window ~within:[]
       ~order_by:[ col "hilbert"; Points.node ]
       [ Win.index |> as_ "vertex" ]
  |> Q.select
       (Exprs.of_list
          ([
             E.Any (col "vertex");
             E.Any Points.node;
             E.Any (col "lon");
             E.Any (col "lat");
           ]
          @ List.map
              (fun (p : Profile.t) -> E.Any (col (p.name ^ "_blocked")))
              Profile.all))

(* ---- Edges: runs of hops between vertices ---- *)

module Edge_len = struct
  let def = Table.define "edge_len"
  let length_dm = Table.int def "length_dm"
end

let travel_time (p : Profile.t) d =
  let blocked =
    E.(
      col ("source." ^ p.name ^ "_blocked")
      || col ("target." ^ p.name ^ "_blocked"))
  in
  let time =
    E.func2 "time_ds" Type.int Type.int Type.int
      (fun length speed -> Profile.time_ds ~length_dm:length ~speed_kmh:speed)
      Edge_len.length_dm (Ways.speed p d)
  in
  E.(if_ blocked ~then_:(null Type.int) ~else_:time)
  |> as_ (p.name ^ "_" ^ dir_name d ^ "_ds")

let edges ~ways ~points ~vertices =
  let shape_lons = col ~ty:Type.(list int) "shape_lons"
  and shape_lats = col ~ty:Type.(list int) "shape_lats" in
  Q.scan points |> Q.filter Points.hop_out
  |> Q.group_by
       [ Points.way; Points.piece ]
       [
         Agg.first Points.node |> as_ "source_node";
         Agg.last Points.next_node |> as_ "target_node";
         Agg.list Points.lon |> as_ "lons";
         Agg.list Points.lat |> as_ "lats";
         Agg.last Points.next_lon |> as_ "end_lon";
         Agg.last Points.next_lat |> as_ "end_lat";
       ]
  |> Q.join ~on:[ (Points.way, Ways.way) ] (Q.scan ways)
  |> Q.join
       ~on:[ (col "source_node", Vertices.node) ]
       (Q.scan vertices |> Q.alias "source")
  |> Q.join
       ~on:[ (col "target_node", Vertices.node) ]
       (Q.scan vertices |> Q.alias "target")
  |> Q.with_column "shape_lons" E.(list_append (col "lons") (col "end_lon"))
  |> Q.with_column "shape_lats" E.(list_append (col "lats") (col "end_lat"))
  |> Q.flat_map_batch ~at_most_one:true "edge_len" Edge_len.def
       [ shape_lons; shape_lats ] (fun b ->
         let lons_c = Batch.column b shape_lons
         and lats_c = Batch.column b shape_lats in
         fun row out ->
           let lons = Slice.get_int_array lons_c row
           and lats = Slice.get_int_array lats_c row in
           Rows.add out (fun o ->
               Record.set o Edge_len.length_dm (Geo.length_dm_arrays lons lats)))
  |> Q.select
       (Exprs.of_list
          ([
             E.Any (col "source.vertex" |> as_ "source");
             E.Any (col "target.vertex" |> as_ "target");
             E.Any Points.way;
             E.Any Points.piece;
             E.Any (col "source_node");
             E.Any (col "target_node");
             E.Any Edge_len.length_dm;
           ]
          @ List.concat_map
              (fun p -> both_directions (fun d -> E.Any (travel_time p d)))
              Profile.all
          @ [
              E.Any (shape_lons |> as_ "lons"); E.Any (shape_lats |> as_ "lats");
            ]))
  |> Q.order_by [ col "source"; Points.way; Points.piece ]

(* ---- All of it ---- *)

type result = {
  ways : Table.t;
  points : Table.t;
  vertices : Table.t;
  edges : Table.t;
}

let run ?(stage = fun _ f -> f ()) (store : store) base =
  let ways =
    stage "ways" (fun () -> store ~path:Ways.path Ways.def (ways base))
  in
  let points =
    stage "points" (fun () ->
        store ~path:Points.path Points.def (points base ~ways))
  in
  let vertices =
    stage "vertices" (fun () ->
        store ~path:Vertices.path Vertices.def (vertices ~points))
  in
  let edges =
    stage "edges" (fun () ->
        store ~path:Edges.path Edges.def (edges ~ways ~points ~vertices))
  in
  { ways; points; vertices; edges }
