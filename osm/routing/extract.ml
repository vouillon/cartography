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

module Edge_geom = struct
  let def = Table.define "edge_geom"
  let source_node = Table.int def "source_node"
  let target_node = Table.int def "target_node"
  let length_dm = Table.int def "length_dm"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
end

type edge_geom_scratch = {
  mutable xs : int array;
  mutable ys : int array;
}

let edge_geom_dls =
  Domain.DLS.new_key (fun () ->
      { xs = Array.make 64 0; ys = Array.make 64 0 })

let edge_geom_agg =
  Agg.udf_record "edge_geom" Edge_geom.def
    [
      Points.node;
      Points.next_node;
      Points.lon;
      Points.lat;
      Points.next_lon;
      Points.next_lat;
    ] (fun g out ->
      let n = Group.length g in
      let node_v = Slice.Int.of_slice (Group.column g Points.node) in
      let next_node_v = Slice.Int.of_slice (Group.column g Points.next_node) in
      let lon_v = Slice.Int.of_slice (Group.column g Points.lon) in
      let lat_v = Slice.Int.of_slice (Group.column g Points.lat) in
      let next_lon_v = Slice.Int.of_slice (Group.column g Points.next_lon) in
      let next_lat_v = Slice.Int.of_slice (Group.column g Points.next_lat) in
      let total = n + 1 in
      let sc = Domain.DLS.get edge_geom_dls in
      if total > Array.length sc.xs then begin
        let cap = ref (max 64 (Array.length sc.xs)) in
        while !cap < total do
          cap := 2 * !cap
        done;
        sc.xs <- Array.make !cap 0;
        sc.ys <- Array.make !cap 0
      end;
      let xs = sc.xs and ys = sc.ys in
      for i = 0 to n - 1 do
        Array.unsafe_set xs i (Slice.Int.get lon_v i);
        Array.unsafe_set ys i (Slice.Int.get lat_v i)
      done;
      Array.unsafe_set xs n (Slice.Int.get next_lon_v (n - 1));
      Array.unsafe_set ys n (Slice.Int.get next_lat_v (n - 1));
      let dm = Geo.length_dm_sub xs ys ~len:total in
      Record.set_int out Edge_geom.source_node (Slice.Int.get node_v 0);
      Record.set_int out Edge_geom.target_node
        (Slice.Int.get next_node_v (n - 1));
      Record.set_int out Edge_geom.length_dm dm;
      Record.set_int_subarray out Edge_geom.lons xs 0 total;
      Record.set_int_subarray out Edge_geom.lats ys 0 total)

let travel_time_of length_col (p : Profile.t) d =
  let blocked =
    E.(
      col ("source." ^ p.name ^ "_blocked")
      || col ("target." ^ p.name ^ "_blocked"))
  in
  let time =
    E.func2 "time_ds" Type.int Type.int Type.int
      (fun length speed -> Profile.time_ds ~length_dm:length ~speed_kmh:speed)
      length_col (Ways.speed p d)
  in
  E.(if_ blocked ~then_:(null Type.int) ~else_:time)
  |> as_ (p.name ^ "_" ^ dir_name d ^ "_ds")

let edges ~ways ~points ~vertices =
  Q.scan points |> Q.filter Points.hop_out
  |> Q.group_by [ Points.way; Points.piece ] [ edge_geom_agg ]
  |> Q.join ~on:[ (Points.way, Ways.way) ] (Q.scan ways)
  |> Q.join
       ~on:[ (Edge_geom.source_node, Vertices.node) ]
       (Q.scan vertices |> Q.alias "source")
  |> Q.join
       ~on:[ (Edge_geom.target_node, Vertices.node) ]
       (Q.scan vertices |> Q.alias "target")
  |> Q.select
       (Exprs.of_list
          ([
             E.Any (col "source.vertex" |> as_ "source");
             E.Any (col "target.vertex" |> as_ "target");
             E.Any Points.way;
             E.Any Points.piece;
             E.Any Edge_geom.source_node;
             E.Any Edge_geom.target_node;
             E.Any Edge_geom.length_dm;
           ]
          @ List.concat_map
              (fun p ->
                both_directions (fun d ->
                    E.Any (travel_time_of Edge_geom.length_dm p d)))
              Profile.all
          @ [ E.Any Edge_geom.lons; E.Any Edge_geom.lats ]))
  |> Q.order_by [ col "source"; Points.way; Points.piece ]

(* ---- Compact pipeline: way nodes -> raw edges -> vertices + edges ---- *)

module Raw_flags = struct
  let def = Table.define "raw_point_flags"
  let flags = Table.int def "flags"
  let lon0 = Table.int def "lon0"
  let lat0 = Table.int def "lat0"
end

module Raw_edge_out = struct
  let def = Table.define "raw_edge_out"
  let piece = Table.int def "piece"
  let source_node = Table.int def "source_node"
  let target_node = Table.int def "target_node"
  let src_lon = Table.int def "src_lon"
  let src_lat = Table.int def "src_lat"
  let src_flags = Table.int def "src_flags"
  let dst_lon = Table.int def "dst_lon"
  let dst_lat = Table.int def "dst_lat"
  let dst_flags = Table.int def "dst_flags"
  let length_dm = Table.int def "length_dm"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
end

module Raw_edges = struct
  let path = "routing/raw_edges"
  let def = Table.define "raw_edges"
  let way = Table.int def "way"
  let piece = Table.int def "piece"
  let source_node = Table.int def "source_node"
  let target_node = Table.int def "target_node"
  let src_lon = Table.int def "src_lon"
  let src_lat = Table.int def "src_lat"
  let src_flags = Table.int def "src_flags"
  let dst_lon = Table.int def "dst_lon"
  let dst_lat = Table.int def "dst_lat"
  let dst_flags = Table.int def "dst_flags"
  let length_dm = Table.int def "length_dm"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
end

module Vertex_end = struct
  let def = Table.define "vertex_end"
  let node = Table.int def "node"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"

  let blocked =
    Array.of_list
      (List.map
         (fun (p : Profile.t) -> Table.bool def (p.name ^ "_blocked"))
         Profile.all)
end

let raw_edges_query base ~ways =
  let blocked_cols =
    Array.of_list
      (List.map
         (fun (p : Profile.t) -> col ~ty:Type.bool (p.name ^ "_blocked"))
         Profile.all)
  in
  let nodes_col = col ~ty:Type.(list int) "nodes"
  and lons_col = col ~ty:Type.(list int) "lons0"
  and lats_col = col ~ty:Type.(list int) "lats0"
  and flags_col = col ~ty:Type.(list int) "flags_list" in
  Q.scan base.way_nodes
  |> Q.semi_join ~on:[ (Way_nodes.way, Ways.way) ] (Q.scan ways)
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
  |> Q.left_join ~on:[ (Way_nodes.node, Node_tags.node) ] (barriers base)
  |> Q.flat_map_batch ~at_most_one:true "raw_point_flags" Raw_flags.def
       (Exprs.of_list
          ([
             E.Any Nodes.lon;
             E.Any Nodes.lat;
             E.Any (col ~ty:Type.bool "has_peers");
             E.Any Node_tags.node;
           ]
          @ List.map (fun c -> E.Any c) (Array.to_list blocked_cols)))
       (fun b ->
         let lon_v = Slice.Int.of_slice (Batch.column b Nodes.lon) in
         let lat_v = Slice.Int.of_slice (Batch.column b Nodes.lat) in
         let hp_v =
           Slice.Bool.of_slice (Batch.column b (col ~ty:Type.bool "has_peers"))
         in
         let bn_c = Batch.column b Node_tags.node in
         let bl_vs =
           Array.map
             (fun c -> Slice.Bool.of_slice (Batch.column b c))
             blocked_cols
         in
         let np = Array.length bl_vs in
         fun row out ->
           let loc = not (Slice.Int.is_null lon_v row) in
           let f = ref (if loc then 1 else 0) in
           let is_bar = not (Slice.is_null bn_c row) in
           if
             ((not (Slice.Bool.is_null hp_v row)) && Slice.Bool.get hp_v row)
             || is_bar
           then f := !f lor 2;
           if is_bar then
             for p = 0 to np - 1 do
               let v = Array.unsafe_get bl_vs p in
               if (not (Slice.Bool.is_null v row)) && Slice.Bool.get v row then
                 f := !f lor (1 lsl (2 + p))
             done;
           let o = Rows.record out in
           Record.set_int o Raw_flags.flags !f;
           Record.set_int o Raw_flags.lon0
             (if loc then Slice.Int.get lon_v row else 0);
           Record.set_int o Raw_flags.lat0
             (if loc then Slice.Int.get lat_v row else 0);
           Rows.commit out)
  |> Q.group_by [ Way_nodes.way ]
       [
         Agg.list Way_nodes.node |> as_ "nodes";
         Agg.list Raw_flags.lon0 |> as_ "lons0";
         Agg.list Raw_flags.lat0 |> as_ "lats0";
         Agg.list Raw_flags.flags |> as_ "flags_list";
       ]
  |> Q.flat_map_batch "way_to_raw_edges" Raw_edge_out.def
       [ nodes_col; lons_col; lats_col; flags_col ] (fun b ->
         let nodes_v = Slice.Int_list.of_slice (Batch.column b nodes_col) in
         let lons_v = Slice.Int_list.of_slice (Batch.column b lons_col) in
         let lats_v = Slice.Int_list.of_slice (Batch.column b lats_col) in
         let flags_v = Slice.Int_list.of_slice (Batch.column b flags_col) in
         let xs_buf = ref (Array.make 64 0)
         and ys_buf = ref (Array.make 64 0) in
         fun row out ->
           let n0 = Slice.Int_list.row_start nodes_v row in
           let len = Slice.Int_list.row_end nodes_v row - n0 in
           let x0 = Slice.Int_list.row_start lons_v row in
           let y0 = Slice.Int_list.row_start lats_v row in
           let f0 = Slice.Int_list.row_start flags_v row in
           let piece = ref 0 in
           let in_edge = ref false in
           let edge_piece = ref 0 in
           let edge_src = ref 0 in
           let edge_src_lon = ref 0 in
           let edge_src_lat = ref 0 in
           let edge_src_fl = ref 0 in
           let edge_dst = ref 0 in
           let edge_dst_lon = ref 0 in
           let edge_dst_lat = ref 0 in
           let edge_dst_fl = ref 0 in
           let edge_len = ref 0 in
           let ensure_cap need =
             if need > Array.length !xs_buf then begin
               let cap = ref (max 64 (Array.length !xs_buf)) in
               while !cap < need do
                 cap := 2 * !cap
               done;
               let nx = Array.make !cap 0 and ny = Array.make !cap 0 in
               Array.blit !xs_buf 0 nx 0 !edge_len;
               Array.blit !ys_buf 0 ny 0 !edge_len;
               xs_buf := nx;
               ys_buf := ny
             end
           in
           let flush_edge () =
             if !in_edge then begin
               let n = !edge_len in
               let total = n + 1 in
               ensure_cap total;
               let xs = !xs_buf and ys = !ys_buf in
               Array.unsafe_set xs n !edge_dst_lon;
               Array.unsafe_set ys n !edge_dst_lat;
               let dm = Geo.length_dm_sub xs ys ~len:total in
               let o = Rows.record out in
               Record.set_int o Raw_edge_out.piece !edge_piece;
               Record.set_int o Raw_edge_out.source_node !edge_src;
               Record.set_int o Raw_edge_out.target_node !edge_dst;
               Record.set_int o Raw_edge_out.src_lon !edge_src_lon;
               Record.set_int o Raw_edge_out.src_lat !edge_src_lat;
               Record.set_int o Raw_edge_out.src_flags !edge_src_fl;
               Record.set_int o Raw_edge_out.dst_lon !edge_dst_lon;
               Record.set_int o Raw_edge_out.dst_lat !edge_dst_lat;
               Record.set_int o Raw_edge_out.dst_flags !edge_dst_fl;
               Record.set_int o Raw_edge_out.length_dm dm;
               Record.set_int_subarray o Raw_edge_out.lons xs 0 total;
               Record.set_int_subarray o Raw_edge_out.lats ys 0 total;
               Rows.commit out;
               in_edge := false;
               edge_len := 0
             end
           in
           for k = 0 to len - 1 do
             let fl = Slice.Int_list.elem flags_v (f0 + k) in
             if fl land 1 <> 0 then begin
               let prev_loc =
                 k > 0 && Slice.Int_list.elem flags_v (f0 + k - 1) land 1 <> 0
               in
               let next_loc =
                 k + 1 < len
                 && Slice.Int_list.elem flags_v (f0 + k + 1) land 1 <> 0
               in
               let is_v =
                 fl land 2 <> 0
                 || k = 0
                 || k = len - 1
                 || (not prev_loc)
                 || not next_loc
               in
               if is_v then begin
                 flush_edge ();
                 incr piece
               end;
               if next_loc then begin
                 let nd = Slice.Int_list.elem nodes_v (n0 + k) in
                 let nnd = Slice.Int_list.elem nodes_v (n0 + k + 1) in
                 if nd <> nnd then begin
                   let lx = Slice.Int_list.elem lons_v (x0 + k) in
                   let ly = Slice.Int_list.elem lats_v (y0 + k) in
                   let nlx = Slice.Int_list.elem lons_v (x0 + k + 1) in
                   let nly = Slice.Int_list.elem lats_v (y0 + k + 1) in
                   let nfl = Slice.Int_list.elem flags_v (f0 + k + 1) in
                   if not !in_edge then begin
                     in_edge := true;
                     edge_piece := !piece;
                     edge_src := nd;
                     edge_src_lon := lx;
                     edge_src_lat := ly;
                     edge_src_fl := fl;
                     edge_len := 0
                   end;
                   let idx = !edge_len in
                   ensure_cap (idx + 1);
                   Array.unsafe_set !xs_buf idx lx;
                   Array.unsafe_set !ys_buf idx ly;
                   edge_len := idx + 1;
                   edge_dst := nnd;
                   edge_dst_lon := nlx;
                   edge_dst_lat := nly;
                   edge_dst_fl := nfl
                 end
               end
             end
           done;
           flush_edge ())
  |> Q.select
       [
         Way_nodes.way;
         Raw_edge_out.piece;
         Raw_edge_out.source_node;
         Raw_edge_out.target_node;
         Raw_edge_out.src_lon;
         Raw_edge_out.src_lat;
         Raw_edge_out.src_flags;
         Raw_edge_out.dst_lon;
         Raw_edge_out.dst_lat;
         Raw_edge_out.dst_flags;
         Raw_edge_out.length_dm;
         Raw_edge_out.lons;
         Raw_edge_out.lats;
       ]

let vertices_of_raw ~raw_edges =
  Q.scan raw_edges
  |> Q.flat_map_batch "raw_edge_ends" Vertex_end.def
       [
         Raw_edges.source_node;
         Raw_edges.target_node;
         Raw_edges.src_lon;
         Raw_edges.src_lat;
         Raw_edges.src_flags;
         Raw_edges.dst_lon;
         Raw_edges.dst_lat;
         Raw_edges.dst_flags;
       ] (fun b ->
         let sn_v = Slice.Int.of_slice (Batch.column b Raw_edges.source_node) in
         let tn_v = Slice.Int.of_slice (Batch.column b Raw_edges.target_node) in
         let sx_v = Slice.Int.of_slice (Batch.column b Raw_edges.src_lon) in
         let sy_v = Slice.Int.of_slice (Batch.column b Raw_edges.src_lat) in
         let sf_v = Slice.Int.of_slice (Batch.column b Raw_edges.src_flags) in
         let dx_v = Slice.Int.of_slice (Batch.column b Raw_edges.dst_lon) in
         let dy_v = Slice.Int.of_slice (Batch.column b Raw_edges.dst_lat) in
         let df_v = Slice.Int.of_slice (Batch.column b Raw_edges.dst_flags) in
         let bl_cols = Vertex_end.blocked in
         let np = Array.length bl_cols in
         let emit out nd x y fl =
           let o = Rows.record out in
           Record.set_int o Vertex_end.node nd;
           Record.set_int o Vertex_end.lon x;
           Record.set_int o Vertex_end.lat y;
           for p = 0 to np - 1 do
             Record.set_bool o
               (Array.unsafe_get bl_cols p)
               (fl land (1 lsl (2 + p)) <> 0)
           done;
           Rows.commit out
         in
         fun row out ->
           let sn = Slice.Int.get sn_v row and tn = Slice.Int.get tn_v row in
           emit out sn (Slice.Int.get sx_v row) (Slice.Int.get sy_v row)
             (Slice.Int.get sf_v row);
           if tn <> sn then
             emit out tn (Slice.Int.get dx_v row) (Slice.Int.get dy_v row)
               (Slice.Int.get df_v row))
  |> Q.group_by [ Vertex_end.node ]
       (Exprs.of_list
          ([
             E.Any (Agg.first Vertex_end.lon |> as_ "lon");
             E.Any (Agg.first Vertex_end.lat |> as_ "lat");
           ]
          @ List.map2
              (fun (p : Profile.t) c ->
                E.Any (Agg.first c |> as_ (p.name ^ "_blocked")))
              Profile.all
              (Array.to_list Vertex_end.blocked)))
  |> Q.with_column "hilbert" (Spatial.Hilbert.expr (col "lon") (col "lat"))
  |> Q.window ~within:[]
       ~order_by:[ col "hilbert"; Vertex_end.node ]
       [ Win.index |> as_ "vertex" ]
  |> Q.select
       (Exprs.of_list
          ([
             E.Any (col "vertex");
             E.Any Vertex_end.node;
             E.Any (col "lon");
             E.Any (col "lat");
           ]
          @ List.map
              (fun (p : Profile.t) -> E.Any (col (p.name ^ "_blocked")))
              Profile.all))

let edges_of_raw ~ways ~raw_edges ~vertices =
  Q.scan raw_edges
  |> Q.join ~on:[ (Raw_edges.way, Ways.way) ] (Q.scan ways)
  |> Q.join
       ~on:[ (Raw_edges.source_node, Vertices.node) ]
       (Q.scan vertices |> Q.alias "source")
  |> Q.join
       ~on:[ (Raw_edges.target_node, Vertices.node) ]
       (Q.scan vertices |> Q.alias "target")
  |> Q.select
       (Exprs.of_list
          ([
             E.Any (col "source.vertex" |> as_ "source");
             E.Any (col "target.vertex" |> as_ "target");
             E.Any Raw_edges.way;
             E.Any Raw_edges.piece;
             E.Any Raw_edges.source_node;
             E.Any Raw_edges.target_node;
             E.Any Raw_edges.length_dm;
           ]
          @ List.concat_map
              (fun p ->
                both_directions (fun d ->
                    E.Any (travel_time_of Raw_edges.length_dm p d)))
              Profile.all
          @ [ E.Any Raw_edges.lons; E.Any Raw_edges.lats ]))
  |> Q.order_by [ col "source"; Raw_edges.way; Raw_edges.piece ]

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

type compact_result = {
  ways : Table.t;
  vertices : Table.t;
  edges : Table.t;
}

let run_compact ?(stage = fun _ f -> f ()) ?(drop = ignore) (store : store) base
    =
  let ways =
    stage "ways" (fun () -> store ~path:Ways.path Ways.def (ways base))
  in
  let raw_edges =
    stage "raw_edges" (fun () ->
        store ~path:Raw_edges.path Raw_edges.def (raw_edges_query base ~ways))
  in
  Fun.protect
    ~finally:(fun () ->
      Table.release raw_edges;
      drop Raw_edges.path)
    (fun () ->
      let vertices =
        stage "vertices" (fun () ->
            store ~path:Vertices.path Vertices.def (vertices_of_raw ~raw_edges))
      in
      let edges =
        stage "edges" (fun () ->
            store ~path:Edges.path Edges.def
              (edges_of_raw ~ways ~raw_edges ~vertices))
      in
      { ways; vertices; edges })
