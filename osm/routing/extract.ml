open Engine
open Osm_base
open Route_tables

type base = {
  nodes : Table.t;
  node_tags : Table.t;
  way_nodes : Table.t;
  way_tags : Table.t;
  rel_tags : Table.t;
  rel_members : Table.t;
}

let base_of_db db =
  {
    nodes = Nodes.table db;
    node_tags = Node_tags.table db;
    way_nodes = Way_nodes.table db;
    way_tags = Way_tags.table db;
    rel_tags = Rel_tags.table db;
    rel_members = Rel_members.table db;
  }

type store = path:string -> Table.def -> Q.t -> Table.t

let in_db db ~path def q =
  Db.materialize db path (Q.bind def q);
  Db.table db path ~def

let in_memory ~path:_ def q = Q.to_table ~def q

(* ---- Profiles as aggregates over the tags of an element ---- *)

let dir_name = function Profile.Forward -> "fwd" | Profile.Backward -> "bwd"
let time_name (p : Profile.t) d = p.name ^ "_" ^ dir_name d ^ "_time"

module Int_tbl = Hashtbl.Make (Int)

module Way_speeds = struct
  let def = Table.define "way_speeds"

  let mk_cols (p : Profile.t) =
    ( Table.int def (p.name ^ "_" ^ dir_name Profile.Forward ^ "_speed"),
      Table.int def (p.name ^ "_" ^ dir_name Profile.Backward ^ "_speed") )

  let car = mk_cols Profile.car
  let bicycle = mk_cols Profile.bicycle
  let foot = mk_cols Profile.foot
  let traffic = Table.int def "traffic"
  let flow = Table.int def "flow"
  let slope = Table.int def "slope"
  let stress_fwd = Table.int def "stress_fwd"
  let stress_bwd = Table.int def "stress_bwd"
end

module Node_flags = struct
  let def = Table.define "node_flags"
  let flags = Table.int def "node_flags"
end

type slot_cache = {
  mutable last_dict : Slice.String_codes.dict_key option;
  mutable last_dict_size : int;
  ht_codes : int array;
  ht_slots : int array;
  slots : string option array;
  touched : int array;
}

(* [slot_reader keys]: from the key and value columns of the tags of an element, the
   smallest value of each of [keys]. The dictionary codes of the keys are found once per
   dictionary, in a compact open-addressed code->slot map sized to [keys] (not to the
   dictionary); only dict_key (not chunk Bigarrays) is held in DLS. The other tags are
   skipped without allocating a string. *)
let slot_reader keys =
  let size =
    let need = 4 * Array.length keys in
    let rec p2 x = if x >= need then x else p2 (x * 2) in
    p2 32
  in
  let mask = size - 1 in
  let[@inline always] hash c = ((c * 0x9e3779b9) lsr 16) land mask in
  let key =
    Domain.DLS.new_key (fun () ->
        {
          last_dict = None;
          last_dict_size = 0;
          ht_codes = Array.make size (-1);
          ht_slots = Array.make size 0;
          slots = Array.make (Array.length keys) None;
          touched = Array.make (Array.length keys) 0;
        })
  in
  let refresh cache (kc : Slice.String_codes.codes) =
    let sz = Slice.String_codes.dict_size kc in
    match cache.last_dict with
    | Some prev
      when Slice.String_codes.same_dict_key prev kc && cache.last_dict_size = sz
      ->
        ()
    | _ ->
        Array.fill cache.ht_codes 0 size (-1);
        Array.iteri
          (fun idx k ->
            let c = Slice.String_codes.find_code kc k in
            if c >= 0 then begin
              let p = ref (hash c) in
              while Array.unsafe_get cache.ht_codes !p >= 0 do
                p := (!p + 1) land mask
              done;
              Array.unsafe_set cache.ht_codes !p c;
              Array.unsafe_set cache.ht_slots !p idx
            end)
          keys;
        cache.last_dict <- Some (Slice.String_codes.dict_key kc);
        cache.last_dict_size <- sz
  in
  let[@inline always] lookup (ht_codes : int array) (ht_slots : int array)
      (c : int) =
    let rec probe p =
      let k = Array.unsafe_get ht_codes p in
      if k = c then Array.unsafe_get ht_slots p
      else if k < 0 then -1
      else probe ((p + 1) land mask)
    in
    probe (hash c)
  in
  fun ~keys:key_slice ~values f ->
    let cache = Domain.DLS.get key in
    let kc = Slice.String_codes.of_slice key_slice in
    let vc = Slice.String_codes.of_slice values in
    refresh cache kc;
    let ht_codes = cache.ht_codes and ht_slots = cache.ht_slots in
    let slots = cache.slots and touched = cache.touched in
    let nt = ref 0 in
    for i = 0 to Slice.length key_slice - 1 do
      let idx = lookup ht_codes ht_slots (Slice.String_codes.code kc i) in
      if idx >= 0 then begin
        let v =
          Slice.String_codes.get_string vc (Slice.String_codes.code vc i)
        in
        match Array.unsafe_get slots idx with
        | None ->
            Array.unsafe_set slots idx (Some v);
            Array.unsafe_set touched !nt idx;
            incr nt
        | Some v' ->
            if String.compare v v' < 0 then Array.unsafe_set slots idx (Some v)
      end
    done;
    Fun.protect
      ~finally:(fun () ->
        for i = 0 to !nt - 1 do
          Array.unsafe_set slots (Array.unsafe_get touched i) None
        done)
      (fun () -> f slots)

(* The speeds of all profiles, computed together once per way. *)
let way_speeds =
  let read = slot_reader Profile.way_keys in
  Agg.udf_record "way_speeds" Way_speeds.def [ Way_tags.key; Way_tags.value ]
    (fun g out ->
      let w =
        read
          ~keys:(Group.column g Way_tags.key)
          ~values:(Group.column g Way_tags.value)
          Profile.way_of_slots
      in
      let set (fwd, bwd) (s : Profile.speeds) =
        Record.set_opt out fwd s.forward;
        Record.set_opt out bwd s.backward
      in
      set Way_speeds.car w.car;
      set Way_speeds.bicycle w.bicycle;
      set Way_speeds.foot w.foot;
      Record.set_int out Way_speeds.traffic w.traffic;
      Record.set_int out Way_speeds.flow w.flow;
      Record.set_int out Way_speeds.slope (Slope.kind_code w.slope);
      Record.set_int out Way_speeds.stress_fwd (fst w.stress);
      Record.set_int out Way_speeds.stress_bwd (snd w.stress))

let node_flags =
  let read = slot_reader Profile.node_keys in
  Agg.udf_record "node_flags" Node_flags.def [ Node_tags.key; Node_tags.value ]
    (fun g out ->
      Record.set_int out Node_flags.flags
        (read
           ~keys:(Group.column g Node_tags.key)
           ~values:(Group.column g Node_tags.value)
           Profile.node_flags_of_slots))

module String_set = Set.Make (String)

let is_one_of keys =
  let set = String_set.of_list (Array.to_list keys) in
  fun k -> String_set.mem k set

let is_way_key = is_one_of Profile.way_keys
let is_node_key = is_one_of Profile.node_keys
let both_directions f = [ f Profile.Forward; f Profile.Backward ]

(* ---- Routable ways ---- *)

(* The ways of the signed cycle routes. *)
let signed_ways base =
  Q.scan base.rel_members
  |> Q.filter E.(Rel_members.member_type = string "way")
  |> Q.semi_join
       ~on:[ (Rel_members.rel, Rel_tags.rel) ]
       (Q.scan base.rel_tags
       |> Q.filter
            E.(
              Rel_tags.key = string "route" && Rel_tags.value = string "bicycle")
       )
  |> Q.group_by [ Rel_members.member ] []

let ways base =
  let open_somewhere =
    List.concat_map
      (fun p -> both_directions (fun d -> E.(not (is_null (Ways.speed p d)))))
      Profile.all
    |> function
    | [] -> E.bool false
    | c :: cs -> List.fold_left (fun a b -> E.(a || b)) c cs
  in
  let stress d =
    E.func "signed_stress" Type.int
      [ (Type.int, Ways.stress d); (Type.bool, E.is_null Rel_members.member) ]
      (fun stress other ->
        if other then stress else Profile.signed_stress stress)
  in
  Q.scan base.way_tags
  |> Q.filter
       (E.func1 "routing_way_key" Type.string Type.bool is_way_key Way_tags.key)
  |> Q.group_by [ Way_tags.way ] [ way_speeds ]
  |> Q.bind Ways.def |> Q.filter open_somewhere
  |> Q.left_join ~on:[ (Ways.way, Rel_members.member) ] (signed_ways base)
  |> Q.select
       (Exprs.of_list
          (E.Any Ways.way
           :: List.concat_map
                (fun p -> both_directions (fun d -> E.Any (Ways.speed p d)))
                Profile.all
          @ [ E.Any Ways.traffic; E.Any Ways.flow; E.Any Ways.slope ]
          @ both_directions (fun d ->
              E.Any (stress d |> as_ ("stress_" ^ dir_name d)))))
  |> Q.order_by [ Ways.way ]

(* ---- Points: the way nodes, flagged where ways are cut ---- *)

(* The nodes with a flag of {!Profile.node_flags_of_slots}: barriers, lights, signs,
   crossings. *)
let flagged_nodes base =
  Q.scan base.node_tags
  |> Q.filter
       (E.func1 "routing_node_key" Type.string Type.bool is_node_key
          Node_tags.key)
  |> Q.group_by [ Node_tags.node ] [ node_flags ]
  |> Q.filter E.(Node_flags.flags <> int 0)

let bit i flags = E.(flags / int (1 lsl i) mod int 2 <> int 0)
let flags_col = col ~ty:Type.int "flags"

let blocked_columns flags =
  List.mapi
    (fun i (p : Profile.t) ->
      E.Any (bit (2 + i) flags |> as_ (p.name ^ "_blocked")))
    Profile.all

let points base ~ways =
  Q.scan base.way_nodes
  |> Q.semi_join ~on:[ (Way_nodes.way, Ways.way) ] (Q.scan ways)
  (* Sort once by node: mark junctions (has_peers <=> uses >= 2), then stream merge-join
     nodes and flags in node order and sort only the 7 core columns back to (way, seq). *)
  |> Q.window ~within:[ Way_nodes.node ] ~order_by:[] [ Win.has_peers ]
  |> Q.left_join ~on:[ (Way_nodes.node, Nodes.id) ] (Q.scan base.nodes)
  |> Q.left_join ~on:[ (Way_nodes.node, Node_tags.node) ] (flagged_nodes base)
  |> Q.select
       [
         Way_nodes.way;
         Way_nodes.seq;
         Way_nodes.node;
         Nodes.lon;
         Nodes.lat;
         E.coalesce Node_flags.flags (E.int 0) |> as_ "flags";
         col "has_peers";
       ]
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]
  |> Q.with_column "located" E.(not (is_null Nodes.lon))
  |> Q.with_column "cut_node" E.(col "has_peers" || bit 1 flags_col)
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
         Win.lead flags_col |> as_ "next_flags";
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
             E.Any flags_col;
             E.Any (col "next_flags");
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
          @ blocked_columns flags_col))

(* ---- Raw edges: runs of hops between vertices ---- *)

module Edge_columns (T : sig
  val def : Table.def
end) =
struct
  let int = Table.int T.def
  let source_node = int "source_node"
  let target_node = int "target_node"
  let src_lon = int "src_lon"
  let src_lat = int "src_lat"
  let src_flags = int "src_flags"
  let dst_lon = int "dst_lon"
  let dst_lat = int "dst_lat"
  let dst_flags = int "dst_flags"
  let length_dm = int "length_dm"
  let traffic = int "traffic"

  (* {!Delay.of_edge} *)
  let travel name = (int name, int (name ^ "_near_start"))
  let car_forward = travel "car_forward"
  let car_backward = travel "car_backward"
  let bicycle_forward = travel "bicycle_forward"
  let bicycle_backward = travel "bicycle_backward"
  let approach_source = Table.bool T.def "approach_source"
  let approach_target = Table.bool T.def "approach_target"
  let lit_source = Table.bool T.def "lit_source"
  let lit_target = Table.bool T.def "lit_target"
  let lit_forward = Table.bool T.def "lit_forward"
  let lit_backward = Table.bool T.def "lit_backward"
  let lons = Table.list T.def Type.int "lons"
  let lats = Table.list T.def Type.int "lats"

  let all =
    [
      E.Any source_node;
      E.Any target_node;
      E.Any src_lon;
      E.Any src_lat;
      E.Any src_flags;
      E.Any dst_lon;
      E.Any dst_lat;
      E.Any dst_flags;
      E.Any length_dm;
      E.Any traffic;
      E.Any (fst car_forward);
      E.Any (snd car_forward);
      E.Any (fst car_backward);
      E.Any (snd car_backward);
      E.Any (fst bicycle_forward);
      E.Any (snd bicycle_forward);
      E.Any (fst bicycle_backward);
      E.Any (snd bicycle_backward);
      E.Any approach_source;
      E.Any approach_target;
      E.Any lit_source;
      E.Any lit_target;
      E.Any lit_forward;
      E.Any lit_backward;
      E.Any lons;
      E.Any lats;
    ]

  (* The edge through the first [len] nodes of the arrays. *)
  let set o ~source ~target ~traffic:t ~flow ~flags ~lons:xs ~lats:ys ~len =
    let last = len - 1 in
    let d = Delay.of_edge ~flow ~flags ~lons:xs ~lats:ys ~len in
    Record.set_int o source_node source;
    Record.set_int o target_node target;
    Record.set_int o src_lon xs.(0);
    Record.set_int o src_lat ys.(0);
    Record.set_int o src_flags flags.(0);
    Record.set_int o dst_lon xs.(last);
    Record.set_int o dst_lat ys.(last);
    Record.set_int o dst_flags flags.(last);
    Record.set_int o length_dm (Geo.length_dm_sub xs ys ~len);
    Record.set_int o traffic t;
    let set_travel (all, near_start) (t : Delay.travel) =
      Record.set_int o all t.all;
      Record.set_int o near_start t.near_start
    in
    set_travel car_forward d.car_forward;
    set_travel car_backward d.car_backward;
    set_travel bicycle_forward d.bicycle_forward;
    set_travel bicycle_backward d.bicycle_backward;
    Record.set_bool o approach_source d.approach_source;
    Record.set_bool o approach_target d.approach_target;
    Record.set_bool o lit_source d.lit_source;
    Record.set_bool o lit_target d.lit_target;
    Record.set_bool o lit_forward d.lit_forward;
    Record.set_bool o lit_backward d.lit_backward;
    Record.set_int_subarray o lons xs 0 len;
    Record.set_int_subarray o lats ys 0 len
end

module Edge_geom = struct
  let def = Table.define "edge_geom"

  include Edge_columns (struct
    let def = def
  end)
end

module Raw_edge_out = struct
  let def = Table.define "raw_edge_out"
  let piece = Table.int def "piece"

  include Edge_columns (struct
    let def = def
  end)
end

module Raw_edges = struct
  let path = "routing/raw_edges"
  let def = Table.define "raw_edges"
  let way = Table.int def "way"

  (* The number of the edge in its way. *)
  let edge_ord = Table.int def "edge_ord"
  let piece = Table.int def "piece"

  include Edge_columns (struct
    let def = def
  end)
end

let edge_geom_agg =
  Agg.udf_record "edge_geom" Edge_geom.def
    [
      Points.node;
      Points.next_node;
      Points.lon;
      Points.lat;
      Points.flags;
      Points.next_lon;
      Points.next_lat;
      Points.next_flags;
      Ways.traffic;
      Ways.flow;
    ] (fun g out ->
      let n = Group.length g in
      let get c =
        let v = Slice.Int.of_slice (Group.column g c) in
        fun i -> Slice.Int.get v i
      in
      (* The nodes where the hops start, then the end of the last one. *)
      let nodes c next =
        let c = get c and next = get next in
        Array.init (n + 1) (fun i -> if i < n then c i else next (n - 1))
      in
      Edge_geom.set out ~source:(get Points.node 0)
        ~target:(get Points.next_node (n - 1))
        ~traffic:(get Ways.traffic 0) ~flow:(get Ways.flow 0)
        ~flags:(nodes Points.flags Points.next_flags)
        ~lons:(nodes Points.lon Points.next_lon)
        ~lats:(nodes Points.lat Points.next_lat)
        ~len:(n + 1))

(* The raw edges from the points, in no table. *)
let raw_edges_of_points ~ways ~points =
  Q.scan points |> Q.filter Points.hop_out
  |> Q.join ~on:[ (Points.way, Ways.way) ] (Q.scan ways)
  |> Q.group_by [ Points.way; Points.piece ] [ edge_geom_agg ]
  |> Q.with_column "edge_ord" Points.piece
  |> Q.bind Raw_edges.def

(* ---- Compact pipeline: way nodes -> raw edges, without the points ---- *)

module Vertex_end = struct
  let def = Table.define "vertex_end"
  let node = Table.int def "node"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
  let flags = Table.int def "flags"
  let traffic = Table.int def "traffic"
  let approach = Table.int def "approach"
  let lit = Table.bool def "lit"
end

let way_to_raw_edges q =
  let nodes_col = col ~ty:Type.(list int) "nodes"
  and lons_col = col ~ty:Type.(list int) "lons0"
  and lats_col = col ~ty:Type.(list int) "lats0"
  and flags_col = col ~ty:Type.(list int) "flags_list" in
  q
  |> Q.flat_map_batch ~ordinal:"edge_ord" "way_to_raw_edges" Raw_edge_out.def
       [ nodes_col; lons_col; lats_col; flags_col; Ways.traffic; Ways.flow ]
       (fun b out ->
         let nodes_v = Slice.Int_list.of_slice (Batch.column b nodes_col) in
         let lons_v = Slice.Int_list.of_slice (Batch.column b lons_col) in
         let lats_v = Slice.Int_list.of_slice (Batch.column b lats_col) in
         let flags_v = Slice.Int_list.of_slice (Batch.column b flags_col) in
         let traffic_v = Slice.Int.of_slice (Batch.column b Ways.traffic) in
         let flow_v = Slice.Int.of_slice (Batch.column b Ways.flow) in
         let xs_buf = ref (Array.make 64 0)
         and ys_buf = ref (Array.make 64 0)
         and fs_buf = ref (Array.make 64 0) in
         fun row ->
           let n0 = Slice.Int_list.row_start nodes_v row in
           let len = Slice.Int_list.row_end nodes_v row - n0 in
           let x0 = Slice.Int_list.row_start lons_v row in
           let y0 = Slice.Int_list.row_start lats_v row in
           let f0 = Slice.Int_list.row_start flags_v row in
           let piece = ref 0 in
           let in_edge = ref false in
           let edge_piece = ref 0 in
           let edge_src = ref 0 in
           let edge_dst = ref 0 in
           let edge_len = ref 0 in
           let add x y f =
             let n = !edge_len in
             if n >= Array.length !xs_buf then begin
               let grow b =
                 let a = Array.make (2 * n) 0 in
                 Array.blit !b 0 a 0 n;
                 b := a
               in
               grow xs_buf;
               grow ys_buf;
               grow fs_buf
             end;
             Array.unsafe_set !xs_buf n x;
             Array.unsafe_set !ys_buf n y;
             Array.unsafe_set !fs_buf n f;
             edge_len := n + 1
           in
           (* The last node of the edge is already added. *)
           let flush_edge () =
             if !in_edge then begin
               let o = Rows.record out in
               Record.set_int o Raw_edge_out.piece !edge_piece;
               Raw_edge_out.set o ~source:!edge_src ~target:!edge_dst
                 ~traffic:(Slice.Int.get traffic_v row)
                 ~flow:(Slice.Int.get flow_v row) ~flags:!fs_buf ~lons:!xs_buf
                 ~lats:!ys_buf ~len:!edge_len;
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
                 || (not prev_loc) || not next_loc
               in
               if is_v then begin
                 flush_edge ();
                 incr piece
               end;
               if next_loc then begin
                 let nd = Slice.Int_list.elem nodes_v (n0 + k) in
                 let nnd = Slice.Int_list.elem nodes_v (n0 + k + 1) in
                 if nd <> nnd then begin
                   let add k =
                     add
                       (Slice.Int_list.elem lons_v (x0 + k))
                       (Slice.Int_list.elem lats_v (y0 + k))
                       (Slice.Int_list.elem flags_v (f0 + k))
                   in
                   if not !in_edge then begin
                     in_edge := true;
                     edge_piece := !piece;
                     edge_src := nd;
                     add k
                   end;
                   add (k + 1);
                   edge_dst := nnd
                 end
               end
             end
           done;
           flush_edge ())
  |> Q.select
       (Exprs.of_list
          ([
             E.Any Way_nodes.way;
             E.Any (col ~ty:Type.int "edge_ord");
             E.Any Raw_edge_out.piece;
           ]
          @ Raw_edge_out.all))

let raw_edges_query base ~ways =
  (* Bit 0: located; bit 1: cut here (a barrier or a junction). *)
  let loc_bit = E.(to_int (not (is_null Nodes.lon))) in
  let cut_bit =
    E.(if_ (col ~ty:Type.bool "has_peers") ~then_:(int 2) ~else_:(int 0))
  in
  Q.scan base.way_nodes
  |> Q.semi_join ~on:[ (Way_nodes.way, Ways.way) ] (Q.scan ways)
  |> Q.window ~within:[ Way_nodes.node ] ~order_by:[] [ Win.has_peers ]
  |> Q.left_join ~on:[ (Way_nodes.node, Nodes.id) ] (Q.scan base.nodes)
  |> Q.left_join ~on:[ (Way_nodes.node, Node_tags.node) ] (flagged_nodes base)
  |> Q.select
       [
         Way_nodes.way;
         Way_nodes.seq;
         Way_nodes.node;
         E.coalesce Nodes.lon (E.int 0) |> as_ "lon0";
         E.coalesce Nodes.lat (E.int 0) |> as_ "lat0";
         E.func "pack_flags" Type.int
           [
             (Type.int, loc_bit);
             (Type.int, cut_bit);
             (Type.int, E.coalesce Node_flags.flags (E.int 0));
           ]
           (fun loc cut flags -> loc lor cut lor flags)
         |> as_ "flags";
       ]
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]
  |> Q.group_by [ Way_nodes.way ]
       [
         Agg.list Way_nodes.node |> as_ "nodes";
         Agg.list (col ~ty:Type.int "lon0") |> as_ "lons0";
         Agg.list (col ~ty:Type.int "lat0") |> as_ "lats0";
         Agg.list flags_col |> as_ "flags_list";
       ]
  |> Q.join
       ~on:[ (Way_nodes.way, Ways.way) ]
       (Q.scan ways |> Q.select [ Ways.way; Ways.traffic; Ways.flow ])
  |> way_to_raw_edges

(* ---- Vertices: the ends of edges, numbered in Hilbert order ---- *)

(* The second greatest traffic of the ends of edges at a vertex ({!Delay.crossing}). *)
let through_traffic =
  Agg.udf "through_traffic" Type.int [ Vertex_end.traffic ] (fun g out ->
      let v = Slice.Int.of_slice (Group.column g Vertex_end.traffic) in
      let first = ref 0 and second = ref 0 in
      for i = 0 to Group.length g - 1 do
        let t = Slice.Int.get v i in
        if t > !first then begin
          second := !first;
          first := t
        end
        else if t > !second then second := t
      done;
      Builder.add out !second)
  |> as_ "traffic"

let vertices_of_raw raw_edges =
  raw_edges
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
         Raw_edges.traffic;
         Raw_edges.approach_source;
         Raw_edges.approach_target;
         Raw_edges.lit_source;
         Raw_edges.lit_target;
       ] (fun b out ->
         let ints c = Slice.Int.of_slice (Batch.column b c)
         and bools c = Slice.Bool.of_slice (Batch.column b c) in
         let traffic = ints Raw_edges.traffic in
         let emit node lon lat flags approach lit =
           let node = ints node
           and lon = ints lon
           and lat = ints lat
           and flags = ints flags
           and approach = bools approach
           and lit = bools lit in
           fun row ->
             let o = Rows.record out in
             Record.set_int o Vertex_end.node (Slice.Int.get node row);
             Record.set_int o Vertex_end.lon (Slice.Int.get lon row);
             Record.set_int o Vertex_end.lat (Slice.Int.get lat row);
             Record.set_int o Vertex_end.flags (Slice.Int.get flags row);
             Record.set_int o Vertex_end.traffic (Slice.Int.get traffic row);
             Record.set_int o Vertex_end.approach
               (Bool.to_int (Slice.Bool.get approach row));
             Record.set_bool o Vertex_end.lit (Slice.Bool.get lit row);
             Rows.commit out
         in
         let source =
           Raw_edges.(
             emit source_node src_lon src_lat src_flags approach_source
               lit_source)
         and target =
           Raw_edges.(
             emit target_node dst_lon dst_lat dst_flags approach_target
               lit_target)
         in
         fun row ->
           source row;
           target row)
  |> Q.group_by [ Vertex_end.node ]
       [
         Agg.first Vertex_end.lon |> as_ "lon";
         Agg.first Vertex_end.lat |> as_ "lat";
         Agg.first Vertex_end.flags |> as_ "flags";
         through_traffic;
         Agg.sum Vertex_end.approach |> as_ "approaches";
         Agg.max Vertex_end.lit |> as_ "lit";
       ]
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
          @ blocked_columns flags_col
          @ [
              E.Any
                (E.func "crossing" Type.int
                   [
                     (Type.int, col "traffic");
                     (Type.int, flags_col);
                     (Type.bool, col "lit");
                   ]
                   (fun traffic flags lit ->
                     Delay.crossing ~traffic ~flags ~lit)
                |> as_ "crossing");
              E.Any (col "approaches");
            ]))

(* ---- Slopes ---- *)

type heights = unit -> lon:int -> lat:int -> float

let bit_get (b : bytes) i =
  (Char.code (Bytes.unsafe_get b (i lsr 3)) lsr (i land 7)) land 1 <> 0

let bit_set (b : bytes) i =
  let idx = i lsr 3 in
  Bytes.unsafe_set b idx
    (Char.unsafe_chr
       (Char.code (Bytes.unsafe_get b idx) lor (1 lsl (i land 7))))

let dem_tile_key ~lon ~lat =
  let side = 4096 in
  let size = float (256 * side) in
  let phi = float lat *. 1e-7 *. Float.pi /. 180. in
  let y =
    size
    *. (1. -. (Float.log (Float.tan phi +. (1. /. cos phi)) /. Float.pi))
    /. 2.
  in
  let x = size *. ((float lon *. 1e-7) +. 180.) /. 360. in
  if not (y >=. 0. && y <. size) then -1
  else
    let tx = (Float.to_int (Float.floor x) asr 8) land (side - 1)
    and ty = Float.to_int y lsr 8 in
    (ty * side) + tx

(* Off-heap in-place heapsort of parallel (node: int64, lon: int32, lat: int32) arrays
   by node ID, avoiding OCaml heap allocations for millions of bridge endpoints. *)
let sort_bridge_nodes
    (nodes : (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t)
    (lons : (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t)
    (lats : (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t) n
    =
  let module A = Bigarray.Array1 in
  let[@inline] swap i j =
    let tn = A.unsafe_get nodes i in
    A.unsafe_set nodes i (A.unsafe_get nodes j);
    A.unsafe_set nodes j tn;
    let tx = A.unsafe_get lons i in
    A.unsafe_set lons i (A.unsafe_get lons j);
    A.unsafe_set lons j tx;
    let ty = A.unsafe_get lats i in
    A.unsafe_set lats i (A.unsafe_get lats j);
    A.unsafe_set lats j ty
  in
  let sift_down start stop =
    let root = ref start in
    let cont = ref true in
    while !cont do
      let child = (2 * !root) + 1 in
      if child >= stop then cont := false
      else begin
        let best = ref !root in
        if
          Int64.compare (A.unsafe_get nodes !best) (A.unsafe_get nodes child)
          < 0
        then best := child;
        if
          child + 1 < stop
          && Int64.compare (A.unsafe_get nodes !best)
               (A.unsafe_get nodes (child + 1))
             < 0
        then best := child + 1;
        if !best = !root then cont := false
        else begin
          swap !root !best;
          root := !best
        end
      end
    done
  in
  for start = (n / 2) - 1 downto 0 do
    sift_down start n
  done;
  for stop = n - 1 downto 1 do
    swap 0 stop;
    sift_down 0 stop
  done

let find_node_i64
    (nodes : (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t)
    nn key =
  let module A = Bigarray.Array1 in
  let lo = ref 0 and hi = ref (nn - 1) and found = ref (-1) in
  while !lo <= !hi && !found < 0 do
    let mid = (!lo + !hi) lsr 1 in
    let c = Int64.compare (A.unsafe_get nodes mid) key in
    if c = 0 then found := mid
    else if c < 0 then lo := mid + 1
    else hi := mid - 1
  done;
  !found

(* The heights of the vertices inside bridges and tunnels: held in compact off-heap
   arrays, 1-edge bridges filtered out before solving, and ground anchor DEM heights
   evaluated in DEM-tile order in parallel. *)
let bridge_heights ~(heights : heights) ~ways raw_edges =
  let module A = Bigarray.Array1 in
  let module B = Engine_buffer in
  let edges condition =
    raw_edges
    |> Q.join
         ~on:[ (Raw_edges.way, Ways.way) ]
         (Q.scan ways |> Q.filter condition |> Q.select [ Ways.way ])
  in
  let bridge = Slope.kind_code Profile.Bridge in
  let cap = ref 1024 in
  let nb = ref 0 in
  let b_way = ref (B.create B.int64 !cap) in
  let b_src = ref (B.create B.int64 !cap) in
  let b_dst = ref (B.create B.int64 !cap) in
  let b_slon = ref (B.create B.int32 !cap) in
  let b_slat = ref (B.create B.int32 !cap) in
  let b_dlon = ref (B.create B.int32 !cap) in
  let b_dlat = ref (B.create B.int32 !cap) in
  let b_len = ref (B.create B.int32 !cap) in
  let destroy_all () =
    ignore (B.try_destroy !b_way);
    ignore (B.try_destroy !b_src);
    ignore (B.try_destroy !b_dst);
    ignore (B.try_destroy !b_slon);
    ignore (B.try_destroy !b_slat);
    ignore (B.try_destroy !b_dlon);
    ignore (B.try_destroy !b_dlat);
    ignore (B.try_destroy !b_len)
  in
  let grow () =
    let ncap = !cap * 2 in
    let grow_i64 r =
      let next = B.create B.int64 ncap in
      A.blit (A.sub !r 0 !nb) (A.sub next 0 !nb);
      ignore (B.try_destroy !r);
      r := next
    in
    let grow_i32 r =
      let next = B.create B.int32 ncap in
      A.blit (A.sub !r 0 !nb) (A.sub next 0 !nb);
      ignore (B.try_destroy !r);
      r := next
    in
    grow_i64 b_way;
    grow_i64 b_src;
    grow_i64 b_dst;
    grow_i32 b_slon;
    grow_i32 b_slat;
    grow_i32 b_dlon;
    grow_i32 b_dlat;
    grow_i32 b_len;
    cap := ncap
  in
  Fun.protect ~finally:destroy_all (fun () ->
      edges E.(Ways.slope = int bridge)
      |> Q.select
           [
             Raw_edges.way;
             Raw_edges.source_node;
             Raw_edges.target_node;
             Raw_edges.src_lon;
             Raw_edges.src_lat;
             Raw_edges.dst_lon;
             Raw_edges.dst_lat;
             Raw_edges.length_dm;
           ]
      |> Q.iter_rows (fun r ->
          let get c = Row.get r c in
          if !nb = !cap then grow ();
          let i = !nb in
          A.unsafe_set !b_way i (Int64.of_int (get Raw_edges.way));
          A.unsafe_set !b_src i (Int64.of_int (get Raw_edges.source_node));
          A.unsafe_set !b_dst i (Int64.of_int (get Raw_edges.target_node));
          A.unsafe_set !b_slon i (Int32.of_int (get Raw_edges.src_lon));
          A.unsafe_set !b_slat i (Int32.of_int (get Raw_edges.src_lat));
          A.unsafe_set !b_dlon i (Int32.of_int (get Raw_edges.dst_lon));
          A.unsafe_set !b_dlat i (Int32.of_int (get Raw_edges.dst_lat));
          A.unsafe_set !b_len i (Int32.of_int (get Raw_edges.length_dm));
          nb := i + 1);
      let n_edges = !nb in
      if n_edges = 0 then Int_tbl.create 0
      else begin
        let total_ep = 2 * n_edges in
        let u_node = B.create B.int64 total_ep in
        let u_lon = B.create B.int32 total_ep in
        let u_lat = B.create B.int32 total_ep in
        Fun.protect
          ~finally:(fun () ->
            ignore (B.try_destroy u_node);
            ignore (B.try_destroy u_lon);
            ignore (B.try_destroy u_lat))
          (fun () ->
            for i = 0 to n_edges - 1 do
              A.unsafe_set u_node (2 * i) (A.unsafe_get !b_src i);
              A.unsafe_set u_lon (2 * i) (A.unsafe_get !b_slon i);
              A.unsafe_set u_lat (2 * i) (A.unsafe_get !b_slat i);
              A.unsafe_set u_node ((2 * i) + 1) (A.unsafe_get !b_dst i);
              A.unsafe_set u_lon ((2 * i) + 1) (A.unsafe_get !b_dlon i);
              A.unsafe_set u_lat ((2 * i) + 1) (A.unsafe_get !b_dlat i)
            done;
            (* Free per-edge coordinate arrays now that endpoints hold them. *)
            ignore (B.try_destroy !b_slon);
            ignore (B.try_destroy !b_slat);
            ignore (B.try_destroy !b_dlon);
            ignore (B.try_destroy !b_dlat);
            b_slon := B.create B.int32 0;
            b_slat := B.create B.int32 0;
            b_dlon := B.create B.int32 0;
            b_dlat := B.create B.int32 0;
            sort_bridge_nodes u_node u_lon u_lat total_ep;
            let nn = ref 0 in
            for i = 0 to total_ep - 1 do
              let id = A.unsafe_get u_node i in
              if !nn = 0 || not (Int64.equal id (A.unsafe_get u_node (!nn - 1)))
              then begin
                A.unsafe_set u_node !nn id;
                A.unsafe_set u_lon !nn (A.unsafe_get u_lon i);
                A.unsafe_set u_lat !nn (A.unsafe_get u_lat i);
                incr nn
              end
            done;
            let nn = !nn in
            let min_node = A.unsafe_get u_node 0
            and max_node = A.unsafe_get u_node (nn - 1) in
            let on_ground = Bytes.make ((nn + 7) / 8) '\000' in
            edges E.(Ways.slope <> int bridge)
            |> Q.select [ Raw_edges.source_node; Raw_edges.target_node ]
            |> Q.iter_rows (fun r ->
                let see node =
                  let n64 = Int64.of_int node in
                  if
                    Int64.compare n64 min_node >= 0
                    && Int64.compare n64 max_node <= 0
                  then
                    let idx = find_node_i64 u_node nn n64 in
                    if idx >= 0 then bit_set on_ground idx
                in
                see (Row.get r Raw_edges.source_node);
                see (Row.get r Raw_edges.target_node));
            let src_idx = B.create B.int32 n_edges in
            let dst_idx = B.create B.int32 n_edges in
            let deg = B.create B.int32 nn in
            B.unsafe_zero_i32 deg 0 nn;
            Fun.protect
              ~finally:(fun () ->
                ignore (B.try_destroy src_idx);
                ignore (B.try_destroy dst_idx);
                ignore (B.try_destroy deg))
              (fun () ->
                for i = 0 to n_edges - 1 do
                  let su = find_node_i64 u_node nn (A.unsafe_get !b_src i)
                  and dv = find_node_i64 u_node nn (A.unsafe_get !b_dst i) in
                  A.unsafe_set src_idx i (Int32.of_int su);
                  A.unsafe_set dst_idx i (Int32.of_int dv);
                  if su <> dv then begin
                    A.unsafe_set deg su (Int32.succ (A.unsafe_get deg su));
                    A.unsafe_set deg dv (Int32.succ (A.unsafe_get deg dv))
                  end
                done;
                (* Only bridge nodes that are on_ground AND have degree >= 2
                   need an exact same-way pass-through check. *)
                let passes = Bytes.make ((nn + 7) / 8) '\000' in
                let multi_ways = Int_tbl.create 64 in
                let record_way u w =
                  if
                    Int32.to_int (A.unsafe_get deg u) >= 2
                    && bit_get on_ground u
                  then
                    match Int_tbl.find_opt multi_ways u with
                    | None -> Int_tbl.replace multi_ways u [ w ]
                    | Some ws ->
                        if List.exists (Int64.equal w) ws then bit_set passes u
                        else Int_tbl.replace multi_ways u (w :: ws)
                in
                for i = 0 to n_edges - 1 do
                  let su = Int32.to_int (A.unsafe_get src_idx i)
                  and dv = Int32.to_int (A.unsafe_get dst_idx i) in
                  if su <> dv then begin
                    let w = A.unsafe_get !b_way i in
                    record_way su w;
                    record_way dv w
                  end
                done;
                Int_tbl.clear multi_ways;
                let[@inline] is_inside u =
                  (not (bit_get on_ground u)) || bit_get passes u
                in
                let anchor_bits = Bytes.make ((nn + 7) / 8) '\000' in
                let kept_bridges = ref [] in
                for i = 0 to n_edges - 1 do
                  let su = Int32.to_int (A.unsafe_get src_idx i)
                  and dv = Int32.to_int (A.unsafe_get dst_idx i) in
                  if su <> dv then begin
                    let si = is_inside su and di = is_inside dv in
                    if si || di then begin
                      if not si then bit_set anchor_bits su;
                      if not di then bit_set anchor_bits dv;
                      kept_bridges :=
                        {
                          Slope.way = Int64.to_int (A.unsafe_get !b_way i);
                          source = Int64.to_int (A.unsafe_get !b_src i);
                          target = Int64.to_int (A.unsafe_get !b_dst i);
                          length_dm = Int32.to_int (A.unsafe_get !b_len i);
                        }
                        :: !kept_bridges
                    end
                  end
                done;
                if List.is_empty !kept_bridges then Int_tbl.create 0
                else begin
                  (* Evaluate DEM heights for ground anchors sorted by DEM tile,
                     in parallel across domains. *)
                  let n_anchors = ref 0 in
                  for u = 0 to nn - 1 do
                    if bit_get anchor_bits u then incr n_anchors
                  done;
                  let anchors = Array.make !n_anchors (0, 0) in
                  let ai = ref 0 in
                  for u = 0 to nn - 1 do
                    if bit_get anchor_bits u then begin
                      let lon = Int32.to_int (A.unsafe_get u_lon u)
                      and lat = Int32.to_int (A.unsafe_get u_lat u) in
                      anchors.(!ai) <- (dem_tile_key ~lon ~lat, u);
                      incr ai
                    end
                  done;
                  Array.sort (fun (ka, _) (kb, _) -> Int.compare ka kb) anchors;
                  let anchor_h = Float.Array.make !n_anchors nan in
                  let na = !n_anchors in
                  let nd = Engine_pool.Pool.domains () in
                  if nd > 1 && na >= 256 then begin
                    let nt = min na (max 1 (4 * nd)) in
                    Engine_pool.Pool.iter ~n:nt (fun t ->
                        let lo = t * na / nt and hi = (t + 1) * na / nt in
                        let height = heights () in
                        for k = lo to hi - 1 do
                          let _, u = anchors.(k) in
                          let lon = Int32.to_int (A.unsafe_get u_lon u)
                          and lat = Int32.to_int (A.unsafe_get u_lat u) in
                          Float.Array.unsafe_set anchor_h k (height ~lon ~lat)
                        done)
                  end
                  else begin
                    let height = heights () in
                    for k = 0 to na - 1 do
                      let _, u = anchors.(k) in
                      let lon = Int32.to_int (A.unsafe_get u_lon u)
                      and lat = Int32.to_int (A.unsafe_get u_lat u) in
                      Float.Array.unsafe_set anchor_h k (height ~lon ~lat)
                    done
                  end;
                  let ground_tbl = Int_tbl.create (max 16 na) in
                  for k = 0 to na - 1 do
                    let _, u = anchors.(k) in
                    Int_tbl.replace ground_tbl
                      (Int64.to_int (A.unsafe_get u_node u))
                      (Float.Array.unsafe_get anchor_h k)
                  done;
                  let inside = Int_tbl.create 64 in
                  Slope.between_ends !kept_bridges
                    ~on_ground:(Int_tbl.mem ground_tbl) ~ground:(fun node ->
                      Int_tbl.find ground_tbl node)
                  |> List.iter (fun (node, h) -> Int_tbl.replace inside node h);
                  inside
                end))
      end)

module Sloped = struct
  let def = Table.define "sloped"
  let time = List.map (fun (p, d) -> ((p, d), Table.int def (time_name p d)))

  let times =
    time
      [
        (Profile.bicycle, Profile.Forward);
        (Profile.bicycle, Profile.Backward);
        (Profile.foot, Profile.Forward);
        (Profile.foot, Profile.Backward);
      ]
end

(* Pack (way_slope: 2 bits, 4 speeds: 12 bits each) into a single int column
   (50 bits total) to avoid carrying 5 separate columns through the 500M-row sort. *)
let pack_slope_meta slope s0 s1 s2 s3 =
  slope land 3
  lor ((s0 land 0xfff) lsl 2)
  lor ((s1 land 0xfff) lsl 14)
  lor ((s2 land 0xfff) lsl 26)
  lor ((s3 land 0xfff) lsl 38)

(* Replaces the times of the edges by bicycle and on foot. The edges come in the order of
   their sources, so that neighbours read the same tiles. *)
let with_slopes ~(heights : heights) ~inside q =
  let int name = col ~ty:Type.int name in
  let source_node = int "source_node" and target_node = int "target_node" in
  let length_dm = int "length_dm" and slope_meta = int "slope_meta" in
  let lons = col ~ty:Type.(list int) "lons"
  and lats = col ~ty:Type.(list int) "lats" in
  let columns =
    List.mapi
      (fun idx (((p : Profile.t), d), out) ->
        let is_foot = String.equal p.name Profile.foot.name in
        let backward =
          match d with Profile.Forward -> false | Profile.Backward -> true
        in
        let shift = 2 + (12 * idx) in
        (is_foot, backward, int (time_name p d), shift, out))
      Sloped.times
  in
  let reader_key = Domain.DLS.new_key heights in
  q
  |> Q.flat_map_batch "slopes" Sloped.def
       (Exprs.of_list
          ([
             E.Any source_node;
             E.Any target_node;
             E.Any length_dm;
             E.Any slope_meta;
             E.Any lons;
             E.Any lats;
           ]
          @ List.map (fun (_, _, time, _, _) -> E.Any time) columns))
       (fun b out ->
         let ints c = Slice.Int.of_slice (Batch.column b c) in
         let sources = ints source_node
         and targets = ints target_node
         and lengths = ints length_dm
         and metas = ints slope_meta in
         let lons = Batch.column b lons and lats = Batch.column b lats in
         let cols =
           Array.of_list
             (List.map
                (fun (is_foot, backward, time, shift, out) ->
                  (is_foot, backward, ints time, shift, out))
                columns)
         in
         let n_cols = Array.length cols in
         let height = Domain.DLS.get reader_key in
         fun row ->
           let o = Rows.record out in
           let open_ = ref false in
           let idx = ref 0 in
           while (not !open_) && !idx < n_cols do
             let _, _, time, _, _ = Array.unsafe_get cols !idx in
             if not (Slice.Int.is_null time row) then open_ := true
             else incr idx
           done;
           if !open_ then begin
             let meta = Slice.Int.get metas row in
             let kind = Slope.kind_of_code (meta land 3) in
             let length_dm = Slice.Int.get lengths row in
             if
               (match kind with Profile.Level -> true | _ -> false)
               || length_dm = 0
             then
               for j = 0 to n_cols - 1 do
                 let _, _, time, _, out_c = Array.unsafe_get cols j in
                 if not (Slice.Int.is_null time row) then
                   Record.set_int o out_c (Slice.Int.get time row)
               done
             else begin
               let lons = Slice.get_int_array lons row
               and lats = Slice.get_int_array lats row in
               let vertex node i =
                 match Int_tbl.find_opt inside node with
                 | Some h -> h
                 | None -> height ~lon:lons.(i) ~lat:lats.(i)
               in
               let profile =
                 Slope.profile_of_edge ~height kind ~length_dm ~lons ~lats
                   ~source:(vertex (Slice.Int.get sources row) 0)
                   ~target:
                     (vertex
                        (Slice.Int.get targets row)
                        (Array.length lons - 1))
               in
               for j = 0 to n_cols - 1 do
                 let is_foot, backward, time, shift, out_c =
                   Array.unsafe_get cols j
                 in
                 if not (Slice.Int.is_null time row) then
                   let speed = (meta lsr shift) land 0xfff in
                   let t = Slice.Int.get time row in
                   let t' =
                     if is_foot then
                       Slope.foot_time_ds_of_profile ~backward ~speed ~time:t
                         profile
                     else
                       Slope.bicycle_time_ds_of_profile ~backward ~speed ~time:t
                         profile
                   in
                   Record.set_int o out_c t'
               done
             end
           end;
           Rows.commit out)

(* ---- Edges ---- *)

(* The shapes are lists, that no lookup may carry: [raw_edges] is joined with the ways and
   the vertices on its other columns only, so that its shapes are never partitioned nor
   spilled there. Those of [shapes], the same edges in a table, are then attached by a merge
   join on their order, [(way, edge_ord)]; without it, those of [raw_edges] are kept
   along. The scans of the vertices are bare for the projections to reach them: they are
   then partitioned from the disk, without a copy. *)
let edges_of_raw ?heights ?shapes ~ways ~vertices raw_edges =
  let lons, lats =
    match shapes with
    | None -> (Raw_edges.lons, Raw_edges.lats)
    | Some _ ->
        ( col ~ty:Type.(list int) "geom.lons",
          col ~ty:Type.(list int) "geom.lats" )
  in
  let edge_blocked = col ~ty:Type.int "edge_blocked" in
  (* The delays at the end of the edge where the travel arrives: its lights and signs, and
     the busier road that it meets there. *)
  let crossing d =
    let side = match d with Profile.Forward -> "target" | _ -> "source" in
    E.func2 "crossing_ds" Type.int Type.int Type.int
      (fun traffic crossing -> Delay.crossing_ds ~traffic ~crossing)
      Raw_edges.traffic
      (col (side ^ ".crossing"))
  in
  (* The lights and signs passed, but for those of the junction where it starts. *)
  let controls (all, near_start) d =
    let start, own =
      match d with
      | Profile.Forward -> ("source", Raw_edges.approach_source)
      | Profile.Backward -> ("target", Raw_edges.approach_target)
    in
    E.func "controls_ds" Type.int
      [
        (Type.int, all);
        (Type.int, near_start);
        (Type.int, col (start ^ ".approaches"));
        (Type.bool, own);
      ]
      (fun all near_start approaches own ->
        Delay.total { all; near_start } ~approaches ~own)
  in
  (* The light passed just before is that of the crossing. *)
  let bicycle_crossing d =
    let lit =
      match d with
      | Profile.Forward -> Raw_edges.lit_forward
      | Profile.Backward -> Raw_edges.lit_backward
    in
    E.(if_ lit ~then_:(int 0) ~else_:(crossing d))
  in
  let delay (p : Profile.t) d =
    match (p.name, d) with
    | "car", Profile.Forward -> controls Raw_edges.car_forward d
    | "car", Profile.Backward -> controls Raw_edges.car_backward d
    | "bicycle", d ->
        let travel =
          match d with
          | Profile.Forward -> Raw_edges.bicycle_forward
          | Profile.Backward -> Raw_edges.bicycle_backward
        in
        E.(controls travel d + bicycle_crossing d)
    | _ -> crossing d
  in
  let travel_time_raw (p : Profile.t) d =
    let blocked = col ~ty:Type.bool (p.name ^ "_e_blocked") in
    let time =
      E.func "time_ds" Type.int
        [
          (Type.int, Raw_edges.length_dm);
          (Type.int, Ways.speed p d);
          (Type.int, delay p d);
        ]
        (fun length speed delay ->
          Profile.time_ds ~length_dm:length ~speed + delay)
    in
    E.(if_ blocked ~then_:(null Type.int) ~else_:time) |> as_ (time_name p d)
  in
  let add_profile_blocked q =
    List.fold_left
      (fun q (pi, (p : Profile.t)) ->
        let expr =
          match pi with
          | 0 -> E.(edge_blocked mod int 2 <> int 0)
          | 2 -> E.(edge_blocked >= int 4)
          | _ -> E.(edge_blocked / int (1 lsl pi) mod int 2 <> int 0)
        in
        Q.with_column (p.name ^ "_e_blocked") expr q)
      q
      (List.mapi (fun i p -> (i, p)) Profile.all)
  in
  let int name = col ~ty:Type.int name in
  let delay_name d = "bicycle_" ^ dir_name d ^ "_delay"
  and crossing_name d = "bicycle_" ^ dir_name d ^ "_crossing"
  and stress_name d = "stress_" ^ dir_name d in
  (* The costs, given the travel times. *)
  let costs ~time q =
    let cost (m : Profile.metric) d =
      let time = time m.profile d in
      (if m.aversion = 0 then time
       else
         E.func "cost_ds" Type.int
           [
             (Type.int, time);
             (Type.int, int (delay_name d));
             (Type.int, int (crossing_name d));
             (Type.int, int (stress_name d));
           ]
           (fun time delay crossing stress ->
             Profile.cost_ds ~aversion:m.aversion ~stress ~delay ~crossing time))
      |> as_ (m.metric ^ "_" ^ dir_name d ^ "_ds")
    in
    q
    |> Q.select
         (Exprs.of_list
            ([
               E.Any (int "source");
               E.Any (int "target");
               E.Any (int "way");
               E.Any (int "piece");
               E.Any (int "source_node");
               E.Any (int "target_node");
               E.Any (int "length_dm");
             ]
            @ List.concat_map
                (fun m -> both_directions (fun d -> E.Any (cost m d)))
                Profile.metrics
            @ [ E.Any (col "lons"); E.Any (col "lats") ]))
  in
  let time p d = int (time_name p d) in
  (* What the slopes need, packed into a single int column through the sort. *)
  let speed_or_zero p d =
    let s = Ways.speed p d in
    E.(if_ (is_null s) ~then_:(int 0) ~else_:s)
  in
  let for_slopes =
    if Option.is_none heights then []
    else
      [
        E.Any
          (E.func "pack_slope_meta" Type.int
             [
               (Type.int, Ways.slope);
               (Type.int, speed_or_zero Profile.bicycle Profile.Forward);
               (Type.int, speed_or_zero Profile.bicycle Profile.Backward);
               (Type.int, speed_or_zero Profile.foot Profile.Forward);
               (Type.int, speed_or_zero Profile.foot Profile.Backward);
             ]
             pack_slope_meta
          |> as_ "slope_meta");
      ]
  in
  let joined =
    raw_edges
    |> Q.join
         ~on:[ (Raw_edges.way, Ways.way) ]
         (Q.scan ways
         |> Q.select
              (Exprs.of_list
                 (E.Any Ways.way :: E.Any Ways.slope
                 :: E.Any (Ways.stress Forward)
                 :: E.Any (Ways.stress Backward)
                 :: List.concat_map
                      (fun p ->
                        both_directions (fun d -> E.Any (Ways.speed p d)))
                      Profile.all)))
    |> Q.join
         ~on:[ (Raw_edges.source_node, Vertices.node) ]
         (Q.scan vertices |> Q.alias "source")
    |> Q.join
         ~on:[ (Raw_edges.target_node, Vertices.node) ]
         (Q.scan vertices |> Q.alias "target")
    |> (match shapes with
      | None -> Fun.id
      | Some shapes ->
          Q.join
            ~on:
              [
                (Raw_edges.way, Raw_edges.way);
                (Raw_edges.edge_ord, Raw_edges.edge_ord);
              ]
            (Q.scan shapes |> Q.alias "geom"))
    |> Q.with_column "edge_blocked"
         (E.func2 "edge_blocked" Type.int Type.int Type.int
            (fun a b -> ((a lor b) lsr 2) land 7)
            Raw_edges.src_flags Raw_edges.dst_flags)
    |> add_profile_blocked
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
                  both_directions (fun d -> E.Any (travel_time_raw p d)))
                Profile.all
            @ List.concat_map
                (fun d ->
                  [
                    E.Any (delay Profile.bicycle d |> as_ (delay_name d));
                    E.Any (bicycle_crossing d |> as_ (crossing_name d));
                    E.Any (Ways.stress d |> as_ (stress_name d));
                  ])
                [ Profile.Forward; Profile.Backward ]
            @ [ E.Any (lons |> as_ "lons"); E.Any (lats |> as_ "lats") ]
            @ for_slopes))
  in
  match heights with
  | None ->
      joined |> costs ~time
      |> Q.order_by [ col "source"; Raw_edges.way; Raw_edges.piece ]
  | Some heights ->
      let inside = bridge_heights ~heights ~ways raw_edges in
      joined
      |> Q.order_by [ col "source"; Raw_edges.way; Raw_edges.piece ]
      |> with_slopes ~heights ~inside
      |> costs ~time:(fun p d ->
          match
            List.find_opt
              (fun ((p', d'), _) ->
                String.equal (time_name p' d') (time_name p d))
              Sloped.times
          with
          | Some (_, c) -> c
          | None -> time p d)

let vertices ~ways ~points = vertices_of_raw (raw_edges_of_points ~ways ~points)

let edges ?heights ~ways ~points ~vertices () =
  let raw = raw_edges_of_points ~ways ~points in
  match heights with
  | None -> edges_of_raw ~ways ~vertices raw
  | Some _ ->
      let tbl = Q.to_table ~def:Raw_edges.def raw in
      edges_of_raw ?heights ~ways ~vertices (Q.scan tbl)

(* ---- Turn restrictions ---- *)

module Restriction_out = struct
  let def = Table.define "restriction_out"
  let ways = Table.list def Type.int "ways"
  let pieces = Table.list def Type.int "pieces"
  let reversed = Table.list def Type.int "reversed"
end

(* Packed restriction kind: bit 0 = only, bit 1 = u_turn. *)
let restriction_kind =
  let read = slot_reader Restriction.tag_keys in
  Agg.udf "kind" Type.int [ Rel_tags.key; Rel_tags.value ] (fun g out ->
      let kind =
        read ~keys:(Group.column g Rel_tags.key)
          ~values:(Group.column g Rel_tags.value) (fun slots ->
            Restriction.kind_of_tags (fun key ->
                Option.bind
                  (Array.find_index (String.equal key) Restriction.tag_keys)
                  (Array.get slots)))
      in
      match kind with
      | Some { only; u_turn } ->
          Builder.add out (Bool.to_int only + (2 * Bool.to_int u_turn))
      | None -> Builder.add_null out)

(* The members of the restrictions, whose edges only are held in memory. *)
let restriction_members base =
  let role =
    E.func2 "restriction_role" Type.string Type.string Type.int
      (fun member_type role ->
        match Restriction.role_of ~member_type ~role with
        | Some From -> 0
        | Some To -> 1
        | Some Via_way -> 2
        | Some Via_node -> 3
        | None -> -1)
      Rel_members.member_type Rel_members.role
  in
  Q.scan base.rel_members
  |> Q.join
       ~on:[ (Rel_members.rel, Rel_tags.rel) ]
       (Q.scan base.rel_tags
       |> Q.filter
            (E.func1 "restriction_key" Type.string Type.bool
               (is_one_of Restriction.tag_keys)
               Rel_tags.key)
       |> Q.group_by [ Rel_tags.rel ] [ restriction_kind ]
       |> Q.filter E.(not (is_null (col ~ty:Type.int "kind"))))
  |> Q.select
       [
         Rel_members.rel;
         Rel_members.seq;
         Rel_members.member;
         col ~ty:Type.int "kind";
         role |> as_ "code";
       ]
  |> Q.filter E.(col "code" >= int 0)

let restrictions base ~edges =
  let col_int name = col ~ty:Type.int name
  and ints name = col ~ty:Type.(list int) name in
  let members = restriction_members base in
  let ways = members |> Q.filter E.(col_int "code" < int 3) in
  let car_metric =
    List.find
      (fun (m : Profile.metric) -> String.equal m.metric Profile.car.name)
      Profile.metrics
  in
  let open_ d = E.(to_int (not (is_null (Edges.cost car_metric d)))) in
  let edges =
    Q.scan edges
    |> Q.semi_join ~on:[ (Edges.way, Rel_members.member) ] ways
    |> Q.select
         [
           Edges.way;
           Edges.piece;
           Edges.source_node;
           Edges.target_node;
           open_ Forward |> as_ "forward";
           open_ Backward |> as_ "backward";
         ]
  in
  let edges_of =
    ways
    |> Q.group_by [ Rel_members.rel; Rel_members.member ] []
    |> Q.join ~on:[ (Rel_members.member, Edges.way) ] edges
    |> Q.order_by [ Rel_members.rel; Edges.way; Edges.piece ]
    |> Q.group_by [ Rel_members.rel ]
         [
           Agg.list Edges.way |> as_ "way";
           Agg.list Edges.piece |> as_ "piece";
           Agg.list Edges.source_node |> as_ "source";
           Agg.list Edges.target_node |> as_ "target";
           Agg.list (col_int "forward") |> as_ "open_forward";
           Agg.list (col_int "backward") |> as_ "open_backward";
         ]
  in
  let kind = col ~ty:Type.int "kind" in
  members
  |> Q.order_by [ Rel_members.rel; Rel_members.seq ]
  |> Q.group_by [ Rel_members.rel ]
       [
         Agg.first kind |> as_ "kind";
         Agg.list (col_int "code") |> as_ "codes";
         Agg.list Rel_members.member |> as_ "members";
       ]
  |> Q.join
       ~on:[ (Rel_members.rel, Rel_members.rel) ]
       (edges_of |> Q.alias "edges")
  |> Q.flat_map ~ordinal:"number" "restriction_sequences" Restriction_out.def
       [
         kind;
         ints "codes";
         ints "members";
         ints "way";
         ints "piece";
         ints "source";
         ints "target";
         ints "open_forward";
         ints "open_backward";
       ]
       (fun row out ->
         let get name = Row.get_int_array row (ints name) in
         let u_turn = Row.get row kind >= 2 in
         let role = function
           | 0 -> Restriction.From
           | 1 -> To
           | 2 -> Via_way
           | _ -> Via_node
         in
         let members =
           List.map2
             (fun code id -> (role code, id))
             (Row.get row (ints "codes"))
             (Row.get row (ints "members"))
         in
         let ways = get "way"
         and pieces = get "piece"
         and sources = get "source"
         and targets = get "target"
         and forward = get "open_forward"
         and backward = get "open_backward" in
         let edges =
           List.init (Array.length ways) (fun i ->
               {
                 Restriction.way = ways.(i);
                 piece = pieces.(i);
                 source = sources.(i);
                 target = targets.(i);
                 forward = forward.(i) = 1;
                 backward = backward.(i) = 1;
               })
         in
         Restriction.sequences ~u_turn ~members ~edges
         |> List.iter (fun steps ->
             Rows.add out (fun r ->
                 let set column f =
                   Record.set r column
                     (List.map (fun (s : Restriction.step) -> f s) steps)
                 in
                 set Restriction_out.ways (fun s -> s.edge.way);
                 set Restriction_out.pieces (fun s -> s.edge.piece);
                 set Restriction_out.reversed (fun s -> Bool.to_int s.reversed))))
  |> Q.select
       [
         Rel_members.rel |> as_ "relation";
         col "number";
         E.(kind mod int 2 <> int 0) |> as_ "only";
         Restriction_out.ways;
         Restriction_out.pieces;
         Restriction_out.reversed;
       ]
  |> Q.order_by [ col "relation"; col "number" ]

(* ---- All of it ---- *)

type result = {
  ways : Table.t;
  points : Table.t;
  vertices : Table.t;
  edges : Table.t;
  restrictions : Table.t;
}

let store_restrictions ~stage (store : store) q =
  stage "restrictions" (fun () ->
      store ~path:Restrictions.path Restrictions.def q)

let run ?(stage = fun _ f -> f ()) ?heights (store : store) base =
  let ways =
    stage "ways" (fun () -> store ~path:Ways.path Ways.def (ways base))
  in
  let points =
    stage "points" (fun () ->
        store ~path:Points.path Points.def (points base ~ways))
  in
  let vertices =
    stage "vertices" (fun () ->
        store ~path:Vertices.path Vertices.def (vertices ~ways ~points))
  in
  let edges =
    stage "edges" (fun () ->
        store ~path:Edges.path Edges.def
          (edges ?heights ~ways ~points ~vertices ()))
  in
  let restrictions =
    store_restrictions ~stage store (restrictions base ~edges)
  in
  { ways; points; vertices; edges; restrictions }

type compact_result = {
  ways : Table.t;
  vertices : Table.t;
  edges : Table.t;
  restrictions : Table.t;
}

let run_compact ?(stage = fun _ f -> f ()) ?explain ?(drop = ignore) ?heights
    (store : store) base =
  let show name q = Option.iter (fun f -> f name q) explain in
  let ways_q = ways base in
  let ways = stage "ways" (fun () -> store ~path:Ways.path Ways.def ways_q) in
  show "ways" ways_q;
  let raw_edges_q = raw_edges_query base ~ways in
  let raw_edges =
    stage "raw_edges" (fun () ->
        store ~path:Raw_edges.path Raw_edges.def raw_edges_q)
  in
  show "raw_edges" raw_edges_q;
  Fun.protect
    ~finally:(fun () ->
      Table.release raw_edges;
      drop Raw_edges.path)
    (fun () ->
      let vertices_q = vertices_of_raw (Q.scan raw_edges) in
      let vertices =
        stage "vertices" (fun () ->
            store ~path:Vertices.path Vertices.def vertices_q)
      in
      show "vertices" vertices_q;
      (* Its slopes read the bridges at once: within the stage. *)
      let edges_q =
        lazy
          (edges_of_raw ?heights ~shapes:raw_edges ~ways ~vertices
             (Q.scan raw_edges))
      in
      let edges =
        stage "edges" (fun () ->
            store ~path:Edges.path Edges.def (Lazy.force edges_q))
      in
      show "edges" (Lazy.force edges_q);
      (ways, vertices, edges))
  |> fun (ways, vertices, edges) ->
  let restrictions_q = restrictions base ~edges in
  let restrictions = store_restrictions ~stage store restrictions_q in
  show "restrictions" restrictions_q;
  { ways; vertices; edges; restrictions }
