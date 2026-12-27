open Engine
open Osm_base
open Feature_tables

type base = {
  nodes : Table.t;
  node_tags : Table.t;
  way_nodes : Table.t;
  way_tags : Table.t;
  rel_members : Table.t;
  rel_tags : Table.t;
}

let base_of_db db =
  {
    nodes = Nodes.table db;
    node_tags = Node_tags.table db;
    way_nodes = Way_nodes.table db;
    way_tags = Way_tags.table db;
    rel_members = Rel_members.table db;
    rel_tags = Rel_tags.table db;
  }

type store = path:string -> Table.def -> Q.t -> Table.t

let intermediate_paths =
  Feature_tables.
    [
      Way_endpoints.path;
      Way_shapes.path;
      Ways.path;
      Relations.path;
      Areas.path;
      Absorbed.path;
      Sea_cells.path;
    ]

let feature_paths =
  Feature_tables.
    [ Points.path; Lines.path; Polygons.path; Coastlines.path; Sea.path ]

let in_db ?row_group_size db ~path def q =
  let row_group_size =
    if List.exists (String.equal path) feature_paths then row_group_size
    else None
  in
  Db.materialize ?row_group_size db path (Q.bind def q);
  Db.table db path ~def

let in_memory ~path:_ def q = Q.to_table ~def q

(* ---- Tags ---- *)

(* The stored tags of each element as two lists in key order (tag tables are sorted by
   owner, then key), and whether one of them is significant. *)
let tag_lists tags ~owner ~key ~value =
  Q.scan tags
  |> Q.filter (Rules.kept_key key)
  |> Q.group_by [ owner ]
       [
         Agg.list key |> as_ "tag_keys";
         Agg.list value |> as_ "tag_values";
         Agg.max (Rules.significant_key key) |> as_ "significant";
       ]

let with_bbox = Shapes.with_bbox

(* ---- Ways ---- *)

let way_endpoints base =
  Q.scan base.way_nodes
  |> Q.group_by [ Way_nodes.way ]
       [
         Agg.first Way_nodes.node |> as_ "first_node";
         Agg.last Way_nodes.node |> as_ "last_node";
       ]

let way_shapes base ~endpoints =
  (* Keep only [way], [lon], [lat] out of the partitioned node lookup join: both
     [way_nodes.node] and [nodes.id] are pruned before writing join scratch, and
     [first_node]/[last_node] are merge-joined from [endpoints] in one fused pass. *)
  Q.scan base.way_nodes
  |> Q.left_join ~on:[ (Way_nodes.node, Nodes.id) ] (Q.scan base.nodes)
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]
  |> Q.group_by [ Way_nodes.way ]
       [
         Agg.list Nodes.lon |> as_ "lons";
         Agg.list Nodes.lat |> as_ "lats";
         Agg.count |> as_ "refs";
       ]
  |> Q.join ~on:[ (Way_nodes.way, Way_endpoints.way) ] (Q.scan endpoints)
  |> Q.with_column "closed"
       E.(
         Way_endpoints.first_node = Way_endpoints.last_node
         && col "refs" >= int 4)
  (* Agg.list skips the nulls of missing nodes. *)
  |> Q.with_column "complete" E.(list_length (col "lons") = col "refs")
  |> Q.select
       [
         Way_nodes.way;
         col "lons";
         col "lats";
         Way_endpoints.first_node;
         Way_endpoints.last_node;
         col "closed";
         col "complete";
       ]

module Way_kind_out = struct
  let def = Table.define "way_kind"
  let kind = Table.string def "kind"
end

let ways base ~shapes =
  let tag_keys = col ~ty:Type.(list string) "tag_keys"
  and tag_values = col ~ty:Type.(list string) "tag_values" in
  tag_lists base.way_tags ~owner:Way_tags.way ~key:Way_tags.key
    ~value:Way_tags.value
  |> Q.filter (col "significant")
  |> Q.join ~on:[ (Way_tags.way, Way_shapes.way) ] (Q.scan shapes)
  |> Q.flat_map_batch ~at_most_one:true "way_kind" Way_kind_out.def
       [ tag_keys; tag_values; Way_shapes.closed ] (fun b out ->
         let kc = Slice.String_list_codes.of_slice (Batch.column b tag_keys) in
         let vc =
           Slice.String_list_codes.of_slice (Batch.column b tag_values)
         in
         let closed_c = Batch.column b Way_shapes.closed in
         let kind_of = Rules.compile_way_kind ~keys:kc ~values:vc in
         fun row ->
           let k = kind_of row ~closed:(Slice.get closed_c row) in
           let o = Rows.record out in
           Record.set_string o Way_kind_out.kind k;
           Rows.commit out)
  |> Q.select [ Way_tags.way; tag_keys; tag_values; Way_kind_out.kind ]

(* ---- Relations ---- *)

let area_relations base =
  Q.scan base.rel_tags
  |> Q.filter
       E.(
         Rel_tags.key = string "type"
         && (Rel_tags.value = string "multipolygon"
            || Rel_tags.value = string "boundary"))
  |> Q.select [ Rel_tags.rel ]

let members base =
  Q.scan base.rel_members
  |> Q.semi_join ~on:[ (Rel_members.rel, Rel_tags.rel) ] (area_relations base)

let way_members base =
  members base |> Q.filter E.(Rel_members.member_type = string "way")

let relation_members_ignored base =
  members base |> Q.filter E.(Rel_members.member_type = string "relation")

(* The outputs of [lift]: the columns of Relations but [rel]. *)
module Lifted = struct
  let def = Table.define "lifted"
  let tag_keys = Table.list def Type.string "tag_keys"
  let tag_values = Table.list def Type.string "tag_values"
  let old_style = Table.bool def "old_style"
end

(* The tags of a relation (Rules.lift), from its own tags and the tags of its member
   ways, one row per member way. Check [Rules.is_feature own] first so the ~99% of
   multipolygons with their own feature tags skip decoding member way tag lists. *)
let lift ~own_keys ~own_values ~role ~way_keys ~way_values =
  Agg.udf_record "lift" Lifted.def
    [ own_keys; own_values; role; way_keys; way_values ] (fun g out ->
      let column e = Group.column g e in
      let own_keys = column own_keys and own_values = column own_values in
      let own = Rules.zip (Slice.get own_keys 0) (Slice.get own_values 0) in
      let tags, lifted =
        if Rules.is_feature own then Rules.lift ~own ~outer:[]
        else
          let role = column role
          and way_keys = column way_keys
          and way_values = column way_values in
          let outer =
            List.filter_map
              (fun i ->
                match Slice.get_opt role i with
                | Some "inner" -> None
                | _ -> (
                    match
                      (Slice.get_opt way_keys i, Slice.get_opt way_values i)
                    with
                    | Some ks, Some vs -> Some (Rules.zip ks vs)
                    | _ -> Some [] (* untagged, or missing *)))
              (List.init (Group.length g) Fun.id)
          in
          Rules.lift ~own ~outer
      in
      Record.set out Lifted.tag_keys (List.map fst tags);
      Record.set out Lifted.tag_values (List.map snd tags);
      Record.set out Lifted.old_style lifted)

let relations base ~ways =
  (* Filter [rel_tags] down to area relations before grouping tags so non-area
     relations (routes, restrictions, public transport) are never grouped. *)
  let own_tags =
    Q.scan base.rel_tags
    |> Q.semi_join
         ~on:[ (Rel_tags.rel, Rel_tags.rel) ]
         (area_relations base |> Q.alias "area")
    |> Q.filter (Rules.kept_key Rel_tags.key)
    |> Q.group_by [ Rel_tags.rel ]
         [
           Agg.list Rel_tags.key |> as_ "tag_keys";
           Agg.list Rel_tags.value |> as_ "tag_values";
           Agg.max (Rules.significant_key Rel_tags.key) |> as_ "significant";
         ]
  in
  way_members base
  |> Q.order_by [ Rel_members.member ]
  |> Q.left_join ~on:[ (Rel_members.member, Ways.way) ] (Q.scan ways)
  |> Q.order_by [ Rel_members.rel; Rel_members.seq ]
  |> Q.join ~on:[ (Rel_members.rel, Rel_tags.rel) ] (own_tags |> Q.alias "own")
  |> Q.group_by [ Rel_members.rel ]
       [
         lift
           ~own_keys:(col ~ty:Type.(list string) "own.tag_keys")
           ~own_values:(col ~ty:Type.(list string) "own.tag_values")
           ~role:Rel_members.role ~way_keys:Ways.tag_keys
           ~way_values:Ways.tag_values;
       ]

(* ---- Areas ---- *)

(* Assembled relation areas (multipolygon/boundary). Way areas are streamed directly
   into {!polygons} without materialising tens of millions of coordinate lists twice.
   Sorting [way_members] by [member] turns the join against 70M+ [way_shapes] into a
   streaming merge-join instead of building a partitioned [Key_index] over every way. *)
let areas base ~shapes =
  way_members base
  |> Q.order_by [ Rel_members.member ]
  |> Q.left_join ~on:[ (Rel_members.member, Way_shapes.way) ] (Q.scan shapes)
  |> Q.order_by [ Rel_members.rel; Rel_members.seq ]
  |> Q.group_by [ Rel_members.rel ]
       [
         Shapes.assemble ~way:Rel_members.member ~role:Rel_members.role
           ~first_node:Way_shapes.first_node ~last_node:Way_shapes.last_node
           ~lons:Way_shapes.lons ~lats:Way_shapes.lats
           ~complete:Way_shapes.complete;
       ]
  |> Q.select
       [
         E.string "relation" |> as_ "osm_type";
         Rel_members.rel |> as_ "osm_id";
         col "lons";
         col "lats";
         col "rings";
         col "polygons";
         col "complete";
         col "diagnostics";
       ]

(* Member ways (other than inner) of an emitted relation (a polygon and a significant
   tag) whose significant tags are all tags of the relation. *)
let absorbed base ~ways ~relations ~areas =
  let emitted =
    Q.scan areas
    |> Q.filter
         E.(
           Areas.osm_type = string "relation"
           && list_length Areas.polygons > int 1)
    |> Q.select [ Areas.osm_id ]
  in
  way_members base
  |> Q.filter E.(Rel_members.role <> string "inner")
  |> Q.semi_join ~on:[ (Rel_members.rel, Areas.osm_id) ] emitted
  |> Q.join
       ~on:[ (Rel_members.rel, Relations.rel) ]
       (Q.scan relations
       |> Q.filter (Rules.any_significant Relations.tag_keys)
       |> Q.alias "relation")
  |> Q.order_by [ Rel_members.member ]
  |> Q.join ~on:[ (Rel_members.member, Ways.way) ] (Q.scan ways)
  |> Q.filter
       E.(
         not
           (Rules.has_independent_tags_expr Ways.tag_keys Ways.tag_values
              (col "relation.tag_keys")
              (col "relation.tag_values")))
  |> Q.select [ Ways.way ] |> Q.distinct

(* ---- Features ---- *)

let polygons ~areas ~shapes ~ways ~relations ~absorbed =
  (* Split relation and way polygons so each branch merge-joins on the single integer id
     key directly against stored tables. Way areas stream straight from [ways] + [shapes]
     through [Shapes.assemble_way] into the Hilbert sort without materialising an
     intermediate 57M-row [areas] table. *)
  let relation_polygons =
    Q.scan areas
    |> Q.filter
         E.(
           Areas.osm_type = string "relation"
           && list_length Areas.polygons > int 1)
    |> Q.join
         ~on:[ (Areas.osm_id, Relations.rel) ]
         (Q.scan relations
         |> Q.filter (Rules.any_significant Relations.tag_keys)
         |> Q.select [ Relations.rel; Relations.tag_keys; Relations.tag_values ]
         )
    |> with_bbox ~lons:Areas.lons ~lats:Areas.lats
    |> Q.select
         [
           E.string "relation" |> as_ "osm_type";
           Areas.osm_id;
           Areas.lons;
           Areas.lats;
           Areas.rings;
           Areas.polygons;
           Areas.complete;
           Areas.diagnostics;
           Relations.tag_keys;
           Relations.tag_values;
           col "min_lon";
           col "min_lat";
           col "max_lon";
           col "max_lat";
           col "hilbert";
         ]
  and way_polygons =
    Q.scan ways
    |> Q.filter E.(Ways.kind = string "area")
    |> Q.anti_join ~on:[ (Ways.way, Absorbed.way) ] (Q.scan absorbed)
    |> Q.join ~on:[ (Ways.way, Way_shapes.way) ] (Q.scan shapes)
    |> Shapes.assemble_way_polygon ~first_node:Way_shapes.first_node
         ~last_node:Way_shapes.last_node ~lons:Way_shapes.lons
         ~lats:Way_shapes.lats ~complete:Way_shapes.complete
    |> Q.select
         [
           E.string "way" |> as_ "osm_type";
           Ways.way |> as_ "osm_id";
           Shapes.Assembled_polygon.lons;
           Shapes.Assembled_polygon.lats;
           Shapes.Assembled_polygon.rings;
           Shapes.Assembled_polygon.polygons;
           Shapes.Assembled_polygon.complete;
           Shapes.Assembled_polygon.diagnostics;
           Ways.tag_keys;
           Ways.tag_values;
           Shapes.Assembled_polygon.min_lon;
           Shapes.Assembled_polygon.min_lat;
           Shapes.Assembled_polygon.max_lon;
           Shapes.Assembled_polygon.max_lat;
           Shapes.Assembled_polygon.hilbert;
         ]
  in
  Q.union [ relation_polygons; way_polygons ]
  |> Q.order_by [ col "hilbert"; col "osm_type"; col "osm_id" ]

module Line_raw = struct
  let def = Table.define "line_raw"
  let way = Table.int def "way"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
  let complete = Table.bool def "complete"
  let tag_keys = Table.list def Type.string "tag_keys"
  let tag_values = Table.list def Type.string "tag_values"
end

(* Per-domain cache for [Ways.kind] dictionary codes ("area" and "coastline"), keyed by
   integer [dict_key] so [Dict.lock] is not taken on every batch. *)
type kind_code_cache = {
  mutable kc_dict : Slice.String_codes.dict_key option;
  mutable kc_size : int;
  mutable kc_area : int;
  mutable kc_coast : int;
}

let kind_code_dls =
  Domain.DLS.new_key (fun () ->
      { kc_dict = None; kc_size = -1; kc_area = -1; kc_coast = -1 })

let lookup_kind_codes kind_c =
  let c = Domain.DLS.get kind_code_dls in
  let sz = Slice.String_codes.dict_size kind_c in
  match c.kc_dict with
  | Some d when Slice.String_codes.same_dict_key d kind_c && c.kc_size = sz ->
      (c.kc_area, c.kc_coast)
  | _ ->
      let ca = Slice.String_codes.find_code kind_c "area"
      and cc = Slice.String_codes.find_code kind_c "coastline" in
      c.kc_dict <- Some (Slice.String_codes.dict_key kind_c);
      c.kc_size <- sz;
      c.kc_area <- ca;
      c.kc_coast <- cc;
      (ca, cc)

let polygons_and_split_coast ~areas ~shapes ~ways ~relations ~absorbed ~w_coast
    ~coast_lock =
  let relation_polygons =
    Q.scan areas
    |> Q.filter
         E.(
           Areas.osm_type = string "relation"
           && list_length Areas.polygons > int 1)
    |> Q.join
         ~on:[ (Areas.osm_id, Relations.rel) ]
         (Q.scan relations
         |> Q.filter (Rules.any_significant Relations.tag_keys)
         |> Q.select [ Relations.rel; Relations.tag_keys; Relations.tag_values ]
         )
    |> with_bbox ~lons:Areas.lons ~lats:Areas.lats
    |> Q.select
         [
           E.string "relation" |> as_ "osm_type";
           Areas.osm_id;
           Areas.lons;
           Areas.lats;
           Areas.rings;
           Areas.polygons;
           Areas.complete;
           Areas.diagnostics;
           Relations.tag_keys;
           Relations.tag_values;
           col "min_lon";
           col "min_lat";
           col "max_lon";
           col "max_lat";
           col "hilbert";
         ]
  in
  let abs_flagged = Q.scan absorbed |> Q.with_column "is_abs" (E.bool true) in
  let is_abs = col ~ty:Type.bool "is_abs" in
  let way_polygons =
    Q.scan ways
    |> Q.filter E.(Ways.kind = string "area" || Ways.kind = string "coastline")
    |> Q.left_join ~on:[ (Ways.way, Absorbed.way) ] abs_flagged
    |> Q.join ~on:[ (Ways.way, Way_shapes.way) ] (Q.scan shapes)
    |> Q.flat_map_batch ~at_most_one:true "assemble_way_and_coast"
         Shapes.Assembled_polygon.def
         [
           Ways.way;
           Ways.kind;
           Ways.tag_keys;
           Ways.tag_values;
           Way_shapes.first_node;
           Way_shapes.last_node;
           Way_shapes.lons;
           Way_shapes.lats;
           Way_shapes.complete;
           is_abs;
         ] (fun b out ->
           let n = Batch.length b in
           let kind_c =
             Slice.String_codes.of_slice (Batch.column b Ways.kind)
           in
           let code_area, code_coast = lookup_kind_codes kind_c in
           let abs_v = Slice.Bool.of_slice (Batch.column b is_abs) in
           let first_v =
             Slice.Int.of_slice (Batch.column b Way_shapes.first_node)
           and last_v = Slice.Int.of_slice (Batch.column b Way_shapes.last_node)
           and lons_c = Batch.column b Way_shapes.lons
           and complete_v =
             Slice.Bool.of_slice (Batch.column b Way_shapes.complete)
           in
           let lons_v = Slice.Int_list.of_slice lons_c
           and lats_v =
             Slice.Int_list.of_slice (Batch.column b Way_shapes.lats)
           in
           let xs_buf = ref (Array.make 64 0)
           and ys_buf = ref (Array.make 64 0) in
           let ring2 = [| 0; 0 |] in
           if code_coast < 0 then (fun row ->
             if Slice.Bool.is_null abs_v row then
               Shapes.assemble_way_row ~first_v ~last_v ~lons_v ~lats_v ~lons_c
                 ~complete_v ~xs_buf ~ys_buf ~ring2 out row)
           else begin
             let coast_idx = Array.make n 0 in
             let n_coast = ref 0 in
             fun row ->
               let kc = Slice.String_codes.code kind_c row in
               if kc = code_area then
                 begin if Slice.Bool.is_null abs_v row then
                   Shapes.assemble_way_row ~first_v ~last_v ~lons_v ~lats_v
                     ~lons_c ~complete_v ~xs_buf ~ys_buf ~ring2 out row
                 end
               else if kc = code_coast then
                 begin if
                   Slice.Int_list.row_end lons_v row
                   - Slice.Int_list.row_start lons_v row
                   >= 2
                 then begin
                   Array.unsafe_set coast_idx !n_coast row;
                   incr n_coast
                 end
                 end;
               if row = n - 1 && !n_coast > 0 then begin
                 let sub = Array.sub coast_idx 0 !n_coast in
                 Mutex.protect coast_lock (fun () ->
                     Db.Writer.add_batch_rows w_coast b sub)
               end
           end)
    |> Q.select
         [
           E.string "way" |> as_ "osm_type";
           Ways.way |> as_ "osm_id";
           Shapes.Assembled_polygon.lons;
           Shapes.Assembled_polygon.lats;
           Shapes.Assembled_polygon.rings;
           Shapes.Assembled_polygon.polygons;
           Shapes.Assembled_polygon.complete;
           Shapes.Assembled_polygon.diagnostics;
           Ways.tag_keys;
           Ways.tag_values;
           Shapes.Assembled_polygon.min_lon;
           Shapes.Assembled_polygon.min_lat;
           Shapes.Assembled_polygon.max_lon;
           Shapes.Assembled_polygon.max_lat;
           Shapes.Assembled_polygon.hilbert;
         ]
  in
  Q.union [ relation_polygons; way_polygons ]
  |> Q.order_by [ col "hilbert"; col "osm_type"; col "osm_id" ]

let finish_raw_lines tbl =
  Q.scan tbl
  |> with_bbox ~lons:Line_raw.lons ~lats:Line_raw.lats
  |> Q.select
       [
         Line_raw.way |> as_ "osm_id";
         Line_raw.lons;
         Line_raw.lats;
         Line_raw.first_node;
         Line_raw.last_node;
         Line_raw.complete;
         Line_raw.tag_keys;
         Line_raw.tag_values;
         col "min_lon";
         col "min_lat";
         col "max_lon";
         col "max_lat";
         col "hilbert";
       ]
  |> Q.order_by [ col "hilbert"; col "osm_id" ]

let line_features ~shapes ways =
  ways
  |> Q.join ~on:[ (Ways.way, Way_shapes.way) ] (Q.scan shapes)
  |> Q.filter E.(list_length Way_shapes.lons >= int 2)
  |> with_bbox ~lons:Way_shapes.lons ~lats:Way_shapes.lats
  |> Q.select
       [
         Ways.way |> as_ "osm_id";
         Way_shapes.lons;
         Way_shapes.lats;
         Way_shapes.first_node;
         Way_shapes.last_node;
         Way_shapes.complete;
         Ways.tag_keys;
         Ways.tag_values;
         col "min_lon";
         col "min_lat";
         col "max_lon";
         col "max_lat";
         col "hilbert";
       ]
  |> Q.order_by [ col "hilbert"; col "osm_id" ]

let lines ~ways ~shapes ~absorbed =
  Q.scan ways
  |> Q.filter E.(Ways.kind = string "line")
  |> Q.anti_join ~on:[ (Ways.way, Absorbed.way) ] (Q.scan absorbed)
  |> line_features ~shapes

let coastlines ~ways ~shapes =
  Q.scan ways
  |> Q.filter E.(Ways.kind = string "coastline")
  |> line_features ~shapes

let points base =
  tag_lists base.node_tags ~owner:Node_tags.node ~key:Node_tags.key
    ~value:Node_tags.value
  |> Q.filter (col "significant")
  |> Q.join ~on:[ (Node_tags.node, Nodes.id) ] (Q.scan base.nodes)
  |> Q.select
       [
         (* the join key of the left side, known unique *)
         Node_tags.node |> as_ "osm_id";
         Nodes.lon;
         Nodes.lat;
         col "tag_keys";
         col "tag_values";
         Spatial.Hilbert.expr Nodes.lon Nodes.lat |> as_ "hilbert";
       ]
  |> Q.order_by [ col "hilbert"; col "osm_id" ]

(* ---- All of it ---- *)

type result = {
  way_endpoints : Table.t;
  way_shapes : Table.t;
  ways : Table.t;
  relations : Table.t;
  areas : Table.t;
  absorbed : Table.t;
  polygons : Table.t;
  lines : Table.t;
  coastlines : Table.t;
  sea_cells : Table.t;
  sea_assembly : Table.t;
  sea : Table.t;
  points : Table.t;
}

let run ?(stage = fun _ f -> f ()) ?drop ?db ?extract ?sea_cell (store : store)
    base =
  let drop_and_release path tbl =
    match drop with
    | Some f ->
        f path;
        Table.release tbl
    | None -> ()
  in
  let release_base tbl = if Option.is_some drop then Table.release tbl in
  let step name path def q = stage name (fun () -> store ~path def (q ())) in
  let endpoints =
    step "way_endpoints" Way_endpoints.path Way_endpoints.def (fun () ->
        way_endpoints base)
  in
  let shapes =
    step "way_shapes" Way_shapes.path Way_shapes.def (fun () ->
        way_shapes base ~endpoints)
  in
  release_base base.way_nodes;
  drop_and_release Way_endpoints.path endpoints;
  let ways = step "ways" Ways.path Ways.def (fun () -> ways base ~shapes) in
  release_base base.way_tags;
  let relations =
    step "relations" Relations.path Relations.def (fun () ->
        relations base ~ways)
  in
  let areas =
    step "areas" Areas.path Areas.def (fun () -> areas base ~shapes)
  in
  let absorbed =
    step "absorbed" Absorbed.path Absorbed.def (fun () ->
        absorbed base ~ways ~relations ~areas)
  in
  release_base base.rel_members;
  release_base base.rel_tags;
  let polygons, lines, coastlines =
    match db with
    | Some db ->
        let coast_raw_path = "geometry/coast_raw" in
        let w_coast =
          Db.Writer.create ~trusted_order:true
            ~unique:Exprs.[ Line_raw.way ]
            db coast_raw_path Line_raw.def
        in
        let coast_lock = Mutex.create () in
        let committed = ref false in
        let drop_raw p = if Db.mem db p then Db.drop db p in
        Fun.protect
          ~finally:(fun () ->
            if not !committed then Db.Writer.abort w_coast;
            drop_raw coast_raw_path)
          (fun () ->
            let polygons =
              step "polygons" Polygons.path Polygons.def (fun () ->
                  polygons_and_split_coast ~areas ~shapes ~ways ~relations
                    ~absorbed ~w_coast ~coast_lock)
            in
            Db.Writer.commit w_coast;
            committed := true;
            drop_and_release Areas.path areas;
            drop_and_release Relations.path relations;
            let lines =
              step "lines" Lines.path Lines.def (fun () ->
                  lines ~ways ~shapes ~absorbed)
            in
            drop_and_release Absorbed.path absorbed;
            drop_and_release Way_shapes.path shapes;
            drop_and_release Ways.path ways;
            let coast_raw = Db.table db coast_raw_path ~def:Line_raw.def in
            let coastlines =
              Fun.protect
                ~finally:(fun () ->
                  Table.release coast_raw;
                  drop_raw coast_raw_path)
                (fun () ->
                  step "coastlines" Coastlines.path Coastlines.def (fun () ->
                      finish_raw_lines coast_raw))
            in
            (polygons, lines, coastlines))
    | None ->
        let polygons =
          step "polygons" Polygons.path Polygons.def (fun () ->
              polygons ~areas ~shapes ~ways ~relations ~absorbed)
        in
        drop_and_release Areas.path areas;
        drop_and_release Relations.path relations;
        let lines =
          step "lines" Lines.path Lines.def (fun () ->
              lines ~ways ~shapes ~absorbed)
        in
        drop_and_release Absorbed.path absorbed;
        let coastlines =
          step "coastlines" Coastlines.path Coastlines.def (fun () ->
              coastlines ~ways ~shapes)
        in
        drop_and_release Way_shapes.path shapes;
        drop_and_release Ways.path ways;
        (polygons, lines, coastlines)
  in
  (* The global step of the sea runs inside the sea_cells stage (timed with it). *)
  let ends = lazy (Coast.ends ?extract ?cell:sea_cell ~coastlines ()) in
  let sea_cells =
    step "sea_cells" Sea_cells.path Sea_cells.def (fun () ->
        Coast.cells (Lazy.force ends) ~coastlines)
  in
  let sea_assembly =
    step "sea_assembly" Sea_assembly.path Sea_assembly.def (fun () ->
        Coast.assembly (Lazy.force ends) ~cells:sea_cells)
  in
  let sea =
    step "sea" Sea.path Sea.def (fun () ->
        Coast.pieces (Lazy.force ends) ~cells:sea_cells ~assembly:sea_assembly)
  in
  drop_and_release Sea_cells.path sea_cells;
  let points = step "points" Points.path Points.def (fun () -> points base) in
  release_base base.node_tags;
  release_base base.nodes;
  {
    way_endpoints = endpoints;
    way_shapes = shapes;
    ways;
    relations;
    areas;
    absorbed;
    polygons;
    lines;
    coastlines;
    sea_cells;
    sea_assembly;
    sea;
    points;
  }
