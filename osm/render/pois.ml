open Engine
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module Rules = Osm_geometry.Rules

type stats = {
  nodes : int;
  areas : int;
  unnamed : int array;
  places : int;
  labelled_areas : int;
  dropped_nodes : int;
  merged_stops : int;
  rows : int;
  per_category : (int * int * int) array;
  unnamed_parkings : int array;
}

(* Per-domain local counters for the row functions (merged once per materialize call
   to avoid global Atomic cache-line bouncing across domains). *)
let parking_sizes = [| 0.; 500.; 1000.; 2500.; 5000. |]

type local_counts = {
  mutable gen : int;
  unnamed : int array;
  mutable places : int;
  mutable labelled : int;
}

let current_gen = Atomic.make 0
let all_locals_lock = Mutex.create ()
let all_locals : local_counts list ref = ref []

let local_counts_dls =
  Domain.DLS.new_key (fun () ->
      let lc =
        { gen = -1; unnamed = Array.make 4 0; places = 0; labelled = 0 }
      in
      Mutex.protect all_locals_lock (fun () -> all_locals := lc :: !all_locals);
      lc)

let get_local_counts () =
  let lc = Domain.DLS.get local_counts_dls in
  let g = Atomic.get current_gen in
  if lc.gen <> g then begin
    lc.gen <- g;
    Array.fill lc.unnamed 0 4 0;
    lc.places <- 0;
    lc.labelled <- 0
  end;
  lc

let collect_local_counts g =
  let unnamed = Array.make 4 0 and places = ref 0 and labelled = ref 0 in
  Mutex.protect all_locals_lock (fun () ->
      List.iter
        (fun lc ->
          if lc.gen = g then begin
            for i = 0 to 3 do
              unnamed.(i) <- unnamed.(i) + lc.unnamed.(i)
            done;
            places := !places + lc.places;
            labelled := !labelled + lc.labelled
          end)
        !all_locals);
  (unnamed, !places, !labelled)

(* Not a point of interest for want of a name: counted by the group it would have. *)
let count_unnamed lc ~named tags =
  if not named then
    let c = Poi_style.classify ~named:true tags in
    if c >= 0 then
      let grp = Poi_style.categories.(c).group in
      lc.unnamed.(grp) <- lc.unnamed.(grp) + 1

let path = "render/pois"

(* One candidate: from a node or an area. *)
module Row = struct
  let def = Table.define "render_poi_row"
  let cat = Table.int def "cat"
  let tile = Table.int def "tile"
  let is_halo = Table.bool def "is_halo"
  let named = Table.bool def "named"
  let text = Table.string def "text"
  let osm_type = Table.int def "osm_type"
  let osm_id = Table.int def "osm_id"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
  let x0 = Table.int def "x0"
  let y0 = Table.int def "y0"
  let x1 = Table.int def "x1"
  let y1 = Table.int def "y1"
  let area = Table.float def "area"
end

module Step1 = struct
  let def = Table.define "render_poi_step1"
  let m_type = Table.list def Type.int "m_type"
  let m_id = Table.list def Type.int "m_id"
  let m_text = Table.list def Type.string "m_text"
  let named = Table.list def Type.bool "named"
  let text = Table.list def Type.string "text"
  let osm_type = Table.list def Type.int "osm_type"
  let osm_id = Table.list def Type.int "osm_id"
  let lon = Table.list def Type.int "lon"
  let lat = Table.list def Type.int "lat"
  let area = Table.list def Type.float "area"
end

module Kept = struct
  let def = Table.define "render_poi_kept"
  let cls = Table.list def Type.int "cls"
  let priority = Table.list def Type.int "priority"
  let min_zoom = Table.list def Type.float "min_zoom"
  let text = Table.list def Type.string "text"
  let osm_type = Table.list def Type.int "osm_type"
  let osm_id = Table.list def Type.int "osm_id"
  let lon = Table.list def Type.int "lon"
  let lat = Table.list def Type.int "lat"
end

module Geom = struct
  let def = Table.define "render_poi_geom"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end

let parking = Poi_style.index "parking"
let building_cls = Label_style.index "building"
let landuse_cls = Label_style.index "landuse"

(* 1-degree spatial tile grid (1e-7 degrees) for parallel out-of-core node-in-area dedup. *)
let tile_size = 10_000_000

let[@inline] floor_div x d =
  let q = x / d in
  if x < 0 && x mod d <> 0 then q - 1 else q

let[@inline] pack_tile tx ty = ((tx + 0x10000) lsl 17) lor (ty + 0x10000)

let set_row out ~cat ~tile ~is_halo ~named ~text ~osm_type ~osm_id ~lon ~lat
    ~box:(x0, y0, x1, y1) ~area =
  Rows.add out (fun o ->
      Record.set o Row.cat cat;
      Record.set o Row.tile tile;
      Record.set o Row.is_halo is_halo;
      Record.set o Row.named named;
      Record.set o Row.text text;
      Record.set o Row.osm_type osm_type;
      Record.set o Row.osm_id osm_id;
      Record.set o Row.lon lon;
      Record.set o Row.lat lat;
      Record.set o Row.x0 x0;
      Record.set o Row.y0 y0;
      Record.set o Row.x1 x1;
      Record.set o Row.y1 y1;
      Record.set o Row.area area)

let row_cols : Exprs.t =
  [
    Row.cat;
    Row.tile;
    Row.is_halo;
    Row.named;
    Row.text;
    Row.osm_type;
    Row.osm_id;
    Row.lon;
    Row.lat;
    Row.x0;
    Row.y0;
    Row.x1;
    Row.y1;
    Row.area;
  ]

(* The name, cleaned as a label's text ({!Label_style.text}). *)
let name_of tags = Label_style.text ~cls:(-1) tags

let nodes (t : Build.tables) =
  let module Pt = F.Points in
  Q.scan t.points
  |> Q.flat_map_batch ~at_most_one:true "poi_node" Row.def
       [ Pt.osm_id; Pt.lon; Pt.lat; Pt.tag_keys; Pt.tag_values ] (fun b ->
         let osm_id_c = Batch.column b Pt.osm_id
         and lon_c = Batch.column b Pt.lon
         and lat_c = Batch.column b Pt.lat in
         let keys_c = Batch.column b Pt.tag_keys
         and vals_c = Batch.column b Pt.tag_values in
         let kc = Slice.String_list_codes.of_slice keys_c
         and vc = Slice.String_list_codes.of_slice vals_c in
         let maybe = Poi_style.compile ~keys:kc ~values:vc in
         let lc = get_local_counts () in
         fun row out ->
           if maybe row then begin
             let tags =
               Rules.zip (Slice.get keys_c row) (Slice.get vals_c row)
             in
             let text = name_of tags in
             let named = Option.is_some text in
             let cat = Poi_style.classify ~named tags in
             if cat < 0 then count_unnamed lc ~named tags;
             (* A place node is labelled as a place already. *)
             let place =
               cat >= 0 && named
               && Option.is_some (Label_style.place_class tags)
             in
             if place then lc.places <- lc.places + 1;
             (* An unnamed parking: an area large enough only (its size unknown here). *)
             let small = cat = parking && not named in
             if small then begin
               let grp = Poi_style.categories.(cat).group in
               lc.unnamed.(grp) <- lc.unnamed.(grp) + 1
             end;
             if cat >= 0 && (not place) && not small then
               let lon = Slice.get lon_c row and lat = Slice.get lat_c row in
               let text =
                 Poi_style.label_text ~cat
                   ~name:(Option.value text ~default:"")
                   tags
               in
               let tile =
                 pack_tile (floor_div lon tile_size) (floor_div lat tile_size)
               in
               set_row out ~cat ~tile ~is_halo:false ~named ~text ~osm_type:0
                 ~osm_id:(Slice.get osm_id_c row) ~lon ~lat
                 ~box:(lon, lat, lon, lat) ~area:0.
           end)
  |> Q.select row_cols

type step2_bufs = {
  s_cls : int array;
  s_prio : int array;
  s_mz : float array;
  s_type : int array;
  s_id : int array;
  s_lon : int array;
  s_lat : int array;
}

let step2_bufs_key =
  Domain.DLS.new_key (fun () ->
      {
        s_cls = [| 0 |];
        s_prio = [| 0 |];
        s_mz = [| 0. |];
        s_type = [| 0 |];
        s_id = [| 0 |];
        s_lon = [| 0 |];
        s_lat = [| 0 |];
      })

let point_buf_key = Domain.DLS.new_key (fun () -> ([| 0 |], [| 0 |]))

let areas (t : Build.tables) =
  let emit_area ~osm_type_c ~osm_id_c ~lons_v ~lats_v ~rings_v ~polygons_v
      ~keys_c ~vals_c ~style_of ~lc row out =
    let tags = Rules.zip (Slice.get keys_c row) (Slice.get vals_c row) in
    let text = name_of tags in
    let named = Option.is_some text in
    let cat = Poi_style.classify ~named tags in
    if cat < 0 then count_unnamed lc ~named tags;
    (* A named area of water, a park or a wood has its area label. *)
    let labelled =
      cat >= 0 && named
      &&
      let sc = style_of row in
      sc >= 0
      &&
      match Label_style.area_class sc with
      | Some c -> c <> building_cls && c <> landuse_cls
      | None -> false
    in
    if labelled then lc.labelled <- lc.labelled + 1;
    if cat >= 0 && not labelled then
      match Labels.area_anchor_views lons_v lats_v rings_v polygons_v row with
      | None -> ()
      | Some (_, y, area)
        when (not named) && cat = parking
             && not (Poi_style.large_parking ~area_m2:area ~lat:y) ->
          let grp = Poi_style.categories.(cat).group in
          lc.unnamed.(grp) <- lc.unnamed.(grp) + 1
      | Some (x, y, area) ->
          let la0 = Slice.Int_list.row_start lons_v row
          and la1 = Slice.Int_list.row_end lons_v row
          and ta0 = Slice.Int_list.row_start lats_v row in
          let x0 = ref max_int
          and y0 = ref max_int
          and x1 = ref min_int
          and y1 = ref min_int in
          for i = 0 to la1 - la0 - 1 do
            let vx = Slice.Int_list.elem lons_v (la0 + i)
            and vy = Slice.Int_list.elem lats_v (ta0 + i) in
            if vx < !x0 then x0 := vx;
            if vx > !x1 then x1 := vx;
            if vy < !y0 then y0 := vy;
            if vy > !y1 then y1 := vy
          done;
          let ((bx0, by0, bx1, by1) as box) = (!x0, !y0, !x1, !y1) in
          let osm_type =
            match Slice.get osm_type_c row with "relation" -> 2 | _ -> 1
          in
          let text =
            Poi_style.label_text ~cat ~name:(Option.value text ~default:"") tags
          in
          let osm_id = Slice.get osm_id_c row in
          let tx_h = floor_div x tile_size and ty_h = floor_div y tile_size in
          set_row out ~cat ~tile:(pack_tile tx_h ty_h) ~is_halo:false ~named
            ~text ~osm_type ~osm_id ~lon:x ~lat:y ~box ~area;
          (* Emit halo copies into any neighboring 1-degree tile overlapped by
             the 30 m-grown box so node-in-area dedup stays exact across edges. *)
          let my = int_of_float (Float.ceil (30. /. 111_195. *. 1e7)) in
          let mid_lat = (by0 + by1) / 2 in
          let mx =
            int_of_float
              (Float.ceil
                 (30.
                 /. (111_195.
                    *. Float.max 0.01
                         (Float.cos
                            (float mid_lat *. 1e-7 *. Float.pi /. 180.)))
                 *. 1e7))
          in
          let gx0 = bx0 - mx
          and gx1 = bx1 + mx
          and gy0 = by0 - my
          and gy1 = by1 + my in
          let cell = 20_000 in
          let cx0 = gx0 / cell
          and cx1 = gx1 / cell
          and cy0 = gy0 / cell
          and cy1 = gy1 / cell in
          if (cx1 - cx0 + 1) * (cy1 - cy0 + 1) <= 4096 then
            let tx0 = floor_div gx0 tile_size
            and tx1 = floor_div gx1 tile_size
            and ty0 = floor_div gy0 tile_size
            and ty1 = floor_div gy1 tile_size in
            if tx0 <> tx_h || tx1 <> tx_h || ty0 <> ty_h || ty1 <> ty_h then
              for tx = tx0 to tx1 do
                for ty = ty0 to ty1 do
                  if tx <> tx_h || ty <> ty_h then
                    set_row out ~cat ~tile:(pack_tile tx ty) ~is_halo:true
                      ~named ~text ~osm_type ~osm_id ~lon:x ~lat:y ~box ~area
                done
              done
  in
  match Build.cached_polygon_classes t.polygons with
  | Some cls_ba ->
      let poly_tbl, style_col =
        Table.with_int8_column t.polygons ~name:"poi_style_cls" cls_ba
          ~decode:(fun b ->
            if b land Build.poly_flag_maybe_poi = 0 then -2
            else Build.poly_decode_style b)
          ~keep:(fun c -> c >= -1)
          ()
      in
      Q.scan poly_tbl
      |> Q.flat_map_batch "poi_area" Row.def
           [
             style_col;
             P.osm_type;
             P.osm_id;
             P.lons;
             P.lats;
             P.rings;
             P.polygons;
             P.tag_keys;
             P.tag_values;
           ] (fun b ->
             let style_c = Batch.column b style_col in
             let osm_type_c = Batch.column b P.osm_type
             and osm_id_c = Batch.column b P.osm_id in
             let lons_v = Slice.Int_list.of_slice (Batch.column b P.lons)
             and lats_v = Slice.Int_list.of_slice (Batch.column b P.lats)
             and rings_v = Slice.Int_list.of_slice (Batch.column b P.rings)
             and polygons_v =
               Slice.Int_list.of_slice (Batch.column b P.polygons)
             in
             let keys_c = Batch.column b P.tag_keys
             and vals_c = Batch.column b P.tag_values in
             let lc = get_local_counts () in
             let style_of row = Slice.get style_c row in
             fun row out ->
               emit_area ~osm_type_c ~osm_id_c ~lons_v ~lats_v ~rings_v
                 ~polygons_v ~keys_c ~vals_c ~style_of ~lc row out)
      |> Q.select row_cols
  | None ->
      Q.scan t.polygons
      |> Q.flat_map_batch "poi_area" Row.def
           [
             P.osm_type;
             P.osm_id;
             P.lons;
             P.lats;
             P.rings;
             P.polygons;
             P.tag_keys;
             P.tag_values;
           ] (fun b ->
             let osm_type_c = Batch.column b P.osm_type
             and osm_id_c = Batch.column b P.osm_id in
             let lons_v = Slice.Int_list.of_slice (Batch.column b P.lons)
             and lats_v = Slice.Int_list.of_slice (Batch.column b P.lats)
             and rings_v = Slice.Int_list.of_slice (Batch.column b P.rings)
             and polygons_v =
               Slice.Int_list.of_slice (Batch.column b P.polygons)
             in
             let keys_c = Batch.column b P.tag_keys
             and vals_c = Batch.column b P.tag_values in
             let kc = Slice.String_list_codes.of_slice keys_c
             and vc = Slice.String_list_codes.of_slice vals_c in
             let maybe = Poi_style.compile ~keys:kc ~values:vc in
             let style_of = Style.compile_classifier Area ~keys:kc ~values:vc in
             let lc = get_local_counts () in
             fun row out ->
               if maybe row then
                 emit_area ~osm_type_c ~osm_id_c ~lons_v ~lats_v ~rings_v
                   ~polygons_v ~keys_c ~vals_c ~style_of ~lc row out)
      |> Q.select row_cols

(* ---- Duplicates ---- *)

let bus_stop = Poi_style.index "bus_stop"
let tram_stop = Poi_style.index "tram_stop"

(* Metres to 1e-7 degrees: of latitude, and of longitude at a latitude. *)
let lat_units m = m /. 111_195. *. 1e7

let lon_units m lat =
  m
  /. (111_195.
     *. Float.max 0.01 (Float.cos (float lat *. 1e-7 *. Float.pi /. 180.)))
  *. 1e7

module Int_tbl = Hashtbl.Make (Int)

module Group_tbl = Hashtbl.Make (struct
  type t = int * string

  let equal (c1, s1) (c2, s2) = c1 = c2 && String.equal s1 s2
  let hash (c, s) = c * 31 lxor String.hash s
end)

let dedup ~cat ~named ~text ~osm_type ~osm_id ~lon ~lat ~box =
  let n = Array.length cat in
  let order = Array.init n Fun.id in
  Array.sort
    (fun i j ->
      let c = Int.compare osm_type.(i) osm_type.(j) in
      if c <> 0 then c else Int.compare osm_id.(i) osm_id.(j))
    order;
  (* Nodes in a grid of 0.002 degrees, per category. *)
  let cell = 20_000 in
  let key c x y =
    (((c * 0x10000) + (x / cell land 0xffff)) * 0x10000) + (y / cell land 0xffff)
  in
  let grid = Int_tbl.create 1024 in
  Array.iter
    (fun i ->
      if osm_type.(i) = 0 then begin
        let k = key cat.(i) lon.(i) lat.(i) in
        Int_tbl.replace grid k
          (i :: Option.value (Int_tbl.find_opt grid k) ~default:[])
      end)
    order;
  let dropped = Array.make n false in
  Array.iter
    (fun a ->
      if osm_type.(a) <> 0 then begin
        let x0, y0, x1, y1 = box.(a) in
        let my = int_of_float (Float.ceil (lat_units 30.)) in
        let mx = int_of_float (Float.ceil (lon_units 30. ((y0 + y1) / 2))) in
        let x0 = x0 - mx and x1 = x1 + mx and y0 = y0 - my and y1 = y1 + my in
        (* Cells of the grown box (at most a few hundred: areas of a point of interest are
           small; a huge one is scanned by its nodes' cells all the same). *)
        let cx0 = x0 / cell
        and cx1 = x1 / cell
        and cy0 = y0 / cell
        and cy1 = y1 / cell in
        if (cx1 - cx0 + 1) * (cy1 - cy0 + 1) <= 4096 then
          for cx = cx0 to cx1 do
            for cy = cy0 to cy1 do
              match
                Int_tbl.find_opt grid (key cat.(a) (cx * cell) (cy * cell))
              with
              | None -> ()
              | Some l ->
                  List.iter
                    (fun i ->
                      if
                        lon.(i) >= x0
                        && lon.(i) <= x1
                        && lat.(i) >= y0
                        && lat.(i) <= y1
                        && ((not named.(i))
                           || (not named.(a))
                           || String.equal text.(i) text.(a))
                      then dropped.(i) <- true)
                    l
            done
          done
      end)
    order;
  let dropped_nodes =
    Array.fold_left (fun n d -> if d then n + 1 else n) 0 dropped
  in
  (* Stops of one name within 100 m of a group's first stop. *)
  let groups = Group_tbl.create 1024 in
  (* (cat, text) -> groups: (first, members) list, newest first *)
  let member = Array.make n (-1) in
  let merged = ref 0 in
  Array.iter
    (fun i ->
      if
        (not dropped.(i))
        && (cat.(i) = bus_stop || cat.(i) = tram_stop)
        && named.(i)
      then begin
        let k = (cat.(i), text.(i)) in
        let gs = Option.value (Group_tbl.find_opt groups k) ~default:[] in
        let near (f, _) =
          let dy = float (lat.(i) - lat.(f)) /. lat_units 1.
          and dx = float (lon.(i) - lon.(f)) /. lon_units 1. lat.(f) in
          Float.hypot dx dy <=. 100.
        in
        (* The first group (the oldest) whose first stop is near. *)
        match List.find_opt near (List.rev gs) with
        | Some (f, _) ->
            member.(i) <- f;
            incr merged
        | None -> Group_tbl.replace groups k ((i, ()) :: gs)
      end)
    order;
  let sx = Int_tbl.create 64
  and sy = Int_tbl.create 64
  and sn = Int_tbl.create 64 in
  Array.iter
    (fun i ->
      if member.(i) >= 0 then begin
        let f = member.(i) in
        let add t v =
          Int_tbl.replace t f
            (Option.value (Int_tbl.find_opt t f) ~default:0 + v)
        in
        add sx lon.(i);
        add sy lat.(i);
        add sn 1
      end)
    order;
  let kept =
    List.filter
      (fun i -> (not dropped.(i)) && member.(i) < 0)
      (Array.to_list order)
  in
  let anchors =
    List.map
      (fun i ->
        match Int_tbl.find_opt sn i with
        | None -> (lon.(i), lat.(i))
        | Some m ->
            let mean s v =
              int_of_float
                (Float.round (float (Int_tbl.find s i + v) /. float (m + 1)))
            in
            (mean sx lon.(i), mean sy lat.(i)))
      kept
  in
  (Array.of_list kept, Array.of_list anchors, dropped_nodes, !merged)

(* ---- The table ---- *)

(* Parallel-safe stats counters accumulated once per group. *)
let counts_lock = Mutex.create ()
let cnt_nodes = ref 0
let cnt_areas = ref 0
let cnt_dropped = ref 0
let cnt_merged = ref 0
let cnt_pk = ref [||]

let reset_counts () =
  Mutex.protect counts_lock (fun () ->
      cnt_nodes := 0;
      cnt_areas := 0;
      cnt_dropped := 0;
      cnt_merged := 0;
      cnt_pk := Array.make (Array.length parking_sizes) 0)

let add_step1_counts ~nodes ~areas ~dropped ~pk =
  Mutex.protect counts_lock (fun () ->
      cnt_nodes := !cnt_nodes + nodes;
      cnt_areas := !cnt_areas + areas;
      cnt_dropped := !cnt_dropped + dropped;
      let dst = !cnt_pk in
      for k = 0 to Array.length dst - 1 do
        dst.(k) <- dst.(k) + pk.(k)
      done)

let add_merged_count m =
  if m > 0 then Mutex.protect counts_lock (fun () -> cnt_merged := !cnt_merged + m)

let step1_cols : Exprs.t =
  [
    Row.is_halo;
    Row.cat;
    Row.named;
    Row.text;
    Row.osm_type;
    Row.osm_id;
    Row.lon;
    Row.lat;
    Row.x0;
    Row.y0;
    Row.x1;
    Row.y1;
    Row.area;
  ]

let materialize ?(sort = true) db (t : Build.tables) =
  (* Stage 1: per (cat, 1-degree tile) node-in-area drop (parallel & out-of-core). *)
  let step1_udf =
    Agg.udf_record "poi_dedup_tile" Step1.def step1_cols (fun g o ->
        let n = Group.length g in
        let col c = Group.column g c in
        let ints c =
          let s = col c in
          Array.init n (Slice.get s)
        in
        let is_halo_s = col Row.is_halo in
        let is_halo = Array.init n (Slice.get is_halo_s) in
        let cat_val = Slice.get (col Row.cat) 0 in
        let osm_type = ints Row.osm_type and osm_id = ints Row.osm_id in
        let lon = ints Row.lon and lat = ints Row.lat in
        let named = Array.init n (Slice.get (col Row.named)) in
        let text = Array.init n (Slice.get (col Row.text)) in
        let area = Array.init n (Slice.get (col Row.area)) in
        let has_node = ref false and has_area = ref false in
        let n_nodes = ref 0 and n_areas = ref 0 in
        for i = 0 to n - 1 do
          if osm_type.(i) = 0 then begin
            has_node := true;
            incr n_nodes
          end
          else begin
            has_area := true;
            if not is_halo.(i) then incr n_areas
          end
        done;
        let dropped = Array.make n false in
        let dropped_nodes = ref 0 in
        if !has_node && !has_area then begin
          let x0_a = ints Row.x0
          and y0_a = ints Row.y0
          and x1_a = ints Row.x1
          and y1_a = ints Row.y1 in
          let cell = 20_000 in
          let key x y =
            (((cat_val * 0x10000) + (x / cell land 0xffff)) * 0x10000)
            + (y / cell land 0xffff)
          in
          let grid = Int_tbl.create (max 16 (!n_nodes / 2)) in
          let next_node = Array.make n (-1) in
          for i = 0 to n - 1 do
            if Array.unsafe_get osm_type i = 0 then begin
              let k = key (Array.unsafe_get lon i) (Array.unsafe_get lat i) in
              (match Int_tbl.find_opt grid k with
              | Some head ->
                  Array.unsafe_set next_node i head;
                  Int_tbl.replace grid k i
              | None -> Int_tbl.add grid k i)
            end
          done;
          for a = 0 to n - 1 do
            if Array.unsafe_get osm_type a <> 0 then begin
              let bx0 = Array.unsafe_get x0_a a
              and by0 = Array.unsafe_get y0_a a
              and bx1 = Array.unsafe_get x1_a a
              and by1 = Array.unsafe_get y1_a a in
              let my = int_of_float (Float.ceil (lat_units 30.)) in
              let mx =
                int_of_float (Float.ceil (lon_units 30. ((by0 + by1) / 2)))
              in
              let gx0 = bx0 - mx
              and gx1 = bx1 + mx
              and gy0 = by0 - my
              and gy1 = by1 + my in
              let cx0 = gx0 / cell
              and cx1 = gx1 / cell
              and cy0 = gy0 / cell
              and cy1 = gy1 / cell in
              if (cx1 - cx0 + 1) * (cy1 - cy0 + 1) <= 4096 then
                for cx = cx0 to cx1 do
                  for cy = cy0 to cy1 do
                    match
                      Int_tbl.find_opt grid (key (cx * cell) (cy * cell))
                    with
                    | None -> ()
                    | Some head ->
                        let j = ref head in
                        while !j >= 0 do
                          let i = !j in
                          if
                            (not (Array.unsafe_get dropped i))
                            && Array.unsafe_get lon i >= gx0
                            && Array.unsafe_get lon i <= gx1
                            && Array.unsafe_get lat i >= gy0
                            && Array.unsafe_get lat i <= gy1
                            && ((not (Array.unsafe_get named i))
                               || (not (Array.unsafe_get named a))
                               || String.equal (Array.unsafe_get text i)
                                    (Array.unsafe_get text a))
                          then begin
                            Array.unsafe_set dropped i true;
                            incr dropped_nodes
                          end;
                          j := Array.unsafe_get next_node i
                        done
                  done
                done
            end
          done
        end;
        let pk = Array.make (Array.length parking_sizes) 0 in
        let is_parking = cat_val = parking in
        let kept_rev = ref [] in
        for i = 0 to n - 1 do
          if (not dropped.(i)) && not is_halo.(i) then begin
            if is_parking && (not named.(i)) && osm_type.(i) <> 0 then begin
              let c = Float.cos (float lat.(i) *. 1e-7 *. Float.pi /. 180.) in
              let a = area.(i) *. c *. c in
              Array.iteri
                (fun k m -> if a >=. m then pk.(k) <- pk.(k) + 1)
                parking_sizes
            end;
            kept_rev := i :: !kept_rev
          end
        done;
        add_step1_counts ~nodes:!n_nodes ~areas:!n_areas
          ~dropped:!dropped_nodes ~pk;
        let kept = Array.of_list (List.rev !kept_rev) in
        let klen = Array.length kept in
        let is_stop_cat = cat_val = bus_stop || cat_val = tram_stop in
        Record.set_int_array o Step1.m_type
          (Array.init klen (fun k ->
               let i = Array.unsafe_get kept k in
               if is_stop_cat && Array.unsafe_get named i then -1
               else Array.unsafe_get osm_type i));
        Record.set_int_array o Step1.m_id
          (Array.init klen (fun k ->
               let i = Array.unsafe_get kept k in
               if is_stop_cat && Array.unsafe_get named i then -1
               else Array.unsafe_get osm_id i));
        Record.set o Step1.m_text
          (List.init klen (fun k ->
               let i = Array.unsafe_get kept k in
               if is_stop_cat && Array.unsafe_get named i then
                 Array.unsafe_get text i
               else ""));
        Record.set o Step1.named
          (List.init klen (fun k ->
               Array.unsafe_get named (Array.unsafe_get kept k)));
        Record.set o Step1.text
          (List.init klen (fun k ->
               Array.unsafe_get text (Array.unsafe_get kept k)));
        Record.set_int_array o Step1.osm_type
          (Array.init klen (fun k ->
               Array.unsafe_get osm_type (Array.unsafe_get kept k)));
        Record.set_int_array o Step1.osm_id
          (Array.init klen (fun k ->
               Array.unsafe_get osm_id (Array.unsafe_get kept k)));
        Record.set_int_array o Step1.lon
          (Array.init klen (fun k ->
               Array.unsafe_get lon (Array.unsafe_get kept k)));
        Record.set_int_array o Step1.lat
          (Array.init klen (fun k ->
               Array.unsafe_get lat (Array.unsafe_get kept k)));
        Record.set_float_array o Step1.area
          (Array.init klen (fun k ->
               Array.unsafe_get area (Array.unsafe_get kept k))))
  in
  let s1_cat = col ~ty:Type.int "cat"
  and s1_m_type = col ~ty:Type.int "m_type"
  and s1_m_id = col ~ty:Type.int "m_id"
  and s1_m_text = col ~ty:Type.string "m_text"
  and s1_named = col ~ty:Type.bool "named"
  and s1_text = col ~ty:Type.string "text"
  and s1_osm_type = col ~ty:Type.int "osm_type"
  and s1_osm_id = col ~ty:Type.int "osm_id"
  and s1_lon = col ~ty:Type.int "lon"
  and s1_lat = col ~ty:Type.int "lat"
  and s1_area = col ~ty:Type.float "area" in
  (* Stage 2: per (cat, text) 100 m greedy stop merge (non-stops are 1-row groups). *)
  let step2_udf =
    Agg.udf_record "poi_merge_stops" Kept.def
      [
        s1_cat;
        s1_m_type;
        s1_named;
        s1_text;
        s1_osm_type;
        s1_osm_id;
        s1_lon;
        s1_lat;
        s1_area;
      ]
      (fun g o ->
        let n = Group.length g in
        let col c = Group.column g c in
        let cat_val = Slice.get (col s1_cat) 0 in
        let grp = Poi_style.categories.(cat_val).group in
        let cls_val = Label_style.count + cat_val in
        let mz_val = Poi_style.group_zoom grp in
        let m_type_val = Slice.get (col s1_m_type) 0 in
        let named_s = col s1_named
        and text_s = col s1_text
        and osm_type_s = col s1_osm_type
        and osm_id_s = col s1_osm_id
        and lon_s = col s1_lon
        and lat_s = col s1_lat
        and area_s = col s1_area in
        let prio_of nm la ar =
          let c = Float.cos (float la *. 1e-7 *. Float.pi /. 180.) in
          Poi_style.priority ~cat:cat_val ~group:grp ~named:nm
            ~ground_m2:(ar *. c *. c)
        in
        if n = 1 then begin
          let la = Slice.get lat_s 0 in
          let p = prio_of (Slice.get named_s 0) la (Slice.get area_s 0) in
          let sb = Domain.DLS.get step2_bufs_key in
          Array.unsafe_set sb.s_cls 0 cls_val;
          Array.unsafe_set sb.s_prio 0 p;
          Array.unsafe_set sb.s_mz 0 mz_val;
          Array.unsafe_set sb.s_type 0 (Slice.get osm_type_s 0);
          Array.unsafe_set sb.s_id 0 (Slice.get osm_id_s 0);
          Array.unsafe_set sb.s_lon 0 (Slice.get lon_s 0);
          Array.unsafe_set sb.s_lat 0 la;
          Record.set_int_array o Kept.cls sb.s_cls;
          Record.set_int_array o Kept.priority sb.s_prio;
          Record.set_float_array o Kept.min_zoom sb.s_mz;
          Record.set o Kept.text [ Slice.get text_s 0 ];
          Record.set_int_array o Kept.osm_type sb.s_type;
          Record.set_int_array o Kept.osm_id sb.s_id;
          Record.set_int_array o Kept.lon sb.s_lon;
          Record.set_int_array o Kept.lat sb.s_lat
        end
        else if m_type_val >= 0 then begin
          Record.set_int_array o Kept.cls (Array.make n cls_val);
          Record.set_int_array o Kept.priority
            (Array.init n (fun i ->
                 prio_of (Slice.get named_s i) (Slice.get lat_s i)
                   (Slice.get area_s i)));
          Record.set_float_array o Kept.min_zoom (Array.make n mz_val);
          Record.set o Kept.text (List.init n (Slice.get text_s));
          Record.set_int_array o Kept.osm_type
            (Array.init n (Slice.get osm_type_s));
          Record.set_int_array o Kept.osm_id (Array.init n (Slice.get osm_id_s));
          Record.set_int_array o Kept.lon (Array.init n (Slice.get lon_s));
          Record.set_int_array o Kept.lat (Array.init n (Slice.get lat_s))
        end
        else begin
          let osm_type = Array.init n (Slice.get osm_type_s) in
          let osm_id = Array.init n (Slice.get osm_id_s) in
          let lon = Array.init n (Slice.get lon_s) in
          let lat = Array.init n (Slice.get lat_s) in
          let order = Array.init n Fun.id in
          Array.sort
            (fun i j ->
              let c = Int.compare osm_type.(i) osm_type.(j) in
              if c <> 0 then c else Int.compare osm_id.(i) osm_id.(j))
            order;
          (* Greedy 100 m clustering in ascending (osm_type, osm_id) order. *)
          let heads = ref [] in
          let sx = Array.make n 0
          and sy = Array.make n 0
          and sn = Array.make n 0 in
          let merged = ref 0 in
          for idx = 0 to n - 1 do
            let i = order.(idx) in
            let near f =
              let dy = float (lat.(i) - lat.(f)) /. lat_units 1.
              and dx = float (lon.(i) - lon.(f)) /. lon_units 1. lat.(f) in
              Float.hypot dx dy <=. 100.
            in
            match List.find_opt near (List.rev !heads) with
            | Some f ->
                sx.(f) <- sx.(f) + lon.(i);
                sy.(f) <- sy.(f) + lat.(i);
                sn.(f) <- sn.(f) + 1;
                incr merged
            | None -> heads := i :: !heads
          done;
          add_merged_count !merged;
          let kept = Array.of_list (List.rev !heads) in
          let klen = Array.length kept in
          Record.set_int_array o Kept.cls (Array.make klen cls_val);
          Record.set_int_array o Kept.priority
            (Array.map
               (fun i -> prio_of true lat.(i) (Slice.get area_s i))
               kept);
          Record.set_float_array o Kept.min_zoom (Array.make klen mz_val);
          Record.set o Kept.text
            (List.init klen (fun _ -> Slice.get text_s 0));
          Record.set_int_array o Kept.osm_type
            (Array.map (fun i -> osm_type.(i)) kept);
          Record.set_int_array o Kept.osm_id
            (Array.map (fun i -> osm_id.(i)) kept);
          Record.set_int_array o Kept.lon
            (Array.map
               (fun i ->
                 let m = sn.(i) in
                 if m = 0 then lon.(i)
                 else
                   int_of_float
                     (Float.round (float (sx.(i) + lon.(i)) /. float (m + 1))))
               kept);
          Record.set_int_array o Kept.lat
            (Array.map
               (fun i ->
                 let m = sn.(i) in
                 if m = 0 then lat.(i)
                 else
                   int_of_float
                     (Float.round (float (sy.(i) + lat.(i)) /. float (m + 1))))
               kept)
        end)
  in
  let u_lon = col ~ty:Type.int "lon" and u_lat = col ~ty:Type.int "lat" in
  let q =
    Q.union [ nodes t; areas t ]
    |> Q.group_by [ Row.cat; Row.tile ] [ step1_udf ]
    |> Q.unnest
         [
           Step1.m_type;
           Step1.m_id;
           Step1.m_text;
           Step1.named;
           Step1.text;
           Step1.osm_type;
           Step1.osm_id;
           Step1.lon;
           Step1.lat;
           Step1.area;
         ]
    |> Q.group_by [ s1_cat; s1_m_type; s1_m_id; s1_m_text ] [ step2_udf ]
    |> Q.unnest
         [
           Kept.cls;
           Kept.priority;
           Kept.min_zoom;
           Kept.text;
           Kept.osm_type;
           Kept.osm_id;
           Kept.lon;
           Kept.lat;
         ]
    |> Q.flat_map_batch ~at_most_one:true "poi_geom" Geom.def [ u_lon; u_lat ]
         (fun b ->
           let lon_c = Batch.column b u_lon and lat_c = Batch.column b u_lat in
           let lons_buf, lats_buf = Domain.DLS.get point_buf_key in
           fun row out ->
             let lon = Slice.get lon_c row and lat = Slice.get lat_c row in
             Array.unsafe_set lons_buf 0 lon;
             Array.unsafe_set lats_buf 0 lat;
             Rows.add out (fun o ->
                 Record.set_int_array o Geom.lons lons_buf;
                 Record.set_int_array o Geom.lats lats_buf;
                 Record.set o Geom.hilbert (Spatial.Hilbert.of_lon_lat lon lat)))
    |> Q.select
         [
           col ~ty:Type.int "cls";
           col ~ty:Type.int "priority";
           col ~ty:Type.float "min_zoom";
           E.float infinity |> as_ "max_zoom";
           col ~ty:Type.string "text";
           col ~ty:Type.int "osm_type";
           col ~ty:Type.int "osm_id";
           Geom.lons;
           Geom.lats;
           Geom.hilbert;
         ]
    |> Q.bind Labels.Label.def
  in
  let q =
    if sort then
      Q.order_by
        [ Labels.Label.hilbert; Labels.Label.osm_type; Labels.Label.osm_id ] q
    else q
  in
  let gen = Atomic.fetch_and_add current_gen 1 + 1 in
  reset_counts ();
  Db.materialize db path q;
  let table = Db.table db path ~def:Labels.Label.def in
  let nn, na, dropped_nodes, merged_stops, unnamed_parkings =
    Mutex.protect counts_lock (fun () ->
        (!cnt_nodes, !cnt_areas, !cnt_dropped, !cnt_merged, !cnt_pk))
  in
  let unnamed, places, labelled_areas = collect_local_counts gen in
  let per_r = Array.make Poi_style.count 0
  and per_nm = Array.make Poi_style.count 0
  and per_ar = Array.make Poi_style.count 0 in
  let module L = Labels.Label in
  Q.scan table
  |> Q.select [ L.cls; L.text; L.osm_type ]
  |> Q.iter_batches (fun b ->
      let cls = Batch.column b L.cls
      and tx = Batch.column b L.text
      and ty = Batch.column b L.osm_type in
      for i = 0 to Batch.length b - 1 do
        let c = Slice.get cls i - Label_style.count in
        per_r.(c) <- per_r.(c) + 1;
        if String.length (Slice.get tx i) > 0 then
          per_nm.(c) <- per_nm.(c) + 1;
        if Slice.get ty i <> 0 then per_ar.(c) <- per_ar.(c) + 1
      done);
  let per =
    Array.init Poi_style.count (fun c -> (per_r.(c), per_nm.(c), per_ar.(c)))
  in
  ( table,
    {
      nodes = nn;
      areas = na;
      unnamed;
      places;
      labelled_areas;
      dropped_nodes;
      merged_stops;
      rows = Table.length table;
      per_category = per;
      unnamed_parkings;
    } )
