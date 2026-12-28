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
  let detail = Table.int def "detail"
end

module Kept = struct
  let def = Table.define "render_poi_kept"
  let cls = Table.list def Type.int "cls"
  let priority = Table.list def Type.int "priority"
  let min_zoom = Table.list def Type.float "min_zoom"

  (* Of a landmark, the latest zoom it shows from ({!landmarks}). *)
  let max_zoom = Table.list def Type.float "max_zoom"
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
    ~box:(x0, y0, x1, y1) ~area ~detail =
  let o = Rows.record out in
  Record.set_int o Row.cat cat;
  Record.set_int o Row.tile tile;
  Record.set_bool o Row.is_halo is_halo;
  Record.set_bool o Row.named named;
  Record.set_string o Row.text text;
  Record.set_int o Row.osm_type osm_type;
  Record.set_int o Row.osm_id osm_id;
  Record.set_int o Row.lon lon;
  Record.set_int o Row.lat lat;
  Record.set_int o Row.x0 x0;
  Record.set_int o Row.y0 y0;
  Record.set_int o Row.x1 x1;
  Record.set_int o Row.y1 y1;
  Record.set_float o Row.area area;
  Record.set_int o Row.detail detail;
  Rows.commit out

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
    Row.detail;
  ]

(* The name, cleaned as a label's text ({!Label_style.text}). *)
let name_of tags = Label_style.text ~cls:(-1) tags

let nodes (t : Build.tables) =
  let module Pt = F.Points in
  let pts =
    match Build.point_flags t.points with
    | Some flags ->
        fst
          (Table.with_int8_column t.points ~name:"pt_flg" flags ~decode:Fun.id
             ~keep:(fun f -> f land Build.point_flag_maybe_poi <> 0)
             ())
    | None -> t.points
  in
  Q.scan pts
  |> Q.flat_map_batch ~at_most_one:true "poi_node" Row.def
       [ Pt.osm_id; Pt.lon; Pt.lat; Pt.tag_keys; Pt.tag_values ] (fun b out ->
         let osm_id_v = Slice.Int.of_slice (Batch.column b Pt.osm_id)
         and lon_v = Slice.Int.of_slice (Batch.column b Pt.lon)
         and lat_v = Slice.Int.of_slice (Batch.column b Pt.lat) in
         let keys_c = Batch.column b Pt.tag_keys
         and vals_c = Batch.column b Pt.tag_values in
         let kc = Slice.String_list_codes.of_slice keys_c
         and vc = Slice.String_list_codes.of_slice vals_c in
         let maybe = Poi_style.compile ~keys:kc ~values:vc in
         let lc = get_local_counts () in
         fun row ->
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
               let lon = Slice.Int.get lon_v row
               and lat = Slice.Int.get lat_v row in
               let text =
                 Poi_style.label_text ~cat
                   ~name:(Option.value text ~default:"")
                   tags
               in
               let tile =
                 pack_tile (floor_div lon tile_size) (floor_div lat tile_size)
               in
               set_row out ~cat ~tile ~is_halo:false ~named ~text ~osm_type:0
                 ~osm_id:(Slice.Int.get osm_id_v row)
                 ~lon ~lat ~box:(lon, lat, lon, lat) ~area:0.
                 ~detail:(Poi_style.detail ~cat tags)
           end)
  |> Q.select row_cols

let point_buf_key = Domain.DLS.new_key (fun () -> ([| 0 |], [| 0 |]))

let areas (t : Build.tables) =
  let emit_area ~osm_type_c ~osm_id_c ~lons_v ~lats_v ~rings_v ~polygons_v
      ~min_lon_v ~min_lat_v ~max_lon_v ~max_lat_v ~keys_c ~vals_c ~is_labelled
      ~lc row out =
    let tags = Rules.zip (Slice.get keys_c row) (Slice.get vals_c row) in
    let text = name_of tags in
    let named = Option.is_some text in
    let cat = Poi_style.classify ~named tags in
    if cat < 0 then count_unnamed lc ~named tags;
    (* A named area of water, a park or a wood has its area label. *)
    let labelled = cat >= 0 && named && is_labelled row in
    if labelled then lc.labelled <- lc.labelled + 1;
    if cat >= 0 && not labelled then
      let bx0 = Slice.Int.get min_lon_v row
      and by0 = Slice.Int.get min_lat_v row
      and bx1 = Slice.Int.get max_lon_v row
      and by1 = Slice.Int.get max_lat_v row in
      let anchor =
        if (not named) && cat = parking then begin
          let min_abs_lat =
            if by0 <= 0 && by1 >= 0 then 0
            else max 0 (min (abs by0) (abs by1) - 1)
          in
          let c_max =
            Float.cos (float min_abs_lat *. 1e-7 *. Float.pi /. 180.)
          in
          let min_area_m2 =
            Poi_style.unnamed_parking_m2 *. 0.999999 /. (c_max *. c_max)
          in
          let bbox_too_small =
            by0 > -850_000_000 && by1 < 850_000_000
            &&
            let p0 = Slice.Int_list.row_start polygons_v row
            and p1 = Slice.Int_list.row_end polygons_v row in
            p1 - p0 >= 2
            && Slice.Int_list.elem polygons_v (p0 + 1)
               > Slice.Int_list.elem polygons_v p0
            &&
            let max_merc_area =
              float (bx1 - bx0 + 2)
              *. Line_merge.unit_m
              *. (Map_format.Mercator.y_of_lat (float (by1 + 2) *. 1e-7)
                 -. Map_format.Mercator.y_of_lat (float (by0 - 2) *. 1e-7))
            in
            max_merc_area <. min_area_m2
          in
          if bbox_too_small then `Too_small
          else
            Labels.area_anchor_views_min ~min_area_m2 lons_v lats_v rings_v
              polygons_v row
        end
        else
          Labels.area_anchor_views_min ~min_area_m2:0. lons_v lats_v rings_v
            polygons_v row
      in
      match anchor with
      | `Empty -> ()
      | `Too_small ->
          let grp = Poi_style.categories.(cat).group in
          lc.unnamed.(grp) <- lc.unnamed.(grp) + 1
      | `Anchor (_, y, area)
        when (not named) && cat = parking
             && not (Poi_style.large_parking ~area_m2:area ~lat:y) ->
          let grp = Poi_style.categories.(cat).group in
          lc.unnamed.(grp) <- lc.unnamed.(grp) + 1
      | `Anchor (x, y, area) ->
          let box = (bx0, by0, bx1, by1) in
          let osm_type =
            match Slice.get osm_type_c row with "relation" -> 2 | _ -> 1
          in
          let text =
            Poi_style.label_text ~cat ~name:(Option.value text ~default:"") tags
          in
          let osm_id = Slice.get osm_id_c row in
          let osm_landmark = Poi_style.is_landmark cat in
          let tx_h = floor_div x tile_size and ty_h = floor_div y tile_size in
          set_row out ~cat ~tile:(pack_tile tx_h ty_h) ~is_halo:false ~named
            ~text ~osm_type ~osm_id ~lon:x ~lat:y ~box ~area
            ~detail:(if osm_landmark then Poi_style.detail ~cat tags else 0);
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
                         (Float.cos (float mid_lat *. 1e-7 *. Float.pi /. 180.))
                    )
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
                      ~detail:0
                done
              done
  in
  match Build.cached_polygon_flags t.polygons with
  | Some flags_ba ->
      let poly_tbl, flag_col =
        Table.with_int8_column t.polygons ~name:"poi_flags" flags_ba
          ~decode:(fun b ->
            if b land Build.poly_flag_maybe_poi = 0 then -1
            else b land Build.poly_flag_poi_labelled)
          ~keep:(fun v -> v >= 0)
          ()
      in
      Q.scan poly_tbl
      |> Q.flat_map_batch "poi_area" Row.def
           [
             flag_col;
             P.osm_type;
             P.osm_id;
             P.lons;
             P.lats;
             P.rings;
             P.polygons;
             P.min_lon;
             P.min_lat;
             P.max_lon;
             P.max_lat;
             P.tag_keys;
             P.tag_values;
           ] (fun b out ->
             let flag_v = Slice.Int.of_slice (Batch.column b flag_col) in
             let osm_type_c = Batch.column b P.osm_type
             and osm_id_c = Batch.column b P.osm_id in
             let lons_v = Slice.Int_list.of_slice (Batch.column b P.lons)
             and lats_v = Slice.Int_list.of_slice (Batch.column b P.lats)
             and rings_v = Slice.Int_list.of_slice (Batch.column b P.rings)
             and polygons_v =
               Slice.Int_list.of_slice (Batch.column b P.polygons)
             and min_lon_v = Slice.Int.of_slice (Batch.column b P.min_lon)
             and min_lat_v = Slice.Int.of_slice (Batch.column b P.min_lat)
             and max_lon_v = Slice.Int.of_slice (Batch.column b P.max_lon)
             and max_lat_v = Slice.Int.of_slice (Batch.column b P.max_lat) in
             let keys_c = Batch.column b P.tag_keys
             and vals_c = Batch.column b P.tag_values in
             let lc = get_local_counts () in
             let is_labelled row = Slice.Int.get flag_v row <> 0 in
             fun row ->
               emit_area ~osm_type_c ~osm_id_c ~lons_v ~lats_v ~rings_v
                 ~polygons_v ~min_lon_v ~min_lat_v ~max_lon_v ~max_lat_v ~keys_c
                 ~vals_c ~is_labelled ~lc row out)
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
             P.min_lon;
             P.min_lat;
             P.max_lon;
             P.max_lat;
             P.tag_keys;
             P.tag_values;
           ] (fun b out ->
             let osm_type_c = Batch.column b P.osm_type
             and osm_id_c = Batch.column b P.osm_id in
             let lons_v = Slice.Int_list.of_slice (Batch.column b P.lons)
             and lats_v = Slice.Int_list.of_slice (Batch.column b P.lats)
             and rings_v = Slice.Int_list.of_slice (Batch.column b P.rings)
             and polygons_v =
               Slice.Int_list.of_slice (Batch.column b P.polygons)
             and min_lon_v = Slice.Int.of_slice (Batch.column b P.min_lon)
             and min_lat_v = Slice.Int.of_slice (Batch.column b P.min_lat)
             and max_lon_v = Slice.Int.of_slice (Batch.column b P.max_lon)
             and max_lat_v = Slice.Int.of_slice (Batch.column b P.max_lat) in
             let keys_c = Batch.column b P.tag_keys
             and vals_c = Batch.column b P.tag_values in
             let kc = Slice.String_list_codes.of_slice keys_c
             and vc = Slice.String_list_codes.of_slice vals_c in
             let maybe = Poi_style.compile ~keys:kc ~values:vc in
             let style_of = Style.compile_classifier Area ~keys:kc ~values:vc in
             let lc = get_local_counts () in
             let is_labelled row =
               let sc = style_of row in
               sc >= 0
               &&
               match Label_style.area_class sc with
               | Some c -> c <> building_cls && c <> landuse_cls
               | None -> false
             in
             fun row ->
               if maybe row then
                 emit_area ~osm_type_c ~osm_id_c ~lons_v ~lats_v ~rings_v
                   ~polygons_v ~min_lon_v ~min_lat_v ~max_lon_v ~max_lat_v
                   ~keys_c ~vals_c ~is_labelled ~lc row out)
      |> Q.select row_cols

(* ---- Duplicates ---- *)

(* Metres to 1e-7 degrees: of latitude, and of longitude at a latitude. *)
let lat_units m = m /. 111_195. *. 1e7

let lon_units m lat =
  m
  /. (111_195.
     *. Float.max 0.01 (Float.cos (float lat *. 1e-7 *. Float.pi /. 180.)))
  *. 1e7

module Int_tbl = Hashtbl.Make (Int)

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
  let kept = List.filter (fun i -> not dropped.(i)) (Array.to_list order) in
  let anchors = List.map (fun i -> (lon.(i), lat.(i))) kept in
  (Array.of_list kept, Array.of_list anchors, dropped_nodes, 0)

(* ---- The table ---- *)

(* Parallel-safe stats counters accumulated once per group. *)
let counts_lock = Mutex.create ()
let cnt_nodes = ref 0
let cnt_areas = ref 0
let cnt_dropped = ref 0
let cnt_pk = ref [||]
let cnt_per_r = ref [||]
let cnt_per_nm = ref [||]
let cnt_per_ar = ref [||]

let reset_counts () =
  Mutex.protect counts_lock (fun () ->
      cnt_nodes := 0;
      cnt_areas := 0;
      cnt_dropped := 0;
      cnt_pk := Array.make (Array.length parking_sizes) 0;
      cnt_per_r := Array.make Poi_style.count 0;
      cnt_per_nm := Array.make Poi_style.count 0;
      cnt_per_ar := Array.make Poi_style.count 0)

let add_step1_counts ~cat ~nodes ~areas ~dropped ~pk ~kept_r ~kept_nm ~kept_ar =
  Mutex.protect counts_lock (fun () ->
      cnt_nodes := !cnt_nodes + nodes;
      cnt_areas := !cnt_areas + areas;
      cnt_dropped := !cnt_dropped + dropped;
      let dst = !cnt_pk in
      for k = 0 to Array.length dst - 1 do
        dst.(k) <- dst.(k) + pk.(k)
      done;
      !cnt_per_r.(cat) <- !cnt_per_r.(cat) + kept_r;
      !cnt_per_nm.(cat) <- !cnt_per_nm.(cat) + kept_nm;
      !cnt_per_ar.(cat) <- !cnt_per_ar.(cat) + kept_ar)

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
    Row.detail;
  ]

(* The rows of groups of points ({!Kept}) as labels. *)
let labels_of_kept q =
  let u_lon = col ~ty:Type.int "lon" and u_lat = col ~ty:Type.int "lat" in
  q
  |> Q.unnest
       [
         Kept.cls;
         Kept.priority;
         Kept.min_zoom;
         Kept.max_zoom;
         Kept.text;
         Kept.osm_type;
         Kept.osm_id;
         Kept.lon;
         Kept.lat;
       ]
  |> Q.flat_map_batch ~at_most_one:true "poi_geom" Geom.def [ u_lon; u_lat ]
       (fun b out ->
         let lon_v = Slice.Int.of_slice (Batch.column b u_lon)
         and lat_v = Slice.Int.of_slice (Batch.column b u_lat) in
         let lons_buf, lats_buf = Domain.DLS.get point_buf_key in
         fun row ->
           let lon = Slice.Int.get lon_v row
           and lat = Slice.Int.get lat_v row in
           Array.unsafe_set lons_buf 0 lon;
           Array.unsafe_set lats_buf 0 lat;
           let o = Rows.record out in
           Record.set_int_subarray o Geom.lons lons_buf 0 1;
           Record.set_int_subarray o Geom.lats lats_buf 0 1;
           Record.set_int o Geom.hilbert (Spatial.Hilbert.of_lon_lat lon lat);
           Rows.commit out)
  |> Q.select
       [
         col ~ty:Type.int "cls";
         col ~ty:Type.int "priority";
         col ~ty:Type.float "min_zoom";
         col ~ty:Type.float "max_zoom";
         col ~ty:Type.string "text";
         col ~ty:Type.int "osm_type";
         col ~ty:Type.int "osm_id";
         Geom.lons;
         Geom.lats;
         Geom.hilbert;
       ]
  |> Q.bind Labels.Label.def

(* ---- Landmarks ---- *)

let is_landmark_cls cls =
  cls >= Label_style.count && Poi_style.is_landmark (cls - Label_style.count)

let landmark_classes =
  List.init Poi_style.count (fun cat -> Label_style.count + cat)
  |> List.filter is_landmark_cls

let landmark_expr =
  match landmark_classes with
  | [] -> invalid_arg "Pois.landmark_expr"
  | c :: rest ->
      List.fold_left
        (fun e c -> E.(e || Labels.Label.cls = int c))
        E.(Labels.Label.cls = int c)
        rest

(* The other categories a theme shows before the zooms of the last tier
   ({!Map_format.Map_theme.label_zoom}: huts, viewpoints, camp sites). *)
let early_expr =
  let first = Tiers.(defaults.(Array.length defaults - 1).min_zoom) in
  let early cat =
    let c = Poi_style.categories.(cat) in
    List.exists
      (fun theme ->
        Map_format.Map_theme.label_zoom theme ("poi_" ^ c.name)
          (Poi_style.group_zoom c.group)
        <. first)
      Map_format.Map_theme.all
  in
  List.init Poi_style.count Fun.id
  |> List.filter (fun cat -> early cat && not (Poi_style.is_landmark cat))
  |> List.map (fun cat -> Label_style.count + cat)
  |> List.fold_left
       (fun e cls -> E.(e || Labels.Label.cls = int cls))
       E.(Labels.Label.cls = int (-1))

let landmarks_path = "render/landmarks"

(* The landmarks of one kind compete for the room, the others do not: summits
   (volcanoes among them), passes, stations, airports. *)
let landmark_kind cls =
  let cat = cls - Label_style.count in
  if cat = Poi_style.index "peak" || cat = Poi_style.index "volcano" then 0
  else if cat = Poi_style.index "saddle" then 1
  else if cat = Poi_style.index "rail_station" then 2
  else 3

(* Twice as far apart as the names of places ({!Labels.isolate}). *)
let landmark_spacing = 2.

let landmark_zooms ~cls ~priority ~earliest ~latest ~osm_type ~osm_id ~lon ~lat
    =
  Labels.isolate
    (Array.init (Array.length cls) (fun i ->
         let kind = landmark_kind cls.(i) in
         let rank =
           (* A volcano among the peaks: by elevation alone. *)
           if kind = 0 then
             priority.(i)
             - Poi_style.priority
                 ~cat:(cls.(i) - Label_style.count)
                 ~group:1 ~named:true ~ground_m2:0.
           else priority.(i)
         in
         {
           Labels.id = (osm_id.(i) * 4) + osm_type.(i);
           priority = rank;
           floor = earliest.(i);
           latest = latest.(i);
           until = infinity;
           x =
             (float lon.(i) *. Line_merge.unit_m /. landmark_spacing)
             +. (1e8 *. float kind);
           y =
             Map_format.Mercator.y_of_lat (float lat.(i) *. 1e-7)
             /. landmark_spacing;
         }))

let landmarks db table =
  let module L = Labels.Label in
  let udf =
    Agg.udf_record "landmark_zooms" Kept.def
      [
        L.cls;
        L.priority;
        L.min_zoom;
        L.max_zoom;
        L.text;
        L.osm_type;
        L.osm_id;
        L.lons;
        L.lats;
      ] (fun g o ->
        let n = Group.length g in
        let c x = Group.column g x in
        let ints x =
          let v = Slice.Int.of_slice (c x) in
          Array.init n (Slice.Int.get v)
        and floats x =
          let v = Slice.Float.of_slice (c x) in
          Array.init n (Slice.Float.get v)
        and points x =
          let v = Slice.Int_list.of_slice (c x) in
          Array.init n (fun i ->
              Slice.Int_list.elem v (Slice.Int_list.row_start v i))
        in
        let cls = ints L.cls
        and priority = ints L.priority
        and osm_type = ints L.osm_type
        and osm_id = ints L.osm_id
        and lon = points L.lons
        and lat = points L.lats in
        let zooms =
          landmark_zooms ~cls ~priority ~earliest:(floats L.min_zoom)
            ~latest:(floats L.max_zoom) ~osm_type ~osm_id ~lon ~lat
        in
        Record.set_int_array o Kept.cls cls;
        Record.set_int_array o Kept.priority priority;
        Record.set_float_array o Kept.min_zoom zooms;
        Record.set_float_array o Kept.max_zoom (Array.make n infinity);
        Record.set_slice_as_list o Kept.text (c L.text);
        Record.set_int_array o Kept.osm_type osm_type;
        Record.set_int_array o Kept.osm_id osm_id;
        Record.set_int_array o Kept.lon lon;
        Record.set_int_array o Kept.lat lat)
  in
  Db.materialize db landmarks_path
    (Q.scan table |> Q.filter landmark_expr |> Q.group_by [] [ udf ]
   |> labels_of_kept);
  Db.table db landmarks_path ~def:L.def

let materialize ?(sort = true) db (t : Build.tables) =
  (* Per (cat, 1-degree tile) node-in-area drop (parallel & out-of-core). *)
  let dedup_udf =
    Agg.udf_record "poi_dedup_tile" Kept.def step1_cols (fun g o ->
        let n = Group.length g in
        let col c = Group.column g c in
        let is_halo_v = Slice.Bool.of_slice (col Row.is_halo) in
        let cat_val = Slice.Int.get (Slice.Int.of_slice (col Row.cat)) 0 in
        let osm_type_v = Slice.Int.of_slice (col Row.osm_type)
        and osm_id_v = Slice.Int.of_slice (col Row.osm_id)
        and lon_v = Slice.Int.of_slice (col Row.lon)
        and lat_v = Slice.Int.of_slice (col Row.lat)
        and named_v = Slice.Bool.of_slice (col Row.named)
        and text_sc = Slice.String_codes.of_slice (col Row.text)
        and area_v = Slice.Float.of_slice (col Row.area)
        and detail_v = Slice.Int.of_slice (col Row.detail) in
        let empty_text_code = Slice.String_codes.find_code text_sc "" in
        let has_node = ref false and has_area = ref false in
        let n_nodes = ref 0 and n_areas = ref 0 in
        for i = 0 to n - 1 do
          if Slice.Int.get osm_type_v i = 0 then begin
            has_node := true;
            incr n_nodes
          end
          else begin
            has_area := true;
            if not (Slice.Bool.get is_halo_v i) then incr n_areas
          end
        done;
        let dropped =
          if !has_node && !has_area then Array.make n false else [||]
        in
        let dropped_nodes = ref 0 in
        if !has_node && !has_area then begin
          let x0_v = Slice.Int.of_slice (col Row.x0)
          and y0_v = Slice.Int.of_slice (col Row.y0)
          and x1_v = Slice.Int.of_slice (col Row.x1)
          and y1_v = Slice.Int.of_slice (col Row.y1) in
          let cell = 20_000 in
          let key x y =
            (((cat_val * 0x10000) + (x / cell land 0xffff)) * 0x10000)
            + (y / cell land 0xffff)
          in
          let grid = Int_tbl.create (max 16 (!n_nodes / 2)) in
          let next_node = Array.make n (-1) in
          for i = 0 to n - 1 do
            if Slice.Int.get osm_type_v i = 0 then begin
              let k = key (Slice.Int.get lon_v i) (Slice.Int.get lat_v i) in
              match Int_tbl.find_opt grid k with
              | Some head ->
                  Array.unsafe_set next_node i head;
                  Int_tbl.replace grid k i
              | None -> Int_tbl.add grid k i
            end
          done;
          for a = 0 to n - 1 do
            if Slice.Int.get osm_type_v a <> 0 then begin
              let bx0 = Slice.Int.get x0_v a
              and by0 = Slice.Int.get y0_v a
              and bx1 = Slice.Int.get x1_v a
              and by1 = Slice.Int.get y1_v a in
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
                let named_a = Slice.Bool.get named_v a in
                let text_a =
                  if named_a then Slice.String_codes.code text_sc a else -1
                in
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
                            && Slice.Int.get lon_v i >= gx0
                            && Slice.Int.get lon_v i <= gx1
                            && Slice.Int.get lat_v i >= gy0
                            && Slice.Int.get lat_v i <= gy1
                            && ((not (Slice.Bool.get named_v i))
                               || (not named_a)
                               || Slice.String_codes.code text_sc i = text_a)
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
        let has_dropped = Array.length dropped > 0 in
        let kept = Array.make n 0 in
        let klen = ref 0 in
        let kept_nm = ref 0 and kept_ar = ref 0 in
        for i = 0 to n - 1 do
          if
            (not (has_dropped && Array.unsafe_get dropped i))
            && not (Slice.Bool.get is_halo_v i)
          then begin
            let k = !klen in
            Array.unsafe_set kept k i;
            klen := k + 1;
            let tc = Slice.String_codes.code text_sc i in
            if tc <> empty_text_code then incr kept_nm;
            let ot = Slice.Int.get osm_type_v i in
            if ot <> 0 then begin
              incr kept_ar;
              if is_parking && not (Slice.Bool.get named_v i) then begin
                let c =
                  Float.cos
                    (float (Slice.Int.get lat_v i) *. 1e-7 *. Float.pi /. 180.)
                in
                let a = Slice.Float.get area_v i *. c *. c in
                Array.iteri
                  (fun idx m -> if a >=. m then pk.(idx) <- pk.(idx) + 1)
                  parking_sizes
              end
            end
          end
        done;
        let klen = !klen in
        add_step1_counts ~cat:cat_val ~nodes:!n_nodes ~areas:!n_areas
          ~dropped:!dropped_nodes ~pk ~kept_r:klen ~kept_nm:!kept_nm
          ~kept_ar:!kept_ar;
        let grp = Poi_style.categories.(cat_val).group in
        let cls_val = Label_style.count + cat_val in
        let mz_val = Poi_style.group_zoom grp in
        let zooms =
          if Poi_style.is_landmark cat_val then
            Array.init klen (fun k ->
                Poi_style.landmark_zooms ~cat:cat_val
                  ~detail:(Slice.Int.get detail_v (Array.unsafe_get kept k)))
          else Array.make klen (mz_val, infinity)
        in
        Record.set_int_array o Kept.cls (Array.make klen cls_val);
        Record.set_int_array o Kept.priority
          (Array.init klen (fun k ->
               let i = Array.unsafe_get kept k in
               let a = Slice.Float.get area_v i in
               let ground_m2 =
                 if a <=. 0. then 0.
                 else
                   let c =
                     Float.cos
                       (float (Slice.Int.get lat_v i)
                       *. 1e-7 *. Float.pi /. 180.)
                   in
                   a *. c *. c
               in
               Poi_style.priority ~cat:cat_val ~group:grp
                 ~named:(Slice.Bool.get named_v i) ~ground_m2
               + Slice.Int.get detail_v i));
        Record.set_float_array o Kept.min_zoom (Array.map fst zooms);
        Record.set_float_array o Kept.max_zoom (Array.map snd zooms);
        Record.set o Kept.text
          (List.init klen (fun k ->
               let i = Array.unsafe_get kept k in
               Slice.String_codes.get_string text_sc
                 (Slice.String_codes.code text_sc i)));
        Record.set_int_array o Kept.osm_type
          (Array.init klen (fun k ->
               Slice.Int.get osm_type_v (Array.unsafe_get kept k)));
        Record.set_int_array o Kept.osm_id
          (Array.init klen (fun k ->
               Slice.Int.get osm_id_v (Array.unsafe_get kept k)));
        Record.set_int_array o Kept.lon
          (Array.init klen (fun k ->
               Slice.Int.get lon_v (Array.unsafe_get kept k)));
        Record.set_int_array o Kept.lat
          (Array.init klen (fun k ->
               Slice.Int.get lat_v (Array.unsafe_get kept k))))
  in
  let q =
    Q.union [ nodes t; areas t ]
    |> Q.group_by [ Row.cat; Row.tile ] [ dedup_udf ]
    |> labels_of_kept
  in
  let q =
    if sort then
      Q.order_by
        [ Labels.Label.hilbert; Labels.Label.osm_type; Labels.Label.osm_id ]
        q
    else q
  in
  let gen = Atomic.fetch_and_add current_gen 1 + 1 in
  reset_counts ();
  Db.materialize db path q;
  let table = Db.table db path ~def:Labels.Label.def in
  let nn, na, dropped_nodes, unnamed_parkings, per_r, per_nm, per_ar =
    Mutex.protect counts_lock (fun () ->
        ( !cnt_nodes,
          !cnt_areas,
          !cnt_dropped,
          !cnt_pk,
          !cnt_per_r,
          !cnt_per_nm,
          !cnt_per_ar ))
  in
  let unnamed, places, labelled_areas = collect_local_counts gen in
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
      rows = Table.length table;
      per_category = per;
      unnamed_parkings;
    } )
