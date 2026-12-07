open Engine
open Map_format
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module Rules = Osm_geometry.Rules
module Geom = Spatial_geom.Geom

let min (a : int) (b : int) = if a <= b then a else b
let max (a : int) (b : int) = if a >= b then a else b

(* ---- Projected integer coordinates (as Tiers): x the longitude in 1e-7 degree, y the
   Mercator y in the same units, so that distances are the same in every direction. ---- *)

let unit_m = Line_merge.unit_m
let deg v = float v *. 1e-7
let proj_y lat = int_of_float (Float.round (Mercator.y_of_lat (deg lat) /. unit_m))
let unproj_y y = int_of_float (Float.round (Mercator.lat_of_y (float y *. unit_m) *. 1e7))
let pixel_m z = 2. *. Float.pi *. Mercator.radius /. 256. /. (2. ** z)

let bounds xs ys =
  let x0 = ref max_int and y0 = ref max_int and x1 = ref min_int and y1 = ref min_int in
  Array.iteri
    (fun i x ->
      x0 := min !x0 x;
      x1 := max !x1 x;
      y0 := min !y0 ys.(i);
      y1 := max !y1 ys.(i))
    xs;
  (!x0, !y0, !x1, !y1)

let hilbert_of xs ys =
  let x0, y0, x1, y1 = bounds xs ys in
  Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2)

(* Length of a polyline in projected units. *)
let length px py =
  let l = ref 0. in
  for i = 1 to Array.length px - 1 do
    l := !l +. Float.hypot (float (px.(i) - px.(i - 1))) (float (py.(i) - py.(i - 1)))
  done;
  !l

(* ---- The labels of the map, at full detail: render/labels ---- *)

module Label = struct
  let def = Table.define "render_label"
  let cls = Table.int def "cls"
  let priority = Table.int def "priority"
  let min_zoom = Table.float def "min_zoom"
  let max_zoom = Table.float def "max_zoom"
  let text = Table.string def "text"
  let osm_type = Table.int def "osm_type"
  let osm_id = Table.int def "osm_id"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end


let emit out ~cls ~priority ~min_zoom ~max_zoom ~text ~osm_type ~osm_id ~lons ~lats =
  Rows.add out (fun o ->
      Record.set o Label.cls cls;
      Record.set o Label.priority priority;
      Record.set o Label.min_zoom min_zoom;
      Record.set o Label.max_zoom max_zoom;
      Record.set o Label.text text;
      Record.set o Label.osm_type osm_type;
      Record.set o Label.osm_id osm_id;
      Record.set_int_array o Label.lons lons;
      Record.set_int_array o Label.lats lats;
      Record.set o Label.hilbert (hilbert_of lons lats))

let finish q =
  q
  |> Q.select
       [
         Label.cls; Label.priority; Label.min_zoom; Label.max_zoom; Label.text; Label.osm_type; Label.osm_id; Label.lons;
         Label.lats; Label.hilbert;
       ]
  |> Q.bind Label.def

(* ---- Density of places: isolation zooms ---- *)

let isolation_px = 110.

(* Mercator metres per pixel at zoom 0. *)
let pixel0 = 2. *. Float.pi *. Mercator.radius /. 256.

type place_input = {
  id : int;
  priority : int;
  floor : float;
  latest : float;
  until : float;  (** max_zoom *)
  x : float;
  y : float;  (** Mercator metres. *)
}

module Int_tbl = Hashtbl.Make (Int)

let isolate (ps : place_input array) =
  let n = Array.length ps in
  let order = Array.init n Fun.id in
  Array.sort
    (fun i j ->
      let c = Int.compare ps.(j).priority ps.(i).priority in
      if c <> 0 then c else Int.compare ps.(i).id ps.(j).id)
    order;
  let zoom = Array.make n nan in
  let px_arr = Array.make n 0. in
  let py_arr = Array.make n 0. in
  let until_arr = Array.make n 0. in
  let vis_r2 = Array.make n 0. in
  for i = 0 to n - 1 do
    let p = Array.unsafe_get ps i in
    Array.unsafe_set px_arr i p.x;
    Array.unsafe_set py_arr i p.y;
    Array.unsafe_set until_arr i p.until
  done;
  (* Two-level spatial grid of visible done (higher-priority) places: a fine grid
     (zoom 13, ~1.95 km) for hamlets/neighbourhoods/localities (>90% of places,
     floor >= 12) and a coarse grid (zoom 9, ~31 km) for wider-radius places.
     Packed 63-bit int keys + intrusive linked-list buckets avoid tuple/cons allocs;
     [vis_r2] rejects neighbours whose own visibility radius cannot cover [d] before
     calling [Float.hypot]/[Float.log2], and concentric ring scanning checks the
     center cell first so nearby higher-priority places shrink [k] immediately. *)
  let iso_scale = isolation_px *. pixel0 in
  let cell_fine = iso_scale /. (2. ** 13.) in
  let cell_coarse = iso_scale /. (2. ** 9.) in
  let fine_limit = 2. *. cell_fine in
  let last_coarse = ref (-1) in
  for idx = 0 to n - 1 do
    let p = Array.unsafe_get ps (Array.unsafe_get order idx) in
    if p.floor < p.latest && iso_scale /. (2. ** p.floor) > fine_limit then last_coarse := idx
  done;
  let next_fine = Array.make n (-1) in
  let next_coarse = Array.make n (-1) in
  let grid_fine : int ref Int_tbl.t = Int_tbl.create (max 16 (n / 2)) in
  let grid_coarse : int ref Int_tbl.t = Int_tbl.create (max 16 (min (n / 8) (!last_coarse + 1))) in
  let pack cx cy = ((cx + 0x2000_0000) lsl 30) lor (cy + 0x2000_0000) in
  let cell_of c v = int_of_float (Float.floor (v /. c)) in
  let push_grid g next k i =
    match Int_tbl.find_opt g k with
    | Some r ->
        Array.unsafe_set next i !r;
        r := i
    | None -> Int_tbl.add g k (ref i)
  in
  for idx = 0 to n - 1 do
    let i = Array.unsafe_get order idx in
    let p = Array.unsafe_get ps i in
    let z =
      if p.floor >= p.latest then p.latest
      else begin
        let radius = iso_scale /. (2. ** p.floor) in
        let grid, next, cell =
          if radius <= fine_limit then (grid_fine, next_fine, cell_fine)
          else (grid_coarse, next_coarse, cell_coarse)
        in
        let r0 = radius *. 1.000001 in
        let k = ref (int_of_float (Float.ceil (r0 /. cell))) in
        let cx = cell_of cell p.x and cy = cell_of cell p.y in
        let px = p.x and py = p.y and latest = p.latest in
        let z = ref p.floor in
        let cur_r2 = ref (r0 *. r0) in
        let scan_cell a b =
          match Int_tbl.find_opt grid (pack a b) with
          | None -> ()
          | Some head ->
              let j = ref !head in
              while !j >= 0 && !z < latest do
                let jj = !j in
                let hu = Array.unsafe_get until_arr jj in
                if hu > !z then begin
                  let dx = Array.unsafe_get px_arr jj -. px in
                  let dy = Array.unsafe_get py_arr jj -. py in
                  let d2 = (dx *. dx) +. (dy *. dy) in
                  if d2 <= !cur_r2 && d2 <= Array.unsafe_get vis_r2 jj then begin
                    let d = Float.hypot dx dy in
                    let sep = if d > 0. then Float.log2 (iso_scale /. d) else infinity in
                    let until = Float.min sep hu in
                    if Array.unsafe_get zoom jj < until && until > !z then begin
                      z := until;
                      let r = (iso_scale /. (2. ** until)) *. 1.000001 in
                      cur_r2 := r *. r;
                      let k' = int_of_float (Float.ceil (r /. cell)) in
                      if k' < !k then k := k'
                    end
                  end
                end;
                j := Array.unsafe_get next jj
              done
        in
        scan_cell cx cy;
        let ring = ref 1 in
        while !ring <= !k && !z < latest do
          let r = !ring in
          let a = ref (cx - r) and a_end = cx + r in
          while !a <= a_end && !z < latest do
            scan_cell !a (cy - r);
            if !z < latest then scan_cell !a (cy + r);
            incr a
          done;
          let b = ref (cy - r + 1) and b_end = cy + r - 1 in
          while !b <= b_end && !z < latest do
            scan_cell (cx - r) !b;
            if !z < latest then scan_cell (cx + r) !b;
            incr b
          done;
          incr ring
        done;
        Float.min latest (Float.ceil (!z *. 20.) /. 20.)
      end
    in
    Array.unsafe_set zoom i z;
    if z < p.until then begin
      let vr = (iso_scale /. (2. ** z)) *. 1.000001 in
      Array.unsafe_set vis_r2 i (vr *. vr);
      push_grid grid_fine next_fine (pack (cell_of cell_fine p.x) (cell_of cell_fine p.y)) i;
      if idx < !last_coarse then
        push_grid grid_coarse next_coarse (pack (cell_of cell_coarse p.x) (cell_of cell_coarse p.y)) i
    end;
    if idx = !last_coarse then Int_tbl.reset grid_coarse
  done;
  zoom

module Place_row = struct
  let def = Table.define "render_place_row"
  let cls = Table.int def "cls"
  let priority = Table.int def "priority"
  let floor_zoom = Table.float def "floor_zoom"
  let min_zoom = Table.float def "min_zoom"
  let max_zoom = Table.float def "max_zoom"
  let text = Table.string def "text"
  let osm_type = Table.int def "osm_type"
  let osm_id = Table.int def "osm_id"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end

module Isolation = struct
  let def = Table.define "render_place_isolation"
  let ids = Table.list def Type.int "iso_ids"
  let zooms = Table.list def Type.float "iso_zooms"
end

(* Place nodes with a name, each from its isolation zoom: the label rows (a row
   function), the floor of their zoom (computed once in the same pass), then one
   aggregate over every place ({!isolate}: it needs the neighbours of each), joined
   back by id. *)
let places (t : Build.tables) =
  let module Pt = F.Points in
  let rows =
    Q.scan t.points
    |> Q.flat_map_batch ~at_most_one:true "place_label" Place_row.def
         [ Pt.osm_id; Pt.lon; Pt.lat; Pt.tag_keys; Pt.tag_values ] (fun b ->
           let osm_id_c = Batch.column b Pt.osm_id in
           let lon_c = Batch.column b Pt.lon in
           let lat_c = Batch.column b Pt.lat in
           let keys_c = Batch.column b Pt.tag_keys in
           let vals_c = Batch.column b Pt.tag_values in
           let kc = Slice.String_list_codes.of_slice keys_c in
           let k_place = Slice.String_list_codes.find_code kc "place" in
           let k_name = Slice.String_list_codes.find_code kc "name" in
           fun row out ->
             if k_place >= 0 && k_name >= 0 then
               let k0 = Slice.String_list_codes.row_start kc row
               and k1 = Slice.String_list_codes.row_end kc row in
               let rec scan j hp hn =
                 if hp && hn then true
                 else if j = k1 then false
                 else
                   let c = Slice.String_list_codes.code kc j in
                   scan (j + 1) (hp || c = k_place) (hn || c = k_name)
               in
               if scan k0 false false then
                 let tags = Rules.zip (Slice.get keys_c row) (Slice.get vals_c row) in
                 match Label_style.place_class tags with
                 | None -> ()
                 | Some cls -> (
                     match Label_style.text ~cls tags with
                     | None -> ()
                     | Some text ->
                         let c = Label_style.classes.(cls) in
                         let lon = Slice.get lon_c row and lat = Slice.get lat_c row in
                         Rows.add out (fun o ->
                             Record.set o Place_row.cls cls;
                             Record.set o Place_row.priority (Label_style.place_priority ~cls tags);
                             Record.set o Place_row.floor_zoom (Label_style.place_floor_zoom ~cls tags);
                             Record.set o Place_row.min_zoom (Label_style.place_min_zoom ~cls tags);
                             Record.set o Place_row.max_zoom c.max_zoom;
                             Record.set o Place_row.text text;
                             Record.set o Place_row.osm_type 0;
                             Record.set o Place_row.osm_id (Slice.get osm_id_c row);
                             Record.set_int_array o Place_row.lons [| lon |];
                             Record.set_int_array o Place_row.lats [| lat |];
                             Record.set o Place_row.hilbert (Spatial.Hilbert.of_lon_lat lon lat))))
    |> Q.select
         [
           Place_row.cls; Place_row.priority; Place_row.floor_zoom; Place_row.min_zoom; Place_row.max_zoom;
           Place_row.text; Place_row.osm_type; Place_row.osm_id; Place_row.lons; Place_row.lats; Place_row.hilbert;
         ]
  in
  let udf =
    Agg.udf_record "place_isolation" Isolation.def
      [
        Place_row.osm_id; Place_row.priority; Place_row.floor_zoom; Place_row.min_zoom; Place_row.max_zoom;
        Place_row.lons; Place_row.lats;
      ]
      (fun g o ->
        let c x = Group.column g x in
        let ids = c Place_row.osm_id and pr = c Place_row.priority and fl = c Place_row.floor_zoom in
        let mz = c Place_row.min_zoom and xz = c Place_row.max_zoom in
        let lons_v = Slice.Int_list.of_slice (c Place_row.lons) in
        let lats_v = Slice.Int_list.of_slice (c Place_row.lats) in
        let ng = Group.length g in
        let id_arr = Array.make ng 0 in
        let ps =
          Array.init ng (fun i ->
              let id = Slice.get ids i in
              Array.unsafe_set id_arr i id;
              let lo_x = Slice.Int_list.row_start lons_v i in
              let lo_y = Slice.Int_list.row_start lats_v i in
              {
                id;
                priority = Slice.get pr i;
                floor = Slice.get fl i;
                latest = Slice.get mz i;
                until = Slice.get xz i;
                x = float (Slice.Int_list.elem lons_v lo_x) *. unit_m;
                y = Mercator.y_of_lat (deg (Slice.Int_list.elem lats_v lo_y));
              })
        in
        let z = isolate ps in
        Record.set_int_array o Isolation.ids id_arr;
        Record.set o Isolation.zooms (Array.to_list z))
  in
  let iso_id = col ~ty:Type.int "iso_id" and iso_zoom = col ~ty:Type.float "iso_zoom" in
  let zooms =
    rows
    |> Q.group_by [] [ udf ]
    |> Q.unnest [ Isolation.ids; Isolation.zooms ]
    |> Q.select [ col ~ty:Type.int "iso_ids" |> as_ "iso_id"; col ~ty:Type.float "iso_zooms" |> as_ "iso_zoom" ]
  in
  rows
  |> Q.left_join ~on:[ (Place_row.osm_id, iso_id) ] zooms
  |> Q.select
       [
         Place_row.cls; Place_row.priority; E.coalesce iso_zoom Place_row.min_zoom |> as_ "min_zoom";
         Place_row.max_zoom; Place_row.text; Place_row.osm_type; Place_row.osm_id; Place_row.lons; Place_row.lats;
         Place_row.hilbert;
       ]
  |> Q.bind Label.def

(* The anchor of an area: the pole of inaccessibility of its largest polygon (by the area
   of the outer ring), on projected coordinates; and the area of the whole, square
   Mercator metres. *)
let area_anchor px lats rings polygons =
  let py = Array.map proj_y lats in
  let ring_area k =
    let a = rings.(k) and n = rings.(k + 1) - rings.(k) in
    let s = ref 0. in
    for i = 0 to n - 1 do
      let j = if i = n - 1 then 0 else i + 1 in
      s := !s +. ((float px.(a + i) *. float py.(a + j)) -. (float px.(a + j) *. float py.(a + i)))
    done;
    Float.abs !s /. 2.
  in
  let total = ref 0. and best = ref (-1) and best_area = ref (-1.) in
  for p = 0 to Array.length polygons - 2 do
    let r0 = polygons.(p) and r1 = polygons.(p + 1) in
    if r1 > r0 then begin
      let outer = ring_area r0 in
      let holes = ref 0. in
      for k = r0 + 1 to r1 - 1 do
        holes := !holes +. ring_area k
      done;
      total := !total +. outer -. !holes;
      if outer > !best_area then begin
        best_area := outer;
        best := p
      end
    end
  done;
  if !best < 0 then None
  else begin
    let r0 = polygons.(!best) and r1 = polygons.(!best + 1) in
    let v0 = rings.(r0) and v1 = rings.(r1) in
    let coords = Geom.Coords.of_arrays (Array.sub px v0 (v1 - v0)) (Array.sub py v0 (v1 - v0)) in
    let poly = { Geom.Polygon.coords; rings = Array.init (r1 - r0 + 1) (fun k -> rings.(r0 + k) - v0) } in
    let x0, y0, x1, y1 = bounds (Array.sub px v0 (v1 - v0)) (Array.sub py v0 (v1 - v0)) in
    (* A precision of 1/200 of the polygon's size: the label is a few pixels wide at
       any zoom it is drawn at, and big rings cost less. *)
    let precision = Float.max 1. (float (max (x1 - x0) (y1 - y0)) /. 200.) in
    let l = Spatial_geom.Polylabel.polygon ~precision poly in
    Some (l.x, unproj_y l.y, !total *. unit_m *. unit_m)
  end

(* Named areas of the classes with an area label (water, parks, woods). *)
let areas (t : Build.tables) =
  Q.scan t.polygons
  |> Q.flat_map_batch "area_label" Label.def
       [ P.osm_type; P.osm_id; P.lons; P.lats; P.rings; P.polygons; P.tag_keys; P.tag_values ] (fun b ->
         let osm_type_c = Batch.column b P.osm_type in
         let osm_id_c = Batch.column b P.osm_id in
         let lons_c = Batch.column b P.lons in
         let lats_c = Batch.column b P.lats in
         let rings_c = Batch.column b P.rings in
         let polygons_c = Batch.column b P.polygons in
         let kc = Slice.String_list_codes.of_slice (Batch.column b P.tag_keys) in
         let vc = Slice.String_list_codes.of_slice (Batch.column b P.tag_values) in
         let k_name = Slice.String_list_codes.find_code kc "name" in
         let classify = Style.compile_classifier Area ~keys:kc ~values:vc in
         let text_of = Label_style.compile_text ~keys:kc ~values:vc in
         fun row out ->
           if k_name >= 0 then
             let k0 = Slice.String_list_codes.row_start kc row
             and k1 = Slice.String_list_codes.row_end kc row in
             let rec has_name j =
               if j = k1 then false
               else if Slice.String_list_codes.code kc j = k_name then true
               else has_name (j + 1)
             in
             if has_name k0 then
               let sc = classify row in
               if sc >= 0 then
                 match Label_style.area_class sc with
                 | None -> ()
                 | Some cls -> (
                     match text_of ~cls row with
                     | None -> ()
                     | Some text -> (
                         match
                           area_anchor (Slice.get_int_array lons_c row) (Slice.get_int_array lats_c row)
                             (Slice.get_int_array rings_c row) (Slice.get_int_array polygons_c row)
                         with
                         | None -> ()
                         | Some (x, y, area_m2) ->
                             let osm_type = match Slice.get osm_type_c row with "relation" -> 2 | _ -> 1 in
                             emit out ~cls ~priority:(Label_style.size_priority ~cls area_m2)
                               ~min_zoom:(Label_style.area_min_zoom ~cls ~area_m2) ~max_zoom:infinity ~text ~osm_type
                               ~osm_id:(Slice.get osm_id_c row) ~lons:[| x |] ~lats:[| y |])))
  |> finish

(* ---- Named lines joined end to end: render/label_ways, render/label_chains ---- *)

(* The ways with a line label: their label class and text, and the columns of
   {!Line_merge.Line}, with the key of the joining: the label class, bucket 0, and the
   text (as a hash in [state]), so that ways of the same name join across bridges,
   tunnels and layers, and never across a change of name. *)
module Way = struct
  let def = Table.define "label_way"
  let osm_id = Table.int def "osm_id"
  let cls = Table.int def "cls"
  let bucket = Table.int def "bucket"
  let state = Table.int def "state"
  let text = Table.string def "text"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
  let complete = Table.bool def "complete"
end

(* 60 bits of the MD5 of the text: equal texts, equal keys; different texts collide with
   probability 2^-60. *)
let text_key s =
  let d = Digest.string s in
  let b i = Char.code d.[i] in
  let k = ref 0 in
  for i = 0 to 6 do
    k := (!k lsl 8) lor b i
  done;
  !k land ((1 lsl 60) - 1)

let label_ways (t : Build.tables) =
  let source (module M : F.LINES) table =
    Q.scan table
    |> Q.flat_map_batch "label_way" Way.def
         [ M.osm_id; M.tag_keys; M.tag_values; M.lons; M.lats; M.first_node; M.last_node; M.complete ]
         (fun b ->
           let osm_id_c = Batch.column b M.osm_id in
           let kc = Slice.String_list_codes.of_slice (Batch.column b M.tag_keys) in
           let vc = Slice.String_list_codes.of_slice (Batch.column b M.tag_values) in
           let lons_c = Batch.column b M.lons in
           let lats_c = Batch.column b M.lats in
           let first_c = Batch.column b M.first_node in
           let last_c = Batch.column b M.last_node in
           let complete_c = Batch.column b M.complete in
           let k_name = Slice.String_list_codes.find_code kc "name" in
           let k_ref = Slice.String_list_codes.find_code kc "ref" in
           let classify = Style.compile_classifier Line ~keys:kc ~values:vc in
           let text_of = Label_style.compile_text ~keys:kc ~values:vc in
           fun row out ->
             if k_name >= 0 || k_ref >= 0 then
               let k0 = Slice.String_list_codes.row_start kc row
               and k1 = Slice.String_list_codes.row_end kc row in
               let rec has_label_key j =
                 if j = k1 then false
                 else
                   let c = Slice.String_list_codes.code kc j in
                   if c = k_name || c = k_ref then true else has_label_key (j + 1)
               in
               if has_label_key k0 then
                 let sc = classify row in
                 if sc >= 0 then
                   match Label_style.line_class sc with
                   | None -> ()
                   | Some cls -> (
                       match text_of ~cls row with
                       | None -> ()
                       | Some text ->
                           Rows.add out (fun o ->
                               Record.set o Way.osm_id (Slice.get osm_id_c row);
                               Record.set o Way.cls cls;
                               Record.set o Way.bucket 0;
                               Record.set o Way.state (text_key text);
                               Record.set o Way.text text;
                               Record.copy_from o Way.lons lons_c row;
                               Record.copy_from o Way.lats lats_c row;
                               Record.set o Way.first_node (Slice.get first_c row);
                               Record.set o Way.last_node (Slice.get last_c row);
                               Record.set o Way.complete (Slice.get complete_c row))))
    |> Q.select
         [
           Way.osm_id; Way.cls; Way.bucket; Way.state; Way.text; Way.lons; Way.lats; Way.first_node; Way.last_node;
           Way.complete;
         ]
  in
  Q.union [ source (module F.Lines) t.lines ] |> Q.bind Way.def

module Concat = struct
  let def = Table.define "label_concat"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
end

(* One label per chain of named ways: its whole path, named by its smallest way. *)
let chains ways places =
  let module L = Line_merge.Place in
  let chain = col ~ty:Type.int "chain_id" and seq = col ~ty:Type.int "member_seq" in
  let rev = col ~ty:Type.bool "member_reversed" in
  let concat_udf =
    Agg.udf_record "label_concat" Concat.def [ seq; rev; Way.lons; Way.lats ] (fun g o ->
        let ng = Group.length g in
        let revs = Group.column g rev in
        let lons = Group.column g Way.lons and lats = Group.column g Way.lats in
        if ng = 1 && not (Slice.get revs 0) then begin
          Record.copy_from o Concat.lons lons 0;
          Record.copy_from o Concat.lats lats 0
        end
        else begin
          let seqs = Group.column g seq in
          let order = Array.init ng Fun.id in
          Array.sort (fun i j -> Int.compare (Slice.get seqs i) (Slice.get seqs j)) order;
          let members =
            Array.to_list order
            |> List.map (fun i -> (Slice.get_int_array lons i, Slice.get_int_array lats i, Slice.get revs i))
          in
          let xs, ys = Line_merge.concat members in
          Record.set_int_array o Concat.lons xs;
          Record.set_int_array o Concat.lats ys
        end)
  in
  let cls = col ~ty:Type.int "label_cls" and text = col ~ty:Type.string "label_text" in
  Q.scan ways
  |> Q.left_join ~on:[ (Way.osm_id, L.way) ] (Q.scan places)
  |> Q.with_column "chain_id" (E.coalesce L.chain Way.osm_id)
  |> Q.with_column "member_seq" (E.coalesce L.seq (E.int 0))
  |> Q.with_column "member_reversed" (E.coalesce L.reversed (E.bool false))
  |> Q.group_by [ chain ] [ concat_udf; Agg.first Way.cls |> as_ "label_cls"; Agg.first Way.text |> as_ "label_text" ]
  |> Q.flat_map_batch "chain_label" Label.def [ chain; cls; text; Concat.lons; Concat.lats ] (fun b ->
      let chain_c = Batch.column b chain in
      let cls_c = Batch.column b cls in
      let text_c = Batch.column b text in
      let lons_c = Batch.column b Concat.lons in
      let lats_c = Batch.column b Concat.lats in
      fun row out ->
        let lons = Slice.get_int_array lons_c row and lats = Slice.get_int_array lats_c row in
        let cls = Slice.get cls_c row in
        let c = Label_style.classes.(cls) in
        let len_m = length lons (Array.map proj_y lats) *. unit_m in
        emit out ~cls ~priority:(Label_style.size_priority ~cls len_m) ~min_zoom:c.min_zoom ~max_zoom:c.max_zoom
          ~text:(Slice.get text_c row) ~osm_type:1 ~osm_id:(Slice.get chain_c row) ~lons ~lats)
  |> finish

(* ---- All of them ---- *)

let ways_path = "render/label_ways"
let chains_path = "render/label_chains"
let labels_path = "render/labels"

type stats = { places : int; areas : int; ways : int; chains : int; lines : int; rows : int }

let materialize db (t : Build.tables) =
  Db.materialize db ways_path (label_ways t |> Q.order_by [ Way.osm_id ]);
  let ways = Db.table db ways_path ~def:Way.def in
  let lines =
    Q.scan ways
    |> Q.select
         [ Way.osm_id; Way.cls; Way.bucket; Way.state; Way.lons; Way.lats; Way.first_node; Way.last_node; Way.complete ]
    |> Q.bind Line_merge.Line.def
  in
  Db.materialize db chains_path (Line_merge.places lines |> Q.order_by [ Line_merge.Place.way ]);
  let places_t = Db.table db chains_path ~def:Line_merge.Place.def in
  let p = places t and a = areas t and c = chains ways places_t in
  Db.materialize db labels_path
    (Q.union [ p; a; c ] |> Q.bind Label.def |> Q.order_by [ Label.hilbert; Label.osm_type; Label.osm_id ]);
  let table = Db.table db labels_path ~def:Label.def in
  let np = ref 0 and na = ref 0 and nl = ref 0 in
  Q.scan table
  |> Q.select [ Label.cls ]
  |> Q.iter_batches (fun b ->
         let cls_c = Batch.column b Label.cls in
         for i = 0 to Batch.length b - 1 do
           match Label_style.classes.(Slice.get cls_c i).kind with
           | Place -> incr np
           | Area -> incr na
           | Road | Waterway -> incr nl
         done);
  let chain_count = ref 0 in
  Q.scan places_t
  |> Q.filter E.(Line_merge.Place.seq = int 0)
  |> Q.select [ Line_merge.Place.seq ]
  |> Q.iter_batches (fun b -> chain_count := !chain_count + Batch.length b);
  ( table,
    {
      places = !np;
      areas = !na;
      ways = Table.length ways;
      chains = !chain_count;
      lines = !nl;
      rows = Table.length table;
    } )

(* ---- Per tier: render/labels<k> ---- *)

(* The stored tier table. *)
module Tier = struct
  let def = Table.define "render_labels_tier"
  let cls = Table.int def "cls"
  let priority = Table.int def "priority"
  let min_zoom = Table.float def "min_zoom"
  let max_zoom = Table.float def "max_zoom"
  let text = Table.string def "text"
  let osm_type = Table.int def "osm_type"
  let osm_id = Table.int def "osm_id"
  let piece = Table.int def "piece"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end

module Tier_label = struct
  let def = Table.define "render_tier_label"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end

(* The zooms a tier is drawn at, with the loader's hysteresis (0.3 levels) and a margin. *)
let margin = 0.5
let in_tier (tr : Tiers.tier) ~min_zoom ~max_zoom = min_zoom < tr.max_zoom +. margin && max_zoom > tr.min_zoom -. margin

let utf8_length s =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xc0 <> 0x80 then incr n) s;
  !n

(* A path cut into [n] pieces of equal length, at interpolated points (shared by the
   pieces they separate). *)
let cut px py n =
  if n <= 1 then [ (px, py) ]
  else begin
    let m = Array.length px in
    let cum = Array.make m 0. in
    for i = 1 to m - 1 do
      cum.(i) <- cum.(i - 1) +. Float.hypot (float (px.(i) - px.(i - 1))) (float (py.(i) - py.(i - 1)))
    done;
    let total = cum.(m - 1) in
    let point d =
      (* The point at arc length d, and the index of the vertex after it. *)
      let rec go i = if i < m - 1 && cum.(i) < d then go (i + 1) else i in
      let i = max 1 (go 1) in
      let seg = cum.(i) -. cum.(i - 1) in
      let t = if seg > 0. then (d -. cum.(i - 1)) /. seg else 0. in
      let lerp a b = a + int_of_float (Float.round (t *. float (b - a))) in
      ((lerp px.(i - 1) px.(i), lerp py.(i - 1) py.(i)), i)
    in
    let pieces = ref [] in
    let start = ref (px.(0), py.(0)) and from = ref 1 in
    for k = 1 to n do
      let (ex, ey), next = if k = n then ((px.(m - 1), py.(m - 1)), m) else point (total *. float k /. float n) in
      let xs = ref [ fst !start ] and ys = ref [ snd !start ] in
      for v = !from to next - 1 do
        if v < m && (px.(v) <> List.hd !xs || py.(v) <> List.hd !ys) && v < next then begin
          xs := px.(v) :: !xs;
          ys := py.(v) :: !ys
        end
      done;
      if ex <> List.hd !xs || ey <> List.hd !ys then begin
        xs := ex :: !xs;
        ys := ey :: !ys
      end;
      pieces := (Array.of_list (List.rev !xs), Array.of_list (List.rev !ys)) :: !pieces;
      start := (ex, ey);
      from := next
    done;
    List.rev !pieces |> List.filter (fun (xs, _) -> Array.length xs >= 2)
  end

(* The pieces of one label in a tier: a point label as it is; a line label simplified (1
   pixel at the tier's detail zoom), dropped when shorter than a guess of its text at
   the most detailed zoom the tier is drawn at, and cut into pieces of at most 1024
   pixels at the detail zoom. *)
let tier_pieces (tr : Tiers.tier) ~cls ~text lons lats =
  let c = Label_style.classes.(cls) in
  match c.style.placement with
  | Point -> [ (lons, lats) ]
  | Line ->
      let px = lons and py = Array.map proj_y lats in
      let tolerance = pixel_m tr.detail_zoom /. unit_m in
      let kept = Spatial_geom.Simplify.line ~tolerance (Geom.Coords.of_arrays px py) in
      let px = Array.map (fun i -> px.(i)) kept and py = Array.map (fun i -> py.(i)) kept in
      let len_m = length px py *. unit_m in
      let zmax = Float.min 19. (tr.max_zoom +. margin) in
      let text_px = (0.55 *. c.style.size_px *. float (utf8_length text)) +. 8. in
      if Array.length px < 2 || len_m /. pixel_m zmax < text_px then []
      else
        let piece_m = 1024. *. pixel_m tr.detail_zoom in
        let n = max 1 (int_of_float (Float.ceil (len_m /. piece_m))) in
        cut px py n |> List.map (fun (xs, ys) -> (xs, Array.map unproj_y ys))

(* The reach of a label beyond its points, Mercator metres on each axis: half its text
   (a guess from its length, wider than the canvas's measure for Latin text) and its
   halo and padding, at the most zoomed-out zoom the tier draws it at. A label chunk's
   box in the manifest is grown by the reach of its labels, so that a client fetching
   the label chunks that meet its view gets the labels whose text reaches into it. *)
let reach (tr : Tiers.tier) ~cls ~min_zoom ~text =
  let c = Label_style.classes.(cls) in
  let s = c.style in
  let z = Float.max min_zoom (tr.min_zoom -. margin) in
  let p = pixel_m (Float.max 0. z) in
  let h = (s.size_px *. 0.75) +. s.halo_px +. s.padding_px +. 1. in
  match s.placement with
  | Point -> ((((0.62 *. s.size_px *. float (utf8_length text)) /. 2.) +. s.halo_px +. s.padding_px +. 2.) *. p, h *. p)
  | Line -> (h *. p, h *. p)

let tier_path index = Printf.sprintf "render/labels%d" index

let build db labels ~index (tr : Tiers.tier) =
  let path = tier_path index in
  let hi = tr.max_zoom +. margin in
  let lo = tr.min_zoom -. margin in
  Db.materialize db path
    (Q.scan labels
    |> Q.filter E.(Label.min_zoom < float hi && Label.max_zoom > float lo)
    |> Q.flat_map_batch ~ordinal:"piece" "label_pieces" Tier_label.def
         [ Label.cls; Label.text; Label.lons; Label.lats; Label.hilbert ]
         (fun b ->
           let cls_c = Batch.column b Label.cls in
           let text_c = Batch.column b Label.text in
           let lons_c = Batch.column b Label.lons in
           let lats_c = Batch.column b Label.lats in
           let hilbert_c = Batch.column b Label.hilbert in
           fun row out ->
             let cls = Slice.get cls_c row in
             match Label_style.classes.(cls).style.placement with
             | Point ->
                 Rows.add out (fun o ->
                     Record.copy_from o Tier_label.lons lons_c row;
                     Record.copy_from o Tier_label.lats lats_c row;
                     Record.set o Tier_label.hilbert (Slice.get hilbert_c row))
             | Line ->
                 List.iter
                   (fun (xs, ys) ->
                     Rows.add out (fun o ->
                         Record.set_int_array o Tier_label.lons xs;
                         Record.set_int_array o Tier_label.lats ys;
                         Record.set o Tier_label.hilbert (hilbert_of xs ys)))
                   (tier_pieces tr ~cls ~text:(Slice.get text_c row)
                      (Slice.get_int_array lons_c row) (Slice.get_int_array lats_c row)))
    |> Q.select
         [
           Label.cls; Label.priority; Label.min_zoom; Label.max_zoom; Label.text; Label.osm_type; Label.osm_id;
           col ~ty:Type.int "piece"; Tier_label.lons; Tier_label.lats; Tier_label.hilbert;
         ]
    |> Q.bind Tier.def
    |> Q.order_by [ Tier.hilbert; Tier.osm_type; Tier.osm_id; Tier.piece ]);
  Db.table db path ~def:Tier.def
