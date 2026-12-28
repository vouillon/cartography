open Engine
open Map_format
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module Rules = Osm_geometry.Rules
module Geom = Spatial_geom.Geom
module Simplify = Spatial_geom.Simplify
module Clip = Spatial_geom.Clip

let min (a : int) (b : int) = if a <= b then a else b
let max (a : int) (b : int) = if a >= b then a else b

let int_hash (x : int) =
  let h = x * 0x1e3779b97f4a7c15 in
  h lxor (h lsr 32) land max_int

module Fast_int_tbl = Hashtbl.Make (struct
  type t = int

  let equal = Int.equal
  let hash = int_hash
end)

module Int_pair_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal ((a : int), (b : int)) ((c : int), (d : int)) = a = c && b = d
  let hash (a, b) = int_hash ((a * 31) + b)
end)

let int_array_eq_sub (a : int array) (b : int array) off len =
  if Array.length a <> len then false
  else begin
    let i = ref 0 in
    while !i < len && Array.unsafe_get a !i = Array.unsafe_get b (off + !i) do
      incr i
    done;
    !i = len
  end

type tier = {
  min_zoom : float;
  max_zoom : float;
  detail_zoom : float;
  tolerance_px : float;
  drop_px : float;
  min_area_px : float;
  snap : bool;
  grid_px : float;
  chain_px : float;
}

let tier ?(detail_zoom = nan) ?(tolerance_px = 0.5) ?(drop_px = 1.)
    ?(min_area_px = 8.) ?(snap = false) ?(grid_px = 1024.)
    ?(chain_px = infinity) min_zoom max_zoom =
  {
    min_zoom;
    max_zoom;
    detail_zoom = (if Float.is_nan detail_zoom then max_zoom else detail_zoom);
    tolerance_px;
    drop_px;
    min_area_px;
    snap;
    grid_px;
    chain_px;
  }

let defaults =
  [|
    tier 0. 7.;
    tier 7. 10.;
    tier 10. 12.;
    tier 12. 14.;
    tier 14. infinity ~detail_zoom:16. ~tolerance_px:0. ~drop_px:0.
      ~min_area_px:0. ~chain_px:256.;
  |]

let pixel_m z = 2. *. Float.pi *. Mercator.radius /. 256. /. (2. ** z)
let tolerance_m t = t.tolerance_px *. pixel_m t.detail_zoom
let grid_m t = t.grid_px *. pixel_m t.detail_zoom
let chain_m t = t.chain_px *. pixel_m t.detail_zoom

(* Mercator metres per 1e-7 degree of longitude (and of latitude at the equator). *)
let unit_m = 2. *. Float.pi *. Mercator.radius /. 360e7

module Grow_int = struct
  type t = { mutable a : int array; mutable n : int }

  let create_cap cap = { a = Array.make (max 1 cap) 0; n = 0 }
  let create () = create_cap 64

  let ensure t needed =
    let len = Array.length t.a in
    if needed > len then begin
      let cap = ref (max 1 (2 * len)) in
      while !cap < needed do
        cap := 2 * !cap
      done;
      let b = Array.make !cap 0 in
      Array.blit t.a 0 b 0 t.n;
      t.a <- b
    end

  let add t x =
    let n = t.n in
    if n = Array.length t.a then begin
      let b = Array.make (2 * n) 0 in
      Array.blit t.a 0 b 0 n;
      t.a <- b
    end;
    Array.unsafe_set t.a n x;
    t.n <- n + 1

  let length t = t.n
  let last t = Array.unsafe_get t.a (t.n - 1)

  (* The array itself when full (nothing writes to it afterwards: [add] then grows into
     a new one). *)
  let to_array t = if t.n = Array.length t.a then t.a else Array.sub t.a 0 t.n
end

let class_min_zoom c =
  List.fold_left
    (fun m (l : Style.layer) -> Float.min m l.paint.min_zoom)
    infinity Style.classes.(c).layers

let in_tier t c =
  class_min_zoom c <. t.max_zoom
  && (not (Style.is_long_river c && t.max_zoom >. Style.river_zoom))
  && not (Style.is_low_tunnel c && t.max_zoom >. Style.tunnel_zoom)

(* Classes whose features tile an area (the sea, cut on a grid): a small piece is not
   dropped, or the tiling would have holes. *)
let tiles c = String.equal (Style.name c) "sea"

(* ---- The tier tables ---- *)

module Feature = struct
  let def = Table.define "render_tier"
  let cls = Table.int def "cls"
  let bucket = Table.int def "bucket"
  let osm_type = Table.string def "osm_type"
  let osm_id = Table.int def "osm_id"
  let piece = Table.int def "piece"
  let closed = Table.bool def "closed"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let parts = Table.list def Type.int "parts"
  let polygons = Table.list def Type.int "polygons"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
  let fallback = Table.list def Type.int "fallback_triangles"
end

(* ---- Sources: each feature table mapped to one schema ---- *)

let bounds (xs : int array) (ys : int array) =
  let n = Array.length xs in
  if n = 0 then (max_int, max_int, min_int, min_int)
  else begin
    if Array.length ys < n then invalid_arg "Tiers.bounds";
    let x0_v = Array.unsafe_get xs 0 and y0_v = Array.unsafe_get ys 0 in
    let x0 = ref x0_v and x1 = ref x0_v and y0 = ref y0_v and y1 = ref y0_v in
    for i = 1 to n - 1 do
      let x = Array.unsafe_get xs i and y = Array.unsafe_get ys i in
      if x < !x0 then x0 := x;
      if x > !x1 then x1 := x;
      if y < !y0 then y0 := y;
      if y > !y1 then y1 := y
    done;
    (!x0, !y0, !x1, !y1)
  end

let common ~cls ~bucket ~osm_type ~osm_id ~closed ~lons ~lats ~parts ~polygons
    ~box:(x0, y0, x1, y1) ~hilbert q =
  q
  |> Q.select
       [
         cls |> as_ "cls";
         bucket |> as_ "bucket";
         osm_type |> as_ "osm_type";
         osm_id |> as_ "osm_id";
         closed |> as_ "closed";
         lons |> as_ "lons";
         lats |> as_ "lats";
         parts |> as_ "parts";
         polygons |> as_ "polygons";
         x0 |> as_ "min_lon";
         y0 |> as_ "min_lat";
         x1 |> as_ "max_lon";
         y1 |> as_ "max_lat";
         hilbert |> as_ "hilbert";
       ]

let cls_col = col ~ty:Type.int "cls"

module Cls_out = struct
  let def = Table.define "tier_cls"
  let cls = Table.int def "cls"
  let bucket = Table.int def "bucket"
end

(* A table of areas (multipolygons), classified by dictionary-coded tags. *)
let areas ?keep ?(heights = false) ?(by_parts = Building_parts.none) table ~keys
    ~values ~osm_type ~osm_id ~lons ~lats ~rings ~polygons ~box ~hilbert =
  let keep = match keep with Some f -> f | None -> fun c -> c >= 0 in
  Q.scan table
  |> Q.flat_map_batch ~at_most_one:true "classify_area" Cls_out.def
       [ osm_id; keys; values ] (fun b out ->
         let id = Slice.Int.of_slice (Batch.column b osm_id) in
         let kc = Slice.String_list_codes.of_slice (Batch.column b keys) in
         let vc = Slice.String_list_codes.of_slice (Batch.column b values) in
         let classify = Style.compile_classifier Area ~keys:kc ~values:vc in
         let building = Style.compile_building_bucket ~id ~keys:kc ~values:vc in
         fun row ->
           let c = classify row in
           if keep c then begin
             let o = Rows.record out in
             Record.set_int o Cls_out.cls c;
             Record.set_int o Cls_out.bucket
               (if heights && Style.is_building c then building row else 0);
             Rows.commit out
           end)
  |> common
       ~cls:(Building_parts.cls by_parts Cls_out.cls)
       ~bucket:(Building_parts.bucket by_parts ~cls:Cls_out.cls Cls_out.bucket)
       ~osm_type ~osm_id ~closed:(E.bool true) ~lons ~lats ~parts:rings
       ~polygons ~box ~hilbert

(* The tier's bucket of a feature ({!Layering.tier_bucket}): no one-way bit in a tier
   without arrows, no level in a tier without casings. *)
let max_zoom_of = function Some (t : tier) -> t.max_zoom | None -> infinity
let directed (t : tier) = t.max_zoom >. Layering.arrow_zoom

let tier_bucket tier b =
  let max_zoom = max_zoom_of tier in
  E.func1 "tier_bucket" Type.int Type.int (Layering.tier_bucket ~max_zoom) b

let one_part_of lons =
  E.func1 "one_part" Type.int
    Type.(list int)
    (fun n -> [ 0; n ])
    (E.list_length lons)

let no_polygon_const =
  E.func1 "no_polygon" Type.int Type.(list int) (fun _ -> [ 0 ]) (E.int 0)

module Raw_line_out = struct
  let def = Table.define "tier_raw_line"
  let cls = Table.int def "cls"
  let out_osm_id = Table.int def "out_osm_id"
end

(* A table of lines with the columns of Feature_tables.LINES, classified by its tags;
   one-way roads mapped against their direction ([oneway=-1]) reversed (Line_merge). *)
let raw_lines ?route_flags ?long_river ?tier (module M : F.LINES) table =
  let max_zoom = max_zoom_of tier in
  let bucket =
    E.func "bucket" Type.int
      [
        (Type.int, Raw_line_out.cls);
        (Type.(list string), M.tag_keys);
        (Type.(list string), M.tag_values);
      ]
      (fun c keys values ->
        Layering.tier_bucket ~max_zoom
          (Layering.bucket c (Rules.zip keys values)))
  in
  let one_part = one_part_of M.lons in
  Q.scan table
  |> Q.flat_map_batch "classify_line" Raw_line_out.def
       [ M.osm_id; M.tag_keys; M.tag_values ] (fun b out ->
         let osm_id_v = Slice.Int.of_slice (Batch.column b M.osm_id) in
         let kc =
           Slice.String_list_codes.of_slice (Batch.column b M.tag_keys)
         in
         let vc =
           Slice.String_list_codes.of_slice (Batch.column b M.tag_values)
         in
         let classify = Style.compile_classifier Line ~keys:kc ~values:vc in
         let track_class = Style.compile_track_class ~keys:kc ~values:vc in
         let low_tunnel = Style.compile_low_tunnel ~keys:kc ~values:vc in
         fun row ->
           let c = classify row in
           if c >= 0 then begin
             let oid = Slice.Int.get osm_id_v row in
             let o = Rows.record out in
             Record.set_int o Raw_line_out.cls c;
             Record.set_int o Raw_line_out.out_osm_id oid;
             Rows.commit out;
             let tc = track_class row c in
             if tc >= 0 then begin
               let o = Rows.record out in
               Record.set_int o Raw_line_out.cls tc;
               Record.set_int o Raw_line_out.out_osm_id
                 (Line_merge.track_id oid);
               Rows.commit out
             end;
             let tunnel = low_tunnel row c in
             if tunnel >= 0 then begin
               let o = Rows.record out in
               Record.set_int o Raw_line_out.cls tunnel;
               Record.set_int o Raw_line_out.out_osm_id
                 (Line_merge.low_tunnel_id oid);
               Rows.commit out
             end;
             let river = match long_river with Some f -> f oid | None -> -1 in
             if river >= 0 then begin
               let o = Rows.record out in
               Record.set_int o Raw_line_out.cls river;
               Record.set_int o Raw_line_out.out_osm_id
                 (Line_merge.long_river_id oid);
               Rows.commit out
             end;
             match route_flags with
             | Some rf_fn ->
                 let rf = rf_fn oid in
                 let cls = Build.route_class rf ~cycle:true in
                 if cls >= 0 then begin
                   let o = Rows.record out in
                   Record.set_int o Raw_line_out.cls cls;
                   Record.set_int o Raw_line_out.out_osm_id (oid + (1 lsl 48));
                   Rows.commit out
                 end;
                 let cls = Build.route_class rf ~cycle:false in
                 if cls >= 0 then begin
                   let o = Rows.record out in
                   Record.set_int o Raw_line_out.cls cls;
                   Record.set_int o Raw_line_out.out_osm_id (oid + (2 lsl 48));
                   Rows.commit out
                 end
             | None -> ()
           end)
  |> common ~cls:Raw_line_out.cls ~bucket ~osm_type:(E.string "way")
       ~osm_id:Raw_line_out.out_osm_id ~closed:(E.bool false)
       ~lons:
         (Line_merge.oriented "oriented_lons" Raw_line_out.cls M.tag_keys
            M.tag_values M.lons)
       ~lats:
         (Line_merge.oriented "oriented_lats" Raw_line_out.cls M.tag_keys
            M.tag_values M.lats)
       ~parts:one_part ~polygons:no_polygon_const
       ~box:(M.min_lon, M.min_lat, M.max_lon, M.max_lat)
       ~hilbert:M.hilbert

(* The runs of the joined lines (Line_merge.runs), one row each. *)
module Run = struct
  let def = Table.define "line_run"
  let osm_id = Table.int def "osm_id"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
end

(* The lines joined end to end (render/lines, {!Line_merge}): classified already. With
   a finite [chain_px], cut into runs at their members' junctions (bridges, level > 0,
   are left whole: their square ends would show at the cut; so are the lines of classes
   with a stroke beside them (Layering.beside), which would show a notch at a cut on a
   bend: the client joins the offset segments only within a polyline). In the
   shared-route tier only a change of membership can split these lines. *)
let joined ?route_flags ?tier table =
  let module J = Line_merge.Joined in
  let max_extent = match tier with Some t -> chain_m t | None -> infinity in
  let lines ~osm_id ~lons ~lats ~box ~hilbert q =
    common ~cls:J.cls
      ~bucket:(tier_bucket tier J.bucket)
      ~osm_type:(E.string "way") ~osm_id ~closed:(E.bool false) ~lons ~lats
      ~parts:(one_part_of lons) ~polygons:no_polygon_const ~box ~hilbert q
  in
  if max_extent <. infinity || Option.is_some route_flags then
    Q.scan table
    |> Q.flat_map_batch "runs" Run.def
         [
           J.osm_id;
           J.cls;
           J.bucket;
           J.lons;
           J.lats;
           J.ways;
           J.starts;
           J.min_lon;
           J.min_lat;
           J.max_lon;
           J.max_lat;
           J.hilbert;
         ] (fun b out ->
           let osm_id_v = Slice.Int.of_slice (Batch.column b J.osm_id) in
           let cls_v = Slice.Int.of_slice (Batch.column b J.cls) in
           let bucket_v = Slice.Int.of_slice (Batch.column b J.bucket) in
           let lons_c = Batch.column b J.lons in
           let lats_c = Batch.column b J.lats in
           let ways_c = Batch.column b J.ways in
           let starts_c = Batch.column b J.starts in
           let min_lon_v = Slice.Int.of_slice (Batch.column b J.min_lon) in
           let min_lat_v = Slice.Int.of_slice (Batch.column b J.min_lat) in
           let max_lon_v = Slice.Int.of_slice (Batch.column b J.max_lon) in
           let max_lat_v = Slice.Int.of_slice (Batch.column b J.max_lat) in
           let hilbert_v = Slice.Int.of_slice (Batch.column b J.hilbert) in
           fun row ->
             let emit ~osm_id ~lons ~lats (x0, y0, x1, y1) hilbert =
               let o = Rows.record out in
               Record.set_int o Run.osm_id osm_id;
               Record.set_int_array o Run.lons lons;
               Record.set_int_array o Run.lats lats;
               Record.set_int o Run.min_lon x0;
               Record.set_int o Run.min_lat y0;
               Record.set_int o Run.max_lon x1;
               Record.set_int o Run.max_lat y1;
               Record.set_int o Run.hilbert hilbert;
               Rows.commit out
             in
             let whole ~lons ~lats () =
               emit
                 ~osm_id:(Slice.Int.get osm_id_v row)
                 ~lons ~lats
                 ( Slice.Int.get min_lon_v row,
                   Slice.Int.get min_lat_v row,
                   Slice.Int.get max_lon_v row,
                   Slice.Int.get max_lat_v row )
                 (Slice.Int.get hilbert_v row)
             in
             let keep_whole =
               Slice.Int.get bucket_v row land 3 > 0
               || Layering.beside (Slice.Int.get cls_v row)
             in
             if
               Option.is_some route_flags
               &&
               let name = Style.name (Slice.Int.get cls_v row) in
               Route_sign.is_line ~cycle:true name
               || Route_sign.is_line ~cycle:false name
             then ()
             else if
               Slice.list_length starts_c row = 1
               || (keep_whole && Option.is_none route_flags)
             then begin
               let o = Rows.record out in
               Record.set_int o Run.osm_id (Slice.Int.get osm_id_v row);
               Record.copy_from o Run.lons lons_c row;
               Record.copy_from o Run.lats lats_c row;
               Record.set_int o Run.min_lon (Slice.Int.get min_lon_v row);
               Record.set_int o Run.min_lat (Slice.Int.get min_lat_v row);
               Record.set_int o Run.max_lon (Slice.Int.get max_lon_v row);
               Record.set_int o Run.max_lat (Slice.Int.get max_lat_v row);
               Record.set_int o Run.hilbert (Slice.Int.get hilbert_v row);
               Rows.commit out
             end
             else
               let starts = Slice.get_int_array starts_c row in
               let lons = Slice.get_int_array lons_c row
               and lats = Slice.get_int_array lats_c row in
               let max_extent = if keep_whole then infinity else max_extent in
               let runs = Line_merge.runs ~max_extent lons lats starts in
               let ways = lazy (Slice.get_int_array ways_c row) in
               (* Split only where membership changes. Each output run, and
                  every piece clipped from it, can use its representative
                  way id to recover both bits without another tier column. *)
               let runs =
                 match route_flags with
                 | None -> runs
                 | Some flags ->
                     Line_merge.split_routes flags (Lazy.force ways) runs
               in
               match runs with
               | [ _ ] -> whole ~lons ~lats ()
               | runs ->
                   let ways = Lazy.force ways and n = Array.length lons in
                   List.iter
                     (fun (a, b) ->
                       let v0 = starts.(a)
                       and v1 =
                         if b + 1 < Array.length starts then starts.(b + 1)
                         else n - 1
                       in
                       let xs = Array.sub lons v0 (v1 - v0 + 1)
                       and ys = Array.sub lats v0 (v1 - v0 + 1) in
                       let osm_id =
                         Array.fold_left min max_int
                           (Array.sub ways a (b - a + 1))
                       in
                       let ((x0, y0, x1, y1) as box) = bounds xs ys in
                       emit ~osm_id ~lons:xs ~lats:ys box
                         (Spatial.Hilbert.of_lon_lat
                            ((x0 + x1) / 2)
                            ((y0 + y1) / 2)))
                     runs)
    |> lines ~osm_id:Run.osm_id ~lons:Run.lons ~lats:Run.lats
         ~box:(Run.min_lon, Run.min_lat, Run.max_lon, Run.max_lat)
         ~hilbert:Run.hilbert
  else
    Q.scan table
    |> lines ~osm_id:J.osm_id ~lons:J.lons ~lats:J.lats
         ~box:(J.min_lon, J.min_lat, J.max_lon, J.max_lat)
         ~hilbert:J.hilbert

module Coarse_poly = struct
  let def = Table.define "coarse_polygons"
  let cls = Table.int def "cls"
  let osm_type = Table.string def "osm_type"
  let osm_id = Table.int def "osm_id"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let rings = Table.list def Type.int "rings"
  let polygons = Table.list def Type.int "polygons"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
end

let coarse_polygons_path = "render/polygons_coarse"

let materialize_coarse_polygons db (t : Build.tables) (tiers : tier array) =
  let n_tiers = Array.length tiers in
  if n_tiers < 2 || Table.length t.polygons < 50_000 then None
  else
    let keep_arr =
      Array.init Style.count (fun c ->
          let found = ref false in
          for i = 0 to n_tiers - 2 do
            if in_tier tiers.(i) c then found := true
          done;
          !found)
    in
    if not (Array.exists Fun.id keep_arr) then None
    else begin
      let keep c = c >= 0 && c < Style.count && keep_arr.(c) in
      let q =
        match Build.cached_polygon_classes t.polygons with
        | Some cls_ba ->
            let poly_tbl, poly_cls =
              Table.with_int8_column t.polygons ~name:"cls" cls_ba
                ~decode:Build.poly_decode_style ~keep ()
            in
            Q.scan poly_tbl
            |> Q.select
                 [
                   poly_cls |> as_ "cls";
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
                   P.hilbert;
                 ]
            |> Q.bind Coarse_poly.def
        | None ->
            Q.scan t.polygons
            |> Q.flat_map_batch ~at_most_one:true "classify_coarse_area"
                 Cls_out.def [ P.tag_keys; P.tag_values ] (fun b out ->
                   let kc =
                     Slice.String_list_codes.of_slice
                       (Batch.column b P.tag_keys)
                   in
                   let vc =
                     Slice.String_list_codes.of_slice
                       (Batch.column b P.tag_values)
                   in
                   let classify =
                     Style.compile_classifier Area ~keys:kc ~values:vc
                   in
                   fun row ->
                     let c = classify row in
                     if keep c then begin
                       let o = Rows.record out in
                       Record.set_int o Cls_out.cls c;
                       Record.set_int o Cls_out.bucket 0;
                       Rows.commit out
                     end)
            |> Q.select
                 [
                   Cls_out.cls;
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
                   P.hilbert;
                 ]
            |> Q.bind Coarse_poly.def
      in
      Db.materialize db coarse_polygons_path q;
      Some (Db.table db coarse_polygons_path ~def:Coarse_poly.def)
    end

(* Of the features made when the map is built ({!Markings}, {!Building_parts}). *)
let made closed q =
  let module M = Markings in
  q
  |> common ~cls:M.cls ~bucket:M.bucket ~osm_type:M.osm_type ~osm_id:M.osm_id
       ~closed:(E.bool closed) ~lons:M.lons ~lats:M.lats ~parts:M.parts
       ~polygons:M.polygons
       ~box:(M.min_lon, M.min_lat, M.max_lon, M.max_lat)
       ~hilbert:M.hilbert

(* With each source, the key of its pieces when it is not that of their box ({!box_key}). *)
let sources_with ?(shared_routes = false) ~filter_tier ?coarse_polygons ?lines
    ?tier (t : Build.tables) =
  let keep =
    match (filter_tier, tier) with
    | true, Some tr -> Some (fun c -> c >= 0 && in_tier tr c)
    | _ -> None
  in
  (* The last tier has the heights of the buildings, and the markings. *)
  let detailed =
    match tier with Some tr -> tr.max_zoom =. infinity | None -> true
  in
  let by_parts =
    if detailed && Option.is_none coarse_polygons then Building_parts.find t
    else Building_parts.none
  in
  let poly_source =
    match coarse_polygons with
    | Some cp ->
        let base =
          match keep with
          | Some pred ->
              Q.scan cp
              |> Q.filter
                   (E.func1 "in_tier_coarse" Type.int Type.bool pred
                      Coarse_poly.cls)
          | None -> Q.scan cp
        in
        base
        |> common ~cls:Coarse_poly.cls ~bucket:(E.int 0)
             ~osm_type:Coarse_poly.osm_type ~osm_id:Coarse_poly.osm_id
             ~closed:(E.bool true) ~lons:Coarse_poly.lons ~lats:Coarse_poly.lats
             ~parts:Coarse_poly.rings ~polygons:Coarse_poly.polygons
             ~box:
               ( Coarse_poly.min_lon,
                 Coarse_poly.min_lat,
                 Coarse_poly.max_lon,
                 Coarse_poly.max_lat )
             ~hilbert:Coarse_poly.hilbert
    | None -> (
        match Build.cached_polygon_classes t.polygons with
        | Some cls_ba ->
            let pred =
              match keep with Some f -> f | None -> fun c -> c >= 0
            in
            let poly_tbl, poly_cls, bucket =
              match Build.cached_polygon_flags t.polygons with
              | Some flags when detailed ->
                  let tbl, height =
                    Table.with_int8_column t.polygons ~name:"height" flags
                      ~decode:Build.poly_decode_building ()
                  in
                  let tbl, cls =
                    Table.with_int8_column tbl ~name:"cls" cls_ba
                      ~decode:Build.poly_decode_style ~keep:pred ()
                  in
                  (tbl, cls, height)
              | _ ->
                  let tbl, cls =
                    Table.with_int8_column t.polygons ~name:"cls" cls_ba
                      ~decode:Build.poly_decode_style ~keep:pred ()
                  in
                  (tbl, cls, E.int 0)
            in
            let poly_q, cls_e, bucket_e =
              Building_parts.remap_poly by_parts ~cls:poly_cls ~bucket
                (Q.scan poly_tbl)
            in
            poly_q
            |> common ~cls:cls_e ~bucket:bucket_e ~osm_type:P.osm_type
                 ~osm_id:P.osm_id ~closed:(E.bool true) ~lons:P.lons
                 ~lats:P.lats ~parts:P.rings ~polygons:P.polygons
                 ~box:(P.min_lon, P.min_lat, P.max_lon, P.max_lat)
                 ~hilbert:P.hilbert
        | None ->
            areas ?keep ~heights:detailed ~by_parts t.polygons ~keys:P.tag_keys
              ~values:P.tag_values ~osm_type:P.osm_type ~osm_id:P.osm_id
              ~lons:P.lons ~lats:P.lats ~rings:P.rings ~polygons:P.polygons
              ~box:(P.min_lon, P.min_lat, P.max_lon, P.max_lat)
              ~hilbert:P.hilbert)
  in
  let borders = Borders.find t in
  let poly_source, borders =
    if Borders.is_empty borders then (poly_source, [])
    else
      ( poly_source
        |> Q.filter
             (E.not
                (Borders.at_sea borders ~cls:cls_col
                   ~osm_type:(col ~ty:Type.string "osm_type")
                   ~osm_id:(col ~ty:Type.int "osm_id"))),
        [
          (let q = Borders.lines t borders in
           made false
             (match keep with
             | Some pred ->
                 Q.filter
                   (E.func1 "in_tier_border" Type.int Type.bool pred
                      Markings.cls)
                   q
             | None -> q));
        ] )
  in
  let flags = Build.route_flags t and networks = Build.route_networks t in
  (((poly_source :: borders)
   @ (match lines with
     | Some table ->
         [
           joined
             ?route_flags:(if shared_routes then Some flags else None)
             ?tier table;
         ]
     | None ->
         [
           raw_lines
             ?route_flags:(if shared_routes then None else Some networks)
             ~long_river:(Build.long_river_class t) ?tier
             (module F.Lines)
             t.lines;
           raw_lines ?tier (module F.Coastlines) t.coastlines;
         ])
   @ [
       areas ?keep t.sea ~keys:F.Sea.tag_keys ~values:F.Sea.tag_values
         ~osm_type:F.Sea.osm_type ~osm_id:F.Sea.osm_id ~lons:F.Sea.lons
         ~lats:F.Sea.lats ~rings:F.Sea.rings ~polygons:F.Sea.polygons
         ~box:(F.Sea.min_lon, F.Sea.min_lat, F.Sea.max_lon, F.Sea.max_lat)
         ~hilbert:F.Sea.hilbert;
     ]
   @
   if detailed then
     [
       made false (Markings.pitches t);
       made false (Markings.crossings ~lines t);
       made false (Markings.dykes t);
     ]
   else [])
  |> List.map (fun q -> (None, q)))
  @
  if detailed then
    [
      ( Some (Building_parts.place by_parts),
        made true (Building_parts.steps t by_parts) );
    ]
  else []

let sources ?lines ?tier t =
  List.map snd (sources_with ~filter_tier:false ?lines ?tier t)

let classified ?lines ?tier t = Q.union (sources ?lines ?tier t)

(* ---- The row function: simplify, drop, shatter ---- *)

let deg v = float v *. 1e-7

type shape = bool * int array * int array * int array * int array

let of_builder_polygon b : shape =
  let xs, ys, rings, polygons = Geom.Builder.multi_polygon_arrays b in
  (true, xs, ys, rings, polygons)

let of_builder_line b : shape =
  let xs, ys, parts = Geom.Builder.multi_line_arrays b in
  (false, xs, ys, parts, [| 0 |])

let multi_polygon xs ys parts polygons =
  {
    Geom.Multi_polygon.coords = Geom.Coords.of_arrays xs ys;
    rings = parts;
    polygons;
  }

(* Simplification runs on projected coordinates, so that the tolerance is the same in
   every direction: [x] is the longitude (Mercator [x] in units of [unit_m]) and [y] the
   Mercator [y] in the same units. It selects vertices (indices), so the kept ones keep
   their exact coordinates; with [snap], they are then moved to the nearest point of a
   grid of [tolerance] units (the old renderer's surfaces.ml), consecutive duplicates
   removed. *)
(* Exact-guarded piecewise cubic Taylor table for [Mercator.y_of_lat] on integer latitudes
   (1e-7 deg), binned by [|lat| lsr 19] (~0.0524 deg/bin, 1620 bins covering +/-84.93 deg).
   Each bin stores [(c0, c1, c2, c3, err_m)] contiguously in one unboxed [Float.Array.t]
   where [err_m] strictly upper-bounds [|y_approx - y_exact|] across the bin. Rounding to
   a grid/unit scale proves bit-exactness whenever [|u - round u| <= 0.5 - err_m / scale],
   falling back to exact [Mercator.y_of_lat] only near half-integer boundaries. *)
let merc_bins = 1620
let merc_stride = 5

let merc_table =
  let t = Float.Array.make (merc_bins * merc_stride) 0. in
  let rad_per_unit = 1e-7 *. Float.pi /. 180. in
  let r = Mercator.radius in
  let h_rad = float 262_144 *. rad_per_unit in
  let h4_24 = h_rad *. h_rad *. h_rad *. h_rad /. 24. in
  for b = 0 to merc_bins - 1 do
    let lat_c = (b lsl 19) + 262_144 in
    let phi = float lat_c *. rad_per_unit in
    let sec = 1. /. Float.cos phi in
    let tan_p = Float.tan phi in
    let c0 = Mercator.y_of_lat (float lat_c *. 1e-7) in
    let c1 = r *. sec *. rad_per_unit in
    let c2 = 0.5 *. r *. sec *. tan_p *. rad_per_unit *. rad_per_unit in
    let c3 =
      1. /. 6. *. r *. sec
      *. (1. +. (2. *. tan_p *. tan_p))
      *. rad_per_unit *. rad_per_unit *. rad_per_unit
    in
    let phi_hi = float ((b + 1) lsl 19) *. rad_per_unit in
    let sec_hi = 1. /. Float.cos phi_hi in
    let tan_hi = Float.tan phi_hi in
    let d4_max = r *. sec_hi *. tan_hi *. (5. +. (6. *. tan_hi *. tan_hi)) in
    let err = (d4_max *. h4_24 *. 2.) +. 1e-6 in
    let off = b * merc_stride in
    Float.Array.unsafe_set t off c0;
    Float.Array.unsafe_set t (off + 1) c1;
    Float.Array.unsafe_set t (off + 2) c2;
    Float.Array.unsafe_set t (off + 3) c3;
    Float.Array.unsafe_set t (off + 4) err
  done;
  t

(* Exact IEEE-754 round-half-away-from-zero to int for finite |u| < 2^52:
   uses single-instruction cvttsd2si + Sterbenz-exact residual [u -. float t],
   avoiding libm round() C calls. *)
let[@inline always] round_to_int u =
  let t = Float.to_int u in
  let d = u -. float t in
  if d >=. 0.5 then t + 1 else if d <=. -0.5 then t - 1 else t

let[@inline always] fast_y_rounded ~origin ~scale lat =
  let neg = lat < 0 in
  let alat = if neg then -lat else lat in
  let bin = alat lsr 19 in
  if alat >= 0 && bin < merc_bins then begin
    let off = bin * merc_stride in
    let dl = float (alat - ((bin lsl 19) + 262_144)) in
    let y0 =
      Float.Array.unsafe_get merc_table off
      +. dl
         *. (Float.Array.unsafe_get merc_table (off + 1)
            +. dl
               *. (Float.Array.unsafe_get merc_table (off + 2)
                  +. (dl *. Float.Array.unsafe_get merc_table (off + 3))))
    in
    let y = if neg then -.y0 else y0 in
    let u = (y -. origin) /. scale in
    let t = Float.to_int u in
    let d = u -. float t in
    let ad = Float.abs d in
    let dist = if ad >=. 0.5 then 1.0 -. ad else ad in
    let eps = (Float.Array.unsafe_get merc_table (off + 4) /. scale) +. 1e-9 in
    if dist <=. 0.5 -. eps then
      if d >=. 0.5 then t + 1 else if d <=. -0.5 then t - 1 else t
    else
      round_to_int ((Mercator.y_of_lat (float lat *. 1e-7) -. origin) /. scale)
  end
  else round_to_int ((Mercator.y_of_lat (float lat *. 1e-7) -. origin) /. scale)

let[@inline always] fast_y_approx_err lat =
  let neg = lat < 0 in
  let alat = if neg then -lat else lat in
  let bin = alat lsr 19 in
  if alat >= 0 && bin < merc_bins then begin
    let off = bin * merc_stride in
    let dl = float (alat - ((bin lsl 19) + 262_144)) in
    let y0 =
      Float.Array.unsafe_get merc_table off
      +. dl
         *. (Float.Array.unsafe_get merc_table (off + 1)
            +. dl
               *. (Float.Array.unsafe_get merc_table (off + 2)
                  +. (dl *. Float.Array.unsafe_get merc_table (off + 3))))
    in
    ((if neg then -.y0 else y0), Float.Array.unsafe_get merc_table (off + 4))
  end
  else (Mercator.y_of_lat (float lat *. 1e-7), 0.)

external rust_tier_snap_single_i32_ba :
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int[@untagged]) ->
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (float[@unboxed]) ->
  (float[@unboxed]) ->
  (float[@unboxed]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int[@untagged])
  = "caml_osmg_tier_snap_single_i32_ba_byte" "caml_osmg_tier_snap_single_i32_ba"
[@@noalloc]

external rust_tier_snap_single_i32_ba_rel :
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int ->
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int ->
  int ->
  float ->
  float ->
  float ->
  int ->
  int ->
  int ->
  int ->
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int
  = "caml_osmg_tier_snap_single_i32_ba_rel_byte"
    "caml_osmg_tier_snap_single_i32_ba_rel"

external rust_project_y_tagged_n :
  int array -> int array -> (int[@untagged]) -> unit
  = "caml_osmg_project_y_tagged_n_byte" "caml_osmg_project_y_tagged_n"
[@@noalloc]

let simplify_py_key = Domain.DLS.new_key (fun () -> ref (Array.make 64 0))
let area_py_key = Domain.DLS.new_key (fun () -> ref (Array.make 64 0))
let shatter_builder_key = Domain.DLS.new_key Geom.Builder.create
let const_poly2 = [| 0; 1 |]

external rust_unproj_y_tagged : int array -> int array -> unit
  = "caml_osmg_unproj_y_tagged"
[@@noalloc]

external rust_unproj_y_tagged_sub :
  int array -> int array -> (int[@untagged]) -> (int[@untagged]) -> unit
  = "caml_osmg_unproj_y_tagged_sub_byte" "caml_osmg_unproj_y_tagged_sub"
[@@noalloc]

external rust_emit_ring_unproj_tagged :
  int array ->
  int array ->
  (int[@untagged]) ->
  int array ->
  int array ->
  int array ->
  unit
  = "caml_osmg_emit_ring_unproj_tagged_byte" "caml_osmg_emit_ring_unproj_tagged"
[@@noalloc]

external rust_project_grid_tagged :
  int array ->
  int array ->
  int array ->
  int array ->
  (float[@unboxed]) ->
  (float[@unboxed]) ->
  (float[@unboxed]) ->
  unit = "caml_osmg_project_grid_tagged_byte" "caml_osmg_project_grid_tagged"
[@@noalloc]

let snap_to g v =
  let h = g / 2 in
  (if v + h >= 0 then (v + h) / g else -((-(v + h) + g - 1) / g)) * g

(* Projected area (shoelace, units squared) of vertices [a, a + n) of a ring. *)
let ring_area xs ys a n =
  let s = ref 0. in
  for i = 0 to n - 1 do
    let j = if i = n - 1 then 0 else i + 1 in
    let xi = Array.unsafe_get xs (a + i) and yi = Array.unsafe_get ys (a + i) in
    let xj = Array.unsafe_get xs (a + j) and yj = Array.unsafe_get ys (a + j) in
    s := !s +. ((float xi *. float yj) -. (float xj *. float yi))
  done;
  !s /. 2.

let ring_area_indexed_off xs ys off idx =
  let n = Array.length idx in
  let s = ref 0. in
  for i = 0 to n - 1 do
    let j = if i = n - 1 then 0 else i + 1 in
    let ii = off + Array.unsafe_get idx i
    and jj = off + Array.unsafe_get idx j in
    let xi = Array.unsafe_get xs ii and yi = Array.unsafe_get ys ii in
    let xj = Array.unsafe_get xs jj and yj = Array.unsafe_get ys jj in
    s := !s +. ((float xi *. float yj) -. (float xj *. float yi))
  done;
  !s /. 2.

(* The kept vertices of one part [off .. off + len - 1], in projected coordinates:
   [None] if it vanishes. *)
let simplify_part_sub ~tolerance ~snap ~ring px py ~off ~len =
  let kept =
    if ring then Simplify.ring_arrays ~small:Drop ~tolerance px py ~off ~len
    else Simplify.line_arrays ~tolerance px py ~off ~len
  in
  let nk = Array.length kept in
  if not snap then
    begin if ring then
      if nk < 3 || ring_area_indexed_off px py off kept =. 0. then None
      else begin
        let xs = Array.make nk 0 and ys = Array.make nk 0 in
        for i = 0 to nk - 1 do
          let idx = off + Array.unsafe_get kept i in
          Array.unsafe_set xs i (Array.unsafe_get px idx);
          Array.unsafe_set ys i (Array.unsafe_get py idx)
        done;
        Some (xs, ys)
      end
    else if nk < 2 then None
    else begin
      let xs = Array.make nk 0 and ys = Array.make nk 0 in
      for i = 0 to nk - 1 do
        let idx = off + Array.unsafe_get kept i in
        Array.unsafe_set xs i (Array.unsafe_get px idx);
        Array.unsafe_set ys i (Array.unsafe_get py idx)
      done;
      Some (xs, ys)
    end
    end
  else begin
    let g = max 1 (int_of_float tolerance) in
    let ox = Grow_int.create_cap nk and oy = Grow_int.create_cap nk in
    for i = 0 to nk - 1 do
      let idx = off + Array.unsafe_get kept i in
      let x = snap_to g (Array.unsafe_get px idx)
      and y = snap_to g (Array.unsafe_get py idx) in
      let n = Grow_int.length ox in
      if n = 0 || Grow_int.last ox <> x || Grow_int.last oy <> y then begin
        Grow_int.add ox x;
        Grow_int.add oy y
      end
    done;
    let xs = Grow_int.to_array ox and ys = Grow_int.to_array oy in
    let n = Array.length xs in
    let xs, ys =
      if ring && n > 1 && xs.(0) = xs.(n - 1) && ys.(0) = ys.(n - 1) then
        (Array.sub xs 0 (n - 1), Array.sub ys 0 (n - 1))
      else (xs, ys)
    in
    let n = Array.length xs in
    if ring then
      if n < 3 || ring_area xs ys 0 n =. 0. then None else Some (xs, ys)
    else if n < 2 then None
    else Some (xs, ys)
  end

(* ---- Fill polygons kept valid ({!Topology}) ---- *)

(* Counts per class, summed over domains. *)
type topo_stats = {
  merged : int array; (* polygons whose rings sharing edges were merged *)
  merged_rings : int array; (* rings fewer after merging *)
  merged_outer : int array;
      (* of the polygons merged, those with a hole merged into the outer ring *)
  merge_refused : int array;
      (* rings sharing edges, left as they are (Topology.Refused) *)
  simplified : int array; (* polygons simplified, outer ring kept *)
  invalid_dp : int array; (* of which invalid after Douglas–Peucker *)
  source_invalid : int array;
      (* of which with an invalid source: left as Douglas–Peucker made them *)
  repaired : int array; (* of which repaired *)
  undecided : int array; (* of which valid after all (the quick test gave up) *)
  stuck : int array;
      (* of which not repaired: Topology.Stuck, or repeated vertices in the source *)
  added : int array; (* vertices kept by the repairs *)
  grid_invalid : int array;
      (* on a grid: polygons invalid there after the repair in 1e-7 degree *)
  grid_repaired : int array; (* of which repaired on the grid *)
  grid_added : int array; (* vertices kept by those *)
  grid_stuck : int array;
      (* of which not repaired, their source valid on the grid *)
  grid_source_invalid : int array;
      (* of which with a source invalid on the grid *)
  grid_anyway : int array; (* of those, repaired all the same *)
  grid_anyway_added : int array; (* vertices kept by those *)
  grid_inconsistent : int array;
      (* the check and the repair disagreeing (never expected) *)
  mutable merge_ns : int;
  mutable check_ns : int;
  mutable repair_ns : int;
  mutable grid_check_ns : int;
  mutable grid_repair_ns : int;
}

let new_topo_stats () =
  let z () = Array.make Style.count 0 in
  {
    merged = z ();
    merged_rings = z ();
    merged_outer = z ();
    merge_refused = z ();
    simplified = z ();
    invalid_dp = z ();
    source_invalid = z ();
    repaired = z ();
    undecided = z ();
    stuck = z ();
    added = z ();
    grid_invalid = z ();
    grid_repaired = z ();
    grid_added = z ();
    grid_stuck = z ();
    grid_source_invalid = z ();
    grid_anyway = z ();
    grid_anyway_added = z ();
    grid_inconsistent = z ();
    merge_ns = 0;
    check_ns = 0;
    repair_ns = 0;
    grid_check_ns = 0;
    grid_repair_ns = 0;
  }

let add_topo_stats ~into s =
  let add a b = Array.iteri (fun i v -> a.(i) <- a.(i) + v) b in
  add into.merged s.merged;
  add into.merged_rings s.merged_rings;
  add into.merged_outer s.merged_outer;
  add into.merge_refused s.merge_refused;
  add into.simplified s.simplified;
  add into.invalid_dp s.invalid_dp;
  add into.source_invalid s.source_invalid;
  add into.repaired s.repaired;
  add into.undecided s.undecided;
  add into.stuck s.stuck;
  add into.added s.added;
  add into.grid_invalid s.grid_invalid;
  add into.grid_repaired s.grid_repaired;
  add into.grid_added s.grid_added;
  add into.grid_stuck s.grid_stuck;
  add into.grid_source_invalid s.grid_source_invalid;
  add into.grid_anyway s.grid_anyway;
  add into.grid_anyway_added s.grid_anyway_added;
  add into.grid_inconsistent s.grid_inconsistent;
  into.merge_ns <- into.merge_ns + s.merge_ns;
  into.check_ns <- into.check_ns + s.check_ns;
  into.repair_ns <- into.repair_ns + s.repair_ns;
  into.grid_check_ns <- into.grid_check_ns + s.grid_check_ns;
  into.grid_repair_ns <- into.grid_repair_ns + s.grid_repair_ns

let clock_ns () = int_of_float (Unix.gettimeofday () *. 1e9)

(* The polygons of a fill with their rings sharing edges merged ({!Topology.merge_shared_edges});
   [None] when none changes. *)
let merge_shared ?topo ~cls ((closed, xs, ys, parts, polygons) : shape) :
    shape option =
  let np = Array.length polygons - 1 in
  let has_multi =
    if np <= 0 || Array.length parts <= Array.length polygons then false
    else
      let rec go p =
        if p >= np then false
        else if
          Array.unsafe_get polygons (p + 1) - Array.unsafe_get polygons p >= 2
        then true
        else go (p + 1)
      in
      go 0
  in
  if not has_multi then None
  else begin
    let t0 = clock_ns () in
    let result = Array.make np None and changed = ref false in
    for p = 0 to np - 1 do
      let r0 = polygons.(p) and r1 = polygons.(p + 1) in
      if r1 - r0 >= 2 then begin
        let rings =
          Array.init (r1 - r0) (fun k ->
              let a = parts.(r0 + k) and e = parts.(r0 + k + 1) in
              (Array.sub xs a (e - a), Array.sub ys a (e - a)))
        in
        match Topology.merge_shared_edges rings with
        | Topology.Unchanged -> ()
        | Refused ->
            Option.iter
              (fun t -> t.merge_refused.(cls) <- t.merge_refused.(cls) + 1)
              topo
        | Merged m ->
            changed := true;
            result.(p) <- Some m;
            Option.iter
              (fun t ->
                t.merged.(cls) <- t.merged.(cls) + 1;
                t.merged_rings.(cls) <-
                  t.merged_rings.(cls) + (r1 - r0 - Array.length m);
                (* The outer ring changed: a hole merged into it. *)
                let ox, oy = m.(0) and a = parts.(r0) and e = parts.(r0 + 1) in
                let len = e - a in
                if
                  not
                    (int_array_eq_sub ox xs a len
                    && int_array_eq_sub oy ys a len)
                then t.merged_outer.(cls) <- t.merged_outer.(cls) + 1)
              topo
      end
    done;
    let r =
      if not !changed then None
      else begin
        let ox = Grow_int.create ()
        and oy = Grow_int.create ()
        and oparts = Grow_int.create () in
        let opolys = Grow_int.create () in
        Grow_int.add oparts 0;
        Grow_int.add opolys 0;
        let ring (rx, ry) =
          Array.iteri
            (fun i x ->
              Grow_int.add ox x;
              Grow_int.add oy ry.(i))
            rx;
          Grow_int.add oparts (Grow_int.length ox)
        in
        for p = 0 to np - 1 do
          (match result.(p) with
          | Some m -> Array.iter ring m
          | None ->
              for k = polygons.(p) to polygons.(p + 1) - 1 do
                ring
                  ( Array.sub xs parts.(k) (parts.(k + 1) - parts.(k)),
                    Array.sub ys parts.(k) (parts.(k + 1) - parts.(k)) )
              done);
          Grow_int.add opolys (Grow_int.length oparts - 1)
        done;
        Some
          ( closed,
            Grow_int.to_array ox,
            Grow_int.to_array oy,
            Grow_int.to_array oparts,
            Grow_int.to_array opolys )
      end
    in
    Option.iter (fun t -> t.merge_ns <- t.merge_ns + (clock_ns () - t0)) topo;
    r
  end

(* The rings of polygon [r0, r1) of a fill simplified (Douglas–Peucker, each ring on its
   own, holes too small dropped), in longitude and latitude, with the repair to apply
   when the feature passes the size test (on the plain result, as before): when the
   simplified polygon is invalid ({!Topology.valid}, on the coordinates emitted) while its
   source is valid, the rings repaired ({!Topology.repair}; [None]: nothing to change).
   With [on_grid] (the grid points of longitudes and latitudes, as {!snap_full} computes
   them), the result is then checked and repaired on the grid (see [fix] below).
   [xs], [py]: the shape's longitudes and projected latitudes. [None]: the outer ring
   dropped. *)
let ring_area2 xs ys a n =
  let x0 = Array.unsafe_get xs a and y0 = Array.unsafe_get ys a in
  let s = ref 0 in
  for i = 1 to n - 2 do
    let xi = Array.unsafe_get xs (a + i) - x0 in
    let yi = Array.unsafe_get ys (a + i) - y0 in
    let x1 = Array.unsafe_get xs (a + i + 1) - x0 in
    let y1 = Array.unsafe_get ys (a + i + 1) - y0 in
    s := !s + ((xi * y1) - (x1 * yi))
  done;
  !s

let grid_rounds = 32

let simplify_polygon ?on_grid ?on_clean_grid (t : topo_stats) ~cls ~tolerance xs
    py parts r0 r1 =
  let nr = r1 - r0 in
  let simplify_one k =
    let a = Array.unsafe_get parts (r0 + k)
    and e = Array.unsafe_get parts (r0 + k + 1) in
    let m = e - a in
    if m < 3 then [||]
    else
      let idx =
        Simplify.ring_arrays ~small:Drop ~tolerance xs py ~off:a ~len:m
      in
      (* As simplify_part: a ring left with no area dropped. *)
      let n = Array.length idx in
      if n < 3 || ring_area_indexed_off xs py a idx =. 0. then [||] else idx
  in
  let kept =
    if nr = 1 then [| simplify_one 0 |] else Array.init nr simplify_one
  in
  if Array.length (Array.unsafe_get kept 0) = 0 then None
  else begin
    t.simplified.(cls) <- t.simplified.(cls) + 1;
    let emit_ring a idx =
      let n = Array.length idx in
      let rx = Array.make n 0 and ry = Array.make n 0 in
      rust_emit_ring_unproj_tagged xs py a idx rx ry;
      (rx, ry)
    in
    let live_arr, plain =
      if nr = 1 then
        ( [| 0 |],
          [| emit_ring (Array.unsafe_get parts r0) (Array.unsafe_get kept 0) |]
        )
      else begin
        let nlive = ref 0 in
        for k = 0 to nr - 1 do
          if Array.length (Array.unsafe_get kept k) > 0 then incr nlive
        done;
        let la = Array.make !nlive 0 in
        let pl = Array.make !nlive ([||], [||]) in
        let j = ref 0 in
        for k = 0 to nr - 1 do
          let idx = Array.unsafe_get kept k in
          if Array.length idx > 0 then begin
            Array.unsafe_set la !j k;
            Array.unsafe_set pl !j
              (emit_ring (Array.unsafe_get parts (r0 + k)) idx);
            incr j
          end
        done;
        (la, pl)
      end
    in
    (* The live rings whole, one after the other: built only when repair actually runs
       (< 1% of polygons). *)
    let whole_cache = ref None in
    let get_whole () =
      match !whole_cache with
      | Some w -> w
      | None ->
          let live = live_arr in
          let starts = Array.make (Array.length live + 1) 0 in
          Array.iteri
            (fun j k ->
              starts.(j + 1) <-
                starts.(j) + (parts.(r0 + k + 1) - parts.(r0 + k)))
            live;
          let n = starts.(Array.length live) in
          let px = Array.make n 0 and qy = Array.make n 0 in
          Array.iteri
            (fun j k ->
              let a = parts.(r0 + k) in
              Array.blit xs a px starts.(j) (starts.(j + 1) - starts.(j));
              Array.blit py a qy starts.(j) (starts.(j + 1) - starts.(j)))
            live;
          let oy = Array.make n 0 in
          rust_unproj_y_tagged qy oy;
          let w = (live, starts, n, px, qy, oy) in
          whole_cache := Some w;
          w
    in
    let keep_of_kept () =
      let live, starts, n, _, _, _ = get_whole () in
      let keep = Array.make n false in
      Array.iteri
        (fun j k ->
          Array.iter (fun i -> keep.(starts.(j) + i) <- true) kept.(k))
        live;
      keep
    in
    let emit_keep keep =
      let live, starts, _, px, _, oy = get_whole () in
      Array.mapi
        (fun j _ ->
          let a = starts.(j) and e = starts.(j + 1) in
          let l = ref [] in
          for v = e - 1 downto a do
            if keep.(v) then l := v :: !l
          done;
          let idx = Array.of_list !l in
          (Array.map (fun v -> px.(v)) idx, Array.map (fun v -> oy.(v)) idx))
        live
    in
    (* The repair in 1e-7 degree: the vertices kept when it changes the polygon. *)
    let fix_degrees () =
      let t0 = clock_ns () in
      let ok = Topology.valid plain in
      t.check_ns <- t.check_ns + (clock_ns () - t0);
      if ok then None
      else begin
        let t0 = clock_ns () in
        t.invalid_dp.(cls) <- t.invalid_dp.(cls) + 1;
        let _, starts, _, px, qy, oy = get_whole () in
        let repeated = ref false in
        for j = 0 to Array.length starts - 2 do
          let a = starts.(j) and e = starts.(j + 1) in
          for v = a to e - 1 do
            let w = if v + 1 = e then a else v + 1 in
            if px.(v) = px.(w) && oy.(v) = oy.(w) then repeated := true
          done
        done;
        let result =
          if !repeated then begin
            t.stuck.(cls) <- t.stuck.(cls) + 1;
            None
          end
          else begin
            let keep = keep_of_kept () in
            let poly = { Topology.rings = starts; px; py = qy; ox = px; oy } in
            match Topology.repair poly ~tolerance keep with
            | Valid ->
                t.undecided.(cls) <- t.undecided.(cls) + 1;
                None
            | Source_invalid ->
                t.source_invalid.(cls) <- t.source_invalid.(cls) + 1;
                None
            | Stuck ->
                t.stuck.(cls) <- t.stuck.(cls) + 1;
                None
            | Repaired added ->
                t.repaired.(cls) <- t.repaired.(cls) + 1;
                t.added.(cls) <- t.added.(cls) + added;
                Some keep
          end
        in
        t.repair_ns <- t.repair_ns + (clock_ns () - t0);
        result
      end
    in
    let fix () =
      let k1 = fix_degrees () in
      match on_grid with
      | None -> Option.map emit_keep k1
      | Some to_grid ->
          let t0 = clock_ns () in
          let rings1 = match k1 with Some k -> emit_keep k | None -> plain in
          let ok =
            if Array.length rings1 = 1 then begin
              let lon, lat = Array.unsafe_get rings1 0 in
              let gx, gy = to_grid lon lat in
              let n = Array.length gx in
              if
                n = 4
                &&
                let x0 = Array.unsafe_get gx 0 and y0 = Array.unsafe_get gy 0 in
                let x1 = Array.unsafe_get gx 1 and y1 = Array.unsafe_get gy 1 in
                let x2 = Array.unsafe_get gx 2 and y2 = Array.unsafe_get gy 2 in
                let x3 = Array.unsafe_get gx 3 and y3 = Array.unsafe_get gy 3 in
                let dx0 = x1 - x0 and dy0 = y1 - y0 in
                let dx1 = x2 - x1 and dy1 = y2 - y1 in
                let dx2 = x3 - x2 and dy2 = y3 - y2 in
                let dx3 = x0 - x3 and dy3 = y0 - y3 in
                let lim = 1_000_000_000 in
                abs dx0 < lim
                && abs dy0 < lim
                && abs dx1 < lim
                && abs dy1 < lim
                && abs dx2 < lim
                && abs dy2 < lim
                && abs dx3 < lim
                && abs dy3 < lim
                &&
                let c0 = (dx0 * dy1) - (dy0 * dx1)
                and c1 = (dx1 * dy2) - (dy1 * dx2)
                and c2 = (dx2 * dy3) - (dy2 * dx3)
                and c3 = (dx3 * dy0) - (dy3 * dx0) in
                (c0 > 0 && c1 > 0 && c2 > 0 && c3 > 0)
                || (c0 < 0 && c1 < 0 && c2 < 0 && c3 < 0)
              then begin
                (match on_clean_grid with Some cb -> cb gx gy | None -> ());
                true
              end
              else if Topology.is_clean_ring gx gy then
                if
                  n >= 3
                  && ring_area2 gx gy 0 n <> 0
                  && (n = 3
                     ||
                     match
                       Spatial_geom.Predicates.ring_self_intersects_arrays gx gy
                         n
                     with
                     | Some false -> true
                     | _ -> false)
                then begin
                  (match on_clean_grid with Some cb -> cb gx gy | None -> ());
                  true
                end
                else Topology.valid_on_grid_clean_defects gx gy
              else Topology.valid_on_grid_unclean gx gy
            end
            else
              Topology.valid_on_grid
                (Array.map (fun (lon, lat) -> to_grid lon lat) rings1)
          in
          t.grid_check_ns <- t.grid_check_ns + (clock_ns () - t0);
          if ok then Option.map (fun _ -> rings1) k1
          else begin
            let t0 = clock_ns () in
            t.grid_invalid.(cls) <- t.grid_invalid.(cls) + 1;
            let _, starts, _, px, qy, oy = get_whole () in
            let gx, gy = to_grid px oy in
            let poly =
              { Topology.rings = starts; px; py = qy; ox = gx; oy = gy }
            in
            let base = match k1 with Some k -> k | None -> keep_of_kept () in
            let keep = Array.copy base in
            let r =
              match Topology.repair ~on_grid:true poly ~tolerance keep with
              | Repaired added ->
                  t.grid_repaired.(cls) <- t.grid_repaired.(cls) + 1;
                  t.grid_added.(cls) <- t.grid_added.(cls) + added;
                  Some (emit_keep keep)
              | Valid ->
                  t.grid_inconsistent.(cls) <- t.grid_inconsistent.(cls) + 1;
                  Option.map (fun _ -> rings1) k1
              | Stuck ->
                  t.grid_stuck.(cls) <- t.grid_stuck.(cls) + 1;
                  Option.map (fun _ -> rings1) k1
              | Source_invalid -> (
                  t.grid_source_invalid.(cls) <- t.grid_source_invalid.(cls) + 1;
                  let keep = Array.copy base in
                  match
                    Topology.repair ~on_grid:true ~check_source:false
                      ~max_rounds:grid_rounds poly ~tolerance keep
                  with
                  | Repaired added ->
                      t.grid_anyway.(cls) <- t.grid_anyway.(cls) + 1;
                      t.grid_anyway_added.(cls) <-
                        t.grid_anyway_added.(cls) + added;
                      Some (emit_keep keep)
                  | Valid | Stuck | Source_invalid ->
                      Option.map (fun _ -> rings1) k1)
            in
            t.grid_repair_ns <- t.grid_repair_ns + (clock_ns () - t0);
            r
          end
    in
    Some (plain, fix)
  end

let simplify_fixes ?on_grid ?on_clean_grid ?topo ~tolerance ~snap
    ((closed, xs, ys, parts, polygons) : shape) :
    (shape * (int * (unit -> Topology.ring array option)) list) option =
  let n_all = Array.length ys in
  let py =
    if n_all <= 65_536 then begin
      let r = Domain.DLS.get simplify_py_key in
      let cur = !r in
      if Array.length cur >= n_all then cur
      else begin
        let next =
          Array.make (max 64 (min 65_536 (max n_all (2 * Array.length cur)))) 0
        in
        r := next;
        next
      end
    end
    else Array.make n_all 0
  in
  rust_project_y_tagged_n ys py n_all;
  let part a e ~ring =
    simplify_part_sub ~tolerance ~snap ~ring xs py ~off:a ~len:(e - a)
  in
  let n_parts = Array.length parts - 1 in
  let n_polys = Array.length polygons - 1 in
  (* Fast paths for single-ring polygons and single-part lines (avoid all Grow_int churn). *)
  if closed && n_polys = 1 && n_parts = 1 then begin
    let r0 = Array.unsafe_get polygons 0 and r1 = Array.unsafe_get polygons 1 in
    if r1 <= r0 then None
    else
      match topo with
      | Some (t, cls) when not snap -> (
          match
            simplify_polygon ?on_grid ?on_clean_grid t ~cls ~tolerance xs py
              parts r0 r1
          with
          | None -> None
          | Some (rings, fix) ->
              let rx, ry = Array.unsafe_get rings 0 in
              Some
                ( (true, rx, ry, [| 0; Array.length rx |], [| 0; 1 |]),
                  [ (0, fix) ] ))
      | _ -> (
          match
            part
              (Array.unsafe_get parts r0)
              (Array.unsafe_get parts (r0 + 1))
              ~ring:true
          with
          | None -> None
          | Some (px, qy) ->
              let m = Array.length px in
              rust_unproj_y_tagged qy qy;
              Some ((true, px, qy, [| 0; m |], [| 0; 1 |]), []))
  end
  else if (not closed) && n_parts = 1 then begin
    let a = Array.unsafe_get parts 0 and e = Array.unsafe_get parts 1 in
    if e - a < 2 then None
    else
      match part a e ~ring:false with
      | None -> None
      | Some (px, qy) ->
          let m = Array.length px in
          rust_unproj_y_tagged qy qy;
          Some ((false, px, qy, [| 0; m |], [| 0 |]), [])
  end
  else begin
    let fixes = ref [] in
    let ox = Grow_int.create_cap (min n_all 64)
    and oy = Grow_int.create_cap (min n_all 64) in
    let oparts = Grow_int.create_cap (max 2 (n_parts + 1)) in
    let opolys =
      Grow_int.create_cap (if closed then max 2 (n_polys + 1) else 1)
    in
    Grow_int.add oparts 0;
    Grow_int.add opolys 0;
    let append (px, qy) =
      let m = Array.length px in
      let base = Grow_int.length ox in
      Grow_int.ensure ox (base + m);
      Grow_int.ensure oy (base + m);
      Array.blit px 0 ox.Grow_int.a base m;
      rust_unproj_y_tagged_sub qy oy.Grow_int.a base m;
      ox.Grow_int.n <- base + m;
      oy.Grow_int.n <- base + m;
      Grow_int.add oparts (base + m)
    in
    (* A ring already in longitude and latitude. *)
    let append_lat (px, lat) =
      let m = Array.length px in
      let base = Grow_int.length ox in
      Grow_int.ensure ox (base + m);
      Grow_int.ensure oy (base + m);
      Array.blit px 0 ox.Grow_int.a base m;
      Array.blit lat 0 oy.Grow_int.a base m;
      ox.Grow_int.n <- base + m;
      oy.Grow_int.n <- base + m;
      Grow_int.add oparts (base + m)
    in
    if closed then
      for p = 0 to n_polys - 1 do
        let r0 = Array.unsafe_get polygons p
        and r1 = Array.unsafe_get polygons (p + 1) in
        if r1 > r0 then
          match topo with
          | Some (t, cls) when not snap -> (
              match
                simplify_polygon ?on_grid t ~cls ~tolerance xs py parts r0 r1
              with
              | None -> ()
              | Some (rings, fix) ->
                  fixes := (Grow_int.length opolys - 1, fix) :: !fixes;
                  for j = 0 to Array.length rings - 1 do
                    append_lat (Array.unsafe_get rings j)
                  done;
                  Grow_int.add opolys (Grow_int.length oparts - 1))
          | _ -> (
              match
                part
                  (Array.unsafe_get parts r0)
                  (Array.unsafe_get parts (r0 + 1))
                  ~ring:true
              with
              | None -> ()
              | Some outer ->
                  append outer;
                  for k = r0 + 1 to r1 - 1 do
                    Option.iter append
                      (part (Array.unsafe_get parts k)
                         (Array.unsafe_get parts (k + 1))
                         ~ring:true)
                  done;
                  Grow_int.add opolys (Grow_int.length oparts - 1))
      done
    else
      for k = 0 to n_parts - 1 do
        let a = Array.unsafe_get parts k
        and e = Array.unsafe_get parts (k + 1) in
        if e - a >= 2 then Option.iter append (part a e ~ring:false)
      done;
    if Grow_int.length oparts = 1 then None
    else
      Some
        ( ( closed,
            Grow_int.to_array ox,
            Grow_int.to_array oy,
            Grow_int.to_array oparts,
            if closed then Grow_int.to_array opolys else [| 0 |] ),
          List.rev !fixes )
  end

(* The repairs of [simplify_fixes] applied: the polygons they change replaced. *)
let apply_fixes ((closed, xs, ys, parts, polygons) as shape : shape) fixes :
    shape =
  if List.is_empty fixes then shape
  else begin
    let np = Array.length polygons - 1 in
    let fixed = Array.make (max 0 np) None and any = ref false in
    List.iter
      (fun (p, fix) ->
        match fix () with
        | Some rings ->
            fixed.(p) <- Some rings;
            any := true
        | None -> ())
      fixes;
    if not !any then shape
    else begin
      let ox = Grow_int.create ()
      and oy = Grow_int.create ()
      and oparts = Grow_int.create () in
      let opolys = Grow_int.create () in
      Grow_int.add oparts 0;
      Grow_int.add opolys 0;
      let ring (rx, ry) =
        Array.iteri
          (fun i x ->
            Grow_int.add ox x;
            Grow_int.add oy ry.(i))
          rx;
        Grow_int.add oparts (Grow_int.length ox)
      in
      for p = 0 to np - 1 do
        (match fixed.(p) with
        | Some rings -> Array.iter ring rings
        | None ->
            for k = polygons.(p) to polygons.(p + 1) - 1 do
              ring
                ( Array.sub xs parts.(k) (parts.(k + 1) - parts.(k)),
                  Array.sub ys parts.(k) (parts.(k + 1) - parts.(k)) )
            done);
        Grow_int.add opolys (Grow_int.length oparts - 1)
      done;
      ( closed,
        Grow_int.to_array ox,
        Grow_int.to_array oy,
        Grow_int.to_array oparts,
        Grow_int.to_array opolys )
    end
  end

(* Area of a multipolygon in projected units squared: outer rings minus holes. *)
let area ((_, xs, ys, parts, polygons) : shape) =
  let n = Array.length ys in
  let py =
    if n <= 65_536 then begin
      let r = Domain.DLS.get area_py_key in
      let cur = !r in
      if Array.length cur >= n then cur
      else begin
        let next =
          Array.make (max 64 (min 65_536 (max n (2 * Array.length cur)))) 0
        in
        r := next;
        next
      end
    end
    else Array.make n 0
  in
  rust_project_y_tagged_n ys py n;
  let total = ref 0. in
  for p = 0 to Array.length polygons - 2 do
    let r0 = Array.unsafe_get polygons p
    and r1 = Array.unsafe_get polygons (p + 1) in
    for k = r0 to r1 - 1 do
      let pk = Array.unsafe_get parts k
      and pk1 = Array.unsafe_get parts (k + 1) in
      let a = Float.abs (ring_area xs py pk (pk1 - pk)) in
      total := !total +. if k = r0 then a else -.a
    done
  done;
  !total

let floor_div a b = if a >= 0 then a / b else -((-a + b - 1) / b)

let clip_lines_shifted ~cell ~ox ~oy (lines : Geom.Coords.t list) =
  let lines = Array.of_list lines in
  let x0 = ref max_int
  and y0 = ref max_int
  and x1 = ref min_int
  and y1 = ref min_int in
  Array.iter
    (fun c ->
      for v = 0 to Geom.Coords.length c - 1 do
        let x = Geom.Coords.x c v and y = Geom.Coords.y c v in
        x0 := min !x0 x;
        x1 := max !x1 x;
        y0 := min !y0 y;
        y1 := max !y1 y
      done)
    lines;
  let i0 = floor_div (!x0 - ox) cell and i1 = floor_div (!x1 - ox) cell in
  let j0 = floor_div (!y0 - oy) cell and j1 = floor_div (!y1 - oy) cell in
  let width = i1 - i0 + 1 and height = j1 - j0 + 1 in
  (* Cell [i] (closed) touches the coordinates [a, b] for i in [floor ((a - 1) / cell),
     floor (b / cell)]. *)
  let range cell a b lo hi =
    (max lo (floor_div (a - 1) cell), min hi (floor_div b cell))
  in
  let emit_cell key segs_rev =
    let i = i0 + (key mod width) and j = j0 + (key / width) in
    let r =
      {
        Clip.xmin = (i * cell) + ox;
        xmax = ((i + 1) * cell) + ox;
        ymin = (j * cell) + oy;
        ymax = ((j + 1) * cell) + oy;
      }
    in
    let b = Geom.Builder.create () in
    (* Segments in order (line, then segment): clip each run of consecutive ones. *)
    let run k first last =
      Clip.line r
        (Geom.Coords.sub lines.(k) ~pos:first ~len:(last - first + 2))
        b
    in
    let rec go k first last = function
      | (k', s) :: rest when k' = k && s = last + 1 -> go k first s rest
      | (k', s) :: rest ->
          run k first last;
          go k' s s rest
      | [] -> run k first last
    in
    (match List.rev segs_rev with (k, s) :: rest -> go k s s rest | [] -> ());
    if Geom.Builder.num_parts b > 0 then Some (Geom.Builder.multi_line b)
    else None
  in
  if width * height <= 64 then begin
    let ncells = width * height in
    let cells = Array.make ncells [] in
    for k = 0 to Array.length lines - 1 do
      let c = Array.unsafe_get lines k in
      for s = 0 to Geom.Coords.length c - 2 do
        let xa = Geom.Coords.x c s and ya = Geom.Coords.y c s in
        let xb = Geom.Coords.x c (s + 1) and yb = Geom.Coords.y c (s + 1) in
        let ia, ib = range cell (min xa xb - ox) (max xa xb - ox) i0 i1
        and ja, jb = range cell (min ya yb - oy) (max ya yb - oy) j0 j1 in
        for j = ja to jb do
          let row_off = (j - j0) * width in
          for i = ia to ib do
            let key = row_off + (i - i0) in
            Array.unsafe_set cells key ((k, s) :: Array.unsafe_get cells key)
          done
        done
      done
    done;
    let out = ref [] in
    for key = ncells - 1 downto 0 do
      let segs = Array.unsafe_get cells key in
      if not (List.is_empty segs) then
        match emit_cell key segs with
        | Some ml -> out := ml :: !out
        | None -> ()
    done;
    !out
  end
  else begin
    let module Int_tbl = Fast_int_tbl in
    let cells = Int_tbl.create 64 in
    Array.iteri
      (fun k c ->
        for s = 0 to Geom.Coords.length c - 2 do
          let xa = Geom.Coords.x c s and ya = Geom.Coords.y c s in
          let xb = Geom.Coords.x c (s + 1) and yb = Geom.Coords.y c (s + 1) in
          let ia, ib = range cell (min xa xb - ox) (max xa xb - ox) i0 i1
          and ja, jb = range cell (min ya yb - oy) (max ya yb - oy) j0 j1 in
          for j = ja to jb do
            for i = ia to ib do
              let key = ((j - j0) * width) + (i - i0) in
              match Int_tbl.find_opt cells key with
              | Some l -> l := (k, s) :: !l
              | None -> Int_tbl.add cells key (ref [ (k, s) ])
            done
          done
        done)
      lines;
    let keys =
      List.sort Int.compare
        (Int_tbl.fold (fun key _ acc -> key :: acc) cells [])
    in
    List.filter_map (fun key -> emit_cell key !(Int_tbl.find cells key)) keys
  end

let shatter_lines_arrays ~cell ~ox ~oy ~i0 ~i1 ~j0 ~j1 closed xs ys parts =
  let nparts = Array.length parts - 1 in
  let width = i1 - i0 + 1 and height = j1 - j0 + 1 in
  let pxs, pys, ppos, plen =
    if closed then begin
      let pxs = Array.make nparts [||] and pys = Array.make nparts [||] in
      let ppos = Array.make nparts 0 and plen = Array.make nparts 0 in
      for k = 0 to nparts - 1 do
        let a = Array.unsafe_get parts k
        and n = Array.unsafe_get parts (k + 1) - Array.unsafe_get parts k in
        let rx = Array.make (n + 1) 0 and ry = Array.make (n + 1) 0 in
        Array.blit xs a rx 0 n;
        Array.blit ys a ry 0 n;
        if n > 0 then begin
          Array.unsafe_set rx n (Array.unsafe_get xs a);
          Array.unsafe_set ry n (Array.unsafe_get ys a)
        end;
        Array.unsafe_set pxs k rx;
        Array.unsafe_set pys k ry;
        Array.unsafe_set plen k (n + 1)
      done;
      (pxs, pys, ppos, plen)
    end
    else begin
      let pxs = Array.make nparts xs and pys = Array.make nparts ys in
      let ppos = Array.make nparts 0 and plen = Array.make nparts 0 in
      for k = 0 to nparts - 1 do
        let a = Array.unsafe_get parts k
        and e = Array.unsafe_get parts (k + 1) in
        Array.unsafe_set ppos k a;
        Array.unsafe_set plen k (e - a)
      done;
      (pxs, pys, ppos, plen)
    end
  in
  let range cell a b lo hi =
    (max lo (floor_div (a - 1) cell), min hi (floor_div b cell))
  in
  let b =
    if Array.length xs <= 65_536 then Domain.DLS.get shatter_builder_key
    else Geom.Builder.create ()
  in
  Geom.Builder.clear b;
  let emit_cell key segs_rev =
    let i = i0 + (key mod width) and j = j0 + (key / width) in
    let r =
      {
        Clip.xmin = (i * cell) + ox;
        xmax = ((i + 1) * cell) + ox;
        ymin = (j * cell) + oy;
        ymax = ((j + 1) * cell) + oy;
      }
    in
    Geom.Builder.clear b;
    let run k first last =
      let lx = Array.unsafe_get pxs k
      and ly = Array.unsafe_get pys k
      and off = Array.unsafe_get ppos k in
      Clip.line_arrays r lx ly ~pos:(off + first) ~len:(last - first + 2) b
    in
    let rec go k first last = function
      | (k', s) :: rest when k' = k && s = last + 1 -> go k first s rest
      | (k', s) :: rest ->
          run k first last;
          go k' s s rest
      | [] -> run k first last
    in
    (match List.rev segs_rev with (k, s) :: rest -> go k s s rest | [] -> ());
    if Geom.Builder.num_parts b > 0 then Some (of_builder_line b, None)
    else None
  in
  if width * height <= 64 then begin
    let ncells = width * height in
    let cells = Array.make ncells [] in
    for k = 0 to nparts - 1 do
      let lx = Array.unsafe_get pxs k
      and ly = Array.unsafe_get pys k
      and off = Array.unsafe_get ppos k
      and n = Array.unsafe_get plen k in
      for s = 0 to n - 2 do
        let xa = Array.unsafe_get lx (off + s)
        and ya = Array.unsafe_get ly (off + s) in
        let xb = Array.unsafe_get lx (off + s + 1)
        and yb = Array.unsafe_get ly (off + s + 1) in
        let ia, ib = range cell (min xa xb - ox) (max xa xb - ox) i0 i1
        and ja, jb = range cell (min ya yb - oy) (max ya yb - oy) j0 j1 in
        for j = ja to jb do
          let row_off = (j - j0) * width in
          for i = ia to ib do
            let key = row_off + (i - i0) in
            Array.unsafe_set cells key ((k, s) :: Array.unsafe_get cells key)
          done
        done
      done
    done;
    let out = ref [] in
    for key = ncells - 1 downto 0 do
      let segs = Array.unsafe_get cells key in
      if not (List.is_empty segs) then
        match emit_cell key segs with
        | Some item -> out := item :: !out
        | None -> ()
    done;
    !out
  end
  else begin
    let module Int_tbl = Fast_int_tbl in
    let cells = Int_tbl.create 64 in
    for k = 0 to nparts - 1 do
      let lx = Array.unsafe_get pxs k
      and ly = Array.unsafe_get pys k
      and off = Array.unsafe_get ppos k
      and n = Array.unsafe_get plen k in
      for s = 0 to n - 2 do
        let xa = Array.unsafe_get lx (off + s)
        and ya = Array.unsafe_get ly (off + s) in
        let xb = Array.unsafe_get lx (off + s + 1)
        and yb = Array.unsafe_get ly (off + s + 1) in
        let ia, ib = range cell (min xa xb - ox) (max xa xb - ox) i0 i1
        and ja, jb = range cell (min ya yb - oy) (max ya yb - oy) j0 j1 in
        for j = ja to jb do
          let row_off = (j - j0) * width in
          for i = ia to ib do
            let key = row_off + (i - i0) in
            match Int_tbl.find_opt cells key with
            | Some l -> l := (k, s) :: !l
            | None -> Int_tbl.add cells key (ref [ (k, s) ])
          done
        done
      done
    done;
    let keys =
      List.sort Int.compare
        (Int_tbl.fold (fun key _ acc -> key :: acc) cells [])
    in
    List.filter_map (fun key -> emit_cell key !(Int_tbl.find cells key)) keys
  end

(* The pieces of a shape on the grid of [cell] units (shifted by [(ox, oy)]), or [None]
   when it lies in one cell. Pieces of polygons come with their cell and, per polygon of
   the piece, the polygon of the shape it was cut from. *)
let shatter_full ~cell ?(ox = 0) ?(oy = 0) ~outline_only
    ((closed, xs, ys, parts, polygons) : shape) :
    (shape * (Clip.rect * int array) option) list option =
  let x0, y0, x1, y1 = bounds xs ys in
  let i0 = floor_div (x0 - ox) cell and i1 = floor_div (x1 - ox) cell in
  let j0 = floor_div (y0 - oy) cell and j1 = floor_div (y1 - oy) cell in
  if i0 = i1 && j0 = j1 then None
  else if closed && not outline_only then begin
    let mp = multi_polygon xs ys parts polygons in
    let np = Geom.Multi_polygon.num_polygons mp in
    let nj = j1 - j0 + 1 and ni = i1 - i0 + 1 in
    let dense = ni <= 64 && nj <= 64 && ni * nj <= 64 in
    let pieces = if dense then Array.make_matrix nj ni None else [||] in
    let sparse = ref [] in
    let record j i item =
      if dense then pieces.(j - j0).(i - i0) <- Some item
      else sparse := (j, i, item) :: !sparse
    in
    let b =
      if Array.length xs <= 65_536 then Domain.DLS.get shatter_builder_key
      else Geom.Builder.create ()
    in
    Geom.Builder.clear b;
    if np = 1 then begin
      let poly0 = Geom.Multi_polygon.polygon mp 0 in
      let src0 = [| 0 |] in
      for i = i0 to i1 do
        let xmin = (i * cell) + ox and xmax = ((i + 1) * cell) + ox in
        let col = Clip.column ~xmin ~xmax poly0 in
        for j = j0 to j1 do
          let ymin = (j * cell) + oy and ymax = ((j + 1) * cell) + oy in
          let r = { Clip.xmin; xmax; ymin; ymax } in
          Geom.Builder.clear b;
          if Clip.polygon_in_column r col b && Geom.Builder.num_polygons b > 0
          then record j i (of_builder_polygon b, Some (r, src0))
        done
      done
    end
    else begin
      let bx0 = Array.make np 0 and bx1 = Array.make np 0 in
      let by0 = Array.make np 0 and by1 = Array.make np 0 in
      for p = 0 to np - 1 do
        let r0 = Array.unsafe_get polygons p in
        let a = Array.unsafe_get parts r0
        and e = Array.unsafe_get parts (r0 + 1) in
        let lx0 = ref max_int
        and lx1 = ref min_int
        and ly0 = ref max_int
        and ly1 = ref min_int in
        for v = a to e - 1 do
          let x = Array.unsafe_get xs v and y = Array.unsafe_get ys v in
          if x < !lx0 then lx0 := x;
          if x > !lx1 then lx1 := x;
          if y < !ly0 then ly0 := y;
          if y > !ly1 then ly1 := y
        done;
        Array.unsafe_set bx0 p !lx0;
        Array.unsafe_set bx1 p !lx1;
        Array.unsafe_set by0 p !ly0;
        Array.unsafe_set by1 p !ly1
      done;
      let src = Grow_int.create () in
      for i = i0 to i1 do
        let xmin = (i * cell) + ox and xmax = ((i + 1) * cell) + ox in
        let cols_rev = ref [] in
        let col_y0 = ref max_int and col_y1 = ref min_int in
        for p = 0 to np - 1 do
          if Array.unsafe_get bx1 p >= xmin && Array.unsafe_get bx0 p <= xmax
          then begin
            let py0 = Array.unsafe_get by0 p and py1 = Array.unsafe_get by1 p in
            if py0 < !col_y0 then col_y0 := py0;
            if py1 > !col_y1 then col_y1 := py1;
            cols_rev :=
              ( p,
                py0,
                py1,
                Clip.column ~xmin ~xmax (Geom.Multi_polygon.polygon mp p) )
              :: !cols_rev
          end
        done;
        match !cols_rev with
        | [] -> ()
        | _ ->
            let columns = List.rev !cols_rev in
            let ja = max j0 (floor_div (!col_y0 - oy) cell) in
            let jb = min j1 (floor_div (!col_y1 - oy) cell) in
            for j = ja to jb do
              let ymin = (j * cell) + oy and ymax = ((j + 1) * cell) + oy in
              let r = { Clip.xmin; xmax; ymin; ymax } in
              Geom.Builder.clear b;
              src.Grow_int.n <- 0;
              List.iter
                (fun (p, py0, py1, col) ->
                  if py1 >= ymin && py0 <= ymax then
                    if Clip.polygon_in_column r col b then Grow_int.add src p)
                columns;
              if Geom.Builder.num_polygons b > 0 then
                record j i
                  ( of_builder_polygon b,
                    Some (r, Array.sub src.Grow_int.a 0 src.Grow_int.n) )
            done
      done
    end;
    if dense then begin
      let out = ref [] in
      for j = nj - 1 downto 0 do
        let row = Array.unsafe_get pieces j in
        for i = ni - 1 downto 0 do
          match Array.unsafe_get row i with
          | Some item -> out := item :: !out
          | None -> ()
        done
      done;
      Some !out
    end
    else
      let sorted =
        List.sort
          (fun (j1, i1, _) (j2, i2, _) ->
            let c = Int.compare j1 j2 in
            if c <> 0 then c else Int.compare i1 i2)
          !sparse
      in
      Some (List.map (fun (_, _, item) -> item) sorted)
  end
  else
    Some (shatter_lines_arrays ~cell ~ox ~oy ~i0 ~i1 ~j0 ~j1 closed xs ys parts)

let clip_lines ~cell lines = clip_lines_shifted ~cell ~ox:0 ~oy:0 lines

(* ---- The grid of map chunk format v3 ---- *)

type grid = { frame : Map_pack.frame; quantum : float }

let grid_x g lon = round_to_int (Map_pack.x_of_lon g.frame lon /. g.quantum)
let grid_y g lat = fast_y_rounded ~origin:g.frame.origin_y ~scale:g.quantum lat

let lon_of_grid g x =
  round_to_int
    (Mercator.lon_of_x ((float x *. g.quantum) +. g.frame.origin_x) *. 1e7)

let lat_of_grid g y =
  round_to_int
    (Mercator.lat_of_y ((float y *. g.quantum) +. g.frame.origin_y) *. 1e7)

(* Square cells of grid_m Mercator metres (the quantum is in Mercator metres too): grid_px
   pixels on the screen at the tier's detail zoom, whatever the frame's latitude, up to
   the rounding to a whole number of quanta. The cells in 1e-7 degree were as wide but
   1 / cos lat times as tall; squares of their area (sides of grid_m / sqrt (cos lat0),
   lat0 the frame's origin's) were measured too (bench/m10-france.md, "Square cells
   adopted"). *)
let grid_cell g tier = int_of_float (Float.round (grid_m tier /. g.quantum))

let grid_cell_origin g =
  ( -Float.to_int (Float.round (g.frame.origin_x /. g.quantum)),
    -Float.to_int (Float.round (g.frame.origin_y /. g.quantum)) )

type snap_stats = {
  rings : int array;
  rings_dropped : int array;
  holes_dropped : int array;
  line_parts : int array;
  line_parts_dropped : int array;
  features_dropped : int array;
  vertices_removed : int array;
  self_intersecting : int array;
  self_intersecting_before : int array;
  undecided : int array;
  rings_meet : int array;
  rings_meet_before : int array;
  invalid_before : int array;
  invalid_before_made : int array;
  fallback : int array;
  fallback_whole : int array;
  fallback_pieces : int array;
  fallback_inexact : int array;
  fallback_unmatched : int array;
  fallback_dropped : int array;
  fallback_flipped : int array;
  fallback_flipped_area2 : int array;
  fallback_earcut_exact : int array;
  grid_invalid : int array;
  grid_contacts : int array;
  grid_valid_inexact : int array;
  pieces_inexact : int array;
  kept_whole : int array;
  kept_whole_too_big : int array;
  mutable diagnostic_ns : int;
  mutable fallback_ns : int;
  mutable pieces_ns : int;
}

let new_snap_stats () =
  let z () = Array.make Style.count 0 in
  {
    rings = z ();
    rings_dropped = z ();
    holes_dropped = z ();
    line_parts = z ();
    line_parts_dropped = z ();
    features_dropped = z ();
    vertices_removed = z ();
    self_intersecting = z ();
    self_intersecting_before = z ();
    undecided = z ();
    rings_meet = z ();
    rings_meet_before = z ();
    invalid_before = z ();
    invalid_before_made = z ();
    fallback = z ();
    fallback_whole = z ();
    fallback_pieces = z ();
    fallback_inexact = z ();
    fallback_unmatched = z ();
    fallback_dropped = z ();
    fallback_flipped = z ();
    fallback_flipped_area2 = z ();
    fallback_earcut_exact = z ();
    grid_invalid = z ();
    grid_contacts = z ();
    grid_valid_inexact = z ();
    pieces_inexact = z ();
    kept_whole = z ();
    kept_whole_too_big = z ();
    diagnostic_ns = 0;
    fallback_ns = 0;
    pieces_ns = 0;
  }

let add_snap_stats ~into s =
  let add a b = Array.iteri (fun i v -> a.(i) <- a.(i) + v) b in
  add into.rings s.rings;
  add into.rings_dropped s.rings_dropped;
  add into.holes_dropped s.holes_dropped;
  add into.line_parts s.line_parts;
  add into.line_parts_dropped s.line_parts_dropped;
  add into.features_dropped s.features_dropped;
  add into.vertices_removed s.vertices_removed;
  add into.self_intersecting s.self_intersecting;
  add into.self_intersecting_before s.self_intersecting_before;
  add into.undecided s.undecided;
  add into.rings_meet s.rings_meet;
  add into.rings_meet_before s.rings_meet_before;
  add into.invalid_before s.invalid_before;
  add into.invalid_before_made s.invalid_before_made;
  add into.fallback s.fallback;
  add into.fallback_whole s.fallback_whole;
  add into.fallback_pieces s.fallback_pieces;
  add into.fallback_inexact s.fallback_inexact;
  add into.fallback_unmatched s.fallback_unmatched;
  add into.fallback_dropped s.fallback_dropped;
  add into.fallback_flipped s.fallback_flipped;
  add into.fallback_flipped_area2 s.fallback_flipped_area2;
  add into.fallback_earcut_exact s.fallback_earcut_exact;
  add into.grid_invalid s.grid_invalid;
  add into.grid_contacts s.grid_contacts;
  add into.grid_valid_inexact s.grid_valid_inexact;
  add into.pieces_inexact s.pieces_inexact;
  add into.kept_whole s.kept_whole;
  add into.kept_whole_too_big s.kept_whole_too_big;
  into.pieces_ns <- into.pieces_ns + s.pieces_ns;
  into.diagnostic_ns <- into.diagnostic_ns + s.diagnostic_ns;
  into.fallback_ns <- into.fallback_ns + s.fallback_ns

let now_ns () = int_of_float (Unix.gettimeofday () *. 1e9)

(* Twice the signed area of vertices [a, a + n) of a ring, exactly (coordinates relative
   to the first vertex, so that the products stay far from overflow). *)
(* The vertices of a snapped ring kept by the cleanup, as indices into it: a vertex equal
   to the previous one is dropped, and so is the tip of a spike (a vertex whose two
   neighbours are equal: an edge walked there and back), again until none is left, across
   the ring's closing too. The first vertex of each run of equal ones is kept. *)
let clean_ring = Topology.clean_ring

(* The vertices of a snapped line kept: those different from the previous one.
   [None] when every vertex is kept (zero allocation). *)
let clean_line_opt (xs : int array) (ys : int array) =
  let n = Array.length xs in
  if n <= 1 then None
  else begin
    let i = ref 1 in
    while
      !i < n
      && not
           (Array.unsafe_get xs !i = Array.unsafe_get xs (!i - 1)
           && Array.unsafe_get ys !i = Array.unsafe_get ys (!i - 1))
    do
      incr i
    done;
    if !i = n then None
    else begin
      let k = Array.make n 0 in
      for j = 0 to !i - 1 do
        Array.unsafe_set k j j
      done;
      let m = ref !i in
      for j = !i + 1 to n - 1 do
        let prev = Array.unsafe_get k (!m - 1) in
        if
          Array.unsafe_get xs prev <> Array.unsafe_get xs j
          || Array.unsafe_get ys prev <> Array.unsafe_get ys j
        then begin
          Array.unsafe_set k !m j;
          incr m
        end
      done;
      Some (Array.sub k 0 !m)
    end
  end

let clean_line xs ys =
  match clean_line_opt xs ys with
  | None -> Array.init (Array.length xs) Fun.id
  | Some k -> k

(* A ring of fill crossing or touching itself (Predicates.ring_self_intersects; [None]:
   undecided within its work budget), consecutive repeated vertices removed first. *)
let self_intersects xs ys =
  let len = Array.length xs in
  let rec repeated i =
    i < len && ((xs.(i) = xs.(i - 1) && ys.(i) = ys.(i - 1)) || repeated (i + 1))
  in
  if not (repeated 1) then begin
    (* Nothing repeated (a ring cleaned already): the same test on the arrays as they
       are, without copies. *)
    let n =
      if len > 1 && xs.(0) = xs.(len - 1) && ys.(0) = ys.(len - 1) then len - 1
      else len
    in
    if n < 3 then Some false
    else Spatial_geom.Predicates.ring_self_intersects_arrays xs ys n
  end
  else
    let k = clean_line xs ys in
    let n = Array.length k in
    let n =
      if n > 1 && xs.(k.(0)) = xs.(k.(n - 1)) && ys.(k.(0)) = ys.(k.(n - 1))
      then n - 1
      else n
    in
    if n < 3 then Some false
    else
      Spatial_geom.Predicates.ring_self_intersects_arrays
        (Array.init n (fun i -> xs.(k.(i))))
        (Array.init n (fun i -> ys.(k.(i))))
        n

(* Two different rings of a polygon meeting (touching or crossing), [None]: undecided
   within the work budget ({!Topology.rings_meet}). *)
let rings_meet = Topology.rings_meet

let orient2 xs ys a b c =
  ((xs.(b) - xs.(a)) * (ys.(c) - ys.(a)))
  - ((xs.(c) - xs.(a)) * (ys.(b) - ys.(a)))

(* Twice the area of a polygon (vertices [0, n), rings at [rings]): outer ring minus
   holes. *)
let polygon_area2 xs ys rings =
  let t = ref 0 in
  for k = 0 to Array.length rings - 2 do
    let a = abs (ring_area2 xs ys rings.(k) (rings.(k + 1) - rings.(k))) in
    t := !t + if k = 0 then a else -a
  done;
  !t

let earcut xs ys rings =
  Build.triangles_arrays xs ys rings [| 0; Array.length rings - 1 |]

(* Exact 128-bit signed arithmetic for continent/antimeridian-spanning 1e-7 deg
   polygons where dx * dy can exceed OCaml's 63-bit signed int (4.61e18). *)
let add128 (hi1, lo1) (hi2, lo2) =
  let lo = Int64.add lo1 lo2 in
  let carry = if Int64.unsigned_compare lo lo1 < 0 then 1L else 0L in
  (Int64.add (Int64.add hi1 hi2) carry, lo)

let neg128 (hi, lo) =
  if Int64.equal lo 0L then (Int64.neg hi, 0L)
  else (Int64.lognot hi, Int64.neg lo)

let sub128 a b = add128 a (neg128 b)

let mul64_128 a b =
  let neg_a = Int64.compare a 0L < 0 and neg_b = Int64.compare b 0L < 0 in
  let neg = not (Bool.equal neg_a neg_b) in
  let ua = if neg_a then Int64.neg a else a in
  let ub = if neg_b then Int64.neg b else b in
  let mask32 = 0xffff_ffffL in
  let a0 = Int64.logand ua mask32 and a1 = Int64.shift_right_logical ua 32 in
  let b0 = Int64.logand ub mask32 and b1 = Int64.shift_right_logical ub 32 in
  let p00 = Int64.mul a0 b0 in
  let p01 = Int64.mul a0 b1 in
  let p10 = Int64.mul a1 b0 in
  let p11 = Int64.mul a1 b1 in
  let mid1 =
    Int64.add (Int64.shift_right_logical p00 32) (Int64.logand p01 mask32)
  in
  let mid2 = Int64.add mid1 (Int64.logand p10 mask32) in
  let lo =
    Int64.logor (Int64.logand p00 mask32)
      (Int64.shift_left (Int64.logand mid2 mask32) 32)
  in
  let hi =
    Int64.add p11
      (Int64.add
         (Int64.shift_right_logical p01 32)
         (Int64.add
            (Int64.shift_right_logical p10 32)
            (Int64.shift_right_logical mid2 32)))
  in
  if neg then neg128 (hi, lo) else (hi, lo)

let orient2_128 xs ys a b c =
  let dx1 = Int64.of_int (xs.(b) - xs.(a))
  and dy1 = Int64.of_int (ys.(c) - ys.(a))
  and dx2 = Int64.of_int (xs.(c) - xs.(a))
  and dy2 = Int64.of_int (ys.(b) - ys.(a)) in
  sub128 (mul64_128 dx1 dy1) (mul64_128 dx2 dy2)

let ring_area2_128 xs ys a n =
  let x0 = xs.(a) and y0 = ys.(a) in
  let acc = ref (0L, 0L) in
  for i = 1 to n - 2 do
    let xi = Int64.of_int (xs.(a + i) - x0)
    and yi = Int64.of_int (ys.(a + i) - y0)
    and x1 = Int64.of_int (xs.(a + i + 1) - x0)
    and y1 = Int64.of_int (ys.(a + i + 1) - y0) in
    acc := add128 !acc (sub128 (mul64_128 xi y1) (mul64_128 x1 yi))
  done;
  !acc

let polygon_area2_128 xs ys rings =
  let acc = ref (0L, 0L) in
  for k = 0 to Array.length rings - 2 do
    let a = ring_area2_128 xs ys rings.(k) (rings.(k + 1) - rings.(k)) in
    let abs_a = if Int64.compare (fst a) 0L < 0 then neg128 a else a in
    acc := if k = 0 then add128 !acc abs_a else sub128 !acc abs_a
  done;
  !acc

(* Triangles covering a polygon exactly: none clockwise, their area its area (zero-area
   ones allowed: the bridges of a clipped piece). *)
let exact xs ys rings tris =
  let n = Array.length xs in
  let big =
    if n = 0 then false
    else
      let x0 = ref xs.(0)
      and x1 = ref xs.(0)
      and y0 = ref ys.(0)
      and y1 = ref ys.(0) in
      for i = 1 to n - 1 do
        let x = Array.unsafe_get xs i and y = Array.unsafe_get ys i in
        if x < !x0 then x0 := x;
        if x > !x1 then x1 := x;
        if y < !y0 then y0 := y;
        if y > !y1 then y1 := y
      done;
      !x1 - !x0 > 1_000_000_000 || !y1 - !y0 > 1_000_000_000
  in
  if not big then begin
    let got = ref 0 and cw = ref false in
    for t = 0 to (Array.length tris / 3) - 1 do
      let o =
        orient2 xs ys tris.(3 * t) tris.((3 * t) + 1) tris.((3 * t) + 2)
      in
      if o < 0 then cw := true;
      got := !got + o
    done;
    (not !cw) && !got = polygon_area2 xs ys rings
  end
  else begin
    let got = ref (0L, 0L) and cw = ref false in
    for t = 0 to (Array.length tris / 3) - 1 do
      let o =
        orient2_128 xs ys tris.(3 * t) tris.((3 * t) + 1) tris.((3 * t) + 2)
      in
      if Int64.compare (fst o) 0L < 0 then cw := true;
      got := add128 !got o
    done;
    let want = polygon_area2_128 xs ys rings in
    (not !cw)
    && Int64.equal (fst !got) (fst want)
    && Int64.equal (snd !got) (snd want)
  end

(* A shape on the grid, with what the fallback needs: [src_x], [src_y], the positions
   before snapping (1e-7 degree) of the vertices kept, one to one with the shape's; and
   per polygon of the shape, [flagged]: made invalid by snapping (a ring crossing or
   touching itself, or two rings meeting, on the grid) while it was valid before (its
   rings, at the positions before snapping of the vertices kept, simple and apart; or,
   when those are not, its rings with every vertex before snapping, [whole_src]). *)
type whole_src = {
  wx : int array;
  wy : int array;
  wrings : int array;
  into : int array;
}

type snapped = {
  shape : shape;
  src_x : int array;
  src_y : int array;
  flagged : bool array;
  whole_src : whole_src option array;
}

(* A part snapped ({!snap_full}): its grid points kept [kx], [ky]; their positions before
   snapping [src]; for a ring of a fill, [invalid] 1 when it crosses or touches itself on
   the grid and its whole ring before snapping did not, 2 when that did too, else 0;
   [dropped] when the cleanup dropped vertices; the whole part before snapping [whole],
   whether it crosses or touches itself [before], and per vertex of it the position of
   the vertex kept it stands for [merged] ({!Topology.clean_ring_into}). *)
type snapped_part = {
  kx : int array;
  ky : int array;
  src : (int array * int array) Lazy.t;
  invalid : int;
  dropped : bool;
  whole : (int array * int array) Lazy.t;
  before : bool option Lazy.t;
  merged : int array Lazy.t;
}

(* A shape on the grid: its vertices projected to the frame and rounded to multiples of
   the quantum, then cleaned (clean_ring, clean_line); a ring left with fewer than 3
   vertices or no area is dropped (an outer ring with its holes), a line part with fewer
   than 2. [None] when nothing is left. Counted in [st] under the class. *)
let snap_full_general (st : snap_stats) ~cls ~fill
    (closed, xs, ys, parts, polygons) gx gy : snapped option =
  (* The parts kept, the polygons' ends (parts kept so far) and their flags, each list
     the last first; assembled at the end. *)
  let kept_parts = ref []
  and n_kept = ref 0
  and poly_ends = ref []
  and flags = ref [] in
  let srcs = ref [] and any_flag = ref false and wholes = ref [] in
  let removed = ref 0 in
  (* The part [k] snapped and cleaned: its grid points, its points before snapping, and
     (rings of a fill) whether it crosses or touches itself on the grid; [None] if it
     collapsed. *)
  let part k ~ring =
    let a = parts.(k) and e = parts.(k + 1) in
    let len = e - a in
    (* The whole arrays for a shape of one part (read only). *)
    let sx, sy =
      if a = 0 && e = Array.length gx then (gx, gy)
      else (Array.sub gx a len, Array.sub gy a len)
    in
    let kept_opt =
      if ring then Topology.clean_ring_opt sx sy else clean_line_opt sx sy
    in
    let n, kx, ky, dropped =
      match kept_opt with
      | None -> (len, sx, sy, false)
      | Some kept ->
          let n = Array.length kept in
          ( n,
            Array.init n (fun i ->
                Array.unsafe_get sx (Array.unsafe_get kept i)),
            Array.init n (fun i ->
                Array.unsafe_get sy (Array.unsafe_get kept i)),
            true )
    in
    removed := !removed + (len - n);
    let ok = if ring then n >= 3 && ring_area2 kx ky 0 n <> 0 else n >= 2 in
    if not ok then None
    else begin
      (* The whole ring before snapping (every vertex, 1e-7 degree), and whether it
         crosses or touches itself. *)
      let whole = lazy (Array.sub xs a len, Array.sub ys a len) in
      let before =
        lazy
          (let wx, wy = Lazy.force whole in
           self_intersects wx wy)
      in
      let invalid =
        if ring && fill then begin
          let res =
            if n = 3 then Some false
            else Spatial_geom.Predicates.ring_self_intersects_arrays kx ky n
          in
          match res with
          | Some false -> 0
          | None ->
              st.undecided.(cls) <- st.undecided.(cls) + 1;
              0
          | Some true ->
              let t0 = now_ns () in
              let r =
                match Lazy.force before with
                | Some true ->
                    st.self_intersecting_before.(cls) <-
                      st.self_intersecting_before.(cls) + 1;
                    2
                | _ ->
                    st.self_intersecting.(cls) <- st.self_intersecting.(cls) + 1;
                    1
              in
              st.diagnostic_ns <- st.diagnostic_ns + (now_ns () - t0);
              r
        end
        else 0
      in
      (* The positions before snapping of the vertices kept: only for flagged polygons. *)
      let src =
        lazy
          (match kept_opt with
          | None -> (Array.sub xs a n, Array.sub ys a n)
          | Some kept ->
              ( Array.init n (fun i ->
                    Array.unsafe_get xs (a + Array.unsafe_get kept i)),
                Array.init n (fun i ->
                    Array.unsafe_get ys (a + Array.unsafe_get kept i)) ))
      in
      (* Per vertex of the whole ring, the vertex kept it stands for (for the fallback on
         the whole ring). *)
      let merged = lazy (snd (Topology.clean_ring_into sx sy)) in
      Some { kx; ky; src; invalid; dropped; whole; before; merged }
    end
  in
  let append p =
    srcs := p.src :: !srcs;
    kept_parts := p :: !kept_parts;
    incr n_kept
  in
  (* A polygon of a fill, its rings kept: made invalid by snapping, with a valid source:
     [`Kept] when the rings of the vertices kept, at their positions before snapping, are
     simple and apart; else [`Whole] when the rings before snapping with all their
     vertices are (the cleanup dropped vertices whose absence makes the others cross);
     [`No]: not flagged. *)
  let flag rs =
    let rs = Array.of_list rs in
    let ring_invalid = Array.exists (fun r -> r.invalid > 0) rs in
    let several = Array.length rs > 1 in
    if (not ring_invalid) && not several then `No
    else begin
      let t0 = now_ns () in
      let ring_made = Array.exists (fun r -> r.invalid = 1) rs in
      let meet =
        several
        &&
        match rings_meet (Array.map (fun r -> (r.kx, r.ky)) rs) with
        | Some b -> b
        | None ->
            st.undecided.(cls) <- st.undecided.(cls) + 1;
            false
      in
      let r =
        if not (ring_invalid || meet) then `No
        else begin
          let src_meet =
            lazy
              (several
              &&
              match rings_meet (Array.map (fun r -> Lazy.force r.src) rs) with
              | Some false -> false
              | _ -> true)
          in
          (* The whole rings are those of the vertices kept unless the cleanup dropped some. *)
          let any_dropped = Array.exists (fun r -> r.dropped) rs in
          let whole_meet =
            lazy
              (if any_dropped then
                 several
                 &&
                 match
                   rings_meet (Array.map (fun r -> Lazy.force r.whole) rs)
                 with
                 | Some false -> false
                 | _ -> true
               else Lazy.force src_meet)
          in
          (* Before snapping: the whole rings, as for a ring's own test in [part]. *)
          if meet then
            if Lazy.force whole_meet then
              st.rings_meet_before.(cls) <- st.rings_meet_before.(cls) + 1
            else st.rings_meet.(cls) <- st.rings_meet.(cls) + 1;
          (* Strictly invalid on the grid: valid there in the weaker sense of the repair
             (point contacts allowed), and then covered exactly by earcut? *)
          let rings = Array.map (fun r -> (r.kx, r.ky)) rs in
          if Topology.valid_on_grid rings then begin
            st.grid_contacts.(cls) <- st.grid_contacts.(cls) + 1;
            let gx = Array.concat (Array.to_list (Array.map fst rings))
            and gy = Array.concat (Array.to_list (Array.map snd rings)) in
            let starts = Array.make (Array.length rings + 1) 0 in
            Array.iteri
              (fun k (rx, _) -> starts.(k + 1) <- starts.(k) + Array.length rx)
              rings;
            if not (exact gx gy starts (earcut gx gy starts)) then
              st.grid_valid_inexact.(cls) <- st.grid_valid_inexact.(cls) + 1
          end
          else st.grid_invalid.(cls) <- st.grid_invalid.(cls) + 1;
          let valid_kept =
            Array.for_all
              (fun r ->
                let sx, sy = Lazy.force r.src in
                match self_intersects sx sy with
                | Some false -> true
                | _ -> false)
              rs
            && not (Lazy.force src_meet)
          in
          (* The whole rings differ from those of the vertices kept only where the cleanup
             dropped vertices. *)
          let valid_whole =
            lazy
              (any_dropped
              && Array.for_all
                   (fun r ->
                     match Lazy.force r.before with
                     | Some false -> true
                     | _ -> false)
                   rs
              && not (Lazy.force whole_meet))
          in
          if valid_kept then begin
            st.fallback.(cls) <- st.fallback.(cls) + 1;
            `Kept
          end
          else if Lazy.force valid_whole then begin
            st.fallback.(cls) <- st.fallback.(cls) + 1;
            st.fallback_whole.(cls) <- st.fallback_whole.(cls) + 1;
            (* The rings before snapping one after the other, each vertex mapped to the
               polygon's vertex kept it stands for (offsets of the rings kept). *)
            let nw =
              Array.fold_left
                (fun n r -> n + Array.length (fst (Lazy.force r.whole)))
                0 rs
            in
            let wx = Array.make nw 0
            and wy = Array.make nw 0
            and into = Array.make nw 0 in
            let wrings = Array.make (Array.length rs + 1) 0 in
            let base = ref 0 in
            Array.iteri
              (fun j r ->
                let rx, ry = Lazy.force r.whole in
                let m = Array.length rx and o = wrings.(j) in
                Array.blit rx 0 wx o m;
                Array.blit ry 0 wy o m;
                Array.iteri
                  (fun i p -> into.(o + i) <- !base + p)
                  (Lazy.force r.merged);
                wrings.(j + 1) <- o + m;
                base := !base + Array.length r.kx)
              rs;
            `Whole { wx; wy; wrings; into }
          end
          else begin
            st.invalid_before.(cls) <- st.invalid_before.(cls) + 1;
            if ring_made || (meet && not (Lazy.force whole_meet)) then
              st.invalid_before_made.(cls) <- st.invalid_before_made.(cls) + 1;
            `No
          end
        end
      in
      st.diagnostic_ns <- st.diagnostic_ns + (now_ns () - t0);
      r
    end
  in
  if closed then
    for p = 0 to Array.length polygons - 2 do
      let r0 = polygons.(p) and r1 = polygons.(p + 1) in
      if r1 > r0 then begin
        st.rings.(cls) <- st.rings.(cls) + (r1 - r0);
        match part r0 ~ring:true with
        | None -> st.rings_dropped.(cls) <- st.rings_dropped.(cls) + 1
        | Some outer ->
            let holes =
              List.filter_map
                (fun k ->
                  let h = part k ~ring:true in
                  if Option.is_none h then
                    st.holes_dropped.(cls) <- st.holes_dropped.(cls) + 1;
                  h)
                (List.init (r1 - r0 - 1) (fun i -> r0 + 1 + i))
            in
            List.iter append (outer :: holes);
            poly_ends := !n_kept :: !poly_ends;
            let f = if fill then flag (outer :: holes) else `No in
            let flagged, w =
              match f with
              | `No -> (false, None)
              | `Kept -> (true, None)
              | `Whole w -> (true, Some w)
            in
            if flagged then any_flag := true;
            flags := flagged :: !flags;
            wholes := w :: !wholes
      end
    done
  else
    for k = 0 to Array.length parts - 2 do
      st.line_parts.(cls) <- st.line_parts.(cls) + 1;
      match part k ~ring:false with
      | None -> st.line_parts_dropped.(cls) <- st.line_parts_dropped.(cls) + 1
      | Some l -> append l
    done;
  st.vertices_removed.(cls) <- st.vertices_removed.(cls) + !removed;
  if !n_kept = 0 then begin
    st.features_dropped.(cls) <- st.features_dropped.(cls) + 1;
    None
  end
  else begin
    let kept = List.rev !kept_parts in
    (* One part: its arrays as they are (read only from here on). *)
    let ox, oy =
      match kept with
      | [ p ] -> (p.kx, p.ky)
      | _ ->
          ( Array.concat (List.map (fun p -> p.kx) kept),
            Array.concat (List.map (fun p -> p.ky) kept) )
    in
    let oparts = Array.make (!n_kept + 1) 0 in
    List.iteri
      (fun i p -> oparts.(i + 1) <- oparts.(i) + Array.length p.kx)
      kept;
    Some
      {
        shape =
          ( closed,
            ox,
            oy,
            oparts,
            if closed then
              match !poly_ends with
              | [ e ] -> [| 0; e |]
              | l -> Array.of_list (0 :: List.rev l)
            else [| 0 |] );
        src_x =
          (if !any_flag then
             Array.concat (List.rev_map (fun s -> fst (Lazy.force s)) !srcs)
           else [||]);
        src_y =
          (if !any_flag then
             Array.concat (List.rev_map (fun s -> snd (Lazy.force s)) !srcs)
           else [||]);
        (* One polygon (most features): no list to convert. *)
        flagged =
          (match !flags with
          | [ f ] -> [| f |]
          | l -> Array.of_list (List.rev l));
        whole_src =
          (match !wholes with
          | [ w ] -> [| w |]
          | l -> Array.of_list (List.rev l));
      }
  end

let snap_arr_0 = [| 0 |]
let snap_arr_01 = [| 0; 1 |]
let snap_arr_false = [| false |]
let snap_arr_none : whole_src option array = [| None |]

let snap_full g (st : snap_stats) ~cls
    ((closed, xs, ys, parts, polygons) as shape : shape) : snapped option =
  let fill = Style.has_fill cls in
  let n_pts = Array.length xs in
  let gx = Array.make n_pts 0 and gy = Array.make n_pts 0 in
  let frame = g.frame and quantum = g.quantum in
  rust_project_grid_tagged xs ys gx gy frame.origin_x frame.origin_y quantum;
  if
    (not closed)
    && Array.length parts = 2
    && Array.unsafe_get parts 0 = 0
    && Array.unsafe_get parts 1 = n_pts
  then begin
    (* Fast path: single-part open line. *)
    st.line_parts.(cls) <- st.line_parts.(cls) + 1;
    let n, kx, ky =
      match clean_line_opt gx gy with
      | None -> (n_pts, gx, gy)
      | Some kept ->
          let n = Array.length kept in
          ( n,
            Array.init n (fun i ->
                Array.unsafe_get gx (Array.unsafe_get kept i)),
            Array.init n (fun i ->
                Array.unsafe_get gy (Array.unsafe_get kept i)) )
    in
    st.vertices_removed.(cls) <- st.vertices_removed.(cls) + (n_pts - n);
    if n < 2 then begin
      st.line_parts_dropped.(cls) <- st.line_parts_dropped.(cls) + 1;
      st.features_dropped.(cls) <- st.features_dropped.(cls) + 1;
      None
    end
    else
      Some
        {
          shape = (false, kx, ky, [| 0; n |], snap_arr_0);
          src_x = [||];
          src_y = [||];
          flagged = [||];
          whole_src = [||];
        }
  end
  else if
    closed
    && Array.length polygons = 2
    && Array.unsafe_get polygons 0 = 0
    && Array.unsafe_get polygons 1 = 1
    && Array.length parts = 2
    && Array.unsafe_get parts 0 = 0
    && Array.unsafe_get parts 1 = n_pts
  then begin
    (* Fast path: single-ring polygon (most buildings and fills). *)
    let n, kx, ky =
      match Topology.clean_ring_opt gx gy with
      | None -> (n_pts, gx, gy)
      | Some kept ->
          let n = Array.length kept in
          ( n,
            Array.init n (fun i ->
                Array.unsafe_get gx (Array.unsafe_get kept i)),
            Array.init n (fun i ->
                Array.unsafe_get gy (Array.unsafe_get kept i)) )
    in
    if n < 3 || ring_area2 kx ky 0 n = 0 then begin
      st.rings.(cls) <- st.rings.(cls) + 1;
      st.vertices_removed.(cls) <- st.vertices_removed.(cls) + (n_pts - n);
      st.rings_dropped.(cls) <- st.rings_dropped.(cls) + 1;
      st.features_dropped.(cls) <- st.features_dropped.(cls) + 1;
      None
    end
    else if not fill then begin
      st.rings.(cls) <- st.rings.(cls) + 1;
      st.vertices_removed.(cls) <- st.vertices_removed.(cls) + (n_pts - n);
      Some
        {
          shape = (true, kx, ky, [| 0; n |], snap_arr_01);
          src_x = [||];
          src_y = [||];
          flagged = snap_arr_false;
          whole_src = snap_arr_none;
        }
    end
    else
      match
        if n = 3 then Some false
        else Spatial_geom.Predicates.ring_self_intersects_arrays kx ky n
      with
      | Some false ->
          st.rings.(cls) <- st.rings.(cls) + 1;
          st.vertices_removed.(cls) <- st.vertices_removed.(cls) + (n_pts - n);
          Some
            {
              shape = (true, kx, ky, [| 0; n |], snap_arr_01);
              src_x = [||];
              src_y = [||];
              flagged = snap_arr_false;
              whole_src = snap_arr_none;
            }
      | None ->
          st.rings.(cls) <- st.rings.(cls) + 1;
          st.vertices_removed.(cls) <- st.vertices_removed.(cls) + (n_pts - n);
          st.undecided.(cls) <- st.undecided.(cls) + 1;
          Some
            {
              shape = (true, kx, ky, [| 0; n |], snap_arr_01);
              src_x = [||];
              src_y = [||];
              flagged = snap_arr_false;
              whole_src = snap_arr_none;
            }
      | Some true -> snap_full_general st ~cls ~fill shape gx gy
  end
  else snap_full_general st ~cls ~fill shape gx gy

let snap g st ~cls shape =
  Option.map (fun s -> s.shape) (snap_full g st ~cls shape)

(* ---- The fallback for polygons that snapping made invalid ---- *)

(* The triangles of one polygon that snapping made invalid: its vertices [gx], [gy] on the
   grid, rings at [rings], and its source: [`Kept (sx, sy)], the positions before
   snapping (1e-7 degree) of those vertices, one to one; or [`Whole w], its rings before
   snapping with every vertex, each standing for a grid vertex ([w.into]).
   When earcut on the grid points covers the polygon exactly, its triangles are kept
   ([`Earcut]: the chunk builder computes the same). Else the polygon before snapping is
   triangulated (Build.triangles, as format 2) and its triangles are those of the grid
   points its vertices stand for, zero-area ones dropped ([`Fallback]; a triangle with
   two vertices standing for the same grid vertex is one); [`Earcut] too when that
   triangulation does not cover the polygon before snapping exactly. Counted in [st]. *)
let fallback_polygon (st : snap_stats) ~cls ~gx ~gy rings src =
  if exact gx gy rings (earcut gx gy rings) then begin
    st.fallback_earcut_exact.(cls) <- st.fallback_earcut_exact.(cls) + 1;
    `Earcut
  end
  else
    let sx, sy, srings, vertex =
      match src with
      | `Kept (sx, sy) -> (sx, sy, rings, Fun.id)
      | `Whole w -> (w.wx, w.wy, w.wrings, fun i -> w.into.(i))
    in
    let tris = earcut sx sy srings in
    if not (exact sx sy srings tris) then begin
      st.fallback_inexact.(cls) <- st.fallback_inexact.(cls) + 1;
      `Earcut
    end
    else begin
      let kept = Grow_int.create () in
      for t = 0 to (Array.length tris / 3) - 1 do
        let a = vertex tris.(3 * t)
        and b = vertex tris.((3 * t) + 1)
        and c = vertex tris.((3 * t) + 2) in
        let o = orient2 gx gy a b c in
        if o = 0 then st.fallback_dropped.(cls) <- st.fallback_dropped.(cls) + 1
        else begin
          if o < 0 then begin
            st.fallback_flipped.(cls) <- st.fallback_flipped.(cls) + 1;
            st.fallback_flipped_area2.(cls) <-
              st.fallback_flipped_area2.(cls) - o
          end;
          Grow_int.add kept a;
          Grow_int.add kept b;
          Grow_int.add kept c
        end
      done;
      `Fallback (Grow_int.to_array kept)
    end

(* How far the triangles [tris] of a row are from covering it exactly, in twice the area
   (grid units squared): the difference between their signed sum and the polygons' area
   (outer rings minus holes), plus twice the area of the clockwise ones (each overdraws
   its area and counts against the sum). 0 when exact. *)
let row_error ((_, xs, ys, parts, polygons) : shape) tris =
  let want = ref 0 in
  for p = 0 to Array.length polygons - 2 do
    for k = polygons.(p) to polygons.(p + 1) - 1 do
      let a = abs (ring_area2 xs ys parts.(k) (parts.(k + 1) - parts.(k))) in
      want := !want + if k = polygons.(p) then a else -a
    done
  done;
  let got = ref 0 and cw = ref 0 in
  for t = 0 to (Array.length tris / 3) - 1 do
    let o = orient2 xs ys tris.(3 * t) tris.((3 * t) + 1) tris.((3 * t) + 2) in
    got := !got + o;
    if o < 0 then cw := !cw - o
  done;
  abs (!got - !want) + (2 * !cw)

(* The triangles the chunk builder gives a row: [fallback] when there are, else earcut on
   its points (Build.triangles on the whole row, as Chunk_build). *)
let row_tris ((_, xs, ys, parts, polygons) : shape) fallback =
  if Array.length fallback > 0 then fallback
  else Build.triangles_arrays xs ys parts polygons

let row_error_fast ((_, xs, ys, parts, polygons) as shape : shape) fallback =
  if Array.length fallback > 0 then row_error shape fallback
  else
    let e = Spatial_geom.Triangulate.row_error_tagged xs ys parts polygons in
    if e >= 0 then e else row_error shape (row_tris shape fallback)

(* The triangles of a row whose polygon [p] has the source [src p] ({!fallback_polygon};
   [None]: earcut on the grid points, as the chunk builder does), or [[||]] when no
   polygon uses the fallback (the chunk builder then triangulates the row). *)
let row_triangles st ~cls ((_, xs, ys, parts, polygons) : shape) src =
  let t0 = now_ns () in
  let out = Grow_int.create () and used = ref false in
  for p = 0 to Array.length polygons - 2 do
    let r0 = polygons.(p) and r1 = polygons.(p + 1) in
    let v0 = parts.(r0) and v1 = parts.(r1) in
    let rings = Array.init (r1 - r0 + 1) (fun k -> parts.(r0 + k) - v0) in
    let gx = Array.sub xs v0 (v1 - v0) and gy = Array.sub ys v0 (v1 - v0) in
    let tris =
      match src p with
      | None -> earcut gx gy rings
      | Some src -> (
          match fallback_polygon st ~cls ~gx ~gy rings src with
          | `Fallback t ->
              used := true;
              t
          | `Earcut -> earcut gx gy rings)
    in
    Array.iter (fun i -> Grow_int.add out (i + v0)) tris
  done;
  st.fallback_ns <- st.fallback_ns + (now_ns () - t0);
  if !used then Grow_int.to_array out else [||]

(* The positions before snapping of the vertices of polygon [p] of a piece of [whole]
   (snapped, [src_x], [src_y]) cut on the cell [rect] from polygon [wp] of [whole]. A
   vertex on the cell's border (a cut point, a corner, or a vertex lying there) is a grid
   point: it stays where it is (in 1e-7 degree, {!lon_of_grid}). A vertex inside the cell
   is a vertex of the source polygon at the same grid point; when several snapped to
   it, the one that follows the previous vertex matched along its ring. [None] when a
   vertex inside matches none. *)
let piece_sources g (sn : snapped) ~wp ~(rect : Clip.rect)
    ((_, xs, ys, parts, polygons) : shape) p =
  let _, wxs, wys, wparts, wpolys = sn.shape in
  let wr0 = wpolys.(wp) and wr1 = wpolys.(wp + 1) in
  let wv0 = wparts.(wr0) and wv1 = wparts.(wr1) in
  let ring_of = Array.make (wv1 - wv0) 0 in
  let tbl = Int_pair_tbl.create (max 16 (wv1 - wv0)) in
  for k = wr0 to wr1 - 1 do
    for v = wparts.(k) to wparts.(k + 1) - 1 do
      Array.unsafe_set ring_of (v - wv0) k;
      Int_pair_tbl.add tbl (wxs.(v), wys.(v)) v
    done
  done;
  (* Steps along its ring from [a] to [b] (forward), [max_int] on another ring. *)
  let dist a b =
    let k = Array.unsafe_get ring_of (a - wv0) in
    if Array.unsafe_get ring_of (b - wv0) <> k then max_int
    else
      let n = wparts.(k + 1) - wparts.(k) in
      (b - a + n) mod n
  in
  let r0 = polygons.(p) and r1 = polygons.(p + 1) in
  let v0 = parts.(r0) and v1 = parts.(r1) in
  let sx = Array.make (v1 - v0) 0 and sy = Array.make (v1 - v0) 0 in
  let exception Unmatched in
  try
    for k = r0 to r1 - 1 do
      let a = parts.(k) and n = parts.(k + 1) - parts.(k) in
      let border v =
        xs.(v) = rect.xmin
        || xs.(v) = rect.xmax
        || ys.(v) = rect.ymin
        || ys.(v) = rect.ymax
      in
      let cands v = Int_pair_tbl.find_all tbl (xs.(v), ys.(v)) in
      (* Start at a vertex inside the cell with one candidate. *)
      let start = ref (-1) in
      for i = n - 1 downto 0 do
        let v = a + i in
        if (not (border v)) && List.length (cands v) = 1 then start := i
      done;
      let prev = ref (-1) in
      for j = 0 to n - 1 do
        let v = a + ((max 0 !start + j) mod n) in
        if border v then begin
          sx.(v - v0) <- lon_of_grid g xs.(v);
          sy.(v - v0) <- lat_of_grid g ys.(v)
        end
        else begin
          let c =
            match cands v with
            | [] -> raise Unmatched
            | [ c ] -> c
            | c :: _ as l when !prev < 0 -> List.fold_left min c l
            | l ->
                List.fold_left
                  (fun best c ->
                    let d = dist !prev c and db = dist !prev best in
                    if d > 0 && (db = 0 || d < db) then c else best)
                  (List.hd l) l
          in
          prev := c;
          sx.(v - v0) <- sn.src_x.(c);
          sy.(v - v0) <- sn.src_y.(c)
        end
      done
    done;
    Some (sx, sy)
  with Unmatched -> None

(* The shapes a feature becomes, each with its fallback triangles ([[||]]: none, earcut
   on the stored points), and whether it was shattered. With a grid, the fallback is
   decided per polygon before shattering ({!snap_full}) and applied per row after it: to
   the whole shape, or to each piece of a flagged polygon, whose vertices are matched to
   the source's ({!piece_sources}). *)
let transform_full ?grid ?topo tier ~cls ((closed, _, _, _, _) as shape : shape)
    =
  let fill = Style.has_fill cls and stroke = Style.has_stroke cls in
  (* A fill's polygons: rings sharing edges merged, simplified keeping them valid. *)
  let shape, topo =
    if closed && fill then
      let t = match topo with Some t -> t | None -> new_topo_stats () in
      let _, _, _, parts, polygons = shape in
      (* Only polygons of two rings or more can change (as the passthrough of
         {!transformed}). *)
      let merged =
        if Array.length parts > Array.length polygons then
          merge_shared ~topo:t ~cls shape
        else None
      in
      ((match merged with Some m -> m | None -> shape), Some (t, cls))
    else (shape, None)
  in
  let pre_snapped = ref None in
  let simplified, fixes =
    if tier.tolerance_px >. 0. then
      let on_grid =
        Option.map
          (fun (g, _) lon lat ->
            let n = Array.length lon in
            let gx = Array.make n 0 and gy = Array.make n 0 in
            rust_project_grid_tagged lon lat gx gy g.frame.origin_x
              g.frame.origin_y g.quantum;
            (gx, gy))
          grid
      in
      let on_clean_grid =
        match grid with
        | Some _ -> Some (fun gx gy -> pre_snapped := Some (gx, gy))
        | None -> None
      in
      match
        simplify_fixes ?on_grid ?on_clean_grid ?topo
          ~tolerance:(tolerance_m tier /. unit_m)
          ~snap:tier.snap shape
      with
      | Some (s, f) -> (Some s, f)
      | None -> (None, [])
    else (Some shape, [])
  in
  let px = pixel_m tier.detail_zoom in
  let too_small ((_, xs, ys, _, _) as shape) =
    if closed && fill then
      tier.min_area_px >. 0.
      && (not (tiles cls))
      && area shape *. unit_m *. unit_m <. tier.min_area_px *. px *. px
    else
      let x0, y0, x1, y1 = bounds xs ys in
      let width = float (x1 - x0) *. unit_m
      and height = Mercator.y_of_lat (deg y1) -. Mercator.y_of_lat (deg y0) in
      tier.drop_px >. 0. && Float.max width height <. tier.drop_px *. px
  in
  (* With a grid: the shape snapped to it (after simplification and the size test, on
     the coordinates of the source), then shattered on cells of the grid. *)
  let snapped shape =
    match (!pre_snapped, grid) with
    | Some (gx, gy), Some (_, st) ->
        st.rings.(cls) <- st.rings.(cls) + 1;
        Some
          {
            shape = (true, gx, gy, [| 0; Array.length gx |], [| 0; 1 |]);
            src_x = [||];
            src_y = [||];
            flagged = [| false |];
            whole_src = [| None |];
          }
    | _, None ->
        Some
          {
            shape;
            src_x = [||];
            src_y = [||];
            flagged = [||];
            whole_src = [||];
          }
    | None, Some (g, st) -> snap_full g st ~cls shape
  in
  let cell =
    match grid with
    | None -> int_of_float (Float.round (grid_m tier /. unit_m))
    | Some (g, _) -> grid_cell g tier
  in
  (* On the grid, the cells are aligned on the origin of Mercator coordinates (the grid
     point nearest to it), as they are in 1e-7 degree without a grid, not on the frame's
     origin: else every tier would be cut through the middle of the map. They are square
     ({!grid_cell}). *)
  let shatter ~cell ~outline_only shape =
    match grid with
    | None -> shatter_full ~cell ~outline_only shape
    | Some (g, _) ->
        let cx, cy = grid_cell_origin g in
        shatter_full ~cell ~ox:cx ~oy:cy ~outline_only shape
  in
  match simplified with
  | None -> ([], false)
  | Some shape when too_small shape -> ([], false)
  | Some shape -> (
      (* Repaired once it passed the size test. *)
      let shape = apply_fixes shape fixes in
      match snapped shape with
      | None -> ([], false)
      | Some sn -> (
          let shape = sn.shape in
          let flagged = Array.exists Fun.id sn.flagged in
          (* [?st]: the counters, those of the grid by default. *)
          let whole ?st () =
            match grid with
            | Some (_, gst) when flagged ->
                let _, _, _, parts, polygons = shape in
                row_triangles (Option.value st ~default:gst) ~cls shape
                  (fun p ->
                    if sn.flagged.(p) then
                      match sn.whole_src.(p) with
                      | Some w -> Some (`Whole w)
                      | None ->
                          let v0 = parts.(polygons.(p))
                          and v1 = parts.(polygons.(p + 1)) in
                          Some
                            (`Kept
                               ( Array.sub sn.src_x v0 (v1 - v0),
                                 Array.sub sn.src_y v0 (v1 - v0) ))
                    else None)
            | _ -> [||]
          in
          if fill && stroke then ([ (shape, whole ()) ], false)
          else
            match shatter ~cell ~outline_only:(not fill) shape with
            | None -> ([ (shape, whole ()) ], false)
            | Some pieces -> (
                let rows =
                  List.map
                    (fun (piece, info) ->
                      match (grid, info) with
                      | Some (g, st), Some (rect, src) when flagged ->
                          let t =
                            row_triangles st ~cls piece (fun p ->
                                if sn.flagged.(src.(p)) then
                                  begin match
                                    piece_sources g sn ~wp:src.(p) ~rect piece p
                                  with
                                  | Some s -> Some (`Kept s)
                                  | None ->
                                      st.fallback_unmatched.(cls) <-
                                        st.fallback_unmatched.(cls) + 1;
                                      None
                                  end
                                else None)
                          in
                          if Array.length t > 0 then
                            st.fallback_pieces.(cls) <-
                              st.fallback_pieces.(cls) + 1;
                          (piece, t)
                      | _ -> (piece, [||]))
                    pieces
                in
                (* On the grid, a fill kept whole when its pieces are covered worse. *)
                match grid with
                | Some (_, st) when fill && closed ->
                    let t0 = now_ns () in
                    let err =
                      List.fold_left
                        (fun e (piece, t) -> e + row_error_fast piece t)
                        0 rows
                    in
                    let r =
                      if err = 0 then (rows, true)
                      else begin
                        st.pieces_inexact.(cls) <- st.pieces_inexact.(cls) + 1;
                        (* Tried with counters of its own (the fallback's count the rows
                           kept; the pieces have been counted). *)
                        let wt = whole ~st:(new_snap_stats ()) () in
                        let _, xs, _, _, _ = shape in
                        if row_error_fast shape wt >= err then (rows, true)
                        else if Array.length xs > Map_chunk.max_u16_points then begin
                          st.kept_whole_too_big.(cls) <-
                            st.kept_whole_too_big.(cls) + 1;
                          (rows, true)
                        end
                        else begin
                          st.kept_whole.(cls) <- st.kept_whole.(cls) + 1;
                          ([ (shape, whole ()) ], false)
                        end
                      end
                    in
                    st.pieces_ns <- st.pieces_ns + (now_ns () - t0);
                    r
                | _ -> (rows, true))))

let transform ?grid ?topo tier ~cls shape =
  let l, cut = transform_full ?grid ?topo tier ~cls shape in
  (List.map fst l, cut)

(* ---- Building a tier table ---- *)

type stats = {
  input : int;
  dropped : int;
  shattered : int;
  rows : int;
  vertices_in : int;
  vertices_out : int;
  class_vertices : int array;
  snap : snap_stats;
  topo : topo_stats;
}

let ints = Type.(list int)
let in_col name = col ~ty:ints name

(* Per-domain accumulator for tier statistics: avoids materializing an intermediate
   tier-pieces table and running 3 extra scans + a sort by class just to count stats. *)
type local_stats = {
  mutable l_input : int;
  mutable l_dropped : int;
  mutable l_shattered : int;
  mutable l_rows : int;
  mutable l_vertices_in : int;
  mutable l_vertices_out : int;
  l_class_vertices : int array;
  l_snap : snap_stats;
  l_topo : topo_stats;
  mutable l_gx : int array;
  mutable l_gy : int array;
  mutable l_gx32 : Engine_buffer.int32s;
  mutable l_gy32 : Engine_buffer.int32s;
  l_part2 : int array;
}

let new_local_stats () =
  {
    l_input = 0;
    l_dropped = 0;
    l_shattered = 0;
    l_rows = 0;
    l_vertices_in = 0;
    l_vertices_out = 0;
    l_class_vertices = Array.make Style.count 0;
    l_snap = new_snap_stats ();
    l_topo = new_topo_stats ();
    l_gx = Array.make 64 0;
    l_gy = Array.make 64 0;
    l_gx32 = Engine_buffer.create Engine_buffer.int32 64;
    l_gy32 = Engine_buffer.create Engine_buffer.int32 64;
    l_part2 = [| 0; 0 |];
  }

let is_clean_ring_len (xs : int array) (ys : int array) n =
  if n <= 1 then true
  else if n = 2 then
    not
      (Array.unsafe_get xs 0 = Array.unsafe_get xs 1
      && Array.unsafe_get ys 0 = Array.unsafe_get ys 1)
  else begin
    let ok = ref true in
    let x_prev = ref (Array.unsafe_get xs (n - 1)) in
    let y_prev = ref (Array.unsafe_get ys (n - 1)) in
    let x_prev2 = ref (Array.unsafe_get xs (n - 2)) in
    let y_prev2 = ref (Array.unsafe_get ys (n - 2)) in
    let i = ref 0 in
    while !ok && !i < n do
      let x = Array.unsafe_get xs !i and y = Array.unsafe_get ys !i in
      if (x = !x_prev && y = !y_prev) || (x = !x_prev2 && y = !y_prev2) then
        ok := false
      else begin
        x_prev2 := !x_prev;
        y_prev2 := !y_prev;
        x_prev := x;
        y_prev := y;
        incr i
      end
    done;
    !ok
  end

let clean_line_in_place (xs : int array) (ys : int array) n =
  if n <= 1 then n
  else begin
    let i = ref 1 in
    while
      !i < n
      && not
           (Array.unsafe_get xs !i = Array.unsafe_get xs (!i - 1)
           && Array.unsafe_get ys !i = Array.unsafe_get ys (!i - 1))
    do
      incr i
    done;
    if !i = n then n
    else begin
      let m = ref !i in
      for j = !i + 1 to n - 1 do
        let prev = !m - 1 in
        let x = Array.unsafe_get xs j and y = Array.unsafe_get ys j in
        if Array.unsafe_get xs prev <> x || Array.unsafe_get ys prev <> y then begin
          Array.unsafe_set xs !m x;
          Array.unsafe_set ys !m y;
          incr m
        end
      done;
      !m
    end
  end

let bounds_len (xs : int array) (ys : int array) n =
  if n = 0 then (0, 0, 0, 0)
  else begin
    let x0 = ref (Array.unsafe_get xs 0) and y0 = ref (Array.unsafe_get ys 0) in
    let x1 = ref !x0 and y1 = ref !y0 in
    for i = 1 to n - 1 do
      let x = Array.unsafe_get xs i and y = Array.unsafe_get ys i in
      if x < !x0 then x0 := x;
      if x > !x1 then x1 := x;
      if y < !y0 then y0 := y;
      if y > !y1 then y1 := y
    done;
    (!x0, !y0, !x1, !y1)
  end

let build_counter = Atomic.make 0

let local_stats_dls : (int * local_stats) ref Domain.DLS.key =
  Domain.DLS.new_key (fun () -> ref (-1, new_local_stats ()))

type stats_collector = {
  id : int;
  lock : Mutex.t;
  mutable locals : local_stats list;
}

let new_collector () =
  {
    id = Atomic.fetch_and_add build_counter 1;
    lock = Mutex.create ();
    locals = [];
  }

let local_of (c : stats_collector) =
  let cell = Domain.DLS.get local_stats_dls in
  let cid, st = !cell in
  if cid = c.id then st
  else begin
    let st = new_local_stats () in
    cell := (c.id, st);
    Mutex.protect c.lock (fun () -> c.locals <- st :: c.locals);
    st
  end

let finalize_stats (c : stats_collector) : stats =
  let input = ref 0
  and dropped = ref 0
  and shattered = ref 0
  and rows = ref 0 in
  let vertices_in = ref 0 and vertices_out = ref 0 in
  let class_vertices = Array.make Style.count 0 in
  let snap = new_snap_stats () in
  let topo = new_topo_stats () in
  List.iter
    (fun s ->
      add_snap_stats ~into:snap s.l_snap;
      add_topo_stats ~into:topo s.l_topo;
      input := !input + s.l_input;
      dropped := !dropped + s.l_dropped;
      shattered := !shattered + s.l_shattered;
      rows := !rows + s.l_rows;
      vertices_in := !vertices_in + s.l_vertices_in;
      vertices_out := !vertices_out + s.l_vertices_out;
      for i = 0 to Style.count - 1 do
        class_vertices.(i) <- class_vertices.(i) + s.l_class_vertices.(i)
      done)
    c.locals;
  {
    input = !input;
    dropped = !dropped;
    shattered = !shattered;
    rows = !rows;
    vertices_in = !vertices_in;
    vertices_out = !vertices_out;
    class_vertices;
    snap;
    topo;
  }

module Piece = struct
  let def = Table.define "tier_piece"

  let piece =
    Table.int def "piece" (* 0: whole; shattered pieces numbered from 1. *)

  let closed = Table.bool def "closed"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let parts = Table.list def Type.int "parts"
  let polygons = Table.list def Type.int "polygons"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
  let fallback = Table.list def Type.int "fallback_triangles"
end

let bucket_col = col ~ty:Type.int "bucket"
let osm_type_col = col ~ty:Type.string "osm_type"
let osm_id_col = col ~ty:Type.int "osm_id"
let closed_col = col ~ty:Type.bool "closed"
let min_lon_col = col ~ty:Type.int "min_lon"
let min_lat_col = col ~ty:Type.int "min_lat"
let max_lon_col = col ~ty:Type.int "max_lon"
let max_lat_col = col ~ty:Type.int "max_lat"
let empty_ints : int array = [||]

(* The key of a row, by which the tier table is sorted and the chunk builder cuts its
   runs: {!Spatial.Hilbert.of_mercator} of the centre of its box in Web Mercator, so that
   the curve's cells are squares on the screen at every latitude (the key of the feature
   tables, {!Spatial.Hilbert.of_lon_lat} in 1e-7 degree, has cells [2 cos lat] times as
   wide as tall there: 1.29 at 50 degrees, 0.85 at 65; bench/m10-france.md, "Chunk order
   in Mercator and cuts at jumps"). *)
let mercator_half = Float.pi *. Mercator.radius
let mercator_scale_31 = float (1 lsl 31) /. (2. *. mercator_half)

let box_key x0 y0 x1 y1 =
  let x = (Mercator.x_of_lon (deg x0) +. Mercator.x_of_lon (deg x1)) /. 2. in
  let ya0, e0 = fast_y_approx_err y0 and ya1, e1 = fast_y_approx_err y1 in
  let y = (ya0 +. ya1) /. 2. in
  let err = ((e0 +. e1) *. 0.5) +. 1e-7 in
  let t_lo = (y -. err +. mercator_half) *. mercator_scale_31 in
  let t_hi = (y +. err +. mercator_half) *. mercator_scale_31 in
  let lim = float (1 lsl 31) in
  if t_lo >. 0. && t_hi <. lim && Float.to_int t_lo = Float.to_int t_hi then
    Spatial.Hilbert.of_mercator x y
  else
    Spatial.Hilbert.of_mercator x
      ((Mercator.y_of_lat (deg y0) +. Mercator.y_of_lat (deg y1)) /. 2.)

let transformed ?grid stats tier q =
  let no_simplify =
    tier.tolerance_px <=. 0. && tier.min_area_px <=. 0. && tier.drop_px <=. 0.
  in
  let cell = int_of_float (Float.round (grid_m tier /. unit_m)) in
  let px = pixel_m tier.detail_zoom in
  let min_area_m2 = tier.min_area_px *. px *. px in
  let drop_m = tier.drop_px *. px in
  let can_pre_drop = not tier.snap in
  let grid_params =
    match grid with
    | None -> None
    | Some g ->
        let cx, cy = grid_cell_origin g in
        Some (g, grid_cell g tier, cx, cy)
  in
  q
  |> Q.select
       [
         cls_col;
         bucket_col;
         osm_type_col;
         osm_id_col;
         closed_col;
         in_col "lons";
         in_col "lats";
         in_col "parts";
         in_col "polygons";
         min_lon_col;
         min_lat_col;
         max_lon_col;
         max_lat_col;
       ]
  |> Q.flat_map_batch "transform" Piece.def
       [
         cls_col;
         closed_col;
         in_col "lons";
         in_col "lats";
         in_col "parts";
         in_col "polygons";
         min_lon_col;
         min_lat_col;
         max_lon_col;
         max_lat_col;
       ]
       (fun b out ->
         let cls_v = Slice.Int.of_slice (Batch.column b cls_col) in
         let closed_v = Slice.Bool.of_slice (Batch.column b closed_col) in
         let lons_c = Batch.column b (in_col "lons") in
         let lons_v = Slice.Int_list.of_slice lons_c in
         let lats_c = Batch.column b (in_col "lats") in
         let lats_v = Slice.Int_list.of_slice lats_c in
         let parts_c = Batch.column b (in_col "parts") in
         let parts_v = Slice.Int_list.of_slice parts_c in
         let polygons_c = Batch.column b (in_col "polygons") in
         let polygons_v = Slice.Int_list.of_slice polygons_c in
         let min_lon_v = Slice.Int.of_slice (Batch.column b min_lon_col) in
         let min_lat_v = Slice.Int.of_slice (Batch.column b min_lat_col) in
         let max_lon_v = Slice.Int.of_slice (Batch.column b max_lon_col) in
         let max_lat_v = Slice.Int.of_slice (Batch.column b max_lat_col) in
         let st = local_of stats in
         (* Exact bbox pre-drop before simplification/array allocation (unsnapped tiers
            only keep subsets of original vertices, so bbox never grows). *)
         let pre_drop row ~cls ~closed ~has_box =
           if can_pre_drop && has_box then
             let fill = Style.has_fill cls in
             let x0 = Slice.Int.get min_lon_v row
             and y0 = Slice.Int.get min_lat_v row in
             let x1 = Slice.Int.get max_lon_v row
             and y1 = Slice.Int.get max_lat_v row in
             if closed && fill then
               tier.min_area_px >. 0.
               && (not (tiles cls))
               &&
               let w = float (x1 - x0 + 2) *. unit_m in
               let ya0, e0 = fast_y_approx_err y0
               and ya1, e1 = fast_y_approx_err y1 in
               let h_approx = ya1 -. ya0 +. (2. *. unit_m) in
               let err = e0 +. e1 in
               if w *. (h_approx +. err) <. min_area_m2 then true
               else if w *. (h_approx -. err) >=. min_area_m2 then false
               else
                 let h =
                   Mercator.y_of_lat (deg y1)
                   -. Mercator.y_of_lat (deg y0)
                   +. (2. *. unit_m)
                 in
                 w *. h <. min_area_m2
             else
               tier.drop_px >. 0.
               &&
               let w = float (x1 - x0) *. unit_m in
               if w >=. drop_m then false
               else
                 let ya0, e0 = fast_y_approx_err y0
                 and ya1, e1 = fast_y_approx_err y1 in
                 let h_approx = ya1 -. ya0 in
                 let err = e0 +. e1 in
                 if h_approx +. err <. drop_m then true
                 else if h_approx -. err >=. drop_m then false
                 else
                   let h =
                     Mercator.y_of_lat (deg y1) -. Mercator.y_of_lat (deg y0)
                   in
                   Float.max w h <. drop_m
           else false
         in
         fun row ->
           let cls = Slice.Int.get cls_v row in
           let closed = Slice.Bool.get closed_v row in
           let l0 = Slice.Int_list.row_start lons_v row
           and l1 = Slice.Int_list.row_end lons_v row in
           let nv_in = l1 - l0 in
           let has_box = nv_in > 0 && not (Slice.Int.is_null min_lon_v row) in
           match grid_params with
           | Some (g, gcell, cx, cy) ->
               (* Snapped to the grid (format v3): zero-copy single-part fast path for
                  unsimplified features that stay inside one grid cell (~97% of tier 3),
                  reading lons/lats directly from the batch slice without intermediate
                  OCaml array allocations. *)
               st.l_input <- st.l_input + 1;
               st.l_vertices_in <- st.l_vertices_in + nv_in;
               let handled =
                 if no_simplify && has_box then
                   let p0 = Slice.Int_list.row_start parts_v row
                   and p1 = Slice.Int_list.row_end parts_v row in
                   let g0 = Slice.Int_list.row_start polygons_v row
                   and g1 = Slice.Int_list.row_end polygons_v row in
                   if
                     p1 - p0 = 2
                     && Slice.Int_list.elem parts_v p0 = 0
                     && Slice.Int_list.elem parts_v (p0 + 1) = nv_in
                     && ((not closed)
                        || g1 - g0 = 2
                           && Slice.Int_list.elem polygons_v g0 = 0
                           && Slice.Int_list.elem polygons_v (g0 + 1) = 1)
                   then begin
                     let frame = g.frame and quantum = g.quantum in
                     let origin_y = frame.origin_y in
                     let t0 = Slice.Int_list.row_start lats_v row in
                     let fill = Style.has_fill cls
                     and stroke = Style.has_stroke cls in
                     let s = st.l_snap in
                     match
                       (Slice.Int_list.elems lons_v, Slice.Int_list.elems lats_v)
                     with
                     | Slice.Int_list.I32 lons_b, Slice.Int_list.I32 lats_b ->
                         let gx32, gy32, tmp_ba =
                           let cur_dim = Bigarray.Array1.dim st.l_gx32 in
                           if nv_in <= cur_dim then (st.l_gx32, st.l_gy32, false)
                           else if nv_in <= 65_536 then begin
                             let ncap = ref (max 64 cur_dim) in
                             while !ncap < nv_in do
                               ncap := 2 * !ncap
                             done;
                             let cap = min 65_536 !ncap in
                             ignore (Engine_buffer.try_destroy st.l_gx32 : bool);
                             ignore (Engine_buffer.try_destroy st.l_gy32 : bool);
                             st.l_gx32 <-
                               Engine_buffer.create Engine_buffer.int32 cap;
                             st.l_gy32 <-
                               Engine_buffer.create Engine_buffer.int32 cap;
                             (st.l_gx32, st.l_gy32, false)
                           end
                           else
                             ( Engine_buffer.create Engine_buffer.int32 nv_in,
                               Engine_buffer.create Engine_buffer.int32 nv_in,
                               true )
                         in
                         let flags =
                           (if closed then 1 else 0)
                           lor (if fill then 2 else 0)
                           lor if not (fill && stroke) then 4 else 0
                         in
                         let res =
                           if nv_in >= 512 then
                             rust_tier_snap_single_i32_ba_rel lons_b l0 lats_b
                               t0 nv_in frame.origin_x origin_y quantum flags cx
                               cy gcell gx32 gy32
                           else
                             rust_tier_snap_single_i32_ba lons_b l0 lats_b t0
                               nv_in frame.origin_x origin_y quantum flags cx cy
                               gcell gx32 gy32
                         in
                         let ok =
                           if res land 1 = 0 then false
                           else begin
                             let n = res lsr 3 in
                             let undecided = (res lsr 1) land 1 <> 0 in
                             if not closed then begin
                               s.line_parts.(cls) <- s.line_parts.(cls) + 1;
                               s.vertices_removed.(cls) <-
                                 s.vertices_removed.(cls) + (nv_in - n)
                             end
                             else begin
                               s.rings.(cls) <- s.rings.(cls) + 1;
                               s.vertices_removed.(cls) <-
                                 s.vertices_removed.(cls) + (nv_in - n);
                               if undecided then
                                 s.undecided.(cls) <- s.undecided.(cls) + 1
                             end;
                             st.l_rows <- st.l_rows + 1;
                             st.l_vertices_out <- st.l_vertices_out + n;
                             st.l_class_vertices.(cls) <-
                               st.l_class_vertices.(cls) + n;
                             let x0 = Slice.Int.get min_lon_v row
                             and y0 = Slice.Int.get min_lat_v row in
                             let x1 = Slice.Int.get max_lon_v row
                             and y1 = Slice.Int.get max_lat_v row in
                             let h = box_key x0 y0 x1 y1 in
                             Array.unsafe_set st.l_part2 1 n;
                             let o = Rows.record out in
                             Record.set_int o Piece.piece 0;
                             Record.set_bool o Piece.closed closed;
                             Record.set_int32_subarray o Piece.lons gx32 0 n;
                             Record.set_int32_subarray o Piece.lats gy32 0 n;
                             Record.set_int_subarray o Piece.parts st.l_part2 0
                               2;
                             if closed then
                               Record.set_int_subarray o Piece.polygons
                                 const_poly2 0 2
                             else
                               Record.copy_from o Piece.polygons polygons_c row;
                             Record.set_int o Piece.min_lon x0;
                             Record.set_int o Piece.min_lat y0;
                             Record.set_int o Piece.max_lon x1;
                             Record.set_int o Piece.max_lat y1;
                             Record.set_int o Piece.hilbert h;
                             Record.set_int_subarray o Piece.fallback empty_ints
                               0 0;
                             Rows.commit out;
                             true
                           end
                         in
                         if tmp_ba then begin
                           ignore (Engine_buffer.try_destroy gx32 : bool);
                           ignore (Engine_buffer.try_destroy gy32 : bool)
                         end;
                         ok
                     | _ ->
                         let gx, gy =
                           if nv_in <= Array.length st.l_gx then
                             (st.l_gx, st.l_gy)
                           else if nv_in <= 65_536 then begin
                             let ncap = ref (max 64 (Array.length st.l_gx)) in
                             while !ncap < nv_in do
                               ncap := 2 * !ncap
                             done;
                             let cap = min 65_536 !ncap in
                             st.l_gx <- Array.make cap 0;
                             st.l_gy <- Array.make cap 0;
                             (st.l_gx, st.l_gy)
                           end
                           else (Array.make nv_in 0, Array.make nv_in 0)
                         in
                         let gx0 = ref max_int
                         and gy0 = ref max_int
                         and gx1 = ref min_int
                         and gy1 = ref min_int in
                         for i = 0 to nv_in - 1 do
                           let x =
                             round_to_int
                               (Map_pack.x_of_lon frame
                                  (Slice.Int_list.elem lons_v (l0 + i))
                               /. quantum)
                           and y =
                             fast_y_rounded ~origin:origin_y ~scale:quantum
                               (Slice.Int_list.elem lats_v (t0 + i))
                           in
                           Array.unsafe_set gx i x;
                           Array.unsafe_set gy i y;
                           if x < !gx0 then gx0 := x;
                           if x > !gx1 then gx1 := x;
                           if y < !gy0 then gy0 := y;
                           if y > !gy1 then gy1 := y
                         done;
                         if not closed then begin
                           let n = clean_line_in_place gx gy nv_in in
                           let clean = n = nv_in in
                           let bx0, by0, bx1, by1 =
                             if clean then (!gx0, !gy0, !gx1, !gy1)
                             else bounds_len gx gy n
                           in
                           if
                             n >= 2
                             && ((fill && stroke)
                                || floor_div (bx0 - cx) gcell
                                   = floor_div (bx1 - cx) gcell
                                   && floor_div (by0 - cy) gcell
                                      = floor_div (by1 - cy) gcell)
                           then begin
                             s.line_parts.(cls) <- s.line_parts.(cls) + 1;
                             s.vertices_removed.(cls) <-
                               s.vertices_removed.(cls) + (nv_in - n);
                             st.l_rows <- st.l_rows + 1;
                             st.l_vertices_out <- st.l_vertices_out + n;
                             st.l_class_vertices.(cls) <-
                               st.l_class_vertices.(cls) + n;
                             let x0 = Slice.Int.get min_lon_v row
                             and y0 = Slice.Int.get min_lat_v row in
                             let x1 = Slice.Int.get max_lon_v row
                             and y1 = Slice.Int.get max_lat_v row in
                             let h = box_key x0 y0 x1 y1 in
                             Array.unsafe_set st.l_part2 1 n;
                             let o = Rows.record out in
                             Record.set_int o Piece.piece 0;
                             Record.set_bool o Piece.closed false;
                             Record.set_int_subarray o Piece.lons gx 0 n;
                             Record.set_int_subarray o Piece.lats gy 0 n;
                             Record.set_int_subarray o Piece.parts st.l_part2 0
                               2;
                             Record.copy_from o Piece.polygons polygons_c row;
                             Record.set_int o Piece.min_lon x0;
                             Record.set_int o Piece.min_lat y0;
                             Record.set_int o Piece.max_lon x1;
                             Record.set_int o Piece.max_lat y1;
                             Record.set_int o Piece.hilbert h;
                             Record.set_int_subarray o Piece.fallback empty_ints
                               0 0;
                             Rows.commit out;
                             true
                           end
                           else false
                         end
                         else begin
                           let clean = is_clean_ring_len gx gy nv_in in
                           let n, kx, ky, bx0, by0, bx1, by1 =
                             if clean then
                               (nv_in, gx, gy, !gx0, !gy0, !gx1, !gy1)
                             else
                               let kept =
                                 Topology.clean_ring (Array.sub gx 0 nv_in)
                                   (Array.sub gy 0 nv_in)
                               in
                               let n = Array.length kept in
                               let kx =
                                 Array.init n (fun i ->
                                     Array.unsafe_get gx
                                       (Array.unsafe_get kept i))
                               and ky =
                                 Array.init n (fun i ->
                                     Array.unsafe_get gy
                                       (Array.unsafe_get kept i))
                               in
                               let bx0, by0, bx1, by1 =
                                 if n > 0 then bounds kx ky else (0, 0, 0, 0)
                               in
                               (n, kx, ky, bx0, by0, bx1, by1)
                           in
                           if
                             n >= 3
                             && ring_area2 kx ky 0 n <> 0
                             && ((fill && stroke)
                                || floor_div (bx0 - cx) gcell
                                   = floor_div (bx1 - cx) gcell
                                   && floor_div (by0 - cy) gcell
                                      = floor_div (by1 - cy) gcell)
                           then
                             let ok, undecided =
                               if (not fill) || n = 3 then (true, false)
                               else
                                 match
                                   Spatial_geom.Predicates
                                   .ring_self_intersects_arrays kx ky n
                                 with
                                 | Some false -> (true, false)
                                 | None -> (true, true)
                                 | Some true -> (false, false)
                             in
                             if ok then begin
                               s.rings.(cls) <- s.rings.(cls) + 1;
                               s.vertices_removed.(cls) <-
                                 s.vertices_removed.(cls) + (nv_in - n);
                               if undecided then
                                 s.undecided.(cls) <- s.undecided.(cls) + 1;
                               st.l_rows <- st.l_rows + 1;
                               st.l_vertices_out <- st.l_vertices_out + n;
                               st.l_class_vertices.(cls) <-
                                 st.l_class_vertices.(cls) + n;
                               let x0 = Slice.Int.get min_lon_v row
                               and y0 = Slice.Int.get min_lat_v row in
                               let x1 = Slice.Int.get max_lon_v row
                               and y1 = Slice.Int.get max_lat_v row in
                               let h = box_key x0 y0 x1 y1 in
                               Array.unsafe_set st.l_part2 1 n;
                               let o = Rows.record out in
                               Record.set_int o Piece.piece 0;
                               Record.set_bool o Piece.closed true;
                               Record.set_int_subarray o Piece.lons kx 0 n;
                               Record.set_int_subarray o Piece.lats ky 0 n;
                               Record.set_int_subarray o Piece.parts st.l_part2
                                 0 2;
                               Record.set_int_subarray o Piece.polygons
                                 const_poly2 0 2;
                               Record.set_int o Piece.min_lon x0;
                               Record.set_int o Piece.min_lat y0;
                               Record.set_int o Piece.max_lon x1;
                               Record.set_int o Piece.max_lat y1;
                               Record.set_int o Piece.hilbert h;
                               Record.set_int_subarray o Piece.fallback
                                 empty_ints 0 0;
                               Rows.commit out;
                               true
                             end
                             else false
                           else false
                         end
                   end
                   else false
                 else false
               in
               if not handled then
                 begin if pre_drop row ~cls ~closed ~has_box then
                   st.l_dropped <- st.l_dropped + 1
                 else begin
                   let shape =
                     ( closed,
                       Slice.get_int_array lons_c row,
                       Slice.get_int_array lats_c row,
                       Slice.get_int_array parts_c row,
                       Slice.get_int_array polygons_c row )
                   in
                   let pieces, cut =
                     transform_full ~grid:(g, st.l_snap) ~topo:st.l_topo tier
                       ~cls shape
                   in
                   if match pieces with [] -> true | _ -> false then
                     st.l_dropped <- st.l_dropped + 1
                   else begin
                     if cut then st.l_shattered <- st.l_shattered + 1;
                     let source = no_simplify && has_box && not cut in
                     let idx = ref 0 in
                     List.iter
                       (fun ( ((closed, xs', ys, parts, polygons) : shape),
                              fallback ) ->
                         let piece = if cut then !idx + 1 else 0 in
                         incr idx;
                         let nv = Array.length xs' in
                         st.l_rows <- st.l_rows + 1;
                         st.l_vertices_out <- st.l_vertices_out + nv;
                         st.l_class_vertices.(cls) <-
                           st.l_class_vertices.(cls) + nv;
                         let x0, y0, x1, y1 =
                           if source then
                             ( Slice.Int.get min_lon_v row,
                               Slice.Int.get min_lat_v row,
                               Slice.Int.get max_lon_v row,
                               Slice.Int.get max_lat_v row )
                           else
                             let x0, y0, x1, y1 = bounds xs' ys in
                             ( lon_of_grid g x0,
                               lat_of_grid g y0,
                               lon_of_grid g x1,
                               lat_of_grid g y1 )
                         in
                         let h = box_key x0 y0 x1 y1 in
                         let o = Rows.record out in
                         Record.set_int o Piece.piece piece;
                         Record.set_bool o Piece.closed closed;
                         Record.set_int_array o Piece.lons xs';
                         Record.set_int_array o Piece.lats ys;
                         Record.set_int_array o Piece.parts parts;
                         Record.set_int_array o Piece.polygons polygons;
                         Record.set_int o Piece.min_lon x0;
                         Record.set_int o Piece.min_lat y0;
                         Record.set_int o Piece.max_lon x1;
                         Record.set_int o Piece.max_lat y1;
                         Record.set_int o Piece.hilbert h;
                         Record.set_int_array o Piece.fallback fallback;
                         Rows.commit out)
                       pieces
                   end
                 end
                 end
           | None ->
               (* Tier-3 zero-copy passthrough when no simplification/drop applies and the
              feature stays inside a single shatter cell (~98% of tier-3 features). *)
               if no_simplify && has_box then begin
                 let x0 = Slice.Int.get min_lon_v row
                 and y0 = Slice.Int.get min_lat_v row in
                 let x1 = Slice.Int.get max_lon_v row
                 and y1 = Slice.Int.get max_lat_v row in
                 let fill = Style.has_fill cls
                 and stroke = Style.has_stroke cls in
                 if
                   (fill && stroke)
                   || floor_div x0 cell = floor_div x1 cell
                      && floor_div y0 cell = floor_div y1 cell
                 then begin
                   (* A fill with a polygon of two rings or more: its rings sharing edges
                  merged (merge_shared), the rest copied. *)
                   let merged =
                     if
                       closed && fill
                       && Slice.list_length parts_c row - 1
                          > Slice.list_length polygons_c row - 1
                     then
                       merge_shared ~topo:st.l_topo ~cls
                         ( closed,
                           Slice.get_int_array lons_c row,
                           Slice.get_int_array lats_c row,
                           Slice.get_int_array parts_c row,
                           Slice.get_int_array polygons_c row )
                     else None
                   in
                   let nv_out =
                     match merged with
                     | Some (_, xs, _, _, _) -> Array.length xs
                     | None -> nv_in
                   in
                   st.l_input <- st.l_input + 1;
                   st.l_vertices_in <- st.l_vertices_in + nv_in;
                   st.l_rows <- st.l_rows + 1;
                   st.l_vertices_out <- st.l_vertices_out + nv_out;
                   st.l_class_vertices.(cls) <-
                     st.l_class_vertices.(cls) + nv_out;
                   let h = box_key x0 y0 x1 y1 in
                   let o = Rows.record out in
                   Record.set_int o Piece.piece 0;
                   Record.set_bool o Piece.closed closed;
                   (match merged with
                   | None ->
                       Record.copy_from o Piece.lons lons_c row;
                       Record.copy_from o Piece.lats lats_c row;
                       Record.copy_from o Piece.parts parts_c row;
                       Record.copy_from o Piece.polygons polygons_c row
                   | Some (_, xs, ys, parts, polygons) ->
                       Record.set_int_array o Piece.lons xs;
                       Record.set_int_array o Piece.lats ys;
                       Record.set_int_array o Piece.parts parts;
                       Record.set_int_array o Piece.polygons polygons);
                   Record.set_int o Piece.min_lon x0;
                   Record.set_int o Piece.min_lat y0;
                   Record.set_int o Piece.max_lon x1;
                   Record.set_int o Piece.max_lat y1;
                   Record.set_int o Piece.hilbert h;
                   Record.set_int_subarray o Piece.fallback empty_ints 0 0;
                   Rows.commit out
                 end
                 else begin
                   let xs = Slice.get_int_array lons_c row in
                   let shape =
                     ( closed,
                       xs,
                       Slice.get_int_array lats_c row,
                       Slice.get_int_array parts_c row,
                       Slice.get_int_array polygons_c row )
                   in
                   let pieces, cut =
                     transform ~topo:st.l_topo tier ~cls shape
                   in
                   st.l_input <- st.l_input + 1;
                   st.l_vertices_in <- st.l_vertices_in + nv_in;
                   if match pieces with [] -> true | _ -> false then
                     st.l_dropped <- st.l_dropped + 1
                   else begin
                     if cut then st.l_shattered <- st.l_shattered + 1;
                     let idx = ref 0 in
                     List.iter
                       (fun ((closed, xs', ys, parts, polygons) : shape) ->
                         let piece = if cut then !idx + 1 else 0 in
                         incr idx;
                         let nv = Array.length xs' in
                         st.l_rows <- st.l_rows + 1;
                         st.l_vertices_out <- st.l_vertices_out + nv;
                         st.l_class_vertices.(cls) <-
                           st.l_class_vertices.(cls) + nv;
                         let x0, y0, x1, y1 = bounds xs' ys in
                         let h = box_key x0 y0 x1 y1 in
                         let o = Rows.record out in
                         Record.set_int o Piece.piece piece;
                         Record.set_bool o Piece.closed closed;
                         Record.set_int_array o Piece.lons xs';
                         Record.set_int_array o Piece.lats ys;
                         Record.set_int_array o Piece.parts parts;
                         Record.set_int_array o Piece.polygons polygons;
                         Record.set_int o Piece.min_lon x0;
                         Record.set_int o Piece.min_lat y0;
                         Record.set_int o Piece.max_lon x1;
                         Record.set_int o Piece.max_lat y1;
                         Record.set_int o Piece.hilbert h;
                         Record.set_int_subarray o Piece.fallback empty_ints 0 0;
                         Rows.commit out)
                       pieces
                   end
                 end
               end
               else
                 begin if pre_drop row ~cls ~closed ~has_box then begin
                   st.l_input <- st.l_input + 1;
                   st.l_vertices_in <- st.l_vertices_in + nv_in;
                   st.l_dropped <- st.l_dropped + 1
                 end
                 else begin
                   let xs = Slice.get_int_array lons_c row in
                   let shape =
                     ( closed,
                       xs,
                       Slice.get_int_array lats_c row,
                       Slice.get_int_array parts_c row,
                       Slice.get_int_array polygons_c row )
                   in
                   let pieces, cut =
                     transform ~topo:st.l_topo tier ~cls shape
                   in
                   st.l_input <- st.l_input + 1;
                   st.l_vertices_in <- st.l_vertices_in + Array.length xs;
                   if match pieces with [] -> true | _ -> false then
                     st.l_dropped <- st.l_dropped + 1
                   else begin
                     if cut then st.l_shattered <- st.l_shattered + 1;
                     let idx = ref 0 in
                     List.iter
                       (fun ((closed, xs', ys, parts, polygons) : shape) ->
                         let piece = if cut then !idx + 1 else 0 in
                         incr idx;
                         let nv = Array.length xs' in
                         st.l_rows <- st.l_rows + 1;
                         st.l_vertices_out <- st.l_vertices_out + nv;
                         st.l_class_vertices.(cls) <-
                           st.l_class_vertices.(cls) + nv;
                         let x0, y0, x1, y1 = bounds xs' ys in
                         let h = box_key x0 y0 x1 y1 in
                         let o = Rows.record out in
                         Record.set_int o Piece.piece piece;
                         Record.set_bool o Piece.closed closed;
                         Record.set_int_array o Piece.lons xs';
                         Record.set_int_array o Piece.lats ys;
                         Record.set_int_array o Piece.parts parts;
                         Record.set_int_array o Piece.polygons polygons;
                         Record.set_int o Piece.min_lon x0;
                         Record.set_int o Piece.min_lat y0;
                         Record.set_int o Piece.max_lon x1;
                         Record.set_int o Piece.max_lat y1;
                         Record.set_int o Piece.hilbert h;
                         Record.set_int_subarray o Piece.fallback empty_ints 0 0;
                         Rows.commit out)
                       pieces
                   end
                 end
                 end)
  (* The input geometry columns are named like the outputs: keep the outputs. *)
  |> Q.select
       [
         cls_col;
         bucket_col;
         osm_type_col;
         osm_id_col;
         Piece.piece;
         Piece.closed;
         Piece.lons;
         Piece.lats;
         Piece.parts;
         Piece.polygons;
         Piece.min_lon;
         Piece.min_lat;
         Piece.max_lon;
         Piece.max_lat;
         Piece.hilbert;
         Piece.fallback;
       ]

(* At the places given instead of their own. *)
let placed place q =
  match place with
  | None -> q
  | Some place ->
      q
      |> Q.select
           [
             cls_col;
             bucket_col;
             osm_type_col;
             osm_id_col;
             Piece.piece;
             Piece.closed;
             Piece.lons;
             Piece.lats;
             Piece.parts;
             Piece.polygons;
             Piece.min_lon;
             Piece.min_lat;
             Piece.max_lon;
             Piece.max_lat;
             E.as_ "hilbert" place;
             Piece.fallback;
           ]

let roofs tables by_parts tier =
  made true (Building_parts.steps tables by_parts)
  |> transformed (new_collector ()) tier
  |> placed (Some (Building_parts.place by_parts))
  |> Q.bind Feature.def
  |> Q.order_by [ Feature.hilbert; Feature.osm_type; Feature.osm_id ]

let query ?(shared_routes = false) ?coarse_polygons ?lines ?grid tables tier =
  let stats = new_collector () in
  let all_classes =
    Array.for_all (in_tier tier) (Array.init Style.count Fun.id)
  in
  (* Each source runs its filter, row function and projection in parallel on all domains,
     feeding the union and final Hilbert sort directly with no intermediate pieces table. *)
  let q =
    Q.union
      (List.map
         (fun (place, source) ->
           let s =
             if all_classes then source
             else
               source
               |> Q.filter
                    (E.func1 "in_tier" Type.int Type.bool (in_tier tier) cls_col)
           in
           s |> transformed ?grid stats tier |> placed place)
         (sources_with ~shared_routes ~filter_tier:true ?coarse_polygons ?lines
            ~tier tables))
    |> Q.bind Feature.def
    |> Q.order_by
         [ Feature.hilbert; Feature.osm_type; Feature.osm_id; Feature.piece ]
  in
  (q, fun () -> finalize_stats stats)

let build ?shared_routes ?coarse_polygons ?lines ?grid db tables ~index tier =
  let path = Printf.sprintf "render/tier%d" index in
  let q, finish_stats =
    query ?shared_routes ?coarse_polygons ?lines ?grid tables tier
  in
  Db.materialize db path q;
  (Db.table db path ~def:Feature.def, finish_stats ())
