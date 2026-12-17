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

let set_row out ~cat ~named ~text ~osm_type ~osm_id ~lon ~lat
    ~box:(x0, y0, x1, y1) ~area =
  Rows.add out (fun o ->
      Record.set o Row.cat cat;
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
               set_row out ~cat ~named ~text ~osm_type:0
                 ~osm_id:(Slice.get osm_id_c row) ~lon ~lat
                 ~box:(lon, lat, lon, lat) ~area:0.
           end)
  |> Q.select row_cols

let areas (t : Build.tables) =
  Q.scan t.polygons
  |> Q.flat_map_batch ~at_most_one:true "poi_area" Row.def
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
         let lons_c = Batch.column b P.lons
         and lats_c = Batch.column b P.lats in
         let rings_c = Batch.column b P.rings
         and polygons_c = Batch.column b P.polygons in
         let keys_c = Batch.column b P.tag_keys
         and vals_c = Batch.column b P.tag_values in
         let kc = Slice.String_list_codes.of_slice keys_c
         and vc = Slice.String_list_codes.of_slice vals_c in
         let maybe = Poi_style.compile ~keys:kc ~values:vc in
         let style_class = Style.compile_classifier Area ~keys:kc ~values:vc in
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
             (* A named area of water, a park or a wood has its area label. *)
             let labelled () =
               named
               &&
               let sc = style_class row in
               sc >= 0
               &&
               match Label_style.area_class sc with
               | Some c -> c <> building_cls && c <> landuse_cls
               | None -> false
             in
             let labelled = cat >= 0 && labelled () in
             if labelled then lc.labelled <- lc.labelled + 1;
             if cat >= 0 && not labelled then
               let lons = Slice.get_int_array lons_c row
               and lats = Slice.get_int_array lats_c row in
               match
                 Labels.area_anchor lons lats
                   (Slice.get_int_array rings_c row)
                   (Slice.get_int_array polygons_c row)
               with
               | None -> ()
               | Some (_, y, area)
                 when (not named) && cat = parking
                      && not (Poi_style.large_parking ~area_m2:area ~lat:y) ->
                   let grp = Poi_style.categories.(cat).group in
                   lc.unnamed.(grp) <- lc.unnamed.(grp) + 1
               | Some (x, y, area) ->
                   let box = Labels.bounds lons lats in
                   let osm_type =
                     match Slice.get osm_type_c row with
                     | "relation" -> 2
                     | _ -> 1
                   in
                   let text =
                     Poi_style.label_text ~cat
                       ~name:(Option.value text ~default:"")
                       tags
                   in
                   set_row out ~cat ~named ~text ~osm_type
                     ~osm_id:(Slice.get osm_id_c row) ~lon:x ~lat:y ~box ~area
           end)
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

(* The counts of the aggregate (one group: it runs once). *)
let counts = Atomic.make (0, 0, 0, 0, [||])

let materialize db (t : Build.tables) =
  let udf =
    Agg.udf_record "poi_dedup" Kept.def row_cols (fun g o ->
        let n = Group.length g in
        let col c = Group.column g c in
        let ints c =
          let s = col c in
          Array.init n (Slice.get s)
        in
        let cat = ints Row.cat
        and osm_type = ints Row.osm_type
        and osm_id = ints Row.osm_id in
        let lon = ints Row.lon and lat = ints Row.lat in
        let x0 = ints Row.x0
        and y0 = ints Row.y0
        and x1 = ints Row.x1
        and y1 = ints Row.y1 in
        let named =
          let s = col Row.named in
          Array.init n (Slice.get s)
        in
        let text =
          let s = col Row.text in
          Array.init n (Slice.get s)
        in
        let area =
          let s = col Row.area in
          Array.init n (Slice.get s)
        in
        let box = Array.init n (fun i -> (x0.(i), y0.(i), x1.(i), y1.(i))) in
        let kept, anchors, dropped, merged =
          dedup ~cat ~named ~text ~osm_type ~osm_id ~lon ~lat ~box
        in
        let nodes =
          Array.fold_left (fun a ty -> if ty = 0 then a + 1 else a) 0 osm_type
        in
        let pk = Array.make (Array.length parking_sizes) 0 in
        (* Unnamed parkings by their area (square metres on the ground). *)
        Array.iter
          (fun i ->
            if
              (not named.(i))
              && cat.(i) = Poi_style.index "parking"
              && osm_type.(i) <> 0
            then begin
              let c = Float.cos (float lat.(i) *. 1e-7 *. Float.pi /. 180.) in
              let a = area.(i) *. c *. c in
              Array.iteri
                (fun k m -> if a >=. m then pk.(k) <- pk.(k) + 1)
                parking_sizes
            end)
          kept;
        Atomic.set counts (nodes, n - nodes, dropped, merged, pk);
        let group i = Poi_style.categories.(cat.(i)).group in
        Record.set_int_array o Kept.cls
          (Array.map (fun i -> Label_style.count + cat.(i)) kept);
        Record.set_int_array o Kept.priority
          (Array.map
             (fun i ->
               let c = Float.cos (float lat.(i) *. 1e-7 *. Float.pi /. 180.) in
               Poi_style.priority ~cat:cat.(i) ~group:(group i) ~named:named.(i)
                 ~ground_m2:(area.(i) *. c *. c))
             kept);
        Record.set o Kept.min_zoom
          (Array.to_list
             (Array.map (fun i -> Poi_style.group_zoom (group i)) kept));
        Record.set o Kept.text
          (Array.to_list (Array.map (fun i -> text.(i)) kept));
        Record.set_int_array o Kept.osm_type
          (Array.map (fun i -> osm_type.(i)) kept);
        Record.set_int_array o Kept.osm_id
          (Array.map (fun i -> osm_id.(i)) kept);
        Record.set_int_array o Kept.lon (Array.map fst anchors);
        Record.set_int_array o Kept.lat (Array.map snd anchors))
  in
  let u_lon = col ~ty:Type.int "lon" and u_lat = col ~ty:Type.int "lat" in
  let q =
    Q.union [ nodes t; areas t ]
    |> Q.group_by [] [ udf ]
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
           fun row out ->
             let lon = Slice.get lon_c row and lat = Slice.get lat_c row in
             Rows.add out (fun o ->
                 Record.set_int_array o Geom.lons [| lon |];
                 Record.set_int_array o Geom.lats [| lat |];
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
    |> Q.order_by
         [ Labels.Label.hilbert; Labels.Label.osm_type; Labels.Label.osm_id ]
  in
  let gen = Atomic.fetch_and_add current_gen 1 + 1 in
  Atomic.set counts (0, 0, 0, 0, Array.make (Array.length parking_sizes) 0);
  Db.materialize db path q;
  let table = Db.table db path ~def:Labels.Label.def in
  let nn, na, dropped_nodes, merged_stops, unnamed_parkings =
    Atomic.get counts
  in
  let unnamed, places, labelled_areas = collect_local_counts gen in
  let per = Array.make Poi_style.count (0, 0, 0) in
  let module L = Labels.Label in
  Q.scan table
  |> Q.select [ L.cls; L.text; L.osm_type ]
  |> Q.iter_batches (fun b ->
      let cls = Batch.column b L.cls
      and tx = Batch.column b L.text
      and ty = Batch.column b L.osm_type in
      for i = 0 to Batch.length b - 1 do
        let c = Slice.get cls i - Label_style.count in
        let r, nm, ar = per.(c) in
        per.(c) <-
          ( r + 1,
            (if not (String.equal (Slice.get tx i) "") then nm + 1 else nm),
            if Slice.get ty i <> 0 then ar + 1 else ar )
      done);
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
