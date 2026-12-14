(* The R-tree on the Monaco and Liechtenstein extracts: for the points, lines and
   polygons tables, 10,000 random bbox queries, 10,000 k-nearest queries and 10,000
   point locations (on polygons; 1,000 on lines and points) against brute force over the
   rows; then a few point locations and nearest points against GDAL.

   Usage: test_rtree_data.exe GDAL_SCRIPT [PBF...]. Prints SKIP (exit 0) without the
   data; skips the GDAL part without python3 and the osgeo bindings. *)

open Engine
open Osm_geometry
module R = Spatial_rtree.Rtree
module Geom = Spatial_geom.Geom
module Pred = Spatial_geom.Predicates
module Dist = Spatial_geom.Distance

let skip fmt =
  Printf.ksprintf
    (fun s ->
      Printf.printf "SKIP rtree data test: %s\n%!" s;
      exit 0)
    fmt

let find_data name =
  let rec up dir acc =
    let acc = Filename.concat (Filename.concat dir "data") name :: acc in
    let parent = Filename.dirname dir in
    if parent = dir then List.rev acc else up parent acc
  in
  List.find_opt Sys.file_exists (up (Sys.getcwd ()) [])

let failures = ref 0
let gdal_failures = ref 0

let report fmt =
  Printf.ksprintf
    (fun s ->
      incr failures;
      if !failures <= 20 then print_endline ("FAIL " ^ s))
    fmt

let report_gdal fmt =
  Printf.ksprintf
    (fun s ->
      incr gdal_failures;
      if !gdal_failures <= 20 then print_endline ("FAIL (GDAL) " ^ s))
    fmt

(* ---- The tables, read whole for brute force ---- *)

type rows = {
  name : string;
  t : R.t;
  boxes : (int * int * int * int) array;
  features : R.feature array;
  ids : string array;  (** "n123", "w123", "r123" *)
}

let ints l = Array.of_list l
let coords xs ys = Geom.Coords.of_arrays (ints xs) (ints ys)

let read_rows db path ~box ~geometry =
  ignore (R.build_in_db db path ~box ~geometry : R.info);
  let t = R.load db path in
  let table = R.table t in
  let boxes = ref [] and features = ref [] and ids = ref [] in
  let int n = col ~ty:Type.int n and list n = col ~ty:Type.(list int) n in
  let has c = List.mem c (Table.column_names table) in
  Q.iter_rows
    (fun r ->
      let g n = Row.get r (int n) and l n = Row.get r (list n) in
      let b, f =
        match geometry with
        | R.Points _ ->
            ( (g "lon", g "lat", g "lon", g "lat"),
              R.Point_feature (g "lon", g "lat") )
        | R.Lines _ ->
            ( (g "min_lon", g "min_lat", g "max_lon", g "max_lat"),
              R.Line_feature (coords (l "lons") (l "lats")) )
        | R.Polygons _ ->
            ( (g "min_lon", g "min_lat", g "max_lon", g "max_lat"),
              R.Polygon_feature
                {
                  Geom.Multi_polygon.coords = coords (l "lons") (l "lats");
                  rings = ints (l "rings");
                  polygons = ints (l "polygons");
                } )
      in
      let kind =
        if has "osm_type" then
          String.sub (Row.get r (col ~ty:Type.string "osm_type")) 0 1
        else if path = Feature_tables.Points.path then "n"
        else "w"
      in
      boxes := b :: !boxes;
      features := f :: !features;
      ids := (kind ^ string_of_int (g "osm_id")) :: !ids)
    (Q.scan table);
  let a l = Array.of_list (List.rev l) in
  { name = path; t; boxes = a !boxes; features = a !features; ids = a !ids }

(* ---- Brute force ---- *)

let brute_search rows (q : R.box) =
  let out = ref [] in
  Array.iteri
    (fun i (x0, y0, x1, y1) ->
      if x0 <= q.max_x && q.min_x <= x1 && y0 <= q.max_y && q.min_y <= y1 then
        out := i :: !out)
    rows.boxes;
  Array.of_list (List.rev !out)

let full_nearest rows ~kx ~k (x, y) =
  Array.to_list
    (Array.mapi (fun i f -> (i, R.distance2 ~kx x y f)) rows.features)
  |> List.filter (fun (_, d) -> d < infinity)
  |> List.sort (fun (i, d) (j, e) -> compare (d, i) (e, j))
  |> List.filteri (fun i _ -> i < k)

(* All rows, pruned by box distance only (no tree), checked against [full_nearest]:
   the k rows of smallest box distance give a bound [d] on the k-th distance (k rows
   are at most that far); a row of the answer is at most [d] away, so its box too. *)
let scan_nearest rows ~kx ~k (x, y) =
  let n = Array.length rows.boxes in
  let bd =
    Array.map
      (fun (x0, y0, x1, y1) ->
        Dist.point_box2 ~kx x y
          { Pred.xmin = x0; ymin = y0; xmax = x1; ymax = y1 })
      rows.boxes
  in
  let exact i = R.distance2 ~kx x y rows.features.(i) in
  let best l =
    List.filter (fun (_, d) -> d < infinity) l
    |> List.sort (fun (i, d) (j, e) ->
        match Float.compare d e with 0 -> Int.compare i j | c -> c)
    |> List.filteri (fun i _ -> i < k)
  in
  if n = 0 then []
  else begin
    let sorted = Array.copy bd in
    Array.sort Float.compare sorted;
    let tb = sorted.(min (k - 1) (n - 1)) in
    let first =
      List.filter_map
        (fun i -> if bd.(i) <= tb then Some (i, exact i) else None)
        (List.init n Fun.id)
    in
    let d =
      match List.rev (best first) with
      | (_, d) :: _ when List.length (best first) = k -> d
      | _ -> infinity
    in
    best
      (List.filter_map
         (fun i ->
           if Dist.lower_bound bd.(i) <= d then Some (i, exact i) else None)
         (List.init n Fun.id))
  end

let contains x y = function
  | R.Point_feature (x', y') -> x = x' && y = y'
  | R.Line_feature c ->
      let n = Geom.Coords.length c in
      let cx = Geom.Coords.x c and cy = Geom.Coords.y c in
      (n = 1 && cx 0 = x && cy 0 = y)
      || List.exists
           (fun i ->
             Pred.on_segment x y (cx i) (cy i) (cx (i + 1)) (cy (i + 1)))
           (List.init (max 0 (n - 1)) Fun.id)
  | R.Polygon_feature m ->
      List.exists
        (fun p ->
          Pred.point_in_polygon (Geom.Multi_polygon.polygon m p) x y
          <> Pred.Outside)
        (List.init (Geom.Multi_polygon.num_polygons m) Fun.id)

let brute_at rows (x, y) =
  let out = ref [] in
  Array.iteri
    (fun i (x0, y0, x1, y1) ->
      if
        x0 <= x && x <= x1 && y0 <= y && y <= y1
        && contains x y rows.features.(i)
      then out := i :: !out)
    rows.boxes;
  Array.of_list (List.rev !out)

(* ---- Random queries ---- *)

let extent rows =
  Array.fold_left
    (fun (a, b, c, d) (x0, y0, x1, y1) ->
      (min a x0, min b y0, max c x1, max d y1))
    (max_int, max_int, min_int, min_int)
    rows.boxes

let random_point rand rows =
  let x0, y0, x1, y1 = extent rows in
  let n = Array.length rows.boxes in
  let uniform () =
    ( x0 + Random.State.int rand (x1 - x0 + 1),
      y0 + Random.State.int rand (y1 - y0 + 1) )
  in
  match Random.State.int rand 3 with
  | _ when n = 0 -> uniform ()
  | 0 -> uniform ()
  | 1 -> (
      (* A vertex. *)
      let f = rows.features.(Random.State.int rand n) in
      match f with
      | R.Point_feature (x, y) -> (x, y)
      | R.Line_feature c | R.Polygon_feature { coords = c; _ } ->
          let i = Random.State.int rand (max 1 (Geom.Coords.length c)) in
          if Geom.Coords.length c = 0 then (x0, y0)
          else (Geom.Coords.x c i, Geom.Coords.y c i))
  | _ ->
      let a, b, c, d = rows.boxes.(Random.State.int rand n) in
      ( ((a + c) / 2) + Random.State.int rand 201 - 100,
        ((b + d) / 2) + Random.State.int rand 201 - 100 )

(* Half sizes: a point, ~10 m, a zoom-14 tile, a zoom-12 tile, the whole region. *)
let random_box rand rows i =
  let x, y = random_point rand rows in
  let w, h =
    match i mod 5 with
    | 0 -> (0, 0)
    | 1 -> (500, 500)
    | 2 -> (109_863, 75_000)
    | 3 -> (439_453, 300_000)
    | _ ->
        let x0, y0, x1, y1 = extent rows in
        (x1 - x0, y1 - y0)
  in
  { R.min_x = x - w; min_y = y - h; max_x = x + w; max_y = y + h }

let show_ids a = String.concat " " (Array.to_list (Array.map string_of_int a))

let cpu f =
  let c0 = Sys.time () in
  let r = f () in
  (r, Sys.time () -. c0)

let check_table rand rows ~n_search ~n_nearest ~n_at =
  let kx = cos (47. *. Float.pi /. 180.) in
  let (), t_search =
    cpu (fun () ->
        for i = 1 to n_search do
          let q = random_box rand rows i in
          let e = brute_search rows q and a = R.search rows.t q in
          if e <> a then
            report "%s search (%d,%d)-(%d,%d): expected %s, got %s" rows.name
              q.min_x q.min_y q.max_x q.max_y (show_ids e) (show_ids a)
        done)
  in
  let (), t_nearest =
    cpu (fun () ->
        for i = 1 to n_nearest do
          let p = random_point rand rows in
          let k = [| 1; 5; 20 |].(i mod 3) in
          let e = scan_nearest rows ~kx ~k p in
          (* The scan oracle itself against all distances, on a few queries. *)
          if i <= 30 && e <> full_nearest rows ~kx ~k p then
            report "%s: nearest oracle disagrees with the full scan" rows.name;
          let a = R.nearest ~kx rows.t ~k p in
          if e <> a then
            let show l =
              String.concat " "
                (List.map (fun (i, d) -> Printf.sprintf "%d:%h" i d) l)
            in
            report "%s nearest k=%d (%d,%d): expected %s, got %s" rows.name k
              (fst p) (snd p) (show e) (show a)
        done)
  in
  let (), t_at =
    cpu (fun () ->
        for _ = 1 to n_at do
          let p = random_point rand rows in
          let e = brute_at rows p and a = R.at rows.t p in
          if e <> a then
            report "%s at (%d,%d): expected %s, got %s" rows.name (fst p)
              (snd p) (show_ids e) (show_ids a)
        done)
  in
  Printf.printf
    "  %-20s %6d rows: %5d search, %5d nearest, %5d at (%.1f s, %.1f s, %.1f s \
     CPU with the oracles)\n\
     %!"
    rows.name (Array.length rows.boxes) n_search n_nearest n_at t_search
    t_nearest t_at

(* ---- GDAL ---- *)

let have_gdal () =
  Sys.command "python3 -c 'import osgeo.ogr' >/dev/null 2>&1" = 0

(* A point on no polygon's boundary: GDAL works on doubles, we on exact integers, so
   only points off the boundaries are compared. *)
let off_boundaries polygons (x, y) =
  let on = ref false in
  Array.iteri
    (fun i (x0, y0, x1, y1) ->
      if x0 <= x && x <= x1 && y0 <= y && y <= y1 then
        match polygons.features.(i) with
        | R.Polygon_feature m ->
            for p = 0 to Geom.Multi_polygon.num_polygons m - 1 do
              if
                Pred.point_in_polygon (Geom.Multi_polygon.polygon m p) x y
                = Pred.Boundary
              then on := true
            done
        | _ -> ())
    polygons.boxes;
  not !on

let gdal_check ~script ~work pbf ~points ~polygons rand =
  let queries = Filename.concat work "queries.txt"
  and out = Filename.concat work "gdal.txt" in
  let deg v = Printf.sprintf "%.7f" (float v *. 1e-7) in
  let rec sample n acc =
    if n = 0 then acc
    else
      let p = random_point rand polygons in
      if off_boundaries polygons p then sample (n - 1) (p :: acc)
      else sample n acc
  in
  let at = sample 200 [] in
  let near = List.init 100 (fun _ -> random_point rand points) in
  Out_channel.with_open_text queries (fun oc ->
      List.iter
        (fun (x, y) -> Printf.fprintf oc "at %s %s\n" (deg x) (deg y))
        at;
      List.iter
        (fun (x, y) -> Printf.fprintf oc "nearest %s %s\n" (deg x) (deg y))
        near);
  if
    Sys.command
      (Printf.sprintf "python3 -I %s %s %s %s" (Filename.quote script)
         (Filename.quote pbf) (Filename.quote queries) (Filename.quote out))
    <> 0
  then report_gdal "gdal_check.py failed"
  else begin
    let lines =
      Array.of_list (In_channel.with_open_text out In_channel.input_lines)
    in
    (* Line 0: GDAL's multipolygon ids; line 1: GDAL's point ids. *)
    let set_of line =
      let h = Hashtbl.create 1000 in
      List.iter
        (fun id -> if id <> "" then Hashtbl.replace h id ())
        (String.split_on_char ' ' line);
      h
    in
    let gdal_polygons = set_of lines.(0) and gdal_points = set_of lines.(1) in
    let ours_polygons = Hashtbl.create 1000
    and ours_points = Hashtbl.create 1000 in
    Array.iter (fun id -> Hashtbl.replace ours_polygons id ()) polygons.ids;
    Array.iter (fun id -> Hashtbl.replace ours_points id ()) points.ids;
    let agree = ref 0 and left_out = ref 0 in
    List.iteri
      (fun i p ->
        let theirs =
          List.filter (( <> ) "") (String.split_on_char ' ' lines.(i + 2))
        in
        let ours =
          Array.to_list
            (Array.map (fun r -> polygons.ids.(r)) (R.at polygons.t p))
        in
        (* Features only one side builds (see the geometry oracle) are left out. *)
        let common l =
          List.sort compare
            (List.filter
               (fun id ->
                 Hashtbl.mem gdal_polygons id && Hashtbl.mem ours_polygons id)
               l)
        in
        left_out :=
          !left_out + List.length theirs + List.length ours
          - (2 * List.length (common theirs));
        if common theirs = common ours then incr agree
        else
          report_gdal "at (%s, %s): GDAL %s, ours %s"
            (deg (fst p))
            (deg (snd p))
            (String.concat " " (common theirs))
            (String.concat " " (common ours)))
      at;
    let n_at = List.length at in
    let nagree = ref 0 and ncompared = ref 0 and ties = ref 0 in
    List.iteri
      (fun i (x, y) ->
        match String.split_on_char ' ' lines.(n_at + 2 + i) with
        | [ id; d ] when Hashtbl.mem ours_points id -> (
            incr ncompared;
            match R.nearest points.t ~k:1 (x, y) with
            | [ (r, d2) ] ->
                let ours_d = sqrt d2 *. 1e-7 and theirs_d = float_of_string d in
                if
                  Float.abs (ours_d -. theirs_d)
                  <= (1e-9 *. Float.max 1. theirs_d) +. 1e-12
                then begin
                  incr nagree;
                  if points.ids.(r) <> id then incr ties
                end
                else if
                  (not (Hashtbl.mem gdal_points points.ids.(r)))
                  && ours_d < theirs_d
                then
                  (* Our nearest is a point GDAL does not build. *)
                  incr nagree
                else
                  report_gdal
                    "nearest (%s, %s): GDAL %s at %s, ours %s at %.12g" (deg x)
                    (deg y) id d points.ids.(r) ours_d
            | _ -> report_gdal "nearest: no result")
        | _ -> ())
      near;
    Printf.printf
      "  GDAL: point in polygon %d/%d agree (%d ids of features built by one \
       side only left out); nearest point %d/%d agree (%d equidistant ties)\n\
       %!"
      !agree n_at !left_out !nagree !ncompared !ties
  end

(* ---- One extract ---- *)

let extract ~script ~row_group_size pbf =
  let name =
    Filename.remove_extension
      (Filename.remove_extension (Filename.basename pbf))
  in
  let work = Filename.temp_dir "osm-ng-rtree-" "" in
  Fun.protect ~finally:(fun () ->
      ignore (Sys.command ("rm -rf " ^ Filename.quote work)))
  @@ fun () ->
  Printf.printf "=== %s (feature tables in row groups of %d)\n%!" name
    row_group_size;
  let db = Db.create (Filename.concat work "db") in
  ignore (Osm_base.load db pbf : Osm_base.stats);
  ignore
    (Assemble.run (Assemble.in_db ~row_group_size db) (Assemble.base_of_db db)
      : Assemble.result);
  let box =
    R.Box
      {
        min_x = "min_lon";
        min_y = "min_lat";
        max_x = "max_lon";
        max_y = "max_lat";
      }
  in
  let points =
    read_rows db Feature_tables.Points.path
      ~box:(R.Point { x = "lon"; y = "lat" })
      ~geometry:(R.Points { x = "lon"; y = "lat" })
  in
  let lines =
    read_rows db Feature_tables.Lines.path ~box
      ~geometry:(R.Lines { xs = "lons"; ys = "lats" })
  in
  let polygons =
    read_rows db Feature_tables.Polygons.path ~box
      ~geometry:
        (R.Polygons
           { xs = "lons"; ys = "lats"; rings = "rings"; polygons = "polygons" })
  in
  let rand = Random.State.make [| 2026; String.length name |] in
  check_table rand points ~n_search:10_000 ~n_nearest:10_000 ~n_at:1_000;
  check_table rand lines ~n_search:10_000 ~n_nearest:10_000 ~n_at:1_000;
  check_table rand polygons ~n_search:10_000 ~n_nearest:10_000 ~n_at:10_000;
  if have_gdal () then gdal_check ~script ~work pbf ~points ~polygons rand
  else print_endline "  SKIP GDAL cross-check: no python3 with osgeo"

let () =
  let script = Sys.argv.(1) in
  let pbfs =
    if Array.length Sys.argv > 2 then
      List.filter Sys.file_exists
        (Array.to_list (Array.sub Sys.argv 2 (Array.length Sys.argv - 2)))
    else
      List.filter_map find_data
        [ "monaco-latest.osm.pbf"; "liechtenstein-latest.osm.pbf" ]
  in
  if pbfs = [] then skip "no data/*.osm.pbf found from %s" (Sys.getcwd ());
  (* Monaco in the default row groups, Liechtenstein in small ones (several per table). *)
  List.iter
    (fun pbf ->
      let row_group_size =
        if Filename.basename pbf = "monaco-latest.osm.pbf" then 65_536 else 1024
      in
      extract ~script ~row_group_size pbf)
    pbfs;
  Printf.printf "differences with brute force: %d; with GDAL: %d\n" !failures
    !gdal_failures;
  if !failures + !gdal_failures > 0 then exit 1
