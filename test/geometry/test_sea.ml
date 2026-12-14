(* Sea polygons (geometry/sea) on the data files: the rectangle is the PBF header's
   bounding box.

   Usage: test_sea.exe SEA_ORACLE_SCRIPT [PBF...]

   For an extract with coastlines (Monaco):
   - sea + land = rectangle, exactly (land: the same algorithm on the reversed ways),
     and the grid pieces keep the area within the rounding of their cut points;
   - known points: Port Hercule and the open sea are water, the Prince's Palace land;
   - the R-tree point query ("at") on geometry/sea equals a brute-force test;
   - invariants: no building centroid in the sea, no highway vertex in the sea except
     on bridges, piers and ferries (counts and exceptions printed);
   - 10,000 random points classified like a land polygon built with GDAL from the same
     coastline (sea_oracle.py; skipped without python3/ogr2ogr/osgeo).
   For an extract without coastline (Liechtenstein, Luxembourg): an empty sea table.

   Prints SKIP for missing data files. *)

open Engine
open Osm_geometry
open Feature_tables
open Spatial_geom
module Rtree = Spatial_rtree.Rtree
module CL = Coastline
module SA = Sea_assembly

let failures = ref []

let check name ok detail =
  if not ok then begin
    Printf.printf "FAIL %s: %s\n%!" name detail;
    failures := name :: !failures
  end
  else Printf.printf "ok   %s\n%!" name

let have tool =
  Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" tool) = 0

let deg v = float v *. 1e-7
let fixed d = Float.to_int (Float.round (d *. 1e7))
let tags keys values = List.combine keys values
let tag k t = List.assoc_opt k t

(* ---- Reading tables back ---- *)

let coastline_ways t =
  let ways = ref [] in
  Q.scan t
  |> Q.iter_rows (fun r ->
      let g e = Row.get r e in
      ways :=
        {
          CL.id = g Coastlines.osm_id;
          first_node = g Coastlines.first_node;
          last_node = g Coastlines.last_node;
          coords = Shapes.coords (g Coastlines.lons) (g Coastlines.lats);
        }
        :: !ways);
  Array.of_list (List.rev !ways)

let reverse (w : CL.way) =
  let xs, ys = Geom.Coords.to_arrays w.coords in
  let n = Array.length xs in
  {
    w with
    first_node = w.last_node;
    last_node = w.first_node;
    coords =
      Geom.Coords.of_arrays
        (Array.init n (fun i -> xs.(n - 1 - i)))
        (Array.init n (fun i -> ys.(n - 1 - i)));
  }

type piece = { mp : Geom.Multi_polygon.t }

let pieces t =
  let l = ref [] in
  Q.scan t
  |> Q.iter_rows (fun r ->
      let g e = Row.get r e in
      l :=
        {
          mp =
            Shapes.multi_polygon (g Sea.lons) (g Sea.lats) (g Sea.rings)
              (g Sea.polygons);
        }
        :: !l);
  List.rev !l

let in_pieces ps x y =
  List.exists
    (fun p ->
      let rec go k =
        k < Geom.Multi_polygon.num_polygons p.mp
        && (Predicates.point_in_polygon (Geom.Multi_polygon.polygon p.mp k) x y
            <> Predicates.Outside
           || go (k + 1))
      in
      go 0)
    ps

(* ---- One extract ---- *)

let load pbf work =
  let db = Db.create (Filename.concat work "db") in
  let stats = Osm_base.load db pbf in
  (* The rectangle kept in base/header (what osmq assemble uses), the same as the one of
     the file's header. *)
  let extract = Coast.extract_of_db db in
  let from_file =
    Option.map
      (fun (b : Osm_pbf.Header.bbox) ->
        Coast.extract_of_header ~left:b.left ~bottom:b.bottom ~right:b.right
          ~top:b.top)
      stats.header.bbox
  in
  if extract <> from_file then
    failwith "base/header: not the bounding box of the file";
  (db, extract)

let assembly_row t =
  match Q.to_rows (Q.scan t) with
  | [ _ ] ->
      let row = ref None in
      Q.scan t |> Q.iter_rows (fun r -> row := Some r);
      Option.get !row
  | rows -> failwith (Printf.sprintf "sea_assembly: %d rows" (List.length rows))

let print_assembly name (r : Assemble.result) =
  let row = assembly_row r.sea_assembly in
  let g e = Row.get row e in
  Printf.printf
    "%s: %d coastline ways, %d chains (%d closed, %d outside), %d dangling \
     ends, %d cells with coastline (%d crossed), %d filled; %d pieces in \
     cells, %d crossings, %d walk rings, %d rings (%d islands, %d lakes), \
     background %s, %d sea pieces; diagnostics [%s]\n"
    name (g SA.ways) (g SA.chains) (g SA.closed_chains) (g SA.outside_chains)
    (g SA.dangling) (g SA.cells) (g SA.crossed_cells) (g SA.filled)
    (g SA.pieces) (g SA.crossings) (g SA.walk_rings) (g SA.inner_rings)
    (g SA.islands) (g SA.lakes) (g SA.background) (Table.length r.sea)
    (g SA.diagnostics);
  List.iter (Printf.printf "  %s\n") (g SA.messages);
  row

let without_coastline name pbf =
  let work = Filename.temp_dir "osm-ng-sea-" "" in
  Fun.protect ~finally:(fun () ->
      ignore (Sys.command ("rm -rf " ^ Filename.quote work)))
  @@ fun () ->
  let c0 = Sys.time () in
  let db, extract = load pbf work in
  let r = Assemble.run ?extract (Assemble.in_db db) (Assemble.base_of_db db) in
  let row = print_assembly name r in
  Printf.printf "  %.1f s CPU (load and assembly)\n" (Sys.time () -. c0);
  check (name ^ ": no coastline") (Table.length r.coastlines = 0) "coastlines";
  check (name ^ ": empty sea")
    (Table.length r.sea = 0)
    (string_of_int (Table.length r.sea));
  check
    (name ^ ": land, no diagnostic")
    (Row.get row SA.background = "land" && Row.get row SA.diagnostics = "")
    (Row.get row SA.background ^ " " ^ Row.get row SA.diagnostics);
  check
    (name ^ ": other tables built")
    (Table.length r.polygons > 0 && Table.length r.lines > 0)
    "empty"

let with_coastline name pbf oracle =
  let work = Filename.temp_dir "osm-ng-sea-" "" in
  Fun.protect ~finally:(fun () ->
      ignore (Sys.command ("rm -rf " ^ Filename.quote work)))
  @@ fun () ->
  let db, extract = load pbf work in
  let rect =
    match extract with Some r -> r | None -> failwith "no header bounding box"
  in
  let c0 = Sys.time () in
  let r =
    Assemble.run ~extract:rect (Assemble.in_db db) (Assemble.base_of_db db)
  in
  let c1 = Sys.time () in
  Printf.printf
    "%s: assembly %.2f s CPU (all stages); rectangle %.7f,%.7f .. %.7f,%.7f\n"
    name (c1 -. c0) (deg rect.xmin) (deg rect.ymin) (deg rect.xmax)
    (deg rect.ymax);
  let row = print_assembly name r in
  let g e = Row.get row e in
  (* The engine's pieces are those of the in-memory grid assembly, exactly; grid sea +
     grid land (the same on the reversed ways) = rectangle exactly; the global assembly
     ({!Coastline.sea}) has the same area up to the rounding of cut points. *)
  let ways = coastline_ways r.coastlines in
  let t0 = Sys.time () in
  let grid = CL.sea_grid rect ~cell:Coast.default_cell ways in
  let land_g =
    CL.sea_grid rect ~cell:Coast.default_cell (Array.map reverse ways)
  in
  let global = CL.sea rect ways in
  Printf.printf
    "  in memory: grid sea and land, global sea: %.3f s CPU; land diagnostics \
     [%s]\n"
    (Sys.time () -. t0)
    (String.concat ","
       (List.sort_uniq compare (List.map CL.kind land_g.gdiagnostics)));
  let gr = CL.grid rect ~cell:Coast.default_cell in
  let columns = gr.i1 - gr.i0 + 1 in
  let engine = ref [] in
  Q.scan r.sea
  |> Q.iter_rows (fun row ->
      let id = Row.get row Sea.osm_id - 1 in
      let key = (gr.i0 + (id mod columns), gr.j0 + (id / columns)) in
      let mp =
        Shapes.multi_polygon (Row.get row Sea.lons) (Row.get row Sea.lats)
          (Row.get row Sea.rings) (Row.get row Sea.polygons)
      in
      engine := (key, mp) :: !engine);
  let engine =
    List.sort (fun ((i, j), _) ((i', j'), _) -> compare (j, i) (j', i')) !engine
  in
  let same ((k : int * int), (a : Geom.Multi_polygon.t))
      (k', (b : Geom.Multi_polygon.t)) =
    k = k'
    && Geom.Coords.to_arrays a.coords = Geom.Coords.to_arrays b.coords
    && a.rings = b.rings && a.polygons = b.polygons
  in
  check
    (name ^ ": pieces = in-memory grid assembly (exact)")
    (List.length engine = List.length grid.cells_water
    && List.for_all2 same engine grid.cells_water)
    (Printf.sprintf "%d pieces against %d" (List.length engine)
       (List.length grid.cells_water));
  check
    (name ^ ": diagnostics = in-memory grid assembly")
    (g SA.diagnostics
    = String.concat ","
        (List.sort_uniq compare (List.map CL.kind grid.gdiagnostics)))
    (g SA.diagnostics);
  let area_of l = List.fold_left (fun s (_, mp) -> s + CL.area2 mp) 0 l in
  let rect2 = 2 * (rect.xmax - rect.xmin) * (rect.ymax - rect.ymin) in
  let s2 = area_of grid.cells_water and l2 = area_of land_g.cells_water in
  check
    (name ^ ": grid sea + grid land = rectangle (doubled areas)")
    (s2 + l2 = rect2)
    (Printf.sprintf "%d + %d <> %d" s2 l2 rect2);
  let ps = pieces r.sea in
  let p2 = List.fold_left (fun s p -> s + CL.area2 p.mp) 0 ps in
  let vertices =
    List.fold_left (fun s p -> s + Geom.Coords.length p.mp.coords) 0 ps
  in
  let global2 = CL.area2 global.sea in
  Printf.printf
    "  areas: rectangle %.3f km2, sea %.3f km2, land %.3f km2; pieces: %d, %d \
     vertices, area2 %d vs global %d (difference %d)\n"
    (Measure.polygon_area_m2
       (Geom.Polygon.of_lists
          [
            [
              (rect.xmin, rect.ymin);
              (rect.xmax, rect.ymin);
              (rect.xmax, rect.ymax);
              (rect.xmin, rect.ymax);
            ];
          ])
    /. 1e6)
    (List.fold_left (fun s p -> s +. Measure.multi_polygon_area_m2 p.mp) 0. ps
    /. 1e6)
    (List.fold_left
       (fun s (_, mp) -> s +. Measure.multi_polygon_area_m2 mp)
       0. land_g.cells_water
    /. 1e6)
    (List.length ps) vertices p2 global2 (p2 - global2);
  check
    (name ^ ": pieces keep the global area")
    (abs (p2 - global2) <= 2 * Coast.default_cell * vertices)
    "too far";
  (* The pieces triangulate (as the render build does): triangle area = piece area. *)
  let bad =
    List.filter
      (fun p ->
        let t2 = ref 0 in
        for k = 0 to Geom.Multi_polygon.num_polygons p.mp - 1 do
          let poly = Geom.Multi_polygon.polygon p.mp k in
          let idx = Triangulate.indices poly in
          let c = poly.coords in
          for t = 0 to (Array.length idx / 3) - 1 do
            let v i =
              ( Geom.Coords.x c idx.((3 * t) + i),
                Geom.Coords.y c idx.((3 * t) + i) )
            in
            t2 :=
              !t2
              + Predicates.signed_area2 (Geom.Coords.of_list [ v 0; v 1; v 2 ])
          done
        done;
        !t2 <> CL.area2 p.mp)
      ps
  in
  check
    (name ^ ": triangles of each piece = its area (exact)")
    (bad = [])
    (Printf.sprintf "%d pieces differ" (List.length bad));
  (* R-tree. *)
  let box =
    Rtree.Box
      {
        min_x = "min_lon";
        min_y = "min_lat";
        max_x = "max_lon";
        max_y = "max_lat";
      }
  in
  ignore
    (Rtree.build_in_db db Sea.path ~box
       ~geometry:
         (Rtree.Polygons
            { xs = "lons"; ys = "lats"; rings = "rings"; polygons = "polygons" })
      : Rtree.info);
  let idx = Rtree.load ~def:Sea.def db Sea.path in
  let in_sea x y = Array.length (Rtree.at idx (x, y)) > 0 in
  (* Known points. *)
  List.iter
    (fun (what, lon, lat, water) ->
      let x = fixed lon and y = fixed lat in
      check
        (Printf.sprintf "%s: %s (%.4f, %.4f) is %s" name what lon lat
           (if water then "sea" else "land"))
        (in_sea x y = water && in_pieces ps x y = water)
        "wrong")
    [
      ("Port Hercule", 7.4265, 43.7350, true);
      ("Prince's Palace", 7.4203, 43.7312, false);
      ("open sea", 7.44, 43.72, true);
    ];
  (* What lies under a point: the polygons containing it (their tags). *)
  let all_polygons =
    let l = ref [] in
    Q.scan r.polygons
    |> Q.iter_rows (fun row ->
        let mp =
          Shapes.multi_polygon
            (Row.get row Polygons.lons)
            (Row.get row Polygons.lats)
            (Row.get row Polygons.rings)
            (Row.get row Polygons.polygons)
        in
        l :=
          ( mp,
            tags
              (Row.get row Polygons.tag_keys)
              (Row.get row Polygons.tag_values) )
          :: !l);
    !l
  in
  let under x y =
    List.filter_map
      (fun (mp, t) ->
        if in_pieces [ { mp } ] x y then
          Some
            (String.concat ","
               (List.filter_map
                  (fun (k, v) ->
                    if
                      List.mem k
                        [
                          "building";
                          "man_made";
                          "leisure";
                          "landuse";
                          "natural";
                          "amenity";
                          "highway";
                          "bridge";
                          "water";
                          "waterway";
                          "place";
                          "boundary";
                          "area:highway";
                          "admin_level";
                        ]
                    then Some (k ^ "=" ^ v)
                    else None)
                  t))
        else None)
      all_polygons
    |> List.filter (( <> ) "")
    |> String.concat "; "
  in
  let inside_tagged pred x y =
    List.exists (fun (mp, t) -> pred t && in_pieces [ { mp } ] x y) all_polygons
  in
  (* Areas over water that carry buildings and paths: piers, pontoons, breakwaters. *)
  let on_pier =
    inside_tagged (fun t ->
        List.mem (tag "man_made" t)
          [ Some "pier"; Some "breakwater"; Some "quay"; Some "groyne" ])
  in
  (* The country (Monaco's admin_level=2 boundary includes its territorial waters): what
     lies outside is outside the extract's polygon, where the dangling-end fallback
     closes the coast by a straight line. *)
  let in_country =
    inside_tagged (fun t ->
        tag "boundary" t = Some "administrative"
        && tag "admin_level" t = Some "2")
  in
  let excuse x y t =
    if not (in_country x y) then Some "outside the country"
    else if on_pier x y then Some "on a pier area"
    else if
      (tag "bridge" t <> None && tag "bridge" t <> Some "no")
      || tag "route" t = Some "ferry"
    then Some "bridge or ferry"
    else if tag "leisure" t = Some "slipway" then Some "slipway"
    else None
  in
  let excused = Hashtbl.create 8 in
  let count_excuse why n =
    Hashtbl.replace excused why
      (n + Option.value ~default:0 (Hashtbl.find_opt excused why))
  in
  let print_excused what =
    Hashtbl.iter
      (fun why n -> Printf.printf "    excused %s: %d %s\n" what n why)
      excused;
    Hashtbl.reset excused
  in
  (* Buildings. *)
  let buildings = ref 0 and wet = ref [] in
  Q.scan r.polygons
  |> Q.iter_rows (fun row ->
      let t =
        tags (Row.get row Polygons.tag_keys) (Row.get row Polygons.tag_values)
      in
      if tag "building" t <> None then begin
        incr buildings;
        let mp =
          Shapes.multi_polygon
            (Row.get row Polygons.lons)
            (Row.get row Polygons.lats)
            (Row.get row Polygons.rings)
            (Row.get row Polygons.polygons)
        in
        let cx, cy = Measure.centroid (Geom.Multi_polygon.polygon mp 0) in
        let x = Float.to_int (Float.round cx)
        and y = Float.to_int (Float.round cy) in
        if in_sea x y then
          wet :=
            (Row.get row Polygons.osm_type, Row.get row Polygons.osm_id, x, y, t)
            :: !wet
      end);
  Printf.printf "  buildings: %d, centroid in the sea: %d\n" !buildings
    (List.length !wet);
  let wet_buildings = !wet in
  wet :=
    List.filter
      (fun (_, _, x, y, t) ->
        match excuse x y t with
        | Some why ->
            count_excuse why 1;
            false
        | None -> true)
      !wet;
  List.iter
    (fun (ty, id, x, y, t) ->
      Printf.printf "    %s %d at %.7f,%.7f: %s; under it: %s\n" ty id (deg x)
        (deg y)
        (String.concat " " (List.map (fun (k, v) -> k ^ "=" ^ v) t))
        (under x y))
    (List.rev wet_buildings);
  print_excused "buildings";
  check
    (name
   ^ ": no building centroid in the sea (but outside the country, on piers)")
    (!wet = [])
    (string_of_int (List.length !wet));
  (* Highways. *)
  let highways = ref 0 and vertices = ref 0 and wet = ref [] in
  Q.scan r.lines
  |> Q.iter_rows (fun row ->
      let t =
        tags (Row.get row Lines.tag_keys) (Row.get row Lines.tag_values)
      in
      if tag "highway" t <> None then begin
        incr highways;
        let pts =
          List.fold_left2
            (fun acc x y ->
              incr vertices;
              if in_sea x y then (x, y) :: acc else acc)
            [] (Row.get row Lines.lons) (Row.get row Lines.lats)
        in
        let n = List.length pts in
        if n > 0 then
          wet := (Row.get row Lines.osm_id, n, t, List.rev pts) :: !wet
      end);
  Printf.printf
    "  highways: %d ways, %d vertices; in the sea: %d vertices (%d ways)\n"
    !highways !vertices
    (List.fold_left (fun s (_, n, _, _) -> s + n) 0 !wet)
    (List.length !wet);
  List.iter
    (fun (id, n, t, pts) ->
      Printf.printf "    way %d: %d vertices: %s\n" id n
        (String.concat " " (List.map (fun (k, v) -> k ^ "=" ^ v) t));
      List.iter
        (fun (x, y) ->
          Printf.printf "      %.7f,%.7f under: %s\n" (deg x) (deg y)
            (under x y))
        pts)
    (List.rev !wet);
  let unexplained =
    List.concat_map
      (fun (id, _, t, pts) ->
        List.filter_map
          (fun (x, y) ->
            match excuse x y t with
            | Some why ->
                count_excuse why 1;
                None
            | None -> Some (id, x, y))
          pts)
      !wet
  in
  print_excused "highway vertices";
  check
    (name
   ^ ": no highway vertex in the sea (but outside the country, on piers, \
      bridges, ferries, slipways)")
    (unexplained = [])
    (String.concat " "
       (List.map
          (fun (id, x, y) -> Printf.sprintf "w%d@%.7f,%.7f" id (deg x) (deg y))
          unexplained));
  (* Random points: R-tree against brute force, and against GDAL. *)
  let st = Random.State.make [| 42 |] in
  let pts =
    Array.init 10_000 (fun _ ->
        ( rect.xmin + Random.State.int st (rect.xmax - rect.xmin),
          rect.ymin + Random.State.int st (rect.ymax - rect.ymin) ))
  in
  let t0 = Sys.time () in
  let ours = Array.map (fun (x, y) -> in_sea x y) pts in
  let t_rtree = Sys.time () -. t0 in
  let brute = Array.map (fun (x, y) -> in_pieces ps x y) pts in
  check
    (name ^ ": R-tree point query = brute force on 10,000 points")
    (ours = brute) "differ";
  Printf.printf
    "  random points: %d of 10000 in the sea (R-tree queries %.3f s CPU)\n"
    (Array.fold_left (fun n b -> if b then n + 1 else n) 0 ours)
    t_rtree;
  let python_ok =
    have "python3" && have "ogr2ogr"
    && Sys.command "python3 -c 'import osgeo.ogr' 2>/dev/null" = 0
  in
  if not python_ok then
    Printf.printf
      "SKIP %s: GDAL cross-check (python3, ogr2ogr or osgeo missing)\n" name
  else begin
    let file = Filename.concat work "points.txt" in
    Out_channel.with_open_text file (fun oc ->
        Array.iter (fun (x, y) -> Printf.fprintf oc "%d %d\n" x y) pts);
    let out = Filename.concat work "classes.txt" in
    let cmd =
      Printf.sprintf "python3 %s %s %s %d %d %d %d %s > %s"
        (Filename.quote oracle) (Filename.quote pbf) (Filename.quote work)
        rect.xmin rect.ymin rect.xmax rect.ymax (Filename.quote file)
        (Filename.quote out)
    in
    let t0 = Unix.gettimeofday () in
    if Sys.command cmd <> 0 then check (name ^ ": GDAL oracle ran") false cmd
    else begin
      let lines = In_channel.with_open_text out In_channel.input_lines in
      let classes = List.filter (fun l -> l = "L" || l = "S") lines in
      List.iter
        (fun l ->
          if String.length l > 0 && l.[0] = '#' then
            Printf.printf "  GDAL: %s\n" l)
        lines;
      Printf.printf "  GDAL oracle: %.1f s wall\n" (Unix.gettimeofday () -. t0);
      let gdal = Array.of_list (List.map (fun l -> l = "S") classes) in
      let differ = ref [] in
      Array.iteri
        (fun i (x, y) ->
          if gdal.(i) <> ours.(i) then differ := (x, y, ours.(i)) :: !differ)
        pts;
      List.iter
        (fun (x, y, w) ->
          Printf.printf "    differs at %.7f,%.7f: ours %s\n" (deg x) (deg y)
            (if w then "sea" else "land"))
        (List.filteri (fun i _ -> i < 10) (List.rev !differ));
      check
        (name ^ ": 10,000 random points classified as GDAL does")
        (Array.length gdal = 10_000 && !differ = [])
        (Printf.sprintf "%d answers, %d differ" (Array.length gdal)
           (List.length !differ))
    end
  end

let () =
  let oracle = Sys.argv.(1) in
  let files =
    Array.to_list (Array.sub Sys.argv 2 (Array.length Sys.argv - 2))
  in
  List.iter
    (fun pbf ->
      let name = Filename.basename pbf in
      if not (Sys.file_exists pbf) then Printf.printf "SKIP %s: missing\n" pbf
      else if String.starts_with ~prefix:"monaco" name then
        with_coastline name pbf oracle
      else without_coastline name pbf)
    files;
  if !failures <> [] then begin
    Printf.printf "%d failures\n" (List.length !failures);
    exit 1
  end
