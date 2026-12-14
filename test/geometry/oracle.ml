(* External oracle: the feature tables built by the engine (osm_geometry) against GDAL's
   OSM driver (ogr2ogr layers multipolygons, lines, points), osmium export, and
   osmium tags-filter counts, on the Monaco and Liechtenstein extracts.

   Usage: oracle.exe ORACLE_SCRIPT [PBF...]
   Without PBF arguments, looks for data/{monaco,liechtenstein}-latest.osm.pbf in the
   current directory and its ancestors (or $OSM_NG_DATA). Skips (exit 0, with a SKIP
   line) when the data, osmium, ogr2ogr or python3 is missing.

   Each PBF is loaded into a temporary database, assembled (Assemble.run), and our side
   is read back from the stored tables. *)

open Engine
open Osm_geometry
open Feature_tables
open Spatial_geom

let skip fmt =
  Printf.ksprintf
    (fun s ->
      Printf.printf "SKIP geometry oracle: %s\n%!" s;
      exit 0)
    fmt

let have tool =
  Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" tool) = 0

let find_data name =
  let candidates =
    (match Sys.getenv_opt "OSM_NG_DATA" with
      | Some d -> [ Filename.concat d name ]
      | None -> [])
    @
    let rec up dir acc =
      let acc = Filename.concat (Filename.concat dir "data") name :: acc in
      let parent = Filename.dirname dir in
      if parent = dir then List.rev acc else up parent acc
    in
    up (Sys.getcwd ()) []
  in
  List.find_opt Sys.file_exists candidates

let run fmt =
  Printf.ksprintf
    (fun cmd ->
      if Sys.command cmd <> 0 then failwith ("command failed: " ^ cmd))
    fmt

let failures = ref []
let fail fmt = Printf.ksprintf (fun s -> failures := s :: !failures) fmt

let incr_tbl t k =
  Hashtbl.replace t k (1 + Option.value ~default:0 (Hashtbl.find_opt t k))

(* ---------- Oracle table ---------- *)

type mp = { npolys : int; nrings : int; area2 : string; geodesic : float }

type oracle = {
  mp : (string * string * int, mp) Hashtbl.t;  (** (source, kind, id) *)
  lines : (int, int * int * float) Hashtbl.t;
      (** vertices, hash, geodesic length *)
  points : (int, int * int) Hashtbl.t;
  counts : (string, int) Hashtbl.t;
}

let read_oracle path =
  let o =
    {
      mp = Hashtbl.create 1000;
      lines = Hashtbl.create 1000;
      points = Hashtbl.create 1000;
      counts = Hashtbl.create 8;
    }
  in
  let ic = open_in path in
  (try
     while true do
       match String.split_on_char '\t' (input_line ic) with
       | [ "mp"; source; kind; id; np; nr; a2; geo ] ->
           Hashtbl.replace o.mp
             (source, kind, int_of_string id)
             {
               npolys = int_of_string np;
               nrings = int_of_string nr;
               area2 = a2;
               geodesic = float_of_string geo;
             }
       | [ "line"; _; _; id; n; h; len ] ->
           Hashtbl.replace o.lines (int_of_string id)
             (int_of_string n, int_of_string h, float_of_string len)
       | [ "point"; _; _; id; x; y ] ->
           Hashtbl.replace o.points (int_of_string id)
             (int_of_string x, int_of_string y)
       | [ "count"; _; filter; n ] ->
           Hashtbl.replace o.counts filter (int_of_string n)
       | _ -> ()
     done
   with End_of_file -> ());
  close_in ic;
  o

(* ---------- Our side, read from the tables ---------- *)

let rows q f = Q.iter_rows f q
let tags_of keys values r = Rules.zip (Row.get r keys) (Row.get r values)

(* Tags of the base tables, for features only one side has. *)
let base_tags table ~owner ~key ~value =
  let h = Hashtbl.create 100_000 in
  rows (Q.scan table) (fun r ->
      let o = Row.get r owner in
      Hashtbl.replace h o
        ((Row.get r key, Row.get r value)
        :: Option.value ~default:[] (Hashtbl.find_opt h o)));
  fun id -> Option.value ~default:[] (Hashtbl.find_opt h id)

(* A short description of what an element is, for set differences. *)
let main_keys =
  [
    "building";
    "building:part";
    "highway";
    "railway";
    "waterway";
    "landuse";
    "natural";
    "leisure";
    "amenity";
    "barrier";
    "man_made";
    "power";
    "boundary";
    "place";
    "shop";
    "tourism";
    "historic";
    "aeroway";
    "area:highway";
    "public_transport";
    "aerialway";
    "route";
    "office";
    "craft";
    "emergency";
    "military";
    "sport";
    "golf";
    "playground";
    "entrance";
    "traffic_sign";
  ]

let category tags =
  match List.find_opt (fun k -> List.mem_assoc k tags) main_keys with
  | Some k ->
      let v = List.assoc k tags in
      let v = match k with "building" | "shop" | "amenity" -> "*" | _ -> v in
      k ^ "=" ^ v
  | None -> (
      match List.filter (fun (k, _) -> Rules.significant k) tags with
      | (k, _) :: _ -> "other:" ^ k
      | [] ->
          "no significant tag ("
          ^ String.concat "," (List.sort_uniq compare (List.map fst tags))
          ^ ")")

(* Counts of a set difference by category, the largest first, with example ids. *)
let report_difference ?(note = fun _ -> "") what ids tags_of =
  let n = List.length ids in
  Printf.printf "    %s: %d\n" what n;
  if n > 0 then begin
    let by = Hashtbl.create 16 in
    List.iter
      (fun id ->
        let c = note id ^ category (tags_of id) in
        let k, ex = Option.value ~default:(0, []) (Hashtbl.find_opt by c) in
        Hashtbl.replace by c
          (k + 1, if List.length ex < 2 then ex @ [ id ] else ex))
      ids;
    let l = Hashtbl.fold (fun c (k, ex) acc -> (k, c, ex) :: acc) by [] in
    let l = List.sort (fun (a, c, _) (b, d, _) -> compare (b, c) (a, d)) l in
    List.iteri
      (fun i (k, c, ex) ->
        if i < 12 then
          Printf.printf "      %5d %s (e.g. %s)\n" k c
            (String.concat ", " (List.map string_of_int ex)))
      l;
    if List.length l > 12 then
      Printf.printf "      ... %d more categories\n" (List.length l - 12)
  end

let area2_of (m : Geom.Multi_polygon.t) =
  let s = ref 0 in
  for p = 0 to Geom.Multi_polygon.num_polygons m - 1 do
    s := !s + Predicates.polygon_area2 (Geom.Multi_polygon.polygon m p)
  done;
  !s

(* Do two of our rings share a segment (same two consecutive vertices)? *)
let rings_share_edge (m : Geom.Multi_polygon.t) =
  let seen = Hashtbl.create 1024 and found = ref false in
  let nrings = Array.length m.rings - 1 in
  for k = 0 to nrings - 1 do
    let r0 = m.rings.(k) and r1 = m.rings.(k + 1) in
    let n = r1 - r0 in
    for i = 0 to n - 1 do
      let a = r0 + i and b = r0 + ((i + 1) mod n) in
      let pa = (Geom.Coords.x m.coords a, Geom.Coords.y m.coords a) in
      let pb = (Geom.Coords.x m.coords b, Geom.Coords.y m.coords b) in
      let key = if compare pa pb <= 0 then (pa, pb) else (pb, pa) in
      match Hashtbl.find_opt seen key with
      | Some k' when k' <> k -> found := true
      | _ -> Hashtbl.replace seen key k
    done
  done;
  !found

(* Reason for a count difference with the same area, derived from our output. *)
let unexplained = ref 0

let explain m ~same_area ~np ~nr f =
  if not same_area then " => area differs"
  else if np > f.npolys && np - f.npolys = nr - f.nrings then
    " => pinched ring: ours split at the repeated node into separate polygons, \
     the oracle keeps one self-touching ring"
  else if np = f.npolys && nr > f.nrings && rings_share_edge m then
    " => rings sharing an edge: the oracle merges them (cancelling the shared \
     segment), we keep both"
  else begin
    incr unexplained;
    " => unexplained"
  end

(* ---------- Areas of GDAL's GeodesicArea against ours ---------- *)

(* GeographicLib's area has an absolute error floor around 1e-5 m2 on small polygons,
   and our edges are great circles on the authalic sphere (see Measure): the criterion
   is relative 1e-6 plus 1e-4 m2, tolerated on 0.1% of the polygons. *)
type m2_stats = {
  mutable n : int;
  mutable bad : int;
  mutable very_bad : int;
  mutable worst_rel : float;
  mutable worst_id : string;
  mutable ours : float;
  mutable theirs : float;
}

let m2_stats () =
  {
    n = 0;
    bad = 0;
    very_bad = 0;
    worst_rel = 0.;
    worst_id = "";
    ours = 0.;
    theirs = 0.;
  }

let m2_add s id ours theirs =
  if not (Float.is_nan theirs) then begin
    s.n <- s.n + 1;
    s.ours <- s.ours +. ours;
    s.theirs <- s.theirs +. theirs;
    let d = Float.abs (ours -. theirs) in
    if d > (1e-6 *. theirs) +. 1e-4 then s.bad <- s.bad + 1;
    if d > (1e-5 *. theirs) +. 1e-3 then s.very_bad <- s.very_bad + 1;
    if theirs >= 1e4 && d /. theirs > s.worst_rel then begin
      s.worst_rel <- d /. theirs;
      s.worst_id <- Printf.sprintf "%s, %.0f m2" id theirs
    end
  end

let m2_report name what s =
  if s.n > 0 then begin
    let rel = Float.abs (s.ours -. s.theirs) /. s.theirs in
    Printf.printf
      "  m2 vs GDAL GeodesicArea on %d %s: total ours %.1f m2, GDAL %.1f m2 \
       (%.1e relative); %d outside 1e-6 rel + 1e-4 m2; worst relative (>= 1 \
       ha) %.2e (%s)\n"
      s.n what s.ours s.theirs rel s.bad s.worst_rel s.worst_id;
    if rel > 1e-6 then fail "%s: total %s area differs by %.1e" name what rel;
    if s.very_bad > 0 || s.bad * 1000 > s.n then
      fail "%s: %d %s outside the m2 tolerance" name s.bad what
  end

(* ---------- One extract ---------- *)

type ours_area = { mpoly : Geom.Multi_polygon.t; area_m2 : float }

let compare_extract ~script pbf =
  let name =
    Filename.remove_extension
      (Filename.remove_extension (Filename.basename pbf))
  in
  let work = Filename.temp_dir "osm-ng-geometry-oracle-" "" in
  Fun.protect ~finally:(fun () ->
      ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote work))))
  @@ fun () ->
  let table = Filename.concat work "oracle.tsv" in
  let t0 = Sys.time () in
  run "python3 -I %s %s %s > %s" (Filename.quote script) (Filename.quote pbf)
    (Filename.quote work) (Filename.quote table);
  let o = read_oracle table in
  Printf.printf "\n=== %s (oracle tools: %.1f s CPU in this process)\n" name
    (Sys.time () -. t0);
  (* Our side. *)
  let db = Db.create (Filename.concat work "db") in
  ignore (Osm_base.load db pbf : Osm_base.stats);
  let base = Assemble.base_of_db db in
  let stage what f =
    let c0 = Sys.time () in
    let t = f () in
    Printf.printf "  %-10s %7d rows %6.2f s CPU\n%!" what (Table.length t)
      (Sys.time () -. c0);
    t
  in
  let r = Assemble.run ~stage (Assemble.in_db db) base in
  let way_tags =
    Osm_base.(
      base_tags base.way_tags ~owner:Way_tags.way ~key:Way_tags.key
        ~value:Way_tags.value)
  in
  let node_tags =
    Osm_base.(
      base_tags base.node_tags ~owner:Node_tags.node ~key:Node_tags.key
        ~value:Node_tags.value)
  in
  let absorbed = Hashtbl.create 100 in
  rows (Q.scan r.absorbed) (fun row ->
      Hashtbl.replace absorbed (Row.get row Absorbed.way) ());
  let note id = if Hashtbl.mem absorbed id then "absorbed: " else "" in
  let polygons = Hashtbl.create 30_000 in
  rows
    (Q.scan r.polygons
    |> Q.with_column "area_m2"
         (Shapes.area_m2 Polygons.lons Polygons.lats Polygons.rings
            Polygons.polygons))
    (fun row ->
      let g e = Row.get row e in
      Hashtbl.replace polygons
        (g Polygons.osm_type, g Polygons.osm_id)
        {
          mpoly =
            Shapes.multi_polygon (g Polygons.lons) (g Polygons.lats)
              (g Polygons.rings) (g Polygons.polygons);
          area_m2 = g (col ~ty:Type.float "area_m2");
        });
  let areas = Hashtbl.create 30_000 in
  rows (Q.scan r.areas) (fun row ->
      let g e = Row.get row e in
      Hashtbl.replace areas
        (g Areas.osm_type, g Areas.osm_id)
        (g Areas.complete, g Areas.diagnostics));
  let tagged = Hashtbl.create 1000 in
  rows (Q.scan r.relations) (fun row ->
      Hashtbl.replace tagged
        (Row.get row Relations.rel)
        (Rules.is_feature (tags_of Relations.tag_keys Relations.tag_values row)));
  let relation_ids =
    List.sort_uniq compare
      (List.map
         (function [ Value.Int id ] -> id | _ -> assert false)
         (Q.to_rows (Assemble.area_relations base)))
  in
  (* ---- Relations ---- *)
  Printf.printf "%d multipolygon/boundary relations\n"
    (List.length relation_ids);
  List.iter
    (fun source ->
      let counts = Hashtbl.create 8 and samples = Hashtbl.create 8 in
      let bump cat sample =
        incr_tbl counts cat;
        let l = Option.value ~default:[] (Hashtbl.find_opt samples cat) in
        let all =
          String.starts_with ~prefix:"count" cat || cat = "area-differs"
        in
        if all || List.length l < 3 then
          Hashtbl.replace samples cat (l @ [ sample ])
      in
      let stats = m2_stats () in
      List.iter
        (fun id ->
          let theirs = Hashtbl.find_opt o.mp (source, "r", id) in
          let mine = Hashtbl.find_opt polygons ("relation", id) in
          let why =
            String.concat ","
              ((match Hashtbl.find_opt areas ("relation", id) with
                 | None -> [ "no way member" ]
                 | Some (complete, diags) ->
                     (if complete then [] else [ "incomplete" ])
                     @ if diags = "" then [] else [ diags ])
              @
              if Hashtbl.find_opt tagged id = Some true then []
              else [ "untagged" ])
          in
          let sample extra = Printf.sprintf "r%d [%s]%s" id why extra in
          match (mine, theirs) with
          | None, None -> bump "both-empty" (sample "")
          | Some _, None ->
              (* GDAL and osmium emit nothing for a relation with a missing member; we emit
                 the rings that close. *)
              let incomplete =
                match Hashtbl.find_opt areas ("relation", id) with
                | Some (complete, _) -> not complete
                | None -> false
              in
              bump "only-ours"
                (sample
                   (if incomplete then
                      " => incomplete: oracle drops it, we keep the closed \
                       rings"
                    else " => unexplained"))
          | None, Some f ->
              bump "only-oracle"
                (sample (Printf.sprintf " oracle: %d polys" f.npolys))
          | Some a, Some f ->
              let np = Geom.Multi_polygon.num_polygons a.mpoly in
              let nr = Array.length a.mpoly.rings - 1 in
              let a2 = string_of_int (area2_of a.mpoly) in
              if np = f.npolys && nr = f.nrings && a2 = f.area2 then begin
                bump "agree" "";
                if source = "gdal" then
                  m2_add stats (Printf.sprintf "r%d" id) a.area_m2 f.geodesic
              end
              else
                bump
                  (if np <> f.npolys || nr <> f.nrings then
                     if a2 = f.area2 then "count-differs/same-area"
                     else "count-differs"
                   else "area-differs")
                  (sample
                     (Printf.sprintf
                        " ours %d polys/%d rings area2 %s, oracle %d/%d %s%s" np
                        nr a2 f.npolys f.nrings f.area2
                        (explain a.mpoly ~same_area:(a2 = f.area2) ~np ~nr f))))
        relation_ids;
      Printf.printf "-- relations vs %s:\n" source;
      List.iter
        (fun cat ->
          match Hashtbl.find_opt counts cat with
          | None -> ()
          | Some n ->
              Printf.printf "  %-24s %4d\n" cat n;
              List.iter
                (fun s -> if s <> "" then Printf.printf "      e.g. %s\n" s)
                (Option.value ~default:[] (Hashtbl.find_opt samples cat)))
        [
          "agree";
          "count-differs/same-area";
          "count-differs";
          "area-differs";
          "only-ours";
          "only-oracle";
          "both-empty";
        ];
      if source = "gdal" then begin
        m2_report name "agreeing relations" stats;
        let get c = Option.value ~default:0 (Hashtbl.find_opt counts c) in
        let differ =
          get "count-differs/same-area"
          + get "count-differs" + get "area-differs"
        in
        if differ * 50 > get "agree" + differ then
          fail "%s: %d relations differ from GDAL" name differ
      end)
    [ "gdal"; "osmium" ];
  (* ---- Closed-way polygons ---- *)
  List.iter
    (fun source ->
      let common = ref 0 and exact = ref 0 and stats = m2_stats () in
      let only_ours = ref [] and only_theirs = ref [] in
      Hashtbl.iter
        (fun (t, id) a ->
          if t = "way" then
            match Hashtbl.find_opt o.mp (source, "w", id) with
            | None -> only_ours := id :: !only_ours
            | Some f ->
                incr common;
                if string_of_int (area2_of a.mpoly) = f.area2 then incr exact;
                if source = "gdal" then
                  m2_add stats (Printf.sprintf "w%d" id) a.area_m2 f.geodesic)
        polygons;
      Hashtbl.iter
        (fun (s, k, id) _ ->
          if s = source && k = "w" && not (Hashtbl.mem polygons ("way", id))
          then only_theirs := id :: !only_theirs)
        o.mp;
      Printf.printf
        "-- closed-way polygons vs %s: %d common, exact planar area equal on %d\n"
        source !common !exact;
      if !exact <> !common then
        fail "%s/%s: closed-way planar area differs" name source;
      if source = "gdal" then m2_report name "closed-way polygons" stats;
      report_difference "only ours" (List.sort compare !only_ours) way_tags;
      report_difference ~note ("only " ^ source)
        (List.sort compare !only_theirs)
        way_tags)
    [ "gdal"; "osmium" ];
  (* ---- Lines ---- *)
  let common = ref 0
  and same = ref 0
  and ours_m = ref 0.
  and theirs_m = ref 0. in
  let ours_ids = Hashtbl.create 20_000 and only_ours = ref [] in
  List.iter
    (fun t ->
      (* The same columns in Lines and Coastlines, referred to by name. *)
      let lons = col ~ty:Type.(list int) "lons"
      and lats = col ~ty:Type.(list int) "lats" in
      rows
        (Q.scan t |> Q.with_column "length_m" (Shapes.length_m lons lats))
        (fun row ->
          let id = Row.get row (col ~ty:Type.int "osm_id") in
          Hashtbl.replace ours_ids id ();
          let xs = Row.get row lons and ys = Row.get row lats in
          match Hashtbl.find_opt o.lines id with
          | None -> only_ours := id :: !only_ours
          | Some (n, h, len) ->
              incr common;
              let mine =
                List.fold_left ( + ) 0
                  (List.mapi
                     (fun i (x, y) -> (i + 1) * (x + (3 * y)))
                     (List.combine xs ys))
                land ((1 lsl 61) - 1)
              in
              if n = List.length xs && h = mine then incr same;
              ours_m := !ours_m +. Row.get row (col ~ty:Type.float "length_m");
              theirs_m := !theirs_m +. len))
    [ r.lines; r.coastlines ];
  let only_theirs =
    Hashtbl.fold
      (fun id _ acc -> if Hashtbl.mem ours_ids id then acc else id :: acc)
      o.lines []
  in
  let rel = Float.abs (!ours_m -. !theirs_m) /. !theirs_m in
  Printf.printf
    "-- lines vs gdal: %d common, same vertices on %d; total length ours %.3f \
     km, GDAL %.3f km (%.1e relative)\n"
    !common !same (!ours_m /. 1e3) (!theirs_m /. 1e3) rel;
  if !same <> !common then
    fail "%s: %d common lines differ" name (!common - !same);
  if rel > 1e-6 then fail "%s: total line length differs by %.1e" name rel;
  report_difference "only ours" (List.sort compare !only_ours) way_tags;
  report_difference ~note "only gdal" (List.sort compare only_theirs) way_tags;
  (* ---- Points ---- *)
  let common = ref 0 and same = ref 0 in
  let ours_ids = Hashtbl.create 20_000 and only_ours = ref [] in
  rows (Q.scan r.points) (fun row ->
      let id = Row.get row Points.osm_id in
      Hashtbl.replace ours_ids id ();
      match Hashtbl.find_opt o.points id with
      | None -> only_ours := id :: !only_ours
      | Some (x, y) ->
          incr common;
          if x = Row.get row Points.lon && y = Row.get row Points.lat then
            incr same);
  let only_theirs =
    Hashtbl.fold
      (fun id _ acc -> if Hashtbl.mem ours_ids id then acc else id :: acc)
      o.points []
  in
  Printf.printf
    "-- points vs gdal: %d ours, %d GDAL, %d common, same coordinates on %d\n"
    (Table.length r.points) (Hashtbl.length o.points) !common !same;
  if !same <> !common then
    fail "%s: %d common points differ" name (!common - !same);
  report_difference "only ours" (List.sort compare !only_ours) node_tags;
  report_difference "only gdal" (List.sort compare only_theirs) node_tags;
  (* ---- Counts against osmium tags-filter ---- *)
  let emitted = Hashtbl.create 100_000 in
  rows (Q.scan r.lines) (fun row ->
      Hashtbl.replace emitted (Row.get row Lines.osm_id) "line");
  rows (Q.scan r.coastlines) (fun row ->
      Hashtbl.replace emitted (Row.get row Coastlines.osm_id) "coastline");
  Hashtbl.iter
    (fun (t, id) _ -> if t = "way" then Hashtbl.replace emitted id "polygon")
    polygons;
  rows (Q.scan r.absorbed) (fun row ->
      Hashtbl.replace emitted (Row.get row Absorbed.way) "absorbed");
  Printf.printf "-- counts vs osmium tags-filter:\n";
  List.iter
    (fun key ->
      let filter = "w/" ^ key in
      let total = ref 0 and by = Hashtbl.create 4 in
      rows
        (Q.scan r.ways |> Q.filter (Rules.any_significant Ways.tag_keys))
        (fun row ->
          if List.mem key (Row.get row Ways.tag_keys) then begin
            incr total;
            incr_tbl by
              (Option.value ~default:"not emitted"
                 (Hashtbl.find_opt emitted (Row.get row Ways.way)))
          end);
      let theirs =
        Option.value ~default:(-1) (Hashtbl.find_opt o.counts filter)
      in
      Printf.printf "  %-12s osmium %6d, ours %6d (%s)\n" filter theirs !total
        (String.concat ", "
           (List.map
              (fun k ->
                Printf.sprintf "%s %d" k
                  (Option.value ~default:0 (Hashtbl.find_opt by k)))
              [ "polygon"; "line"; "coastline"; "absorbed"; "not emitted" ]));
      if theirs <> !total then
        fail "%s: %s count %d, osmium %d" name filter !total theirs)
    [ "building"; "highway"; "landuse" ];
  let amenity = ref 0 in
  rows (Q.scan r.points) (fun row ->
      if List.mem "amenity" (Row.get row Points.tag_keys) then incr amenity);
  let theirs =
    Option.value ~default:(-1) (Hashtbl.find_opt o.counts "n/amenity")
  in
  Printf.printf "  %-12s osmium %6d, ours %6d points\n" "n/amenity" theirs
    !amenity;
  if theirs <> !amenity then
    fail "%s: n/amenity count %d, osmium %d" name !amenity theirs

let () =
  if Array.length Sys.argv < 2 then (
    prerr_endline "usage: oracle.exe SCRIPT [PBF...]";
    exit 2);
  let script = Sys.argv.(1) in
  List.iter
    (fun t -> if not (have t) then skip "%s not found" t)
    [ "osmium"; "ogr2ogr"; "python3" ];
  let pbfs =
    if Array.length Sys.argv > 2 then
      List.filter Sys.file_exists
        (Array.to_list (Array.sub Sys.argv 2 (Array.length Sys.argv - 2)))
    else
      List.filter_map find_data
        [ "monaco-latest.osm.pbf"; "liechtenstein-latest.osm.pbf" ]
  in
  if pbfs = [] then skip "no data/*.osm.pbf found from %s" (Sys.getcwd ());
  List.iter (compare_extract ~script) pbfs;
  Printf.printf "\nunexplained multipolygon differences: %d\n" !unexplained;
  if !failures <> [] then begin
    List.iter (Printf.printf "FAIL %s\n") (List.rev !failures);
    exit 1
  end
