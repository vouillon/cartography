(* External oracle: our multipolygon assembly and areas against GDAL's OSM
   driver and osmium export, on the Monaco and Liechtenstein extracts.

   Usage: oracle.exe ORACLE_SCRIPT [PBF...]
   Without PBF arguments, looks for data/{monaco,liechtenstein}-latest.osm.pbf
   in the current directory and its ancestors (or $OSM_NG_DATA). Skips (exit
   0, with a SKIP line) when the data, osmium, ogr2ogr or python3 is
   missing. *)

open Spatial_geom
module RA = Ring_assembly

let skip fmt = Printf.ksprintf (fun s -> Printf.printf "SKIP oracle: %s\n%!" s; exit 0) fmt
let have tool = Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" tool) = 0

let find_data name =
  let candidates =
    (match Sys.getenv_opt "OSM_NG_DATA" with Some d -> [ Filename.concat d name ] | None -> [])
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
    (fun cmd -> if Sys.command cmd <> 0 then failwith ("command failed: " ^ cmd))
    fmt

(* ---------- Oracle table ---------- *)

type feature = { npolys : int; nrings : int; area2 : string; geodesic : float }

let read_table path =
  let t = Hashtbl.create 1000 in
  let ic = open_in path in
  (try
     while true do
       match String.split_on_char '\t' (input_line ic) with
       | [ source; kind; id; np; nr; a2; geo ] ->
           Hashtbl.replace t (source, kind, int_of_string id)
             { npolys = int_of_string np; nrings = int_of_string nr; area2 = a2; geodesic = float_of_string geo }
       | _ -> ()
     done
   with End_of_file -> ());
  close_in ic;
  t

(* ---------- Our side ---------- *)

type ours =
  { result : RA.result option (* None: no way member could be built *)
  ; incomplete : bool (* some way member or node missing from the extract *)
  ; tagged : bool (* has a tag other than type *)
  }

let way_coords (opl : Opl.t) nodes =
  let n = Array.length nodes in
  let xs = Array.make n 0 and ys = Array.make n 0 in
  let ok = ref true in
  Array.iteri
    (fun i id ->
      match Hashtbl.find_opt opl.nodes id with
      | Some (x, y) ->
          xs.(i) <- x;
          ys.(i) <- y
      | None -> ok := false)
    nodes;
  if !ok then Some (Geom.Coords.of_arrays xs ys) else None

let assemble_relation (opl : Opl.t) (r : Opl.relation) =
  let incomplete = ref false in
  let members =
    List.filter_map
      (fun (kind, id, role) ->
        if kind <> 'w' then None
        else
          match Hashtbl.find_opt opl.ways id with
          | None ->
              incomplete := true;
              None
          | Some nodes when Array.length nodes = 0 ->
              incomplete := true;
              None
          | Some nodes -> (
              match way_coords opl nodes with
              | None ->
                  incomplete := true;
                  None
              | Some coords ->
                  Some
                    { RA.way_id = id
                    ; first_node = nodes.(0)
                    ; last_node = nodes.(Array.length nodes - 1)
                    ; coords
                    ; role = RA.role_of_string role
                    }))
      r.members
  in
  let tagged = List.exists (fun (k, _) -> k <> "type") r.tags in
  let result = if members = [] then None else Some (RA.assemble (Array.of_list members)) in
  { result; incomplete = !incomplete; tagged }

let area2_of (m : Geom.Multi_polygon.t) =
  let s = ref 0 in
  for p = 0 to Geom.Multi_polygon.num_polygons m - 1 do
    s := !s + Predicates.polygon_area2 (Geom.Multi_polygon.polygon m p)
  done;
  !s

let diag_kinds (res : RA.result) =
  List.sort_uniq compare
    (List.map
       (function
         | RA.Empty_member _ -> "empty-member"
         | Duplicate_member _ -> "duplicate-member"
         | Unclosed_chain _ -> "unclosed"
         | Degenerate_ring _ -> "degenerate"
         | Self_intersecting_ring _ -> "self-intersection"
         | Coincident_rings _ -> "coincident"
         | Role_mismatch _ -> "role-mismatch")
       res.diagnostics)

(* ---------- Comparison ---------- *)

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

(* Reason for a count difference, derived from our output. *)
let explain (res : RA.result) ~same_area ~np ~nr f =
  if not same_area then ""
  else if np > f.npolys && np - f.npolys = nr - f.nrings then
    " => pinched ring: ours split at the repeated node into separate polygons, oracle keeps one self-touching ring"
  else if np = f.npolys && nr > f.nrings && rings_share_edge res.polygons then
    " => rings sharing an edge: oracle merges them (cancels the shared segment), we keep both"
  else " => unexplained"

(* Our m2 against GDAL's GeodesicArea (GeographicLib). GeographicLib's area
   has an absolute error floor around 1e-5 m2 (checked by hand on Monaco
   buildings of 3-4 m2: ours agrees to 1e-9 with a local M*N*cos(phi)
   computation, GDAL is 1e-5 m2 off), so the criterion is relative 1e-6
   plus an absolute 1e-4 m2. *)
type m2_stats =
  { mutable n : int
  ; mutable bad : int
  ; mutable worst_rel : float (* over areas >= 1 ha *)
  ; mutable worst_rel_id : string
  ; mutable worst_abs : float (* over areas < 1 ha *)
  ; mutable worst_abs_id : string
  ; mutable very_bad : int
  ; mutable bad_ids : string list
  }

let m2_stats () = { n = 0; bad = 0; worst_rel = 0.; worst_rel_id = ""; worst_abs = 0.; worst_abs_id = ""; very_bad = 0; bad_ids = [] }

let m2_add s id ours theirs =
  if not (Float.is_nan theirs) then begin
    s.n <- s.n + 1;
    let d = Float.abs (ours -. theirs) in
    if d > (1e-6 *. theirs) +. 1e-4 then begin
      s.bad <- s.bad + 1;
      if s.bad <= 5 then s.bad_ids <- Printf.sprintf "%s (%.0f m2, %.1e rel)" id theirs (d /. theirs) :: s.bad_ids
    end;
    if d > (1e-5 *. theirs) +. 1e-3 then s.very_bad <- s.very_bad + 1;
    if theirs >= 1e4 then begin
      if d /. theirs > s.worst_rel then begin
        s.worst_rel <- d /. theirs;
        s.worst_rel_id <- Printf.sprintf "%s, %.0f m2" id theirs
      end
    end
    else if d > s.worst_abs then begin
      s.worst_abs <- d;
      s.worst_abs_id <- Printf.sprintf "%s, %.1f m2" id theirs
    end
  end

let m2_failures = ref []

let m2_report what s =
  if s.n > 0 then begin
    Printf.printf
      "  m2 vs GDAL GeodesicArea on %d %s: %d outside 1e-6 rel + 1e-4 m2; worst relative (>= 1 ha) %.2e (%s); worst absolute (< 1 ha) %.1e m2 (%s)\n"
      s.n what s.bad s.worst_rel s.worst_rel_id s.worst_abs s.worst_abs_id;
    if s.bad > 0 then Printf.printf "    outside: %s\n" (String.concat ", " (List.rev s.bad_ids));
    (* Long edges: our edges are great circles on the authalic sphere, GDAL's
       are ellipsoidal geodesics; on long thin polygons the difference reaches
       a few 1e-6. Tolerate it on at most 0.1% of the polygons. *)
    if s.very_bad > 0 || s.bad * 1000 > s.n then
      m2_failures := Printf.sprintf "%d %s outside the m2 tolerance" s.bad what :: !m2_failures
  end

let compare_extract ~script pbf =
  let name = Filename.remove_extension (Filename.remove_extension (Filename.basename pbf)) in
  let work = Filename.temp_dir "osm-ng-oracle-" "" in
  let table = Filename.concat work "oracle.tsv" and opl_file = Filename.concat work "data.opl" in
  let t0 = Sys.time () in
  run "python3 -I %s %s %s > %s" (Filename.quote script) (Filename.quote pbf) (Filename.quote work)
    (Filename.quote table);
  run "osmium cat -f opl -o %s --overwrite %s" (Filename.quote opl_file) (Filename.quote pbf);
  let oracle = read_table table in
  let opl = Opl.read opl_file in
  Printf.printf "\n=== %s: %d nodes, %d ways, %d relations (oracle tools ran in %.1fs cpu)\n" name
    (Hashtbl.length opl.nodes) (Hashtbl.length opl.ways) (List.length opl.relations)
    (Sys.time () -. t0);
  let rels =
    List.filter
      (fun (r : Opl.relation) ->
        List.exists (fun (k, v) -> k = "type" && (v = "multipolygon" || v = "boundary")) r.tags)
      opl.relations
  in
  let t1 = Sys.time () in
  let ours = List.map (fun (r : Opl.relation) -> (r.id, assemble_relation opl r)) rels in
  Printf.printf "%d multipolygon/boundary relations assembled in %.3fs cpu\n" (List.length rels)
    (Sys.time () -. t1);
  let failures = m2_failures in
  let rel_stats = m2_stats () and way_stats = m2_stats () in
  List.iter
    (fun source ->
      let counts = Hashtbl.create 8 and samples = Hashtbl.create 8 in
      let bump cat sample =
        Hashtbl.replace counts cat (1 + Option.value ~default:0 (Hashtbl.find_opt counts cat));
        let l = Option.value ~default:[] (Hashtbl.find_opt samples cat) in
        (* all of them for the differing categories, a few otherwise *)
        let all = String.length cat >= 5 && String.sub cat 0 5 = "count" || cat = "area-differs" in
        if all || List.length l < 3 then Hashtbl.replace samples cat (l @ [ sample ])
      in
      List.iter
        (fun (id, o) ->
          let theirs = Hashtbl.find_opt oracle (source, "r", id) in
          let mine =
            match o.result with
            | Some res when Geom.Multi_polygon.num_polygons res.polygons > 0 -> Some res
            | _ -> None
          in
          let why res =
            String.concat ","
              ((if o.incomplete then [ "incomplete" ] else [])
              @ (if o.tagged then [] else [ "untagged" ])
              @ match res with Some r -> diag_kinds r | None -> [])
          in
          let sample res extra = Printf.sprintf "r%d [%s]%s" id (why res) extra in
          match (mine, theirs) with
          | None, None -> bump "both-empty" (sample o.result "")
          | Some res, None -> bump "only-ours" (sample (Some res) "")
          | None, Some f -> bump "only-oracle" (sample o.result (Printf.sprintf " oracle: %d polys" f.npolys))
          | Some res, Some f ->
              let np = Geom.Multi_polygon.num_polygons res.polygons in
              let nr = Array.length res.rings in
              let a2 = area2_of res.polygons in
              if np = f.npolys && nr = f.nrings && string_of_int a2 = f.area2 then begin
                bump "agree" "";
                if source = "gdal" then
                  m2_add rel_stats (Printf.sprintf "r%d" id) (Measure.multi_polygon_area_m2 res.polygons) f.geodesic
              end
              else
                bump
                  (if np <> f.npolys || nr <> f.nrings then
                     if string_of_int a2 = f.area2 then "count-differs/same-area" else "count-differs"
                   else "area-differs")
                  (sample (Some res)
                     (Printf.sprintf " ours %d polys/%d rings area2 %d, oracle %d/%d %s%s" np nr a2 f.npolys
                        f.nrings f.area2
                        (explain res ~same_area:(string_of_int a2 = f.area2) ~np ~nr f))))
        ours;
      Printf.printf "-- vs %s:\n" source;
      List.iter
        (fun cat ->
          match Hashtbl.find_opt counts cat with
          | None -> ()
          | Some n ->
              Printf.printf "  %-14s %4d\n" cat n;
              List.iter (fun s -> if s <> "" then Printf.printf "      e.g. %s\n" s)
                (Option.value ~default:[] (Hashtbl.find_opt samples cat)))
        [ "agree"; "count-differs/same-area"; "count-differs"; "area-differs"; "only-ours"; "only-oracle"; "both-empty" ];
      if source = "gdal" then begin
        m2_report "agreeing relations" rel_stats;
        let get c = Option.value ~default:0 (Hashtbl.find_opt counts c) in
        let differ = get "count-differs/same-area" + get "count-differs" + get "area-differs" in
        if differ * 50 > get "agree" + differ then
          failures := Printf.sprintf "%s: %d relations differ from GDAL" name differ :: !failures
      end;
      (* Closed-way polygons: many small rings, a good check of the m2 formula. *)
      let n = ref 0 and exact = ref 0 in
      Hashtbl.iter
        (fun (src, kind, id) f ->
          if src = source && kind = "w" && f.nrings = 1 then
            match Hashtbl.find_opt opl.ways id with
            | Some nodes when Array.length nodes >= 4 -> (
                match way_coords opl (Array.sub nodes 0 (Array.length nodes - 1)) with
                | Some ring ->
                    incr n;
                    if string_of_int (abs (Predicates.signed_area2 ring)) = f.area2 then incr exact;
                    if source = "gdal" then
                      m2_add way_stats (Printf.sprintf "w%d" id) (Float.abs (Measure.ring_area_m2 ring)) f.geodesic
                | None -> ())
            | _ -> ())
        oracle;
      Printf.printf "  closed-way polygons: %d, exact planar area equal on %d\n" !n !exact;
      if !exact <> !n then failures := Printf.sprintf "%s/%s: closed-way planar area differs" name source :: !failures;
      if source = "gdal" then m2_report "closed-way polygons" way_stats)
    [ "gdal"; "osmium" ];
  (* Diagnostics summary over all relations. *)
  let total = Hashtbl.create 8 in
  List.iter
    (fun (_, o) ->
      match o.result with
      | Some res ->
          List.iter
            (fun k -> Hashtbl.replace total k (1 + Option.value ~default:0 (Hashtbl.find_opt total k)))
            (diag_kinds res)
      | None -> ())
    ours;
  Printf.printf "-- relations with diagnostics:";
  Hashtbl.iter (fun k n -> Printf.printf " %s=%d" k n) total;
  Printf.printf "\n%!";
  ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote work)));
  !failures

let () =
  if Array.length Sys.argv < 2 then (prerr_endline "usage: oracle.exe SCRIPT [PBF...]"; exit 2);
  let script = Sys.argv.(1) in
  List.iter (fun t -> if not (have t) then skip "%s not found" t) [ "osmium"; "ogr2ogr"; "python3" ];
  let pbfs =
    if Array.length Sys.argv > 2 then Array.to_list (Array.sub Sys.argv 2 (Array.length Sys.argv - 2))
    else
      List.filter_map find_data [ "monaco-latest.osm.pbf"; "liechtenstein-latest.osm.pbf" ]
  in
  if pbfs = [] then skip "no data/*.osm.pbf found from %s" (Sys.getcwd ());
  let failures = List.concat_map (compare_extract ~script) pbfs in
  if failures <> [] then begin
    List.iter (Printf.printf "FAIL %s\n") failures;
    exit 1
  end
