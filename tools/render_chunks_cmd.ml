(* osmq render-chunks: the chunked map of the browser client (M6b). *)

open Cmdliner
open Engine
module Chunk_build = Osm_render.Chunk_build

let guard f =
  try
    f ();
    0
  with
  | Storage_error msg
  | Query_error msg
  | Failure msg
  | Invalid_argument msg
  | Sys_error msg
  | Map_format.Container.Format_error msg
  ->
    prerr_endline ("osmq: " ^ msg);
    1

let kb n = Printf.sprintf "%.1f kB" (float n /. 1024.)
let mb n = Printf.sprintf "%.2f MB" (float n /. 1048576.)
let gb n = float_of_int n /. 1e9

let memory (m : Memory.usage) =
  Printf.sprintf "peak anon %.2f GB (heap %.2f), mapped %.2f GB, budget %.2f GB"
    (gb m.anon) (gb m.heap)
    (gb (m.file + m.shmem))
    (gb m.reserved)

let render_chunks dir out name chunk_kb fanout snap min_area drop chain
    join_lines labels label_kb format_v3 check_fills work memory_budget domains
    no_pois poi_label_kb drop_intermediate origin part_size =
  guard (fun () ->
      Option.iter Config.set_domains domains;
      Option.iter
        (fun m ->
          match Config.parse_size m with
          | Some b -> Config.set_memory_budget (Some b)
          | None -> failwith ("invalid --memory " ^ m))
        memory_budget;
      let part_bytes =
        Option.map
          (fun s ->
            match Config.parse_size s with
            | Some b when b > 0 -> b
            | _ -> failwith ("invalid --part-size " ^ s))
          part_size
      in
      Memory.track ();
      let db = Db.open_ dir in
      let name =
        match name with
        | Some n -> n
        | None ->
            Filename.remove_extension
              (Filename.basename
                 (Filename.chop_suffix_opt ~suffix:"/" dir
                 |> Option.value ~default:dir))
      in
      let manifest = Filename.concat out (name ^ ".map")
      and data = Filename.concat out (name ^ ".chunks") in
      let coarse f (t : Osm_render.Tiers.tier) =
        if t.tolerance_px > 0. then f t else t
      in
      let tiers =
        Array.map
          (coarse (fun t ->
               {
                 t with
                 snap;
                 min_area_px = Option.value min_area ~default:t.min_area_px;
                 drop_px = Option.value drop ~default:t.drop_px;
               }))
          Osm_render.Tiers.defaults
      in
      let tiers =
        Array.map
          (fun (t : Osm_render.Tiers.tier) ->
            match chain with
            | Some px when t.chain_px < infinity ->
                { t with chain_px = (if px <= 0. then infinity else px) }
            | _ -> t)
          tiers
      in
      let options =
        {
          Chunk_build.target_bytes = chunk_kb * 1024;
          fanout;
          tiers;
          join_lines;
          labels;
          label_bytes = label_kb * 1024;
          format_v3;
          (* The oracle costs about 2% of a build: on by default with format v3 only. *)
          check_fills = Option.value check_fills ~default:format_v3;
          (* Points of interest: with format v3, unless --no-pois. *)
          pois = format_v3 && labels && not no_pois;
          poi_label_bytes = poi_label_kb * 1024;
          drop_intermediate;
          origin;
          part_bytes;
        }
      in
      let c0 = Sys.time () and t0 = Unix.gettimeofday () in
      (* The tier tables go to the database, or to --work (a read-only source). *)
      let work_db = match work with Some w -> Db.create w | None -> db in
      let tables = Osm_render.Build.tables_of_db db in
      let m, stats, regions_path, n_regions =
        Fun.protect
          ~finally:(fun () ->
            Osm_render.Build.clear_polygon_classes ();
            Osm_render.Build.clear_point_flags ())
          (fun () ->
            let m, stats =
              Chunk_build.build ~options ~keep_caches:true work_db tables
                ~manifest ~data
            in
            let regions_path =
              Filename.remove_extension manifest ^ ".regions.json"
            in
            let n_regions =
              Osm_render.Regions.write_json ~frame:m.frame tables regions_path
            in
            Map_extras_cmd.write db tables
              ~stem:(Filename.remove_extension manifest);
            (m, stats, regions_path, n_regions))
      in
      let manifest_bytes = (Unix.stat manifest).st_size in
      let parts_note =
        let np = Array.length m.data_parts + 1 in
        if np > 1 then Printf.sprintf ", %d parts" np else ""
      in
      Printf.printf
        "wrote %s (%s, %d chunks), %s (%s%s), and %s (%d regions): %.2f s CPU, \
         %.2f s wall\n"
        manifest (kb manifest_bytes) (Array.length m.chunks) data
        (mb (int_of_float m.data_length))
        parts_note regions_path n_regions
        (Sys.time () -. c0)
        (Unix.gettimeofday () -. t0);
      (match stats.lines with
      | None -> Printf.printf "lines not joined\n"
      | Some l ->
          Printf.printf
            "lines joined: %d lines, %d of them in %d chains (%d cycles): %d \
             rows; %.2f s CPU, %s\n"
            l.lines l.joined l.chains l.cycles l.rows stats.line_seconds
            (memory stats.line_memory));
      Option.iter
        (fun (l : Osm_render.Line_merge.stats) ->
          Printf.printf
            "lines joined without one-way keys (tiers without arrows): %d \
             lines, %d of them in %d chains (%d cycles): %d rows\n"
            l.lines l.joined l.chains l.cycles l.rows)
        stats.coarse_lines;
      Printf.printf "tiers and chunks: %s, scratch %.2f GB\n"
        (memory (Memory.peak ()))
        (gb (Config.scratch_peak ()));
      Printf.printf
        "tier  zooms        tol m   grid km  features   kept  shattered  \
         rows     vertices in/out   chunks  bytes      min/median/max \
         chunk     points  triangles  tier s  chunk s (triang.) chunk wall s\n";
      Array.iteri
        (fun k (s : Chunk_build.tier_stats) ->
          let tr = m.tiers.(k) in
          let sz = s.chunk_sizes and n = Array.length s.chunk_sizes in
          let pick i = if n = 0 then 0 else sz.(min (n - 1) i) in
          Printf.printf
            "%-4d  %4.0f-%-6.0f %7.1f %8.1f  %8d %6d %9d %6d  %9d/%-9d %6d  \
             %-10s %s/%s/%s %9d %9d  %6.2f %6.2f (%.2f) %6.2f\n"
            k tr.min_zoom tr.max_zoom tr.tolerance_m (tr.grid_m /. 1000.)
            s.tier.input
            (s.tier.input - s.tier.dropped)
            s.tier.shattered s.tier.rows s.tier.vertices_in s.tier.vertices_out
            s.chunks (mb s.bytes)
            (kb (pick 0))
            (kb (pick (n / 2)))
            (kb (pick (n - 1)))
            s.points s.triangles s.tier_seconds s.chunk_seconds
            s.triangulation_seconds s.chunk_wall_seconds;
          Printf.printf
            "      bytes: points %s, coded triangles %s, features %s\n"
            (mb s.point_bytes) (mb s.coded_bytes) (mb s.feature_bytes);
          Printf.printf
            "      chunks cut at a jump (short of the target size): %d\n"
            s.jump_cuts;
          begin
            let explicit =
              List.fold_left (fun a (_, n) -> a + n) 0 s.explicit_features
            in
            Printf.printf
              "      coded: %d features with triangles, %d explicit (%.3f%%)%s\n"
              (s.coded_features + explicit)
              explicit
              (100. *. float explicit
              /. float (max 1 (s.coded_features + explicit)))
              (String.concat ""
                 (List.filter_map
                    (fun (f, n) ->
                      if n > 0 then
                        Some
                          (Printf.sprintf ", %s %d"
                             (Map_format.Tri_codec.failure_name f)
                             n)
                      else None)
                    s.explicit_features))
          end;
          let top =
            Array.to_list (Array.mapi (fun c v -> (v, c)) s.tier.class_vertices)
            |> List.sort compare |> List.rev
            |> List.filteri (fun i (v, _) -> i < 6 && v > 0)
          in
          Printf.printf "      vertices by class: %s\n"
            (String.concat ", "
               (List.map
                  (fun (v, c) ->
                    Printf.sprintf "%s %d" (Osm_render.Style.name c) v)
                  top));
          (* Counts per class: the total, then the classes where it is not zero. *)
          let by_class a =
            let total = Array.fold_left ( + ) 0 a in
            let cs =
              List.filter_map
                (fun c ->
                  if a.(c) > 0 then
                    Some
                      (Printf.sprintf "%s %d" (Osm_render.Style.name c) a.(c))
                  else None)
                (List.init (Array.length a) Fun.id)
            in
            if cs = [] then string_of_int total
            else Printf.sprintf "%d (%s)" total (String.concat ", " cs)
          in
          begin
            let t = s.tier.topo in
            let total a = Array.fold_left ( + ) 0 a in
            Printf.printf
              "      topology: polygons with rings sharing edges merged %s (%d \
               rings fewer; into the outer ring %s), left as they are %s; %.2f \
               s\n"
              (by_class t.merged) (total t.merged_rings)
              (by_class t.merged_outer) (by_class t.merge_refused)
              (float t.merge_ns *. 1e-9);
            if total t.simplified > 0 then
              Printf.printf
                "      topology: %d polygons simplified, invalid after \
                 Douglas-Peucker %s: repaired %s (%d vertices kept back), \
                 source invalid (as before) %s, valid after all %s, not \
                 repaired %s; %.2f s checking, %.2f s repairing (summed over \
                 domains)\n"
                (total t.simplified) (by_class t.invalid_dp)
                (by_class t.repaired) (total t.added)
                (by_class t.source_invalid)
                (by_class t.undecided) (by_class t.stuck)
                (float t.check_ns *. 1e-9)
                (float t.repair_ns *. 1e-9);
            if format_v3 && total t.simplified > 0 then
              Printf.printf
                "      topology on the grid: invalid there %s: repaired %s (%d \
                 vertices kept back), not repaired %s, source invalid on the \
                 grid %s, of which repaired all the same %s (%d vertices kept \
                 back); inconsistent %s; %.2f s checking, %.2f s repairing \
                 (summed over domains)\n"
                (by_class t.grid_invalid) (by_class t.grid_repaired)
                (total t.grid_added) (by_class t.grid_stuck)
                (by_class t.grid_source_invalid)
                (by_class t.grid_anyway)
                (total t.grid_anyway_added)
                (by_class t.grid_inconsistent)
                (float t.grid_check_ns *. 1e-9)
                (float t.grid_repair_ns *. 1e-9)
          end;
          if format_v3 then begin
            let g = s.tier.snap in
            let total a = Array.fold_left ( + ) 0 a in
            Printf.printf
              "      grid: %d rings, %d line parts snapped; %d vertices \
               removed (repeated, spikes)\n"
              (total g.rings) (total g.line_parts) (total g.vertices_removed);
            Printf.printf
              "      grid: rings dropped %s; holes dropped %s; line parts \
               dropped %s; features dropped %s\n"
              (by_class g.rings_dropped) (by_class g.holes_dropped)
              (by_class g.line_parts_dropped)
              (by_class g.features_dropped);
            Printf.printf
              "      grid: fill rings self-intersecting after snapping %s, \
               already before %s, undecided %s\n"
              (by_class g.self_intersecting)
              (by_class g.self_intersecting_before)
              (by_class g.undecided);
            Printf.printf
              "      grid: polygons whose rings meet after snapping %s, \
               already before %s\n"
              (by_class g.rings_meet)
              (by_class g.rings_meet_before);
            Printf.printf
              "      grid: polygons invalid after snapping, source valid \
               (fallback) %s (of which valid only with the vertices the \
               cleanup dropped %s), source invalid (as before) %s, of which \
               with rings snapping made invalid %s\n"
              (by_class g.fallback)
              (by_class g.fallback_whole)
              (by_class g.invalid_before)
              (by_class g.invalid_before_made);
            Printf.printf
              "      fallback: pieces %s; earcut on the grid exact (kept) %s; \
               source triangulation inexact %s; piece vertices unmatched %s\n"
              (by_class g.fallback_pieces)
              (by_class g.fallback_earcut_exact)
              (by_class g.fallback_inexact)
              (by_class g.fallback_unmatched);
            Printf.printf
              "      fallback: triangles dropped (zero area) %s; clockwise %s \
               (twice their area %d grid units)\n"
              (by_class g.fallback_dropped)
              (by_class g.fallback_flipped)
              (total g.fallback_flipped_area2);
            Printf.printf
              "      grid: polygons invalid on the grid (crossing, overlap, \
               T-junction) %s; touching only (valid on the grid) %s, of which \
               earcut inexact %s\n"
              (by_class g.grid_invalid) (by_class g.grid_contacts)
              (by_class g.grid_valid_inexact);
            Printf.printf
              "      pieces: shattered fills with a piece not covered exactly \
               %s; kept whole (covered better so) %s; too big to keep whole %s\n"
              (by_class g.pieces_inexact)
              (by_class g.kept_whole)
              (by_class g.kept_whole_too_big);
            Printf.printf
              "      grid: %.2f s in the self-intersection tests, %.2f s in \
               the fallback, %.2f s checking pieces (summed over domains)\n"
              (float g.diagnostic_ns *. 1e-9)
              (float g.fallback_ns *. 1e-9)
              (float g.pieces_ns *. 1e-9)
          end;
          let f = s.fills in
          let a2 = Array.fold_left ( + ) 0 f.area2
          and e2 = Array.fold_left ( + ) 0 f.area2_error in
          if options.check_fills then
            Printf.printf
              "      fills: %d triangulated; zero-area triangles %s; not \
               covered exactly %s (area error %.2e of %.2e); triangles over \
               twice the area %s; oracle %.2f s\n"
              (Array.fold_left ( + ) 0 f.filled)
              (by_class f.zero_area) (by_class f.uncovered)
              (float e2 /. float (max 1 a2))
              (float a2) (by_class f.overdrawn) s.oracle_seconds
          else
            Printf.printf
              "      fills: %d triangulated (no oracle; %.2f s dropping \
               zero-area triangles)\n"
              (Array.fold_left ( + ) 0 f.filled)
              s.oracle_seconds;
          if format_v3 then
            Printf.printf
              "      fills: %s rows with the fallback's triangles%s\n"
              (by_class f.fallback)
              (if options.check_fills then
                 ", not covered exactly " ^ by_class f.fallback_uncovered
               else ""))
        stats.tiers;
      Option.iter
        (fun (s : Osm_render.Labels.stats) ->
          Printf.printf
            "labels: %d places, %d areas, %d line labels (%d named ways, %d \
             chains of two or more); %.2f s CPU\n"
            s.places s.areas s.lines s.ways s.chains stats.label_seconds)
        stats.label_sources;
      Array.iteri
        (fun k (s : Chunk_build.label_stats) ->
          if stats.label_sources <> None then
            Printf.printf
              "label tier %d: %d labels, %d points, %d chunks%s, %s (text %s)\n"
              k s.labels s.label_points s.label_chunks
              (if format_v3 then
                 Printf.sprintf " (format 2, %d cut at a jump)"
                   s.label_jump_cuts
               else "")
              (mb s.label_chunk_bytes) (kb s.text_bytes);
          if s.label_target > 0 then begin
            let sizes =
              Array.map
                (fun (c : Chunk_build.label_cut) -> c.piece_bytes)
                s.label_cuts
            in
            Array.sort compare sizes;
            let n = Array.length sizes in
            let q f = if n = 0 then 0 else sizes.(min (n - 1) (f * n / 100)) in
            Printf.printf
              "  merged from %d pieces to about %d bytes stored: %d stopped at \
               a jump, %d written alone (merged too long); pieces per chunk \
               %.1f; their pieces' bytes per chunk (the chunk, encoded again, \
               is smaller) p10 %d, p50 %d, p90 %d, max %d\n"
              s.label_pieces s.label_target s.label_merge_jumps
              s.label_fallbacks
              (float s.label_pieces /. float (max 1 s.label_chunks))
              (q 10) (q 50) (q 90)
              (if n = 0 then 0 else sizes.(n - 1))
          end)
        stats.label_tiers;
      Option.iter
        (fun (s : Osm_render.Pois.stats) ->
          let module PS = Osm_render.Poi_style in
          Printf.printf
            "points of interest: %d rows, from %d nodes and %d areas; %d nodes \
             dropped in an area of their category\n"
            s.rows s.nodes s.areas s.dropped_nodes;
          Printf.printf
            "  left out: unnamed %d (group 1), %d (2), %d (3); %d place nodes, \
             %d areas labelled as water, parks or woods\n"
            s.unnamed.(1) s.unnamed.(2) s.unnamed.(3) s.places s.labelled_areas;
          Printf.printf
            "  unnamed parking areas of at least 0, 500, 1000, 2500, 5000 m2: %s\n"
            (String.concat ", "
               (Array.to_list (Array.map string_of_int s.unnamed_parkings)));
          for g = 1 to 3 do
            let cats =
              List.filter
                (fun c -> PS.categories.(c).group = g)
                (List.init PS.count Fun.id)
            in
            let total =
              List.fold_left
                (fun a c ->
                  let r, _, _ = s.per_category.(c) in
                  a + r)
                0 cats
            in
            Printf.printf "  group %d: %d: %s\n" g total
              (String.concat ", "
                 (List.map
                    (fun c ->
                      let r, nm, ar = s.per_category.(c) in
                      Printf.sprintf "%s %d (%d named, %d areas)"
                        PS.categories.(c).name r nm ar)
                    cats))
          done)
        stats.poi_sources)

let render_chunks_cmd =
  let out =
    Arg.(
      required
      & opt (some string) None
      & info [ "out" ] ~docv:"DIR"
          ~doc:"Directory of the manifest and data file.")
  in
  let name =
    Arg.(
      value
      & opt (some string) None
      & info [ "name" ] ~docv:"NAME"
          ~doc:
            "Writes $(docv).map and $(docv).chunks (default: the database \
             directory's name without extension).")
  in
  let chunk_kb =
    Arg.(
      value & opt int 128
      & info [ "chunk-kb" ] ~docv:"KB" ~doc:"Target size of a chunk.")
  in
  let fanout =
    Arg.(
      value & opt int 16
      & info [ "fanout" ] ~docv:"N" ~doc:"Fanout of the chunk tree.")
  in
  let snap =
    Arg.(
      value & flag
      & info [ "snap" ]
          ~doc:
            "Snap simplified vertices to a grid of the tolerance (coarse \
             tiers).")
  in
  let min_area =
    Arg.(
      value
      & opt (some float) None
      & info [ "min-area-px" ] ~docv:"PX2"
          ~doc:
            "Drop filled areas smaller than this (square pixels at the tier's \
             zoom).")
  in
  let drop =
    Arg.(
      value
      & opt (some float) None
      & info [ "drop-px" ] ~docv:"PX"
          ~doc:"Drop lines smaller than this (pixels at the tier's zoom).")
  in
  let chain =
    Arg.(
      value
      & opt (some float) None
      & info [ "chain-px" ] ~docv:"PX"
          ~doc:
            "In the tiers that cut joined lines (the last), cut them at their \
             ways' junctions into runs of at most this size (pixels at the \
             tier's zoom; 0: never cut).")
  in
  let join_lines =
    Term.(
      const not
      $ Arg.(
          value & flag
          & info [ "no-join-lines" ]
              ~doc:
                "Keep every line as its own feature (by default, lines of the \
                 same class, layer, bridge and tunnel state that meet end to \
                 end are joined into one polyline before the tiers)."))
  in
  let labels =
    Term.(
      const not
      $ Arg.(
          value & flag
          & info [ "no-labels" ]
              ~doc:"No labels (the label chunks of every tier are empty)."))
  in
  let label_kb =
    Arg.(
      value & opt int 32
      & info [ "label-kb" ] ~docv:"KB" ~doc:"Target size of a label chunk.")
  in
  let format_v3 =
    Arg.(
      value & flag
      & info [ "format-v3" ]
          ~doc:
            "Emit geometry chunks in map chunk format v3 (experimental), in a \
             manifest of version 9 with the points of interest (version 8 with \
             --no-pois; content hashes SHA-256/128; without this flag, version \
             6 and BLAKE2b-128, no points of interest).")
  in
  let check_fills =
    Arg.(
      value
      & vflag None
          [
            ( Some true,
              info [ "check-fills" ]
                ~doc:
                  "Check every fill's triangles against its polygons (the \
                   coverage oracle; the default with --format-v3)." );
            ( Some false,
              info [ "no-check-fills" ]
                ~doc:
                  "Do not run the coverage oracle (the default without \
                   --format-v3)." );
          ])
  in
  let work =
    Arg.(
      value
      & opt (some string) None
      & info [ "work" ] ~docv:"DIR"
          ~doc:
            "Write the tier tables to this database (created if needed) \
             instead of DB_DIR, left untouched.")
  in
  let memory =
    Arg.(
      value
      & opt (some string) None
      & info [ "memory" ] ~docv:"SIZE" ~doc:"Memory budget of the engine.")
  in
  let domains =
    Arg.(
      value
      & opt (some int) None
      & info [ "domains" ] ~docv:"N" ~doc:"Domains running the queries.")
  in
  let no_pois =
    Arg.(
      value & flag
      & info [ "no-pois" ]
          ~doc:
            "With --format-v3: no points of interest (a manifest of version 8, \
             as before them).")
  in
  let poi_label_kb =
    Arg.(
      value & opt int 8
      & info [ "poi-label-kb" ] ~docv:"KB"
          ~doc:
            "Stored size of a label chunk of the label sets (points of \
             interest, house numbers): their rows are cut into pieces of about \
             as many bytes before compression (as --label-kb), then \
             neighbouring pieces are merged into chunks of about as many \
             stored bytes, at most 1.1 times (manifest version 12).")
  in
  let drop_intermediate =
    Arg.(
      value & flag
      & info [ "drop-intermediate" ]
          ~doc:
            "Stream tier and label-tier queries directly into chunk building \
             without writing render/tier<k>, render/labels<k> or \
             render/poi_labels<k>, and drop other intermediate render/* tables \
             as soon as they are no longer needed.")
  in
  let origin =
    Arg.(
      value
      & opt (some (pair float float)) None
      & info [ "origin" ] ~docv:"X,Y"
          ~doc:
            "The origin of the map's coordinates, Web Mercator metres \
             (default: the centre of the data rounded to 100 km). Two builds \
             share chunks only if they have the same origin: give the previous \
             build's (printed by $(b,osmq map-diff)) if the default moved.")
  in
  let part_size =
    Arg.(
      value
      & opt (some string) None
      & info [ "part-size" ] ~docv:"SIZE"
          ~doc:
            "Split the .chunks data file inline into parts of at most SIZE \
             each (e.g. 2G, 500M) at chunk boundaries, recording data_parts in \
             the manifest without a post-build copy (default: single .chunks \
             file).")
  in
  Cmd.v
    (Cmd.info "render-chunks"
       ~doc:
         "Build the chunked map of the browser viewer (M6b) from the geometry \
          tables: zoom tiers (simplified, oversized features shattered), cut \
          into chunks fetched by HTTP range, and a manifest. Writes the tier \
          tables render/tier<k> to the database, and the lines joined end to \
          end, render/lines and render/line_chains (which way is in which \
          line). Filled areas are triangulated at build time and their \
          triangles coded with two bits each (decoded to indices by the \
          client). Labels (place names, named roads joined by name, rivers, \
          named water and parks) are stored per tier in label chunks after the \
          geometry, with the tables render/labels, render/labels<k>, \
          render/label_ways and render/label_chains. With --format-v3, points \
          of interest (an icon and a name) in two label sets of the last tier, \
          with the tables render/pois and render/poi_labels<k>; the house \
          numbers in the second, placed after the points of interest.")
    Term.(
      const render_chunks
      $ Arg.(
          required
          & pos 0 (some string) None
          & info [] ~docv:"DB_DIR" ~doc:"Database directory.")
      $ out $ name $ chunk_kb $ fanout $ snap $ min_area $ drop $ chain
      $ join_lines $ labels $ label_kb $ format_v3 $ check_fills $ work $ memory
      $ domains $ no_pois $ poi_label_kb $ drop_intermediate $ origin
      $ part_size)

let cmds =
  [
    render_chunks_cmd;
    Map_extras_cmd.cmd;
    Map_sizes_cmd.cmd;
    Map_sizes_cmd.index_cmd;
    Map_sizes_cmd.split_cmd;
    Map_diff_cmd.cmd;
    Map_patch_cmd.cmd;
  ]
