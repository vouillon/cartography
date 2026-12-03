(* osmq routing-pack: the routing pack of the browser client (M7). *)

open Cmdliner
open Engine
module Route_pack = Map_format.Route_pack
module Map_pack = Map_format.Map_pack

let guard f =
  try
    f ();
    0
  with
  | Storage_error msg | Query_error msg | Failure msg | Invalid_argument msg | Sys_error msg
  | Map_format.Container.Format_error msg
  ->
    prerr_endline ("osmq: " ^ msg);
    1

let db_arg = Arg.(required & pos 0 (some string) None & info [] ~docv:"DB_DIR" ~doc:"Database directory.")

(* The Rust CCH builder: --cch, else $OSM_NG_CCH, else the release build of routing-rs
   under the current directory, else `cch` from the PATH. *)
let cch_binary given =
  match given with
  | Some b -> b
  | None -> (
      match Sys.getenv_opt "OSM_NG_CCH" with
      | Some b -> b
      | None ->
          let local = Filename.concat "routing-rs" (Filename.concat "target" (Filename.concat "release" "cch")) in
          if Sys.file_exists local then local else "cch")

let read_file f = In_channel.with_open_bin f In_channel.input_all

let run_cch binary graph =
  let tmp ext = Filename.temp_file "osmq-routing-pack" ext in
  let g = tmp ".graph" and c = tmp ".cch" in
  Fun.protect
    ~finally:(fun () -> List.iter (fun f -> try Sys.remove f with Sys_error _ -> ()) [ g; c ])
    (fun () ->
      Out_channel.with_open_bin g (fun oc -> Out_channel.output_string oc graph);
      let cmd = Filename.quote_command binary [ "build"; g; c ] in
      Printf.printf "running %s\n%!" cmd;
      (match Unix.system cmd with
      | Unix.WEXITED 0 -> ()
      | _ ->
          failwith
            (Printf.sprintf
               "%s failed (build it with: cd routing-rs && cargo build --offline --release; or pass --cch)" cmd));
      read_file c)

let frame_of db map =
  match map with
  | Some file ->
      (* A map pack (M6a) or the manifest of a chunked map (M6b). *)
      let bytes = read_file file in
      let src = Map_format.Container.source_of_string bytes in
      if String.length bytes >= 8 && String.sub bytes 0 8 = Map_format.Map_manifest.magic then
        (Map_format.Map_manifest.read src).frame
      else (Map_pack.read ~indices:false src).frame
  | None -> (
      let open Osm_render in
      match Build.extent (Build.tables_of_db db) with
      | Some (min_lon, min_lat, max_lon, max_lat) -> Build.frame_of_extent ~min_lon ~min_lat ~max_lon ~max_lat
      | None -> failwith "no filled area to frame the pack: pass --map PACK")

(* The cell pack (version 2) of a version-1 pack, by the Rust tool. *)
let run_cells binary pack ~max =
  let prefix = Filename.remove_extension pack in
  let cmd = Filename.quote_command binary [ "cells"; pack; prefix; "--max"; string_of_int max ] in
  Printf.printf "running %s\n%!" cmd;
  match Unix.system cmd with
  | Unix.WEXITED 0 -> ()
  | _ -> failwith (Printf.sprintf "%s failed" cmd)

let routing_pack dir out map cch cells =
  guard (fun () ->
      let open Osm_routing in
      let db = Db.open_ dir in
      let c0 = Sys.time () and t0 = Unix.gettimeofday () in
      (* Materialised tables are reused when their plans and inputs did not change. *)
      let r = Extract.run (Extract.in_db db) (Extract.base_of_db db) in
      let frame = frame_of db map in
      let pack, s = Routing_pack.build ~frame ~cch:(run_cch (cch_binary cch)) ~vertices:r.vertices ~edges:r.edges in
      let bytes = Route_pack.to_bytes pack in
      Out_channel.with_open_bin out (fun oc -> Out_channel.output_bytes oc bytes);
      Printf.printf "wrote %s: %d bytes, %.2f s CPU (osmq), %.2f s wall\n" out (Bytes.length bytes)
        (Sys.time () -. c0)
        (Unix.gettimeofday () -. t0);
      Printf.printf "  graph: %d nodes, %d arcs (%d bytes); cch %d bytes\n" s.graph.nodes s.graph.arcs
        (String.length pack.graph) (String.length pack.cch);
      List.iter (fun (p, k) -> Printf.printf "  %-8s %d arcs open\n" p k) s.graph.open_arcs;
      Printf.printf "  %d edges, %d shape points, %d segments to snap to\n" s.edges s.shape_points s.segments;
      Printf.printf "  frame origin %.0f %.0f (%s)\n" frame.origin_x frame.origin_y
        (match map with Some f -> "from " ^ f | None -> "computed from the geometry tables");
      Option.iter (fun max -> run_cells (cch_binary cch) out ~max) cells)

let routing_pack_cmd =
  let out =
    Arg.(
      required
      & opt (some string) None
      & info [ "out" ] ~docv:"FILE.routing" ~doc:"The routing pack to write (see web/README.md).")
  in
  let map_pack =
    Arg.(
      value
      & opt (some string) None
      & info [ "map" ] ~docv:"FILE.pack"
          ~doc:
            "Take the frame from this map pack or chunked map manifest (default: compute it from the geometry tables, as \
             render-pack does).")
  in
  let cch =
    Arg.(
      value
      & opt (some string) None
      & info [ "cch" ] ~docv:"BINARY"
          ~doc:
            "The CCH builder of routing-rs (default: \\$OSM_NG_CCH, else routing-rs/target/release/cch, \
             else cch from the PATH).")
  in
  let cells =
    Arg.(
      value
      & opt (some int) None
      & info [ "cells" ] ~docv:"N"
          ~doc:
            "Also write the pack in cells of at most $(docv) vertices (version 2, M8): FILE.rcells \
             (manifest) and FILE.rchunks, next to FILE.routing.")
  in
  Cmd.v
    (Cmd.info "routing-pack"
       ~doc:
         "Build the routing pack of the browser client (M7): graph, CCH topology, edge shapes in \
          the map's frame, snapping segments, in one file. Extracts the routing graph first if \
          needed.")
    Term.(const routing_pack $ db_arg $ out $ map_pack $ cch $ cells)

let cmds = [ routing_pack_cmd ]
