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

(* Temporary files (the graph, one topology at a time) go to Filename.get_temp_dir_name:
   $TMPDIR, else /tmp. *)
let run_cch binary graph ~open_ =
  let tmp ext = Filename.temp_file "osmq-routing-pack" ext in
  let g = tmp ".graph" and c = tmp ".cch" in
  Fun.protect
    ~finally:(fun () -> List.iter (fun f -> try Sys.remove f with Sys_error _ -> ()) [ g; c ])
    (fun () ->
      Out_channel.with_open_bin g (fun oc -> Out_channel.output_string oc graph);
      let cmd = Filename.quote_command binary [ "build"; g; c; "--open"; String.concat "," open_ ] in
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

(* The cell pack (format 4) of the pack, by the Rust tool; [kib]: the cells' target
   size (0: the tool's default). *)
let run_cells binary pack ~kib =
  let prefix = Filename.remove_extension pack in
  let size = if kib > 0 then [ "--max-bytes"; string_of_int (kib * 1024); "--cells"; "0" ] else [] in
  let cmd = Filename.quote_command binary ([ "cells"; pack; prefix ] @ size) in
  Printf.printf "running %s\n%!" cmd;
  match Unix.system cmd with
  | Unix.WEXITED 0 -> ()
  | _ -> failwith (Printf.sprintf "%s failed" cmd)

let routing_pack dir out map cch cells groups =
  guard (fun () ->
      let open Osm_routing in
      let db = Db.open_ dir in
      let c0 = Sys.time () and t0 = Unix.gettimeofday () in
      (* Materialised tables are reused when their plans and inputs did not change. *)
      let r = Extract.run (Extract.in_db db) (Extract.base_of_db db) in
      let frame = frame_of db map in
      let pack, s =
        Routing_pack.build ~frame ~groups ~cch:(run_cch (cch_binary cch)) ~vertices:r.vertices ~edges:r.edges
      in
      let bytes = Route_pack.to_bytes pack in
      Out_channel.with_open_bin out (fun oc -> Out_channel.output_bytes oc bytes);
      Printf.printf "wrote %s: %d bytes, %.2f s CPU (osmq), %.2f s wall\n" out (Bytes.length bytes)
        (Sys.time () -. c0)
        (Unix.gettimeofday () -. t0);
      Printf.printf "  graph: %d nodes, %d arcs (%d bytes)\n" s.graph.nodes s.graph.arcs (String.length pack.graph);
      Array.iteri
        (fun g c ->
          let names =
            List.filteri (fun k _ -> pack.groups.(k) = g) (Array.to_list pack.profiles @ [ "length" ])
          in
          Printf.printf "  group %d (%s): topology %d bytes\n" g (String.concat "," names) (String.length c))
        pack.cchs;
      List.iter (fun (p, k) -> Printf.printf "  %-8s %d arcs open\n" p k) s.graph.open_arcs;
      Printf.printf "  %d edges, %d shape points, %d segments to snap to\n" s.edges s.shape_points s.segments;
      Printf.printf "  frame origin %.0f %.0f (%s)\n" frame.origin_x frame.origin_y
        (match map with Some f -> "from " ^ f | None -> "computed from the geometry tables");
      Option.iter (fun kib -> run_cells (cch_binary cch) out ~kib) cells)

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
      & opt ~vopt:(Some 0) (some int) None
      & info [ "cells" ] ~docv:"KIB"
          ~doc:
            "Also write the pack in cells (format 4, M8): FILE.rcells (manifest) and FILE.rchunks, \
             next to FILE.routing. Cells of at most about $(docv) KiB each (routing data and \
             geometry); without a value, the tool's default (512 KiB, or a hundredth of the \
             group when larger).")
  in
  let groups =
    Arg.(
      value
      & opt string "car;bicycle,foot,length"
      & info [ "groups" ] ~docv:"SPEC"
          ~doc:
            "Profile groups, one CCH topology each: groups separated by ';', profiles by ','; \
             $(b,length) names the group of the length metric (default: the last group). \
             $(b,car;bicycle;foot,length) gives one topology per profile, \
             $(b,car,bicycle,foot,length) a single one.")
  in
  Cmd.v
    (Cmd.info "routing-pack"
       ~doc:
         "Build the routing pack of the browser client (format 3, M7/M8): graph, one CCH \
          topology per profile group, edge shapes in the map's frame, snapping segments, in one \
          file. Extracts the routing graph first if needed. The graph and each topology pass \
          through temporary files in the directory named by $(b,TMPDIR) (default /tmp): set it to a disk directory for a \
          large extract (the graph of Ile-de-France is about 100 MB).")
    Term.(const routing_pack $ db_arg $ out $ map_pack $ cch $ cells $ groups)

let cmds = [ routing_pack_cmd ]
