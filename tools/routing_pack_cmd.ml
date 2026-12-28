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
  | Storage_error msg
  | Query_error msg
  | Failure msg
  | Invalid_argument msg
  | Sys_error msg
  | Map_format.Container.Format_error msg
  ->
    prerr_endline ("osmq: " ^ msg);
    1

let db_arg =
  Arg.(
    required
    & pos 0 (some string) None
    & info [] ~docv:"DB_DIR" ~doc:"Database directory.")

(* The Rust CCH builder: --cch, else $OSM_NG_CCH, else the release build of routing-rs
   under the current directory, else `cch` from the PATH. *)
let cch_binary given =
  match given with
  | Some b -> b
  | None -> (
      match Sys.getenv_opt "OSM_NG_CCH" with
      | Some b -> b
      | None ->
          let local =
            Filename.concat "routing-rs"
              (Filename.concat "target" (Filename.concat "release" "cch"))
          in
          if Sys.file_exists local then local else "cch")

(* The partition of one topology, written by [cch build] next to it and read by
   [cch cells], which gathers them all in the file of [--partition-out]. *)
let group_partition cch_file = cch_file ^ ".partition"

(* [cch build GRAPH OUT --open P,.. --threads T]: one topology. [nodes]: the file of the
   vertices' OSM node ids, when a partition is written; [turns]: those of the turn
   restrictions of the group. *)
let run_cch binary ~nodes ~previous ~threads ~graph ~open_ ~turns out =
  let partition =
    match nodes with
    | None -> []
    | Some nodes -> (
        [ "--nodes"; nodes; "--partition-out"; group_partition out ]
        @ match previous with None -> [] | Some f -> [ "--previous"; f ])
  in
  let turns =
    match turns with
    | None -> []
    | Some (t : Osm_routing.Routing_pack.turns) ->
        [
          "--arc-edge";
          t.arc_edge;
          "--restrictions";
          t.restrictions;
          "--copies-out";
          t.copies;
        ]
  in
  let cmd =
    Filename.quote_command binary
      ([
         "build";
         graph;
         out;
         "--open";
         String.concat "," open_;
         "--threads";
         string_of_int threads;
       ]
      @ partition @ turns)
  in
  Printf.printf "running %s\n%!" cmd;
  match Unix.system cmd with
  | Unix.WEXITED 0 -> ()
  | _ ->
      failwith
        (Printf.sprintf
           "%s failed (build it with: cd routing-rs && cargo build --offline \
            --release; or pass --cch)"
           cmd)

(* File-backed Container.source: reads only the requested header/section ranges
   so reading the frame of a multi-GB .pack file never loads the whole file. *)
let source_of_in_channel ic =
  let length = Int64.to_int (In_channel.length ic) in
  let sub_string ~pos ~len =
    In_channel.seek ic (Int64.of_int pos);
    match In_channel.really_input_string ic len with
    | Some s -> s
    | None -> failwith "unexpected EOF reading map container"
  in
  let open Bigarray in
  let uint16s ~pos ~len =
    let s = sub_string ~pos ~len:(2 * len) in
    let a = Array1.create int16_unsigned c_layout len in
    for i = 0 to len - 1 do
      Array1.unsafe_set a i (String.get_uint16_le s (2 * i))
    done;
    a
  in
  let int32s ~pos ~len =
    let s = sub_string ~pos ~len:(4 * len) in
    let a = Array1.create int32 c_layout len in
    for i = 0 to len - 1 do
      Array1.unsafe_set a i (String.get_int32_le s (4 * i))
    done;
    a
  in
  let float32s ~pos ~len =
    let s = sub_string ~pos ~len:(4 * len) in
    let a = Array1.create float32 c_layout len in
    for i = 0 to len - 1 do
      Array1.unsafe_set a i
        (Int32.float_of_bits (String.get_int32_le s (4 * i)))
    done;
    a
  in
  let float64s ~pos ~len =
    let s = sub_string ~pos ~len:(8 * len) in
    let a = Array1.create float64 c_layout len in
    for i = 0 to len - 1 do
      Array1.unsafe_set a i
        (Int64.float_of_bits (String.get_int64_le s (8 * i)))
    done;
    a
  in
  {
    Map_format.Container.length;
    sub_string;
    uint16s;
    int32s;
    float32s;
    float64s;
  }

let frame_of db map =
  match map with
  | Some file ->
      (* A map pack (M6a) or the manifest of a chunked map (M6b). *)
      In_channel.with_open_bin file (fun ic ->
          let src = source_of_in_channel ic in
          let head =
            if src.length >= 12 then src.sub_string ~pos:0 ~len:12 else ""
          in
          if
            String.length head >= 8
            && String.sub head 0 8 = Map_format.Map_manifest.magic
          then
            (if Int32.to_int (String.get_int32_le head 8) = 4 then
               Map_format.Map_manifest.read_version4 src
             else Map_format.Map_manifest.read src)
              .frame
          else (Map_pack.read ~indices:false src).frame)
  | None -> (
      let open Osm_render in
      match Build.extent (Build.tables_of_db db) with
      | Some (min_lon, min_lat, max_lon, max_lat) ->
          Build.frame_of_extent ~min_lon ~min_lat ~max_lon ~max_lat ()
      | None -> failwith "no filled area to frame the pack: pass --map PACK")

(* The cell pack (format 9) of the pack, by the Rust tool; [kib]: the cells'
   target size (0: the tool's default); [partition]: the partitions of the
   groups and the file to gather them in. Replaces the current [osmq] process
   via [Unix.execvp] so none of [osmq]'s OCaml heap, worker domains, or glibc
   arenas remain resident while [cch cells] runs. *)
let exec_cells binary pack ~kib ~partition =
  let prefix = Filename.remove_extension pack in
  let size =
    if kib > 0 then
      [ "--max-bytes"; string_of_int (kib * 1024); "--cells"; "0" ]
    else []
  in
  let partition =
    match partition with
    | None -> []
    | Some (parts, out) ->
        List.concat_map (fun p -> [ "--partition"; p ]) parts
        @ [ "--partition-out"; out; "--remove-partitions"; "1" ]
  in
  let args = [ "cells"; pack; prefix ] @ size @ partition in
  let cmd = Filename.quote_command binary args in
  Printf.printf "running %s\n%!" cmd;
  Engine_pool.Pool.stop_workers ();
  flush_all ();
  try Unix.execvp binary (Array.of_list (binary :: args))
  with Unix.Unix_error (e, _, _) ->
    failwith
      (Printf.sprintf
         "%s failed: %s (build it with: cd routing-rs && cargo build --offline \
          --release; or pass --cch)"
         cmd (Unix.error_message e))

let routing_pack memory domains dir out map cch cells groups reuse drop_inputs
    partition_out previous work dem =
  Option.iter Config.set_domains domains;
  Option.iter
    (fun m ->
      match Config.parse_size m with
      | Some b -> Config.set_memory_budget (Some b)
      | None ->
          prerr_endline ("osmq: invalid --memory " ^ m);
          exit 2)
    memory;
  guard (fun () ->
      let open Osm_routing in
      if partition_out <> None && cells = None then
        failwith "--partition-out needs --cells: the cells are part of it";
      if previous <> None && partition_out = None then
        failwith
          "--previous needs --partition-out: the partition of this build is \
           the one the next build reads";
      if drop_inputs && reuse then
        failwith "--drop-inputs cannot be used with --reuse";
      if drop_inputs && work <> None then
        failwith
          "--drop-inputs cannot be used with --work (DB_DIR is read-only)";
      (match previous with
      | Some f when not (Sys.file_exists f) ->
          failwith ("--previous " ^ f ^ ": no such file")
      | _ -> ());
      let db = Db.open_ dir in
      (* Validate --groups and --map upfront before running a long extraction. *)
      let profiles =
        List.map (fun (m : Profile.metric) -> m.metric) Profile.metrics
      in
      let parsed_groups =
        Route_pack.parse_groups groups (Array.of_list profiles)
      in
      List.iteri
        (fun k (m : Profile.metric) ->
          let tm = (Profile.time_metric m).metric in
          Array.iteri
            (fun t p ->
              if String.equal p tm && parsed_groups.(t) <> parsed_groups.(k)
              then
                failwith
                  (Printf.sprintf "--groups: %s and %s in two groups" m.metric
                     tm))
            (Array.of_list profiles))
        Profile.metrics;
      let frame = frame_of db map in
      let work_db = match work with Some w -> Db.create w | None -> db in
      let c0 = Sys.time () and t0 = Unix.gettimeofday () in
      let vertices, edges, restrictions =
        if reuse then begin
          if not (Db.mem work_db Route_tables.Restrictions.path) then
            failwith
              (Option.value work ~default:dir
              ^ " has no turn restrictions: run osmq routing-graph again, or \
                 routing-pack without --reuse");
          ( Route_tables.Vertices.table work_db,
            Route_tables.Edges.table work_db,
            Route_tables.Restrictions.table work_db )
        end
        else
          let base = Extract.base_of_db db in
          let r =
            Dem_args.with_heights dem @@ fun heights ->
            Extract.run_compact ?heights
              ~drop:(fun p -> if Db.mem work_db p then Db.drop work_db p)
              (Extract.in_db work_db) base
          in
          List.iter Table.release
            [
              base.nodes;
              base.node_tags;
              base.way_nodes;
              base.way_tags;
              base.rel_tags;
              base.rel_members;
              r.ways;
            ];
          if drop_inputs then begin
            if Db.mem work_db Route_tables.Ways.path then
              Db.drop work_db Route_tables.Ways.path;
            List.iter
              (fun p ->
                if String.starts_with ~prefix:"base/" p then Db.drop db p)
              (Db.tables db)
          end;
          (r.vertices, r.edges, r.restrictions)
      in
      let tmp = Printf.sprintf "%s.tmp.%d" out (Unix.getpid ()) in
      let nodes = Option.map (fun _ -> tmp ^ ".nodes") partition_out in
      let partitions = ref [] and lock = Mutex.create () in
      let build_cch ~threads ~graph ~open_ ~turns file =
        if nodes <> None then
          Mutex.protect lock (fun () ->
              partitions := group_partition file :: !partitions);
        run_cch (cch_binary cch) ~nodes ~previous ~threads ~graph ~open_ ~turns
          file
      in
      Fun.protect ~finally:(fun () ->
          List.iter
            (fun f -> try Sys.remove f with Sys_error _ -> ())
            (Option.to_list nodes @ !partitions))
      @@ fun () ->
      Option.iter (fun f -> Graph_file.write_node_ids f ~vertices) nodes;
      let s, sizes =
        Routing_pack.write ~restrictions
          ~on_before_cch:(fun () ->
            Table.release vertices;
            Table.release restrictions;
            if drop_inputs then begin
              if Db.mem work_db Route_tables.Vertices.path then
                Db.drop work_db Route_tables.Vertices.path;
              if Db.mem work_db Route_tables.Restrictions.path then
                Db.drop work_db Route_tables.Restrictions.path
            end)
          ~frame ~groups ~cch:build_cch ~vertices ~edges ~tmp out
      in
      Option.iter (fun f -> try Sys.remove f with Sys_error _ -> ()) nodes;
      Table.release edges;
      if drop_inputs && Db.mem work_db Route_tables.Edges.path then
        Db.drop work_db Route_tables.Edges.path;
      Printf.printf "wrote %s: %d bytes, %.2f s CPU (osmq), %.2f s wall\n" out
        sizes.file_bytes
        (Sys.time () -. c0)
        (Unix.gettimeofday () -. t0);
      Printf.printf "  graph: %d nodes, %d arcs (%d bytes)\n" s.graph.nodes
        s.graph.arcs sizes.graph_bytes;
      let groups = parsed_groups in
      List.iteri
        (fun g c ->
          let names =
            List.filteri
              (fun k _ -> k < Array.length groups && groups.(k) = g)
              (profiles @ [ "length" ])
          in
          Printf.printf "  group %d (%s): topology %d bytes\n" g
            (String.concat "," names) c)
        sizes.cch_bytes;
      List.iter
        (fun (p, k) -> Printf.printf "  %-8s %d arcs open\n" p k)
        s.graph.open_arcs;
      Printf.printf "  %d edges, %d shape points, %d segments to snap to\n"
        s.edges s.shape_points s.segments;
      Printf.printf "  frame origin %.0f %.0f (%s)\n" frame.origin_x
        frame.origin_y
        (match map with
        | Some f -> "from " ^ f
        | None -> "computed from the geometry tables");
      let partition_key f =
        (* tmp.<g>.cch.partition -> sort numerically by <g> *)
        let base = Filename.remove_extension (Filename.remove_extension f) in
        match String.rindex_opt base '.' with
        | Some i -> (
            match
              int_of_string_opt
                (String.sub base (i + 1) (String.length base - i - 1))
            with
            | Some g -> (0, g, f)
            | None -> (1, 0, f))
        | None -> (1, 0, f)
      in
      let partition =
        Option.map
          (fun f ->
            ( List.sort
                (fun a b -> compare (partition_key a) (partition_key b))
                !partitions,
              f ))
          partition_out
      in
      Option.iter
        (fun kib -> exec_cells (cch_binary cch) out ~kib ~partition)
        cells)

let routing_pack_cmd =
  let out =
    Arg.(
      required
      & opt (some string) None
      & info [ "out" ] ~docv:"FILE.routing"
          ~doc:"The routing pack to write (see web/README.md).")
  in
  let map_pack =
    Arg.(
      value
      & opt (some string) None
      & info [ "map" ] ~docv:"FILE.pack"
          ~doc:
            "Take the frame from this map pack or chunked map manifest \
             (default: compute it from the geometry tables, as render-pack \
             does).")
  in
  let cch =
    Arg.(
      value
      & opt (some string) None
      & info [ "cch" ] ~docv:"BINARY"
          ~doc:
            "The CCH builder of routing-rs (default: \\$OSM_NG_CCH, else \
             routing-rs/target/release/cch, else cch from the PATH).")
  in
  let cells =
    Arg.(
      value
      & opt ~vopt:(Some 0) (some int) None
      & info [ "cells" ] ~docv:"KIB"
          ~doc:
            "Also write the pack in cells (format 9, M10): FILE.rcells \
             (manifest), optional FILE.rcellsidx (spatial index pages) and \
             FILE.rchunks, next to FILE.routing. Cells of at most about \
             $(docv) KiB each (routing data and geometry); without a value, \
             the tool's default (128 KiB).")
  in
  let groups =
    Arg.(
      value
      & opt string Osm_routing.Routing_pack.default_groups
      & info [ "groups" ] ~docv:"SPEC"
          ~doc:
            "Profile groups, one CCH topology each: groups separated by ';', \
             profiles by ','. $(b,length) is the metric of the shortest \
             routes, left out unless named; the length of a route is known \
             without it. The profiles of a group share a topology: those by \
             bicycle must be together.")
  in
  let memory =
    Arg.(
      value
      & opt (some string) None
      & info [ "memory" ] ~docv:"SIZE"
          ~doc:
            "Memory budget of the query engine (e.g. 512M, 2G): sorts and \
             joins beyond it spill to the database's .tmp/ directory. Default: \
             no limit.")
  in
  let domains =
    Arg.(
      value
      & opt (some int) None
      & info [ "domains" ] ~docv:"N"
          ~doc:"Domains running the queries and pack builders (default 1).")
  in
  let reuse =
    Arg.(
      value & flag
      & info [ "reuse" ]
          ~doc:
            "Take routing/vertices, routing/edges and routing/restrictions as \
             they are in the database (from $(b,routing-graph)) instead of \
             extracting the graph again; $(b,--dem) is then of no use.")
  in
  let drop_inputs =
    Arg.(
      value & flag
      & info [ "drop-inputs" ]
          ~doc:
            "Drop base/* tables right after routing graph extraction and \
             routing/* tables as soon as they are no longer needed, to reduce \
             peak disk usage in one-shot pipelines (incompatible with \
             $(b,--reuse) and $(b,--work)).")
  in
  let partition_out =
    Arg.(
      value
      & opt (some string) None
      & info [ "partition-out" ] ~docv:"FILE.partition"
          ~doc:
            "Also write the partition of the graph (per profile group: the \
             separator tree, the order of the vertices by OSM node id, the \
             cells), for the $(b,--previous) of the next build. A build file, \
             not to be published. Needs $(b,--cells).")
  in
  let previous =
    Arg.(
      value
      & opt (some string) None
      & info [ "previous" ] ~docv:"FILE.partition"
          ~doc:
            "Cut the graph as the build that wrote this file did, so that the \
             two packs differ only where the roads changed; the parts whose \
             separators have grown too much are cut again. A group or options \
             the file does not have are cut afresh, with a message. Without \
             it, the whole graph is cut afresh. Needs $(b,--partition-out).")
  in
  let work =
    Arg.(
      value
      & opt (some string) None
      & info [ "work" ] ~docv:"DIR"
          ~doc:
            "Write routing/* intermediate tables to this database (created if \
             needed) instead of DB_DIR, leaving DB_DIR read-only.")
  in
  Cmd.v
    (Cmd.info "routing-pack"
       ~doc:
         "Build the routing pack of the browser client (format 5): graph, one \
          CCH topology per profile group, edge shapes in the map's frame, \
          snapping segments, in one file. Extracts the routing graph first \
          (unless $(b,--reuse)). The graph and each topology pass through \
          temporary files next to the output (FILE.routing.tmp.*); the pack is \
          written as it is built (streamed).")
    Term.(
      const routing_pack $ memory $ domains $ db_arg $ out $ map_pack $ cch
      $ cells $ groups $ reuse $ drop_inputs $ partition_out $ previous $ work
      $ Dem_args.term)

let cmds = [ routing_pack_cmd ]
