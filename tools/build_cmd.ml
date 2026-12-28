(* osmq build-all: full end-to-end pipeline orchestrator with optional
   post-assemble overlap of render-chunks and routing-pack (Phase 5). *)

open Cmdliner
open Engine

let rec rm_rf path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let format_size_arg bytes =
  let mb = max 64 (bytes / (1024 * 1024)) in
  Printf.sprintf "%dM" mb

let run_stage label argv =
  let t0 = Unix.gettimeofday () in
  Printf.printf "==> [%s] %s\n%!" label (String.concat " " (Array.to_list argv));
  let pid =
    Unix.create_process argv.(0) argv Unix.stdin Unix.stdout Unix.stderr
  in
  let rec wait () =
    match Unix.waitpid [] pid with
    | _, Unix.WEXITED 0 -> Unix.gettimeofday () -. t0
    | _, Unix.WEXITED c ->
        failwith (Printf.sprintf "stage %s exited with code %d" label c)
    | _, Unix.WSIGNALED s ->
        failwith (Printf.sprintf "stage %s killed by signal %d" label s)
    | _, Unix.WSTOPPED s ->
        failwith (Printf.sprintf "stage %s stopped by signal %d" label s)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
  in
  let dt = wait () in
  Printf.printf "<== [%s] finished in %.2f s wall\n%!" label dt;
  dt

type proc = {
  label : string;
  pid : int;
  fd : Unix.file_descr;
  buf : Buffer.t;
  t0 : float;
  mutable open_ : bool;
  mutable wall : float;
}

let flush_lines p ~eof =
  let s = Buffer.contents p.buf in
  let len = String.length s in
  let rec go i =
    match String.index_from_opt s i '\n' with
    | Some j ->
        Printf.printf "[%s] %s\n%!" p.label (String.sub s i (j - i));
        go (j + 1)
    | None ->
        Buffer.clear p.buf;
        if i < len then
          if eof then
            Printf.printf "[%s] %s\n%!" p.label (String.sub s i (len - i))
          else Buffer.add_substring p.buf s i (len - i)
  in
  go 0

let run_parallel jobs =
  let procs =
    List.map
      (fun (label, argv) ->
        Printf.printf "==> [%s] %s\n%!" label
          (String.concat " " (Array.to_list argv));
        let rfd, wfd = Unix.pipe ~cloexec:true () in
        let pid =
          try Unix.create_process argv.(0) argv Unix.stdin wfd wfd
          with exn ->
            Unix.close rfd;
            Unix.close wfd;
            raise exn
        in
        Unix.close wfd;
        {
          label;
          pid;
          fd = rfd;
          buf = Buffer.create 4096;
          t0 = Unix.gettimeofday ();
          open_ = true;
          wall = 0.;
        })
      jobs
  in
  let tmp = Bytes.create 8192 in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p ->
          if p.open_ then (
            p.open_ <- false;
            try Unix.close p.fd with _ -> ()))
        procs)
    (fun () ->
      while List.exists (fun p -> p.open_) procs do
        let fds =
          List.filter_map (fun p -> if p.open_ then Some p.fd else None) procs
        in
        let ready, _, _ =
          try Unix.select fds [] [] 1.0
          with Unix.Unix_error (Unix.EINTR, _, _) -> ([], [], [])
        in
        List.iter
          (fun fd ->
            let p = List.find (fun p -> p.fd == fd) procs in
            match Unix.read fd tmp 0 (Bytes.length tmp) with
            | 0 ->
                flush_lines p ~eof:true;
                p.open_ <- false;
                Unix.close fd;
                p.wall <- Unix.gettimeofday () -. p.t0
            | n ->
                Buffer.add_subbytes p.buf tmp 0 n;
                flush_lines p ~eof:false
            | exception Unix.Unix_error (Unix.EINTR, _, _) -> ())
          ready
      done);
  let failures = ref [] in
  List.iter
    (fun p ->
      let rec wait () =
        match Unix.waitpid [] p.pid with
        | _, st -> st
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
      in
      let st = wait () in
      let dt = if p.wall > 0. then p.wall else Unix.gettimeofday () -. p.t0 in
      p.wall <- dt;
      match st with
      | Unix.WEXITED 0 ->
          Printf.printf "<== [%s] finished in %.2f s wall\n%!" p.label dt
      | Unix.WEXITED c ->
          failures :=
            Printf.sprintf "stage %s exited with code %d" p.label c :: !failures
      | Unix.WSIGNALED s ->
          failures :=
            Printf.sprintf "stage %s killed by signal %d" p.label s :: !failures
      | Unix.WSTOPPED s ->
          failures :=
            Printf.sprintf "stage %s stopped by signal %d" p.label s
            :: !failures)
    procs;
  (match List.rev !failures with
  | [] -> ()
  | msgs -> failwith (String.concat "; " msgs));
  List.map (fun p -> (p.label, p.wall)) procs

let build_all pbf dir out name domains memory overlap render_domains
    routing_domains bbox sea_cell part_size cch cells groups skip_load
    skip_assemble no_routing keep_work dem =
  try
    let exe = Sys.executable_name in
    let domains = max 1 domains in
    let mem_bytes =
      Option.map
        (fun s ->
          match Config.parse_size s with
          | Some b when b > 0 -> b
          | _ -> failwith ("invalid --memory " ^ s))
        memory
    in
    let name =
      match name with
      | Some n -> n
      | None ->
          let base = Filename.basename pbf in
          let base =
            match Filename.chop_suffix_opt ~suffix:".osm.pbf" base with
            | Some s -> s
            | None -> Filename.remove_extension base
          in
          if String.equal base "" then "map" else base
    in
    if not (Sys.file_exists out) then Unix.mkdir out 0o755;
    let t_total = Unix.gettimeofday () in
    let mem_flags =
      match memory with Some m -> [ "--memory"; m ] | None -> []
    in
    let t_load =
      if skip_load then 0.
      else
        run_stage "load"
          (Array.of_list
             ([ exe; "load"; pbf; dir; "--domains"; string_of_int domains ]
             @ mem_flags))
    in
    let t_assemble =
      if skip_assemble then 0.
      else
        let bbox_flags =
          match bbox with Some b -> [ "--bbox"; b ] | None -> []
        in
        let sea_flags =
          match sea_cell with
          | Some sc -> [ "--sea-cell"; string_of_int sc ]
          | None -> []
        in
        run_stage "assemble"
          (Array.of_list
             ([
                exe;
                "assemble";
                dir;
                "--drop-intermediate";
                "--domains";
                string_of_int domains;
              ]
             @ mem_flags @ bbox_flags @ sea_flags))
    in
    let do_overlap =
      (not no_routing)
      && match overlap with Some b -> b | None -> domains >= 4
    in
    let render_argv ~d ~mem ~work =
      let m_flags = match mem with Some m -> [ "--memory"; m ] | None -> [] in
      let w_flags = match work with Some w -> [ "--work"; w ] | None -> [] in
      let p_flags =
        match part_size with Some ps -> [ "--part-size"; ps ] | None -> []
      in
      Array.of_list
        ([
           exe;
           "render-chunks";
           dir;
           "--out";
           out;
           "--name";
           name;
           "--format-v3";
           "--drop-intermediate";
           "--domains";
           string_of_int d;
         ]
        @ m_flags @ w_flags @ p_flags)
    in
    let routing_argv ~d ~mem ~work ~map ~drop_inputs =
      let m_flags = match mem with Some m -> [ "--memory"; m ] | None -> [] in
      let w_flags = match work with Some w -> [ "--work"; w ] | None -> [] in
      let map_flags =
        match map with Some mp -> [ "--map"; mp ] | None -> []
      in
      let drop_flags = if drop_inputs then [ "--drop-inputs" ] else [] in
      let cch_flags = match cch with Some c -> [ "--cch"; c ] | None -> [] in
      let cell_flags =
        match cells with
        | None -> []
        | Some 0 -> [ "--cells" ]
        | Some k -> [ "--cells"; string_of_int k ]
      in
      let grp_flags =
        match groups with Some g -> [ "--groups"; g ] | None -> []
      in
      let dem_flags =
        let packs, tool = dem in
        List.concat_map (fun p -> [ "--dem"; p ]) packs
        @ match tool with Some t -> [ "--dem-tool"; t ] | None -> []
      in
      let routing_out = Filename.concat out (name ^ ".routing") in
      Array.of_list
        ([
           exe;
           "routing-pack";
           dir;
           "--out";
           routing_out;
           "--domains";
           string_of_int d;
         ]
        @ m_flags @ w_flags @ map_flags @ drop_flags @ cch_flags @ cell_flags
        @ grp_flags @ dem_flags)
    in
    let timings =
      if no_routing then
        let t_r =
          run_stage "render-chunks"
            (render_argv ~d:domains ~mem:memory ~work:None)
        in
        [ ("render-chunks", t_r) ]
      else if do_overlap then begin
        let d_render =
          match render_domains with
          | Some d -> max 1 d
          | None -> max 1 (((domains * 3) + 2) / 5)
        in
        let d_route =
          match routing_domains with
          | Some d -> max 1 d
          | None -> max 1 (domains - d_render)
        in
        let mem_render, mem_route =
          match mem_bytes with
          | None -> (None, None)
          | Some total ->
              let mr = max (64 * 1024 * 1024) (total * 3 / 5) in
              let mro = max (64 * 1024 * 1024) (total - mr) in
              (Some (format_size_arg mr), Some (format_size_arg mro))
        in
        let w_render = Filename.concat dir ".work_render" in
        let w_route = Filename.concat dir ".work_routing" in
        rm_rf w_render;
        rm_rf w_route;
        Fun.protect
          ~finally:(fun () ->
            if not keep_work then begin
              rm_rf w_render;
              rm_rf w_route
            end)
          (fun () ->
            run_parallel
              [
                ( "render",
                  render_argv ~d:d_render ~mem:mem_render ~work:(Some w_render)
                );
                ( "routing",
                  routing_argv ~d:d_route ~mem:mem_route ~work:(Some w_route)
                    ~map:None ~drop_inputs:false );
              ])
      end
      else begin
        let t_r =
          run_stage "render-chunks"
            (render_argv ~d:domains ~mem:memory ~work:None)
        in
        let drop_db = not (keep_work || skip_load || skip_assemble) in
        if drop_db then begin
          let db = Db.open_ dir in
          List.iter
            (fun t ->
              if
                String.starts_with ~prefix:"geometry/" t
                || String.starts_with ~prefix:"render/" t
              then Db.drop db t)
            (Db.tables db)
        end;
        let map_path = Filename.concat out (name ^ ".map") in
        let t_rt =
          run_stage "routing-pack"
            (routing_argv ~d:domains ~mem:memory ~work:None ~map:(Some map_path)
               ~drop_inputs:drop_db)
        in
        [ ("render-chunks", t_r); ("routing-pack", t_rt) ]
      end
    in
    let total_wall = Unix.gettimeofday () -. t_total in
    Printf.printf "\n=== build-all summary (%.2f s total wall%s) ===\n"
      total_wall
      (if do_overlap then ", overlapped render+routing" else "");
    if not skip_load then Printf.printf "  load          %7.2f s\n" t_load;
    if not skip_assemble then
      Printf.printf "  assemble      %7.2f s\n" t_assemble;
    List.iter (fun (l, t) -> Printf.printf "  %-13s %7.2f s\n" l t) timings;
    0
  with
  | Failure msg | Invalid_argument msg | Sys_error msg ->
      prerr_endline ("osmq: " ^ msg);
      1
  | Unix.Unix_error (e, fn, arg) ->
      prerr_endline
        (Printf.sprintf "osmq: %s(%s): %s" fn arg (Unix.error_message e));
      1

let build_all_cmd =
  let pbf =
    Arg.(
      required
      & pos 0 (some string) None
      & info [] ~docv:"FILE.osm.pbf" ~doc:"Input .osm.pbf extract.")
  in
  let dir =
    Arg.(
      required
      & pos 1 (some string) None
      & info [] ~docv:"DB_DIR" ~doc:"Database directory.")
  in
  let out =
    Arg.(
      required
      & opt (some string) None
      & info [ "out" ] ~docv:"OUT_DIR"
          ~doc:"Output directory for map and routing packs.")
  in
  let name =
    Arg.(
      value
      & opt (some string) None
      & info [ "name" ] ~docv:"NAME"
          ~doc:"Output stem (default: basename of FILE.osm.pbf).")
  in
  let domains =
    Arg.(
      value & opt int 1
      & info [ "domains" ] ~docv:"N"
          ~doc:"Total worker domains available to the pipeline.")
  in
  let memory =
    Arg.(
      value
      & opt (some string) None
      & info [ "memory" ] ~docv:"SIZE"
          ~doc:
            "Total memory budget (e.g. 4G, 48G). Split 60/40 between render \
             and routing when overlapping.")
  in
  let overlap =
    Arg.(
      value
      & vflag None
          [
            ( Some true,
              info [ "overlap" ]
                ~doc:
                  "Overlap render-chunks and routing-pack concurrently after \
                   assemble using isolated --work directories (default when \
                   --domains >= 4)." );
            ( Some false,
              info [ "no-overlap" ]
                ~doc:"Run render-chunks and routing-pack sequentially." );
          ])
  in
  let render_domains =
    Arg.(
      value
      & opt (some int) None
      & info [ "render-domains" ] ~docv:"N"
          ~doc:"Domains for render-chunks during overlap (default: ~60%).")
  in
  let routing_domains =
    Arg.(
      value
      & opt (some int) None
      & info [ "routing-domains" ] ~docv:"N"
          ~doc:"Domains for routing-pack during overlap (default: ~40%).")
  in
  let bbox =
    Arg.(
      value
      & opt (some string) None
      & info [ "bbox" ] ~docv:"L,B,R,T"
          ~doc:"Sea bounding box forwarded to assemble.")
  in
  let sea_cell =
    Arg.(
      value
      & opt (some int) None
      & info [ "sea-cell" ] ~docv:"UNITS"
          ~doc:"Sea grid step in 1e-7 deg units forwarded to assemble.")
  in
  let part_size =
    Arg.(
      value
      & opt (some string) None
      & info [ "part-size" ] ~docv:"SIZE"
          ~doc:"Inline .chunks part size forwarded to render-chunks (e.g. 2G).")
  in
  let cch =
    Arg.(
      value
      & opt (some string) None
      & info [ "cch" ] ~docv:"BINARY"
          ~doc:"Path to routing-rs cch binary forwarded to routing-pack.")
  in
  let cells =
    Arg.(
      value
      & opt ~vopt:(Some 0) (some int) (Some 0)
      & info [ "cells" ] ~docv:"KIB"
          ~doc:
            "Cell target size in KiB for routing-pack (default: tool default).")
  in
  let groups =
    Arg.(
      value
      & opt (some string) None
      & info [ "groups" ] ~docv:"SPEC"
          ~doc:"Profile group spec forwarded to routing-pack.")
  in
  let skip_load =
    Arg.(
      value & flag
      & info [ "skip-load" ]
          ~doc:"Reuse existing base/* tables in DB_DIR instead of running load.")
  in
  let skip_assemble =
    Arg.(
      value & flag
      & info [ "skip-assemble" ]
          ~doc:
            "Reuse existing geometry/* tables in DB_DIR instead of running \
             assemble.")
  in
  let no_routing =
    Arg.(
      value & flag
      & info [ "no-routing" ]
          ~doc:"Build only the map pack (skip routing-pack).")
  in
  let keep_work =
    Arg.(
      value & flag
      & info [ "keep-work" ]
          ~doc:"Keep temporary .work_render / .work_routing directories.")
  in
  Cmd.v
    (Cmd.info "build-all"
       ~doc:
         "Run the full OSM build pipeline (load -> assemble -> render-chunks + \
          routing-pack), optionally overlapping render-chunks and routing-pack \
          after assemble using isolated --work directories.")
    Term.(
      const build_all $ pbf $ dir $ out $ name $ domains $ memory $ overlap
      $ render_domains $ routing_domains $ bbox $ sea_cell $ part_size $ cch
      $ cells $ groups $ skip_load $ skip_assemble $ no_routing $ keep_work
      $ Dem_args.term)

let cmds = [ build_all_cmd ]
