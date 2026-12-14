(* Pipeline benchmark: the real OSM pipelines on PBF extracts, one process per
   stage, recording CPU time, wall time, peak RSS and (with perf) user-space
   instructions into the results file.

   pipelines.exe run [-label L] [-runs N] [-o FILE] [-domains D] [-memory BYTES] PBF...
     For each extract: N times (load into a fresh database, then the ways,
     routing and geometry stages over it); keeps the minimum of each metric.

   pipelines.exe stage STAGE PBF DB [-domains D] [-memory BYTES]
     Runs one stage in this process and prints "metric<TAB>value" lines
     (what [run] spawns, under `perf stat` when available).

   Stages:
     load      PBF -> base tables (fresh database)
     ways      highway way assembly (examples/way_assembly.ml), into the database
     routing   routing graph extraction (Osm_routing.Extract), into the database
     geometry  geometry assembly (Osm_geometry.Assemble), into the database

   Metrics: cpu_s (user + system, all domains), user_s, wall_s, rss_mb (peak
   resident set, VmHWM), anon_mb and file_mb (peaks of anonymous memory and of resident
   mapped-file pages, sampled), heap_mb (OCaml heap), budget_mb (peak reservation of the
   memory budget), instructions (user space, from perf), and cpu_s of
   the sub-stages of routing and geometry ("routing/points", ...).

   The machine this runs on is shared: wall times are unreliable, CPU times
   and instruction counts much less so; keep the minimum of several runs. *)

open Engine
open Osm_base

let stages = [ "load"; "ways"; "routing"; "geometry" ]

(* ---- Child: one stage ---- *)

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let cpu () =
  let t = Unix.times () in
  (t.tms_utime +. t.tms_stime, t.tms_utime)

let peak_rss_mb () =
  try
    In_channel.with_open_text "/proc/self/status" (fun ic ->
        let rec go () =
          match In_channel.input_line ic with
          | None -> nan
          | Some l when String.starts_with ~prefix:"VmHWM:" l ->
              Scanf.sscanf l "VmHWM: %d kB" (fun kb -> float_of_int kb /. 1024.)
          | Some _ -> go ()
        in
        go ())
  with _ -> nan

let print_metric name v = Printf.printf "%s\t%.4f\n%!" name v

(* Sub-stage CPU times, through the pipelines' [~stage] hooks. *)
let sub prefix name f =
  let c0, _ = cpu () in
  let r = f () in
  let c1, _ = cpu () in
  print_metric (Printf.sprintf "cpu_s:%s/%s" prefix name) (c1 -. c0);
  r

let highway_ways db =
  let nodes = Nodes.table db
  and way_tags = Way_tags.table db
  and way_nodes = Way_nodes.table db in
  let list_mid_range l = E.((list_min l + list_max l) / int 2) in
  let highways =
    Q.scan way_tags
    |> Q.filter E.(Way_tags.key = string "highway")
    |> Q.select [ Way_tags.way; Way_tags.value |> as_ "category" ]
  in
  Q.scan way_nodes
  |> Q.semi_join ~on:[ (Way_nodes.way, Way_tags.way) ] highways
  |> Q.join ~on:[ (Way_nodes.node, Nodes.id) ] (Q.scan nodes)
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]
  |> Q.group_by [ Way_nodes.way ]
       [
         Agg.list Nodes.lon |> as_ "lons";
         Agg.list Nodes.lat |> as_ "lats";
         Agg.first Way_nodes.node |> as_ "first_node";
         Agg.last Way_nodes.node |> as_ "last_node";
       ]
  |> Q.with_column "hilbert"
       (Spatial.Hilbert.expr
          (list_mid_range (col "lons"))
          (list_mid_range (col "lats")))
  |> Q.order_by [ col "hilbert" ]

let run_stage stage pbf dir ?domains () =
  Memory.track ();
  Memory.reset_peak ();
  let c0, u0 = cpu () and t0 = Unix.gettimeofday () in
  let rows =
    match stage with
    | "load" ->
        remove dir;
        let db = Db.create dir in
        let s = Osm_base.load ?domains db pbf in
        s.way_nodes
    | "ways" ->
        let db = Db.open_ dir in
        Db.materialize db "bench/highway_ways" (highway_ways db);
        (Db.info db "bench/highway_ways").rows
    | "routing" ->
        let db = Db.open_ dir in
        let r =
          Osm_routing.Extract.run ~stage:(sub "routing")
            (Osm_routing.Extract.in_db db)
            (Osm_routing.Extract.base_of_db db)
        in
        Table.length r.edges
    | "geometry" ->
        let db = Db.open_ dir in
        let r =
          Osm_geometry.Assemble.run ~stage:(sub "geometry")
            (Osm_geometry.Assemble.in_db db)
            (Osm_geometry.Assemble.base_of_db db)
        in
        Table.length r.lines + Table.length r.polygons
    | s -> failwith ("unknown stage " ^ s)
  in
  let c1, u1 = cpu () and t1 = Unix.gettimeofday () in
  print_metric "cpu_s" (c1 -. c0);
  print_metric "user_s" (u1 -. u0);
  print_metric "wall_s" (t1 -. t0);
  print_metric "rss_mb" (peak_rss_mb ());
  (* Anonymous memory (heap, buffers: what the budget is about) apart from the resident
     pages of mapped tables (reclaimable), sampled every 50 ms. *)
  let m = Memory.peak () in
  let mb n = float_of_int n /. 1048576. in
  print_metric "anon_mb" (mb m.anon);
  print_metric "file_mb" (mb (m.file + m.shmem));
  print_metric "heap_mb" (mb m.heap);
  print_metric "budget_mb" (mb m.reserved);
  print_metric "scratch_mb"
    (float_of_int (Engine.Config.scratch_peak ()) /. 1048576.);
  print_metric "rows" (float_of_int rows)

(* ---- Digests: to check that outputs do not change ---- *)

(* One line per table of the database: rows, and an MD5 of its rows in order (values
   as text, so independent of dictionary codes). *)
let digest dir =
  let db = Db.open_ dir in
  List.iter
    (fun name ->
      let t = Db.table db name in
      let ctx = Buffer.create 4096 in
      let d = ref (Digest.string "") in
      let flush () =
        d := Digest.string (Digest.to_hex !d ^ Buffer.contents ctx);
        Buffer.clear ctx
      in
      Q.iter_rows
        (fun r ->
          List.iter
            (fun v ->
              Buffer.add_string ctx (Value.to_string v);
              Buffer.add_char ctx '\t')
            (Row.values r);
          Buffer.add_char ctx '\n';
          if Buffer.length ctx > 1_000_000 then flush ())
        (Q.scan t);
      flush ();
      Printf.printf "%s\t%d\t%s\n" name (Table.length t) (Digest.to_hex !d))
    (Db.tables db)

(* ---- Parent: runs and records ---- *)

let have_perf =
  lazy
    (Sys.command
       "perf stat -x, -e instructions:u -o /dev/null true >/dev/null 2>&1"
    = 0)

let read_lines file = In_channel.with_open_text file In_channel.input_lines

(* Runs a stage in a child process; its metrics, with instructions when perf works. *)
let spawn_stage ~self ~extra stage pbf dir =
  let out = Filename.temp_file "bench" ".out"
  and perf = Filename.temp_file "bench" ".perf" in
  let args =
    String.concat " "
      (List.map Filename.quote ([ self; "stage"; stage; pbf; dir ] @ extra))
  in
  let cmd =
    if Lazy.force have_perf then
      Printf.sprintf "perf stat -x, -e instructions:u,cycles:u -o %s -- %s > %s"
        (Filename.quote perf) args (Filename.quote out)
    else Printf.sprintf "%s > %s" args (Filename.quote out)
  in
  if Sys.command cmd <> 0 then failwith ("stage failed: " ^ cmd);
  let metrics =
    List.filter_map
      (fun l ->
        match String.split_on_char '\t' l with
        | [ k; v ] -> Some (k, float_of_string v)
        | _ -> None)
      (read_lines out)
  in
  let instructions =
    List.filter_map
      (fun l ->
        match String.split_on_char ',' l with
        | v :: _ :: ev :: _
          when String.starts_with ~prefix:"instructions" ev
               || String.starts_with ~prefix:"cycles" ev ->
            Option.map
              (fun x -> (List.hd (String.split_on_char ':' ev), x))
              (float_of_string_opt v)
        | _ -> None)
      (try read_lines perf with _ -> [])
  in
  Sys.remove out;
  Sys.remove perf;
  metrics @ instructions

let date () =
  let t = Unix.gmtime (Unix.time ()) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (t.tm_year + 1900)
    (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec

let header = "date\tlabel\tbench\titem\tmetric\tvalue\n"

let run ~label ~runs ~output ~extra ~only ~dir files =
  let self = Sys.executable_name in
  let tmp =
    match dir with
    | Some d -> d
    | None ->
        let t = Filename.temp_file "bench" ".db" in
        Sys.remove t;
        t
  in
  let date = date () in
  let results = ref [] in
  Fun.protect
    ~finally:(fun () -> remove tmp)
    (fun () ->
      List.iter
        (fun pbf ->
          let name =
            Filename.basename pbf |> Filename.remove_extension
            |> Filename.remove_extension
          in
          let best = Hashtbl.create 16 in
          for r = 1 to runs do
            List.iter
              (fun stage ->
                if only = [] || List.mem stage only || stage = "load" then begin
                  let m = spawn_stage ~self ~extra stage pbf tmp in
                  Printf.printf "%s run %d %-9s %s\n%!" name r stage
                    (String.concat " "
                       (List.filter_map
                          (fun (k, v) ->
                            if String.contains k ':' then None
                            else Some (Printf.sprintf "%s=%.3g" k v))
                          m));
                  List.iter
                    (fun (k, v) ->
                      let key = (stage, k) in
                      match Hashtbl.find_opt best key with
                      | Some v' when v' <= v -> ()
                      | _ -> Hashtbl.replace best key v)
                    m
                end)
              stages
          done;
          Hashtbl.iter
            (fun (stage, k) v -> results := (name, stage, k, v) :: !results)
            best)
        files);
  let results = List.sort compare !results in
  let exists = Sys.file_exists output in
  let oc = open_out_gen [ Open_append; Open_creat ] 0o644 output in
  if not exists then output_string oc header;
  List.iter
    (fun (name, stage, k, v) ->
      Printf.fprintf oc "%s\t%s\tpipeline/%s\t%s\t%s\t%.6g\n" date label name
        stage k v)
    results;
  close_out oc;
  Printf.printf "\nminimum of %d runs (label %s):\n" runs label;
  List.iter
    (fun (name, stage, k, v) ->
      if (not (String.contains k ':')) || true then
        Printf.printf "  %-22s %-9s %-26s %.4g\n" name stage k v)
    results

let () =
  let label = ref "dev" and runs = ref 3 and output = ref "bench/results.tsv" in
  let domains = ref None
  and memory = ref None
  and only = ref []
  and no_lookup = ref false in
  let dir = ref None in
  let anon = ref [] in
  let specs =
    [
      ("-label", Arg.Set_string label, "LABEL run label (default dev)");
      ("-runs", Arg.Set_int runs, "N runs, minimum kept (default 3)");
      ( "-o",
        Arg.Set_string output,
        "FILE results file (default bench/results.tsv)" );
      ("-domains", Arg.Int (fun d -> domains := Some d), "D domains");
      ( "-memory",
        Arg.String (fun m -> memory := Some m),
        "BYTES memory budget (e.g. 64M)" );
      ( "-only",
        Arg.String (fun s -> only := s :: !only),
        "STAGE run only this stage (and load)" );
      ( "-dir",
        Arg.String (fun d -> dir := Some d),
        "DIR database directory (default: in the system temporary directory, \
         often a tmpfs, whose mapped pages then count as shared memory); \
         removed at the end" );
      ( "-no-lookup",
        Arg.Unit
          (fun () ->
            no_lookup := true;
            Engine_plan.Physical.set_lookup_joins false),
        " join by merge only (Strategy A), no lookup joins" );
    ]
  in
  Arg.parse specs
    (fun a -> anon := a :: !anon)
    "pipelines.exe (run [options] PBF... | stage STAGE PBF DB)";
  let extra =
    (match !domains with
      | Some d -> [ "-domains"; string_of_int d ]
      | None -> [])
    @ (match !memory with Some m -> [ "-memory"; m ] | None -> [])
    @ if !no_lookup then [ "-no-lookup" ] else []
  in
  Settings.apply ?domains:!domains ?memory:!memory ();
  match List.rev !anon with
  | "stage" :: [ stage; pbf; dir ] ->
      run_stage stage pbf dir ?domains:!domains ()
  | [ "digest"; dir ] -> digest dir
  | "run" :: files ->
      run ~label:!label ~runs:!runs ~output:!output ~extra ~only:!only ~dir:!dir
        files
  | _ ->
      prerr_endline
        "usage: pipelines.exe (run [options] PBF... | stage STAGE PBF DB)";
      exit 2
