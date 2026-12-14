(* Every pipeline (base tables, way assembly, routing extraction, geometry assembly with
   the sea) run
   into a database with no memory budget on one domain, then with a budget of a few
   kilobytes (every sort spills runs, every join build side spills, lookup joins are
   partitioned) and on several domains: every file of the databases is byte-identical,
   the dictionary included, and no scratch file is left. *)

open Engine
open Osm_base

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let highway_ways db =
  let nodes = Nodes.table db
  and way_tags = Way_tags.table db
  and way_nodes = Way_nodes.table db in
  let mid l = E.((list_min l + list_max l) / int 2) in
  Q.scan way_nodes
  |> Q.semi_join
       ~on:[ (Way_nodes.way, Way_tags.way) ]
       (Q.scan way_tags |> Q.filter E.(Way_tags.key = string "highway"))
  |> Q.join ~on:[ (Way_nodes.node, Nodes.id) ] (Q.scan nodes)
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]
  |> Q.group_by [ Way_nodes.way ]
       [ Agg.list Nodes.lon |> as_ "lons"; Agg.list Nodes.lat |> as_ "lats" ]
  |> Q.with_column "hilbert"
       (Spatial.Hilbert.expr (mid (col "lons")) (mid (col "lats")))
  |> Q.order_by [ col "hilbert" ]

(* Base statistics, as tables: tag counts per key (a group_by on strings, sorted), and
   nodes per way. *)
let stats db =
  Db.materialize db "stats/keys"
    (Q.scan (Way_tags.table db)
    |> Q.group_by [ Way_tags.key ] [ Agg.count ]
    |> Q.order_by [ col "count"; Way_tags.key ]);
  Db.materialize db "stats/way_sizes"
    (Q.scan (Way_nodes.table db) |> Q.group_by [ Way_nodes.way ] [ Agg.count ])

let build ?(chunk = 65_536) pbf dir ~memory ~domains =
  remove dir;
  Config.set_memory_budget memory;
  Config.set_domains domains;
  Config.set_parallel_chunk_rows chunk;
  Fun.protect
    ~finally:(fun () ->
      Config.set_memory_budget None;
      Config.set_domains 1;
      Config.set_parallel_chunk_rows 65_536)
    (fun () ->
      let db = Db.create dir in
      ignore (Osm_base.load db pbf : Osm_base.stats);
      stats db;
      Db.materialize db "bench/highway_ways" (highway_ways db);
      ignore
        (Osm_routing.Extract.run
           (Osm_routing.Extract.in_db db)
           (Osm_routing.Extract.base_of_db db)
          : Osm_routing.Extract.result);
      (* With the sea (the header's rectangle), on a grid ten times finer than the
         default: Monaco's coastline then meets about a hundred cells. *)
      ignore
        (Osm_geometry.Assemble.run
           ?extract:(Osm_geometry.Coast.extract_of_db db)
           ~sea_cell:50_000
           (Osm_geometry.Assemble.in_db db)
           (Osm_geometry.Assemble.base_of_db db)
          : Osm_geometry.Assemble.result))

let rec files dir rel =
  Array.to_list (Sys.readdir dir)
  |> List.sort compare
  |> List.concat_map (fun f ->
      let path = Filename.concat dir f
      and rel = if rel = "" then f else rel ^ "/" ^ f in
      if Sys.is_directory path then files path rel else [ rel ])

let read path = In_channel.with_open_bin path In_channel.input_all

let compare_dbs a b =
  let fa =
    List.filter
      (fun f -> not (String.starts_with ~prefix:".tmp/" f))
      (files a "")
  in
  let fb =
    List.filter
      (fun f -> not (String.starts_with ~prefix:".tmp/" f))
      (files b "")
  in
  if fa <> fb then Error "different sets of files"
  else
    match
      List.find_opt
        (fun f -> read (Filename.concat a f) <> read (Filename.concat b f))
        fa
    with
    | Some f -> Error ("different file " ^ f)
    | None -> Ok (List.length fa)

let check pbf configs =
  if not (Sys.file_exists pbf) then Printf.printf "SKIP: %s not found\n" pbf
  else begin
    let name = Filename.basename pbf in
    let base = Filename.temp_file "test_out_of_core" "" in
    Sys.remove base;
    let reference = base ^ ".ref" in
    Fun.protect
      ~finally:(fun () -> remove reference)
      (fun () ->
        build pbf reference ~memory:None ~domains:1;
        List.iter
          (fun (config, memory, domains) ->
            (* Configurations named "...-chunks-N" cut parallel group_by and window
               inputs into chunks of N rows. *)
            let chunk =
              match String.split_on_char '-' config |> List.rev with
              | n :: "chunks" :: _ -> int_of_string_opt n
              | _ -> None
            in
            let dir = base ^ "." ^ config in
            Fun.protect
              ~finally:(fun () -> remove dir)
              (fun () ->
                build ?chunk pbf dir ~memory ~domains;
                let tmp = Sys.readdir (Filename.concat dir ".tmp") in
                match compare_dbs reference dir with
                | Ok n when tmp = [||] ->
                    Printf.printf
                      "ok: %s, %s: %d files byte-identical to the unlimited, \
                       1-domain run\n\
                       %!"
                      name config n
                | Ok _ ->
                    Printf.printf "FAIL: %s, %s: scratch files left in .tmp/\n"
                      name config;
                    exit 1
                | Error msg ->
                    Printf.printf "FAIL: %s, %s: %s\n" name config msg;
                    exit 1))
          configs)
  end

(* Monaco: every table fits in one row group. Liechtenstein: several, so that scans run
   in parallel. *)
let () =
  check Sys.argv.(1)
    [
      ("budget-16k", Some (16 * 1024), 1);
      ("budget-1M", Some (1024 * 1024), 1);
      ("domains-4", None, 4);
      ("budget-64k-domains-3", Some (64 * 1024), 3);
      ("domains-4-chunks-97", None, 4);
    ];
  check Sys.argv.(2)
    [
      ("domains-4", None, 4);
      ("budget-256k-domains-3", Some (256 * 1024), 3);
      ("budget-1M-domains-4-chunks-1000", Some (1024 * 1024), 4);
    ];
  Printf.printf "scratch peak: %d kB\n" (Config.scratch_peak () / 1024)
