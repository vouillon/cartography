open Cmdliner
open Engine

let version = "0.0.0"

let version_cmd =
  let run () =
    print_endline version;
    0
  in
  Cmd.v
    (Cmd.info "version" ~doc:"Print the version.")
    Term.(const run $ const ())

(* Errors in data or arguments are reported on one line, without a backtrace. *)
let guard f =
  try
    f ();
    0
  with
  | Storage_error msg
  | Query_error msg
  | Osm_base.Load_error msg
  | Failure msg
  | Invalid_argument msg
  | Sys_error msg ->
      prerr_endline ("osmq: " ^ msg);
      1
  | Osm_pbf.Wire.Malformed msg | Osm_pbf.Wire.Unsupported msg ->
      prerr_endline ("osmq: invalid PBF file: " ^ msg);
      1

let db_arg ~pos:p =
  Arg.(
    required
    & pos p (some string) None
    & info [] ~docv:"DB_DIR" ~doc:"Database directory.")

(* ---- Engine settings ---- *)

let memory_opt =
  Arg.(
    value
    & opt (some string) None
    & info [ "memory" ] ~docv:"SIZE"
        ~doc:
          "Memory budget of the query engine (e.g. 512M, 2G): sorts and joins \
           beyond it spill to the database's .tmp/ directory. Default: no \
           limit.")

let apply_engine_options memory domains =
  Option.iter Config.set_domains domains;
  Option.iter
    (fun m ->
      match Config.parse_size m with
      | Some b -> Config.set_memory_budget (Some b)
      | None ->
          prerr_endline ("osmq: invalid --memory " ^ m);
          exit 2)
    memory

(* [--memory SIZE --domains N], for the commands that run queries. *)
let engine_options =
  let domains =
    Arg.(
      value
      & opt (some int) None
      & info [ "domains" ] ~docv:"N"
          ~doc:"Domains running the queries (default 1).")
  in
  Term.(const apply_engine_options $ memory_opt $ domains)

(* ---- load ---- *)

let load file dir domains =
  guard (fun () ->
      Option.iter Config.set_domains domains;
      Config.tune_gc ();
      let t0 = Unix.gettimeofday () in
      let db = Db.create dir in
      let s = Osm_base.load ?domains db file in
      let dt = Unix.gettimeofday () -. t0 in
      Printf.printf "loaded %s into %s in %.2f s (%d blocks)\n" file dir dt
        s.blocks;
      Printf.printf "  header: sorted type then id announced: %b\n"
        (Osm_pbf.Header.sorted_type_then_id s.header);
      List.iter
        (fun (name, n) -> Printf.printf "  %-12s %10d rows\n" name n)
        [
          ("nodes", s.nodes);
          ("node_tags", s.node_tags);
          ("ways", s.ways);
          ("way_nodes", s.way_nodes);
          ("way_tags", s.way_tags);
          ("relations", s.relations);
          ("rel_members", s.rel_members);
          ("rel_tags", s.rel_tags);
        ])

let load_cmd =
  let file =
    Arg.(
      required
      & pos 0 (some file) None
      & info [] ~docv:"FILE" ~doc:"An .osm.pbf file.")
  in
  let domains =
    Arg.(
      value
      & opt (some int) None
      & info [ "domains" ] ~docv:"N"
          ~doc:
            "Domains decoding the file in parallel (and running the sorts of \
             an unsorted file).")
  in
  Cmd.v
    (Cmd.info "load"
       ~doc:
         "Load a PBF file into the base tables (base/nodes, base/way_nodes, \
          ...).")
    Term.(
      const (fun memory ->
          apply_engine_options memory None;
          load)
      $ memory_opt $ file $ db_arg ~pos:1 $ domains)

(* ---- tables ---- *)

let human n =
  let f = float_of_int n in
  if f >= 1e9 then Printf.sprintf "%.2f GB" (f /. 1e9)
  else if f >= 1e6 then Printf.sprintf "%.2f MB" (f /. 1e6)
  else if f >= 1e3 then Printf.sprintf "%.1f kB" (f /. 1e3)
  else Printf.sprintf "%d B" n

let tables dir =
  guard (fun () ->
      let db = Db.open_ dir in
      let total = ref 0 in
      List.iter
        (fun name ->
          let i = Db.info db name in
          total := !total + i.bytes;
          let key l = String.concat ", " l in
          Printf.printf "%s: %d rows, %d row groups, %s%s%s\n" name i.rows
            i.row_groups (human i.bytes)
            (if i.sorted_by = [] then ""
             else ", sorted by (" ^ key i.sorted_by ^ ")")
            (String.concat ""
               (List.map (fun u -> ", unique (" ^ key u ^ ")") i.unique));
          List.iter
            (fun (c : Db.column_info) ->
              Printf.printf "  %-12s %-14s %10s  %6.2f bytes/row\n" c.name c.ty
                (human c.bytes)
                (if i.rows = 0 then 0.
                 else float_of_int c.bytes /. float_of_int i.rows))
            i.columns)
        (Db.tables db);
      let strings, bytes = Db.dictionary_info db in
      total := !total + bytes;
      Printf.printf "dictionary: %d strings, %s\n" strings (human bytes);
      Printf.printf "total: %s\n" (human !total))

let tables_cmd =
  Cmd.v
    (Cmd.info "tables"
       ~doc:"List the tables of a database: schemas, row counts, sizes on disk.")
    Term.(const tables $ db_arg ~pos:0)

(* ---- show ---- *)

(* Aligned columns, as Table.to_string. *)
let format header rows total =
  let widths =
    List.fold_left
      (fun ws row -> List.map2 (fun w s -> max w (String.length s)) ws row)
      (List.map String.length header)
      rows
  in
  let line cells =
    String.concat " | "
      (List.map2
         (fun w s -> s ^ String.make (w - String.length s) ' ')
         widths cells)
    |> String.trim
  in
  let sep =
    String.concat "-+-" (List.map (fun w -> String.make w '-') widths)
  in
  List.iter print_endline (line header :: sep :: List.map line rows);
  if total > List.length rows then Printf.printf "... (%d rows)\n" total

let show dir name limit columns =
  guard (fun () ->
      let db = Db.open_ dir in
      let table = Db.table db name in
      let q =
        match columns with
        | None -> Q.scan table
        | Some cs ->
            Q.scan table
            |> Q.select (Exprs.of_list (List.map (fun c -> E.Any (col c)) cs))
      in
      let rows = ref [] in
      Q.iter_rows
        (fun r -> rows := List.map Value.to_string (Row.values r) :: !rows)
        (Q.limit limit q);
      let unqualified c =
        match String.rindex_opt c '.' with
        | Some i -> String.sub c (i + 1) (String.length c - i - 1)
        | None -> c
      in
      format
        (List.map unqualified (Q.columns q))
        (List.rev !rows) (Table.length table))

let show_cmd =
  let name =
    Arg.(
      required
      & pos 1 (some string) None
      & info [] ~docv:"TABLE" ~doc:"Table path.")
  in
  let limit =
    Arg.(
      value & opt int 20
      & info [ "limit" ] ~docv:"N" ~doc:"Rows shown (default 20).")
  in
  let columns =
    Arg.(
      value
      & opt (some (list string)) None
      & info [ "columns" ] ~docv:"A,B,..." ~doc:"Columns shown (default all).")
  in
  Cmd.v
    (Cmd.info "show" ~doc:"Print the first rows of a table.")
    Term.(const show $ db_arg ~pos:0 $ name $ limit $ columns)

(* Peak memory of a stage: anonymous memory (heap, column buffers: what the budget is
   about) apart from resident pages of mapped tables (reclaimable); scratch files: the
   largest of the queries run so far. *)
let memory_peak () =
  let m = Memory.peak () in
  let gb n = float_of_int n /. 1e9 in
  Printf.sprintf
    "peak anon %.2f GB (heap %.2f), mapped %.2f GB, budget %.2f GB, scratch \
     %.2f GB%s"
    (gb m.anon) (gb m.heap)
    (gb (m.file + m.shmem))
    (gb m.reserved)
    (gb (Config.scratch_peak ()))
    (match Memory.over_budget () with "" -> "" | s -> "; over budget: " ^ s)

(* Drops tables that only fed later stages, reporting the size of the database. *)
let drop_tables db paths =
  let size () =
    List.fold_left (fun n t -> n + (Db.info db t).bytes) 0 (Db.tables db)
    + snd (Db.dictionary_info db)
  in
  let before = size () in
  List.iter (fun p -> if Db.mem db p then Db.drop db p) paths;
  Printf.printf "dropped %s: database %s -> %s\n" (String.concat ", " paths)
    (human before)
    (human (size ()))

let drop_opt =
  Arg.(
    value & flag
    & info [ "drop-intermediate" ]
        ~doc:
          "Drop the intermediate tables afterwards (they only feed later \
           stages).")

let resume_opt =
  Arg.(
    value & flag
    & info [ "resume" ]
        ~doc:
          "Keep the tables of the stages already in the database (from a run \
           that stopped) instead of computing them again.")

(* ---- routing-graph ---- *)

let routing_graph dir out explain drop dem =
  guard (fun () ->
      Dem_args.with_heights dem @@ fun heights ->
      let open Osm_routing in
      let db = Db.open_ dir in
      let base = Extract.base_of_db db in
      let stage name f =
        let c0 = Sys.time () and t0 = Unix.gettimeofday () in
        Memory.track ();
        Memory.reset_peak ();
        let t = f () in
        Printf.printf "  %-9s %8d rows  %6.2f s CPU  %6.2f s wall  %s\n%!" name
          (Table.length t)
          (Sys.time () -. c0)
          (Unix.gettimeofday () -. t0)
          (memory_peak ());
        t
      in
      Printf.printf "extracting the routing graph of %s\n" dir;
      let vertices, edges =
        if drop then
          let explain =
            if explain then
              Some (fun name q -> Printf.printf "\n%s:\n%s" name (Q.explain q))
            else None
          in
          let r =
            Extract.run_compact ~stage ?explain ?heights
              ~drop:(fun p -> if Db.mem db p then Db.drop db p)
              (Extract.in_db db) base
          in
          (r.vertices, r.edges)
        else begin
          let r = Extract.run ~stage ?heights (Extract.in_db db) base in
          if explain then
            List.iter
              (fun (name, q) -> Printf.printf "\n%s:\n%s" name (Q.explain q))
              [
                ("ways", Extract.ways base);
                ("points", Extract.points base ~ways:r.ways);
                ("vertices", Extract.vertices ~ways:r.ways ~points:r.points);
                ( "edges",
                  Extract.edges ?heights ~ways:r.ways ~points:r.points
                    ~vertices:r.vertices () );
                ("restrictions", Extract.restrictions base ~edges:r.edges);
              ];
          (* routing/points (the way nodes with their cuts) only feeds the edges. *)
          if drop then drop_tables db [ Route_tables.Points.path ];
          (r.vertices, r.edges)
        end
      in
      Option.iter
        (fun file ->
          let c0 = Sys.time () in
          let s = Graph_file.write file ~vertices ~edges in
          Printf.printf
            "wrote %s: %d nodes, %d directed edges, total length %.1f km, %.2f \
             s CPU\n"
            file s.nodes s.arcs
            (float s.length_dm /. 1e4)
            (Sys.time () -. c0);
          List.iter
            (fun (p, k) -> Printf.printf "  %-8s %d directed edges open\n" p k)
            s.open_arcs)
        out)

let routing_graph_cmd =
  let out =
    Arg.(
      value
      & opt (some string) None
      & info [ "out" ] ~docv:"FILE.graph"
          ~doc:"Write the graph in the OSMGRAPH format of routing-rs.")
  in
  let explain =
    Arg.(
      value & flag
      & info [ "explain" ] ~doc:"Print the plans of the extraction queries.")
  in
  Cmd.v
    (Cmd.info "routing-graph"
       ~doc:
         "Extract the routing graph from the base tables into routing/ways, \
          routing/points, routing/vertices, routing/edges and \
          routing/restrictions; optionally export it.")
    Term.(
      const (fun () -> routing_graph)
      $ engine_options $ db_arg ~pos:0 $ out $ explain $ drop_opt
      $ Dem_args.term)

(* ---- assemble ---- *)

let parse_bbox s =
  match List.map String.trim (String.split_on_char ',' s) with
  | [ l; b; r; t ] -> (
      match
        ( float_of_string_opt l,
          float_of_string_opt b,
          float_of_string_opt r,
          float_of_string_opt t )
      with
      | Some l, Some b, Some r, Some t ->
          let scale x = int_of_float (Float.round (x *. 1e7)) in
          {
            Spatial_geom.Clip.xmin = scale l;
            ymin = scale b;
            xmax = scale r;
            ymax = scale t;
          }
      | _ ->
          failwith ("--bbox: expected LEFT,BOTTOM,RIGHT,TOP degrees, got " ^ s))
  | _ -> failwith ("--bbox: expected LEFT,BOTTOM,RIGHT,TOP degrees, got " ^ s)

let assemble dir explain row_group_size pbf bbox sea_cell drop resume =
  guard (fun () ->
      let open Osm_geometry in
      let db = Db.open_ dir in
      (* The sea rectangle: --bbox, or the header's bounding box of --pbf, or
         base/header (absent from databases loaded by older versions). *)
      let extract =
        match bbox with
        | Some spec -> Some (parse_bbox spec)
        | None -> (
            match pbf with
            | Some file ->
                Option.map
                  (fun (b : Osm_pbf.Header.bbox) ->
                    Coast.extract_of_header ~left:b.left ~bottom:b.bottom
                      ~right:b.right ~top:b.top)
                  (Osm_pbf.Reader.with_file file (fun r ->
                       (Osm_pbf.Reader.header r).bbox))
            | None when not (Db.mem db Osm_base.Header.path) ->
                Printf.printf
                  "no base/header table (database loaded by an older osmq): no \
                   sea polygons; load the file again, or give it with --pbf\n";
                None
            | None ->
                let r = Coast.extract_of_db db in
                if r = None then
                  print_endline
                    "the PBF header has no bounding box: no sea polygons";
                r)
      in
      let base = Assemble.base_of_db db in
      let total = ref 0. in
      let stage name f =
        let c0 = Sys.time () and t0 = Unix.gettimeofday () in
        Memory.track ();
        Memory.reset_peak ();
        let t = f () in
        let cpu = Sys.time () -. c0 in
        total := !total +. cpu;
        Printf.printf "  %-11s %8d rows  %6.2f s CPU  %6.2f s wall  %s\n%!" name
          (Table.length t) cpu
          (Unix.gettimeofday () -. t0)
          (memory_peak ());
        t
      in
      Printf.printf "assembling the geometry of %s\n" dir;
      (* --resume: the stages whose table is in the database (materialised whole: a
         table appears only once written) are not run again. *)
      let store ~path def q =
        if resume && Db.mem db path then begin
          Printf.printf "  %-11s kept (--resume)\n%!" path;
          Db.table db path ~def
        end
        else Assemble.in_db ?row_group_size db ~path def q
      in
      let areas_stats areas =
        let n = Table.length areas in
        let incomplete = ref 0 and diag = ref 0 and no_poly = ref 0 in
        Q.scan areas
        |> Q.select Feature_tables.Areas.[ complete; diagnostics; polygons ]
        |> Q.iter_batches (fun b ->
            let c_comp = Batch.column b Feature_tables.Areas.complete in
            let c_diag = Batch.column b Feature_tables.Areas.diagnostics in
            let c_poly = Batch.column b Feature_tables.Areas.polygons in
            let dc = Slice.String_codes.of_slice c_diag in
            let empty_code = Slice.String_codes.find_code dc "" in
            for i = 0 to Batch.length b - 1 do
              if not (Slice.get c_comp i) then incr incomplete;
              if
                (not (Slice.is_null c_diag i))
                && Slice.String_codes.code dc i <> empty_code
              then incr diag;
              if Slice.list_length c_poly i = 1 then incr no_poly
            done);
        (n, !incomplete, !diag, !no_poly)
      in
      let count q = List.length (Q.to_rows q) in
      let count_true t c = count (Q.scan t |> Q.filter c) in
      let saved_areas_stats = ref None in
      let saved_relations_stats = ref None in
      let eager_drop =
        if drop && (not explain) && not resume then
          Some
            (fun path ->
              if String.equal path Feature_tables.Areas.path && Db.mem db path
              then
                saved_areas_stats :=
                  Some
                    (areas_stats
                       (Db.table db path ~def:Feature_tables.Areas.def));
              if
                String.equal path Feature_tables.Relations.path
                && Db.mem db path
              then begin
                let rels = Db.table db path ~def:Feature_tables.Relations.def in
                saved_relations_stats :=
                  Some
                    ( Table.length rels,
                      count_true rels Feature_tables.Relations.old_style )
              end;
              if Db.mem db path then drop_tables db [ path ])
        else None
      in
      let r =
        let split_db = if resume then None else Some db in
        Assemble.run ~stage ?drop:eager_drop ?db:split_db ?extract ?sea_cell
          store base
      in
      Printf.printf "  total       %6.2f s CPU\n" !total;
      let rel_total, rel_old =
        match !saved_relations_stats with
        | Some s -> s
        | None ->
            ( Table.length r.relations,
              count_true r.relations Feature_tables.Relations.old_style )
      in
      Printf.printf
        "relations: %d multipolygon/boundary with way members, %d old-style \
         (tags lifted)\n"
        rel_total rel_old;
      Printf.printf "  %d members of type relation ignored (super-relations)\n"
        (count (Assemble.relation_members_ignored (Assemble.base_of_db db)));
      let a_total, a_incomplete, a_diag, a_no_poly =
        match !saved_areas_stats with
        | Some s -> s
        | None -> areas_stats r.areas
      in
      Printf.printf
        "relation areas: %d assembled, %d incomplete, %d with diagnostics, %d \
         without polygon\n"
        a_total a_incomplete a_diag a_no_poly;
      Printf.printf "absorbed member ways: %d; incomplete lines: %d\n"
        (Table.length r.absorbed)
        (count_true r.lines E.(not Feature_tables.Lines.complete));
      Printf.printf "coastlines: %d ways\n" (Table.length r.coastlines);
      Q.scan r.sea_assembly
      |> Q.iter_rows (fun row ->
          let module S = Feature_tables.Sea_assembly in
          let get e = Row.get row e in
          Printf.printf
            "sea: %d pieces (grid step %d); %d coastline ways, %d chains (%d \
             closed, %d outside), %d dangling ends; %d cells with coastline \
             (%d crossed), %d water cells filled; %d pieces in cells, %d \
             crossings, %d walk rings, %d rings inside cells (%d islands, %d \
             lakes), background %s; diagnostics [%s]\n"
            (Table.length r.sea) (get S.cell) (get S.ways) (get S.chains)
            (get S.closed_chains) (get S.outside_chains) (get S.dangling)
            (get S.cells) (get S.crossed_cells) (get S.filled) (get S.pieces)
            (get S.crossings) (get S.walk_rings) (get S.inner_rings)
            (get S.islands) (get S.lakes) (get S.background) (get S.diagnostics);
          List.iter (Printf.printf "  %s\n") (get S.messages));
      if explain then
        List.iter
          (fun (name, q) -> Printf.printf "\n%s:\n%s" name (Q.explain q))
          [
            ("way_endpoints", Assemble.way_endpoints base);
            ("way_shapes", Assemble.way_shapes base ~endpoints:r.way_endpoints);
            ("ways", Assemble.ways base ~shapes:r.way_shapes);
            ("relations", Assemble.relations base ~ways:r.ways);
            ("areas", Assemble.areas base ~shapes:r.way_shapes);
            ( "absorbed",
              Assemble.absorbed base ~ways:r.ways ~relations:r.relations
                ~areas:r.areas );
            ( "polygons",
              Assemble.polygons ~areas:r.areas ~shapes:r.way_shapes ~ways:r.ways
                ~relations:r.relations ~absorbed:r.absorbed );
            ( "lines",
              Assemble.lines ~ways:r.ways ~shapes:r.way_shapes
                ~absorbed:r.absorbed );
            ("coastlines", Assemble.coastlines ~ways:r.ways ~shapes:r.way_shapes);
            ("points", Assemble.points base);
          ];
      if drop then
        let remaining = List.filter (Db.mem db) Assemble.intermediate_paths in
        if remaining <> [] then drop_tables db remaining)

let assemble_cmd =
  let explain =
    Arg.(
      value & flag
      & info [ "explain" ] ~doc:"Print the plans of the assembly queries.")
  in
  let row_group_size =
    Arg.(
      value
      & opt (some int) None
      & info [ "row-group-size" ] ~docv:"N"
          ~doc:"Rows per row group of the feature tables (default 65536).")
  in
  let pbf =
    Arg.(
      value
      & opt (some file) None
      & info [ "pbf" ] ~docv:"FILE.osm.pbf"
          ~doc:
            "The PBF file whose header's bounding box is the rectangle of the \
             sea polygons (geometry/sea), instead of the header kept by load \
             in base/header (databases loaded by older versions have none, and \
             then get no sea without this option).")
  in
  let bbox =
    Arg.(
      value
      & opt (some string) None
      & info [ "bbox" ] ~docv:"L,B,R,T"
          ~doc:
            "Override the sea rectangle as LEFT,BOTTOM,RIGHT,TOP in degrees \
             (useful when a planet PBF omits a header bounding box, e.g. \
             -180,-85.0511,180,85.0511).")
  in
  let sea_cell =
    Arg.(
      value
      & opt (some int) None
      & info [ "sea-cell" ] ~docv:"UNITS"
          ~doc:
            "Grid step in 1e-7 degree units for geometry/sea (default 500000 = \
             0.05 deg; e.g. 5000000 = 0.5 deg for planet builds).")
  in
  Cmd.v
    (Cmd.info "assemble"
       ~doc:
         "Assemble the geometry from the base tables into geometry/points, \
          geometry/lines, geometry/polygons, geometry/coastlines, geometry/sea \
          (and intermediate stages under geometry/).")
    Term.(
      const (fun () -> assemble)
      $ engine_options $ db_arg ~pos:0 $ explain $ row_group_size $ pbf $ bbox
      $ sea_cell $ drop_opt $ resume_opt)

(* ---- render-pack ---- *)

let render_pack dir out explain =
  guard (fun () ->
      let open Osm_render in
      let db = Db.open_ dir in
      let tables = Build.tables_of_db db in
      let c0 = Sys.time () and t0 = Unix.gettimeofday () in
      let pack, s = Build.pack tables in
      let bytes = Map_format.Map_pack.to_bytes pack in
      Out_channel.with_open_bin out (fun oc ->
          Out_channel.output_bytes oc bytes);
      Printf.printf "wrote %s: %s, %.2f s CPU, %.2f s wall\n" out
        (human (Bytes.length bytes))
        (Sys.time () -. c0)
        (Unix.gettimeofday () -. t0);
      Printf.printf
        "  fill: %d vertices, %d triangles; lines: %d points, %d segments; %d \
         batches\n"
        s.fill_vertices s.triangles s.line_points s.segments s.batches;
      let spacing x =
        Int32.float_of_bits (Int32.succ (Int32.bits_of_float x)) -. x
      in
      Printf.printf
        "  farthest coordinate %.0f m from the origin: float32 spacing %.1f mm \
         there\n"
        s.farthest
        (1000. *. spacing s.farthest);
      Array.iteri
        (fun c n ->
          if n > 0 then Printf.printf "  %-16s %6d features\n" (Style.name c) n)
        s.features;
      if explain then
        List.iter
          (fun (name, q) -> Printf.printf "\n%s:\n%s" name (Q.explain q))
          [
            ("fills", Build.fills tables ~frame:pack.frame);
            ("strokes", Build.strokes tables ~frame:pack.frame);
          ])

let render_pack_cmd =
  let out =
    Arg.(
      required
      & opt (some string) None
      & info [ "out" ] ~docv:"FILE.pack"
          ~doc:"The map pack to write (see web/README.md).")
  in
  let explain =
    Arg.(
      value & flag
      & info [ "explain" ] ~doc:"Print the plans of the pack queries.")
  in
  Cmd.v
    (Cmd.info "render-pack"
       ~doc:
         "Build the map pack of the browser viewer (M6a) from the geometry \
          tables: style classes, triangulated areas, polylines, in one file.")
    Term.(
      const (fun () -> render_pack)
      $ engine_options $ db_arg ~pos:0 $ out $ explain)

let () =
  let info =
    Cmd.info "osmq" ~version ~doc:"Columnar OSM engine command line."
  in
  exit
    (Cmd.eval'
       (Cmd.group info
          ([
             version_cmd;
             load_cmd;
             tables_cmd;
             show_cmd;
             routing_graph_cmd;
             assemble_cmd;
             render_pack_cmd;
           ]
          @ Index_cmd.cmds @ Routing_pack_cmd.cmds @ Render_chunks_cmd.cmds
          @ Build_cmd.cmds)))
