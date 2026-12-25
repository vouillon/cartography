(* osmq map-extras: the search index and the metro lines, beside a chunked map. *)

open Cmdliner
open Engine

(* The optional files beside a map. *)
let sidecars = [ ".regions.json"; ".places.json"; ".transit.json" ]

let write db tables ~stem =
  let t0 = Unix.gettimeofday () in
  let places = stem ^ ".places.json" and transit = stem ^ ".transit.json" in
  let n_places = Osm_render.Places.write_json tables places in
  let n_lines = Osm_render.Transit.write_json db tables transit in
  let kb f =
    if Sys.file_exists f then float (Unix.stat f).st_size /. 1024. else 0.
  in
  Printf.printf
    "wrote %s (%d places, %.1f kB) and %s (%d lines, %.1f kB): %.2f s\n" places
    n_places (kb places) transit n_lines (kb transit)
    (Unix.gettimeofday () -. t0)

let run dir out name memory_budget domains =
  try
    Option.iter Config.set_domains domains;
    Option.iter
      (fun m ->
        match Config.parse_size m with
        | Some b -> Config.set_memory_budget (Some b)
        | None -> failwith ("invalid --memory " ^ m))
      memory_budget;
    let db = Db.open_ dir in
    let name =
      match name with
      | Some n -> n
      | None -> Filename.remove_extension (Filename.basename dir)
    in
    write db (Osm_render.Build.tables_of_db db) ~stem:(Filename.concat out name);
    0
  with
  | Storage_error msg
  | Query_error msg
  | Failure msg
  | Invalid_argument msg
  | Sys_error msg
  ->
    prerr_endline ("osmq: " ^ msg);
    1

let cmd =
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
  Cmd.v
    (Cmd.info "map-extras"
       ~doc:
         "Write the files of the browser viewer beside a chunked map that do \
          not depend on its chunks: NAME.places.json (the places to search \
          for) and NAME.transit.json (metro and tram lines). render-chunks \
          writes them too; this adds them to a map already built.")
    Term.(
      const run
      $ Arg.(
          required
          & pos 0 (some string) None
          & info [] ~docv:"DB_DIR" ~doc:"Database directory.")
      $ Arg.(
          required
          & opt (some string) None
          & info [ "out" ] ~docv:"DIR" ~doc:"Output directory.")
      $ Arg.(
          value
          & opt (some string) None
          & info [ "name" ] ~docv:"NAME"
              ~doc:"Name of the map (default: the database's).")
      $ memory $ domains)
