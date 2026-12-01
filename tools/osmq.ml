open Cmdliner

let version = "0.0.0"

let version_cmd =
  let run () = print_endline version in
  Cmd.v (Cmd.info "version" ~doc:"Print the version.") Term.(const run $ const ())

let () =
  let info = Cmd.info "osmq" ~version ~doc:"Columnar OSM engine command line." in
  exit (Cmd.eval (Cmd.group info [ version_cmd ]))
