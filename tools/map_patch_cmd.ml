(* osmq map-patch: the patches of the chunks of a map that a client holding an older
   build of it lacks (Osm_render.Map_patch), which the browser fetches instead of the
   whole chunks when it updates a downloaded region (web/README.md, "Offline"). *)

open Cmdliner
module Patch = Osm_render.Map_patch

let print old_file new_file (r : Patch.result) =
  Printf.printf "%s -> %s: %s, %s (%d bytes)\n" old_file new_file r.patches_file
    r.index_file r.index_bytes;
  Printf.printf "%-12s %8s %12s %12s %7s   %s\n" "changed" "patches" "whole"
    "patches" "" "without a patch";
  List.iter
    (fun (name, (c : Patch.counts)) ->
      Printf.printf "%-12s %8d %12d %12d %6.2f%%   %d, %d bytes\n" name
        c.patches c.whole_bytes c.patch_bytes
        (100. *. float c.patch_bytes /. float (max 1 c.whole_bytes))
        c.left c.left_bytes)
    [
      ("geometry", r.geometry);
      ("labels", r.labels);
      ("index pages", r.pages);
      ("all", Patch.total r);
    ];
  List.iter (fun (why, n) -> Printf.printf "  %s: %d\n" why n) r.reasons

let map_patch files out domains =
  try
    match List.rev files with
    | [] | [ _ ] -> failwith "give at least two maps, the new one last"
    | last :: olds ->
        Engine_pool.Pool.set_domains domains;
        let map = Patch.read_map last in
        let dir = Option.value ~default:(Filename.dirname last) out in
        List.iter
          (fun file ->
            print file last (Patch.write ~old:(Patch.read_map file) map ~dir))
          (List.rev olds);
        0
  with
  | Map_format.Container.Format_error msg
  | Sys_error msg
  | Failure msg
  | Invalid_argument msg
  ->
    prerr_endline ("osmq: " ^ msg);
    1

let cmd =
  let files =
    Arg.(
      non_empty & pos_all file []
      & info [] ~docv:"OLD.map ... NEW.map"
          ~doc:
            "The maps clients hold, then the one to update to: the very \
             manifests that are published (after $(b,osmq map-split)), their \
             other files next to them.")
  in
  let out =
    Arg.(
      value
      & opt (some dir) None
      & info [ "out" ] ~docv:"DIR"
          ~doc:"Where to write (default: next to the new map).")
  in
  let domains =
    Arg.(
      value & opt int 4
      & info [ "domains" ] ~docv:"N"
          ~doc:"Domains to use (the files do not depend on it).")
  in
  Cmd.v
    (Cmd.info "map-patch"
       ~doc:
         "Write the patches that take a client from an older build of a \
          chunked map to a new one, fetched instead of the chunks that changed \
          when a downloaded region is updated: for each old map, \
          NAME.OLD.patches and its index NAME.OLD.patchidx, NAME being that of \
          the new map's data and OLD the identity of the old manifest. Each \
          patch is checked by applying it. A chunk whose patch is not at least \
          a quarter smaller has none.")
    Term.(const map_patch $ files $ out $ domains)
