(* osmq map-patch: the patches of the chunks of a map, or of a routing cell pack, that a
   client holding an older build of it lacks (Osm_render.Map_patch, Route_patch), which
   the browser fetches instead of the whole chunks when it updates a downloaded region
   (web/README.md, "Offline"). *)

open Cmdliner
module Patch = Osm_render.Patch_build
module Map = Osm_render.Map_patch
module Route = Osm_render.Route_patch

let print old_file new_file (r : Patch.result) =
  Printf.printf "%s -> %s: %s%s, %s (%d bytes)\n" old_file new_file
    r.patches_file
    (if r.parts = 1 then "" else Printf.sprintf " in %d parts" r.parts)
    r.index_file r.index_bytes;
  Printf.printf "%-12s %8s %12s %12s %7s   %s\n" "changed" "patches" "whole"
    "patches" "" "without a patch";
  List.iter
    (fun (name, (c : Patch.counts)) ->
      Printf.printf "%-12s %8d %12d %12d %6.2f%%   %d, %d bytes\n" name
        c.patches c.whole_bytes c.patch_bytes
        (100. *. float c.patch_bytes /. float (max 1 c.whole_bytes))
        c.left c.left_bytes)
    (r.counts @ [ ("all", Patch.total r) ]);
  List.iter (fun (why, n) -> Printf.printf "  %s: %d\n" why n) r.reasons

(* The manifest of a routing cell pack, by its first bytes. *)
let is_routing file =
  let magic = Map_format.Route_pack.cells_magic in
  In_channel.with_open_bin file (fun ic ->
      match In_channel.really_input_string ic (String.length magic) with
      | Some s -> String.equal s magic
      | None -> false)

let map_patch files out max_mb max_bytes domains =
  try
    match List.rev files with
    | [] | [ _ ] -> failwith "give at least two maps, the new one last"
    | last :: olds ->
        Engine_pool.Pool.set_domains domains;
        let dir = Option.value ~default:(Filename.dirname last) out in
        let max_bytes =
          match max_bytes with Some b -> b | None -> max_mb * 1024 * 1024
        in
        let write =
          if is_routing last then
            let pack = Route.read_pack last in
            fun file ->
              Route.write ~max_bytes ~old:(Route.read_pack file) pack ~dir
          else
            let map = Map.read_map last in
            fun file -> Map.write ~max_bytes ~old:(Map.read_map file) map ~dir
        in
        List.iter (fun file -> print file last (write file)) (List.rev olds);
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
      & info [] ~docv:"OLD ... NEW"
          ~doc:
            "The maps clients hold, then the one to update to, $(b,NAME.map); \
             or routing cell packs, $(b,NAME.rcells). The very manifests that \
             are published (after $(b,osmq map-split), $(b,cch cell-split)), \
             their other files next to them.")
  in
  let out =
    Arg.(
      value
      & opt (some dir) None
      & info [ "out" ] ~docv:"DIR"
          ~doc:"Where to write (default: next to the new manifest).")
  in
  let max_mb =
    Arg.(
      value & opt int 480
      & info [ "max-mb" ] ~docv:"MIB"
          ~doc:
            "Largest file of patches, in MiB: beyond it they are cut into \
             NAME.OLD.patches, NAME.OLD.001.patches, ...")
  in
  let max_bytes =
    Arg.(
      value
      & opt (some int) None
      & info [ "max-bytes" ] ~docv:"BYTES"
          ~doc:"The same in bytes (overrides $(b,--max-mb)).")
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
          chunked map, or of its routing cell pack, to a new one, fetched \
          instead of the chunks that changed when a downloaded region is \
          updated: for each old map, NAME.OLD.patches and its index \
          NAME.OLD.patchidx, NAME being that of the new map's data and OLD the \
          identity of the old manifest (for routing, whose files keep their \
          name, NAME.NEW.OLD.patches, NEW being the identity of the new \
          manifest). Each patch is checked by applying it. A chunk whose patch \
          is not at least a quarter smaller has none.")
    Term.(const map_patch $ files $ out $ max_mb $ max_bytes $ domains)
