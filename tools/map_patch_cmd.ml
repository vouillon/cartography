(* osmq map-patch: the patches of the chunks of a map, or of a routing cell pack, that a
   client holding the build before lacks (Osm_render.Map_patch, Route_patch), which the
   browser fetches instead of the whole chunks when it updates a downloaded region, and the
   list of the steps from the builds before that one, for the clients that hold them
   (web/README.md, "Offline"). *)

open Cmdliner
module Patch = Osm_render.Patch_build
module Map = Osm_render.Map_patch
module Route = Osm_render.Route_patch
module Chain = Map_format.Patch_chain

let print old_file new_file (r : Patch.result) =
  Printf.printf "%s -> %s: %s%s, %s (%d bytes)\n" old_file new_file
    r.patches_file
    (if r.parts = 1 then "" else Printf.sprintf " in %d parts" r.parts)
    r.index_file r.index_bytes;
  if r.aside_parts > 0 then
    Printf.printf "patches aside: %s%s\n" r.aside_file
      (if r.aside_parts = 1 then ""
       else Printf.sprintf " in %d parts" r.aside_parts);
  Printf.printf "%-12s %8s %12s %12s %7s %8s %12s   %s\n" "changed" "patches"
    "whole" "patches" "" "aside" "" "without a patch";
  List.iter
    (fun (name, (c : Patch.counts)) ->
      Printf.printf "%-12s %8d %12d %12d %6.2f%% %8d %12d   %d, %d bytes\n" name
        c.patches c.whole_bytes c.patch_bytes
        (100. *. float c.patch_bytes /. float (max 1 c.whole_bytes))
        c.aside c.aside_bytes c.left c.left_bytes)
    (r.counts @ [ ("all", Patch.total r) ]);
  List.iter (fun (why, n) -> Printf.printf "  %s: %d\n" why n) r.reasons;
  Printf.printf "%s: %d step%s\n" r.chain_file r.steps
    (if r.steps = 1 then "" else "s")

(* The manifest of a routing cell pack, by its first bytes. *)
let is_routing file =
  let magic = Map_format.Route_pack.cells_magic in
  In_channel.with_open_bin file (fun ic ->
      match In_channel.really_input_string ic (String.length magic) with
      | Some s -> String.equal s magic
      | None -> false)

(* What a kind of build gives here. *)
type 'a kind = {
  read : string -> 'a;
  identity : 'a -> string;
  chain_file : 'a -> dir:string -> string;
  write : steps:Chain.step list -> old:'a -> 'a -> Patch.result;
}

(* The steps to the old build. *)
let steps_to file ~identity ~given =
  if (not given) && not (Sys.file_exists file) then begin
    Printf.printf
      "no %s: the chain begins here, clients that hold a version before this \
       one will fetch whole chunks\n"
      file;
    []
  end
  else
    let steps =
      Chain.read (In_channel.with_open_bin file In_channel.input_all)
    in
    if
      not
        (List.exists
           (fun (s : Chain.step) -> String.equal s.new_identity identity)
           steps)
    then failwith (file ^ ": not the chain of the old version");
    steps

let run ~dir ~chain old_file new_file k =
  let old = k.read old_file and map = k.read new_file in
  let steps =
    steps_to
      (Option.value chain
         ~default:(k.chain_file old ~dir:(Filename.dirname old_file)))
      ~identity:(k.identity old) ~given:(Option.is_some chain)
  in
  if String.equal (k.identity old) (k.identity map) then begin
    (* Its patches are published; its name may be another one. *)
    Printf.printf "%s and %s are the same: no patches\n" old_file new_file;
    if not (List.is_empty steps) then
      Out_channel.with_open_bin (k.chain_file map ~dir) (fun oc ->
          Out_channel.output_string oc (Chain.to_string steps))
  end
  else print old_file new_file (k.write ~steps ~old map)

let map_patch old_file new_file out chain max_mb max_bytes domains =
  try
    Engine_pool.Pool.set_domains domains;
    let dir = Option.value ~default:(Filename.dirname new_file) out in
    let max_bytes = Option.value ~default:(max_mb * 1024 * 1024) max_bytes in
    if is_routing new_file then
      run ~dir ~chain old_file new_file
        {
          read = Route.read_pack;
          identity = Route.identity;
          chain_file = Route.chain_file;
          write =
            (fun ~steps ~old p -> Route.write ~max_bytes ~steps ~old p ~dir);
        }
    else
      run ~dir ~chain old_file new_file
        {
          read = Map.read_map;
          identity = Map.identity;
          chain_file = Map.chain_file;
          write = (fun ~steps ~old m -> Map.write ~max_bytes ~steps ~old m ~dir);
        };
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
  let map n docv doc =
    Arg.(required & pos n (some file) None & info [] ~docv ~doc)
  in
  let old_file =
    map 0 "OLD"
      "The version published before, $(b,NAME.map), or a routing cell pack, \
       $(b,NAME.rcells). The very manifest that is published (after $(b,osmq \
       map-split), $(b,cch cell-split)), its other files next to it, among \
       them NAME.OLD.patchchain, written by this command for that version."
  in
  let new_file = map 1 "NEW" "The version to publish, in the same way." in
  let chain =
    Arg.(
      value
      & opt (some file) None
      & info [ "chain" ] ~docv:"FILE"
          ~doc:
            "The NAME.OLD.patchchain of the version before, if it is not next \
             to its manifest. By default, without it, the chain begins with \
             these patches.")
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
         "Write the patches that take a client from the version of a chunked \
          map published before, or of its routing cell pack, to the next one, \
          fetched instead of the chunks that changed when a downloaded region \
          is updated: NAME.OLD.patches, NAME.OLD.aside.patches (for the edges \
          of regions) and their index NAME.OLD.patchidx, NAME being that of \
          the new map's data and OLD the identity of the old manifest (for \
          routing, whose files may keep their name, NAME.NEW.OLD.patches, NEW \
          being the identity of the new manifest). Clients of older versions \
          apply the patches of each release in turn: NAME.NEW.patchchain lists \
          them, made from that of the old version. So only the last version \
          published is to be kept, and the files of patches stay on the \
          server. Each patch is checked by applying it. A chunk whose patch is \
          not at least a quarter smaller has none.")
    Term.(
      const map_patch $ old_file $ new_file $ out $ chain $ max_mb $ max_bytes
      $ domains)
