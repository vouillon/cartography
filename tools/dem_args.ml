(* The terrain packs that give the slopes: --dem, of routing-graph, routing-pack and
   build-all. *)

open Cmdliner

let packs =
  Arg.(
    value & opt_all string []
    & info [ "dem" ] ~docv:"FILE.dempack"
        ~doc:
          "Take the slopes into account in the times by bicycle and on foot, \
           with the heights of this terrain pack (see web/README.md). \
           Repeatable: the first pack that has a tile gives it. Where there is \
           none, the ground counts as flat. Default: flat everywhere.")

let tool =
  Arg.(
    value
    & opt (some string) None
    & info [ "dem-tool" ] ~docv:"BINARY"
        ~doc:
          "The filter of dem-rs that decodes the terrain (default: \
           \\$OSM_NG_DEM, else dem-rs/target/release/dem, else dem from the \
           PATH).")

let term = Term.(const (fun packs tool -> (packs, tool)) $ packs $ tool)

(* [f] with the heights for {!Osm_routing.Extract}, if there are packs. *)
let with_heights (packs, tool) f =
  if packs = [] then f None
  else
    let open Osm_routing in
    let dem = Dem.open_packs ?tool packs in
    Fun.protect
      ~finally:(fun () -> Dem.close dem)
      (fun () ->
        let r = f (Some (fun () -> Dem.reader dem)) in
        Printf.printf "  slopes: %d tiles of terrain decoded\n%!"
          (Dem.decoded dem);
        r)
