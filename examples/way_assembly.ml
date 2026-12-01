(* Way assembly restricted to highways: the first sketch of PLAN.md §4.1.

   way_assembly.exe               on a small synthetic dataset, in memory
   way_assembly.exe FILE.osm.pbf  loads FILE into a temporary database, runs on it
   way_assembly.exe DB_DIR        on a database loaded by `osmq load`

   The query section is the same in all cases: only the tables behind the
   Osm_base descriptors change. *)

open Engine

(* The tables the query uses: Osm_base descriptors, bound to data. *)
module type BASE = sig
  module Nodes : sig
    include module type of Osm_base.Nodes

    val table : Table.t
  end

  module Way_tags : sig
    include module type of Osm_base.Way_tags

    val table : Table.t
  end

  module Way_nodes : sig
    include module type of Osm_base.Way_nodes

    val table : Table.t
  end
end

(* ---- Synthetic base tables, in memory ---- *)

module Synthetic : BASE = struct
  (* Coordinates in 1e-7 degree, around Monaco. Node [k] sits on a grid. *)
  let node_ids = List.init 16 (fun k -> k + 1)
  let lon_of k = 74_200_000 + (k mod 4 * 2_000)
  let lat_of k = 437_300_000 + (k / 4 * 2_000)

  (* way id, tags, node list *)
  let ways =
    [
      (10, [ ("highway", "residential"); ("name", "Rue Grimaldi") ], [ 1; 2; 3; 4 ]);
      (11, [ ("building", "yes") ], [ 5; 6; 10; 9; 5 ]);
      (12, [ ("highway", "primary"); ("oneway", "yes") ], [ 4; 8; 12; 16 ]);
      (13, [ ("highway", "footway") ], [ 13; 14; 15 ]);
      (14, [ ("waterway", "stream") ], [ 7; 11 ]);
      (15, [ ("highway", "service"); ("name", "Impasse") ], [ 15; 11; 7; 3 ]);
    ]

  module Nodes = struct
    include Osm_base.Nodes

    let table =
      Table.build def ~sorted_by:[ id ] ~unique:[ id ]
        [
          Table.values id node_ids;
          Table.values lon (List.map lon_of node_ids);
          Table.values lat (List.map lat_of node_ids);
        ]
  end

  module Way_tags = struct
    include Osm_base.Way_tags

    let rows =
      List.concat_map
        (fun (w, tags, _) -> List.sort compare tags |> List.map (fun (k, v) -> (w, k, v)))
        ways

    let table =
      Table.build def ~sorted_by:[ way; key ] ~unique:[ way; key ]
        [
          Table.values way (List.map (fun (w, _, _) -> w) rows);
          Table.values key (List.map (fun (_, k, _) -> k) rows);
          Table.values value (List.map (fun (_, _, v) -> v) rows);
        ]
  end

  module Way_nodes = struct
    include Osm_base.Way_nodes

    let rows =
      List.concat_map (fun (w, _, nodes) -> List.mapi (fun s n -> (w, s, n)) nodes) ways

    let table =
      Table.build def ~sorted_by:[ way; seq ] ~unique:[ way; seq ]
        [
          Table.values way (List.map (fun (w, _, _) -> w) rows);
          Table.values seq (List.map (fun (_, s, _) -> s) rows);
          Table.values node (List.map (fun (_, _, n) -> n) rows);
        ]
  end
end

(* ---- Or the base tables of a database ---- *)

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let stored db : (module BASE) =
  let module T = (val Osm_base.tables db) in
  (module T)

let base : (module BASE) =
  match Sys.argv with
  | [| _ |] -> (module Synthetic)
  | [| _; file |] when Filename.check_suffix file ".pbf" ->
      let dir = Filename.temp_file "way_assembly" ".db" in
      Sys.remove dir;
      at_exit (fun () -> remove dir);
      let db = Db.create dir in
      let t0 = Unix.gettimeofday () in
      let s = Osm_base.load db file in
      Printf.printf "loaded %s: %d nodes, %d ways, %d way nodes in %.2f s\n\n" file s.nodes
        s.ways s.way_nodes
        (Unix.gettimeofday () -. t0);
      stored db
  | [| _; dir |] -> stored (Db.open_ dir)
  | _ ->
      prerr_endline "usage: way_assembly.exe [FILE.osm.pbf | DB_DIR]";
      exit 2

module Osm_base = (val base)

open Osm_base

(* ---- Expressions used below ---- *)

let list_mid_range l = E.((list_min l + list_max l) / int 2)
let hilbert = Spatial.Hilbert.expr

(* ---- The query ---- *)

let highways =
  Q.scan Way_tags.table
  |> Q.filter E.(Way_tags.key = string "highway")
  |> Q.select [ Way_tags.way; Way_tags.value |> as_ "category" ]

let highway_nodes =
  Q.scan Way_nodes.table
  |> Q.semi_join ~on:[ Way_nodes.way, Way_tags.way ] highways

let located =
  highway_nodes
  |> Q.join ~on:[ Way_nodes.node, Nodes.id ] (Q.scan Nodes.table)
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]

let ways =
  located
  |> Q.group_by [ Way_nodes.way ]
       [ Agg.list Nodes.lon |> as_ "lons"; Agg.list Nodes.lat |> as_ "lats"
       ; Agg.first Way_nodes.node |> as_ "first_node"
       ; Agg.last  Way_nodes.node |> as_ "last_node" ]
  |> Q.with_column "hilbert"
       E.(hilbert (list_mid_range (col "lons")) (list_mid_range (col "lats")))

let () =
  let result = ways |> Q.order_by [ col "hilbert" ] in
  print_string (Q.explain result);
  print_newline ();
  let t0 = Unix.gettimeofday () and c0 = Sys.time () in
  let table = Q.to_table result in
  let wall = Unix.gettimeofday () -. t0 and cpu = Sys.time () -. c0 in
  print_string (Table.to_string ~max_rows:5 table);
  if Array.length Sys.argv > 1 then
    Printf.printf "\n%d ways in %.2f s (%.2f s CPU)\n" (Table.length table) wall cpu
