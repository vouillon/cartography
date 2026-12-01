(* Way assembly restricted to highways: the first sketch of PLAN.md §4.1,
   run on a small synthetic dataset. *)

open Engine

(* ---- Synthetic base tables, standing in for Osm.Base ---- *)

module Osm_base = struct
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
    let def = Table.define "nodes"
    let id = Table.int def "id"
    let lon = Table.int def "lon"
    let lat = Table.int def "lat"

    let table =
      Table.build def ~sorted_by:[ id ] ~unique:[ id ]
        [
          Table.values id node_ids;
          Table.values lon (List.map lon_of node_ids);
          Table.values lat (List.map lat_of node_ids);
        ]
  end

  module Way_tags = struct
    let def = Table.define "way_tags"
    let way = Table.int def "way"
    let key = Table.string def "key"
    let value = Table.string def "value"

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
    let def = Table.define "way_nodes"
    let way = Table.int def "way"
    let seq = Table.int def "seq"
    let node = Table.int def "node"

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
  print_string (Table.to_string (Q.to_table result))
