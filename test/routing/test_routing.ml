(* The routing graph extraction (engine queries, Osm_routing.Extract) against
   Routing_reference, a naive implementation of the same rules written
   independently over plain lists and Hashtbls:
   - profiles: on random tag sets;
   - graphs: on named synthetic cases, on random synthetic graphs, and on
     the PBF files given on the command line (skipped when absent). *)

open Engine
open Osm_routing
module Ref = Routing_reference
module G = QCheck.Gen

(* ---- Comparable forms of a graph ---- *)

type edge =
  int * int * int * int * (int option * int option) list * (int * int) list
(* way, source node, target node, length, costs per metric, shape *)

type graph = { vertices : (int * int * int * int) list; edges : edge list }
(* (dense id, node, lon, lat) in id order; edges sorted *)

(* The reference has no ids: number its vertices in Hilbert order. *)
let of_reference (g : Ref.graph) =
  let vertices =
    List.sort compare
      (List.map
         (fun (n, lon, lat) ->
           (Spatial.Hilbert.of_lon_lat lon lat, n, lon, lat))
         g.vertices)
    |> List.mapi (fun i (_, n, lon, lat) -> (i, n, lon, lat))
  in
  let edges =
    List.map
      (fun (e : Ref.edge) ->
        (e.way, e.source, e.target, e.length_dm, Array.to_list e.times, e.shape))
      g.edges
  in
  { vertices; edges = List.sort compare edges }

let of_tables ~vertices ~edges =
  let open Route_tables in
  let vs = ref [] and es = ref [] in
  Q.scan vertices
  |> Q.iter_rows (fun r ->
      vs :=
        Vertices.(Row.get r vertex, Row.get r node, Row.get r lon, Row.get r lat)
        :: !vs);
  let node_of = Hashtbl.create 1024 in
  List.iter (fun (v, n, _, _) -> Hashtbl.replace node_of v n) !vs;
  Q.scan edges
  |> Q.iter_rows (fun r ->
      let cost m d = Row.get_opt r (Edges.cost m d) in
      let s = Row.get r Edges.source and t = Row.get r Edges.target in
      let sn = Row.get r Edges.source_node
      and tn = Row.get r Edges.target_node in
      if Hashtbl.find node_of s <> sn || Hashtbl.find node_of t <> tn then
        failwith "edge vertex ids do not match their node ids";
      es :=
        ( Row.get r Edges.way,
          sn,
          tn,
          Row.get r Edges.length_dm,
          List.map (fun m -> (cost m Forward, cost m Backward)) Profile.metrics,
          List.combine (Row.get r Edges.lons) (Row.get r Edges.lats) )
        :: !es);
  { vertices = List.sort compare !vs; edges = List.sort compare !es }

let show_opt = function Some x -> string_of_int x | None -> "-"

let show_edge ((w, s, t, l, times, shape) : edge) =
  Printf.sprintf "way %d %d->%d %ddm [%s] (%d points)" w s t l
    (String.concat " "
       (List.map (fun (f, b) -> show_opt f ^ "/" ^ show_opt b) times))
    (List.length shape)

(* The first differences between two sorted lists. *)
let diff show a b =
  let rec go acc n a b =
    if n = 0 then acc
    else
      match (a, b) with
      | [], [] -> acc
      | x :: a', [] -> go (("only expected: " ^ show x) :: acc) (n - 1) a' []
      | [], y :: b' -> go (("only extracted: " ^ show y) :: acc) (n - 1) [] b'
      | x :: a', y :: b' ->
          let c = compare x y in
          if c = 0 then go acc n a' b'
          else if c < 0 then
            go (("only expected: " ^ show x) :: acc) (n - 1) a' b
          else go (("only extracted: " ^ show y) :: acc) (n - 1) a b'
  in
  List.rev (go [] 10 a b)

let compare_graphs ~name expected actual =
  let dv =
    diff
      (fun (i, n, x, y) ->
        Printf.sprintf "vertex %d = node %d (%d, %d)" i n x y)
      expected.vertices actual.vertices
  and de = diff show_edge expected.edges actual.edges in
  if dv = [] && de = [] then Ok ()
  else Error (String.concat "\n" ((name ^ ": graphs differ") :: (dv @ de)))

(* The restrictions of a table, their edges as the reference names them. *)
let restrictions_of_tables ~edges ~restrictions =
  let open Route_tables in
  let shapes = Hashtbl.create 1024 in
  Q.scan edges
  |> Q.iter_rows (fun r ->
      Hashtbl.replace shapes
        (Row.get r Edges.way, Row.get r Edges.piece)
        (List.combine (Row.get r Edges.lons) (Row.get r Edges.lats)));
  let all = ref [] in
  Q.scan restrictions
  |> Q.iter_rows (fun r ->
      let turn =
        List.map2
          (fun (way, piece) reversed ->
            let shape = Hashtbl.find shapes (way, piece) in
            (way, if reversed = 1 then List.rev shape else shape))
          (List.combine
             (Row.get r Restrictions.ways)
             (Row.get r Restrictions.pieces))
          (Row.get r Restrictions.reversed)
      in
      all :=
        {
          Ref.relation = Row.get r Restrictions.relation;
          only = Row.get r Restrictions.only;
          turn;
        }
        :: !all);
  List.sort compare !all

let show_restriction (r : Ref.restriction) =
  Printf.sprintf "relation %d %s %s" r.relation
    (if r.only then "only" else "no")
    (String.concat " "
       (List.map
          (fun (way, shape) ->
            let x, y = List.hd shape in
            Printf.sprintf "way %d from (%d, %d)" way x y)
          r.turn))

let compare_restrictions ~name expected actual =
  match diff show_restriction expected actual with
  | [] -> Ok ()
  | d -> Error (String.concat "\n" ((name ^ ": restrictions differ") :: d))

(* ---- Base tables in memory from elements ---- *)

let base_of_elements ?(relations = []) ~(nodes : Ref.node list)
    ~(ways : Ref.way list) () : Extract.base =
  let open Osm_base in
  let nodes = List.sort (fun (a : Ref.node) b -> compare a.id b.id) nodes in
  let ways = List.sort (fun (a : Ref.way) b -> compare a.wid b.wid) ways in
  let node_tags =
    List.concat_map
      (fun (n : Ref.node) -> List.map (fun (k, v) -> (n.id, k, v)) n.tags)
      nodes
    |> List.sort compare
  in
  let way_tags =
    List.concat_map
      (fun (w : Ref.way) -> List.map (fun (k, v) -> (w.wid, k, v)) w.wtags)
      ways
    |> List.sort compare
  in
  let way_nodes =
    List.concat_map
      (fun (w : Ref.way) -> List.mapi (fun i n -> (w.wid, i, n)) w.refs)
      ways
  in
  (* A relation of signed ways, one of others, and one of a way that is not there. *)
  let members =
    List.mapi
      (fun i (w : Ref.way) ->
        ((if w.signed then 1 else 2), i, w.wid, "way", ""))
      ways
    @ [ (3, 0, 1_000_000, "way", "") ]
    @ List.concat_map
        (fun (r : Ref.relation) ->
          List.mapi
            (fun i (kind, id, role) -> (r.rid, i, id, kind, role))
            r.members)
        relations
    |> List.sort compare
  and rel_tags =
    [
      (1, "network", "lcn");
      (1, "route", "bicycle");
      (2, "route", "hiking");
      (3, "route", "bicycle");
    ]
    @ List.concat_map
        (fun (r : Ref.relation) ->
          List.map (fun (k, v) -> (r.rid, k, v)) r.rtags)
        relations
    |> List.sort compare
  in
  let first (a, _, _) = a and second (_, b, _) = b and third (_, _, c) = c in
  {
    nodes =
      Nodes.(
        Table.build def ~sorted_by:[ id ] ~unique:[ id ]
          [
            Table.values id (List.map (fun (n : Ref.node) -> n.id) nodes);
            Table.values lon (List.map (fun (n : Ref.node) -> n.lon) nodes);
            Table.values lat (List.map (fun (n : Ref.node) -> n.lat) nodes);
          ]);
    node_tags =
      Node_tags.(
        Table.build def ~sorted_by:[ node; key ]
          [
            Table.values node (List.map first node_tags);
            Table.values key (List.map second node_tags);
            Table.values value (List.map third node_tags);
          ]);
    way_tags =
      Way_tags.(
        Table.build def ~sorted_by:[ way; key ]
          [
            Table.values way (List.map first way_tags);
            Table.values key (List.map second way_tags);
            Table.values value (List.map third way_tags);
          ]);
    way_nodes =
      Way_nodes.(
        Table.build def ~sorted_by:[ way; seq ] ~unique:[ way; seq ]
          [
            Table.values way (List.map first way_nodes);
            Table.values seq (List.map second way_nodes);
            Table.values node (List.map third way_nodes);
          ]);
    rel_tags =
      Rel_tags.(
        Table.build def ~sorted_by:[ rel; key ]
          [
            Table.values rel (List.map first rel_tags);
            Table.values key (List.map second rel_tags);
            Table.values value (List.map third rel_tags);
          ]);
    rel_members =
      Rel_members.(
        Table.build def ~sorted_by:[ rel; seq ] ~unique:[ rel; seq ]
          [
            Table.values rel (List.map (fun (r, _, _, _, _) -> r) members);
            Table.values seq (List.map (fun (_, i, _, _, _) -> i) members);
            Table.values member_type
              (List.map (fun (_, _, _, kind, _) -> kind) members);
            Table.values member (List.map (fun (_, _, id, _, _) -> id) members);
            Table.values role (List.map (fun (_, _, _, _, r) -> r) members);
          ]);
  }

let extract_tables ~nodes ~ways =
  Extract.run Extract.in_memory (base_of_elements ~nodes ~ways ())

let extract_elements ?height ~nodes ~ways () =
  let heights = Option.map (fun h () -> h) height in
  let base = base_of_elements ~nodes ~ways () in
  let r = Extract.run ?heights Extract.in_memory base in
  let g = of_tables ~vertices:r.vertices ~edges:r.edges in
  let rc = Extract.run_compact ?heights Extract.in_memory base in
  let gc = of_tables ~vertices:rc.vertices ~edges:rc.edges in
  (match compare_graphs ~name:"run_compact vs run" g gc with
  | Ok () -> ()
  | Error msg -> failwith msg);
  g

(* ---- The exported file, read back ---- *)

let inf = 0xFFFF_FFFF

(* Sections of an OSMGRAPH file, as int arrays. *)
let read_graph file =
  let b = In_channel.with_open_bin file In_channel.input_all in
  if String.sub b 0 8 <> "OSMGRAPH" then failwith "bad magic";
  let u32 at = Int32.to_int (String.get_int32_le b at) land 0xFFFF_FFFF in
  let count = u32 12 in
  List.init count (fun k ->
      let e = 32 + (48 * k) in
      let name =
        let raw = String.sub b e 24 in
        match String.index_opt raw '\000' with
        | Some i -> String.sub raw 0 i
        | None -> raw
      in
      let signed = u32 (e + 24) = 5 in
      let off = Int64.to_int (String.get_int64_le b (e + 32))
      and n = Int64.to_int (String.get_int64_le b (e + 40)) in
      ( name,
        Array.init n (fun i ->
            let x = u32 (off + (4 * i)) in
            if signed && x >= 0x8000_0000 then x - 0x1_0000_0000 else x) ))

(* Arcs (tail node, head node, length, weight per profile) of the file, and
   the same derived from the reference graph: an edge gives an arc in each
   direction open to some profile. Dense ids are those of the reference
   (already checked equal to the extraction's). *)
let check_export ~name (reference : Ref.graph) ~vertices ~edges =
  let file = Filename.temp_file "test_routing" ".graph" in
  Fun.protect
    ~finally:(fun () -> Sys.remove file)
    (fun () ->
      ignore (Graph_file.write file ~vertices ~edges : Graph_file.stats);
      (* Verify striped out-of-core CSR writer matches in-memory byte-for-byte. *)
      let striped_file = Filename.temp_file "test_routing_striped" ".graph" in
      let ae_mem_file = Filename.temp_file "test_routing_ae_mem" ".bin" in
      let ae_str_file = Filename.temp_file "test_routing_ae_str" ".bin" in
      Fun.protect
        ~finally:(fun () ->
          List.iter
            (fun f -> try Sys.remove f with Sys_error _ -> ())
            [ striped_file; ae_mem_file; ae_str_file ])
        (fun () ->
          let mem_bytes = In_channel.with_open_bin file In_channel.input_all in
          let st_str =
            Graph_file.write_striped ~stripe_bytes:256 striped_file ~vertices
              ~edges
          in
          let str_bytes =
            In_channel.with_open_bin striped_file In_channel.input_all
          in
          if not (String.equal mem_bytes str_bytes) then
            failwith (name ^ ": striped OSMGRAPH differs from in-memory");
          let st_m, er_m, n_m =
            Graph_file.write_with_edge_map ~arc_edge_file:ae_mem_file ~vertices
              ~edges file
          in
          let st_s, er_s, n_s =
            Graph_file.write_with_edge_map ~stripe_bytes:256
              ~arc_edge_file:ae_str_file ~vertices ~edges striped_file
          in
          let aem = In_channel.with_open_bin ae_mem_file In_channel.input_all in
          let aes = In_channel.with_open_bin ae_str_file In_channel.input_all in
          if
            st_str <> st_m || st_s <> st_m || n_s <> n_m
            || not (String.equal aem aes)
          then
            failwith
              (name ^ ": striped write_with_edge_map differs from in-memory");
          if Bigarray.Array1.dim er_m <> Bigarray.Array1.dim er_s then
            failwith (name ^ ": striped edge_rows length mismatch");
          for i = 0 to Bigarray.Array1.dim er_m - 1 do
            if not (Int32.equal er_m.{i} er_s.{i}) then
              failwith (name ^ ": striped edge_rows differs")
          done);
      let sections = read_graph file in
      let get n = List.assoc n sections in
      let expected = of_reference reference in
      let node =
        Array.of_list (List.map (fun (_, n, _, _) -> n) expected.vertices)
      in
      let ids_file = Filename.temp_file "test_routing" ".nodes" in
      Fun.protect
        ~finally:(fun () -> Sys.remove ids_file)
        (fun () ->
          Graph_file.write_node_ids ids_file ~vertices;
          let ids = In_channel.with_open_bin ids_file In_channel.input_all in
          if
            String.length ids <> 8 * Array.length node
            || not
                 (Array.for_all Fun.id
                    (Array.mapi
                       (fun i n ->
                         Int64.to_int (String.get_int64_le ids (8 * i)) = n)
                       node))
          then failwith (name ^ ": write_node_ids"));
      let first_out = get "first_out" and head = get "head" in
      let metrics =
        List.map
          (fun (m : Profile.metric) -> get ("edge:" ^ m.metric))
          Profile.metrics
      in
      let arcs = ref [] in
      Array.iteri
        (fun u _ ->
          if u < Array.length node then
            for e = first_out.(u) to first_out.(u + 1) - 1 do
              arcs :=
                ( node.(u),
                  node.(head.(e)),
                  (get "edge:length_dm").(e),
                  List.map (fun m -> m.(e)) metrics )
                :: !arcs
            done)
        first_out;
      let derived =
        List.concat_map
          (fun (e : Ref.edge) ->
            let w pick =
              List.map
                (fun t -> Option.value (pick t) ~default:inf)
                (Array.to_list e.times)
            in
            List.filter_map
              (fun (t, h, w) ->
                if List.exists (( <> ) inf) w then Some (t, h, e.length_dm, w)
                else None)
              [ (e.source, e.target, w fst); (e.target, e.source, w snd) ])
          reference.edges
      in
      let coords_ok =
        get "lon"
        = Array.of_list (List.map (fun (_, _, x, _) -> x) expected.vertices)
        && get "lat"
           = Array.of_list (List.map (fun (_, _, _, y) -> y) expected.vertices)
      in
      let show (t, h, l, w) =
        Printf.sprintf "%d->%d %ddm [%s]" t h l
          (String.concat " " (List.map string_of_int w))
      in
      match diff show (List.sort compare derived) (List.sort compare !arcs) with
      | [] when coords_ok && Array.length first_out = Array.length node + 1 ->
          Ok (List.length !arcs)
      | [] -> Error (name ^ ": exported coordinates or node count differ")
      | d -> Error (String.concat "\n" ((name ^ ": exported arcs differ") :: d)))

(* ---- Named synthetic cases ---- *)

(* Node [k] at a grid position, about 100 m apart. *)
let node ?(tags = []) k =
  {
    Ref.id = k;
    lon = 74_200_000 + (k mod 10 * 1_000);
    lat = 437_300_000 + (k / 10 * 1_000);
    tags;
  }

let way ?(tags = [ ("highway", "residential") ]) wid refs =
  { Ref.wid; refs; wtags = tags; signed = false }

let cases =
  let nodes l = List.map (fun k -> node k) l in
  [
    ( "crossing ways",
      nodes [ 1; 2; 3; 11; 12; 13; 21; 22 ],
      [ way 1 [ 1; 2; 3 ]; way 2 [ 11; 2; 21 ] ],
      (* 2 is a junction: 4 edges, 5 vertices *)
      (5, 4) );
    ( "T-junction at an interior node",
      nodes [ 1; 2; 3; 12 ],
      [ way 1 [ 1; 2; 3 ]; way 2 [ 12; 2 ] ],
      (4, 3) );
    ("loop way", nodes [ 1; 2; 3 ], [ way 1 [ 1; 2; 3; 1 ] ], (1, 1));
    ( "way revisiting a node",
      nodes [ 1; 2; 3; 4 ],
      [ way 1 [ 1; 2; 3; 2; 4 ] ],
      (3, 3) );
    ( "oneway=-1",
      nodes [ 1; 2; 3 ],
      [ way ~tags:[ ("highway", "primary"); ("oneway", "-1") ] 1 [ 1; 2; 3 ] ],
      (2, 1) );
    ( "barrier node",
      node 1 :: node 2 ~tags:[ ("barrier", "bollard") ] :: nodes [ 3 ],
      [ way 1 [ 1; 2; 3 ] ],
      (3, 2) );
    ( "gate with access=private",
      node 1
      :: node 2 ~tags:[ ("barrier", "gate"); ("access", "private") ]
      :: nodes [ 3 ],
      [ way 1 [ 1; 2; 3 ] ],
      (3, 2) );
    ( "dangling node reference",
      nodes [ 1; 2; 4; 5 ],
      [ way 1 [ 1; 2; 3; 4; 5 ] ],
      (4, 2) );
    ( "duplicate consecutive nodes",
      nodes [ 1; 2; 3 ],
      [ way 1 [ 1; 2; 2; 3 ] ],
      (3, 2) );
    ( "non-routable and area ways",
      nodes [ 1; 2; 3 ],
      [
        way ~tags:[ ("building", "yes") ] 1 [ 1; 2; 3 ];
        way
          ~tags:[ ("highway", "pedestrian"); ("area", "yes") ]
          2 [ 1; 2; 3; 1 ];
        way ~tags:[ ("route", "ferry") ] 3 [ 1; 3 ];
      ],
      (2, 1) );
  ]

let case_test (name, nodes, ways, (nv, ne)) =
  QCheck.Test.make ~name:("case: " ^ name) ~count:1 QCheck.unit (fun () ->
      let reference = Ref.of_elements ~nodes ~ways () in
      let expected = of_reference reference in
      let r = extract_tables ~nodes ~ways in
      let actual = of_tables ~vertices:r.vertices ~edges:r.edges in
      (match compare_graphs ~name expected actual with
      | Ok () -> ()
      | Error msg -> QCheck.Test.fail_report msg);
      (match
         check_export ~name reference ~vertices:r.vertices ~edges:r.edges
       with
      | Ok _ -> ()
      | Error msg -> QCheck.Test.fail_report msg);
      if List.length actual.vertices <> nv || List.length actual.edges <> ne
      then
        QCheck.Test.fail_reportf
          "%s: %d vertices and %d edges, expected %d and %d" name
          (List.length actual.vertices)
          (List.length actual.edges) nv ne;
      true)

(* Hand-checked details of some cases. *)
let detail_tests () =
  let check name cond = if not cond then failwith name in
  let edges nodes ways = (extract_elements ~nodes ~ways ()).edges in
  let times ((_, _, _, _, t, _) : edge) = t in
  (* Shape coordinates on the 0.1 grid; 0, not -0, which the cell pack (format 6)
     would give back as 0. *)
  List.iter
    (fun (v, q) ->
      let r = Routing_pack.quantise v in
      check
        (Printf.sprintf "quantise %g" v)
        (Int64.equal (Int64.bits_of_float r) (Int64.bits_of_float q)))
    [ (-0.04, 0.); (0.04, 0.); (-0.06, -0.1); (1234.56, 1234.6); (-7.25, -7.3) ];
  (match
     edges
       [ node 1; node 2; node 3 ]
       [ way ~tags:[ ("highway", "primary"); ("oneway", "-1") ] 1 [ 1; 2; 3 ] ]
   with
  | [ e ] ->
      let car, bike, foot =
        match times e with c :: b :: f :: _ -> (c, b, f) | _ -> assert false
      in
      check "oneway=-1: car backward only" (fst car = None && snd car <> None);
      check "oneway=-1: bicycle backward only"
        (fst bike = None && snd bike <> None);
      check "oneway=-1: foot both ways" (fst foot <> None && snd foot <> None)
  | _ -> failwith "oneway=-1: one edge");
  let es =
    edges
      [ node 1; node 2 ~tags:[ ("barrier", "bollard") ]; node 3 ]
      [ way 1 [ 1; 2; 3 ] ]
  in
  check "bollard: closed to cars, open to bicycles"
    (List.for_all
       (fun e ->
         match times e with
         | (None, None) :: (Some _, Some _) :: _ -> true
         | _ -> false)
       es);
  (match edges [ node 1; node 2; node 3 ] [ way 1 [ 1; 2; 3; 1 ] ] with
  | [ (_, 1, 1, l, _, shape) ] ->
      check "loop shape" (List.length shape = 4 && l > 0)
  | _ -> failwith "loop: one edge from 1 to 1");
  match
    edges [ node 1; node 2; node 4; node 5 ] [ way 1 [ 1; 2; 3; 4; 5 ] ]
  with
  | [ (_, 1, 2, _, _, _); (_, 4, 5, _, _, _) ] -> ()
  | _ -> failwith "dangling: edges 1-2 and 4-5"

(* The delays: what the tags of the nodes and the class of the crossing roads add to the
   times of the same roads without them. *)
let delay_tests () =
  (* Node [k], [x] m to the north and [y] m to the east. *)
  let at ?(y = 0.) k x tags =
    {
      Ref.id = k;
      lat = 437_300_000 + Float.to_int (x *. 89.93);
      lon = 74_200_000 + Float.to_int (y *. 124.4);
      tags;
    }
  in
  let times nodes ways =
    List.map
      (fun ((w, s, t, _, times, _) : edge) ->
        ( (w, s, t),
          List.concat_map
            (fun (f, b) -> List.map (Option.value ~default:0) [ f; b ])
            (* By car, by bicycle (fast), on foot. *)
            [ List.nth times 0; List.nth times 3; List.nth times 2 ] ))
      (extract_elements ~nodes ~ways ()).edges
  in
  let plain = List.map (fun (n : Ref.node) -> { n with tags = [] }) in
  let check name nodes ways expected =
    let without = times (plain nodes) ways in
    let delays =
      List.map
        (fun (e, t) -> (e, List.map2 ( - ) t (List.assoc e without)))
        (times nodes ways)
      |> List.filter (fun (_, d) -> List.exists (( <> ) 0) d)
    in
    if delays <> expected then
      failwith
        (String.concat "\n"
           ((name ^ ": unexpected delays")
           :: List.map
                (fun ((w, s, t), d) ->
                  Printf.sprintf "way %d %d->%d [%s]" w s t
                    (String.concat " " (List.map string_of_int d)))
                delays))
  in
  let light = [ ("highway", "traffic_signals") ] in
  let road = [ ("highway", "tertiary") ] in
  let one_way = [ ("highway", "tertiary"); ("oneway", "yes") ] in
  (* An approach light, 20 m before the end of the edge. *)
  let approach tags = [ at 1 0. []; at 2 180. tags; at 3 200. [] ] in
  check "approach light" (approach light)
    [ way ~tags:road 1 [ 1; 2; 3 ] ]
    [ ((1, 1, 3), [ 120; 0; 120; 0; 0; 0 ]) ];
  check "light of the other direction"
    (approach (("traffic_signals:direction", "backward") :: light))
    [ way ~tags:road 1 [ 1; 2; 3 ] ]
    [ ((1, 1, 3), [ 0; 120; 0; 120; 0; 0 ]) ];
  check "light of a one-way road, after a crossing"
    [ at 1 0. []; at 2 10. light; at 3 200. [] ]
    [ way ~tags:one_way 1 [ 1; 2; 3 ] ]
    [ ((1, 1, 3), [ 120; 0; 120; 0; 0; 0 ]) ];
  check "light between junctions"
    [ at 1 0. []; at 2 100. light; at 3 200. [] ]
    [ way ~tags:road 1 [ 1; 2; 3 ] ]
    [ ((1, 1, 3), [ 120; 120; 120; 120; 0; 0 ]) ];
  List.iter
    (fun (turns, delay) ->
      check "red_turn"
        (approach
           (List.map (fun t -> ("red_turn:" ^ t ^ ":bicycle", "yes")) turns
           @ light))
        [ way ~tags:road 1 [ 1; 2; 3 ] ]
        [ ((1, 1, 3), [ 120; 0; delay; 0; 0; 0 ]) ])
    [
      ([ "right" ], 80);
      ([ "straight" ], 80);
      ([ "right"; "straight" ], 50);
      ([ "right"; "straight"; "left" ], 20);
    ];
  check "stop sign"
    (approach [ ("highway", "stop") ])
    [ way ~tags:road 1 [ 1; 2; 3 ] ]
    [ ((1, 1, 3), [ 50; 0; 0; 0; 0; 0 ]) ];
  check "level crossing"
    (approach [ ("railway", "level_crossing") ])
    [ way ~tags:road 1 [ 1; 2; 3 ] ]
    [ ((1, 1, 3), [ 50; 50; 50; 50; 0; 0 ]) ];
  (* Two carriageways 15 m apart, with a light at both crossings: only one counts, the
     first met. *)
  let two_carriageways d =
    [
      at 1 0. [];
      at 2 200. light;
      at 3 (200. +. d) light;
      at 4 400. [];
      at 5 200. ~y:100. [];
      at 6 (200. +. d) ~y:100. [];
    ]
  and ways =
    [
      way ~tags:road 1 [ 1; 2; 3; 4 ];
      way ~tags:one_way 2 [ 5; 2 ];
      way ~tags:one_way 3 [ 3; 6 ];
    ]
  in
  check "one junction, two lights" (two_carriageways 15.) ways
    [
      ((1, 1, 2), [ 120; 0; 120; 0; 0; 0 ]);
      ((1, 3, 4), [ 0; 120; 0; 120; 0; 0 ]);
      ((2, 5, 2), [ 120; 0; 120; 0; 0; 0 ]);
    ];
  check "two junctions" (two_carriageways 60.) ways
    [
      ((1, 1, 2), [ 120; 0; 120; 0; 0; 0 ]);
      ((1, 2, 3), [ 120; 120; 120; 120; 0; 0 ]);
      ((1, 3, 4), [ 0; 120; 0; 120; 0; 0 ]);
      ((2, 5, 2), [ 120; 0; 120; 0; 0; 0 ]);
    ];
  (* The same, with the lights on the approaches, 10 m before each crossing. *)
  let approaches first =
    [
      at 1 0. [];
      at 7 190. (if first then light else []);
      at 2 200. [];
      at 8 205. (("direction", "forward") :: light);
      at 3 215. [];
      at 4 400. [];
      at 5 200. ~y:100. [];
      at 6 215. ~y:100. [];
    ]
  and ways = way ~tags:road 1 [ 1; 7; 2; 8; 3; 4 ] :: List.tl ways in
  check "one junction, a light before each carriageway" (approaches true) ways
    [ ((1, 1, 2), [ 120; 0; 120; 0; 0; 0 ]) ];
  check "a light only before the second" (approaches false) ways
    [ ((1, 2, 3), [ 120; 0; 120; 0; 0; 0 ]) ];
  (* A path crossing a road at node 2. *)
  let crossing name ?(node = []) ?(from = "path") tags delay =
    let nodes =
      [
        at 1 0. [];
        at 2 100. node;
        at 3 200. [];
        at 4 100. ~y:100. [];
        at 5 100. ~y:(-100.) [];
      ]
    in
    let of_path tags =
      times nodes
        [
          way ~tags:[ ("highway", from) ] 1 [ 1; 2; 3 ]; way ~tags 2 [ 4; 2; 5 ];
        ]
      |> List.filter (fun ((w, _, _), _) -> w = 1)
      |> List.map (fun (_, t) -> List.filteri (fun i _ -> i >= 2) t)
    in
    let delays =
      List.map2 (List.map2 ( - )) (of_path tags)
        (of_path [ ("highway", "residential") ])
    in
    if delays <> [ [ delay; 0; delay; 0 ]; [ 0; delay; 0; delay ] ] then
      failwith
        (Printf.sprintf "crossing %s: %s, expected %d" name
           (String.concat " " (List.map string_of_int (List.concat delays)))
           delay)
  in
  let primary = [ ("highway", "primary") ] in
  (* The delays (forward, backward) of the edges where a road is to be crossed: the time on
     foot less that of the length, the same by bicycle. *)
  let to_cross name ways expected =
    let nodes =
      [
        at 1 0. [];
        at 2 100. [];
        at 3 200. [];
        at 4 100. ~y:100. [];
        at 5 100. ~y:(-100.) [];
        at 6 200. ~y:100. [];
      ]
    in
    let delays index speed =
      List.filter_map
        (fun ((w, s, t, length_dm, times, _) : edge) ->
          let less = Option.map (( + ) (-Profile.time_ds ~length_dm ~speed)) in
          let f, b = List.nth times index in
          let d = (less f, less b) in
          match d with
          | (None | Some 0), (None | Some 0) -> None
          | _ -> Some ((w, s, t), d))
        (extract_elements ~nodes ~ways ()).edges
    in
    if delays 2 45 <> expected || delays 3 180 <> expected then
      failwith (name ^ ": unexpected delays to cross")
  in
  let residential = [ ("highway", "residential") ]
  and secondary = [ ("highway", "secondary") ] in
  let arriving d = (Some d, Some 0) and leaving d = (Some 0, Some d) in
  to_cross "class change: residential to primary"
    [ way ~tags:residential 1 [ 1; 2 ]; way ~tags:primary 2 [ 2; 3 ] ]
    [];
  to_cross "class change: primary to secondary"
    [ way ~tags:primary 1 [ 1; 2 ]; way ~tags:secondary 2 [ 2; 3 ] ]
    [];
  to_cross "class change with a side street"
    [
      way ~tags:primary 1 [ 1; 2 ];
      way ~tags:secondary 2 [ 2; 3 ];
      way ~tags:residential 3 [ 4; 2 ];
    ]
    [ ((3, 4, 2), arriving 80) ];
  to_cross "a primary road ending on a street"
    [ way ~tags:primary 1 [ 1; 2 ]; way ~tags:residential 2 [ 4; 2; 5 ] ]
    [];
  to_cross "plain crossing"
    [ way ~tags:primary 1 [ 1; 2; 3 ]; way ~tags:residential 2 [ 4; 2; 5 ] ]
    [ ((2, 2, 5), leaving 150); ((2, 4, 2), arriving 150) ];
  to_cross "T junction"
    [ way ~tags:primary 1 [ 1; 2; 3 ]; way ~tags:residential 2 [ 4; 2 ] ]
    [ ((2, 4, 2), arriving 150) ];
  to_cross "two carriageways becoming one road, with a side street"
    [
      way ~tags:primary 1 [ 1; 2 ];
      way ~tags:(("oneway", "yes") :: primary) 2 [ 2; 3 ];
      way ~tags:(("oneway", "yes") :: primary) 3 [ 6; 2 ];
      way ~tags:residential 4 [ 4; 2 ];
    ]
    [ ((4, 4, 2), arriving 75) ];
  to_cross "a loop"
    [ way ~tags:residential 1 [ 1; 2 ]; way ~tags:primary 2 [ 2; 3; 6; 4; 2 ] ]
    [ ((1, 1, 2), arriving 150) ];
  crossing "a tertiary road" road 40;
  crossing "a primary road" primary 150;
  crossing "one way" (("oneway", "yes") :: primary) 75;
  crossing "wide and fast" (("lanes", "4") :: ("maxspeed", "90") :: primary) 337;
  crossing "slow" (("maxspeed", "30") :: primary) 75;
  crossing "closed to cars" (("motor_vehicle", "no") :: primary) 0;
  crossing "equal roads" ~from:"primary" primary 0;
  crossing "marked" ~node:[ ("highway", "crossing") ] primary 75;
  crossing "not marked"
    ~node:[ ("highway", "crossing"); ("crossing", "unmarked") ]
    primary 150;
  crossing "with an island"
    ~node:
      [
        ("highway", "crossing");
        ("crossing", "marked");
        ("crossing:island", "yes");
      ]
    primary 37;
  crossing "with lights"
    ~node:[ ("highway", "crossing"); ("crossing", "traffic_signals") ]
    (("lanes", "4") :: primary)
    100

(* ---- The routing pack (osmq routing-pack, without the Rust CCH) ---- *)

module Route_pack = Map_format.Route_pack
module Map_pack = Map_format.Map_pack

(* Builds the pack of an extracted graph (the CCH is a placeholder: the Rust side is
   tested in routing-rs), writes and reads it back, and checks it against the tables:
   arcs to edges and directions, shapes (projected in the frame, ends at the vertices),
   segments (all of them, once, in Hilbert order). *)
let check_routing_pack ~name ~vertices ~edges ~restrictions =
  let lons = ref [] and lats = ref [] in
  Q.scan vertices
  |> Q.iter_rows (fun r ->
      lons := Row.get r Route_tables.Vertices.lon :: !lons;
      lats := Row.get r Route_tables.Vertices.lat :: !lats);
  let mn l = List.fold_left min max_int l
  and mx l = List.fold_left max min_int l in
  let frame : Map_pack.frame =
    if !lons = [] then
      {
        origin_x = 0.;
        origin_y = 0.;
        min_x = 0.;
        min_y = 0.;
        max_x = 0.;
        max_y = 0.;
        units_per_metre = 1.;
      }
    else
      let x0 = Map_format.Mercator.x_of_lon (float (mn !lons) *. 1e-7) in
      let y0 = Map_format.Mercator.y_of_lat (float (mn !lats) *. 1e-7) in
      {
        origin_x = Float.round x0;
        origin_y = Float.round y0;
        min_x = 0.;
        min_y = 0.;
        max_x = float (mx !lons - mn !lons);
        max_y = 1.;
        units_per_metre = 1.;
      }
  in
  (* What the builder is given for the car, and a copy of a vertex it gives back. *)
  let given = ref None
  and copy_of = "\007\000\000\000"
  and copy_arcs = "\001\000\000\000\002\000\000\000\003\000\000\000" in
  let pack, stats =
    Routing_pack.build ~restrictions ~frame ~groups:Routing_pack.default_groups
      ~cch:(fun g ~open_ ~restrictions ->
        if restrictions <> None then begin
          if open_ <> [ "car" ] || !given <> None then
            failwith "restrictions for another group than the car's";
          given := restrictions
        end;
        ( Printf.sprintf "cch of %d for %s" (String.length g)
            (String.concat "," open_),
          copy_of,
          copy_arcs ))
      ~vertices ~edges ()
  in
  let back =
    Route_pack.read
      (Map_format.Container.source_of_string
         (Bytes.to_string (Route_pack.to_bytes pack)))
  in
  (* The streamed file (Routing_pack.write, which build reads back) has the bytes of the
     in-memory writer. *)
  let streamed =
    let out = Filename.temp_file "test_routing" ".routing" in
    Fun.protect
      ~finally:(fun () -> Sys.remove out)
      (fun () ->
        let cch ~threads:_ ~graph ~open_ ~turns file =
          let g = In_channel.with_open_bin graph In_channel.input_all in
          Option.iter
            (fun (t : Routing_pack.turns) ->
              List.iter
                (fun (kind, s) ->
                  Out_channel.with_open_bin (t.copies ^ kind) (fun oc ->
                      Out_channel.output_string oc s))
                [ (".copy_of", copy_of); (".copy_arcs", copy_arcs) ])
            turns;
          Out_channel.with_open_bin file (fun oc ->
              Out_channel.output_string oc
                (Printf.sprintf "cch of %d for %s" (String.length g)
                   (String.concat "," open_)))
        in
        ignore
          (Routing_pack.write ~restrictions ~frame
             ~groups:Routing_pack.default_groups ~cch ~vertices ~edges ~tmp:out
             out);
        In_channel.with_open_bin out In_channel.input_all)
  in
  let fail fmt =
    Printf.ksprintf (fun s -> Error (name ^ ": routing pack: " ^ s)) fmt
  in
  let g = Graph_file.build ~vertices ~edges in
  let u32 a i = Int32.to_int a.{i} land 0xFFFF_FFFF in
  let u64 a i = Int64.to_int a.{i} in
  let ne = Bigarray.Array1.dim back.shape_first - 1 in
  let module E = Route_tables.Edges in
  let rows = Dynarray.create () in
  Q.scan edges
  |> Q.iter_rows (fun r ->
      Dynarray.add_last rows
        ( Row.get r E.source,
          Row.get r E.target,
          Row.get r E.lons,
          Row.get r E.lats ));
  let rows = Dynarray.to_array rows in
  try
    if
      back.frame <> frame
      || back.profiles
         <> [| "car"; "bicycle"; "foot"; "bicycle_fast"; "bicycle_safe" |]
      || back.graph <> pack.graph || back.cchs <> pack.cchs
      || back.groups <> [| 0; 1; 1; 1; 1 |]
      || back.time_metric <> [| 0; 3; 2; 3; 3 |]
      || pack.cchs.(1)
         <> Printf.sprintf
              "cch of %d for bicycle,foot,bicycle_fast,bicycle_safe"
              (String.length pack.graph)
    then raise (Failure "header or nested files differ after the round trip");
    if streamed <> Bytes.to_string (Route_pack.to_bytes pack) then
      raise (Failure "the streamed file differs from Route_pack.to_bytes");
    if ne <> Bigarray.Array1.dim g.edge_rows || ne <> stats.edges then
      raise (Failure "edge count");
    (* The restrictions: their edges numbered as in the pack. *)
    let ints a = List.init (Bigarray.Array1.dim a) (u32 a) in
    let expected =
      let number = Hashtbl.create 64 and row = ref 0 in
      let e_of_row = Hashtbl.create 64 in
      for e = 0 to ne - 1 do
        Hashtbl.replace e_of_row (u32 g.edge_rows e) e
      done;
      Q.scan edges
      |> Q.iter_rows (fun r ->
          Option.iter
            (Hashtbl.replace number (Row.get r E.way, Row.get r E.piece))
            (Hashtbl.find_opt e_of_row !row);
          incr row);
      let all = ref [] in
      let module R = Route_tables.Restrictions in
      Q.scan restrictions
      |> Q.iter_rows (fun r ->
          let edges =
            List.combine (Row.get r R.ways) (Row.get r R.pieces)
            |> List.map (Hashtbl.find number)
            |> List.map2
                 (fun reversed e -> (2 * e) + reversed)
                 (Row.get r R.reversed)
          in
          all :=
            (Bool.to_int (Row.get r R.only) :: List.length edges :: edges)
            :: !all);
      List.concat (List.rev !all)
    in
    if ints back.restrictions <> expected then raise (Failure "restrictions");
    (match (!given, expected, back.copies) with
    | None, [], [| None; None |] -> ()
    | Some s, _ :: _, [| Some (of_, arcs); None |]
      when List.init
             (String.length s / 4)
             (fun i -> Int32.to_int (String.get_int32_le s (4 * i)))
           = expected
           && ints of_ = [ 7 ]
           && ints arcs = [ 1; 2; 3 ] ->
        ()
    | _ -> raise (Failure "copies of vertices"));
    (* Arcs: their edge's row has the same ends, in the arc's direction. *)
    let n_arcs = Bigarray.Array1.dim g.head in
    let n_nodes = Bigarray.Array1.dim g.lon in
    let tails = Array.make n_arcs 0 in
    for u = 0 to n_nodes - 1 do
      for
        a = Int64.to_int g.first_out.{u} to Int64.to_int g.first_out.{u + 1} - 1
      do
        tails.(a) <- u
      done
    done;
    let has = Array.make (2 * ne) false in
    for a = 0 to n_arcs - 1 do
      let h = u32 g.head a in
      let ae = u32 back.arc_edge a in
      let e = ae / 2 and r = ae mod 2 in
      if has.(ae) then raise (Failure "two arcs in one direction of an edge");
      has.(ae) <- true;
      let s, t, _, _ = rows.(u32 g.edge_rows e) in
      if (if r = 0 then (s, t) else (t, s)) <> (tails.(a), h) then
        raise (Failure (Printf.sprintf "arc %d: not the edge's ends" a))
    done;
    (* Shapes: the projected shape of the row on the 0.1 m i32 grid, its ends at
       the vertices. *)
    let xf lon = Routing_pack.quantise_grid (Map_pack.x_of_lon frame lon)
    and yf lat = Routing_pack.quantise_grid (Map_pack.y_of_lat frame lat) in
    let vx = Array.make n_nodes 0l and vy = Array.make n_nodes 0l in
    for v = 0 to n_nodes - 1 do
      vx.(v) <- xf (Int32.to_int g.lon.{v});
      vy.(v) <- yf (Int32.to_int g.lat.{v})
    done;
    for e = 0 to ne - 1 do
      let s, t, lons, lats = rows.(u32 g.edge_rows e) in
      if not (has.(2 * e) || has.((2 * e) + 1)) then
        raise (Failure "edge without arc");
      let first = u64 back.shape_first e
      and last = u64 back.shape_first (e + 1) - 1 in
      if last - first + 1 <> List.length lons then
        raise (Failure "shape length");
      List.iteri
        (fun i (lon, lat) ->
          if
            back.shape_xy.{2 * (first + i)} <> xf lon
            || back.shape_xy.{(2 * (first + i)) + 1} <> yf lat
          then raise (Failure "shape point"))
        (List.combine lons lats);
      if
        (back.shape_xy.{2 * first}, back.shape_xy.{(2 * first) + 1})
        <> (vx.(s), vy.(s))
        || (back.shape_xy.{2 * last}, back.shape_xy.{(2 * last) + 1})
           <> (vx.(t), vy.(t))
      then
        raise
          (Failure (Printf.sprintf "edge %d: shape ends are not its vertices" e))
    done;
    (* Segments: each once, in Hilbert order of their midpoints. *)
    let segs =
      Array.init (Bigarray.Array1.dim back.snap_seg) (u64 back.snap_seg)
    in
    let all = ref [] in
    for e = ne - 1 downto 0 do
      for k = u64 back.shape_first (e + 1) - 2 downto u64 back.shape_first e do
        all := k :: !all
      done
    done;
    if List.sort compare (Array.to_list segs) <> !all then
      raise (Failure "segments: not every segment once");
    let mid c k =
      (Int32.to_float back.shape_xy.{(2 * k) + c}
      +. Int32.to_float back.shape_xy.{(2 * (k + 1)) + c})
      /. 2.
    in
    let sorted = List.sort compare !all |> Array.of_list in
    let order =
      Routing_pack.hilbert_order
        (Array.map (mid 0) sorted)
        (Array.map (mid 1) sorted)
    in
    if Array.map (fun i -> sorted.(i)) order <> segs then
      raise (Failure "segments: not in Hilbert order");
    Ok stats
  with Failure m -> fail "%s" m

(* ---- Random synthetic graphs ---- *)

let gen_tags vocabulary =
  G.(
    map (List.sort_uniq compare)
      (list_size (int_range 0 4)
         ( oneof_list vocabulary >>= fun (k, vs) ->
           map (fun v -> (k, v)) (oneof_list vs) )))

let way_vocabulary =
  [
    ( "highway",
      [
        "residential";
        "primary";
        "motorway";
        "footway";
        "cycleway";
        "steps";
        "track";
        "service";
        "bogus";
      ] );
    ("highway", [ "residential"; "tertiary" ]);
    ("oneway", [ "yes"; "-1"; "no"; "reversible"; "1" ]);
    ("junction", [ "roundabout" ]);
    ("access", [ "no"; "private"; "yes"; "destination"; "weird" ]);
    ("motor_vehicle", [ "no"; "yes" ]);
    ("bicycle", [ "no"; "designated" ]);
    ("foot", [ "no"; "yes" ]);
    ("maxspeed", [ "50"; "30 mph"; "none"; "walk"; "fast"; "20 km/h"; "0" ]);
    ("oneway:bicycle", [ "no"; "yes" ]);
    ( "cycleway",
      [
        "opposite";
        "lane";
        "opposite_lane";
        "opposite_track";
        "opposite_share_busway";
      ] );
    ("area", [ "yes"; "no" ]);
    ("motorroad", [ "yes"; "no" ]);
    ("route", [ "ferry"; "bus" ]);
    ("highway", [ "primary"; "secondary"; "trunk"; "path"; "living_street" ]);
    ("maxspeed", [ "90"; "80"; "30" ]);
    ("maxspeed:forward", [ "90"; "20"; "x" ]);
    ("maxspeed:backward", [ "70" ]);
    ("lanes", [ "0"; "01"; "02"; "1"; "2"; "3"; "4"; "6"; "1.5" ]);
    ( "surface",
      [
        "asphalt";
        "sett";
        "cobblestone";
        "gravel";
        "sand";
        "mud";
        "ground";
        "wood";
        "?";
      ] );
    ( "smoothness",
      [ "good"; "intermediate"; "bad"; "very_bad"; "horrible"; "impassable" ] );
    ("tracktype", [ "grade1"; "grade2"; "grade3"; "grade4"; "grade5" ]);
    ( "sac_scale",
      [
        "hiking";
        "mountain_hiking";
        "demanding_mountain_hiking";
        "alpine_hiking";
        "difficult_alpine_hiking";
      ] );
    ("cycleway:right", [ "track"; "opposite_track"; "lane"; "separate" ]);
    ("cycleway:left", [ "lane"; "share_busway"; "shared_lane"; "track"; "no" ]);
    ("cycleway:both", [ "separate"; "lane"; "no" ]);
    ("cycleway:right:oneway", [ "no"; "-1"; "yes" ]);
    ("cycleway:left:oneway", [ "no"; "yes" ]);
    ("bicycle", [ "use_sidepath" ]);
    ("bicycle_road", [ "yes"; "no" ]);
    ("cyclestreet", [ "yes" ]);
    ("bicycle", [ "yes"; "dismount"; "official" ]);
    ("bridge", [ "yes"; "yes"; "viaduct"; "no"; "boardwalk" ]);
    ("tunnel", [ "yes"; "building_passage" ]);
  ]

let node_vocabulary =
  [
    ("barrier", [ "bollard"; "gate"; "stile"; "fence"; "kerb"; "lift_gate" ]);
    ("access", [ "no"; "yes"; "private" ]);
    ("bicycle", [ "yes"; "no" ]);
    ("name", [ "x" ]);
    ( "highway",
      [ "traffic_signals"; "traffic_signals"; "stop"; "give_way"; "crossing" ]
    );
    ("railway", [ "level_crossing" ]);
    ("direction", [ "forward"; "backward"; "both"; "90" ]);
    ("traffic_signals:direction", [ "forward"; "backward" ]);
    ("traffic_signals", [ "signal"; "blinker" ]);
    ("red_turn:right:bicycle", [ "yes"; "no" ]);
    ("red_turn:straight:bicycle", [ "yes" ]);
    ("red_turn:left:bicycle", [ "yes" ]);
    ("crossing", [ "traffic_signals"; "marked"; "unmarked"; "no" ]);
    ("crossing:island", [ "yes"; "no" ]);
  ]

(* Some tags, often with a [highway] among them. *)
let gen_with_highway vocabulary =
  let highways =
    List.concat_map (fun (k, vs) -> if k = "highway" then vs else []) vocabulary
  in
  G.(
    map2
      (fun h tags ->
        match h with
        | Some h -> List.sort_uniq compare (("highway", h) :: tags)
        | None -> tags)
      (oneof_weighted
         [ (3, map Option.some (oneof_list highways)); (1, return None) ])
      (gen_tags vocabulary))

let gen_way_tags = gen_with_highway way_vocabulary
let gen_node_tags = gen_with_highway node_vocabulary

let gen_elements =
  let open G in
  let* n = int_range 2 25 in
  let* present =
    list_size (return n)
      (oneof_weighted [ (8, return true); (1, return false) ])
  in
  let* node_tags =
    list_size (return n) (oneof_weighted [ (3, return []); (1, gen_node_tags) ])
  in
  (* The nodes some 8, 30 or 60 m apart: lights of one junction, or of several. *)
  let* step = oneof_list [ 700; 3000; 6000 ] in
  let nodes =
    List.concat
      (List.mapi
         (fun i (p, tags) ->
           if p then
             [
               {
                 Ref.id = i + 1;
                 lon = 74_200_000 + (i mod 5 * step);
                 lat = 437_300_000 + (i / 5 * step);
                 tags;
               };
             ]
           else [])
         (List.combine present node_tags))
  in
  let* nw = int_range 1 8 in
  let* ways =
    list_size (return nw)
      (let* refs = list_size (int_range 0 8) (int_range 1 n) in
       let* wtags = gen_way_tags in
       let* signed = oneof_weighted [ (4, return false); (1, return true) ] in
       return (refs, wtags, signed))
  in
  return
    ( nodes,
      List.mapi
        (fun i (refs, wtags, signed) ->
          { Ref.wid = (i * 3) + 1; refs; wtags; signed })
        ways )

(* Relations over the ways, mostly around a node of the first one. *)
let gen_relations (nodes, ways) =
  let open G in
  let way =
    oneof_weighted
      [
        (30, map (fun (w : Ref.way) -> w.wid) (oneof_list ways)); (1, return 2);
      ]
  in
  let kinds =
    [ "no_left_turn"; "no_u_turn"; "only_straight_on"; "no_entry"; "give_way" ]
  in
  let relation rid =
    let* from =
      list_size (oneof_weighted [ (8, return 1); (1, int_range 0 2) ]) way
    in
    let* to_ =
      oneof_weighted
        [
          (1, return from);
          ( 6,
            list_size (oneof_weighted [ (8, return 1); (1, int_range 0 2) ]) way
          );
        ]
    in
    let refs =
      List.concat_map
        (fun (w : Ref.way) -> if List.mem w.wid from then w.refs else [])
        ways
    in
    let node = if refs = [] then int_range 1 25 else oneof_list refs in
    let* via =
      oneof_weighted
        [
          (5, map (fun n -> [ ("node", n, "via") ]) node);
          ( 4,
            map
              (List.map (fun w -> ("way", w, "via")))
              (list_size (int_range 1 3) way) );
          (1, return []);
        ]
    in
    let* key =
      oneof_weighted
        [
          (6, return "restriction");
          (1, return "restriction:motorcar");
          (1, return "restriction:hgv");
          (1, return "restriction:conditional");
        ]
    in
    let* kind = oneof_list kinds and* other = oneof_list kinds in
    let* more =
      oneof_weighted
        [
          (8, return []);
          (1, return [ ("except", "bicycle;psv") ]);
          (1, return [ ("except", "psv; motorcar") ]);
          (1, return [ ("restriction:vehicle", other) ]);
        ]
    in
    let* type_ =
      oneof_weighted [ (12, return "restriction"); (1, return "route") ]
    in
    let way role w = ("way", w, role) in
    return
      {
        Ref.rid;
        rtags = List.sort_uniq compare (("type", type_) :: (key, kind) :: more);
        members =
          List.map (way "from") from
          @ via
          @ List.map (way "to") to_
          @ List.map
              (fun (n : Ref.node) -> ("node", n.id, ""))
              (List.filteri (fun i _ -> i = 0) nodes);
      }
  in
  let* n = int_range 0 12 in
  flatten_list (List.init n (fun i -> relation (10 + i)))

let gen_with_relations =
  G.(
    let* nodes, ways = gen_elements in
    let* relations = gen_relations (nodes, ways) in
    return (nodes, ways, relations))

(* Of all the random graphs: they must have some. *)
let turns_seen = ref 0

let random_test =
  QCheck.Test.make ~name:"random graphs: extraction = reference" ~count:400
    (QCheck.make gen_with_relations ~print:(fun (nodes, ways, relations) ->
         String.concat "\n"
           (List.map
              (fun (n : Ref.node) ->
                Printf.sprintf "node %d [%s]" n.id
                  (String.concat "; "
                     (List.map (fun (k, v) -> k ^ "=" ^ v) n.tags)))
              nodes
           @ List.map
               (fun (w : Ref.way) ->
                 Printf.sprintf "way %d (%s) [%s]" w.wid
                   (String.concat " " (List.map string_of_int w.refs))
                   (String.concat "; "
                      (List.map (fun (k, v) -> k ^ "=" ^ v) w.wtags)))
               ways
           @ List.map
               (fun (r : Ref.relation) ->
                 Printf.sprintf "relation %d (%s) [%s]" r.rid
                   (String.concat "; "
                      (List.map
                         (fun (kind, id, role) ->
                           Printf.sprintf "%s %s %d" role kind id)
                         r.members))
                   (String.concat "; "
                      (List.map (fun (k, v) -> k ^ "=" ^ v) r.rtags)))
               relations)))
    (fun (nodes, ways, relations) ->
      let reference = Ref.of_elements ~nodes ~ways () in
      let base = base_of_elements ~relations ~nodes ~ways () in
      let r = Extract.run Extract.in_memory base in
      let rc = Extract.run_compact Extract.in_memory base in
      let expected = Ref.turn_restrictions ~relations reference in
      turns_seen := !turns_seen + List.length expected;
      List.iter
        (fun (how, edges, restrictions) ->
          match
            compare_restrictions ~name:how expected
              (restrictions_of_tables ~edges ~restrictions)
          with
          | Ok () -> ()
          | Error msg -> QCheck.Test.fail_report msg)
        [
          ("in stages", r.edges, r.restrictions);
          ("compact", rc.edges, rc.restrictions);
        ];
      match
        compare_graphs ~name:"random" (of_reference reference)
          (of_tables ~vertices:r.vertices ~edges:r.edges)
      with
      | Error msg -> QCheck.Test.fail_report msg
      | Ok () -> (
          match
            check_export ~name:"random" reference ~vertices:r.vertices
              ~edges:r.edges
          with
          | Error msg -> QCheck.Test.fail_report msg
          | Ok _ -> (
              match
                check_routing_pack ~name:"random" ~vertices:r.vertices
                  ~edges:r.edges ~restrictions:r.restrictions
              with
              | Ok _ -> true
              | Error msg -> QCheck.Test.fail_report msg)))

(* Hills, bumps and a place without heights. *)
let hills ~lon ~lat =
  let x = float (lon - 74_200_000) /. 1e4
  and y = float (lat - 437_300_000) /. 1e4 in
  if x > 1.9 && y > 1.9 then nan
  else (90. *. sin (x *. 2.)) +. (60. *. cos (y *. 5.)) +. (4. *. sin (x *. 40.))

let slopes_random_test =
  QCheck.Test.make ~name:"random graphs with slopes: extraction = reference"
    ~count:400 (QCheck.make gen_elements) (fun (nodes, ways) ->
      let expected =
        of_reference (Ref.of_elements ~height:hills ~nodes ~ways ())
      in
      match
        compare_graphs ~name:"random with slopes" expected
          (extract_elements ~height:hills ~nodes ~ways ())
      with
      | Error msg -> QCheck.Test.fail_report msg
      | Ok () -> true)

(* ---- Profiles: two implementations of the same rules ---- *)

let profile_test =
  QCheck.Test.make ~name:"profiles = reference profiles" ~count:3000
    (QCheck.make
       G.(pair gen_way_tags gen_node_tags)
       ~print:(fun (w, n) ->
         let show l =
           String.concat "; " (List.map (fun (k, v) -> k ^ "=" ^ v) l)
         in
         show w ^ " | " ^ show n))
    (fun (wtags, ntags) ->
      let ours =
        Array.of_list
          (List.map
             (fun (p : Profile.t) ->
               let s = p.way wtags in
               (s.forward, s.backward))
             Profile.all)
      in
      let blocks =
        Array.of_list
          (List.map (fun (p : Profile.t) -> p.blocks ntags) Profile.all)
      in
      (ours = Ref.profile_speeds wtags
      || QCheck.Test.fail_report "way speeds differ")
      && (blocks = Ref.node_blocks ntags
         || QCheck.Test.fail_report "barrier decisions differ"))

let maxspeed_test =
  QCheck.Test.make ~name:"maxspeed parsing = reference" ~count:2000
    (QCheck.make
       G.(
         oneof
           [
             oneof_list
               [
                 "50";
                 "30 mph";
                 "30mph";
                 "50 km/h";
                 "50kmh";
                 "50 kph";
                 "none";
                 "walk";
                 "0";
                 "301";
                 "186 mph";
                 "187 mph";
                 "050";
                 "50 ";
                 "50  mph";
                 "DE:urban";
                 "";
                 "signals";
               ];
             map2
               (fun n u -> string_of_int n ^ u)
               (int_range (-5) 400)
               (oneof_list [ ""; " mph"; "mph"; " km/h"; " knots" ]);
           ])
       ~print:(fun s -> Printf.sprintf "%S" s))
    (fun s -> Profile.parse_maxspeed s = Ref.parse_maxspeed s)

(* ---- Slopes ---- *)

let expect name ok = if not ok then failwith (name ^ ": unexpected")
let near ?(within = 1e-6) a b = Float.abs (a -. b) <= within

let slope_model_tests () =
  let steps = List.init 81 (fun i -> float (i - 40) /. 100.) in
  let foot v slope =
    3.6 /. Slope.foot_pace ~speed:(Float.to_int (10. *. v)) slope
  and bicycle v slope = 3.6 /. Slope.bicycle_pace ~speed:(10 * v) slope in
  let speeds = List.init 18 (fun i -> i + 1) in
  List.iter
    (fun v ->
      expect "flat by bicycle" (near (bicycle v 0.) (float v));
      List.iter
        (fun s ->
          let b = bicycle v s in
          expect "by bicycle: pushed at least, 27 km/h at most"
            (b
             >= Float.min (float v)
                  (Float.min (float v) 4. /. Slope.foot_factor s)
                -. 1e-9
            && b <= 27.0001);
          if s >= 0. then begin
            expect "no faster up" (b <= float v +. 1e-9);
            expect "slower as it is steeper"
              (bicycle v (s +. 0.01) <= b +. 1e-9 || s > 0.39)
          end
          else
            expect "no more than half faster down"
              (b <= (1.5 *. float v) +. 1e-9))
        steps)
    speeds;
  List.iter
    (fun v ->
      expect "flat on foot" (near (foot v 0.) v);
      (* The slopes only make slow walkers slower. *)
      if v < 4.5 then
        List.iter (fun s -> expect "steep path" (foot v s <= v +. 1e-9)) steps)
    [ 1.; 2.; 3.; 4.; 4.5; 10. ];
  let about name x y = expect name (near ~within:(0.02 *. y) x y) in
  (* The values of the comments, and of web/README.md. *)
  about "10% up on foot" (Slope.foot_factor 0.1) 1.40;
  about "20% up on foot" (Slope.foot_factor 0.2) 2.27;
  about "30% up on foot" (Slope.foot_factor 0.3) 3.42;
  about "5% down on foot" (Slope.foot_factor (-0.05)) 0.93;
  about "5% up by bicycle" (bicycle 18 0.05) 11.2;
  about "10% up by bicycle" (bicycle 18 0.1) 6.3;
  about "5% down by bicycle" (bicycle 18 (-0.05)) 27.;
  about "10% down on a track" (bicycle 10 (-0.1)) 11.7;
  (* Times: what they add, and their bounds. *)
  let time pieces ?(backward = false) time =
    Slope.time_ds Slope.foot_pace ~backward ~speed:45 ~time pieces
  in
  let climb = [ { Slope.metres = 100.; slope = 0.1 } ] in
  expect "flat: as given" (time [] 800 = 800 && time [] 0 = 0);
  expect "delays stay" (time climb 850 - time climb 800 = 50);
  expect "up is longer" (time climb 800 > time ~backward:true climb 800);
  expect "never zero" (time [ { Slope.metres = 0.2; slope = -0.05 } ] 1 = 1)

(* East along the equator: [metres] to 1e-7 degree. *)
let east metres = Float.to_int (Float.round (metres /. 0.0111194926645))
let metres lon = float lon *. 0.0111194926645

let slope_pieces ?(slope = Profile.Ground) profile xs =
  let height ~lon ~lat:_ = profile (metres lon) in
  let lons = Array.map east xs in
  let last = Array.length xs - 1 in
  Slope.pieces ~height slope
    ~length_dm:(Float.to_int (Float.round (10. *. (xs.(last) -. xs.(0)))))
    ~lons
    ~lats:(Array.map (fun _ -> 0) xs)
    ~source:(profile xs.(0))
    ~target:(profile xs.(last))

let climbs pieces =
  List.fold_left
    (fun (up, down) (p : Slope.piece) ->
      let d = p.metres *. p.slope in
      if d > 0. then (up +. d, down) else (up, down -. d))
    (0., 0.) pieces

let slope_piece_tests () =
  let check name ?(within = 0.1) pieces ~up ~down ~length =
    let u, d = climbs pieces in
    let l =
      List.fold_left (fun l (p : Slope.piece) -> l +. p.metres) 0. pieces
    in
    if
      not
        (near ~within u up && near ~within d down && near ~within:0.11 l length)
    then failwith (Printf.sprintf "%s: up %.2f, down %.2f, %.1f m" name u d l)
  in
  let line = [| 0.; 300.; 1000. |] in
  let constant = slope_pieces (fun x -> 0.08 *. x) line in
  check "constant slope" constant ~up:80. ~down:0. ~length:1000.;
  expect "constant slope: everywhere"
    (List.for_all
       (fun (p : Slope.piece) -> near ~within:1e-3 p.slope 0.08)
       constant);
  (* Bumps of 1.5 m every 100 m: flat but at the ends. A hill in the middle of a straight
     line is seen, without a node there. The average cuts its top, by 0.8 [along_m] times
     the slope: 10 m of the 40 at 20%, 4 of the 80 at 8%. *)
  let bumps x = 1.5 *. sin (x /. 100. *. 6.28) in
  check "bumps" ~within:0.5 (slope_pieces bumps line) ~up:0. ~down:0.
    ~length:1000.;
  let hill x = bumps x +. Float.max 0. (40. -. (Float.abs (x -. 500.) /. 5.)) in
  check "hill" ~within:1.
    (slope_pieces hill [| 0.; 1000. |])
    ~up:30.4 ~down:30.4 ~length:1000.;
  let long x = Float.max 0. (80. -. (0.08 *. Float.abs (x -. 1500.))) in
  check "long hill" ~within:0.5
    (slope_pieces long [| 0.; 3000. |])
    ~up:76.2 ~down:76.2 ~length:3000.;
  (* Two edges have the climbs of both; the same edge the other way, the opposite ones. *)
  let valley x = 0.0004 *. (x -. 500.) *. (x -. 500.) in
  check "valley" ~within:2. (slope_pieces valley line) ~up:100. ~down:100.
    ~length:1000.;
  check "bridge over the valley"
    (slope_pieces ~slope:Bridge valley line)
    ~up:0. ~down:0. ~length:1000.;
  check "tunnel under the hill, 2 m up"
    (slope_pieces ~slope:Bridge (fun x -> hill x +. (0.002 *. x)) line)
    ~up:2. ~down:0. ~length:1000.;
  expect "ferry" (slope_pieces ~slope:Level valley line = []);
  expect "no length" (slope_pieces valley [| 5.; 5. |] = []);
  (* Unknown: flat there, the rest as it is. *)
  check "no heights"
    (slope_pieces (fun _ -> nan) line)
    ~up:0. ~down:0. ~length:1000.;
  check "no heights from 400 m on"
    (slope_pieces (fun x -> if x > 405. then nan else 0.1 *. x) line)
    ~up:40. ~down:0. ~length:1000.;
  check "a cliff"
    (slope_pieces (fun x -> 5. *. x) [| 0.; 10. |])
    ~up:4. ~down:0. ~length:10.;
  (* Antimeridian (+/-180 deg) edge interpolates along the short path across +/-180
     rather than jumping across longitude 0, and profile_of_edge matches pieces. *)
  let seen_lons = ref [] in
  let anti_height ~lon ~lat:_ =
    seen_lons := lon :: !seen_lons;
    let d =
      if lon >= 0 then float (lon - 1_799_990_000)
      else float (lon + 1_800_010_000)
    in
    d *. 0.001
  in
  let anti_lons = [| 1_799_990_000; -1_799_990_000 |]
  and anti_lats = [| 0; 0 |] in
  let anti_len =
    Float.to_int
      (Float.round
         (10.
         *. Geo.distance_m anti_lons.(0) anti_lats.(0) anti_lons.(1)
              anti_lats.(1)))
  in
  let anti_pieces =
    Slope.pieces ~height:anti_height Profile.Ground ~length_dm:anti_len
      ~lons:anti_lons ~lats:anti_lats
      ~source:(anti_height ~lon:anti_lons.(0) ~lat:0)
      ~target:(anti_height ~lon:anti_lons.(1) ~lat:0)
  in
  expect "antimeridian samples stay near +/-180"
    (List.length !seen_lons > 5
    && List.for_all (fun lon -> abs lon >= 1_799_900_000) !seen_lons);
  let anti_prof =
    Slope.profile_of_edge ~height:anti_height Profile.Ground ~length_dm:anti_len
      ~lons:anti_lons ~lats:anti_lats
      ~source:(anti_height ~lon:anti_lons.(0) ~lat:0)
      ~target:(anti_height ~lon:anti_lons.(1) ~lat:0)
  in
  expect "profile_of_edge matches pieces (foot fwd/bwd, bike fwd/bwd)"
    (Slope.time_ds Slope.foot_pace ~backward:false ~speed:45 ~time:1800
       anti_pieces
     = Slope.time_ds_of_profile Slope.foot_pace ~backward:false ~speed:45
         ~time:1800 anti_prof
    && Slope.time_ds Slope.bicycle_pace ~backward:true ~speed:180 ~time:450
         anti_pieces
       = Slope.time_ds_of_profile Slope.bicycle_pace ~backward:true ~speed:180
           ~time:450 anti_prof)

let bridge_tests () =
  let bridge way source target length_dm =
    { Slope.way; source; target; length_dm }
  in
  let heights ?(on_ground = []) bridges ground =
    Slope.between_ends bridges
      ~on_ground:(fun n -> List.mem n on_ground)
      ~ground:(fun n -> List.assoc n ground)
  in
  let check name expected actual =
    expect name
      (List.length expected = List.length actual
      && List.for_all2
           (fun (n, h) (n', h') -> n = n' && near h h')
           expected actual)
  in
  let valley = [ (1, 100.); (2, 20.); (3, 10.); (4, 110.) ] in
  (* One way in three edges, with stairs to the ground in the middle (2). *)
  check "a bridge in pieces"
    [ (2, 105.); (3, 107.5) ]
    (heights ~on_ground:[ 1; 2; 4 ]
       [ bridge 7 1 2 1000; bridge 7 2 3 500; bridge 7 3 4 500 ]
       valley);
  (* Two bridges after each other: on the ground between them, or not. *)
  let two = [ bridge 7 1 2 1000; bridge 8 2 4 1000 ] in
  check "two bridges" [] (heights ~on_ground:[ 1; 2; 4 ] two valley);
  check "a bridge of two ways"
    [ (2, 105.) ]
    (heights ~on_ground:[ 1; 4 ] two valley);
  (* A loop, and a bridge with no end on the ground. *)
  check "loop" [] (heights ~on_ground:[ 1 ] [ bridge 7 1 1 1000 ] valley);
  (* Mixed-length 150-node viaduct chain: exact series-parallel elimination
     solves to machine precision despite 20,000x edge-length ratios. *)
  let chain_n = 150 in
  let seg_dm i = if i mod 2 = 0 then 1 else 20_000 in
  let chain_bridges =
    List.init chain_n (fun i -> bridge 99 (i + 1) (i + 2) (seg_dm i))
  in
  let total_dm =
    List.fold_left
      (fun acc (b : Slope.bridge) -> acc + b.length_dm)
      0 chain_bridges
  in
  let chain_h =
    heights
      ~on_ground:[ 1; chain_n + 1 ]
      chain_bridges
      [ (1, 100.); (chain_n + 1, 200.) ]
  in
  expect "viaduct chain length" (List.length chain_h = chain_n - 1);
  let dist_dm = ref 0 in
  List.iteri
    (fun idx (node, h) ->
      dist_dm := !dist_dm + seg_dm idx;
      let expected_h = 100. +. (100. *. float !dist_dm /. float total_dm) in
      expect
        (Printf.sprintf "viaduct node %d height %.6f vs %.6f" node h expected_h)
        (near ~within:1e-6 h expected_h))
    chain_h;
  (* Degree->=3 bridge core (dense LDLT solver) + degree-2 bypass creating a
     parallel edge during Elim2. Exact harmonic solution:
     h(2)=3.3, h(3)=3.0, h(4)=5.7, h(5)=4.5 for anchors h(1)=0, h(6)=12. *)
  let interchange =
    [
      bridge 10 1 2 100;
      bridge 11 1 3 100;
      bridge 12 2 3 100;
      bridge 13 2 4 100;
      bridge 14 3 4 100;
      bridge 15 2 5 100;
      bridge 16 5 4 100;
      bridge 17 4 6 100;
    ]
  in
  let ih = heights ~on_ground:[ 1; 6 ] interchange [ (1, 0.); (6, 12.) ] in
  check "degree-3 core with Elim2 parallel-edge merge"
    [ (2, 3.3); (3, 3.0); (4, 5.7); (5, 4.5) ]
    ih;
  match heights two (List.map (fun (n, _) -> (n, nan)) valley) with
  | [ (1, a); (2, b); (4, c) ] ->
      expect "no end" (Float.is_nan a && Float.is_nan b && Float.is_nan c)
  | _ -> failwith "no end: unexpected"

(* A tile of zoom 12 and its samples as places. *)
let place x y =
  let q = 4096. *. 256. in
  let lon = (x /. q *. 360.) -. 180.
  and lat =
    Float.atan (Float.sinh (Float.pi *. (1. -. (2. *. y /. q))))
    *. 180. /. Float.pi
  in
  ( Float.to_int (Float.round (lon *. 1e7)),
    Float.to_int (Float.round (lat *. 1e7)) )

let dem_tests () =
  (* Of a height by sample of zoom 12, over the whole world. *)
  let terrain ?(missing = fun _ _ _ -> false) f =
    Dem.of_tiles (fun ~z ~x ~y ->
        if missing z x y then None
        else
          let scale = 1 lsl (12 - z) in
          Some
            (fun i j ->
              f
                (float (((x * 256) + i) * scale))
                (float (((y * 256) + j) * scale))))
  in
  let x0 = 2117. *. 256. and y0 = 1400. *. 256. in
  let at t x y =
    let lon, lat = place x y in
    Dem.reader t ~lon ~lat
  in
  let below_12 z _ _ = z < 12 in
  let same ?within name a b =
    if not (near ?within a b) then
      failwith (Printf.sprintf "%s: %f, expected %f" name a b)
  in
  (* The average keeps a slope as it is, across the edges of the tiles too. *)
  let slope x y = 500. +. ((x -. x0) *. 2.) -. (y -. y0) in
  let t = terrain ~missing:below_12 slope in
  List.iter
    (fun (x, y) ->
      same ~within:0.01 "slope"
        (at t (x0 +. x) (y0 +. y))
        (slope (x0 +. x) (y0 +. y)))
    [ (0., 0.); (0.5, 100.25); (255.9, 255.9); (256., 256.); (256.1, 3.) ];
  (* Coarser tiles where there is none at 12. *)
  same ~within:0.01 "from zoom 9"
    (at (terrain ~missing:(fun z _ _ -> z > 9) slope) (x0 +. 77.) (y0 +. 13.))
    (slope (x0 +. 77.) (y0 +. 13.));
  (* A single sample is spread, equally on both sides of an edge. *)
  let peak =
    terrain ~missing:below_12 (fun x y ->
        if x = x0 && y = y0 +. 9. then 100. else 0.)
  in
  let h d = at peak (x0 +. d) (y0 +. 9.) in
  expect "peak" (h 0. > h 1. && h 1. > h 2. && h 0. < 20.);
  same ~within:0.001 "peak: both sides" (h (-1.)) (h 1.);
  (* Noise of 3 m from a sample to the next. *)
  let noise x y =
    let k = Hashtbl.hash (x, y) land 1023 in
    float k /. 512. *. 3.
  in
  let noisy = terrain ~missing:below_12 noise in
  for i = 0 to 100 do
    same ~within:1.5 "noise" (at noisy (x0 +. float i) (y0 +. 50.)) 3.
  done;
  (* No tile: unknown there; its neighbours do without. *)
  let holed =
    terrain ~missing:(fun z x _ -> z < 12 || x = 2118) (fun _ _ -> 7.)
  in
  expect "missing tile" (Float.is_nan (at holed (x0 +. 300.) y0));
  same "beside a missing tile" (at holed (x0 +. 255.) y0) 7.;
  (* The world's edges. *)
  let world = terrain (fun _ _ -> 7.) in
  same "antimeridian" (Dem.reader world ~lon:(-1_800_000_000) ~lat:0) 7.;
  same "antimeridian, east" (Dem.reader world ~lon:1_800_000_000 ~lat:0) 7.;
  expect "pole" (Float.is_nan (Dem.reader world ~lon:0 ~lat:899_000_000));
  (* The same heights in any order, once tiles have been forgotten and read again. *)
  let first = at noisy x0 y0 in
  for i = 1 to 200 do
    ignore (at noisy (x0 +. float (i * 256)) y0 : float)
  done;
  expect "same again" (at noisy x0 y0 = first);
  (* Coarse tile caching + multi-domain Dem reader determinism. *)
  let coarse = terrain ~missing:(fun z _ _ -> z > 9) slope in
  let pts =
    Array.init 200 (fun i ->
        place (x0 +. float (i * 37 mod 1024)) (y0 +. float (i * 53 mod 1024)))
  in
  let r1 = Dem.reader coarse in
  let expected = Array.map (fun (lon, lat) -> r1 ~lon ~lat) pts in
  let decoded_once = Dem.decoded coarse in
  expect "coarse zoom-9 tiles cached" (decoded_once <= 9);
  let results =
    Array.init 4 (fun _ ->
        Domain.spawn (fun () ->
            let r = Dem.reader coarse in
            Array.map (fun (lon, lat) -> r ~lon ~lat) pts))
    |> Array.map Domain.join
  in
  Array.iter
    (fun got ->
      Array.iteri
        (fun i h ->
          expect "parallel Dem bit-exact"
            (Int64.equal (Int64.bits_of_float h)
               (Int64.bits_of_float expected.(i))))
        got)
    results;
  expect "no redundant coarse decodes on cache hit"
    (Dem.decoded coarse = decoded_once);
  (* Malformed turn restriction with >64 members is rejected cleanly without blow-up. *)
  let huge_members =
    List.init 70 (fun i -> (Restriction.From, i + 1))
    @ [ (Restriction.Via_node, 1); (Restriction.To, 100) ]
  in
  let huge_edges =
    List.init 100 (fun i ->
        {
          Restriction.way = i + 1;
          piece = 0;
          source = 1;
          target = i + 2;
          forward = true;
          backward = true;
        })
  in
  expect "malformed huge restriction returns empty"
    (Restriction.sequences ~u_turn:false ~members:huge_members ~edges:huge_edges
    = []);
  (* Turn restriction regression tests:
     1) from = to on a oneway way passing through via with only_straight_on
        must emit the straight-on pair (not 0 sequences).
     2) from = to on a two-way way passing through via with only_straight_on
        must emit straight-on pairs (NOT U-turns), while no_u_turn emits U-turns.
     3) unordered/reversed multi-via-way [v2; v1] must still emit the path.
     4) multiple via nodes or mixed via node + via way must be dropped. *)
  let mk_edge way piece source target forward backward =
    { Restriction.way; piece; source; target; forward; backward }
  in
  let oneway_edges =
    [ mk_edge 10 0 1 2 true false; mk_edge 10 1 2 3 true false ]
  in
  let m_self =
    [ (Restriction.From, 10); (Restriction.Via_node, 2); (Restriction.To, 10) ]
  in
  let seq_ow_straight =
    Restriction.sequences ~u_turn:false ~members:m_self ~edges:oneway_edges
  in
  expect "oneway from=to only_straight_on emits straight sequence"
    (List.length seq_ow_straight = 1
    &&
    match List.hd seq_ow_straight with
    | [ a; b ] ->
        a.edge.piece = 0 && (not a.reversed) && b.edge.piece = 1
        && not b.reversed
    | _ -> false);
  let twoway_edges =
    [ mk_edge 10 0 1 2 true true; mk_edge 10 1 2 3 true true ]
  in
  let seq_tw_straight =
    Restriction.sequences ~u_turn:false ~members:m_self ~edges:twoway_edges
  in
  expect "twoway from=to only_straight_on emits straight pairs, not U-turns"
    (List.length seq_tw_straight = 2
    && List.for_all
         (function
           | [ (a : Restriction.step); b ] -> a.edge.piece <> b.edge.piece
           | _ -> false)
         seq_tw_straight);
  let seq_tw_uturn =
    Restriction.sequences ~u_turn:true ~members:m_self ~edges:twoway_edges
  in
  expect "twoway from=to no_u_turn emits U-turn pairs"
    (List.length seq_tw_uturn = 2
    && List.for_all
         (function
           | [ (a : Restriction.step); b ] ->
               a.edge.piece = b.edge.piece && a.reversed <> b.reversed
           | _ -> false)
         seq_tw_uturn);
  (* Unordered via_ways [22; 21] connecting from=20 (1->2) via 21 (2->3) and 22 (3->4) to=23 (4->5). *)
  let via_edges =
    [
      mk_edge 20 0 1 2 true true;
      mk_edge 21 0 2 3 true true;
      mk_edge 22 0 3 4 true true;
      mk_edge 23 0 4 5 true true;
    ]
  in
  let seq_unordered =
    Restriction.sequences ~u_turn:false
      ~members:
        [
          (Restriction.From, 20);
          (Restriction.Via_way, 22);
          (Restriction.Via_way, 21);
          (Restriction.To, 23);
        ]
      ~edges:via_edges
  in
  expect "unordered multi-via-way emits 4-edge sequence"
    (List.length seq_unordered = 1 && List.length (List.hd seq_unordered) = 4);
  expect "multiple via nodes rejected"
    (Restriction.sequences ~u_turn:false
       ~members:
         [
           (Restriction.From, 20);
           (Restriction.Via_node, 2);
           (Restriction.Via_node, 3);
           (Restriction.To, 21);
         ]
       ~edges:via_edges
    = []);
  expect "mixed via_way and via_node rejected"
    (Restriction.sequences ~u_turn:false
       ~members:
         [
           (Restriction.From, 20);
           (Restriction.Via_way, 21);
           (Restriction.Via_node, 2);
           (Restriction.To, 22);
         ]
       ~edges:via_edges
    = []);
  (* Profile regressions: motorroad=yes, contraflow cycleways, directional on_track, lanes=02. *)
  let way_of tags =
    let s =
      Array.map
        (fun k ->
          List.fold_left
            (fun acc (k', v) ->
              if not (String.equal k k') then acc
              else
                match acc with
                | Some v0 when String.compare v0 v <= 0 -> acc
                | _ -> Some v)
            None tags)
        Profile.way_keys
    in
    Profile.way_of_slots s
  in
  let mr = way_of [ ("highway", "trunk"); ("motorroad", "yes") ] in
  expect "motorroad=yes blocks default bike and foot, allows car"
    (Option.is_some mr.car.forward
    && Option.is_none mr.bicycle.forward
    && Option.is_none mr.foot.forward);
  let mr_bike =
    way_of [ ("highway", "trunk"); ("motorroad", "yes"); ("bicycle", "yes") ]
  in
  expect "motorroad=yes with explicit bicycle=yes allows bike"
    (Option.is_some mr_bike.bicycle.forward
    && Option.is_none mr_bike.foot.forward);
  let opp_bus =
    way_of
      [
        ("highway", "residential");
        ("oneway", "yes");
        ("cycleway", "opposite_share_busway");
      ]
  in
  expect "opposite_share_busway opens contraflow bicycle"
    (Option.is_some opp_bus.bicycle.forward
    && Option.is_some opp_bus.bicycle.backward);
  let modern_contra =
    way_of
      [
        ("highway", "residential");
        ("oneway", "yes");
        ("cycleway:left", "lane");
        ("cycleway:left:oneway", "-1");
      ]
  in
  expect "cycleway:left=lane + cycleway:left:oneway=-1 opens contraflow bicycle"
    (Option.is_some modern_contra.bicycle.forward
    && Option.is_some modern_contra.bicycle.backward);
  let one_side_track =
    way_of
      [
        ("highway", "residential");
        ("surface", "cobblestone");
        ("cycleway:right", "track");
      ]
  in
  expect
    "single-sided cycleway:right=track only exempts forward direction from \
     cobblestone"
    (one_side_track.bicycle.forward = Some 180
    && one_side_track.bicycle.backward = Some 80);
  let pad_lanes = way_of [ ("highway", "primary"); ("lanes", "02") ] in
  let plain_lanes = way_of [ ("highway", "primary"); ("lanes", "2") ] in
  expect "zero-padded lanes=02 equals lanes=2 (not wide)"
    (pad_lanes.traffic = plain_lanes.traffic
    && pad_lanes.stress = plain_lanes.stress);
  (* Geo.length_dm_sub bounds check. *)
  expect "Geo.length_dm_sub rejects out-of-bounds len"
    (try
       ignore (Geo.length_dm_sub [| 0; 1 |] [| 0; 1 |] ~len:3);
       false
     with Invalid_argument _ -> true)

(* A pack whose tiles are all flat, which needs no decoder. *)
let dem_pack_tests () =
  let file = Filename.temp_file "flat" ".dempack" in
  Fun.protect ~finally:(fun () -> Sys.remove file) @@ fun () ->
  let b = Buffer.create 256 in
  let u8 = Buffer.add_uint8 b and u16 = Buffer.add_uint16_le b in
  let u32 v = Buffer.add_int32_le b (Int32.of_int v)
  and u64 v = Buffer.add_int64_le b (Int64.of_int v) in
  (* The tiles of zoom 1 are 1 to 4: north-west, south-west, south-east, north-east. *)
  Buffer.add_string b "DEMPACK2";
  u8 1;
  u8 1;
  u16 256;
  u8 2;
  u8 0;
  u16 1024;
  u32 1;
  u32 2;
  u64 96;
  u64 (96 + 72);
  u64 0;
  u32 3;
  u32 0;
  u64 0;
  u32 1;
  u32 5;
  u32 0;
  u32 2;
  Buffer.add_string b (String.make 16 'k');
  let run id count height =
    u32 id;
    u32 count;
    Buffer.add_int64_le b
      (Int64.logor Int64.min_int
         (Int64.logand 0xFFFF_FFFFL
            (Int64.of_int32 (Int32.bits_of_float height))));
    u32 0;
    Buffer.add_string b (String.make 16 '\000')
  in
  run 1 1 120.;
  run 3 2 (-3.5);
  Out_channel.with_open_bin file (fun oc -> Buffer.output_buffer oc b);
  let dem = Dem.open_packs ~tool:"/nonexistent" [ file ] in
  let height lon lat =
    Dem.reader dem ~lon:(lon * 10_000_000) ~lat:(lat * 10_000_000)
  in
  expect "north-west" (near (height (-90) 45) 120.);
  expect "south-west: no tile" (Float.is_nan (height (-90) (-45)));
  expect "south-east" (near (height 90 (-45)) (-3.5));
  expect "north-east" (near (height 90 45) (-3.5));
  Dem.close dem;
  Out_channel.with_open_bin file (fun oc -> output_string oc "DEMPACK1");
  match Dem.open_packs [ file ] with
  | _ -> failwith "a bad pack accepted"
  | exception Failure _ -> ()

(* ---- The data files ---- *)

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

(* With the heights of terrain packs: both extractions, on 1 and 4 domains. *)
let check_slopes ~name ~packs db file =
  if packs <> [] then begin
    let dem = Dem.open_packs packs in
    Fun.protect ~finally:(fun () ->
        Dem.close dem;
        Engine.Config.set_domains 1)
    @@ fun () ->
    let heights () = Dem.reader dem in
    let base = Extract.base_of_db db in
    let expected = of_reference (Ref.of_pbf ~height:(heights ()) file) in
    let check how (vertices, edges) =
      match compare_graphs ~name expected (of_tables ~vertices ~edges) with
      | Ok () ->
          Printf.printf "ok: %s with slopes, %s: same as the reference\n%!" name
            how
      | Error msg ->
          print_endline msg;
          exit 1
    in
    let r = Extract.run ~heights Extract.in_memory base in
    check "in stages" (r.vertices, r.edges);
    List.iter
      (fun d ->
        Engine.Config.set_domains d;
        let r = Extract.run_compact ~heights Extract.in_memory base in
        check (Printf.sprintf "compact, %d domains" d) (r.vertices, r.edges))
      [ 1; 4 ]
  end

let check_restrictions ~name db file reference (r : Extract.result) =
  let relations = Ref.relations_of_pbf file in
  let expected = Ref.turn_restrictions ~relations reference in
  let check how ~edges ~restrictions =
    match
      compare_restrictions ~name expected
        (restrictions_of_tables ~edges ~restrictions)
    with
    | Ok () -> ()
    | Error msg ->
        print_endline (how ^ ": " ^ msg);
        exit 1
  in
  check "in stages" ~edges:r.edges ~restrictions:r.restrictions;
  Fun.protect
    ~finally:(fun () -> Engine.Config.set_domains 1)
    (fun () ->
      List.iter
        (fun d ->
          Engine.Config.set_domains d;
          let r =
            Extract.run_compact Extract.in_memory (Extract.base_of_db db)
          in
          check
            (Printf.sprintf "compact, %d domains" d)
            ~edges:r.edges ~restrictions:r.restrictions)
        [ 1; 4 ]);
  Printf.printf
    "ok: %s: %d relations of turn restrictions, %d turns of cars: same as the \
     reference\n\
     %!"
    name (List.length relations) (List.length expected)

let check_file ~packs file =
  let name = Filename.basename file in
  if not (Sys.file_exists file) then
    Printf.printf "SKIP: %s (no data file)\n%!" name
  else begin
    let dir = Filename.temp_file "test_routing" ".db" in
    Sys.remove dir;
    Fun.protect
      ~finally:(fun () -> remove dir)
      (fun () ->
        let db = Db.create dir in
        ignore (Osm_base.load db file : Osm_base.stats);
        let c0 = Sys.time () in
        let r = Extract.run (Extract.in_db db) (Extract.base_of_db db) in
        let c1 = Sys.time () in
        let reference = Ref.of_pbf file in
        let expected = of_reference reference in
        let c2 = Sys.time () in
        let actual = of_tables ~vertices:r.vertices ~edges:r.edges in
        check_restrictions ~name db file reference r;
        (* Way nodes of routable ways missing from the extract. *)
        let dangling =
          let open Osm_base in
          Q.scan (Way_nodes.table db)
          |> Q.semi_join
               ~on:[ (Way_nodes.way, Route_tables.Ways.way) ]
               (Q.scan r.ways)
          |> Q.anti_join
               ~on:[ (Way_nodes.node, Nodes.id) ]
               (Q.scan (Nodes.table db))
          |> Q.group_by [] [ Agg.count ]
          |> Q.to_rows
        in
        match
          ( compare_graphs ~name expected actual,
            check_export ~name reference ~vertices:r.vertices ~edges:r.edges,
            check_routing_pack ~name ~vertices:r.vertices ~edges:r.edges
              ~restrictions:r.restrictions )
        with
        | Ok (), Ok arcs, Ok ps ->
            check_slopes ~name ~packs db file;
            Printf.printf
              "ok: %s: routing pack: %d edges, %d shape points, %d segments; \
               arcs, shapes and segments agree with the tables\n\
               %!"
              name ps.edges ps.shape_points ps.segments;
            Printf.printf
              "ok: %s: same %d vertices (and dense ids), same %d edges (way, \
               ends, length, times, shape) as the reference; exported file: \
               same %d arcs; route rows with a missing node: %s; extraction \
               %.2f s CPU, reference %.2f s CPU\n\
               %!"
              name
              (List.length actual.vertices)
              (List.length actual.edges) arcs
              (match dangling with [ [ v ] ] -> Value.to_string v | _ -> "?")
              (c1 -. c0) (c2 -. c1)
        | Error msg, _, _ | _, Error msg, _ | _, _, Error msg ->
            print_endline msg;
            exit 1)
  end

let unit name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit (fun () ->
      f ();
      true)

module Astring_like = struct
  let contains s sub =
    let n = String.length sub in
    let rec go i =
      i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
    in
    go 0
end

(* Profile group specs, and packs of an older format refused with a clear message. *)
let group_tests () =
  let profiles = [| "car"; "bicycle"; "foot" |] in
  let ok spec expected =
    let g = Route_pack.parse_groups spec profiles in
    if g <> expected then
      failwith (Printf.sprintf "groups %s: unexpected result" spec)
  in
  ok "car;bicycle,foot,length" [| 0; 1; 1; 1 |];
  ok "car;bicycle;foot,length" [| 0; 1; 2; 2 |];
  ok "car;bicycle,foot" [| 0; 1; 1 |];
  ok "car,bicycle,foot,length" [| 0; 0; 0; 0 |];
  ok "length,car;bicycle,foot" [| 0; 1; 1; 0 |];
  List.iter
    (fun spec ->
      match Route_pack.parse_groups spec profiles with
      | _ -> failwith (Printf.sprintf "groups %s: accepted" spec)
      | exception Failure _ -> ())
    [
      "car;bicycle";
      "car;car,bicycle,foot";
      "car;length;bicycle,foot";
      "car;bike,foot";
    ];
  let old version magic read =
    let b =
      Bytes.to_string (Map_format.Container.to_bytes ~magic ~version [])
    in
    match read (Map_format.Container.source_of_string b) with
    | _ -> failwith "an older pack accepted"
    | exception Map_format.Container.Format_error msg ->
        if not (Astring_like.contains msg "rebuild") then
          failwith ("older pack: unclear message: " ^ msg)
  in
  old 1 Route_pack.magic (fun s -> ignore (Route_pack.read_header s));
  old 2 Route_pack.cells_magic (fun s ->
      ignore (Route_pack.read_cells_manifest s));
  old 6 Route_pack.cells_magic (fun s ->
      ignore (Route_pack.read_cells_manifest s))

(* Chunk offsets past 2 GiB and 4 GiB (France's chunks file: 4.4 GB) come out exact. The
   browser build has 32-bit ints, so the offset must stay a float: an int offset
   overflowed there and the client requested the whole file. *)
let chunk_range_tests () =
  let frame : Map_pack.frame =
    {
      origin_x = 0.;
      origin_y = 0.;
      min_x = 0.;
      min_y = 0.;
      max_x = 1.;
      max_y = 1.;
      units_per_metre = 1.;
    }
  in
  let offsets =
    [| 0.; 2147483000.; 2147484000.; 4294967000.; 4412270000.; 4412270972. |]
  in
  let chunks =
    Array.init 5 (fun i ->
        Some
          {
            Route_pack.ck_kind = 3;
            ck_arg0 = i;
            ck_arg1 = 0;
            ck_offset = offsets.(i);
            ck_length = int_of_float (offsets.(i + 1) -. offsets.(i));
            ck_hash = String.make 16 '\000';
          })
  in
  let m : Route_pack.cells_manifest =
    {
      c_frame = frame;
      c_profiles = [||];
      c_metric_group = [||];
      c_time_metric = [||];
      c_groups = 0;
      c_group_first_piece = [||];
      c_group_pieces = [||];
      c_group_first_cell = [||];
      c_group_cells = [||];
      c_group_first_page = [||];
      c_group_pages = [||];
      c_pieces_arr = [||];
      c_cells_arr = [||];
      c_pages = [||];
      c_page_loaded = [||];
      c_chunks = chunks;
      c_pieces = 0;
      c_cells = 0;
      c_edges = 0;
      c_points = 0.;
      c_max_edge_points = 0;
      c_chunks_bytes = offsets.(5);
      c_chunk_parts = [||];
      c_data = None;
      c_index_bytes = 0.;
      c_bytes = 0;
    }
  in
  if Route_pack.chunk_count m <> 5 then failwith "chunk_count";
  let expect chunk off len =
    let o, l = Route_pack.chunk_range m chunk in
    if o <> off || l <> len then
      failwith
        (Printf.sprintf "chunk %d: %.0f+%d, expected %.0f+%d" chunk o l off len)
  in
  expect 0 0. 2147483000;
  expect 1 2147483000. 1000;
  expect 2 2147484000. 2147483000;
  expect 3 4294967000. 117303000;
  expect 4 4412270000. 972

(* A manifest that names its data. *)
let named_manifest_tests () =
  let open Bigarray in
  let u32 l =
    Map_format.Container.U32
      (Array1.of_array int32 c_layout (Array.of_list (List.map Int32.of_int l)))
  and f64 l =
    Map_format.Container.F64
      (Array1.of_array float64 c_layout (Array.of_list l))
  in
  let ints name = (name, u32 []) in
  let manifest ?(version = Route_pack.plain_version) extra =
    Bytes.to_string
      (Map_format.Container.to_bytes ~magic:Route_pack.cells_magic ~version
         ([
            ("frame", f64 [ 0.; 0.; 0.; 0.; 1.; 1.; 1. ]);
            ("profiles", Bytes "");
            ("sizes", u32 [ 0; 0; 0; 1; 0; 0; 0; 0; 0; 0; 0; 0; 50; 0; 1000; 0 ]);
            ("metric_group", u32 [ 0 ]);
            ("chunk_kind", Bytes "");
            ("chunk_offset", f64 []);
            ("chunk_hash", Bytes "");
            ("piece_metric_first", u32 [ 0 ]);
            ("piece_geom_first", u32 [ 0 ]);
          ]
         @ List.map ints
             [
               "group";
               "piece_parent";
               "piece_nodes";
               "piece_arcs";
               "piece_chunk";
               "piece_metric_chunk";
               "piece_geom_chunk";
               "chunk_id";
               "chunk_arg0";
               "chunk_arg1";
               "chunk_len";
             ]
         @ extra))
  in
  let named ?(version = Route_pack.named_version) ?(extra = []) name =
    manifest ~version (("data_file", Map_format.Container.Bytes name) :: extra)
  in
  let read s =
    Route_pack.read_cells_manifest (Map_format.Container.source_of_string s)
  in
  let version s = Int32.to_int (String.get_int32_le s 8) in
  let refused what s =
    match read s with
    | _ -> failwith (what ^ ": accepted")
    | exception Map_format.Container.Format_error _ -> ()
  in
  let files ?(query = "") what s ~manifest expected =
    let index, chunks = Route_pack.cells_files (read s) ~manifest in
    if
      index <> expected ^ ".rcellsidx" ^ query
      || chunks <> expected ^ ".rchunks" ^ query
    then failwith (Printf.sprintf "%s: %s, %s" what index chunks)
  in
  let plain = manifest [] in
  if Option.is_some (read plain).c_data then failwith "a name from nowhere";
  files "no name" plain ~manifest:"https://a.b/data/france.rcells"
    "https://a.b/data/france";
  (match
     Route_pack.cells_files (read plain) ~manifest:"data/france.rcells?v=1.2/3"
   with
  | "data/france.rcellsidx?v=1.2/3", "data/france.rchunks?v=1.2/3" -> ()
  | a, b -> failwith (a ^ ", " ^ b));
  let name = "france-20261222.rchunks" in
  List.iter
    (fun (extra, parts) ->
      let s = named ~extra name in
      let m = read s in
      if m.c_data <> Some name || m.c_chunk_parts <> parts then
        failwith "named: not read back";
      files "named" s ~manifest:"data/france.rcells" "data/france-20261222";
      files "named, a query" s
        ~manifest:"https://a.b/data/france.rcells?v=1/2#3"
        "https://a.b/data/france-20261222";
      files "named, here" s ~manifest:"france.rcells" "./france-20261222")
    [ ([], [||]); ([ ("chunk_parts", f64 [ 400.; 700. ]) ], [| 400.; 700. |]) ];
  (* Planet-scale c_points >= 2^31 (negative as signed i32) parses as unsigned float. *)
  let big_points_s =
    let sizes =
      Map_format.Container.U32
        (Array1.of_array int32 c_layout
           [|
             0l;
             0x9502_F900l;
             0l;
             1l;
             0l;
             0l;
             0l;
             0l;
             0l;
             0l;
             0l;
             0l;
             50l;
             0l;
             1000l;
             0l;
           |])
    in
    Bytes.to_string
      (Map_format.Container.to_bytes ~magic:Route_pack.cells_magic
         ~version:Route_pack.cells_version
         ([
            ("frame", f64 [ 0.; 0.; 0.; 0.; 1.; 1.; 1. ]);
            ("profiles", Bytes "");
            ("sizes", sizes);
            ("metric_group", u32 [ 0 ]);
            ("chunk_kind", Bytes "");
            ("chunk_offset", f64 []);
            ("chunk_hash", Bytes "");
            ("piece_metric_first", u32 [ 0 ]);
            ("piece_geom_first", u32 [ 0 ]);
          ]
         @ List.map ints
             [
               "group";
               "piece_parent";
               "piece_nodes";
               "piece_arcs";
               "piece_chunk";
               "piece_metric_chunk";
               "piece_geom_chunk";
               "chunk_id";
               "chunk_arg0";
               "chunk_arg1";
               "chunk_len";
             ]))
  in
  let big_m = read big_points_s in
  if big_m.c_points <> 2_500_000_000. then
    failwith
      (Printf.sprintf "c_points %.0f, expected 2500000000" big_m.c_points);
  (* With turn restrictions, the same version with a name and without. *)
  let restricted = Route_pack.cells_version in
  let s = manifest ~version:restricted [] in
  if Option.is_some (read s).c_data then failwith "9: a name from nowhere";
  files "9, no name" s ~manifest:"data/france.rcells?v=1" "data/france"
    ~query:"?v=1";
  let s = named ~version:restricted name in
  if (read s).c_data <> Some name then failwith "9, named: not read back";
  files "9, named" s ~manifest:"data/france.rcells?v=1" "data/france-20261222";
  refused "a later version" (manifest ~version:(restricted + 1) []);
  let good =
    [ "a.rchunks"; "\xc3\x8ele.rchunks"; String.make 247 'a' ^ ".rchunks" ]
  and bad =
    [
      "";
      ".rchunks";
      "france";
      "france.chunks";
      "../france.rchunks";
      "/etc/france.rchunks";
      "a\\france.rchunks";
      "https:france.rchunks";
      "france?.rchunks";
      "france#.rchunks";
      "france%2f.rchunks";
      "fran ce.rchunks";
      "france\n.rchunks";
      "france\000.rchunks";
      "france\127.rchunks";
      "france\255.rchunks";
      ".france.rchunks";
      String.make 248 'a' ^ ".rchunks";
    ]
  in
  List.iter
    (fun s ->
      if (read (named s)).c_data <> Some s then failwith ("refused: " ^ s))
    good;
  List.iter
    (fun s ->
      refused (Printf.sprintf "%S" s) (named s);
      refused (Printf.sprintf "9: %S" s) (named ~version:restricted s))
    bad;
  refused "the version without the name"
    (manifest ~version:Route_pack.named_version []);
  refused "the name without the version"
    (named ~version:Route_pack.plain_version name);
  refused "a name of another type"
    (manifest ~version:Route_pack.named_version [ ("data_file", u32 [ 1 ]) ]);
  (* Huge ng must be refused cleanly without 8 * ng int overflow. *)
  refused "sizes ng too large"
    (Bytes.to_string
       (Map_format.Container.to_bytes ~magic:Route_pack.cells_magic
          ~version:Route_pack.cells_version
          [
            ("frame", f64 [ 0.; 0.; 0.; 0.; 1.; 1.; 1. ]);
            ("profiles", Bytes "");
            ( "sizes",
              u32 [ 0; 0; 0; 1; 0; 1 lsl 27; 0; 0; 0; 0; 0; 0; 50; 0; 1000; 0 ]
            );
          ]));
  (* What a client from before does. *)
  (match
     Map_format.Container.read ~magic:Route_pack.cells_magic
       ~version:Route_pack.plain_version
       (Map_format.Container.source_of_string (named name))
   with
  | _ -> failwith "an older client reads a named manifest"
  | exception Map_format.Container.Format_error _ -> ());
  (* Damaged anywhere: refused, or read with a good name. *)
  let st = Random.State.make [| 7 |] in
  let s = named name in
  for _ = 1 to 20_000 do
    let b = Bytes.of_string s in
    for _ = 0 to Random.State.int st 3 do
      Bytes.set b
        (Random.State.int st (Bytes.length b))
        (Char.chr (Random.State.int st 256))
    done;
    let n =
      if Random.State.int st 10 = 0 then Random.State.int st 1000 else 0
    in
    let b = Bytes.sub_string b 0 (Bytes.length b - n) in
    match read b with
    | { c_data = Some s; _ } when Map_format.Parts.is_name s -> ()
    | { c_data = None; _ } when version b = restricted -> ()
    | _ -> failwith "a damaged manifest: read without a good name"
    | exception Map_format.Container.Format_error _ -> ()
  done

(* Multi-stripe CSR test: exercises both direct-scan (<= 4 stripes) and bucketed (> 4
   stripes) paths on 1 and 4 domains and verifies byte-for-byte identity with in-memory. *)
let striped_bucketed_csr_test () =
  Fun.protect
    ~finally:(fun () -> Engine.Config.set_domains 1)
    (fun () ->
      let n_nodes = 400 in
      let nodes =
        List.init n_nodes (fun i ->
            {
              Ref.id = i + 1;
              lon = 74_200_000 + (i * 100);
              lat = 437_300_000 + (i mod 20 * 100);
              tags = [];
            })
      in
      let ways =
        List.init 250 (fun w ->
            let a = (w mod (n_nodes - 2)) + 1 in
            let b = (((w * 7) + 3) mod (n_nodes - 2)) + 1 in
            let c = (((w * 13) + 5) mod (n_nodes - 2)) + 1 in
            let a = if a = b then a + 1 else a in
            let c = if c = b then (c mod (n_nodes - 1)) + 1 else c in
            let tags =
              if w mod 3 = 0 then
                [ ("highway", "residential"); ("oneway", "yes") ]
              else [ ("highway", "primary") ]
            in
            way ~tags (w + 1) [ a; b; c ])
      in
      let r = extract_tables ~nodes ~ways in
      let f_mem = Filename.temp_file "csr_mem" ".graph" in
      let f_str = Filename.temp_file "csr_str" ".graph" in
      let ae_mem = Filename.temp_file "csr_ae_mem" ".bin" in
      let ae_str = Filename.temp_file "csr_ae_str" ".bin" in
      Fun.protect
        ~finally:(fun () ->
          List.iter
            (fun f -> try Sys.remove f with Sys_error _ -> ())
            [ f_mem; f_str; ae_mem; ae_str ])
        (fun () ->
          Engine.Config.set_domains 1;
          let st_ref, er_ref, n_ref =
            Graph_file.write_with_edge_map ~arc_edge_file:ae_mem
              ~vertices:r.vertices ~edges:r.edges f_mem
          in
          let b_ref = In_channel.with_open_bin f_mem In_channel.input_all in
          let ae_ref = In_channel.with_open_bin ae_mem In_channel.input_all in
          List.iter
            (fun (d, sb) ->
              Engine.Config.set_domains d;
              let st, er, n =
                Graph_file.write_with_edge_map ~stripe_bytes:sb
                  ~arc_edge_file:ae_str ~vertices:r.vertices ~edges:r.edges
                  f_str
              in
              let b = In_channel.with_open_bin f_str In_channel.input_all in
              let ae = In_channel.with_open_bin ae_str In_channel.input_all in
              if
                st <> st_ref || n <> n_ref
                || (not (String.equal b b_ref))
                || not (String.equal ae ae_ref)
              then
                failwith
                  (Printf.sprintf
                     "striped CSR mismatch (domains=%d stripe_bytes=%d)" d sb);
              for i = 0 to Bigarray.Array1.dim er_ref - 1 do
                if not (Int32.equal er_ref.{i} er.{i}) then
                  failwith
                    (Printf.sprintf
                       "striped edge_rows mismatch (domains=%d stripe_bytes=%d)"
                       d sb)
              done)
            [ (1, 16_384); (4, 16_384); (1, 1024); (4, 1024) ]))

let antipodal_geo_test () =
  let d = Geo.distance_m 0 0 1_800_000_000 0 in
  if not (Float.is_finite d && d > 20_000_000. && d < 20_030_000.) then
    failwith (Printf.sprintf "antipodal distance_m = %g" d);
  let dm = Geo.length_dm_sub [| 0; 1_800_000_000 |] [| 0; 0 |] ~len:2 in
  if dm < 200_000_000 || dm > 200_300_000 then
    failwith (Printf.sprintf "antipodal length_dm_sub = %d" dm)

let osmroute_v5_tests () =
  let open Bigarray in
  let check name cond = if not cond then failwith name in
  (* quantise_grid exactness including far-origin coordinates (> 2^20 m). *)
  List.iter
    (fun (v, expected) ->
      let q = Routing_pack.quantise_grid v in
      check
        (Printf.sprintf "quantise_grid %g = %ld (got %ld)" v expected q)
        (Int32.equal q expected))
    [
      (-0.04, 0l);
      (0.04, 0l);
      (-0.06, -1l);
      (1234.56, 12346l);
      (-7.25, -73l);
      (18_000_000.3, 180_000_003l);
      (-18_000_000.7, -180_000_007l);
    ];
  (* Far-origin pack: origin at (0, 0), nodes at ~162 deg E (x ~ 18,033 km)
     preserve exact 0.1 m coordinates in v5 and streaming matches in-memory. *)
  let nodes =
    [
      { Ref.id = 1; lon = 1_620_000_000; lat = 0; tags = [] };
      { Ref.id = 2; lon = 1_620_000_030; lat = 0; tags = [] };
      { Ref.id = 3; lon = 1_620_000_090; lat = 100; tags = [] };
    ]
  and ways = [ way 1 [ 1; 2; 3 ] ] in
  let r = extract_tables ~nodes ~ways in
  let frame : Map_pack.frame =
    {
      origin_x = 0.;
      origin_y = 0.;
      min_x = 0.;
      min_y = 0.;
      max_x = 20_000_000.;
      max_y = 1000.;
      units_per_metre = 1.;
    }
  in
  let pack, _ =
    Routing_pack.build ~frame ~groups:Routing_pack.default_groups
      ~cch:(fun g ~open_ ~restrictions:_ ->
        ( Printf.sprintf "cch of %d for %s" (String.length g)
            (String.concat "," open_),
          "",
          "" ))
      ~vertices:r.vertices ~edges:r.edges ()
  in
  (* Points 0 and 1 are ~0.33 m apart at x ~ 18,033 km (f32 ULP is 2.0 m!). *)
  let x0 = pack.shape_xy.{0} and x1 = pack.shape_xy.{2} in
  check "far-origin 0.3 m separation preserved in i32 shape_xy"
    (Int32.abs (Int32.sub x1 x0) >= 3l && Int32.abs (Int32.sub x1 x0) <= 4l);
  (* Force streaming write_shapes_streaming + write_snap_segments_streaming and
     verify byte-for-byte identity with Route_pack.to_bytes. *)
  let prev_budget = Engine.Config.memory_budget () in
  let streamed =
    let out = Filename.temp_file "test_routing_stream" ".routing" in
    Fun.protect
      ~finally:(fun () ->
        Engine.Config.set_memory_budget prev_budget;
        try Sys.remove out with Sys_error _ -> ())
      (fun () ->
        Engine.Config.set_memory_budget (Some 1);
        let cch ~threads:_ ~graph ~open_ ~turns:_ file =
          let g = In_channel.with_open_bin graph In_channel.input_all in
          Out_channel.with_open_bin file (fun oc ->
              Out_channel.output_string oc
                (Printf.sprintf "cch of %d for %s" (String.length g)
                   (String.concat "," open_)))
        in
        ignore
          (Routing_pack.write ~frame ~groups:Routing_pack.default_groups ~cch
             ~vertices:r.vertices ~edges:r.edges ~tmp:out out);
        In_channel.with_open_bin out In_channel.input_all)
  in
  check "streaming OSMROUTE v5 matches Route_pack.to_bytes"
    (String.equal streamed (Bytes.to_string (Route_pack.to_bytes pack)));
  (* Backwards-compatible reading of legacy OSMROUTE v3 and v4 containers. *)
  let make_legacy version =
    let u32_arr a = Array1.of_array int32 c_layout a in
    let f32_arr a = Array1.of_array float32 c_layout a in
    Map_format.Container.to_bytes ~magic:Route_pack.magic ~version
      [
        ( "frame",
          F64 (Array1.of_array float64 c_layout (Map_pack.frame_floats frame))
        );
        ("profiles", Bytes "car\n");
        ("graph", Bytes "g");
        ("groups", U32 (u32_arr [| 0l |]));
        ("cch:0", Bytes "c0");
        ("arc_edge", U32 (u32_arr [| 0l; 1l |]));
        ("shape_first", U32 (u32_arr [| 0l; 3l |]));
        ("shape_xy", F32 (f32_arr [| 0.; 0.; 10.5; -2.3; 20.; 0. |]));
        ("snap_seg", U32 (u32_arr [| 0l; 1l |]));
      ]
    |> Bytes.to_string
  in
  List.iter
    (fun v ->
      let src = Map_format.Container.source_of_string (make_legacy v) in
      let h = Route_pack.read_header src in
      check
        (Printf.sprintf "legacy v%d header" v)
        (h.h_edges = 1 && h.h_shape_points = 3 && h.h_segments = 2);
      let p = Route_pack.read src in
      check
        (Printf.sprintf "legacy v%d shape_first" v)
        (Int64.equal p.shape_first.{0} 0L && Int64.equal p.shape_first.{1} 3L);
      check
        (Printf.sprintf "legacy v%d shape_xy" v)
        (Int32.equal p.shape_xy.{2} 105l && Int32.equal p.shape_xy.{3} (-23l));
      check
        (Printf.sprintf "legacy v%d snap_seg" v)
        (Int64.equal p.snap_seg.{0} 0L && Int64.equal p.snap_seg.{1} 1L))
    [ Route_pack.version_v3; Route_pack.version_v4 ]

let () =
  let packs, files =
    List.tl (Array.to_list Sys.argv)
    |> List.partition (fun f -> Filename.check_suffix f ".dempack")
  in
  let code =
    QCheck_base_runner.run_tests ~verbose:false
      (maxspeed_test :: profile_test
      :: unit "hand-checked details" detail_tests
      :: unit "delays" delay_tests
      :: unit "profile groups and older packs" group_tests
      :: unit "chunk ranges past 2 GiB" chunk_range_tests
      :: unit "manifests that name their data" named_manifest_tests
      :: unit "bucketed striped CSR (1 & 4 domains)" striped_bucketed_csr_test
      :: unit "antipodal haversine clamping" antipodal_geo_test
      :: unit "OSMROUTE v5 and legacy v3/v4 read" osmroute_v5_tests
      :: unit "slopes: models" slope_model_tests
      :: unit "slopes: profiles of edges" slope_piece_tests
      :: unit "slopes: bridges and tunnels" bridge_tests
      :: unit "terrain" dem_tests
      :: unit "terrain packs" dem_pack_tests
      :: random_test :: slopes_random_test :: List.map case_test cases)
  in
  if code <> 0 then exit code;
  if !turns_seen < 100 then begin
    Printf.printf "only %d restrictions in the random graphs\n" !turns_seen;
    exit 1
  end;
  Printf.printf "ok: %d turns of the random graphs\n%!" !turns_seen;
  List.iter (check_file ~packs) files
