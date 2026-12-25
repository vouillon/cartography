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
(* way, source node, target node, length, times per profile, shape *)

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
      let time p d = Row.get_opt r (Edges.time p d) in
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
          List.map (fun p -> (time p Forward, time p Backward)) Profile.all,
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

(* ---- Base tables in memory from elements ---- *)

let base_of_elements ~(nodes : Ref.node list) ~(ways : Ref.way list) :
    Extract.base =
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
  }

let extract_tables ~nodes ~ways =
  Extract.run Extract.in_memory (base_of_elements ~nodes ~ways)

let extract_elements ~nodes ~ways =
  let base = base_of_elements ~nodes ~ways in
  let r = Extract.run Extract.in_memory base in
  let g = of_tables ~vertices:r.vertices ~edges:r.edges in
  let rc = Extract.run_compact Extract.in_memory base in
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
        List.map (fun (p : Profile.t) -> get ("edge:" ^ p.name)) Profile.all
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
  { Ref.wid; refs; wtags = tags }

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
      let reference = Ref.of_elements ~nodes ~ways in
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
  let edges nodes ways = (extract_elements ~nodes ~ways).edges in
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
        match times e with [ c; b; f ] -> (c, b, f) | _ -> assert false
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
         | [ (None, None); (Some _, Some _); _ ] -> true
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

(* ---- The routing pack (osmq routing-pack, without the Rust CCH) ---- *)

module Route_pack = Map_format.Route_pack
module Map_pack = Map_format.Map_pack

(* Builds the pack of an extracted graph (the CCH is a placeholder: the Rust side is
   tested in routing-rs), writes and reads it back, and checks it against the tables:
   arcs to edges and directions, shapes (projected in the frame, ends at the vertices),
   segments (all of them, once, in Hilbert order). *)
let check_routing_pack ~name ~vertices ~edges =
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
  let pack, stats =
    Routing_pack.build ~frame ~groups:"car;bicycle,foot,length"
      ~cch:(fun g ~open_ ->
        Printf.sprintf "cch of %d for %s" (String.length g)
          (String.concat "," open_))
      ~vertices ~edges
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
        let cch ~threads:_ ~graph ~open_ file =
          let g = In_channel.with_open_bin graph In_channel.input_all in
          Out_channel.with_open_bin file (fun oc ->
              Out_channel.output_string oc
                (Printf.sprintf "cch of %d for %s" (String.length g)
                   (String.concat "," open_)))
        in
        ignore
          (Routing_pack.write ~frame ~groups:"car;bicycle,foot,length" ~cch
             ~vertices ~edges ~tmp:out out);
        In_channel.with_open_bin out In_channel.input_all)
  in
  let fail fmt =
    Printf.ksprintf (fun s -> Error (name ^ ": routing pack: " ^ s)) fmt
  in
  let g = Graph_file.build ~vertices ~edges in
  let u32 a i = Int32.to_int a.{i} land 0xFFFF_FFFF in
  let ne = Bigarray.Array1.dim back.shape_first - 1 in
  let f32 x = Int32.float_of_bits (Int32.bits_of_float x) in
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
      || back.profiles <> [| "car"; "bicycle"; "foot" |]
      || back.graph <> pack.graph || back.cchs <> pack.cchs
      || back.groups <> [| 0; 1; 1; 1 |]
      || pack.cchs.(1)
         <> Printf.sprintf "cch of %d for bicycle,foot"
              (String.length pack.graph)
    then raise (Failure "header or nested files differ after the round trip");
    if streamed <> Bytes.to_string (Route_pack.to_bytes pack) then
      raise (Failure "the streamed file differs from Route_pack.to_bytes");
    if ne <> Bigarray.Array1.dim g.edge_rows || ne <> stats.edges then
      raise (Failure "edge count");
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
    (* Shapes: the projected shape of the row on the 0.1 grid, its ends at the
       vertices. *)
    let xf lon = f32 (Routing_pack.quantise (Map_pack.x_of_lon frame lon))
    and yf lat = f32 (Routing_pack.quantise (Map_pack.y_of_lat frame lat)) in
    let vx = Array.make n_nodes 0. and vy = Array.make n_nodes 0. in
    for v = 0 to n_nodes - 1 do
      vx.(v) <- xf (Int32.to_int g.lon.{v});
      vy.(v) <- yf (Int32.to_int g.lat.{v})
    done;
    for e = 0 to ne - 1 do
      let s, t, lons, lats = rows.(u32 g.edge_rows e) in
      if not (has.(2 * e) || has.((2 * e) + 1)) then
        raise (Failure "edge without arc");
      let first = u32 back.shape_first e
      and last = u32 back.shape_first (e + 1) - 1 in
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
      Array.init (Bigarray.Array1.dim back.snap_seg) (u32 back.snap_seg)
    in
    let all = ref [] in
    for e = ne - 1 downto 0 do
      for k = u32 back.shape_first (e + 1) - 2 downto u32 back.shape_first e do
        all := k :: !all
      done
    done;
    if List.sort compare (Array.to_list segs) <> !all then
      raise (Failure "segments: not every segment once");
    let mid c k =
      (back.shape_xy.{(2 * k) + c} +. back.shape_xy.{(2 * (k + 1)) + c}) /. 2.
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
    ("cycleway", [ "opposite"; "lane" ]);
    ("area", [ "yes"; "no" ]);
    ("route", [ "ferry"; "bus" ]);
  ]

let node_vocabulary =
  [
    ("barrier", [ "bollard"; "gate"; "stile"; "fence"; "kerb"; "lift_gate" ]);
    ("access", [ "no"; "yes"; "private" ]);
    ("bicycle", [ "yes"; "no" ]);
    ("name", [ "x" ]);
  ]

let gen_elements =
  let open G in
  let* n = int_range 2 25 in
  let* present =
    list_size (return n)
      (oneof_weighted [ (8, return true); (1, return false) ])
  in
  let* node_tags =
    list_size (return n)
      (oneof_weighted [ (5, return []); (1, gen_tags node_vocabulary) ])
  in
  let nodes =
    List.concat
      (List.mapi
         (fun i (p, tags) ->
           if p then
             [
               {
                 Ref.id = i + 1;
                 lon = 74_200_000 + (i mod 5 * 700);
                 lat = 437_300_000 + (i / 5 * 700);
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
       let* wtags = gen_tags way_vocabulary in
       return (refs, wtags))
  in
  return
    ( nodes,
      List.mapi
        (fun i (refs, wtags) -> { Ref.wid = (i * 3) + 1; refs; wtags })
        ways )

let random_test =
  QCheck.Test.make ~name:"random graphs: extraction = reference" ~count:400
    (QCheck.make gen_elements ~print:(fun (nodes, ways) ->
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
               ways)))
    (fun (nodes, ways) ->
      let reference = Ref.of_elements ~nodes ~ways in
      let r = extract_tables ~nodes ~ways in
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
                  ~edges:r.edges
              with
              | Ok _ -> true
              | Error msg -> QCheck.Test.fail_report msg)))

(* ---- Profiles: two implementations of the same rules ---- *)

let profile_test =
  QCheck.Test.make ~name:"profiles = reference profiles" ~count:3000
    (QCheck.make
       G.(pair (gen_tags way_vocabulary) (gen_tags node_vocabulary))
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

(* ---- The data files ---- *)

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let check_file file =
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
            check_routing_pack ~name ~vertices:r.vertices ~edges:r.edges )
        with
        | Ok (), Ok arcs, Ok ps ->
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
  ok "car;bicycle,foot" [| 0; 1; 1; 1 |];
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
      c_points = 0;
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
  let manifest ?(version = Route_pack.cells_version) extra =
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
  let refused what s =
    match read s with
    | _ -> failwith (what ^ ": accepted")
    | exception Map_format.Container.Format_error _ -> ()
  in
  let files what s ~manifest expected =
    let index, chunks = Route_pack.cells_files (read s) ~manifest in
    if index <> expected ^ ".rcellsidx" || chunks <> expected ^ ".rchunks" then
      failwith (Printf.sprintf "%s: %s, %s" what index chunks)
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
  List.iter (fun s -> refused (Printf.sprintf "%S" s) (named s)) bad;
  refused "the version without the name"
    (manifest ~version:Route_pack.named_version []);
  refused "the name without the version"
    (named ~version:Route_pack.cells_version name);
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
       ~version:Route_pack.cells_version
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
    match read (Bytes.sub_string b 0 (Bytes.length b - n)) with
    | { c_data = Some s; _ } when Map_format.Parts.is_name s -> ()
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

let () =
  let files = List.tl (Array.to_list Sys.argv) in
  let code =
    QCheck_base_runner.run_tests ~verbose:false
      (maxspeed_test :: profile_test
      :: unit "hand-checked details" detail_tests
      :: unit "profile groups and older packs" group_tests
      :: unit "chunk ranges past 2 GiB" chunk_range_tests
      :: unit "manifests that name their data" named_manifest_tests
      :: unit "bucketed striped CSR (1 & 4 domains)" striped_bucketed_csr_test
      :: unit "antipodal haversine clamping" antipodal_geo_test
      :: random_test :: List.map case_test cases)
  in
  if code <> 0 then exit code;
  List.iter check_file files
