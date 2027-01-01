(* Joining lines end to end (Line_merge): the pure core (pairing at a junction, chains,
   concatenation) and the queries on a synthetic extract: T and X junctions, a loop of
   ways, layer, bridge, tunnel and class changes, duplicate ways, a self-touching way, a
   closed way, an incomplete way, coastlines; the same tables on 1 and 3 domains. The
   invariants on real extracts (segments conserved, every junction at the ends of
   exactly the lines joined there) are in test_chunks. *)

open Engine
module F = Osm_geometry.Feature_tables
module LM = Osm_render.Line_merge
module Style = Osm_render.Style

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

(* ---- Pure core ---- *)

let end_ way last dx dy = { LM.way; last; dx; dy }

let show_pairs l =
  String.concat " "
    (List.map
       (fun ((a : LM.end_), (b : LM.end_)) ->
         Printf.sprintf "%d%s-%d%s" a.way
           (if a.last then "L" else "F")
           b.way
           (if b.last then "L" else "F"))
       l)

let ids l =
  List.map
    (fun ((a : LM.end_), (b : LM.end_)) -> ((a.way, a.last), (b.way, b.last)))
    l

let permutations l =
  let rec go = function
    | [] -> [ [] ]
    | l ->
        List.concat_map
          (fun x -> List.map (fun p -> x :: p) (go (List.filter (( != ) x) l)))
          l
  in
  go l

let test_pair () =
  (* T: 1 comes from the west, 2 leaves east, 3 leaves north. *)
  let t = [ end_ 1 true (-1.) 0.; end_ 2 false 1. 0.; end_ 3 false 0. 1. ] in
  let want = [ ((1, true), (2, false)) ] in
  check "pair: T junction joins the straight pair, the branch ends"
    (List.for_all
       (fun p -> ids (LM.pair (Array.of_list p)) = want)
       (permutations t))
    (show_pairs (LM.pair (Array.of_list t)));
  (* X: two straight pairs. *)
  let x =
    [
      end_ 4 true (-1.) 0.;
      end_ 5 false 1. 0.;
      end_ 6 true 0. (-1.);
      end_ 7 false 0. 1.;
    ]
  in
  let p = LM.pair (Array.of_list x) in
  check "pair: X junction: two straight pairs"
    (List.sort compare (ids p)
     = [ ((4, true), (5, false)); ((6, true), (7, false)) ]
    && List.for_all
         (fun q -> ids (LM.pair (Array.of_list q)) = ids p)
         (permutations x))
    (show_pairs p);
  (* A symmetric Y (three ends at 120 degrees): a tie, broken by way id. *)
  let c = cos (2. *. Float.pi /. 3.) and s = sin (2. *. Float.pi /. 3.) in
  let y = [ end_ 30 false 1. 0.; end_ 10 true c s; end_ 20 false c (-.s) ] in
  let p = LM.pair (Array.of_list y) in
  check
    "pair: symmetric Y: deterministic (ties by way id), independent of order"
    (List.length p = 1
    && List.for_all
         (fun q -> ids (LM.pair (Array.of_list q)) = ids p)
         (permutations y))
    (show_pairs p);
  (* Two ends of one way never pair; a zero direction pairs last. *)
  check "pair: never the two ends of one way"
    (LM.pair [| end_ 8 false 1. 0.; end_ 8 true (-1.) 0. |] = [])
    "";
  let z =
    LM.pair [| end_ 1 true 0. 0.; end_ 2 false 1. 0.; end_ 3 true (-1.) 0. |]
  in
  check "pair: a zero-length direction pairs after the others"
    (ids z = [ ((2, false), (3, true)) ])
    (show_pairs z);
  (* Two ends: always paired, whatever the angle. *)
  check "pair: two ends always pair (a U-turn too)"
    (ids (LM.pair [| end_ 1 true 1. 0.; end_ 2 false 1. 0. |])
    = [ ((1, true), (2, false)) ])
    "";
  (* Directed (one-way): head to tail only. Two heads meeting (two one-way streets
     ending at the same node) do not join; at a T of an incoming 1, an incoming 3 and an
     outgoing 2, 2 continues the straighter of 1 and 3. *)
  check "pair directed: two last ends never pair"
    (LM.pair ~directed:true [| end_ 1 true (-1.) 0.; end_ 2 true 1. 0. |] = [])
    "";
  check "pair directed: two first ends never pair"
    (LM.pair ~directed:true [| end_ 1 false (-1.) 0.; end_ 2 false 1. 0. |] = [])
    "";
  let d = [ end_ 1 true (-1.) 0.; end_ 2 false 1. 0.; end_ 3 true 0. 1. ] in
  check "pair directed: T, the straight incoming end joins the outgoing one"
    (List.for_all
       (fun p ->
         ids (LM.pair ~directed:true (Array.of_list p))
         = [ ((1, true), (2, false)) ])
       (permutations d))
    (show_pairs (LM.pair ~directed:true (Array.of_list d)));
  (* Undirected, the straightest pair of the same three ends may join two heads. *)
  let u = [ end_ 1 true (-1.) 0.; end_ 2 true 1. 0.; end_ 3 false 0. 1. ] in
  check "pair: undirected, two last ends may pair"
    (ids (LM.pair (Array.of_list u)) = [ ((1, true), (2, true)) ])
    "";
  check "pair directed: the same ends, head to tail"
    (List.length (LM.pair ~directed:true (Array.of_list u)) = 1
    && List.for_all
         (fun ((a : LM.end_), (b : LM.end_)) -> a.last <> b.last)
         (LM.pair ~directed:true (Array.of_list u)))
    ""

let show_places a =
  String.concat " "
    (Array.to_list
       (Array.map
          (fun (p : LM.place) ->
            Printf.sprintf "%d:%d/%d%s" p.member p.chain p.seq
              (if p.reversed then "r" else ""))
          a))

let place member chain seq reversed = { LM.member; chain; seq; reversed }

let test_chains () =
  (* 18 -> 19 (backwards) -> 20; given in any order, from either side. *)
  let links = [ (18, true, 19, true); (20, false, 19, false) ] in
  let want =
    [| place 18 18 0 false; place 19 18 1 true; place 20 18 2 false |]
  in
  let ok =
    List.for_all
      (fun l -> LM.chains (Array.of_list l) = want)
      (permutations links)
  in
  let both =
    LM.chains
      [| (18, true, 19, true); (19, true, 18, true); (19, false, 20, false) |]
  in
  check
    "chains: an open chain from its terminal of smaller id, ways reversed as \
     needed"
    (ok && both = want)
    (show_places (LM.chains (Array.of_list links)));
  (* Directed: 5 -> 2 -> 8 (links last to first): starts at 5, its head (first end
     free); no member reversed; named by its smallest way, 2. *)
  let dl = [ (5, true, 2, false); (2, true, 8, false) ] in
  let dwant = [| place 2 2 1 false; place 5 2 0 false; place 8 2 2 false |] in
  check
    "chains directed: from the head, no member reversed, named by the smallest \
     way"
    (List.for_all
       (fun l -> LM.chains ~directed:true (Array.of_list l) = dwant)
       (permutations dl))
    (show_places (LM.chains ~directed:true (Array.of_list dl)));
  (* Undirected, the same links start at the terminal of smaller id (5 < 8). A chain
     whose smaller terminal is its tail: 9 -> 4 -> 1, undirected from 1 (reversed),
     directed from 9. *)
  let tl = [| (9, true, 4, false); (4, true, 1, false) |] in
  let dp = LM.chains ~directed:true tl and up = LM.chains tl in
  check "chains directed: a chain whose smaller terminal is its tail"
    (dp = [| place 1 1 2 false; place 4 1 1 false; place 9 1 0 false |]
    && up = [| place 1 1 0 true; place 4 1 1 true; place 9 1 2 true |])
    (show_places dp ^ " / " ^ show_places up);
  (* Chain id is the smallest member, not the start: 7 -> 3 -> 9 starts at 7. *)
  let p = LM.chains [| (7, true, 3, false); (3, true, 9, false) |] in
  check "chains: the chain is named by its smallest way"
    (p = [| place 3 3 1 false; place 7 3 0 false; place 9 3 2 false |])
    (show_places p);
  (* A cycle 15 -> 16 -> 17 -> 15, from 15 in its direction. *)
  let c =
    LM.chains
      [| (16, true, 17, false); (17, true, 15, false); (15, true, 16, false) |]
  in
  check "chains: a cycle from its smallest way, forwards"
    (c = [| place 15 15 0 false; place 16 15 1 false; place 17 15 2 false |])
    (show_places c);
  (* A cycle of two ways (both ends linked to the same way). *)
  let c2 = LM.chains [| (5, true, 6, true); (5, false, 6, false) |] in
  check "chains: a cycle of two ways"
    (c2 = [| place 5 5 0 false; place 6 5 1 true |])
    (show_places c2);
  check "chains: an end linked twice is rejected"
    (match LM.chains [| (1, true, 2, false); (1, true, 3, false) |] with
    | _ -> false
    | exception Invalid_argument _ -> true)
    ""

let test_concat () =
  let a = ([| 0; 1; 2 |], [| 10; 11; 12 |], false)
  and b = ([| 4; 3; 2 |], [| 14; 13; 12 |], true) in
  let xs, ys = LM.concat [ a; b ] in
  check "concat: reversed as needed, shared vertex once"
    (xs = [| 0; 1; 2; 3; 4 |] && ys = [| 10; 11; 12; 13; 14 |])
    ""

(* Runs: a line along the equator, members of 1000 units (about 111 m) each, then one of
   5000 units, then two of 1000. *)
let test_runs () =
  let lons = [| 0; 1000; 2000; 3000; 8000; 9000; 10000 |] in
  let lats = Array.make (Array.length lons) 0 in
  let starts = [| 0; 1; 2; 3; 4; 5 |] in
  let m = LM.unit_m in
  let show l =
    String.concat " " (List.map (fun (a, b) -> Printf.sprintf "%d-%d" a b) l)
  in
  let marked =
    LM.split_routes
      (fun id -> id mod 4)
      [| 4; 2; 6; 10; 3; 1; 5; 8 |]
      [ (0, 2); (3, 7) ]
  in
  check "route runs: keep cuts, split on either bit, retain shared ways"
    (marked = [ (0, 0); (1, 2); (3, 3); (4, 4); (5, 6); (7, 7) ])
    (show marked);
  let runs e = LM.runs ~max_extent:(e *. m) lons lats starts in
  check "runs: infinity: one run"
    (LM.runs ~max_extent:infinity lons lats starts = [ (0, 5) ])
    "";
  check "runs: greedy from the first member, a run of one member may be larger"
    (runs 2500. = [ (0, 1); (2, 2); (3, 3); (4, 5) ])
    (show (runs 2500.));
  check "runs: a bound reached exactly still fits"
    (runs 3000. = [ (0, 2); (3, 3); (4, 5) ])
    (show (runs 3000.));
  check "runs: a bound larger than the line: one run"
    (runs 20000. = [ (0, 5) ])
    (show (runs 20000.));
  (* Every member in exactly one run, in order, for many bounds. *)
  let ok = ref true in
  List.iter
    (fun e ->
      let r = runs e in
      let members =
        List.concat_map (fun (a, b) -> List.init (b - a + 1) (fun i -> a + i)) r
      in
      if members <> List.init 6 Fun.id then ok := false)
    [ 1.; 500.; 999.; 1000.; 1001.; 4999.; 5000.; 7000.; 1e9 ];
  check "runs: every member in exactly one run, in order" !ok "";
  check "runs: inconsistent starts are rejected"
    (match LM.runs ~max_extent:1. lons lats [| 1; 2 |] with
    | _ -> false
    | exception Invalid_argument _ -> true)
    ""

(* ---- The queries, on a synthetic extract ---- *)

type way = {
  id : int;
  nodes : (int * int * int) list;
  tags : (string * string) list;
  complete : bool;
}

let road ?(complete = true) ?(tags = [ ("highway", "residential") ]) id nodes =
  { id; nodes; tags; complete }

let lines_table def (module M : F.LINES) ways =
  let sorted_tags w = List.sort compare w.tags in
  let lons w = List.map (fun (_, x, _) -> x) w.nodes
  and lats w = List.map (fun (_, _, y) -> y) w.nodes in
  let fold f w = List.fold_left f (List.hd w) (List.tl w) in
  let col d f = Table.values d (List.map f ways) in
  Table.build def
    [
      col M.osm_id (fun w -> w.id);
      col M.lons lons;
      col M.lats lats;
      col M.first_node (fun w ->
          let n, _, _ = List.hd w.nodes in
          n);
      col M.last_node (fun w ->
          let n, _, _ = List.nth w.nodes (List.length w.nodes - 1) in
          n);
      col M.complete (fun w -> w.complete);
      col M.tag_keys (fun w -> List.map fst (sorted_tags w));
      col M.tag_values (fun w -> List.map snd (sorted_tags w));
      col M.min_lon (fun w -> fold min (lons w));
      col M.min_lat (fun w -> fold min (lats w));
      col M.max_lon (fun w -> fold max (lons w));
      col M.max_lat (fun w -> fold max (lats w));
      col M.hilbert (fun w ->
          Spatial.Hilbert.of_lon_lat
            ((fold min (lons w) + fold max (lons w)) / 2)
            ((fold min (lats w) + fold max (lats w)) / 2));
    ]

(* Node [n] at [(x, y)] (1e-7 degree, near the equator). *)
let n id x y = (id, x, y)

let scene =
  [
    (* T at node 100. *)
    road 1 [ n 1 (-1000) 0; n 100 0 0 ];
    road 2 [ n 100 0 0; n 2 1000 0 ];
    road 3 [ n 100 0 0; n 3 0 1000 ];
    (* X at node 200. *)
    road 4 [ n 4 9000 0; n 200 10000 0 ];
    road 5 [ n 200 10000 0; n 5 11000 0 ];
    road 6 [ n 6 10000 (-1000); n 200 10000 0 ];
    road 7 [ n 200 10000 0; n 7 10000 1000 ];
    (* Bridge (layer 1) after a road at node 300; a tunnel after a road at node 310. *)
    road 8 [ n 8 19000 0; n 300 20000 0 ];
    road 9
      ~tags:[ ("highway", "residential"); ("bridge", "yes"); ("layer", "1") ]
      [ n 300 20000 0; n 9 21000 0 ];
    road 11
      ~tags:[ ("highway", "residential"); ("tunnel", "yes") ]
      [ n 11 19000 5000; n 310 20000 5000 ];
    road 12 [ n 310 20000 5000; n 12 21000 5000 ];
    (* Two bridges end to end (same state) at node 320: joined. *)
    road 40
      ~tags:[ ("highway", "residential"); ("bridge", "yes"); ("layer", "1") ]
      [ n 40 19000 8000; n 320 20000 8000 ];
    road 41
      ~tags:
        [ ("highway", "residential"); ("bridge", "viaduct"); ("layer", "1") ]
      [ n 320 20000 8000; n 41 21000 8000 ];
    (* Class change at node 400. *)
    road 13 [ n 13 29000 0; n 400 30000 0 ];
    road 14 ~tags:[ ("highway", "primary") ] [ n 400 30000 0; n 14 31000 0 ];
    (* A loop of three ways. *)
    road 15 [ n 501 40000 0; n 502 41000 0 ];
    road 16 [ n 502 41000 0; n 503 40500 1000 ];
    road 17 [ n 503 40500 1000; n 501 40000 0 ];
    (* Mixed directions: 18 -> 19 backwards -> 20. *)
    road 18 [ n 601 50000 0; n 602 51000 0 ];
    road 19 [ n 603 52000 0; n 602 51000 0 ];
    road 20 [ n 603 52000 0; n 604 53000 0 ];
    (* Duplicate ways 21 and 22, then 23. *)
    road 21 [ n 701 60000 0; n 702 61000 0 ];
    road 22 [ n 701 60000 0; n 702 61000 0 ];
    road 23 [ n 702 61000 0; n 703 62000 0 ];
    (* A self-touching way (its last node is also its second), then 25 from that node. *)
    road 24
      [
        n 801 70000 0;
        n 802 71000 0;
        n 803 72000 0;
        n 804 71500 1000;
        n 802 71000 0;
      ];
    road 25 [ n 802 71000 0; n 805 71000 (-1000) ];
    (* A closed way and a way from its first node: not joined. *)
    road 26 [ n 901 80000 0; n 902 81000 0; n 903 80500 1000; n 901 80000 0 ];
    road 27 [ n 901 80000 0; n 904 79000 0 ];
    (* An incomplete way: not joined. *)
    road 28 ~complete:false [ n 1001 90000 0; n 1002 91000 0 ];
    road 29 [ n 1002 91000 0; n 1003 92000 0 ];
    (* A footway ending at the T's node does not change the residential pairing there. *)
    road 30 ~tags:[ ("highway", "footway") ] [ n 100 0 0; n 31 0 (-1000) ];
  ]

let coast =
  [
    road 50
      ~tags:[ ("natural", "coastline") ]
      [ n 50 0 20000; n 1100 1000 20000 ];
    road 51
      ~tags:[ ("natural", "coastline") ]
      [ n 1100 1000 20000; n 51 2000 20500 ];
  ]

let expected_rows =
  (* chain id, member ways in order *)
  [
    (1, [ 1; 2 ]);
    (3, [ 3 ]);
    (4, [ 4; 5 ]);
    (6, [ 6; 7 ]);
    (8, [ 8 ]);
    (9, [ 9 ]);
    (11, [ 11 ]);
    (12, [ 12 ]);
    (40, [ 40; 41 ]);
    (13, [ 13 ]);
    (14, [ 14 ]);
    (15, [ 15; 16; 17 ]);
    (18, [ 18; 19; 20 ]);
    (21, [ 22; 21; 23 ]);
    (24, [ 24; 25 ]);
    (26, [ 26 ]);
    (27, [ 27 ]);
    (28, [ 28 ]);
    (29, [ 29 ]);
    (30, [ 30 ]);
    (50, [ 50; 51 ]);
  ]

let rows_of table =
  let open LM.Joined in
  let out = ref [] in
  Q.scan table
  |> Q.iter_rows (fun r ->
      out :=
        ( Row.get r osm_id,
          Row.get r ways,
          Row.get r lons,
          Row.get r lats,
          Row.get r cls )
        :: !out);
  List.sort compare !out

let test_queries () =
  check
    "scene: residential, primary, footway and coastline are distinct classes"
    (let c t = Style.classify Line t in
     let l =
       [
         c [ ("highway", "residential") ];
         c [ ("highway", "primary") ];
         c [ ("highway", "footway") ];
         c [ ("natural", "coastline") ];
       ]
     in
     List.for_all (fun x -> x >= 0) l
     && List.length (List.sort_uniq compare l) = 4)
    "";
  let lines = lines_table F.Lines.def (module F.Lines) scene
  and coastlines = lines_table F.Coastlines.def (module F.Coastlines) coast in
  let tables =
    {
      Osm_render.Build.polygons = lines;
      lines;
      coastlines;
      sea = lines;
      points = lines;
    }
  in
  let dir = Filename.temp_dir "osm-ng-line-merge-" "" in
  Fun.protect ~finally:(fun () ->
      ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir))))
  @@ fun () ->
  let db = Db.create (Filename.concat dir "db") in
  let table, stats = LM.materialize db tables in
  let rows = rows_of table in
  let got = List.map (fun (id, ways, _, _, _) -> (id, ways)) rows in
  let want = List.sort compare expected_rows in
  let show l =
    String.concat " "
      (List.map
         (fun (id, w) ->
           Printf.sprintf "%d[%s]" id
             (String.concat "," (List.map string_of_int w)))
         l)
  in
  check
    "queries: chains as expected (T, X, bridge, tunnel, class change, loop, \
     directions, duplicates, self-touching, closed, incomplete, coastline)"
    (got = want)
    (Printf.sprintf "got %s\nwant %s" (show got) (show want));
  check "queries: stats"
    (stats.lines = List.length scene + List.length coast
    && stats.rows = List.length want
    && stats.cycles = 1
    && stats.chains
       = List.length (List.filter (fun (_, w) -> List.length w > 1) want)
    && stats.joined
       = List.fold_left
           (fun a (_, w) -> if List.length w > 1 then a + List.length w else a)
           0 want)
    (Printf.sprintf "lines %d joined %d chains %d cycles %d rows %d" stats.lines
       stats.joined stats.chains stats.cycles stats.rows);
  let geometry id =
    List.find (fun (i, _, _, _, _) -> i = id) rows |> fun (_, _, xs, ys, _) ->
    List.combine xs ys
  in
  check "queries: geometry of 18-19-20 (19 reversed), vertices shared once"
    (geometry 18 = [ (50000, 0); (51000, 0); (52000, 0); (53000, 0) ])
    "";
  check "queries: the loop comes back to its first vertex"
    (geometry 15 = [ (40000, 0); (41000, 0); (40500, 1000); (40000, 0) ])
    "";
  check "queries: duplicates: 22 reversed, then 21, then 23"
    (geometry 21 = [ (61000, 0); (60000, 0); (61000, 0); (62000, 0) ])
    "";
  check "queries: self-touching way joined at its end only"
    (geometry 24
    = [
        (70000, 0);
        (71000, 0);
        (72000, 0);
        (71500, 1000);
        (71000, 0);
        (71000, -1000);
      ])
    "";
  (* Places. *)
  let places = Db.table db "render/line_chains" ~def:LM.Place.def in
  let p = ref [] in
  Q.scan places
  |> Q.iter_rows (fun r ->
      let open LM.Place in
      p :=
        ( Row.get r way,
          Row.get r chain,
          Row.get r seq,
          Row.get r reversed,
          Row.get r cycle )
        :: !p);
  check
    "queries: render/line_chains: 19 is the second of 18, reversed; the loop \
     is a cycle"
    (List.mem (19, 18, 1, true, false) !p
    && List.mem (17, 15, 2, false, true) !p
    && not (List.exists (fun (w, _, _, _, _) -> w = 3) !p))
    "";
  (* Domains: the same tables on 3 domains, with small parallel chunks. *)
  Config.set_domains 3;
  Config.set_parallel_chunk_rows 2;
  let table3, _ = LM.materialize db tables in
  Config.set_domains 1;
  Config.set_parallel_chunk_rows 65536;
  check "queries: same result on 3 domains" (rows_of table3 = rows) "";
  (* Undirected reuse after directed matches standalone undirected on a fresh db. *)
  let utable_reused, ustats_reused = LM.materialize ~directed:false db tables in
  let urows_reused = rows_of utable_reused in
  let db_fresh = Db.create (Filename.concat dir "db_fresh") in
  let utable_fresh, ustats_fresh =
    LM.materialize ~directed:false db_fresh tables
  in
  check "queries: undirected reuse matches standalone undirected"
    (rows_of utable_fresh = urows_reused && ustats_fresh = ustats_reused)
    ""

(* A road and a track mapped as one way: two lines, that of the track with an id of its
   own; joined to the track beyond the road. *)
let test_tracks () =
  let cases =
    [
      ([ ("highway", "tertiary"); ("railway", "tram") ], "tertiary", "tram");
      ( [ ("highway", "tertiary"); ("oneway", "-1"); ("railway", "tram") ],
        "tertiary",
        "tram" );
      ([ ("highway", "busway"); ("railway", "light_rail") ], "tram", "-");
      ( [ ("highway", "service"); ("railway", "rail"); ("service", "spur") ],
        "service",
        "rail_service" );
      ( [ ("highway", "residential"); ("railway", "tram"); ("tunnel", "yes") ],
        "tunnel_minor",
        "tunnel_rail" );
      ([ ("highway", "path"); ("railway", "abandoned") ], "footway", "-");
      ([ ("highway", "proposed"); ("railway", "tram") ], "tram", "-");
      ( [ ("highway", "path"); ("railway", "abandoned"); ("waterway", "stream") ],
        "footway",
        "-" );
      ([ ("railway", "tram") ], "tram", "-");
      ([ ("highway", "tertiary") ], "tertiary", "-");
    ]
  in
  let name c = if c < 0 then "-" else Style.name c in
  let found =
    List.map
      (fun (tags, _, _) ->
        let c = Style.classify Line tags in
        (tags, name c, name (Style.track_class tags c)))
      cases
  in
  check "track_class" (found = cases)
    (String.concat ", " (List.map (fun (_, c, t) -> c ^ "/" ^ t) found));
  let ways =
    List.mapi
      (fun i (tags, _, _) ->
        road ~tags (i + 1) [ n (1000 + i) 0 i; n (2000 + i) 100 i ])
      cases
    @ [ road ~tags:[ ("railway", "tram") ] 100 [ n 2000 100 0; n 3000 200 0 ] ]
  in
  let lines = lines_table F.Lines.def (module F.Lines) ways
  and coastlines = lines_table F.Coastlines.def (module F.Coastlines) [] in
  let tables =
    {
      Osm_render.Build.polygons = lines;
      lines;
      coastlines;
      sea = lines;
      points = lines;
    }
  in
  let rows = ref [] in
  LM.classified tables
  |> Q.iter_rows (fun r ->
      rows := (Row.get r LM.Line.osm_id, name (Row.get r LM.Line.cls)) :: !rows);
  let want =
    (100, "tram")
    :: List.concat
         (List.mapi
            (fun i (_, c, t) ->
              (i + 1, c)
              ::
              (if String.equal t "-" then [] else [ (LM.track_id (i + 1), t) ]))
            cases)
  in
  check "a road and its track: two lines"
    (List.sort compare !rows = List.sort compare want)
    (String.concat ", "
       (List.map (fun (i, c) -> Printf.sprintf "%d %s" i c) !rows));
  let joined = ref false in
  LM.classified tables |> LM.places
  |> Q.iter_rows (fun r ->
      if Row.get r LM.Place.way = LM.track_id 1 then
        joined := Row.get r LM.Place.chain = 100);
  check "the track of a road joined to the next one" !joined ""

(* The compiled classifiers against Style.classify, on sets of tags drawn at random (the
   same each time) from those that the classes test, those of the access and values that
   they do not know. *)
let test_random_tags () =
  let rng = Random.State.make [| 2026 |] in
  let pick a = a.(Random.State.int rng (Array.length a)) in
  let by_key = Hashtbl.create 64 in
  List.iter
    (fun (k, v) ->
      Hashtbl.replace by_key k
        (v :: Option.value (Hashtbl.find_opt by_key k) ~default:[]))
    (List.filter
       (* Not a tag: the routes, given to the build another way. *)
       (fun (k, _) -> not (String.starts_with ~prefix:"__" k))
       Style.vocabulary
    @ List.concat_map
        (fun k -> List.map (fun v -> (k, v)) [ "yes"; "no"; "private"; "left" ])
        [
          "access";
          "foot";
          "bicycle";
          "vehicle";
          "motor_vehicle";
          "motorcar";
          "cycleway";
          "cycleway:left";
          "cycleway:right";
          "oneway";
          "covered";
        ]);
  let keys =
    Hashtbl.fold (fun k vs l -> (k, Array.of_list vs) :: l) by_key []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
    |> Array.of_list
  in
  let main =
    Array.of_list
      (List.filter
         (fun (k, _) ->
           List.mem k
             [
               "highway";
               "railway";
               "waterway";
               "natural";
               "man_made";
               "landuse";
               "leisure";
               "building";
               "boundary";
               "aeroway";
               "amenity";
             ])
         (Array.to_list keys))
  in
  let tags () =
    let one (k, vs) =
      (k, if Random.State.int rng 12 = 0 then "unheard_of" else pick vs)
    in
    one (pick main)
    :: List.init (Random.State.int rng 5) (fun i ->
        one (pick (if i = 0 && Random.State.bool rng then main else keys)))
    |> List.sort_uniq (fun (a, _) (b, _) -> String.compare a b)
  in
  let cases = Array.init 40_000 (fun _ -> tags ()) in
  let table =
    lines_table F.Lines.def
      (module F.Lines)
      (List.mapi
         (fun i tags -> road ~tags (i + 1) [ n 1 0 0; n 2 100 0 ])
         (Array.to_list cases))
  in
  List.iter
    (fun (what, geometry) ->
      let wrong = ref [] and drawn = ref 0 and classes = Hashtbl.create 64 in
      Q.scan table
      |> Q.iter_batches (fun b ->
          let ids = Batch.column b F.Lines.osm_id in
          let kc =
            Slice.String_list_codes.of_slice (Batch.column b F.Lines.tag_keys)
          and vc =
            Slice.String_list_codes.of_slice (Batch.column b F.Lines.tag_values)
          in
          let compiled =
            Style.compile_classifier geometry ~keys:kc ~values:vc
          in
          for r = 0 to Batch.length b - 1 do
            let tags = cases.(Slice.get ids r - 1) in
            let want = Style.classify geometry tags and got = compiled r in
            if want >= 0 then begin
              incr drawn;
              Hashtbl.replace classes want ()
            end;
            if got <> want then wrong := (tags, got, want) :: !wrong
          done);
      let name c = if c < 0 then "-" else Style.name c in
      Printf.printf "     %s: %d drawn, %d classes\n" what !drawn
        (Hashtbl.length classes);
      check
        (Printf.sprintf "random tags: compiled %s classifier = Style.classify"
           what)
        (!wrong = [] && !drawn > 5_000)
        (Printf.sprintf "%d: %s" (List.length !wrong)
           (String.concat "; "
              (List.filteri (fun i _ -> i < 40) !wrong
              |> List.map (fun (tags, got, want) ->
                  Printf.sprintf "%s: %s/%s"
                    (String.concat " "
                       (List.map (fun (k, v) -> k ^ "=" ^ v) tags))
                    (name got) (name want))))))
    [ ("line", Style.Line); ("area", Style.Area) ]

(* The compiled line classifier (Style.compile_classifier, which reads only the keys
   the line classes test) agrees with Style.classify, pavements (footway=sidewalk,
   crossing) included. *)
let test_classifier () =
  let cases =
    [
      [ ("highway", "footway") ];
      [ ("footway", "sidewalk"); ("highway", "footway") ];
      [ ("footway", "crossing"); ("highway", "footway") ];
      [ ("footway", "sidewalk"); ("highway", "path") ];
      [ ("footway", "link"); ("highway", "footway") ];
      [ ("footway", "traffic_island"); ("highway", "footway") ];
      [ ("footway", "sidewalk"); ("highway", "cycleway") ];
      [ ("footway", "crossing"); ("highway", "residential") ];
      [ ("footway", "sidewalk"); ("highway", "footway"); ("tunnel", "yes") ];
      [ ("bridge", "yes"); ("footway", "sidewalk"); ("highway", "footway") ];
      [
        ("footway", "sidewalk"); ("highway", "service"); ("service", "driveway");
      ];
      [
        ("footway", "sidewalk"); ("highway", "footway"); ("service", "driveway");
      ];
      [ ("highway", "service"); ("service", "parking_aisle") ];
      [ ("highway", "primary"); ("tunnel", "yes") ];
      [ ("highway", "path") ];
      [ ("railway", "rail") ];
      [ ("railway", "rail"); ("service", "siding") ];
      [ ("railway", "rail"); ("service", "yard"); ("tunnel", "yes") ];
      [ ("railway", "narrow_gauge") ];
      [ ("railway", "narrow_gauge"); ("service", "siding") ];
      [ ("railway", "narrow_gauge"); ("tunnel", "yes") ];
      [ ("railway", "funicular") ];
      [ ("highway", "path"); ("access", "no") ];
      [ ("highway", "path"); ("access", "no"); ("foot", "yes") ];
      [ ("highway", "footway"); ("access", "private") ];
      [ ("highway", "path"); ("access", "no"); ("bicycle", "designated") ];
      [ ("highway", "cycleway"); ("access", "private") ];
      [ ("highway", "path"); ("access", "no"); ("sac_scale", "alpine_hiking") ];
      [ ("highway", "track"); ("access", "private") ];
      [ ("highway", "track"); ("access", "no"); ("foot", "destination") ];
      [ ("highway", "track"); ("access", "private"); ("tracktype", "grade1") ];
      [ ("highway", "steps"); ("access", "private") ];
      [ ("highway", "pedestrian"); ("access", "no") ];
      [ ("highway", "pedestrian"); ("access", "no"); ("foot", "yes") ];
      [
        ("highway", "residential"); ("access", "private"); ("surface", "gravel");
      ];
      [ ("highway", "residential"); ("access", "no"); ("motor_vehicle", "yes") ];
      [ ("highway", "tertiary"); ("access", "no") ];
      [ ("highway", "service"); ("access", "private"); ("foot", "yes") ];
      [ ("highway", "path"); ("access", "permissive") ];
      [ ("highway", "track"); ("access", "private"); ("tunnel", "yes") ];
      [ ("highway", "track"); ("access", "agricultural") ];
      [ ("highway", "path"); ("foot", "private"); ("bicycle", "no") ];
      [ ("highway", "path"); ("foot", "no") ];
      [ ("highway", "path"); ("access", "no"); ("vehicle", "yes") ];
      [ ("highway", "residential"); ("motor_vehicle", "no") ];
      [ ("highway", "residential"); ("access", "yes"); ("motorcar", "no") ];
      [ ("railway", "tram") ];
      [ ("railway", "light_rail") ];
      [ ("railway", "subway") ];
      [ ("railway", "platform") ];
      [ ("public_transport", "platform") ];
      [ ("highway", "platform") ];
      [
        ("public_transport", "platform");
        ("railway", "platform");
        ("location", "underground");
        ("level", "-1");
      ];
      [ ("railway", "platform"); ("layer", "-1") ];
      [ ("railway", "platform"); ("indoor", "yes") ];
      [ ("highway", "pedestrian"); ("location", "underground") ];
      [ ("highway", "pedestrian"); ("level", "-1") ];
      [ ("highway", "pedestrian"); ("level", "0") ];
      [ ("public_transport", "platform"); ("tunnel", "yes") ];
      [ ("highway", "footway"); ("public_transport", "platform") ];
      [ ("highway", "motorway_link") ];
      [ ("highway", "trunk_link") ];
      [ ("highway", "primary_link") ];
      [ ("highway", "secondary_link") ];
      [ ("highway", "tertiary_link") ];
      [ ("highway", "living_street") ];
      [ ("highway", "living_street"); ("access", "private") ];
      [ ("highway", "residential"); ("surface", "gravel") ];
      [ ("highway", "residential"); ("surface", "asphalt") ];
      [ ("highway", "residential"); ("access", "private") ];
      [ ("highway", "service"); ("access", "private") ];
      [ ("highway", "service"); ("service", "driveway"); ("access", "private") ];
      [ ("highway", "construction") ];
      [ ("highway", "track"); ("tracktype", "grade1") ];
      [ ("highway", "track"); ("surface", "asphalt") ];
      [ ("highway", "track"); ("tracktype", "grade3") ];
      [ ("waterway", "river"); ("intermittent", "yes") ];
      [ ("waterway", "canal"); ("tunnel", "yes") ];
      [ ("man_made", "tunnel"); ("tunnel", "yes"); ("waterway", "canal") ];
      [ ("man_made", "tunnel"); ("tunnel", "yes"); ("waterway", "drain") ];
      [ ("man_made", "pier"); ("waterway", "canal") ];
      [ ("waterway", "stream"); ("intermittent", "yes") ];
      [ ("barrier", "city_wall") ];
      [ ("barrier", "wall") ];
      [ ("barrier", "fence") ];
      [ ("barrier", "hedge") ];
      [ ("natural", "tree_row") ];
      [ ("natural", "tree_row"); ("leaf_type", "needleleaved") ];
      [ ("natural", "tree_row"); ("genus", "Pinus") ];
      [
        ("natural", "tree_row"); ("leaf_type", "broadleaved"); ("genus", "Pinus");
      ];
      [ ("man_made", "embankment") ];
      [ ("power", "line") ];
      [ ("power", "minor_line") ];
      [ ("leisure", "track") ];
      [ ("highway", "via_ferrata") ];
      [ ("highway", "path"); ("sac_scale", "alpine_hiking") ];
      [ ("highway", "path"); ("sac_scale", "hiking") ];
      [ ("highway", "path"); ("bicycle", "designated") ];
      [
        ("highway", "footway");
        ("footway", "sidewalk");
        ("bicycle", "designated");
      ];
      [ ("highway", "track"); ("ford", "yes") ];
      [ ("highway", "path"); ("ford", "stepping_stones") ];
    ]
  in
  let ways =
    List.mapi
      (fun i tags ->
        road ~tags (i + 1) [ n (1000 + i) 0 i; n (2000 + i) 100 i ])
      cases
  in
  let lines = lines_table F.Lines.def (module F.Lines) ways
  and coastlines = lines_table F.Coastlines.def (module F.Coastlines) [] in
  let tables =
    {
      Osm_render.Build.polygons = lines;
      lines;
      coastlines;
      sea = lines;
      points = lines;
    }
  in
  (* The compiled classifier, as the build runs it (Line_merge.classified: the
     classified lines). *)
  let got = Array.make (List.length cases) (-1) in
  LM.classified tables
  |> Q.iter_rows (fun r ->
      (* Not the second lines (a large road in a tunnel). *)
      let id = Row.get r LM.Line.osm_id in
      if id < 1 lsl 48 then got.(id - 1) <- Row.get r LM.Line.cls);
  let got = Array.to_list got and want = List.map (Style.classify Line) cases in
  let name c = if c < 0 then "-" else Style.name c in
  check "compiled line classifier = Style.classify" (got = want)
    (String.concat ", " (List.map2 (fun g w -> name g ^ "/" ^ name w) got want));
  check "pavements: a class of their own, plain footways not"
    (List.map name (List.filteri (fun i _ -> i < 6) want)
    = [ "footway"; "sidewalk"; "sidewalk"; "sidewalk"; "footway"; "sidewalk" ])
    "";
  (* Compiled area classifier vs Style.classify on all new area classes. *)
  let area_cases =
    [
      [ ("building", "yes") ];
      [ ("building", "train_station") ];
      [ ("building", "church"); ("location", "underground") ];
      [ ("building", "church"); ("layer", "-1") ];
      [ ("waterway", "canal") ];
      [ ("man_made", "tunnel"); ("tunnel", "yes"); ("waterway", "canal") ];
      [ ("layer", "-2"); ("natural", "water") ];
      [ ("natural", "water"); ("tunnel", "culvert") ];
      [ ("intermittent", "yes"); ("natural", "water"); ("tunnel", "yes") ];
      [ ("building", "roof") ];
      [ ("building", "no"); ("amenity", "school") ];
      [ ("amenity", "school") ];
      [ ("amenity", "hospital") ];
      [ ("railway", "platform") ];
      [ ("public_transport", "platform") ];
      [ ("highway", "platform") ];
      [
        ("public_transport", "platform");
        ("railway", "platform");
        ("location", "underground");
        ("level", "-1");
      ];
      [ ("railway", "platform"); ("layer", "-1") ];
      [ ("railway", "platform"); ("indoor", "yes") ];
      [ ("highway", "pedestrian"); ("location", "underground") ];
      [ ("highway", "pedestrian"); ("level", "-1") ];
      [ ("highway", "pedestrian"); ("level", "0") ];
      [ ("leisure", "swimming_pool") ];
      [ ("leisure", "track") ];
      [ ("natural", "water"); ("intermittent", "yes") ];
      [ ("natural", "water") ];
      [ ("natural", "scrub") ];
      [ ("natural", "heath") ];
      [ ("landuse", "quarry") ];
      [ ("landuse", "construction") ];
      [ ("landuse", "allotments") ];
      [ ("power", "substation") ];
      [ ("boundary", "administrative"); ("admin_level", "2") ];
      [ ("boundary", "administrative"); ("admin_level", "4") ];
      [ ("boundary", "administrative"); ("admin_level", "8") ];
      [ ("boundary", "national_park") ];
      [ ("landuse", "forest") ];
      [ ("landuse", "forest"); ("leaf_type", "needleleaved") ];
      [ ("leaf_type", "mixed"); ("natural", "wood") ];
      [ ("leaf_type", "mixed"); ("natural", "scrub") ];
      [ ("leaf_type", "broadleaved"); ("natural", "wood") ];
      [ ("building", "yes"); ("building:part", "yes"); ("layer", "-1") ];
      [ ("building", "yes"); ("public_transport", "platform"); ("layer", "-1") ];
      [ ("building", "yes"); ("landuse", "grass"); ("layer", "-1") ];
      [ ("building", "no"); ("building:part", "yes") ];
      [ ("natural", "wetland"); ("wetland", "saltmarsh") ];
      [ ("natural", "wetland") ];
      [ ("natural", "shoal") ];
      [ ("natural", "mud"); ("tidal", "yes") ];
      [ ("natural", "wetland"); ("wetland", "tidalflat") ];
      [
        ("landuse", "meadow"); ("natural", "wetland"); ("wetland", "tidalflat");
      ];
      [ ("natural", "water"); ("wetland", "tidalflat") ];
      [ ("wetland", "tidalflat") ];
      [ ("landuse", "salt_pond"); ("natural", "water") ];
      [ ("landuse", "salt_pond") ];
      [ ("landuse", "reservoir") ];
      [ ("landuse", "aquaculture") ];
      [ ("leisure", "pitch") ];
      [ ("leisure", "sports_centre") ];
      [ ("leisure", "stadium") ];
      [ ("aeroway", "aerodrome") ];
      [ ("aeroway", "apron") ];
      [ ("landuse", "farmyard") ];
      [ ("landuse", "farmland") ];
      [ ("golf", "bunker") ];
      [ ("golf", "bunker"); ("natural", "sand") ];
      [ ("golf", "fairway") ];
      [ ("golf", "green") ];
      [ ("tourism", "camp_site") ];
      [ ("waterway", "dam") ];
      [ ("natural", "wetland"); ("wetland", "swamp") ];
      [ ("landuse", "forest"); ("natural", "wetland"); ("wetland", "swamp") ];
      [
        ("landuse", "meadow"); ("natural", "wetland"); ("wetland", "wet_meadow");
      ];
      [ ("natural", "wetland"); ("wetland", "wet_meadow") ];
      [ ("layer", "-1"); ("natural", "wetland"); ("wetland", "wet_meadow") ];
      [ ("landuse", "meadow"); ("wetland", "wet_meadow") ];
      [ ("natural", "wetland"); ("wetland", "reedbed") ];
      [ ("natural", "rock") ];
      [ ("natural", "blockfield") ];
      [ ("natural", "fell") ];
      [ ("man_made", "wastewater_plant") ];
      [ ("landuse", "landfill") ];
    ]
  in
  let area_ways =
    List.mapi
      (fun i tags ->
        road ~tags (i + 1) [ n (5000 + i) 0 i; n (6000 + i) 100 i ])
      area_cases
  in
  let area_tbl = lines_table F.Lines.def (module F.Lines) area_ways in
  let area_got = Array.make (List.length area_cases) (-1) in
  Q.scan area_tbl
  |> Q.iter_batches (fun b ->
      let ids = Batch.column b F.Lines.osm_id in
      let kc =
        Slice.String_list_codes.of_slice (Batch.column b F.Lines.tag_keys)
      and vc =
        Slice.String_list_codes.of_slice (Batch.column b F.Lines.tag_values)
      in
      let cls_of = Style.compile_classifier Area ~keys:kc ~values:vc in
      for r = 0 to Batch.length b - 1 do
        area_got.(Slice.get ids r - 1) <- cls_of r
      done);
  let area_got = Array.to_list area_got
  and area_want = List.map (Style.classify Area) area_cases in
  check "compiled area classifier = Style.classify" (area_got = area_want)
    (String.concat ", "
       (List.map2 (fun g w -> name g ^ "/" ^ name w) area_got area_want));
  let expected_areas =
    [
      "building";
      "building_major";
      "-";
      "-";
      "water";
      "-";
      "water";
      "-";
      "-";
      "building_light";
      "institution";
      "institution";
      "institution";
      "platform";
      "platform";
      "platform";
      "-";
      "-";
      "-";
      "-";
      "-";
      "pedestrian_area";
      "swimming_pool";
      "running_track";
      "water_intermittent";
      "water";
      "scrub";
      "heath";
      "quarry";
      "brownfield";
      "allotments";
      "power_substation";
      "admin_national";
      "admin_boundary";
      "admin_local";
      "protected_area";
      "wood";
      "wood_conifer";
      "wood_mixed";
      "scrub";
      "wood";
      "-";
      "-";
      "grass";
      "building_part";
      "wetland";
      "wetland";
      "shoal";
      "mud";
      "mud";
      "mud";
      "water";
      "-";
      "salt_pond";
      "salt_pond";
      "water";
      "aquaculture";
      "sport";
      "sports_centre";
      "sports_centre";
      "aerodrome";
      "apron";
      "farmyard";
      "farmland";
      "sand";
      "sand";
      "golf_fairway";
      "golf_green";
      "camp_site";
      "dam_area";
      "swamp";
      "swamp";
      "wet_meadow";
      "wet_meadow";
      "wet_meadow";
      "grass";
      "wetland";
      "rock";
      "scree";
      "heath";
      "industrial";
      "landfill";
    ]
  in
  check "private ways"
    (List.for_all
       (fun (want, tags) ->
         let got = name (Style.classify Line tags) in
         String.equal got want
         ||
         (Printf.printf "%s, not %s\n" got want;
          false))
       [
         ("track_private", [ ("highway", "track"); ("access", "agricultural") ]);
         ( "path_private",
           [ ("highway", "path"); ("foot", "private"); ("bicycle", "no") ] );
         ("footway", [ ("highway", "path"); ("foot", "no") ]);
         ( "footway",
           [ ("highway", "path"); ("access", "no"); ("vehicle", "yes") ] );
         ("minor", [ ("highway", "residential"); ("motor_vehicle", "no") ]);
         ( "minor",
           [ ("highway", "residential"); ("access", "yes"); ("motorcar", "no") ]
         );
         ("path_private", [ ("highway", "path"); ("access", "no") ]);
         ("footway", [ ("highway", "path"); ("access", "no"); ("foot", "yes") ]);
         ("path_private", [ ("highway", "footway"); ("access", "private") ]);
         ( "cycle_path",
           [ ("highway", "path"); ("access", "no"); ("bicycle", "designated") ]
         );
         ("path_private", [ ("highway", "cycleway"); ("access", "private") ]);
         ( "path_private",
           [
             ("highway", "path");
             ("access", "no");
             ("sac_scale", "alpine_hiking");
           ] );
         ("track_private", [ ("highway", "track"); ("access", "private") ]);
         ( "track",
           [ ("highway", "track"); ("access", "no"); ("foot", "destination") ]
         );
         ( "track_private",
           [
             ("highway", "track"); ("access", "private"); ("tracktype", "grade1");
           ] );
         ("steps_private", [ ("highway", "steps"); ("access", "private") ]);
         ("service_private", [ ("highway", "pedestrian"); ("access", "no") ]);
         ( "pedestrian",
           [ ("highway", "pedestrian"); ("access", "no"); ("foot", "yes") ] );
         ( "minor_private",
           [
             ("highway", "residential");
             ("access", "private");
             ("surface", "gravel");
           ] );
         ( "minor",
           [
             ("highway", "residential");
             ("access", "no");
             ("motor_vehicle", "yes");
           ] );
         ("minor_private", [ ("highway", "tertiary"); ("access", "no") ]);
         ( "service_private",
           [ ("highway", "service"); ("access", "private"); ("foot", "yes") ] );
         ("footway", [ ("highway", "path"); ("access", "permissive") ]);
         ( "tunnel_track",
           [ ("highway", "track"); ("access", "private"); ("tunnel", "yes") ] );
       ])
    "";
  (* Drawn as private: just the ways that the routing refuses to all. *)
  let module R = Osm_routing.Profile in
  let values = [ ""; "no"; "private"; "forestry"; "yes"; "customers"; "x" ] in
  let combinations keys =
    List.fold_left
      (fun l k ->
        List.concat_map
          (fun tags ->
            List.map
              (fun v -> if String.equal v "" then tags else (k, v) :: tags)
              values)
          l)
      [ [] ] keys
  in
  let is_closed (p : R.t) tags =
    match p.way tags with
    | { forward = None; backward = None } -> true
    | _ -> false
  in
  let agree highways keys closed =
    let tags = combinations keys in
    List.for_all
      (fun h ->
        List.for_all
          (fun tags ->
            let tags = ("highway", h) :: tags in
            let cls = name (Style.classify Line tags) in
            let ok =
              Bool.equal (String.ends_with ~suffix:"_private" cls) (closed tags)
            in
            if not ok then
              Printf.printf "%s: %s\n" cls
                (String.concat " " (List.map (fun (k, v) -> k ^ "=" ^ v) tags));
            ok)
          tags)
      highways
  in
  check "private paths: those the routing refuses on foot and by bicycle"
    (agree [ "path"; "footway"; "cycleway"; "track"; "steps"; "pedestrian" ]
       [ "access"; "vehicle"; "foot"; "bicycle" ] (fun tags ->
         is_closed R.foot tags && is_closed R.bicycle tags))
    "";
  check "private roads: those the routing refuses by car, by their key access"
    (agree [ "residential"; "living_street"; "tertiary"; "service" ]
       [ "access"; "vehicle"; "motor_vehicle"; "motorcar" ] (fun tags ->
         is_closed R.car tags
         && Option.fold ~none:false ~some:Osm_base.Access.is_denied
              (List.assoc_opt "access" tags)))
    "";
  check "narrow gauge drawn as rail"
    (List.map
       (fun tags -> name (Style.classify Line tags))
       [
         [ ("railway", "narrow_gauge") ];
         [ ("railway", "narrow_gauge"); ("service", "siding") ];
         [ ("railway", "funicular") ];
         [ ("railway", "subway") ];
       ]
    = [ "rail"; "rail_service"; "rail"; "subway" ])
    "";
  check "area classes match expected"
    (List.map name area_want = expected_areas)
    (String.concat ", " (List.map name area_want));
  let module P = Osm_render.Poi_style in
  let poi_name c = if c < 0 then "-" else P.categories.(c).name in
  check "POI new categories"
    (List.map
       (fun (named, tags) -> poi_name (P.classify ~named tags))
       [
         (true, [ ("shop", "bakery") ]);
         (true, [ ("shop", "bicycle") ]);
         (false, [ ("amenity", "bicycle_parking") ]);
         (false, [ ("amenity", "bicycle_parking"); ("access", "private") ]);
         (false, [ ("amenity", "bicycle_repair_station") ]);
         (true, [ ("tourism", "alpine_hut") ]);
         (false, [ ("barrier", "gate") ]);
         (false, [ ("barrier", "bollard") ]);
         (false, [ ("ford", "yes") ]);
         (false, [ ("power", "tower") ]);
       ]
    = [
        "bakery";
        "bicycle_shop";
        "bicycle_parking";
        "-";
        "bicycle_repair";
        "alpine_hut";
        "barrier_gate";
        "barrier_bollard";
        "ford";
        "power_tower";
      ])
    "";
  let micons, cicons = P.manifest_icons () in
  let bus_station_px = micons.(cicons.(P.index "bus_station")).icon_px
  and bus_stop_px = micons.(cicons.(P.index "bus_stop")).icon_px in
  check "compact POI icon_px distinct from major icon_px"
    (bus_station_px = 15. && bus_stop_px < bus_station_px)
    (Printf.sprintf "bus_station=%g bus_stop=%g" bus_station_px bus_stop_px);
  let module T = Map_format.Map_theme in
  let classes =
    Array.map (fun (c : Style.style_class) -> c.name) Style.classes
  in
  let layers = Osm_render.Layering.layers () in
  let check_theme th =
    let tl = T.apply_layers th classes layers in
    Array.length tl = Array.length layers
    && Array.for_all2
         (fun (a : Map_format.Map_manifest.layer)
              (b : Map_format.Map_manifest.layer) ->
           Option.is_some a.paint.dash = Option.is_some b.paint.dash
           && Option.is_some a.paint.offset = Option.is_some b.paint.offset)
         layers tl
  in
  check "Map_theme preserves dash/offset masks"
    (List.for_all check_theme T.all)
    "";
  let ink : Map_format.Map_pack.colour =
    { r = 0.2; g = 0.2; b = 0.2; a = 1. }
  in
  let white : Map_format.Map_pack.colour =
    { r = 1.; g = 1.; b = 1.; a = 0.75 }
  in
  let colours th name halo = T.label_colours th name ~colour:ink ~halo in
  check "Map_theme tints white halos by class without changing ink or opacity"
    (List.for_all
       (fun th ->
         let halo name = snd (colours th name white) in
         let water = halo "river"
         and green = halo "park"
         and ivory = halo "village"
         and grey = halo "road_minor" in
         water.b > water.g && water.g > water.r && green.g > green.r
         && green.g > green.b && ivory.r > ivory.g && ivory.g > ivory.b
         && grey.r < ivory.r && grey.r > grey.b
         && List.for_all
              (fun name ->
                let fg, bg = colours th name white in
                fg = ink && bg.a = white.a)
              [ "river"; "park"; "village"; "road_minor" ]
         && halo "square" = grey
         && halo "pedestrian_area" = grey
         && colours th "river" green = (ink, green)
         && colours th "poi_peak" white = (ink, white))
       [ T.General; T.Outdoor; T.Cycling ])
    "";
  (* A name of no class is silently ignored: the borders of the regions were left dark
     on dark so. *)
  let unknown =
    let known = Hashtbl.create 256 in
    let add n = Hashtbl.replace known n () in
    Array.iter (fun (c : Style.style_class) -> add c.name) Style.classes;
    Array.iter
      (fun (c : Osm_render.Label_style.t) -> add c.style.name)
      Osm_render.Label_style.classes;
    Array.iter
      (fun (s : Map_format.Map_labels.style) -> add s.name)
      (Osm_render.Poi_style.styles ());
    (* The themes, their other names, and what names start or end with. *)
    List.iter add
      ([ ""; "bike"; "cycle"; "default"; "hiking"; "night"; "topo" ]
      @ [
          "_lanes";
          "_lane_left";
          "_lane_right";
          "_local";
          "_route_local";
          "_tunnel";
          "poi_";
        ]);
    List.iter
      (fun t ->
        add (T.to_string t);
        add (T.label t))
      T.all;
    List.concat_map
      (fun file ->
        let lexbuf =
          Lexing.from_string
            (In_channel.with_open_bin
               ("../../osm/render/format/" ^ file)
               In_channel.input_all)
        in
        let rec go acc =
          match Lexer.token lexbuf with
          | Parser.EOF -> List.rev acc
          | STRING (s, _, _) when not (Hashtbl.mem known s) -> go (s :: acc)
          | _ -> go acc
        in
        go [])
      [ "map_theme.ml"; "theme_calm.ml" ]
  in
  check "Map_theme names existing classes only" (unknown = [])
    (String.concat ", " unknown);
  let luminance (c : Map_format.Map_pack.colour) =
    let f x =
      if x <= 0.04045 then x /. 12.92 else ((x +. 0.055) /. 1.055) ** 2.4
    in
    (0.2126 *. f c.r) +. (0.7152 *. f c.g) +. (0.0722 *. f c.b)
  in
  let ground =
    luminance { r = 26. /. 255.; g = 30. /. 255.; b = 36. /. 255.; a = 1. }
  and dark = Array.to_list (T.apply_layers T.Dark classes layers) in
  (* The least contrast of the opaque layers of a class, but the edges of bridges. *)
  let contrast name =
    List.fold_left
      (fun m (l : Map_format.Map_manifest.layer) ->
        if
          classes.(l.cls) = name
          && l.paint.colour.a = 1.
          && l.pass <> Map_format.Map_pack.Casing
        then Float.min m ((luminance l.paint.colour +. 0.05) /. (ground +. 0.05))
        else m)
      infinity dark
  in
  let contrasts =
    List.map
      (fun name -> (name, contrast name))
      [ "admin_national"; "admin_boundary"; "admin_local"; "sidewalk" ]
  in
  let at zoom pass name =
    let l =
      List.find
        (fun (l : Map_format.Map_manifest.layer) ->
          classes.(l.cls) = name
          && l.pass = pass
          && Option.is_none l.paint.offset)
        dark
    in
    (luminance (T.layer_colour T.Dark name l ~zoom) +. 0.05) /. (ground +. 0.05)
  in
  let order zoom =
    List.map
      (at zoom Map_format.Map_pack.Inline)
      [ "motorway"; "trunk"; "primary"; "secondary" ]
  in
  let rec falls = function
    | a :: (b :: _ as l) -> a > b +. 0.1 && falls l
    | _ -> true
  in
  let show l = String.concat " " (List.map (Printf.sprintf "%.2f") l) in
  check "Map_theme dark: motorways first, then trunk, primary, secondary"
    (List.for_all (fun z -> falls (order z)) [ 8.; 11.; 14. ])
    (show (order 8.) ^ " / " ^ show (order 14.));
  let signs =
    List.concat_map
      (fun th ->
        List.filter_map
          (fun (c : Osm_render.Label_style.t) ->
            let s = c.style in
            match s.shield with
            | Some sh
              when String.starts_with ~prefix:"ref_" s.name
                   || s.name = "motorway_junction" ->
                let text, fill, _ =
                  T.shield_colours th s.name ~text:s.colour ~fill:sh.fill
                    ~border:sh.border
                in
                let a = luminance text +. 0.05 and b = luminance fill +. 0.05 in
                Some
                  ( T.to_string th ^ " " ^ s.name,
                    Float.max a b /. Float.min a b,
                    (not (T.is_dark th)) || luminance fill < 0.15 )
            | _ -> None)
          (Array.to_list Osm_render.Label_style.classes))
      T.all
  in
  check "Map_theme signs: readable, and no light box on the dark maps"
    (List.length signs = 30
    && List.for_all (fun (_, c, dim) -> c >= 4. && dim) signs)
    (String.concat ", "
       (List.map (fun (n, c, _) -> Printf.sprintf "%s %.1f" n c) signs));
  check "Map_theme low zooms: tunnels in the colours of the roads"
    (List.for_all
       (fun th ->
         let colour name =
           let ls = T.apply_layers th classes layers in
           let l =
             List.find
               (fun (l : Map_format.Map_manifest.layer) ->
                 classes.(l.cls) = name
                 && l.pass = Map_format.Map_pack.Inline
                 && Option.is_none l.paint.offset)
               (Array.to_list ls)
           in
           List.map
             (fun zoom -> T.layer_colour th name l ~zoom)
             [ 6.; 9.; 11.; 11.6; 11.9 ]
         in
         List.for_all
           (fun r -> colour r = colour (r ^ "_tunnel"))
           [ "motorway"; "trunk"; "primary"; "secondary" ])
       T.all)
    "";
  let water = at 14. Map_format.Map_pack.Fill "water"
  and rail = at 9. Map_format.Map_pack.Inline "rail" in
  check "Map_theme dark: water apart from the ground, railways behind"
    (water > 1.3 && rail < List.hd (order 9.) -. 0.5)
    (Printf.sprintf "water %.2f, rail %.2f" water rail);
  check "Map_theme dark: borders and pavements stand out from the ground"
    (List.for_all (fun (_, c) -> c >= 2.5 && c < infinity) contrasts)
    (String.concat ", "
       (List.map (fun (n, c) -> Printf.sprintf "%s %.2f" n c) contrasts));
  (* At low zooms, where the roads have no edges. *)
  let at theme zoom name =
    let layer =
      List.find
        (fun (l : Map_format.Map_manifest.layer) ->
          classes.(l.cls) = name
          && (l.pass = Map_format.Map_pack.Inline || l.pass = Outline))
        (Array.to_list (T.apply_layers theme classes layers))
    in
    T.layer_colour theme name layer ~zoom
  in
  let ground = luminance { r = 0.949; g = 0.937; b = 0.914; a = 1. } in
  let contrast zoom name =
    (ground +. 0.05) /. (luminance (at T.General zoom name) +. 0.05)
  in
  let order =
    [ "motorway"; "trunk"; "primary"; "secondary" ]
    |> List.map (fun n -> (n, contrast 9. n))
  and behind =
    List.map (fun n -> (n, contrast 9. n)) [ "rail"; "admin_boundary" ]
  in
  let rec falls = function
    | (_, a) :: ((_, b) :: _ as l) -> a > b +. 0.1 && falls l
    | _ -> true
  in
  check "Map_theme low zooms: motorways first, railways and borders behind"
    (falls order
    && List.for_all (fun (_, c) -> c < snd (List.hd order) -. 0.4) behind
    && contrast 10.5 "tertiary" > 1.3
    && contrast 11.5 "minor" > 1.15)
    (String.concat ", "
       (List.map
          (fun (n, c) -> Printf.sprintf "%s %.2f" n c)
          (order @ behind
          @ [
              ("tertiary", contrast 10.5 "tertiary");
              ("minor", contrast 11.5 "minor");
            ])));
  let jumps =
    List.concat_map
      (fun th ->
        Array.to_list (T.apply_layers th classes layers)
        |> List.concat_map (fun (l : Map_format.Map_manifest.layer) ->
            let name = classes.(l.cls) in
            let c zoom = T.layer_colour th name l ~zoom in
            let near (a : Map_format.Map_pack.colour)
                (b : Map_format.Map_pack.colour) =
              Float.abs (a.r -. b.r) < 0.02
              && Float.abs (a.g -. b.g) < 0.02
              && Float.abs (a.b -. b.b) < 0.02
            in
            List.init 401 (fun i -> 5. +. (0.02 *. float i))
            |> List.filter (fun z ->
                (not (near (c z) (c (z +. 0.02))))
                || (z >= 13. && not (near (c z) l.paint.colour)))
            |> List.map (Printf.sprintf "%s %s %.2f" (T.to_string th) name)))
      T.all
  in
  check "Map_theme low zooms: no jump, and the map's colours from zoom 13"
    (jumps = [])
    (String.concat ", " (List.sort_uniq compare jumps));
  check "Map_theme keeps dark halos independent of label class"
    (let fg, bg = colours T.Dark "water" white in
     bg.r < fg.r && (fg, bg) = colours T.Dark "road_minor" white)
    "";
  let alphas th routes =
    let tl =
      T.apply_routes th routes classes (T.apply_layers th classes layers)
    in
    let alpha name =
      Array.fold_left
        (fun a (l : Map_format.Map_manifest.layer) ->
          if classes.(l.cls) = name then Float.max a l.paint.colour.a else a)
        0. tl
    in
    let all cycle =
      let shown =
        List.map
          (fun c -> alpha c > 0.)
          (Map_format.Route_sign.line_classes ~cycle)
      in
      assert (List.for_all (Bool.equal (List.hd shown)) shown);
      List.hd shown
    in
    (all true, all false)
  in
  check "Map_theme routes: the theme's, or as chosen in every theme"
    (List.for_all
       (fun th ->
         alphas th T.theme_routes = T.shows_routes th T.theme_routes
         && alphas th { cycling = Some true; hiking = Some true } = (true, true)
         && alphas th { cycling = Some false; hiking = Some false }
            = (false, false))
       T.all)
    "";
  let off = { T.cycling = Some false; hiking = Some true } in
  check "Map_theme routes: a theme switched to turns its own on"
    (T.shows_routes T.Cycling (T.switch_routes ~from:T.General T.Cycling off)
     = (true, true)
    && T.shows_routes T.General
         (T.switch_routes ~from:T.Cycling T.General
            { off with cycling = Some true })
       = (false, true)
    && T.switch_routes ~from:T.General T.Dark off = off)
    "";
  check "marked routes: the wider the network, the sooner; a way has the widest"
    (let zoom ~cycle rank =
       Style.classes.(Style.route_class ~cycle rank).layers
       |> List.fold_left
            (fun z (l : Style.layer) -> Float.min z l.paint.min_zoom)
            infinity
     in
     List.map (zoom ~cycle:false) [ 0; 1; 2; 3 ] = [ 8.; 8.; 10.; 12.5 ]
     && List.map (zoom ~cycle:true) [ 0; 1; 2; 3 ] = [ 7.; 7.; 9.; 11.5 ]
     && Osm_render.Build.join_flags 0b001101 0b101010 = 0b101111
     && Osm_render.Build.join_flags 0b001101 0b000101 = 0b000101
     && Osm_render.Build.network_rank 0b101010 ~cycle:false = Some 2
     && Osm_render.Build.network_rank 0b101010 ~cycle:true = None)
    "";
  check "Map_theme POI zoom promotion/demotion"
    (T.label_zoom T.Outdoor "poi_peak" 14. < 14.
    && T.label_zoom T.Outdoor "poi_restaurant" 17. > 17.
    && List.for_all (fun t -> T.label_zoom t "housenumber" 17. >= 18.) T.all
    && T.label_zoom T.Cycling "poi_bicycle_shop" 15.5 < 15.5
    && T.label_zoom T.Cycling "poi_fuel" 15.5 > 15.5)
    "";
  let cliff_layers =
    let tl = T.apply_layers T.Outdoor classes layers in
    Array.to_list tl
    |> List.filter (fun (l : Map_format.Map_manifest.layer) ->
        classes.(l.cls) = "cliff" && l.pass == Inline)
  in
  check "Outdoor cliffs only darken starting at z=16"
    (cliff_layers <> []
    && List.for_all
         (fun (l : Map_format.Map_manifest.layer) ->
           let c15 = T.layer_colour T.Outdoor "cliff" l ~zoom:15.9 in
           let c16 = T.layer_colour T.Outdoor "cliff" l ~zoom:16. in
           c15.r = l.paint.colour.r && c16.r < c15.r)
         cliff_layers)
    "";
  (* Building part buckets encode height span, not roof tone: Map_theme must not
     tint them differently per bucket. *)
  check "Map_theme does not tone-shade building_part height buckets"
    (let bp_cls = Style.index "building_part" in
     let bwp_cls = Style.index "building_with_parts" in
     let mk cls bucket : Map_format.Map_manifest.layer =
       let l = List.hd Style.classes.(cls).layers in
       {
         cls;
         bucket;
         kind = Map_format.Map_pack.Triangles;
         pass = l.pass;
         z = l.z;
         paint = l.paint;
       }
     in
     let test_layers =
       Array.init 16 (fun b -> mk bp_cls b) |> fun a ->
       Array.append a (Array.init 16 (fun b -> mk bwp_cls b))
     in
     let tl = T.apply_layers T.General classes test_layers in
     let c0 = tl.(0).paint.colour in
     let bp_uniform =
       List.for_all (fun b -> tl.(b).paint.colour = c0) (List.init 16 Fun.id)
     in
     let bwp_varied = tl.(16).paint.colour <> tl.(16 + 10).paint.colour in
     bp_uniform && bwp_varied)
    "";
  check "Building_height trims whitespace and parses ft suffix"
    (let module H = Map_format.Building_height in
     H.number " 12 m" = Some 12.
     && H.of_tags ~height:(Some " 30 ft ") ~storeys:None
        = H.level (0.3048 *. 30.))
    "";
  (* Verify the 7-bit polygon classification cache stays enabled (< 127 area codes). *)
  check "Build.extent populates polygon classification cache"
    (let module P = F.Polygons in
     let polys =
       Table.build P.def
         [
           Table.values P.osm_type [ "way" ];
           Table.values P.osm_id [ 1 ];
           Table.values P.lons [ [ 0; 1000; 1000; 0 ] ];
           Table.values P.lats [ [ 0; 0; 1000; 1000 ] ];
           Table.values P.rings [ [ 0; 4 ] ];
           Table.values P.polygons [ [ 0; 1 ] ];
           Table.values P.complete [ true ];
           Table.values P.diagnostics [ "" ];
           Table.values P.tag_keys [ [ "building" ] ];
           Table.values P.tag_values [ [ "yes" ] ];
           Table.values P.min_lon [ 0 ];
           Table.values P.min_lat [ 0 ];
           Table.values P.max_lon [ 1000 ];
           Table.values P.max_lat [ 1000 ];
           Table.values P.hilbert [ 0 ];
         ]
     in
     let t =
       {
         Osm_render.Build.polygons = polys;
         lines;
         coastlines;
         sea = polys;
         points = lines;
       }
     in
     Osm_render.Build.clear_polygon_classes ();
     ignore (Osm_render.Build.extent t);
     Option.is_some (Osm_render.Build.cached_polygon_classes polys))
    ""

let () =
  test_tracks ();
  test_classifier ();
  test_random_tags ();
  test_pair ();
  test_chains ();
  test_concat ();
  test_runs ();
  test_queries ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
