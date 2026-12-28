(* The files beside a map: the places to search for and the metro lines, on synthetic
   tables with known answers. *)

open Engine
module F = Osm_geometry.Feature_tables
module Build = Osm_render.Build
module Places = Osm_render.Places
module Transit = Osm_render.Transit
module RT = Osm_base.Rel_tags
module RM = Osm_base.Rel_members

let failures = ref 0

let check name ok =
  Printf.printf "%s %s\n%!" (if ok then "ok  " else "FAIL") name;
  if not ok then incr failures

let e7 v = int_of_float (Float.round (v *. 1e7))
let build def rows cols = Table.build def (List.map (fun c -> c rows) cols)
let col e f rows = Table.values e (List.map f rows)

(* ---- Tables ---- *)

(* (level, name, rings of (lon, lat) in degrees), the first ring the outer one *)
let polygons rows =
  let module P = F.Polygons in
  let pts (_, _, rings) = List.concat rings in
  let xs r = List.map (fun (x, _) -> e7 x) (pts r)
  and ys r = List.map (fun (_, y) -> e7 y) (pts r) in
  let fold f l = List.fold_left f (List.hd l) l in
  build P.def rows
    [
      col P.osm_type (fun _ -> "relation");
      col P.osm_id (fun (l, n, _) -> Hashtbl.hash (l, n));
      col P.lons xs;
      col P.lats ys;
      col P.rings (fun (_, _, rings) ->
          List.rev
            (List.fold_left
               (fun acc r -> (List.hd acc + List.length r) :: acc)
               [ 0 ] rings));
      col P.polygons (fun (_, _, rings) -> [ 0; List.length rings ]);
      col P.complete (fun _ -> true);
      col P.diagnostics (fun _ -> "");
      col P.tag_keys (fun _ -> [ "admin_level"; "boundary"; "name" ]);
      col P.tag_values (fun (l, n, _) -> [ l; "administrative"; n ]);
      col P.min_lon (fun r -> fold min (xs r));
      col P.min_lat (fun r -> fold min (ys r));
      col P.max_lon (fun r -> fold max (xs r));
      col P.max_lat (fun r -> fold max (ys r));
      col P.hilbert (fun _ -> 0);
    ]

(* (lon, lat, tags sorted by key) *)
let points rows =
  let module N = F.Points in
  let rows = List.mapi (fun i r -> (i, r)) rows in
  build N.def rows
    [
      col N.osm_id fst;
      col N.lon (fun (_, (x, _, _)) -> e7 x);
      col N.lat (fun (_, (_, y, _)) -> e7 y);
      col N.tag_keys (fun (_, (_, _, t)) -> List.map fst t);
      col N.tag_values (fun (_, (_, _, t)) -> List.map snd t);
      col N.hilbert (fun _ -> 0);
    ]

let lines rows =
  let module L = F.Lines in
  let xs (_, p) = List.map (fun (x, _) -> e7 x) p
  and ys (_, p) = List.map (fun (_, y) -> e7 y) p in
  let fold f l = List.fold_left f (List.hd l) l in
  build L.def rows
    [
      col L.osm_id fst;
      col L.lons xs;
      col L.lats ys;
      col L.first_node (fun _ -> 0);
      col L.last_node (fun _ -> 1);
      col L.complete (fun _ -> true);
      col L.tag_keys (fun _ -> [ "railway" ]);
      col L.tag_values (fun _ -> [ "subway" ]);
      col L.min_lon (fun r -> fold min (xs r));
      col L.min_lat (fun r -> fold min (ys r));
      col L.max_lon (fun r -> fold max (xs r));
      col L.max_lat (fun r -> fold max (ys r));
      col L.hilbert (fun _ -> 0);
    ]

let square x0 y0 x1 y1 = [ (x0, y0); (x1, y0); (x1, y1); (x0, y1); (x0, y0) ]

let tables ?(areas = [ ("4", "Region", [ square 0. 0. 10. 10. ]) ])
    ?(nodes = []) ?(ways = [ (999, [ (0., 0.); (0.1, 0.) ]) ]) () : Build.tables
    =
  let nodes = if nodes = [] then [ (0., 0., []) ] else nodes in
  let lines = lines ways in
  {
    polygons = polygons areas;
    lines;
    coastlines = lines;
    sea = lines;
    points = points nodes;
  }

(* ---- Places ---- *)

let place ?population kind name x y =
  ( x,
    y,
    [ ("name", name); ("place", kind) ]
    @ match population with None -> [] | Some p -> [ ("population", p) ] )

let test_places () =
  let t =
    tables
      ~areas:
        [
          ("4", "Region", [ square 0. 0. 10. 10. ]);
          (* With a hole, and a slanted side. *)
          ( "6",
            "Department",
            [ [ (1., 1.); (5., 1.); (1., 5.); (1., 1.) ]; square 1.5 1.5 2. 2. ]
          );
          ("8", "Commune", [ square 0. 0. 10. 10. ]);
        ]
      ~nodes:
        [
          place "hamlet" "Hamlet" 1.2 1.2;
          place "village" "Small" 2.9 2.9 ~population:"900";
          place "village" "Beyond" 3.1 3.1 ~population:"1 200";
          place "city" "Hole" 1.7 1.7 ~population:"5,000";
          place "town" "Outside" 11. 11.;
          place "village" "  " 1.2 1.3;
          place "farm" "Farm" 1.2 1.3;
          place "hamlet" "Hamlet" 1.205 1.2;
          place "hamlet" "Hamlet" 4. 1.5;
          (2., 3., [ ("name", "Halt"); ("railway", "station") ]);
          (2.001, 3., [ ("name", "Halt"); ("railway", "station") ]);
          (2., 3., [ ("name", "Entrance"); ("railway", "subway_entrance") ]);
        ]
      ()
  in
  let got =
    List.map (fun (p : Places.place) -> (p.name, p.area)) (Places.extract t)
  in
  check
    "places: order, area (hole, slanted side, coarser level, none), duplicates"
    (got
    = [
        ("Hole", "Region");
        ("Outside", "");
        ("Beyond", "Region");
        ("Small", "Department");
        ("Halt", "Department");
        ("Hamlet", "Department");
        ("Hamlet", "Department");
      ]);
  (* Open rings (as geometry/polygons actually stores them), population edge
     cases, and deterministic tie-breaking on overlapping equal-level areas. *)
  let open_square x0 y0 x1 y1 = [ (x0, y0); (x1, y0); (x1, y1); (x0, y1) ] in
  let t_open =
    tables
      ~areas:
        [
          ("6", "Beta", [ open_square 0. 0. 5. 5. ]);
          ("6", "Alpha", [ open_square 0. 0. 5. 5. ]);
          ("4", "Outer", [ [ (0., 0.); (10., 0.); (10., 10.); (0., 10.) ] ]);
        ]
      ~nodes:
        [
          place "city" "Inside" 2.5 2.5 ~population:"500 (2020)";
          place "city" "Range" 7.5 2.5 ~population:"100-200";
          place "city" "Big" 12. 2.5 ~population:"2,133,111";
        ]
      ()
  in
  let got_open = Places.extract t_open in
  check "places: open rings closing edge, population parsing, tie-breaking"
    (List.map
       (fun (p : Places.place) -> (p.name, p.population, p.area))
       got_open
    = [
        ("Big", 2133111, ""); ("Inside", 500, "Alpha"); ("Range", 100, "Outer");
      ])

(* ---- Metro lines ---- *)

let test_transit db =
  let rels =
    [
      (* Two directions, sharing way 1; the colour is the master's. *)
      (10, [ ("ref", "A"); ("route", "subway"); ("type", "route") ]);
      (11, [ ("ref", "A"); ("route", "subway"); ("type", "route") ]);
      ( 12,
        [
          ("colour", "#F80");
          ("route_master", "subway");
          ("type", "route_master");
        ] );
      (13, [ ("route", "bus"); ("type", "route") ]);
      ( 14,
        [
          ("ref", "B");
          ("route", "tram");
          ("state", "proposed");
          ("type", "route");
        ] );
      ( 15,
        [
          ("colour", "navy"); ("ref", "C"); ("route", "tram"); ("type", "route");
        ] );
      (* Two un-mastered tram 1 routes in far-apart cities must not merge. *)
      ( 16,
        [
          ("colour", "red"); ("ref", "1"); ("route", "tram"); ("type", "route");
        ] );
      ( 17,
        [
          ("colour", "blue"); ("ref", "1"); ("route", "tram"); ("type", "route");
        ] );
      (* A proposed route_master suppresses its child route. *)
      (18, [ ("ref", "D"); ("route", "tram"); ("type", "route") ]);
      ( 19,
        [
          ("route_master", "tram");
          ("state", "proposed");
          ("type", "route_master");
        ] );
    ]
  in
  let members =
    [
      (10, "way", 1, "");
      (10, "way", 2, "forward");
      (10, "way", 5, "platform");
      (10, "node", 1, "stop");
      (11, "way", 3, "");
      (11, "way", 1, "");
      (12, "relation", 10, "");
      (12, "relation", 11, "");
      (13, "way", 4, "");
      (14, "way", 4, "");
      (15, "way", 4, "");
      (15, "way", 77, "");
      (16, "way", 6, "");
      (17, "way", 7, "");
      (18, "way", 4, "");
      (19, "relation", 18, "");
    ]
  in
  let tags =
    List.concat_map (fun (r, l) -> List.map (fun (k, v) -> (r, k, v)) l) rels
  in
  let members =
    List.mapi (fun i (r, ty, m, role) -> (r, i, ty, m, role)) members
  in
  Db.materialize db RT.path
    (Q.scan
       (build RT.def tags
          [
            col RT.rel (fun (r, _, _) -> r);
            col RT.key (fun (_, k, _) -> k);
            col RT.value (fun (_, _, v) -> v);
          ]));
  Db.materialize db RM.path
    (Q.scan
       (build RM.def members
          [
            col RM.rel (fun (r, _, _, _, _) -> r);
            col RM.seq (fun (_, s, _, _, _) -> s);
            col RM.member_type (fun (_, _, t, _, _) -> t);
            col RM.member (fun (_, _, _, m, _) -> m);
            col RM.role (fun (_, _, _, _, r) -> r);
          ]));
  let t =
    tables
      ~ways:
        [
          (1, [ (0.1, 0.); (0., 0.) ]);
          (* On the way: a point in line, which is dropped, and one that is not. *)
          (2, [ (0.1, 0.); (0.15, 0.); (0.2, 0.); (0.3, 0.1) ]);
          (3, [ (0.3, 0.1); (0.1, 0.) ]);
          (4, [ (1., 1.); (1.1, 1.) ]);
          (5, [ (5., 5.); (5.1, 5.) ]);
          (6, [ (2., 45.); (2.05, 45.) ]);
          (7, [ (13., 52.); (13.05, 52.) ]);
        ]
      ()
  in
  let ls = Transit.extract db t in
  check
    "transit: lines A, C, and two separate city trams 1 (no proposed master)"
    (List.map (fun (l : Transit.line) -> l.label) ls = [ "A"; "C"; "1"; "1" ]);
  let a = List.hd ls and c = List.nth ls 1 in
  let t1 = List.nth ls 2 and t2 = List.nth ls 3 in
  check "transit: far-apart tram 1 routes keep distinct colours"
    (t1.colour = Some (255, 0, 0) && t2.colour = Some (0, 0, 255));
  let p l = Array.of_list (List.map (fun (x, y) -> (e7 x, e7 y)) l) in
  check "transit: ways joined end to end, turned, each once, simplified"
    (a.paths
    = [ p [ (0., 0.); (0.2, 0.); (0.3, 0.1) ]; p [ (0.3, 0.1); (0.1, 0.) ] ]);
  check "transit: the ends, once for both directions"
    (List.sort compare a.ends = [ (0, 0); (e7 0.3, e7 0.1) ]);
  check "transit: colours, from the master too"
    (a.colour = Some (0xff, 0x88, 0) && c.colour = Some (0, 0, 0x80));
  check "transit: modes" (a.mode = Transit.Metro && c.mode = Transit.Tram);
  check "transit: a missing way is left out" (List.length c.paths = 1);
  List.iter
    (fun (s, want) ->
      check ("transit: colour " ^ s) (Transit.parse_colour s = want))
    [
      ("#A1b2C3", Some (0xa1, 0xb2, 0xc3));
      (" Red ", Some (255, 0, 0));
      ("", None);
      ("#12", None);
      ("#ggg", None);
      ("a1b2c3", None);
      ("\"><script>", None);
    ]

(* ---- The signs of marked routes ---- *)

let test_route_signs db =
  let hiking ?(more = []) network =
    [ ("network", network); ("route", "hiking"); ("type", "route") ] @ more
  in
  let super route network more =
    [ ("network", network); ("route", route); ("type", "superroute") ] @ more
  in
  let rels =
    [
      ( 1,
        hiking "lwn"
          ~more:[ ("osmc:symbol", "yellow::yellow_bar"); ("name", "Lake") ] );
      ( 2,
        hiking "nwn"
          ~more:
            [ ("osmc:symbol", "red::white_upper:red_lower"); ("ref", "GR 5") ]
      );
      (* Another stage of it. *)
      (3, hiking "nwn" ~more:[ ("osmc:symbol", "red::white_upper:red_lower") ]);
      (4, hiking "rwn" ~more:[ ("ref", "T1") ]);
      ( 5,
        [
          ("network", "icn");
          ("osmc:symbol", "blue:blue:white_dot");
          ("ref", "EV6;V50");
          ("route", "bicycle");
          ("type", "route");
        ] );
      ( 6,
        [
          ("network", "rcn");
          ("network:type", "node_network");
          ("ref", "12-34");
          ("route", "bicycle");
          ("type", "route");
        ] );
      ( 7,
        hiking "nwn"
          ~more:[ ("osmc:symbol", "::red_bar"); ("state", "proposed") ] );
      (* Sections of longer routes: the GR 1 in Fontainebleau, part of the E3, itself
         part of a longer one (and, by mistake, of its own part). *)
      ( 20,
        hiking "nwn"
          ~more:
            [
              ("osmc:symbol", "red::white_upper:red_lower");
              ("from", "Franchard");
              ("to", "Chartrettes");
            ] );
      ( 21,
        super "hiking" "nwn"
          [
            ("osmc:symbol", "red::white_upper:red_lower:1:black");
            ("ref", "GR 1");
            ("name", "Tour");
          ] );
      ( 22,
        super "hiking" "iwn"
          [
            ("osmc:symbol", "blue:blue::E3:yellow");
            ("ref", "E3");
            ("name", "France");
          ] );
      ( 23,
        super "hiking" "iwn"
          [
            ("osmc:symbol", "blue:blue::E3:yellow");
            ("ref", "E3");
            ("name", "Europe");
          ] );
      (* Without a sign of its own; proposed. *)
      (24, hiking "nwn");
      (25, hiking "nwn" ~more:[ ("state", "proposed") ]);
      (* The waymark on the section, the number on the route. *)
      (26, hiking "nwn" ~more:[ ("osmc:symbol", "red::white_upper:red_lower") ]);
      (27, super "hiking" "nwn" [ ("ref", "GR 7"); ("name", "Vosges") ]);
      (* Another number: two routes. *)
      ( 28,
        hiking "nwn"
          ~more:[ ("osmc:symbol", "red::white_upper:red_lower:11:black") ] );
      (* Cycle routes; a hiking route with a cycle route as member. *)
      ( 29,
        [
          ("network", "ncn");
          ("ref", "EV3");
          ("name", "Section");
          ("route", "bicycle");
          ("type", "route");
        ] );
      (30, super "bicycle" "icn" [ ("ref", "EV3"); ("name", "Pilgrims") ]);
    ]
  in
  let tags =
    List.concat_map (fun (r, l) -> List.map (fun (k, v) -> (r, k, v)) l) rels
  in
  let members =
    [ (1, 10); (2, 10); (3, 10); (4, 10); (5, 10); (6, 11); (7, 11); (1, 12) ]
    @ [ (20, 20); (24, 24); (25, 25); (26, 26); (28, 28); (29, 29) ]
  in
  let sections =
    [ (21, 20); (22, 20); (23, 22); (22, 23) ]
    @ [ (21, 24); (21, 25); (27, 26); (21, 28); (30, 29); (21, 29) ]
  in
  let members =
    List.map (fun (r, w) -> (r, "way", w)) members
    @ List.map (fun (r, m) -> (r, "relation", m)) sections
  in
  Db.materialize db RT.path
    (Q.scan
       (build RT.def tags
          [
            col RT.rel (fun (r, _, _) -> r);
            col RT.key (fun (_, k, _) -> k);
            col RT.value (fun (_, _, v) -> v);
          ]));
  Db.materialize db RM.path
    (Q.scan
       (build RM.def members
          [
            col RM.rel (fun (r, _, _) -> r);
            col RM.seq (fun (_, _, m) -> m);
            col RM.member_type (fun (_, t, _) -> t);
            col RM.member (fun (_, _, m) -> m);
            col RM.role (fun _ -> "");
          ]));
  let t = tables () in
  List.iter
    (fun (path, table) -> Db.materialize db path (Q.scan table))
    [
      (F.Points.path, t.points);
      (F.Polygons.path, t.polygons);
      (F.Lines.path, t.lines);
      (F.Coastlines.path, t.coastlines);
    ];
  let signs = Build.route_signs (Build.tables_of_db db) in
  let of_way w =
    List.map
      (fun (s : Build.route_sign) -> (s.cycle, s.rank, s.sign, s.name))
      (signs w)
  in
  check "route signs: by rank, each once, the waymark or the number"
    (of_way 10
    = [
        (true, 0, "#i:=EV6", "EV6;V50");
        (false, 1, "white:white_upper:red_lower", "");
        (false, 1, "white:white_upper:red_lower", "GR 5");
        (false, 2, "#h:=T1", "T1");
        (false, 3, "white:yellow_bar", "Lake");
      ]);
  check "route signs: no link of a node network, nothing proposed"
    (of_way 11 = []);
  check "route signs: one route, none"
    (of_way 12 = [ (false, 3, "white:yellow_bar", "Lake") ] && of_way 13 = []);
  let gr n = "white:white_upper:red_lower:=" ^ n in
  let gr1 = (false, 1, gr "1", "GR 1 · Tour") in
  check
    "route signs: a section has those of the routes it is part of, each once"
    (of_way 20 = [ (false, 0, "blue:=E3:~yellow", "E3 · Europe"); gr1 ]);
  check "route signs: a section without a sign; proposed"
    (of_way 24 = [ gr1 ] && of_way 25 = []);
  check "route signs: the waymark of the section with the number of the route"
    (of_way 26 = [ (false, 1, gr "GR 7", "GR 7 · Vosges") ]);
  check "route signs: another number"
    (of_way 28 = [ gr1; (false, 1, gr "11", "") ]);
  check "route signs: cycle routes, not as hiking ones"
    (of_way 29 = [ (true, 0, "#i:=EV3", "EV3 · Pilgrims") ])

(* ---- The long rivers ---- *)

(* Along the equator, where 0.1 degree is 11.12 km. (id, tags sorted by key, first node,
   last node, length in tenths of a degree) *)
let test_rivers db =
  let module LM = Osm_render.Line_merge in
  let module Style = Osm_render.Style in
  let module Int_tbl = Hashtbl.Make (Int) in
  let river ?name () =
    (match name with Some n -> [ ("name", n) ] | None -> [])
    @ [ ("waterway", "river") ]
  and canal = [ ("waterway", "canal") ]
  and tunnel v = [ ("highway", v); ("tunnel", "yes") ] in
  let ways =
    [
      (* Relation 1: 120 km, a canalised stretch included, not the side channel. *)
      (1, river (), 1, 2, 6);
      (2, canal, 2, 3, 5);
      (3, river (), 2, 3, 9);
      (* Relation 2, a canal of 222 km, that follows a river of its own (3). *)
      (4, canal, 10, 11, 15);
      (5, river ~name:"Oust" (), 11, 12, 5);
      (* By name: 67 km in two ways, but not with the other river of this name. *)
      (6, river ~name:"Long" (), 20, 21, 3);
      (7, river ~name:"Long" (), 22, 21, 3);
      (8, river ~name:"Long" (), 30, 31, 4);
      (9, river ~name:"Other" (), 21, 32, 4);
      (* Alone, 211 km; without a name. *)
      (10, river ~name:"Great" (), 40, 41, 19);
      (11, river (), 50, 51, 4);
      (12, [ ("name", "Great"); ("waterway", "stream") ], 41, 42, 19);
      (* Roads in tunnels: only the large ones, but for the slip roads. *)
      (20, tunnel "motorway", 60, 61, 1);
      (21, tunnel "secondary", 62, 63, 1);
      (22, tunnel "motorway_link", 64, 65, 1);
      (23, tunnel "tertiary", 66, 67, 1);
      (24, [ ("highway", "motorway") ], 61, 68, 1);
    ]
  in
  let rels =
    [
      ( 1,
        [ ("type", "waterway"); ("waterway", "river") ],
        [ (1, "main_stream"); (2, ""); (3, "side_stream"); (99, "") ] );
      (2, [ ("type", "waterway"); ("waterway", "canal") ], [ (4, ""); (5, "") ]);
      (3, [ ("type", "waterway") ], [ (5, "main_stream") ]);
      (4, [ ("type", "route"); ("route", "canoe") ], [ (1, ""); (11, "") ]);
    ]
  in
  let tags =
    List.concat_map (fun (r, t, _) -> List.map (fun kv -> (r, kv)) t) rels
  and members =
    List.concat_map
      (fun (r, _, m) -> List.mapi (fun i (w, role) -> (r, i, w, role)) m)
      rels
  in
  Db.materialize db RT.path
    (Q.scan
       (build RT.def tags
          [
            col RT.rel fst;
            col RT.key (fun (_, (k, _)) -> k);
            col RT.value (fun (_, (_, v)) -> v);
          ]));
  Db.materialize db RM.path
    (Q.scan
       (build RM.def members
          [
            col RM.rel (fun (r, _, _, _) -> r);
            col RM.seq (fun (_, i, _, _) -> i);
            col RM.member_type (fun _ -> "way");
            col RM.member (fun (_, _, w, _) -> w);
            col RM.role (fun (_, _, _, role) -> role);
          ]));
  let t =
    let module L = F.Lines in
    let last (_, _, _, _, l) = l * 1_000_000 in
    build L.def ways
      [
        col L.osm_id (fun (i, _, _, _, _) -> i);
        col L.lons (fun w -> [ 0; last w ]);
        col L.lats (fun _ -> [ 0; 0 ]);
        col L.first_node (fun (_, _, n, _, _) -> n);
        col L.last_node (fun (_, _, _, n, _) -> n);
        col L.complete (fun _ -> true);
        col L.tag_keys (fun (_, t, _, _, _) -> List.map fst t);
        col L.tag_values (fun (_, t, _, _, _) -> List.map snd t);
        col L.min_lon (fun _ -> 0);
        col L.min_lat (fun _ -> 0);
        col L.max_lon last;
        col L.max_lat (fun _ -> 0);
        col L.hilbert (fun _ -> 0);
      ]
  in
  Db.materialize db F.Lines.path (Q.scan t);
  let long =
    Osm_render.River_length.compute db ~lines:(F.Lines.table db)
    |> Int_tbl.to_seq
    |> Seq.map (fun (w, m) -> (w, m / 1000))
    |> List.of_seq |> List.sort compare
  in
  check
    (Printf.sprintf "rivers: whole lengths (%s)"
       (String.concat ", "
          (List.map (fun (w, l) -> Printf.sprintf "%d: %d" w l) long)))
    (long = [ (1, 122); (2, 122); (5, 55); (6, 66); (7, 66); (10, 211) ]);
  let other = tables () in
  List.iter
    (fun (path, table) -> Db.materialize db path (Q.scan table))
    [
      (F.Points.path, other.points);
      (F.Polygons.path, other.polygons);
      (F.Coastlines.path, other.coastlines);
    ];
  let rows = ref [] in
  LM.classified (Build.tables_of_db db)
  |> Q.iter_rows (fun r ->
      let id = Row.get r LM.Line.osm_id
      and name = Style.name (Row.get r LM.Line.cls) in
      if id > 1 lsl 48 || id = 1 || (id >= 20 && id <= 24) then
        rows := (id, name) :: !rows);
  let l w name = (LM.long_river_id w, name) in
  check "rivers: a second line for the long ones"
    (List.sort compare
       (List.filter
          (fun (_, name) -> String.starts_with ~prefix:"river" name)
          !rows)
    = [
        (1, "river");
        l 1 "river_100km";
        l 2 "river_100km";
        l 5 "river_50km";
        l 6 "river_50km";
        l 7 "river_50km";
        l 10 "river_200km";
      ]);
  check "tunnels: a second line for the large roads"
    (List.sort compare
       (List.filter
          (fun (_, name) -> not (String.starts_with ~prefix:"river" name))
          !rows)
    = [
        (20, "tunnel_major");
        (21, "tunnel_major");
        (22, "tunnel_major");
        (23, "tunnel_minor");
        (24, "motorway");
        (LM.low_tunnel_id 20, "motorway_tunnel");
        (LM.low_tunnel_id 21, "secondary_tunnel");
      ]);
  let module T = Osm_render.Tiers in
  let tiers name =
    Array.to_list T.defaults
    |> List.filter (fun t -> T.in_tier t (Style.index name))
    |> List.map (fun (t : T.tier) -> t.min_zoom)
  in
  check "rivers: in the tiers below zoom 10 only"
    (tiers "river_200km" = [ 0.; 7. ]
    && tiers "river_100km" = [ 7. ]
    && tiers "river_50km" = [ 7. ]
    && tiers "river" = [ 10.; 12.; 14. ]);
  check "tunnels: drawn as the roads in the tiers below zoom 12 only"
    (List.for_all
       (fun road ->
         tiers (road ^ "_tunnel")
         = List.filter (fun z -> z < Style.tunnel_zoom) (tiers road))
       [ "motorway"; "trunk"; "primary"; "secondary" ]
    && tiers "motorway_tunnel" = [ 0.; 7.; 10. ]
    && tiers "tunnel_major" = [ 12.; 14. ])

let () =
  test_places ();
  let dir = Filename.temp_dir "osm-ng-sidecars-" "" in
  Fun.protect
    ~finally:(fun () ->
      ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir))))
    (fun () ->
      let db = Db.create (Filename.concat dir "db") in
      test_transit db;
      let path = Filename.concat dir "x.transit.json" in
      check "transit: file written"
        (Transit.write_json db (tables ()) path = 0
        && not (Sys.file_exists path));
      test_route_signs (Db.create (Filename.concat dir "routes"));
      test_rivers (Db.create (Filename.concat dir "rivers")));
  if !failures > 0 then exit 1
