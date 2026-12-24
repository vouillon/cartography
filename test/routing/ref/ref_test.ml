(* Small unit checks of the reference implementation. Run the built
   executable; it exits with 1 on the first failure. *)

open Routing_reference

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.printf "FAIL: %s\n%!" name
  end

let maxspeed () =
  List.iter
    (fun (s, expected) ->
      check (Printf.sprintf "maxspeed %S" s) (parse_maxspeed s = expected))
    [
      ("50", Some 50);
      ("050", Some 50);
      ("300", Some 300);
      ("301", None);
      ("0", None);
      ("30 mph", Some 48);
      ("30mph", Some 48);
      ("186 mph", Some 299);
      ("187 mph", None);
      ("50 km/h", Some 50);
      ("50km/h", Some 50);
      ("50 kmh", Some 50);
      ("50kph", Some 50);
      ("50  km/h", None);
      ("50 ", None);
      (" 50", None);
      ("+50", None);
      ("50.5", None);
      ("none", None);
      ("walk", Some 5);
      ("", None);
      ("mph", None);
      ("RU:urban", None);
      ("99999999999999999999999999", None);
      ("99999999999999999999999999 mph", None);
      ("50 MPH", None);
      ("0x10", None);
      ("1_0", None);
    ]

let speeds () =
  let s tags = profile_speeds tags in
  check "residential oneway=-1"
    (s [ ("highway", "residential"); ("oneway", "-1") ]
    = [| (None, Some 250); (None, Some 180); (Some 45, Some 45) |]);
  check "motorway"
    (s [ ("highway", "motorway") ]
    = [| (Some 1100, None); (None, None); (None, None) |]);
  check "primary maxspeed"
    (s [ ("highway", "primary"); ("maxspeed", "120") ]
    = [| (Some 1020, Some 1020); (Some 180, Some 180); (Some 45, Some 45) |]);
  check "primary maxspeed low"
    (s [ ("highway", "primary"); ("maxspeed", "10") ]
    = [| (Some 80, Some 80); (Some 100, Some 100); (Some 45, Some 45) |]);
  check "cycleway opposite"
    (s
       [
         ("highway", "residential"); ("oneway", "yes"); ("cycleway", "opposite");
       ]
    = [| (Some 250, None); (Some 180, Some 180); (Some 45, Some 45) |]);
  check "oneway:bicycle=no wins"
    (s
       [
         ("highway", "residential"); ("oneway", "yes"); ("oneway:bicycle", "no");
       ]
    = [| (Some 250, None); (Some 180, Some 180); (Some 45, Some 45) |]);
  check "footway access=no foot=yes"
    (s [ ("highway", "footway"); ("access", "no"); ("foot", "yes") ]
    = [| (None, None); (None, None); (Some 45, Some 45) |]);
  check "unknown access value falls through"
    (s [ ("highway", "path"); ("bicycle", "dismount"); ("access", "no") ]
    = [| (None, None); (None, None); (None, None) |]);
  check "area=yes"
    (s [ ("highway", "pedestrian"); ("area", "yes") ]
    = [| (None, None); (None, None); (None, None) |]);
  check "ferry ignores maxspeed"
    (s [ ("route", "ferry"); ("maxspeed", "50") ]
    = [| (Some 100, Some 100); (Some 100, Some 100); (Some 100, Some 100) |]);
  check "roundabout"
    (s [ ("highway", "primary"); ("junction", "roundabout") ]
    = [| (Some 650, None); (Some 180, None); (Some 45, Some 45) |]);
  check "duplicate keys: smallest value"
    (s [ ("highway", "residential"); ("oneway", "yes"); ("oneway", "-1") ]
    = [| (None, Some 250); (None, Some 180); (Some 45, Some 45) |]);
  check "oneway:foot reversible"
    (s [ ("highway", "path"); ("oneway:foot", "reversible") ]
    = [| (None, None); (Some 120, Some 120); (None, None) |])

(* The speeds from the tags of the surface, and per direction. *)
let more_speeds () =
  let check tags expected =
    let s = profile_speeds tags in
    check
      (String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) tags))
      (Array.map fst s = expected)
  in
  let way c l = ("highway", c) :: l in
  check
    (way "secondary" [ ("maxspeed", "50") ])
    [| Some 400; Some 180; Some 45 |];
  check
    (way "secondary"
       [ ("maxspeed", "50"); ("maxspeed:forward", "90"); ("lanes", "2") ])
    [| Some 720; Some 180; Some 45 |];
  check
    (way "residential" [ ("maxspeed", "30") ])
    [| Some 240; Some 180; Some 45 |];
  check (way "service" [ ("maxspeed", "50") ]) [| Some 150; Some 150; Some 45 |];
  check
    (way "residential" [ ("surface", "sett") ])
    [| Some 250; Some 120; Some 45 |];
  check
    (way "primary" [ ("surface", "sett"); ("cycleway:right", "track") ])
    [| Some 400; Some 180; Some 45 |];
  check
    (way "track" [ ("tracktype", "grade5"); ("surface", "mud") ])
    [| None; Some 40; Some 30 |];
  check (way "track" [ ("tracktype", "grade1") ]) [| None; Some 180; Some 45 |];
  check (way "path" [ ("surface", "asphalt") ]) [| None; Some 120; Some 45 |];
  check
    (way "path" [ ("bicycle", "designated"); ("smoothness", "bad") ])
    [| None; Some 130; Some 45 |];
  check (way "footway" [ ("bicycle", "yes") ]) [| None; Some 120; Some 45 |];
  check
    (way "path" [ ("sac_scale", "alpine_hiking") ])
    [| None; Some 120; Some 20 |];
  check
    (way "living_street" [ ("bicycle_road", "yes") ])
    [| Some 100; Some 180; Some 45 |];
  check
    [ ("route", "ferry"); ("surface", "mud") ]
    [| Some 100; Some 100; Some 100 |]

let stresses () =
  let check ?(signed = false) c tags expected =
    let tags = ("highway", c) :: tags in
    check
      (String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) tags))
      (( way_stress ~signed tags ~forward:true,
         way_stress ~signed tags ~forward:false )
      = expected)
  in
  let one_way = ("oneway", "yes") in
  let two_way = [ one_way; ("oneway:bicycle", "no") ] in
  check "cycleway" [] (0, 0);
  check "primary" [] (200, 200);
  check "primary" ~signed:true [] (133, 133);
  check "primary" [ ("maxspeed", "80"); ("lanes", "4") ] (300, 300);
  check "primary" [ ("maxspeed", "30") ] (120, 120);
  check "secondary" [ one_way; ("lanes", "3") ] (175, 175);
  check "secondary" [ ("motor_vehicle", "no") ] (10, 10);
  check "tertiary" [ ("cyclestreet", "yes") ] (10, 10);
  check "residential" [ ("surface", "cobblestone") ] (40, 40);
  check "path" [ ("bicycle", "designated") ] (5, 5);
  (* The side of the cycleway. *)
  check "primary" [ ("cycleway", "lane") ] (80, 80);
  check "primary" [ ("cycleway:both", "track") ] (30, 30);
  check "primary" [ ("cycleway:right", "track") ] (30, 200);
  check "primary" [ ("cycleway:left", "lane") ] (200, 80);
  check "primary"
    [ ("cycleway:right", "track"); ("cycleway:right:oneway", "no") ]
    (30, 30);
  check "primary"
    [ ("cycleway:right", "track"); ("cycleway:left", "shared_lane") ]
    (30, 180);
  check "primary" (("cycleway:left", "lane") :: [ one_way ]) (80, 80);
  check "primary" (("cycleway:left", "lane") :: two_way) (200, 80);
  check "primary" (("cycleway", "opposite_lane") :: two_way) (200, 80);
  (* The cycle track is another way. *)
  check "residential" [ ("bicycle", "use_sidepath") ] (100, 100);
  check "tertiary" [ ("cycleway:right", "separate") ] (100, 70);
  check "primary" [ ("cycleway:both", "separate") ] (200, 200)

let barriers () =
  check "bollard"
    (node_blocks [ ("barrier", "bollard") ] = [| true; false; false |]);
  check "gate" (node_blocks [ ("barrier", "gate") ] = [| false; false; false |]);
  check "bollard motorcar=yes"
    (node_blocks [ ("barrier", "bollard"); ("motorcar", "yes") ]
    = [| false; false; false |]);
  check "gate access=no"
    (node_blocks [ ("barrier", "gate"); ("access", "no") ]
    = [| true; true; true |]);
  check "fence foot=yes"
    (node_blocks [ ("barrier", "fence"); ("foot", "yes") ]
    = [| true; true; false |]);
  check "no barrier, access=no"
    (node_blocks [ ("access", "no") ] = [| false; false; false |])

let node ?(tags = []) id = { id; lon = id * 10000; lat = id * 3000; tags }

let ways_of l =
  List.mapi
    (fun i (refs, wtags) -> { wid = 100 + i; refs; wtags; signed = false })
    l

let res = [ ("highway", "residential") ]

let ends g =
  List.sort compare
    (List.map
       (fun e -> (e.way, e.source, e.target, List.length e.shape))
       g.edges)

let vids g = List.sort compare (List.map (fun (id, _, _) -> id) g.vertices)

let graphs () =
  let nodes = List.map node [ 1; 2; 3; 4; 5 ] in
  (* loop way *)
  let g = of_elements ~nodes ~ways:(ways_of [ ([ 1; 2; 3; 1 ], res) ]) () in
  check "loop edges" (ends g = [ (100, 1, 1, 4) ]);
  check "loop vertices" (vids g = [ 1 ]);
  (* revisiting a node *)
  let g = of_elements ~nodes ~ways:(ways_of [ ([ 1; 2; 3; 2; 4 ], res) ]) () in
  check "revisit edges"
    (ends g = [ (100, 1, 2, 2); (100, 2, 2, 3); (100, 2, 4, 2) ]);
  (* dangling ref *)
  let g = of_elements ~nodes ~ways:(ways_of [ ([ 1; 2; 99; 3; 4 ], res) ]) () in
  check "dangling edges" (ends g = [ (100, 1, 2, 2); (100, 3, 4, 2) ]);
  check "dangling vertices" (vids g = [ 1; 2; 3; 4 ]);
  (* duplicate consecutive refs *)
  let g = of_elements ~nodes ~ways:(ways_of [ ([ 1; 2; 2; 3 ], res) ]) () in
  check "dup edges" (ends g = [ (100, 1, 2, 2); (100, 2, 3, 2) ]);
  (* intersection of two ways, non-routable way ignored *)
  let g =
    of_elements ~nodes
      ~ways:
        (ways_of
           [
             ([ 1; 2; 3 ], res);
             ([ 4; 2; 5 ], res);
             ([ 1; 3 ], [ ("building", "yes") ]);
           ])
      ()
  in
  check "crossing edges"
    (ends g = [ (100, 1, 2, 2); (100, 2, 3, 2); (101, 2, 5, 2); (101, 4, 2, 2) ]);
  let g =
    of_elements ~nodes
      ~ways:
        (ways_of [ ([ 1; 2; 3 ], res); ([ 1; 3 ], [ ("building", "yes") ]) ])
      ()
  in
  check "non-routable ignored" (ends g = [ (100, 1, 3, 3) ]);
  (* barrier node *)
  let nodes_b =
    List.map
      (fun id ->
        if id = 2 then node ~tags:[ ("barrier", "bollard") ] id else node id)
      [ 1; 2; 3 ]
  in
  let g =
    of_elements ~nodes:nodes_b ~ways:(ways_of [ ([ 1; 2; 3 ], res) ]) ()
  in
  check "barrier edges" (ends g = [ (100, 1, 2, 2); (100, 2, 3, 2) ]);
  List.iter
    (fun e ->
      let t s = Some (((e.length_dm * 360) + (5 * s)) / (10 * s)) in
      check "barrier times"
        (Array.sub e.times 2 2 = [| (t 45, t 45); (t 180, t 180) |]
        && e.times.(0) = (None, None)))
    g.edges;
  (* oneway=-1, lengths, shape *)
  let g =
    of_elements ~nodes
      ~ways:
        (ways_of
           [ ([ 1; 2; 3 ], [ ("highway", "residential"); ("oneway", "-1") ]) ])
      ()
  in
  (match g.edges with
  | [ e ] ->
      let t s = Some (((e.length_dm * 360) + (5 * s)) / (10 * s)) in
      check "oneway=-1 times"
        (e.times.(0) = (None, t 250)
        && e.times.(2) = (t 45, t 45)
        && e.times.(3) = (None, t 180));
      (* A fifth more, or a twentieth, on a residential street. *)
      let near p x =
        match (x, t 180) with
        | (None, Some x), Some t -> abs ((x * 100) - (t * p)) <= 50
        | _ -> false
      in
      check "costs by bicycle" (near 105 e.times.(1) && near 120 e.times.(4));
      check "shape" (e.shape = [ (10000, 3000); (20000, 6000); (30000, 9000) ]);
      (* two equal hops of about 116 m each *)
      check "length" (e.length_dm > 2300 && e.length_dm < 2340)
  | _ -> check "oneway=-1 single edge" false);
  (* single-node way and coincident nodes *)
  let g = of_elements ~nodes ~ways:(ways_of [ ([ 1 ], res) ]) () in
  check "single-node way" (g.edges = [] && g.vertices = []);
  let nodes_c = [ node 1; { (node 2) with lon = 10000; lat = 3000 } ] in
  let g = of_elements ~nodes:nodes_c ~ways:(ways_of [ ([ 1; 2 ], res) ]) () in
  check "coincident nodes" (List.map (fun e -> e.length_dm) g.edges = [ 0 ])

let () =
  maxspeed ();
  speeds ();
  more_speeds ();
  stresses ();
  barriers ();
  graphs ();
  if !failures > 0 then exit 1 else print_endline "ref_test: all checks passed"
