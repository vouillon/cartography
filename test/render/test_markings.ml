(* The markings made by Markings (pitches, crossings), the heights of the buildings and
   the kinds of wood, on synthetic tables. *)

open Engine
module F = Osm_geometry.Feature_tables
module M = Osm_render.Markings
module Style = Osm_render.Style
module Layering = Osm_render.Layering
module H = Map_format.Building_height

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s %s\n" name detail
  end

let near a b = Float.abs (a -. b) < 0.05

let test_heights () =
  let l ?height ?storeys () = H.of_tags ~height ~storeys in
  check "heights: from metres, else storeys"
    ([
       l ();
       l ~height:"3" ();
       l ~height:"7.5 m" ~storeys:"30" ();
       l ~height:"40 ft" ();
       l ~height:"209" ();
       l ~storeys:"1" ();
       l ~storeys:"6" ();
       l ~height:"high" ~storeys:"2" ();
       l ~height:"0" ();
       l ~storeys:"-1" ();
     ]
    = [ 0; 1; 2; 3; 7; 1; 4; 2; 0; 0 ])
    "";
  let lengths = List.init (H.levels - 1) (fun i -> H.shadow (i + 1)) in
  check "heights: longer shadows for the higher"
    (List.sort_uniq compare lengths = lengths)
    "";
  let layers = Layering.layers () in
  let buckets cls pass =
    Array.to_list layers
    |> List.filter_map (fun (l : Map_format.Map_manifest.layer) ->
        if l.cls = Style.index cls && l.pass = pass then Some l.bucket else None)
  in
  check "heights: the buildings from the lowest, over nothing else"
    (List.for_all
       (fun c ->
         buckets c Map_format.Map_pack.Fill = List.init H.buckets Fun.id)
       [ "building"; "building_major"; "building_light" ]
    && buckets "wood" Fill = [ 0 ])
    "";
  check "heights: a bucket keeps the level, each is used"
    (let all =
       List.concat_map
         (fun level ->
           List.init 4 (fun tone ->
               let b = H.bucket ~level ~tone in
               if H.level_of_bucket b = level then b else -1))
         (List.init H.levels Fun.id)
     in
     List.sort_uniq compare all = List.init H.buckets Fun.id
     && List.for_all
          (fun b -> Float.abs (H.shade_of_bucket b) <= 1.)
          (List.init H.buckets Fun.id))
    "";
  check "crossings: the width of the road by bucket"
    (Array.for_all
       (fun (l : Map_format.Map_manifest.layer) ->
         l.cls <> Style.index "crossing"
         || l.paint.width = Style.crossing_widths.(l.bucket))
       layers
    && Array.length Style.crossing_widths <= Layering.buckets
    && Style.crossing_bucket (Style.index "minor") >= 0
    && Style.crossing_bucket (Style.index "minor_lanes")
       = Style.crossing_bucket (Style.index "minor")
    && Style.crossing_bucket (Style.index "motorway") < 0
    && Style.crossing_bucket (Style.index "footway") < 0)
    ""

let extent lines =
  let points = List.concat lines in
  let most f =
    List.fold_left (fun m p -> Float.max m (Float.abs (f p))) 0. points
  in
  (most fst, most snd)

let test_courts () =
  let size sport l w = Option.map extent (M.court ~sport l w) in
  let is sport l w want =
    let got = size sport l w in
    check
      (Printf.sprintf "court: %s %g x %g" sport l w)
      (match (got, want) with
      | None, None -> true
      | Some (a, b), Some (a', b') -> near a a' && near b b'
      | _ -> false)
      (match got with
      | None -> "none"
      | Some (a, b) -> Printf.sprintf "%g %g" a b)
  in
  is "tennis" 36. 18. (Some (11.885, 6.4));
  (* Three courts side by side: across the length of the outline. *)
  is "tennis" 51. 36. (Some (17. +. 6.4, 11.885));
  (* Two: which way they lie is not known. *)
  is "tennis" 36. 34. None;
  is "tennis" 12. 6. None;
  is "soccer" 105.4 68.4 (Some (52.5, 34.));
  is "soccer" 40.4 20.4 (Some (20., 10.));
  is "soccer" 20. 20. None;
  is "basketball" 28.4 15.4 (Some (14., 7.5));
  is "handball" 44. 22. (Some (20., 10.));
  is "rugby_union" 120.4 70.4 (Some (60., 35.));
  is "chess" 40. 20. None;
  List.iter
    (fun (sport, l, w) ->
      match size sport l w with
      | None -> check ("court: drawn " ^ sport) false ""
      | Some (a, b) ->
          check
            (Printf.sprintf "court: %s within %g x %g" sport l w)
            (2. *. a <= l +. 0.01 && 2. *. b <= w +. 1.01)
            "")
    [
      ("soccer", 90., 46.);
      ("soccer", 30., 14.);
      ("basketball", 23., 12.5);
      ("handball", 37., 18.);
      ("rugby", 100., 60.);
      ("padel", 20., 10.);
      ("beachvolleyball", 16., 8.);
      ("volleyball", 18., 9.);
    ]

let test_rectangle () =
  let turned a l w =
    [| (0., 0.); (l /. 2., 0.); (l, 0.); (l, w); (0., w) |]
    |> Array.map (fun (x, y) ->
        (5. +. (x *. cos a) -. (y *. sin a), 7. +. (x *. sin a) +. (y *. cos a)))
  in
  List.iter
    (fun a ->
      match M.rectangle (turned a 40. 20.) with
      | Some ((x, y), (ux, uy), l, w) ->
          let cx = 5. +. (20. *. cos a) -. (10. *. sin a)
          and cy = 7. +. (20. *. sin a) +. (10. *. cos a) in
          check
            (Printf.sprintf "rectangle: turned by %g" a)
            (near x cx && near y cy && near l 40. && near w 20.
            && near (Float.abs ((ux *. cos a) +. (uy *. sin a))) 1.)
            ""
      | None -> check "rectangle: found" false "")
    [ 0.; 0.4; 1.2; 2.9 ];
  check "rectangle: not a triangle, nor nothing"
    (M.rectangle [| (0., 0.); (10., 0.); (0., 10.) |] = None
    && M.rectangle [| (0., 0.); (10., 0.) |] = None
    && M.rectangle (Array.make 5 (1., 1.)) = None)
    ""

let test_striped () =
  let c l = M.striped (("highway", "crossing") :: l) in
  check "crossings: with stripes"
    (List.for_all c
       [
         [ ("crossing", "marked") ];
         [ ("crossing", "uncontrolled") ];
         [ ("crossing", "traffic_signals") ];
         [ ("crossing_ref", "zebra") ];
         [ ("crossing", "unmarked"); ("crossing:markings", "zebra") ];
         [ ("crossing:markings", "zebra:double") ];
       ]
    && (not
          (List.exists c
             [
               [];
               [ ("crossing", "unmarked") ];
               [ ("crossing", "uncontrolled"); ("crossing:markings", "no") ];
               [ ("crossing", "marked"); ("crossing:markings", "surface") ];
             ]))
    && not (M.striped [ ("crossing", "marked") ]))
    ""

(* ---- Tables ---- *)

let least = List.fold_left min max_int
let most = List.fold_left max min_int

let lines ways =
  let module L = F.Lines in
  let col d f = Table.values d (List.map f ways) in
  let xs (_, _, p) = List.map fst p and ys (_, _, p) = List.map snd p in
  let tags (_, t, _) = List.sort compare t in
  Table.build L.def
    [
      col L.osm_id (fun (id, _, _) -> id);
      col L.lons xs;
      col L.lats ys;
      col L.first_node (fun _ -> 1);
      col L.last_node (fun _ -> 2);
      col L.complete (fun _ -> true);
      col L.tag_keys (fun w -> List.map fst (tags w));
      col L.tag_values (fun w -> List.map snd (tags w));
      col L.min_lon (fun w -> least (xs w));
      col L.min_lat (fun w -> least (ys w));
      col L.max_lon (fun w -> most (xs w));
      col L.max_lat (fun w -> most (ys w));
      col L.hilbert (fun _ -> 0);
    ]

let points nodes =
  let module N = F.Points in
  let col d f = Table.values d (List.map f nodes) in
  let tags (_, _, t) = List.sort compare t in
  Table.build N.def
    [
      col N.osm_id (fun (id, _, _) -> id);
      col N.lon (fun (_, (x, _), _) -> x);
      col N.lat (fun (_, (_, y), _) -> y);
      col N.tag_keys (fun n -> List.map fst (tags n));
      col N.tag_values (fun n -> List.map snd (tags n));
      col N.hilbert (fun _ -> 0);
    ]

let test_crossings () =
  let zebra = [ ("highway", "crossing"); ("crossing", "marked") ] in
  let minor = [ ("highway", "residential") ] in
  (* Not read by the crossings. *)
  let none = points [] in
  let tables : Osm_render.Build.tables =
    {
      points =
        points
          [
            (1, (1000, 0), zebra);
            (* Where two ways meet, west of Greenwich and south of the equator. *)
            (2, (-5000, -3000), zebra);
            (* A junction; a footpath; a bridge; no stripes; the end of a road. *)
            (3, (20000, 0), zebra);
            (4, (30000, 0), zebra);
            (5, (40000, 0), zebra);
            (6, (50000, 0), [ ("highway", "crossing") ]);
            (7, (60000, 0), zebra);
          ];
      lines =
        lines
          [
            (10, minor, [ (0, 0); (1000, 0); (3000, 0) ]);
            (11, minor, [ (-5000, -9000); (-5000, -3000) ]);
            (12, [ ("highway", "primary") ], [ (-5000, 4000); (-5000, -3000) ]);
            (13, minor, [ (19000, 0); (20000, 0); (21000, 0) ]);
            (14, minor, [ (20000, 0); (20000, 900) ]);
            (15, [ ("highway", "footway") ], [ (29000, 0); (30000, 0) ]);
            ( 16,
              ("bridge", "yes") :: minor,
              [ (39000, 0); (40000, 0); (41000, 0) ] );
            (17, minor, [ (49000, 0); (50000, 0); (51000, 0) ]);
            (18, minor, [ (60000, 0); (61000, 0) ]);
          ];
      polygons = none;
      coastlines = none;
      sea = none;
    }
  in
  let got = ref [] in
  M.crossings ~lines:None tables
  |> Q.iter_batches (fun b ->
      let get c i = Slice.get (Batch.column b c) i in
      for i = 0 to Batch.length b - 1 do
        got :=
          (get M.osm_id i, get M.bucket i, get M.lons i, get M.lats i) :: !got
      done);
  let bucket c = Style.crossing_bucket (Style.index c) in
  let got = List.rev !got in
  check "crossings: along the road, at its width, not at a junction"
    (match got with
    | [ (1, w1, x1, y1); (2, w2, x2, y2); (7, _, _, _) ] ->
        w1 = bucket "minor"
        && w2 = bucket "primary"
        && List.sort compare x1 = [ 820; 1180 ]
        && y1 = [ 0; 0 ]
        && x2 = [ -5000; -5000 ]
        && List.sort compare y2 = [ -3180; -2820 ]
    | _ -> false)
    (String.concat "; "
       (List.map
          (fun (id, w, x, y) ->
            Printf.sprintf "%d/%d (%s) (%s)" id w
              (String.concat "," (List.map string_of_int x))
              (String.concat "," (List.map string_of_int y)))
          got))

let test_dykes () =
  let none = points [] in
  let dyke = ("man_made", "dyke") in
  let tables : Osm_render.Build.tables =
    {
      points = none;
      polygons = none;
      coastlines = none;
      sea = none;
      lines =
        lines
          [
            (1, [ dyke; ("highway", "secondary") ], [ (0, 0); (1000, 0) ]);
            (2, [ dyke ], [ (0, 0); (1000, 0) ]);
            (3, [ ("highway", "secondary") ], [ (0, 0); (1000, 0) ]);
          ];
    }
  in
  let got = ref [] in
  M.dykes tables
  |> Q.iter_rows (fun r -> got := (Row.get r M.osm_id, Row.get r M.cls) :: !got);
  check "dykes: under the road, not twice the bare ones"
    (!got = [ (1, Style.index "dyke") ]
    && Style.classify Line [ dyke ] = Style.index "dyke")
    ""

(* The borders at sea ({!Osm_render.Borders}). *)
let test_borders () =
  let module B = Osm_render.Borders in
  let module P = F.Polygons in
  let xs = [| 0; 10; 10; 0 |] and ys = [| 0; 0; 10; 10 |] in
  let sea l p q = List.mem (p, q) l || List.mem (q, p) l in
  let south = ((0, 0), (10, 0)) and east = ((10, 0), (10, 10)) in
  let north = ((10, 10), (0, 10)) and west = ((0, 10), (0, 0)) in
  let cut l = B.cut ~at_sea:(sea l) xs ys [| 0; 4 |] in
  check "borders: nothing at sea" (cut [] = None) "";
  check "borders: a side at sea, the rest in one run"
    (cut [ east ] = Some ([| 10; 0; 0; 10 |], [| 10; 10; 0; 0 |], [| 0; 4 |]))
    "";
  check "borders: two runs"
    (cut [ south; north ]
    = Some ([| 10; 10; 0; 0 |], [| 0; 10; 10; 0 |], [| 0; 2; 4 |]))
    "";
  check "borders: wholly at sea"
    (cut [ south; east; north; west ] = Some ([||], [||], [| 0 |]))
    "";
  check "borders: a closed ring as an open one"
    (B.cut ~at_sea:(sea [ east ]) [| 0; 10; 10; 0; 0 |] [| 0; 0; 10; 10; 0 |]
       [| 0; 5 |]
    = cut [ east ])
    "";
  let country = [ ("admin_level", "2"); ("boundary", "administrative") ] in
  let rows =
    [ (1, country, xs); (2, country, Array.map (fun x -> x + 100) xs) ]
  in
  let c d f = Table.values d (List.map f rows) in
  let polygons =
    Table.build P.def
      [
        c P.osm_type (fun _ -> "relation");
        c P.osm_id (fun (i, _, _) -> i);
        c P.lons (fun (_, _, x) -> Array.to_list x);
        c P.lats (fun _ -> Array.to_list ys);
        c P.rings (fun _ -> [ 0; 4 ]);
        c P.polygons (fun _ -> [ 0; 1 ]);
        c P.complete (fun _ -> true);
        c P.diagnostics (fun _ -> "");
        c P.tag_keys (fun (_, t, _) -> List.map fst t);
        c P.tag_values (fun (_, t, _) -> List.map snd t);
        c P.min_lon (fun (_, _, x) -> x.(0));
        c P.min_lat (fun _ -> 0);
        c P.max_lon (fun (_, _, x) -> x.(1));
        c P.max_lat (fun _ -> 10);
        c P.hilbert (fun _ -> 0);
      ]
  in
  let tables : Osm_render.Build.tables =
    {
      points = polygons;
      coastlines = polygons;
      sea = polygons;
      polygons;
      lines =
        lines
          [
            (1, [ ("maritime", "yes") ], [ (10, 10); (10, 0) ]);
            (2, [ ("maritime", "no") ], [ (100, 0); (110, 0) ]);
          ];
    }
  in
  let b = B.find tables and got = ref [] and kept = ref [] in
  B.lines tables b
  |> Q.iter_rows (fun r ->
      got := (Row.get r M.osm_id, Row.get r M.lons) :: !got);
  Q.scan polygons
  |> Q.filter
       (E.not
          (B.at_sea b
             ~cls:(E.int (Style.index "admin_national"))
             ~osm_type:P.osm_type ~osm_id:P.osm_id))
  |> Q.iter_rows (fun r -> kept := Row.get r P.osm_id :: !kept);
  check "borders: the one with a maritime way becomes a line"
    (!got = [ (1, [ 10; 0; 0; 10 ]) ] && !kept = [ 2 ])
    ""

let test_empty () =
  let rows = ref 0 in
  Osm_render.Markings.empty ()
  |> Engine.Q.iter_batches (fun b -> rows := !rows + Engine.Batch.length b);
  check "no marking: an empty query" (!rows = 0) ""

let test_wood () =
  let c l = Style.name (Style.classify Area l) in
  check "wood: by leaf type"
    (List.map c
       [
         [ ("landuse", "forest") ];
         [ ("natural", "wood"); ("leaf_type", "broadleaved") ];
         [ ("landuse", "forest"); ("leaf_type", "mixed") ];
         [ ("natural", "wood"); ("leaf_type", "needleleaved") ];
         [ ("leaf_type", "needleleaved"); ("natural", "scrub") ];
       ]
    = [ "wood"; "wood"; "wood_mixed"; "wood_conifer"; "scrub" ])
    ""

let () =
  test_heights ();
  test_courts ();
  test_rectangle ();
  test_striped ();
  test_crossings ();
  test_dykes ();
  test_borders ();
  test_empty ();
  test_wood ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
