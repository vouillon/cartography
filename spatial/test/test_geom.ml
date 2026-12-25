(* Unit and property tests of spatial_geom. *)

open Spatial_geom
module Gen = Geom_gen
module C = Geom.Coords
module P = Predicates
module RA = Ring_assembly

let coords = C.of_list
let poly = Geom.Polygon.of_lists
let check name b = if not b then failwith ("check failed: " ^ name)

let fixed name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit (fun () ->
      f ();
      true)

let prop ?(count = 200) name gen print f =
  QCheck.Test.make ~name ~count (QCheck.make ~print gen) f

let pp_ring r =
  String.concat " " (List.map (fun (x, y) -> Printf.sprintf "(%d,%d)" x y) r)

let pp_rings rs = String.concat " | " (List.map pp_ring rs)

(* ---------- Predicates ---------- *)

(* Independent reference for sign(a*b - c*d) with |values| < 2^34: split b
   and d into 17-bit limbs so every partial product fits in 52 bits. *)
let ref_det a b c d =
  let split v = (v asr 17, v land 0x1ffff) in
  let b1, b0 = split b and d1, d0 = split d in
  let dh = (a * b1) - (c * d1) and dl = (a * b0) - (c * d0) in
  let carry = dl asr 17 in
  let dl = dl - (carry lsl 17) and dh = dh + carry in
  if dh <> 0 then compare dh 0 else compare dl 0

let ref_orient ax ay bx by cx cy =
  ref_det (bx - ax) (cy - ay) (by - ay) (cx - ax)

let lon_max = 1_800_000_000
let lat_max = 900_000_000

let predicates_fixed =
  fixed "predicates: extreme coordinates" (fun () ->
      let a = (-lon_max, -lat_max) and b = (lon_max, lat_max) in
      let o (ax, ay) (bx, by) (cx, cy) = P.orient ax ay bx by cx cy in
      (* products reach 6.48e18 > max_int: the naive formula overflows *)
      check "orient ccw" (o a b (-lon_max, lat_max) = 1);
      check "orient cw" (o a b (lon_max, -lat_max) = -1);
      check "orient collinear (origin)" (o a b (0, 0) = 0);
      check "orient collinear (far)" (o a b (2, 1) = 0);
      check "orient just below" (o a b (2, 0) = -1);
      check "orient just above" (o a b (2, 2) = 1);
      (* det_sign at its limits *)
      check "det big equal"
        (P.det_sign (1 lsl 33) (1 lsl 33) (1 lsl 33) (1 lsl 33) = 0);
      check "det big +1"
        (P.det_sign ((1 lsl 33) + 1) (1 lsl 33) (1 lsl 33) (1 lsl 33) = 1);
      check "det big -1"
        (P.det_sign (1 lsl 33) (1 lsl 33) ((1 lsl 33) + 1) (1 lsl 33) = -1);
      check "det tiny diff"
        (P.det_sign 3_600_000_001 3_600_000_001 3_600_000_000 3_600_000_002 = 1);
      check "det tiny diff neg"
        (P.det_sign 3_600_000_000 3_600_000_002 3_600_000_001 3_600_000_001 = -1);
      (* areas *)
      let world =
        coords
          [
            (-lon_max, -lat_max);
            (lon_max, -lat_max);
            (lon_max, lat_max);
            (-lon_max, lat_max);
          ]
      in
      check "world ring sign" (P.ring_sign world = 1);
      check "world ring sign reversed"
        (P.ring_sign (coords (List.rev (C.to_list world))) = -1);
      check "world area too large"
        (match P.signed_area2 world with
        | _ -> false
        | exception Invalid_argument _ -> true);
      let big =
        coords
          [
            (-500_000_000, -500_000_000);
            (500_000_000, -500_000_000);
            (500_000_000, 500_000_000);
            (-500_000_000, 500_000_000);
          ]
      in
      check "100x100 degree area exact"
        (P.signed_area2 big = 2_000_000_000_000_000_000);
      check "thin world sliver sign"
        (P.ring_sign
           (coords [ (-lon_max, 0); (lon_max, 0); (lon_max, 1); (-lon_max, 1) ])
        = 1);
      (* point in ring, exact boundary *)
      check "world inside" (P.point_in_ring world 0 0 = P.Inside);
      check "world edge" (P.point_in_ring world lon_max 0 = P.Boundary);
      check "world corner"
        (P.point_in_ring world (-lon_max) lat_max = P.Boundary);
      check "world outside" (P.point_in_ring world 0 (lat_max + 1) = P.Outside);
      let tri =
        coords [ (-lon_max, -lat_max); (lon_max, lat_max); (-lon_max, lat_max) ]
      in
      check "diagonal on" (P.point_in_ring tri 2 1 = P.Boundary);
      check "diagonal in" (P.point_in_ring tri 2 2 = P.Inside);
      check "diagonal out" (P.point_in_ring tri 2 0 = P.Outside);
      check "midpoint on"
        (P.midpoint_in_ring tri (-lon_max) (-lat_max) lon_max lat_max
        = P.Boundary);
      check "midpoint in"
        (P.midpoint_in_ring tri (-lon_max) (-lat_max) 1 3 = P.Inside);
      let sq = coords [ (0, 0); (10, 0); (10, 10); (0, 10) ] in
      List.iter
        (fun ((x, y), l) ->
          check (Printf.sprintf "square %d %d" x y) (P.point_in_ring sq x y = l))
        [
          ((5, 5), P.Inside);
          ((0, 5), P.Boundary);
          ((10, 10), P.Boundary);
          ((5, 0), P.Boundary);
          ((11, 5), P.Outside);
          ((-1, 0), P.Outside);
          ((5, 10), P.Boundary);
          ((5, 11), P.Outside);
          ((10, 11), P.Outside);
          ((10, -1), P.Outside);
        ];
      let p =
        poly
          [
            [ (0, 0); (10, 0); (10, 10); (0, 10) ];
            [ (2, 2); (2, 4); (4, 4); (4, 2) ];
          ]
      in
      check "in hole" (P.point_in_polygon p 3 3 = P.Outside);
      check "on hole" (P.point_in_polygon p 2 3 = P.Boundary);
      check "in polygon" (P.point_in_polygon p 6 6 = P.Inside);
      (* segments *)
      let si = P.segments_intersect in
      check "cross" (si 0 0 10 10 0 10 10 0);
      check "touch end" (si 0 0 10 10 10 10 20 0);
      check "touch interior" (si 0 0 10 0 5 0 5 5);
      check "collinear overlap" (si 0 0 10 0 5 0 15 0);
      check "collinear disjoint" (not (si 0 0 10 0 11 0 15 0));
      check "parallel" (not (si 0 0 10 0 0 1 10 1));
      check "extreme cross"
        (si (-lon_max) (-lat_max) lon_max lat_max (-lon_max) lat_max lon_max
           (-lat_max));
      check "extreme near miss"
        (not (si (-lon_max) (-lat_max) lon_max lat_max 0 1 0 lat_max));
      check "extreme touch"
        (si (-lon_max) (-lat_max) lon_max lat_max 2 1 2 lat_max);
      check "proper cross" (P.segments_cross 0 0 10 10 0 10 10 0);
      check "touch is not proper" (not (P.segments_cross 0 0 10 10 10 10 20 0));
      (* self-intersection *)
      check "bowtie"
        (P.ring_self_intersects (coords [ (0, 0); (10, 10); (10, 0); (0, 10) ])
        = Some true);
      check "square simple" (P.ring_self_intersects sq = Some false);
      check "spike"
        (P.ring_self_intersects
           (coords [ (0, 0); (10, 0); (20, 0); (10, 0); (10, 10) ])
        = Some true);
      check "pinch"
        (P.ring_self_intersects
           (coords [ (0, 0); (10, 0); (5, 5); (10, 10); (0, 10); (5, 5) ])
        = Some true);
      check "duplicates ok"
        (P.ring_self_intersects
           (coords [ (0, 0); (0, 0); (10, 0); (10, 10); (0, 10); (0, 0) ])
        = Some false))

let gen_coord st =
  if Random.State.bool st then Gen.int_in st (-lon_max) lon_max
  else Gen.int_in st (-1000) 1000

let orient_random =
  prop ~count:20000 "orient = exact reference (random, near-collinear, extreme)"
    (fun st ->
      let a = (gen_coord st, gen_coord st)
      and b = (gen_coord st, gen_coord st) in
      let c =
        if Random.State.bool st then (gen_coord st, gen_coord st)
        else
          (* near the line ab: a + k (b - a) / m, perturbed by -1..1 *)
          let k = Gen.int_in st (-3) 3 and m = 1 + Random.State.int st 4 in
          let (ax, ay), (bx, by) = (a, b) in
          let cx = ax + (k * (bx - ax) / m) and cy = ay + (k * (by - ay) / m) in
          ( max (-lon_max) (min lon_max (cx + Gen.int_in st (-1) 1)),
            max (-lon_max) (min lon_max (cy + Gen.int_in st (-1) 1)) )
      in
      (a, b, c))
    (fun ((ax, ay), (bx, by), (cx, cy)) ->
      Printf.sprintf "(%d,%d) (%d,%d) (%d,%d)" ax ay bx by cx cy)
    (fun ((ax, ay), (bx, by), (cx, cy)) ->
      P.orient ax ay bx by cx cy = ref_orient ax ay bx by cx cy)

let area_random =
  prop ~count:2000 "signed_area2 = naive shoelace (small coords), sign exact"
    (fun st ->
      Gen.walk st ~n:(Gen.int_in st 3 30) ~step:100_000
        ~x0:(Gen.int_in st (-lon_max / 2) (lon_max / 2))
        ~y0:(Gen.int_in st (-lat_max / 2) (lat_max / 2)))
    pp_ring
    (fun r ->
      let c = coords r in
      let n = List.length r in
      let a = Array.of_list r in
      let s = ref 0 in
      for i = 0 to n - 1 do
        let x1, y1 = a.(i) and x2, y2 = a.((i + 1) mod n) in
        s := !s + ((x1 * y2) - (x2 * y1))
      done;
      P.signed_area2 c = !s && P.ring_sign c = compare !s 0)

let pip_random =
  prop ~count:2000
    "point_in_ring consistent with a triangle fan of a star polygon"
    (fun st ->
      let r =
        Gen.star st ~cx:0 ~cy:0 ~rmin:50 ~rmax:100 ~n:(Gen.int_in st 3 12)
      in
      (r, (Gen.int_in st (-110) 110, Gen.int_in st (-110) 110)))
    (fun (r, (x, y)) -> Printf.sprintf "%s / (%d,%d)" (pp_ring r) x y)
    (fun (r, (x, y)) ->
      (* reference: star-shaped around (0,0): inside iff inside some fan triangle *)
      let c = coords r in
      let a = Array.of_list r in
      let n = Array.length a in
      let on_edge = ref false and inside = ref false in
      for i = 0 to n - 1 do
        let x1, y1 = a.(i) and x2, y2 = a.((i + 1) mod n) in
        if P.on_segment x y x1 y1 x2 y2 then on_edge := true;
        if
          P.orient 0 0 x1 y1 x y >= 0
          && P.orient x1 y1 x2 y2 x y > 0
          && P.orient x2 y2 0 0 x y >= 0
        then inside := true
      done;
      let expected =
        if !on_edge then P.Boundary else if !inside then P.Inside else P.Outside
      in
      P.point_in_ring c x y = expected)

(* ---------- Measures ---------- *)

let measure_fixed =
  fixed "measure: distances and areas" (fun () ->
      let close ?(rel = 1e-9) name a b =
        if Float.abs (a -. b) > rel *. Float.abs b then
          failwith (Printf.sprintf "%s: %.9f vs %.9f" name a b)
      in
      (* one degree of longitude on the equator: a * pi / 180 *)
      close "1 deg equator"
        (Measure.distance_m 0 0 10_000_000 0)
        (6378137. *. Float.pi /. 180.);
      (* meridian quarter (equator to pole): 10,001,965.729 m on WGS84 *)
      close ~rel:1e-9 "meridian quadrant"
        (Measure.distance_m 0 0 0 900_000_000)
        10_001_965.729;
      check "zero" (Measure.distance_m 5 5 5 5 = 0.);
      close ~rel:5e-3 "haversine close to vincenty"
        (Measure.haversine_m 0 0 10_000_000 10_000_000)
        (Measure.distance_m 0 0 10_000_000 10_000_000);
      (* small square at 45N vs the local formula M N cos(phi) dlambda dphi *)
      let a = 6378137. and f = 1. /. 298.257223563 in
      let e2 = f *. (2. -. f) in
      let phi = 45. *. Float.pi /. 180. in
      let w = 1. -. (e2 *. sin phi *. sin phi) in
      let m = a *. (1. -. e2) /. (w ** 1.5) and n = a /. sqrt w in
      let d = 100 (* 1e-5 degree *) in
      let y0 = 450_000_000 - (d / 2) in
      let sq = coords [ (0, y0); (d, y0); (d, y0 + d); (0, y0 + d) ] in
      let rad = float_of_int d *. 1e-7 *. Float.pi /. 180. in
      close ~rel:1e-6 "small square" (Measure.ring_area_m2 sq)
        (m *. n *. cos phi *. rad *. rad);
      check "cw negative"
        (Measure.ring_area_m2 (coords (List.rev (C.to_list sq))) < 0.);
      (* whole earth band: area between equator and 90N = half the ellipsoid *)
      let total =
        2. *. Float.pi *. (a *. a)
        *. (1.
           +. (1. -. e2)
              /. (2. *. sqrt e2)
              *. log ((1. +. sqrt e2) /. (1. -. sqrt e2)))
      in
      let quarter =
        coords
          [
            (0, 0);
            (900_000_000, 0);
            (900_000_000, 900_000_000);
            (0, 900_000_000);
          ]
      in
      close ~rel:1e-9 "90x90 degree cell = 1/8 of the ellipsoid"
        (Measure.ring_area_m2 quarter)
        (total /. 8.);
      let hp =
        poly
          [
            [ (0, 0); (100, 0); (100, 100); (0, 100) ];
            [ (10, 10); (10, 20); (20, 20); (20, 10) ];
          ]
      in
      close ~rel:1e-9 "polygon minus hole"
        (Measure.polygon_area_m2 hp)
        (Measure.ring_area_m2 (Geom.Polygon.ring hp 0)
        +. Measure.ring_area_m2 (Geom.Polygon.ring hp 1));
      let gx, gy =
        Measure.centroid (poly [ [ (0, 0); (10, 0); (10, 10); (0, 10) ] ])
      in
      check "centroid" (gx = 5. && gy = 5.))

(* ---------- Ring assembly ---------- *)

let member ?(role = RA.Unknown) way_id first_node last_node pts =
  { RA.way_id; first_node; last_node; coords = coords pts; role }

let polys res = Gen.canon_polygons (Geom.Multi_polygon.to_lists res.RA.polygons)
let has_diag res f = List.exists f res.RA.diagnostics

(* A scene: polygons far apart; some holes contain an island, some islands
   a lake: expected output polygons (outer CCW, holes CW). *)
let scene st =
  let npoly = Gen.int_in st 1 3 in
  let polys = ref [] in
  for k = 0 to npoly - 1 do
    let cx = k * 3_000_000 and cy = Gen.int_in st (-1000) 1000 in
    let outer, holes =
      Gen.polygon_with_holes st ~cx ~cy
        ~size:(Gen.int_in st 20_000 1_000_000)
        ~max_holes:4
    in
    polys := (outer :: List.map fst holes) :: !polys;
    List.iter
      (fun (_, (hx, hy, hr)) ->
        if hr >= 400 && Random.State.int st 3 = 0 then begin
          let island_r = Float.to_int (0.8 *. float_of_int hr *. 0.45) in
          let island =
            Gen.star st ~cx:hx ~cy:hy ~rmin:(island_r / 2) ~rmax:island_r
              ~n:(Gen.int_in st 8 12)
          in
          let lake =
            if island_r >= 200 && Random.State.bool st then
              let lr =
                Float.to_int (0.8 *. float_of_int (island_r / 2) *. 0.45)
              in
              [
                List.rev
                  (Gen.star st ~cx:hx ~cy:hy ~rmin:(lr / 2) ~rmax:lr ~n:8);
              ]
            else []
          in
          polys := (island :: lake) :: !polys
        end)
      holes
  done;
  List.rev !polys

(* Cut every ring of a scene into ways, with node ids, random directions,
   shuffled; roles correct, missing or wrong according to [role_mode]. *)
let cut_scene st ~role_mode polys =
  let next_id = ref 1 in
  let ways = ref [] in
  List.iter
    (fun rings ->
      List.iteri
        (fun ri ring ->
          let a = Array.of_list ring in
          let n = Array.length a in
          let ids =
            Array.init n (fun _ ->
                let i = !next_id in
                incr next_id;
                i)
          in
          let geometric = if ri = 0 then RA.Outer else RA.Inner in
          let role () =
            match role_mode with
            | `Correct -> geometric
            | `Missing -> RA.Unknown
            | `Random ->
                [| RA.Outer; RA.Inner; RA.Unknown |].(Random.State.int st 3)
          in
          let k = Gen.int_in st 1 (min n 5) in
          let cuts = Array.init n Fun.id in
          Gen.shuffle st cuts;
          let cuts = Array.sub cuts 0 k in
          Array.sort compare cuts;
          for j = 0 to k - 1 do
            let s = cuts.(j)
            and e = if j + 1 < k then cuts.(j + 1) else cuts.(0) + n in
            let idx = List.init (e - s + 1) (fun i -> (s + i) mod n) in
            let pts = List.map (fun i -> a.(i)) idx in
            let first = ids.(s) and last = ids.(e mod n) in
            let pts, first, last =
              if Random.State.bool st then (List.rev pts, last, first)
              else (pts, first, last)
            in
            ways := (pts, first, last, role ()) :: !ways
          done)
        rings)
    polys;
  let a = Array.of_list !ways in
  Gen.shuffle st a;
  Array.mapi (fun i (pts, f, l, role) -> member ~role (1000 + i) f l pts) a

let print_scene polys = String.concat "\n" (List.map pp_rings polys)
let scene_stats = Array.make 5 0

let assembly_roundtrip role_mode name =
  prop ~count:1000 name scene print_scene (fun expected ->
      let st = Random.State.make [| Hashtbl.hash expected |] in
      let members = cut_scene st ~role_mode expected in
      let res = RA.assemble members in
      scene_stats.(0) <- scene_stats.(0) + 1;
      scene_stats.(1) <- scene_stats.(1) + Array.length members;
      scene_stats.(2) <- scene_stats.(2) + Array.length res.rings;
      scene_stats.(3) <-
        scene_stats.(3) + Geom.Multi_polygon.num_polygons res.polygons;
      scene_stats.(4) <-
        scene_stats.(4)
        + List.length (List.filter (fun r -> List.length r > 1) expected);
      let ok_geom = polys res = Gen.canon_polygons expected in
      let structural =
        List.for_all
          (function RA.Role_mismatch _ -> true | _ -> false)
          res.diagnostics
      in
      let used = Array.make (Array.length members) 0 in
      Array.iter
        (fun (ri : RA.ring_info) ->
          Array.iter (fun m -> used.(m) <- used.(m) + 1) ri.members)
        res.rings;
      let roles_ok =
        match role_mode with
        | `Correct | `Missing -> res.diagnostics = []
        | `Random -> true
      in
      if not ok_geom then
        Printf.eprintf "got:\n%s\n"
          (String.concat "\n" (List.map pp_rings (polys res)));
      ok_geom && structural && roles_ok && Array.for_all (( = ) 1) used)

let sq x0 y0 s = [ (x0, y0); (x0 + s, y0); (x0 + s, y0 + s); (x0, y0 + s) ]

let assembly_fixed =
  fixed "ring assembly: fixed cases" (fun () ->
      (* nested: outer > hole > island > lake, all closed ways, wrong roles *)
      let ms =
        [|
          member ~role:RA.Inner 1 1 1 (sq 0 0 100 @ [ (0, 0) ]);
          member ~role:RA.Outer 2 2 2 (List.rev (sq 10 10 80) @ [ (10, 10) ]);
          member 3 3 3 (sq 20 20 60 @ [ (20, 20) ]);
          member ~role:RA.Inner 4 4 4 (sq 30 30 40 @ [ (30, 30) ]);
        |]
      in
      let res = RA.assemble ms in
      check "nested: 2 polygons"
        (Geom.Multi_polygon.num_polygons res.polygons = 2);
      check "nested: geometry"
        (polys res
        = Gen.canon_polygons
            [
              [ sq 0 0 100; List.rev (sq 10 10 80) ];
              [ sq 20 20 60; List.rev (sq 30 30 40) ];
            ]);
      check "nested: role mismatches reported"
        (List.length
           (List.filter
              (function RA.Role_mismatch _ -> true | _ -> false)
              res.diagnostics)
        = 2);
      (* a ring made of 3 ways, one missing: unclosed chain *)
      let ms =
        [|
          member ~role:RA.Outer 1 10 11 [ (0, 0); (100, 0) ];
          member ~role:RA.Outer 2 11 12 [ (100, 0); (100, 100) ];
          member ~role:RA.Outer 3 20 20 (sq 200 200 10 @ [ (200, 200) ]);
        |]
      in
      let res = RA.assemble ms in
      check "missing: closed ring kept"
        (Geom.Multi_polygon.num_polygons res.polygons = 1);
      check "missing: unclosed chain"
        (has_diag res (function
          | RA.Unclosed_chain { members; _ } ->
              List.sort compare members = [ 0; 1 ]
          | _ -> false));
      (* closed and open ways mixed; open ring made of 2 ways, reversed *)
      let ms =
        [|
          member 1 1 2 [ (0, 0); (100, 0); (100, 100) ];
          member 2 1 2 [ (0, 0); (0, 100); (100, 100) ];
          member 3 9 9 (List.rev (sq 40 40 10) @ [ (40, 40) ]);
        |]
      in
      let res = RA.assemble ms in
      check "mixed: 1 polygon with a hole"
        (polys res
        = Gen.canon_polygons [ [ sq 0 0 100; List.rev (sq 40 40 10) ] ]);
      (* figure-eight: two squares sharing node 5 at (10,10), 4 ways *)
      let ms =
        [|
          member 1 1 5 [ (0, 0); (10, 0); (10, 10) ];
          member 2 5 6 [ (10, 10); (20, 10); (20, 20) ];
          member 3 6 5 [ (20, 20); (10, 20); (10, 10) ];
          member 4 5 1 [ (10, 10); (0, 10); (0, 0) ];
        |]
      in
      let res = RA.assemble ms in
      check "figure-eight: 2 polygons"
        (polys res = Gen.canon_polygons [ [ sq 0 0 10 ]; [ sq 10 10 10 ] ]);
      check "figure-eight: no diagnostics" (res.diagnostics = []);
      (* inner ring touching the outer at a shared node (2 open ways each) *)
      let ms =
        [|
          member ~role:RA.Outer 1 1 2 [ (0, 0); (100, 0); (100, 100) ];
          member ~role:RA.Outer 2 2 1 [ (100, 100); (0, 100); (0, 0) ];
          member ~role:RA.Inner 3 1 3 [ (0, 0); (50, 20) ];
          member ~role:RA.Inner 4 3 1 [ (50, 20); (20, 50); (0, 0) ];
        |]
      in
      let res = RA.assemble ms in
      check "touching hole"
        (polys res
        = Gen.canon_polygons [ [ sq 0 0 100; [ (0, 0); (20, 50); (50, 20) ] ] ]
        );
      (* branching: three ways between the same two nodes: one ring + one chain *)
      let ms =
        [|
          member 1 1 2 [ (0, 0); (10, 0); (10, 10) ];
          member 2 1 2 [ (0, 0); (0, 10); (10, 10) ];
          member 3 1 2 [ (0, 0); (5, 5); (10, 10) ];
        |]
      in
      let res = RA.assemble ms in
      check "branching: one polygon"
        (Geom.Multi_polygon.num_polygons res.polygons = 1);
      check "branching: one chain"
        (has_diag res (function
          | RA.Unclosed_chain { members = [ 2 ]; _ } -> true
          | _ -> false));
      (* self-intersecting bow-tie is kept and flagged *)
      let res =
        RA.assemble
          [| member 1 1 1 [ (0, 0); (10, 10); (10, 0); (0, 30); (0, 0) ] |]
      in
      check "bowtie flagged"
        (has_diag res (function
          | RA.Self_intersecting_ring _ -> true
          | _ -> false));
      (* duplicate member, empty member, degenerate ring *)
      let ms =
        [|
          member 7 1 1 (sq 0 0 10 @ [ (0, 0) ]);
          member 7 1 1 (sq 0 0 10 @ [ (0, 0) ]);
          member 8 4 4 [ (5, 5) ];
          member 9 5 6 [ (50, 50); (60, 60) ];
          member 10 6 5 [ (60, 60); (55, 55); (50, 50) ];
        |]
      in
      let res = RA.assemble ms in
      check "dup: one polygon" (Geom.Multi_polygon.num_polygons res.polygons = 1);
      check "dup: duplicate reported"
        (has_diag res (function
          | RA.Duplicate_member { member = 1; duplicate_of = 0 } -> true
          | _ -> false));
      check "dup: empty reported"
        (has_diag res (function
          | RA.Empty_member { member = 2 } -> true
          | _ -> false));
      check "dup: degenerate reported"
        (has_diag res (function RA.Degenerate_ring _ -> true | _ -> false));
      (* role tie-break at a branching node: outer and inner ways share two nodes *)
      let ms =
        [|
          member ~role:RA.Inner 1 1 2 [ (0, 0); (5, 3); (10, 0) ];
          member ~role:RA.Outer 2 1 2 [ (0, 0); (5, -10); (10, 0) ];
          member ~role:RA.Outer 3 2 1 [ (10, 0); (5, 10); (0, 0) ];
          member ~role:RA.Inner 4 2 1 [ (10, 0); (5, 5); (0, 0) ];
        |]
      in
      let res = RA.assemble ms in
      check "role tie-break: outer ways together"
        (Array.exists
           (fun (ri : RA.ring_info) ->
             List.sort compare (Array.to_list ri.members) = [ 1; 2 ])
           res.rings);
      (* empty input *)
      let res = RA.assemble [||] in
      check "empty"
        (Geom.Multi_polygon.num_polygons res.polygons = 0
        && res.diagnostics = []))

(* ---------- Triangulation ---------- *)

let tri_check ?(nondegenerate = true) p tris =
  let c = p.Geom.Polygon.coords in
  let n = C.length c in
  let ok = ref (Array.length tris mod 3 = 0) in
  let sum = ref 0 in
  for t = 0 to (Array.length tris / 3) - 1 do
    let a = tris.(3 * t)
    and b = tris.((3 * t) + 1)
    and d = tris.((3 * t) + 2) in
    if a < 0 || a >= n || b < 0 || b >= n || d < 0 || d >= n then ok := false
    else begin
      let o =
        P.orient (C.x c a) (C.y c a) (C.x c b) (C.y c b) (C.x c d) (C.y c d)
      in
      if nondegenerate && o <= 0 then ok := false;
      sum :=
        !sum
        + P.signed_area2
            (coords
               [ (C.x c a, C.y c a); (C.x c b, C.y c b); (C.x c d, C.y c d) ])
    end
  done;
  (!ok, !sum)

let triangulation_random =
  prop ~count:2000 "triangulation: exact area, CCW non-degenerate, in bounds"
    (fun st ->
      let rings =
        Gen.simple_polygon st ~size:(Gen.int_in st 200 1_000_000) ~max_holes:6
      in
      (* random orientation of the rings and random start vertex *)
      List.map
        (fun r ->
          let a = Array.of_list r in
          let n = Array.length a in
          let s = Random.State.int st n in
          let r = List.init n (fun i -> a.((s + i) mod n)) in
          if Random.State.bool st then List.rev r else r)
        rings)
    pp_rings
    (fun rings ->
      let p = poly rings in
      let ok, sum = tri_check p (Triangulate.indices p) in
      ok && sum = P.polygon_area2 p)

let with_collinear_points rings =
  List.map
    (fun r ->
      let a = Array.of_list r in
      let n = Array.length a in
      List.concat
        (List.init n (fun i ->
             let x1, y1 = a.(i) and x2, y2 = a.((i + 1) mod n) in
             (* insert the exact midpoint when it is an integer point *)
             if (x1 + x2) mod 2 = 0 && (y1 + y2) mod 2 = 0 then
               [ (x1, y1); ((x1 + x2) / 2, (y1 + y2) / 2) ]
             else [ (x1, y1) ])))
    rings

let triangulation_collinear =
  prop ~count:1000 "triangulation: collinear vertices, exact area"
    (fun st ->
      List.map
        (fun r -> List.map (fun (x, y) -> (2 * x, 2 * y)) r)
        (Gen.simple_polygon st ~size:(Gen.int_in st 200 100_000) ~max_holes:3)
      |> with_collinear_points)
    pp_rings
    (fun rings ->
      let p = poly rings in
      let ok, sum = tri_check p (Triangulate.indices p) in
      ok && sum = P.polygon_area2 p)

let adversarial =
  prop ~count:2000 "triangulation: terminates on garbage, indices in bounds"
    (fun st ->
      let n = Gen.int_in st 0 60 in
      let range = Gen.int_in st 0 20 in
      let ring () =
        List.init n (fun _ -> (Gen.int_in st 0 range, Gen.int_in st 0 range))
      in
      let nh = Gen.int_in st 0 3 in
      ring ()
      :: List.init nh (fun _ ->
          List.init (Gen.int_in st 0 10) (fun _ ->
              (Gen.int_in st 0 range, Gen.int_in st 0 range))))
    pp_rings
    (fun rings ->
      let rings = List.filter (fun r -> r <> []) rings in
      if rings = [] then true
      else
        let p = poly rings in
        let ok, _ = tri_check ~nondegenerate:false p (Triangulate.indices p) in
        ok)

let triangulation_fixed =
  fixed "triangulation: degenerate fixed cases" (fun () ->
      let t rings =
        let p = poly rings in
        let tris = Triangulate.indices p in
        (p, tris)
      in
      let exact name rings =
        let p, tris = t rings in
        let ok, sum = tri_check p tris in
        if not (ok && sum = P.polygon_area2 p) then
          failwith
            (Printf.sprintf "%s: ok=%b sum=%d area=%d" name ok sum
               (P.polygon_area2 p))
      in
      exact "square" [ sq 0 0 10 ];
      exact "cw square" [ List.rev (sq 0 0 10) ];
      exact "square with hole" [ sq 0 0 10; sq 2 2 3 ];
      exact "hole touching outer vertex"
        [ sq 0 0 10; [ (0, 0); (3, 5); (5, 3) ] ];
      exact "hole touching outer edge" [ sq 0 0 10; [ (5, 0); (7, 3); (3, 3) ] ];
      exact "two holes touching" [ sq 0 0 10; sq 2 2 3; sq 5 2 3 ];
      exact "two holes sharing a vertex" [ sq 0 0 20; sq 2 2 5; sq 7 7 5 ];
      exact "duplicate vertices"
        [ [ (0, 0); (0, 0); (10, 0); (10, 0); (10, 10); (0, 10); (0, 10) ] ];
      exact "spiral comb"
        [
          [
            (0, 0);
            (10, 0);
            (10, 1);
            (1, 1);
            (1, 2);
            (10, 2);
            (10, 3);
            (1, 3);
            (1, 4);
            (10, 4);
            (10, 5);
            (0, 5);
          ];
        ];
      (* garbage: must terminate, any output in bounds *)
      List.iter
        (fun rings ->
          let p, tris = t rings in
          check "garbage in bounds"
            (fst (tri_check ~nondegenerate:false p tris)))
        [
          [ [ (0, 0); (1, 1); (2, 2); (3, 3) ] ];
          [ [ (5, 5); (5, 5); (5, 5); (5, 5) ] ];
          [ [ (0, 0); (10, 10); (10, 0); (0, 10) ] ];
          [ sq 0 0 10; sq 0 0 10 ];
          [ sq 0 0 10; sq 20 20 5 ];
          [ sq 0 0 10; sq 5 5 10 ];
          [ [ (0, 0); (10, 0); (5, 0); (5, 5) ] ];
          [ [ (0, 0); (2, 0) ] ];
        ];
      (* 100k-vertex rings: watch for quadratic blow-ups. A smooth ring
         (coastline-like) is near-linear; a spiky star, whose ear triangles
         have bounding boxes spanning the polygon, defeats the z-order index
         and is quadratic (about 2 s here, 9 s at 200k). *)
      let st = Random.State.make [| 42 |] in
      List.iter
        (fun (name, ring, limit) ->
          let big = poly [ ring ] in
          let t0 = Sys.time () in
          let tris = Triangulate.indices big in
          let dt = Sys.time () -. t0 in
          Printf.printf
            "triangulation of a 100,000-vertex %s ring: %d triangles in %.2fs \
             cpu\n\
             %!"
            name
            (Array.length tris / 3)
            dt;
          let ok, sum = tri_check big tris in
          check (name ^ " exact") (ok && sum = P.polygon_area2 big);
          check (name ^ " not too slow") (dt < limit))
        [
          ("smooth", Gen.wobbly st ~cx:0 ~cy:0 ~r:100_000_000 ~n:100_000, 20.);
          ( "spiky star",
            Gen.star st ~cx:0 ~cy:0 ~rmin:50_000_000 ~rmax:100_000_000
              ~n:100_000,
            120. );
        ])

(* ---------- Simplification ---------- *)

let dist_to_seg (px, py) (ax, ay) (bx, by) =
  let f = float_of_int in
  let dx = f (bx - ax) and dy = f (by - ay) in
  let l2 = (dx *. dx) +. (dy *. dy) in
  let t =
    if l2 = 0. then 0.
    else
      Float.max 0.
        (Float.min 1. (((f (px - ax) *. dx) +. (f (py - ay) *. dy)) /. l2))
  in
  let qx = f ax +. (t *. dx) -. f px and qy = f ay +. (t *. dy) -. f py in
  sqrt ((qx *. qx) +. (qy *. qy))

(* Every dropped vertex is within [tol] of the kept segment around it. *)
let within_tolerance ~tol ~closed pts kept =
  let a = Array.of_list pts in
  let n = Array.length a in
  let k = Array.length kept in
  let ok = ref true in
  for j = 0 to if closed then k - 1 else k - 2 do
    let s = kept.(j) and e = if j + 1 < k then kept.(j + 1) else kept.(0) + n in
    for i = s + 1 to e - 1 do
      let p = a.(i mod n) in
      if tol = 0. then begin
        let (ax, ay), (bx, by) = (a.(s mod n), a.(e mod n)) in
        if not (P.on_segment (fst p) (snd p) ax ay bx by) then ok := false
      end
      else if dist_to_seg p a.(s mod n) a.(e mod n) > tol *. (1. +. 1e-12) then
        ok := false
    done
  done;
  !ok

let increasing a =
  let ok = ref true in
  for i = 1 to Array.length a - 1 do
    if a.(i) <= a.(i - 1) then ok := false
  done;
  !ok

let simplify_line =
  prop ~count:1000 "simplify line: subsequence, endpoints, within tolerance"
    (fun st ->
      let n = Gen.int_in st 0 200 in
      let tol =
        if Random.State.int st 4 = 0 then 0. else Random.State.float st 50.
      in
      (tol, Gen.walk st ~n ~step:(Gen.int_in st 1 30) ~x0:0 ~y0:0))
    (fun (tol, l) -> Printf.sprintf "tol=%g %s" tol (pp_ring l))
    (fun (tol, l) ->
      let kept = Simplify.line ~tolerance:tol (coords l) in
      let n = List.length l in
      increasing kept
      && (n = 0 || (kept.(0) = 0 && kept.(Array.length kept - 1) = n - 1))
      && within_tolerance ~tol ~closed:false l kept)

let simplify_ring =
  prop ~count:1000 "simplify ring: >= 3 vertices or dropped, within tolerance"
    (fun st ->
      let tol =
        if Random.State.int st 4 = 0 then 0. else Random.State.float st 200.
      in
      let small =
        if Random.State.bool st then Simplify.Keep_minimum else Simplify.Drop
      in
      let ring =
        if Random.State.bool st then
          Gen.star st ~cx:0 ~cy:0 ~rmin:(Gen.int_in st 1 300) ~rmax:300
            ~n:(Gen.int_in st 3 100)
        else
          (* thin rings with many (near-)collinear vertices *)
          let r = Gen.walk st ~n:(Gen.int_in st 3 30) ~step:50 ~x0:0 ~y0:0 in
          List.map (fun (x, y) -> (x, y / 25)) r
      in
      (tol, small, ring))
    (fun (tol, _, l) -> Printf.sprintf "tol=%g %s" tol (pp_ring l))
    (fun (tol, small, l) ->
      let kept = Simplify.ring ~small ~tolerance:tol (coords l) in
      let k = Array.length kept in
      let a = Array.of_list l in
      increasing kept
      && (k = 0 || k >= 3)
      && (k = 0
         || P.ring_sign
              (coords (Array.to_list (Array.map (fun i -> a.(i)) kept)))
            <> 0)
      && (k = 0
         || within_tolerance ~tol ~closed:true l kept
         || small = Simplify.Keep_minimum))

let simplify_fixed =
  fixed "simplify: fixed cases" (fun () ->
      let line l tol = Simplify.line ~tolerance:tol (coords l) in
      check "collinear removed at 0"
        (line [ (0, 0); (1, 0); (2, 0); (3, 0) ] 0. = [| 0; 3 |]);
      check "repeated removed at 0"
        (line [ (0, 0); (0, 0); (5, 5); (5, 5) ] 0. = [| 0; 3 |]);
      check "backtrack within chord dropped at 0"
        (line [ (0, 0); (3, 0); (1, 0); (4, 0) ] 0. = [| 0; 3 |]);
      check "spike beyond chord kept at 0"
        (line [ (0, 0); (6, 0); (3, 0) ] 0. = [| 0; 1; 2 |]);
      check "zigzag kept at 0"
        (line [ (0, 0); (1, 1); (2, 0); (3, 1) ] 0. = [| 0; 1; 2; 3 |]);
      check "zigzag gone at 1"
        (line [ (0, 0); (1, 1); (2, 0); (3, 1) ] 1. = [| 0; 3 |]);
      check "single" (line [ (1, 1) ] 5. = [| 0 |]);
      check "empty" (line [] 5. = [||]);
      let thin = coords [ (0, 0); (100, 0); (100, 1); (0, 1) ] in
      check "thin keep-minimum"
        (Array.length (Simplify.ring ~tolerance:5. thin) = 3);
      check "thin drop"
        (Simplify.ring ~small:Simplify.Drop ~tolerance:5. thin = [||]);
      (* the third vertex must be off the anchors' line, not merely far from
         the anchors' segment *)
      let r =
        Simplify.ring ~tolerance:20.
          (coords [ (0, 0); (10, 0); (-9, 0); (5, 1) ])
      in
      check "keep-minimum non-degenerate"
        (Array.length r = 3
        && P.ring_sign
             (coords
                (List.map
                   (fun i -> List.nth [ (0, 0); (10, 0); (-9, 0); (5, 1) ] i)
                   (Array.to_list r)))
           <> 0);
      check "collinear ring dropped"
        (Simplify.ring ~tolerance:0. (coords [ (0, 0); (1, 0); (2, 0) ]) = [||]);
      check "square kept"
        (Simplify.ring ~tolerance:1. (coords (sq 0 0 100)) = [| 0; 1; 2; 3 |]);
      let b = Geom.Builder.create () in
      check "polygon with dropped hole"
        (Simplify.polygon ~small:Simplify.Drop ~tolerance:5.
           (poly [ sq 0 0 100; [ (10, 10); (10, 11); (50, 11); (50, 10) ] ])
           b);
      let m = Geom.Builder.multi_polygon b in
      check "hole dropped" (m.rings = [| 0; 4 |]))

(* ---------- Clipping ---------- *)

let inside_rect (r : Clip.rect) (x, y) =
  x >= r.xmin && x <= r.xmax && y >= r.ymin && y <= r.ymax

let planar_length pts =
  let rec go acc = function
    | (x1, y1) :: ((x2, y2) :: _ as rest) ->
        go
          (acc +. Float.hypot (float_of_int (x2 - x1)) (float_of_int (y2 - y1)))
          rest
    | _ -> acc
  in
  go 0. pts

(* A grid of cells covering [xmin, xmax] x [ymin, ymax], cut at random
   positions. *)
let grid ?(odd = false) st xmin xmax ymin ymax =
  let cuts lo hi =
    let k = Gen.int_in st 0 4 in
    let pick () =
      let v = Gen.int_in st (lo + 1) (max (lo + 1) (hi - 1)) in
      if odd then v lor 1 else v
    in
    let c = List.sort_uniq compare (List.init k (fun _ -> pick ())) in
    let c = List.filter (fun v -> v > lo && v < hi) c in
    let rec pairs = function
      | a :: (b :: _ as rest) -> (a, b) :: pairs rest
      | _ -> []
    in
    pairs ((lo :: c) @ [ hi ])
  in
  List.concat_map
    (fun (x0, x1) ->
      List.map
        (fun (y0, y1) -> { Clip.xmin = x0; xmax = x1; ymin = y0; ymax = y1 })
        (cuts ymin ymax))
    (cuts xmin xmax)

let clip_line_grid =
  prop ~count:500 "clip line: pieces inside, length preserved over a grid"
    (fun st ->
      (* even vertices, odd grid lines: no segment runs along a shared
         border (it would be counted in both cells) *)
      let l =
        Gen.walk st ~n:(Gen.int_in st 2 60) ~step:(Gen.int_in st 1 1000) ~x0:0
          ~y0:0
      in
      let l = List.map (fun (x, y) -> (2 * x, 2 * y)) l in
      let xs = List.map fst l and ys = List.map snd l in
      let xmin = List.fold_left min max_int xs - 1
      and xmax = List.fold_left max min_int xs + 1 in
      let ymin = List.fold_left min max_int ys - 1
      and ymax = List.fold_left max min_int ys + 1 in
      (l, grid ~odd:true st xmin xmax ymin ymax))
    (fun (l, _) -> pp_ring l)
    (fun (l, cells) ->
      let total = ref 0. and cuts = ref 0 and inside = ref true in
      List.iter
        (fun r ->
          let b = Geom.Builder.create () in
          Clip.line r (coords l) b;
          let m = Geom.Builder.multi_line b in
          List.iter
            (fun piece ->
              if not (List.for_all (inside_rect r) piece) then inside := false;
              cuts := !cuts + 2;
              total := !total +. planar_length piece)
            (Geom.Multi_line.to_lists m))
        cells;
      (* each rounded cut point lengthens or shortens by at most ~1 unit *)
      let ref_len =
        planar_length
          (List.filteri (fun i p -> i = 0 || p <> List.nth l (i - 1)) l)
      in
      !inside && Float.abs (!total -. ref_len) <= float_of_int !cuts +. 1e-6)

let clip_runs = ref 0
let clip_exact = ref 0

let clip_polygon_grid =
  prop ~count:500 "clip polygon: inside, area additive over a grid"
    (fun st ->
      let rings =
        Gen.simple_polygon st ~size:(Gen.int_in st 100 100_000) ~max_holes:4
      in
      let pts = List.concat rings in
      let xs = List.map fst pts and ys = List.map snd pts in
      let xmin = List.fold_left min max_int xs - 5
      and xmax = List.fold_left max min_int xs + 5 in
      let ymin = List.fold_left min max_int ys - 5
      and ymax = List.fold_left max min_int ys + 5 in
      (rings, grid st xmin xmax ymin ymax))
    (fun (rings, _) -> pp_rings rings)
    (fun (rings, cells) ->
      let p = poly rings in
      let total = ref 0 and inside = ref true in
      List.iter
        (fun r ->
          let b = Geom.Builder.create () in
          if Clip.polygon r p b then begin
            let m = Geom.Builder.multi_polygon b in
            let q = Geom.Multi_polygon.polygon m 0 in
            if not (List.for_all (inside_rect r) (C.to_list q.coords)) then
              inside := false;
            (* rings keep their orientation: signed sum *)
            for k = 0 to Geom.Polygon.num_rings q - 1 do
              total := !total + P.signed_area2 (Geom.Polygon.ring q k)
            done
          end)
        cells;
      (* holes are CW, so the signed sum of the original is its area *)
      let expected =
        List.fold_left (fun s r -> s + P.signed_area2 (coords r)) 0 rings
      in
      (* Bound: a cut point is rounded by at most 1/2 unit, which changes the
         doubled area by at most half the length of the cut edge; count one
         edge length per grid line crossing it. *)
      let xlines =
        List.sort_uniq compare
          (List.concat_map (fun (r : Clip.rect) -> [ r.xmin; r.xmax ]) cells)
      in
      let ylines =
        List.sort_uniq compare
          (List.concat_map (fun (r : Clip.rect) -> [ r.ymin; r.ymax ]) cells)
      in
      let bound =
        List.fold_left
          (fun s r ->
            let a = Array.of_list r in
            let n = Array.length a in
            let acc = ref s in
            for i = 0 to n - 1 do
              let x1, y1 = a.(i) and x2, y2 = a.((i + 1) mod n) in
              let crossings =
                List.length
                  (List.filter (fun v -> min x1 x2 < v && v < max x1 x2) xlines)
                + List.length
                    (List.filter
                       (fun v -> min y1 y2 < v && v < max y1 y2)
                       ylines)
              in
              acc :=
                !acc
                +. float_of_int crossings
                   *. Float.hypot
                        (float_of_int (x2 - x1))
                        (float_of_int (y2 - y1))
            done;
            !acc)
          0. rings
      in
      incr clip_runs;
      if !total = expected then incr clip_exact;
      !inside && Float.abs (float_of_int (!total - expected)) <= bound)

(* A column of cells clipped with the left and right passes shared
   (Clip.polygon_in_column) gives, cell by cell, what Clip.polygon gives:
   random simple polygons with holes, and self-intersecting random walks,
   over a regular grid reaching past them. *)
let clip_column_same =
  prop ~count:200 "clip polygon by column = clip polygon cell by cell"
    (fun st ->
      let rings =
        if Random.State.bool st then
          Gen.simple_polygon st ~size:(Gen.int_in st 100 20_000) ~max_holes:4
        else
          List.init (Gen.int_in st 1 3) (fun _ ->
              Gen.walk st ~n:(Gen.int_in st 1 40) ~step:(Gen.int_in st 1 2000)
                ~x0:0 ~y0:0)
      in
      (rings, Gen.int_in st 1 3000, Gen.int_in st (-3000) 3000))
    (fun (rings, cell, _) -> Printf.sprintf "cell %d\n%s" cell (pp_rings rings))
    (fun (rings, cell, off) ->
      let p = poly rings in
      let pts = List.concat rings in
      let xs = List.map fst pts and ys = List.map snd pts in
      let lo l = List.fold_left min max_int l
      and hi l = List.fold_left max min_int l in
      let fl a = if a >= 0 then a / cell else -((-a + cell - 1) / cell) in
      let ok = ref true in
      for i = fl (lo xs + off) - 1 to fl (hi xs + off) + 1 do
        let xmin = (i * cell) - off and xmax = ((i + 1) * cell) - off in
        let col = Clip.column ~xmin ~xmax p in
        for j = fl (lo ys) - 1 to fl (hi ys) + 1 do
          let r = { Clip.xmin; xmax; ymin = j * cell; ymax = (j + 1) * cell } in
          let b1 = Geom.Builder.create () and b2 = Geom.Builder.create () in
          let r1 = Clip.polygon r p b1
          and r2 = Clip.polygon_in_column r col b2 in
          let out b =
            Geom.Multi_polygon.to_lists (Geom.Builder.multi_polygon b)
          in
          if r1 <> r2 || out b1 <> out b2 then ok := false
        done
      done;
      !ok)

(* Rectilinear polygons on a lattice of 10, grid lines on a lattice of 5:
   every cut point is an integer, edges and vertices lie on grid lines, so
   area additivity must be exact. *)
let histogram st =
  let k = Gen.int_in st 1 8 in
  let xs = Array.make (k + 1) 0 in
  for i = 1 to k do
    xs.(i) <- xs.(i - 1) + (10 * Gen.int_in st 1 6)
  done;
  let hs = Array.init k (fun _ -> 10 * Gen.int_in st 1 6) in
  (* CCW: along the bottom, up the right side, then back left along the
     tops of the columns *)
  let outer =
    [ (0, 0); (xs.(k), 0); (xs.(k), hs.(k - 1)) ]
    @ List.concat_map
        (fun i -> [ (xs.(i), hs.(i)); (xs.(i), hs.(i - 1)) ])
        (List.init (k - 1) (fun j -> k - 1 - j))
    @ [ (0, hs.(0)) ]
  in
  let holes =
    List.filter_map
      (fun i ->
        if xs.(i + 1) - xs.(i) >= 30 && hs.(i) >= 30 && Random.State.bool st
        then
          Some
            (List.rev
               (sq
                  (xs.(i) + 10)
                  10
                  (min (xs.(i + 1) - xs.(i) - 20) (hs.(i) - 20))))
        else None)
      (List.init k Fun.id)
  in
  (outer :: holes, xs.(k), 60)

let clip_rectilinear =
  prop ~count:500 "clip polygon: rectilinear, area exactly additive over a grid"
    (fun st ->
      let rings, w, h = histogram st in
      let cells = grid st (-5) (w + 5) (-5) (h + 5) in
      let snap (r : Clip.rect) =
        {
          Clip.xmin = 5 * (r.xmin / 5);
          xmax = 5 * (r.xmax / 5);
          ymin = 5 * (r.ymin / 5);
          ymax = 5 * (r.ymax / 5);
        }
      in
      (* snapping can create empty cells and keeps the cover exact *)
      ( rings,
        List.filter
          (fun (r : Clip.rect) -> r.xmin < r.xmax && r.ymin < r.ymax)
          (List.map snap cells) ))
    (fun (rings, _) -> pp_rings rings)
    (fun (rings, cells) ->
      let p = poly rings in
      let total = ref 0 in
      List.iter
        (fun r ->
          let b = Geom.Builder.create () in
          if Clip.polygon r p b then begin
            let q =
              Geom.Multi_polygon.polygon (Geom.Builder.multi_polygon b) 0
            in
            for k = 0 to Geom.Polygon.num_rings q - 1 do
              total := !total + P.signed_area2 (Geom.Polygon.ring q k)
            done
          end)
        cells;
      let expected =
        List.fold_left (fun s r -> s + P.signed_area2 (coords r)) 0 rings
      in
      !total = expected && expected = P.polygon_area2 p)

(* Shatter then triangulate (the M6 path): the triangles of each clipped
   piece must cover its area exactly, Sutherland-Hodgman bridges included. *)
let clip_then_triangulate =
  prop ~count:500 "clip then triangulate: triangle area = clipped area"
    (fun st ->
      let rings =
        Gen.simple_polygon st ~size:(Gen.int_in st 100 100_000) ~max_holes:4
      in
      let pts = List.concat rings in
      let xs = List.map fst pts and ys = List.map snd pts in
      let xmin = List.fold_left min max_int xs - 5
      and xmax = List.fold_left max min_int xs + 5 in
      let ymin = List.fold_left min max_int ys - 5
      and ymax = List.fold_left max min_int ys + 5 in
      (rings, grid st xmin xmax ymin ymax))
    (fun (rings, _) -> pp_rings rings)
    (fun (rings, cells) ->
      let p = poly rings in
      List.for_all
        (fun r ->
          let b = Geom.Builder.create () in
          (not (Clip.polygon r p b))
          ||
          let q = Geom.Multi_polygon.polygon (Geom.Builder.multi_polygon b) 0 in
          let _, sum =
            tri_check ~nondegenerate:false q (Triangulate.indices q)
          in
          if sum <> P.polygon_area2 q then
            Printf.printf "clip+triangulate: %d vs %d on %s\n%!" sum
              (P.polygon_area2 q)
              (pp_rings (Geom.Polygon.to_lists q));
          sum = P.polygon_area2 q)
        cells)

let clip_fixed =
  fixed "clip: fixed cases" (fun () ->
      let r = { Clip.xmin = 0; ymin = 0; xmax = 10; ymax = 10 } in
      let lines l =
        let b = Geom.Builder.create () in
        Clip.line r (coords l) b;
        Geom.Multi_line.to_lists (Geom.Builder.multi_line b)
      in
      check "line through" (lines [ (-5, 5); (15, 5) ] = [ [ (0, 5); (10, 5) ] ]);
      check "line in-out-in"
        (lines [ (2, 2); (20, 2); (20, 8); (2, 8) ]
        = [ [ (2, 2); (10, 2) ]; [ (10, 8); (2, 8) ] ]);
      check "line corner cut" (lines [ (-5, 5); (5, 15) ] = []);
      check "line diagonal"
        (lines [ (-10, -10); (20, 20) ] = [ [ (0, 0); (10, 10) ] ]);
      check "line on border"
        (lines [ (-5, 0); (15, 0) ] = [ [ (0, 0); (10, 0) ] ]);
      check "line outside" (lines [ (-5, -5); (-1, 20) ] = []);
      check "line rounding" (lines [ (-1, 0); (2, 1) ] = [ [ (0, 0); (2, 1) ] ]);
      check "crossing symmetric"
        (Clip.crossing_x 0 0 3 1 1 = Clip.crossing_x 3 1 0 0 1);
      check "crossing extreme"
        (Clip.crossing_x (-lon_max) (-lat_max) lon_max lat_max 0 = 0
        && Clip.crossing_y (-lon_max) (-lat_max) lon_max lat_max 0 = 0);
      let clip rings =
        let b = Geom.Builder.create () in
        if Clip.polygon r (poly rings) b then
          Gen.canon_polygons
            (Geom.Multi_polygon.to_lists (Geom.Builder.multi_polygon b))
        else []
      in
      check "polygon inside unchanged"
        (clip [ sq 2 2 3 ] = Gen.canon_polygons [ [ sq 2 2 3 ] ]);
      check "polygon covering = rect"
        (clip [ sq (-5) (-5) 20 ] = Gen.canon_polygons [ [ sq 0 0 10 ] ]);
      check "polygon outside" (clip [ sq 20 20 3 ] = []);
      check "polygon half"
        (clip [ sq (-5) 2 10 ]
        = Gen.canon_polygons [ [ [ (0, 2); (5, 2); (5, 10); (0, 10) ] ] ]);
      (* U shape crossing out and back in: one ring with a zero-width bridge *)
      let u =
        [ (2, 2); (8, 2); (8, 20); (6, 20); (6, 4); (4, 4); (4, 20); (2, 20) ]
      in
      let b = Geom.Builder.create () in
      check "U clipped" (Clip.polygon r (poly [ u ]) b);
      let m = Geom.Builder.multi_polygon b in
      let uq = Geom.Multi_polygon.polygon m 0 in
      check "U area" (P.polygon_area2 uq = 2 * ((6 * 2) + (2 * 6) + (2 * 6)));
      let _, sum = tri_check ~nondegenerate:false uq (Triangulate.indices uq) in
      check "U triangulated" (sum = P.polygon_area2 uq))

(* ---------- Polylabel ---------- *)

let polylabel_random =
  prop ~count:300
    "polylabel: inside, not in a hole, at least as far as the centroid"
    (fun st ->
      Gen.simple_polygon st ~size:(Gen.int_in st 100 1_000_000) ~max_holes:5)
    pp_rings
    (fun rings ->
      let p = poly rings in
      let l = Polylabel.polygon p in
      let xs_p, ys_p = Geom.Coords.to_arrays p.coords in
      let pad = 3 in
      let xs_pad =
        Array.init
          (Array.length xs_p + (2 * pad))
          (fun i ->
            if i < pad || i >= pad + Array.length xs_p then 777
            else xs_p.(i - pad))
      and ys_pad =
        Array.init
          (Array.length ys_p + (2 * pad))
          (fun i ->
            if i < pad || i >= pad + Array.length ys_p then -555
            else ys_p.(i - pad))
      and rings_pad =
        Array.init
          (Array.length p.rings + 2)
          (fun k ->
            if k = 0 then 0
            else if k <= Array.length p.rings then p.rings.(k - 1) + pad
            else Array.length xs_p + (2 * pad))
      in
      let lt =
        Polylabel.polygon_tagged xs_pad ys_pad rings_pad ~r0:1
          ~r1:(Array.length p.rings)
      in
      let gx, gy = Measure.centroid p in
      let dg = Polylabel.distance_to_boundary p gx gy in
      P.point_in_polygon p l.x l.y = P.Inside
      && l.distance > 0.
      && (dg <= 0. || l.distance >= dg -. 1.)
      && lt.x = l.x && lt.y = l.y
      && Int64.equal
           (Int64.bits_of_float lt.distance)
           (Int64.bits_of_float l.distance))

let polylabel_fixed =
  fixed "polylabel: fixed cases" (fun () ->
      let l = Polylabel.polygon (poly [ sq 0 0 100 ]) in
      check "square centre" (abs (l.x - 50) <= 1 && abs (l.y - 50) <= 1);
      (* square with a central hole: label off-centre *)
      let p = poly [ sq 0 0 100; sq 30 30 40 ] in
      let l = Polylabel.polygon p in
      check "ring: inside" (P.point_in_polygon p l.x l.y = P.Inside);
      check "ring: far from hole" (l.distance >= 14.);
      (* C shape: centroid outside *)
      let c =
        poly
          [
            [
              (0, 0);
              (100, 0);
              (100, 20);
              (20, 20);
              (20, 80);
              (100, 80);
              (100, 100);
              (0, 100);
            ];
          ]
      in
      let l = Polylabel.polygon c in
      check "C: inside" (P.point_in_polygon c l.x l.y = P.Inside);
      (* degenerate: zero area *)
      let l = Polylabel.polygon (poly [ [ (0, 0); (10, 0); (20, 0) ] ]) in
      check "degenerate: distance 0" (l.distance = 0.);
      (* unequal-capacity scratch arrays (xs longer than ys, both >= v1) *)
      let xs_big = Array.make 64 0 and ys_small = Array.make 16 0 in
      let sq_pts =
        [| (1000, 2000); (1100, 2000); (1100, 2100); (1000, 2100) |]
      in
      Array.iteri
        (fun i (x, y) ->
          xs_big.(i) <- x;
          ys_small.(i) <- y)
        sq_pts;
      let l1 =
        Polylabel.polygon_tagged xs_big ys_small [| 0; 4 |] ~r0:0 ~r1:1
      in
      check "unequal scratch small (xs > ys)"
        (abs (l1.x - 1050) <= 1 && abs (l1.y - 2050) <= 1);
      (* >= 256 vertices (_rel path) with xs longer than ys *)
      let n_big = 300 in
      let xs_rel = Array.make 512 0 and ys_rel = Array.make 320 0 in
      for i = 0 to n_big - 1 do
        let a = 2. *. Float.pi *. float i /. float n_big in
        xs_rel.(i) <- 10_000 + int_of_float (Float.round (1000. *. cos a));
        ys_rel.(i) <- 20_000 + int_of_float (Float.round (1000. *. sin a))
      done;
      let l2 =
        Polylabel.polygon_tagged xs_rel ys_rel [| 0; n_big |] ~r0:0 ~r1:1
      in
      check "unequal scratch large _rel (xs > ys)"
        (abs (l2.x - 10_000) <= 10 && abs (l2.y - 20_000) <= 10))

let assembly_large_bvh_yslab =
  fixed "ring assembly: large BVH (nr > 32) and Y-slab (V > 256)" (fun () ->
      let module RA = Ring_assembly in
      (* 400-vertex circular outer ring centered at (0, 0), radius 100_000 *)
      let n_outer = 400 in
      let ox = Array.make (n_outer + 1) 0 and oy = Array.make (n_outer + 1) 0 in
      for i = 0 to n_outer - 1 do
        let a = 2. *. Float.pi *. float i /. float n_outer in
        ox.(i) <- int_of_float (Float.round (100_000. *. cos a));
        oy.(i) <- int_of_float (Float.round (100_000. *. sin a))
      done;
      ox.(n_outer) <- ox.(0);
      oy.(n_outer) <- oy.(0);
      let make_sq id cx cy r =
        let xs = [| cx - r; cx + r; cx + r; cx - r; cx - r |]
        and ys = [| cy - r; cy - r; cy + r; cy + r; cy - r |] in
        {
          RA.way_id = id;
          role = RA.Unknown;
          first_node = id * 10;
          last_node = id * 10;
          coords = C.of_arrays xs ys;
        }
      in
      let outer_m =
        {
          RA.way_id = 1;
          role = RA.Outer;
          first_node = 10;
          last_node = 10;
          coords = C.of_arrays ox oy;
        }
      in
      (* 60 holes inside the 400-vertex outer ring, 20 islands inside the first 20 holes,
         and 40 disjoint outside islands (total 121 rings > 32 -> BVH + Y-slab active). *)
      let holes =
        Array.init 60 (fun k ->
            let gx = (k mod 8) - 4 and gy = (k / 8) - 4 in
            make_sq (10 + k)
              ((gx * 12_000) + 6_000)
              ((gy * 12_000) + 6_000)
              3_000)
      in
      let inner_islands =
        Array.init 20 (fun k ->
            let gx = (k mod 8) - 4 and gy = (k / 8) - 4 in
            make_sq (100 + k)
              ((gx * 12_000) + 6_000)
              ((gy * 12_000) + 6_000)
              1_000)
      in
      let outside_islands =
        Array.init 40 (fun k ->
            make_sq (200 + k) (200_000 + (k * 10_000)) 0 2_000)
      in
      let members =
        Array.concat [ [| outer_m |]; holes; inner_islands; outside_islands ]
      in
      let res = RA.assemble members in
      check "121 rings -> 61 polygons (1 outer + 20 inner islands + 40 outside)"
        (Geom.Multi_polygon.num_polygons res.polygons = 61);
      check "outer polygon has 60 holes (61 rings)"
        (Geom.Polygon.num_rings (Geom.Multi_polygon.polygon res.polygons 0) = 61);
      check "no diagnostics" (res.diagnostics = []))

let () =
  let tests =
    [
      predicates_fixed;
      orient_random;
      area_random;
      pip_random;
      measure_fixed;
      assembly_fixed;
      assembly_large_bvh_yslab;
      assembly_roundtrip `Correct "ring assembly: random scenes, correct roles";
      assembly_roundtrip `Missing "ring assembly: random scenes, missing roles";
      assembly_roundtrip `Random "ring assembly: random scenes, wrong roles";
      triangulation_fixed;
      triangulation_random;
      triangulation_collinear;
      adversarial;
      simplify_fixed;
      simplify_line;
      simplify_ring;
      clip_fixed;
      clip_line_grid;
      clip_polygon_grid;
      clip_column_same;
      clip_rectilinear;
      clip_then_triangulate;
      polylabel_fixed;
      polylabel_random;
    ]
  in
  (* GEOM_SEED=n fixes the random seed (to loop over seeds). *)
  let rand =
    match Sys.getenv_opt "GEOM_SEED" with
    | Some s -> Random.State.make [| int_of_string s |]
    | None -> Random.State.make_self_init ()
  in
  let r = QCheck_base_runner.run_tests ~verbose:true ~rand tests in
  Printf.printf
    "ring assembly scenes: %d scenes, %d ways, %d rings, %d polygons (%d with \
     holes)\n"
    scene_stats.(0) scene_stats.(1) scene_stats.(2) scene_stats.(3)
    scene_stats.(4);
  Printf.printf
    "clip polygon over a grid: area exactly additive in %d of %d random cases \
     (others within the rounding bound)\n"
    !clip_exact !clip_runs;
  exit r
