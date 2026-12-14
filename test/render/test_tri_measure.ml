(* The kernels of `osmq map-sizes --triangles` (tools/tri): exact incircle against plain
   integers and exactly cocircular points; Lawson flips on random polygons triangulated
   by Spatial_geom.Triangulate (the result triangulates the same polygon: same signed
   area, same boundary half-edges, every triangle still counter-clockwise, every
   flippable edge locally Delaunay; ring edges given as constraints stay); Forsyth's
   reordering (the same triangles, each with its vertices in the same order); the FIFO
   cache simulation on small cases; the tiles a triangle overlaps against clipping. *)

module Lawson = Tri_measure.Lawson
module Vcache = Tri_measure.Vcache
module Tiles = Tri_measure.Tiles
module Geom = Spatial_geom.Geom
module Triangulate = Spatial_geom.Triangulate
module Gen = Geom_gen

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

(* ---- Incircle ---- *)

let plain_incircle ax ay bx by cx cy dx dy =
  let adx = ax - dx
  and ady = ay - dy
  and bdx = bx - dx
  and bdy = by - dy
  and cdx = cx - dx
  and cdy = cy - dy in
  let d =
    (((adx * adx) + (ady * ady)) * ((bdx * cdy) - (bdy * cdx)))
    + (((bdx * bdx) + (bdy * bdy)) * ((cdx * ady) - (cdy * adx)))
    + (((cdx * cdx) + (cdy * cdy)) * ((adx * bdy) - (ady * bdx)))
  in
  compare d 0

let incircle_tests () =
  let st = Random.State.make [| 3 |] in
  let bad = ref 0 in
  for _ = 1 to 200_000 do
    (* Small coordinates (|p - d| < 2^11): the plain products fit. *)
    let r () = Gen.int_in st (-1000) 1000 in
    let ax = r ()
    and ay = r ()
    and bx = r ()
    and by = r ()
    and cx = r ()
    and cy = r ()
    and dx = r ()
    and dy = r () in
    let o = Lawson.orient ax ay bx by cx cy in
    if o <> 0 then begin
      (* incircle's sign is for a, b, c counter-clockwise: swap b and c otherwise. *)
      let bx, by, cx, cy =
        if o > 0 then (bx, by, cx, cy) else (cx, cy, bx, by)
      in
      if
        Lawson.incircle ax ay bx by cx cy dx dy
        <> plain_incircle ax ay bx by cx cy dx dy
      then incr bad
    end
  done;
  check "incircle = plain integers on 200,000 small cases" (!bad = 0)
    (Printf.sprintf "%d differ" !bad);
  (* Exactly cocircular points far apart (a 3-4-5 circle of radius 5k around a far
     centre), and d moved one unit inward or outward. *)
  let bad = ref 0 in
  List.iter
    (fun k ->
      List.iter
        (fun (ox, oy) ->
          let p (x, y) = (ox + (x * k), oy + (y * k)) in
          let ax, ay = p (5, 0)
          and bx, by = p (0, 5)
          and cx, cy = p (-5, 0)
          and dx, dy = p (3, -4) in
          if Lawson.incircle ax ay bx by cx cy dx dy <> 0 then incr bad;
          if Lawson.incircle ax ay bx by cx cy (dx - 1) (dy + 1) <> 1 then
            incr bad;
          if Lawson.incircle ax ay bx by cx cy (dx + 1) (dy - 1) <> -1 then
            incr bad;
          let ex, ey = p (4, 3) in
          if Lawson.incircle ax ay bx by cx cy ex ey <> 0 then incr bad)
        [ (0, 0); (123_456_789, -987_654_321); (-(1 lsl 40), 1 lsl 40) ])
    [ 1; 7; 1000; 333_333; 1_500_000 ];
  check
    "incircle exact on cocircular points up to 2^23 apart, far from the origin"
    (!bad = 0)
    (Printf.sprintf "%d wrong" !bad);
  let raised =
    try
      ignore (Lawson.incircle 0 0 (1 lsl 24) 0 0 1 0 0);
      false
    with Invalid_argument _ -> true
  in
  check "incircle refuses differences of 2^24" raised ""

(* ---- Flips ---- *)

let coords (p : Geom.Polygon.t) =
  let n = Geom.Coords.length p.coords in
  (Array.init n (Geom.Coords.x p.coords), Array.init n (Geom.Coords.y p.coords))

let area2 xs ys tris =
  let s = ref 0 in
  for t = 0 to (Array.length tris / 3) - 1 do
    let a = tris.(3 * t)
    and b = tris.((3 * t) + 1)
    and c = tris.((3 * t) + 2) in
    s :=
      !s
      + (((xs.(b) - xs.(a)) * (ys.(c) - ys.(a)))
        - ((xs.(c) - xs.(a)) * (ys.(b) - ys.(a))))
  done;
  !s

let half_edges tris =
  let l = ref [] in
  for t = 0 to (Array.length tris / 3) - 1 do
    for i = 0 to 2 do
      l := (tris.((3 * t) + i), tris.((3 * t) + ((i + 1) mod 3))) :: !l
    done
  done;
  !l

(* Half-edges whose reverse is absent: the boundary of the triangulation. *)
let boundary tris =
  let all = half_edges tris in
  let h = Hashtbl.create 64 in
  List.iter (fun e -> Hashtbl.replace h e ()) all;
  List.sort compare (List.filter (fun (a, b) -> not (Hashtbl.mem h (b, a))) all)

let ccw xs ys tris =
  let ok = ref true in
  for t = 0 to (Array.length tris / 3) - 1 do
    let a = tris.(3 * t)
    and b = tris.((3 * t) + 1)
    and c = tris.((3 * t) + 2) in
    if Lawson.orient xs.(a) ys.(a) xs.(b) ys.(b) xs.(c) ys.(c) <= 0 then
      ok := false
  done;
  !ok

let ring_edges (p : Geom.Polygon.t) =
  let h = Hashtbl.create 64 in
  for r = 0 to Geom.Polygon.num_rings p - 1 do
    let r0 = p.rings.(r) and r1 = p.rings.(r + 1) in
    for i = r0 to r1 - 1 do
      let j = if i + 1 = r1 then r0 else i + 1 in
      Hashtbl.replace h (min i j, max i j) ()
    done
  done;
  h

(* The Delaunay criterion checked apart from Lawson.flip's own rule: for every edge with
   a triangle on each side, the opposite vertex is not strictly inside the circumcircle,
   unless the quadrilateral is not strictly convex (or a triangle is not strictly
   counter-clockwise). *)
let independent_delaunay xs ys tris =
  let opp = Hashtbl.create 64 in
  for t = 0 to (Array.length tris / 3) - 1 do
    for i = 0 to 2 do
      Hashtbl.replace opp
        (tris.((3 * t) + i), tris.((3 * t) + ((i + 1) mod 3)))
        tris.((3 * t) + ((i + 2) mod 3))
    done
  done;
  let o a b c = Lawson.orient xs.(a) ys.(a) xs.(b) ys.(b) xs.(c) ys.(c) in
  Hashtbl.fold
    (fun (a, b) c ok ->
      ok
      &&
      match Hashtbl.find_opt opp (b, a) with
      | None -> true
      | Some d ->
          (not (o a b c > 0 && o b a d > 0 && o a d c > 0 && o d b c > 0))
          || Lawson.incircle xs.(a) ys.(a) xs.(b) ys.(b) xs.(c) ys.(c) xs.(d)
               ys.(d)
             <= 0)
    opp true

let total_flips = ref 0
let polygons_flipped = ref 0

(* The flipped triangulation of a valid polygon: [constrained] with its ring edges or
   not (they are boundary edges anyway, used once). *)
let check_flip ~constrained rings =
  let p = Geom.Polygon.of_lists rings in
  let xs, ys = coords p in
  let tris = Triangulate.indices p in
  let before = Array.copy tris in
  let rings_h = ring_edges p in
  let constrained =
    if constrained then Some (fun a b -> Hashtbl.mem rings_h (min a b, max a b))
    else None
  in
  let n = Lawson.flip ?constrained ~xs ~ys tris in
  total_flips := !total_flips + n;
  if n > 0 then incr polygons_flipped;
  let same_area = area2 xs ys before = area2 xs ys tris in
  let same_boundary = boundary before = boundary tris in
  let still_ccw = (not (ccw xs ys before)) || ccw xs ys tris in
  (* Without constraints, nothing left to flip; with the ring edges as constraints too,
     since they are boundary edges here. *)
  let delaunay =
    Lawson.violations ~xs ~ys tris = 0 && independent_delaunay xs ys tris
  in
  let edges tris =
    let h = Hashtbl.create 64 in
    List.iter
      (fun (a, b) -> Hashtbl.replace h (min a b, max a b) ())
      (half_edges tris);
    h
  in
  let e0 = edges before and e1 = edges tris in
  let rings_kept =
    Hashtbl.fold
      (fun k () ok -> ok && Hashtbl.mem e0 k = Hashtbl.mem e1 k)
      rings_h true
  in
  let ok =
    same_area && same_boundary && still_ccw && delaunay && rings_kept
    && Array.length tris = Array.length before
  in
  if not ok then
    Printf.printf "     flip: area %b boundary %b ccw %b delaunay %b rings %b\n"
      same_area same_boundary still_ccw delaunay rings_kept;
  ok

let pp_rings rs =
  String.concat " | "
    (List.map
       (fun r ->
         String.concat " "
           (List.map (fun (x, y) -> Printf.sprintf "(%d,%d)" x y) r))
       rs)

(* Rings (of even coordinates) with their edges' midpoints added: collinear vertices,
   and many cocircular quadrilaterals. *)
let with_collinear rings =
  List.map
    (fun r ->
      let a = Array.of_list r in
      let n = Array.length a in
      List.concat
        (List.init n (fun i ->
             let x0, y0 = a.(i) and x1, y1 = a.((i + 1) mod n) in
             [ (x0, y0); ((x0 + x1) / 2, (y0 + y1) / 2) ])))
    rings

(* A grid of points along the edges of a rectangle: cocircular everywhere. *)
let grid_rect st =
  let w = Gen.int_in st 2 12
  and h = Gen.int_in st 2 12
  and s = Gen.int_in st 1 1000 in
  let bottom = List.init w (fun i -> (i * s, 0))
  and right = List.init h (fun j -> (w * s, j * s)) in
  let top = List.init w (fun i -> ((w - i) * s, h * s))
  and left = List.init h (fun j -> (0, (h - j) * s)) in
  [ bottom @ right @ top @ left ]

let flip_tests () =
  let prop ~count name gen =
    QCheck.Test.make ~name ~count (QCheck.make ~print:pp_rings gen)
      (fun rings ->
        check_flip ~constrained:false rings
        && check_flip ~constrained:true rings)
  in
  let tests =
    [
      prop ~count:2000 "flips: stars with holes" (fun st ->
          Gen.simple_polygon st ~size:(Gen.int_in st 200 1_000_000) ~max_holes:6);
      prop ~count:500 "flips: collinear inserts" (fun st ->
          with_collinear
            (List.map
               (fun r -> List.map (fun (x, y) -> (2 * x, 2 * y)) r)
               (Gen.simple_polygon st
                  ~size:(Gen.int_in st 200 100_000)
                  ~max_holes:3)));
      prop ~count:500 "flips: rectangles of grid points (cocircular)" grid_rect;
      prop ~count:30 "flips: large rings" (fun st ->
          let outer =
            Gen.wobbly st ~cx:0 ~cy:0 ~r:4_000_000 ~n:(Gen.int_in st 300 3000)
          in
          let holes =
            List.init (Gen.int_in st 0 3) (fun k ->
                List.rev
                  (Gen.star st ~cx:(k * 1_000_000) ~cy:0 ~rmin:100_000
                     ~rmax:300_000 ~n:(Gen.int_in st 8 200)))
          in
          outer :: holes);
    ]
  in
  let code =
    QCheck_base_runner.run_tests ~verbose:false
      ~rand:(Random.State.make [| 5 |])
      tests
  in
  if code <> 0 then incr failures;
  Printf.printf "     %d flips in %d polygon triangulations\n" !total_flips
    !polygons_flipped;
  check "flips happened" (!total_flips > 0) "none";
  (* A kite split along its long diagonal (0, 2): flipped to the short one (1, 3). *)
  let xs = [| 0; 10; 20; 10 |] and ys = [| 0; -3; 0; 3 |] in
  let kite () = [| 0; 1; 2; 2; 3; 0 |] in
  let tris = kite () in
  let n = Lawson.flip ~xs ~ys tris in
  check "kite: the long diagonal flips to the short one"
    (n = 1
    && boundary tris = boundary (kite ())
    && List.mem (1, 3) (half_edges tris)
    && List.mem (3, 1) (half_edges tris))
    (Printf.sprintf "%d flips" n);
  let tris = kite () in
  let n =
    Lawson.flip
      ~constrained:(fun a b -> (a = 0 && b = 2) || (a = 2 && b = 0))
      ~xs ~ys tris
  in
  check "kite: a constrained diagonal stays" (n = 0)
    (Printf.sprintf "%d flips" n);
  (* Vertex 3 moved below the diagonal: the triangle (2, 3, 0) is clockwise. *)
  let tris = kite () in
  let n = Lawson.flip ~xs ~ys:[| 0; -3; 0; -1 |] tris in
  check "kite: no flip next to a clockwise triangle" (n = 0)
    (Printf.sprintf "%d flips" n);
  let raised =
    try
      ignore
        (Lawson.flip ~xs:[| 0; 1 lsl 24; 0 |] ~ys:[| 0; 0; 1 |] [| 0; 1; 2 |]);
      false
    with Invalid_argument _ -> true
  in
  check "flip refuses spans of 2^24" raised ""

(* ---- Vertex cache ---- *)

let sorted_triples tris =
  List.sort compare
    (List.init
       (Array.length tris / 3)
       (fun t -> (tris.(3 * t), tris.((3 * t) + 1), tris.((3 * t) + 2))))

let vcache_tests () =
  check "fifo: one triangle, 3 misses"
    (Vcache.fifo_misses ~cache:16 ~nverts:3 [| 0; 1; 2 |] = 3)
    "";
  check "fifo: a fan of 10 triangles in a cache of 16, each vertex once"
    (Vcache.fifo_misses ~cache:16 ~nverts:12
       (Array.concat (List.init 10 (fun i -> [| 0; i + 1; i + 2 |])))
    = 12)
    "";
  (* FIFO: a hit does not refresh. Cache 2: 0 1 (miss miss) 0 (hit) 2 (miss, evicts 0) 0 (miss). *)
  check "fifo: hits do not refresh"
    (Vcache.fifo_misses ~cache:2 ~nverts:3 [| 0; 1; 0; 2; 0; 1 |] = 5)
    "";
  let st = Random.State.make [| 9 |] in
  let bad = ref 0 and better = ref 0 and cases = ref 0 in
  for i = 1 to 300 do
    let rings =
      if i mod 3 = 0 then grid_rect st
      else
        Gen.simple_polygon st ~size:(Gen.int_in st 200 1_000_000) ~max_holes:6
    in
    let p = Geom.Polygon.of_lists rings in
    let nverts = Geom.Coords.length p.coords in
    let tris = Triangulate.indices p in
    (* Shuffled triangles (the walk order would already be good). *)
    let nt = Array.length tris / 3 in
    let perm = Array.init nt Fun.id in
    Gen.shuffle st perm;
    let shuffled =
      Array.concat (List.init nt (fun t -> Array.sub tris (3 * perm.(t)) 3))
    in
    let r = Vcache.forsyth ~nverts shuffled in
    if sorted_triples r <> sorted_triples tris then incr bad;
    if nt >= 20 then begin
      incr cases;
      if
        Vcache.fifo_misses ~cache:16 ~nverts r
        < Vcache.fifo_misses ~cache:16 ~nverts shuffled
      then incr better
    end
  done;
  check "forsyth: the same triangles, vertices in the same order (300 polygons)"
    (!bad = 0)
    (Printf.sprintf "%d differ" !bad);
  check
    "forsyth: fewer misses than a shuffled order (polygons of 20+ triangles)"
    (!better = !cases)
    (Printf.sprintf "%d of %d" !better !cases);
  (* A degenerate triangle (a repeated vertex) and an empty input. *)
  check "forsyth: degenerate triangles kept"
    (sorted_triples (Vcache.forsyth ~nverts:4 [| 0; 0; 1; 1; 2; 3; 0; 1; 2 |])
    = sorted_triples [| 0; 0; 1; 1; 2; 3; 0; 1; 2 |])
    "";
  check "forsyth: no triangle" (Vcache.forsyth ~nverts:0 [||] = [||]) ""

(* ---- Tiles ---- *)

let tile_tests () =
  let st = Random.State.make [| 4 |] in
  let bad = ref 0 and worst = ref "" in
  for _ = 1 to 20_000 do
    let size = [| 1.; 10.; 50.; 300. |].(Random.State.int st 4) in
    let p () = Random.State.float st size -. (size /. 2.) +. 1000. in
    let ax = p () and ay = p () and bx = p () and by = p () in
    (* Slivers too: c near the segment ab. *)
    let cx, cy =
      if Random.State.bool st then (p (), p ())
      else
        let t = Random.State.float st 1. in
        ( ax +. (t *. (bx -. ax)) +. Random.State.float st 0.5,
          ay +. (t *. (by -. ay)) +. Random.State.float st 0.5 )
    in
    let s = if Random.State.bool st then 16. else 32. in
    let e = Tiles.exact s ax ay bx by cx cy
    and b = Tiles.brute s ax ay bx by cx cy in
    let bb = Tiles.bbox s ax ay bx by cx cy in
    if e <> b || bb < e then begin
      incr bad;
      worst :=
        Printf.sprintf
          "(%g,%g) (%g,%g) (%g,%g) s %g: exact %d, brute %d, bbox %d" ax ay bx
          by cx cy s e b bb
    end
  done;
  check "tiles: exact = clipping on 20,000 triangles (and bbox >= exact)"
    (!bad = 0)
    (Printf.sprintf "%d differ, e.g. %s" !bad !worst);
  check "tiles: a triangle inside one tile"
    (Tiles.exact 16. 1. 1. 5. 1. 1. 5. = 1
    && Tiles.bbox 16. 1. 1. 5. 1. 1. 5. = 1)
    "";
  (* The triangle (0,0) (64,0) (0,64) on 16-px tiles: 4 + 4 + 3 + 2 + 1 rows... the
     tiles below the diagonal x + y < 64, and those it crosses: 10 (inside or crossed). *)
  check "tiles: a right triangle of 64 px on 16-px tiles"
    (Tiles.exact 16. 0. 0. 64. 0. 0. 64. = 10
    && Tiles.bbox 16. 0. 0. 64. 0. 0. 64. = 16)
    (Printf.sprintf "exact %d bbox %d"
       (Tiles.exact 16. 0. 0. 64. 0. 0. 64.)
       (Tiles.bbox 16. 0. 0. 64. 0. 0. 64.));
  let sh = Tiles.shape 0. 0. 1. 0. 0. 1. in
  check
    "shape: right isoceles triangle (45 degrees, aspect 2: hypotenuse over its \
     height)"
    (Float.abs (sh.min_angle -. 45.) < 1e-9
    && Float.abs (sh.aspect -. 2.) < 1e-9
    && Float.abs (sh.area -. 0.5) < 1e-12)
    (Printf.sprintf "%g %g" sh.min_angle sh.aspect)

let () =
  incircle_tests ();
  flip_tests ();
  vcache_tests ();
  tile_tests ();
  if !failures > 0 then begin
    Printf.printf "%d failure(s)\n" !failures;
    exit 1
  end
