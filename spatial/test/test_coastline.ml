(* Sea polygons from coastline ways (Spatial_geom.Coastline): hand-made cases with exact
   areas, robustness cases (bad data must not crash or loop), and a property test against
   Clip.ring on random land polygons cut into coastline ways. *)

open Spatial_geom
module Gen = Geom_gen
module C = Geom.Coords
module P = Predicates
module CL = Coastline

let check name b = if not b then failwith ("check failed: " ^ name)

let fixed name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit (fun () ->
      f ();
      true)

(* The rectangle of the hand-made cases. *)
let rect = { Clip.xmin = 0; ymin = 0; xmax = 1000; ymax = 1000 }
let rect_area2 (r : Clip.rect) = 2 * (r.xmax - r.xmin) * (r.ymax - r.ymin)

(* A way through points; node ids from coordinates, so ways sharing an end point share
   the node. *)
let node (x, y) = ((x + 1_000_000) * 10_000_000) + (y + 1_000_000)

let way id pts =
  {
    CL.id;
    first_node = node (List.hd pts);
    last_node = node (List.nth pts (List.length pts - 1));
    coords = C.of_list pts;
  }

let reverse (w : CL.way) =
  let pts = List.rev (C.to_list w.coords) in
  {
    w with
    first_node = w.last_node;
    last_node = w.first_node;
    coords = C.of_list pts;
  }

let kinds (r : CL.result) =
  List.sort_uniq compare (List.map CL.kind r.diagnostics)

let pp_kinds r = String.concat "," (kinds r)

(* Inside a multipolygon (None on a boundary). *)
let classify (mp : Geom.Multi_polygon.t) x y =
  let rec go k acc =
    if k = Geom.Multi_polygon.num_polygons mp then Some acc
    else
      match P.point_in_polygon (Geom.Multi_polygon.polygon mp k) x y with
      | P.Inside -> go (k + 1) (acc + 1)
      | Boundary -> None
      | Outside -> go (k + 1) acc
  in
  go 0 0

(* Sea and land (the same ways reversed) partition the rectangle: areas add up exactly,
   and points of a grid are in exactly one of them (unless on a boundary). *)
let check_partition ?(r = rect) name ways =
  let sea = CL.sea r ways and land_ = CL.sea r (Array.map reverse ways) in
  let s = CL.area2 sea.sea and l = CL.area2 land_.sea in
  if s + l <> rect_area2 r then
    failwith
      (Printf.sprintf "%s: sea %d + land %d <> rectangle %d" name s l
         (rect_area2 r));
  let step = max 1 ((r.xmax - r.xmin) / 37) in
  let x = ref (r.xmin + 1) in
  while !x < r.xmax do
    let y = ref (r.ymin + 1) in
    while !y < r.ymax do
      (match (classify sea.sea !x !y, classify land_.sea !x !y) with
      | Some a, Some b when a + b <> 1 ->
          failwith
            (Printf.sprintf "%s: point (%d,%d) in %d sea and %d land polygons"
               name !x !y a b)
      | _ -> ());
      y := !y + step
    done;
    x := !x + step
  done;
  sea

(* ---- Grid assembly ---- *)

let grid_area (g : CL.grid_result) =
  List.fold_left (fun s (_, mp) -> s + CL.area2 mp) 0 g.cells_water

let grid_vertices (g : CL.grid_result) =
  List.fold_left
    (fun s (_, mp) -> s + C.length mp.Geom.Multi_polygon.coords)
    0 g.cells_water

(* The grid assembly against the global one: grid sea + grid land (reversed ways) =
   rectangle exactly (both cut at the same points), each cell's water inside its cell,
   cells in (j, i) order, and the area within the rounding of the cut points of the
   global sea's. With [~kinds_], also the same kinds of diagnostics. *)
let check_grid ?(r = rect) ?(cells = [ 137; 300; 1000; 5000 ]) ?kinds_ name ways
    =
  let global = CL.area2 (CL.sea r ways).sea in
  List.iter
    (fun cell ->
      let g = CL.sea_grid r ~cell ways
      and l = CL.sea_grid r ~cell (Array.map reverse ways) in
      let a = grid_area g and b = grid_area l in
      if a + b <> rect_area2 r then begin
        let gr = CL.grid r ~cell in
        let tbl = Hashtbl.create 64 in
        let add (gg : CL.grid_result) =
          List.iter
            (fun (k, mp) ->
              Hashtbl.replace tbl k
                (CL.area2 mp + Option.value ~default:0 (Hashtbl.find_opt tbl k)))
            gg.cells_water
        in
        add g;
        add l;
        let shown = ref 0 in
        for j = gr.j0 to gr.j1 do
          for i = gr.i0 to gr.i1 do
            let c = CL.cell_rect gr i j in
            let want = 2 * (c.xmax - c.xmin) * (c.ymax - c.ymin) in
            let got = Option.value ~default:0 (Hashtbl.find_opt tbl (i, j)) in
            if got <> want && !shown < 10 then begin
              incr shown;
              let ins (gg : CL.grid_result) =
                match List.assoc_opt (i, j) gg.cells_water with
                | Some mp -> CL.area2 mp
                | None -> -1
              in
              Printf.printf "cell (%d,%d): want %d got %d (sea %d land %d)\n" i
                j want got (ins g) (ins l)
            end
          done
        done;
        failwith
          (Printf.sprintf
             "%s (cell %d): grid sea %d + grid land %d <> rectangle %d" name
             cell a b (rect_area2 r))
      end;
      let keys = List.map fst g.cells_water in
      if List.sort (fun (i, j) (i', j') -> compare (j, i) (j', i')) keys <> keys
      then
        failwith
          (Printf.sprintf "%s (cell %d): cells not in (j, i) order" name cell);
      let gr = CL.grid r ~cell in
      List.iter
        (fun ((i, j), (mp : Geom.Multi_polygon.t)) ->
          let c = CL.cell_rect gr i j in
          let xs, ys = C.to_arrays mp.coords in
          Array.iteri
            (fun k x ->
              if x < c.xmin || x > c.xmax || ys.(k) < c.ymin || ys.(k) > c.ymax
              then
                failwith
                  (Printf.sprintf "%s (cell %d): vertex outside cell (%d, %d)"
                     name cell i j))
            xs)
        g.cells_water;
      if abs (a - global) > 2 * cell * (grid_vertices g + 1) then
        failwith
          (Printf.sprintf "%s (cell %d): grid area2 %d, global %d" name cell a
             global);
      match kinds_ with
      | Some k ->
          let got = List.sort_uniq compare (List.map CL.kind g.gdiagnostics) in
          if got <> List.sort compare k then
            failwith
              (Printf.sprintf
                 "%s (cell %d): grid diagnostics [%s], expected [%s]" name cell
                 (String.concat "," got) (String.concat "," k))
      | None -> ())
    cells

let expect name ?(kinds_ = []) ways area2 =
  check_grid ~kinds_ name ways;
  let r = check_partition name ways in
  let a = CL.area2 r.sea in
  if a <> area2 then
    failwith (Printf.sprintf "%s: sea area2 %d, expected %d" name a area2);
  if kinds r <> List.sort compare kinds_ then
    failwith
      (Printf.sprintf "%s: diagnostics [%s], expected [%s]" name (pp_kinds r)
         (String.concat "," kinds_));
  (* Orientation of the output: outer rings CCW, holes CW. *)
  for k = 0 to Geom.Multi_polygon.num_polygons r.sea - 1 do
    let p = Geom.Multi_polygon.polygon r.sea k in
    for i = 0 to Geom.Polygon.num_rings p - 1 do
      check (name ^ ": orientation")
        (P.ring_sign (Geom.Polygon.ring p i) = if i = 0 then 1 else -1)
    done
  done;
  r

let square ?(ccw = true) x0 y0 x1 y1 =
  let pts = [ (x0, y0); (x1, y0); (x1, y1); (x0, y1); (x0, y0) ] in
  if ccw then pts else List.rev pts

(* ---- Hand-made cases ---- *)

let straight =
  [| way 1 [ (-100, 600); (500, 600) ]; way 2 [ (500, 600); (1100, 600) ] |]

let cases =
  fixed "coastline: hand-made cases" (fun () ->
      (* One crossing each way: water south of y = 600. *)
      let r = expect "straight" straight 1_200_000 in
      check "straight: crossings"
        (r.stats.crossings = 2 && r.stats.walk_rings = 1 && r.stats.chains = 1);
      (* Stitching: the same coast in four ways, given in shuffled order. *)
      let pieces =
        [|
          way 40 [ (700, 600); (900, 600) ];
          way 10 [ (-100, 600); (100, 600) ];
          way 30 [ (400, 600); (700, 600) ];
          way 20 [ (100, 600); (400, 600) ];
          way 50 [ (900, 600); (1100, 600) ];
        |]
      in
      let r = expect "stitched" pieces 1_200_000 in
      check "stitched: one chain" (r.stats.chains = 1 && r.stats.ways = 5);
      (* With an island (CCW): a hole. *)
      let r =
        expect "island"
          (Array.append straight [| way 3 (square 200 100 300 200) |])
          1_180_000
      in
      check "island: one hole"
        (r.stats.islands = 1 && Geom.Multi_polygon.num_polygons r.sea = 1);
      (* An island alone: the rectangle is water. *)
      let r =
        expect "island only" [| way 3 (square 400 400 600 600) |] 1_920_000
      in
      check "island only: background" (r.stats.background = CL.Sea);
      (* An island crossing the border. *)
      ignore
        (expect "island across the border"
           [| way 3 (square (-100) 400 300 600) |]
           1_880_000);
      (* A bay: water up to y = 800 between x = 300 and 700. *)
      ignore
        (expect "bay"
           [|
             way 1
               [
                 (-100, 400);
                 (300, 400);
                 (300, 800);
                 (700, 800);
                 (700, 400);
                 (1100, 400);
               ];
           |]
           1_120_000);
      (* A peninsula reaching down from the north twice: 4 crossings. *)
      let dips xs =
        List.concat_map
          (fun (a, b) -> [ (a, 1100); (a, 700); (b, 700); (b, 1100) ])
          xs
      in
      let r =
        expect "4 crossings"
          [|
            way 1
              ([ (-100, 1100) ]
              @ dips [ (200, 400); (600, 800) ]
              @ [ (1100, 1100) ]);
          |]
          (2 * (1_000_000 - (2 * 200 * 300)))
      in
      check "4 crossings: count"
        (r.stats.crossings = 4 && r.stats.pieces = 2 && r.stats.walk_rings = 1);
      let r =
        expect "6 crossings"
          [|
            way 1
              ([ (-100, 1100) ]
              @ dips [ (100, 250); (400, 550); (700, 850) ]
              @ [ (1100, 1100) ]);
          |]
          (2 * (1_000_000 - (3 * 150 * 300)))
      in
      check "6 crossings: count"
        (r.stats.crossings = 6 && r.stats.walk_rings = 1);
      (* A strait: land between y = 400 and 600, two water rings. *)
      let r =
        expect "strait"
          [|
            way 1 [ (-100, 400); (1100, 400) ];
            way 2 [ (1100, 600); (-100, 600) ];
          |]
          1_600_000
      in
      check "strait: two rings" (r.stats.walk_rings = 2);
      (* Through two corners: water in the lower left triangle. *)
      ignore
        (expect "corners" [| way 1 [ (-100, 1100); (1100, -100) ] |] 1_000_000);
      (* Running along the left border, then east at y = 300. *)
      ignore
        (expect "along the border"
           [| way 1 [ (-100, 600); (0, 600); (0, 300); (1100, 300) ] |]
           600_000);
      (* Touching the top border from inside at a vertex. *)
      ignore
        (expect "touching from inside"
           [|
             way 1
               [ (-100, 500); (500, 500); (600, 1000); (700, 500); (1100, 500) ];
           |]
           1_100_000);
      (* Touching the bottom border from outside: all land (and all water reversed). *)
      let r =
        expect "touching from outside"
          [| way 1 [ (-100, -100); (500, 0); (1100, -100) ] |]
          0
      in
      check "touching from outside: background"
        (r.stats.background = CL.Land && r.stats.pieces = 0);
      (* A lake mapped as coastline (CW ring): water inside only. *)
      let r =
        expect "lake" [| way 1 (square ~ccw:false 400 400 600 600) |] 80_000
      in
      check "lake: background"
        (r.stats.lakes = 1 && r.stats.background = CL.Land);
      (* A lake on an island in the sea, with an islet in the lake. *)
      let r =
        expect "nested"
          [|
            way 1 (square 100 100 900 900);
            way 2 (square ~ccw:false 300 300 700 700);
            way 3 (square 450 450 550 550);
          |]
          (2_000_000 - (2 * 640_000) + (2 * 160_000) - (2 * 10_000))
      in
      check "nested: polygons"
        (Geom.Multi_polygon.num_polygons r.sea = 2 && r.stats.islands = 2);
      (* A tiny islet (one unit of area). *)
      ignore
        (expect "islet"
           (Array.append straight
              [| way 3 [ (10, 10); (12, 10); (10, 11); (10, 10) ] |])
           1_199_998);
      (* No coastline: land, no sea. *)
      let r = CL.sea rect [||] in
      check "none: empty"
        (Geom.Multi_polygon.num_polygons r.sea = 0
        && r.diagnostics = []
        && r.stats.background = CL.Land);
      (* Duplicate way: used once. *)
      ignore
        (expect "duplicate" ~kinds_:[ "duplicate-way" ]
           (Array.append straight [| straight.(0) |])
           1_200_000))

(* Bad data: diagnostics, no crash, no loop, area within the rectangle. *)
let errors =
  fixed "coastline: data errors" (fun () ->
      let within name (r : CL.result) =
        let a = CL.area2 r.sea in
        if a < 0 || a > rect_area2 rect then
          failwith (Printf.sprintf "%s: area2 %d" name a)
      in
      (* A dangling chain: from the left border, ending at (500, 600). Extended to the
         top (400 away): water south of the coast and east of x = 500. *)
      let r =
        expect "dangling" ~kinds_:[ "dangling-end" ]
          [| way 1 [ (-100, 600); (500, 600) ] |]
          1_600_000
      in
      check "dangling: one end" (r.stats.dangling = 1 && r.stats.crossings = 1);
      (* Both ends inside (the Monaco case): (100, 300) to the left border, (900, 700)
         to the right one. *)
      ignore
        (expect "dangling twice" ~kinds_:[ "dangling-end" ]
           [| way 1 [ (100, 300); (500, 300); (900, 700) ] |]
           (2 * ((1000 * 300) + (400 * 400 / 2) + (100 * 400))));
      (* A wrong-direction way in the middle of a coast. *)
      let wrong =
        [|
          way 1 [ (-100, 600); (300, 600) ];
          way 2 [ (700, 600); (300, 600) ];
          way 3 [ (700, 600); (1100, 600) ];
        |]
      in
      let r = CL.sea rect wrong in
      within "wrong direction" r;
      check
        ("wrong direction: diagnostics " ^ pp_kinds r)
        (List.mem "branching-node" (kinds r)
        && List.mem "dangling-end" (kinds r));
      (* The whole coast reversed: land and water swap, nothing to detect. *)
      ignore (expect "reversed" (Array.map reverse straight) 800_000);
      (* Self-touching chain: a loop through the same node. *)
      let r =
        CL.sea rect
          [|
            way 1 [ (-100, 500); (300, 500) ];
            way 2 [ (300, 500); (400, 700); (500, 500); (400, 300); (300, 500) ];
            way 3 [ (300, 500); (1100, 500) ];
          |]
      in
      within "self-touching" r;
      check
        ("self-touching: diagnostics " ^ pp_kinds r)
        (List.mem "branching-node" (kinds r));
      (* Two exits in a row: two coasts both with water to the south, one above the
         other (inconsistent). *)
      let r =
        CL.sea rect
          [|
            way 1 [ (-100, 300); (1100, 300) ];
            way 2 [ (-100, 700); (1100, 700) ];
          |]
      in
      within "inconsistent" r;
      check
        ("inconsistent: diagnostics " ^ pp_kinds r)
        (List.mem "unmatched-exit" (kinds r));
      (* Crossing chains. *)
      let r =
        CL.sea rect
          [|
            way 1 [ (-100, 300); (1100, 700) ];
            way 2 [ (-100, 700); (1100, 300) ];
          |]
      in
      within "crossing" r;
      (* Degenerate ring, island on land, water in water. *)
      let r =
        CL.sea rect
          [| way 1 [ (100, 100); (200, 100); (300, 100); (100, 100) ] |]
      in
      check ("degenerate: " ^ pp_kinds r) (kinds r = [ "degenerate-ring" ]);
      let r =
        CL.sea rect
          [|
            way 1 (square ~ccw:false 100 100 900 900);
            way 2 (square ~ccw:false 300 300 700 700);
          |]
      in
      check
        ("water in water: " ^ pp_kinds r)
        (kinds r = [ "water-in-water" ] && CL.area2 r.sea = 2 * 640_000);
      let r =
        CL.sea rect (Array.append straight [| way 3 (square 100 700 200 800) |])
      in
      check
        ("island on land: " ^ pp_kinds r)
        (kinds r = [ "island-on-land" ] && CL.area2 r.sea = 1_200_000);
      (* Dangling extensions: the nearest side is blocked by the coast, the next one is
         free; then a chain boxed in by an island, every side blocked. *)
      let r =
        expect "blocked extension" ~kinds_:[ "dangling-end" ]
          [|
            way 1 [ (1100, 500); (200, 500) ]; way 2 [ (50, -100); (50, 1100) ];
          |]
          (2 * ((950 * 500) + (150 * 500)))
      in
      check "blocked extension: bottom side"
        (List.exists
           (function
             | CL.Dangling_end { side = CL.Bottom; _ } -> true | _ -> false)
           r.diagnostics);
      let r =
        CL.sea rect
          [| way 1 [ (450, 500); (550, 500) ]; way 2 (square 300 300 700 700) |]
      in
      within "boxed in" r;
      check
        ("boxed in: " ^ pp_kinds r)
        (List.mem "crossing-extension" (kinds r));
      (* Short way, invalid rectangle. *)
      let r = CL.sea rect (Array.append straight [| way 9 [ (5, 5) ] |]) in
      check "short way" (kinds r = [ "short-way" ] && CL.area2 r.sea = 1_200_000);
      let r = CL.sea { rect with xmax = 0 } straight in
      check "invalid rectangle" (kinds r = [ "invalid-rectangle" ]))

(* ---- Grid split ---- *)

let split_fixed =
  fixed "coastline: grid split" (fun () ->
      let r =
        CL.sea rect (Array.append straight [| way 3 (square 200 100 300 200) |])
      in
      let cells = CL.split ~cell:300 r.sea in
      (* Water south of y = 600: cells j = 0, 1 (y < 600), i = 0..3. *)
      check "split: cells"
        (List.map fst cells
        = [ (0, 0); (1, 0); (2, 0); (3, 0); (0, 1); (1, 1); (2, 1); (3, 1) ]);
      let total = List.fold_left (fun s (_, mp) -> s + CL.area2 mp) 0 cells in
      check (Printf.sprintf "split: area %d" total) (total = CL.area2 r.sea);
      List.iter
        (fun ((i, j), mp) ->
          let b = P.bbox mp.Geom.Multi_polygon.coords in
          check "split: inside the cell"
            (b.xmin >= i * 300
            && b.xmax <= (i + 1) * 300
            && b.ymin >= j * 300
            && b.ymax <= (j + 1) * 300))
        cells)

(* ---- Property: random land polygons cut into coastline ways ---- *)

let exact = ref 0
let runs = ref 0
let worst = ref 0
let backgrounds = Array.make 3 0 (* walk, sea, land *)
let max_crossings = ref 0

let random_land =
  let gen st =
    let size = 100_000 in
    let r = { Clip.xmin = 0; ymin = 0; xmax = size; ymax = size } in
    let cx = Gen.int_in st (-size / 2) (3 * size / 2)
    and cy = Gen.int_in st (-size / 2) (3 * size / 2) in
    let rmax = Gen.int_in st (size / 10) size in
    let n = Gen.int_in st 8 200 in
    let land_pts = Gen.star st ~cx ~cy ~rmin:(rmax / 3) ~rmax ~n in
    let n = List.length land_pts in
    (* Cut points: random vertex indices, at least one. *)
    let k = Gen.int_in st 1 (min n 12) in
    let cuts =
      List.sort_uniq compare (List.init k (fun _ -> Random.State.int st n))
    in
    let pts = Array.of_list land_pts in
    let ids = Array.init (List.length cuts) (fun i -> i + 1) in
    for i = Array.length ids - 1 downto 1 do
      let j = Random.State.int st (i + 1) in
      let t = ids.(i) in
      ids.(i) <- ids.(j);
      ids.(j) <- t
    done;
    let cuts = Array.of_list cuts in
    let nc = Array.length cuts in
    let ways =
      Array.init nc (fun c ->
          let a = cuts.(c)
          and b = if c + 1 = nc then cuts.(0) + n else cuts.(c + 1) in
          let vs = List.init (b - a + 1) (fun i -> pts.((a + i) mod n)) in
          {
            CL.id = ids.(c);
            first_node = a mod n;
            last_node = b mod n;
            coords = C.of_list vs;
          })
    in
    (r, land_pts, ways)
  in
  let print (r, land_pts, ways) =
    Printf.sprintf "rect %d,%d,%d,%d; land %s; %d ways" r.Clip.xmin r.ymin
      r.xmax r.ymax
      (String.concat " "
         (List.map (fun (x, y) -> Printf.sprintf "%d,%d" x y) land_pts))
      (Array.length ways)
  in
  QCheck.Test.make ~name:"coastline: random land, sea = rectangle - land"
    ~count:500 (QCheck.make ~print gen) (fun (r, land_pts, ways) ->
      let res = CL.sea r ways in
      let b = Geom.Builder.create () in
      let clipped =
        if Clip.ring r (C.of_list land_pts) b then
          P.signed_area2 (Geom.Multi_line.part (Geom.Builder.multi_line b) 0)
        else 0
      in
      let expected = rect_area2 r - clipped in
      let got = CL.area2 res.sea in
      incr runs;
      if got = expected then incr exact;
      (match res.stats.background with
      | CL.Walk -> backgrounds.(0) <- backgrounds.(0) + 1
      | Sea -> backgrounds.(1) <- backgrounds.(1) + 1
      | Land -> backgrounds.(2) <- backgrounds.(2) + 1);
      max_crossings := max !max_crossings res.stats.crossings;
      worst := max !worst (abs (got - expected));
      if res.diagnostics <> [] then
        QCheck.Test.fail_reportf "diagnostics: %s" (pp_kinds res);
      (* Cut points are rounded to the nearest unit: at a corner Clip.line and Clip.ring
         may round differently. Bound: a unit per crossing times the rectangle side. *)
      if abs (got - expected) > 4 * (r.xmax - r.xmin) * (res.stats.crossings + 1)
      then
        QCheck.Test.fail_reportf
          "sea area2 %d, expected %d (rectangle %d - land %d)" got expected
          (rect_area2 r) clipped;
      (* Sea and land partition the rectangle exactly. *)
      let land_r = CL.sea r (Array.map reverse ways) in
      if got + CL.area2 land_r.sea <> rect_area2 r then
        QCheck.Test.fail_reportf "sea %d + land %d <> %d" got
          (CL.area2 land_r.sea) (rect_area2 r);
      (* The split keeps the area within the rounding of the cut points. *)
      let cell = 7_000 + (abs got mod 33_000) in
      let cells = CL.split ~cell res.sea in
      check_grid ~r ~cells:[ 3_001; 7_000; 30_000 ] ~kinds_:[] "random land"
        ways;
      let total = List.fold_left (fun s (_, mp) -> s + CL.area2 mp) 0 cells in
      let vertices =
        List.fold_left
          (fun s (_, mp) -> s + C.length mp.Geom.Multi_polygon.coords)
          0 cells
      in
      (* A cut point moves by about a unit at most: a doubled area of at most twice the
         cell's side per vertex. *)
      if abs (total - got) > 2 * cell * vertices then
        QCheck.Test.fail_reportf "split area2 %d, unsplit %d" total got;
      true)

(* Several disjoint lands on a grid (some crossing the rectangle, some islands, some
   outside), some with a lake (a clockwise coastline ring) inside. *)
let cut_ring st ~node0 ~id0 pts =
  let pts = Array.of_list pts in
  let n = Array.length pts in
  let k = Gen.int_in st 1 (min n 6) in
  let cuts =
    Array.of_list
      (List.sort_uniq compare (List.init k (fun _ -> Random.State.int st n)))
  in
  let nc = Array.length cuts in
  Array.init nc (fun c ->
      let a = cuts.(c)
      and b = if c + 1 = nc then cuts.(0) + n else cuts.(c + 1) in
      let vs = List.init (b - a + 1) (fun i -> pts.((a + i) mod n)) in
      {
        CL.id = id0 + c;
        first_node = node0 + (a mod n);
        last_node = node0 + (b mod n);
        coords = C.of_list vs;
      })

let random_lands =
  let gen st =
    let size = 100_000 in
    let r = { Clip.xmin = 0; ymin = 0; xmax = size; ymax = size } in
    let rings = ref [] in
    for i = 0 to 3 do
      for j = 0 to 3 do
        if Random.State.int st 3 > 0 then begin
          let cx = -15_000 + (i * 43_000) and cy = -15_000 + (j * 43_000) in
          let rmax = Gen.int_in st 6_000 21_000 in
          let rmin = rmax / 2 in
          let pts = Gen.star st ~cx ~cy ~rmin ~rmax ~n:(Gen.int_in st 8 60) in
          rings := (true, pts) :: !rings;
          if Random.State.bool st then
            rings :=
              ( false,
                List.rev
                  (Gen.star st ~cx ~cy ~rmin:(rmin / 4) ~rmax:(rmin / 2)
                     ~n:(Gen.int_in st 8 30)) )
              :: !rings
        end
      done
    done;
    let rings = List.rev !rings in
    let ways =
      List.mapi
        (fun k (_, pts) -> cut_ring st ~node0:(k * 1000) ~id0:(k * 1000) pts)
        rings
      |> Array.concat
    in
    (* Shuffle: input order must not matter. *)
    for i = Array.length ways - 1 downto 1 do
      let j = Random.State.int st (i + 1) in
      let t = ways.(i) in
      ways.(i) <- ways.(j);
      ways.(j) <- t
    done;
    (r, rings, ways)
  in
  let print (_, rings, ways) =
    Printf.sprintf "%d rings, %d ways: %s" (List.length rings)
      (Array.length ways)
      (String.concat " | "
         (List.map
            (fun (_, pts) ->
              String.concat " "
                (List.map (fun (x, y) -> Printf.sprintf "%d,%d" x y) pts))
            rings))
  in
  QCheck.Test.make ~name:"coastline: random lands and lakes" ~count:300
    (QCheck.make ~print gen) (fun (r, rings, ways) ->
      let res = CL.sea r ways in
      let clipped pts =
        let b = Geom.Builder.create () in
        if Clip.ring r (C.of_list pts) b then
          P.signed_area2 (Geom.Multi_line.part (Geom.Builder.multi_line b) 0)
        else 0
      in
      (* Land rings are CCW (positive), lakes CW (negative). *)
      let expected =
        rect_area2 r
        - List.fold_left (fun s (_, pts) -> s + clipped pts) 0 rings
      in
      let got = CL.area2 res.sea in
      if res.diagnostics <> [] then
        QCheck.Test.fail_reportf "diagnostics: %s" (pp_kinds res);
      if got <> expected then
        QCheck.Test.fail_reportf "sea area2 %d, expected %d" got expected;
      check_grid ~r ~cells:[ 3_001; 9_000; 40_000 ] ~kinds_:[] "random lands"
        ways;
      let land_r = CL.sea r (Array.map reverse ways) in
      if got + CL.area2 land_r.sea <> rect_area2 r then
        QCheck.Test.fail_reportf "sea %d + land %d <> %d" got
          (CL.area2 land_r.sea) (rect_area2 r);
      true)

let antimeridian_case =
  QCheck.Test.make ~name:"coastline: antimeridian split and fill conflict"
    ~count:1 QCheck.unit (fun () ->
      let world =
        {
          Clip.xmin = -1_800_000_000;
          ymin = -900_000_000;
          xmax = 1_800_000_000;
          ymax = 900_000_000;
        }
      in
      (* CCW island straddling ±180° (179°E -> 179°W -> 179°E, lat 0..10°N):
         2° wide × 10° tall = 200e14 sq units (doubled: 4e16). *)
      let island =
        {
          CL.id = 1;
          first_node = 10;
          last_node = 10;
          coords =
            C.of_list
              [
                (1_790_000_000, 0);
                (-1_790_000_000, 0);
                (-1_790_000_000, 100_000_000);
                (1_790_000_000, 100_000_000);
                (1_790_000_000, 0);
              ];
        }
      in
      let parts = CL.split_antimeridian island in
      if List.length parts <> 3 then
        failwith
          (Printf.sprintf "expected 3 antimeridian split parts, got %d"
             (List.length parts));
      let g = CL.sea_grid world ~cell:100_000_000 [| island |] in
      (* Must have zero dangling ends and only 2 crossed cells (east & west of ±180°),
         not a phantom horizontal band across all 36 longitude columns! *)
      if g.gstats.gdangling <> 0 then
        failwith
          (Printf.sprintf "antimeridian island had %d dangling ends"
             g.gstats.gdangling);
      if g.gstats.cells > 8 then
        failwith
          (Printf.sprintf
             "antimeridian island touched %d cells (phantom cross-world edge!)"
             g.gstats.cells);
      let l = CL.sea_grid world ~cell:100_000_000 [| reverse island |] in
      let expected_island2 = 2 * 20_000_000 * 100_000_000 in
      if grid_area l <> expected_island2 then
        failwith
          (Printf.sprintf "antimeridian island land area2 = %d, expected %d"
             (grid_area l) expected_island2);
      true)

let () =
  let tests =
    [ cases; errors; split_fixed; antimeridian_case; random_land; random_lands ]
  in
  let rand =
    match Sys.getenv_opt "GEOM_SEED" with
    | Some s -> Random.State.make [| int_of_string s |]
    | None -> Random.State.make_self_init ()
  in
  let r = QCheck_base_runner.run_tests ~verbose:true ~rand tests in
  Printf.printf
    "random land: sea area exactly rectangle - Clip.ring(land) in %d of %d \
     cases (worst difference %d doubled units)\n"
    !exact !runs !worst;
  Printf.printf
    "  %d crossing the rectangle (at most %d crossings), %d all water around, \
     %d all land around\n"
    backgrounds.(0) !max_crossings backgrounds.(1) backgrounds.(2);
  exit r
