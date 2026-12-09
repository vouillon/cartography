(* Map chunk format v3, phase 2: the tiers on the grid of their quantum (Tiers.snap,
   Tiers.transform ~grid). Fixed cases of the ring cleanup, then QCheck random polygons with
   holes and random lines, in 1e-7 degree around Luxembourg, a few quanta to a few hundred
   across, snapped at 0.1, 1 and 10 m:
   - every vertex is the grid point (round (x / q), round (y / q)) of a vertex of its
     part, in order (so a point shared by two features before is shared after: snapping is
     a function of the point);
   - no degenerate part: rings of 3 vertices or more, no repeated vertex, no spike, area
     not zero; lines of 2 vertices or more, no repeated vertex;
   - where the snapped polygon is valid (simple rings, holes inside the outer ring and
     apart), its triangles (Build.triangles, as the chunk builder) are wound
     counter-clockwise, none of zero area, and their area is the polygon's exactly;
   - shattered on small cells of the grid: pieces on the grid whose rings have 3 vertices
     or more, no repeated vertex and an area (spikes allowed: Clip's bridges along the
     cell's border), their area the polygon's up to the rounding of the cut points.
   Then polygons that snapping makes invalid, given the fallback triangulation
   (Tiers.transform_full; see test_fallback below).
   The extracts are checked in test_chunks (format-v3 maps). *)

module Tiers = Osm_render.Tiers
module Build = Osm_render.Build
module Style = Osm_render.Style
module Map_pack = Map_format.Map_pack
module Mercator = Map_format.Mercator
module Geom = Spatial_geom.Geom
module P = Spatial_geom.Predicates
module Gen = Geom_gen

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

let cls_named n = Option.get (Array.find_index (fun (c : Style.style_class) -> c.name = n) Style.classes)
let wood = cls_named "wood"
let track = cls_named "track"
let lon0 = 61_000_000
let lat0 = 496_000_000

let frame =
  Build.frame_of_extent ~min_lon:(lon0 - 1_000_000) ~min_lat:(lat0 - 1_000_000) ~max_lon:(lon0 + 1_000_000)
    ~max_lat:(lat0 + 1_000_000)

let grid q = { Tiers.frame; quantum = q }

(* ---- The cleanup of a ring, fixed cases ---- *)

let test_clean_ring () =
  let case name pts want =
    let xs = Array.of_list (List.map fst pts) and ys = Array.of_list (List.map snd pts) in
    let got = Array.to_list (Tiers.clean_ring xs ys) in
    check ("clean_ring: " ^ name) (got = want)
      (String.concat " " (List.map string_of_int got) ^ " for " ^ String.concat " " (List.map string_of_int want))
  in
  let a = (0, 0) and b = (10, 0) and c = (10, 10) and d = (0, 10) in
  case "simple" [ a; b; c; d ] [ 0; 1; 2; 3 ];
  case "repeated" [ a; a; b; b; b; c; d; d ] [ 0; 2; 5; 6 ];
  case "repeated across the closing" [ a; b; c; d; a; a ] [ 0; 1; 2; 3 ];
  case "spike" [ a; b; (20, 0); b; c; d ] [ 0; 1; 4; 5 ];
  case "nested spikes" [ a; b; (20, 0); (30, 0); (20, 0); b; c; d ] [ 0; 1; 6; 7 ];
  case "spike tip last" [ a; b; c; d; (-5, 5); d ] [ 0; 1; 2; 3 ];
  case "spike tip first" [ (-5, -5); a; b; c; d; a ] [ 1; 2; 3; 4 ];
  case "all equal" [ a; a; a ] [ 0 ];
  case "there and back" [ a; b; a ] [ 0 ];
  case "two points" [ a; b ] [ 0; 1 ]

(* ---- Random shapes ---- *)

type case = { q : float; rings : (int * int) list list; line : (int * int) list }

let int_in = Gen.int_in

let gen st =
  let q = [| 0.1; 1.; 10. |].(Random.State.int st 3) in
  (* 1e-7 degree of longitude is 1.11 cm of Mercator x; of latitude, 1.73 cm of y here. *)
  let unit = q /. 0.0111 in
  let size = max 20 (int_of_float (unit *. float (int_in st 2 120))) in
  let rings = Gen.simple_polygon st ~size ~max_holes:3 in
  let rings = List.map (List.map (fun (x, y) -> (lon0 + x, lat0 + y))) rings in
  let line = Gen.walk st ~n:(int_in st 2 30) ~step:(max 1 (int_of_float (unit *. 2.))) ~x0:lon0 ~y0:lat0 in
  { q; rings; line }

let print c =
  Printf.sprintf "q %g, rings %s, line %s" c.q
    (String.concat " | " (List.map (fun r -> String.concat " " (List.map (fun (x, y) -> Printf.sprintf "%d,%d" x y) r)) c.rings))
    (String.concat " " (List.map (fun (x, y) -> Printf.sprintf "%d,%d" x y) c.line))

let shape_of_rings rings : Tiers.shape =
  let pts = List.concat rings in
  let parts = Array.make (List.length rings + 1) 0 in
  List.iteri (fun k r -> parts.(k + 1) <- parts.(k) + List.length r) rings;
  (true, Array.of_list (List.map fst pts), Array.of_list (List.map snd pts), parts, [| 0; List.length rings |])

let shape_of_line line : Tiers.shape =
  (false, Array.of_list (List.map fst line), Array.of_list (List.map snd line), [| 0; List.length line |], [| 0 |])

(* The parts of a shape, as arrays of points. *)
let parts_of ((_, xs, ys, parts, _) : Tiers.shape) =
  List.init (Array.length parts - 1) (fun k ->
      Array.init (parts.(k + 1) - parts.(k)) (fun i -> (xs.(parts.(k) + i), ys.(parts.(k) + i))))

(* [sub] is a subsequence of [a]. *)
let subsequence sub a =
  let j = ref 0 in
  Array.iter (fun p -> if !j < Array.length sub && sub.(!j) = p then incr j) a;
  !j = Array.length sub

(* The grid point of a source point, computed again from the projection. *)
let grid_point q (lon, lat) =
  ( Float.to_int (Float.round ((Mercator.x_of_lon (float lon *. 1e-7) -. frame.origin_x) /. q)),
    Float.to_int (Float.round ((Mercator.y_of_lat (float lat *. 1e-7) -. frame.origin_y) /. q)) )

(* [~spikes:false]: spikes allowed (the zero-width bridges of a shattered piece along its
   cell's border, Spatial_geom.Clip). *)
let degenerate ?(spikes = true) ~ring (p : (int * int) array) =
  let n = Array.length p in
  if ring then
    n < 3
    || Tiers.ring_area2 (Array.map fst p) (Array.map snd p) 0 n = 0
    || List.exists
         (fun i -> p.(i) = p.((i + 1) mod n) || (spikes && p.((i + n - 1) mod n) = p.((i + 1) mod n)))
         (List.init n Fun.id)
  else n < 2 || List.exists (fun i -> p.(i) = p.(i + 1)) (List.init (n - 1) Fun.id)

let coords p = Geom.Coords.of_arrays (Array.map fst p) (Array.map snd p)

(* A polygon (outer ring first) is valid: simple rings, every hole strictly inside the
   outer ring, no two rings meeting. *)
let valid (rings : (int * int) array list) =
  let edges r = List.init (Array.length r) (fun i -> (r.(i), r.((i + 1) mod Array.length r))) in
  let meet r s =
    List.exists
      (fun ((ax, ay), (bx, by)) ->
        List.exists (fun ((cx, cy), (dx, dy)) -> P.segments_intersect ax ay bx by cx cy dx dy) (edges s))
      (edges r)
  in
  match rings with
  | [] -> false
  | outer :: holes ->
      List.for_all (fun r -> P.ring_self_intersects (coords r) = Some false) rings
      && List.for_all
           (fun h -> Array.for_all (fun (x, y) -> P.point_in_ring (coords outer) x y = P.Inside) h)
           holes
      && List.for_all (fun h -> not (meet outer h)) holes
      && List.for_all (fun (i, h) -> List.for_all (fun (j, h') -> j <= i || not (meet h h')) (List.mapi (fun j h -> (j, h)) holes))
           (List.mapi (fun i h -> (i, h)) holes)

let stats = ref (0, 0, 0)

let check_case c =
  let g = grid c.q and st = Tiers.new_snap_stats () in
  let ok = ref true in
  let fail fmt = Printf.ksprintf (fun s -> if !ok then Printf.printf "     %s\n" s; ok := false) fmt in
  (* Every snapped part: on the grid, a subsequence of a source part's grid points, and
     not degenerate. *)
  let check_parts ~ring source snapped =
    let images = List.map (Array.map (grid_point c.q)) (parts_of source) in
    List.iter
      (fun p ->
        if not (List.exists (subsequence p) images) then fail "a part is not the grid points of a source part";
        if degenerate ~ring p then fail "degenerate part")
      (parts_of snapped)
  in
  let poly = shape_of_rings c.rings in
  (match Tiers.snap g st ~cls:wood poly with
  | None -> ()
  | Some snapped ->
      check_parts ~ring:true poly snapped;
      let a, b, cc = !stats in
      let rings = parts_of snapped in
      if valid rings then begin
        let _, xs, ys, parts, polygons = snapped in
        let t = Array.of_list (Build.triangles (Array.to_list xs) (Array.to_list ys) (Array.to_list parts) (Array.to_list polygons)) in
        let area = ref 0 and bad = ref 0 in
        for i = 0 to (Array.length t / 3) - 1 do
          let x k = xs.(t.((3 * i) + k)) and y k = ys.(t.((3 * i) + k)) in
          let o = ((x 1 - x 0) * (y 2 - y 0)) - ((x 2 - x 0) * (y 1 - y 0)) in
          if o <= 0 then incr bad;
          area := !area + o
        done;
        let want =
          List.fold_left ( + ) 0
            (List.mapi
               (fun k r ->
                 let a = abs (Tiers.ring_area2 (Array.map fst r) (Array.map snd r) 0 (Array.length r)) in
                 if k = 0 then a else -a)
               rings)
        in
        if !bad > 0 then fail "%d triangles clockwise or of zero area" !bad;
        if !area <> want then fail "triangles' area %d, polygon's %d" !area want;
        stats := (a + 1, b, cc)
      end
      else stats := (a, b + 1, cc);
      (* Shattered on cells of 4 to 40 quanta (a tier whose grid is that size). *)
      let cells = 4 + (Hashtbl.hash c.rings mod 37) in
      let tier = { Tiers.defaults.(3) with grid_px = float cells *. c.q /. Tiers.pixel_m 16. } in
      let pieces, cut = Tiers.transform ~grid:(g, Tiers.new_snap_stats ()) tier ~cls:wood poly in
      if cut then begin
        let a, b, cc = !stats in
        stats := (a, b, cc + 1);
        let area s =
          let _, xs, ys, parts, polygons = s in
          let t = ref 0 and len = ref 0. in
          for p = 0 to Array.length polygons - 2 do
            for k = polygons.(p) to polygons.(p + 1) - 1 do
              let n = parts.(k + 1) - parts.(k) in
              let a = abs (Tiers.ring_area2 xs ys parts.(k) n) in
              t := !t + if k = polygons.(p) then a else -a;
              for i = 0 to n - 1 do
                let j = parts.(k) + ((i + 1) mod n) and i = parts.(k) + i in
                len := !len +. Float.hypot (float (xs.(j) - xs.(i))) (float (ys.(j) - ys.(i)))
              done
            done
          done;
          (!t, !len)
        in
        List.iter (fun p -> List.iter (fun r -> if degenerate ~spikes:false ~ring:true r then fail "degenerate piece ring") (parts_of p)) pieces;
        let whole, _ = area snapped in
        let total = List.fold_left (fun a p -> a + fst (area p)) 0 pieces in
        let len = List.fold_left (fun a p -> a +. snd (area p)) 0. pieces in
        (* Each cut point is within half a unit of the true crossing: twice the area moves
           by at most the pieces' boundary length. *)
        if float (abs (total - whole)) > len then fail "pieces' area %d, polygon's %d (boundary %.0f)" total whole len
      end);
  let line = shape_of_line c.line in
  (match Tiers.snap g st ~cls:track line with None -> () | Some snapped -> check_parts ~ring:false line snapped);
  !ok

let test_random () =
  let t = QCheck.Test.make ~name:"grid: snapped shapes" ~count:3000 (QCheck.make ~print gen) check_case in
  let code = QCheck_base_runner.run_tests ~verbose:false ~rand:(Random.State.make [| 7 |]) [ t ] in
  let valid, invalid, cut = !stats in
  Printf.printf "     %d polygons valid on the grid (triangles checked), %d not, %d shattered\n" valid invalid cut;
  check "grid: snapped shapes on the grid, not degenerate, triangles exact where valid, pieces conserve area" (code = 0) "";
  check "grid: enough valid, invalid and shattered cases" (valid > 1000 && invalid > 20 && cut > 300)
    (Printf.sprintf "%d %d %d" valid invalid cut)

(* ---- The fallback for polygons that snapping makes invalid ---- *)

(* Small polygons, 3 to 12 quanta across, so that snapping often makes them cross or
   touch themselves: stars with holes, and stars of 20 to 80 deep spikes; valid before
   snapping (stars around their centre, holes inside). For each, whole (a tier whose cells are large) and shattered on cells of 2 to
   9 quanta, the rows that carry fallback triangles (Tiers.transform_full) are checked:
   - every index in range, no triangle of zero area on the grid;
   - whole: the triangles are a triangulation's, moved: their signed areas add up to the
     snapped rings' areas exactly (each ring counted with the orientation the
     triangulation before snapping gives it); their total area, signed and absolute,
     differs from the polygon's before snapping (projected, in grid units) by no more
     than moving each vertex by half a quantum on each axis allows (the polygon's
     perimeter, or each triangle's, times sqrt 2 / 2, and the squares);
   - shattered: the pieces' signed areas add up to the polygon's before snapping within
     that bound plus the cut points' rounding (the pieces' boundary length). *)

type fcase = { fq : float; frings : (int * int) list list; fcells : int }

let fgen st =
  let fq = [| 0.1; 1.; 10. |].(Random.State.int st 3) in
  let unit = fq /. 0.0111 in
  let size = max 20 (int_of_float (unit *. float (int_in st 3 12))) in
  (* Deep spikes, many vertices: snapping makes edges cross, not only touch. *)
  let rings =
    if Random.State.bool st then Gen.simple_polygon st ~size ~max_holes:2
    else [ Gen.star st ~cx:0 ~cy:0 ~rmin:(size / 5) ~rmax:size ~n:(int_in st 20 80) ]
  in
  { fq; frings = List.map (List.map (fun (x, y) -> (lon0 + x, lat0 + y))) rings; fcells = int_in st 2 9 }

let fprint c =
  Printf.sprintf "q %g, cells %d, rings %s" c.fq c.fcells
    (String.concat " | " (List.map (fun r -> String.concat " " (List.map (fun (x, y) -> Printf.sprintf "%d,%d" x y) r)) c.frings))

let fstats = ref (0, 0, 0, 0)

(* Projected position before snapping, in grid units (floats). *)
let proj q (lon, lat) =
  ( (Mercator.x_of_lon (float lon *. 1e-7) -. frame.origin_x) /. q,
    (Mercator.y_of_lat (float lat *. 1e-7) -. frame.origin_y) /. q )

let r_half = Float.sqrt 2. /. 2.

let check_fallback c =
  let g = grid c.fq in
  let ok = ref true in
  let fail fmt = Printf.ksprintf (fun s -> if !ok then Printf.printf "     %s\n" s; ok := false) fmt in
  let poly = shape_of_rings c.frings in
  let src_rings = List.map Array.of_list c.frings in
  let a2 xs ys a n =
    let s = ref 0. in
    for i = 0 to n - 1 do
      let j = if i = n - 1 then 0 else i + 1 in
      s := !s +. ((xs.(a + i) *. ys.(a + j)) -. (xs.(a + j) *. ys.(a + i)))
    done;
    !s
  in
  (* The polygon before snapping, projected: area, perimeter, vertices. *)
  let pr = List.map (Array.map (proj c.fq)) src_rings in
  let area_u =
    List.fold_left ( +. ) 0.
      (List.mapi (fun k r -> let a = Float.abs (a2 (Array.map fst r) (Array.map snd r) 0 (Array.length r)) /. 2. in if k = 0 then a else -.a) pr)
  in
  let perim_u, nv_u =
    List.fold_left
      (fun (p, n) r ->
        let m = Array.length r in
        let l = ref 0. in
        for i = 0 to m - 1 do
          let (x0, y0), (x1, y1) = (r.(i), r.((i + 1) mod m)) in
          l := !l +. Float.hypot (x1 -. x0) (y1 -. y0)
        done;
        (p +. !l, n + m))
      (0., 0) pr
  in
  let vertex_bound = (r_half *. perim_u) +. (float nv_u *. r_half *. r_half /. 2.) +. (1e-6 *. area_u) +. 1e-6 in
  let signed_area2 xs ys tris =
    let s = ref 0 in
    for t = 0 to (Array.length tris / 3) - 1 do
      let a = tris.(3 * t) and b = tris.((3 * t) + 1) and d = tris.((3 * t) + 2) in
      let o = ((xs.(b) - xs.(a)) * (ys.(d) - ys.(a))) - ((xs.(d) - xs.(a)) * (ys.(b) - ys.(a))) in
      s := !s + o
    done;
    !s
  in
  let check_row ((_, xs, ys, _, _) : Tiers.shape) tris =
    let n = Array.length xs in
    if Array.length tris mod 3 <> 0 then fail "triangle indices not a multiple of 3";
    Array.iter (fun i -> if i < 0 || i >= n then fail "index %d out of range (%d points)" i n) tris;
    for t = 0 to (Array.length tris / 3) - 1 do
      let a = tris.(3 * t) and b = tris.((3 * t) + 1) and d = tris.((3 * t) + 2) in
      if a >= 0 && a < n && b >= 0 && b < n && d >= 0 && d < n then
        if ((xs.(b) - xs.(a)) * (ys.(d) - ys.(a))) - ((xs.(d) - xs.(a)) * (ys.(b) - ys.(a))) = 0 then
          fail "a triangle of zero area"
    done
  in
  let st = Tiers.new_snap_stats () in
  (match Tiers.snap_full g st ~cls:wood poly with
  | None -> ()
  | Some sn when not (Array.exists Fun.id sn.flagged) -> ()
  | Some sn ->
      (* Whole: a tier whose cells hold the polygon. *)
      let tier = { Tiers.defaults.(3) with grid_px = 1e6 } in
      let rows, cut = Tiers.transform_full ~grid:(g, Tiers.new_snap_stats ()) tier ~cls:wood poly in
      if cut then fail "shattered on large cells";
      let w, sh, p, f = !fstats in
      fstats := (w + 1, sh, p, f);
      List.iter
        (fun (((_, xs, ys, parts, _) as row : Tiers.shape), tris) ->
          if tris <> [||] then begin
            let w, sh, p, f = !fstats in
            fstats := (w, sh, p, f + 1);
            check_row row tris;
            (* Each ring with the orientation the triangulation before snapping gives it. *)
            let want =
              List.fold_left ( + ) 0
                (List.init (Array.length parts - 1) (fun k ->
                     let a = parts.(k) and m = parts.(k + 1) - parts.(k) in
                     let src = Tiers.ring_area2 sn.src_x sn.src_y a m in
                     let role = if k = 0 then 1 else -1 in
                     role * compare src 0 * Tiers.ring_area2 xs ys a m))
            in
            let got = signed_area2 xs ys tris in
            if got <> want then fail "triangles' signed area %d, rings' %d" got want;
            if Float.abs ((float got /. 2.) -. area_u) > vertex_bound then
              fail "signed area %.2f, before snapping %.2f (bound %.2f)" (float got /. 2.) area_u vertex_bound;
            (* Absolute: each triangle, before snapping, moved. *)
            let abs_area = ref 0. and tri_bound = ref 0. in
            let ux = Array.map2 (fun x y -> fst (proj c.fq (x, y))) sn.src_x sn.src_y
            and uy = Array.map2 (fun x y -> snd (proj c.fq (x, y))) sn.src_x sn.src_y in
            for t = 0 to (Array.length tris / 3) - 1 do
              let a = tris.(3 * t) and b = tris.((3 * t) + 1) and d = tris.((3 * t) + 2) in
              let o = ((xs.(b) - xs.(a)) * (ys.(d) - ys.(a))) - ((xs.(d) - xs.(a)) * (ys.(b) - ys.(a))) in
              abs_area := !abs_area +. (Float.abs (float o) /. 2.);
              let l i j = Float.hypot (ux.(j) -. ux.(i)) (uy.(j) -. uy.(i)) in
              tri_bound := !tri_bound +. (r_half *. (l a b +. l b d +. l d a)) +. (2. *. r_half *. r_half)
            done;
            if Float.abs (!abs_area -. area_u) > !tri_bound +. (1e-6 *. area_u) +. 1e-6 then
              fail "absolute area %.2f, before snapping %.2f (bound %.2f)" !abs_area area_u !tri_bound
          end)
        rows;
      (* Shattered on small cells. *)
      let tier = { Tiers.defaults.(3) with grid_px = float c.fcells *. c.fq /. Tiers.pixel_m 16. } in
      let rows, cut = Tiers.transform_full ~grid:(g, Tiers.new_snap_stats ()) tier ~cls:wood poly in
      if cut then begin
        let w, sh, p, f = !fstats in
        fstats := (w, sh + 1, p, f);
        let total = ref 0 and len = ref 0. in
        List.iter
          (fun (((_, xs, ys, parts, polygons) as row : Tiers.shape), tris) ->
            for k = 0 to Array.length parts - 2 do
              let m = parts.(k + 1) - parts.(k) in
              for i = 0 to m - 1 do
                let i' = parts.(k) + ((i + 1) mod m) and i = parts.(k) + i in
                len := !len +. Float.hypot (float (xs.(i') - xs.(i))) (float (ys.(i') - ys.(i)))
              done
            done;
            if tris <> [||] then begin
              let w, sh, p, f = !fstats in
              fstats := (w, sh, p + 1, f);
              check_row row tris;
              total := !total + signed_area2 xs ys tris
            end
            else begin
              let t = Array.of_list (Build.triangles (Array.to_list xs) (Array.to_list ys) (Array.to_list parts) (Array.to_list polygons)) in
              total := !total + signed_area2 xs ys t
            end)
          rows;
        if Float.abs ((float !total /. 2.) -. area_u) > vertex_bound +. !len then
          fail "pieces' area %.2f, before snapping %.2f (bound %.2f + %.2f)" (float !total /. 2.) area_u vertex_bound !len
      end);
  !ok

let test_fallback () =
  let t = QCheck.Test.make ~name:"grid: fallback" ~count:3000 (QCheck.make ~print:fprint fgen) check_fallback in
  let code = QCheck_base_runner.run_tests ~verbose:false ~rand:(Random.State.make [| 11 |]) [ t ] in
  let flagged, shattered, pieces, whole = !fstats in
  Printf.printf "     %d polygons made invalid by snapping, %d whole with fallback triangles; %d shattered, %d pieces with fallback triangles\n"
    flagged whole shattered pieces;
  check "grid: fallback triangles in range, none of zero area, a triangulation moved, area within the snapping's bound" (code = 0) "";
  check "grid: enough fallback cases, whole and in pieces" (whole > 100 && pieces > 50)
    (Printf.sprintf "%d whole, %d pieces" whole pieces)

(* ---- Shattering on square cells, and features kept whole ---- *)

(* The polygons of the fallback's generator (spiky stars and stars with holes, 3 to 12
   quanta across, many made invalid by snapping), whole (a tier whose cells hold them) and
   on cells of 2 to 9 quanta (Tiers.transform_full):
   - the cells are square, of side Tiers.grid_cell (grid_m / q: the tier's grid_px at its
     detail zoom, whatever the frame's latitude), with a corner at
     Tiers.grid_cell_origin (the grid point nearest the Mercator origin): every piece lies
     in one cell, and a shattered feature spans two cells or more;
   - the rows are never covered worse than the whole feature: the sum over the rows of
     their triangles' error (the fallback's, or earcut on the grid points, as the chunk
     builder takes them; twice |signed area - polygon area| plus twice the area of the
     clockwise triangles, computed here independently) is at most the whole feature's;
     a feature whose pieces would be worse comes back whole (counted: it must happen). *)

let row_error ((_, xs, ys, parts, polygons) : Tiers.shape) fallback =
  let tris =
    if fallback <> [||] then fallback
    else Array.of_list (Build.triangles (Array.to_list xs) (Array.to_list ys) (Array.to_list parts) (Array.to_list polygons))
  in
  let want = ref 0 in
  for p = 0 to Array.length polygons - 2 do
    for k = polygons.(p) to polygons.(p + 1) - 1 do
      (* Shoelace, all terms (not Tiers.ring_area2). *)
      let a = parts.(k) and m = parts.(k + 1) - parts.(k) in
      let s = ref 0 in
      for i = 0 to m - 1 do
        let j = a + ((i + 1) mod m) and i = a + i in
        s := !s + ((xs.(i) * ys.(j)) - (xs.(j) * ys.(i)))
      done;
      want := !want + if k = polygons.(p) then abs !s else -abs !s
    done
  done;
  let got = ref 0 and cw = ref 0 in
  for t = 0 to (Array.length tris / 3) - 1 do
    let a = tris.(3 * t) and b = tris.((3 * t) + 1) and d = tris.((3 * t) + 2) in
    let o = ((xs.(b) - xs.(a)) * (ys.(d) - ys.(a))) - ((xs.(d) - xs.(a)) * (ys.(b) - ys.(a))) in
    got := !got + o;
    if o < 0 then cw := !cw - o
  done;
  abs (!got - !want) + (2 * !cw)

let pstats = ref (0, 0, 0, 0)

let check_pieces c =
  let g = grid c.fq in
  let ok = ref true in
  let fail fmt = Printf.ksprintf (fun s -> if !ok then Printf.printf "     %s\n" s; ok := false) fmt in
  let poly = shape_of_rings c.frings in
  let whole_tier = { Tiers.defaults.(3) with grid_px = 1e6 } in
  let wrows, wcut = Tiers.transform_full ~grid:(g, Tiers.new_snap_stats ()) whole_tier ~cls:wood poly in
  if wcut then fail "shattered on large cells";
  let tier = { Tiers.defaults.(3) with grid_px = float c.fcells *. c.fq /. Tiers.pixel_m 16. } in
  let side = Tiers.grid_cell g tier and cx, cy = Tiers.grid_cell_origin g in
  let expected = Float.round (Tiers.grid_m tier /. c.fq) in
  if float side <> expected then fail "cell side %d, expected %.0f" side expected;
  let st = Tiers.new_snap_stats () in
  let rows, cut = Tiers.transform_full ~grid:(g, st) tier ~cls:wood poly in
  let fd a = if a >= 0 then a / side else -((-a + side - 1) / side) in
  let cells ((_, xs, ys, _, _) : Tiers.shape) =
    let x0 = Array.fold_left min max_int xs and x1 = Array.fold_left max min_int xs in
    let y0 = Array.fold_left min max_int ys and y1 = Array.fold_left max min_int ys in
    (* Cell i holds [cx + i side, cx + (i + 1) side]: a point on a side is in both. *)
    let i0 = fd (x0 - cx) and i1 = fd (x1 - cx - 1) and j0 = fd (y0 - cy) and j1 = fd (y1 - cy - 1) in
    (max 0 (i1 - i0) + 1) * (max 0 (j1 - j0) + 1)
  in
  (* As Tiers decides to shatter: the cells of the box's corners differ. *)
  let spans_cells ((_, xs, ys, _, _) : Tiers.shape) =
    let x0 = Array.fold_left min max_int xs and x1 = Array.fold_left max min_int xs in
    let y0 = Array.fold_left min max_int ys and y1 = Array.fold_left max min_int ys in
    fd (x0 - cx) <> fd (x1 - cx) || fd (y0 - cy) <> fd (y1 - cy)
  in
  let a, b, k, w = !pstats in
  (match wrows with
  | [ (whole, wt) ] ->
      let spans = spans_cells whole in
      if cut then begin
        List.iter (fun (r, _) -> if cells r <> 1 then fail "a piece over %d cells" (cells r)) rows;
        if not spans then fail "shattered, but in one cell"
      end
      else if spans && Array.fold_left ( + ) 0 st.kept_whole = 0 then fail "over two cells or more, not shattered";
      let e_whole = row_error whole wt in
      let e_rows = List.fold_left (fun e (r, t) -> e + row_error r t) 0 rows in
      if e_rows > e_whole then fail "rows' error %d, whole feature's %d" e_rows e_whole;
      pstats := (a + 1, (b + if cut then 1 else 0), (k + if (not cut) && spans then 1 else 0), (w + if e_whole > 0 then 1 else 0))
  | [] -> if rows <> [] then fail "dropped whole, not in pieces"
  | _ -> fail "%d rows on large cells" (List.length wrows));
  !ok

let test_pieces () =
  let t = QCheck.Test.make ~name:"grid: square cells, pieces" ~count:3000 (QCheck.make ~print:fprint fgen) check_pieces in
  let code = QCheck_base_runner.run_tests ~verbose:false ~rand:(Random.State.make [| 13 |]) [ t ] in
  let n, cut, kept, inexact = !pstats in
  Printf.printf "     %d polygons, %d shattered, %d kept whole (pieces covered worse), %d not covered exactly whole\n" n cut kept
    inexact;
  check "grid: square cells aligned on the grid; pieces never covered worse than the whole feature" (code = 0) "";
  check "grid: enough shattered and kept-whole cases" (cut > 1000 && kept > 0) (Printf.sprintf "%d shattered, %d kept" cut kept)

(* ---- The cells at every latitude ---- *)

(* Format v3's shattering cells for frames centred at latitudes 0 to 80 degrees, on each
   default tier with its quantum (Chunk_build.v3_quantum):
   - the side is the same for every frame: round (grid_m / q), grid_m Mercator metres to
     half a quantum, so grid_px screen pixels at the tier's detail zoom (the cells in
     1e-7 degree are 1 / cos lat times taller than wide on the screen);
   - the corner is the grid point nearest the Mercator origin (within half a quantum);
   - at 70 degrees, a square of 3 x 3 cells' extent, offset by half a cell, is cut into
     16 pieces on the grid (4 x 4 cells), the 4 inner ones whole cells: square on the
     grid, so on the screen. *)
let test_cells_by_latitude () =
  let frame_at lat =
    let lat = int_of_float (lat *. 1e7) in
    Build.frame_of_extent ~min_lon:(lon0 - 1_000_000) ~min_lat:(lat - 1_000_000) ~max_lon:(lon0 + 1_000_000) ~max_lat:(lat + 1_000_000)
  in
  let lats = [ 0.; 49.6; 65.; 70.; 80. ] in
  Array.iteri
    (fun k (tier : Tiers.tier) ->
      let q = Osm_render.Chunk_build.v3_quantum k in
      let sides =
        List.map
          (fun lat ->
            let f = frame_at lat in
            let g = { Tiers.frame = f; quantum = q } in
            let side = Tiers.grid_cell g tier and cx, cy = Tiers.grid_cell_origin g in
            let corner_ok =
              Float.abs ((float cx *. q) +. f.origin_x) <= q /. 2. && Float.abs ((float cy *. q) +. f.origin_y) <= q /. 2.
            in
            (side, corner_ok))
          lats
      in
      let side, _ = List.hd sides in
      let px = float side *. q *. Mercator.pixels_per_unit ~zoom:tier.detail_zoom in
      check
        (Printf.sprintf "grid: tier %d (q %g): cells of %d grid units (%.2f px at z%g) at latitudes 0 to 80, corners at the Mercator origin" k q
           side px tier.detail_zoom)
        (List.for_all (fun (s, c) -> s = side && c) sides
        && Float.abs ((float side *. q) -. Tiers.grid_m tier) <= q /. 2.
        && Float.abs (px -. tier.grid_px) <= q /. 2. *. Mercator.pixels_per_unit ~zoom:tier.detail_zoom)
        (String.concat ", " (List.map (fun (s, c) -> Printf.sprintf "%d%s" s (if c then "" else " (corner off)")) sides)))
    Tiers.defaults;
  let g = { Tiers.frame = frame_at 70.; quantum = Osm_render.Chunk_build.v3_quantum 3 } in
  let tier = Tiers.defaults.(3) in
  let side = Tiers.grid_cell g tier and cx, cy = Tiers.grid_cell_origin g in
  let x0 = cx + (side / 2) and y0 = cy + (side / 2) in
  let x1 = x0 + (3 * side) and y1 = y0 + (3 * side) in
  let ring = List.map (fun (x, y) -> (Tiers.lon_of_grid g x, Tiers.lat_of_grid g y)) [ (x0, y0); (x1, y0); (x1, y1); (x0, y1) ] in
  let rows, cut = Tiers.transform_full ~grid:(g, Tiers.new_snap_stats ()) tier ~cls:wood (shape_of_rings [ ring ]) in
  let box ((_, xs, ys, _, _) : Tiers.shape) =
    (Array.fold_left min max_int xs, Array.fold_left min max_int ys, Array.fold_left max min_int xs, Array.fold_left max min_int ys)
  in
  let inner = List.filter (fun (r, _) -> let a, b, c, d = box r in c - a = side && d - b = side) rows in
  check
    (Printf.sprintf "grid: at 70 degrees, a square 3 cells wide cut into 16 pieces, 4 of them whole cells of %d x %d grid units" side side)
    (cut && List.length rows = 16 && List.length inner = 4)
    (Printf.sprintf "cut %b, %d pieces, %d whole cells" cut (List.length rows) (List.length inner))

(* ---- A feature too big to be kept whole ---- *)

(* The guard of the keep-whole decision: a fill whose pieces are covered worse than the
   whole feature is kept whole only if it fits in a chunk (at most
   Map_chunk.max_u16_points points; a fill without outline stores one point per vertex,
   as Chunk_build.point_layout counts). Synthetic input: the generator's first polygons
   that come back whole (pieces covered worse), each given a second polygon in other cells:
   a strip whose two long sides zigzag by one grid unit at every unit (exact whole and in
   pieces: its cuts pass through its vertices). Cases on cells of 7 grid units or more
   only (the long strip is cut into fewer pieces: time).
   - with a short strip (1,000 vertices), the feature still comes back whole: the strip
     does not change the decision;
   - with a strip of 66,000 vertices (more than a chunk holds), it is shattered, every
     piece in one cell, counted as too big to keep whole, not as kept whole. *)
let test_too_big () =
  let st = Random.State.make [| 17 |] in
  let kept = ref [] and tried = ref 0 in
  let tier_of c = { Tiers.defaults.(3) with grid_px = float c.fcells *. c.fq /. Tiers.pixel_m 16. } in
  let sum = Array.fold_left ( + ) 0 in
  while List.length !kept < 2 && !tried < 20_000 do
    incr tried;
    let c = fgen st in
    if Tiers.grid_cell (grid c.fq) (tier_of c) >= 7 then
    let s = Tiers.new_snap_stats () in
    let _, cut = Tiers.transform_full ~grid:(grid c.fq, s) (tier_of c) ~cls:wood (shape_of_rings c.frings) in
    if (not cut) && sum s.kept_whole = 1 then kept := c :: !kept
  done;
  check "grid: too big to keep whole: cases kept whole found" (List.length !kept = 2)
    (Printf.sprintf "%d in %d polygons" (List.length !kept) !tried);
  List.iteri
    (fun n c ->
      let g = grid c.fq and tier = tier_of c in
      let side = Tiers.grid_cell g tier and _, cy = Tiers.grid_cell_origin g in
      let fd a = if a >= 0 then a / side else -((-a + side - 1) / side) in
      let gx = List.concat_map (List.map (fun (lon, _) -> Tiers.grid_x g lon)) c.frings
      and gy = List.concat_map (List.map (fun (_, lat) -> Tiers.grid_y g lat)) c.frings in
      let x0 = List.fold_left min max_int gx and y1 = List.fold_left max min_int gy in
      (* Two cell rows above the polygon's. *)
      let b = cy + ((fd (y1 - cy) + 2) * side) + 1 in
      let strip w =
        let bottom = List.init w (fun i -> (x0 + i, b + (i land 1))) in
        let top = List.rev (List.init w (fun i -> (x0 + i, b + 3 + (i land 1)))) in
        List.map (fun (x, y) -> (Tiers.lon_of_grid g x, Tiers.lat_of_grid g y)) (bottom @ top)
      in
      let shape w : Tiers.shape =
        let rings = c.frings @ [ strip w ] in
        let closed, xs, ys, parts, _ = shape_of_rings rings in
        (closed, xs, ys, parts, [| 0; List.length c.frings; List.length rings |])
      in
      let run w =
        let s = Tiers.new_snap_stats () in
        let rows, cut = Tiers.transform_full ~grid:(g, s) tier ~cls:wood (shape w) in
        (* The whole feature's points, on a tier whose cells hold it. *)
        let whole, _ = Tiers.transform_full ~grid:(g, Tiers.new_snap_stats ()) { tier with grid_px = 1e9 } ~cls:wood (shape w) in
        let points = match whole with [ ((_, xs, _, _, _), _) ] -> Array.length xs | _ -> -1 in
        (rows, cut, s, points)
      in
      let rows, cut, s, points = run 500 in
      check
        (Printf.sprintf "grid: too big to keep whole, case %d (q %g, cells of %d): with a strip of %d points, kept whole" n c.fq
           side points)
        ((not cut) && List.length rows = 1 && sum s.kept_whole = 1 && sum s.kept_whole_too_big = 0 && points <= Map_format.Map_chunk.max_u16_points)
        (Printf.sprintf "cut %b, %d rows, kept whole %d, too big %d" cut (List.length rows) (sum s.kept_whole) (sum s.kept_whole_too_big));
      let rows, cut, s, points = run 33_000 in
      let cx, _ = Tiers.grid_cell_origin g in
      let one_cell ((_, xs, ys, _, _) : Tiers.shape) =
        let x0 = Array.fold_left min max_int xs and x1 = Array.fold_left max min_int xs in
        let y0 = Array.fold_left min max_int ys and y1 = Array.fold_left max min_int ys in
        fd (x0 - cx) = fd (x1 - cx - 1) && fd (y0 - cy) = fd (y1 - cy - 1)
      in
      check
        (Printf.sprintf "grid: too big to keep whole, case %d: with %d points (more than %d), shattered into %d rows, each in one cell" n
           points Map_format.Map_chunk.max_u16_points (List.length rows))
        (points > Map_format.Map_chunk.max_u16_points && cut && sum s.pieces_inexact = 1 && sum s.kept_whole = 0
        && sum s.kept_whole_too_big = 1
        && List.for_all (fun (r, _) -> one_cell r) rows)
        (Printf.sprintf "cut %b, pieces inexact %d, kept whole %d, too big %d, rows over two cells %d" cut (sum s.pieces_inexact)
           (sum s.kept_whole) (sum s.kept_whole_too_big)
           (List.length (List.filter (fun (r, _) -> not (one_cell r)) rows))))
    (List.rev !kept)

let () =
  test_clean_ring ();
  test_random ();
  test_fallback ();
  test_pieces ();
  test_cells_by_latitude ();
  test_too_big ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
