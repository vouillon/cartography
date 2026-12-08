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

let () =
  test_clean_ring ();
  test_random ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
