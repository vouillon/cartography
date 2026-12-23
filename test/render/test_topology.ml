(* Fill polygons kept valid by the tiers (Topology, Tiers.transform):
   - merging rings that share edges (Topology.merge_shared_edges): fixed cases, then
     random sets of unit cells as holes (and notches of the outer ring): the area is kept
     exactly, every ring is wound as assembly winds them, no edge is in two rings, and
     rings meet (each other or themselves) only at common vertices (point contacts, left);
   - repairing simplified polygons (Topology.repair): random valid polygons (noisy
     stars with holes, holes a unit from the outer ring or from each other) and
     adversarial ones (spirals, combs, nested rings of holes), simplified ring by ring
     with Douglas-Peucker at random tolerances: the result is valid (checked here by brute
     force, every pair of segments), every vertex kept is a vertex of the source in order
     and includes those Douglas-Peucker kept, every vertex dropped is within the
     tolerance of its segment, and a polygon Douglas-Peucker left valid is not changed;
   - Tiers.transform at tiers 1 and 2 on such polygons in 1e-7 degree around Luxembourg:
     the output polygons are valid whenever the source is. *)

module Topology = Osm_render.Topology
module Tiers = Osm_render.Tiers
module Style = Osm_render.Style
module Geom = Spatial_geom.Geom
module Simplify = Spatial_geom.Simplify
module P = Spatial_geom.Predicates

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

let run name ~count gen prop =
  let t = QCheck.Test.make ~name ~count gen prop in
  let code =
    QCheck_base_runner.run_tests ~verbose:false
      ~rand:(Random.State.make [| 7 |])
      [ t ]
  in
  check name (code = 0) "see above"

(* ---- Brute-force validity: every pair of segments ---- *)

let rings_of_list l =
  Array.of_list
    (List.map
       (fun r ->
         (Array.of_list (List.map fst r), Array.of_list (List.map snd r)))
       l)

(* 1 inside, 0 on the boundary, -1 outside (crossing number, exact). *)
let pip (xs, ys) px py =
  let n = Array.length xs in
  let inside = ref false and on = ref false in
  for i = 0 to n - 1 do
    let j = (i + 1) mod n in
    let ax = xs.(i) and ay = ys.(i) and bx = xs.(j) and by = ys.(j) in
    if P.on_segment px py ax ay bx by then on := true
    else if ay > py <> (by > py) then begin
      let o = P.orient ax ay bx by px py in
      if (by > ay && o > 0) || (by < ay && o < 0) then inside := not !inside
    end
  done;
  if !on then 0 else if !inside then 1 else -1

let brute_valid (rings : Topology.ring array) =
  let nr = Array.length rings in
  let ok = ref (nr > 0) in
  Array.iter
    (fun (xs, ys) ->
      let n = Array.length xs in
      if n < 3 then ok := false;
      for i = 0 to n - 1 do
        let j = (i + 1) mod n in
        if xs.(i) = xs.(j) && ys.(i) = ys.(j) then ok := false
      done)
    rings;
  if !ok then begin
    let segs = ref [] in
    Array.iteri
      (fun r (xs, ys) ->
        let n = Array.length xs in
        for i = 0 to n - 1 do
          segs :=
            (r, i, n, xs.(i), ys.(i), xs.((i + 1) mod n), ys.((i + 1) mod n))
            :: !segs
        done)
      rings;
    let segs = Array.of_list !segs in
    let m = Array.length segs in
    for s = 0 to m - 1 do
      for u = s + 1 to m - 1 do
        let r1, i1, n1, ax, ay, bx, by = segs.(s)
        and r2, i2, _, cx, cy, dx, dy = segs.(u) in
        if r1 = r2 && ((i1 + 1) mod n1 = i2 || (i2 + 1) mod n1 = i1) then begin
          (* Consecutive: they must not fold back onto each other. *)
          let px, py, vx, vy, qx, qy =
            if (i1 + 1) mod n1 = i2 then (ax, ay, bx, by, dx, dy)
            else (cx, cy, ax, ay, bx, by)
          in
          if
            P.orient px py vx vy qx qy = 0
            && ((vx - px) * (qx - vx)) + ((vy - py) * (qy - vy)) < 0
          then ok := false
        end
        else if P.segments_intersect ax ay bx by cx cy dx dy then ok := false
      done
    done;
    if !ok then
      for r = 1 to nr - 1 do
        let xs, ys = rings.(r) in
        if pip rings.(0) xs.(0) ys.(0) <> 1 then ok := false;
        for q = 1 to nr - 1 do
          if q <> r && pip rings.(q) xs.(0) ys.(0) <> -1 then ok := false
        done
      done
  end;
  !ok

let area2 (xs, ys) =
  let n = Array.length xs in
  let s = ref 0 in
  for i = 0 to n - 1 do
    let j = (i + 1) mod n in
    s := !s + ((xs.(i) * ys.(j)) - (xs.(j) * ys.(i)))
  done;
  !s

let polygon_area2 (rings : Topology.ring array) =
  Array.fold_left ( + ) 0
    (Array.mapi
       (fun k r -> if k = 0 then abs (area2 r) else -abs (area2 r))
       rings)

(* ---- Merging, fixed cases ---- *)

let square_cw x y s = [ (x, y); (x, y + s); (x + s, y + s); (x + s, y) ]

(* The boundary of [0, k]^2 with a vertex at every integer point, counter-clockwise. *)
let outer_ccw k =
  List.init k (fun i -> (i, 0))
  @ List.init k (fun i -> (k, i))
  @ List.init k (fun i -> (k - i, k))
  @ List.init k (fun i -> (0, k - i))

let merged_rings = function Topology.Merged m -> Some m | _ -> None

let test_merge_fixed () =
  let outer = outer_ccw 10 in
  let case name holes expect =
    let rings = rings_of_list (outer :: holes) in
    let got = Topology.merge_shared_edges rings in
    let ok, detail =
      match (got, expect) with
      | Topology.Unchanged, `Unchanged -> (true, "")
      | Refused, `Refused -> (true, "")
      | Merged m, `Rings n ->
          ( Array.length m = n && polygon_area2 m = polygon_area2 rings,
            Printf.sprintf "%d rings, area2 %d against %d" (Array.length m)
              (polygon_area2 m) (polygon_area2 rings) )
      | (Unchanged | Refused | Merged _), _ -> (false, "wrong outcome")
    in
    check ("merge: " ^ name) ok detail
  in
  case "one hole" [ square_cw 2 2 1 ] `Unchanged;
  case "two holes apart" [ square_cw 2 2 1; square_cw 5 5 1 ] `Unchanged;
  case "two holes touching at a corner"
    [ square_cw 2 2 1; square_cw 3 3 1 ]
    `Unchanged;
  case "two holes sharing an edge"
    [ square_cw 2 2 1; square_cw 3 2 1 ]
    (`Rings 2);
  case "a chain of three"
    [ square_cw 2 2 1; square_cw 3 2 1; square_cw 4 2 1 ]
    (`Rings 2);
  case "an L of three and one apart"
    [ square_cw 2 2 1; square_cw 3 2 1; square_cw 3 3 1; square_cw 6 6 1 ]
    (`Rings 3);
  (* Two squares sharing an edge with a third, which they each touch at a corner only:
     a pinch. *)
  case "a pinch: two holes touching at a point"
    [
      square_cw 2 2 1;
      square_cw 3 2 1;
      square_cw 3 3 1;
      square_cw 4 4 1;
      square_cw 4 3 1;
    ]
    (`Rings 2);
  case "eight around an island"
    (List.filter_map
       (fun (i, j) ->
         if i = 1 && j = 1 then None else Some (square_cw (3 + i) (3 + j) 1))
       (List.concat_map
          (fun i -> List.init 3 (fun j -> (i, j)))
          (List.init 3 Fun.id)))
    `Refused;
  case "a hole sharing an edge with the outer ring"
    [ square_cw 0 4 1 ]
    (`Rings 1);
  case "a hole sharing edges with the outer ring and another hole"
    [ square_cw 0 4 1; square_cw 1 4 1; square_cw 5 5 1 ]
    (`Rings 2);
  case "holes across the polygon"
    (List.init 10 (fun i -> square_cw i 4 1))
    `Refused;
  case "two holes overlapping on an edge, same direction"
    [ square_cw 2 2 1; [ (2, 2); (2, 3); (4, 3); (4, 1); (3, 1); (3, 2) ] ]
    `Refused;
  (* Holes wound counter-clockwise (not as assembly makes them): reoriented. *)
  case "holes wound the other way"
    [ List.rev (square_cw 2 2 1); List.rev (square_cw 3 2 1) ]
    (`Rings 2);
  (* The merged hole of two squares: the two shared vertices kept, the shared edge gone. *)
  match
    merged_rings
      (Topology.merge_shared_edges
         (rings_of_list [ outer; square_cw 2 2 1; square_cw 3 2 1 ]))
  with
  | Some [| _; (xs, ys) |] ->
      let pts =
        List.sort compare (Array.to_list (Array.map2 (fun x y -> (x, y)) xs ys))
      in
      check "merge: two squares give the 2 x 1 rectangle, clockwise"
        (pts = [ (2, 2); (2, 3); (3, 2); (3, 3); (4, 2); (4, 3) ]
        && area2 (xs, ys) < 0)
        (String.concat " "
           (List.map (fun (x, y) -> Printf.sprintf "(%d,%d)" x y) pts))
  | _ ->
      check "merge: two squares give the 2 x 1 rectangle, clockwise" false
        "not merged into one hole"

(* ---- Merging, random cells ---- *)

(* Holes: unit cells of [0, k]^2 chosen at random (with [border], also cells along the
   outer ring, which then share edges with it). *)
let cells_gen =
  QCheck.Gen.(
    int_range 3 9 >>= fun k ->
    bool >>= fun border ->
    float_range 0.1 0.6 >>= fun density ->
    list_size (return (k * k)) (float_bound_inclusive 1.) >|= fun draws ->
    let picked =
      List.concat
        (List.mapi
           (fun i d ->
             let x = i mod k and y = i / k in
             if
               d < density
               && (border || (x > 0 && y > 0 && x < k - 1 && y < k - 1))
             then [ (x, y) ]
             else [])
           draws)
    in
    (k, picked))

let print_cells (k, cells) =
  Printf.sprintf "k %d: %s" k
    (String.concat " "
       (List.map (fun (x, y) -> Printf.sprintf "(%d,%d)" x y) cells))

let outcomes = Array.make 3 0 (* unchanged, refused, merged *)

let merge_prop (k, cells) =
  let rings =
    rings_of_list (outer_ccw k :: List.map (fun (x, y) -> square_cw x y 1) cells)
  in
  let shares_edge =
    List.exists
      (fun (x, y) ->
        List.mem (x + 1, y) cells
        || List.mem (x, y + 1) cells
        || x = 0 || y = 0
        || x = k - 1
        || y = k - 1)
      cells
  in
  match Topology.merge_shared_edges rings with
  | Unchanged ->
      outcomes.(0) <- outcomes.(0) + 1;
      not shares_edge
  | Refused ->
      outcomes.(1) <- outcomes.(1) + 1;
      shares_edge
  | Merged m ->
      outcomes.(2) <- outcomes.(2) + 1;
      let ok = ref true in
      if polygon_area2 m <> polygon_area2 rings then
        QCheck.Test.fail_report "area";
      Array.iteri
        (fun r (xs, ys) ->
          (* A ring may touch itself at a vertex (a pinch: checked below). *)
          if (r = 0 && area2 (xs, ys) <= 0) || (r > 0 && area2 (xs, ys) >= 0)
          then QCheck.Test.fail_reportf "ring %d wound the wrong way" r)
        m;
      (* No edge in two rings (or twice in one); rings meet only at common vertices. *)
      let edges = Hashtbl.create 64 in
      Array.iter
        (fun (xs, ys) ->
          let n = Array.length xs in
          for i = 0 to n - 1 do
            let a = (xs.(i), ys.(i))
            and b = (xs.((i + 1) mod n), ys.((i + 1) mod n)) in
            let e = if compare a b < 0 then (a, b) else (b, a) in
            if Hashtbl.mem edges e then
              QCheck.Test.fail_report "an edge in two rings";
            Hashtbl.add edges e ()
          done)
        m;
      let nr = Array.length m in
      for r = 0 to nr - 1 do
        for q = r to nr - 1 do
          let xs, ys = m.(r) and xt, yt = m.(q) in
          let n = Array.length xs and nq = Array.length xt in
          for i = 0 to n - 1 do
            for j = 0 to nq - 1 do
              let adjacent =
                q = r && (j = i || j = (i + 1) mod n || i = (j + 1) mod n)
              in
              if not adjacent then
                let ax = xs.(i)
                and ay = ys.(i)
                and bx = xs.((i + 1) mod n)
                and by = ys.((i + 1) mod n) in
                let cx = xt.(j)
                and cy = yt.(j)
                and dx = xt.((j + 1) mod nq)
                and dy = yt.((j + 1) mod nq) in
                if P.segments_intersect ax ay bx by cx cy dx dy then begin
                  (* Only at a vertex of both. *)
                  let a = (ax, ay)
                  and b = (bx, by)
                  and c = (cx, cy)
                  and d = (dx, dy) in
                  let shared = a = c || a = d || b = c || b = d in
                  let inside (px, py) (sx, sy) (tx, ty) =
                    P.on_segment px py sx sy tx ty
                    && (px, py) <> (sx, sy)
                    && (px, py) <> (tx, ty)
                  in
                  let overlap =
                    inside c a b || inside d a b || inside a c d || inside b c d
                  in
                  if
                    (not shared) || overlap
                    || P.segments_cross ax ay bx by cx cy dx dy
                  then
                    QCheck.Test.fail_reportf
                      "rings %d and %d meet at (%d,%d)-(%d,%d) / \
                       (%d,%d)-(%d,%d)"
                      r q ax ay bx by cx cy dx dy
                end
            done
          done
        done
      done;
      !ok && shares_edge

let test_merge_random () =
  run
    "merge: random cells: area exact, rings wound as assembly, no shared edge, \
     contacts only at common vertices"
    ~count:3000
    (QCheck.make ~print:print_cells cells_gen)
    merge_prop;
  Printf.printf "     %d unchanged, %d left as they are (refused), %d merged\n"
    outcomes.(0) outcomes.(1) outcomes.(2);
  check "merge: enough merges"
    (outcomes.(2) > 1000)
    (string_of_int outcomes.(2))

(* ---- Repair ---- *)

let noisy_star st ~cx ~cy ~r ~n ~noise =
  let pts =
    List.init n (fun i ->
        let a =
          (float i +. (0.3 *. Random.State.float st 1.))
          *. 2. *. Float.pi /. float n
        in
        let rr = float r *. (1. -. (noise *. Random.State.float st 1.)) in
        ( cx + int_of_float (Float.round (rr *. cos a)),
          cy + int_of_float (Float.round (rr *. sin a)) ))
  in
  let rec dedup = function
    | a :: (b :: _ as rest) -> if a = b then dedup rest else a :: dedup rest
    | l -> l
  in
  match dedup pts with
  | first :: _ as l when List.nth l (List.length l - 1) = first ->
      List.rev (List.tl (List.rev l))
  | l -> l

let cw l = List.rev l

(* A spiral band: [turns] turns, [w] wide, arms [gap] apart. *)
let spiral ~turns ~w ~gap ~steps =
  let total = turns * steps in
  let pitch = float (w + gap) /. (2. *. Float.pi) in
  let pt r a =
    ( int_of_float (Float.round (r *. cos a)),
      int_of_float (Float.round (r *. sin a)) )
  in
  let out =
    List.init (total + 1) (fun i ->
        let a = float i *. 2. *. Float.pi /. float steps in
        pt (float (2 * w) +. (pitch *. a) +. float w) a)
  in
  let back =
    List.init (total + 1) (fun i ->
        let a = float (total - i) *. 2. *. Float.pi /. float steps in
        pt (float (2 * w) +. (pitch *. a)) a)
  in
  out @ back

(* A comb: [teeth] teeth [tw] wide, [g] apart, [h] high, on a base, counter-clockwise. *)
let comb ~teeth ~tw ~g ~h =
  let base = 10 in
  let x i = i * (tw + g) in
  let w = x (teeth - 1) + tw in
  let tops =
    List.concat
      (List.init teeth (fun j ->
           let i = teeth - 1 - j in
           [ (x i + tw, base + h); (x i, base + h) ]
           @ if i > 0 then [ (x i, base); (x (i - 1) + tw, base) ] else []))
  in
  (0, 0) :: (w, 0) :: tops

type case = { label : string; rings : Topology.ring array; tol : float }

let print_case c =
  Printf.sprintf "%s, tolerance %.1f: %s" c.label c.tol
    (String.concat " | "
       (Array.to_list
          (Array.map
             (fun (xs, ys) ->
               String.concat " "
                 (Array.to_list
                    (Array.map2 (fun x y -> Printf.sprintf "%d,%d" x y) xs ys)))
             c.rings)))

let make_case (kind, seed) =
  let st = Random.State.make [| seed |] in
  let rnd lo hi = lo + Random.State.int st (hi - lo + 1) in
  let rf lo hi = lo +. Random.State.float st (hi -. lo) in
  match kind with
  | 0 ->
      (* Noisy stars, holes anywhere inside (rejected when invalid). *)
      let r = rnd 200 2000 in
      let outer =
        noisy_star st ~cx:0 ~cy:0 ~r ~n:(rnd 20 300) ~noise:(rf 0.05 0.5)
      in
      let holes =
        List.init (rnd 0 8) (fun _ ->
            let a = rf 0. (2. *. Float.pi) and d = rf 0. (0.8 *. float r) in
            let hr = rnd 5 (r / 5) in
            cw
              (noisy_star st
                 ~cx:(int_of_float (d *. cos a))
                 ~cy:(int_of_float (d *. sin a))
                 ~r:hr ~n:(rnd 3 40) ~noise:(rf 0. 0.4)))
      in
      {
        label = "noisy";
        rings = rings_of_list (outer :: holes);
        tol = rf 1. (0.3 *. float r);
      }
  | 1 ->
      (* A square outer ring with many vertices and holes a unit away from it and from
           each other. *)
      let k = rnd 50 400 in
      let step = max 1 (k / rnd 5 40) in
      let side = List.init (k / step) (fun i -> i * step) in
      let outer =
        List.map (fun x -> (x, rnd 0 2)) side
        @ List.map (fun y -> (k - rnd 0 2, y)) side
        @ List.map (fun x -> (k - x, k - rnd 0 2)) side
        @ List.map (fun y -> (rnd 0 2, k - y)) side
      in
      let holes =
        List.init (rnd 1 6) (fun i ->
            cw
              [
                (3 + (i * 7), 3);
                (8 + (i * 7), 3);
                (8 + (i * 7), 3 + rnd 2 (k / 2));
                (3 + (i * 7), 3 + rnd 2 (k / 3));
              ])
      in
      {
        label = "near";
        rings = rings_of_list (outer :: holes);
        tol = rf 1. (float k /. 3.);
      }
  | 2 ->
      let w = rnd 3 30 in
      let gap = rnd 1 20 in
      {
        label = "spiral";
        rings =
          rings_of_list [ spiral ~turns:(rnd 1 5) ~w ~gap ~steps:(rnd 8 60) ];
        tol = rf 1. (float (5 * (w + gap)));
      }
  | 3 ->
      let tw = rnd 1 10 and g = rnd 1 10 in
      {
        label = "comb";
        rings = rings_of_list [ comb ~teeth:(rnd 2 30) ~tw ~g ~h:(rnd 5 200) ];
        tol = rf 0.5 (float (3 * (tw + g)));
      }
  | _ ->
      (* Rings of holes nested in a ring of thin holes, close to each other. *)
      let r = rnd 300 1500 in
      let outer = noisy_star st ~cx:0 ~cy:0 ~r ~n:(rnd 30 200) ~noise:0.05 in
      let ring_of_holes rad n hr =
        List.init n (fun i ->
            let a = float i *. 2. *. Float.pi /. float n in
            cw
              (noisy_star st
                 ~cx:(int_of_float (rad *. cos a))
                 ~cy:(int_of_float (rad *. sin a))
                 ~r:hr ~n:(rnd 4 12) ~noise:0.3))
      in
      let holes =
        ring_of_holes (0.75 *. float r) (rnd 3 12) (r / 12)
        @ ring_of_holes (0.35 *. float r) (rnd 2 6) (r / 10)
      in
      {
        label = "rings of holes";
        rings = rings_of_list (outer :: holes);
        tol = rf 1. (0.2 *. float r);
      }

let case_gen =
  QCheck.Gen.(map make_case (pair (int_range 0 4) (int_range 0 1_000_000)))

let coords (xs, ys) = Geom.Coords.of_arrays xs ys

(* What the tiers do on one polygon (without the projection): each ring simplified, a
   hole dropped when it is too small, the outer ring too; repaired when invalid. *)
let simplify_repair c =
  let kept =
    Array.map
      (fun r -> Simplify.ring ~small:Simplify.Drop ~tolerance:c.tol (coords r))
      c.rings
  in
  if kept.(0) = [||] then None
  else begin
    let live =
      List.filter
        (fun k -> kept.(k) <> [||])
        (List.init (Array.length c.rings) Fun.id)
      |> Array.of_list
    in
    let starts = Array.make (Array.length live + 1) 0 in
    Array.iteri
      (fun j k -> starts.(j + 1) <- starts.(j) + Array.length (fst c.rings.(k)))
      live;
    let xs =
      Array.concat (Array.to_list (Array.map (fun k -> fst c.rings.(k)) live))
    in
    let ys =
      Array.concat (Array.to_list (Array.map (fun k -> snd c.rings.(k)) live))
    in
    let keep = Array.make (Array.length xs) false in
    Array.iteri
      (fun j k -> Array.iter (fun i -> keep.(starts.(j) + i) <- true) kept.(k))
      live;
    let dp_keep = Array.copy keep in
    let t = { Topology.rings = starts; px = xs; py = ys; ox = xs; oy = ys } in
    let outcome = Topology.repair t ~tolerance:c.tol keep in
    let ring_of keep j =
      let idx =
        List.filter
          (fun v -> keep.(v))
          (List.init (starts.(j + 1) - starts.(j)) (fun i -> starts.(j) + i))
      in
      ( Array.of_list (List.map (fun v -> xs.(v)) idx),
        Array.of_list (List.map (fun v -> ys.(v)) idx) )
    in
    let result = Array.init (Array.length live) (ring_of keep) in
    let plain = Array.init (Array.length live) (ring_of dp_keep) in
    Some (outcome, plain, result, t, keep, dp_keep)
  end

(* Distance from (px, py) to the segment [a, b], in floats. *)
let seg_dist px py ax ay bx by =
  let dx = float (bx - ax) and dy = float (by - ay) in
  let qx = float (px - ax) and qy = float (py - ay) in
  let l = (dx *. dx) +. (dy *. dy) in
  let t =
    if l = 0. then 0.
    else Float.max 0. (Float.min 1. (((qx *. dx) +. (qy *. dy)) /. l))
  in
  Float.hypot (qx -. (t *. dx)) (qy -. (t *. dy))

let stats = Array.make 5 0
(* valid sources, invalid after DP, repaired, vertices added, invalid sources *)

let repair_prop c =
  if not (brute_valid c.rings) then begin
    stats.(4) <- stats.(4) + 1;
    true
  end
  else
    match simplify_repair c with
    | None -> true
    | Some (outcome, plain, result, t, keep, dp_keep) ->
        stats.(0) <- stats.(0) + 1;
        let plain_valid = brute_valid plain in
        if not plain_valid then stats.(1) <- stats.(1) + 1;
        (match outcome with
        | Repaired n ->
            stats.(2) <- stats.(2) + 1;
            stats.(3) <- stats.(3) + n
        | _ -> ());
        let fail fmt =
          Printf.ksprintf (fun s -> QCheck.Test.fail_report s) fmt
        in
        (match outcome with
        | Topology.Valid ->
            if not plain_valid then
              fail "Valid, but Douglas-Peucker's result is invalid"
        | Repaired _ -> if plain_valid then fail "repaired a valid result"
        | Source_invalid -> fail "source found invalid"
        | Stuck -> fail "stuck");
        if not (brute_valid result) then fail "result invalid";
        Array.iteri
          (fun v k ->
            if dp_keep.(v) && not k then
              fail "a vertex Douglas-Peucker kept dropped")
          keep;
        (* Every vertex dropped within the tolerance of the segment replacing it. *)
        for j = 0 to Array.length t.rings - 2 do
          let a = t.rings.(j) and e = t.rings.(j + 1) in
          let n = e - a in
          if not keep.(a) then fail "first vertex of a ring dropped";
          for i = 0 to n - 1 do
            let v = a + i in
            if keep.(v) then begin
              let w = ref (a + ((i + 1) mod n)) in
              while not keep.(!w) do
                w := a + ((!w - a + 1) mod n)
              done;
              let b = !w in
              let u = ref (a + ((i + 1) mod n)) in
              while !u <> b do
                let d =
                  seg_dist t.px.(!u) t.py.(!u) t.px.(v) t.py.(v) t.px.(b)
                    t.py.(b)
                in
                if d > (c.tol *. (1. +. 1e-9)) +. 1e-9 then
                  fail "vertex %d at %.3f from its segment, tolerance %.3f" !u d
                    c.tol;
                u := a + ((!u - a + 1) mod n)
              done
            end
          done
        done;
        true

let test_repair () =
  run
    "repair: valid, a subsequence with Douglas-Peucker's vertices, dropped \
     vertices within the tolerance"
    ~count:4000
    (QCheck.make ~print:print_case case_gen)
    repair_prop;
  Printf.printf
    "     %d valid sources simplified (%d invalid, skipped), %d invalid after \
     Douglas-Peucker, %d repaired, %d vertices added\n"
    stats.(0) stats.(4) stats.(1) stats.(2) stats.(3);
  check "repair: enough invalid cases"
    (stats.(1) > 300)
    (Printf.sprintf "%d" stats.(1));
  (* The adversarial shapes at the largest tolerance: the whole source back if need be. *)
  List.iter
    (fun (label, ring, tol) ->
      let c = { label; rings = rings_of_list [ ring ]; tol } in
      check ("repair: " ^ label) (brute_valid c.rings && repair_prop c) "")
    [
      ( "spiral of 5 turns at a tolerance of its size",
        spiral ~turns:5 ~w:3 ~gap:2 ~steps:40,
        500. );
      ( "comb of 30 teeth at a tolerance of its size",
        comb ~teeth:30 ~tw:2 ~g:1 ~h:100,
        1000. );
    ]

(* ---- Validity against brute force ---- *)

(* Consecutive repeated vertices removed, and the closing one (Topology.valid ignores
   them, brute_valid does not). *)
let distinct_ring (xs, ys) =
  let l = ref [] in
  Array.iteri
    (fun i x ->
      match !l with
      | (x', y') :: _ when x' = x && y' = ys.(i) -> ()
      | _ -> l := (x, ys.(i)) :: !l)
    xs;
  let l = List.rev !l in
  let l =
    match l with
    | first :: _ :: _ when List.nth l (List.length l - 1) = first ->
        List.rev (List.tl (List.rev l))
    | l -> l
  in
  (Array.of_list (List.map fst l), Array.of_list (List.map snd l))

let valid_stats = Array.make 2 0 (* compared, invalid *)

let same_validity rs =
  let v = brute_valid (Array.map distinct_ring rs) in
  valid_stats.(0) <- valid_stats.(0) + 1;
  if not v then valid_stats.(1) <- valid_stats.(1) + 1;
  Topology.valid rs = v

let valid_prop c =
  same_validity c.rings
  &&
  match if brute_valid c.rings then simplify_repair c else None with
  | None -> true
  | Some (_, plain, _, _, _, _) -> same_validity plain

(* A polygon of many holes of more than 32 vertices (located through bands): one of them
   moved by (dx, dy). *)
let many_holes ~dx ~dy =
  let circle cx cy r n ccw =
    let pts =
      Array.init n (fun i ->
          let t = 2. *. Float.pi *. float i /. float n in
          ( cx + int_of_float (float r *. cos t),
            cy + int_of_float (float r *. sin t) ))
    in
    let pts =
      if ccw then pts else Array.of_list (List.rev (Array.to_list pts))
    in
    (Array.map fst pts, Array.map snd pts)
  in
  let holes =
    List.init 100 (fun k ->
        let gx = k mod 10 and gy = k / 10 in
        let cx = -45_000 + (gx * 10_000) and cy = -45_000 + (gy * 10_000) in
        let cx, cy = if k = 37 then (cx + dx, cy + dy) else (cx, cy) in
        circle cx cy (if k = 55 then 4_000 else 1_000) 36 false)
  in
  Array.of_list (circle 0 0 80_000 2000 true :: holes)

let test_valid () =
  run "valid = brute force (sources and their Douglas-Peucker results)"
    ~count:2000
    (QCheck.make ~print:print_case case_gen)
    valid_prop;
  Printf.printf "     %d polygons compared, %d invalid\n" valid_stats.(0)
    valid_stats.(1);
  check "valid: enough invalid cases"
    (valid_stats.(1) > 200)
    (Printf.sprintf "%d" valid_stats.(1));
  (* Hole 37 (at 25000, -15000) moved: not, into the large hole 55 (radius 4000 at 5000,
     5000: nested), across its boundary, outside the outer ring. *)
  List.iter
    (fun (label, dx, dy, want) ->
      let rs = many_holes ~dx ~dy in
      check
        ("valid, 100 holes: " ^ label)
        (Topology.valid rs = want && brute_valid rs = want)
        "")
    [
      ("apart", 0, 0, true);
      ("one inside another", -20_000, 20_000, false);
      ("one over another", -16_000, 20_000, false);
      ("one outside the outer ring", -120_000, 0, false);
    ]

(* ---- Tiers.transform ---- *)

let cls_named n =
  Option.get
    (Array.find_index (fun (c : Style.style_class) -> c.name = n) Style.classes)

let wood = cls_named "wood"
let lon0 = 61_000_000
let lat0 = 496_000_000
let transform_topo = Tiers.new_topo_stats ()

let transform_prop (tier_index, c) =
  (* Scale the random polygon to the tier's simplification tolerance so DP actually
     exercises self-intersection repair across every simplified tier. *)
  let s =
    max 1
      (int_of_float
         (Float.round (Tiers.tolerance_m Tiers.defaults.(tier_index) /. 0.95)))
  in
  let rings =
    Array.map
      (fun (xs, ys) ->
        ( Array.map (fun x -> lon0 + (s * x)) xs,
          Array.map (fun y -> lat0 + (s * y)) ys ))
      c.rings
  in
  if not (brute_valid rings) then true
  else begin
    let tier =
      {
        (Tiers.defaults.(tier_index)) with
        grid_px = 1e9;
        min_area_px = 0.;
        drop_px = 0.;
      }
    in
    let xs = Array.concat (Array.to_list (Array.map fst rings))
    and ys = Array.concat (Array.to_list (Array.map snd rings)) in
    let parts = Array.make (Array.length rings + 1) 0 in
    Array.iteri
      (fun k (rx, _) -> parts.(k + 1) <- parts.(k) + Array.length rx)
      rings;
    let shape = (true, xs, ys, parts, [| 0; Array.length rings |]) in
    let out, _ = Tiers.transform ~topo:transform_topo tier ~cls:wood shape in
    List.for_all
      (fun (_, xs, ys, parts, polygons) ->
        let ok = ref true in
        for p = 0 to Array.length polygons - 2 do
          let rs =
            Array.init
              (polygons.(p + 1) - polygons.(p))
              (fun k ->
                let a = parts.(polygons.(p) + k)
                and e = parts.(polygons.(p) + k + 1) in
                (Array.sub xs a (e - a), Array.sub ys a (e - a)))
          in
          if not (brute_valid rs) then ok := false
        done;
        !ok)
      out
  end

let test_transform () =
  run
    "Tiers.transform: output polygons valid whenever the source is (tiers 1 to \
     3)"
    ~count:1500
    (QCheck.make
       ~print:(fun (t, c) -> Printf.sprintf "tier %d, %s" t (print_case c))
       QCheck.Gen.(pair (int_range 1 3) case_gen))
    transform_prop;
  let total a = Array.fold_left ( + ) 0 a in
  let t = transform_topo in
  Printf.printf
    "     %d polygons simplified, %d invalid after Douglas-Peucker, %d \
     repaired, %d source invalid, %d stuck\n"
    (total t.simplified) (total t.invalid_dp) (total t.repaired)
    (total t.source_invalid) (total t.stuck);
  check "Tiers.transform: enough repairs, none stuck"
    (total t.repaired > 100 && total t.stuck = 0)
    ""

(* ---- On a grid ---- *)

(* Validity on a grid by brute force, independently of Topology.grid_defects: each ring
   cleaned (Topology.clean_ring), rings of fewer than 3 vertices or no area left out (the
   tiers drop them; a degenerate outer ring drops the polygon); then every pair of
   segments: two consecutive ones not folding back, two others neither crossing nor
   overlapping along a stretch nor one ending inside the other; at every point where
   vertices coincide, no two passes interleaving (directions compared by angle); the
   midpoint of each hole's first segment inside the outer ring and outside the others. *)
let brute_grid_valid (rings : Topology.ring array) =
  let rings =
    Array.map
      (fun (xs, ys) ->
        let k = Topology.clean_ring xs ys in
        (Array.map (fun i -> xs.(i)) k, Array.map (fun i -> ys.(i)) k))
      rings
  in
  let live (xs, ys) = Array.length xs >= 3 && area2 (xs, ys) <> 0 in
  if Array.length rings = 0 || not (live rings.(0)) then true
  else begin
    let rs = Array.of_list (List.filter live (Array.to_list rings)) in
    let ok = ref true in
    let segs = ref [] in
    Array.iteri
      (fun r (xs, ys) ->
        let n = Array.length xs in
        for i = 0 to n - 1 do
          segs :=
            (r, i, n, xs.(i), ys.(i), xs.((i + 1) mod n), ys.((i + 1) mod n))
            :: !segs
        done)
      rs;
    let segs = Array.of_list !segs in
    let m = Array.length segs in
    for s = 0 to m - 1 do
      for u = s + 1 to m - 1 do
        let r1, i1, n1, ax, ay, bx, by = segs.(s)
        and r2, i2, _, cx, cy, dx, dy = segs.(u) in
        if r1 = r2 && ((i1 + 1) mod n1 = i2 || (i2 + 1) mod n1 = i1) then begin
          let px, py, vx, vy, qx, qy =
            if (i1 + 1) mod n1 = i2 then (ax, ay, bx, by, dx, dy)
            else (cx, cy, ax, ay, bx, by)
          in
          if
            P.orient px py vx vy qx qy = 0
            && ((vx - px) * (qx - vx)) + ((vy - py) * (qy - vy)) < 0
          then ok := false
        end
        else if P.segments_cross ax ay bx by cx cy dx dy then ok := false
        else if P.orient ax ay bx by cx cy = 0 && P.orient ax ay bx by dx dy = 0
        then begin
          let key x y = if ax <> bx then x else y in
          let lo =
            max (min (key ax ay) (key bx by)) (min (key cx cy) (key dx dy))
          in
          let hi =
            min (max (key ax ay) (key bx by)) (max (key cx cy) (key dx dy))
          in
          if lo < hi then ok := false
        end
        else begin
          let inside (px, py) (sx, sy) (tx, ty) =
            P.on_segment px py sx sy tx ty
            && (px, py) <> (sx, sy)
            && (px, py) <> (tx, ty)
          in
          let a = (ax, ay) and b = (bx, by) and c = (cx, cy) and d = (dx, dy) in
          if inside c a b || inside d a b || inside a c d || inside b c d then
            ok := false
        end
      done
    done;
    (* Passes at coinciding vertices. *)
    let at = Hashtbl.create 16 in
    Array.iter
      (fun (xs, ys) ->
        let n = Array.length xs in
        Array.iteri
          (fun i x ->
            let p = (x, ys.(i)) in
            let pass =
              ( (xs.((i + n - 1) mod n), ys.((i + n - 1) mod n)),
                (xs.((i + 1) mod n), ys.((i + 1) mod n)) )
            in
            Hashtbl.replace at p
              (pass :: Option.value ~default:[] (Hashtbl.find_opt at p)))
          xs)
      rs;
    Hashtbl.iter
      (fun (px, py) passes ->
        let passes = Array.of_list passes in
        let ang (x, y) = Float.atan2 (float (y - py)) (float (x - px)) in
        (* Counter-clockwise angle from [a] to [x], in [0, 2 pi). *)
        let from a x =
          let d = ang x -. ang a in
          if d < 0. then d +. (2. *. Float.pi) else d
        in
        for i = 0 to Array.length passes - 1 do
          for j = i + 1 to Array.length passes - 1 do
            let a, b = passes.(i) and c, d = passes.(j) in
            let fb = from a b and fc = from a c and fd = from a d in
            if fc > 0. && fd > 0. && fc <> fb && fd <> fb && fc < fb <> (fd < fb)
            then ok := false
          done
        done)
      at;
    if !ok then begin
      let dbl (xs, ys) =
        (Array.map (fun x -> 2 * x) xs, Array.map (fun y -> 2 * y) ys)
      in
      for h = 1 to Array.length rs - 1 do
        let xs, ys = rs.(h) in
        let mx = xs.(0) + xs.(1) and my = ys.(0) + ys.(1) in
        if pip (dbl rs.(0)) mx my <> 1 then ok := false;
        for q = 1 to Array.length rs - 1 do
          if q <> h && pip (dbl rs.(q)) mx my <> -1 then ok := false
        done
      done
    end;
    !ok
  end

(* A case at a quantum [q] of its own units: every vertex rounded to the nearest
   multiple. *)
let snap_coord q v = if v >= 0 then (v + (q / 2)) / q else -((-v + (q / 2)) / q)

let snap_rings q (rings : Topology.ring array) =
  Array.map
    (fun (xs, ys) -> (Array.map (snap_coord q) xs, Array.map (snap_coord q) ys))
    rings

let quantum_of st c =
  let xs = Array.concat (Array.to_list (Array.map fst c.rings)) in
  let span = Array.fold_left max min_int xs - Array.fold_left min max_int xs in
  1 + Random.State.int st (max 1 (span / 25))

let grid_case_gen =
  QCheck.Gen.(
    map
      (fun (c, s) -> (c, quantum_of (Random.State.make [| s |]) c))
      (pair case_gen (int_range 0 1_000_000)))

let print_grid_case (c, q) = Printf.sprintf "quantum %d, %s" q (print_case c)
let grid_valid_stats = Array.make 2 0 (* compared, invalid *)

let same_grid_validity rs =
  let v = brute_grid_valid rs in
  grid_valid_stats.(0) <- grid_valid_stats.(0) + 1;
  if not v then grid_valid_stats.(1) <- grid_valid_stats.(1) + 1;
  Topology.valid_on_grid rs = v

let grid_valid_prop (c, q) =
  same_grid_validity (snap_rings q c.rings)
  &&
  match if brute_valid c.rings then simplify_repair c else None with
  | None -> true
  | Some (_, plain, _, _, _, _) -> same_grid_validity (snap_rings q plain)

let test_grid_valid () =
  run
    "valid_on_grid = brute force (snapped sources and Douglas-Peucker results)"
    ~count:2000
    (QCheck.make ~print:print_grid_case grid_case_gen)
    grid_valid_prop;
  Printf.printf "     %d polygons compared, %d invalid on the grid\n"
    grid_valid_stats.(0) grid_valid_stats.(1);
  check "valid_on_grid: enough invalid cases"
    (grid_valid_stats.(1) > 200)
    (Printf.sprintf "%d" grid_valid_stats.(1))

(* Triangles of a polygon (rings on the grid, cleaned, degenerate holes dropped) covering
   it exactly, and whether Tri_codec codes them (else explicit indices). *)
let grid_triangles (rings : Topology.ring array) =
  let rings =
    Array.map
      (fun (xs, ys) ->
        let k = Topology.clean_ring xs ys in
        (Array.map (fun i -> xs.(i)) k, Array.map (fun i -> ys.(i)) k))
      rings
  in
  let rs =
    Array.of_list
      (List.filter
         (fun (xs, ys) -> Array.length xs >= 3 && area2 (xs, ys) <> 0)
         (Array.to_list rings))
  in
  if
    Array.length rs = 0
    || Array.length (fst rings.(0)) < 3
    || area2 rings.(0) = 0
  then None
  else begin
    let xs = Array.concat (Array.to_list (Array.map fst rs))
    and ys = Array.concat (Array.to_list (Array.map snd rs)) in
    let parts = Array.make (Array.length rs + 1) 0 in
    Array.iteri
      (fun k (rx, _) -> parts.(k + 1) <- parts.(k) + Array.length rx)
      rs;
    let tris =
      Array.of_list
        (Osm_render.Build.triangles (Array.to_list xs) (Array.to_list ys)
           (Array.to_list parts)
           [ 0; Array.length rs ])
    in
    let got = ref 0 and cw = ref false in
    for t = 0 to (Array.length tris / 3) - 1 do
      let a = tris.(3 * t)
      and b = tris.((3 * t) + 1)
      and d = tris.((3 * t) + 2) in
      let o =
        ((xs.(b) - xs.(a)) * (ys.(d) - ys.(a)))
        - ((xs.(d) - xs.(a)) * (ys.(b) - ys.(a)))
      in
      if o < 0 then cw := true;
      got := !got + o
    done;
    let want = polygon_area2 rs in
    let nonzero =
      List.concat_map
        (fun t ->
          let a = tris.(3 * t)
          and b = tris.((3 * t) + 1)
          and d = tris.((3 * t) + 2) in
          if
            ((xs.(b) - xs.(a)) * (ys.(d) - ys.(a)))
            - ((xs.(d) - xs.(a)) * (ys.(b) - ys.(a)))
            = 0
          then []
          else [ a; b; d ])
        (List.init (Array.length tris / 3) Fun.id)
    in
    let coded =
      match Map_format.Tri_codec.encode_feature (Array.of_list nonzero) with
      | Ok _ -> true
      | Error _ -> false
    in
    Some ((not !cw) && !got = want, coded)
  end

(* valid sources (snapped on the grid), invalid after DP, repaired, vertices added, sources
   invalid on the grid, stuck with a valid source, explicit (not coded) triangles *)
let grid_stats = Array.make 7 0

let grid_repair_prop (c, q) =
  if not (brute_valid c.rings) then true
  else
    match simplify_repair c with
    | None -> true
    | Some (_, _, _, t1, _, dp_keep) ->
        let xs = t1.px and ys = t1.py and starts = t1.rings in
        let t =
          {
            t1 with
            ox = Array.map (snap_coord q) xs;
            oy = Array.map (snap_coord q) ys;
          }
        in
        let keep = Array.copy dp_keep in
        let ring_of keep j =
          let idx =
            List.filter
              (fun v -> keep.(v))
              (List.init
                 (starts.(j + 1) - starts.(j))
                 (fun i -> starts.(j) + i))
          in
          ( Array.of_list (List.map (fun v -> t.ox.(v)) idx),
            Array.of_list (List.map (fun v -> t.oy.(v)) idx) )
        in
        let nl = Array.length starts - 1 in
        let source =
          Array.init nl (ring_of (Array.make (Array.length xs) true))
        in
        let plain = Array.init nl (ring_of dp_keep) in
        let source_ok = brute_grid_valid source
        and plain_ok = brute_grid_valid plain in
        let fail fmt =
          Printf.ksprintf (fun s -> QCheck.Test.fail_report s) fmt
        in
        let outcome = Topology.repair ~on_grid:true t ~tolerance:c.tol keep in
        let result = Array.init nl (ring_of keep) in
        if source_ok then grid_stats.(0) <- grid_stats.(0) + 1
        else grid_stats.(4) <- grid_stats.(4) + 1;
        if source_ok && not plain_ok then grid_stats.(1) <- grid_stats.(1) + 1;
        (match outcome with
        | Topology.Valid ->
            if not plain_ok then
              fail "Valid, but Douglas-Peucker's result is invalid on the grid"
        | Repaired n ->
            grid_stats.(2) <- grid_stats.(2) + 1;
            grid_stats.(3) <- grid_stats.(3) + n;
            if plain_ok then fail "repaired a result valid on the grid";
            if not (brute_grid_valid result) then
              fail "result invalid on the grid"
        | Source_invalid ->
            if source_ok then fail "source found invalid on the grid"
        | Stuck ->
            if source_ok then begin
              grid_stats.(5) <- grid_stats.(5) + 1;
              fail "stuck, the source valid on the grid"
            end);
        (* Valid on the grid: covered exactly by earcut on the grid. *)
        (match outcome with
        | Valid | Repaired _ -> (
            match grid_triangles result with
            | Some (exact, coded) ->
                if not exact then fail "valid on the grid, earcut not exact";
                if not coded then grid_stats.(6) <- grid_stats.(6) + 1
            | None -> ())
        | _ -> ());
        Array.iteri
          (fun v k ->
            if dp_keep.(v) && not k then
              fail "a vertex Douglas-Peucker kept dropped")
          keep;
        for j = 0 to nl - 1 do
          let a = starts.(j) and e = starts.(j + 1) in
          let n = e - a in
          for i = 0 to n - 1 do
            let v = a + i in
            if keep.(v) then begin
              let w = ref (a + ((i + 1) mod n)) in
              while not keep.(!w) do
                w := a + ((!w - a + 1) mod n)
              done;
              let b = !w in
              let u = ref (a + ((i + 1) mod n)) in
              while !u <> b do
                let d = seg_dist xs.(!u) ys.(!u) xs.(v) ys.(v) xs.(b) ys.(b) in
                if d > (c.tol *. (1. +. 1e-9)) +. 1e-9 then
                  fail "vertex %d at %.3f from its segment, tolerance %.3f" !u d
                    c.tol;
                u := a + ((!u - a + 1) mod n)
              done
            end
          done
        done;
        true

let test_grid_repair () =
  run
    "repair on the grid: valid there whenever the snapped source is, a \
     subsequence with Douglas-Peucker's vertices, dropped vertices within the \
     tolerance, earcut exact"
    ~count:4000
    (QCheck.make ~print:print_grid_case grid_case_gen)
    grid_repair_prop;
  Printf.printf
    "     %d sources valid on the grid (%d not), %d of them invalid there \
     after Douglas-Peucker, %d repaired, %d vertices added; stuck %d; \
     triangles not coded (explicit) %d\n"
    grid_stats.(0) grid_stats.(4) grid_stats.(1) grid_stats.(2) grid_stats.(3)
    grid_stats.(5) grid_stats.(6);
  check "repair on the grid: enough repairs"
    (grid_stats.(2) > 300)
    (string_of_int grid_stats.(2))

(* Through Tiers.transform with a grid, at tiers 1 and 2: every output polygon valid on
   the grid, unless the polygon's source is not (counted by the tier). *)
let frame =
  Osm_render.Build.frame_of_extent ~min_lon:(lon0 - 1_000_000)
    ~min_lat:(lat0 - 1_000_000) ~max_lon:(lon0 + 1_000_000)
    ~max_lat:(lat0 + 1_000_000) ()

let grid_transform_topo = Tiers.new_topo_stats ()

let grid_transform_counts =
  Array.make 2 0 (* polygons checked, skipped (source invalid on the grid) *)

let grid_transform_prop (tier_index, c) =
  (* Larger than above so that more sources stay valid on the 10 m and 1 m grids. *)
  let s =
    max 1
      (int_of_float
         (Float.round (Tiers.tolerance_m Tiers.defaults.(tier_index) /. 0.38)))
  in
  let rings =
    Array.map
      (fun (xs, ys) ->
        ( Array.map (fun x -> lon0 + (s * x)) xs,
          Array.map (fun y -> lat0 + (s * y)) ys ))
      c.rings
  in
  if not (brute_valid rings) then true
  else begin
    let tier =
      {
        (Tiers.defaults.(tier_index)) with
        grid_px = 1e9;
        min_area_px = 0.;
        drop_px = 0.;
      }
    in
    let g = { Tiers.frame; quantum = (if tier_index = 1 then 10. else 1.) } in
    let xs = Array.concat (Array.to_list (Array.map fst rings))
    and ys = Array.concat (Array.to_list (Array.map snd rings)) in
    let parts = Array.make (Array.length rings + 1) 0 in
    Array.iteri
      (fun k (rx, _) -> parts.(k + 1) <- parts.(k) + Array.length rx)
      rings;
    let shape = (true, xs, ys, parts, [| 0; Array.length rings |]) in
    let t = grid_transform_topo in
    let total a = Array.fold_left ( + ) 0 a in
    let failed_before = total t.grid_source_invalid - total t.grid_anyway in
    let out, _ =
      Tiers.transform
        ~grid:(g, Tiers.new_snap_stats ())
        ~topo:t tier ~cls:wood shape
    in
    let source_invalid =
      total t.grid_source_invalid - total t.grid_anyway > failed_before
    in
    if source_invalid then
      grid_transform_counts.(1) <- grid_transform_counts.(1) + 1;
    List.for_all
      (fun (_, xs, ys, parts, polygons) ->
        let ok = ref true in
        for p = 0 to Array.length polygons - 2 do
          let rs =
            Array.init
              (polygons.(p + 1) - polygons.(p))
              (fun k ->
                let a = parts.(polygons.(p) + k)
                and e = parts.(polygons.(p) + k + 1) in
                (Array.sub xs a (e - a), Array.sub ys a (e - a)))
          in
          grid_transform_counts.(0) <- grid_transform_counts.(0) + 1;
          if (not source_invalid) && not (brute_grid_valid rs) then ok := false
        done;
        !ok)
      out
  end

let test_grid_transform () =
  run
    "Tiers.transform ~grid: output polygons valid on the grid unless their \
     source is not (tiers 1 to 3)"
    ~count:1500
    (QCheck.make
       ~print:(fun (t, c) -> Printf.sprintf "tier %d, %s" t (print_case c))
       QCheck.Gen.(pair (int_range 1 3) case_gen))
    grid_transform_prop;
  let total a = Array.fold_left ( + ) 0 a in
  let t = grid_transform_topo in
  Printf.printf
    "     %d polygons out (%d with a source invalid on the grid); invalid \
     there %d, repaired %d (%d vertices), source invalid %d (repaired all the \
     same %d), stuck %d, inconsistent %d\n"
    grid_transform_counts.(0) grid_transform_counts.(1) (total t.grid_invalid)
    (total t.grid_repaired) (total t.grid_added)
    (total t.grid_source_invalid)
    (total t.grid_anyway) (total t.grid_stuck)
    (total t.grid_inconsistent);
  check
    "Tiers.transform ~grid: enough repairs on the grid, none stuck or \
     inconsistent"
    (total t.grid_repaired > 50
    && total t.grid_stuck = 0
    && total t.grid_inconsistent = 0)
    ""

let () =
  test_merge_fixed ();
  test_merge_random ();
  test_repair ();
  test_valid ();
  test_transform ();
  test_grid_valid ();
  test_grid_repair ();
  test_grid_transform ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
