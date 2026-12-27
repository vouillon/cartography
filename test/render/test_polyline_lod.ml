open Map_format

(* Points -> the array of a line; [None]: a break. *)
let pack points =
  let n = Array.length points in
  let a = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * n) in
  Array.iteri
    (fun i p ->
      let x, y =
        match p with Some p -> p | None -> (Map_pack.break, Map_pack.break)
      in
      a.{2 * i} <- x;
      a.{(2 * i) + 1} <- y)
    points;
  a

let distance (px, py) (ax, ay) (bx, by) =
  let dx = bx -. ax and dy = by -. ay in
  let d2 = (dx *. dx) +. (dy *. dy) in
  let q =
    if d2 > 0. then
      Float.max 0.
        (Float.min 1. ((((px -. ax) *. dx) +. ((py -. ay) *. dy)) /. d2))
    else 0.
  in
  Float.hypot (px -. ax -. (q *. dx)) (py -. ay -. (q *. dy))

let check name ok = if not ok then failwith name
let point (a : Map_pack.float32s) i = (a.{2 * i}, a.{(2 * i) + 1})

let arc_lengths source ~points =
  let arcs =
    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * points)
  in
  Dash.arc_lengths source ~first:0 ~count:points arcs ~pos:0;
  arcs

(* All that is written, and the run of points that shows the whole of one line. *)
let written lod =
  let make () =
    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout
      (2 * Polyline_lod.size lod)
  in
  let xy = make () and distances = make () in
  Polyline_lod.write lod ~xy ~distances ~first:0;
  (xy, distances)

let run lod ~tolerance =
  match
    Polyline_lod.runs lod ~min_x:neg_infinity ~min_y:neg_infinity
      ~max_x:infinity ~max_y:infinity ~tolerance
  with
  | [ r ] -> r
  | _ -> failwith "one run for one line"

(* A route: what is drawn at a distance along it (chevrons, the colours of climbs) is near
   its place in every version; few points when seen from far; another whole line. *)
let test_route points =
  let n = Array.length points in
  let source = pack points in
  let arcs = arc_lengths source ~points:n in
  let lod = Polyline_lod.create ~finest:4. source ~points:n in
  let check_places lod tolerance =
    let xy, distances = written lod in
    let first, count = run lod ~tolerance in
    let at = ref first in
    for i = 0 to n - 1 do
      let s = arcs.{2 * i} in
      while !at < first + count - 2 && distances.{2 * (!at + 1)} < s do
        incr at
      done;
      let s0 = distances.{2 * !at} and s1 = distances.{2 * (!at + 1)} in
      let u = Float.max 0. (Float.min 1. ((s -. s0) /. (s1 -. s0))) in
      let (x0, y0), (x1, y1) = (point xy !at, point xy (!at + 1)) in
      let x, y = point source i in
      check
        (Printf.sprintf "distances in place, tolerance %g" tolerance)
        (Float.hypot
           (x0 +. (u *. (x1 -. x0)) -. x)
           (y0 +. (u *. (y1 -. y0)) -. y)
        <= (3. *. tolerance) +. 0.1)
    done
  in
  let tolerances = [ 0.; 3.9; 4.; 20.; 64.; 500. ] in
  List.iter (check_places lod) tolerances;
  let count tolerance = snd (run lod ~tolerance) in
  check "the whole line below the finest tolerance" (count 3.9 = n);
  check "simplified from it on" (count 4. < n);
  check "few points from far" (count 64. < n / 10);
  (* The line with a point more in each segment, 1 to the side. *)
  let fine =
    pack
      (Array.init
         ((2 * n) - 1)
         (fun i ->
           let x, y = point source (i / 2) in
           if i land 1 = 0 then Some (x, y)
           else
             let x', y' = point source ((i / 2) + 1) in
             Some (((x +. x') /. 2.) +. 1., (y +. y') /. 2.)))
  in
  let m = (2 * n) - 1 in
  let fine_arcs = arc_lengths fine ~points:m in
  let other = Polyline_lod.with_whole lod fine ~arcs:fine_arcs ~points:m in
  let shown lod tolerance =
    let xy, distances = written lod in
    let first, count = run lod ~tolerance in
    List.init count (fun i ->
        (point xy (first + i), point distances (first + i)))
  in
  check "another whole line"
    (shown other 0. = List.init m (fun i -> (point fine i, point fine_arcs i)));
  check "the same simplified versions"
    (List.for_all (fun t -> shown other t = shown lod t) [ 4.; 20.; 64.; 500. ]);
  Printf.printf "a route: %d points; from far: %d, %d, %d\n" n (count 4.)
    (count 20.) (count 64.)

let test name points =
  let n = Array.length points in
  let source = pack points in
  let lod = Polyline_lod.create source ~points:n in
  let size = Polyline_lod.size lod and first = 5 in
  let make () =
    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout
      (2 * (first + size))
  in
  let xy = make () and distances = make () in
  Polyline_lod.write lod ~xy ~distances ~first;
  let arcs = arc_lengths source ~points:n in
  let is_break a i = Map_pack.is_break a.{2 * i} in
  (* Those drawn are points of the source, in order, with its distances. *)
  let drawn = ref [] in
  let previous = ref max_int in
  List.iter
    (fun tolerance ->
      List.iter
        (fun (x0, y0, x1, y1) ->
          let runs =
            Polyline_lod.runs lod ~min_x:x0 ~min_y:y0 ~max_x:x1 ~max_y:y1
              ~tolerance
          in
          let segments = ref [] and at = ref 0 in
          List.iter
            (fun (f, count) ->
              check "a run in what is written" (f >= 0 && f + count <= size);
              check "a run of two points" (count >= 2);
              for i = first + f to first + f + count - 1 do
                if not (is_break xy i) then begin
                  while
                    !at < n
                    && not
                         (point source !at = point xy i
                         && point arcs !at = point distances i)
                  do
                    incr at
                  done;
                  check "points of the source, in order" (!at < n)
                end;
                if i > first + f && not (is_break xy (i - 1) || is_break xy i)
                then segments := (point xy (i - 1), point xy i) :: !segments
              done)
            runs;
          let whole = x0 = neg_infinity in
          if whole then drawn := (tolerance, List.length !segments) :: !drawn;
          for i = 0 to n - 1 do
            let alone =
              (i = 0 || is_break source (i - 1))
              && (i = n - 1 || is_break source (i + 1))
            in
            if not (is_break source i || alone) then begin
              let ((x, y) as p) = point source i in
              if x >= x0 && x <= x1 && y >= y0 && y <= y1 then
                check
                  (Printf.sprintf "within the tolerance %g" tolerance)
                  (List.exists
                     (fun (a, b) -> distance p a b <= tolerance +. 0.01)
                     !segments)
            end
          done;
          if whole then begin
            check "never longer when simpler"
              (List.length !segments <= !previous);
            previous := List.length !segments
          end)
        [
          (neg_infinity, neg_infinity, infinity, infinity);
          (0., 0., 200., 200.);
          (-300., 100., -100., 500.);
          (1e6, 1e6, 2e6, 2e6);
        ])
    [ 0.; 0.3; 2.; 40.; 1000. ];
  Printf.printf "%s: %d points, %d kept in all; segments drawn:%s\n" name n size
    (String.concat ""
       (List.rev_map (fun (t, k) -> Printf.sprintf " %g: %d" t k) !drawn))

let () =
  let state = Random.State.make [| 7 |] in
  let walk n =
    let x = ref 0. and y = ref 0. and a = ref 0. in
    Array.init n (fun _ ->
        a := !a +. Random.State.float state 0.6 -. 0.3;
        x := !x +. (5. *. cos !a);
        y := !y +. (5. *. sin !a);
        Some (!x, !y))
  in
  let join l = Array.concat (List.concat_map (fun a -> [ a; [| None |] ]) l) in
  test "none" [||];
  test "one point" [| Some (1., 2.) |];
  test "two" [| Some (1., 2.); Some (5., 2.) |];
  test "stopped" (Array.make 700 (Some (3., 3.)));
  test "straight" (Array.init 1000 (fun i -> Some (float i, 0.)));
  test "one block" (walk 257);
  test "a walk" (walk 3000);
  test "several"
    (join
       [ walk 600; [||]; [| Some (9., 9.) |]; walk 2; walk 256; walk 900; [||] ]);
  test_route (walk 20_000);
  let t0 = Sys.time () in
  let big = pack (walk 1_000_000) in
  ignore (Polyline_lod.create big ~points:1_000_000 : Polyline_lod.t);
  Printf.eprintf "a million points: %.2f s\n" (Sys.time () -. t0)
