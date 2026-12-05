module C = Geom.Coords

(* Squared distance from vertex p to segment (a, b), in floating point,
   relative to a to keep magnitudes small. *)
let dist2 c p a b =
  let ax = C.x c a and ay = C.y c a in
  let dx = float_of_int (C.x c b - ax) and dy = float_of_int (C.y c b - ay) in
  let px = float_of_int (C.x c p - ax) and py = float_of_int (C.y c p - ay) in
  let d2 = (dx *. dx) +. (dy *. dy) in
  let t = (dx *. px) +. (dy *. py) in
  if d2 = 0. || t <= 0. then (px *. px) +. (py *. py)
  else if t >= d2 then
    let qx = px -. dx and qy = py -. dy in
    (qx *. qx) +. (qy *. qy)
  else
    let cr = (dx *. py) -. (dy *. px) in
    cr *. cr /. d2

(* Does vertex p need to be kept relative to the segment (a, b)? With
   tolerance 0, exactly: p is not on the closed segment. Returns the
   "badness" to maximise, or a negative value if p can be dropped. *)
let badness ~tol2 c p a b =
  if tol2 = 0. then
    if Predicates.on_segment (C.x c p) (C.y c p) (C.x c a) (C.y c a) (C.x c b) (C.y c b) then -1.
    else
      (* Any positive measure works; use the distance to pick the farthest. *)
      Float.max (dist2 c p a b) Float.min_float
  else
    let d = dist2 c p a b in
    if d > tol2 then d else -1.

(* Douglas-Peucker on vertices [i0 .. i1] of the index map [idx] (positions
   into [c]), marking kept positions in [keep]. *)
let dp ~tol2 c idx keep i0 i1 =
  let stack = Geom.Ints.create () in
  Geom.Ints.add stack i0;
  Geom.Ints.add stack i1;
  while Geom.Ints.length stack > 0 do
    let n = Geom.Ints.length stack in
    let a = Geom.Ints.get stack (n - 2) and b = Geom.Ints.get stack (n - 1) in
    Geom.Ints.truncate stack (n - 2);
    let best = ref (-1) and best_d = ref (-1.) in
    for i = a + 1 to b - 1 do
      let d = badness ~tol2 c (idx i) (idx a) (idx b) in
      if d > !best_d then begin
        best_d := d;
        best := i
      end
    done;
    if !best >= 0 then begin
      keep.(!best) <- true;
      Geom.Ints.add stack a;
      Geom.Ints.add stack !best;
      Geom.Ints.add stack !best;
      Geom.Ints.add stack b
    end
  done

let tol2_of tolerance =
  if tolerance < 0. || Float.is_nan tolerance then invalid_arg "Simplify: negative tolerance";
  tolerance *. tolerance

let kept keep idx =
  let r = Geom.Ints.create () in
  Array.iteri (fun i k -> if k then Geom.Ints.add r (idx i)) keep;
  Geom.Ints.to_array r

let line ~tolerance c =
  let tol2 = tol2_of tolerance in
  let n = C.length c in
  if n <= 2 then Array.init n Fun.id
  else begin
    let keep = Array.make n false in
    keep.(0) <- true;
    keep.(n - 1) <- true;
    dp ~tol2 c Fun.id keep 0 (n - 1);
    kept keep Fun.id
  end

type small_ring = Keep_minimum | Drop

let ring ?(small = Keep_minimum) ~tolerance c =
  let tol2 = tol2_of tolerance in
  let n = C.length c in
  if n < 3 then [||]
  else begin
    (* Anchors: vertex 0 and the vertex farthest from it. Positions run over
       [0 .. n] with n standing for vertex 0 again. *)
    let far = ref 0 and far_d = ref (-1.) in
    for i = 1 to n - 1 do
      let d = dist2 c i 0 0 in
      if d > !far_d then begin
        far_d := d;
        far := i
      end
    done;
    let k = !far in
    let idx i = if i = n then 0 else i in
    let keep = Array.make (n + 1) false in
    keep.(0) <- true;
    keep.(k) <- true;
    keep.(n) <- true;
    dp ~tol2 c idx keep 0 k;
    dp ~tol2 c idx keep k n;
    keep.(n) <- false;
    let count = Array.fold_left (fun s b -> if b then s + 1 else s) 0 keep in
    let all_collinear () =
      let r = ref true in
      for i = 1 to n - 1 do
        if Predicates.orient (C.x c 0) (C.y c 0) (C.x c k) (C.y c k) (C.x c i) (C.y c i) <> 0 then r := false
      done;
      !r
    in
    if k = 0 || all_collinear () || Predicates.ring_sign c = 0 then [||]
    else if
      count >= 3
      &&
      let idx = kept (Array.sub keep 0 n) Fun.id in
      Predicates.ring_sign (C.of_arrays (Array.map (C.x c) idx) (Array.map (C.y c) idx)) <> 0
    then kept (Array.sub keep 0 n) Fun.id
    else
      (* Only the anchors, or a zero-area result (kept vertices on one line:
         a ring folded flat within the tolerance; or a balanced figure
         eight). *)
      match small with
      | Drop -> [||]
      | Keep_minimum ->
          (* Add the vertex farthest from the line through the anchors, among
             those exactly off that line (one exists: not all collinear), so
             the triangle has a non-zero area. *)
          let x0 = C.x c 0 and y0 = C.y c 0 in
          let dx = float_of_int (C.x c k - x0) and dy = float_of_int (C.y c k - y0) in
          let best = ref (-1) and best_d = ref (-1.) in
          for i = 1 to n - 1 do
            if i <> k
               && Predicates.orient x0 y0 (C.x c k) (C.y c k) (C.x c i) (C.y c i) <> 0
            then begin
              let d =
                Float.abs ((dx *. float_of_int (C.y c i - y0)) -. (dy *. float_of_int (C.x c i - x0)))
              in
              if d > !best_d then begin
                best_d := d;
                best := i
              end
            end
          done;
          (* The triangle (0, k, best), in ring order. *)
          let t = [| 0; k; !best |] in
          Array.sort Int.compare t;
          t
  end

let line_into ~tolerance c b =
  Array.iter (fun i -> Geom.Builder.add b (C.x c i) (C.y c i)) (line ~tolerance c);
  Geom.Builder.end_part b

let polygon ?small ~tolerance (p : Geom.Polygon.t) b =
  let add_ring r idx =
    Array.iter (fun i -> Geom.Builder.add b (C.x r i) (C.y r i)) idx;
    Geom.Builder.end_part b
  in
  let nr = Geom.Polygon.num_rings p in
  if nr = 0 then false
  else begin
    let outer = Geom.Polygon.ring p 0 in
    let idx = ring ?small ~tolerance outer in
    if Array.length idx = 0 then false
    else begin
      add_ring outer idx;
      for k = 1 to nr - 1 do
        let h = Geom.Polygon.ring p k in
        let idx = ring ?small ~tolerance h in
        if Array.length idx > 0 then add_ring h idx
      done;
      Geom.Builder.end_polygon b;
      true
    end
  end
