let max_span = 1 lsl 24

let orient ax ay bx by cx cy =
  let d = ((bx - ax) * (cy - ay)) - ((cx - ax) * (by - ay)) in
  if d > 0 then 1 else if d < 0 then -1 else 0

(* The determinant |adx ady alift; bdx bdy blift; cdx cdy clift| with p - d differences
   below 2^24: the lifts and the 2x2 minors are below 2^49 (exact native ints, and exact
   as floats); each of the three products is below 2^98. Its float evaluation from those
   exact terms has an error below 3 eps (|p1| + |p2| + |p3|) (one rounding per product,
   two for the sum), eps = 2^-53; the bound used, 2e-15 times the sum, is above it. When
   the float is beyond the bound its sign is the true sign. Otherwise the true value is
   below 2 bound <= 2^52 in magnitude, and the products and sum computed in native ints,
   which wrap modulo 2^63, give it exactly. *)
let incircle ax ay bx by cx cy dx dy =
  let adx = ax - dx
  and ady = ay - dy
  and bdx = bx - dx
  and bdy = by - dy
  and cdx = cx - dx
  and cdy = cy - dy in
  let big v = v >= max_span || v <= -max_span in
  if big adx || big ady || big bdx || big bdy || big cdx || big cdy then
    invalid_arg "Lawson.incircle: coordinate difference beyond max_span";
  let alift = (adx * adx) + (ady * ady)
  and blift = (bdx * bdx) + (bdy * bdy)
  and clift = (cdx * cdx) + (cdy * cdy) in
  let bc = (bdx * cdy) - (bdy * cdx)
  and ca = (cdx * ady) - (cdy * adx)
  and ab = (adx * bdy) - (ady * bdx) in
  let p1 = float alift *. float bc
  and p2 = float blift *. float ca
  and p3 = float clift *. float ab in
  let f = p1 +. p2 +. p3 in
  let bound = 2e-15 *. (Float.abs p1 +. Float.abs p2 +. Float.abs p3) in
  if f > bound then 1
  else if f < -.bound then -1
  else begin
    let d = (alift * bc) + (blift * ca) + (clift * ab) in
    if d > 0 then 1 else if d < 0 then -1 else 0
  end

type stats = {
  mutable flips : int;
  mutable skipped_orientation : int;
  mutable skipped_overlap : int;
}

let stats () = { flips = 0; skipped_orientation = 0; skipped_overlap = 0 }

let check_span ~xs ~ys tris =
  if Array.length tris > 0 then begin
    let x0 = ref max_int
    and x1 = ref min_int
    and y0 = ref max_int
    and y1 = ref min_int in
    Array.iter
      (fun v ->
        let x = xs.(v) and y = ys.(v) in
        if x < !x0 then x0 := x;
        if x > !x1 then x1 := x;
        if y < !y0 then y0 := y;
        if y > !y1 then y1 := y)
      tris;
    if !x1 - !x0 >= max_span || !y1 - !y0 >= max_span then
      invalid_arg "Lawson.flip: vertices span max_span or more"
  end

(* Half-edges: directed (a, b) -> the triangle holding it; [dup]: those found twice. *)
let half_edges ~n tris =
  let nt = Array.length tris / 3 in
  let h = Hashtbl.create ((3 * nt) + 1) and dup = Hashtbl.create 8 in
  for t = 0 to nt - 1 do
    for i = 0 to 2 do
      let a = tris.((3 * t) + i) and b = tris.((3 * t) + ((i + 1) mod 3)) in
      let k = (a * n) + b in
      if Hashtbl.mem h k then Hashtbl.replace dup k ()
      else Hashtbl.replace h k t
    done
  done;
  (h, dup)

(* The vertex of triangle [t] after the directed edge (a, b) of it. *)
let third tris t a b =
  let o = 3 * t in
  let v0 = tris.(o) and v1 = tris.(o + 1) and v2 = tris.(o + 2) in
  if v0 = a && v1 = b then v2
  else if v1 = a && v2 = b then v0
  else if v2 = a && v0 = b then v1
  else invalid_arg "Lawson.third"

type verdict =
  | Flip of int * int * int * int
  | No_pair
  | Overlap
  | Orientation
  | Keep

(* What [flip] does with the edge (a, b). *)
let examine ~xs ~ys ~n tris h dup constrained a b =
  match
    (Hashtbl.find_opt h ((a * n) + b), Hashtbl.find_opt h ((b * n) + a))
  with
  | Some t1, Some t2 when t1 <> t2 ->
      if Hashtbl.mem dup ((a * n) + b) || Hashtbl.mem dup ((b * n) + a) then
        Overlap
      else if constrained a b || constrained b a then Keep
      else begin
        let c = third tris t1 a b and d = third tris t2 b a in
        let o x y z = orient xs.(x) ys.(x) xs.(y) ys.(y) xs.(z) ys.(z) in
        if o a b c <= 0 || o b a d <= 0 then Orientation
        else if c = d || o a d c <= 0 || o d b c <= 0 then Keep
        else if Hashtbl.mem h ((c * n) + d) || Hashtbl.mem h ((d * n) + c) then
          (* The new diagonal is already an edge elsewhere: overlapping input. *)
          Keep
        else if
          incircle xs.(a) ys.(a) xs.(b) ys.(b) xs.(c) ys.(c) xs.(d) ys.(d) > 0
        then Flip (t1, t2, c, d)
        else Keep
      end
  | _ -> No_pair

let flip ?(constrained = fun _ _ -> false) ?stats ~xs ~ys tris =
  check_span ~xs ~ys tris;
  let n = Array.length xs in
  let nt = Array.length tris / 3 in
  let h, dup = half_edges ~n tris in
  let st =
    match stats with
    | Some s -> s
    | None -> { flips = 0; skipped_orientation = 0; skipped_overlap = 0 }
  in
  st.skipped_overlap <- st.skipped_overlap + Hashtbl.length dup;
  (* The stack of edges to examine, as pairs. *)
  let stack = ref (Array.make (2 * ((3 * nt) + 4)) 0) and sp = ref 0 in
  let push a b =
    if !sp + 2 > Array.length !stack then begin
      let s = Array.make (2 * Array.length !stack) 0 in
      Array.blit !stack 0 s 0 !sp;
      stack := s
    end;
    !stack.(!sp) <- a;
    !stack.(!sp + 1) <- b;
    sp := !sp + 2
  in
  for t = 0 to nt - 1 do
    for i = 0 to 2 do
      let a = tris.((3 * t) + i) and b = tris.((3 * t) + ((i + 1) mod 3)) in
      if a < b && Hashtbl.mem h ((b * n) + a) then begin
        (match examine ~xs ~ys ~n tris h dup constrained a b with
        | Orientation -> st.skipped_orientation <- st.skipped_orientation + 1
        | _ -> ());
        push a b
      end
    done
  done;
  let flips = ref 0 in
  let cap = (nt * nt) + 1000 in
  while !sp > 0 do
    sp := !sp - 2;
    let a = !stack.(!sp) and b = !stack.(!sp + 1) in
    match examine ~xs ~ys ~n tris h dup constrained a b with
    | Flip (t1, t2, c, d) ->
        incr flips;
        if !flips > cap then failwith "Lawson.flip: too many flips";
        tris.(3 * t1) <- a;
        tris.((3 * t1) + 1) <- d;
        tris.((3 * t1) + 2) <- c;
        tris.(3 * t2) <- d;
        tris.((3 * t2) + 1) <- b;
        tris.((3 * t2) + 2) <- c;
        Hashtbl.remove h ((a * n) + b);
        Hashtbl.remove h ((b * n) + a);
        List.iter
          (fun (u, v, t) -> Hashtbl.replace h ((u * n) + v) t)
          [
            (a, d, t1);
            (d, c, t1);
            (c, a, t1);
            (d, b, t2);
            (b, c, t2);
            (c, d, t2);
          ];
        push a d;
        push d b;
        push b c;
        push c a
    | No_pair | Overlap | Orientation | Keep -> ()
  done;
  st.flips <- st.flips + !flips;
  !flips

let violations ~xs ~ys tris =
  let n = Array.length xs in
  let h, dup = half_edges ~n tris in
  let count = ref 0 in
  for t = 0 to (Array.length tris / 3) - 1 do
    for i = 0 to 2 do
      let a = tris.((3 * t) + i) and b = tris.((3 * t) + ((i + 1) mod 3)) in
      if a < b then
        match examine ~xs ~ys ~n tris h dup (fun _ _ -> false) a b with
        | Flip _ -> incr count
        | _ -> ()
    done
  done;
  !count
