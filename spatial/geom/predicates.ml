module C = Geom.Coords

let fast_bound = 0x4000_0000 (* 2^30 *)
let float_bound = 0x1p61

let det_sign a b c d =
  if abs a lor abs b lor abs c lor abs d < fast_bound then Int.compare (a * b) (c * d)
  else
    let f = (float_of_int a *. float_of_int b) -. (float_of_int c *. float_of_int d) in
    if Float.abs f < float_bound then Int.compare ((a * b) - (c * d)) 0
    else if f > 0. then 1
    else -1

let orient ax ay bx by cx cy = det_sign (bx - ax) (cy - ay) (by - ay) (cx - ax)

(* Shoelace relative to the first vertex. Native ints wrap modulo 2^63, so
   [w] is the true doubled area modulo 2^63; [f] estimates it with an error
   far below 2^60 (n < 2^24 terms below 2^65 each). *)
let area2_both c =
  let n = C.length c in
  if n < 3 then (0, 0.)
  else begin
    let x0 = C.x c 0 and y0 = C.y c 0 in
    let w = ref 0 and f = ref 0. in
    for i = 1 to n - 2 do
      let ax = C.x c i - x0 and ay = C.y c i - y0 in
      let bx = C.x c (i + 1) - x0 and by = C.y c (i + 1) - y0 in
      w := !w + ((ax * by) - (ay * bx));
      f := !f +. ((float_of_int ax *. float_of_int by) -. (float_of_int ay *. float_of_int bx))
    done;
    (!w, !f)
  end

let signed_area2 c =
  let w, f = area2_both c in
  if Float.abs f >= float_bound then invalid_arg "Predicates.signed_area2: area too large to be exact";
  w

let signed_area2_float c = snd (area2_both c)

let ring_sign c =
  let w, f = area2_both c in
  if Float.abs f < float_bound then Int.compare w 0 else if f > 0. then 1 else -1

let polygon_area2 (p : Geom.Polygon.t) =
  let a = ref 0 in
  for k = 0 to Geom.Polygon.num_rings p - 1 do
    let r = abs (signed_area2 (Geom.Polygon.ring p k)) in
    a := if k = 0 then r else !a - r
  done;
  !a

type bbox = { xmin : int; ymin : int; xmax : int; ymax : int }

let bbox c =
  let n = C.length c in
  if n = 0 then invalid_arg "Predicates.bbox: empty";
  let xmin = ref max_int and ymin = ref max_int and xmax = ref min_int and ymax = ref min_int in
  for i = 0 to n - 1 do
    let x = C.x c i and y = C.y c i in
    if x < !xmin then xmin := x;
    if x > !xmax then xmax := x;
    if y < !ymin then ymin := y;
    if y > !ymax then ymax := y
  done;
  { xmin = !xmin; ymin = !ymin; xmax = !xmax; ymax = !ymax }

let bbox_contains o i = o.xmin <= i.xmin && o.ymin <= i.ymin && i.xmax <= o.xmax && i.ymax <= o.ymax

let bbox_intersects a b =
  a.xmin <= b.xmax && b.xmin <= a.xmax && a.ymin <= b.ymax && b.ymin <= a.ymax

type location = Outside | Boundary | Inside

let between (a : int) (b : int) (c : int) = if a <= b then a <= c && c <= b else b <= c && c <= a

let on_segment px py ax ay bx by =
  between ax bx px && between ay by py && orient ax ay bx by px py = 0

(* Crossing number on the ring scaled by [s] (1 or 2), against point (px, py)
   given in scaled coordinates. Half-open rule on y; exact orientation. *)
let locate_scaled s c px py =
  let n = C.length c in
  if n = 0 then Outside
  else begin
    let inside = ref false and boundary = ref false in
    let i = ref 0 in
    while (not !boundary) && !i < n do
      let j = if !i + 1 = n then 0 else !i + 1 in
      let ax = s * C.x c !i and ay = s * C.y c !i in
      let bx = s * C.x c j and by = s * C.y c j in
      if on_segment px py ax ay bx by then boundary := true
      else if ay > py <> (by > py) then begin
        let o = orient ax ay bx by px py in
        if (ay < by && o > 0) || (ay > by && o < 0) then inside := not !inside
      end;
      incr i
    done;
    if !boundary then Boundary else if !inside then Inside else Outside
  end

let point_in_ring c x y = locate_scaled 1 c x y
let midpoint_in_ring c ax ay bx by = locate_scaled 2 c (ax + bx) (ay + by)

let point_in_polygon p x y =
  let n = Geom.Polygon.num_rings p in
  if n = 0 then Outside
  else
    match point_in_ring (Geom.Polygon.ring p 0) x y with
    | (Outside | Boundary) as l -> l
    | Inside ->
        let rec holes k =
          if k = n then Inside
          else
            match point_in_ring (Geom.Polygon.ring p k) x y with
            | Outside -> holes (k + 1)
            | Boundary -> Boundary
            | Inside -> Outside
        in
        holes 1

let segments_intersect ax ay bx by cx cy dx dy =
  let o1 = orient ax ay bx by cx cy and o2 = orient ax ay bx by dx dy in
  let o3 = orient cx cy dx dy ax ay and o4 = orient cx cy dx dy bx by in
  (o1 * o2 < 0 && o3 * o4 < 0)
  || (o1 = 0 && on_segment cx cy ax ay bx by)
  || (o2 = 0 && on_segment dx dy ax ay bx by)
  || (o3 = 0 && on_segment ax ay cx cy dx dy)
  || (o4 = 0 && on_segment bx by cx cy dx dy)

let segments_cross ax ay bx by cx cy dx dy =
  orient ax ay bx by cx cy * orient ax ay bx by dx dy < 0
  && orient cx cy dx dy ax ay * orient cx cy dx dy bx by < 0

let ring_self_intersects ?budget c =
  (* Remove consecutive duplicates first (indices of distinct vertices). *)
  let n0 = C.length c in
  let idx = Geom.Ints.create ~capacity:(max n0 1) () in
  for i = 0 to n0 - 1 do
    let l = Geom.Ints.length idx in
    if l = 0
       || C.x c (Geom.Ints.get idx (l - 1)) <> C.x c i
       || C.y c (Geom.Ints.get idx (l - 1)) <> C.y c i
    then Geom.Ints.add idx i
  done;
  while
    Geom.Ints.length idx > 1
    &&
    let l = Geom.Ints.length idx in
    let a = Geom.Ints.get idx 0 and b = Geom.Ints.get idx (l - 1) in
    C.x c a = C.x c b && C.y c a = C.y c b
  do
    Geom.Ints.truncate idx (Geom.Ints.length idx - 1)
  done;
  let n = Geom.Ints.length idx in
  if n < 3 then Some false
  else begin
    let budget = match budget with Some b -> b | None -> (64 * n) + 1024 in
    (* The distinct vertices, twice over (so that [vx (e + 2)] needs no modulo), and each
       edge's x extent: computed once (read through the coordinates' accessors, with a
       polymorphic [min], in the sort and the sweep, they were at the top of the profile
       of the areas' assembly). *)
    let xs = Array.init (2 * n) (fun i -> C.x c (Geom.Ints.get idx (i mod n)))
    and ys = Array.init (2 * n) (fun i -> C.y c (Geom.Ints.get idx (i mod n))) in
    let vx i = Array.unsafe_get xs i and vy i = Array.unsafe_get ys i in
    (* Edge e goes from vertex e to vertex e+1. *)
    let order = Array.init n Fun.id in
    let exmins = Array.init n (fun e -> Int.min (vx e) (vx (e + 1)))
    and exmaxs = Array.init n (fun e -> Int.max (vx e) (vx (e + 1))) in
    let exmin e = Array.unsafe_get exmins e and exmax e = Array.unsafe_get exmaxs e in
    Array.sort (fun a b -> Int.compare (exmin a) (exmin b)) order;
    let work = ref 0 and found = ref false and gave_up = ref false in
    (* Adjacent edges e and e+1 overlap iff they are collinear and turn back. *)
    for e = 0 to n - 1 do
      let ax = vx e and ay = vy e and bx = vx (e + 1) and by = vy (e + 1) in
      let cx = vx (e + 2) and cy = vy (e + 2) in
      if orient ax ay bx by cx cy = 0
         && det_sign (bx - ax) (cx - bx) (-(by - ay)) (cy - by) < 0
      then found := true
    done;
    let i = ref 0 in
    while (not !found) && (not !gave_up) && !i < n do
      let e = order.(!i) in
      let xmax = exmax e in
      let j = ref (!i + 1) in
      while (not !found) && (not !gave_up) && !j < n && exmin order.(!j) <= xmax do
        let f = order.(!j) in
        incr work;
        if !work > budget then gave_up := true
        else begin
          let adjacent = (e + 1) mod n = f || (f + 1) mod n = e in
          if (not adjacent)
             && segments_intersect (vx e) (vy e) (vx (e + 1)) (vy (e + 1)) (vx f) (vy f) (vx (f + 1))
                  (vy (f + 1))
          then found := true
        end;
        incr j
      done;
      incr i
    done;
    if !found then Some true else if !gave_up then None else Some false
  end
