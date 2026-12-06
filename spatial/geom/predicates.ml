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

let ring_sign_arrays xs ys n =
  if n < 3 then 0
  else begin
    let x0 = Array.unsafe_get xs 0 and y0 = Array.unsafe_get ys 0 in
    let w = ref 0 and f = ref 0. in
    for i = 1 to n - 2 do
      let ax = Array.unsafe_get xs i - x0 and ay = Array.unsafe_get ys i - y0 in
      let bx = Array.unsafe_get xs (i + 1) - x0 and by = Array.unsafe_get ys (i + 1) - y0 in
      w := !w + ((ax * by) - (ay * bx));
      f := !f +. ((float_of_int ax *. float_of_int by) -. (float_of_int ay *. float_of_int bx))
    done;
    if Float.abs !f < float_bound then Int.compare !w 0 else if !f > 0. then 1 else -1
  end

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

type sweep_scratch = {
  mutable s_xs : int array;
  mutable s_ys : int array;
  mutable s_order : int array;
  mutable s_exmins : int array;
  mutable s_exmaxs : int array;
}

let sweep_dls : sweep_scratch Domain.DLS.key =
  Domain.DLS.new_key (fun () ->
      {
        s_xs = Array.make 64 0;
        s_ys = Array.make 64 0;
        s_order = Array.make 32 0;
        s_exmins = Array.make 32 0;
        s_exmaxs = Array.make 32 0;
      })

let ensure_sweep n =
  let s = Domain.DLS.get sweep_dls in
  if Array.length s.s_exmins < n then begin
    let cap = max n (2 * Array.length s.s_exmins) in
    s.s_xs <- Array.make (2 * cap) 0;
    s.s_ys <- Array.make (2 * cap) 0;
    s.s_order <- Array.make cap 0;
    s.s_exmins <- Array.make cap 0;
    s.s_exmaxs <- Array.make cap 0
  end;
  s

let adj_spike ax ay bx by cx cy o =
  o = 0 && det_sign (bx - ax) (cx - bx) (-(by - ay)) (cy - by) < 0

let ring_self_intersects_sweep ?budget s n =
  let xs = s.s_xs and ys = s.s_ys in
  let vx i = Array.unsafe_get xs i and vy i = Array.unsafe_get ys i in
  if budget = None && n = 3 then
    let o = orient (vx 0) (vy 0) (vx 1) (vy 1) (vx 2) (vy 2) in
    Some (o = 0)
  else if budget = None && n = 4 then begin
    let x0 = vx 0 and y0 = vy 0 and x1 = vx 1 and y1 = vy 1 in
    let x2 = vx 2 and y2 = vy 2 and x3 = vx 3 and y3 = vy 3 in
    let o0 = orient x0 y0 x1 y1 x2 y2 in
    let o1 = orient x1 y1 x2 y2 x3 y3 in
    let o2 = orient x2 y2 x3 y3 x0 y0 in
    let o3 = orient x3 y3 x0 y0 x1 y1 in
    if (o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0) || (o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0) then
      Some false
    else
      Some
        (adj_spike x0 y0 x1 y1 x2 y2 o0
        || adj_spike x1 y1 x2 y2 x3 y3 o1
        || adj_spike x2 y2 x3 y3 x0 y0 o2
        || adj_spike x3 y3 x0 y0 x1 y1 o3
        || segments_intersect x0 y0 x1 y1 x2 y2 x3 y3
        || segments_intersect x1 y1 x2 y2 x3 y3 x0 y0)
  end
  else begin
    let budget = match budget with Some b -> b | None -> (64 * n) + 1024 in
    let exmins = s.s_exmins and exmaxs = s.s_exmaxs in
    let exmin e = Array.unsafe_get exmins e and exmax e = Array.unsafe_get exmaxs e in
    for e = 0 to n - 1 do
      let a = vx e and b = vx (e + 1) in
      Array.unsafe_set exmins e (if a <= b then a else b);
      Array.unsafe_set exmaxs e (if a >= b then a else b)
    done;
    let order =
      if n <= 24 then begin
        let ord = s.s_order in
        for i = 0 to n - 1 do
          Array.unsafe_set ord i i
        done;
        for i = 1 to n - 1 do
          let key = Array.unsafe_get ord i in
          let kmin = exmin key in
          let j = ref (i - 1) in
          while !j >= 0 && exmin (Array.unsafe_get ord !j) > kmin do
            Array.unsafe_set ord (!j + 1) (Array.unsafe_get ord !j);
            decr j
          done;
          Array.unsafe_set ord (!j + 1) key
        done;
        ord
      end
      else begin
        let ord = Array.init n Fun.id in
        Array.sort (fun a b -> Int.compare (exmin a) (exmin b)) ord;
        ord
      end
    in
    let work = ref 0 and found = ref false and gave_up = ref false in
    for e = 0 to n - 1 do
      let ax = vx e and ay = vy e and bx = vx (e + 1) and by = vy (e + 1) in
      let cx = vx (e + 2) and cy = vy (e + 2) in
      let o = orient ax ay bx by cx cy in
      if adj_spike ax ay bx by cx cy o then found := true
    done;
    let i = ref 0 in
    while (not !found) && (not !gave_up) && !i < n do
      let e = Array.unsafe_get order !i in
      let xmax = exmax e in
      let j = ref (!i + 1) in
      while (not !found) && (not !gave_up) && !j < n && exmin (Array.unsafe_get order !j) <= xmax do
        let f = Array.unsafe_get order !j in
        incr work;
        if !work > budget then gave_up := true
        else begin
          let adjacent = (e + 1 = f) || (f + 1 = e) || (e = 0 && f = n - 1) || (f = 0 && e = n - 1) in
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

let ring_self_intersects_arrays ?budget xs ys n =
  if n < 3 then Some false
  else if budget = None && n = 3 then
    let o =
      orient (Array.unsafe_get xs 0) (Array.unsafe_get ys 0) (Array.unsafe_get xs 1)
        (Array.unsafe_get ys 1) (Array.unsafe_get xs 2) (Array.unsafe_get ys 2)
    in
    Some (o = 0)
  else if budget = None && n = 4 then begin
    let x0 = Array.unsafe_get xs 0 and y0 = Array.unsafe_get ys 0 in
    let x1 = Array.unsafe_get xs 1 and y1 = Array.unsafe_get ys 1 in
    let x2 = Array.unsafe_get xs 2 and y2 = Array.unsafe_get ys 2 in
    let x3 = Array.unsafe_get xs 3 and y3 = Array.unsafe_get ys 3 in
    let o0 = orient x0 y0 x1 y1 x2 y2 in
    let o1 = orient x1 y1 x2 y2 x3 y3 in
    let o2 = orient x2 y2 x3 y3 x0 y0 in
    let o3 = orient x3 y3 x0 y0 x1 y1 in
    if (o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0) || (o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0) then
      Some false
    else
      Some
        (adj_spike x0 y0 x1 y1 x2 y2 o0
        || adj_spike x1 y1 x2 y2 x3 y3 o1
        || adj_spike x2 y2 x3 y3 x0 y0 o2
        || adj_spike x3 y3 x0 y0 x1 y1 o3
        || segments_intersect x0 y0 x1 y1 x2 y2 x3 y3
        || segments_intersect x1 y1 x2 y2 x3 y3 x0 y0)
  end
  else begin
    let s = ensure_sweep n in
    let sxs = s.s_xs and sys = s.s_ys in
    for i = 0 to n - 1 do
      let x = Array.unsafe_get xs i and y = Array.unsafe_get ys i in
      Array.unsafe_set sxs i x;
      Array.unsafe_set sys i y;
      Array.unsafe_set sxs (n + i) x;
      Array.unsafe_set sys (n + i) y
    done;
    ring_self_intersects_sweep ?budget s n
  end

let ring_self_intersects ?budget c =
  let n0 = C.length c in
  if n0 < 3 then Some false
  else begin
    (* Fast check: most rings already have no consecutive duplicates. *)
    let s = ensure_sweep n0 in
    let sxs = s.s_xs and sys = s.s_ys in
    let n = ref 0 in
    for i = 0 to n0 - 1 do
      let x = C.x c i and y = C.y c i in
      let l = !n in
      if l = 0 || Array.unsafe_get sxs (l - 1) <> x || Array.unsafe_get sys (l - 1) <> y then begin
        Array.unsafe_set sxs l x;
        Array.unsafe_set sys l y;
        n := l + 1
      end
    done;
    while
      !n > 1
      && Array.unsafe_get sxs 0 = Array.unsafe_get sxs (!n - 1)
      && Array.unsafe_get sys 0 = Array.unsafe_get sys (!n - 1)
    do
      decr n
    done;
    let n = !n in
    if n < 3 then Some false
    else begin
      for i = 0 to n - 1 do
        Array.unsafe_set sxs (n + i) (Array.unsafe_get sxs i);
        Array.unsafe_set sys (n + i) (Array.unsafe_get sys i)
      done;
      ring_self_intersects_sweep ?budget s n
    end
  end
