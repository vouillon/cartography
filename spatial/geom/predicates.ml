module C = Geom.Coords

let fast_bound = 0x4000_0000 (* 2^30 *)
let float_bound = 0x1p61

let[@inline] det_sign a b c d =
  if abs a lor abs b lor abs c lor abs d < fast_bound then
    let p = a * b and q = c * d in
    if p < q then -1 else if p > q then 1 else 0
  else
    let f =
      (float_of_int a *. float_of_int b) -. (float_of_int c *. float_of_int d)
    in
    if Float.abs f <. float_bound then
      let diff = (a * b) - (c * d) in
      if diff < 0 then -1 else if diff > 0 then 1 else 0
    else if f >. 0. then 1
    else -1

let[@inline] orient ax ay bx by cx cy =
  det_sign (bx - ax) (cy - ay) (by - ay) (cx - ax)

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
      f :=
        !f
        +. ((float_of_int ax *. float_of_int by)
           -. (float_of_int ay *. float_of_int bx))
    done;
    (!w, !f)
  end

let signed_area2 c =
  let w, f = area2_both c in
  if Float.abs f >=. float_bound then
    invalid_arg "Predicates.signed_area2: area too large to be exact";
  w

let signed_area2_float c = snd (area2_both c)

let ring_sign c =
  let w, f = area2_both c in
  if Float.abs f <. float_bound then Int.compare w 0
  else if f >. 0. then 1
  else -1

let ring_sign_arrays xs ys n =
  if n < 3 then 0
  else begin
    let x0 = Array.unsafe_get xs 0 and y0 = Array.unsafe_get ys 0 in
    let w = ref 0 and f = ref 0. in
    for i = 1 to n - 2 do
      let ax = Array.unsafe_get xs i - x0 and ay = Array.unsafe_get ys i - y0 in
      let bx = Array.unsafe_get xs (i + 1) - x0
      and by = Array.unsafe_get ys (i + 1) - y0 in
      w := !w + ((ax * by) - (ay * bx));
      f :=
        !f
        +. ((float_of_int ax *. float_of_int by)
           -. (float_of_int ay *. float_of_int bx))
    done;
    if Float.abs !f <. float_bound then Int.compare !w 0
    else if !f >. 0. then 1
    else -1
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
  let xmin = ref max_int
  and ymin = ref max_int
  and xmax = ref min_int
  and ymax = ref min_int in
  for i = 0 to n - 1 do
    let x = C.x c i and y = C.y c i in
    if x < !xmin then xmin := x;
    if x > !xmax then xmax := x;
    if y < !ymin then ymin := y;
    if y > !ymax then ymax := y
  done;
  { xmin = !xmin; ymin = !ymin; xmax = !xmax; ymax = !ymax }

let bbox_contains o i =
  o.xmin <= i.xmin && o.ymin <= i.ymin && i.xmax <= o.xmax && i.ymax <= o.ymax

let bbox_intersects a b =
  a.xmin <= b.xmax && b.xmin <= a.xmax && a.ymin <= b.ymax && b.ymin <= a.ymax

type location = Outside | Boundary | Inside

let between (a : int) (b : int) (c : int) =
  if a <= b then a <= c && c <= b else b <= c && c <= a

let on_segment px py ax ay bx by =
  between ax bx px && between ay by py && orient ax ay bx by px py = 0

external rust_locate_scaled_i32 :
  Geom.int32s ->
  Geom.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmg_locate_scaled_i32_byte" "caml_osmg_locate_scaled_i32"
[@@noalloc]

(* Crossing number on the ring scaled by [s] (1 or 2), against point (px, py)
   given in scaled coordinates. Half-open rule on y; exact orientation. *)
let locate_scaled s (c : C.t) px py =
  if C.length c = 0 then Outside
  else
    match rust_locate_scaled_i32 c.xs c.ys s px py with
    | 0 -> Outside
    | 1 -> Boundary
    | _ -> Inside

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

external rust_ring_self_intersects_tagged :
  int array ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmg_ring_self_intersects_tagged_byte"
    "caml_osmg_ring_self_intersects_tagged"
[@@noalloc]

external rust_ring_self_intersects_tagged_rel :
  int array -> int array -> int -> int -> int
  = "caml_osmg_ring_self_intersects_tagged_rel"

external rust_ring_self_intersects_i32 :
  Geom.int32s -> Geom.int32s -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmg_ring_self_intersects_i32_byte"
    "caml_osmg_ring_self_intersects_i32"
[@@noalloc]

external rust_ring_self_intersects_i32_rel :
  Geom.int32s -> Geom.int32s -> int -> int
  = "caml_osmg_ring_self_intersects_i32_rel"

let adj_spike ax ay bx by cx cy o =
  o = 0 && det_sign (bx - ax) (cx - bx) (-(by - ay)) (cy - by) < 0

let decode_sweep_res = function 0 -> Some false | 1 -> Some true | _ -> None

let ring_self_intersects_arrays ?budget xs ys n =
  if n < 3 then Some false
  else if Option.is_none budget && n = 3 then
    let o =
      orient (Array.unsafe_get xs 0) (Array.unsafe_get ys 0)
        (Array.unsafe_get xs 1) (Array.unsafe_get ys 1) (Array.unsafe_get xs 2)
        (Array.unsafe_get ys 2)
    in
    Some (o = 0)
  else if Option.is_none budget && n = 4 then begin
    let x0 = Array.unsafe_get xs 0 and y0 = Array.unsafe_get ys 0 in
    let x1 = Array.unsafe_get xs 1 and y1 = Array.unsafe_get ys 1 in
    let x2 = Array.unsafe_get xs 2 and y2 = Array.unsafe_get ys 2 in
    let x3 = Array.unsafe_get xs 3 and y3 = Array.unsafe_get ys 3 in
    let o0 = orient x0 y0 x1 y1 x2 y2 in
    let o1 = orient x1 y1 x2 y2 x3 y3 in
    let o2 = orient x2 y2 x3 y3 x0 y0 in
    let o3 = orient x3 y3 x0 y0 x1 y1 in
    if
      (o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0)
      || (o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0)
    then Some false
    else
      Some
        (adj_spike x0 y0 x1 y1 x2 y2 o0
        || adj_spike x1 y1 x2 y2 x3 y3 o1
        || adj_spike x2 y2 x3 y3 x0 y0 o2
        || adj_spike x3 y3 x0 y0 x1 y1 o3
        || segments_intersect x0 y0 x1 y1 x2 y2 x3 y3
        || segments_intersect x1 y1 x2 y2 x3 y3 x0 y0)
  end
  else
    let b = match budget with Some b -> max 0 b | None -> -1 in
    let r =
      if n >= 512 then rust_ring_self_intersects_tagged_rel xs ys n b
      else rust_ring_self_intersects_tagged xs ys n b
    in
    decode_sweep_res r

let ring_self_intersects ?budget (c : C.t) =
  let n0 = C.length c in
  if n0 < 3 then Some false
  else
    let b = match budget with Some b -> max 0 b | None -> -1 in
    let r =
      if n0 >= 512 then rust_ring_self_intersects_i32_rel c.xs c.ys b
      else rust_ring_self_intersects_i32 c.xs c.ys b
    in
    decode_sweep_res r
