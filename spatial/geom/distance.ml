module C = Geom.Coords

let point_point2 ~kx x y x' y' =
  let dx = float_of_int (x' - x) *. kx and dy = float_of_int (y' - y) in
  (dx *. dx) +. (dy *. dy)

let point_box2 ~kx x y (b : Predicates.bbox) =
  let gap v lo hi = if v < lo then lo - v else if v > hi then v - hi else 0 in
  let dx = float_of_int (gap x b.xmin b.xmax) *. kx
  and dy = float_of_int (gap y b.ymin b.ymax) in
  (dx *. dx) +. (dy *. dy)

let lower_bound d = d *. (1. -. 1e-9)

let point_segment2 ~kx px py ax ay bx by =
  let dx = float_of_int (bx - ax) *. kx and dy = float_of_int (by - ay) in
  let wx = float_of_int (px - ax) *. kx and wy = float_of_int (py - ay) in
  let len2 = (dx *. dx) +. (dy *. dy) in
  let dot = (wx *. dx) +. (wy *. dy) in
  if len2 =. 0. || dot <=. 0. then (wx *. wx) +. (wy *. wy)
  else if dot >=. len2 then
    let ex = wx -. dx and ey = wy -. dy in
    (ex *. ex) +. (ey *. ey)
  else
    let t = dot /. len2 in
    let ex = wx -. (t *. dx) and ey = wy -. (t *. dy) in
    (ex *. ex) +. (ey *. ey)

(* Smallest distance to the segments (v_i, v_{i+1}), i < last, plus the closing segment
   when [closed]. *)
let edges2 ~kx ~closed px py (c : C.t) =
  let n = C.length c in
  if n = 0 then invalid_arg "Distance: empty line or ring";
  if n = 1 then point_point2 ~kx px py (C.x c 0) (C.y c 0)
  else begin
    let best = ref infinity in
    let last = if closed then n - 1 else n - 2 in
    for i = 0 to last do
      let j = if i = n - 1 then 0 else i + 1 in
      let d =
        point_segment2 ~kx px py (C.x c i) (C.y c i) (C.x c j) (C.y c j)
      in
      if d <. !best then best := d
    done;
    !best
  end

let point_line2 ~kx px py c = edges2 ~kx ~closed:false px py c
let point_ring_boundary2 ~kx px py c = edges2 ~kx ~closed:true px py c

let point_polygon2 ~kx px py (p : Geom.Polygon.t) =
  match Predicates.point_in_polygon p px py with
  | Inside | Boundary -> 0.
  | Outside ->
      let best = ref infinity in
      for k = 0 to Geom.Polygon.num_rings p - 1 do
        let r = Geom.Polygon.ring p k in
        if C.length r > 0 then
          best := Float.min !best (point_ring_boundary2 ~kx px py r)
      done;
      !best

let point_multi_polygon2 ~kx px py (m : Geom.Multi_polygon.t) =
  let best = ref infinity in
  for p = 0 to Geom.Multi_polygon.num_polygons m - 1 do
    best :=
      Float.min !best
        (point_polygon2 ~kx px py (Geom.Multi_polygon.polygon m p))
  done;
  !best
