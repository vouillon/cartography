(* Tiles of side [s] met by the interval [lo, hi]: those whose half-open range meets it,
   at least one. *)
let span s lo hi =
  let i0 = Float.to_int (Float.floor (lo /. s)) in
  let i1 = Float.to_int (Float.ceil (hi /. s)) - 1 in
  if i1 < i0 then 1 else i1 - i0 + 1

let min3 a b c = Float.min a (Float.min b c)
let max3 a b c = Float.max a (Float.max b c)

let bbox s ax ay bx by cx cy =
  span s (min3 ax bx cx) (max3 ax bx cx)
  * span s (min3 ay by cy) (max3 ay by cy)

let exact s ax ay bx by cx cy =
  let ymin = min3 ay by cy and ymax = max3 ay by cy in
  let r0 = Float.to_int (Float.floor (ymin /. s)) in
  let r1 = max r0 (Float.to_int (Float.ceil (ymax /. s)) - 1) in
  let count = ref 0 in
  for r = r0 to r1 do
    let y0 = Float.max ymin (float r *. s)
    and y1 = Float.min ymax (float (r + 1) *. s) in
    let xmin = ref infinity and xmax = ref neg_infinity in
    let take x =
      if x < !xmin then xmin := x;
      if x > !xmax then xmax := x
    in
    let edge px py qx qy =
      let lo = Float.min py qy and hi = Float.max py qy in
      if hi >= y0 && lo <= y1 then
        if py = qy then begin
          take px;
          take qx
        end
        else begin
          let at y = px +. ((y -. py) *. (qx -. px) /. (qy -. py)) in
          take (at (Float.max y0 lo));
          take (at (Float.min y1 hi))
        end
    in
    edge ax ay bx by;
    edge bx by cx cy;
    edge cx cy ax ay;
    if !xmin <= !xmax then count := !count + span s !xmin !xmax
  done;
  !count

(* Area of the triangle clipped to a box (Sutherland–Hodgman, one side at a time). *)
let clipped_area x0 y0 x1 y1 pts =
  let clip inside cut poly =
    let n = List.length poly in
    if n = 0 then []
    else begin
      let a = Array.of_list poly in
      let out = ref [] in
      for i = 0 to n - 1 do
        let p = a.(i) and q = a.((i + 1) mod n) in
        let ip = inside p and iq = inside q in
        if ip then out := p :: !out;
        if ip <> iq then out := cut p q :: !out
      done;
      List.rev !out
    end
  in
  let cut_x x (px, py) (qx, qy) =
    (x, py +. ((x -. px) *. (qy -. py) /. (qx -. px)))
  in
  let cut_y y (px, py) (qx, qy) =
    (px +. ((y -. py) *. (qx -. px) /. (qy -. py)), y)
  in
  let poly = clip (fun (x, _) -> x >= x0) (cut_x x0) pts in
  let poly = clip (fun (x, _) -> x <= x1) (cut_x x1) poly in
  let poly = clip (fun (_, y) -> y >= y0) (cut_y y0) poly in
  let poly = clip (fun (_, y) -> y <= y1) (cut_y y1) poly in
  let a = Array.of_list poly in
  let n = Array.length a in
  let s = ref 0. in
  for i = 0 to n - 1 do
    let px, py = a.(i) and qx, qy = a.((i + 1) mod n) in
    s := !s +. ((px *. qy) -. (qx *. py))
  done;
  Float.abs !s /. 2.

let brute s ax ay bx by cx cy =
  let c0 = Float.to_int (Float.floor (min3 ax bx cx /. s))
  and c1 = Float.to_int (Float.floor (max3 ax bx cx /. s)) in
  let r0 = Float.to_int (Float.floor (min3 ay by cy /. s))
  and r1 = Float.to_int (Float.floor (max3 ay by cy /. s)) in
  let count = ref 0 in
  for r = r0 to r1 do
    for c = c0 to c1 do
      let a =
        clipped_area
          (float c *. s)
          (float r *. s)
          (float (c + 1) *. s)
          (float (r + 1) *. s)
          [ (ax, ay); (bx, by); (cx, cy) ]
      in
      if a > 1e-12 *. s *. s then incr count
    done
  done;
  !count

type shape = {
  min_angle : float;
  aspect : float;
  perimeter : float;
  area : float;
}

let shape ax ay bx by cx cy =
  let cross = ((bx -. ax) *. (cy -. ay)) -. ((cx -. ax) *. (by -. ay)) in
  let area = Float.abs cross /. 2. in
  let angle px py qx qy rx ry =
    (* At p, between q and r. *)
    let ux = qx -. px and uy = qy -. py and vx = rx -. px and vy = ry -. py in
    Float.atan2 (Float.abs ((ux *. vy) -. (uy *. vx))) ((ux *. vx) +. (uy *. vy))
  in
  let m =
    min3 (angle ax ay bx by cx cy) (angle bx by cx cy ax ay)
      (angle cx cy ax ay bx by)
  in
  let l a b c d = Float.hypot (c -. a) (d -. b) in
  let la = l ax ay bx by and lb = l bx by cx cy and lc = l cx cy ax ay in
  let lmax = max3 la lb lc in
  {
    min_angle = m *. 180. /. Float.pi;
    aspect = (if area > 0. then lmax *. lmax /. (2. *. area) else infinity);
    perimeter = la +. lb +. lc;
    area;
  }
