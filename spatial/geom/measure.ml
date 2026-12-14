module C = Geom.Coords

let a = 6378137.
let f = 1. /. 298.257223563
let b = a *. (1. -. f)
let e2 = f *. (2. -. f)
let e = sqrt e2
let deg = Float.pi /. 180.
let unit = deg *. 1e-7 (* radians per coordinate unit *)

(* q(phi) of the authalic latitude (Snyder, Map Projections, eq. 3-12). *)
let q sinphi =
  let es = e *. sinphi in
  (1. -. e2)
  *. ((sinphi /. (1. -. (es *. es)))
     -. (1. /. (2. *. e) *. log ((1. -. es) /. (1. +. es))))

let qp = q 1.
let rq = a *. sqrt (qp /. 2.)

(* tan(beta/2) where beta is the authalic latitude of fixed-point y. *)
let tan_half_beta y =
  let s = q (sin (float_of_int y *. unit)) /. qp in
  let s = Float.max (-1.) (Float.min 1. s) in
  tan (asin s /. 2.)

let ring_area_m2 c =
  let n = C.length c in
  if n < 3 then 0.
  else begin
    let sum = ref 0. in
    let x0 = ref (C.x c (n - 1)) and t0 = ref (tan_half_beta (C.y c (n - 1))) in
    for i = 0 to n - 1 do
      let x1 = C.x c i and t1 = tan_half_beta (C.y c i) in
      let dl = float_of_int (x1 - !x0) *. unit in
      sum :=
        !sum +. (2. *. atan2 (tan (dl /. 2.) *. (!t0 +. t1)) (1. +. (!t0 *. t1)));
      x0 := x1;
      t0 := t1
    done;
    (* Each term is the signed area between the edge and the equator, so a
       CCW ring sums to minus its area. *)
    -. !sum *. rq *. rq
  end

let polygon_area_m2 (p : Geom.Polygon.t) =
  let r = ref 0. in
  for k = 0 to Geom.Polygon.num_rings p - 1 do
    let s = Float.abs (ring_area_m2 (Geom.Polygon.ring p k)) in
    r := if k = 0 then s else !r -. s
  done;
  !r

let multi_polygon_area_m2 m =
  let r = ref 0. in
  for p = 0 to Geom.Multi_polygon.num_polygons m - 1 do
    r := !r +. polygon_area_m2 (Geom.Multi_polygon.polygon m p)
  done;
  !r

let mean_radius = 6371008.8

let haversine_m x1 y1 x2 y2 =
  let p1 = float_of_int y1 *. unit and p2 = float_of_int y2 *. unit in
  let dp = float_of_int (y2 - y1) *. unit
  and dl = float_of_int (x2 - x1) *. unit in
  let h =
    (sin (dp /. 2.) ** 2.) +. (cos p1 *. cos p2 *. (sin (dl /. 2.) ** 2.))
  in
  2. *. mean_radius *. asin (sqrt (Float.min 1. h))

(* Vincenty's inverse formula, as in T. Vincenty (1975), with the usual
   coincident-point and equatorial-line special cases. *)
let vincenty x1 y1 x2 y2 =
  let l = float_of_int (x2 - x1) *. unit in
  let u1 = atan ((1. -. f) *. tan (float_of_int y1 *. unit)) in
  let u2 = atan ((1. -. f) *. tan (float_of_int y2 *. unit)) in
  let su1 = sin u1 and cu1 = cos u1 and su2 = sin u2 and cu2 = cos u2 in
  let rec iterate lambda k =
    let sl = sin lambda and cl = cos lambda in
    let sin_sigma =
      sqrt (((cu2 *. sl) ** 2.) +. (((cu1 *. su2) -. (su1 *. cu2 *. cl)) ** 2.))
    in
    if sin_sigma =. 0. then Some 0.
    else begin
      let cos_sigma = (su1 *. su2) +. (cu1 *. cu2 *. cl) in
      let sigma = atan2 sin_sigma cos_sigma in
      let sin_alpha = cu1 *. cu2 *. sl /. sin_sigma in
      let cos2_alpha = 1. -. (sin_alpha *. sin_alpha) in
      let cos_2sm =
        if cos2_alpha =. 0. then 0.
        else cos_sigma -. (2. *. su1 *. su2 /. cos2_alpha)
      in
      let cc =
        f /. 16. *. cos2_alpha *. (4. +. (f *. (4. -. (3. *. cos2_alpha))))
      in
      let lambda' =
        l
        +. (1. -. cc) *. f *. sin_alpha
           *. (sigma
              +. cc *. sin_sigma
                 *. (cos_2sm
                    +. (cc *. cos_sigma *. (-1. +. (2. *. cos_2sm *. cos_2sm)))
                    ))
      in
      if Float.abs (lambda' -. lambda) >. 1e-12 && k < 200 then
        iterate lambda' (k + 1)
      else if k >= 200 then None
      else begin
        let u_sq = cos2_alpha *. ((a *. a) -. (b *. b)) /. (b *. b) in
        let aa =
          1.
          +. u_sq /. 16384.
             *. (4096.
                +. (u_sq *. (-768. +. (u_sq *. (320. -. (175. *. u_sq))))))
        in
        let bb =
          u_sq /. 1024.
          *. (256. +. (u_sq *. (-128. +. (u_sq *. (74. -. (47. *. u_sq))))))
        in
        let delta_sigma =
          bb *. sin_sigma
          *. (cos_2sm
             +. bb /. 4.
                *. ((cos_sigma *. (-1. +. (2. *. cos_2sm *. cos_2sm)))
                   -. bb /. 6. *. cos_2sm
                      *. (-3. +. (4. *. sin_sigma *. sin_sigma))
                      *. (-3. +. (4. *. cos_2sm *. cos_2sm))))
        in
        Some (b *. aa *. (sigma -. delta_sigma))
      end
    end
  in
  iterate l 0

let distance_m x1 y1 x2 y2 =
  if x1 = x2 && y1 = y2 then 0.
  else
    match vincenty x1 y1 x2 y2 with
    | Some d -> d
    | None -> haversine_m x1 y1 x2 y2

let length_m c =
  let s = ref 0. in
  for i = 1 to C.length c - 1 do
    s := !s +. distance_m (C.x c (i - 1)) (C.y c (i - 1)) (C.x c i) (C.y c i)
  done;
  !s

let ring_length_m c =
  let n = C.length c in
  if n < 2 then 0.
  else
    length_m c +. distance_m (C.x c (n - 1)) (C.y c (n - 1)) (C.x c 0) (C.y c 0)

let centroid (p : Geom.Polygon.t) =
  let c = p.coords in
  let n = C.length c in
  if n = 0 then invalid_arg "Measure.centroid: empty polygon";
  (* Relative to the first vertex for accuracy. *)
  let x0 = C.x c 0 and y0 = C.y c 0 in
  let sa = ref 0. and sx = ref 0. and sy = ref 0. in
  for k = 0 to Geom.Polygon.num_rings p - 1 do
    let r = Geom.Polygon.ring p k in
    let m = C.length r in
    if m >= 3 then begin
      (* Normalise: outer counts positive, holes negative. *)
      let sign_r = Float.of_int (Predicates.ring_sign r) in
      let want = if k = 0 then 1. else -1. in
      let s = if sign_r =. 0. then 0. else want *. sign_r in
      for i = 0 to m - 1 do
        let j = if i + 1 = m then 0 else i + 1 in
        let ax = float_of_int (C.x r i - x0)
        and ay = float_of_int (C.y r i - y0) in
        let bx = float_of_int (C.x r j - x0)
        and by = float_of_int (C.y r j - y0) in
        let cr = s *. ((ax *. by) -. (bx *. ay)) in
        sa := !sa +. cr;
        sx := !sx +. ((ax +. bx) *. cr);
        sy := !sy +. ((ay +. by) *. cr)
      done
    end
  done;
  if !sa =. 0. then begin
    let mx = ref 0. and my = ref 0. in
    for i = 0 to n - 1 do
      mx := !mx +. float_of_int (C.x c i - x0);
      my := !my +. float_of_int (C.y c i - y0)
    done;
    ( float_of_int x0 +. (!mx /. float_of_int n),
      float_of_int y0 +. (!my /. float_of_int n) )
  end
  else
    ( float_of_int x0 +. (!sx /. (3. *. !sa)),
      float_of_int y0 +. (!sy /. (3. *. !sa)) )
