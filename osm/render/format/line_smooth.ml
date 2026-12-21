(* As tricodec-rs/src/smooth.rs: same constants, same operations. *)

let flatness = 0.149
let max_deviation = 1.1132
let depth = 2

(* Incoming and outgoing Bezier controls at b. Reject sharp corners, coincident
   neighbours and excessive deviations on either side of the vertex. *)
let controls ax ay bx by cx cy =
  let ux = bx -. ax and uy = by -. ay and vx = cx -. bx and vy = cy -. by in
  let l = Float.sqrt ((ux *. ux) +. (uy *. uy))
  and r = Float.sqrt ((vx *. vx) +. (vy *. vy)) in
  if l =. 0. || r =. 0. || (ux *. vx) +. (uy *. vy) <. 0.8 *. l *. r then None
  else
    let sl = Float.sqrt l and sr = Float.sqrt r in
    let left = l *. sr /. (sl +. sr) and right = r *. sl /. (sl +. sr) in
    if
      Float.max left right *. Float.abs ((ux *. vy) -. (uy *. vx))
      >. 4. *. max_deviation *. l *. r
    then None
    else
      let dx = ((ux /. l) +. (vx /. r)) /. 3.
      and dy = ((uy /. l) +. (vy /. r)) /. 3. in
      Some
        ( bx -. (left *. dx),
          by -. (left *. dy),
          bx +. (right *. dx),
          by +. (right *. dy) )

let mid a b = (a +. b) *. 0.5

let path xs ys =
  let last = Array.length xs - 1 in
  if last < 2 then (xs, ys, [||])
  else begin
    let closed = last >= 3 && xs.(0) =. xs.(last) && ys.(0) =. ys.(last) in
    let tolerance = if closed then flatness /. 4. else flatness in
    let cap = (last lsl depth) + 1 in
    let ox = Array.make cap xs.(0) and oy = Array.make cap ys.(0) in
    let n = ref 1 in
    let corners = Array.make (last + 1) 0 in
    let write x y =
      ox.(!n) <- x;
      oy.(!n) <- y;
      incr n
    in
    (* De Casteljau subdivision. The control polygon bounds the distance from
       the chord. *)
    let rec flatten ax ay bx by cx cy dx dy depth =
      let ex = dx -. ax and ey = dy -. ay in
      let h =
        Float.max
          (Float.abs ((ex *. (by -. ay)) -. (ey *. (bx -. ax))))
          (Float.abs ((ex *. (cy -. ay)) -. (ey *. (cx -. ax))))
      in
      if
        depth = 0
        || h *. h <=. tolerance *. tolerance *. ((ex *. ex) +. (ey *. ey))
      then write dx dy
      else begin
        let abx = mid ax bx and aby = mid ay by in
        let bcx = mid bx cx and bcy = mid by cy in
        let cdx = mid cx dx and cdy = mid cy dy in
        let px = mid abx bcx and py = mid aby bcy in
        let qx = mid bcx cdx and qy = mid bcy cdy in
        let mx = mid px qx and my = mid py qy in
        flatten ax ay abx aby px py mx my (depth - 1);
        flatten mx my qx qy cdx cdy dx dy (depth - 1)
      end
    in
    let at i j k = controls xs.(i) ys.(i) xs.(j) ys.(j) xs.(k) ys.(k) in
    let wrap = if closed then at (last - 1) 0 1 else None in
    let prev = ref wrap in
    for i = 0 to last - 1 do
      let ax = xs.(i) and ay = ys.(i) in
      let dx = xs.(i + 1) and dy = ys.(i + 1) in
      let next = if i + 1 = last then wrap else at i (i + 1) (i + 2) in
      (* At an open end or corner impose zero second derivative on its side. *)
      (match (!prev, next) with
      | Some (_, _, bx, by), Some (cx, cy, _, _) ->
          flatten ax ay bx by cx cy dx dy depth
      | Some (_, _, bx, by), None ->
          flatten ax ay bx by (mid bx dx) (mid by dy) dx dy depth
      | None, Some (cx, cy, _, _) ->
          flatten ax ay (mid ax cx) (mid ay cy) cx cy dx dy depth
      | None, None -> write dx dy);
      corners.(i + 1) <- !n - 1;
      prev := next
    done;
    if !n = last + 1 then (xs, ys, [||])
    else (Array.sub ox 0 !n, Array.sub oy 0 !n, corners)
  end
