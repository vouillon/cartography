(* The reference of the line shader's offset_join (web/line_program.ml): the same
   arithmetic, in doubles. *)
let join (qx, qy) (tix, tiy) lin (tox, toy) lout o =
  let nix = -.tiy and niy = tix and nox = -.toy and noy = tox in
  let c = 1. +. ((nix *. nox) +. (niy *. noy)) in
  if c <. 1e-6 then (qx, qy)
  else
    let mx = (nix +. nox) /. c and my = (niy +. noy) /. c in
    let lm = Float.hypot mx my in
    let tn = Float.sqrt (Float.max ((lm *. lm) -. 1.) 0.) in
    let tmax = 0.5 *. Float.min lin lout /. Float.max (Float.abs o) 1e-6 in
    let tc = Float.min tn (Float.min tmax (Float.sqrt 3.)) in
    let mx, my =
      if tc <. tn then (mx *. tc /. tn, my *. tc /. tn) else (mx, my)
    in
    (qx +. (o *. mx), qy +. (o *. my))

let polyline pts o =
  let n = Array.length pts in
  if n < 2 then invalid_arg "Offset.polyline: fewer than 2 points";
  let dir i =
    let x0, y0 = pts.(i) and x1, y1 = pts.(i + 1) in
    let l = Float.hypot (x1 -. x0) (y1 -. y0) in
    if not (l >. 0.) then invalid_arg "Offset.polyline: a zero-length segment";
    (((x1 -. x0) /. l, (y1 -. y0) /. l), l)
  in
  Array.init n (fun i ->
      let qx, qy = pts.(i) in
      if i = 0 then
        let (tx, ty), _ = dir 0 in
        (qx -. (o *. ty), qy +. (o *. tx))
      else if i = n - 1 then
        let (tx, ty), _ = dir (n - 2) in
        (qx -. (o *. ty), qy +. (o *. tx))
      else
        let tin, lin = dir (i - 1) and tout, lout = dir i in
        join (qx, qy) tin lin tout lout o)
