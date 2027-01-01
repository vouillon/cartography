type t = { points : int; point : int -> float * float }

let nearest { points; point } (qx, qy) ~within =
  let best = ref within and at = ref (-1) in
  for i = 1 to points - 1 do
    let x0, y0 = point (i - 1) and x1, y1 = point i in
    let dx = x1 -. x0 and dy = y1 -. y0 in
    let d2 = (dx *. dx) +. (dy *. dy) in
    let q =
      if d2 >. 0. then
        Float.max 0.
          (Float.min 1. ((((qx -. x0) *. dx) +. ((qy -. y0) *. dy)) /. d2))
      else 0.
    in
    let d = Float.hypot (x0 +. (q *. dx) -. qx) (y0 +. (q *. dy) -. qy) in
    if d <. !best then begin
      best := d;
      at := i
    end
  done;
  if !at < 0 then None else Some (!at, !best)
