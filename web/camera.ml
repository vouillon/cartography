open Map_format

type t = {
  mutable cx : float;
  mutable cy : float;
  mutable zoom : float;
  mutable width : float;
  mutable height : float;
  mutable dpr : float;
  mutable bearing : float;
  mutable cos : float;
  mutable sin : float;
  mutable label_bearing : float;
}

let create () =
  {
    cx = 0.;
    cy = 0.;
    zoom = 14.;
    width = 1.;
    height = 1.;
    dpr = 1.;
    bearing = 0.;
    cos = 1.;
    sin = 0.;
    label_bearing = 0.;
  }

let min_zoom = 3.
let max_zoom = 22.
let pixels_per_unit c = Mercator.pixels_per_unit ~zoom:c.zoom

(* ---- The bearing ---- *)

let normalise d =
  let d = Float.rem d 360. in
  let d = if d <. 0. then d +. 360. else d in
  (* So close to north, it is north (exactly: nothing is turned). *)
  if d <. 0.01 || d >. 359.99 then 0. else d

let difference a b =
  let d = Float.rem (b -. a) 360. in
  if d >. 180. then d -. 360. else if d <=. -180. then d +. 360. else d

let rotation bearing =
  if bearing =. 0. then (1., 0.)
  else
    let a = bearing *. Float.pi /. 180. in
    (Float.cos a, Float.sin a)

let set_bearing c bearing =
  if Float.is_finite bearing then begin
    let bearing = normalise bearing in
    let cos, sin = rotation bearing in
    c.bearing <- bearing;
    c.cos <- cos;
    c.sin <- sin
  end

let turn c x y = ((x *. c.cos) -. (y *. c.sin), (x *. c.sin) +. (y *. c.cos))
let unturn c x y = ((x *. c.cos) +. (y *. c.sin), (y *. c.cos) -. (x *. c.sin))

(* ---- Positions ---- *)

let offset c (x, y) =
  let s = pixels_per_unit c in
  turn c ((x -. c.cx) *. s) ((y -. c.cy) *. s)

let to_screen c p =
  let x, y = offset c p in
  ((c.width /. 2.) +. x, (c.height /. 2.) -. y)

let of_screen c (px, py) =
  let s = pixels_per_unit c in
  let x, y =
    unturn c ((px -. (c.width /. 2.)) /. s) (((c.height /. 2.) -. py) /. s)
  in
  (c.cx +. x, c.cy +. y)

let pan c ~dx ~dy =
  let s = pixels_per_unit c in
  let x, y = unturn c (dx /. s) (-.dy /. s) in
  c.cx <- c.cx -. x;
  c.cy <- c.cy -. y

let clamp_zoom z = Float.min max_zoom (Float.max min_zoom z)

(* Put the point [(x, y)] back under [p]. *)
let hold c (x, y) p =
  let x', y' = of_screen c p in
  c.cx <- c.cx +. (x -. x');
  c.cy <- c.cy +. (y -. y')

let zoom_to c ~centre:(cx, cy) ~anchor p z =
  c.cx <- cx;
  c.cy <- cy;
  c.zoom <- clamp_zoom z;
  hold c anchor p

let zoom_at c p dz =
  zoom_to c ~centre:(c.cx, c.cy) ~anchor:(of_screen c p) p (c.zoom +. dz)

let turn_at c p d =
  let anchor = of_screen c p in
  set_bearing c (c.bearing +. d);
  hold c anchor p

(* ---- The part of the map in view ---- *)

(* Half the sides of the upright box (north up) around a turned one. *)
let extent c w h =
  let cos = Float.abs c.cos and sin = Float.abs c.sin in
  ((w *. cos) +. (h *. sin), (w *. sin) +. (h *. cos))

let half_view c ~margin =
  let s = pixels_per_unit c in
  let k = 1. +. (2. *. margin) in
  (c.width /. 2. /. s *. k, c.height /. 2. /. s *. k)

let view_box c ~margin =
  let hw, hh = half_view c ~margin in
  let hw, hh = extent c hw hh in
  (c.cx -. hw, c.cy -. hh, c.cx +. hw, c.cy +. hh)

let sees c ~margin ~min_x ~min_y ~max_x ~max_y =
  c.bearing =. 0.
  ||
  let hw, hh = half_view c ~margin in
  let x, y =
    turn c (((min_x +. max_x) /. 2.) -. c.cx) (((min_y +. max_y) /. 2.) -. c.cy)
  and bw, bh = extent c ((max_x -. min_x) /. 2.) ((max_y -. min_y) /. 2.) in
  Float.abs x <=. hw +. bw && Float.abs y <=. hh +. bh

let fit c ~min_x ~min_y ~max_x ~max_y =
  if
    Float.is_finite min_x && Float.is_finite min_y && Float.is_finite max_x
    && Float.is_finite max_y
  then begin
    c.cx <- (min_x +. max_x) /. 2.;
    c.cy <- (min_y +. max_y) /. 2.;
    let dx, dy = extent c (max_x -. min_x) (max_y -. min_y) in
    if c.width >. 0. && c.height >. 0. && dx >. 0. && dy >. 0. then
      let s = Float.min (c.width /. dx) (c.height /. dy) *. 0.9 in
      c.zoom <- clamp_zoom (Mercator.zoom_of_pixels_per_unit s)
  end
