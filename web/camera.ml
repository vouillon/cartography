open Map_format

type t = {
  mutable cx : float;
  mutable cy : float;
  mutable zoom : float;
  mutable width : float;
  mutable height : float;
  mutable dpr : float;
}

let create () =
  { cx = 0.; cy = 0.; zoom = 14.; width = 1.; height = 1.; dpr = 1. }

let min_zoom = 3.
let max_zoom = 22.
let pixels_per_unit c = Mercator.pixels_per_unit ~zoom:c.zoom

let to_screen c (x, y) =
  let s = pixels_per_unit c in
  ((c.width /. 2.) +. ((x -. c.cx) *. s), (c.height /. 2.) -. ((y -. c.cy) *. s))

let of_screen c (px, py) =
  let s = pixels_per_unit c in
  ( c.cx +. ((px -. (c.width /. 2.)) /. s),
    c.cy -. ((py -. (c.height /. 2.)) /. s) )

let pan c ~dx ~dy =
  let s = pixels_per_unit c in
  c.cx <- c.cx -. (dx /. s);
  c.cy <- c.cy +. (dy /. s)

let clamp_zoom z = Float.min max_zoom (Float.max min_zoom z)

let zoom_to c ~centre:(cx, cy) ~anchor:(x, y) p z =
  c.cx <- cx;
  c.cy <- cy;
  c.zoom <- clamp_zoom z;
  (* Put (x, y) back under p. *)
  let x', y' = of_screen c p in
  c.cx <- c.cx +. (x -. x');
  c.cy <- c.cy +. (y -. y')

let zoom_at c p dz =
  zoom_to c ~centre:(c.cx, c.cy) ~anchor:(of_screen c p) p (c.zoom +. dz)

let fit c ~min_x ~min_y ~max_x ~max_y =
  if
    Float.is_finite min_x && Float.is_finite min_y && Float.is_finite max_x
    && Float.is_finite max_y
  then begin
    c.cx <- (min_x +. max_x) /. 2.;
    c.cy <- (min_y +. max_y) /. 2.;
    let dx = max_x -. min_x and dy = max_y -. min_y in
    if c.width >. 0. && c.height >. 0. && dx >. 0. && dy >. 0. then
      let s = Float.min (c.width /. dx) (c.height /. dy) *. 0.9 in
      c.zoom <- clamp_zoom (Mercator.zoom_of_pixels_per_unit s)
  end
