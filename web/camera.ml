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
  mutable label_zoom : float;
  mutable pitch : float;
  mutable tcos : float;
  mutable tsin : float;
  mutable ground : float -> float -> float;
  mutable ground_above : float -> float -> float -> float;
  mutable flat_ground : bool;
  mutable max_ground : float;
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
    label_zoom = 14.;
    pitch = 0.;
    tcos = 1.;
    tsin = 0.;
    ground = (fun _ _ -> 0.);
    ground_above = (fun _ _ _ -> 0.);
    flat_ground = true;
    max_ground = Float.infinity;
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

let max_pitch = 65.

let set_pitch c pitch =
  let pitch = Float.max 0. (Float.min max_pitch pitch) in
  let a = pitch *. Float.pi /. 180. in
  c.pitch <- pitch;
  c.tcos <- (if pitch =. 0. then 1. else Float.cos a);
  c.tsin <- (if pitch =. 0. then 0. else Float.sin a)

let tilted c = c.pitch >. 0.

let rise c =
  let t = Float.min 1. (c.pitch /. 25.) in
  Float.max 0.001 (t *. t *. (3. -. (2. *. t)))

(* A vertical angle of view of 37 degrees. *)
let eye_distance c = 1.5 *. c.height
let turn c x y = ((x *. c.cos) -. (y *. c.sin), (x *. c.sin) +. (y *. c.cos))
let unturn c x y = ((x *. c.cos) +. (y *. c.sin), (y *. c.cos) -. (x *. c.sin))

(* ---- Positions ---- *)

let offset c (x, y) =
  let s = pixels_per_unit c in
  let px, py = turn c ((x -. c.cx) *. s) ((y -. c.cy) *. s) in
  if not (tilted c) then (px, py)
  else
    let d = eye_distance c
    and z = if c.flat_ground then 0. else c.ground x y *. s in
    let away = d +. (py *. c.tsin) -. (z *. c.tcos) in
    if away <=. 0.02 *. d then
      (* Behind the eye: far below the screen, even for high ground. *)
      let k = 50. in
      ( px *. k,
        -.Float.max (10. *. d) (Float.abs ((py *. c.tcos) +. (z *. c.tsin)) *. k)
      )
    else
      let k = d /. away in
      (px *. k, ((py *. c.tcos) +. (z *. c.tsin)) *. k)

(* By how much the ground hides the point, over the height of the eye: negative when it is
   in sight. The point is taken a little above the ground. *)
let behind ?(limit = Float.infinity) c (x, y) =
  if c.flat_ground then -1.
  else
    let s = pixels_per_unit c and d = eye_distance c in
    let ex, ey = unturn c 0. (-.d *. c.tsin /. s) in
    let ex = c.cx +. ex and ey = c.cy +. ey and ez = d *. c.tcos /. s in
    let z = c.ground x y +. (0.02 *. ez) in
    let cap = limit *. ez in
    let finite = Float.is_finite limit in
    if finite && ez >=. z && c.max_ground -. z <=. cap then
      (c.max_ground -. z) /. ez
    else begin
      let most = ref Float.neg_infinity in
      let n = 40 in
      let inv_nn = 0.7 /. float (n * n) in
      let dx = ex -. x and dy = ey -. y and dz = ez -. z in
      let i = ref 2 in
      while !i <= n && !most <=. cap do
        let fi = float !i in
        let t = fi *. fi *. inv_nn in
        let ray = z +. (t *. dz) in
        let px = x +. (t *. dx) and py = y +. (t *. dy) in
        let g =
          if finite then c.ground_above (ray +. cap) px py else c.ground px py
        in
        let v = g -. ray in
        if v >. !most then most := v;
        incr i
      done;
      !most /. ez
    end

(* How far it is from the eye, against the centre. *)
let away c (x, y) =
  let s = pixels_per_unit c in
  let _, py = turn c ((x -. c.cx) *. s) ((y -. c.cy) *. s) in
  1. +. (py *. c.tsin /. eye_distance c)

let to_screen c p =
  let x, y = offset c p in
  ((c.width /. 2.) +. x, (c.height /. 2.) -. y)

let near_screen c ~margin p =
  let x, y = offset c p in
  let s = pixels_per_unit c in
  let _, py = turn c ((fst p -. c.cx) *. s) ((snd p -. c.cy) *. s) in
  let d = eye_distance c in
  let z = if c.flat_ground then 0. else c.ground (fst p) (snd p) *. s in
  let away = d +. (py *. c.tsin) -. (z *. c.tcos) in
  away >. 0.05 *. d
  && Float.abs x <. (c.width /. 2.) +. margin
  && Float.abs y <. (c.height /. 2.) +. margin
  && py *. c.tsin <. 2. *. d

(* The point of the plane [z] CSS pixels above the centre that is seen there. *)
let on_plane c z (px, py) =
  let s = pixels_per_unit c in
  let x = px -. (c.width /. 2.) and y = (c.height /. 2.) -. py in
  let x, y =
    if not (tilted c) then (x, y)
    else
      let d = eye_distance c in
      let h = d -. (z *. c.tcos) in
      let y' =
        ((y *. h) -. (d *. z *. c.tsin))
        /. Float.max (0.05 *. d) ((d *. c.tcos) -. (y *. c.tsin))
      in
      (x *. (h +. (y' *. c.tsin)) /. d, y')
  in
  let x, y = unturn c (x /. s) (y /. s) in
  (c.cx +. x, c.cy +. y)

(* The first ground met from the eye. *)
let of_screen c p =
  if (not (tilted c)) || c.flat_ground then on_plane c 0. p
  else
    let s = pixels_per_unit c in
    let over z =
      let x, y = on_plane c z p in
      z -. (c.ground x y *. s)
    in
    let top = 0.9 *. eye_distance c *. c.tcos in
    let step0 = top /. 40. in
    let bottom = -.Float.max (8. *. top) (10_000. *. s) in
    let rec refine lo hi n =
      let m = (lo +. hi) /. 2. in
      if n = 0 then on_plane c m p
      else if over m >. 0. then refine lo m (n - 1)
      else refine m hi (n - 1)
    in
    let rec search prev z step =
      if z <. bottom then on_plane c 0. p
      else if over z >. 0. then
        let step' = if z <. -.top then step *. 1.35 else step in
        search z (z -. step') step'
      else refine z prev 14
    in
    search top top step0

let pan c ~dx ~dy =
  let s = pixels_per_unit c in
  let dy = dy /. c.tcos in
  let x, y = unturn c (dx /. s) (-.dy /. s) in
  c.cx <- c.cx -. x;
  c.cy <- c.cy -. y

let clamp_zoom z = Float.min max_zoom (Float.max min_zoom z)

(* Put the point [(x, y)] back under [p]. *)
let hold c (x, y) p =
  let z =
    if tilted c && not c.flat_ground then c.ground x y *. pixels_per_unit c
    else 0.
  in
  let x', y' = on_plane c z p in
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
  if tilted c then begin
    let w = c.width and h = c.height in
    let m = margin in
    let corners =
      List.map (on_plane c 0.)
        [
          (-.m *. w, -.m *. h);
          ((1. +. m) *. w, -.m *. h);
          (-.m *. w, (1. +. m) *. h);
          ((1. +. m) *. w, (1. +. m) *. h);
        ]
    in
    List.fold_left
      (fun (x0, y0, x1, y1) (x, y) ->
        (Float.min x0 x, Float.min y0 y, Float.max x1 x, Float.max y1 y))
      (infinity, infinity, neg_infinity, neg_infinity)
      corners
  end
  else
    let hw, hh = half_view c ~margin in
    let hw, hh = extent c hw hh in
    (c.cx -. hw, c.cy -. hh, c.cx +. hw, c.cy +. hh)

type region = { planes : float array; corners : (float * float) array }

let region c ~margin =
  if not (tilted c) then
    let x0, y0, x1, y1 = view_box c ~margin in
    {
      planes = [| 1.; 0.; -.x0; -1.; 0.; x1; 0.; 1.; -.y0; 0.; -1.; y1 |];
      corners = [| (x0, y0); (x1, y0); (x0, y1); (x1, y1) |];
    }
  else begin
    let s = pixels_per_unit c and d = eye_distance c in
    let wide = margin >. 0. in
    let more v = if wide then Float.max 100. (margin *. v) else 0. in
    let hw = (c.width /. 2.) +. more c.width
    and hh = (c.height /. 2.) +. more c.height in
    let far = (if wide then 2.5 else 2.) *. d /. c.tsin in
    (* On the plane [z], how far up from the centre the height [y] of the screen is. *)
    let up z y =
      ((y *. (d -. (z *. c.tcos))) -. (d *. z *. c.tsin))
      /. Float.max (0.05 *. d) ((d *. c.tcos) -. (y *. c.tsin))
    in
    let frame (px, py) =
      let x, y = unturn c (px /. s) (py /. s) in
      (c.cx +. x, c.cy +. y)
    in
    (* The lowest and highest ground, at a few places, and what it may do between them. *)
    let low, high =
      if c.flat_ground then (0., 0.)
      else begin
        let low = ref 0. and high = ref 0. in
        let bottom = up 0. (-.hh) and top = Float.min far (up 0. hh) in
        for i = 0 to 6 do
          let t = float i /. 6. in
          let py = bottom +. (t *. t *. (top -. bottom)) in
          let half = hw *. (d +. (py *. c.tsin)) /. d in
          for j = -1 to 1 do
            let x, y = frame (float j *. half, py) in
            let z = c.ground x y *. s in
            if z <. !low then low := z;
            if z >. !high then high := z
          done
        done;
        let slack = if wide then 0.3 *. (!high -. !low) else 0. in
        (!low -. slack, Float.min (!high +. slack) (0.9 *. d *. c.tcos))
      end
    in
    let bottom = up high (-.hh) and top = Float.min far (up low hh) in
    (* Half the width seen, at a height from the centre: [b + a y]. *)
    let a = hw *. c.tsin /. d and b = hw *. (d -. (low *. c.tcos)) /. d in
    let n = Float.sqrt (1. +. (a *. a)) in
    let plane nx ny e =
      let x, y = unturn c nx ny in
      [| x; y; (e /. s) -. (x *. c.cx) -. (y *. c.cy) |]
    in
    let at y = b +. (a *. y) in
    {
      planes =
        Array.concat
          [
            plane 0. 1. (-.bottom);
            plane 0. (-1.) top;
            plane (1. /. n) (a /. n) (b /. n);
            plane (-1. /. n) (a /. n) (b /. n);
          ];
      corners =
        Array.map frame
          [|
            (-.at bottom, bottom);
            (at bottom, bottom);
            (-.at top, top);
            (at top, top);
          |];
    }
  end

let inside r r' =
  Array.for_all
    (fun (x, y) -> Label_place.in_region r'.planes ~r:0. x y)
    r.corners

let meets c ~margin ~min_x ~min_y ~max_x ~max_y =
  let hw, hh = half_view c ~margin in
  let x, y =
    turn c (((min_x +. max_x) /. 2.) -. c.cx) (((min_y +. max_y) /. 2.) -. c.cy)
  and bw, bh = extent c ((max_x -. min_x) /. 2.) ((max_y -. min_y) /. 2.) in
  Float.abs x <=. hw +. bw && Float.abs y <=. hh +. bh

let sees c ~margin ~min_x ~min_y ~max_x ~max_y =
  c.bearing =. 0. || tilted c || meets c ~margin ~min_x ~min_y ~max_x ~max_y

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
