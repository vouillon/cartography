module I = Inertia

type ease = {
  e : I.Wheel.ease;
  mutable centre : float * float;
  mutable anchor : float * float;  (** The frame point kept under [screen]. *)
  mutable screen : float * float;
}

type glide = {
  from_cx : float;
  from_cy : float;
  from_zoom : float;
  from_bearing : float;
  to_cx : float;
  to_cy : float;
  to_zoom : float;
  to_bearing : float;
  duration : float;
  mutable elapsed : float;
}

type t = {
  cam : Camera.t;
  extent : float * float * float * float;
  config : I.config;
  mutable fling : (I.Fling.t * (float * float)) option;
  mutable ease : ease option;
  mutable glide : glide option;
  mutable last : float;  (** The time of the last step. *)
}

let create cam ~extent config =
  { cam; extent; config; fling = None; ease = None; glide = None; last = 0. }

let config m = m.config

let active m =
  Option.is_some m.fling || Option.is_some m.ease || Option.is_some m.glide

let turning m =
  match m.glide with Some g -> g.from_bearing <>. g.to_bearing | None -> false

let flinging m = Option.is_some m.fling
let easing m = Option.is_some m.ease
let gliding m = Option.is_some m.glide

let target_zoom m =
  match (m.glide, m.ease) with
  | Some g, _ -> g.to_zoom
  | None, Some e -> I.Wheel.target e.e
  | None, None -> m.cam.zoom

let apply_ease m e z =
  Camera.zoom_to m.cam ~centre:e.centre ~anchor:e.anchor e.screen z

let end_ease m =
  Option.iter (fun e -> apply_ease m e (I.Wheel.target e.e)) m.ease;
  m.ease <- None

let end_glide m =
  Option.iter
    (fun g ->
      m.cam.cx <- g.to_cx;
      m.cam.cy <- g.to_cy;
      m.cam.zoom <- g.to_zoom;
      Camera.set_bearing m.cam g.to_bearing)
    m.glide;
  m.glide <- None

let stop m =
  m.fling <- None;
  m.ease <- None;
  m.glide <- None

let finish m =
  m.fling <- None;
  end_ease m;
  end_glide m

let fling m ~time f ~anchor =
  end_ease m;
  m.glide <- None;
  m.last <- time;
  m.fling <- Some (f, anchor)

let move_to ?bearing m ~time ~duration_ms ~cx ~cy ~zoom =
  (* A turn in progress goes on to where it was going. *)
  let bearing =
    match (bearing, m.glide) with
    | Some b, _ -> b
    | None, Some g -> g.to_bearing
    | None, None -> m.cam.bearing
  in
  m.fling <- None;
  m.ease <- None;
  let to_zoom = Camera.clamp_zoom zoom in
  if (not m.config.enabled) || duration_ms <=. 0. then begin
    m.glide <- None;
    m.cam.cx <- cx;
    m.cam.cy <- cy;
    m.cam.zoom <- to_zoom;
    Camera.set_bearing m.cam bearing
  end
  else begin
    m.last <- time;
    m.glide <-
      Some
        {
          from_cx = m.cam.cx;
          from_cy = m.cam.cy;
          from_zoom = m.cam.zoom;
          from_bearing = m.cam.bearing;
          to_cx = cx;
          to_cy = cy;
          to_zoom;
          to_bearing = m.cam.bearing +. Camera.difference m.cam.bearing bearing;
          duration = duration_ms;
          elapsed = 0.;
        }
  end

let wheel_notch m ~time p dz =
  m.fling <- None;
  m.glide <- None;
  let c = m.cam in
  match m.ease with
  | Some e ->
      let dt = Float.min I.max_step (Float.max 0. (time -. m.last)) in
      m.last <- Float.max m.last time;
      if dt >. 0. then apply_ease m e (I.Wheel.step e.e dt);
      e.centre <- (c.cx, c.cy);
      e.anchor <- Camera.of_screen c p;
      e.screen <- p;
      I.Wheel.retarget e.e (Camera.clamp_zoom (I.Wheel.target e.e +. dz))
  | None ->
      m.last <- time;
      let centre = (c.cx, c.cy) and anchor = Camera.of_screen c p in
      m.ease <-
        Some
          {
            e =
              I.Wheel.ease m.config ~from:c.zoom
                ~target:(Camera.clamp_zoom (c.zoom +. dz));
            centre;
            anchor;
            screen = p;
          }

let zoom_by m ~time p dz =
  if m.config.enabled && m.config.ease_ms >. 0. then wheel_notch m ~time p dz
  else begin
    finish m;
    Camera.zoom_at m.cam p dz
  end

(* A fling's pan, then its zoom about its anchor. The view centre does not leave
   the map's extent: an axis that would take it further out stops. *)
let step_fling m f anchor dt =
  let c = m.cam in
  let dx, dy, dz = I.Fling.step f dt in
  let ox = c.cx and oy = c.cy in
  Camera.pan c ~dx ~dy;
  let x0, y0, x1, y1 = m.extent in
  if c.cx >. x1 && c.cx >. ox then begin
    c.cx <- Float.max ox x1;
    I.Fling.stop_x f
  end
  else if c.cx <. x0 && c.cx <. ox then begin
    c.cx <- Float.min ox x0;
    I.Fling.stop_x f
  end;
  if c.cy >. y1 && c.cy >. oy then begin
    c.cy <- Float.max oy y1;
    I.Fling.stop_y f
  end
  else if c.cy <. y0 && c.cy <. oy then begin
    c.cy <- Float.min oy y0;
    I.Fling.stop_y f
  end;
  if dz <>. 0. then begin
    let z = c.zoom +. dz in
    if z >=. Camera.max_zoom || z <=. Camera.min_zoom then I.Fling.stop_zoom f;
    Camera.zoom_at c anchor dz
  end

let step m ts =
  let dt = Float.min I.max_step (Float.max 0. (ts -. m.last)) in
  m.last <- Float.max m.last ts;
  (match m.fling with
  | Some (f, anchor) ->
      step_fling m f anchor dt;
      if not (I.Fling.moving f) then m.fling <- None
  | None -> ());
  (match m.ease with
  | Some e ->
      apply_ease m e (I.Wheel.step e.e dt);
      if I.Wheel.finished e.e then m.ease <- None
  | None -> ());
  (match m.glide with
  | Some g ->
      g.elapsed <- g.elapsed +. dt;
      let u = Float.min 1. (g.elapsed /. g.duration) in
      let k = 1. -. ((1. -. u) *. (1. -. u) *. (1. -. u)) in
      m.cam.cx <- g.from_cx +. ((g.to_cx -. g.from_cx) *. k);
      m.cam.cy <- g.from_cy +. ((g.to_cy -. g.from_cy) *. k);
      m.cam.zoom <- g.from_zoom +. ((g.to_zoom -. g.from_zoom) *. k);
      Camera.set_bearing m.cam
        (g.from_bearing +. ((g.to_bearing -. g.from_bearing) *. k));
      if u >=. 1. then m.glide <- None
  | None -> ());
  active m
