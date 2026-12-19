(* ---- Constants ----

   Pan fling: v' = -(v + c) / tau, an exponential decay of time constant [pan_decay]
   towards -[stop_speed], ending when the speed reaches 0. A release at v0 travels
   v0 tau - c tau ln (1 + v0 / c) and stops after tau ln (1 + v0 / c):
     v0 = 0.15 px/ms (the least that flings):   24 px in 0.42 s
     v0 = 1 px/ms (a brisk mouse drag):         254 px in 0.91 s
     v0 = 4 px/ms (the cap, a fast flick):     1134 px in 1.32 s
   Chosen by the numbers only, not yet tried by hand (try others with the URL's
   flingdecay=, pinchdecay= and wheelease=, no rebuild): 300 ms comes to rest in
   about a second (under 1.5 s at the cap), and glides a few hundred pixels for a
   brisk release. Compared from memory, not checked against their sources: a time
   constant of 500 ms (iOS scroll views' normal deceleration, 0.998 per ms) would
   glide twice as far and for 1.5 to 2.5 s; MapLibre's and Leaflet's linear
   decelerations glide less and more, respectively, for the same release. The
   offset [stop_speed] (50 px/s, under a pixel per frame) ends the fling smoothly
   at speed 0 instead of cutting a pure exponential's tail. A pinch's fling decays
   faster ([pinch_decay], 200 ms): the fingers mostly zoom, and a long pan glide
   after a pinch would read as drift.

   Velocity: a least-squares slope over the samples of the last 100 ms ([window]:
   enough samples at 60 Hz to smooth irregular event timing, short enough to be
   the speed at the release), none when the pointer has not moved for 50 ms
   before the release ([stale]: Android's VelocityTracker uses 40 ms, from memory;
   50 leaves room for a 30 Hz digitiser; event timestamps are those of the input,
   not of the frame-aligned delivery), and none from samples spanning
   under 10 ms ([min_span]: two events a millisecond apart give no usable speed).

   Wheel: a notch's ease lasts 150 ms ([wheel_ease], ease-out cubic: quick to
   start, smooth to land; short enough to keep up with a fast spin of the wheel,
   whose notches add to the target). *)

let pan_decay = 300.
let pinch_decay = 200.
let wheel_ease = 150.
let window = 100.
let stale = 50.
let min_span = 10.
let min_speed = 0.15
let max_speed = 4.
let stop_speed = 0.05

(* A pinch's zoom rate flings from 0.8 zoom levels per second (below, a pinch
   ending still drifts by under 0.1 level), capped at 6 per second (1 level more,
   in 0.6 s). *)
let min_zoom_rate = 0.0008
let max_zoom_rate = 0.006
let stop_zoom_rate = 0.0003
let pinch_grace = 100.

(* A frame longer than 50 ms (under 20 fps: a stall, e.g. while chunks upload)
   advances the motion by 50 ms only; 30 fps frames are integrated in full. *)
let max_step = 50.

(* Mouse wheels send, from memory (unverified here: only CDP's synthetic events were
   tried), about 100 px per notch (Chrome), 3 lines (Firefox, which reports lines when
   deltaMode is read first) and multiples of 4.000244140625 px (Chrome on macOS);
   trackpads stream deltas of a few pixels. A high-resolution wheel sending deltas
   under 50 px stays direct, as before. *)
let wheel_notch_px = 50.
let wheel_burst = 200.

type config = {
  enabled : bool;
  pan_tau : float;
  pinch_tau : float;
  ease_ms : float;
}

let default =
  {
    enabled = true;
    pan_tau = pan_decay;
    pinch_tau = pinch_decay;
    ease_ms = wheel_ease;
  }

(* ---- Velocity ---- *)

module Velocity = struct
  let capacity = 256

  type t = {
    ts : float array;
    xs : float array;
    ys : float array;
    zs : float array;
    mutable n : int;
  }

  let create () =
    {
      ts = Array.make capacity 0.;
      xs = Array.make capacity 0.;
      ys = Array.make capacity 0.;
      zs = Array.make capacity 0.;
      n = 0;
    }

  let clear v = v.n <- 0

  (* Drops the first k samples. *)
  let drop v k =
    if k > 0 then begin
      let m = v.n - k in
      Array.blit v.ts k v.ts 0 m;
      Array.blit v.xs k v.xs 0 m;
      Array.blit v.ys k v.ys 0 m;
      Array.blit v.zs k v.zs 0 m;
      v.n <- m
    end

  let add v ~time x y z =
    if v.n > 0 && time <. v.ts.(v.n - 1) then ()
    else begin
      if v.n > 0 && time =. v.ts.(v.n - 1) then v.n <- v.n - 1;
      if v.n = capacity then drop v 1;
      let i = v.n in
      v.ts.(i) <- time;
      v.xs.(i) <- x;
      v.ys.(i) <- y;
      v.zs.(i) <- z;
      v.n <- i + 1;
      let k = ref 0 in
      while v.ts.(!k) <. time -. window do
        incr k
      done;
      drop v !k
    end

  let last_time v = if v.n = 0 then None else Some v.ts.(v.n - 1)

  let estimate v ~release =
    if v.n < 2 then None
    else
      let last = v.ts.(v.n - 1) in
      if release -. last >. stale || last -. v.ts.(0) <. min_span then None
      else begin
        let n = float v.n in
        let mean a =
          let s = ref 0. in
          for i = 0 to v.n - 1 do
            s := !s +. a.(i)
          done;
          !s /. n
        in
        let tm = mean v.ts in
        let den = ref 0. in
        for i = 0 to v.n - 1 do
          let dt = v.ts.(i) -. tm in
          den := !den +. (dt *. dt)
        done;
        if !den <=. 0. then None
        else
          let slope a =
            let am = mean a in
            let num = ref 0. in
            for i = 0 to v.n - 1 do
              num := !num +. ((v.ts.(i) -. tm) *. (a.(i) -. am))
            done;
            !num /. !den
          in
          Some (slope v.xs, slope v.ys, slope v.zs)
      end
end

(* ---- Decay ---- *)

module Decay = struct
  (* [a]: the speed's magnitude, [s]: its sign. *)
  type t = { mutable a : float; s : float; c : float; tau : float }

  let create ~v ~c ~tau =
    {
      a = Float.abs v;
      s = (if v <. 0. then -1. else 1.);
      c = Float.max 0. c;
      tau = Float.max 1. tau;
    }

  (* A pure exponential (c = 0) stops once negligible. *)
  let stopped d = d.a <=. 0. || (d.c <=. 0. && d.a <. 1e-9)
  let stop d = d.a <- 0.
  let speed d = d.s *. d.a

  let remaining d =
    if stopped d then 0.
    else if d.c <=. 0. then Float.infinity
    else d.tau *. Float.log1p (d.a /. d.c)

  let advance d dt =
    if stopped d || dt <=. 0. then 0.
    else
      let u = d.a +. d.c in
      let left = remaining d in
      if dt >=. left then begin
        (* Stops within the step: integrate up to the stop only. *)
        let moved = (d.tau *. d.a) -. (d.c *. left) in
        d.a <- 0.;
        d.s *. moved
      end
      else
        let k = Float.exp (-.dt /. d.tau) in
        let moved = (d.tau *. u *. (1. -. k)) -. (d.c *. dt) in
        d.a <- Float.max 0. ((u *. k) -. d.c);
        d.s *. moved

  let distance ~v ~c ~tau =
    let d = create ~v ~c ~tau in
    if d.c <=. 0. then v *. d.tau
    else d.s *. ((d.tau *. d.a) -. (d.c *. remaining d))
end

(* ---- Flings ---- *)

module Fling = struct
  type t = { x : Decay.t; y : Decay.t; z : Decay.t }

  let none () = Decay.create ~v:0. ~c:0. ~tau:1.

  (* The pan part: [None] under the threshold; capped; the offset shared by the
     axes so that both stop together and the path stays straight. *)
  let pan_part ~tau (vx, vy) =
    let speed = Float.hypot vx vy in
    if not (speed >=. min_speed) then None
    else
      let k = Float.min 1. (max_speed /. speed) in
      let vx = vx *. k and vy = vy *. k and speed = speed *. k in
      let cx = stop_speed *. Float.abs vx /. speed
      and cy = stop_speed *. Float.abs vy /. speed in
      Some (Decay.create ~v:vx ~c:cx ~tau, Decay.create ~v:vy ~c:cy ~tau)

  let pan config v =
    if not config.enabled then None
    else
      match pan_part ~tau:config.pan_tau v with
      | None -> None
      | Some (x, y) -> Some { x; y; z = none () }

  let pinch config (vx, vy, vz) =
    if not config.enabled then None
    else
      let tau = config.pinch_tau in
      let pan = pan_part ~tau (vx, vy) in
      let z =
        if not (Float.abs vz >=. min_zoom_rate) then None
        else
          let vz = Float.max (-.max_zoom_rate) (Float.min max_zoom_rate vz) in
          Some (Decay.create ~v:vz ~c:stop_zoom_rate ~tau)
      in
      match (pan, z) with
      | None, None -> None
      | _ ->
          let x, y =
            match pan with Some p -> p | None -> (none (), none ())
          in
          Some { x; y; z = Option.value z ~default:(none ()) }

  let step f dt =
    let dt = Float.max 0. dt in
    (Decay.advance f.x dt, Decay.advance f.y dt, Decay.advance f.z dt)

  let stop_x f = Decay.stop f.x
  let stop_y f = Decay.stop f.y
  let stop_zoom f = Decay.stop f.z

  let moving f =
    not (Decay.stopped f.x && Decay.stopped f.y && Decay.stopped f.z)

  let remaining f =
    Float.max (Decay.remaining f.x)
      (Float.max (Decay.remaining f.y) (Decay.remaining f.z))
end

(* ---- Wheel ---- *)

module Wheel = struct
  type mode = Pixel | Line | Page

  let pixels mode d =
    match mode with Pixel -> d | Line -> d *. 33. | Page -> d *. 800.

  let zoom_delta mode dy = -.pixels mode dy /. 400.

  type kind = Notch | Direct
  type classifier = { mutable last_direct : float }

  let classifier () = { last_direct = Float.neg_infinity }

  (* Chrome on macOS: a mouse wheel's deltas are multiples of this. *)
  let mac_quantum = 4.000244140625

  let is_mac_quantum dy =
    let q = Float.abs dy /. mac_quantum in
    q >=. 1. && Float.abs (q -. Float.round q) <. 1e-6

  let classify c ~time mode ~dx ~dy ~ctrl =
    let direct =
      ctrl || dx <>. 0.
      || (match mode with
        | Line | Page -> false
        | Pixel -> Float.abs dy <. wheel_notch_px && not (is_mac_quantum dy))
      || time -. c.last_direct <. wheel_burst
    in
    if direct then begin
      c.last_direct <- time;
      Direct
    end
    else Notch

  type ease = {
    mutable from : float;
    mutable target : float;
    mutable elapsed : float;
    duration : float;
  }

  let ease config ~from ~target =
    { from; target; elapsed = 0.; duration = Float.max 0. config.ease_ms }

  let finished e = e.elapsed >=. e.duration

  let value e =
    if finished e then e.target
    else
      let u = 1. -. (e.elapsed /. e.duration) in
      e.from +. ((e.target -. e.from) *. (1. -. (u *. u *. u)))

  let retarget e target =
    e.from <- value e;
    e.target <- target;
    e.elapsed <- 0.

  let target e = e.target

  let step e dt =
    e.elapsed <- e.elapsed +. Float.max 0. dt;
    value e
end
