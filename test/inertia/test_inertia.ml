(* The physics of map motion after input (web/inertia/inertia.mli): flings travel the
   same distance and stop at the same time whatever the frame rate; no fling under
   the thresholds or after the pointer stood still; flings stop within the expected
   time; velocity estimation from irregular and dense samples; wheel easing lands
   exactly on its target, monotonically, and tells notches from trackpads. *)

open Inertia

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

let close ?(tol = 1e-6) a b =
  Float.abs (a -. b) <=. tol *. Float.max 1. (Float.abs b)

(* Steps a fling to its end with the given frame intervals (cycled), each capped at
   [max_step] as the viewer does; the distance travelled (x, y, zoom) and the time
   of the frame where it stopped. *)
let run_fling f intervals =
  let x = ref 0. and y = ref 0. and z = ref 0. and t = ref 0. and i = ref 0 in
  while Fling.moving f && !t <. 10000. do
    let dt = Float.min max_step intervals.(!i mod Array.length intervals) in
    incr i;
    let dx, dy, dz = Fling.step f dt in
    x := !x +. dx;
    y := !y +. dy;
    z := !z +. dz;
    t := !t +. dt
  done;
  (!x, !y, !z, !t)

let rates =
  [
    ("120 Hz", [| 1000. /. 120. |]);
    ("60 Hz", [| 1000. /. 60. |]);
    ("30 fps", [| 1000. /. 30. |]);
    ("irregular", [| 3.; 16.7; 41.; 8.; 25.; 16.7; 49.; 1. |]);
  ]

let () =
  (* Distance and stop time independent of the frame rate. *)
  List.iter
    (fun (vx, vy) ->
      let reference =
        match Fling.pan default (vx, vy) with
        | None -> assert false
        | Some f -> run_fling f [| 1. |]
      in
      let rx, ry, _, rt = reference in
      let speed = Float.min max_speed (Float.hypot vx vy) in
      let expected =
        Decay.distance ~v:speed ~c:stop_speed ~tau:default.pan_tau
      in
      check
        (Printf.sprintf "pan fling (%g, %g): distance %.2f px = closed form" vx
           vy (Float.hypot rx ry))
        (close ~tol:1e-9 (Float.hypot rx ry) expected)
        (Printf.sprintf "%.6f vs %.6f" (Float.hypot rx ry) expected);
      List.iter
        (fun (name, iv) ->
          match Fling.pan default (vx, vy) with
          | None -> check name false "no fling"
          | Some f ->
              let x, y, _, t = run_fling f iv in
              let frame = Array.fold_left Float.max 0. iv in
              check
                (Printf.sprintf
                   "pan fling (%g, %g) at %s: %.3f, %.3f px, stops at %.0f ms"
                   vx vy name x y t)
                (close ~tol:1e-9 x rx && close ~tol:1e-9 y ry
                && t >=. rt -. 1.
                && t <=. rt +. frame)
                (Printf.sprintf "%.9f, %.9f vs %.9f, %.9f; %.1f vs %.1f ms" x y
                   rx ry t rt))
        rates)
    [ (1., 0.); (0.6, -0.8); (-2.5, 1.2); (30., 40.); (0.16, 0.) ];
  (* Expected distances and times (the comment of inertia.ml). *)
  List.iter
    (fun (v, d, t) ->
      match Fling.pan default (v, 0.) with
      | None -> check (Printf.sprintf "fling at %g" v) false "none"
      | Some f ->
          let x, _, _, time = run_fling f [| 1000. /. 60. |] in
          check
            (Printf.sprintf "fling at %g px/ms: %.0f px in %.0f ms" v x time)
            (Float.abs (x -. d) <. 1. && Float.abs (time -. t) <. 17.)
            (Printf.sprintf "expected %g px in %g ms" d t))
    [ (0.15, 24.2, 416.); (1., 254.3, 913.); (4., 1134.1, 1318.) ];
  (* The cap: faster releases travel as far as the cap, and stop within 1.5 s. *)
  (match (Fling.pan default (40., 0.), Fling.pan default (4., 0.)) with
  | Some a, Some b ->
      let xa, _, _, ta = run_fling a [| 16. |]
      and xb, _, _, _ = run_fling b [| 16. |] in
      check
        (Printf.sprintf "speed capped: %.0f px, rest after %.0f ms (< 1500)" xa
           ta)
        (close xa xb && ta <. 1500.)
        (Printf.sprintf "%.3f vs %.3f, %.0f ms" xa xb ta)
  | _ -> check "speed capped" false "no fling");
  (* A straight path: the axes stop together. *)
  (match Fling.pan default (3., -1.) with
  | Some f ->
      let ok = ref true in
      while Fling.moving f do
        let dx, dy, _ = Fling.step f 16. in
        if Fling.moving f && not (close ~tol:1e-9 (dx /. dy) (-3.)) then
          ok := false
      done;
      check "pan fling straight, both axes stop together" !ok ""
  | None -> check "straight" false "no fling");
  (* No fling under the thresholds, nor disabled. *)
  check "no fling at 0.1 px/ms"
    (Option.is_none (Fling.pan default (0.1, 0.05)))
    "";
  check "no fling when disabled"
    (Option.is_none (Fling.pan { default with enabled = false } (3., 0.)))
    "";
  check "no pinch fling under both thresholds"
    (Option.is_none (Fling.pinch default (0.1, 0., 0.0005)))
    "";
  (* Pinch: zoom only, its own decay; a component stopped stays stopped. *)
  (match Fling.pinch default (0.05, 0., 0.004) with
  | None -> check "pinch zoom fling" false "none"
  | Some f ->
      let x, _, z, t = run_fling f [| 1000. /. 60. |] in
      let expected =
        Decay.distance ~v:0.004 ~c:stop_zoom_rate ~tau:default.pinch_tau
      in
      check
        (Printf.sprintf "pinch fling: zoom +%.3f, no pan, stops at %.0f ms" z t)
        (x =. 0. && close ~tol:1e-9 z expected && t <. 700.)
        (Printf.sprintf "%.6f vs %.6f, pan %g" z expected x));
  match Fling.pinch default (2., 0., -0.003) with
  | None -> check "pinch stop_zoom" false "none"
  | Some f ->
      ignore (Fling.step f 16. : float * float * float);
      Fling.stop_zoom f;
      let _, _, z, _ = run_fling f [| 16. |] in
      check "pinch: zoom stopped at a limit, the pan goes on" (z =. 0.) ""

let () =
  (* Velocity: constant speed, irregular timing (60 Hz with jitter and a dropped
     frame), positions rounded as pointer events' are not. *)
  let v = Velocity.create () in
  let times =
    [| 0.; 15.; 34.; 50.; 66.; 85.; 99.; 133.; 150.; 166.; 181.; 200. |]
  in
  Array.iter (fun t -> Velocity.add v ~time:t (1.5 *. t) (-0.5 *. t) 0.) times;
  (match Velocity.estimate v ~release:210. with
  | Some (vx, vy, vz) ->
      check
        (Printf.sprintf "velocity, irregular events: %.4f, %.4f" vx vy)
        (close ~tol:1e-9 vx 1.5 && close ~tol:1e-9 vy (-0.5) && vz =. 0.)
        ""
  | None -> check "velocity, irregular events" false "none");
  (* A still pointer: no velocity. *)
  check "no velocity after the pointer stood still 60 ms"
    (Option.is_none (Velocity.estimate v ~release:260.))
    "";
  check "no velocity after a 200 ms pause"
    (Option.is_none (Velocity.estimate v ~release:400.))
    "";
  (* Only the last 100 ms: a slow start does not drag the release speed down. *)
  let v = Velocity.create () in
  let x = ref 0. in
  for i = 0 to 30 do
    let t = float i *. 16. in
    x := if t <. 300. then 0.1 *. t else 30. +. (2. *. (t -. 300.));
    Velocity.add v ~time:t !x 0. 0.
  done;
  (match Velocity.estimate v ~release:485. with
  | Some (vx, _, _) ->
      check
        (Printf.sprintf "window: the last 100 ms only (%.3f px/ms)" vx)
        (close ~tol:1e-9 vx 2.) ""
  | None -> check "window" false "none");
  (* Dense samples (coalesced events at 1 kHz), noisy: within 2%. *)
  let v = Velocity.create () in
  let rng = Random.State.make [| 7 |] in
  for i = 0 to 400 do
    let t = float i in
    Velocity.add v ~time:t
      ((0.8 *. t) +. Random.State.float rng 2. -. 1.)
      (0.3 *. t) 0.
  done;
  (match Velocity.estimate v ~release:401. with
  | Some (vx, vy, _) ->
      check
        (Printf.sprintf "coalesced 1 kHz samples, ±1 px noise: %.4f, %.4f" vx vy)
        (Float.abs (vx -. 0.8) <. 0.016 && close ~tol:1e-9 vy 0.3)
        ""
  | None -> check "dense" false "none");
  (* Two samples 2 ms apart: no usable speed; out of order ignored. *)
  let v = Velocity.create () in
  Velocity.add v ~time:100. 0. 0. 0.;
  Velocity.add v ~time:102. 50. 0. 0.;
  check "no velocity from samples spanning 2 ms"
    (Option.is_none (Velocity.estimate v ~release:103.))
    "";
  Velocity.add v ~time:90. 1000. 0. 0.;
  Velocity.add v ~time:118. 66. 0. 0.;
  (match Velocity.estimate v ~release:120. with
  | Some (vx, _, _) ->
      check
        (Printf.sprintf "a sample out of order is ignored (%.3f px/ms)" vx)
        (vx >. 0. && vx <. 30.)
        ""
  | None -> check "out of order" false "none");
  Velocity.clear v;
  check "cleared" (Option.is_none (Velocity.estimate v ~release:120.)) "";
  (* End to end: a drag at 1 px/ms sampled at 60 Hz, released 16 ms after the last
     move, flings about 254 px. *)
  let v = Velocity.create () in
  for i = 0 to 20 do
    let t = 1000. +. (float i *. 16.7) in
    Velocity.add v ~time:t (t -. 1000.) 0. 0.
  done;
  match Velocity.estimate v ~release:(1000. +. (20. *. 16.7) +. 16.) with
  | Some vel -> (
      let vx, vy, _ = vel in
      match Fling.pan default (vx, vy) with
      | Some f ->
          let x, _, _, t = run_fling f [| 16.7 |] in
          check
            (Printf.sprintf "drag at 1 px/ms: fling %.0f px in %.0f ms" x t)
            (Float.abs (x -. 254.3) <. 1.)
            ""
      | None -> check "drag then fling" false "no fling")
  | None -> check "drag then fling" false "no velocity"

let () =
  (* Wheel easing: monotonic, lands exactly on the target, independent of the frame
     rate; further notches add to the target. *)
  List.iter
    (fun (name, dt) ->
      let e = Wheel.ease default ~from:14.3 ~target:(14.3 +. 0.25) in
      let prev = ref 14.3 and mono = ref true and t = ref 0. in
      while not (Wheel.finished e) do
        let z = Wheel.step e dt in
        t := !t +. dt;
        if z <. !prev then mono := false;
        prev := z
      done;
      check
        (Printf.sprintf
           "wheel ease at %s: monotonic, exactly %.2f after %.0f ms" name
           (Wheel.value e) !t)
        (!mono && Wheel.value e =. 14.3 +. 0.25 && !t <. 200.)
        (Printf.sprintf "%.17g" (Wheel.value e)))
    [
      ("120 Hz", 1000. /. 120.);
      ("30 fps", 1000. /. 30.);
      ("one step of 150 ms", 150.);
    ];
  let at dts =
    let e = Wheel.ease default ~from:10. ~target:11. in
    List.fold_left (fun _ dt -> Wheel.step e dt) 10. dts
  in
  check "wheel ease: the same value at 60 ms by any steps"
    (at [ 60. ] =. at [ 10.; 20.; 30. ] && at [ 60. ] =. at [ 59.; 1. ])
    "";
  let e = Wheel.ease default ~from:12. ~target:12.25 in
  ignore (Wheel.step e 50. : float);
  let mid = Wheel.value e in
  Wheel.retarget e (Wheel.target e +. 0.25);
  let after = Wheel.step e 0. in
  ignore (Wheel.step e 150. : float);
  check "wheel: a notch during the ease adds to the target, no jump"
    (after =. mid && Wheel.value e =. 12.5 && Wheel.finished e)
    "";
  let e = Wheel.ease { default with ease_ms = 0. } ~from:5. ~target:6. in
  check "wheelease=0: no easing" (Wheel.finished e && Wheel.value e =. 6.) "";
  (* Notches and trackpads. *)
  let kind ?(c = Wheel.classifier ()) ?(time = 1000.) ?(dx = 0.) ?(ctrl = false)
      mode dy =
    Wheel.classify c ~time mode ~dx ~dy ~ctrl
  in
  let is_notch = function Wheel.Notch -> true | Direct -> false in
  List.iter
    (fun (name, k, expected) ->
      check
        (Printf.sprintf "wheel: %s is %s" name
           (if expected then "a notch" else "direct"))
        (Bool.equal (is_notch k) expected)
        "")
    [
      ("100 px (Chrome, Windows)", kind Pixel 100., true);
      ("-53 px (Chrome, Linux)", kind Pixel (-53.), true);
      ("120 px", kind Pixel 120., true);
      ("-400 px", kind Pixel (-400.), true);
      ("3 lines (Firefox)", kind Line 3., true);
      ("1 page", kind Page 1., true);
      ("3 x 4.000244140625 px (Chrome, macOS)", kind Pixel 12.000732421875, true);
      ("2.5 px (trackpad)", kind Pixel 2.5, false);
      ("-17 px (trackpad)", kind Pixel (-17.), false);
      ("4 px", kind Pixel 4., false);
      ("100 px with ctrlKey (trackpad pinch)", kind ~ctrl:true Pixel 100., false);
      ("100 px with a horizontal delta", kind ~dx:3. Pixel 100., false);
    ];
  let c = Wheel.classifier () in
  ignore (kind ~c ~time:1000. Pixel 3. : Wheel.kind);
  check "wheel: 80 px 50 ms into a trackpad stream (momentum) is direct"
    (not (is_notch (kind ~c ~time:1050. Pixel 80.)))
    "";
  check "wheel: 100 px 400 ms after the stream is a notch"
    (is_notch (kind ~c ~time:1450. Pixel 100.))
    "";
  check "wheel: zoom +1 for a delta of -400 px"
    (Wheel.zoom_delta Pixel (-400.) =. 1. && Wheel.zoom_delta Line 3. =. -0.2475)
    "";
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
