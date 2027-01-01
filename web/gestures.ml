open Js_of_ocaml

type point = float * float
type grip = Handle of (point -> unit) | Line of (point -> point -> unit)

type t = {
  mutable gesturing : bool;
  mutable turning : bool;
  mutable pitch : float;
}

type actions = {
  redraw : unit -> unit;
  on_pan : unit -> unit;
  on_view : unit -> unit;
  on_release : unit -> unit;
  on_click : touch:bool -> point -> unit;
  on_long_press : point -> unit;
  on_undo : unit -> unit;
  on_hover : point -> unit;
  grip : mouse:bool -> point -> grip option;
}

let create () = { gesturing = false; turning = false; pitch = 0. }
let double_tap_ms = 320.
let now () = Js.to_float Performance.performance##now

let position canvas (e : #Dom_html.mouseEvent Js.t) =
  let r = canvas##getBoundingClientRect in
  ( Js.to_float e##.clientX -. Js.to_float r##.left,
    Js.to_float e##.clientY -. Js.to_float r##.top )

module Int_tbl = Hashtbl.Make (Int)

(* A click is a press and release within 4 pixels, not the second click of a double
   click. A press on a grip drags it; anything else pans and zooms.

   Inertia (web/inertia/inertia.mli, web/motion.mli): on release, a pan or a pinch
   keeps going at the velocity of the last 100 ms of the gesture and slows down; a
   wheel notch eases the zoom. The velocity comes from the samples of the gesture
   since the number of pointers last changed (the pointer's position, with the
   coalesced events of a move and their timestamps; or a pinch's accumulated pan and
   zoom), so that going from two fingers to one never flings at the pinch's pan
   velocity nor jumps. Two fingers lifted within [Inertia.pinch_grace] fling with the
   pinch's velocity, measured at the first lift. Never after a click, a handle drag
   or a pointercancel. A press stops any motion at once (and is then not a click). *)
(* Degrees: the fingers turn by so much before the map does; so close to north, a map
   left there goes back to it. *)
let twist_start = 12.
let north_snap = 7.

(* A drag of the right button. *)
let degrees_per_px = 0.5

let install ?(turns = true) ~canvas ~(cam : Camera.t) ~motion g act =
  let pointers = Int_tbl.create 4 in
  let config = Motion.config motion in
  let dragging = ref None
  and holds_handle = ref false
  and down_at = ref (0., 0.)
  and moved = ref 0.
  and stopped = ref false in
  let samples = Inertia.Velocity.create ()
  and pinch_pan = ref (0., 0., 0.)
  and pinch_centre = ref (0., 0.)
  and pinch_end = ref None
  and last_touch_tap = ref None
  and one_hand = ref None
  (* Two fingers: how much they have turned; the map turns past [twist_start]. *)
  and twist = ref 0.
  (* A drag of the right button, or with Ctrl: its pointer, its last abscissa, and
     whether the click it may be asks for the menu (what is there). *)
  and turn_drag : (int * float * bool ref) option ref = ref None
  and turn_y = ref 0.
  (* The point of the ground that one finger holds. *)
  and held = ref None
  (* Two fingers side by side that move up or down together tilt the map. *)
  and tilting = ref `No
  and turn_end = ref neg_infinity
  (* A press on a line: a drag takes it from there. *)
  and on_line = ref None
  (* The last press was that of a finger: a click does not always tell. *)
  and touched = ref false
  and wheel = Inertia.Wheel.classifier () in
  let long_press_ms = 500. in
  let long_press_timer : Dom_html.timeout_id option ref = ref None in
  let long_pressed = ref false in
  let cancel_long_press () =
    match !long_press_timer with
    | Some id ->
        Dom_html.window##clearTimeout id;
        long_press_timer := None
    | None -> ()
  in
  let time (e : #Dom_html.event Js.t) = Js.to_float e##.timeStamp in
  (* The time of the press that the timer took for a long one. On a busy page, the timer
     may run before the moves and the release made in time, which still wait: by their
     own times, it was no long press. *)
  let long_press = ref None in
  let undo_long_press e =
    match !long_press with
    | Some t when time e -. t <. long_press_ms ->
        long_press := None;
        long_pressed := false;
        act.on_undo ()
    | _ -> ()
  in
  let on typ f =
    ignore (Dom_html.addEventListener canvas typ (Dom_html.handler f) Js._false)
  in
  (* The samples restart whenever the number of pointers changes. *)
  let restart t =
    Inertia.Velocity.clear samples;
    tilting := `No;
    held := None;
    match Int_tbl.fold (fun _ p acc -> p :: acc) pointers [] with
    | [ (x, y) ] -> Inertia.Velocity.add samples ~time:t x y 0.
    | [ (x0, y0); (x1, y1) ] ->
        pinch_pan := (0., 0., 0.);
        pinch_centre := ((x0 +. x1) /. 2., (y0 +. y1) /. 2.);
        if turns && Float.abs (y1 -. y0) <. 0.5 *. Float.abs (x1 -. x0) then
          tilting :=
            `Maybe
              ( (y0 +. y1) /. 2.,
                Float.hypot (x1 -. x0) (y1 -. y0),
                Float.abs (y1 -. y0) );
        Inertia.Velocity.add samples ~time:t 0. 0. 0.
    | _ -> ()
  in
  on Dom_html.Event.pointerdown (fun e ->
      let ptype = Js.to_string (Js.Unsafe.get e (Js.string "pointerType")) in
      let is_mouse = String.equal ptype "mouse"
      and is_touch = String.equal ptype "touch" in
      let secondary = is_mouse && e##.button = 2 in
      if
        turns && is_mouse
        && Int_tbl.length pointers = 0
        && (secondary || (e##.button = 0 && Js.to_bool e##.ctrlKey))
      then begin
        Motion.stop motion;
        (try canvas##setPointerCapture e##.pointerId with _ -> ());
        let p = position canvas e in
        down_at := p;
        moved := 0.;
        stopped := false;
        long_pressed := false;
        holds_handle := false;
        turn_drag := Some (e##.pointerId, fst p, ref secondary);
        turn_y := snd p;
        act.redraw ();
        Js._false
      end
      else if is_mouse && e##.button <> 0 then Js._true
      else begin
        (* A press stops a fling or an ease where it is. *)
        let was_moving = Motion.flinging motion in
        Motion.stop motion;
        touched := is_touch;
        (try canvas##setPointerCapture e##.pointerId with _ -> ());
        let p = position canvas e in
        if Int_tbl.length pointers = 0 then begin
          down_at := p;
          moved := 0.;
          stopped := was_moving;
          long_pressed := false;
          long_press := None;
          pinch_end := None;
          cancel_long_press ();
          (* Touch double-tap-and-drag one-handed zoom. *)
          one_hand :=
            if is_touch && not was_moving then
              match !last_touch_tap with
              | Some (lt, lx, ly)
                when time e -. lt <=. double_tap_ms
                     && Float.hypot (fst p -. lx) (snd p -. ly) <=. 36. ->
                  last_touch_tap := None;
                  (* It is no click, though WebKit gives one. *)
                  stopped := true;
                  act.on_undo ();
                  Some (fst p, snd p, snd p, ref false)
              | _ -> None
            else None
        end
        else begin
          one_hand := None;
          cancel_long_press ()
        end;
        dragging := None;
        on_line := None;
        if Int_tbl.length pointers = 0 then
          Option.iter
            (function
              | Handle drag -> dragging := Some drag
              | Line pull -> on_line := Some pull)
            (act.grip ~mouse:is_mouse p);
        holds_handle := Option.is_some !dragging;
        if
          is_touch
          && Int_tbl.length pointers = 0
          && Option.is_none !dragging && Option.is_none !one_hand
          && not was_moving
        then begin
          let pressed = time e in
          long_press_timer :=
            Some
              (Dom_html.window##setTimeout
                 (Js.wrap_callback (fun () ->
                      long_press_timer := None;
                      if !moved <=. 12. && Int_tbl.length pointers = 1 then begin
                        long_pressed := true;
                        long_press := Some pressed;
                        act.on_long_press p
                      end))
                 (Js.float long_press_ms))
        end;
        Int_tbl.replace pointers e##.pointerId p;
        g.gesturing <- Int_tbl.length pointers > 0 && not !holds_handle;
        restart (time e);
        (* WebKit gives no click for a finger whose press is cancelled. *)
        Js.bool is_touch
      end);
  on Dom_html.Event.pointermove (fun e ->
      (if !long_pressed && Int_tbl.mem pointers e##.pointerId then
         let x, y = position canvas e in
         if Float.hypot (x -. fst !down_at) (y -. snd !down_at) >. 12. then
           undo_long_press e);
      if !long_pressed then Js._false
      else if Option.is_some !turn_drag then begin
        (match !turn_drag with
        | Some (id, x0, menu) when id = e##.pointerId ->
            let x, y = position canvas e in
            moved :=
              Float.max !moved
                (Float.hypot (x -. fst !down_at) (y -. snd !down_at));
            if !moved >. 4. then begin
              g.turning <- true;
              Camera.set_bearing cam
                (cam.bearing +. ((x -. x0) *. degrees_per_px));
              turn_drag := Some (id, x, menu);
              g.pitch <-
                Float.max 0.
                  (Float.min Camera.max_pitch
                     (g.pitch -. ((y -. !turn_y) *. 0.35)));
              if g.pitch <. 3. && y >. !turn_y then g.pitch <- 0.;
              turn_y := y;
              act.redraw ()
            end
        | _ -> ());
        Js._false
      end
      else begin
        let id = e##.pointerId in
        (match Int_tbl.find_opt pointers id with
        | None ->
            if Int_tbl.length pointers = 0 then act.on_hover (position canvas e)
        | Some (x0, y0) ->
            let rect = canvas##getBoundingClientRect in
            let left = Js.to_float rect##.left
            and top = Js.to_float rect##.top in
            let x1 = Js.to_float e##.clientX -. left
            and y1 = Js.to_float e##.clientY -. top in
            let p1 = (x1, y1) in
            moved :=
              Float.max !moved
                (Float.hypot (x1 -. fst !down_at) (y1 -. snd !down_at));
            if !moved >. 12. then cancel_long_press ();
            (match (!on_line, !dragging) with
            | Some pull, _ when !moved >. 4. ->
                on_line := None;
                holds_handle := true;
                dragging := Some (pull p1)
            | None, Some drag -> drag p1
            | Some _, _ -> ()
            | _ -> (
                match
                  Int_tbl.fold
                    (fun k p acc -> if k = id then acc else p :: acc)
                    pointers []
                with
                | [] -> (
                    match !one_hand with
                    | Some (ax, ay, _, dragged) ->
                        if !moved >. 6. then begin
                          dragged := true;
                          act.on_pan ();
                          let dz = (y1 -. y0) *. 0.012 in
                          if dz <>. 0. then Camera.zoom_at cam (ax, ay) dz;
                          act.on_view ()
                        end
                    | None ->
                        if !moved >. 4. then act.on_pan ();
                        if Camera.tilted cam then begin
                          let point =
                            match !held with
                            | Some p -> p
                            | None ->
                                let p = Camera.of_screen cam (x0, y0) in
                                held := Some p;
                                p
                          in
                          Camera.hold cam point (x1, y1)
                        end
                        else Camera.pan cam ~dx:(x1 -. x0) ~dy:(y1 -. y0);
                        act.on_view ();
                        (* Every position the pointer went through since the last
                         event, with its time. *)
                        let all =
                          if
                            Js.Optdef.test
                              (Js.Unsafe.coerce e)##.getCoalescedEvents
                          then e##getCoalescedEvents
                          else new%js Js.array_empty
                        in
                        if all##.length = 0 then
                          Inertia.Velocity.add samples ~time:(time e) x1 y1 0.
                        else
                          for i = 0 to all##.length - 1 do
                            Js.Optdef.iter (Js.array_get all i) (fun c ->
                                Inertia.Velocity.add samples ~time:(time c)
                                  (Js.to_float c##.clientX -. left)
                                  (Js.to_float c##.clientY -. top)
                                  0.)
                          done)
                | [ (ox, oy) ]
                  when match !tilting with
                       | `Yes -> true
                       | `No -> false
                       | `Maybe (sy, sd, turned) -> (
                           let my = (y1 +. oy) /. 2.
                           and d = Float.hypot (x1 -. ox) (y1 -. oy) in
                           if
                             Float.abs (d -. sd) >. 24.
                             || Float.abs (y1 -. oy)
                                >. turned +. (0.35 *. Float.abs (x1 -. ox))
                           then tilting := `No
                           else if Float.abs (my -. sy) >. 14. then begin
                             Inertia.Velocity.clear samples;
                             tilting := `Yes
                           end;
                           match !tilting with `Yes -> true | _ -> false) ->
                    g.turning <- true;
                    g.pitch <-
                      Float.max 0.
                        (Float.min Camera.max_pitch
                           (g.pitch -. ((y1 -. y0) *. 0.2)));
                    if g.pitch <. 2. && y1 >. y0 then g.pitch <- 0.
                | [ (ox, oy) ] ->
                    (* Two-finger pinch: the midpoint pans, the distance zooms. *)
                    act.on_pan ();
                    let mx0 = (x0 +. ox) /. 2. and my0 = (y0 +. oy) /. 2. in
                    let mx1 = (x1 +. ox) /. 2. and my1 = (y1 +. oy) /. 2. in
                    Camera.pan cam ~dx:(mx1 -. mx0) ~dy:(my1 -. my0);
                    let d0 = Float.hypot (x0 -. ox) (y0 -. oy)
                    and d1 = Float.hypot (x1 -. ox) (y1 -. oy) in
                    let dz =
                      if d0 >. 1. && d1 >. 1. then Float.log2 (d1 /. d0) else 0.
                    in
                    if dz <>. 0. then Camera.zoom_at cam (mx1, my1) dz;
                    (* And their angle turns, once clearly meant. *)
                    if turns && d0 >. 1. && d1 >. 1. then begin
                      let degrees y x = Float.atan2 y x *. 180. /. Float.pi in
                      let da =
                        Camera.difference
                          (degrees (y0 -. oy) (x0 -. ox))
                          (degrees (y1 -. oy) (x1 -. ox))
                      in
                      if g.turning then Camera.turn_at cam (mx1, my1) (-.da)
                      else begin
                        twist := !twist +. da;
                        if Float.abs !twist >. twist_start then
                          g.turning <- true
                      end
                    end;
                    act.on_view ();
                    let px, py, pz = !pinch_pan in
                    let px = px +. (mx1 -. mx0)
                    and py = py +. (my1 -. my0)
                    and pz = pz +. dz in
                    pinch_pan := (px, py, pz);
                    pinch_centre := (mx1, my1);
                    Inertia.Velocity.add samples ~time:(time e) px py pz
                | _ -> ()));
            Int_tbl.replace pointers id p1;
            act.redraw ());
        Js._false
      end);
  (* The gesture is over: the labels are placed for the bearing, and a map left almost
     north up goes back to it. *)
  let settle_north () =
    if g.turning then begin
      g.turning <- false;
      act.on_view ();
      act.redraw ()
    end;
    twist := 0.;
    let north =
      cam.bearing <>. 0.
      && Float.abs (Camera.difference cam.bearing 0.) <. north_snap
    in
    if north then begin
      Motion.stop motion;
      Motion.move_to motion ~bearing:0. ~time:(now ()) ~duration_ms:200.
        ~cx:cam.cx ~cy:cam.cy ~zoom:cam.zoom;
      act.on_view ();
      act.redraw ()
    end
  in
  let end_turn ~cancel e =
    match !turn_drag with
    | Some (id, _, menu) when id = e##.pointerId ->
        turn_drag := None;
        turn_end := time e;
        if (not cancel) && !menu && !moved <=. 4. then begin
          let p = position canvas e in
          act.on_long_press p
        end;
        settle_north ();
        true
    | _ -> false
  in
  let release ~cancel e =
    let id = e##.pointerId in
    if Int_tbl.mem pointers id then begin
      let before = Int_tbl.length pointers in
      let was_gesturing = g.gesturing in
      Int_tbl.remove pointers id;
      g.gesturing <- Int_tbl.length pointers > 0 && not !holds_handle;
      let t = time e in
      if before = 2 && Int_tbl.length pointers = 1 then
        pinch_end :=
          if cancel then None
          else
            Some (Inertia.Velocity.estimate samples ~release:t, t, !pinch_centre);
      if Int_tbl.length pointers > 0 then restart t
      else begin
        let ptype = Js.to_string (Js.Unsafe.get e (Js.string "pointerType")) in
        let is_touch = String.equal ptype "touch" in
        (match !one_hand with
        | Some (ax, ay, _, dragged) ->
            one_hand := None;
            if (not cancel) && not !dragged then begin
              Motion.finish motion;
              Camera.zoom_at cam (ax, ay) 1.;
              act.on_view ();
              act.redraw ()
            end
        | None -> (
            if
              (not cancel) && is_touch && before = 1 && !moved <=. 6.
              && Option.is_none !dragging && (not !holds_handle)
              && (not !stopped) && not !long_pressed
            then last_touch_tap := Some (t, fst !down_at, snd !down_at);
            if
              (not cancel) && Option.is_none !dragging && (not !holds_handle)
              && (not !long_pressed) && !moved >. 4.
            then
              let fling =
                match !pinch_end with
                | Some (v, t1, centre) when t -. t1 <=. Inertia.pinch_grace ->
                    Option.bind v (Inertia.Fling.pinch config)
                    |> Option.map (fun f -> (f, centre, t))
                | _ ->
                    Option.bind (Inertia.Velocity.estimate samples ~release:t)
                      (fun (vx, vy, _) -> Inertia.Fling.pan config (vx, vy))
                    |> Option.map (fun f ->
                        (* From the last move: the first frame moves on from
                           where the pointer last was. *)
                        ( f,
                          (0., 0.),
                          Option.value ~default:t
                            (Inertia.Velocity.last_time samples) ))
              in
              match fling with
              | Some (f, anchor, start) ->
                  Motion.fling motion ~time:start f ~anchor;
                  act.on_view ();
                  act.redraw ()
              | None -> ()));
        Inertia.Velocity.clear samples;
        on_line := None;
        dragging := None;
        settle_north ();
        if was_gesturing && not g.gesturing then act.on_release ()
      end
    end;
    Js._false
  in
  let clear_pointers () =
    let was_turning = g.turning and was_gesturing = g.gesturing in
    cancel_long_press ();
    turn_drag := None;
    twist := 0.;
    g.turning <- false;
    Int_tbl.clear pointers;
    g.gesturing <- false;
    Inertia.Velocity.clear samples;
    on_line := None;
    dragging := None;
    pinch_end := None;
    one_hand := None;
    if was_turning then act.redraw ()
    else if was_gesturing then act.on_release ()
  in
  on Dom_html.Event.pointerup (fun e ->
      cancel_long_press ();
      if Int_tbl.mem pointers e##.pointerId then undo_long_press e;
      if end_turn ~cancel:false e then Js._false else release ~cancel:false e);
  on Dom_html.Event.pointercancel (fun e ->
      cancel_long_press ();
      if end_turn ~cancel:true e then Js._false else release ~cancel:true e);
  on (Dom_html.Event.make "lostpointercapture") (fun e ->
      cancel_long_press ();
      if end_turn ~cancel:true e then Js._false else release ~cancel:true e);
  on (Dom_html.Event.make "contextmenu") (fun e ->
      Dom.preventDefault e;
      cancel_long_press ();
      let was_long = !long_pressed in
      if Int_tbl.length pointers > 0 then long_pressed := true;
      (* That of a press that may turn the map comes when it starts (Linux, macOS) or
         after it ends (Windows): what is there is shown when it ends, if it was only a
         click. *)
      let turn =
        match !turn_drag with
        | Some (_, _, menu) ->
            menu := true;
            true
        | None -> time e -. !turn_end <. 300.
      in
      if not (was_long || turn) then begin
        let p = position canvas (Js.Unsafe.coerce e) in
        act.on_long_press p
      end;
      Js._false);
  on Dom_html.Event.click (fun e ->
      if
        !moved <=. 4.
        && (Js.Unsafe.coerce e)##.detail <= 1
        && (not !holds_handle) && (not !stopped) && not !long_pressed
      then begin
        let p = position canvas e in
        act.on_click ~touch:!touched p
      end;
      long_pressed := false;
      Js._false);
  on Dom_html.Event.dblclick (fun e ->
      (* The second press of a finger has zoomed already. *)
      if not !touched then begin
        act.on_undo ();
        let p = position canvas e in
        Motion.zoom_by motion ~time:(now ()) p 1.;
        act.on_view ();
        act.redraw ()
      end;
      Js._false);
  (* Wheel: a notch eases (from the target of the ease in progress), a trackpad's
     stream of small deltas and a trackpad pinch (ctrlKey) zoom at once
     (Inertia.Wheel.classify). deltaMode is read first: Firefox then reports a
     mouse wheel in lines. *)
  ignore
    (Dom_html.addEventListenerWithOptions canvas Dom_html.Event.wheel
       ~passive:Js._false
       (Dom_html.handler (fun (e : Dom_html.wheelEvent Js.t) ->
            let mode : Inertia.Wheel.mode =
              match e##.deltaMode with
              | Delta_pixel -> Pixel
              | Delta_line -> Line
              | Delta_page -> Page
            in
            let dy = Js.to_float e##.deltaY and dx = Js.to_float e##.deltaX in
            let p = position canvas e
            and dz = Inertia.Wheel.zoom_delta mode dy in
            (match
               Inertia.Wheel.classify wheel ~time:(time e) mode ~dx ~dy
                 ~ctrl:(Js.to_bool e##.ctrlKey)
             with
            | Notch -> Motion.zoom_by motion ~time:(time e) p dz
            | Direct ->
                Motion.finish motion;
                Camera.zoom_at cam p dz);
            act.on_view ();
            act.redraw ();
            Js._false)));
  (* A hidden tab or unfocused window draws no frame: clear pointers and end motion. *)
  ignore
    (Dom_html.addEventListener Dom_html.window Dom_html.Event.blur
       (Dom_html.handler (fun _ ->
            clear_pointers ();
            Js._true))
       Js._false);
  ignore
    (Dom_html.addEventListener Dom_html.document
       (Dom_html.Event.make "visibilitychange")
       (Dom_html.handler (fun _ ->
            if Js.to_bool Dom_html.document##.hidden then begin
              clear_pointers ();
              Motion.finish motion;
              act.redraw ()
            end;
            Js._true))
       Js._false)
