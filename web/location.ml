open Js_of_ocaml
open Map_format

type fix = {
  lon : float;
  lat : float;
  fx : float;
  fy : float;
  accuracy_m : float;
  heading : float option;
  speed : float option;
}

type t = {
  frame : Map_pack.frame;
  cam : Camera.t;
  on_change : unit -> unit;
  on_center : lon:float -> lat:float -> min_zoom:float -> unit;
  on_toast : string -> unit;
  mutable button : Dom_html.buttonElement Js.t option;
  mutable fix : fix option;
  mutable compass : float option;
  mutable following : bool;
  mutable first_center : bool;
  mutable locating : bool;
  mutable watch_id : int option;
  mutable compass_installed : bool;
  mutable fix_listeners : (fx:float -> fy:float -> unit) list;
}

let clamp_lat lat = Float.min 85.05112878 (Float.max (-85.05112878) lat)

let norm_deg a =
  let x = Float.rem a 360. in
  if x <. 0. then x +. 360. else x

let angle_diff a b =
  let d = Float.rem (b -. a +. 540.) 360. -. 180. in
  if d <. -180. then d +. 360. else d

let effective_heading t =
  match t.fix with
  | None -> None
  | Some f -> (
      match (f.heading, f.speed) with
      | Some h, Some v when v >=. 1.5 -> Some h
      | _ -> ( match t.compass with Some c -> Some c | None -> f.heading))

let sync_button t =
  Option.iter
    (fun btn ->
      let cls =
        if t.locating then "map-btn locating"
        else if t.following && Option.is_some t.fix then "map-btn active"
        else if Option.is_some t.fix then "map-btn located"
        else "map-btn"
      in
      btn##.className := Js.string cls;
      let title =
        match t.fix with
        | Some f ->
            let acc =
              if f.accuracy_m >=. 1000. then
                Tr.num (Printf.sprintf "±%.1f km" (f.accuracy_m /. 1000.))
              else Printf.sprintf "±%.0f m" (Float.round f.accuracy_m)
            in
            if t.following then Tr.f "Following location (%s)" [ acc ]
            else Tr.f "Recenter on location (%s)" [ acc ]
        | None ->
            if t.locating then Tr.s "Locating…"
            else Tr.s "Center on current location"
      in
      btn##.title := Js.string title;
      btn##setAttribute (Js.string "aria-label") (Js.string title))
    t.button

let blue a = { Map_pack.r = 26. /. 255.; g = 115. /. 255.; b = 232. /. 255.; a }

(* A cone of 68 degrees to the north, turned by the heading. *)
let cone =
  Marks.image ~left:(-30.) ~top:(-53.) ~right:30. ~bottom:1. (fun c ~dpr:_ ->
      let f = Js.float in
      let g =
        c##createRadialGradient (f 0.) (f 0.) (f 0.) (f 0.) (f 0.) (f 52.)
      in
      List.iter
        (fun (at, a) ->
          g##addColorStop (f at)
            (Js.string (Printf.sprintf "rgba(26,115,232,%.2f)" a)))
        [ (0., 0.68); (0.55, 0.32); (1., 0.) ];
      c##.fillStyle_gradient := g;
      let half = 34. *. Float.pi /. 180. and up = -.Float.pi /. 2. in
      c##beginPath;
      c##moveTo (f 0.) (f 0.);
      c##arc (f 0.) (f 0.) (f 52.) (f (up -. half)) (f (up +. half)) Js._false;
      c##closePath;
      c##fill)

let dot =
  Marks.image ~left:(-17.) ~top:(-16.) ~right:17. ~bottom:18. (fun c ~dpr ->
      let disc r colour =
        c##beginPath;
        c##arc (Js.float 0.) (Js.float 0.) (Js.float r) (Js.float 0.)
          (Js.float (2. *. Float.pi))
          Js._false;
        c##.fillStyle := Js.string colour;
        c##fill
      in
      Marks.shadow c ~dpr ~dy:1. ~sigma:2. 0.32;
      disc 9.5 "#ffffff";
      Marks.shadow c ~dpr ~dy:0. ~sigma:0. 0.;
      disc 6.5 "#1a73e8")

let create ~frame ~cam ~on_change ~on_center ~on_toast =
  {
    frame;
    cam;
    on_change;
    on_center;
    on_toast;
    button = None;
    fix = None;
    compass = None;
    following = false;
    first_center = true;
    locating = false;
    watch_id = None;
    compass_installed = false;
    fix_listeners = [];
  }

let set_button t btn =
  t.button <- Some btn;
  sync_button t

let put t marks =
  Option.iter
    (fun f ->
      let x, y = Camera.to_screen t.cam (f.fx, f.fy) in
      if Float.is_finite x && Float.is_finite y then begin
        let r =
          f.accuracy_m
          *. Mercator.units_per_metre f.lat
          *. Camera.pixels_per_unit t.cam
        in
        let max_r = Float.max t.cam.width t.cam.height +. 200. in
        let r = Float.min r max_r in
        if
          r >=. 10. && x >. -.r && y >. -.r
          && x <. t.cam.width +. r
          && y <. t.cam.height +. r
        then
          Marks.disc marks ~fill:(blue 0.14) ~stroke:(blue 0.42) ~width:1.5 ~x
            ~y r;
        (match effective_heading t with
        | Some deg when Float.is_finite deg ->
            Marks.put marks cone
              ~angle:(norm_deg (deg -. t.cam.bearing))
              ~x ~y ()
        | _ -> ());
        Marks.put marks dot ~x ~y ()
      end)
    t.fix

let screen_angle () =
  let v : Js.Unsafe.any =
    Js.Unsafe.js_expr
      "(screen && screen.orientation && typeof screen.orientation.angle === \
       'number') ? screen.orientation.angle : (typeof window.orientation === \
       'number' ? window.orientation : 0)"
  in
  Js.float_of_number (Js.Unsafe.coerce v)

let update_compass t deg =
  if Float.is_finite deg then
    let deg = norm_deg deg in
    let next =
      match t.compass with
      | None -> Some deg
      | Some prev ->
          let d = angle_diff prev deg in
          if Float.abs d <. 1.5 then None
          else Some (norm_deg (prev +. (d *. 0.35)))
    in
    match next with
    | None -> ()
    | Some h ->
        t.compass <- Some h;
        if Option.is_some t.fix then t.on_change ()

let install_compass t =
  if not t.compass_installed then begin
    t.compass_installed <- true;
    let on_event ~prefer_absolute e =
      let wk : Js.Unsafe.any =
        Js.Unsafe.get e (Js.string "webkitCompassHeading")
      in
      if String.equal (Js.to_string (Js.typeof wk)) "number" then
        update_compass t (Js.float_of_number (Js.Unsafe.coerce wk))
      else
        let abs_v : Js.Unsafe.any = Js.Unsafe.get e (Js.string "absolute") in
        let alpha : Js.Unsafe.any = Js.Unsafe.get e (Js.string "alpha") in
        if
          (prefer_absolute || Js.Unsafe.equals abs_v Js._true)
          && String.equal (Js.to_string (Js.typeof alpha)) "number"
        then
          let a = Js.float_of_number (Js.Unsafe.coerce alpha) in
          update_compass t (360. -. a +. screen_angle ())
    in
    let has_abs =
      Js.to_bool (Js.Unsafe.js_expr "'ondeviceorientationabsolute' in window")
    in
    if has_abs then
      ignore
        (Dom_html.addEventListener Dom_html.window
           (Dom_html.Event.make "deviceorientationabsolute")
           (Dom_html.handler (fun e ->
                on_event ~prefer_absolute:true e;
                Js._true))
           Js._false);
    ignore
      (Dom_html.addEventListener Dom_html.window
         (Dom_html.Event.make "deviceorientation")
         (Dom_html.handler (fun e ->
              on_event ~prefer_absolute:false e;
              Js._true))
         Js._false)
  end

(* iOS 13+ requires DeviceOrientationEvent.requestPermission() inside a user gesture. *)
let request_compass_permission t =
  let req : Js.Unsafe.any =
    Js.Unsafe.js_expr
      "(typeof DeviceOrientationEvent !== 'undefined' && typeof \
       DeviceOrientationEvent.requestPermission === 'function') ? \
       DeviceOrientationEvent.requestPermission : null"
  in
  if Js.Unsafe.equals req Js.null then install_compass t
  else
    let p : Js.Unsafe.any = Js.Unsafe.fun_call req [||] in
    let on_ok =
      Js.wrap_callback (fun res ->
          if String.equal (Js.to_string (Js.Unsafe.coerce res)) "granted" then
            install_compass t)
    and on_err = Js.wrap_callback (fun _ -> ()) in
    ignore
      (Js.Unsafe.meth_call p "then"
         [| Js.Unsafe.inject on_ok; Js.Unsafe.inject on_err |]
        : Js.Unsafe.any)

let opt_number (obj : Js.Unsafe.any) field =
  let v : Js.Unsafe.any = Js.Unsafe.get obj (Js.string field) in
  if String.equal (Js.to_string (Js.typeof v)) "number" then
    let f = Js.float_of_number (Js.Unsafe.coerce v) in
    if Float.is_finite f then Some f else None
  else None

let apply_fix t ~lon ~lat ~accuracy_m ~heading ~speed =
  let lat = clamp_lat lat in
  let fx = Mercator.x_of_lon lon -. t.frame.origin_x
  and fy = Mercator.y_of_lat lat -. t.frame.origin_y in
  let accuracy_m =
    if Float.is_finite accuracy_m && accuracy_m >. 0. then accuracy_m else 0.
  in
  t.fix <- Some { lon; lat; fx; fy; accuracy_m; heading; speed };
  t.locating <- false;
  sync_button t;
  List.iter (fun cb -> cb ~fx ~fy) t.fix_listeners;
  if t.following then begin
    let min_zoom = if t.first_center then 16. else 0. in
    t.first_center <- false;
    t.on_center ~lon ~lat ~min_zoom
  end;
  t.on_change ()

let start_watch t ~interactive =
  match t.watch_id with
  | Some _ -> ()
  | None ->
      let geo : Js.Unsafe.any =
        Js.Unsafe.js_expr
          "(typeof navigator !== 'undefined' && navigator.geolocation) ? \
           navigator.geolocation : null"
      in
      if Js.Unsafe.equals geo Js.null then begin
        t.locating <- false;
        t.following <- false;
        sync_button t;
        if interactive then t.on_toast (Tr.s "Geolocation is not supported")
      end
      else begin
        let on_pos =
          Js.wrap_callback (fun pos ->
              let coords : Js.Unsafe.any =
                Js.Unsafe.get pos (Js.string "coords")
              in
              match
                (opt_number coords "longitude", opt_number coords "latitude")
              with
              | Some lon, Some lat ->
                  let accuracy_m =
                    Option.value (opt_number coords "accuracy") ~default:0.
                  in
                  let heading = opt_number coords "heading" in
                  let speed = opt_number coords "speed" in
                  apply_fix t ~lon ~lat ~accuracy_m ~heading ~speed
              | _ -> ())
        in
        let on_err =
          Js.wrap_callback (fun err ->
              let code =
                Option.value (opt_number err "code") ~default:0. |> int_of_float
              in
              let was_waiting = t.locating || t.following in
              t.locating <- false;
              if code = 1 then begin
                (* PERMISSION_DENIED: stop watching. *)
                (match t.watch_id with
                | Some id ->
                    ignore
                      (Js.Unsafe.meth_call geo "clearWatch"
                         [| Js.Unsafe.inject id |]
                        : Js.Unsafe.any);
                    t.watch_id <- None
                | None -> ());
                t.following <- false
              end
              else if Option.is_none t.fix then t.following <- false;
              sync_button t;
              if was_waiting then
                let msg =
                  match code with
                  | 1 -> Tr.s "Location permission denied"
                  | 2 -> Tr.s "Location unavailable"
                  | 3 -> Tr.s "Location timed out"
                  | _ -> Tr.s "Unable to determine location"
                in
                t.on_toast msg)
        in
        let opts =
          Js.Unsafe.obj
            [|
              ("enableHighAccuracy", Js.Unsafe.inject Js._true);
              ("maximumAge", Js.Unsafe.inject 5000);
              ("timeout", Js.Unsafe.inject 15000);
            |]
        in
        let id : int =
          Js.Unsafe.meth_call geo "watchPosition"
            [|
              Js.Unsafe.inject on_pos;
              Js.Unsafe.inject on_err;
              Js.Unsafe.inject opts;
            |]
        in
        t.watch_id <- Some id;
        if not interactive then install_compass t
      end

let start_if_granted t =
  let query : Js.Unsafe.any =
    Js.Unsafe.js_expr
      "(typeof navigator !== 'undefined' && navigator.permissions && typeof \
       navigator.permissions.query === 'function') ? \
       navigator.permissions.query.bind(navigator.permissions) : null"
  in
  if not (Js.Unsafe.equals query Js.null) then begin
    let arg =
      Js.Unsafe.obj [| ("name", Js.Unsafe.inject (Js.string "geolocation")) |]
    in
    let p : Js.Unsafe.any =
      Js.Unsafe.fun_call query [| Js.Unsafe.inject arg |]
    in
    let on_ok =
      Js.wrap_callback (fun status ->
          let state : Js.js_string Js.t =
            Js.Unsafe.get status (Js.string "state")
          in
          if String.equal (Js.to_string state) "granted" then
            start_watch t ~interactive:false)
    and on_err = Js.wrap_callback (fun _ -> ()) in
    ignore
      (Js.Unsafe.meth_call p "then"
         [| Js.Unsafe.inject on_ok; Js.Unsafe.inject on_err |]
        : Js.Unsafe.any)
  end

let recenter t =
  request_compass_permission t;
  match t.fix with
  | Some f ->
      t.following <- true;
      t.first_center <- false;
      t.locating <- false;
      sync_button t;
      t.on_center ~lon:f.lon ~lat:f.lat ~min_zoom:16.;
      t.on_change ()
  | None ->
      t.following <- true;
      t.first_center <- true;
      t.locating <- true;
      sync_button t;
      start_watch t ~interactive:true

let follow t =
  t.following <- true;
  t.first_center <- false;
  if Option.is_none t.fix then t.locating <- true;
  sync_button t;
  start_watch t ~interactive:false

let on_user_pan t =
  if t.following then begin
    t.following <- false;
    sync_button t
  end

let set_mock t ~lon ~lat ~accuracy_m ~heading =
  t.compass <- None;
  apply_fix t ~lon ~lat ~accuracy_m ~heading ~speed:None

let clear t =
  t.fix <- None;
  t.compass <- None;
  t.following <- false;
  t.locating <- false;
  sync_button t;
  t.on_change ()

let position t = match t.fix with Some f -> Some (f.fx, f.fy) | None -> None
let is_following t = t.following
let is_locating t = t.locating

let ensure_watching t ~interactive =
  if Option.is_none t.fix && Option.is_none t.watch_id then begin
    t.locating <- true;
    sync_button t
  end;
  start_watch t ~interactive

let on_fix t cb = t.fix_listeners <- cb :: t.fix_listeners

let hud_line t =
  match t.fix with
  | None -> []
  | Some f ->
      let hdg =
        match effective_heading t with
        | Some h -> Printf.sprintf " · hdg %.0f°" (norm_deg h)
        | None -> ""
      in
      [
        Printf.sprintf "location %.5f, %.5f · ±%.0f m%s%s" f.lat f.lon
          f.accuracy_m hdg
          (if t.following then " (following)" else "");
      ]
