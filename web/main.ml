(* The viewer: fetches a map pack (M6a, [pack=]) or a chunked map (M6b, [map=]: a
   manifest, then chunks by HTTP range as the view needs them), draws it, pans and
   zooms; with a routing pack (M7), routes between clicked points.

   URL parameters: [map] (default data/france.map) or [pack], [view=lon,lat,zoom]
   (default: the whole extent), [routing] (a routing pack: enables routing), [wasm] (the
   routing runtime, default data/routing.wasm), [profile] (car, foot, bicycle,
   bicycle_fast, bicycle_safe), [route=lon,lat;lon,lat]; chunked maps:
   [decoder=ocaml|bytes] (the coded triangles decoded by OCaml instead of the Rust wasm
   module), [tier=K] (force a tier),
   [cache=MB], [layering=0], [casing=0] (no road casings: to measure their cost);
   [inertia=0] (no fling nor wheel easing), [flingdecay=MS], [pinchdecay=MS],
   [wheelease=MS] (web/inertia/inertia.mli). [window.__map] is a debug and test hook (see
   web/README.md). *)

open Js_of_ocaml
open Map_format

let window = Dom_html.window
let document = Dom_html.document
let now () = Js.to_float Performance.performance##now

let reject_msg msg =
  Promise.reject
    (Promise.error_of_any
       (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg))))

let clamp_lat lat = Float.min 85.05112878 (Float.max (-85.05112878) lat)

type scene =
  | Pack of Renderer.t * Map_pack.t
  | Chunked of Chunk_renderer.t * Chunk_loader.t

(* The map tilted ({!Terrain_view}): what it needs besides, made when first tilted. *)
type tilt = {
  view : Terrain_view.t;
  middle : Relief.t Lazy.t;  (** Of the second picture. *)
  distant : (Chunk_loader.t * Relief.t) Lazy.t array;
      (** Of the pictures from the third, made when first needed. *)
  mutable dense_buildings : bool;
      (** True when raised 3D buildings are heavy (with hysteresis), letting
          terrain/ground quality step up when few buildings are present. *)
  mutable in_motion : bool;
      (** Updated each frame so in-progress split redraws step up their frame
          budget immediately once the camera stops moving. *)
  mutable last_cam : (float * float * float * float * float) option;
      (** [(cx, cy, zoom, bearing, pitch)] of the previous tilted frame. *)
  mutable last_cam_ms : float;
      (** Timestamp when the tilted camera last changed. *)
  mutable distant_rr : int;
      (** Round-robin starting offset across distant loaders while moving. *)
}

type app = {
  canvas : Dom_html.canvasElement Js.t;
  cam : Camera.t;
  scene : scene;
  gl : Gl.ctx;
  frame : Map_pack.frame;
  mutable background : Map_pack.colour;
  mutable theme : Map_theme.t;
  mutable theme_auto : bool;
  mutable theme_buttons :
    (Map_theme.t option * Dom_html.buttonElement Js.t) list;
  hud : Hud.t;
  info : string;
  info_url : string;
  mutable stats : Renderer.stats;
  mutable scheduled : bool;
  mutable held : bool;  (** A benchmark draws: no redraw of our own. *)
  mutable needs_resize : bool;
  mutable context_lost : bool;
  mutable broken : bool;  (** A program failed: nothing is drawn any more. *)
  mutable hud_hidden : bool;
  mutable routes : Map_theme.routes;
  mutable text_scale : float;
  mutable sync_route_toggles : unit -> unit;
  mutable relief_enabled : bool;
  mutable last_hud_ms : float;
  dpr_override : float option;
      (** [dpr=]: the device pixel ratio to draw at. *)
  mutable route : Route_ui.t option;
  relief : Relief.t option;
  labels : Label_layer.t option;  (** Chunked maps (M9). *)
  motion : Motion.t;  (** Flings and wheel easing. *)
  location : Location.t;  (** Current GPS/compass location and follow mode. *)
  toast : string -> unit;
  mutable offline_btn : Dom_html.buttonElement Js.t option;
  mutable update_offline_cta : unit -> unit;
  mutable toggle_offline : unit -> unit;
  mutable offline_here : unit -> string;
      (** The region in view, and whether it is downloaded. *)
  mutable map_shown : unit -> unit;
  mutable update_ready : string -> unit;
      (** A reload would bring a new version, of what the message says. *)
  mutable app_updated : unit -> unit;
      (** The next page opened will be of a newer build. Called again at each
          check. *)
  mutable route_btn : Dom_html.buttonElement Js.t option;
  mutable route_toggle : unit -> unit;
  mutable attach_route : Routing.t * string -> unit;
  mutable show_route_btn : unit -> unit;
  mutable route_open_with : slot:int -> ?label:string -> float -> float -> unit;
      (** Slot 0: the origin; 1: the destination. *)
  mutable route_open_stops : (float * float) list -> unit;
  mutable relief_gen : int;
  mutable add_inspected_stop : unit -> unit;
  mutable route_add_stop : ?label:string -> float -> float -> unit;
  mutable route_alternative_at : touch:bool -> float * float -> int option;
      (** {!Route_ui.alternative_at}, but where a tap sets a point. *)
  mutable route_map_click :
    touch:bool -> float * float -> float * float -> bool;
  mutable route_on_drag : int -> float -> float -> unit;
  mutable route_sync : unit -> unit;
  mutable update_scale : unit -> unit;
  mutable schedule_save : unit -> unit;
  mutable inspect_at : float * float -> bool;
  mutable inspect_point : float * float -> unit;
  mutable refresh_inspect : unit -> unit;
  mutable close_inspect : unit -> unit;
  marks : Marks.t;
  mutable regions : Region_overlay.t option;  (** Those downloaded. *)
  mutable put_pin : unit -> unit;
  mutable update_compass : unit -> unit;
  mutable turning : bool;  (** By a gesture in progress. *)
  mutable gesturing : bool;  (** Active pointer pan/pinch on the map. *)
  mutable pitch : float;  (** Wanted; the camera's follows. *)
  mutable pitch_speed : float;  (** Degrees per second. *)
  mutable pitch_time : float;
  mutable pitch_kept : float;  (** The one the camera has reached. *)
  mutable base : float;
      (** The height of the centre of the view tilted, metres; nan: that of the
          ground there. *)
  mutable tilting : bool;
      (** The camera's still moves, or a picture is late. *)
  mutable tilt_label_timer : bool;
  chunk_budget : float option;
      (** Configured upload budget (ms/frame); throttled during 3D motion. *)
  mutable version : int;  (** Of what the map shows. *)
  mutable changed : bool;  (** Since the last frame, maybe. *)
  mutable tilt : tilt option;
  make_tilt : unit -> tilt option;
  mutable update_tilt : unit -> unit;
  mutable put_profile : unit -> unit;
  mutable track : Track.t option;
  mutable transit : Transit_layer.t option;
  mutable close_route : unit -> unit;
  mutable shrink_panels : unit -> unit;
  mutable open_place : cat:string -> Favourites.place -> unit;
  favourites : Favourites.t;
  mutable favourites_changed : unit -> unit;
}

(* ---- Drawing ---- *)

let resize app =
  let c = app.cam in
  let dpr =
    match app.dpr_override with
    | Some d -> d
    | None -> Js.to_float window##.devicePixelRatio
  in
  if app.needs_resize || dpr <>. c.dpr then begin
    app.needs_resize <- false;
    c.width <- float app.canvas##.clientWidth;
    c.height <- float app.canvas##.clientHeight;
    c.dpr <- dpr;
    let w = int_of_float (Float.round (c.width *. c.dpr))
    and h = int_of_float (Float.round (c.height *. c.dpr)) in
    let surface = Gl.surface app.gl in
    if surface##.width <> w then surface##.width := w;
    if surface##.height <> h then surface##.height := h
  end

let mb x = x /. 1048576.
let decoder_name = Chunk_renderer.decoder_name

let chunk_lines app =
  match app.scene with
  | Pack _ -> []
  | Chunked (r, l) -> (
      let s = Chunk_loader.stats l in
      [
        Printf.sprintf
          "tier %d%s · chunks: %d visible, %d loaded, %d in flight, %d drawn · \
           %s decoder"
          s.tier
          (if s.fallback >= 0 then
             Printf.sprintf " (drawing tier %d under it)" s.fallback
           else "")
          s.visible s.loaded s.in_flight s.drawn_chunks (decoder_name r);
        Printf.sprintf
          "cache %.1f / %.0f MB · fetched %.1f MB in %d requests (%d aborted) \
           · upload %.2f ms/chunk (max %.1f)"
          (mb (float s.cached_bytes))
          (mb (float s.limit_bytes))
          (mb s.fetched_bytes) s.requests s.aborted
          (if s.uploads = 0 then 0. else s.upload_ms /. float s.uploads)
          s.upload_max_ms;
      ]
      @ (if s.pages = 0 then []
         else
           [
             Printf.sprintf
               "index pages: %d of %d loaded · %.2f MB in %d requests"
               s.pages_loaded s.pages (mb s.page_bytes) s.page_requests;
           ])
      @ Offline.hud_line s (* M8: the offline store *)
      @
      match app.labels with
      | None -> []
      | Some ll ->
          let ls = Label_layer.stats ll in
          [
            Printf.sprintf
              "labels %d placed of %d%s%s (%d chunks%s) · place %.1f ms (max \
               %.1f) · layout %.1f ms · atlas %d texts, %.0f%% used, %d resets"
              ls.placed ls.candidates
              (if ls.poi_candidates > 0 then
                 Printf.sprintf ", points of interest %d of %d" ls.pois
                   ls.poi_candidates
               else "")
              (if ls.dropped > 0 then
                 Printf.sprintf ", %d dropped (atlas full)" ls.dropped
               else "")
              s.label_chunks
              (if s.labels_complete then "" else ", loading")
              ls.place_ms ls.place_max_ms ls.layout_ms ls.atlas.entries
              (100. *. ls.atlas.used) ls.atlas.resets;
          ])

(* While the map turns, its labels only follow it; they are placed again once it stops, or
   before some are too far from upright along their streets. *)
let sync_label_bearing app =
  let cam = app.cam in
  (* Over a relief, the zoom of a tilted view changes all the time: not its names. *)
  if (not (Camera.tilted cam)) || Float.abs (cam.zoom -. cam.label_zoom) >. 0.4
  then cam.label_zoom <- cam.zoom;
  if
    Camera.tilted cam
    && Float.abs (Camera.difference cam.label_bearing cam.bearing) <. 25.
  then ()
  else if
    (not (app.turning || Motion.turning app.motion))
    || Float.abs (Camera.difference cam.label_bearing cam.bearing) >. 35.
  then cam.label_bearing <- cam.bearing

let elevation_nan app tilt fx fy =
  if not app.relief_enabled then Float.nan
  else
    let h =
      match app.relief with
      | Some d ->
          let h = Relief.elevation_nan d app.frame ~fx ~fy in
          if Float.is_nan h && Lazy.is_val tilt.middle then
            Relief.elevation_nan (Lazy.force tilt.middle) app.frame ~fx ~fy
          else h
      | None -> Float.nan
    in
    if not (Float.is_nan h) then h
    else
      let dist = tilt.distant in
      let len = Array.length dist in
      let rec go i =
        if i >= len then Float.nan
        else
          let l = Array.unsafe_get dist i in
          if Lazy.is_val l then
            let v =
              Relief.elevation_nan (snd (Lazy.force l)) app.frame ~fx ~fy
            in
            if not (Float.is_nan v) then v else go (i + 1)
          else go (i + 1)
      in
      go 0

(* The ground around the centre, and no hill between the eye and it. *)
let set_ground app tilt =
  let cam = app.cam in
  let at_nan = elevation_nan app tilt in
  let at_above_nan floor_m fx fy =
    if not app.relief_enabled then Float.nan
    else
      let h =
        match app.relief with
        | Some d ->
            let h =
              Relief.elevation_above_nan ~floor:floor_m d app.frame ~fx ~fy
            in
            if Float.is_nan h && Lazy.is_val tilt.middle then
              Relief.elevation_above_nan ~floor:floor_m (Lazy.force tilt.middle)
                app.frame ~fx ~fy
            else h
        | None -> Float.nan
      in
      if not (Float.is_nan h) then h
      else
        let dist = tilt.distant in
        let len = Array.length dist in
        let rec go i =
          if i >= len then Float.nan
          else
            let l = Array.unsafe_get dist i in
            if Lazy.is_val l then
              let v =
                Relief.elevation_above_nan ~floor:floor_m
                  (snd (Lazy.force l))
                  app.frame ~fx ~fy
              in
              if not (Float.is_nan v) then v else go (i + 1)
            else go (i + 1)
        in
        go 0
  in
  if
    (not (Camera.tilted cam))
    || (not app.relief_enabled) || Motion.gliding app.motion
  then app.base <- Float.nan;
  if Float.is_nan app.base then begin
    let h = at_nan cam.cx cam.cy in
    if not (Float.is_nan h) then app.base <- h
  end;
  let whole = Tree_layer.ground app.frame cam.cy in
  let k = whole *. Camera.rise cam in
  let rises k h0 x y =
    let h = at_nan x y in
    if Float.is_nan h then -.h0 *. k else (h -. h0) *. k
  in
  let rises_above k h0 floor_g x y =
    let h = at_above_nan (h0 +. (floor_g /. k)) x y in
    if Float.is_nan h then -.h0 *. k else (h -. h0) *. k
  in
  let max_ground k h0 =
    if not app.relief_enabled then 0.
    else
      let m = ref Float.neg_infinity in
      let note d =
        let h = Relief.max_elevation d in
        if h >. !m then m := h
      in
      Option.iter note app.relief;
      if Lazy.is_val tilt.middle then note (Lazy.force tilt.middle);
      Array.iter
        (fun l -> if Lazy.is_val l then note (snd (Lazy.force l)))
        tilt.distant;
      if Float.is_finite !m then Float.max (-.h0 *. k) ((!m -. h0) *. k)
      else -.h0 *. k
  in
  let around h0 =
    cam.ground <- rises k h0;
    cam.ground_above <- rises_above k h0;
    cam.flat_ground <- not app.relief_enabled;
    cam.max_ground <- max_ground k h0
  in
  let base () = if Float.is_nan app.base then 0. else app.base in
  around (base ());
  let d = Camera.eye_distance cam in
  (* The centre has left the ground as the map moved: it goes to the ground seen in the
     middle of the screen, from the same eye. *)
  if
    Camera.tilted cam
    && (not (Float.is_nan app.base))
    && (not (Motion.easing app.motion))
    && Float.abs (cam.ground cam.cx cam.cy *. Camera.pixels_per_unit cam) >. 0.5
  then begin
    let x, y = Camera.of_screen cam (cam.width /. 2., cam.height /. 2.) in
    let up = cam.ground x y in
    let d' = d -. (up *. Camera.pixels_per_unit cam /. cam.tcos) in
    let zoom = cam.zoom +. Float.log2 (d /. Float.max (0.05 *. d) d') in
    if zoom >. Camera.min_zoom && zoom <. Camera.max_zoom then begin
      cam.cx <- x;
      cam.cy <- y;
      cam.zoom <- zoom;
      app.base <- app.base +. (up /. k);
      around app.base
    end
  end;
  let h0 = base () in
  let s = Camera.pixels_per_unit cam in
  (* The eye, and what is before it, this far above the ground. *)
  let free ~least pitch =
    let a = pitch *. Float.pi /. 180. in
    List.for_all
      (fun t ->
        let x, y = Camera.unturn cam 0. (-.t *. d *. Float.sin a /. s) in
        (rises whole h0 (cam.cx +. x) (cam.cy +. y) *. s) +. (least *. t *. d)
        <. t *. d *. Float.cos a)
      [ 0.3; 0.45; 0.6; 0.8; 1. ]
  in
  let allowed ~least p =
    if p <=. 10. || free ~least p then p
    else
      let rec search lo hi n =
        if n = 0 then lo
        else
          let m = (lo +. hi) /. 2. in
          if free ~least m then search m hi (n - 1) else search lo m (n - 1)
      in
      search 10. p 9
  in
  (* Well above the ground when the tilt is chosen; then it stays the same as the map
     moves, or the view would nod, but for a mountain about to be met. What it is lowered
     to is what is wanted from then on. *)
  let chosen = app.pitch <>. app.pitch_kept in
  let target = allowed ~least:(if chosen then 0.3 else 0.1) app.pitch in
  let step = target -. cam.pitch in
  let time = now () in
  let dt =
    if app.pitch_speed =. 0. then 0.008
    else Float.max 0.001 (Float.min 0.034 ((time -. app.pitch_time) /. 1000.))
  in
  app.pitch_time <- time;
  let moving = Float.abs step >. 0.05 in
  (* A spring that does not swing: it starts as gently as it ends, in the same time
     whatever the rate of the frames. *)
  let step =
    if not moving then begin
      app.pitch_speed <- 0.;
      step
    end
    else begin
      (* Close to the fingers; slower when the button is pressed. *)
      let w = if app.turning then 22. else 11. in
      let e = Float.exp (-.w *. dt) in
      let b = (app.pitch_speed -. (w *. step)) *. dt in
      let left = (b -. step) *. e in
      app.pitch_speed <- (app.pitch_speed -. (w *. b)) *. e;
      let next = step +. left in
      if chosen then next
      else
        let most = 36. *. dt in
        Float.max (-.most) (Float.min most next)
    end
  in
  Camera.set_pitch cam (if moving then cam.pitch +. step else target);
  if
    (not moving)
    && ((not (Float.is_nan app.base))
       || (not app.relief_enabled)
       || not (Camera.tilted cam))
  then begin
    app.pitch <- target;
    app.pitch_kept <- target
  end;
  if not (Camera.tilted cam) then app.base <- Float.nan;
  let k_final = whole *. Camera.rise cam in
  cam.ground <- rises k_final h0;
  cam.ground_above <- rises_above k_final h0;
  cam.flat_ground <- not app.relief_enabled;
  cam.max_ground <- max_ground k_final h0;
  (h0, moving)

let tilted_views app =
  let cam = app.cam in
  let base = if Float.is_nan app.base then 0. else app.base in
  let below =
    Float.max 0. (Float.min 2500. base)
    *. Tree_layer.ground app.frame cam.cy
    *. Camera.pixels_per_unit cam
  in
  Terrain_view.views cam ~below

let wide_camera app =
  if Camera.tilted app.cam then (tilted_views app).pictures.(1) else app.cam

let draw_tilted app tilt r l ~h0 ~pitch_moving =
  let cam = app.cam in
  let v = tilted_views app in
  let t_now = now () in
  (match tilt.last_cam with
  | Some (cx, cy, z, b, p)
    when cx =. cam.cx && cy =. cam.cy && z =. cam.zoom && b =. cam.bearing
         && p =. cam.pitch ->
      ()
  | _ ->
      tilt.last_cam <- Some (cam.cx, cam.cy, cam.zoom, cam.bearing, cam.pitch);
      tilt.last_cam_ms <- t_now);
  let drag_moving =
    (app.gesturing || app.turning) && t_now -. tilt.last_cam_ms <. 80.
  in
  let in_motion = Motion.active app.motion || pitch_moving || drag_moving in
  tilt.in_motion <- in_motion;
  let cap_budget cap =
    match app.chunk_budget with
    | Some b -> Some (Float.min b cap)
    | None -> Some cap
  in
  let total_budget = if in_motion then cap_budget 3. else app.chunk_budget in
  let n_pics = Array.length v.pictures in
  let has_distant_queued =
    in_motion
    &&
    let rec check i =
      if i >= n_pics then false
      else
        let d = tilt.distant.(i - 2) in
        (Lazy.is_val d && Chunk_loader.queued (fst (Lazy.force d)) > 0)
        || check (i + 1)
    in
    check 2
  in
  let near_budget =
    if not in_motion then app.chunk_budget
    else if has_distant_queued then cap_budget 2.2
    else total_budget
  in
  let distant_budget =
    if not in_motion then app.chunk_budget
    else if Chunk_loader.queued l > 0 then cap_budget 1.0
    else cap_budget 1.5
  in
  (* Over a relief the zoom changes as the view moves: the levels stay for longer. The
     relief of each picture but the first is a level coarser, as its pixels are. *)
  Chunk_loader.set_hysteresis l 0.7;
  Chunk_loader.set_budget ?total:total_budget l near_budget;
  Chunk_loader.update l v.pictures.(1);
  let relief i =
    if not app.relief_enabled then None
    else if i = 0 then app.relief
    else if i = 1 then Some (Lazy.force tilt.middle)
    else Some (snd (Lazy.force tilt.distant.(i - 2)))
  in
  let loader i = if i < 2 then l else fst (Lazy.force tilt.distant.(i - 2)) in
  let n_dist = max 0 (n_pics - 2) in
  if n_dist > 0 then begin
    let start = if in_motion then tilt.distant_rr mod n_dist else 0 in
    for k = 0 to n_dist - 1 do
      let i = 2 + ((start + k) mod n_dist) in
      let l' = loader i in
      Chunk_loader.set_budget ?total:total_budget l' distant_budget;
      Chunk_loader.update ~keep_spent:true l' v.pictures.(i)
    done;
    if in_motion then tilt.distant_rr <- (start + 1) mod n_dist
  end;
  let update_relief () =
    for i = 0 to Array.length v.pictures - 1 do
      Option.iter
        (fun d ->
          Relief.update ~reserve:true
            ~shift:(if i = 0 || i = 2 then 0 else 1)
            d app.frame
            (if i = 0 then v.pictures.(1) else v.pictures.(i));
          if i = 0 then Relief.set_gaps d [])
        (relief i)
    done
  in
  let tree_stamp = ref 0 in
  let update_labels () =
    Option.iter
      (fun ll ->
        Label_layer.update ll cam (Chunk_loader.labels l);
        let version, trees = Label_layer.trees ll in
        tree_stamp := version;
        Tree_layer.set_trees (Chunk_renderer.trees r) ~version trees;
        Label_layer.set_contours ll cam ~step:0 (Some []))
      app.labels
  in
  let stats = ref Renderer.{ draw_calls = 0; triangles = 0; segments = 0 } in
  let count (b : Renderer.stats) =
    let a = !stats in
    stats :=
      {
        draw_calls = a.draw_calls + b.draw_calls;
        triangles = a.triangles + b.triangles;
        segments = a.segments + b.segments;
      }
  in
  let compute_stamps () =
    let ground_stamp =
      if not app.relief_enabled then 0
      else
        let s = ref (Option.fold ~none:0 ~some:Relief.stamp app.relief) in
        if Lazy.is_val tilt.middle then
          s := !s + Relief.stamp (Lazy.force tilt.middle);
        !s + 1
    in
    let distant_stamp =
      Array.fold_left
        (fun s d ->
          if Lazy.is_val d then s + Relief.stamp (snd (Lazy.force d)) else s)
        0 tilt.distant
    in
    let near_stamp = ground_stamp in
    let ground_stamp =
      if app.relief_enabled then ground_stamp + distant_stamp else ground_stamp
    in
    (near_stamp, distant_stamp, ground_stamp)
  in
  let ground_fn x y =
    cam.ground x y /. (Tree_layer.ground app.frame cam.cy *. Camera.rise cam)
  in
  let redrew = ref false in
  let run_terrain_update ~steep () =
    let bridge_ground_v =
      Bridge_layer.ground_version (Chunk_renderer.bridges r)
    in
    Terrain_view.update tilt.view cam v ~moving:in_motion
      ~version:(fun i ->
        let v =
          if i < 2 && cam.zoom >=. Bridge_layer.from_zoom then
            app.version + (bridge_ground_v * 100_003)
          else app.version
        in
        if (i = 1 || i = 2) && steep then v lxor 0x2000_0000 else v)
      ~chunk_stamp:(fun i -> Chunk_loader.touched (loader i))
      ~tree_stamp:(fun i ->
        if i < 2 && Tree_layer.opacity ~zoom:v.pictures.(i).zoom >. 0. then
          !tree_stamp
        else 0)
      ~contents:(fun i c ->
        let l' = loader i in
        {
          chunks =
            (Chunk_loader.drawn_in l' c
            @
            if i < 2 && Tree_layer.opacity ~zoom:c.zoom >. 0. then
              Option.fold ~none:[]
                ~some:(fun ll ->
                  Chunk_loader.sees l c (Label_layer.tree_chunks ll))
                app.labels
            else []);
          tiles =
            Option.fold ~none:[]
              ~some:(fun d -> Relief.shown_in d app.frame c)
              (relief i);
        })
      ~h0
      ~exaggeration:(fun i ->
        Option.fold ~none:1.
          ~some:(fun d -> Relief.exaggeration d ~zoom:v.pictures.(i).zoom)
          (relief i))
      ~ready:(fun i ->
        (if i = 0 then Chunk_loader.complete_in l v.pictures.(0)
         else Chunk_loader.complete (loader i))
        && Option.fold ~none:true
             ~some:(fun d ->
               if i = 0 then Relief.covered_in d app.frame v.pictures.(0)
               else Relief.covered d)
             (relief i))
      ~stamp:(fun i -> Option.fold ~none:0 ~some:Relief.stamp (relief i))
      ~heights:(fun i c ->
        Option.iter (fun d -> Relief.draw_heights d app.frame c ~h0) (relief i))
      ~slopes:(fun i c ->
        Option.fold ~none:false
          ~some:(fun d ->
            Relief.draw ~slopes:true d app.frame ~dark:false c > 0)
          (relief i))
      ~kinds:(fun i ~fbo ~size c ->
        count
          (Chunk_renderer.draw ~fbo ~size
             ~stage:(if steep then Kinds else Kinds_water)
             r c
             (Chunk_loader.passes (loader i)));
        true)
      ~picture:(fun i ?sides ?fbo ?size c ->
        redrew := true;
        let relief = relief i in
        let lod_bias =
          if i = 0 then 0.
          else if i = 1 then if tilt.dense_buildings then 0.5 else 0.
          else if i = 2 then 0.8
          else 1.2
        in
        count
          (Chunk_renderer.draw ?relief ?sides ?fbo ?size ~stage:Ground ~lod_bias
             ~distant:(i >= 2) r c
             (Chunk_loader.passes (loader i)));
        Option.fold ~none:0. ~some:(fun d -> Relief.interval d c) relief)
      ~start_picture:(fun i ?sides ~fbo ~size c ->
        redrew := true;
        let relief = relief i in
        let lod_bias =
          if i = 0 then 0.
          else if i = 1 then if tilt.dense_buildings then 0.5 else 0.
          else if i = 2 then 0.8
          else 1.2
        in
        let budget_calls, budget_ms =
          if tilt.in_motion then (250, 2.5) else (4000, 12.)
        in
        let stats0, job_opt =
          Chunk_renderer.start_ground ?relief ?sides ~fbo ~size ~lod_bias
            ~distant:(i >= 2) ~budget_calls ~budget_ms r c
            (Chunk_loader.passes (loader i))
        in
        count stats0;
        let interval =
          Option.fold ~none:0. ~some:(fun d -> Relief.interval d c) relief
        in
        let step_opt =
          Option.map
            (fun job () ->
              redrew := true;
              let budget_calls, budget_ms =
                if tilt.in_motion then (250, 2.5) else (4000, 12.)
              in
              match Chunk_renderer.step_ground job ~budget_calls ~budget_ms with
              | None -> None
              | Some (st, done_) ->
                  count st;
                  Some done_)
            job_opt
        in
        (interval, step_opt))
  in
  let pipeline = in_motion in
  if not pipeline then begin
    update_relief ();
    update_labels ();
    let _, _, ground_stamp = compute_stamps () in
    Chunk_renderer.prepare_bridges ~fast:in_motion r v.pictures.(1) ~h0
      ~ground:ground_fn ~ground_stamp (Chunk_loader.passes l)
  end
  else
    Option.iter (fun ll -> tree_stamp := fst (Label_layer.trees ll)) app.labels;
  (* Of all the pictures, the furthest too: shared by [Kinds] and [Terrain_view.draw]
     so cliff landcover textures stay in sync across relief levels. *)
  let steep =
    let rec go i =
      i < Array.length v.pictures
      && (Option.fold ~none:false
            ~some:(fun d -> Relief.has_steep d app.frame cam)
            (relief i)
         || go (i + 1))
    in
    go 0
  in
  let pending = run_terrain_update ~steep () in
  let near_stamp, distant_stamp, ground_stamp = compute_stamps () in
  let px_per_metre =
    Tree_layer.ground app.frame cam.cy *. Camera.pixels_per_unit cam
  in
  let place =
    Terrain_view.perspective tilt.view cam v ~h0
      ~px_per_metre:(px_per_metre *. Camera.rise cam)
  in
  let haze =
    match app.theme with
    | Map_theme.Dark -> (0.09, 0.11, 0.15)
    | _ -> (0.80, 0.87, 0.93)
  in
  let has_tall = cam.zoom >=. Extrude.from_zoom && Chunk_renderer.tall r in
  if not has_tall then tilt.dense_buildings <- false;
  (* Conservative elevation bounds across loaded DEM levels for terrain mesh
     frustum culling; [(0., 0.)] when flat so the mesh uses a coarse plane. *)
  let elev_range =
    if cam.flat_ground || not app.relief_enabled then (0., 0.)
    else
      let lo = ref Float.infinity and hi = ref Float.neg_infinity in
      for i = 0 to Array.length v.pictures - 1 do
        Option.iter
          (fun d ->
            let mn = Relief.min_elevation d and mx = Relief.max_elevation d in
            if mn <. !lo then lo := mn;
            if mx >. !hi then hi := mx)
          (relief i)
      done;
      if !hi =. Float.neg_infinity then (-500., 9000.)
      else (Float.min 0. !lo -. 50., Float.max 0. !hi +. 50.)
  in
  Terrain_view.draw ~fine:(not tilt.dense_buildings) ~steep ~elev_range
    tilt.view cam v (place v.afar_box) ~h0 ~px_per_metre
    ~contrast:
      (if app.relief_enabled then
         Option.fold ~none:1. ~some:(Relief.contrast ~zoom:cam.zoom) app.relief
       else 0.)
    ~dark:(app.theme == Map_theme.Dark)
    ~background:(Chunk_renderer.background r)
    ~haze;
  let cover = Terrain_view.cover tilt.view v in
  let raised =
    has_tall
    || Tree_layer.opacity ~zoom:cam.zoom >. 0.
    || cam.zoom >=. Bridge_layer.from_zoom
    || Overlay.has_content (Chunk_renderer.overlays r)
  in
  if raised then begin
    let tunnel_context =
      let cs = ref (Chunk_loader.touched l) in
      Array.iter
        (fun d ->
          if Lazy.is_val d then begin
            let ld, _ = Lazy.force d in
            cs := !cs + Chunk_loader.touched ld
          end)
        tilt.distant;
      let get_ctx () =
        let acc = ref (Chunk_loader.loaded_chunks l) in
        Array.iter
          (fun d ->
            if Lazy.is_val d then
              let ld, _ = Lazy.force d in
              acc := Chunk_loader.loaded_chunks ld @ !acc)
          tilt.distant;
        !acc
      in
      (!cs, near_stamp, distant_stamp, get_ctx)
    in
    let st =
      Chunk_renderer.draw
        ~stage:(Raised (place v.middle_box))
        ~ground:ground_fn
        ~ground_nan:
          (if app.relief_enabled then elevation_nan app tilt
           else
             (* All flat, at sea level. *)
             fun _ _ -> 0.)
        ~cover ~ground_stamp ~tunnel_context ~h0 ~view_zoom:cam.zoom
        ~fast:in_motion r v.pictures.(1) (Chunk_loader.passes l)
    in
    if has_tall then
      begin if st.triangles > 60_000 then tilt.dense_buildings <- true
      else if st.triangles < 30_000 then tilt.dense_buildings <- false
      end;
    count st
  end
  else Cable_layer.hide (Chunk_renderer.cables r);
  let sync_label_masks ll =
    let br = Chunk_renderer.bridges r
    and tun = Chunk_renderer.tunnels r
    and cab = Chunk_renderer.cables r in
    Label_layer.set_bridge_height ll
      ~version:(Bridge_layer.version br + (Tunnel_layer.version tun * 1009))
      (fun ~x ~y ~tx ~ty ->
        match Bridge_layer.deck_height_at br ~x ~y ~tx ~ty with
        | Some _ as h -> h
        | None -> Tunnel_layer.deep_height_at tun ~x ~y ~tx ~ty);
    Label_layer.set_pylon_mask ll ~version:(Cable_layer.version cab)
      (fun ~x ~y ->
        (* From almost above, a pylon is a point; further, the line is flat. *)
        cam.pitch >. 15.
        && Cable_layer.has_pylon cab ~x ~y
        && Terrain_view.covers cover v x y)
  in
  let n =
    match app.labels with
    | None -> 0
    | Some ll ->
        if not pipeline then sync_label_masks ll;
        app.gl##disable app.gl##._DEPTH_TEST_;
        Label_layer.draw
          ~defer_layout:(pipeline || (in_motion && !redrew))
          ~h0
          ~tilt:(place (cam.width /. 2., cam.height /. 2., 0.))
          ll cam
  in
  let post_draw () =
    if pipeline then begin
      let old_trees =
        Option.fold ~none:0
          ~some:(fun ll -> fst (Label_layer.trees ll))
          app.labels
      in
      update_relief ();
      update_labels ();
      let _, _, gs = compute_stamps () in
      Chunk_renderer.prepare_bridges ~fast:in_motion r v.pictures.(1) ~h0
        ~ground:ground_fn ~ground_stamp:gs (Chunk_loader.passes l);
      let laid =
        Option.fold ~none:false
          ~some:(fun ll ->
            sync_label_masks ll;
            Label_layer.prepare_layout ll cam)
          app.labels
      in
      let late =
        Bridge_layer.stale (Chunk_renderer.bridges r)
        || raised
           && (Tunnel_layer.stale (Chunk_renderer.tunnels r)
              || Cable_layer.stale (Chunk_renderer.cables r))
      in
      pending || late || laid || !tree_stamp <> old_trees || gs <> ground_stamp
    end
    else
      let late =
        Bridge_layer.stale (Chunk_renderer.bridges r)
        || raised
           && (Tunnel_layer.stale (Chunk_renderer.tunnels r)
              || Cable_layer.stale (Chunk_renderer.cables r))
      in
      pending || late
  in
  ({ !stats with draw_calls = !stats.draw_calls + n + 1 }, post_draw)

let draw_scene app =
  if app.pitch >. 0. && Option.is_none app.tilt then begin
    app.tilt <- app.make_tilt ();
    if Option.is_none app.tilt then begin
      (* No 3D view: drawn flat, so seen from above. *)
      app.pitch <- 0.;
      app.pitch_kept <- 0.;
      Camera.set_pitch app.cam 0.
    end
  end;
  let draw_2d r l =
    Option.iter (fun tilt -> Terrain_view.abandon tilt.view) app.tilt;
    sync_label_bearing app;
    Chunk_loader.set_hysteresis l 0.3;
    Chunk_loader.set_budget l app.chunk_budget;
    Chunk_loader.update l app.cam;
    let active_relief = if app.relief_enabled then app.relief else None in
    app.tilting <- false;
    let passes = Chunk_loader.passes l in
    let pipeline = Motion.active app.motion && not (List.is_empty passes) in
    let run_prep () =
      let relief_changed =
        Option.fold ~none:false
          ~some:(fun d ->
            let s0 = Relief.stamp d in
            Relief.update d app.frame app.cam;
            Relief.stamp d <> s0)
          active_relief
      in
      let labels_changed =
        Option.fold ~none:false
          ~some:(fun ll ->
            let old_trees = fst (Label_layer.trees ll) in
            Label_layer.set_bridge_height ll ~version:0
              (fun ~x:_ ~y:_ ~tx:_ ~ty:_ -> None);
            Label_layer.set_pylon_mask ll ~version:0 (fun ~x:_ ~y:_ -> false);
            let chunks = Chunk_loader.labels l in
            Label_layer.update ll app.cam chunks;
            let version, trees = Label_layer.trees ll in
            Tree_layer.set_trees (Chunk_renderer.trees r) ~version trees;
            (match active_relief with
            | Some d ->
                let t0 = now () in
                let step = Relief.contour_step app.cam in
                (* Admit numbers as a batch, after both layers have arrived.
                   Otherwise the order in the shared atlas depends on I/O.
                   While panning or loading newly entered tiles/chunks, hold
                   the already-placed numbers instead of flashing them off. *)
                let candidates =
                  if step = 0 then Some []
                  else if Relief.settled d && Label_layer.labels_known ll chunks
                  then Some (Relief.contours d app.frame app.cam)
                  else None
                in
                Label_layer.set_contours ll app.cam ~step candidates;
                Relief.set_gaps d (Label_layer.contour_gaps ll app.cam);
                Label_layer.note_contour_ms ll (now () -. t0)
            | None ->
                if Option.is_some app.relief then
                  Label_layer.set_contours ll app.cam ~step:0 (Some []));
            let laid =
              if pipeline then Label_layer.prepare_layout ll app.cam else false
            in
            laid || version <> old_trees)
          app.labels
      in
      relief_changed || labels_changed
    in
    if not pipeline then ignore (run_prep ());
    let labels =
      Option.map
        (fun ll () -> Label_layer.draw ~defer_layout:pipeline ll app.cam)
        app.labels
    in
    let stats =
      Chunk_renderer.draw
        ~fast:(Motion.flinging app.motion)
        ?labels ?relief:active_relief r app.cam passes
    in
    (stats, if pipeline then run_prep else fun () -> false)
  in
  match app.scene with
  | Chunked (r, l)
    when (app.pitch >. 0. || Camera.tilted app.cam) && Option.is_some app.tilt
    ->
      let tilt = Option.get app.tilt in
      let h0, pitch_moving = set_ground app tilt in
      if not (Camera.tilted app.cam) then draw_2d r l
      else begin
        sync_label_bearing app;
        let s, post_tilted = draw_tilted app tilt r l ~h0 ~pitch_moving in
        ( s,
          fun () ->
            let pending = post_tilted () in
            app.tilting <- pitch_moving || pending;
            false )
      end
  | Pack (r, _) ->
      sync_label_bearing app;
      (Renderer.draw r app.cam, fun () -> false)
  | Chunked (r, l) -> draw_2d r l

(* The map cannot be shown: the errors on the page, and a notice which offers to open it
   again. A page of an older build than the site's is opened again by itself, once. *)
let fail ?(notice = "The map could not start") hud msg =
  Offline.update_and_reload ();
  Gl.report msg;
  Hud.show_errors hud;
  Notice.show ~dismissable:false (Tr.s notice);
  Js.Unsafe.set
    (Js.Unsafe.get Js.Unsafe.global (Js.string "__map"))
    (Js.string "failed")
    (Js.Unsafe.inject (Js.string msg))

(* Draws now. A program is only compiled when something first needs it, so a driver may
   refuse one here: the map then stops, and says so, rather than fail at every frame. (Not
   when the context is lost, which makes them all fail: see {!install_context_loss}.) *)
let rec render ?changed app =
  if not app.broken then
    try draw_frame ?changed app
    with Gl.Error msg ->
      if not (Gl.lost app.gl) then begin
        app.broken <- true;
        Motion.stop app.motion;
        fail ~notice:"The map display was interrupted" app.hud msg
      end

(* The same, its errors left to the caller. *)
and draw_frame ?(changed = true) app =
  if not app.context_lost then begin
    if changed || app.changed then app.version <- app.version + 1;
    app.changed <- false;
    resize app;
    let t0 = now () in
    Option.iter (fun r -> Region_overlay.prepare r app.cam) app.regions;
    let stats, post_draw = draw_scene app in
    app.stats <- stats;
    (* It lies flat. *)
    if not (Camera.tilted app.cam) then
      Option.iter (Region_overlay.draw ~dark:(Marks.dark ())) app.regions;
    (* The last above the others. *)
    Option.iter (fun l -> Transit_layer.update l app.marks) app.transit;
    Favourites.put app.favourites app.marks;
    app.put_profile ();
    Option.iter Track.update app.track;
    Location.put app.location app.marks;
    app.put_pin ();
    Marks.draw app.marks;
    (* Kick the WebGL command buffer to the GPU before running post-draw CPU
       prep and DOM updates so CPU work overlaps with GPU rasterization. *)
    app.gl##flush;
    let post_dirty = post_draw () in
    app.update_scale ();
    app.update_offline_cta ();
    app.update_compass ();
    app.update_tilt ();
    let t1 = now () in
    Hud.record_frame app.hud (t1 -. t0);
    let label_anim =
      Option.fold ~none:false ~some:Label_layer.animating app.labels
    in
    if not app.hud_hidden then begin
      let busy = label_anim || Motion.flinging app.motion in
      if (not busy) || t1 -. app.last_hud_ms >=. 150. then begin
        app.last_hud_ms <- t1;
        let lines =
          chunk_lines app
          @ Location.hud_line app.location
          @ match app.route with Some r -> Route_ui.hud_lines r | None -> []
        in
        Hud.show ~lines app.hud ~zoom:app.cam.zoom app.stats ~info:app.info
      end
    end;
    (* Label fades, or runnable time-sliced placement/raster work: another frame. *)
    if label_anim || app.tilting || post_dirty then request_frame app
    else
      match Option.bind app.labels Label_layer.next_tilt_ms with
      | Some ms when ms <=. 0. -> request_frame app
      | Some ms when not app.tilt_label_timer ->
          app.tilt_label_timer <- true;
          ignore
            (window##setTimeout
               (Js.wrap_callback (fun () ->
                    app.tilt_label_timer <- false;
                    request_frame app))
               (Js.float (ms +. 5.)))
      | _ -> ()
  end

(* Redraws at the next animation frame, once, only when something changed; while
   the camera is in motion (a fling, a wheel ease), it is advanced to the frame's
   time first and the next frame requested, until the motion ends. *)
and request_frame app =
  if not (app.scheduled || app.held || app.context_lost || app.broken) then begin
    app.scheduled <- true;
    Frame_clock.request (fun ts ->
        app.scheduled <- false;
        if not (app.held || app.context_lost || app.broken) then begin
          let moving = Motion.step app.motion ts in
          render ~changed:app.changed app;
          if moving then request_frame app
        end)
  end

(* For what the tilted view draws once, in its ground pictures, but what it watches
   itself (Terrain_view.update: the place, chunks, heights, trees): the theme, the kinds
   shown... It draws them all again. The place, marks, tracks and routes only need
   {!request_frame}. *)
let request app =
  app.changed <- true;
  request_frame app

(* ---- Interaction: drag to pan, wheel or pinch to zoom ---- *)

let position app (e : #Dom_html.mouseEvent Js.t) =
  let r = app.canvas##getBoundingClientRect in
  ( Js.to_float e##.clientX -. Js.to_float r##.left,
    Js.to_float e##.clientY -. Js.to_float r##.top )

module Int_tbl = Hashtbl.Make (Int)

(* With routing: a click (press and release within 4 pixels, not the second click of
   a double click) sets the origin, then the destination; pressing a marker drags it,
   rerouting at every move. Anything else pans and zooms as before.

   Inertia (web/inertia/inertia.mli, web/motion.mli): on release, a pan or a pinch
   keeps going at the velocity of the last 100 ms of the gesture and slows down; a
   wheel notch eases the zoom. The velocity comes from the samples of the gesture
   since the number of pointers last changed (the pointer's position, with the
   coalesced events of a move and their timestamps; or a pinch's accumulated pan and
   zoom), so that going from two fingers to one never flings at the pinch's pan
   velocity nor jumps. Two fingers lifted within [Inertia.pinch_grace] fling with the
   pinch's velocity, measured at the first lift. Never after a click, a marker drag
   or a pointercancel. A press stops any motion at once (and is then not a click). *)
(* Degrees: the fingers turn by so much before the map does; so close to north, a map
   left there goes back to it. *)
let twist_start = 12.
let north_snap = 7.

(* A drag of the right button. *)
let degrees_per_px = 0.5

let install_input app =
  let pointers = Int_tbl.create 4 in
  let canvas = app.canvas in
  let motion = app.motion in
  let config = Motion.config motion in
  let dragging = ref None
  and on_marker = ref false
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
  (* A mouse press on the route, on this leg: a drag adds a stop there. *)
  and on_leg = ref None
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
        app.close_inspect ()
    | _ -> ()
  in
  let on typ f =
    ignore (Dom_html.addEventListener canvas typ (Dom_html.handler f) Js._false)
  in
  let frame_point p = Camera.of_screen app.cam p in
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
        if Float.abs (y1 -. y0) <. 0.5 *. Float.abs (x1 -. x0) then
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
        is_mouse
        && Int_tbl.length pointers = 0
        && (secondary || (e##.button = 0 && Js.to_bool e##.ctrlKey))
      then begin
        Motion.stop motion;
        (try canvas##setPointerCapture e##.pointerId with _ -> ());
        let p = position app e in
        down_at := p;
        moved := 0.;
        stopped := false;
        long_pressed := false;
        on_marker := false;
        turn_drag := Some (e##.pointerId, fst p, ref secondary);
        turn_y := snd p;
        request_frame app;
        Js._false
      end
      else if is_mouse && e##.button <> 0 then Js._true
      else begin
        (* A press stops a fling or an ease where it is. *)
        let was_moving = Motion.flinging motion in
        Motion.stop motion;
        touched := is_touch;
        (try canvas##setPointerCapture e##.pointerId with _ -> ());
        let p = position app e in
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
                when time e -. lt <=. 320.
                     && Float.hypot (fst p -. lx) (snd p -. ly) <=. 36. ->
                  last_touch_tap := None;
                  Some (fst p, snd p, snd p, ref false)
              | _ -> None
            else None
        end
        else begin
          one_hand := None;
          cancel_long_press ()
        end;
        (match app.route with
        | Some r when Int_tbl.length pointers = 0 ->
            dragging := Route_ui.marker_at r app.cam p
        | _ -> dragging := None);
        on_marker := Option.is_some !dragging;
        on_leg :=
          if is_mouse && Option.is_none !dragging then
            Option.bind app.route (fun r -> Route_ui.leg_at r app.cam p)
          else None;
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
                        if not (app.inspect_at p) then app.inspect_point p
                      end))
                 (Js.float long_press_ms))
        end;
        Int_tbl.replace pointers e##.pointerId p;
        app.gesturing <- Int_tbl.length pointers > 0 && not !on_marker;
        restart (time e);
        Js._false
      end);
  on Dom_html.Event.pointermove (fun e ->
      (if !long_pressed && Int_tbl.mem pointers e##.pointerId then
         let x, y = position app e in
         if Float.hypot (x -. fst !down_at) (y -. snd !down_at) >. 12. then
           undo_long_press e);
      if !long_pressed then Js._false
      else if Option.is_some !turn_drag then begin
        (match !turn_drag with
        | Some (id, x0, menu) when id = e##.pointerId ->
            let x, y = position app e in
            moved :=
              Float.max !moved
                (Float.hypot (x -. fst !down_at) (y -. snd !down_at));
            if !moved >. 4. then begin
              app.turning <- true;
              Camera.set_bearing app.cam
                (app.cam.bearing +. ((x -. x0) *. degrees_per_px));
              turn_drag := Some (id, x, menu);
              app.pitch <-
                Float.max 0.
                  (Float.min Camera.max_pitch
                     (app.pitch -. ((y -. !turn_y) *. 0.35)));
              if app.pitch <. 3. && y >. !turn_y then app.pitch <- 0.;
              turn_y := y;
              request_frame app
            end
        | _ -> ());
        Js._false
      end
      else begin
        let id = e##.pointerId in
        (match Int_tbl.find_opt pointers id with
        | None -> (
            (* The pointer over what can be dragged. *)
            match app.route with
            | Some r when Int_tbl.length pointers = 0 ->
                let p = position app e in
                canvas##.style##.cursor
                := Js.string
                     (if
                        Option.is_some (Route_ui.marker_at r app.cam p)
                        || Option.is_some (Route_ui.leg_at r app.cam p)
                      then "grab"
                      else if
                        Option.is_some (app.route_alternative_at ~touch:false p)
                      then "pointer"
                      else "")
            | _ -> ())
        | Some (x0, y0) ->
            let rect = app.canvas##getBoundingClientRect in
            let left = Js.to_float rect##.left
            and top = Js.to_float rect##.top in
            let x1 = Js.to_float e##.clientX -. left
            and y1 = Js.to_float e##.clientY -. top in
            let p1 = (x1, y1) in
            moved :=
              Float.max !moved
                (Float.hypot (x1 -. fst !down_at) (y1 -. snd !down_at));
            if !moved >. 12. then cancel_long_press ();
            (match (!on_leg, !dragging, app.route) with
            | Some leg, _, Some r when !moved >. 4. ->
                let x, y = frame_point p1 in
                on_leg := None;
                on_marker := true;
                dragging := Some (leg + 1);
                Route_ui.insert_stop r (leg + 1) x y
            | None, Some slot, Some _ ->
                let x, y = frame_point p1 in
                app.route_on_drag slot x y
            | Some _, _, _ -> ()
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
                          Location.on_user_pan app.location;
                          let dz = (y1 -. y0) *. 0.012 in
                          if dz <>. 0. then Camera.zoom_at app.cam (ax, ay) dz;
                          app.schedule_save ()
                        end
                    | None ->
                        if !moved >. 4. then Location.on_user_pan app.location;
                        if Camera.tilted app.cam then begin
                          let point =
                            match !held with
                            | Some p -> p
                            | None ->
                                let p = Camera.of_screen app.cam (x0, y0) in
                                held := Some p;
                                p
                          in
                          Camera.hold app.cam point (x1, y1)
                        end
                        else Camera.pan app.cam ~dx:(x1 -. x0) ~dy:(y1 -. y0);
                        app.schedule_save ();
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
                    app.turning <- true;
                    app.pitch <-
                      Float.max 0.
                        (Float.min Camera.max_pitch
                           (app.pitch -. ((y1 -. y0) *. 0.2)));
                    if app.pitch <. 2. && y1 >. y0 then app.pitch <- 0.
                | [ (ox, oy) ] ->
                    (* Two-finger pinch: the midpoint pans, the distance zooms. *)
                    Location.on_user_pan app.location;
                    let mx0 = (x0 +. ox) /. 2. and my0 = (y0 +. oy) /. 2. in
                    let mx1 = (x1 +. ox) /. 2. and my1 = (y1 +. oy) /. 2. in
                    Camera.pan app.cam ~dx:(mx1 -. mx0) ~dy:(my1 -. my0);
                    let d0 = Float.hypot (x0 -. ox) (y0 -. oy)
                    and d1 = Float.hypot (x1 -. ox) (y1 -. oy) in
                    let dz =
                      if d0 >. 1. && d1 >. 1. then Float.log2 (d1 /. d0) else 0.
                    in
                    if dz <>. 0. then Camera.zoom_at app.cam (mx1, my1) dz;
                    (* And their angle turns, once clearly meant. *)
                    if d0 >. 1. && d1 >. 1. then begin
                      let degrees y x = Float.atan2 y x *. 180. /. Float.pi in
                      let da =
                        Camera.difference
                          (degrees (y0 -. oy) (x0 -. ox))
                          (degrees (y1 -. oy) (x1 -. ox))
                      in
                      if app.turning then
                        Camera.turn_at app.cam (mx1, my1) (-.da)
                      else begin
                        twist := !twist +. da;
                        if Float.abs !twist >. twist_start then
                          app.turning <- true
                      end
                    end;
                    app.schedule_save ();
                    let px, py, pz = !pinch_pan in
                    let px = px +. (mx1 -. mx0)
                    and py = py +. (my1 -. my0)
                    and pz = pz +. dz in
                    pinch_pan := (px, py, pz);
                    pinch_centre := (mx1, my1);
                    Inertia.Velocity.add samples ~time:(time e) px py pz
                | _ -> ()));
            Int_tbl.replace pointers id p1;
            (if Option.is_some !dragging then request else request_frame) app);
        Js._false
      end);
  (* The gesture is over: the labels are placed for the bearing, and a map left almost
     north up goes back to it. *)
  let settle_north () =
    if app.turning then begin
      app.turning <- false;
      app.schedule_save ();
      request_frame app
    end;
    twist := 0.;
    let c = app.cam in
    let north =
      c.bearing <>. 0.
      && Float.abs (Camera.difference c.bearing 0.) <. north_snap
    in
    if north then begin
      Motion.stop motion;
      Motion.move_to motion ~bearing:0. ~time:(now ()) ~duration_ms:200.
        ~cx:c.cx ~cy:c.cy ~zoom:c.zoom;
      app.schedule_save ();
      request_frame app
    end
  in
  let end_turn ~cancel e =
    match !turn_drag with
    | Some (id, _, menu) when id = e##.pointerId ->
        turn_drag := None;
        turn_end := time e;
        if (not cancel) && !menu && !moved <=. 4. then begin
          let p = position app e in
          if not (app.inspect_at p) then app.inspect_point p
        end;
        settle_north ();
        true
    | _ -> false
  in
  let release ~cancel e =
    let id = e##.pointerId in
    if Int_tbl.mem pointers id then begin
      let before = Int_tbl.length pointers in
      let was_gesturing = app.gesturing in
      Int_tbl.remove pointers id;
      app.gesturing <- Int_tbl.length pointers > 0 && not !on_marker;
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
              Camera.zoom_at app.cam (ax, ay) 1.;
              app.schedule_save ();
              request_frame app
            end
        | None -> (
            if
              (not cancel) && is_touch && before = 1 && !moved <=. 6.
              && Option.is_none !dragging && (not !on_marker) && (not !stopped)
              && not !long_pressed
            then last_touch_tap := Some (t, fst !down_at, snd !down_at);
            if
              (not cancel) && Option.is_none !dragging && (not !on_marker)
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
                  app.schedule_save ();
                  request_frame app
              | None -> ()));
        Inertia.Velocity.clear samples;
        on_leg := None;
        dragging := None;
        settle_north ();
        if was_gesturing && not app.gesturing then
          match app.tilt with
          | Some tilt when tilt.in_motion -> request_frame app
          | _ -> ()
      end
    end;
    Js._false
  in
  let clear_pointers () =
    let was_turning = app.turning and was_gesturing = app.gesturing in
    cancel_long_press ();
    turn_drag := None;
    twist := 0.;
    app.turning <- false;
    Int_tbl.clear pointers;
    app.gesturing <- false;
    Inertia.Velocity.clear samples;
    on_leg := None;
    dragging := None;
    pinch_end := None;
    one_hand := None;
    if was_turning then request_frame app
    else if was_gesturing then
      match app.tilt with
      | Some tilt when tilt.in_motion -> request_frame app
      | _ -> ()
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
        let p = position app (Js.Unsafe.coerce e) in
        if not (app.inspect_at p) then app.inspect_point p
      end;
      Js._false);
  on Dom_html.Event.click (fun e ->
      if
        !moved <=. 4.
        && (Js.Unsafe.coerce e)##.detail <= 1
        && (not !on_marker) && (not !stopped) && not !long_pressed
      then begin
        let p = position app e in
        let fp = frame_point p in
        if app.route_map_click ~touch:!touched p fp then request app
        else if not (app.inspect_at p) then app.close_inspect ()
      end;
      long_pressed := false;
      Js._false);
  on Dom_html.Event.dblclick (fun e ->
      app.close_inspect ();
      let p = position app e in
      if config.enabled && config.ease_ms >. 0. then
        Motion.wheel_notch motion ~time:(now ()) p 1.
      else begin
        Motion.finish motion;
        Camera.zoom_at app.cam p 1.
      end;
      app.schedule_save ();
      request_frame app;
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
            let p = position app e and dz = Inertia.Wheel.zoom_delta mode dy in
            (match
               Inertia.Wheel.classify wheel ~time:(time e) mode ~dx ~dy
                 ~ctrl:(Js.to_bool e##.ctrlKey)
             with
            | Notch when config.enabled && config.ease_ms >. 0. ->
                Motion.wheel_notch motion ~time:(time e) p dz
            | Notch | Direct ->
                Motion.finish motion;
                Camera.zoom_at app.cam p dz);
            app.schedule_save ();
            request_frame app;
            Js._false)));
  let on_resize () =
    app.needs_resize <- true;
    Motion.finish motion;
    request_frame app
  in
  ignore
    (Dom_html.addEventListener window Dom_html.Event.resize
       (Dom_html.handler (fun _ ->
            on_resize ();
            Js._true))
       Js._false);
  let ro_ctor : Js.Unsafe.any Js.optdef =
    Js.Unsafe.get Js.Unsafe.global (Js.string "ResizeObserver")
  in
  Js.Optdef.iter ro_ctor (fun ctor ->
      let cb =
        Js.wrap_callback (fun _ ->
            app.needs_resize <- true;
            request_frame app)
      in
      let ro = Js.Unsafe.new_obj ctor [| Js.Unsafe.inject cb |] in
      ignore
        (Js.Unsafe.meth_call ro "observe" [| Js.Unsafe.inject canvas |]
          : Js.Unsafe.any));
  (* A hidden tab or unfocused window draws no frame: clear pointers and end motion. *)
  ignore
    (Dom_html.addEventListener window Dom_html.Event.blur
       (Dom_html.handler (fun _ ->
            clear_pointers ();
            Js._true))
       Js._false);
  ignore
    (Dom_html.addEventListener document
       (Dom_html.Event.make "visibilitychange")
       (Dom_html.handler (fun _ ->
            if Js.to_bool document##.hidden then begin
              clear_pointers ();
              Motion.finish motion;
              request app
            end;
            Js._true))
       Js._false)

let svg_car =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M5 17h14v-5l-2-5H7l-2 5v5z"/><circle cx="7.5" cy="17.5" r="1.5"/><circle cx="16.5" cy="17.5" r="1.5"/><path d="M5 12h14"/></svg>|}

let svg_bike =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="5.5" cy="17.5" r="3.5"/><circle cx="18.5" cy="17.5" r="3.5"/><path d="M15 6a1 1 0 1 0 0-2 1 1 0 0 0 0 2zm-3 11.5V14l-3-3 4-3 2 3h2"/></svg>|}

let svg_foot =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="13" cy="4.5" r="1.5"/><path d="M13 8l-2 5 3 3 1 5"/><path d="M11 13l-3 3-2 4"/><path d="M13 8l3 2 2 2"/><path d="M11 9l-3 1-1 3"/></svg>|}

let svg_swap =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><polyline points="4 8 8 4 12 8"/><line x1="8" y1="4" x2="8" y2="16"/><polyline points="20 16 16 20 12 16"/><line x1="16" y1="20" x2="16" y2="8"/></svg>|}

let svg_gps_sm =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="12" cy="12" r="6"/><circle cx="12" cy="12" r="2" fill="currentColor" stroke="none"/><line x1="12" y1="2" x2="12" y2="6"/><line x1="12" y1="18" x2="12" y2="22"/><line x1="2" y1="12" x2="6" y2="12"/><line x1="18" y1="12" x2="22" y2="12"/></svg>|}

let svg_directions =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M12 2l10 10-10 10L2 12 12 2z"/><path d="M9 15v-3a1 1 0 0 1 1-1h5"/><polyline points="13 8 16 11 13 14"/></svg>|}

let format_distance m =
  if (not (Float.is_finite m)) || m <. 0. then "-"
  else if m <. 950. then Printf.sprintf "%.0f m" (Float.round m)
  else if m <. 100_000. then Tr.num (Printf.sprintf "%.1f km" (m /. 1000.))
  else Printf.sprintf "%.0f km" (Float.round (m /. 1000.))

let format_duration s =
  if (not (Float.is_finite s)) || s <. 0. then "-"
  else if s <. 60. then
    let secs = max 1 (int_of_float (Float.round s)) in
    Printf.sprintf "%d s" secs
  else
    let mins = int_of_float (Float.round (s /. 60.)) in
    if mins < 60 then Printf.sprintf "%d min" mins
    else Printf.sprintf "%d h %02d min" (mins / 60) (mins mod 60)

let format_eta s =
  if (not (Float.is_finite s)) || s <. 0. then ""
  else
    let js_s : Js.js_string Js.t =
      Js.Unsafe.fun_call
        (Js.Unsafe.js_expr
           "(function(sec){ var d = new Date(Date.now() + sec * 1000); var h = \
            String(d.getHours()).padStart(2,'0'); var m = \
            String(d.getMinutes()).padStart(2,'0'); return h + ':' + m; })")
        [| Js.Unsafe.inject (Js.number_of_float s) |]
    in
    Tr.f "Arrive %s" [ Js.to_string js_s ]

type travel = Foot | Bike | Car | Other of string

let travel name =
  match String.lowercase_ascii name with
  | "foot" | "walk" | "walking" -> Foot
  | "bicycle" | "bicycle_fast" | "bicycle_safe" | "bike" | "cycling" -> Bike
  | "car" -> Car
  | other -> Other other

let profile_meta name =
  match travel name with
  | Car -> (svg_car, Tr.s "Car")
  | Bike -> (svg_bike, Tr.s "Bike")
  | Foot -> (svg_foot, Tr.s "Foot")
  | Other name -> ("", String.capitalize_ascii name)

(* As in "by bike". *)
let mode name =
  match travel name with
  | Car -> Tr.s "car"
  | Bike -> Tr.s "bike"
  | Foot -> Tr.s "foot"
  | Other name -> name

let profile_rank name =
  match travel name with Foot -> 0 | Bike -> 1 | Car -> 2 | Other _ -> 3

let default_profile names =
  let best = ref 0 and best_rank = ref max_int in
  Array.iteri
    (fun k name ->
      let r = profile_rank name in
      if r < !best_rank then begin
        best := k;
        best_rank := r
      end)
    names;
  !best

(* Another choice by bicycle than the one asked for if the pack does not have it. *)
let find_profile names name =
  let index name = Array.find_index (fun s -> String.equal s name) names in
  match (index name, travel name) with
  | None, Bike -> index "bicycle"
  | k, _ -> k

(* The choices by bicycle: name, label, what it does. Shown if the pack has several. *)
let bicycle_choices () =
  [
    ("bicycle_fast", Tr.s "Fast", Tr.s "The shortest time");
    ( "bicycle",
      Tr.s "Balanced",
      Tr.s "Quieter roads and cycle paths when they are not much longer" );
    ( "bicycle_safe",
      Tr.s "Safe",
      Tr.s "Quiet roads and cycle paths, even if they are longer" );
  ]

let bicycle_key = "osm-ng:bicycle"

let stored_bicycle () =
  let v : Js.js_string Js.t Js.opt =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         "(function(k){ try { return localStorage.getItem(k); } catch(e){ \
          return null; } })")
      [| Js.Unsafe.inject (Js.string bicycle_key) |]
  in
  Js.Opt.case v (fun () -> "bicycle") Js.to_string

let store_bicycle name =
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function(k,v){ try { localStorage.setItem(k,v); } catch(e){} })")
       [|
         Js.Unsafe.inject (Js.string bicycle_key);
         Js.Unsafe.inject (Js.string name);
       |]
      : Js.Unsafe.any)

(* Interactive routing card (#route-panel) + hidden #routing compatibility wrapper. *)
(* Shows the bounds, clear of the panel: beside it, or below it on a narrow screen. *)
let fit_bounds app ?panel (min_x, min_y, max_x, max_y) =
  Location.on_user_pan app.location;
  let beside = app.cam.width >=. 640. in
  let pad_l = if beside && Option.is_some panel then 340. else 40. in
  let pad_t = 60. in
  let pad_r = 68.
  and pad_b =
    match panel with
    | Some p when not beside ->
        (* At the bottom ({!Sheet}). *)
        Float.min (0.6 *. app.cam.height)
          (app.cam.height -. Js.to_float p##getBoundingClientRect##.top +. 24.)
    | _ -> 60.
  in
  let avail_w = Float.max 120. (app.cam.width -. pad_l -. pad_r)
  and avail_h = Float.max 120. (app.cam.height -. pad_t -. pad_b) in
  let dx, dy =
    Camera.extent app.cam
      (Float.max 200. (max_x -. min_x))
      (Float.max 200. (max_y -. min_y))
  in
  let s = Float.min (avail_w /. dx) (avail_h /. dy) *. 0.9 in
  let zoom = Camera.clamp_zoom (Mercator.zoom_of_pixels_per_unit s) in
  let s = Mercator.pixels_per_unit ~zoom in
  let ox, oy =
    Camera.unturn app.cam
      ((pad_l -. pad_r) /. (2. *. s))
      ((pad_b -. pad_t) /. (2. *. s))
  in
  let cx = ((min_x +. max_x) /. 2.) -. ox
  and cy = ((min_y +. max_y) /. 2.) -. oy in
  Motion.move_to app.motion ~time:(now ()) ~duration_ms:320. ~cx ~cy ~zoom;
  app.schedule_save ();
  request_frame app

let install_panel app r =
  let names = Route_ui.profile_names r in
  let panel_open = ref false in
  let origin_use_gps = ref true in
  let last_gps_origin : (float * float) option ref = ref None in
  let picking : int option ref = ref None in
  let legacy_pick = ref false in
  let dest () = Route_ui.last r in
  (* The value of [picking] for a stop to add. *)
  let new_stop = -1 in

  (* Hidden compatibility wrapper for web/test/route.mjs & offline.mjs:
     document.getElementById('profile') and document.querySelector('#routing button'). *)
  let compat = Dom_html.createDiv document in
  compat##.id := Js.string "routing";
  let select = Dom_html.createSelect document in
  select##.id := Js.string "profile";
  Array.iteri
    (fun k name ->
      let o = Dom_html.createOption document in
      o##.value := Js.string (string_of_int k);
      o##.textContent := Js.some (Js.string name);
      Dom.appendChild select o)
    names;
  select##.value := Js.string (string_of_int (Route_ui.profile r));
  let compat_clear = Dom_html.createButton document in
  compat_clear##.textContent := Js.some (Js.string "clear");
  Dom.appendChild compat select;
  Dom.appendChild compat compat_clear;
  Dom.appendChild document##.body compat;

  (* Interactive route panel (#route-panel). *)
  let panel = Dom_html.createDiv document in
  panel##.id := Js.string "route-panel";

  (* Header: segmented profile buttons + close. *)
  let head = Dom_html.createDiv document in
  head##.className := Js.string "route-head";
  let prof_wrap = Dom_html.createDiv document in
  prof_wrap##.className := Js.string "route-profiles";
  let ordered = Array.init (Array.length names) (fun k -> (k, names.(k))) in
  Array.stable_sort
    (fun (k0, n0) (k1, n1) ->
      let c = Int.compare (profile_rank n0) (profile_rank n1) in
      if c <> 0 then c else Int.compare k0 k1)
    ordered;
  let bicycle_choices =
    match
      List.filter_map
        (fun (name, label, title) ->
          Array.find_index (String.equal name) names
          |> Option.map (fun k -> (k, name, label, title)))
        (bicycle_choices ())
    with
    | _ :: _ :: _ as l -> l
    | _ -> []
  in
  let is_bicycle_choice k =
    List.exists (fun (k', _, _, _) -> k' = k) bicycle_choices
  in
  (* A single button for the choices by bicycle: that of the first one. *)
  let prof_btns =
    let first = ref true in
    Array.of_list
      (List.filter
         (fun (k, _) ->
           (not (is_bicycle_choice k))
           || !first
              &&
              (first := false;
               true))
         (Array.to_list ordered))
    |> Array.map (fun (k, name) ->
        let icon, label = profile_meta name in
        let b = Dom_html.createButton document in
        b##.className := Js.string "route-prof-btn";
        b##.title := Js.string label;
        b##setAttribute (Js.string "data-profile") (Js.string name);
        b##.innerHTML := Js.string icon;
        let span = Dom_html.createSpan document in
        span##.textContent := Js.some (Js.string label);
        Dom.appendChild b span;
        Dom.appendChild prof_wrap b;
        (k, b))
  in
  let choice_row = Dom_html.createDiv document in
  choice_row##.className := Js.string "route-choices";
  choice_row##setAttribute (Js.string "role") (Js.string "group");
  choice_row##setAttribute (Js.string "aria-label")
    (Js.string (Tr.s "Route by bike"));
  let choice_btns =
    List.map
      (fun (k, name, label, title) ->
        let b = Dom_html.createButton document in
        b##.className := Js.string "route-choice";
        b##.title := Js.string title;
        b##setAttribute (Js.string "data-choice") (Js.string name);
        b##.textContent := Js.some (Js.string label);
        Dom.appendChild choice_row b;
        (k, name, b))
      bicycle_choices
  in
  let close_btn = Dom_html.createButton document in
  close_btn##.className := Js.string "route-close";
  close_btn##.textContent := Js.some (Js.string "×");
  close_btn##.title := Js.string (Tr.s "Close directions");
  close_btn##setAttribute (Js.string "aria-label")
    (Js.string (Tr.s "Close directions"));
  Dom.appendChild head prof_wrap;
  Dom.appendChild head close_btn;

  (* Origin & Destination waypoint rows + Swap button. *)
  let points_box = Dom_html.createDiv document in
  points_box##.className := Js.string "route-points";
  let slots_col = Dom_html.createDiv document in
  slots_col##.className := Js.string "route-slots";

  let origin_row = Dom_html.createDiv document in
  origin_row##.className := Js.string "route-slot";
  origin_row##.id := Js.string "route-origin";
  let origin_dot = Dom_html.createSpan document in
  origin_dot##.className := Js.string "route-dot origin";
  let origin_text = Dom_html.createSpan document in
  origin_text##.className := Js.string "route-slot-text";
  let origin_gps_btn = Dom_html.createButton document in
  origin_gps_btn##.className := Js.string "route-slot-action gps-btn";
  origin_gps_btn##.innerHTML := Js.string svg_gps_sm;
  origin_gps_btn##.title := Js.string (Tr.s "Use current location");
  origin_gps_btn##setAttribute
    (Js.string "aria-label")
    (Js.string (Tr.s "Use current location"));
  Dom.appendChild origin_row origin_dot;
  Dom.appendChild origin_row origin_text;
  Dom.appendChild origin_row origin_gps_btn;

  let dest_row = Dom_html.createDiv document in
  dest_row##.className := Js.string "route-slot";
  dest_row##.id := Js.string "route-dest";
  let dest_dot = Dom_html.createSpan document in
  dest_dot##.className := Js.string "route-dot dest";
  let dest_text = Dom_html.createSpan document in
  dest_text##.className := Js.string "route-slot-text";
  let dest_clear_btn = Dom_html.createButton document in
  dest_clear_btn##.className := Js.string "route-slot-action";
  dest_clear_btn##.textContent := Js.some (Js.string "×");
  dest_clear_btn##.title := Js.string (Tr.s "Clear destination");
  dest_clear_btn##setAttribute
    (Js.string "aria-label")
    (Js.string (Tr.s "Clear destination"));
  Dom.appendChild dest_row dest_dot;
  Dom.appendChild dest_row dest_text;
  Dom.appendChild dest_row dest_clear_btn;

  (* A row per stop between them, made when first needed. *)
  let via_box = Dom_html.createDiv document in
  via_box##.className := Js.string "route-vias";
  let vias = ref [||] in
  let action cls title text f =
    let b = Dom_html.createButton document in
    b##.className := Js.string ("route-slot-action" ^ cls);
    b##.textContent := Js.some (Js.string text);
    b##.title := Js.string title;
    b##setAttribute (Js.string "aria-label") (Js.string title);
    b##.onclick :=
      Dom_html.handler (fun e ->
          Dom_html.stopPropagation e;
          f ();
          Js._false);
    b
  in
  let time_el (row : Dom_html.divElement Js.t) before =
    let e = Dom_html.createSpan document in
    e##.className := Js.string "route-slot-time";
    Dom.insertBefore row e (Js.some before);
    e
  in
  let origin_moved () =
    origin_use_gps := false;
    last_gps_origin := None
  in
  let move_earlier i =
    if i = 1 then origin_moved ();
    picking := None;
    Route_ui.move_earlier r i
  in
  let make_clickable_slot (row : Dom_html.divElement Js.t) f =
    row##setAttribute (Js.string "role") (Js.string "button");
    row##setAttribute (Js.string "tabindex") (Js.string "0");
    row##.onclick :=
      Dom_html.handler (fun _ ->
          f ();
          Js._false);
    ignore
      (Dom_html.addEventListener row Dom_html.Event.keydown
         (Dom_html.handler (fun e ->
              let is_self =
                Js.Opt.case e##.target
                  (fun () -> false)
                  (fun tgt ->
                    Js.strict_equals tgt (row :> Dom_html.element Js.t))
              in
              if is_self && (e##.keyCode = 13 || e##.keyCode = 32) then begin
                Dom.preventDefault e;
                f ();
                Js._false
              end
              else Js._true))
         Js._false)
  in
  let via_row i =
    let row = Dom_html.createDiv document in
    let dot = Dom_html.createSpan document in
    dot##.className := Js.string "route-dot via";
    dot##.textContent := Js.some (Js.string (string_of_int i));
    let text = Dom_html.createSpan document in
    let up = action "" (Tr.s "Move earlier") "↑" (fun () -> move_earlier i) in
    let x =
      action "" (Tr.s "Remove stop") "×" (fun () ->
          picking := None;
          Route_ui.clear_point r i)
    in
    List.iter
      (fun e -> Dom.appendChild row e)
      [
        (dot :> Dom.node Js.t);
        (text :> Dom.node Js.t);
        (up :> Dom.node Js.t);
        (x :> Dom.node Js.t);
      ];
    let time = time_el row (up :> Dom.node Js.t) in
    make_clickable_slot row (fun () ->
        legacy_pick := false;
        (picking :=
           match !picking with Some k when k = i -> None | _ -> Some i);
        app.route_sync ());
    Dom.appendChild via_box row;
    (row, text, time)
  in
  let dest_up =
    action "" (Tr.s "Move earlier") "↑" (fun () -> move_earlier (dest ()))
  in
  Dom.insertBefore dest_row dest_up (Js.some (dest_clear_btn :> Dom.node Js.t));
  let dest_time = time_el dest_row (dest_up :> Dom.node Js.t) in
  let add_btn = Dom_html.createButton document in
  add_btn##.id := Js.string "route-add-stop";
  add_btn##.className := Js.string "route-add";
  add_btn##.onclick :=
    Dom_html.handler (fun _ ->
        legacy_pick := false;
        (picking :=
           match !picking with
           | Some k when k = new_stop -> None
           | _ -> Some new_stop);
        app.route_sync ();
        Js._false);
  Dom.appendChild slots_col origin_row;
  Dom.appendChild slots_col via_box;
  Dom.appendChild slots_col dest_row;
  Dom.appendChild slots_col add_btn;

  let swap_btn = Dom_html.createButton document in
  swap_btn##.className := Js.string "route-swap";
  swap_btn##.innerHTML := Js.string svg_swap;
  swap_btn##.title := Js.string (Tr.s "Reverse the route");
  swap_btn##setAttribute (Js.string "aria-label")
    (Js.string (Tr.s "Reverse the route"));
  Dom.appendChild points_box slots_col;
  Dom.appendChild points_box swap_btn;

  (* Summary section: duration, distance, ETA, status, Fit & Clear buttons. *)
  let summary = Dom_html.createDiv document in
  summary##.className := Js.string "route-summary";
  let metrics_row = Dom_html.createDiv document in
  metrics_row##.className := Js.string "route-metrics";
  let dur_el = Dom_html.createSpan document in
  dur_el##.className := Js.string "route-duration";
  let dist_el = Dom_html.createSpan document in
  dist_el##.className := Js.string "route-distance";
  Dom.appendChild metrics_row dur_el;
  Dom.appendChild metrics_row dist_el;
  let meta_row = Dom_html.createDiv document in
  meta_row##.className := Js.string "route-meta";
  let eta_el = Dom_html.createSpan document in
  let speed_el = Dom_html.createSpan document in
  let elev_el = Dom_html.createSpan document in
  let live_badge = Dom_html.createSpan document in
  live_badge##.className := Js.string "route-badge";
  live_badge##.textContent := Js.some (Js.string (Tr.s "Live GPS"));
  Dom.appendChild meta_row eta_el;
  Dom.appendChild meta_row speed_el;
  Dom.appendChild meta_row elev_el;
  Dom.appendChild meta_row live_badge;
  let status_el = Dom_html.createDiv document in
  status_el##.className := Js.string "route-status";
  let actions_row = Dom_html.createDiv document in
  actions_row##.className := Js.string "route-actions";
  let fit_btn = Dom_html.createButton document in
  fit_btn##.className := Js.string "primary";
  fit_btn##.textContent := Js.some (Js.string (Tr.s "Fit route"));
  let clear_btn = Dom_html.createButton document in
  clear_btn##.textContent := Js.some (Js.string (Tr.s "Clear"));
  Dom.appendChild actions_row fit_btn;
  Dom.appendChild actions_row clear_btn;
  let gpx_btn = Dom_html.createButton document in
  gpx_btn##.textContent := Js.some (Js.string (Tr.s "Save GPX"));
  gpx_btn##.onclick :=
    Dom_html.handler (fun _ ->
        Track.export
          ~name:(Tr.f "Route %s" [ mode names.(Route_ui.profile r) ])
          ~frame:app.frame
          ~height:(fun ~fx ~fy ->
            Option.bind app.relief (fun rel ->
                Relief.elevation_at rel app.frame ~fx ~fy))
          (Route_ui.polyline r);
        Js._false);
  Dom.appendChild actions_row gpx_btn;

  Dom.appendChild summary metrics_row;
  Dom.appendChild summary meta_row;
  let elevation = Elevation_profile.create app.cam app.marks in
  let last_elev_key = ref None in
  let last_elev_relief = ref (-1) in
  let last_elev_prof = ref (-1) in
  Dom.appendChild summary (Elevation_profile.element elevation);
  app.put_profile <-
    (fun () -> Elevation_profile.put elevation ~visible:!panel_open);
  Dom.appendChild summary status_el;
  Dom.appendChild summary actions_row;

  Dom.appendChild panel head;
  if not (List.is_empty choice_btns) then Dom.appendChild panel choice_row;
  Dom.appendChild panel points_box;
  Dom.appendChild panel summary;
  Dom.appendChild document##.body panel;
  let sheet = Sheet.attach panel ~close:(fun () -> app.close_route ()) in
  let was_open = ref false in

  let format_coord (fx, fy) =
    let lon = Mercator.lon_of_x (fx +. app.frame.origin_x)
    and lat = Mercator.lat_of_y (fy +. app.frame.origin_y) in
    Printf.sprintf "%.4f, %.4f" lat lon
  in

  let sync () =
    if !panel_open then Option.iter Track.close app.track;
    if !panel_open && not !was_open then Sheet.collapse sheet false;
    was_open := !panel_open;
    Back.set "route" !panel_open app.close_route;
    let cur_prof = Route_ui.profile r in
    select##.value := Js.string (string_of_int cur_prof);
    let by_choice = is_bicycle_choice cur_prof in
    Array.iter
      (fun (k, b) ->
        let active = k = cur_prof || (by_choice && is_bicycle_choice k) in
        b##.className :=
          Js.string
            (if active then "route-prof-btn active" else "route-prof-btn"))
      prof_btns;
    choice_row##.style##.display := Js.string (if by_choice then "" else "none");
    List.iter
      (fun (k, _, b) ->
        let active = k = cur_prof in
        b##.className :=
          Js.string (if active then "route-choice active" else "route-choice");
        b##setAttribute (Js.string "aria-pressed")
          (Js.string (string_of_bool active)))
      choice_btns;
    if !panel_open then panel##.classList##add (Js.string "open")
    else panel##.classList##remove (Js.string "open");
    let has_any =
      Option.is_some (Route_ui.point r 0)
      || Option.is_some (Route_ui.point r (dest ()))
    in
    Option.iter
      (fun b ->
        b##.className :=
          Js.string
            (if !panel_open || has_any then "map-btn active" else "map-btn"))
      app.route_btn;
    app.canvas##.className :=
      Js.string
        (if !panel_open && Option.is_some !picking then "picking" else "");

    (* Origin row *)
    let p0 = Route_ui.point r 0 in
    let gps_active =
      !origin_use_gps && Option.is_some (Location.position app.location)
    in
    origin_dot##.className :=
      Js.string
        (if !origin_use_gps then "route-dot origin gps" else "route-dot origin");
    let is_picking slot =
      match !picking with Some s -> s = slot | None -> false
    in
    origin_row##.className :=
      Js.string (if is_picking 0 then "route-slot picking" else "route-slot");
    let o_txt, o_placeholder =
      if is_picking 0 then (Tr.s "Tap map to set origin…", true)
      else if !origin_use_gps then
        if Option.is_some (Location.position app.location) then
          (Tr.s "Current location", false)
        else if Location.is_locating app.location then
          (Tr.s "Current location (locating…)", true)
        else (Tr.s "Current location (tap to pick)", true)
      else
        match (Route_ui.label r 0, p0) with
        | Some lbl, Some _ -> (lbl, false)
        | None, Some pt -> (format_coord pt, false)
        | _ -> (Tr.s "Choose starting point", true)
    in
    origin_text##.textContent := Js.some (Js.string o_txt);
    origin_text##.className :=
      Js.string
        (if o_placeholder then "route-slot-text placeholder"
         else "route-slot-text");
    origin_gps_btn##.style##.display
    := Js.string (if !origin_use_gps then "none" else "");

    (* Destination row *)
    let p1 = Route_ui.point r (dest ()) in
    dest_row##.className :=
      Js.string
        (if is_picking (dest ()) then "route-slot picking" else "route-slot");
    let d_txt, d_placeholder =
      if is_picking (dest ()) then (Tr.s "Tap map to set destination…", true)
      else
        match (Route_ui.label r (dest ()), p1) with
        | Some lbl, Some _ -> (lbl, false)
        | None, Some pt -> (format_coord pt, false)
        | _ -> (Tr.s "Choose destination", true)
    in
    dest_text##.textContent := Js.some (Js.string d_txt);
    dest_text##.className :=
      Js.string
        (if d_placeholder then "route-slot-text placeholder"
         else "route-slot-text");
    dest_clear_btn##.style##.display
    := Js.string (if Option.is_some p1 then "" else "none");

    (* Stops between them *)
    let n_via = dest () - 1 in
    while Array.length !vias < n_via do
      vias := Array.append !vias [| via_row (Array.length !vias + 1) |]
    done;
    let set_time el i =
      let t = if n_via > 0 then Route_ui.duration_to r i else None in
      el##.textContent :=
        Js.some
          (Js.string (match t with Some s -> format_duration s | None -> ""))
    in
    Array.iteri
      (fun k (row, text, time) ->
        let i = k + 1 in
        row##.style##.display := Js.string (if i <= n_via then "" else "none");
        if i <= n_via then begin
          let picking = is_picking i in
          row##.className :=
            Js.string (if picking then "route-slot picking" else "route-slot");
          text##.className :=
            Js.string
              (if picking then "route-slot-text placeholder"
               else "route-slot-text");
          text##.textContent :=
            Js.some
              (Js.string
                 (if picking then Tr.s "Tap map to move this stop…"
                  else
                    match (Route_ui.label r i, Route_ui.point r i) with
                    | Some l, _ -> l
                    | None, Some p -> format_coord p
                    | None, None -> ""));
          set_time time i
        end)
      !vias;
    set_time dest_time (dest ());
    dest_up##.style##.display := Js.string (if n_via > 0 then "" else "none");
    let adding = is_picking new_stop in
    add_btn##.style##.display
    := Js.string (if Route_ui.can_add_stop r then "" else "none");
    add_btn##.className :=
      Js.string (if adding then "route-add picking" else "route-add");
    add_btn##.textContent :=
      Js.some
        (Js.string
           (if adding then Tr.s "Tap map to add a stop…" else Tr.s "+ Add stop"));

    (* Summary & actions *)
    let st = Route_ui.status r and pend = Route_ui.pending r in
    match (st, Route_ui.distance_m r, Route_ui.duration_s r) with
    | 0, Some dist_m, Some dur_s ->
        metrics_row##.style##.display := Js.string "";
        meta_row##.style##.display := Js.string "";
        status_el##.style##.display := Js.string "none";
        dur_el##.textContent := Js.some (Js.string (format_duration dur_s));
        dist_el##.textContent := Js.some (Js.string (format_distance dist_m));
        eta_el##.textContent := Js.some (Js.string (format_eta dur_s));
        let spd =
          if dur_s >. 1. && dist_m >. 0. then
            let kmh = dist_m /. 1000. /. (dur_s /. 3600.) in
            if kmh <. 10. then Tr.num (Printf.sprintf "· %.1f km/h" kmh)
            else Printf.sprintf "· %.0f km/h" kmh
          else ""
        in
        speed_el##.textContent := Js.some (Js.string spd);
        let elev_txt =
          match app.relief with
          | None -> ""
          | Some rel -> (
              let key = Route_ui.route_key r in
              let same_key =
                match !last_elev_key with
                | Some (a, b, c) ->
                    let a', b', c' = key in
                    a = a' && b = b' && c =. c'
                | None -> false
              in
              if
                (not same_key)
                || !last_elev_relief <> app.relief_gen
                || !last_elev_prof <> cur_prof
              then begin
                last_elev_key := Some key;
                last_elev_relief := app.relief_gen;
                last_elev_prof := cur_prof;
                Elevation_profile.set_route elevation
                  ~scale:(Route_ui.climb_scale r) ~key ~length_m:dist_m
                  (fun () -> Route_ui.samples r);
                if
                  Elevation_profile.sample elevation (fun ~fx ~fy ->
                      Relief.elevation_level_at rel app.frame ~fx ~fy)
                then Route_ui.set_climbs r (Elevation_profile.climbs elevation)
              end;
              match Elevation_profile.climb elevation with
              | Some (up, dn) ->
                  Printf.sprintf "· ↑ %.0f m ↓ %.0f m" (Float.round up)
                    (Float.round dn)
              | None -> "")
        in
        elev_el##.textContent := Js.some (Js.string elev_txt);
        elev_el##.style##.display
        := Js.string (if String.length elev_txt > 0 then "" else "none");
        live_badge##.style##.display
        := Js.string (if gps_active then "" else "none");
        actions_row##.style##.display := Js.string "";
        fit_btn##.style##.display := Js.string "";
        gpx_btn##.style##.display := Js.string "";
        clear_btn##.style##.display := Js.string ""
    | _ ->
        last_elev_key := None;
        Elevation_profile.clear elevation;
        metrics_row##.style##.display := Js.string "none";
        meta_row##.style##.display := Js.string "none";
        status_el##.style##.display := Js.string "";
        let msg, is_err =
          if pend > 0 then (Tr.s "Calculating route…", false)
          else if st = 1 then
            let stop i =
              if i = 0 then Tr.s "the start"
              else if i = dest () then Tr.s "the destination"
              else Tr.f "stop %s" [ string_of_int i ]
            in
            ( Tr.f "No %s route found between %s"
                [
                  mode names.(cur_prof);
                  (match Route_ui.failed_leg r with
                  | Some i when n_via > 0 ->
                      Tr.f "%s and %s" [ stop i; stop (i + 1) ]
                  | _ -> Tr.s "these points");
                ],
              true )
          else if st < 0 then (Tr.s "Could not compute route", true)
          else if Option.is_none p1 then
            (Tr.s "Tap anywhere on the map to set destination", false)
          else if Option.is_none p0 then
            if !origin_use_gps && Location.is_locating app.location then
              (Tr.s "Waiting for GPS… or tap map to set origin", false)
            else (Tr.s "Tap anywhere on the map to set origin", false)
          else ("", false)
        in
        status_el##.textContent := Js.some (Js.string msg);
        status_el##.className :=
          Js.string (if is_err then "route-status error" else "route-status");
        actions_row##.style##.display
        := Js.string (if has_any then "" else "none");
        fit_btn##.style##.display := Js.string "none";
        gpx_btn##.style##.display := Js.string "none";
        clear_btn##.style##.display
        := Js.string (if has_any then "" else "none")
  in

  let apply_gps_origin ~interactive =
    origin_use_gps := true;
    match Location.position app.location with
    | Some (fx, fy) ->
        last_gps_origin := Some (fx, fy);
        Route_ui.set_point r 0 fx fy;
        (match !picking with
        | Some 0 ->
            picking :=
              if Option.is_none (Route_ui.point r (dest ())) then Some (dest ())
              else None
        | _ -> ());
        request app
    | None ->
        last_gps_origin := None;
        Location.ensure_watching app.location ~interactive
  in

  let fit_route () =
    Option.iter
      (fit_bounds app
         ?panel:
           (if !panel_open then Some (panel :> Dom_html.element Js.t) else None))
      (Route_ui.route_bounds r)
  in

  (* Wire controls *)
  ignore
    (Dom_html.addEventListener select Dom_html.Event.change
       (Dom_html.handler (fun _ ->
            Route_ui.set_profile r (int_of_string (Js.to_string select##.value));
            sync ();
            request app;
            Js._true))
       Js._false);
  let choose k =
    if k <> Route_ui.profile r then Route_ui.set_profile r k;
    sync ();
    request app
  in
  Array.iter
    (fun (k, b) ->
      b##.onclick :=
        Dom_html.handler (fun _ ->
            if not (is_bicycle_choice k) then choose k
            else if not (is_bicycle_choice (Route_ui.profile r)) then
              choose
                (Option.value ~default:k
                   (find_profile names (stored_bicycle ())));
            Js._false))
    prof_btns;
  List.iter
    (fun (k, name, b) ->
      b##.onclick :=
        Dom_html.handler (fun _ ->
            store_bicycle name;
            choose k;
            Js._false))
    choice_btns;

  (* Hidden compat clear button (used by web/test/route.mjs): clears and arms
     legacy click-to-route on the canvas without needing the panel open. *)
  ignore
    (Dom_html.addEventListener compat_clear Dom_html.Event.click
       (Dom_html.handler (fun _ ->
            origin_use_gps := false;
            last_gps_origin := None;
            picking := None;
            legacy_pick := true;
            Route_ui.clear r;
            sync ();
            request app;
            Js._true))
       Js._false);

  close_btn##.onclick :=
    Dom_html.handler (fun _ ->
        panel_open := false;
        picking := None;
        sync ();
        Js._false);

  make_clickable_slot origin_row (fun () ->
      legacy_pick := false;
      (picking := match !picking with Some 0 -> None | _ -> Some 0);
      sync ());

  origin_gps_btn##.onclick :=
    Dom_html.handler (fun e ->
        Dom_html.stopPropagation e;
        legacy_pick := false;
        apply_gps_origin ~interactive:true;
        sync ();
        Js._false);

  make_clickable_slot dest_row (fun () ->
      legacy_pick := false;
      (picking :=
         match !picking with
         | Some k when k = dest () -> None
         | _ -> Some (dest ()));
      sync ());

  dest_clear_btn##.onclick :=
    Dom_html.handler (fun e ->
        Dom_html.stopPropagation e;
        Route_ui.clear_point r (dest ());
        picking :=
          if Option.is_none (Route_ui.point r (dest ())) then Some (dest ())
          else None;
        sync ();
        request app;
        Js._false);

  swap_btn##.onclick :=
    Dom_html.handler (fun _ ->
        legacy_pick := false;
        origin_use_gps := false;
        last_gps_origin := None;
        Route_ui.swap r;
        picking := None;
        sync ();
        request app;
        Js._false);

  fit_btn##.onclick :=
    Dom_html.handler (fun _ ->
        fit_route ();
        Js._false);

  clear_btn##.onclick :=
    Dom_html.handler (fun _ ->
        legacy_pick := false;
        last_gps_origin := None;
        origin_use_gps := true;
        Route_ui.clear r;
        if Option.is_some (Location.position app.location) then begin
          apply_gps_origin ~interactive:false;
          picking := Some (dest ())
        end
        else picking := Some (dest ());
        sync ();
        request app;
        Js._false);

  ignore
    (Dom_html.addEventListener document Dom_html.Event.keydown
       (Dom_html.handler (fun e ->
            if e##.keyCode = 27 && !panel_open then begin
              if Option.is_some !picking then picking := None
              else panel_open := false;
              sync ()
            end;
            Js._true))
       Js._false);

  (* Live GPS origin updates as the user moves. *)
  let had_gps_fix = ref (Option.is_some (Location.position app.location)) in
  Location.on_fix app.location (fun ~fx ~fy ->
      let first_fix = not !had_gps_fix in
      had_gps_fix := true;
      let changed = ref (first_fix && !origin_use_gps && !panel_open) in
      let should_track =
        !origin_use_gps
        && (!panel_open
           || Option.is_some (Route_ui.point r 0)
           || Option.is_some (Route_ui.point r (dest ())))
      in
      if should_track then begin
        let moved_enough =
          match !last_gps_origin with
          | None -> true
          | Some (lx, ly) -> Float.hypot (fx -. lx) (fy -. ly) >=. 5.
        in
        if moved_enough then begin
          if Option.is_none !last_gps_origin then Route_ui.set_point r 0 fx fy
          else Route_ui.follow r fx fy;
          last_gps_origin := Some (fx, fy);
          changed := true;
          match !picking with
          | Some 0 ->
              picking :=
                if Option.is_none (Route_ui.point r (dest ())) then
                  Some (dest ())
                else None
          | _ -> ()
        end
      end;
      if !changed then sync ());

  app.route_sync <- sync;
  app.shrink_panels <-
    (fun () ->
      Sheet.collapse sheet true;
      Option.iter Track.shrink app.track);
  app.close_route <-
    (fun () ->
      if !panel_open then begin
        panel_open := false;
        picking := None;
        sync ()
      end);
  app.route_toggle <-
    (fun () ->
      legacy_pick := false;
      app.close_inspect ();
      panel_open := not !panel_open;
      if !panel_open then begin
        if Option.is_none (Route_ui.point r 0) && !origin_use_gps then
          apply_gps_origin ~interactive:true;
        if Option.is_none (Route_ui.point r (dest ())) then
          picking := Some (dest ())
        else if Option.is_none (Route_ui.point r 0) then picking := Some 0
        else picking := None
      end
      else picking := None;
      sync ());
  app.route_open_with <-
    (fun ~slot ?label fx fy ->
      legacy_pick := false;
      panel_open := true;
      if slot = 0 then begin
        origin_use_gps := false;
        last_gps_origin := None;
        Route_ui.set_point ?label r 0 fx fy;
        picking :=
          if Option.is_none (Route_ui.point r (dest ())) then Some (dest ())
          else None
      end
      else begin
        Route_ui.set_point ?label r (dest ()) fx fy;
        if Option.is_none (Route_ui.point r 0) && !origin_use_gps then begin
          apply_gps_origin ~interactive:true;
          if Option.is_none (Route_ui.point r 0) then picking := Some 0
          else picking := None
        end
        else if Option.is_none (Route_ui.point r 0) then picking := Some 0
        else picking := None
      end;
      sync ();
      request app);
  app.route_open_stops <-
    (fun pts ->
      legacy_pick := false;
      panel_open := true;
      origin_use_gps := false;
      last_gps_origin := None;
      picking := None;
      Route_ui.set_stops r pts;
      sync ();
      request app);
  app.route_add_stop <-
    (fun ?label fx fy ->
      legacy_pick := false;
      panel_open := true;
      picking := None;
      Route_ui.insert_stop ?label r (Route_ui.best_place r fx fy) fx fy;
      sync ();
      request app);
  app.route_on_drag <-
    (fun slot fx fy ->
      if slot = 0 then begin
        origin_use_gps := false;
        last_gps_origin := None
      end;
      Route_ui.set_point r slot fx fy;
      sync ());
  app.route_alternative_at <-
    (fun ~touch p ->
      if !legacy_pick || (!panel_open && Option.is_some !picking) then None
      else Route_ui.alternative_at r app.cam ~touch p);
  app.route_map_click <-
    (fun ~touch screen_p (fx, fy) ->
      let select_alternative () =
        match app.route_alternative_at ~touch screen_p with
        | None -> false
        | Some i ->
            Route_ui.select_alternative r i;
            sync ();
            true
      in
      if !legacy_pick then begin
        Route_ui.click r fx fy;
        sync ();
        true
      end
      else if !panel_open then
        match !picking with
        | Some slot ->
            let picked_label =
              match app.labels with
              | None -> None
              | Some ll -> (
                  match Label_layer.pick ll app.cam screen_p with
                  (* The text of a sign is a code. *)
                  | Some pk
                    when String.length pk.text > 0
                         && Option.is_none (Route_sign.kind pk.style) ->
                      Some
                        (String.map (function '\n' -> ' ' | c -> c) pk.text)
                  | _ -> None)
            in
            let label = picked_label in
            if slot = 0 then origin_moved ();
            if slot = new_stop then
              Route_ui.insert_stop ?label r (Route_ui.best_place r fx fy) fx fy
            else Route_ui.set_point ?label r slot fx fy;
            picking :=
              if Option.is_none (Route_ui.point r 0) then Some 0
              else if Option.is_none (Route_ui.point r (dest ())) then
                Some (dest ())
              else None;
            sync ();
            true
        | None -> select_alternative ()
      else select_alternative ());
  sync ()

(* ---- The debug and test hook: window.__map ---- *)

(* A scripted move: any motion in progress stops, the view is exactly the one set. *)
let set_view ?bearing app ~lon ~lat ~zoom =
  if Float.is_finite lon && Float.is_finite lat && Float.is_finite zoom then begin
    Location.on_user_pan app.location;
    Motion.stop app.motion;
    app.base <- Float.nan;
    let f = app.frame in
    app.cam.cx <- Mercator.x_of_lon lon -. f.origin_x;
    app.cam.cy <- Mercator.y_of_lat (clamp_lat lat) -. f.origin_y;
    app.cam.zoom <- Camera.clamp_zoom zoom;
    Option.iter (Camera.set_bearing app.cam) bearing
  end

let project app lon lat =
  let f = app.frame in
  Camera.to_screen app.cam
    (Mercator.x_of_lon lon -. f.origin_x, Mercator.y_of_lat lat -. f.origin_y)

let unproject app px py =
  let f = app.frame in
  let x, y = Camera.of_screen app.cam (px, py) in
  (Mercator.lon_of_x (x +. f.origin_x), Mercator.lat_of_y (y +. f.origin_y))

(* Draws now, then reads the drawing buffer in the same task (it is cleared once
   composited) and summarises it. *)
let pixel_stats app =
  render app;
  let gl = app.gl in
  let w = (Gl.surface app.gl)##.width and h = (Gl.surface app.gl)##.height in
  if w <= 0 || h <= 0 then
    Js.Unsafe.obj
      [|
        ("width", Js.Unsafe.inject 0);
        ("height", Js.Unsafe.inject 0);
        ("nonBackground", Js.Unsafe.inject (Js.float 0.));
        ("colours", Js.Unsafe.inject 0);
      |]
  else begin
    let px = new%js Typed_array.uint8Array (w * h * 4) in
    gl##readPixels 0 0 w h gl##._RGBA gl##._UNSIGNED_BYTE_ px;
    Gl.check gl "readPixels";
    let a = Bigarray.array1_of_genarray (Typed_array.to_genarray px) in
    let bg = app.background in
    let b c = int_of_float (Float.round (c *. 255.)) in
    let br = b bg.r and bgg = b bg.g and bb = b bg.b in
    let differ = ref 0 and colours = Int_tbl.create 64 in
    for i = 0 to (w * h) - 1 do
      let r = a.{4 * i} and g = a.{(4 * i) + 1} and bl = a.{(4 * i) + 2} in
      if abs (r - br) + abs (g - bgg) + abs (bl - bb) > 12 then incr differ;
      Int_tbl.replace colours
        ((r lsr 3) lor ((g lsr 3) lsl 5) lor ((bl lsr 3) lsl 10))
        ()
    done;
    Js.Unsafe.obj
      [|
        ("width", Js.Unsafe.inject w);
        ("height", Js.Unsafe.inject h);
        ( "nonBackground",
          Js.Unsafe.inject (Js.float (float !differ /. float (w * h))) );
        ("colours", Js.Unsafe.inject (Int_tbl.length colours));
      |]
  end

(* Draws, then reads the colours (r, g, b) at CSS positions [[x, y], ...]. *)
let pixels app (points : Js.Unsafe.any) =
  render app;
  let gl = app.gl in
  let pts : Js.number Js.t Js.js_array Js.t Js.js_array Js.t =
    Js.Unsafe.coerce points
  in
  let px = new%js Typed_array.uint8Array 4 in
  let h = (Gl.surface app.gl)##.height in
  let out =
    Array.init pts##.length (fun i ->
        let p = Js.Optdef.get (Js.array_get pts i) (fun () -> Js.array [||]) in
        let c j =
          Js.float_of_number
            (Js.Optdef.get (Js.array_get p j) (fun () -> Js.number_of_float 0.))
        in
        let x = int_of_float (c 0 *. app.cam.dpr)
        and y = int_of_float (c 1 *. app.cam.dpr) in
        gl##readPixels x (h - 1 - y) 1 1 gl##._RGBA gl##._UNSIGNED_BYTE_ px;
        Js.array
          [|
            Typed_array.unsafe_get px 0;
            Typed_array.unsafe_get px 1;
            Typed_array.unsafe_get px 2;
          |])
  in
  Gl.check gl "readPixels";
  Js.array out

(* Draws, then the whole drawing buffer (RGBA, bottom row first) in base64: for pixel
   comparisons in the tests. *)
let read_canvas app =
  render app;
  let gl = app.gl in
  let w = (Gl.surface app.gl)##.width and h = (Gl.surface app.gl)##.height in
  let px = new%js Typed_array.uint8Array (w * h * 4) in
  gl##readPixels 0 0 w h gl##._RGBA gl##._UNSIGNED_BYTE_ px;
  Js.Unsafe.fun_call
    (Js.Unsafe.js_expr
       {|(function (u8, w, h) { var s = ''; for (var i = 0; i < u8.length; i += 32768)
           s += String.fromCharCode.apply(null, u8.subarray(i, i + 32768));
           return { width: w, height: h, rgba: btoa(s) }; })|})
    [| Js.Unsafe.inject px; Js.Unsafe.inject w; Js.Unsafe.inject h |]

(* n frames, each forced to completion by reading one pixel back. *)
let bench app n =
  Motion.stop app.motion;
  let gl = app.gl in
  let px = new%js Typed_array.uint8Array 4 in
  let t0 = now () in
  for _ = 1 to n do
    render ~changed:app.changed app;
    gl##readPixels 0 0 1 1 gl##._RGBA gl##._UNSIGNED_BYTE_ px
  done;
  (now () -. t0) /. float n

let js_list l = Js.array (Array.of_list (List.map Js.string l))

let scene_decoder app =
  match app.scene with Pack _ -> "pack" | Chunked (r, _) -> decoder_name r

(* What the benchmark mode (Bench) needs of the page. *)
let bench_env app =
  {
    Bench.gl = app.gl;
    canvas = Gl.surface app.gl;
    cam = app.cam;
    frame = app.frame;
    loader = (match app.scene with Chunked (_, l) -> Some l | Pack _ -> None);
    labels = Option.map (fun ll () -> Label_layer.stats ll) app.labels;
    render =
      (fun () ->
        render ~changed:app.changed app;
        app.stats);
    resize =
      (fun () ->
        app.needs_resize <- true;
        resize app);
    hold =
      (fun b ->
        (* The benchmark moves the camera itself: no fling nor ease on top. *)
        if b then Motion.stop app.motion;
        app.held <- b;
        if not b then request app);
    decoder = scene_decoder app;
    map = app.info_url;
  }

let system_prefers_dark () =
  Js.to_bool
    (Js.Unsafe.js_expr
       "Boolean(window.matchMedia && window.matchMedia('(prefers-color-scheme: \
        dark)').matches)")

let auto_theme () =
  if system_prefers_dark () then Map_theme.Dark else Map_theme.General

let sync_theme_chrome th =
  let dark = th == Map_theme.Dark in
  let cls = Js.string "theme-dark" in
  let set el =
    if dark then el##.classList##add cls else el##.classList##remove cls
  in
  set document##.documentElement;
  set document##.body;
  match
    document##querySelector (Js.string "meta[name=\"theme-color\"]")
    |> Js.Opt.to_option
  with
  | Some el ->
      el##setAttribute (Js.string "content")
        (Js.string (if dark then "#1a1e24" else "#f2efe9"))
  | None -> ()

let apply_theme ?(auto = false) app th =
  app.routes <- Map_theme.switch_routes ~from:app.theme th app.routes;
  app.theme <- th;
  app.theme_auto <- auto;
  sync_theme_chrome th;
  (match app.scene with
  | Chunked (r, _) ->
      Chunk_renderer.set_routes r app.routes;
      Chunk_renderer.set_theme r th;
      app.background <- Chunk_renderer.background r
  | Pack _ -> ());
  Option.iter
    (fun ll ->
      Label_layer.set_theme ll th;
      Label_layer.set_routes ll (Map_theme.shows_routes th app.routes))
    app.labels;
  List.iter
    (fun (choice, btn) ->
      let active =
        match choice with None -> auto | Some t -> (not auto) && t == th
      in
      btn##.className :=
        Js.string (if active then "style-btn active" else "style-btn"))
    app.theme_buttons;
  app.sync_route_toggles ();
  Js.Unsafe.set
    (Js.Unsafe.get Js.Unsafe.global (Js.string "__map"))
    (Js.string "theme")
    (Js.Unsafe.inject (Js.string (Map_theme.to_string th)));
  app.schedule_save ();
  request app

(* The part of the hook that needs the routing: again when it arrives late. *)
let install_route_hook app =
  let f = Js.Unsafe.inject in
  let hook = Js.Unsafe.get Js.Unsafe.global (Js.string "__map") in
  let set name v = Js.Unsafe.set hook (Js.string name) v in
  set "routing" (f (Js.bool (Option.is_some app.route)));
  Option.iter
    (fun r ->
      set "routeState" (f (Js.wrap_callback (fun () -> Route_ui.state r)));
      set "routeLog" (f (Js.wrap_callback (fun () -> Route_ui.log r)));
      set "routeAlternatives"
        (f (Js.wrap_callback (fun () -> Route_ui.alternatives r)));
      set "clearRouteLog"
        (f (Js.wrap_callback (fun () -> Route_ui.clear_log r)));
      set "setProfile"
        (f
           (Js.wrap_callback (fun name ->
                (match
                   Array.find_index
                     (fun s -> String.equal s (Js.to_string name))
                     (Route_ui.profile_names r)
                 with
                | Some k -> Route_ui.set_profile r k
                | None -> ());
                render app)));
      set "setRoute"
        (f
           (Js.wrap_callback (fun x0 y0 x1 y1 ->
                Route_ui.set_stops r
                  [
                    (Js.to_float x0, Js.to_float y0);
                    (Js.to_float x1, Js.to_float y1);
                  ];
                render app)));
      set "clearRoute"
        (f
           (Js.wrap_callback (fun () ->
                Route_ui.clear r;
                render app)));
      set "routeTimings"
        (f
           (Js.wrap_callback (fun queries runs ->
                let res =
                  Route_ui.timings r queries
                    ~runs:(int_of_float (Js.float_of_number runs))
                in
                render app;
                res)));
      set "routeMany"
        (f
           (Js.wrap_callback (fun queries ->
                let res = Route_ui.route_many r queries in
                render app;
                res))))
    app.route

let install_hook app ~(zero_copy : Js.Unsafe.any) =
  let f = Js.Unsafe.inject in
  let hook = Js.Unsafe.get Js.Unsafe.global (Js.string "__map") in
  let set name v = Js.Unsafe.set hook (Js.string name) v in
  set "project"
    (f
       (Js.wrap_callback (fun lon lat ->
            let x, y = project app (Js.to_float lon) (Js.to_float lat) in
            Js.array [| Js.float x; Js.float y |])));
  set "unproject"
    (f
       (Js.wrap_callback (fun x y ->
            let lon, lat = unproject app (Js.to_float x) (Js.to_float y) in
            Js.array [| Js.float lon; Js.float lat |])));
  set "setView"
    (f
       (Js.wrap_callback (fun lon lat zoom ->
            set_view app ~lon:(Js.to_float lon) ~lat:(Js.to_float lat)
              ~zoom:(Js.to_float zoom);
            render ~changed:false app)));
  set "setBearing"
    (f
       (Js.wrap_callback (fun bearing ->
            Motion.stop app.motion;
            Camera.set_bearing app.cam (Js.to_float bearing);
            render ~changed:false app)));
  (match app.scene with
  | Chunked (r, _) ->
      set "trees"
        (f
           (Js.wrap_callback (fun () ->
                let t = Chunk_renderer.trees r in
                Js.array
                  [|
                    Js.float (float (Tree_layer.count t));
                    Js.float (Tree_layer.build_ms t);
                  |])))
  | Pack _ -> ());
  set "setPitch"
    (f
       (Js.wrap_callback (fun pitch ->
            app.pitch <-
              Float.max 0. (Float.min Camera.max_pitch (Js.to_float pitch));
            Camera.set_pitch app.cam app.pitch;
            render app)));
  set "pitch" (f (Js.wrap_callback (fun () -> Js.float app.cam.pitch)));
  set "bearing" (f (Js.wrap_callback (fun () -> Js.float app.cam.bearing)));
  set "setLocation"
    (f
       (Js.wrap_callback (fun lon lat acc (hdg : Js.Unsafe.any) ->
            let heading =
              if String.equal (Js.to_string (Js.typeof hdg)) "number" then
                let v = Js.float_of_number (Js.Unsafe.coerce hdg) in
                if Float.is_finite v then Some v else None
              else None
            in
            Location.set_mock app.location ~lon:(Js.to_float lon)
              ~lat:(Js.to_float lat) ~accuracy_m:(Js.to_float acc) ~heading;
            render app)));
  set "clearLocation"
    (f (Js.wrap_callback (fun () -> Location.clear app.location)));
  set "recenter"
    (f (Js.wrap_callback (fun () -> Location.recenter app.location)));
  set "inspect"
    (f
       (Js.wrap_callback (fun x y ->
            Js.bool (app.inspect_at (Js.to_float x, Js.to_float y)))));
  set "theme" (f (Js.string (Map_theme.to_string app.theme)));
  set "setTheme"
    (f
       (Js.wrap_callback (fun name ->
            let s = String.lowercase_ascii (Js.to_string name) in
            if String.equal s "auto" then begin
              apply_theme ~auto:true app (auto_theme ());
              Js._true
            end
            else
              match Map_theme.of_string s with
              | None -> Js._false
              | Some th ->
                  apply_theme ~auto:false app th;
                  Js._true)));
  set "stats"
    (f
       (Js.wrap_callback (fun () ->
            let s = app.stats in
            Js.Unsafe.obj
              [|
                ("zoom", f (Js.float app.cam.zoom));
                ("drawCalls", f s.draw_calls);
                ("triangles", f s.triangles);
                ("segments", f s.segments);
                ("frameMs", f (Js.float (Hud.average_ms app.hud)));
                ("frames", f (Hud.frames app.hud));
                ("dpr", f (Js.float app.cam.dpr));
                ("canvasWidth", f (Gl.surface app.gl)##.width);
                ("canvasHeight", f (Gl.surface app.gl)##.height);
              |]
            |> fun o ->
            (match app.scene with
            | Pack (_, pack) ->
                List.iter
                  (fun (k, v) -> Js.Unsafe.set o (Js.string k) (f v))
                  [
                    ("fillVertices", Bigarray.Array1.dim pack.fill_xy / 2);
                    ("fillIndices", Bigarray.Array1.dim pack.fill_idx);
                    ("linePoints", Bigarray.Array1.dim pack.line_xy / 2);
                    ("batches", Array.length pack.batches);
                  ]
            | Chunked (_, l) ->
                let c = Chunk_loader.stats l in
                List.iter
                  (fun (k, v) -> Js.Unsafe.set o (Js.string k) v)
                  [
                    ("tier", f c.tier);
                    ("visible", f c.visible);
                    ("loaded", f c.loaded);
                    ("inFlight", f c.in_flight);
                    ("cachedBytes", f c.cached_bytes);
                    ("limitBytes", f c.limit_bytes);
                    ("fetchedBytes", f (Js.float c.fetched_bytes));
                    ("requests", f c.requests);
                    ("aborted", f c.aborted);
                    ("uploads", f c.uploads);
                    ("uploadMs", f (Js.float c.upload_ms));
                    ("uploadMaxMs", f (Js.float c.upload_max_ms));
                    ("decodeMs", f (Js.float c.decode_ms));
                    ("decodeMaxMs", f (Js.float c.decode_max_ms));
                    ("complete", f (Js.bool c.complete));
                    ("fallback", f c.fallback);
                    ("drawnChunks", f c.drawn_chunks);
                    ("pages", f c.pages);
                    ("pagesLoaded", f c.pages_loaded);
                    ("pageRequests", f c.page_requests);
                    ("pageBytes", f (Js.float c.page_bytes));
                    ("labelChunks", f c.label_chunks);
                    ("labelsComplete", f (Js.bool c.labels_complete));
                    ("labelReads", f c.label_reads);
                    ("earlyLabels", f c.early_labels);
                  ]);
            o)));
  set "pixelStats" (f (Js.wrap_callback (fun () -> pixel_stats app)));
  (* bench(n): n frames to completion; bench(name or {...}): the benchmark mode. *)
  set "bench"
    (f
       (Js.wrap_callback (fun (arg : Js.Unsafe.any) ->
            if String.equal (Js.to_string (Js.typeof arg)) "number" then
              f
                (Js.float
                   (bench app
                      (int_of_float (Js.float_of_number (Js.Unsafe.coerce arg)))))
            else
              match Bench.of_spec arg with
              | Ok (path, mode, frames) ->
                  (* benchdetail=1 in the page's URL: the frame log too. *)
                  let detail =
                    Js.to_bool
                      (Js.Unsafe.js_expr
                         "new \
                          URLSearchParams(location.search).get('benchdetail') \
                          === '1'")
                  in
                  Promise.to_any
                    (Bench.run (bench_env app) ?mode ?frames ~detail path)
              | Error e -> Promise.to_any (reject_msg e))));
  set "only"
    (f
       (Js.wrap_callback (fun kinds ->
            let k : Map_pack.kind list =
              match Js.to_string kinds with
              | "fill" -> [ Triangles ]
              | "line" -> [ Segments ]
              | "none" -> []
              | _ -> [ Triangles; Segments ]
            in
            match app.scene with
            | Pack (r, _) -> Renderer.set_kinds r k
            | Chunked (r, _) -> Chunk_renderer.set_kinds r k)));
  set "renderer" (f (Js.string (Gl.renderer_name app.gl)));
  set "moving"
    (f (Js.wrap_callback (fun () -> Js.bool (Motion.active app.motion))));
  (match app.scene with
  | Pack _ -> ()
  | Chunked (r, l) ->
      let settled =
        Js.Unsafe.fun_call
          (Js.Unsafe.js_expr
             {|(function (check) { return function (timeout) { return new Promise(function (res) {
                 var t0 = performance.now();
                 (function poll() { if (check()) res(true); else if (performance.now() - t0 > (timeout || 60000)) res(false);
                   else setTimeout(poll, 10); })(); }); }; })|})
          [|
            f
              (Js.wrap_callback (fun () ->
                   Chunk_loader.update l (wide_camera app);
                   Option.iter
                     (fun ll ->
                       Label_layer.update ll app.cam (Chunk_loader.labels l))
                     app.labels;
                   (* M9: what this update changed is drawn (and laid out) by a frame. *)
                   (match app.labels with
                   | Some ll when Label_layer.animating ll -> request app
                   | Some ll -> (
                       match Label_layer.next_tilt_ms ll with
                       | Some ms when ms <=. 0. -> request_frame app
                       | _ -> ())
                   | None -> ());
                   Js.bool
                     (Option.fold ~none:true ~some:Relief.settled app.relief
                     && Chunk_loader.settled l
                     && Option.fold ~none:true
                          ~some:(fun t ->
                            (not (Camera.tilted app.cam))
                            ||
                            (* Those of the view: one may have been left halfway. *)
                            let used =
                              Array.length (tilted_views app).pictures - 2
                            in
                            Array.for_all
                              (fun d ->
                                (not (Lazy.is_val d))
                                ||
                                let l, r = Lazy.force d in
                                Chunk_loader.settled l && Relief.settled r)
                              (Array.sub t.distant 0 used)
                            && ((not (Lazy.is_val t.middle))
                               || Relief.settled (Lazy.force t.middle)))
                          app.tilt
                     &&
                     match app.labels with
                     | Some ll -> Label_layer.settled ll app.cam
                     | None -> true)));
          |]
      in
      set "settled" settled;
      Option.iter
        (fun d ->
          set "demStats"
            (f
               (Js.wrap_callback (fun () ->
                    Relief.stats d
                      ~labels:
                        (Option.fold ~none:0 ~some:Label_layer.contour_count
                           app.labels)))))
        app.relief;
      set "decoder" (f (Js.string (decoder_name r)));
      set "setTier"
        (f
           (Js.wrap_callback (fun k ->
                let k = int_of_float (Js.float_of_number k) in
                Chunk_loader.set_tier l (if k < 0 then None else Some k);
                render app)));
      set "setCacheLimit"
        (f
           (Js.wrap_callback (fun mb ->
                Chunk_loader.set_limit l
                  (int_of_float (Js.float_of_number mb *. 1048576.));
                render app)));
      set "setLayering"
        (f
           (Js.wrap_callback (fun b ->
                Chunk_renderer.set_layering r (Js.to_bool b);
                render app)));
      set "requestLog" (f (Js.wrap_callback (fun () -> Chunk_loader.log l)));
      set "dashStats"
        (f
           (Js.wrap_callback (fun () ->
                let ms, points, bytes = Chunk_renderer.dash_stats r in
                Js.Unsafe.obj
                  [|
                    ("ms", f (Js.float ms));
                    ("points", f points);
                    ("bytes", f bytes);
                  |])));
      Option.iter
        (fun ll ->
          set "labels"
            (f (Js.wrap_callback (fun () -> Label_layer.placed ll app.cam)));
          set "labelOverlaps"
            (f
               (Js.wrap_callback (fun () ->
                    Js.number_of_float (float (Label_layer.overlaps ll app.cam)))));
          set "labelStats"
            (f
               (Js.wrap_callback (fun () ->
                    let s = Label_layer.stats ll in
                    Js.Unsafe.obj
                      (Array.map
                         (fun (k, v) -> (k, f (Js.float v)))
                         [|
                           ("candidates", float s.candidates);
                           ( "complete",
                             if Label_layer.complete ll app.cam then 1. else 0.
                           );
                           ("placed", float s.placed);
                           ("poiCandidates", float s.poi_candidates);
                           ("pois", float s.pois);
                           ("near", float s.near);
                           ("drawn", float s.drawn);
                           ("dropped", float s.dropped);
                           ("placements", float s.placements);
                           ("placeMs", s.place_ms);
                           ("placeMaxMs", s.place_max_ms);
                           ("placeTotalMs", s.place_total_ms);
                           ("layoutMs", s.layout_ms);
                           ("layouts", float s.layouts);
                           ("vertices", float s.vertices);
                           ("atlasEntries", float s.atlas.entries);
                           ("atlasBytes", float s.atlas.bytes);
                           ("atlasUsed", s.atlas.used);
                           ("atlasResets", float s.atlas.resets);
                           ("atlasCompactions", float s.atlas.compactions);
                           ("atlasResetMs", s.atlas.reset_ms);
                           ("atlasUploads", float s.atlas.uploads);
                           ("rasterised", float s.atlas.rasterised);
                           ("rasterMs", s.atlas.raster_ms);
                           ("measured", float s.atlas.measured);
                           ("measureMs", s.atlas.measure_ms);
                           (* M9, second round. *)
                           ("atlasEvictions", float s.atlas.evictions);
                           ("predrawn", float s.atlas.predrawn);
                           ( "hidden",
                             float (Label_layer.declutter_stats ll).hidden );
                           ( "declutters",
                             float (Label_layer.declutter_stats ll).declutters
                           );
                           ( "declutterMs",
                             (Label_layer.declutter_stats ll).declutter_ms );
                           ( "declutterMaxMs",
                             (Label_layer.declutter_stats ll).declutter_max_ms
                           );
                           ("jobs", float s.jobs);
                           ("jobMs", s.job_ms);
                           ("jobMaxMs", s.job_max_ms);
                           ("jobFrames", float s.job_frames);
                           ("jobWorkMs", s.job_work_ms);
                           ("jobMaxWorkMs", s.job_max_work_ms);
                           ("newJobs", float s.new_jobs);
                           ("newJobMs", s.new_job_ms);
                           ("newJobMaxMs", s.new_job_max_ms);
                           ("newJobTotalMs", s.new_job_total_ms);
                           ("chains", float s.chains);
                           ("candidatesMs", s.candidates_ms);
                           ("orderMs", s.order_ms);
                           ("chainMs", s.chain_ms);
                           ("decoded", float s.decoded);
                           ("contourMs", s.contour_ms);
                           ("contourMaxMs", s.contour_max_ms);
                           ("contourTotalMs", s.contour_total_ms);
                           ("contourFrames", float s.contour_frames);
                           ("jobCandidates", float (fst s.job_candidates));
                           ("jobPoiCandidates", float (snd s.job_candidates));
                         |]))));
          set "labelWorker"
            (f
               (Js.wrap_callback (fun () ->
                    match Label_layer.remote_stats ll with
                    | Some o -> o
                    | None -> Js.Unsafe.inject Js.null)));
          set "labelWorkerResetMax"
            (f (Js.wrap_callback (fun () -> Label_layer.remote_reset_max ll)));
          (* Tests: the worker terminated as if it had died; every label of the step
             shown, and the box of the items. *)
          set "labelWorkerKill"
            (f (Js.wrap_callback (fun () -> Label_layer.remote_kill ll)));
          set "labelStep"
            (f (Js.wrap_callback (fun () -> Label_layer.step_labels ll)));
          set "labelDump" (f (Js.wrap_callback (fun () -> Label_layer.dump ll)));
          set "labelMeasure"
            (f (Js.wrap_callback (fun a -> Label_layer.measure_texts ll a)));
          set "setLabels"
            (f
               (Js.wrap_callback (fun b ->
                    let b = Js.to_bool b in
                    Chunk_loader.set_labels l b;
                    Label_layer.set_enabled ll b;
                    render app))))
        app.labels;
      set "chunkTimings"
        (f
           (Js.wrap_callback (fun () ->
                Js.array
                  (Array.of_list
                     (List.map
                        (fun (c : Chunk_loader.timing) ->
                          Js.array
                            (Array.map Js.float
                               [|
                                 float c.chunk;
                                 float c.length;
                                 float c.triangles;
                                 c.read_ms;
                                 c.decode_ms;
                                 c.upload_ms;
                                 c.check_ms;
                               |]))
                        (Chunk_loader.timings l)))))));
  set "gpuBench"
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          {|(function (gl, draw) { return function (n) {
              var ext = gl.getExtension('EXT_disjoint_timer_query_webgl2');
              if (!ext) return Promise.resolve(null);
              var qs = [];
              for (var i = 0; i < n; i++) {
                var q = gl.createQuery(); gl.beginQuery(ext.TIME_ELAPSED_EXT, q); draw(); gl.endQuery(ext.TIME_ELAPSED_EXT); qs.push(q);
              }
              return new Promise(function (res) {
                (function poll() {
                  if (gl.getParameter(ext.GPU_DISJOINT_EXT)) { res({ disjoint: true }); return; }
                  if (!qs.every(function (q) { return gl.getQueryParameter(q, gl.QUERY_RESULT_AVAILABLE); })) { setTimeout(poll, 5); return; }
                  var ms = qs.map(function (q) { return gl.getQueryParameter(q, gl.QUERY_RESULT) / 1e6; });
                  qs.forEach(function (q) { gl.deleteQuery(q); });
                  res({ ms: ms });
                })(); }); }; })|})
       [| f app.gl; f (Js.wrap_callback (fun () -> render app)) |]);
  set "errors"
    (f
       (Js.wrap_callback (fun () ->
            (* Not checked as the map is drawn: check now. *)
            Gl.check app.gl "drawing";
            js_list (Gl.errors ()))));
  set "tunnels"
    (f
       (Js.wrap_callback (fun () ->
            match app.scene with
            | Chunked (r, _) ->
                Js.string
                  (Tunnel_layer.debug_summary (Chunk_renderer.tunnels r))
            | Pack _ -> Js.string "")));
  set "frameToScreen"
    (f
       (Js.wrap_callback (fun x y ->
            let sx, sy =
              Camera.to_screen app.cam (Js.to_float x, Js.to_float y)
            in
            Js.array [| Js.float sx; Js.float sy |])));
  set "screenToFrame"
    (f
       (Js.wrap_callback (fun x y ->
            let fx, fy =
              Camera.of_screen app.cam (Js.to_float x, Js.to_float y)
            in
            Js.array [| Js.float fx; Js.float fy |])));
  set "pixels" (f (Js.wrap_callback (fun points -> pixels app points)));
  set "gl" (Js.Unsafe.inject app.gl);
  set "readCanvas" (f (Js.wrap_callback (fun () -> read_canvas app)));
  install_route_hook app;
  set "zeroCopy" zero_copy;
  set "classes"
    (f
       (js_list
          (Array.to_list
             (match app.scene with
             | Pack (_, p) -> p.classes
             | Chunked (_, l) -> (Chunk_loader.manifest l).classes))));
  set "ready" (f Js._true)

(* ---- Start ---- *)

let decode_param raw =
  let plus = String.map (function '+' -> ' ' | c -> c) raw in
  try Js.to_string (Js.decodeURIComponent (Js.string plus)) with _ -> raw

let params name =
  let search = Js.to_string window##.location##.search in
  let search =
    if String.length search > 0 then
      String.sub search 1 (String.length search - 1)
    else ""
  in
  List.filter_map
    (fun kv ->
      match String.index_opt kv '=' with
      | Some i when String.equal (String.sub kv 0 i) name ->
          Some (decode_param (String.sub kv (i + 1) (String.length kv - i - 1)))
      | _ -> None)
    (String.split_on_char '&' search)

let param name = List.nth_opt (params name) 0

(* What a page opened again by itself or by a notice ({!Notice.reload}) keeps of the one
   before, in the tab's storage: the exact view, the points of the route and its profile
   (the address has the view it was opened with, or a rounded one). Read once, at most a
   minute after. *)
type resumed = {
  r_newest : bool;  (** For a newer version, not for lack of a network. *)
  r_kept : string option;
      (** That version, when the page opened itself again for it at once. *)
  r_view : string;
  r_route : string option;
  r_profile : string option;
  r_following : bool;  (** The location was followed. *)
}

let resume_key = "osm-ng:resume"

(* Whether the user has touched the page since it was opened: before, it may be opened
   again by itself for a newer map; after, a notice offers it. *)
let interacted = ref false

let watch_interaction () =
  List.iter
    (fun name ->
      ignore
        (Dom_html.addEventListener window (Dom_html.Event.make name)
           (Dom_html.handler (fun _ ->
                interacted := true;
                Js._true))
           Js._true))
    [ "pointerdown"; "touchstart"; "wheel"; "keydown" ]

let resumed =
  let raw : Js.Unsafe.any =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         "(function(k){ try { var v = sessionStorage.getItem(k); \
          sessionStorage.removeItem(k); return v; } catch(e){ return null; } \
          })")
      [| Js.Unsafe.inject (Js.string resume_key) |]
  in
  if Js.Unsafe.equals raw Js.null then None
  else
    match String.split_on_char '|' (Js.to_string (Js.Unsafe.coerce raw)) with
    | time :: newest :: view :: route :: profile :: rest
      when Option.fold ~none:false
             ~some:(fun t ->
               Js.to_float (new%js Js.date_now)##getTime -. t <. 60_000.)
             (float_of_string_opt time) ->
        let some s = if String.equal s "" then None else Some s in
        Some
          {
            r_newest = String.equal newest "1";
            r_view = view;
            r_route = some route;
            r_profile = some profile;
            (* Not given by the versions before December 24, 2026. *)
            r_following = (match rest with "1" :: _ -> true | _ -> false);
            r_kept = (match rest with _ :: id :: _ -> some id | _ -> None);
          }
    | _ -> None

let start_view () =
  match resumed with Some r -> Some r.r_view | None -> param "view"

let start_route () =
  match resumed with Some r -> r.r_route | None -> param "route"

let start_profile () =
  match resumed with
  | Some { r_profile = Some p; _ } -> Some p
  | _ -> param "profile"

let dpr_param () =
  match Option.bind (param "dpr") float_of_string_opt with
  | Some d when Float.is_finite d -> Some (Float.max 0.25 d)
  | _ -> None

(* inertia=0: none; flingdecay=MS, pinchdecay=MS, wheelease=MS (0: no easing): the
   time constants of flings and the wheel's ease, to try others without a rebuild. *)
let inertia_config () : Inertia.config =
  let ms name default =
    match Option.bind (param name) float_of_string_opt with
    | Some v when Float.is_finite v && v >=. 0. -> v
    | _ -> default
  in
  let d = Inertia.default in
  {
    enabled = (match param "inertia" with Some "0" -> false | _ -> true);
    pan_tau = ms "flingdecay" d.pan_tau;
    pinch_tau = ms "pinchdecay" d.pinch_tau;
    ease_ms = ms "wheelease" d.ease_ms;
  }

(* ---- Persistence: localStorage + debounced #view=lon,lat,zoom hash ---- *)

let storage_key url = "osm-ng:view:" ^ url

(* lon,lat,zoom, and the bearing (degrees) unless north is up. *)
let parse_view s =
  let view lon lat zoom bearing =
    match
      ( float_of_string_opt lon,
        float_of_string_opt lat,
        float_of_string_opt zoom,
        float_of_string_opt bearing )
    with
    | Some lon, Some lat, Some zoom, Some bearing
      when Float.is_finite lon && Float.is_finite lat && Float.is_finite zoom
           && Float.is_finite bearing ->
        Some (lon, lat, zoom, bearing)
    | _ -> None
  in
  match String.split_on_char ',' s with
  | [ lon; lat; zoom ] -> view lon lat zoom "0"
  | [ lon; lat; zoom; bearing ] -> view lon lat zoom bearing
  | _ -> None

let bearing_suffix (cam : Camera.t) =
  if cam.bearing =. 0. then "" else Printf.sprintf ",%.1f" cam.bearing

let hash_param name =
  let h = Js.to_string window##.location##.hash in
  let h =
    if String.length h > 0 && Char.equal h.[0] '#' then
      String.sub h 1 (String.length h - 1)
    else h
  in
  let rec find = function
    | [] -> None
    | kv :: rest -> (
        match String.index_opt kv '=' with
        | Some i when String.equal (String.sub kv 0 i) name ->
            Some (String.sub kv (i + 1) (String.length kv - i - 1))
        | _ -> find rest)
  in
  find (String.split_on_char '&' h)

let hash_view () = Option.bind (hash_param "view") parse_view

(* The title of a card for a place without a name. *)
let dropped_pin = Tr.s "Dropped pin"

(* pin=lon,lat and name=NAME: the place of a shared link. *)
let open_hash_pin app =
  match
    Option.map
      (fun s -> List.map float_of_string_opt (String.split_on_char ',' s))
      (hash_param "pin")
  with
  | Some [ Some lon; Some lat ] when Float.is_finite lon && Float.is_finite lat
    ->
      let name =
        match hash_param "name" with
        | None -> ""
        | Some s ->
            Js.to_string
              (Js.Unsafe.fun_call
                 (Js.Unsafe.js_expr
                    "(function(s){ try { return \
                     decodeURIComponent(s).trim().slice(0, 200); } catch(e){ \
                     return ''; } })")
                 [| Js.Unsafe.inject (Js.string s) |])
      in
      app.open_place ~cat:(Tr.s "Shared place")
        {
          name = (if String.equal name "" then dropped_pin else name);
          lon;
          lat;
        }
  | _ -> ()

let load_saved_state url =
  let raw : Js.Unsafe.any =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         "(function(k){ try { return localStorage.getItem(k); } catch(e){ \
          return null; } })")
      [| Js.Unsafe.inject (Js.string (storage_key url)) |]
  in
  if Js.Unsafe.equals raw Js.null then None
  else
    match String.split_on_char ',' (Js.to_string (Js.Unsafe.coerce raw)) with
    | lon :: lat :: zoom :: th :: bearing -> (
        match
          parse_view (String.concat "," (lon :: lat :: zoom :: bearing))
        with
        | Some view ->
            let th_opt =
              if String.equal (String.lowercase_ascii th) "auto" then Some `Auto
              else Option.map (fun t -> `Fixed t) (Map_theme.of_string th)
            in
            Some (view, th_opt)
        | _ -> None)
    | _ -> None

let persists () =
  (not (Option.equal String.equal (param "hud") (Some "0")))
  && Option.is_none (param "bench")

(* The display choices (Layers menu), for every map: key=value, separated by ';'. *)
let display_key = "osm-ng:display"

let load_display () =
  let raw : Js.Unsafe.any =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         "(function(k){ try { return localStorage.getItem(k); } catch(e){ \
          return null; } })")
      [| Js.Unsafe.inject (Js.string display_key) |]
  in
  if Js.Unsafe.equals raw Js.null then []
  else
    String.split_on_char ';' (Js.to_string (Js.Unsafe.coerce raw))
    |> List.filter_map (fun kv ->
        match String.split_on_char '=' kv with
        | [ k; v ] -> Some (k, v)
        | _ -> None)

let save_display app =
  let route name = function
    | None -> []
    | Some b -> [ (name ^ if b then "=1" else "=0") ]
  in
  let v =
    String.concat ";"
      (route "cycleroutes" app.routes.cycling
      @ route "hikingroutes" app.routes.hiking
      @ (match app.transit with
        | Some t when Transit_layer.visible t -> [ "metro=1" ]
        | _ -> [])
      @ (if app.text_scale =. 1. then []
         else [ Printf.sprintf "textscale=%g" app.text_scale ])
      @ (match app.scene with
        | Chunked (r, _)
          when Chunk_renderer.can_tall r && not (Chunk_renderer.tall r) ->
            [ "tall=0" ]
        | _ -> [])
      @ if app.relief_enabled then [] else [ "relief=0" ])
  in
  if persists () then
    ignore
      (Js.Unsafe.fun_call
         (Js.Unsafe.js_expr
            "(function(k,v){ try { localStorage.setItem(k,v); } catch(e){} })")
         [|
           Js.Unsafe.inject (Js.string display_key);
           Js.Unsafe.inject (Js.string v);
         |])

let text_sizes =
  [
    (Tr.s "Small", 0.85);
    (Tr.s "Normal", 1.);
    (Tr.s "Large", 1.3);
    (Tr.s "Largest", 1.6);
  ]

let make_saver ~enabled app =
  if not enabled then fun () -> ()
  else
    let timer : Dom_html.timeout_id option ref = ref None in
    let commit () =
      timer := None;
      let f = app.frame in
      let lon = Mercator.lon_of_x (app.cam.cx +. f.origin_x)
      and lat = Mercator.lat_of_y (app.cam.cy +. f.origin_y)
      and zoom = app.cam.zoom in
      if Float.is_finite lon && Float.is_finite lat && Float.is_finite zoom then begin
        let v =
          Printf.sprintf "%.5f,%.5f,%.2f,%s%s" lon lat zoom
            (if app.theme_auto then "auto" else Map_theme.to_string app.theme)
            (bearing_suffix app.cam)
        in
        ignore
          (Js.Unsafe.fun_call
             (Js.Unsafe.js_expr
                "(function(k,v){ try { localStorage.setItem(k,v); } catch(e){} \
                 })")
             [|
               Js.Unsafe.inject (Js.string (storage_key app.info_url));
               Js.Unsafe.inject (Js.string v);
             |]);
        let hash =
          Printf.sprintf "#view=%.5f,%.5f,%.2f%s" lon lat zoom
            (bearing_suffix app.cam)
        in
        Back.replace_hash hash
      end
    in
    fun () ->
      Option.iter (fun id -> Dom_html.window##clearTimeout id) !timer;
      timer :=
        Some
          (Dom_html.window##setTimeout
             (Js.wrap_callback commit) (Js.float 450.))

(* ---- Scale bar and attribution ---- *)

let scale_steps =
  [|
    1.;
    2.;
    5.;
    10.;
    20.;
    50.;
    100.;
    200.;
    500.;
    1_000.;
    2_000.;
    5_000.;
    10_000.;
    20_000.;
    50_000.;
    100_000.;
    200_000.;
    500_000.;
    1_000_000.;
    2_000_000.;
    5_000_000.;
  |]

let install_meta app =
  let meta = Dom_html.createDiv document in
  meta##.id := Js.string "map-meta";
  let scale = Dom_html.createDiv document in
  scale##.id := Js.string "scale-bar";
  let label = Dom_html.createDiv document in
  label##.id := Js.string "scale-label";
  let line = Dom_html.createDiv document in
  line##.id := Js.string "scale-line";
  Dom.appendChild scale label;
  Dom.appendChild scale line;
  let attr = Dom_html.createA document in
  attr##.id := Js.string "attribution";
  attr##.href := Js.string "https://www.openstreetmap.org/copyright";
  attr##.target := Js.string "_blank";
  attr##setAttribute (Js.string "rel") (Js.string "noopener");
  attr##.textContent := Js.some (Js.string "© OpenStreetMap");
  Dom.appendChild meta scale;
  Dom.appendChild meta attr;
  Dom.appendChild document##.body meta;
  (* As OpenStreetMap's attribution guidelines allow, since the menu has the credits:
     gone 5 s after the map is shown or once it is touched. *)
  let hide () = attr##.className := Js.string "gone" in
  List.iter
    (fun (typ : Dom_html.event Js.t Dom_html.Event.typ) ->
      ignore
        (Dom_html.addEventListener app.canvas typ
           (Dom_html.handler (fun _ ->
                hide ();
                Js._true))
           Js._false))
    [ Dom_html.Event.make "pointerdown"; Dom_html.Event.make "wheel" ];
  app.map_shown <-
    (fun () ->
      ignore (window##setTimeout (Js.wrap_callback hide) (Js.float 5000.)));
  let last_px = ref (-1) and last_lbl = ref "" in
  fun () ->
    let lat = Mercator.lat_of_y (app.cam.cy +. app.frame.origin_y) in
    let px_per_m =
      Mercator.units_per_metre lat *. Camera.pixels_per_unit app.cam
    in
    if Float.is_finite px_per_m && px_per_m >. 0. then begin
      let max_px = 115. in
      let best = ref scale_steps.(0) in
      for i = 0 to Array.length scale_steps - 1 do
        if scale_steps.(i) *. px_per_m <=. max_px then best := scale_steps.(i)
      done;
      let m = !best in
      let px = max 24 (int_of_float (Float.round (m *. px_per_m))) in
      let txt =
        if m >=. 1000. then Printf.sprintf "%.0f km" (m /. 1000.)
        else Printf.sprintf "%.0f m" m
      in
      if px <> !last_px then begin
        last_px := px;
        line##.style##.width := Js.string (Printf.sprintf "%dpx" px)
      end;
      if not (String.equal txt !last_lbl) then begin
        last_lbl := txt;
        label##.textContent := Js.some (Js.string txt)
      end
    end

(* ---- Tap-to-inspect feature card ---- *)

let pin =
  Marks.image ~left:(-18.) ~top:(-41.) ~right:18. ~bottom:8. (fun c ~dpr ->
      c##translate (Js.float (-13.)) (Js.float (-35.));
      let path =
        Marks.path
          "M13 35C13 35 24.5 20.5 24.5 12.8A11.5 11.5 0 0 0 1.5 12.8C1.5 20.5 \
           13 35 13 35Z"
      in
      c##.fillStyle := Js.string "#d93025";
      c##.strokeStyle := Js.string "#fff";
      c##.lineWidth := Js.float 1.5;
      Marks.shadow c ~dpr ~dy:1. ~sigma:2. 0.4;
      Marks.stroke c path;
      Marks.shadow c ~dpr ~dy:0. ~sigma:0. 0.;
      Marks.fill c path;
      Marks.stroke c path;
      c##.fillStyle := Js.string "#fff";
      Marks.fill c
        (Marks.path "M8.8 12.8a4.2 4.2 0 1 0 8.4 0a4.2 4.2 0 1 0 -8.4 0"))

let pretty_style s =
  let strip p s =
    if String.starts_with ~prefix:p s then
      String.sub s (String.length p) (String.length s - String.length p)
    else s
  in
  let s =
    s |> strip "poi_" |> strip "road_" |> strip "place_" |> strip "admin_"
  in
  Tr.s (String.map (function '_' -> ' ' | c -> c) s)

let install_inspect app ~toast =
  let sheet = Dom_html.createDiv document in
  sheet##.id := Js.string "inspect-sheet";
  let head = Dom_html.createDiv document in
  head##.className := Js.string "inspect-head";
  let titles = Dom_html.createDiv document in
  let title_el = Dom_html.createDiv document in
  title_el##.className := Js.string "inspect-title";
  let cat_el = Dom_html.createDiv document in
  cat_el##.className := Js.string "inspect-cat";
  Dom.appendChild titles title_el;
  Dom.appendChild titles cat_el;
  let close_btn = Dom_html.createButton document in
  close_btn##.className := Js.string "inspect-close";
  close_btn##.textContent := Js.some (Js.string "×");
  close_btn##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Close"));
  Dom.appendChild head titles;
  Dom.appendChild head close_btn;
  let coords_el = Dom_html.createDiv document in
  coords_el##.className := Js.string "inspect-coords";
  let actions = Dom_html.createDiv document in
  actions##.className := Js.string "inspect-actions";
  let copy_btn = Dom_html.createButton document in
  copy_btn##.textContent := Js.some (Js.string (Tr.s "Copy coords"));
  Dom.appendChild actions copy_btn;
  let share_btn = Dom_html.createButton document in
  share_btn##.textContent := Js.some (Js.string (Tr.s "Share"));
  Dom.appendChild actions share_btn;
  let fav_btn = Dom_html.createButton document in
  fav_btn##.id := Js.string "btn-favourite";
  Dom.appendChild actions fav_btn;
  let route_to_btn = Dom_html.createButton document in
  route_to_btn##.className := Js.string "primary";
  route_to_btn##.textContent := Js.some (Js.string (Tr.s "Directions"));
  Dom.appendChild actions route_to_btn;
  let route_from_btn = Dom_html.createButton document in
  route_from_btn##.textContent := Js.some (Js.string (Tr.s "From here"));
  Dom.appendChild actions route_from_btn;
  let route_add_btn = Dom_html.createButton document in
  route_add_btn##.textContent := Js.some (Js.string (Tr.s "Add stop"));
  Dom.appendChild actions route_add_btn;
  route_add_btn##.onclick :=
    Dom_html.handler (fun _ ->
        app.add_inspected_stop ();
        Js._false);
  let routes_el = Dom_html.createUl document in
  routes_el##.className := Js.string "inspect-routes";
  Dom.appendChild sheet head;
  Dom.appendChild sheet routes_el;
  Dom.appendChild sheet coords_el;
  Dom.appendChild sheet actions;
  Dom.appendChild document##.body sheet;
  let current : (string * float * float * float * float) option ref =
    ref None
  in
  let put_pin () =
    Option.iter
      (fun (_, _, _, fx, fy) ->
        let x, y = Camera.to_screen app.cam (fx, fy) in
        Marks.put app.marks pin ~x ~y ())
      !current
  in
  app.put_pin <- put_pin;
  let close () =
    current := None;
    Back.set "place" false ignore;
    Marks.changed app.marks;
    sheet##.className := Js.string ""
  in
  share_btn##.onclick :=
    Dom_html.handler (fun _ ->
        (match !current with
        | None -> ()
        | Some (title, lon, lat, _, _) ->
            let hash =
              Printf.sprintf "#view=%.5f,%.5f,%.2f%s&pin=%.5f,%.5f%s" lon lat
                app.cam.zoom (bearing_suffix app.cam) lon lat
                (if String.equal title dropped_pin then ""
                 else
                   "&name="
                   ^ Js.to_string (Js.encodeURIComponent (Js.string title)))
            in
            (* The system's share sheet on a phone, else the link copied. *)
            ignore
              (Js.Unsafe.fun_call
                 (Js.Unsafe.js_expr
                    {|(function (hash, title, toast, copied, failed) {
                        var url = location.origin + location.pathname + location.search + hash;
                        function copy() {
                          if (!navigator.clipboard) { toast(failed); return; }
                          navigator.clipboard.writeText(url).then(
                            function () { toast(copied); },
                            function () { toast(failed); });
                        }
                        if (navigator.share && matchMedia('(pointer: coarse)').matches)
                          navigator.share({ title: title, url: url }).catch(function (e) {
                            if (e.name !== 'AbortError') copy();
                          });
                        else copy();
                      })|})
                 [|
                   Js.Unsafe.inject (Js.string hash);
                   Js.Unsafe.inject (Js.string title);
                   Js.Unsafe.inject
                     (Js.wrap_callback (fun s -> toast (Js.to_string s)));
                   Js.Unsafe.inject (Js.string (Tr.s "Link copied"));
                   Js.Unsafe.inject (Js.string (Tr.s "Cannot copy the link"));
                 |]));
        Js._false);
  (* The card follows the list: its name and button. *)
  let sync_favourite () =
    match !current with
    | None -> ()
    | Some (_, lon, lat, fx, fy) ->
        let saved = Favourites.find app.favourites ~lon ~lat in
        Option.iter
          (fun (p : Favourites.place) ->
            current := Some (p.name, lon, lat, fx, fy);
            title_el##.textContent := Js.some (Js.string p.name))
          saved;
        let on = Option.is_some saved in
        fav_btn##.textContent :=
          Js.some (Js.string (if on then Tr.s "★ Saved" else Tr.s "☆ Save"));
        fav_btn##setAttribute (Js.string "aria-pressed")
          (Js.string (if on then "true" else "false"))
  in
  fav_btn##.onclick :=
    Dom_html.handler (fun _ ->
        (match !current with
        | None -> ()
        | Some (title, lon, lat, _, _) -> (
            let refused = Tr.s "The browser refused to store the place" in
            match Favourites.find app.favourites ~lon ~lat with
            | Some _ ->
                toast
                  (if Favourites.remove app.favourites ~lon ~lat then
                     Tr.s "Removed from favourites"
                   else refused)
            | None ->
                let name =
                  if not (String.equal title dropped_pin) then Some title
                  else
                    Js.Opt.to_option
                      (Dom_html.window##prompt
                         (Js.string (Tr.s "Name of the place"))
                         (Js.string ""))
                    |> Option.map (fun s ->
                        let s = String.trim (Js.to_string s) in
                        if String.equal s "" then
                          Printf.sprintf "%.5f, %.5f" lat lon
                        else s)
                in
                Option.iter
                  (fun name ->
                    toast
                      (if Favourites.save app.favourites { name; lon; lat } then
                         Tr.s "Saved to favourites"
                       else refused))
                  name));
        Js._false);
  app.favourites_changed <- sync_favourite;
  close_btn##.onclick :=
    Dom_html.handler (fun _ ->
        close ();
        Js._false);
  copy_btn##.onclick :=
    Dom_html.handler (fun _ ->
        (match !current with
        | Some (_, lon, lat, _, _) ->
            let txt = Printf.sprintf "%.5f, %.5f" lat lon in
            ignore
              (Js.Unsafe.fun_call
                 (Js.Unsafe.js_expr
                    "(function(s){ try { if (navigator.clipboard) \
                     navigator.clipboard.writeText(s); } catch(e){} })")
                 [| Js.Unsafe.inject (Js.string txt) |]);
            toast (Tr.s "Coordinates copied")
        | None -> ());
        Js._false);
  route_to_btn##.onclick :=
    Dom_html.handler (fun _ ->
        (match (!current, app.route) with
        | Some (label, _, _, fx, fy), Some _ ->
            close ();
            app.route_open_with ~slot:1 ~label fx fy
        | _ -> ());
        Js._false);
  app.add_inspected_stop <-
    (fun () ->
      Option.iter
        (fun (label, _, _, fx, fy) ->
          close ();
          let label =
            if String.equal label dropped_pin then None else Some label
          in
          app.route_add_stop ?label fx fy)
        !current);
  route_from_btn##.onclick :=
    Dom_html.handler (fun _ ->
        (match (!current, app.route) with
        | Some (label, _, _, fx, fy), Some _ ->
            close ();
            app.route_open_with ~slot:0 ~label fx fy
        | _ -> ());
        Js._false);
  ignore
    (Dom_html.addEventListener document Dom_html.Event.keydown
       (Dom_html.handler (fun e ->
            if Option.is_some !current && e##.keyCode = 27 then close ();
            Js._true))
       Js._false);
  let format_coords_elev lat lon fx fy =
    let base = Printf.sprintf "%.5f, %.5f" lat lon in
    match app.relief with
    | None -> base
    | Some rel -> (
        match Relief.elevation_at rel app.frame ~fx ~fy with
        | Some h when Float.is_finite h ->
            Printf.sprintf "%s · %.0f m" base (Float.round h)
        | _ -> base)
  in
  let sync_route_buttons () =
    let rdisp = if Option.is_some app.route then "" else "none" in
    route_to_btn##.style##.display := Js.string rdisp;
    route_from_btn##.style##.display := Js.string rdisp;
    route_add_btn##.style##.display
    := Js.string
         (match app.route with
         | Some r when Route_ui.can_add_stop r -> ""
         | _ -> "none")
  in
  (* [others]: the other routes along the same path. *)
  let open_inspect ?(others = []) ~title ~cat ~fx ~fy () =
    let lon = Mercator.lon_of_x (fx +. app.frame.origin_x)
    and lat = Mercator.lat_of_y (fy +. app.frame.origin_y) in
    current := Some (title, lon, lat, fx, fy);
    title_el##.textContent := Js.some (Js.string title);
    cat_el##.textContent := Js.some (Js.string cat);
    routes_el##.textContent := Js.null;
    List.iter
      (fun name ->
        let li = Dom_html.createLi document in
        li##.textContent := Js.some (Js.string name);
        Dom.appendChild routes_el li)
      others;
    routes_el##.style##.display
    := Js.string (if List.is_empty others then "none" else "");
    coords_el##.textContent :=
      Js.some (Js.string (format_coords_elev lat lon fx fy));
    sync_route_buttons ();
    sheet##.className := Js.string "open";
    app.shrink_panels ();
    Back.set "place" true (fun () -> app.close_inspect ());
    sync_favourite ();
    Marks.changed app.marks
  in
  let open_place ~cat (p : Favourites.place) =
    open_inspect ~title:p.name ~cat
      ~fx:(Mercator.x_of_lon p.lon -. app.frame.origin_x)
      ~fy:(Mercator.y_of_lat (clamp_lat p.lat) -. app.frame.origin_y)
      ()
  in
  (* The route of the sign tapped, then the others along the path. *)
  let open_route kind (pk : Label_layer.picked) =
    let kind = match kind with `Hiking -> "hiking" | `Cycling -> "cycle" in
    let mine = Option.value (List.nth_opt pk.routes pk.sign) ~default:[] in
    let named (r : Route_sign.route) = not (String.equal r.name "") in
    let route =
      match List.find_opt named mine with
      | Some _ as r -> r
      | None -> List.nth_opt mine 0
    in
    let cat =
      Tr.s
      @@
      match route with
      | None -> kind ^ " route"
      | Some r ->
          (match r.network with
            | International -> "international "
            | National -> "national "
            | Regional -> "regional "
            | Local -> "local ")
          ^ kind ^ " route"
    in
    let title =
      match route with
      | Some r when named r -> r.name
      | _ -> Tr.s "Unnamed route"
    in
    let others =
      List.fold_left
        (fun acc (r : Route_sign.route) ->
          if named r && not (List.exists (String.equal r.name) (title :: acc))
          then r.name :: acc
          else acc)
        []
        (mine @ List.concat pk.routes)
      |> List.rev
    in
    open_inspect ~others ~title ~cat ~fx:pk.x ~fy:pk.y ()
  in
  app.open_place <- open_place;
  let refresh () =
    match !current with
    | Some (_, lon, lat, fx, fy) ->
        sync_route_buttons ();
        coords_el##.textContent :=
          Js.some (Js.string (format_coords_elev lat lon fx fy))
    | None -> ()
  in
  let inspect p =
    let track = Option.bind app.track (fun t -> Track.pick t p) in
    let line () =
      match (track, app.track) with
      | Some (`Track tr), Some t ->
          Track.show t tr;
          true
      | _ -> false
    in
    match (Favourites.pick app.favourites p, app.labels) with
    | None, _ when match track with Some (`Waypoint _) -> true | _ -> false -> (
        match track with
        | Some (`Waypoint (name, lon, lat)) ->
            open_place ~cat:(Tr.s "Waypoint") { name; lon; lat };
            true
        | _ -> false)
    | Some place, _ ->
        open_place ~cat:(Tr.s "Favourite") place;
        true
    | None, None -> line ()
    | None, Some ll -> (
        match Label_layer.pick ll app.cam p with
        | None -> line ()
        | Some pk ->
            (match Route_sign.kind pk.style with
            | Some kind -> open_route kind pk
            | None ->
                let title_text =
                  String.map (function '\n' -> ' ' | c -> c) pk.text
                in
                open_inspect ~title:title_text ~cat:(pretty_style pk.style)
                  ~fx:pk.x ~fy:pk.y ());
            true)
  in
  let inspect_point p =
    let fx, fy = Camera.of_screen app.cam p in
    open_inspect ~title:dropped_pin ~cat:(Tr.s "Location") ~fx ~fy ()
  in
  (inspect, inspect_point, refresh, close)

let make_toast () =
  let el = Dom_html.createDiv document in
  el##.id := Js.string "map-toast";
  Dom.appendChild document##.body el;
  let timer : Dom_html.timeout_id option ref = ref None in
  fun msg ->
    Option.iter (fun id -> Dom_html.window##clearTimeout id) !timer;
    el##.textContent := Js.some (Js.string msg);
    el##.className := Js.string "visible";
    timer :=
      Some
        (Dom_html.window##setTimeout
           (Js.wrap_callback (fun () -> el##.className := Js.string ""))
           (Js.float 3000.))

let svg_expand =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><polyline points="15 3 21 3 21 9"/><polyline points="9 21 3 21 3 15"/><line x1="21" y1="3" x2="14" y2="10"/><line x1="3" y1="21" x2="10" y2="14"/></svg>|}

let svg_compress =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><polyline points="4 14 10 14 10 20"/><polyline points="20 10 14 10 14 4"/><line x1="14" y1="10" x2="21" y2="3"/><line x1="3" y1="21" x2="10" y2="14"/></svg>|}

let svg_layers =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><polygon points="12 2 2 7 12 12 22 7 12 2"/><polyline points="2 12 12 17 22 12"/><polyline points="2 17 12 22 22 17"/></svg>|}

let svg_compass =
  {|<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.5 16 12H8z" fill="#d9381e"/><path d="M12 21.5 8 12h8z" fill="currentColor" opacity=".55"/></svg>|}

let svg_locate =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="12" cy="12" r="7"/><circle cx="12" cy="12" r="2.2" fill="currentColor" stroke="none"/><line x1="12" y1="2" x2="12" y2="5"/><line x1="12" y1="19" x2="12" y2="22"/><line x1="2" y1="12" x2="5" y2="12"/><line x1="19" y1="12" x2="22" y2="12"/></svg>|}

let svg_star =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M12 2.5l2.9 6.1 6.7.9-4.9 4.6 1.2 6.7-5.9-3.2-5.9 3.2 1.2-6.7-4.9-4.6 6.7-.9z"/></svg>|}

let svg_reload =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M20 12a8 8 0 1 1-2.6-5.9L20 8.5"/><path d="M20 3.5v5h-5"/></svg>|}

let svg_gpx =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="5.5" cy="18.5" r="2.5"/><circle cx="18.5" cy="5.5" r="2.5"/><path d="M8 18.5h7.5a3.25 3.25 0 0 0 0-6.5h-7a3.25 3.25 0 0 1 0-6.5H16"/></svg>|}

let svg_settings =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M4 7h9M19 7h1M4 17h1M11 17h9"/><circle cx="16" cy="7" r="2.5"/><circle cx="8" cy="17" r="2.5"/></svg>|}

let svg_info =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><circle cx="12" cy="12" r="9"/><path d="M12 11v5.5M12 7.5v.01"/></svg>|}

let svg_offline =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="7 10 12 15 17 10"/><line x1="12" y1="15" x2="12" y2="3"/></svg>|}

let make_toggle parent ~id ~label ~initial ~on_toggle =
  let btn = Dom_html.createButton document in
  btn##.id := Js.string id;
  let lbl = Dom_html.createSpan document in
  lbl##.textContent := Js.some (Js.string label);
  let pill = Dom_html.createSpan document in
  pill##.className := Js.string "toggle-pill";
  Dom.appendChild btn lbl;
  Dom.appendChild btn pill;
  let state = ref initial in
  let sync () =
    btn##.className :=
      Js.string (if !state then "toggle-btn active" else "toggle-btn");
    btn##setAttribute (Js.string "aria-pressed")
      (Js.string (if !state then "true" else "false"))
  in
  sync ();
  btn##.onclick :=
    Dom_html.handler (fun _ ->
        state := not !state;
        sync ();
        on_toggle !state;
        Js._false);
  Dom.appendChild parent btn;
  fun on ->
    state := on;
    sync ()

let section parent cls text =
  let d = Dom_html.createDiv document in
  d##.className := Js.string cls;
  d##.textContent := Js.some (Js.string text);
  Dom.appendChild parent d

let install_settings app =
  let drawer =
    Drawer.create ~id:"settings-drawer" ~title:(Tr.s "Settings") ()
  in
  let body = Drawer.body drawer in
  Option.iter
    (fun ll ->
      section body "drawer-section" (Tr.s "Text size on the map");
      let row = Dom_html.createDiv document in
      row##.id := Js.string "text-sizes";
      let buttons =
        List.map
          (fun (label, k) ->
            let b = Dom_html.createButton document in
            b##.textContent := Js.some (Js.string label);
            Dom.appendChild row b;
            (b, k))
          text_sizes
      in
      let sync () =
        List.iter
          (fun (b, k) ->
            let on = Float.abs (app.text_scale -. k) <. 0.01 in
            b##.className := Js.string (if on then "active" else "");
            b##setAttribute (Js.string "aria-pressed")
              (Js.string (if on then "true" else "false")))
          buttons
      in
      List.iter
        (fun (b, k) ->
          b##.onclick :=
            Dom_html.handler (fun _ ->
                app.text_scale <- k;
                Label_layer.set_text_scale ll k;
                sync ();
                save_display app;
                request app;
                Js._false))
        buttons;
      sync ();
      Dom.appendChild body row)
    app.labels;
  section body "drawer-section" (Tr.s "For developers");
  let _set : bool -> unit =
    make_toggle body ~id:"toggle-hud" ~label:(Tr.s "Debug display")
      ~initial:(not app.hud_hidden) ~on_toggle:(fun on ->
        app.hud_hidden <- not on;
        Hud.set_visible app.hud on;
        if on then begin
          app.last_hud_ms <- neg_infinity;
          request app
        end)
  in
  drawer

let install_credits () =
  let drawer = Drawer.create ~id:"credits-drawer" ~title:(Tr.s "Credits") () in
  let body = Drawer.body drawer in
  List.iter
    (fun (title, text, label, url) ->
      section body "drawer-section" title;
      section body "credit-text" text;
      let a = Dom_html.createA document in
      a##.className := Js.string "credit-link";
      a##.href := Js.string url;
      a##.target := Js.string "_blank";
      a##setAttribute (Js.string "rel") (Js.string "noopener");
      a##.textContent := Js.some (Js.string label);
      Dom.appendChild body a)
    [
      ( Tr.s "Map",
        Tr.s "© OpenStreetMap contributors, under the Open Database License.",
        "openstreetmap.org/copyright",
        "https://www.openstreetmap.org/copyright" );
      ( Tr.s "Terrain",
        Tr.s
          "Relief, contour lines and heights from Mapterhorn, built from open \
           elevation data.",
        Tr.s "Mapterhorn and its sources",
        "https://mapterhorn.com/attribution/" );
    ];
  drawer

(* How long a page runs with a newer build waiting before a notice says so. *)
let app_notice_ms = 3. *. 86_400_000.

let install_menu app =
  let menu = Menu.create () in
  let item id icon label f = Menu.item menu ~id ~icon ~label f in
  (* Once the notice is dismissed. *)
  let update =
    item "btn-update" svg_reload (Tr.s "Reload to update") Notice.reload
  in
  update##.style##.display := Js.string "none";
  app.update_ready <-
    (fun message ->
      Notice.show message ~on_dismiss:(fun () ->
          update##.style##.display := Js.string ""));
  (* The next page opened has the new build anyway: only the menu tells, but for a page
     left open for days. *)
  let since = ref None in
  app.app_updated <-
    (fun () ->
      update##.style##.display := Js.string "";
      let t = Js.to_float (new%js Js.date_now)##getTime in
      match !since with
      | None -> since := Some t
      | Some t0 when t -. t0 >. app_notice_ms ->
          since := Some t;
          Notice.show (Tr.s "New version of the app")
      | Some _ -> ());
  let drawer id icon label d =
    ignore
      (item id icon label (fun () -> Drawer.show d)
        : Dom_html.buttonElement Js.t)
  in
  Option.iter
    (fun t ->
      ignore
        (item "btn-gpx" svg_gpx (Tr.s "GPX traces") (fun () ->
             Track.open_list t)
          : Dom_html.buttonElement Js.t))
    app.track;
  ignore
    (item "btn-favourites" svg_star (Tr.s "Favourite places") (fun () ->
         Favourites.toggle_drawer app.favourites)
      : Dom_html.buttonElement Js.t);
  (* Shown when the offline store is there. *)
  let offline =
    item "btn-offline" svg_offline (Tr.s "Offline maps") (fun () ->
        app.toggle_offline ())
  in
  Menu.on_open menu (fun () -> Menu.set_note offline (app.offline_here ()));
  offline##.style##.display := Js.string "none";
  app.offline_btn <- Some offline;
  drawer "btn-settings" svg_settings (Tr.s "Settings") (install_settings app);
  drawer "btn-credits" svg_info (Tr.s "Credits") (install_credits ())

let install_controls app =
  let bar = Dom_html.createDiv document in
  bar##.id := Js.string "controls";
  (* Desktop zoom + / - pill (hidden on touch-only screens via CSS media query). *)
  let zoom_box = Dom_html.createDiv document in
  zoom_box##.id := Js.string "zoom-controls";
  let zoom_step dz =
    (* From the target of the step in progress, if any. *)
    Motion.finish app.motion;
    let target = Camera.clamp_zoom (app.cam.zoom +. dz) in
    Motion.move_to app.motion ~time:(now ()) ~duration_ms:220. ~cx:app.cam.cx
      ~cy:app.cam.cy ~zoom:target;
    app.schedule_save ();
    request_frame app
  in
  let turn_to bearing =
    let c = app.cam in
    if c.bearing <>. bearing then begin
      Motion.finish app.motion;
      Motion.move_to app.motion ~bearing ~time:(now ()) ~duration_ms:300.
        ~cx:c.cx ~cy:c.cy ~zoom:c.zoom;
      app.schedule_save ();
      request_frame app
    end
  in
  let turn_step d =
    Motion.finish app.motion;
    turn_to (app.cam.bearing +. d)
  in
  (* The compass, only on a map that is turned: it shows the north, and goes back to it. *)
  let compass = Dom_html.createButton document in
  compass##.id := Js.string "btn-compass";
  compass##.className := Js.string "map-btn";
  compass##.innerHTML := Js.string svg_compass;
  compass##.title :=
    Js.string
      (if
         Js.to_bool
           (Js.Unsafe.js_expr
              "Boolean(window.matchMedia && window.matchMedia('(hover: hover) \
               and (pointer: fine)').matches)")
       then Tr.s "Back to north (drag with the right button to turn the map)"
       else Tr.s "Back to north");
  compass##setAttribute (Js.string "aria-label")
    (Js.string (Tr.s "Back to north"));
  compass##.style##.display := Js.string "none";
  compass##.onclick :=
    Dom_html.handler (fun _ ->
        turn_to 0.;
        Js._false);
  Dom.appendChild bar compass;
  let shown_bearing = ref 0. in
  app.update_compass <-
    (fun () ->
      let b = app.cam.bearing in
      if b <>. !shown_bearing then begin
        shown_bearing := b;
        compass##.style##.display := Js.string (if b =. 0. then "none" else "");
        Js.Opt.iter
          (compass##querySelector (Js.string "svg"))
          (fun svg ->
            svg##setAttribute (Js.string "style")
              (Js.string (Printf.sprintf "transform:rotate(%.1fdeg)" (-.b))))
      end);
  (match app.scene with
  | Pack _ -> ()
  | Chunked _ when Option.is_none app.relief -> ()
  | Chunked _ ->
      let b = Dom_html.createButton document in
      b##.id := Js.string "btn-tilt";
      b##.className := Js.string "map-btn";
      b##.style##.fontWeight := Js.string "600";
      b##.style##.fontSize := Js.string "14px";
      b##.textContent := Js.some (Js.string "3D");
      b##.title := Js.string (Tr.s "3D view");
      b##setAttribute (Js.string "aria-label") (Js.string (Tr.s "3D view"));
      b##.onclick :=
        Dom_html.handler (fun _ ->
            app.pitch <- (if app.pitch >. 0. then 0. else 55.);
            request_frame app;
            Js._false);
      Dom.appendChild bar b;
      let shown = ref false in
      app.update_tilt <-
        (fun () ->
          let tilted = app.pitch >. 0. in
          if not (Bool.equal !shown tilted) then begin
            shown := tilted;
            b##.textContent :=
              Js.some (Js.string (if tilted then "2D" else "3D"))
          end));
  let zin = Dom_html.createButton document in
  zin##.id := Js.string "btn-zoom-in";
  zin##.textContent := Js.some (Js.string "+");
  zin##.title := Js.string (Tr.s "Zoom in");
  zin##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Zoom in"));
  zin##.onclick :=
    Dom_html.handler (fun _ ->
        zoom_step 1.;
        Js._false);
  let zout = Dom_html.createButton document in
  zout##.id := Js.string "btn-zoom-out";
  zout##.textContent := Js.some (Js.string "−");
  zout##.title := Js.string (Tr.s "Zoom out");
  zout##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Zoom out"));
  zout##.onclick :=
    Dom_html.handler (fun _ ->
        zoom_step (-1.);
        Js._false);
  Dom.appendChild zoom_box zin;
  Dom.appendChild zoom_box zout;
  Dom.appendChild bar zoom_box;
  (* Keyboard: arrows pan, + and - zoom, Shift and the arrows turn, N goes back to north
     (not while typing or in a menu). *)
  let pan_step dx dy =
    Motion.finish app.motion;
    Location.on_user_pan app.location;
    let s = Camera.pixels_per_unit app.cam in
    let dx, dy = Camera.unturn app.cam (dx /. s) (dy /. s) in
    Motion.move_to app.motion ~time:(now ()) ~duration_ms:150.
      ~cx:(app.cam.cx +. dx) ~cy:(app.cam.cy +. dy) ~zoom:app.cam.zoom;
    app.schedule_save ();
    request_frame app
  in
  ignore
    (Dom_html.addEventListener document Dom_html.Event.keydown
       (Dom_html.handler (fun e ->
            let elsewhere =
              Js.to_bool e##.ctrlKey
              || Js.to_bool e##.metaKey
              || Js.to_bool e##.altKey
              || Js.to_bool
                   (Js.Unsafe.fun_call
                      (Js.Unsafe.js_expr
                         "(function(e){ return Boolean(e.defaultPrevented || \
                          (e.target && e.target.closest && \
                          e.target.closest('input,select,textarea,#layers-popover,#offline-drawer,#fav-drawer,#route-panel,#track-panel,#place-search'))); \
                          })")
                      [| Js.Unsafe.inject e |])
            in
            let act f =
              f ();
              Js._false
            in
            if elsewhere then Js._true
            else
              match
                Js.to_string
                  (Js.Unsafe.get e (Js.string "key") : Js.js_string Js.t)
              with
              | "ArrowLeft" when Js.to_bool e##.shiftKey ->
                  act (fun () -> turn_step (-15.))
              | "ArrowRight" when Js.to_bool e##.shiftKey ->
                  act (fun () -> turn_step 15.)
              | "n" | "N" -> act (fun () -> turn_to 0.)
              | "ArrowLeft" -> act (fun () -> pan_step (-120.) 0.)
              | "ArrowRight" -> act (fun () -> pan_step 120. 0.)
              | "ArrowUp" -> act (fun () -> pan_step 0. 120.)
              | "ArrowDown" -> act (fun () -> pan_step 0. (-120.))
              | "+" | "=" -> act (fun () -> zoom_step 1.)
              | "-" | "_" -> act (fun () -> zoom_step (-1.))
              | _ -> Js._true))
       Js._false);
  (* Fullscreen toggle (hidden on platforms without Fullscreen API or already fullscreen PWA). *)
  let can_fs =
    Js.to_bool
      (Js.Unsafe.js_expr
         "Boolean(document.fullscreenEnabled && !(window.matchMedia && \
          window.matchMedia('(display-mode: fullscreen)').matches))")
  in
  if can_fs then begin
    let fs_btn = Dom_html.createButton document in
    fs_btn##.id := Js.string "btn-fullscreen";
    fs_btn##.className := Js.string "map-btn";
    let sync_fs () =
      let active =
        Js.to_bool (Js.Unsafe.js_expr "Boolean(document.fullscreenElement)")
      in
      fs_btn##.innerHTML :=
        Js.string (if active then svg_compress else svg_expand);
      let label =
        if active then Tr.s "Exit fullscreen" else Tr.s "Fullscreen"
      in
      fs_btn##.title := Js.string label;
      fs_btn##setAttribute (Js.string "aria-label") (Js.string label)
    in
    sync_fs ();
    fs_btn##.onclick :=
      Dom_html.handler (fun _ ->
          ignore
            (Js.Unsafe.js_expr
               "(function(){ try { if (document.fullscreenElement) \
                document.exitFullscreen(); else \
                document.documentElement.requestFullscreen(); } catch(e){} \
                })()");
          Js._false);
    ignore
      (Dom_html.addEventListener document
         (Dom_html.Event.make "fullscreenchange")
         (Dom_html.handler (fun _ ->
              sync_fs ();
              app.needs_resize <- true;
              request app;
              Js._true))
         Js._false);
    Dom.appendChild bar fs_btn
  end;
  (* Layers icon + popover (Map style, Display toggles, Offline region download). *)
  let wrap = Dom_html.createDiv document in
  wrap##.className := Js.string "layers-wrap";
  let pop = Dom_html.createDiv document in
  pop##.id := Js.string "layers-popover";
  (match app.scene with
  | Pack _ -> ()
  | Chunked _ ->
      let title = Dom_html.createDiv document in
      title##.className := Js.string "layers-title";
      title##.textContent := Js.some (Js.string (Tr.s "Map style"));
      Dom.appendChild pop title;
      let auto_btn =
        let btn = Dom_html.createButton document in
        let sw = Dom_html.createSpan document in
        sw##.className := Js.string "style-swatch swatch-auto";
        let lbl = Dom_html.createSpan document in
        lbl##.textContent := Js.some (Js.string (Tr.s "Auto"));
        Dom.appendChild btn sw;
        Dom.appendChild btn lbl;
        btn##.className :=
          Js.string (if app.theme_auto then "style-btn active" else "style-btn");
        btn##.onclick :=
          Dom_html.handler (fun _ ->
              apply_theme ~auto:true app (auto_theme ());
              Js._false);
        Dom.appendChild pop btn;
        (None, btn)
      in
      let btns =
        auto_btn
        :: List.map
             (fun th ->
               let btn = Dom_html.createButton document in
               let sw = Dom_html.createSpan document in
               sw##.className :=
                 Js.string ("style-swatch swatch-" ^ Map_theme.to_string th);
               let lbl = Dom_html.createSpan document in
               lbl##.textContent :=
                 Js.some (Js.string (Tr.s (Map_theme.label th)));
               Dom.appendChild btn sw;
               Dom.appendChild btn lbl;
               btn##.className :=
                 Js.string
                   (if (not app.theme_auto) && th == app.theme then
                      "style-btn active"
                    else "style-btn");
               btn##.onclick :=
                 Dom_html.handler (fun _ ->
                     apply_theme ~auto:false app th;
                     Js._false);
               Dom.appendChild pop btn;
               (Some th, btn))
             Map_theme.all
      in
      app.theme_buttons <- btns;
      ignore
        (Js.Unsafe.fun_call
           (Js.Unsafe.js_expr
              "(function(cb){ try { var m = window.matchMedia && \
               window.matchMedia('(prefers-color-scheme: dark)'); if (m && \
               m.addEventListener) m.addEventListener('change', cb); } \
               catch(e){} })")
           [|
             Js.Unsafe.inject
               (Js.wrap_callback (fun _ ->
                    if app.theme_auto then
                      apply_theme ~auto:true app (auto_theme ())));
           |]);
      let sep = Dom_html.createDiv document in
      sep##.className := Js.string "layers-sep";
      Dom.appendChild pop sep);
  let disp_title = Dom_html.createDiv document in
  disp_title##.className := Js.string "layers-title";
  disp_title##.textContent := Js.some (Js.string (Tr.s "Display"));
  Dom.appendChild pop disp_title;
  let make_toggle = make_toggle pop in
  let add_toggle ~id ~label ~initial ~on_toggle =
    let _set : bool -> unit = make_toggle ~id ~label ~initial ~on_toggle in
    ()
  in
  (match app.scene with
  | Pack _ -> ()
  | Chunked (r, _) ->
      let shown () = Map_theme.shows_routes app.theme app.routes in
      let choose routes =
        app.routes <- routes;
        Chunk_renderer.set_routes r routes;
        Option.iter (fun ll -> Label_layer.set_routes ll (shown ())) app.labels;
        save_display app;
        request app
      in
      let set_cycling =
        make_toggle ~id:"toggle-cycle-routes" ~label:(Tr.s "Cycle routes")
          ~initial:(fst (shown ()))
          ~on_toggle:(fun on -> choose { app.routes with cycling = Some on })
      in
      let set_hiking =
        make_toggle ~id:"toggle-hiking-routes" ~label:(Tr.s "Hiking routes")
          ~initial:(snd (shown ()))
          ~on_toggle:(fun on -> choose { app.routes with hiking = Some on })
      in
      app.sync_route_toggles <-
        (fun () ->
          let cycling, hiking = shown () in
          save_display app;
          set_cycling cycling;
          set_hiking hiking));
  Option.iter
    (fun t ->
      let id = "toggle-metro" in
      add_toggle ~id ~label:(Tr.s "Metro and tram lines")
        ~initial:(Transit_layer.visible t) ~on_toggle:(fun on ->
          Transit_layer.set_visible t on;
          save_display app);
      let show v =
        Js.Opt.iter
          (pop##querySelector (Js.string ("#" ^ id)))
          (fun b -> b##.style##.display := Js.string v)
      in
      if not (Transit_layer.visible t) then begin
        show "none";
        ignore
          (window##setTimeout
             (Js.wrap_callback (fun () ->
                  Transit_layer.when_available t (fun () -> show "")))
             (Js.float 150.))
      end
      else Transit_layer.when_available t (fun () -> show ""))
    app.transit;
  (match app.relief with
  | None -> ()
  | Some _ ->
      add_toggle ~id:"toggle-relief" ~label:(Tr.s "Terrain relief")
        ~initial:app.relief_enabled ~on_toggle:(fun on ->
          app.relief_enabled <- on;
          save_display app;
          request app));
  (match app.scene with
  | Chunked (r, _) when Chunk_renderer.can_tall r ->
      add_toggle ~id:"toggle-buildings" ~label:(Tr.s "3D buildings")
        ~initial:(Chunk_renderer.tall r) ~on_toggle:(fun on ->
          Chunk_renderer.set_tall r on;
          save_display app;
          request app)
  | _ -> ());
  let layers_btn = Dom_html.createButton document in
  layers_btn##.id := Js.string "btn-layers";
  layers_btn##.className := Js.string "map-btn";
  layers_btn##.innerHTML := Js.string svg_layers;
  layers_btn##.title := Js.string (Tr.s "Layers & map style");
  layers_btn##setAttribute (Js.string "aria-label")
    (Js.string (Tr.s "Layers & map style"));
  layers_btn##setAttribute (Js.string "aria-expanded") (Js.string "false");
  let is_open = ref false in
  let rec set_open v =
    is_open := v;
    Back.set "layers" v (fun () -> set_open false);
    pop##.className := Js.string (if v then "open" else "");
    (* Level with its button, or lower where its top would leave the screen. *)
    pop##.style##.bottom := Js.string "0px";
    if v then begin
      let top = Js.to_float pop##getBoundingClientRect##.top in
      if top <. 8. then
        pop##.style##.bottom := Js.string (Printf.sprintf "%.0fpx" (top -. 8.))
    end;
    layers_btn##.className :=
      Js.string (if v then "map-btn active" else "map-btn");
    layers_btn##setAttribute
      (Js.string "aria-expanded")
      (Js.string (if v then "true" else "false"))
  in
  layers_btn##.onclick :=
    Dom_html.handler (fun e ->
        Dom_html.stopPropagation e;
        set_open (not !is_open);
        Js._false);
  ignore
    (Dom_html.addEventListener wrap Dom_html.Event.pointerdown
       (Dom_html.handler (fun e ->
            Dom_html.stopPropagation e;
            Js._true))
       Js._false);
  ignore
    (Dom_html.addEventListener document Dom_html.Event.pointerdown
       (Dom_html.handler (fun _ ->
            if !is_open then set_open false;
            Js._true))
       Js._false);
  ignore
    (Dom_html.addEventListener document Dom_html.Event.keydown
       (Dom_html.handler (fun e ->
            if !is_open && e##.keyCode = 27 then set_open false;
            Js._true))
       Js._false);
  Dom.appendChild wrap pop;
  Dom.appendChild wrap layers_btn;
  Dom.appendChild bar wrap;
  (* Recenter / current location button. *)
  let loc_btn = Dom_html.createButton document in
  loc_btn##.id := Js.string "btn-locate";
  loc_btn##.className := Js.string "map-btn";
  loc_btn##.innerHTML := Js.string svg_locate;
  loc_btn##.onclick :=
    Dom_html.handler (fun _ ->
        Location.recenter app.location;
        Js._false);
  Location.set_button app.location loc_btn;
  Dom.appendChild bar loc_btn;
  (* Directions / routing toggle button, once a routing pack is loaded. *)
  app.show_route_btn <-
    (fun () ->
      if Option.is_some app.route && Option.is_none app.route_btn then begin
        let rbtn = Dom_html.createButton document in
        rbtn##.id := Js.string "btn-route";
        rbtn##.className := Js.string "map-btn";
        rbtn##.innerHTML := Js.string svg_directions;
        rbtn##.title := Js.string (Tr.s "Directions");
        rbtn##setAttribute (Js.string "aria-label")
          (Js.string (Tr.s "Directions"));
        rbtn##.onclick :=
          Dom_html.handler (fun _ ->
              app.route_toggle ();
              Js._false);
        app.route_btn <- Some rbtn;
        Dom.insertBefore bar rbtn (Js.some loc_btn)
      end);
  app.show_route_btn ();
  Dom.appendChild document##.body bar

(* The routing once loaded: before the map starts, or later ({!attach_late}). *)
let attach_route app overlays (r, routing_info) =
  let h = Routing.header r in
  let frame = app.frame in
  let dx = h.h_frame.origin_x -. frame.origin_x
  and dy = h.h_frame.origin_y -. frame.origin_y in
  let profile =
    match start_profile () with
    | Some p ->
        Option.value
          (find_profile h.h_profiles p)
          ~default:(default_profile h.h_profiles)
    | None -> default_profile h.h_profiles
  in
  (* routeprefetch=1: the skeleton fetched at load, not at the first point (M10). *)
  let ru =
    Route_ui.create ~dx ~dy
      ~slopes:(match param "slopes" with Some "0" -> false | _ -> true)
      ~prefetch:
        (match param "routeprefetch" with Some "1" -> true | _ -> false)
      ~on_change:(fun () ->
        app.route_sync ();
        request_frame app)
      overlays r ~profile
  in
  app.route <- Some ru;
  install_panel app ru;
  Js.Unsafe.set
    (Js.Unsafe.get Js.Unsafe.global (Js.string "__map"))
    (Js.string "routingInfo")
    (Js.Unsafe.inject (Js.string routing_info))

(* route=lon,lat;lon,lat;... *)
let route_of_url app =
  let f = app.frame in
  match (app.route, start_route ()) with
  | Some _, Some spec -> (
      let point s =
        match List.map float_of_string_opt (String.split_on_char ',' s) with
        | [ Some lon; Some lat ] when Float.is_finite lon && Float.is_finite lat
          ->
            Some
              ( Mercator.x_of_lon lon -. f.origin_x,
                Mercator.y_of_lat (clamp_lat lat) -. f.origin_y )
        | _ -> None
      in
      let points = List.map point (String.split_on_char ';' spec) in
      match List.filter_map Fun.id points with
      | _ :: _ :: _ as pts when List.for_all Option.is_some points ->
          app.route_open_stops pts
      | _ -> Gl.report ("bad route parameter: " ^ spec))
  | _ -> ()

(* The routing arrived after the map started. *)
let attach_late app routing =
  app.attach_route routing;
  app.show_route_btn ();
  install_route_hook app;
  Offline.install_hook ();
  app.refresh_inspect ();
  app.route_sync ();
  app.update_offline_cta ();
  request app

let start ?(theme = Map_theme.General) ?(theme_auto = false)
    ?(routes = Map_theme.theme_routes) ?(text_scale = 1.) ?(metro = false)
    ?chunk_budget ?make_tilt ?(initial_pitch = 0.) ?labels ?relief hud ~url
    ~scene ~gl ~canvas ~(frame : Map_pack.frame) ~background ~info ~overlays
    ~zero_copy ~routing =
  let cam = Camera.create () in
  let motion =
    Motion.create cam
      ~extent:(frame.min_x, frame.min_y, frame.max_x, frame.max_y)
      (inertia_config ())
  in
  let toast = make_toast () in
  let app_ref = ref None in
  let marks =
    Marks.create gl cam ~request:(fun () -> Option.iter request_frame !app_ref)
  in
  let location =
    Location.create ~frame ~cam
      ~on_change:(fun () -> Option.iter request_frame !app_ref)
      ~on_center:(fun ~lon ~lat ~min_zoom ->
        let cx = Mercator.x_of_lon lon -. frame.origin_x
        and cy = Mercator.y_of_lat (clamp_lat lat) -. frame.origin_y
        and zoom = Float.max cam.zoom min_zoom in
        Motion.move_to motion ~time:(now ()) ~duration_ms:320. ~cx ~cy ~zoom;
        Option.iter
          (fun a ->
            a.schedule_save ();
            request_frame a)
          !app_ref)
      ~on_toast:toast
  in
  let favourites =
    Favourites.create ~cam ~frame
      ~on_change:(fun () ->
        Option.iter (fun a -> a.favourites_changed ()) !app_ref)
      ~on_open:(fun p ->
        Option.iter
          (fun a ->
            set_view a ~lon:p.lon ~lat:p.lat ~zoom:(Float.max cam.zoom 15.);
            a.open_place ~cat:(Tr.s "Favourite") p;
            a.schedule_save ();
            request a)
          !app_ref)
  in
  let hud_hidden = not (Option.equal String.equal (param "hud") (Some "1")) in
  Hud.set_visible hud (not hud_hidden);
  sync_theme_chrome theme;
  let app =
    {
      canvas;
      cam;
      scene;
      gl;
      frame;
      background;
      theme;
      theme_auto;
      theme_buttons = [];
      hud;
      info;
      info_url = url;
      stats = { draw_calls = 0; triangles = 0; segments = 0 };
      scheduled = false;
      held = false;
      needs_resize = true;
      context_lost = false;
      broken = false;
      hud_hidden;
      routes;
      text_scale;
      sync_route_toggles = ignore;
      relief_enabled =
        not
          (persists ()
          && Option.equal String.equal
               (Poly.List.assoc_opt "relief" (load_display ()))
               (Some "0"));
      last_hud_ms = neg_infinity;
      dpr_override = dpr_param ();
      route = None;
      relief;
      labels;
      motion;
      location;
      toast;
      offline_btn = None;
      update_offline_cta = ignore;
      toggle_offline = ignore;
      offline_here = (fun () -> "");
      map_shown = ignore;
      update_ready = Notice.show;
      app_updated = ignore;
      route_btn = None;
      route_toggle = ignore;
      attach_route = ignore;
      show_route_btn = ignore;
      route_open_with = (fun ~slot:_ ?label:_ _ _ -> ());
      route_open_stops = ignore;
      relief_gen = 0;
      add_inspected_stop = ignore;
      route_add_stop = (fun ?label:_ _ _ -> ());
      route_alternative_at = (fun ~touch:_ _ -> None);
      route_map_click = (fun ~touch:_ _ _ -> false);
      route_on_drag = (fun _ _ _ -> ());
      route_sync = ignore;
      update_scale = (fun () -> ());
      update_compass = ignore;
      pitch = 0.;
      pitch_speed = 0.;
      pitch_time = 0.;
      pitch_kept = 0.;
      base = Float.nan;
      tilting = false;
      tilt_label_timer = false;
      chunk_budget = Option.value chunk_budget ~default:(Some 8.);
      version = 0;
      changed = false;
      tilt = None;
      make_tilt = Option.value make_tilt ~default:(fun () -> None);
      update_tilt = ignore;
      turning = false;
      gesturing = false;
      schedule_save = (fun () -> ());
      inspect_at = (fun _ -> false);
      inspect_point = ignore;
      refresh_inspect = ignore;
      close_inspect = (fun () -> ());
      put_pin = ignore;
      marks;
      regions = None;
      put_profile = ignore;
      track = None;
      transit = None;
      close_route = ignore;
      shrink_panels = ignore;
      open_place = (fun ~cat:_ _ -> ());
      favourites;
      favourites_changed = ignore;
    }
  in
  app_ref := Some app;
  Back.init ();
  Tr.init ();
  let persist_enabled = persists () in
  app.schedule_save <- make_saver ~enabled:persist_enabled app;
  app.update_scale <- install_meta app;
  let inspect_at, inspect_point, refresh_inspect, close_inspect =
    install_inspect app ~toast
  in
  app.inspect_at <- inspect_at;
  app.inspect_point <- inspect_point;
  app.refresh_inspect <- refresh_inspect;
  app.close_inspect <- close_inspect;
  (* In drawing order: metro lines, the track, the route. *)
  (match app.scene with
  | Pack _ -> ()
  | Chunked _ ->
      let t =
        Transit_layer.create ~cam ~frame ~overlays ~map_url:url
          ~request:(fun () -> request_frame app)
          ~toast
      in
      app.transit <- Some t;
      if metro then Transit_layer.set_visible t true;
      ignore
        (window##setTimeout
           (Js.wrap_callback (fun () ->
                Place_search.install ~map_url:url ~on_open:(fun p ->
                    set_view app ~lon:p.lon ~lat:p.lat ~zoom:p.zoom;
                    app.open_place ~cat:p.kind
                      { name = p.name; lon = p.lon; lat = p.lat };
                    app.schedule_save ();
                    request app)))
           (Js.float 150.)));
  app.track <-
    Some
      (Track.create ~marks:app.marks ~cam ~frame ~overlays ~keep:(persists ())
         ~fit:(fun ?panel b -> fit_bounds app ?panel b)
         ~lookup:(fun ~fx ~fy ->
           Option.bind app.relief (fun rel ->
               Relief.elevation_level_at rel frame ~fx ~fy))
         ~on_open:(fun () ->
           app.close_route ();
           app.close_inspect ())
         ~request:(fun () -> request_frame app)
         ~toast);
  app.shrink_panels <- (fun () -> Option.iter Track.shrink app.track);
  app.attach_route <- attach_route app overlays;
  Option.iter app.attach_route routing;
  resize app;
  let f = frame in
  Camera.fit app.cam ~min_x:f.min_x ~min_y:f.min_y ~max_x:f.max_x ~max_y:f.max_y;
  let initial_view =
    match Option.bind (start_view ()) parse_view with
    | Some v -> Some v
    | None -> (
        match hash_view () with
        | Some v -> Some v
        | None when persist_enabled -> (
            match load_saved_state url with
            | Some (view, _) -> Some view
            | None -> None)
        | None -> None)
  in
  Option.iter
    (fun (lon, lat, zoom, bearing) -> set_view app ~bearing ~lon ~lat ~zoom)
    initial_view;
  if initial_pitch >. 0. then begin
    let p = Float.min Camera.max_pitch initial_pitch in
    app.pitch <- p;
    Camera.set_pitch app.cam p
  end;
  open_hash_pin app;
  (* A link to another view pasted in the address bar. *)
  ignore
    (Dom_html.addEventListener window
       (Dom_html.Event.make "hashchange")
       (Dom_html.handler (fun _ ->
            if Back.moved () then begin
              Option.iter
                (fun (lon, lat, zoom, bearing) ->
                  set_view app ~bearing ~lon ~lat ~zoom)
                (hash_view ());
              app.close_inspect ();
              open_hash_pin app;
              request app
            end;
            Js._true))
       Js._false);
  install_input app;
  install_controls app;
  install_menu app;
  if
    (not (Option.equal String.equal (param "hud") (Some "0")))
    && Option.is_none (param "bench")
  then Location.start_if_granted app.location;
  route_of_url app;
  if Option.fold ~none:false ~some:(fun r -> r.r_following) resumed then
    Location.follow app.location;
  app.route_sync ();
  (* An error here is one of the start. *)
  draw_frame app;
  install_hook app ~zero_copy;
  (* M8: the offline store's hooks, the service worker of the app shell. *)
  Offline.install_hook ();
  Offline.register_shell param ~on_update:(fun () -> app.app_updated ());
  (* bench=NAME (benchmode=warm|cold, frames=N): the benchmark mode, once loaded. *)
  (match param "bench" with
  | Some name -> (
      match Bench.find name with
      | None ->
          Gl.report
            (Printf.sprintf "bench: no path named %s (%s)" name
               (String.concat ", "
                  (List.map (fun (p : Bench.path) -> p.name) Bench.paths)))
      | Some path ->
          let mode =
            match param "benchmode" with Some "cold" -> Bench.Cold | _ -> Warm
          in
          let frames = Option.bind (param "frames") int_of_string_opt in
          let detail =
            match param "benchdetail" with Some "1" -> true | _ -> false
          in
          ignore
            (Bench.run (bench_env app) ~mode ?frames ~detail path
              : Js.Unsafe.any Promise.t))
  | None -> ());
  app

(* The points of the route, in frame coordinates. *)
let route_points app =
  match app.route with
  | None -> []
  | Some r ->
      List.filter_map (Route_ui.point r)
        (List.init (Route_ui.last r + 1) Fun.id)

let save_resume ?(kept = "") app ~newest =
  let f = app.frame in
  let lon x = Mercator.lon_of_x (x +. f.origin_x)
  and lat y = Mercator.lat_of_y (y +. f.origin_y) in
  let point (x, y) = Printf.sprintf "%.7f,%.7f" (lon x) (lat y) in
  let route =
    match route_points app with
    | _ :: _ :: _ as l -> String.concat ";" (List.map point l)
    | _ -> ""
  and profile =
    match app.route with
    | Some r -> (Route_ui.profile_names r).(Route_ui.profile r)
    | None -> ""
  in
  let v =
    Printf.sprintf "%.0f|%d|%.9f,%.9f,%.6f,%.4f|%s|%s|%d|%s"
      (Js.to_float (new%js Js.date_now)##getTime)
      (if newest then 1 else 0)
      (lon app.cam.cx) (lat app.cam.cy) app.cam.zoom app.cam.bearing route
      profile
      (if Location.is_following app.location then 1 else 0)
      kept
  in
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function(k,v){ try { sessionStorage.setItem(k,v); } catch(e){} })")
       [|
         Js.Unsafe.inject (Js.string resume_key); Js.Unsafe.inject (Js.string v);
       |])

(* Whether this was already asked for [key] within [ms], in this tab (or cannot be known):
   what the page does by itself must not repeat for ever. *)
let recently key ~ms =
  Js.to_bool
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function(k,ms){ try { var t = Date.now(), l = \
           Number(sessionStorage.getItem(k)); if (l && t - l < ms) return \
           true; sessionStorage.setItem(k, String(t)); return false; } \
           catch(e){ return true; } })")
       [| Js.Unsafe.inject (Js.string key); Js.Unsafe.inject (Js.float ms) |])

(* The GPU's objects are gone with the WebGL context (a phone short of memory, a driver
   that restarts): once the browser gives the context back, the page is opened again as it
   was, rather than every object made again. By itself at most once a minute, as the view
   itself may be too much for the GPU; else, or when the context does not come back within
   3 s, a notice offers it. Nothing is drawn meanwhile. *)
let install_context_loss app =
  let offer () =
    Notice.show ~dismissable:false (Tr.s "The map display was interrupted")
  in
  let on name f =
    ignore
      (Dom_html.addEventListener (Gl.surface app.gl) (Dom_html.Event.make name)
         (Dom_html.handler (fun e ->
              f e;
              Js._false))
         Js._false)
  in
  on "webglcontextlost" (fun e ->
      (* Else the browser never gives it back. *)
      Dom.preventDefault e;
      app.context_lost <- true;
      Motion.stop app.motion;
      Gl.report "WebGL context lost";
      (Notice.before_reload := fun () -> save_resume app ~newest:false);
      ignore (window##setTimeout (Js.wrap_callback offer) (Js.float 3000.)));
  on "webglcontextrestored" (fun _ ->
      if recently "osm-ng:context" ~ms:60_000. then offer ()
      else Notice.reload ())

(* Without a network, on a version of the map which is not that of the downloaded regions
   ({!Offline.fallback}): the page opened again uses theirs. By itself if there is nothing
   to lose but the view, which is kept, and at most once in five minutes; else a notice
   offers it. Not without the service worker, which gives the page. *)
let fallback app loader : Offline.fallback =
  let needs () =
    match route_points app with
    | _ :: _ :: _ as l
      when Option.fold ~none:false
             ~some:(fun r -> Option.is_none (Route_ui.distance_m r))
             app.route ->
        `Route l
    | _ -> if (Chunk_loader.stats loader).complete then `Nothing else `View
  in
  let switch () =
    let can_reload =
      Js.to_bool
        (Js.Unsafe.js_expr
           "Boolean(navigator.serviceWorker && \
            navigator.serviceWorker.controller)")
    in
    let fullscreen =
      Js.to_bool (Js.Unsafe.js_expr "Boolean(document.fullscreenElement)")
    in
    if can_reload then begin
      (Notice.before_reload := fun () -> save_resume app ~newest:false);
      if
        fullscreen || Back.is_open ()
        || (not (List.is_empty (route_points app)))
        || Location.is_following app.location
        || recently "osm-ng:fallback" ~ms:300_000.
      then
        app.update_ready
          (Tr.s "No connection: this area is in your downloaded maps")
      else Notice.reload ()
    end
  in
  { needs; switch }

let new_canvas ?(depth = false) () =
  let add () =
    let canvas = Dom_html.createCanvas document in
    canvas##.id := Js.string "map";
    Dom.appendChild document##.body canvas;
    canvas
  in
  let canvas = add () in
  let dpr =
    match dpr_param () with
    | Some d -> d
    | None -> Js.to_float window##.devicePixelRatio
  in
  (* Strokes, patterns, arrows and labels are analytically antialiased; at high
     DPR (>= 2.5, e.g. modern phones), 4x MSAA only touches un-outlined fill
     edges (~0.1% of pixels) while costing 14-29% GPU time. *)
  let msaa =
    match param "msaa" with
    | Some "0" -> false
    | Some "1" -> true
    | _ -> dpr <. 2.5
  in
  let create = Gl.create ~msaa ~depth in
  if Frame_clock.wanted () then (
    match create (Gl.hand_over canvas) with
    | gl ->
        Frame_clock.use_worker ();
        (canvas, gl)
    | exception Failure _ ->
        (* It cannot be taken back. *)
        Dom.removeChild document##.body canvas;
        let canvas = add () in
        (canvas, create canvas))
  else (canvas, create canvas)

let start_pack hud url buf ~fetch_ms ~routing =
  let t0 = now () in
  (* The index scan is left to WebGL, which validates index ranges at draw time. *)
  let pack = Map_pack.read ~indices:false (Pack_source.of_array_buffer buf) in
  let read_ms = now () -. t0 in
  (* Evidence that reading did not copy: the vertex Bigarray is a view of the fetched
     buffer, at the offset of its section. *)
  let zero_copy = Option.is_some (Pack_source.shares_buffer buf pack.fill_xy) in
  let canvas, gl = new_canvas () in
  let t1 = now () in
  let renderer = Renderer.create gl pack in
  let upload_ms = now () -. t1 in
  let info =
    Printf.sprintf
      "%s: %.0f kB · fetch %.0f ms · read %.1f ms · upload %.1f ms · zero-copy \
       %b\n\
       %s"
      url
      (float buf##.byteLength /. 1e3)
      fetch_ms read_ms upload_ms zero_copy (Gl.renderer_name gl)
  in
  install_context_loss
    (start hud ~url
       ~scene:(Pack (renderer, pack))
       ~gl ~canvas ~frame:pack.frame ~background:pack.background ~info
       ~overlays:(Renderer.overlays renderer)
       ~zero_copy:(Js.Unsafe.inject (Js.bool zero_copy))
       ~routing)

(* The Rust decoder of coded triangles (data/tricodec.wasm, decoder=wasm, the default when
   it loads), for chunked maps; decoder=ocaml or bytes: the OCaml one. The compiled
   WebAssembly.Module is kept so decode workers instantiate it without recompiling. *)
let tricodec : (Tri_wasm.t * Tri_wasm.module_) option ref = ref None

let decode_worker_count () =
  match param "decodeworkers" with
  | Some s -> (
      match int_of_string_opt s with Some n -> max 1 (min 8 n) | None -> 2)
  | None ->
      let cores =
        let nav = Js.Unsafe.get Js.Unsafe.global "navigator" in
        let c = Js.Unsafe.get nav "hardwareConcurrency" in
        if Js.Unsafe.equals c Js.null then 4
        else
          let f = Js.float_of_number (Js.Unsafe.coerce c) in
          if Float.is_finite f && f >=. 1. then int_of_float f else 4
      in
      min 3 (max 1 (cores / 2))

let decode_prestarted : Decode_worker.prestarted option ref = ref None

let js_build =
  match Sys.backend_type with
  | Other s -> String.equal s "js_of_ocaml"
  | _ -> false

(* The label worker compiled to JavaScript (labelworkerjs=1; the page's own target
   otherwise; compared in bench/m10-france.md). *)
let worker_js =
  js_build || Option.equal String.equal (param "labelworkerjs") (Some "1")

(* Label worker: started with the page, before the manifest is known (on by
   default for chunked maps; labelworker=0 disables it, labelworkerearly=0
   starts it when the map starts). *)
let label_worker : Label_remote.pre option ref = ref None

let discard_prestarted_workers () =
  Option.iter Decode_worker.discard_prestarted !decode_prestarted;
  decode_prestarted := None;
  Option.iter Label_remote.discard_pre !label_worker;
  label_worker := None

(* The drawings of the icons of a manifest that has them in a file of their own: blank
   until then. Tried again when it fails. *)
let load_icons m ~url ~on_loaded =
  let file =
    Filename.concat (Filename.dirname url) m.Map_manifest.extras.icons_file
  in
  let rec attempt delay =
    Fetch.fetch (Js.string file)
    |> Promise.then_ (fun (r : Fetch.response Js.t) ->
        if Js.to_bool r##.ok then r##text
        else
          Promise.reject
            (Promise.error_of_any (Js.Unsafe.inject (Js.string "HTTP error"))))
    |> Promise.map (fun text ->
        match on_loaded (Js.to_string text) with
        | () ->
            Offline.add_shell_urls
              (Js.Unsafe.inject
                 (Js.array [| Js.string (Store.absolute file) |]))
        | exception Container.Format_error e -> Gl.report e)
    |> Promise.catch (fun _ ->
        ignore
          (window##setTimeout
             (Js.wrap_callback (fun () ->
                  attempt (Float.min 60000. (2. *. delay))))
             (Js.float delay));
        Promise.resolve ())
    |> ignore
  in
  attempt 2000.

(* The name on the site of a file that web/deploy.py names after its contents: it puts
   them at the head of this program's script. Its own name on a site not deployed. *)
let deployed file =
  let names = Js.Unsafe.get Js.Unsafe.global (Js.string "osmNgFiles") in
  if not (Js.Optdef.test names) then file
  else
    Js.Optdef.case
      (Js.Unsafe.get names (Js.string file))
      (fun () -> file)
      Js.to_string

let routing_wasm () =
  Option.value (param "wasm") ~default:(deployed "data/routing.wasm")

let take_prefetch key : Fetch.response Js.t Promise.t option =
  let pf = Js.Unsafe.get Js.Unsafe.global (Js.string "__prefetch") in
  if Js.Unsafe.equals pf Js.null || Js.Unsafe.equals pf Js.undefined then None
  else
    let k = Js.string key in
    let v = Js.Unsafe.get pf k in
    if Js.Unsafe.equals v Js.null || Js.Unsafe.equals v Js.undefined then None
    else begin
      Js.Unsafe.delete pf k;
      Some (Promise.of_any v)
    end

let fetch_buffer url =
  let resp =
    match take_prefetch url with
    | Some p -> p
    | None -> Fetch.fetch (Js.string url)
  in
  resp
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if not (Js.to_bool r##.ok) then
        reject_msg (Printf.sprintf "%s: HTTP %d" url r##.status)
      else r##arrayBuffer)

(* The routing of another version than the page's, in a runtime of its own. *)
let open_routing ~url buf =
  fetch_buffer (routing_wasm ())
  |> Promise.then_ Routing.instantiate
  |> Promise.then_ (fun exports ->
      match Routing.open_any ?store:!Offline.store exports buf ~url with
      | r -> r
      | exception (Container.Format_error m | Failure m) ->
          reject_msg (url ^ ": " ^ m))

let start_map hud url buf ~fetch_ms ~routing =
  let t0 = now () in
  let m = Map_manifest.read (Pack_source.of_array_buffer buf) in
  let read_ms = now () -. t0 in
  let depth = match param "depth" with Some "0" -> false | _ -> true in
  let multidraw =
    match param "multidraw" with Some "0" -> false | _ -> true
  in
  let canvas, gl = new_canvas ~depth () in
  let app = ref None in
  (* The pictures of the tilted view know what is new in them. *)
  let on_change () = Option.iter request_frame !app in
  let default_dem_urls () =
    match
      Dom_html.document##querySelector (Js.string "meta[name=\"dem-urls\"]")
      |> Js.Opt.to_option
    with
    | None -> []
    | Some el -> (
        match el##getAttribute (Js.string "content") |> Js.Opt.to_option with
        | None -> []
        | Some s ->
            Js.to_string s |> String.split_on_char ' '
            |> List.filter (fun u -> String.length (String.trim u) > 0))
  in
  let dem_urls =
    match params "dem" with
    | [ "0" ] -> []
    | [] -> (
        match default_dem_urls () with
        | [] when Option.is_none (param "map") && Option.is_none (param "pack")
          ->
            [ "data/france.dempack" ]
        | urls -> urls)
    | urls -> urls
  in
  let labels_enabled =
    match param "labels" with Some "0" -> false | _ -> true
  in
  (* Start DEM directory fetch and worker before compiling Chunk_renderer shaders
     so DEM I/O overlaps with WebGL program linking. *)
  let relief =
    match dem_urls with
    | [] -> None
    | urls ->
        let capacity =
          Option.bind (param "demslots") int_of_string_opt
          |> Option.value ~default:256 |> max 1 |> min 256
        in
        let labels =
          labels_enabled
          && match param "contourlabels" with Some "0" -> false | _ -> true
        in
        let on_relief_change () =
          Option.iter
            (fun a ->
              a.relief_gen <- a.relief_gen + 1;
              a.route_sync ();
              Option.iter Track.refresh a.track;
              a.refresh_inspect ();
              request_frame a)
            !app
        in
        Some
          (Relief.create
             ~atmosphere:
               (not (Option.equal String.equal (param "atmosphere") (Some "0")))
             gl ~labels ~store:!Offline.store ~urls ~capacity
             ~on_change:on_relief_change)
  in
  let decoder : Chunk_renderer.decoder =
    match (param "decoder", !tricodec) with
    | Some "bytes", _ -> Via_bytes
    | Some "ocaml", _ | _, None -> Direct
    | _, Some (w, _) -> Wasm w
  in
  let smooth = not (Option.equal String.equal (param "smooth") (Some "0")) in
  let smooth_tier_early =
    match (smooth, m.chunk_format, decoder) with
    | true, 3, Chunk_renderer.Wasm _ when Array.length m.tiers > 0 ->
        Some (Array.length m.tiers - 1)
    | _ -> None
  in
  let data_url = Filename.concat (Filename.dirname url) m.data in
  (* M10: start reading the initial view's index pages from OPFS and initialize
     the prestarted label_worker BEFORE Chunk_renderer.create so both run in
     parallel with WebGL shader compilation. *)
  let init_dpr =
    match Option.bind (param "dpr") float_of_string_opt with
    | Some d when Float.is_finite d && d >. 0. -> d
    | _ -> Js.to_float window##.devicePixelRatio
  in
  let initial_pitch =
    match Option.bind (param "pitch") float_of_string_opt with
    | Some p
      when p >. 0. && Option.is_some relief && not (List.is_empty dem_urls) ->
        Float.min Camera.max_pitch p
    | _ -> 0.
  in
  let pages =
    Map_pages.create ?store:!Offline.store m
      ~url:(Filename.concat (Filename.dirname url) m.paging.index)
  in
  if Array.length m.paging.pages > 0 && Array.length m.tiers > 0 then begin
    let w = float canvas##.clientWidth and h = float canvas##.clientHeight in
    if w >. 0. && h >. 0. then begin
      let cam = Camera.create () in
      cam.width <- w;
      cam.height <- h;
      cam.dpr <- init_dpr;
      let f = m.frame in
      Camera.fit cam ~min_x:f.min_x ~min_y:f.min_y ~max_x:f.max_x ~max_y:f.max_y;
      let persist_enabled = persists () in
      let initial_view =
        match Option.bind (start_view ()) parse_view with
        | Some v -> Some v
        | None -> (
            match hash_view () with
            | Some v -> Some v
            | None when persist_enabled -> (
                match load_saved_state url with
                | Some (view, _) -> Some view
                | None -> None)
            | None -> None)
      in
      Option.iter
        (fun (lon, lat, zoom, bearing) ->
          if Float.is_finite lon && Float.is_finite lat && Float.is_finite zoom
          then begin
            cam.cx <- Mercator.x_of_lon lon -. f.origin_x;
            cam.cy <- Mercator.y_of_lat (clamp_lat lat) -. f.origin_y;
            cam.zoom <- Camera.clamp_zoom zoom;
            Camera.set_bearing cam bearing
          end)
        initial_view;
      if initial_pitch >. 0. then Camera.set_pitch cam initial_pitch;
      let pages_for ~with_labels (c : Camera.t) =
        let k =
          match Option.bind (param "tier") int_of_string_opt with
          | Some t when t >= 0 && t < Array.length m.tiers -> t
          | _ ->
              Chunk_policy.choose_tier m.tiers ~current:None ~hysteresis:0.3
                ~zoom:c.zoom
        in
        let box_of margin =
          let min_x, min_y, max_x, max_y = Camera.view_box c ~margin in
          { Map_chunk.min_x; min_y; max_x; max_y }
        in
        let view = box_of 0. and wide = box_of 0.1 in
        let missing labels tier box =
          Map_manifest.missing_pages m ~labels ~tier box
        in
        let label_pages =
          if not (with_labels && labels_enabled) then []
          else
            List.filter
              (fun j ->
                let z = Map_manifest.label_tier_min_zoom m j in
                z <=. 0. || c.zoom >=. z)
              (Map_manifest.label_tiers_of m ~tier:k)
            |> List.concat_map (fun j -> missing true j wide)
        in
        missing false k wide @ missing false 0 view @ label_pages
      in
      let all =
        if initial_pitch >. 0. then (
          let tv = Terrain_view.views cam ~below:0. in
          let pics = tv.pictures in
          let acc = ref (pages_for ~with_labels:true pics.(1)) in
          for i = 2 to Array.length pics - 1 do
            acc := pages_for ~with_labels:false pics.(i) @ !acc
          done;
          !acc)
        else pages_for ~with_labels:true cam
      in
      if not (List.is_empty all) then
        Map_pages.request pages all ~on_error:ignore
    end
  end;
  let on_label_width = ref (fun ~cls:_ _ _ -> ()) in
  (* labelworkerdraw=0: the worker places the labels, the page draws them. *)
  let worker_draws =
    not (Option.equal String.equal (param "labelworkerdraw") (Some "0"))
  in
  let early_label_remote =
    if
      (not labels_enabled)
      || Option.equal String.equal (param "labelworker") (Some "0")
    then begin
      Option.iter Label_remote.discard_pre !label_worker;
      label_worker := None;
      None
    end
    else
      let r =
        Label_remote.create ?pre:!label_worker ~manifest:buf m ~data_url
          ?store:!Offline.store ~js:worker_js ~fail:(param "labelworkerfail")
          ?hold:(Option.bind (param "labelworkerhold") float_of_string_opt)
          ?smooth_tier:smooth_tier_early ~on_change
          ~on_width:(fun ~cls s w -> !on_label_width ~cls s w)
          ~on_urls:Offline.add_shell_urls ()
      in
      label_worker := None;
      Some r
  in
  let early_icons = ref None in
  if Map_manifest.has_icons_file m then
    load_icons m ~url ~on_loaded:(fun text ->
        match !app with
        | Some a ->
            Option.iter (fun ll -> Label_layer.set_icon_paths ll text) a.labels;
            request a
        | None -> early_icons := Some text);
  (* dash=0: dashed layers drawn solid, ornaments left out; dashfit=0: no whole number of periods per
     polyline (the pattern starts at each polyline's first point); pattern=0: no area
     patterns; patband=B: their crossfade band at half levels (0: a jump); offset=0: no
     strokes beside their line (cycle lanes, cliffs' ticks, reserves' bands); depth=0:
     painter's order without a depth buffer; shore=0: no shade along the
     shores; multidraw=0: disable WEBGL_multi_draw. *)
  let renderer =
    Chunk_renderer.create ~decoder ~smooth
      ~dashes:(match param "dash" with Some "0" -> false | _ -> true)
      ~dash_fit:(match param "dashfit" with Some "0" -> false | _ -> true)
      ~patterns:(match param "pattern" with Some "0" -> false | _ -> true)
      ?pattern_band:(Option.bind (param "patband") float_of_string_opt)
      ~offsets:(match param "offset" with Some "0" -> false | _ -> true)
      ~shadows:(match param "shadows" with Some "0" -> false | _ -> true)
      ?tall:(param "tall")
      ~grain:
        ((match param "grain" with Some "0" -> false | _ -> true)
        && (match param "pattern" with Some "0" -> false | _ -> true)
        && match param "shadows" with Some "0" -> false | _ -> true)
      ~shore:(match param "shore" with Some "0" -> false | _ -> true)
      ~depth ~multidraw gl m
  in
  let persist_enabled = persists () in
  let theme, theme_auto =
    match param "theme" with
    | Some s when String.equal (String.lowercase_ascii s) "auto" ->
        (auto_theme (), true)
    | Some s -> (
        match Map_theme.of_string s with
        | Some th -> (th, false)
        | None -> (Map_theme.General, false))
    | None when persist_enabled -> (
        match load_saved_state url with
        | Some (_, Some (`Fixed th)) -> (th, false)
        | Some (_, Some `Auto) | Some (_, None) | None -> (auto_theme (), true))
    | None -> (Map_theme.General, false)
  in
  if theme != Map_theme.General then Chunk_renderer.set_theme renderer theme;
  (* cycleroutes=0|1, hikingroutes=0|1, metro=0|1, textscale=K: else as last chosen. *)
  let saved = if persist_enabled then load_display () else [] in
  let display name =
    match param name with
    | Some _ as v -> v
    | None -> Poly.List.assoc_opt name saved
  in
  let route name =
    match display name with
    | Some "1" -> Some true
    | Some "0" -> Some false
    | _ -> None
  in
  let routes : Map_theme.routes =
    { cycling = route "cycleroutes"; hiking = route "hikingroutes" }
  in
  Chunk_renderer.set_routes renderer routes;
  (* tall=0: flat buildings, else as last chosen; tall=LETTERS: with these parts only. *)
  Chunk_renderer.set_tall renderer
    (not (Option.equal String.equal (display "tall") (Some "0")));
  let metro = Option.equal String.equal (display "metro") (Some "1") in
  let text_scale =
    match Option.bind (display "textscale") float_of_string_opt with
    | Some k when k >=. 0.5 && k <=. 3. -> k
    | _ -> 1.
  in
  (* M9: [casing=0] leaves road casings out (to measure their cost). *)
  (match param "casing" with
  | Some "0" -> Chunk_renderer.set_casing renderer false
  | _ -> ());
  let limit =
    Option.bind (param "cache") float_of_string_opt
    |> Option.map (fun mb -> int_of_float (mb *. 1048576.))
  in
  (* chunkbudget=MS: ms of chunk reading and uploading per frame (default 8; 0: none). *)
  let budget =
    Option.bind (param "chunkbudget") float_of_string_opt
    |> Option.value ~default:8.
  in
  let budget = if budget >. 0. then Some budget else None in
  (* rangemax=BYTES: the longest request (several chunks coalesced), default 1 MB. *)
  let max_length =
    Option.bind (param "rangemax") int_of_string_opt |> Option.map (max 1)
  in
  (* uploadcheck=1: getError after each chunk uploaded (default none: a wait for the GPU
     process, 2 ms per chunk on a phone; errors are still found, without the chunk). *)
  let check = match param "uploadcheck" with Some "1" -> true | _ -> false in
  (* decodeworker=0: decode v3 geometry chunks synchronously on the main thread
     instead of in web/decode_worker.js. When the offline store is active, wire
     a direct MessagePort between store_worker and decode_worker so cached OPFS
     reads and verified range fetches skip the intermediate main-thread hop. *)
  let decode_worker =
    let pre = !decode_prestarted in
    decode_prestarted := None;
    match
      ( param "decodeworker",
        Chunk_renderer.wasm renderer,
        !tricodec,
        m.chunk_format )
    with
    | Some "0", _, _, _ | _, None, _, _ | _, _, None, _ ->
        Option.iter Decode_worker.discard_prestarted pre;
        None
    | _, Some _, Some (_, wasm_module), 3 ->
        let buckets, dashed, has_offset, smoothing =
          Chunk_renderer.masks renderer
        in
        let make_store_port () = Option.bind !Offline.store Store.port in
        Decode_worker.create ?prestarted:pre ~count:(decode_worker_count ())
          ~make_store_port
          ?tall_config:(Chunk_renderer.tall_config renderer)
          ~wasm_module ~buckets ~dashed ~has_offset ~smoothing ()
    | _ ->
        Option.iter Decode_worker.discard_prestarted pre;
        None
  in
  let afar_limit =
    match limit with
    | Some b -> max (8 * 1048576) (b / 4)
    | None -> 24 * 1048576
  in
  let afar_loader () =
    (* Reuse the prestarted Decode_worker pool (with tall extrusion disabled and
       an independent cancel generation) instead of booting a separate worker. *)
    let decode_worker =
      Option.map (Decode_worker.share ~tall:false) decode_worker
    in
    let l =
      Chunk_loader.create ?store:!Offline.store ?decode_worker ~pages
        ~max_in_flight:2 ~limit:afar_limit ?budget ~check ?max_length renderer m
        ~data_url ~on_change
    in
    Chunk_loader.set_labels l false;
    Chunk_loader.set_hysteresis l 0.7;
    l
  in
  let loader =
    Chunk_loader.create ?store:!Offline.store ?decode_worker ~pages ?limit
      ?budget ~check ?max_length renderer m ~data_url ~on_change
  in
  Chunk_loader.set_tier loader (Option.bind (param "tier") int_of_string_opt);
  (match param "layering" with
  | Some "0" -> Chunk_renderer.set_layering renderer false
  | _ -> ());
  (* labels=0: none (M9). *)
  let labels =
    match param "labels" with
    | Some "0" -> None
    | _ ->
        let ll =
          Label_layer.create
            ?atlas_rows:(Option.bind (param "labelatlas") int_of_string_opt)
            ~dpr:init_dpr
            ~remote:(Option.is_some early_label_remote && worker_draws)
            ?smooth_tier:(Chunk_renderer.smooth_tier renderer)
            gl m
        in
        if theme != Map_theme.General then Label_layer.set_theme ll theme;
        Label_layer.set_routes ll (Map_theme.shows_routes theme routes);
        Label_layer.set_text_scale ll text_scale;
        Some ll
  in
  if Option.is_none labels then Chunk_loader.set_labels loader false;
  (* labelhide=0: the labels not hidden when they come too close while zooming out
     below their step (Label_layer.set_hide, December 17, 2026). *)
  (match (param "labelhide", labels) with
  | Some "0", Some ll -> Label_layer.set_hide ll false
  | _ -> ());
  (* Label worker (December 16, 2026; on by default, labelworker=0 to run on the
     main thread): already initialized before Chunk_renderer.create above so
     manifest parsing overlaps with WebGL shader linking. *)
  (match (early_label_remote, labels) with
  | Some r, Some ll ->
      on_label_width := Label_layer.seed_width ll;
      Chunk_loader.set_remote_labels loader true;
      Label_layer.set_check_widths ll
        (match param "labelworkercheck" with Some "1" -> true | _ -> false);
      Label_layer.set_remote_draw ll worker_draws;
      Label_layer.set_remote_pre ll
        (match param "labelworkerpre" with Some "0" -> false | _ -> true);
      Label_layer.set_remote ll r
        ~source:(fun () -> Chunk_loader.label_request loader)
        ~on_fallback:(fun () ->
          Chunk_loader.set_remote_labels loader false;
          on_change ());
      Option.iter (Label_layer.set_icon_paths ll) !early_icons;
      early_icons := None
  | None, Some ll ->
      Option.iter (Label_layer.set_icon_paths ll) !early_icons;
      early_icons := None
  | _ -> ());
  let info =
    Printf.sprintf
      "%s: %.0f kB manifest, %d chunks (%.1f MB) · fetch %.0f ms · read %.1f ms\n\
       %s"
      url
      (float buf##.byteLength /. 1e3)
      (Array.length m.chunks)
      (m.data_length /. 1048576.)
      fetch_ms read_ms (Gl.renderer_name gl)
  in
  let zero_copy =
    Js.Unsafe.inject
      (Js.wrap_callback (fun () ->
           Js.bool (Chunk_loader.stats loader).zero_copy))
  in
  let make_tilt () =
    match (relief, dem_urls) with
    | None, _ | _, [] -> None
    | Some _, urls ->
        Option.map
          (fun view ->
            {
              view;
              middle =
                lazy
                  (Relief.create gl ~labels:false ~store:!Offline.store ~urls
                     ~capacity:160 ~on_change);
              distant =
                Array.init 3 (fun _ ->
                    lazy
                      (let ld = afar_loader () in
                       Chunk_loader.share_budget ~from:loader ld;
                       ( ld,
                         Relief.create gl ~labels:false ~store:!Offline.store
                           ~urls ~capacity:128 ~on_change )));
              dense_buildings = false;
              in_motion = false;
              last_cam = None;
              last_cam_ms = 0.;
              distant_rr = 0;
            })
          (Terrain_view.create gl)
  in
  let a =
    start ~theme ~theme_auto ~routes ~text_scale ~metro ~chunk_budget:budget
      ~make_tilt ~initial_pitch ?labels ?relief hud ~url
      ~scene:(Chunked (renderer, loader))
      ~gl ~canvas ~frame:m.frame
      ~background:(Chunk_renderer.background renderer)
      ~info
      ~overlays:(Chunk_renderer.overlays renderer)
      ~zero_copy ~routing
  in
  app := Some a;
  install_context_loss a;
  (* M8: the manifest's chunks for the offline store, named regions CTA and drawer. *)
  Offline.register_map ~url pages;
  let installed = now () in
  let overlay =
    Region_overlay.create gl (Chunk_renderer.line renderer) ~request:(fun () ->
        request_frame a)
  in
  if not Marks.hidden then a.regions <- Some overlay;
  let update_cta, toggle_drawer, here =
    Offline.install_regions ~overlay ~on_toast:a.toast
      ~idle:(fun () ->
        Chunk_loader.settled loader
        && (not (Motion.active a.motion))
        &&
        match a.route with
        | Some r -> Route_ui.pending r = 0
        | None ->
            (* The routing comes once the map is shown, if there is one. *)
            now () -. installed >. 15_000.)
      ~on_focus:(fun box ->
        if Array.length box = 4 then begin
          Motion.stop a.motion;
          Location.on_user_pan a.location;
          let min_x = Mercator.x_of_lon box.(0) -. m.frame.origin_x
          and min_y = Mercator.y_of_lat (clamp_lat box.(1)) -. m.frame.origin_y
          and max_x = Mercator.x_of_lon box.(2) -. m.frame.origin_x
          and max_y =
            Mercator.y_of_lat (clamp_lat box.(3)) -. m.frame.origin_y
          in
          Camera.fit a.cam ~min_x ~min_y ~max_x ~max_y;
          a.schedule_save ();
          request a
        end)
      ~fallback:(fallback a loader) ~cam:a.cam ~map_url:url ~data_url
      ~open_routing pages
      ~dem:(Option.map Relief.directory relief)
      ~routing:(fun () -> Option.map Route_ui.routing a.route)
      ()
  in
  a.update_offline_cta <- update_cta;
  a.toggle_offline <- toggle_drawer;
  a.offline_here <- here;
  (match (!Offline.store, a.offline_btn) with
  | Some _, Some btn -> btn##.style##.display := Js.string ""
  | _ -> ());
  update_cta ();
  (* A new build of the app alone is no reason to wait for a slow network. *)
  (Notice.before_reload :=
     fun () -> save_resume a ~newest:(Offline.newer_map ()));
  Offline.set_on_later (function
    | Some version
      when (not !interacted)
           && Option.is_none (param "bench")
           && Offline.claim_switch version ->
        (Notice.before_reload :=
           fun () -> save_resume a ~newest:true ~kept:version);
        Notice.reload ()
    | _ -> a.update_ready (Tr.s "New map version"));
  a

(* Looks for a newer build now, then when the user comes back to the page, at most once
   an hour: an installed app may stay open for days. *)
let keep_up_to_date () =
  let last = ref (now ()) in
  Offline.check_update ();
  ignore
    (Dom_html.addEventListener document
       (Dom_html.Event.make "visibilitychange")
       (Dom_html.handler (fun _ ->
            let hidden =
              Js.to_bool (Js.Unsafe.get document (Js.string "hidden"))
            in
            if (not hidden) && now () -. !last >. 3_600_000. then begin
              last := now ();
              Offline.check_update ()
            end;
            Js._true))
       Js._false)

(* Calls [k] once the view's chunks are drawn, or after 10 s. *)
let when_shown app k =
  let t0 = now () in
  let shown () =
    match app.scene with
    | Pack _ -> true
    | Chunked (_, l) -> Chunk_loader.settled l
  in
  let rec poll () =
    ignore
      (window##setTimeout
         (Js.wrap_callback (fun () ->
              if shown () || now () -. t0 >. 10000. then k () else poll ()))
         (Js.float 100.))
  in
  poll ()

let load_tricodec ~chunked =
  match (chunked, param "decoder") with
  | false, _ | _, Some ("ocaml" | "bytes") -> Promise.resolve ()
  | _ ->
      fetch_buffer
        (Option.value (param "tricodec")
           ~default:(deployed "data/tricodec.wasm"))
      |> Promise.then_ (fun buf ->
          Tri_wasm.compile buf
          |> Promise.then_ (fun m ->
              Tri_wasm.instantiate_module m |> Promise.map (fun t -> (t, m))))
      |> Promise.map (fun pair -> tricodec := Some pair)
      |> Promise.catch (fun _ -> Promise.resolve ())

(* The routing runtime and pack, instantiated and opened, with a line for the HUD.
   [routing=URL] names the pack and must load; [routing=0] disables routing. Without the
   parameter, the pack next to the map pack (same name, extension [.routing]) is used
   when it is there, and the page is the plain viewer otherwise. *)
let rec load_routing ?patient ~pack () =
  match param "routing" with
  | Some "0" -> Promise.resolve None
  | None ->
      let stem = Filename.remove_extension pack in
      load_routing_from ?patient (stem ^ ".rcells")
      |> Promise.catch (fun _ ->
          load_routing_from (stem ^ ".routing")
          |> Promise.catch (fun _ -> Promise.resolve None))
  | Some url -> load_routing_from url

and load_routing_from ?patient url =
  let wasm = routing_wasm () in
  let t0 = now () in
  Promise.all
    [
      fetch_buffer wasm;
      Offline.fetch_manifest ?patient url (* M8: or the stored copy *);
    ]
  |> Promise.then_ (function
    | [ w; p ] ->
        let fetch_ms = now () -. t0 in
        Routing.instantiate w
        |> Promise.then_ (fun exports ->
            let t1 = now () in
            (* A pack refused (an older format...): its message, not an OCaml exception
                   the page's handler can only show as "[object WebAssembly.Exception]". *)
            (match Routing.open_any ?store:!Offline.store exports p ~url with
              | r -> r
              | exception (Container.Format_error m | Failure m) ->
                  Promise.reject
                    (Promise.error_of_any
                       (Js.Unsafe.inject
                          (new%js Js.error_constr (Js.string (url ^ ": " ^ m))))))
            |> Promise.map (fun r ->
                Offline.register_routing ~url r;
                let open_ms = now () -. t1 in
                Some
                  ( r,
                    Printf.sprintf
                      "%s: %.0f kB, wasm %.0f kB · fetch %.0f ms · open %.1f \
                       ms · %d kB allocated"
                      url
                      (float p##.byteLength /. 1e3)
                      (float w##.byteLength /. 1e3)
                      fetch_ms open_ms
                      (Routing.runtime_bytes r / 1000) )))
    | _ -> assert false)

let () =
  Js.Unsafe.set Js.Unsafe.global (Js.string "__map")
    (Js.Unsafe.obj [| ("ready", Js.Unsafe.inject Js._false) |]);
  watch_interaction ();
  let hud = Hud.create () in
  let chunked, url =
    match (param "map", param "pack") with
    | Some m, _ -> (true, m)
    | None, Some p -> (false, p)
    | None, None -> (true, "data/france.map")
  in
  let is name v = Option.equal String.equal (param name) (Some v) in
  if
    chunked
    && (not (is "labelworker" "0"))
    && (not (is "labels" "0"))
    && not (is "labelworkerearly" "0")
  then
    label_worker :=
      Label_remote.prestart ~js:worker_js ~fail:(param "labelworkerfail");
  if
    chunked
    && (not (is "decodeworker" "0"))
    && (not (is "decoder" "ocaml"))
    && not (is "decoder" "bytes")
  then
    decode_prestarted :=
      Decode_worker.prestart ~count:(decode_worker_count ()) ();
  let t0 = now () in
  let guard f x =
    try f x with
    | Container.Format_error m ->
        discard_prestarted_workers ();
        fail hud ("invalid pack: " ^ m)
    | Failure m | Gl.Error m ->
        discard_prestarted_workers ();
        fail hud m
    | e ->
        discard_prestarted_workers ();
        fail hud (Printf.sprintf "%s" (Printexc.to_string e))
  in
  (* Start OPFS store, manifest fetch, routing fetch, and tricodec compile all
     in parallel; Offline.fetch_manifest awaits Offline.start internally before
     writing/falling back to the store. *)
  Offline.want_newest :=
    Option.fold ~none:false ~some:(fun r -> r.r_newest) resumed;
  Offline.just_kept := Option.bind resumed (fun r -> r.r_kept);
  ignore (Offline.start param : unit Promise.t);
  let map =
    Offline.fetch_manifest url |> Promise.map (fun buf -> (buf, now () -. t0))
  in
  (* Asked for by the URL: there when the map starts. Else once the map is shown,
     which does not wait for it. *)
  let late_routing =
    chunked
    && List.for_all Option.is_none
         [ param "routing"; start_route (); param "bench" ]
  in
  let routing =
    if late_routing then Promise.resolve None else load_routing ~pack:url ()
  in
  ignore
    (Promise.all
       [
         Promise.map (fun m -> `Map m) map;
         Promise.map (fun r -> `Routing r) routing;
         Promise.map (fun () -> `Tricodec) (load_tricodec ~chunked);
       ]
    |> Promise.map
         (guard (function
           | [ `Map (buf, fetch_ms); `Routing routing; `Tricodec ] ->
               if chunked then begin
                 let app = start_map hud url buf ~fetch_ms ~routing in
                 when_shown app (fun () ->
                     app.map_shown ();
                     (if late_routing then
                        load_routing ~patient:true ~pack:url ()
                        |> Promise.map (Option.iter (attach_late app))
                      else Promise.resolve ())
                     |> Promise.map keep_up_to_date
                     |> ignore)
               end
               else begin
                 discard_prestarted_workers ();
                 start_pack hud url buf ~fetch_ms ~routing
               end
           | _ -> assert false))
    |> Promise.catch (fun e ->
        discard_prestarted_workers ();
        let text =
          Js.Unsafe.fun_call Js.Unsafe.global##._String
            [| Promise.error_to_any e |]
        in
        fail hud (Printf.sprintf "loading %s: %s" url (Js.to_string text));
        Promise.resolve ()))
