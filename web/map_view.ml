open Js_of_ocaml
open Map_format

type position = { lon : float; lat : float }
type insets = { top : float; right : float; bottom : float; left : float }

type theme = Map_theme.t =
  | General
  | Outdoor
  | Cycling
  | Dark
  | Calm
  | Calm_dark

type font = { regular : string list; bold : string list }

type view = {
  centre : position;
  zoom : float;
  south_west : position;
  north_east : position;
}

type element = Node | Way | Relation
type place = { element : element; id : int64; name : string; at : position }
type target = Place of place | Alternative of int | Ground of position
type cycling_style = Fast | Balanced | Quiet
type profile = Foot | Bicycle of cycling_style | Car
type line_colours = { inside : int; edge : int }
type route_colours = { first : line_colours; others : line_colours }
type route = { duration : float; length : float; path : position array }
type itinerary = { route : route; alternatives : route list }
type failure = Route_query.failure = No_route | Data_unavailable

type lines = {
  main : (float * float) array;
  others : (float * float) array list;
}
(** An itinerary in the frame of the map. *)

type t = {
  container : Dom_html.divElement Js.t;
  canvas : Dom_html.canvasElement Js.t;
  files : Map_engine.files;
  frame : Map_pack.frame;
  cam : Camera.t;
  motion : Motion.t;
  mutable engine : Map_engine.t option;  (** [None] without a context. *)
  gestures : Gestures.t;
  mutable theme : theme;
  mutable insets : insets;
  mutable scheduled : bool;  (** The next frame. *)
  mutable check_size : bool;  (** It may have changed since the last frame. *)
  markers_layer : Dom_html.divElement Js.t;
  mutable markers : (position * Dom_html.element Js.t) list;
  mutable lines : lines option;  (** The itinerary shown. *)
  mutable route_colours : Route_lines.colours;
  mutable alternative_colours : Route_lines.colours;
  mutable hidden : place option;  (** Its name is not written. *)
  mutable routing : Routing.t Promise.t option;  (** Once asked for. *)
  mutable at_rest : Dom_html.timeout_id_safe option;
      (** Waits for the end of the movement. *)
  mutable to_tell : Dom_html.timeout_id_safe option;
      (** A tap or a long press that may still be taken back. *)
  mutable on_view : view -> unit;
  mutable on_tap : target -> unit;
  mutable on_long_press : position -> unit;
}

(* ---- View ---- *)

let to_frame (frame : Map_pack.frame) { lon; lat } =
  ( Mercator.x_of_lon lon -. frame.origin_x,
    Mercator.y_of_lat lat -. frame.origin_y )

let of_frame (frame : Map_pack.frame) (x, y) =
  {
    lon = Mercator.lon_of_x (x +. frame.origin_x);
    lat = Mercator.lat_of_y (y +. frame.origin_y);
  }

(* The middle of the part that is not covered, on the screen. *)
let middle (cam : Camera.t) { top; right; bottom; left } =
  ((left +. cam.width -. right) /. 2., (top +. cam.height -. bottom) /. 2.)

let position_at t point = of_frame t.frame (Camera.of_screen t.cam point)

let view t =
  let cam = t.cam and { top; right; bottom; left } = t.insets in
  {
    centre = position_at t (middle cam t.insets);
    zoom = cam.zoom;
    south_west = position_at t (left, cam.height -. bottom);
    north_east = position_at t (cam.width -. right, top);
  }

(* The view changes: it is told once nothing has moved for a moment. *)
let rec view_changes t =
  Option.iter Dom_html.clearTimeout t.at_rest;
  let rest () =
    t.at_rest <- None;
    if t.gestures.gesturing || Motion.active t.motion then view_changes t
    else t.on_view (view t)
  in
  t.at_rest <- Some (Dom_html.setTimeout rest 100.)

let on_view t handler = t.on_view <- handler

let set_insets t insets =
  t.insets <- insets;
  view_changes t

(* ---- Markers ---- *)

(* The application may move one elsewhere. *)
let is_here t element =
  Js.Opt.strict_equals element##.parentNode
    (Js.some (t.markers_layer :> Dom.node Js.t))

(* The middle of its bottom edge is on its position. *)
let place_marker t (position, element) =
  if is_here t element then
    let x, y = Camera.to_screen t.cam (to_frame t.frame position) in
    element##.style##.transform
    := Js.string
         (Printf.sprintf "translate(%.2fpx, %.2fpx) translate(-50%%, -100%%)" x
            y)

let set_markers t markers =
  let stays element =
    List.exists (fun (_, other) -> Js.strict_equals other element) markers
  in
  List.iter
    (fun (_, element) ->
      if is_here t element && not (stays element) then
        Dom.removeChild t.markers_layer element)
    t.markers;
  List.iter
    (fun (_, element) ->
      if not (is_here t element) then begin
        let style = element##.style in
        style##.position := Js.string "absolute";
        style##.top := Js.string "0";
        style##.left := Js.string "0";
        style##.pointerEvents := Js.string "auto";
        Dom.appendChild t.markers_layer element
      end)
    markers;
  t.markers <- markers;
  List.iter (place_marker t) markers

(* ---- Drawing ---- *)

(* A container out of the page has no size: the map keeps the one it had. *)
let resize t =
  let { container; cam; canvas; _ } = t in
  if t.check_size && container##.clientWidth > 0 && container##.clientHeight > 0
  then begin
    t.check_size <- false;
    let width = float container##.clientWidth
    and height = float container##.clientHeight in
    if cam.width <>. width || cam.height <>. height then view_changes t;
    cam.width <- width;
    cam.height <- height;
    cam.dpr <- Js.to_float Dom_html.window##.devicePixelRatio;
    let pixels length = int_of_float (Float.round (length *. cam.dpr)) in
    let width = pixels width and height = pixels height in
    if canvas##.width <> width then canvas##.width := width;
    if canvas##.height <> height then canvas##.height := height
  end

let rec render t =
  resize t;
  (* The names are those of this zoom: only a tilted map keeps them for a while. *)
  t.cam.label_zoom <- t.cam.zoom;
  Option.iter (draw t) t.engine;
  List.iter (place_marker t) t.markers

and draw t { Map_engine.gl; renderer; loader; labels; _ } =
  let _, prepare =
    Flat_view.draw ~budget:8. ~labels ~motion:t.motion renderer loader t.cam
  in
  gl##flush;
  if prepare () || Label_layer.animating labels then request t

and request t =
  if not t.scheduled then begin
    t.scheduled <- true;
    Frame_clock.request (fun time ->
        t.scheduled <- false;
        let moving = Motion.step t.motion time in
        render t;
        if moving then request t)
  end

(* ---- Movement ---- *)

let now () = Js.to_float Performance.performance##now

(* Moves this point of the frame to the middle of the part that is not covered. *)
let go t ~zoom (x, y) =
  let cam = t.cam and zoom = Camera.clamp_zoom zoom in
  let mx, my = middle cam t.insets and scale = Mercator.pixels_per_unit ~zoom in
  let cx = x -. ((mx -. (cam.width /. 2.)) /. scale)
  and cy = y +. ((my -. (cam.height /. 2.)) /. scale) in
  (* From afar at once: all that is on the way would be fetched for nothing. *)
  let distance =
    Float.hypot (cx -. cam.cx) (cy -. cam.cy)
    *. Float.min scale (Camera.pixels_per_unit cam)
  in
  let near = distance <. 3. *. Float.max cam.width cam.height in
  Motion.move_to t.motion ~time:(now ())
    ~duration_ms:(if near then 400. else 0.)
    ~cx ~cy ~zoom;
  view_changes t;
  request t

(* As {!Camera.pan}, smoothly. *)
let pan t ~dx ~dy =
  Motion.finish t.motion;
  let cam = t.cam in
  let scale = Camera.pixels_per_unit cam in
  Motion.move_to t.motion ~time:(now ()) ~duration_ms:150.
    ~cx:(cam.cx -. (dx /. scale))
    ~cy:(cam.cy +. (dy /. scale))
    ~zoom:cam.zoom;
  view_changes t;
  request t

let fly_to t ?(zoom = Motion.target_zoom t.motion) position =
  go t ~zoom (to_frame t.frame position)

let fit t positions =
  match List.map (to_frame t.frame) positions with
  | [] -> ()
  | (x, y) :: others ->
      let min_x, min_y, max_x, max_y =
        List.fold_left
          (fun (min_x, min_y, max_x, max_y) (x, y) ->
            ( Float.min min_x x,
              Float.min min_y y,
              Float.max max_x x,
              Float.max max_y y ))
          (x, y, x, y) others
      in
      (* A marker stands above its position, and needs some room. *)
      let margin = 60. in
      let room size before after =
        Float.max 50. (size -. before -. after -. (2. *. margin))
      in
      let { top; right; bottom; left } = t.insets in
      let scale =
        Float.min
          (room t.cam.width left right /. (max_x -. min_x))
          (room t.cam.height top bottom /. (max_y -. min_y))
      in
      let zoom = Float.min 17. (Mercator.zoom_of_pixels_per_unit scale) in
      go t ~zoom ((min_x +. max_x) /. 2., (min_y +. max_y) /. 2.)

let zoom_by t levels =
  (* Not from the middle of a move. *)
  if Motion.gliding t.motion then Motion.finish t.motion;
  Motion.zoom_by t.motion ~time:(now ()) (middle t.cam t.insets) levels;
  view_changes t;
  request t

(* Instead of a rejection, that the console tells. *)
let or_else value promise =
  Promise.catch
    (fun error ->
      Console.console##error (Promise.error_to_any error);
      Promise.resolve value)
    promise

(* ---- Routes ---- *)

let profile_name = function
  | Foot -> "foot"
  | Bicycle Fast -> "bicycle_fast"
  | Bicycle Balanced -> "bicycle"
  | Bicycle Quiet -> "bicycle_safe"
  | Car -> "car"

(* The roads are next to the map, with the same name. *)
let load_routing { Map_engine.data; assets; _ } =
  let url = Filename.remove_extension data ^ ".rcells" in
  Fetching.both
    (Fetching.buffer (Filename.concat assets "routing.wasm")
    |> Promise.then_ Routing.instantiate)
    (Fetching.buffer url)
  |> Promise.then_ (fun (exports, pack) ->
      Fetching.reading (fun () -> Routing.open_any exports pack ~url))

(* After a failure, the next request tries again. *)
let routing t =
  match t.routing with
  | Some routing -> routing
  | None ->
      let routing = load_routing t.files in
      t.routing <- Some routing;
      Promise.catch
        (fun error ->
          t.routing <- None;
          Promise.reject error)
        routing

(* From elsewhere, the nearest road of the map would be far away. *)
let on_map t position =
  let x, y = to_frame t.frame position in
  let { Map_pack.min_x; min_y; max_x; max_y; _ } = t.frame in
  min_x <=. x && x <=. max_x && min_y <=. y && y <=. max_y

let find routing ~metric ~origin ~destination =
  let frame = (Routing.header routing).h_frame in
  let route { Route_query.duration; length; line } =
    { duration; length; path = Array.map (of_frame frame) line }
  in
  Route_query.find routing ~metric ~origin:(to_frame frame origin)
    ~destination:(to_frame frame destination)
  |> Promise.map
       (Result.map (fun { Route_query.route = best; alternatives } ->
            { route = route best; alternatives = List.map route alternatives }))

let itinerary t profile ~origin ~destination =
  if not (on_map t origin && on_map t destination) then
    Promise.resolve (Error Data_unavailable)
  else
    routing t
    |> Promise.then_ (fun routing ->
        let name = profile_name profile in
        match
          Array.find_index (String.equal name)
            (Routing.header routing).h_profiles
        with
        | Some metric -> find routing ~metric ~origin ~destination
        | None -> Fetching.reject ("routing: no profile " ^ name))
    |> or_else (Error Data_unavailable)

let draw_line renderer layer batches ~on_align line =
  let points = Array.length line in
  let xy = new%js Typed_array.float32Array (2 * points) in
  let set i v = Typed_array.set xy i (Js.number_of_float v) in
  Array.iteri
    (fun i (x, y) ->
      set (2 * i) x;
      set ((2 * i) + 1) y)
    line;
  Overlay.set_route
    (Chunk_renderer.overlays renderer)
    layer xy ~points ~smooth:true ~on_align batches

let apply_lines t { Map_engine.renderer; route_layer; alternative_layers; _ } =
  let main, others =
    match t.lines with
    | None -> (None, [])
    | Some { main; others } -> (Some main, others)
  in
  let draw layer batches = function
    | Some line ->
        draw_line renderer layer batches ~on_align:(fun () -> request t) line
    | None -> Overlay.clear_route layer
  in
  draw route_layer (Route_lines.route t.route_colours) main;
  List.iteri
    (fun rank layer ->
      draw layer
        (Route_lines.alternative t.alternative_colours)
        (List.nth_opt others rank))
    alternative_layers;
  request t

let show_itinerary t itinerary =
  let line route = Array.map (to_frame t.frame) route.path in
  t.lines <-
    Option.map
      (fun { route; alternatives } ->
        let others = List.take Route_query.max_alternatives alternatives in
        { main = line route; others = List.map line others })
      itinerary;
  Option.iter (apply_lines t) t.engine

let set_route_colours t { first; others } =
  let colours { inside; edge } : Route_lines.colours =
    { inline = Theme_base.hex inside; casing = Theme_base.hex edge }
  in
  t.route_colours <- colours first;
  t.alternative_colours <- colours others;
  Option.iter (apply_lines t) t.engine

(* ---- What the user touches ---- *)

let on_tap t handler = t.on_tap <- handler
let on_long_press t handler = t.on_long_press <- handler
let osm_type = function Node -> 0 | Way -> 1 | Relation -> 2

let element = function
  | 0 -> Some Node
  | 1 -> Some Way
  | 2 -> Some Relation
  | _ -> None

let place t (label : Label_layer.picked) =
  match (label.style, element label.osm_type) with
  | _ when label.line -> None
  | ("housenumber" | "motorway_junction"), _ | _, None -> None
  | _, Some element ->
      Some
        {
          element;
          id = Int64.of_float label.id;
          (* It may be written on several lines. *)
          name = String.map (function '\n' -> ' ' | c -> c) label.text;
          at = of_frame t.frame (label.x, label.y);
        }

let apply_hidden t { Map_engine.labels; _ } =
  Label_layer.set_unwritten labels
    (Option.map
       (fun { element; id; _ } -> (osm_type element, Int64.to_float id))
       t.hidden);
  request t

let hide_name t place =
  t.hidden <- place;
  Option.iter (apply_hidden t) t.engine

let place_at t point =
  let ( let* ) = Option.bind in
  let* { Map_engine.labels; _ } = t.engine in
  let* label = Label_layer.pick labels t.cam point in
  place t label

let alternative_at t ~touch point =
  let line xy : Polyline.t =
    { points = Array.length xy; point = Array.get xy }
  in
  Option.bind t.lines (fun { main; others } ->
      Route_lines.alternative_at t.cam ~touch ~route:(line main)
        (List.mapi (fun rank xy -> (rank, line xy)) others)
        point)

let target t ~touch point =
  match alternative_at t ~touch point with
  | Some rank -> Alternative rank
  | None -> (
      match place_at t point with
      | Some place -> Place place
      | None -> Ground (position_at t point))

let take_back t =
  Option.iter Dom_html.clearTimeout t.to_tell;
  t.to_tell <- None

let tell_later t ~delay_ms tell =
  take_back t;
  t.to_tell <- Some (Dom_html.setTimeout tell delay_ms)

let on target event f =
  ignore
    (Dom_html.addEventListener target event
       (Dom_html.handler (fun event ->
            f event;
            Js._true))
       Js._false)

(* The gestures keep the presses of a mouse from the browser, that would give the focus.
   Not before their end: a phone then hides its keyboard, and the map changes size. *)
let focus (canvas : Dom_html.canvasElement Js.t) =
  let options : Dom_html.focusOptions Js.t =
    Js.Unsafe.obj
      [|
        ("preventScroll", Js.Unsafe.inject Js._true);
        ("focusVisible", Js.Unsafe.inject Js._false);
      |]
  in
  canvas##focus_options options

type move = Pan of { dx : float; dy : float } | Zoom of float

let move_of_key = function
  | "ArrowLeft" -> Some (Pan { dx = 120.; dy = 0. })
  | "ArrowRight" -> Some (Pan { dx = -120.; dy = 0. })
  | "ArrowUp" -> Some (Pan { dx = 0.; dy = 120. })
  | "ArrowDown" -> Some (Pan { dx = 0.; dy = -120. })
  | "+" | "=" -> Some (Zoom 1.)
  | "-" | "_" -> Some (Zoom (-1.))
  | _ -> None

let listen_keyboard t =
  on t.canvas Dom_html.Event.keydown (fun event ->
      let is_shortcut =
        List.exists Js.to_bool
          [ event##.ctrlKey; event##.altKey; event##.metaKey ]
      in
      if not (is_shortcut || t.gestures.gesturing) then
        Option.bind
          (Js.Optdef.to_option event##.key)
          (fun key -> move_of_key (Js.to_string key))
        |> Option.iter (fun move ->
            Dom.preventDefault event;
            match move with
            | Pan { dx; dy } -> pan t ~dx ~dy
            | Zoom levels -> zoom_by t levels))

let listen t =
  listen_keyboard t;
  Gestures.install ~turns:false ~canvas:t.canvas ~cam:t.cam ~motion:t.motion
    t.gestures
    {
      redraw = (fun () -> request t);
      on_pan = ignore;
      on_view = (fun () -> view_changes t);
      on_release = (fun () -> focus t.canvas);
      (* It may be the first of two, that zoom. *)
      on_click =
        (fun ~touch point ->
          let target = target t ~touch point in
          tell_later t ~delay_ms:Gestures.double_tap_ms (fun () ->
              t.on_tap target));
      (* When the page is late, the finger may have moved already. *)
      on_long_press =
        (fun point ->
          let position = position_at t point in
          tell_later t ~delay_ms:50. (fun () -> t.on_long_press position));
      on_undo = (fun () -> take_back t);
      on_hover = ignore;
      grip = (fun ~mouse:_ _ -> None);
    }

(* ---- Theme ---- *)

let apply_theme t { Map_engine.renderer; labels; _ } =
  Chunk_renderer.set_theme renderer t.theme;
  Label_layer.set_theme labels t.theme;
  Label_layer.set_routes labels
    (Map_theme.shows_routes t.theme Map_theme.theme_routes);
  request t

let set_theme t theme =
  t.theme <- theme;
  Option.iter (apply_theme t) t.engine

(* ---- The engine ---- *)

let start_engine t =
  let engine =
    Map_engine.create t.files t.canvas ~on_change:(fun () -> request t)
  in
  t.engine <- Some engine;
  apply_theme t engine;
  apply_lines t engine;
  apply_hidden t engine

(* A phone short of memory or a driver that restarts takes the context back, with all that
   was made of it. *)
let survive_context_loss t =
  on t.canvas (Dom_html.Event.make "webglcontextlost") (fun event ->
      (* Else the browser never gives it back. *)
      Dom.preventDefault event;
      Gl.report "WebGL context lost";
      Option.iter Map_engine.stop t.engine;
      t.engine <- None);
  on t.canvas (Dom_html.Event.make "webglcontextrestored") (fun _ ->
      try start_engine t with Failure message -> Gl.report message)

(* ---- The page ---- *)

(* WebKit forgets the picture of a canvas that is moved, even within the page. The
   observer is called before the next picture of the page. *)
let redraw_when_moved t =
  let has_container (record : MutationObserver.mutationRecord Js.t) =
    List.exists
      (fun node -> Js.to_bool (node##contains (t.container :> Dom.node Js.t)))
      (Dom.list_of_nodeList record##.addedNodes)
  in
  ignore
    (MutationObserver.observe ~node:Dom_html.document ~child_list:true
       ~subtree:true
       ~f:(fun records _ ->
         if Array.exists has_container (Js.to_array records) then request t)
       ()
      : MutationObserver.mutationObserver Js.t)

let follow_size t =
  let resized () =
    t.check_size <- true;
    request t
  in
  ignore
    (ResizeObserver.observe ~node:t.container ~f:(fun _ _ -> resized ()) ()
      : ResizeObserver.resizeObserver Js.t);
  (* On another screen, the size may stay and only the density of the pixels change. *)
  on Dom_html.window Dom_html.Event.resize (fun _ -> resized ())

(* ---- Creation ---- *)

let prefers_reduced_motion () =
  Js.to_bool
    (Dom_html.window##matchMedia (Js.string "(prefers-reduced-motion: reduce)"))##.
    matches

(* Fills the container, over what is there. *)
let add_layer container (layer : #Dom_html.element Js.t) =
  let style = layer##.style in
  style##.position := Js.string "absolute";
  style##.top := Js.string "0";
  style##.left := Js.string "0";
  style##.width := Js.string "100%";
  style##.height := Js.string "100%";
  Dom.appendChild container layer

(* The fingers do not scroll the page. *)
let keep_touches (element : #Dom_html.element Js.t) =
  ignore
    (element##.style##setProperty
       (Js.string "touch-action") (Js.string "none") Js.undefined)

let new_canvas () =
  let canvas = Dom_html.createCanvas Dom_html.document in
  keep_touches canvas;
  canvas##.tabIndex := 0;
  (* The mark of the focus, inside: the map may fill the page. *)
  canvas##.style##.outlineOffset := Js.string "-3px";
  canvas

let new_markers_layer () =
  let layer = Dom_html.createDiv Dom_html.document in
  keep_touches layer;
  layer##.style##.overflow := Js.string "hidden";
  layer##.style##.pointerEvents := Js.string "none";
  layer

(* The map is better without its font than not at all. *)
let load_font = function
  | None -> Promise.resolve None
  | Some { regular; bold } ->
      let contents files = Promise.all (List.map Fetching.buffer files) in
      Fetching.both (contents regular) (contents bold)
      |> Promise.then_ (fun (regular, bold) ->
          let font = { Map_font.regular; bold } in
          Map_font.load font |> Promise.map (fun () -> Some font))
      |> or_else None

let start files ~theme ~insets ~centre ~zoom container =
  let canvas = new_canvas () in
  let cam = Camera.create () in
  let { Map_manifest.frame; _ } = Map_pages.manifest files.Map_engine.pages in
  let { Map_pack.min_x; min_y; max_x; max_y; _ } = frame in
  let motion =
    Motion.create cam
      ~extent:(min_x, min_y, max_x, max_y)
      { Inertia.default with enabled = not (prefers_reduced_motion ()) }
  in
  let t =
    {
      container;
      canvas;
      files;
      frame;
      cam;
      motion;
      engine = None;
      gestures = Gestures.create ();
      theme;
      insets;
      scheduled = false;
      check_size = true;
      markers_layer = new_markers_layer ();
      markers = [];
      lines = None;
      route_colours = Route_lines.route_colours;
      alternative_colours = Route_lines.alternative_colours;
      hidden = None;
      routing = None;
      at_rest = None;
      to_tell = None;
      on_view = ignore;
      on_tap = ignore;
      on_long_press = ignore;
    }
  in
  start_engine t;
  survive_context_loss t;
  add_layer container canvas;
  add_layer container t.markers_layer;
  resize t;
  cam.zoom <- Camera.clamp_zoom zoom;
  Camera.hold cam (to_frame frame centre) (middle cam insets);
  follow_size t;
  redraw_when_moved t;
  listen t;
  Over_map.install t.markers_layer ~canvas ~motion;
  t

let no_insets = { top = 0.; right = 0.; bottom = 0.; left = 0. }

let create ?font ?(icon_scale = 1.) ?(insets = no_insets) ~data ~assets ~theme
    ~centre ~zoom container =
  (* The address of the page changes, not these. *)
  let data = Store.absolute data and assets = Store.absolute assets in
  Map_engine.fetch ~data ~assets ~font:(load_font font) ~icon_scale
  |> Promise.then_ (fun files ->
      Fetching.reading (fun () ->
          Promise.resolve (start files ~theme ~insets ~centre ~zoom container)))
