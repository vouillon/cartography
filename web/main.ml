(* The viewer: fetches a map pack, draws it, pans and zooms; with a routing pack
   (M7), routes between clicked points.

   URL parameters: [pack] (default data/monaco.pack), [view=lon,lat,zoom] (default: the
   whole extent), [routing] (a routing pack: enables routing), [wasm] (the routing
   runtime, default data/routing.wasm), [profile] (car, bicycle, foot),
   [route=lon,lat;lon,lat]. [window.__map] is a debug and test hook (see
   web/README.md). *)

open Js_of_ocaml
open Map_format

let window = Dom_html.window
let document = Dom_html.document
let now () = Js.to_float (Performance.performance##now)

type app = {
  canvas : Dom_html.canvasElement Js.t;
  cam : Camera.t;
  renderer : Renderer.t;
  pack : Map_pack.t;
  hud : Hud.t;
  info : string;
  mutable stats : Renderer.stats;
  mutable scheduled : bool;
  mutable route : Route_ui.t option;
}

(* ---- Drawing ---- *)

let resize app =
  let c = app.cam in
  c.width <- float app.canvas##.clientWidth;
  c.height <- float app.canvas##.clientHeight;
  c.dpr <- Js.to_float window##.devicePixelRatio;
  let w = int_of_float (Float.round (c.width *. c.dpr))
  and h = int_of_float (Float.round (c.height *. c.dpr)) in
  if app.canvas##.width <> w then app.canvas##.width := w;
  if app.canvas##.height <> h then app.canvas##.height := h

let render app =
  resize app;
  let t0 = now () in
  app.stats <- Renderer.draw app.renderer app.cam;
  Hud.record_frame app.hud (now () -. t0);
  let lines = match app.route with Some r -> Route_ui.hud_lines r | None -> [] in
  Hud.show ~lines app.hud ~zoom:app.cam.zoom app.stats ~info:app.info

(* Redraws at the next animation frame, once, only when something changed. *)
let request app =
  if not app.scheduled then begin
    app.scheduled <- true;
    ignore
      (window##requestAnimationFrame
         (Js.wrap_callback (fun _ ->
              app.scheduled <- false;
              render app)))
  end

(* ---- Interaction: drag to pan, wheel or pinch to zoom ---- *)

let position app (e : #Dom_html.mouseEvent Js.t) =
  let r = app.canvas##getBoundingClientRect in
  (Js.to_float e##.clientX -. Js.to_float r##.left, Js.to_float e##.clientY -. Js.to_float r##.top)

(* With routing: a click (press and release within 4 pixels, not the second click of
   a double click) sets the origin, then the destination; pressing a marker drags it,
   rerouting at every move. Anything else pans and zooms as before. *)
let install_input app =
  let pointers = Hashtbl.create 4 in
  let canvas = app.canvas in
  let dragging = ref None and on_marker = ref false and down_at = ref (0., 0.) and moved = ref 0. in
  let on typ f = ignore (Dom_html.addEventListener canvas typ (Dom_html.handler f) Js._false) in
  let frame_point p = Camera.of_screen app.cam p in
  on Dom_html.Event.pointerdown (fun e ->
      canvas##setPointerCapture e##.pointerId;
      let p = position app e in
      if Hashtbl.length pointers = 0 then begin
        down_at := p;
        moved := 0.
      end;
      (match app.route with
      | Some r when Hashtbl.length pointers = 0 -> dragging := Route_ui.marker_at r app.cam p
      | _ -> dragging := None);
      on_marker := !dragging <> None;
      Hashtbl.replace pointers e##.pointerId p;
      Js._false);
  on Dom_html.Event.pointermove (fun e ->
      let id = e##.pointerId in
      (match Hashtbl.find_opt pointers id with
      | None -> ()
      | Some (x0, y0) ->
          let ((x1, y1) as p1) = position app e in
          moved := Float.max !moved (Float.hypot (x1 -. fst !down_at) (y1 -. snd !down_at));
          (match (!dragging, app.route) with
          | Some slot, Some r ->
              let x, y = frame_point p1 in
              Route_ui.set_point r slot x y
          | _ -> (
              match Hashtbl.fold (fun k p acc -> if k = id then acc else p :: acc) pointers [] with
              | [] -> Camera.pan app.cam ~dx:(x1 -. x0) ~dy:(y1 -. y0)
              | (ox, oy) :: _ ->
                  (* Pinch: the midpoint pans, the distance zooms. *)
                  let mx0 = (x0 +. ox) /. 2. and my0 = (y0 +. oy) /. 2. in
                  let mx1 = (x1 +. ox) /. 2. and my1 = (y1 +. oy) /. 2. in
                  Camera.pan app.cam ~dx:(mx1 -. mx0) ~dy:(my1 -. my0);
                  let d0 = Float.hypot (x0 -. ox) (y0 -. oy) and d1 = Float.hypot (x1 -. ox) (y1 -. oy) in
                  if d0 > 1. && d1 > 1. then Camera.zoom_at app.cam (mx1, my1) (Float.log2 (d1 /. d0))));
          Hashtbl.replace pointers id p1;
          request app);
      Js._false);
  let up e =
    Hashtbl.remove pointers e##.pointerId;
    if Hashtbl.length pointers = 0 then dragging := None;
    Js._false
  in
  on Dom_html.Event.pointerup up;
  on Dom_html.Event.pointercancel up;
  on Dom_html.Event.click (fun e ->
      (match app.route with
      | Some r when !moved <= 4. && (Js.Unsafe.coerce e)##.detail <= 1 && not !on_marker ->
          let x, y = frame_point (position app e) in
          Route_ui.click r x y;
          request app
      | _ -> ());
      Js._false);
  on Dom_html.Event.dblclick (fun e ->
      Camera.zoom_at app.cam (position app e) 1.;
      request app;
      Js._false);
  ignore
    (Dom_html.addEventListenerWithOptions canvas Dom_html.Event.wheel ~passive:Js._false
       (Dom_html.handler (fun (e : Dom_html.wheelEvent Js.t) ->
            let dy = Js.to_float e##.deltaY in
            let dy = match e##.deltaMode with Delta_pixel -> dy | Delta_line -> dy *. 33. | Delta_page -> dy *. 800. in
            Camera.zoom_at app.cam (position app e) (-.dy /. 400.);
            request app;
            Js._false)));
  ignore
    (Dom_html.addEventListener window Dom_html.Event.resize
       (Dom_html.handler (fun _ ->
            request app;
            Js._true))
       Js._false)

(* The profile selector and a button to clear the route. *)
let install_panel app r =
  let panel = Dom_html.createDiv document in
  panel##.id := Js.string "routing";
  let select = Dom_html.createSelect document in
  select##.id := Js.string "profile";
  Array.iteri
    (fun k name ->
      let o = Dom_html.createOption document in
      o##.value := Js.string (string_of_int k);
      o##.textContent := Js.some (Js.string name);
      Dom.appendChild select o)
    (Route_ui.profile_names r);
  select##.value := Js.string (string_of_int (Route_ui.profile r));
  ignore
    (Dom_html.addEventListener select Dom_html.Event.change
       (Dom_html.handler (fun _ ->
            Route_ui.set_profile r (int_of_string (Js.to_string select##.value));
            request app;
            Js._true))
       Js._false);
  let clear = Dom_html.createButton document in
  clear##.textContent := Js.some (Js.string "clear");
  ignore
    (Dom_html.addEventListener clear Dom_html.Event.click
       (Dom_html.handler (fun _ ->
            Route_ui.clear r;
            request app;
            Js._true))
       Js._false);
  Dom.appendChild panel select;
  Dom.appendChild panel clear;
  Dom.appendChild document##.body panel

(* ---- The debug and test hook: window.__map ---- *)

let set_view app ~lon ~lat ~zoom =
  let f = app.pack.frame in
  app.cam.cx <- Mercator.x_of_lon lon -. f.origin_x;
  app.cam.cy <- Mercator.y_of_lat lat -. f.origin_y;
  app.cam.zoom <- Float.min Camera.max_zoom (Float.max Camera.min_zoom zoom)

let project app lon lat =
  let f = app.pack.frame in
  Camera.to_screen app.cam (Mercator.x_of_lon lon -. f.origin_x, Mercator.y_of_lat lat -. f.origin_y)

let unproject app px py =
  let f = app.pack.frame in
  let x, y = Camera.of_screen app.cam (px, py) in
  (Mercator.lon_of_x (x +. f.origin_x), Mercator.lat_of_y (y +. f.origin_y))

(* Draws now, then reads the drawing buffer in the same task (it is cleared once
   composited) and summarises it. *)
let pixel_stats app =
  render app;
  let gl = Renderer.gl app.renderer in
  let w = app.canvas##.width and h = app.canvas##.height in
  let px = new%js Typed_array.uint8Array (w * h * 4) in
  gl##readPixels 0 0 w h gl##._RGBA gl##._UNSIGNED_BYTE_ px;
  Gl.check gl "readPixels";
  let a = Bigarray.array1_of_genarray (Typed_array.to_genarray px) in
  let bg = app.pack.background in
  let b c = int_of_float (Float.round (c *. 255.)) in
  let br = b bg.r and bgg = b bg.g and bb = b bg.b in
  let differ = ref 0 and colours = Hashtbl.create 64 in
  for i = 0 to (w * h) - 1 do
    let r = a.{4 * i} and g = a.{(4 * i) + 1} and bl = a.{(4 * i) + 2} in
    if abs (r - br) + abs (g - bgg) + abs (bl - bb) > 12 then incr differ;
    Hashtbl.replace colours ((r lsr 3) lor ((g lsr 3) lsl 5) lor ((bl lsr 3) lsl 10)) ()
  done;
  Js.Unsafe.obj
    [|
      ("width", Js.Unsafe.inject w);
      ("height", Js.Unsafe.inject h);
      ("nonBackground", Js.Unsafe.inject (Js.float (float !differ /. float (w * h))));
      ("colours", Js.Unsafe.inject (Hashtbl.length colours));
    |]

(* Draws, then reads the colours (r, g, b) at CSS positions [[x, y], ...]. *)
let pixels app (points : Js.Unsafe.any) =
  render app;
  let gl = Renderer.gl app.renderer in
  let pts : Js.number Js.t Js.js_array Js.t Js.js_array Js.t = Js.Unsafe.coerce points in
  let px = new%js Typed_array.uint8Array 4 in
  let h = app.canvas##.height in
  let out =
    Array.init pts##.length (fun i ->
        let p = Js.Optdef.get (Js.array_get pts i) (fun () -> Js.array [||]) in
        let c j = Js.float_of_number (Js.Optdef.get (Js.array_get p j) (fun () -> Js.number_of_float 0.)) in
        let x = int_of_float (c 0 *. app.cam.dpr) and y = int_of_float (c 1 *. app.cam.dpr) in
        gl##readPixels x (h - 1 - y) 1 1 gl##._RGBA gl##._UNSIGNED_BYTE_ px;
        Js.array [| Typed_array.unsafe_get px 0; Typed_array.unsafe_get px 1; Typed_array.unsafe_get px 2 |])
  in
  Gl.check gl "readPixels";
  Js.array out

(* n frames, each forced to completion by reading one pixel back. *)
let bench app n =
  let gl = Renderer.gl app.renderer in
  let px = new%js Typed_array.uint8Array 4 in
  let t0 = now () in
  for _ = 1 to n do
    render app;
    gl##readPixels 0 0 1 1 gl##._RGBA gl##._UNSIGNED_BYTE_ px
  done;
  (now () -. t0) /. float n

let js_list l = Js.array (Array.of_list (List.map Js.string l))

let install_hook app ~zero_copy =
  let f = Js.Unsafe.inject in
  let hook = (Js.Unsafe.get Js.Unsafe.global (Js.string "__map")) in
  let set name v = Js.Unsafe.set hook (Js.string name) v in
  set "project"
    (f (Js.wrap_callback (fun lon lat ->
            let x, y = project app (Js.to_float lon) (Js.to_float lat) in
            Js.array [| Js.float x; Js.float y |])));
  set "unproject"
    (f (Js.wrap_callback (fun x y ->
            let lon, lat = unproject app (Js.to_float x) (Js.to_float y) in
            Js.array [| Js.float lon; Js.float lat |])));
  set "setView"
    (f (Js.wrap_callback (fun lon lat zoom ->
            set_view app ~lon:(Js.to_float lon) ~lat:(Js.to_float lat) ~zoom:(Js.to_float zoom);
            render app)));
  set "stats"
    (f (Js.wrap_callback (fun () ->
            let s = app.stats in
            Js.Unsafe.obj
              [|
                ("zoom", f (Js.float app.cam.zoom));
                ("drawCalls", f s.draw_calls);
                ("triangles", f s.triangles);
                ("segments", f s.segments);
                ("frameMs", f (Js.float (Hud.average_ms app.hud)));
                ("frames", f (Hud.frames app.hud));
                ("fillVertices", f (Bigarray.Array1.dim app.pack.fill_xy / 2));
                ("fillIndices", f (Bigarray.Array1.dim app.pack.fill_idx));
                ("linePoints", f (Bigarray.Array1.dim app.pack.line_xy / 2));
                ("batches", f (Array.length app.pack.batches));
                ("dpr", f (Js.float app.cam.dpr));
                ("canvasWidth", f app.canvas##.width);
                ("canvasHeight", f app.canvas##.height);
              |])));
  set "pixelStats" (f (Js.wrap_callback (fun () -> pixel_stats app)));
  set "bench" (f (Js.wrap_callback (fun n -> Js.float (bench app n))));
  set "only"
    (f (Js.wrap_callback (fun kinds ->
            Renderer.set_kinds app.renderer
              (match Js.to_string kinds with
              | "fill" -> [ Triangles ]
              | "line" -> [ Segments ]
              | "none" -> []
              | _ -> [ Triangles; Segments ]))));
  set "errors" (f (Js.wrap_callback (fun () -> js_list (Gl.errors ()))));
  set "frameToScreen"
    (f (Js.wrap_callback (fun x y ->
            let sx, sy = Camera.to_screen app.cam (Js.to_float x, Js.to_float y) in
            Js.array [| Js.float sx; Js.float sy |])));
  set "screenToFrame"
    (f (Js.wrap_callback (fun x y ->
            let fx, fy = Camera.of_screen app.cam (Js.to_float x, Js.to_float y) in
            Js.array [| Js.float fx; Js.float fy |])));
  set "pixels" (f (Js.wrap_callback (fun points -> pixels app points)));
  set "routing" (f (Js.bool (app.route <> None)));
  Option.iter
    (fun r ->
      set "routeState" (f (Js.wrap_callback (fun () -> Route_ui.state r)));
      set "routeLog" (f (Js.wrap_callback (fun () -> Route_ui.log r)));
      set "clearRouteLog" (f (Js.wrap_callback (fun () -> Route_ui.clear_log r)));
      set "setProfile"
        (f (Js.wrap_callback (fun name ->
                (match Array.find_index (( = ) (Js.to_string name)) (Route_ui.profile_names r) with
                | Some k -> Route_ui.set_profile r k
                | None -> ());
                render app)));
      set "setRoute"
        (f (Js.wrap_callback (fun x0 y0 x1 y1 ->
                Route_ui.set_point r 0 (Js.to_float x0) (Js.to_float y0);
                Route_ui.set_point r 1 (Js.to_float x1) (Js.to_float y1);
                render app)));
      set "clearRoute"
        (f (Js.wrap_callback (fun () ->
                Route_ui.clear r;
                render app)));
      set "routeTimings"
        (f (Js.wrap_callback (fun queries runs ->
                let res = Route_ui.timings r queries ~runs:(int_of_float (Js.float_of_number runs)) in
                render app;
                res)));
      set "routeMany"
        (f (Js.wrap_callback (fun queries ->
                let res = Route_ui.route_many r queries in
                render app;
                res))))
    app.route;
  set "zeroCopy" (f (Js.bool zero_copy));
  set "classes" (f (js_list (Array.to_list app.pack.classes)));
  set "ready" (f Js._true)

(* ---- Start ---- *)

let param name =
  let search = Js.to_string window##.location##.search in
  let search = if String.length search > 0 then String.sub search 1 (String.length search - 1) else "" in
  List.find_map
    (fun kv ->
      match String.index_opt kv '=' with
      | Some i when String.sub kv 0 i = name ->
          Some (Js.to_string (Js.decodeURIComponent (Js.string (String.sub kv (i + 1) (String.length kv - i - 1)))))
      | _ -> None)
    (String.split_on_char '&' search)

let fail hud msg =
  Gl.report msg;
  Hud.show_errors hud;
  Js.Unsafe.set (Js.Unsafe.get Js.Unsafe.global (Js.string "__map")) (Js.string "failed") (Js.Unsafe.inject (Js.string msg))

let start hud url buf ~fetch_ms ~routing =
  let t0 = now () in
  (* The index scan is left to WebGL, which validates index ranges at draw time. *)
  let pack = Map_pack.read ~indices:false (Pack_source.of_array_buffer buf) in
  let read_ms = now () -. t0 in
  (* Evidence that reading did not copy: the vertex Bigarray is a view of the fetched
     buffer, at the offset of its section. *)
  let zero_copy = Pack_source.shares_buffer buf pack.fill_xy <> None in
  let canvas = Dom_html.createCanvas document in
  canvas##.id := Js.string "map";
  Dom.appendChild document##.body canvas;
  let gl = Gl.create ~msaa:(param "msaa" <> Some "0") canvas in
  let t1 = now () in
  let renderer = Renderer.create gl pack in
  let upload_ms = now () -. t1 in
  let info =
    Printf.sprintf "%s: %.0f kB · fetch %.0f ms · read %.1f ms · upload %.1f ms · zero-copy %b" url
      (float buf##.byteLength /. 1e3) fetch_ms read_ms upload_ms zero_copy
  in
  let app =
    {
      canvas;
      cam = Camera.create ();
      renderer;
      pack;
      hud;
      info;
      stats = { draw_calls = 0; triangles = 0; segments = 0 };
      scheduled = false;
      route = None;
    }
  in
  (match routing with
  | None -> ()
  | Some (r, routing_info) ->
      let h = Routing.header r in
      if h.h_frame.origin_x <> pack.frame.origin_x || h.h_frame.origin_y <> pack.frame.origin_y then
        Gl.report
          (Printf.sprintf "routing pack framed at (%.0f, %.0f), map at (%.0f, %.0f): routing disabled"
             h.h_frame.origin_x h.h_frame.origin_y pack.frame.origin_x pack.frame.origin_y)
      else begin
        let profile =
          match param "profile" with
          | Some p -> Option.value (Array.find_index (( = ) p) h.h_profiles) ~default:0
          | None -> 0
        in
        let ru = Route_ui.create renderer r ~profile in
        app.route <- Some ru;
        install_panel app ru;
        Js.Unsafe.set (Js.Unsafe.get Js.Unsafe.global (Js.string "__map")) (Js.string "routingInfo")
          (Js.Unsafe.inject (Js.string routing_info))
      end);
  resize app;
  let f = pack.frame in
  Camera.fit app.cam ~min_x:f.min_x ~min_y:f.min_y ~max_x:f.max_x ~max_y:f.max_y;
  (match Option.map (String.split_on_char ',') (param "view") with
  | Some [ lon; lat; zoom ] -> (
      match (float_of_string_opt lon, float_of_string_opt lat, float_of_string_opt zoom) with
      | Some lon, Some lat, Some zoom -> set_view app ~lon ~lat ~zoom
      | _ -> ())
  | _ -> ());
  install_input app;
  (* route=lon,lat;lon,lat *)
  (match (app.route, param "route") with
  | Some r, Some spec -> (
      let point s =
        match List.map float_of_string_opt (String.split_on_char ',' s) with
        | [ Some lon; Some lat ] -> Some (Mercator.x_of_lon lon -. f.origin_x, Mercator.y_of_lat lat -. f.origin_y)
        | _ -> None
      in
      match List.map point (String.split_on_char ';' spec) with
      | [ Some (x0, y0); Some (x1, y1) ] ->
          Route_ui.set_point r 0 x0 y0;
          Route_ui.set_point r 1 x1 y1
      | _ -> Gl.report ("bad route parameter: " ^ spec))
  | _ -> ());
  render app;
  install_hook app ~zero_copy

let fetch_buffer url =
  Fetch.fetch (Js.string url)
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if not (Js.to_bool r##.ok) then
        Promise.reject (Promise.error_of_exn (Failure (Printf.sprintf "%s: HTTP %d" url r##.status)))
      else r##arrayBuffer)

(* The routing runtime and pack, instantiated and opened, with a line for the HUD.
   [routing=URL] names the pack and must load; [routing=0] disables routing. Without the
   parameter, the pack next to the map pack (same name, extension [.routing]) is used
   when it is there, and the page is the plain viewer otherwise. *)
let rec load_routing ~pack =
  match param "routing" with
  | Some "0" -> Promise.resolve None
  | None ->
      let sibling = Filename.remove_extension pack ^ ".routing" in
      load_routing_from sibling |> Promise.catch (fun _ -> Promise.resolve None)
  | Some url -> load_routing_from url

and load_routing_from url =
      let wasm = Option.value (param "wasm") ~default:"data/routing.wasm" in
      let t0 = now () in
      Promise.all [ fetch_buffer wasm; fetch_buffer url ]
      |> Promise.then_ (function
        | [ w; p ] ->
            let fetch_ms = now () -. t0 in
            Routing.instantiate w
            |> Promise.map (fun exports ->
                let t1 = now () in
                let r = Routing.open_ exports p in
                let open_ms = now () -. t1 in
                Some
                  ( r,
                    Printf.sprintf "%s: %.0f kB, wasm %.0f kB · fetch %.0f ms · open %.1f ms · %d kB allocated"
                      url (float p##.byteLength /. 1e3) (float w##.byteLength /. 1e3) fetch_ms open_ms
                      (Routing.runtime_bytes r / 1000) ))
        | _ -> assert false)

let () =
  Js.Unsafe.set Js.Unsafe.global (Js.string "__map") (Js.Unsafe.obj [| ("ready", Js.Unsafe.inject Js._false) |]);
  let hud = Hud.create () in
  let url = Option.value (param "pack") ~default:"data/monaco.pack" in
  let t0 = now () in
  let guard f x =
    try f x with
    | Container.Format_error m -> fail hud ("invalid pack: " ^ m)
    | Failure m -> fail hud m
    | e -> fail hud (Printf.sprintf "%s" (Printexc.to_string e))
  in
  let map = fetch_buffer url |> Promise.map (fun buf -> (buf, now () -. t0)) in
  ignore
    (Promise.all [ Promise.map (fun m -> `Map m) map; Promise.map (fun r -> `Routing r) (load_routing ~pack:url) ]
    |> Promise.map
         (guard (function
           | [ `Map (buf, fetch_ms); `Routing routing ] -> start hud url buf ~fetch_ms ~routing
           | _ -> assert false))
    |> Promise.catch (fun e ->
        let text : Js.js_string Js.t = Js.Unsafe.fun_call (Js.Unsafe.pure_js_expr "String") [| Promise.error_to_any e |] in
        fail hud (Printf.sprintf "loading %s: %s" url (Js.to_string text));
        Promise.resolve ()))
