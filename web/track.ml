open Js_of_ocaml
open Map_format

type waypoint = {
  w_name : string;
  w_lon : float;
  w_lat : float;
  w_fx : float;
  w_fy : float;
  w_el : Dom_html.divElement Js.t;
}

type line = {
  name : string;
  xy : Typed_array.float32Array Js.t;  (** Segments separated by a break. *)
  ele : float array;  (** Per point; nan: none. *)
  points : int;
  length_m : float;
  seconds : float;  (** From the first to the last time; 0: none. *)
  bounds : float * float * float * float;
  waypoints : waypoint list;
}

type t = {
  cam : Camera.t;
  frame : Map_pack.frame;
  overlays : Overlay.t;
  keep : bool;
  fit : panel:Dom_html.element Js.t -> float * float * float * float -> unit;
  lookup : fx:float -> fy:float -> (float * int) option;
  on_open : unit -> unit;
  request : unit -> unit;
  toast : string -> unit;
  layer : Overlay.layer;
  ends : Overlay.layer;
  marks : Dom_html.divElement Js.t;
  panel : Dom_html.divElement Js.t;
  title : Dom_html.divElement Js.t;
  info : Dom_html.divElement Js.t;
  profile : Elevation_profile.t;
  input : Dom_html.inputElement Js.t;
  mutable line : line option;
  mutable serial : int;
  mutable is_open : bool;
}

let document = Dom_html.document
let storage_key = "osm-ng:track"

let colour r g b : Map_pack.colour =
  { r = float r /. 255.; g = float g /. 255.; b = float b /. 255.; a = 1. }

(* Apart from the route's violet and the marked routes' colours. *)
let line_colour = colour 226 0 116
let white = colour 255 255 255
let start_colour = colour 0 160 80
let end_colour = colour 232 56 13

(* ---- Reading ---- *)

(* A file as { name, seconds, segs: [[lon, lat, ele or null, ...]], wpts: [[name, lon,
   lat]] }, or a string: what is wrong. This is also what is stored. *)
let parse =
  Js.Unsafe.pure_js_expr
    {|(function (text, fallback) {
        var doc = new DOMParser().parseFromString(text, 'application/xml');
        if (!doc.documentElement || doc.documentElement.localName !== 'gpx' ||
            doc.getElementsByTagName('parsererror').length)
          return 'This is not a GPX file';
        function all(e, n) { return Array.from(e.getElementsByTagNameNS('*', n)); }
        function child(e, n) {
          for (var c = e.firstElementChild; c; c = c.nextElementSibling)
            if (c.localName === n) return c.textContent.trim();
          return '';
        }
        function round(x, k) { return Math.round(x * k) / k; }
        function place(e) {
          var a = e.getAttribute('lon'), b = e.getAttribute('lat');
          if (!a || !b) return null;
          var lon = Number(a), lat = Number(b);
          return Math.abs(lon) <= 180 && Math.abs(lat) <= 85
            ? [round(lon, 1e6), round(lat, 1e6)] : null;
        }
        var first = Infinity, last = -Infinity;
        function line(points) {
          var out = [];
          points.forEach(function (e) {
            var p = place(e);
            if (!p) return;
            var h = child(e, 'ele'), t = Date.parse(child(e, 'time'));
            out.push(p[0], p[1], h !== '' && Number.isFinite(Number(h)) ? round(Number(h), 10) : null);
            if (Number.isFinite(t)) { first = Math.min(first, t); last = Math.max(last, t); }
          });
          return out;
        }
        var segs = all(doc, 'trkseg').map(function (s) { return line(all(s, 'trkpt')); });
        // Routes only without tracks: a file with both has the same way twice.
        if (!segs.some(function (s) { return s.length > 3; }))
          segs = all(doc, 'rte').map(function (r) { return line(all(r, 'rtept')); });
        segs = segs.filter(function (s) { return s.length > 3; });
        var wpts = all(doc, 'wpt').map(function (e) {
          var p = place(e);
          return p && [(child(e, 'name') || 'Waypoint').slice(0, 200), p[0], p[1]];
        }).filter(Boolean).slice(0, 300);
        if (!segs.length) return 'No track in this file';
        var trk = all(doc, 'trk')[0] || all(doc, 'rte')[0], meta = all(doc, 'metadata')[0];
        var name = (trk && child(trk, 'name')) || (meta && child(meta, 'name')) || fallback;
        return { name: name.slice(0, 200), seconds: last > first ? (last - first) / 1000 : 0,
                 segs: segs, wpts: wpts };
      })|}

(* Checked in full: a wrong type is a wasm trap, which would stop the whole page. *)
let stored () : Js.Unsafe.any Js.opt =
  Js.Unsafe.fun_call
    (Js.Unsafe.js_expr
       {|(function (k) {
           try {
             var d = JSON.parse(localStorage.getItem(k)), num = Number.isFinite;
             var ok = d && typeof d.name === 'string' && num(d.seconds) &&
               Array.isArray(d.segs) && d.segs.length > 0 && d.segs.every(function (s) {
                 return Array.isArray(s) && s.length >= 6 && s.length % 3 === 0 &&
                   s.every(function (v, i) { return num(v) || (i % 3 === 2 && v === null); });
               }) &&
               Array.isArray(d.wpts) && d.wpts.every(function (w) {
                 return Array.isArray(w) && typeof w[0] === 'string' && num(w[1]) && num(w[2]);
               });
             return ok ? d : null;
           } catch (e) { return null; }
         })|})
    [| Js.Unsafe.inject (Js.string storage_key) |]

(* [false]: refused, most likely over the quota; the track before is then dropped too. *)
let store (d : Js.Unsafe.any) =
  Js.to_bool
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          {|(function (k, d) {
              try { localStorage.removeItem(k); if (d) localStorage.setItem(k, JSON.stringify(d)); return true; }
              catch (e) { return false; }
            })|})
       [| Js.Unsafe.inject (Js.string storage_key); d |])

let get o k = Js.Unsafe.get o (Js.string k)

let to_line t (d : Js.Unsafe.any) =
  let segs : Js.Unsafe.any Js.js_array Js.t Js.js_array Js.t = get d "segs" in
  let segs = Js.to_array segs in
  let points =
    Array.fold_left (fun n s -> n + (s##.length / 3) + 1) (-1) segs
  in
  let xy = new%js Typed_array.float32Array (2 * points) in
  let ele = Array.make points nan in
  let set i x y =
    Typed_array.set xy (2 * i) (Js.number_of_float x);
    Typed_array.set xy ((2 * i) + 1) (Js.number_of_float y)
  in
  let min_x = ref infinity
  and min_y = ref infinity
  and max_x = ref neg_infinity
  and max_y = ref neg_infinity in
  let length = ref 0. and i = ref 0 in
  Array.iteri
    (fun k s ->
      if k > 0 then begin
        set !i Map_pack.break Map_pack.break;
        incr i
      end;
      let last = ref None in
      for p = 0 to (s##.length / 3) - 1 do
        let v q = Js.Unsafe.get s ((3 * p) + q) in
        let lon = Js.float_of_number (v 0) and lat = Js.float_of_number (v 1) in
        let x = Mercator.x_of_lon lon -. t.frame.origin_x
        and y = Mercator.y_of_lat lat -. t.frame.origin_y in
        set !i x y;
        ele.(!i) <-
          Js.Opt.case
            (v 2 : Js.number Js.t Js.opt)
            (fun () -> nan)
            Js.float_of_number;
        min_x := Float.min !min_x x;
        max_x := Float.max !max_x x;
        min_y := Float.min !min_y y;
        max_y := Float.max !max_y y;
        Option.iter
          (fun (x0, y0) ->
            length :=
              !length
              +. Float.hypot (x -. x0) (y -. y0)
                 /. Mercator.units_per_metre lat)
          !last;
        last := Some (x, y);
        incr i
      done)
    segs;
  let waypoints =
    Array.to_list (Js.to_array (get d "wpts" : Js.Unsafe.any Js.js_array Js.t))
    |> List.map (fun w ->
        let w_lon = Js.float_of_number (Js.Unsafe.get w 1)
        and w_lat = Js.float_of_number (Js.Unsafe.get w 2) in
        let w_el = Dom_html.createDiv document in
        w_el##.className := Js.string "track-waypoint";
        {
          w_name = Js.to_string (Js.Unsafe.get w 0);
          w_lon;
          w_lat;
          w_fx = Mercator.x_of_lon w_lon -. t.frame.origin_x;
          w_fy = Mercator.y_of_lat w_lat -. t.frame.origin_y;
          w_el;
        })
  in
  {
    name = Js.to_string (get d "name");
    xy;
    ele;
    points;
    length_m = !length;
    seconds = Js.float_of_number (get d "seconds");
    bounds = (!min_x, !min_y, !max_x, !max_y);
    waypoints;
  }

(* ---- Showing ---- *)

let coord l i =
  ( Js.float_of_number (Typed_array.unsafe_get l.xy (2 * i)),
    Js.float_of_number (Typed_array.unsafe_get l.xy ((2 * i) + 1)) )

let draw_line t l =
  Overlay.set_track t.overlays t.layer l.xy ~points:l.points;
  let batch colour width_px style : Overlay.batch =
    { first = 0; count = l.points; colour; width_px; style }
  in
  Overlay.set_batches t.layer
    [
      batch white 7.5 Stroke;
      batch line_colour 4.5 Stroke;
      batch { white with a = 0.95 } 5. (Chevrons 90.);
    ];
  let ends = new%js Typed_array.float32Array 12 in
  List.iteri
    (fun k (x, y) ->
      Typed_array.set ends (2 * k) (Js.number_of_float x);
      Typed_array.set ends ((2 * k) + 1) (Js.number_of_float y))
    (let a = coord l 0 and b = coord l (l.points - 1) in
     let cut = (Map_pack.break, Map_pack.break) in
     [ a; a; cut; b; b; cut ]);
  Overlay.set_points t.overlays t.ends ends ~points:6;
  let disc first colour width_px : Overlay.batch =
    { first; count = 2; colour; width_px; style = Stroke }
  in
  Overlay.set_batches t.ends
    [
      disc 3 white 16.;
      disc 3 end_colour 12.;
      disc 0 white 16.;
      disc 0 start_colour 12.;
    ]

let update t =
  Option.iter
    (fun l ->
      List.iter
        (fun w ->
          let x, y = Camera.to_screen t.cam (w.w_fx, w.w_fy) in
          let shown =
            x >. -10. && y >. -10.
            && x <. t.cam.width +. 10.
            && y <. t.cam.height +. 10.
          in
          w.w_el##.style##.display
          := Js.string (if shown then "block" else "none");
          if shown then
            Js.Unsafe.set w.w_el##.style (Js.string "transform")
              (Js.string (Printf.sprintf "translate(%.1fpx,%.1fpx)" x y)))
        l.waypoints)
    t.line;
  Elevation_profile.update t.profile ~visible:t.is_open

let show_info t l =
  let climb =
    match Elevation_profile.climb t.profile with
    | Some (up, down) -> [ Printf.sprintf "↑ %.0f m ↓ %.0f m" up down ]
    | None -> []
  in
  let duration =
    if l.seconds >. 0. then
      let m = int_of_float (Float.round (l.seconds /. 60.)) in
      [
        (if m < 60 then Printf.sprintf "%d min" m
         else if m < 60 * 48 then
           Printf.sprintf "%d h %02d min" (m / 60) (m mod 60)
         else Printf.sprintf "%d days" (m / 1440));
      ]
    else []
  in
  t.info##.textContent :=
    Js.some
      (Js.string
         (String.concat " · "
            ((Elevation_profile.format_distance l.length_m :: duration) @ climb)))

let refresh t =
  Option.iter
    (fun l ->
      Elevation_profile.set_route t.profile ~key:(t.serial, 0, 0.)
        ~length_m:l.length_m (fun () ->
          Elevation_profile.resample l.points (fun i ->
              let x, y = coord l i in
              (x, y, l.ele.(i))));
      Elevation_profile.sample t.profile t.lookup;
      show_info t l)
    t.line

let set_open t v =
  t.is_open <- v;
  t.panel##.className := Js.string (if v then "open" else "");
  Elevation_profile.update t.profile ~visible:v

let close t = set_open t false

let show t =
  if Option.is_some t.line then begin
    t.on_open ();
    set_open t true;
    refresh t;
    Elevation_profile.redraw t.profile
  end

let set_line t line =
  t.serial <- t.serial + 1;
  t.marks##.innerHTML := Js.string "";
  Elevation_profile.clear t.profile;
  t.line <- line;
  (match line with
  | None ->
      Overlay.set_batches t.layer [];
      Overlay.set_batches t.ends []
  | Some l ->
      t.title##.textContent := Js.some (Js.string l.name);
      List.iter (fun w -> Dom.appendChild t.marks w.w_el) l.waypoints;
      draw_line t l;
      refresh t);
  t.request ()

let remove t =
  close t;
  set_line t None;
  if t.keep then ignore (store (Js.Unsafe.inject Js.null) : bool)

let fit t =
  Option.iter
    (fun l -> t.fit ~panel:(t.panel :> Dom_html.element Js.t) l.bounds)
    t.line

let read t ~file_name text =
  let name = Filename.remove_extension (Filename.basename file_name) in
  let d : Js.Unsafe.any =
    Js.Unsafe.fun_call parse
      [| Js.Unsafe.inject text; Js.Unsafe.inject (Js.string name) |]
  in
  if String.equal (Js.to_string (Js.typeof d)) "string" then
    t.toast (Js.to_string (Js.Unsafe.coerce d))
  else begin
    set_line t (Some (to_line t d));
    show t;
    fit t;
    if t.keep && not (store d) then
      t.toast "Track too large to keep: open it again after a reload"
  end

let max_bytes = 50_000_000

let open_file t (f : File.file Js.t) =
  if f##.size > max_bytes then t.toast "File too large"
  else
    let r = new%js File.fileReader in
    r##.onload :=
      Dom.handler (fun _ ->
          Js.Opt.iter
            (File.CoerceTo.string r##.result)
            (fun s -> read t ~file_name:(Js.to_string (File.filename f)) s);
          Js._true);
    r##.onerror :=
      Dom.handler (fun _ ->
          t.toast "Cannot read this file";
          Js._true);
    r##readAsText (f :> File.blob Js.t)

let choose_file t = t.input##click

(* ---- Picking ---- *)

let pick t (px, py) =
  Option.bind t.line (fun l ->
      let near (fx, fy) =
        let x, y = Camera.to_screen t.cam (fx, fy) in
        Float.hypot (x -. px) (y -. py)
      in
      match
        List.find_opt (fun w -> near (w.w_fx, w.w_fy) <=. 14.) l.waypoints
      with
      | Some w -> Some (`Waypoint (w.w_name, w.w_lon, w.w_lat))
      | None ->
          let qx, qy = Camera.of_screen t.cam (px, py) in
          let reach = 9. /. Camera.pixels_per_unit t.cam in
          let rec hit i =
            i < l.points
            &&
            let x0, y0 = coord l (i - 1) and x1, y1 = coord l i in
            ((not (Map_pack.is_break x0 || Map_pack.is_break x1))
            &&
            let dx = x1 -. x0 and dy = y1 -. y0 in
            let d2 = (dx *. dx) +. (dy *. dy) in
            let q =
              if d2 >. 0. then
                Float.max 0.
                  (Float.min 1.
                     ((((qx -. x0) *. dx) +. ((qy -. y0) *. dy)) /. d2))
              else 0.
            in
            Float.hypot (x0 +. (q *. dx) -. qx) (y0 +. (q *. dy) -. qy)
            <=. reach)
            || hit (i + 1)
          in
          if hit 1 then Some `Track else None)

(* ---- Export ---- *)

let export ~name ~(frame : Map_pack.frame) ~height points =
  let b = Buffer.create 65536 in
  Buffer.add_string b
    {|<?xml version="1.0" encoding="UTF-8"?>
<gpx version="1.1" creator="osm-ng" xmlns="http://www.topografix.com/GPX/1/1">
<trk><name>|};
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | c -> Buffer.add_char b c)
    name;
  Buffer.add_string b "</name><trkseg>\n";
  List.iter
    (fun (fx, fy) ->
      Printf.bprintf b {|<trkpt lat="%.6f" lon="%.6f">|}
        (Mercator.lat_of_y (fy +. frame.origin_y))
        (Mercator.lon_of_x (fx +. frame.origin_x));
      (match height ~fx ~fy with
      | Some h when Float.is_finite h -> Printf.bprintf b "<ele>%.1f</ele>" h
      | _ -> ());
      Buffer.add_string b "</trkpt>\n")
    points;
  Buffer.add_string b "</trkseg></trk></gpx>\n";
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          {|(function (text, name) {
              var a = document.createElement('a');
              a.href = URL.createObjectURL(new Blob([text], { type: 'application/gpx+xml' }));
              a.download = name;
              document.body.appendChild(a); a.click(); a.remove();
              setTimeout(function () { URL.revokeObjectURL(a.href); }, 60000);
            })|})
       [|
         Js.Unsafe.inject (Js.string (Buffer.contents b));
         Js.Unsafe.inject (Js.string (name ^ ".gpx"));
       |])

(* ---- *)

let create ~cam ~frame ~overlays ~keep ~fit:fit_bounds ~lookup ~on_open ~request
    ~toast =
  let div cls =
    let d = Dom_html.createDiv document in
    d##.className := Js.string cls;
    d
  in
  let button label f =
    let b = Dom_html.createButton document in
    b##.textContent := Js.some (Js.string label);
    b##.onclick :=
      Dom_html.handler (fun _ ->
          f ();
          Js._false);
    b
  in
  let panel = Dom_html.createDiv document
  and marks = Dom_html.createDiv document in
  panel##.id := Js.string "track-panel";
  marks##.id := Js.string "track-waypoints";
  let input = Dom_html.createInput ~_type:(Js.string "file") document in
  input##.id := Js.string "track-file";
  input##.style##.display := Js.string "none";
  (* No filter by type: phones hide GPX files behind it. *)
  let t =
    {
      cam;
      frame;
      overlays;
      keep;
      fit = fit_bounds;
      lookup;
      on_open;
      request;
      toast;
      layer = Overlay.layer overlays ~capacity:1024;
      ends = Overlay.layer overlays ~capacity:6;
      marks;
      panel;
      title = div "track-title";
      info = div "track-info";
      profile = Elevation_profile.create cam;
      input;
      line = None;
      serial = 0;
      is_open = false;
    }
  in
  let head = div "route-head" and actions = div "route-actions" in
  let x = button "×" (fun () -> close t) in
  x##.className := Js.string "route-close";
  x##setAttribute (Js.string "aria-label") (Js.string "Close");
  let fit_btn = button "Fit track" (fun () -> fit t) in
  fit_btn##.className := Js.string "primary";
  Dom.appendChild head t.title;
  Dom.appendChild head x;
  Dom.appendChild actions fit_btn;
  Dom.appendChild actions (button "Remove" (fun () -> remove t));
  Dom.appendChild panel head;
  Dom.appendChild panel t.info;
  Dom.appendChild panel (Elevation_profile.element t.profile);
  Dom.appendChild panel actions;
  Dom.appendChild document##.body marks;
  Dom.appendChild document##.body panel;
  Dom.appendChild document##.body input;
  input##.onchange :=
    Dom_html.handler (fun _ ->
        Js.Opt.iter input##.files (fun l ->
            Js.Opt.iter (l##item 0) (open_file t));
        (* The same file can be chosen again. *)
        input##.value := Js.string "";
        Js._true);
  let on typ f =
    ignore
      (Dom_html.addEventListener Dom_html.window (Dom_html.Event.make typ)
         (Dom_html.handler f) Js._false)
  in
  let files e : File.fileList Js.t Js.opt =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         "(function(e){ var d = e.dataTransfer; return d && \
          Array.from(d.types).indexOf('Files') >= 0 ? d.files : null; })")
      [| Js.Unsafe.inject e |]
  in
  on "dragover" (fun e -> Js.bool (not (Js.Opt.test (files e))));
  on "drop" (fun e ->
      Js.Opt.case (files e)
        (fun () -> Js._true)
        (fun l ->
          Js.Opt.iter (l##item 0) (open_file t);
          Js._false));
  on "keydown" (fun e ->
      if t.is_open && (Js.Unsafe.coerce e)##.keyCode = 27 then close t;
      Js._true);
  if keep then
    Js.Opt.iter (stored ()) (fun d ->
        try set_line t (Some (to_line t d)) with _ -> set_line t None);
  t
