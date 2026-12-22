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
  xy : Typed_array.float32Array Js.t;  (** Segments separated by a break. *)
  ele : float array;  (** Per point; nan: none. *)
  points : int;  (** 0: waypoints only. *)
  length_m : float;
  seconds : float;  (** From the first to the last time; 0: none. *)
  bounds : float * float * float * float;
  waypoints : waypoint list;
}

type trace = {
  id : string;
  record : Trace_store.record;  (** What is kept, up to date. *)
  mutable name : string;
  mutable active : bool;  (** On the map. *)
  mutable colour : int;  (** In {!colours}. *)
  line : line;
}

type t = {
  cam : Camera.t;
  frame : Map_pack.frame;
  overlays : Overlay.t;
  keep : bool;
  fit : ?panel:Dom_html.element Js.t -> float * float * float * float -> unit;
  lookup : fx:float -> fy:float -> (float * int) option;
  on_open : unit -> unit;
  request : unit -> unit;
  toast : string -> unit;
  layer : Overlay.layer;
  ends : Overlay.layer;
  marks : Dom_html.divElement Js.t;
  panel : Dom_html.divElement Js.t;
  swatch : Dom_html.element Js.t;
  title : Dom_html.divElement Js.t;
  info : Dom_html.divElement Js.t;
  profile : Elevation_profile.t;
  input : Dom_html.inputElement Js.t;
  errors : Dom_html.divElement Js.t;
  list : Dom_html.divElement Js.t;
  mutable drawer : Drawer.t option;
  mutable traces : trace list;  (** Oldest first. *)
  mutable current : trace option;  (** The panel's; active. *)
  mutable confirming : string option;  (** The trace to delete, if confirmed. *)
  mutable serial : int;
  mutable is_open : bool;
}

let document = Dom_html.document

let colour r g b : Map_pack.colour =
  { r = float r /. 255.; g = float g /. 255.; b = float b /. 255.; a = 1. }

(* Apart from the route's violet and the marked routes' colours; the orange of the main
   roads last. *)
let colours =
  [| (226, 0, 116); (0, 131, 143); (38, 50, 56); (121, 85, 72); (230, 81, 0) |]

let rgb tr = colours.(tr.colour mod Array.length colours)

let css tr =
  let r, g, b = rgb tr in
  Js.string (Printf.sprintf "rgb(%d,%d,%d)" r g b)

let white = colour 255 255 255
let start_colour = colour 0 160 80
let end_colour = colour 232 56 13

(* ---- Reading ---- *)

(* A file as { name, seconds, segs: [[lon, lat, ele or null, ...]], wpts: [[name, lon,
   lat]] }, or a string: what is wrong. *)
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
        if (!segs.length && !wpts.length) return 'No track in this file';
        var trk = all(doc, 'trk')[0] || all(doc, 'rte')[0], meta = all(doc, 'metadata')[0];
        var name = (trk && child(trk, 'name')) || (meta && child(meta, 'name')) || fallback;
        return { name: name.slice(0, 200), seconds: last > first ? (last - first) / 1000 : 0,
                 segs: segs, wpts: wpts };
      })|}

let get o k = Js.Unsafe.get o (Js.string k)

let to_line t (d : Js.Unsafe.any) =
  let segs : Js.Unsafe.any Js.js_array Js.t Js.js_array Js.t = get d "segs" in
  let segs = Js.to_array segs in
  let points =
    max 0 (Array.fold_left (fun n s -> n + (s##.length / 3) + 1) (-1) segs)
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
  let extend x y =
    min_x := Float.min !min_x x;
    max_x := Float.max !max_x x;
    min_y := Float.min !min_y y;
    max_y := Float.max !max_y y
  in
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
        extend x y;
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
  if points = 0 then List.iter (fun w -> extend w.w_fx w.w_fy) waypoints;
  {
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

(* The current trace over the others. *)
let drawn t =
  let is_current tr =
    match t.current with Some c -> String.equal c.id tr.id | None -> false
  in
  let over, under =
    List.partition is_current (List.filter (fun tr -> tr.active) t.traces)
  in
  under @ over

(* The active traces one after the other in one layer, which stays under the route's
   whatever is added later. *)
let draw t =
  let traces = drawn t in
  t.marks##.innerHTML := Js.string "";
  List.iter
    (fun tr ->
      List.iter
        (fun w ->
          w.w_el##.style##.backgroundColor := css tr;
          Dom.appendChild t.marks w.w_el)
        tr.line.waypoints)
    traces;
  let lines = List.filter (fun tr -> tr.line.points > 1) traces in
  let total = List.fold_left (fun n tr -> n + tr.line.points + 1) 0 lines in
  let xy = new%js Typed_array.float32Array (2 * total)
  and ends = new%js Typed_array.float32Array (12 * List.length lines) in
  let batches = ref [] and discs = ref [] and first = ref 0 in
  List.iteri
    (fun k tr ->
      let l = tr.line in
      xy##set_fromTypedArray l.xy (2 * !first);
      let stop = !first + l.points in
      Typed_array.set xy (2 * stop) (Js.number_of_float Map_pack.break);
      Typed_array.set xy ((2 * stop) + 1) (Js.number_of_float Map_pack.break);
      let r, g, b = rgb tr in
      let batch colour width_px style : Overlay.batch =
        { first = !first; count = l.points; colour; width_px; style }
      in
      batches :=
        batch { white with a = 0.95 } 5. (Chevrons 90.)
        :: batch (colour r g b) 4.5 Stroke
        :: batch white 7.5 Stroke :: !batches;
      List.iteri
        (fun i (x, y) ->
          Typed_array.set ends ((12 * k) + (2 * i)) (Js.number_of_float x);
          Typed_array.set ends ((12 * k) + (2 * i) + 1) (Js.number_of_float y))
        (let a = coord l 0 and b = coord l (l.points - 1) in
         let cut = (Map_pack.break, Map_pack.break) in
         [ a; a; cut; b; b; cut ]);
      let disc i colour width_px : Overlay.batch =
        { first = (6 * k) + i; count = 2; colour; width_px; style = Stroke }
      in
      discs :=
        disc 0 start_colour 12. :: disc 0 white 16. :: disc 3 end_colour 12.
        :: disc 3 white 16. :: !discs;
      first := stop + 1)
    lines;
  if total > 0 then begin
    Overlay.set_track t.overlays t.layer xy ~points:total;
    Overlay.set_points t.overlays t.ends ends ~points:(6 * List.length lines)
  end;
  Overlay.set_batches t.layer (List.rev !batches);
  Overlay.set_batches t.ends (List.rev !discs);
  t.request ()

let update t =
  List.iter
    (fun tr ->
      if tr.active then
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
          tr.line.waypoints)
    t.traces;
  Elevation_profile.update t.profile ~visible:t.is_open

let summary l =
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
  match List.length l.waypoints with
  | n when l.points = 0 ->
      [ Printf.sprintf (if n = 1 then "%d waypoint" else "%d waypoints") n ]
  | _ -> Elevation_profile.format_distance l.length_m :: duration

let set_text (e : #Dom_html.element Js.t) s =
  e##.textContent := Js.some (Js.string s)

let refresh t =
  Option.iter
    (fun { line = l; _ } ->
      let climb =
        if l.points = 0 then []
        else begin
          Elevation_profile.set_route t.profile ~key:(t.serial, 0, 0.)
            ~length_m:l.length_m (fun () ->
              Elevation_profile.resample l.points (fun i ->
                  let x, y = coord l i in
                  (x, y, l.ele.(i))));
          Elevation_profile.sample t.profile t.lookup;
          match Elevation_profile.climb t.profile with
          | Some (up, down) -> [ Printf.sprintf "↑ %.0f m ↓ %.0f m" up down ]
          | None -> []
        end
      in
      set_text t.info (String.concat " · " (summary l @ climb)))
    t.current

let set_open t v =
  t.is_open <- v;
  t.panel##.className := Js.string (if v then "open" else "");
  Elevation_profile.update t.profile ~visible:v

let close t = set_open t false

(* ---- Changes ---- *)

let save t tr =
  if t.keep then
    Trace_store.write tr.record
    |> Promise.map (fun ok ->
        if not ok then
          t.toast
            "This browser cannot keep the trace: it will be gone after a reload")
    |> ignore

let set tr k v = Js.Unsafe.set tr.record (Js.string k) (Js.Unsafe.inject v)

let set_current t c =
  t.serial <- t.serial + 1;
  Elevation_profile.clear t.profile;
  t.current <- c

let show_head t tr =
  set_text t.title tr.name;
  t.swatch##.style##.backgroundColor := css tr

let is_drawer_open t = Option.fold ~none:false ~some:Drawer.is_open t.drawer
let close_drawer t = Option.iter Drawer.close t.drawer

let button ?(cls = "") label f =
  let b = Dom_html.createButton document in
  b##.className := Js.string cls;
  set_text b label;
  b##.onclick :=
    Dom_html.handler (fun _ ->
        f ();
        Js._false);
  b

let named (b : Dom_html.buttonElement Js.t) text =
  b##.title := Js.string text;
  b##setAttribute (Js.string "aria-label") (Js.string text)

let rec fill t =
  t.list##.innerHTML := Js.string "";
  let div cls =
    let d = Dom_html.createDiv document in
    d##.className := Js.string cls;
    d
  in
  if List.is_empty t.traces then begin
    let e = div "drawer-empty" in
    set_text e "No traces yet. A GPX file can also be dropped on the map.";
    Dom.appendChild t.list e
  end;
  List.iter
    (fun tr ->
      let row = div "region-row trace-row" and acts = div "region-actions" in
      let confirming = Option.equal String.equal t.confirming (Some tr.id) in
      let swatch =
        button ~cls:"trace-swatch" "" (fun () ->
            tr.colour <- (tr.colour + 1) mod Array.length colours;
            set tr "colour" tr.colour;
            save t tr;
            Option.iter (show_head t) t.current;
            draw t;
            fill t)
      in
      swatch##.style##.backgroundColor := css tr;
      named swatch "Change the colour";
      let name = button ~cls:"fav-name" "" (fun () -> go_to t tr) in
      let title = div "region-name" and sub = div "region-sub" in
      set_text title tr.name;
      set_text sub
        (if confirming then "Delete this trace?"
         else String.concat " · " (summary tr.line));
      Dom.appendChild name title;
      Dom.appendChild name sub;
      if confirming then begin
        Dom.appendChild acts
          (button ~cls:"danger" "Delete" (fun () -> remove t tr));
        Dom.appendChild acts
          (button "Cancel" (fun () ->
               t.confirming <- None;
               fill t))
      end
      else begin
        let pill = Dom_html.createSpan document in
        pill##.className := Js.string "toggle-pill";
        let on =
          button
            ~cls:
              (if tr.active then "trace-toggle toggle-btn active"
               else "trace-toggle toggle-btn")
            ""
            (fun () ->
              set_active t tr (not tr.active);
              fill t)
        in
        Dom.appendChild on pill;
        named on "On the map";
        on##setAttribute (Js.string "aria-pressed")
          (Js.string (if tr.active then "true" else "false"));
        Dom.appendChild acts on;
        Dom.appendChild acts
          (button ~cls:"danger" "Delete" (fun () ->
               t.confirming <- Some tr.id;
               fill t))
      end;
      Dom.appendChild row swatch;
      Dom.appendChild row name;
      Dom.appendChild row acts;
      Dom.appendChild t.list row)
    (List.rev t.traces)

and leave t tr =
  match t.current with
  | Some c when String.equal c.id tr.id ->
      close t;
      set_current t None
  | _ -> ()

and set_active t tr v =
  if not (Bool.equal tr.active v) then begin
    tr.active <- v;
    set tr "active" (Js.bool v);
    save t tr;
    if not v then leave t tr;
    draw t
  end

and remove t tr =
  t.confirming <- None;
  leave t tr;
  t.traces <- List.filter (fun o -> not (String.equal o.id tr.id)) t.traces;
  if t.keep then ignore (Trace_store.remove tr.id : unit Promise.t);
  draw t;
  fill t

(* Opens the panel. *)
and show t tr =
  t.on_open ();
  (match t.current with
  | Some c when String.equal c.id tr.id -> ()
  | _ ->
      set_current t (Some tr);
      set_active t tr true;
      draw t);
  show_head t tr;
  set_open t true;
  refresh t;
  Elevation_profile.redraw t.profile

and fit t tr = t.fit ~panel:(t.panel :> Dom_html.element Js.t) tr.line.bounds

and go_to t tr =
  close_drawer t;
  show t tr;
  fit t tr

let rename t tr =
  Js.Opt.iter
    (Dom_html.window##prompt
       (Js.string "Name of the trace")
       (Js.string tr.name))
    (fun s ->
      let name = String.trim (Js.to_string (s##substring 0 200)) in
      if not (String.equal name "") then begin
        tr.name <- name;
        set tr "name" (Js.string name);
        save t tr;
        show_head t tr
      end)

let open_list t =
  t.confirming <- None;
  t.errors##.innerHTML := Js.string "";
  fill t;
  Option.iter Drawer.show t.drawer

let of_record t (d : Trace_store.record) =
  {
    id = Js.to_string (get d "id");
    record = d;
    name = Js.to_string (get d "name");
    active = Js.to_bool (get d "active");
    colour = get d "colour";
    line = to_line t d;
  }

(* The colour the fewest traces have. *)
let next_colour t =
  let used = Array.make (Array.length colours) 0 in
  List.iter
    (fun tr ->
      let k = tr.colour mod Array.length colours in
      used.(k) <- used.(k) + 1)
    t.traces;
  let best = ref 0 in
  Array.iteri (fun i n -> if n < used.(!best) then best := i) used;
  !best

let same_places : Js.Unsafe.any =
  Js.Unsafe.js_expr
    {|(function (a, b) {
        return a.segs.length === b.segs.length && a.wpts.length === b.wpts.length &&
          a.segs.every(function (s, i) { return s.length === b.segs[i].length; }) &&
          JSON.stringify([a.segs, a.wpts]) === JSON.stringify([b.segs, b.wpts]);
      })|}

let new_id : Js.Unsafe.any =
  Js.Unsafe.js_expr
    "(function () { return Date.now() + '-' +      \
     Math.random().toString(36).slice(2, 10); })"

(* A file already there is not added twice. *)
let add t (f : Trace_store.file) =
  Result.bind f.text (fun text ->
      let base = Filename.remove_extension (Filename.basename f.name) in
      let d : Js.Unsafe.any =
        Js.Unsafe.fun_call parse
          [| Js.Unsafe.inject text; Js.Unsafe.inject (Js.string base) |]
      in
      if String.equal (Js.to_string (Js.typeof d)) "string" then
        Error (Js.to_string (Js.Unsafe.coerce d))
      else
        match
          List.find_opt
            (fun tr ->
              Js.to_bool (Js.Unsafe.fun_call same_places [| tr.record; d |]))
            t.traces
        with
        | Some tr ->
            set_active t tr true;
            Ok tr
        | None ->
            let put k v = Js.Unsafe.set d (Js.string k) v in
            put "id" (Js.Unsafe.fun_call new_id [||]);
            put "added" (Js.Unsafe.inject (new%js Js.date_now)##getTime);
            put "colour" (Js.Unsafe.inject (next_colour t));
            put "active" (Js.Unsafe.inject Js._true);
            let tr = of_record t d in
            t.traces <- t.traces @ [ tr ];
            save t tr;
            Ok tr)

let add_all t files =
  t.errors##.innerHTML := Js.string "";
  let added =
    List.filter_map
      (fun (f : Trace_store.file) ->
        match add t f with
        | Ok tr -> Some tr
        | Error e ->
            let line = Dom_html.createDiv document in
            set_text line (Printf.sprintf "%s: %s" f.name e);
            Dom.appendChild t.errors line;
            None)
      files
  in
  let failed = List.length added < List.length files in
  (match added with
  | [] -> ()
  | [ tr ] ->
      show t tr;
      fit t tr
  | tr :: rest ->
      close t;
      draw t;
      t.fit
        (List.fold_left
           (fun (a, b, c, d) { line = { bounds = a', b', c', d'; _ }; _ } ->
             (Float.min a a', Float.min b b', Float.max c c', Float.max d d'))
           tr.line.bounds rest);
      t.toast (Printf.sprintf "%d traces added" (List.length added)));
  if failed then begin
    t.confirming <- None;
    fill t;
    if not (is_drawer_open t) then Option.iter Drawer.show t.drawer
  end
  else if not (List.is_empty files) then close_drawer t

(* ---- Picking ---- *)

let pick t (px, py) =
  let near (fx, fy) =
    let x, y = Camera.to_screen t.cam (fx, fy) in
    Float.hypot (x -. px) (y -. py)
  in
  let qx, qy = Camera.of_screen t.cam (px, py) in
  let reach = 9. /. Camera.pixels_per_unit t.cam in
  let on_line tr =
    let l = tr.line in
    let min_x, min_y, max_x, max_y = l.bounds in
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
            (Float.min 1. ((((qx -. x0) *. dx) +. ((qy -. y0) *. dy)) /. d2))
        else 0.
      in
      Float.hypot (x0 +. (q *. dx) -. qx) (y0 +. (q *. dy) -. qy) <=. reach)
      || hit (i + 1)
    in
    qx >=. min_x -. reach
    && qx <=. max_x +. reach
    && qy >=. min_y -. reach
    && qy <=. max_y +. reach
    && hit 1
  in
  (* The last drawn first. *)
  let traces = List.rev (drawn t) in
  match
    List.find_map
      (fun tr ->
        List.find_opt (fun w -> near (w.w_fx, w.w_fy) <=. 14.) tr.line.waypoints)
      traces
  with
  | Some w -> Some (`Waypoint (w.w_name, w.w_lon, w.w_lat))
  | None -> Option.map (fun tr -> `Track tr) (List.find_opt on_line traces)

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
  let panel = Dom_html.createDiv document
  and marks = Dom_html.createDiv document in
  panel##.id := Js.string "track-panel";
  marks##.id := Js.string "track-waypoints";
  let input = Dom_html.createInput ~_type:(Js.string "file") document in
  input##.id := Js.string "track-file";
  input##.multiple := Js._true;
  input##.style##.display := Js.string "none";
  (* No filter by type: phones hide GPX files behind it. *)
  let swatch = Dom_html.createSpan document in
  swatch##.className := Js.string "trace-swatch";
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
      swatch;
      title = div "track-title";
      info = div "track-info";
      profile = Elevation_profile.create cam;
      input;
      errors = div "trace-errors";
      list = div "trace-list";
      drawer = None;
      traces = [];
      current = None;
      confirming = None;
      serial = 0;
      is_open = false;
    }
  in
  let with_current f () = Option.iter (f t) t.current in
  let head = div "route-head" and actions = div "route-actions" in
  let x = button ~cls:"route-close" "×" (fun () -> close t) in
  x##setAttribute (Js.string "aria-label") (Js.string "Close");
  Dom.appendChild head swatch;
  Dom.appendChild head t.title;
  Dom.appendChild head x;
  List.iter (Dom.appendChild actions)
    [
      button ~cls:"primary" "Fit" (with_current fit);
      button "Rename" (with_current rename);
      button "Hide" (with_current (fun t tr -> set_active t tr false));
      button "All traces" (fun () -> open_list t);
    ];
  Dom.appendChild panel head;
  Dom.appendChild panel t.info;
  Dom.appendChild panel (Elevation_profile.element t.profile);
  Dom.appendChild panel actions;
  Dom.appendChild document##.body marks;
  Dom.appendChild document##.body panel;
  Dom.appendChild document##.body input;
  let drawer = Drawer.create ~id:"trace-drawer" ~title:"GPX traces" () in
  t.drawer <- Some drawer;
  let body = Drawer.body drawer in
  Dom.appendChild body
    (button ~cls:"drawer-main" "Open GPX files…" (fun () -> t.input##click));
  Dom.appendChild body t.errors;
  Dom.appendChild body t.list;
  (* What is added waits for what is there: colours, files already open. *)
  let ready =
    if not keep then Promise.resolve ()
    else
      Trace_store.load ()
      |> Promise.map (fun l ->
          t.traces <-
            List.filter_map
              (fun d -> try Some (of_record t d) with _ -> None)
              l;
          if not (List.is_empty t.traces) then draw t;
          if is_drawer_open t then fill t)
  in
  let receive files =
    ignore
      (ready
      |> Promise.then_ (fun () -> files)
      |> Promise.map (add_all t)
      |> Promise.catch (fun _ ->
          t.toast "Cannot open these files";
          Promise.resolve ()))
  in
  input##.onchange :=
    Dom_html.handler (fun _ ->
        Js.Opt.iter input##.files (fun l -> receive (Trace_store.read l));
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
          receive (Trace_store.read l);
          Js._false));
  on "keydown" (fun e ->
      if t.is_open && (Js.Unsafe.coerce e)##.keyCode = 27 then close t;
      Js._true);
  if keep then begin
    receive (Trace_store.shared ());
    Trace_store.on_launch (fun l -> receive (Promise.resolve l))
  end;
  t
