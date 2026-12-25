open Js_of_ocaml
open Map_format

type waypoint = {
  w_name : string;
  w_lon : float;
  w_lat : float;
  w_fx : float;
  w_fy : float;
}

type line = {
  xy : Typed_array.float32Array Js.t;  (** Segments separated by a break. *)
  ele : float array;  (** Per point; nan: none. *)
  points : int;  (** 0: waypoints only. *)
  length_m : float;
  seconds : float;  (** From the first to the last time; 0: none. *)
  bounds : float * float * float * float;
  waypoints : waypoint list;
  lod : Polyline_lod.t Lazy.t;  (** For drawing. *)
}

type trace = {
  id : string;
  record : Trace_store.record;  (** What is kept, up to date. *)
  mutable name : string;
  mutable active : bool;  (** On the map. *)
  mutable colour : int;  (** In {!colours}. *)
  line : line;
}

type placed = {
  tr : trace;
  points : int;  (** Its first point in [layer]. *)
  rank : int;  (** Among the lines, for the discs of its ends. *)
  marks : int;  (** The first point of its waypoints in [ends]. *)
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
  mutable placed : placed list;
      (** The traces in the layers, in the order of drawing. *)
  panel : Dom_html.divElement Js.t;
  swatch : Dom_html.element Js.t;
  title : Dom_html.divElement Js.t;
  info : Dom_html.divElement Js.t;
  profile : Elevation_profile.t;
  input : Dom_html.inputElement Js.t;
  errors : Dom_html.divElement Js.t;
  list : Dom_html.divElement Js.t;
  mutable drawer : Drawer.t option;
  mutable sheet : Sheet.t option;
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

let get o k = Js.Unsafe.get o (Js.string k)

let to_line t (d : Js.Unsafe.any) =
  let segs : Typed_array.float64Array Js.t Js.js_array Js.t = get d "segs" in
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
        let v q = Js.float_of_number (Typed_array.unsafe_get s ((3 * p) + q)) in
        let lon = v 0 and lat = v 1 in
        let x = Mercator.x_of_lon lon -. t.frame.origin_x
        and y = Mercator.y_of_lat lat -. t.frame.origin_y in
        set !i x y;
        ele.(!i) <- v 2;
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
        {
          w_name = Js.to_string (Js.Unsafe.get w 0);
          w_lon;
          w_lat;
          w_fx = Mercator.x_of_lon w_lon -. t.frame.origin_x;
          w_fy = Mercator.y_of_lat w_lat -. t.frame.origin_y;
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
    lod =
      lazy
        (Polyline_lod.create
           (Bigarray.array1_of_genarray (Typed_array.to_genarray xy))
           ~points);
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

(* Their points in the two layers, which stay under the route's whatever is added
   later. *)
let place t =
  let traces = List.filter (fun tr -> tr.active) t.traces in
  let lines = List.filter (fun tr -> tr.line.points > 1) traces in
  let n = List.length lines in
  let sum f l = List.fold_left (fun n x -> n + f x) 0 l in
  let size tr = Polyline_lod.size (Lazy.force tr.line.lod) in
  let total = sum size lines in
  let xy = new%js Typed_array.float32Array (2 * total)
  and distances = new%js Typed_array.float32Array (2 * total) in
  (* The discs: the ends of all the lines, their starts, then the waypoints; each is a
     segment of no length, and a break. *)
  let discs = (2 * n) + sum (fun tr -> List.length tr.line.waypoints) traces in
  let ends = new%js Typed_array.float32Array (6 * discs) in
  let ba a = Bigarray.array1_of_genarray (Typed_array.to_genarray a) in
  let disc k (x, y) =
    List.iteri
      (fun i v -> Typed_array.set ends ((6 * k) + i) (Js.number_of_float v))
      [ x; y; x; y; Map_pack.break; Map_pack.break ]
  in
  let first = ref 0 and line = ref 0 and mark = ref (2 * n) in
  let xy_ba = ba xy and distances_ba = ba distances in
  let placed =
    List.map
      (fun tr ->
        let l = tr.line in
        let points = !first and marks = !mark and rank = !line in
        if l.points > 1 then begin
          Polyline_lod.write (Lazy.force l.lod) ~xy:xy_ba
            ~distances:distances_ba ~first:points;
          first := points + size tr;
          disc !line (coord l (l.points - 1));
          disc (n + !line) (coord l 0);
          incr line
        end;
        List.iter
          (fun w ->
            disc !mark (w.w_fx, w.w_fy);
            incr mark)
          l.waypoints;
        { tr; points; rank; marks = 3 * marks })
      traces
  in
  Overlay.set_lines t.overlays t.layer xy distances ~points:total;
  Overlay.set_points t.overlays t.ends ends ~points:(3 * discs);
  placed

let draw t =
  let same =
    let active = List.filter (fun tr -> tr.active) t.traces in
    List.length active = List.length t.placed
    && List.for_all
         (fun tr -> List.exists (fun p -> String.equal p.tr.id tr.id) t.placed)
         active
  in
  let placed = if same then t.placed else place t in
  t.placed <-
    List.filter_map
      (fun tr -> List.find_opt (fun p -> String.equal p.tr.id tr.id) placed)
      (drawn t);
  t.request ()

(* The discs of a trace only a few pixels large would hide it. *)
let shows_discs t tr ~px_per_unit =
  let min_x, min_y, max_x, max_y = tr.line.bounds in
  tr.line.points <= 1
  || Float.max (max_x -. min_x) (max_y -. min_y) *. px_per_unit >=. 80.
  || match t.current with Some c -> String.equal c.id tr.id | None -> false

(* Whether the view may show something of it, [margin] pixels wide. *)
let in_view tr (v : Overlay.view) ~margin =
  let min_x, min_y, max_x, max_y = tr.line.bounds in
  let m = margin /. v.px_per_unit in
  min_x -. m <=. v.max_x
  && max_x +. m >=. v.min_x
  && min_y -. m <=. v.max_y
  && max_y +. m >=. v.min_y

let chevron_spacing = 90.

let line_batches t (v : Overlay.view) =
  let m = 6. /. v.px_per_unit in
  List.concat_map
    (fun { tr; points = first; _ } ->
      if tr.line.points <= 1 || not (in_view tr v ~margin:6.) then []
      else
        let lod = Lazy.force tr.line.lod in
        let runs =
          Polyline_lod.runs lod ~min_x:(v.min_x -. m) ~min_y:(v.min_y -. m)
            ~max_x:(v.max_x +. m) ~max_y:(v.max_y +. m)
            ~tolerance:(0.3 /. v.px_per_unit)
        in
        let batches colour width_px style =
          List.map
            (fun (i, count) : Overlay.batch ->
              { first = first + i; count; colour; width_px; style })
            runs
        in
        let r, g, b = rgb tr in
        batches white 7.5 Stroke
        @ batches (colour r g b) 4.5 Stroke
        @
        if Polyline_lod.length lod *. v.px_per_unit <. chevron_spacing then []
        else batches { white with a = 0.95 } 5. (Chevrons chevron_spacing))
    t.placed

let disc_batches t (v : Overlay.view) =
  let batch first discs colour width_px : Overlay.batch =
    { first; count = 3 * discs; colour; width_px; style = Stroke }
  in
  let m = 6. /. v.px_per_unit in
  let seen w =
    w.w_fx >=. v.min_x -. m
    && w.w_fx <=. v.max_x +. m
    && w.w_fy >=. v.min_y -. m
    && w.w_fy <=. v.max_y +. m
  in
  let lines =
    List.length (List.filter (fun p -> p.tr.line.points > 1) t.placed)
  in
  (* Together for all the lines, but those too small. *)
  let rec ranges = function
    | (a, n) :: (b, m) :: l when a + n = b -> ranges ((a, n + m) :: l)
    | range :: l -> range :: ranges l
    | [] -> []
  in
  let shown =
    List.filter_map
      (fun p ->
        if
          p.tr.line.points > 1
          && shows_discs t p.tr ~px_per_unit:v.px_per_unit
          && in_view p.tr v ~margin:10.
        then Some (p.rank, 1)
        else None)
      t.placed
    |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
    |> ranges
  in
  let ends =
    List.concat_map
      (fun (from, colour) ->
        let all colour width =
          List.map (fun (k, n) -> batch (3 * (from + k)) n colour width) shown
        in
        all white 16. @ all colour 12.)
      [ (0, end_colour); (lines, start_colour) ]
  in
  List.concat_map
    (fun { tr; marks = first; _ } ->
      match List.length tr.line.waypoints with
      | n
        when n > 0
             && shows_discs t tr ~px_per_unit:v.px_per_unit
             && List.exists seen tr.line.waypoints ->
          let r, g, b = rgb tr in
          [ batch first n white 12.; batch first n (colour r g b) 8. ]
      | _ -> [])
    t.placed
  @ ends

let update t = Elevation_profile.put t.profile ~visible:t.is_open

let summary l =
  let duration =
    if l.seconds >. 0. then
      let m = int_of_float (Float.round (l.seconds /. 60.)) in
      [
        (if m < 60 then Printf.sprintf "%d min" m
         else if m < 60 * 48 then
           Printf.sprintf "%d h %02d min" (m / 60) (m mod 60)
         else Tr.f "%s days" [ string_of_int (m / 1440) ]);
      ]
    else []
  in
  match List.length l.waypoints with
  | n when l.points = 0 ->
      [
        Tr.f
          (if n = 1 then "%s waypoint" else "%s waypoints")
          [ string_of_int n ];
      ]
  | _ -> Elevation_profile.format_distance l.length_m :: duration

let set_text (e : #Dom_html.element Js.t) s =
  e##.textContent := Js.some (Js.string s)

(* A file does not tell the activity: on foot if the times say so (under 7 km/h, stops
   included), else the scale by bike, whose colours start from gentler slopes. *)
let climb_scale l =
  let walked = l.seconds >. 0. && l.length_m /. l.seconds <. 7. /. 3.6 in
  Elevation_profile.climb_scale ~profile:(if walked then "foot" else "bicycle")

let refresh t =
  Option.iter
    (fun { line = l; _ } ->
      let climb =
        if l.points = 0 then []
        else begin
          Elevation_profile.set_route t.profile ~scale:(climb_scale l)
            ~key:(t.serial, 0, 0.) ~length_m:l.length_m (fun () ->
              Elevation_profile.resample l.points (fun i ->
                  let x, y = coord l i in
                  (x, y, l.ele.(i))));
          ignore (Elevation_profile.sample t.profile t.lookup : bool);
          match Elevation_profile.climb t.profile with
          | Some (up, down) -> [ Printf.sprintf "↑ %.0f m ↓ %.0f m" up down ]
          | None -> []
        end
      in
      set_text t.info (String.concat " · " (summary l @ climb)))
    t.current

let rec set_open t v =
  t.is_open <- v;
  Back.set "trace" v (fun () -> set_open t false);
  t.panel##.className := Js.string (if v then "open" else "");
  t.request ()

let close t = set_open t false
let collapse t v = Option.iter (fun s -> Sheet.collapse s v) t.sheet
let shrink t = collapse t true

(* ---- Changes ---- *)

let save t tr =
  if t.keep then
    Trace_store.write tr.record
    |> Promise.map (fun ok ->
        if not ok then
          t.toast
            (Tr.s
               "This browser cannot keep the trace: it will be gone after a \
                reload"))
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
    set_text e
      (Tr.s "No traces yet. A GPX file can also be dropped on the map.");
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
      named swatch (Tr.s "Change the colour");
      let name = button ~cls:"fav-name" "" (fun () -> go_to t tr) in
      let title = div "region-name" and sub = div "region-sub" in
      set_text title tr.name;
      set_text sub
        (if confirming then Tr.s "Delete this trace?"
         else String.concat " · " (summary tr.line));
      Dom.appendChild name title;
      Dom.appendChild name sub;
      if confirming then begin
        Dom.appendChild acts
          (button ~cls:"danger" (Tr.s "Delete") (fun () -> remove t tr));
        Dom.appendChild acts
          (button (Tr.s "Cancel") (fun () ->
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
        named on (Tr.s "On the map");
        on##setAttribute (Js.string "aria-pressed")
          (Js.string (if tr.active then "true" else "false"));
        Dom.appendChild acts on;
        Dom.appendChild acts
          (button ~cls:"danger" (Tr.s "Delete") (fun () ->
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
  collapse t false;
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
       (Js.string (Tr.s "Name of the trace"))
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
          a.segs.every(function (s, i) {
            var o = b.segs[i];
            // Object.is: NaN is a height missing.
            return s.length === o.length && s.every(function (v, k) { return Object.is(v, o[k]); });
          }) && JSON.stringify(a.wpts) === JSON.stringify(b.wpts);
      })|}

let new_id : Js.Unsafe.any =
  Js.Unsafe.js_expr
    "(function () { return Date.now() + '-' +      \
     Math.random().toString(36).slice(2, 10); })"

(* A file already there is not added twice. *)
let add t (f : Trace_store.file) =
  Result.map
    (fun d ->
      match
        List.find_opt
          (fun tr ->
            Js.to_bool (Js.Unsafe.fun_call same_places [| tr.record; d |]))
          t.traces
      with
      | Some tr ->
          set_active t tr true;
          tr
      | None ->
          let put k v = Js.Unsafe.set d (Js.string k) v in
          put "id" (Js.Unsafe.fun_call new_id [||]);
          put "added" (Js.Unsafe.inject (new%js Js.date_now)##getTime);
          put "colour" (Js.Unsafe.inject (next_colour t));
          put "active" (Js.Unsafe.inject Js._true);
          let tr = of_record t d in
          t.traces <- t.traces @ [ tr ];
          save t tr;
          tr)
    f.trace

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
      t.toast (Tr.f "%s traces added" [ string_of_int (List.length added) ]));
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
        if shows_discs t tr ~px_per_unit:(Camera.pixels_per_unit t.cam) then
          List.find_opt
            (fun w -> near (w.w_fx, w.w_fy) <=. 14.)
            tr.line.waypoints
        else None)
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

let create ~marks ~cam ~frame ~overlays ~keep ~fit:fit_bounds ~lookup ~on_open
    ~request ~toast =
  let div cls =
    let d = Dom_html.createDiv document in
    d##.className := Js.string cls;
    d
  in
  (* The discs over the lines. *)
  let layer = Overlay.layer overlays ~capacity:1024 in
  let ends = Overlay.layer overlays ~capacity:6 in
  let panel = Dom_html.createDiv document in
  panel##.id := Js.string "track-panel";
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
      layer;
      ends;
      placed = [];
      panel;
      swatch;
      title = div "track-title";
      info = div "track-info";
      profile = Elevation_profile.create cam marks;
      input;
      errors = div "trace-errors";
      list = div "trace-list";
      drawer = None;
      sheet = None;
      traces = [];
      current = None;
      confirming = None;
      serial = 0;
      is_open = false;
    }
  in
  Overlay.set_select t.layer (line_batches t);
  Overlay.set_select t.ends (disc_batches t);
  let with_current f () = Option.iter (f t) t.current in
  let head = div "route-head" and actions = div "route-actions" in
  let x = button ~cls:"route-close" "×" (fun () -> close t) in
  x##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Close"));
  Dom.appendChild head swatch;
  Dom.appendChild head t.title;
  Dom.appendChild head x;
  List.iter (Dom.appendChild actions)
    [
      button ~cls:"primary" (Tr.s "Fit") (with_current fit);
      button (Tr.s "Rename") (with_current rename);
      button (Tr.s "Hide") (with_current (fun t tr -> set_active t tr false));
      button (Tr.s "All traces") (fun () -> open_list t);
    ];
  Dom.appendChild panel head;
  Dom.appendChild panel t.info;
  Dom.appendChild panel (Elevation_profile.element t.profile);
  Dom.appendChild panel actions;
  Dom.appendChild document##.body panel;
  t.sheet <- Some (Sheet.attach panel ~close:(fun () -> close t));
  Dom.appendChild document##.body input;
  let drawer = Drawer.create ~id:"trace-drawer" ~title:(Tr.s "GPX traces") () in
  t.drawer <- Some drawer;
  let body = Drawer.body drawer in
  Dom.appendChild body
    (button ~cls:"drawer-main" (Tr.s "Open GPX files…") (fun () ->
         t.input##click));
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
          t.toast (Tr.s "Cannot open these files");
          Promise.resolve ()))
  in
  let open_files (l : File.fileList Js.t) =
    let size = ref 0 in
    for k = 0 to l##.length - 1 do
      Js.Opt.iter (l##item k) (fun f -> size := !size + f##.size)
    done;
    if !size > 3_000_000 then t.toast (Tr.s "Opening…");
    receive (Trace_store.read l)
  in
  input##.onchange :=
    Dom_html.handler (fun _ ->
        Js.Opt.iter input##.files open_files;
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
          open_files l;
          Js._false));
  on "keydown" (fun e ->
      if t.is_open && (Js.Unsafe.coerce e)##.keyCode = 27 then close t;
      Js._true);
  if keep then begin
    receive (Trace_store.shared ());
    Trace_store.on_launch (fun l -> receive (Promise.resolve l))
  end;
  t
