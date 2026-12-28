open Js_of_ocaml
open Map_format
module Route_pack = Map_format.Route_pack

let now () = Js.to_float Performance.performance##now

let colour r g b : Map_pack.colour =
  { r = float r /. 255.; g = float g /. 255.; b = float b /. 255.; a = 1. }

(* Colours absent from the style table (osm/render/style.ml), so that the tests can
   find the route's pixels. *)
let route_inline = colour 138 43 226
let route_casing = colour 60 10 90
let route_shadow : Map_pack.colour = { r = 0.06; g = 0.02; b = 0.14; a = 0.28 }
let route_chevron : Map_pack.colour = { r = 1.; g = 1.; b = 1.; a = 0.90 }
let marker_outline = colour 255 255 255
let origin_fill = colour 0 160 80
let destination_fill = colour 232 56 13
let stop_fill = colour 20 110 220
let marker_radius = 7.
let log_capacity = 4096
let log_fields = 21
let max_stops = 10

(* The alternatives: a grey that no road has, readable on the light and dark maps. *)
let alternative_inline = colour 150 156 168
let alternative_casing = colour 84 90 104
let max_alternatives = 2

(* They are looked for once the route has not changed for this long: not at each move
   of a marker. *)
let search_delay_ms = 300.

(* While the origin follows the user, who may just be moving slowly. *)
let follow_delay_ms = 10_000.

(* The search runs on the main thread. By bicycle or on foot, it holds it for up to 70 ms
   at this length around Paris, 200 at 130 km; by car, up to 50 for any length in
   France: there are far fewer roads. *)
let max_search_m profile =
  if String.equal profile "car" then infinity else 50_000.

(* A point asked for. Replaced, never changed: legs and the runtime's slots refer to it
   by identity. *)
type stop = {
  qx : float;
  qy : float;
  label : string option;
  mutable snap : Routing.snapped option;  (** In the map's frame. *)
  mutable tried : bool;  (** Snapped, or nothing to snap to, for the profile. *)
}

(* The way from a stop to the next, kept while both stay. *)
type leg = {
  a : stop;
  b : stop;
  l_status : int;
  xy : float array;  (** x, y interleaved, in the map's frame. *)
  cost : float;
  time : float;  (** Deciseconds. *)
  length_dm : float;
  how : string;  (** For the HUD. *)
}

type t = {
  overlays : Overlay.t;
  routing : Routing.t;
  dx : float;
  dy : float;
  mutable poly : Typed_array.float32Array Js.t;
      (** The legs end to end; [poly_n] points. *)
  mutable poly_n : int;
  mutable leg_ends : int array;
      (** Index in [poly] of the last point of each leg. *)
  on_change : unit -> unit;
  mutable profile : int;
  mutable stops : stop option array;
      (** The origin, the stops, the destination: at least 2, and only the first
          and the last can be missing. *)
  mutable legs : leg list;
  mutable choices : leg array;
      (** Between two stops: the best leg, then the alternatives found; one of
          them is in [legs]. Empty without alternatives. *)
  slots : stop option array;
      (** What the runtime's two slots hold, snapped for [profile]. *)
  alternative_layers : Overlay.layer array;
  route_layer : Overlay.layer;
  marker_layer : Overlay.layer;
  mutable snap_ms : float;
  mutable route_ms : float;
  customize_ms : float array;  (** Per metric; nan until customised. *)
  mutable status : int;  (** Of the last route; 2: none attempted. *)
  mutable failed_leg : int;  (** The first without a route when [status = 1]. *)
  mutable version : int;  (** Of [poly]. *)
  slopes : bool;  (** Climbs in colour. *)
  mutable climbs_of : int;  (** The version whose climbs are shown. *)
  log : (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t;
  mutable logged : int;
  mutable gen : int;
      (** Bumped by every new request: older async ones give up. *)
  mutable pending : int;
      (** Async requests (cell fetches) in progress, but those for the
          alternatives. *)
  mutable searches : int;  (** For alternatives, so far. *)
  mutable searching : bool;
  mutable search_ms : float;  (** The longest call of the last search. *)
}

let routing t = t.routing
let profile t = t.profile
let profile_names t = (Routing.header t.routing).h_profiles

(* A no-op on cell packs (separator pieces are precomputed and cells customise
   lazily on demand). *)
let customize t k =
  if not (Routing.is_customized t.routing k) then begin
    let t0 = now () in
    Routing.customize t.routing k;
    t.customize_ms.(k) <- now () -. t0
  end

let report_fetch_error e =
  let text =
    Js.Unsafe.fun_call Js.Unsafe.global##._String [| Promise.error_to_any e |]
  in
  Gl.report ("routing: fetching routing data: " ^ Js.to_string text)

let create ?(dx = 0.) ?(dy = 0.) ?(slopes = true) ?(prefetch = false)
    ?(on_change = Fun.id) overlays routing ~profile =
  (* In drawing order: the markers over the route, itself over the alternatives. The
     texture grows with the routes (Overlay.set_points): the bound on a route's points,
     all of the pack's shape points, is too large a texture for a country. *)
  let alternative_layers =
    Array.init max_alternatives (fun _ -> Overlay.layer overlays ~capacity:1)
  in
  let route_layer =
    Overlay.layer overlays
      ~capacity:
        (min 65_536
           (match Routing.cells routing with
           | None -> Routing.polyline_capacity routing
           | Some c ->
               int_of_float
                 (Float.min 65_536.
                    (c.manifest.c_points
                    +. float ((2 * c.manifest.c_max_edge_points) + 4)))))
  in
  let marker_layer = Overlay.layer overlays ~capacity:(3 * max_stops) in
  let t =
    {
      overlays;
      routing;
      dx;
      dy;
      poly = new%js Typed_array.float32Array 0;
      poly_n = 0;
      leg_ends = [||];
      on_change;
      profile;
      stops = [| None; None |];
      legs = [];
      choices = [||];
      slots = [| None; None |];
      alternative_layers;
      route_layer;
      marker_layer;
      slopes;
      climbs_of = -1;
      snap_ms = nan;
      route_ms = nan;
      customize_ms = Array.make (Routing.metric_count routing) nan;
      status = 2;
      failed_leg = 0;
      version = 0;
      log =
        Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout
          (log_capacity * log_fields);
      logged = 0;
      gen = 0;
      pending = 0;
      searches = 0;
      searching = false;
      search_ms = nan;
    }
  in
  let _ = prefetch in
  customize t profile;
  (* Test hooks of cell packs: load every page and chunk of every group. *)
  (match Routing.cells routing with
  | None -> ()
  | Some _ ->
      let hook = Js.Unsafe.get Js.Unsafe.global (Js.string "__map") in
      Js.Unsafe.set hook (Js.string "routeLoadAll")
        (Js.Unsafe.inject
           (Js.wrap_callback (fun () ->
                Promise.to_any
                  (Routing.fetch_all routing
                  |> Promise.map (fun () ->
                      for k = 0 to Routing.metric_count routing - 1 do
                        Routing.customize routing k
                      done;
                      t.on_change ())))));
      Js.Unsafe.set hook (Js.string "routeHybrid")
        (Js.Unsafe.inject (Js.wrap_callback (fun _ -> Js._true))));
  t

(* ---- Overlays ---- *)

let last t = Array.length t.stops - 1

let marker_position t i (p : stop) =
  let on_line =
    if i = 0 then Overlay.endpoint t.route_layer 0
    else if i = last t then Overlay.endpoint t.route_layer 1
    else None
  in
  match (on_line, p.snap) with
  | Some xy, _ -> xy
  | None, Some s -> (s.x, s.y)
  | None, None -> (p.qx, p.qy)

let update_markers t =
  let n = Array.length t.stops in
  let xy = new%js Typed_array.float32Array (6 * n) in
  let set i x y =
    Typed_array.set xy (2 * i) (Js.number_of_float x);
    Typed_array.set xy ((2 * i) + 1) (Js.number_of_float y)
  in
  let disc i colour width_px : Overlay.batch =
    { first = 3 * i; count = 2; colour; width_px; style = Stroke }
  in
  let shown =
    (* The ends last, over a stop at the same place. *)
    List.filter_map
      (fun i -> Option.map (fun p -> (i, p)) t.stops.(i))
      (List.init (max 0 (n - 2)) (fun i -> i + 1) @ [ 0; n - 1 ])
  in
  List.iter
    (fun (i, p) ->
      let x, y = marker_position t i p in
      set (3 * i) x y;
      set ((3 * i) + 1) x y;
      set ((3 * i) + 2) Map_pack.break Map_pack.break)
    shown;
  Overlay.set_points t.overlays t.marker_layer xy ~points:(3 * n);
  (* Outlines first, then fills, so a marker's outline never covers the other's fill. *)
  Overlay.set_batches t.marker_layer
    (List.map
       (fun (i, _) -> disc i marker_outline ((2. *. marker_radius) +. 4.))
       shown
    @ List.map
        (fun (i, _) ->
          disc i
            (if i = 0 then origin_fill
             else if i = n - 1 then destination_fill
             else stop_fill)
            (2. *. marker_radius))
        shown)

(* Climbs are for those who feel them. *)
let climb_scale t =
  if t.slopes then
    Elevation_profile.climb_scale
      ~profile:(String.lowercase_ascii (profile_names t).(t.profile))
  else [||]

let set_climbs t levels =
  t.climbs_of <- t.version;
  let n = Array.length levels in
  if
    t.status = 0 && n > 1
    && Array.length (climb_scale t) > 0
    && Array.exists (fun level -> level > 0) levels
  then begin
    let a = new%js Typed_array.uint8Array (4 * n) in
    Array.iteri
      (fun i level ->
        let r, g, b =
          Option.value ~default:(138, 43, 226)
            (Elevation_profile.climb_colour level)
        in
        List.iteri
          (fun k v -> Typed_array.set a ((4 * i) + k) v)
          [ r; g; b; 255 ])
      levels;
    Overlay.set_ramp t.overlays t.route_layer (Some a)
  end
  else Overlay.set_ramp t.overlays t.route_layer None

let smooth t =
  match String.lowercase_ascii (profile_names t).(t.profile) with
  | "car" | "bicycle" | "bicycle_fast" | "bicycle_safe" | "bike" | "cycling"
  | "foot" | "walk" | "walking" ->
      true
  | _ -> false

(* The choices but the one of the route, with their index. *)
let others t =
  List.filter
    (fun (_, l) -> not (List.memq l t.legs))
    (Array.to_list (Array.mapi (fun i l -> (i, l)) t.choices))

(* Smoothed as the route, to be under it where they share the road. *)
let update_alternatives t =
  let others = others t in
  Array.iteri
    (fun k layer ->
      match List.nth_opt others k with
      | None -> Overlay.clear_route layer
      | Some (_, l) ->
          let n = Array.length l.xy in
          let xy = new%js Typed_array.float32Array n in
          Array.iteri
            (fun i v -> Typed_array.set xy i (Js.number_of_float v))
            l.xy;
          Overlay.set_route t.overlays layer xy ~points:(n / 2)
            ~smooth:(smooth t) ~on_align:ignore
            [
              (alternative_casing, 7.5, Stroke); (alternative_inline, 5., Stroke);
            ])
    t.alternative_layers

let update_route t =
  if t.climbs_of <> t.version then set_climbs t [||];
  update_alternatives t;
  if t.status = 0 then
    Overlay.set_route t.overlays t.route_layer t.poly ~points:t.poly_n
      ~smooth:(smooth t)
      ~on_align:(fun () -> update_markers t)
      [
        (route_shadow, 9., Shadow 3.5);
        (route_casing, 9., Stroke);
        (route_inline, 5.5, Ramp);
        (route_chevron, 5.8, Chevrons 72.);
      ]
  else Overlay.clear_route t.route_layer

let finish ~notify t =
  update_route t;
  update_markers t;
  if notify then t.on_change ()

(* ---- Snapping and routing ---- *)

let log_entry t status =
  let r = t.routing in
  let base = t.logged mod log_capacity * log_fields in
  let put i v = t.log.{base + i} <- v in
  let s0 = Routing.snapped r 0 and s1 = Routing.snapped r 1 in
  let ok = status = 0 in
  let g v = if ok then v else 0. in
  List.iteri put
    [
      float t.profile;
      s0.qx;
      s0.qy;
      s1.qx;
      s1.qy;
      (if s0.found then 0. else 1.);
      (if s1.found then 0. else 1.);
      float status;
      g (Routing.cost r);
      g (Routing.length_dm r);
      g (float (Routing.points r));
      g (float (Routing.path_arcs r));
      g (float (Routing.kind r));
      float s0.edge;
      float s0.seg;
      float s1.edge;
      float s1.seg;
      s0.x;
      s0.y;
      s1.x;
      s1.y;
    ];
  t.logged <- t.logged + 1

(* ---- Snapping and routing, fetching cells as needed (cell packs) ---- *)

(* Runs [step] until it is done. [`Fetch items]: these are missing. The step is tried
   again as soon as some of them are there, the rest still on its way: a long route
   learns what it needs next from each piece it expands, so waiting for the slowest
   answer of every round would leave the network idle. Trying again waits twice as long
   as the last try took, for the page to stay responsive. Stops if a newer request came
   meanwhile, or if the runtime keeps asking although nothing gets loaded.

   In the [background] (for the alternatives), what fails is not told, and leaves the
   route and its status as they are: [k] is just not called. *)
let max_drive_steps = 64
let min_retry_ms = 30.

let drive ?(background = false) t gen step k =
  let failure = ref None in
  let count d = if not background then t.pending <- t.pending + d in
  let fail e =
    if gen = t.gen then
      if not background then begin
        report_fetch_error e;
        t.status <- -1;
        finish ~notify:true t
      end
      else t.searching <- false
  and give_up ~notify msg =
    if gen = t.gen then
      if not background then begin
        Gl.report msg;
        t.status <- -1;
        finish ~notify t
      end
      else t.searching <- false
  in
  let rec loop async n loads =
    let t0 = now () in
    match step () with
    | `Done -> k async
    | `Fetch _ when n >= max_drive_steps ->
        give_up ~notify:async
          "routing: exceeded cell fetch limit while resolving route"
    | `Fetch items ->
        let after = Float.max min_retry_ms (2. *. (now () -. t0)) in
        let all, some = Routing.fetch_some t.routing items ~after in
        (* An answer that fails after [some] is settled is seen at the next one. *)
        ignore
          (Promise.catch
             (fun e ->
               failure := Some e;
               Promise.resolve ())
             all);
        count 1;
        let done_ = ref false in
        let release () =
          if not !done_ then begin
            done_ := true;
            count (-1)
          end
        in
        ignore
          (some
          |> Promise.map (fun () ->
              release ();
              if gen = t.gen then
                match !failure with
                | Some e -> fail e
                | None -> (
                    match customize t t.profile with
                    | () ->
                        let l = Routing.loads t.routing in
                        loop true (if l > loads then 0 else n + 1) l
                    | exception Failure msg -> give_up ~notify:true msg))
          |> Promise.catch (fun e ->
              release ();
              fail e;
              Promise.resolve ()))
  in
  loop false 0 (Routing.loads t.routing)

(* Two of these at the same time. *)
let drive_both ?background t gen step0 step1 k =
  let left = ref 2 and async = ref false in
  let one a =
    async := !async || a;
    decr left;
    if !left = 0 then k !async
  in
  drive ?background t gen step0 one;
  drive ?background t gen step1 one

(* Puts a stop in a slot of the runtime, unless it is there already. *)
let snap_step t slot (p : stop) () =
  match t.slots.(slot) with
  | Some q when q == p -> `Done
  | _ ->
      t.slots.(slot) <- None;
      let t0 = now () in
      let s =
        Routing.snap t.routing ~slot ~metric:t.profile ~x:(p.qx -. t.dx)
          ~y:(p.qy -. t.dy) ~max_dist:Float.infinity
      in
      t.snap_ms <- now () -. t0;
      if s = 2 then `Fetch (Routing.needed t.routing)
      else begin
        p.tried <- true;
        if s < 0 then Gl.report (Printf.sprintf "routing: rt_snap error %d" s)
        else begin
          t.slots.(slot) <- Some p;
          let s = Routing.snapped t.routing slot in
          p.snap <-
            (if s.found then
               Some
                 {
                   s with
                   qx = p.qx;
                   qy = p.qy;
                   x = s.x +. t.dx;
                   y = s.y +. t.dy;
                 }
             else None)
        end;
        `Done
      end

(* The leg in the runtime's record and polyline. *)
let read_leg t a b =
  let r = t.routing in
  let src = Routing.polyline_xy r in
  {
    a;
    b;
    l_status = 0;
    xy =
      Array.init
        (2 * Routing.points r)
        (fun i -> src.{i} +. if i land 1 = 0 then t.dx else t.dy);
    cost = Routing.cost r;
    time = Routing.time r;
    length_dm = Routing.length_dm r;
    how =
      Printf.sprintf "%s, %d arcs"
        (if Routing.kind r = 1 then "along one edge"
         else Printf.sprintf "%d CCH queries" (Routing.queries r))
        (Routing.path_arcs r);
  }

(* Between the stops in the runtime's slots. *)
let route_step t (a : stop) (b : stop) () =
  let r = t.routing in
  let add l =
    t.legs <- l :: t.legs;
    `Done
  and none l_status =
    let xy = [||] and cost = 0. and time = 0. and length_dm = 0. in
    { a; b; l_status; xy; cost; time; length_dm; how = "" }
  in
  if Option.is_none a.snap || Option.is_none b.snap then add (none 1)
  else begin
    customize t t.profile;
    let t0 = now () in
    (* The status is that of the whole route: 2 until every leg is there. *)
    let st = Routing.route r ~metric:t.profile in
    t.route_ms <- now () -. t0;
    if st = 2 then `Fetch (Routing.needed t.routing)
    else begin
      if st < 0 then Gl.report (Printf.sprintf "routing: rt_route error %d" st);
      log_entry t st;
      add (if st = 0 then read_leg t a b else none st)
    end
  end

let leg_of t a b = List.find_opt (fun l -> l.a == a && l.b == b) t.legs

(* The legs in order; [None] unless all are there. *)
let all_legs t =
  let rec go i =
    if i >= last t then Some []
    else
      match (t.stops.(i), t.stops.(i + 1)) with
      | Some a, Some b ->
          Option.bind (leg_of t a b) (fun l ->
              Option.map (fun rest -> l :: rest) (go (i + 1)))
      | _ -> None
  in
  go 0

let assemble t legs =
  let bad = List.find_index (fun l -> l.l_status <> 0) legs in
  match bad with
  | Some i ->
      t.failed_leg <- i;
      t.status <- (List.nth legs i).l_status
  | None ->
      let total =
        List.fold_left (fun n l -> n + (Array.length l.xy / 2)) 0 legs
      in
      if t.poly##.length < 2 * total then
        t.poly <- new%js Typed_array.float32Array (max 256 (2 * total));
      let n = ref 0 and joint = ref (nan, nan) in
      let put x y =
        Typed_array.set t.poly (2 * !n) (Js.number_of_float x);
        Typed_array.set t.poly ((2 * !n) + 1) (Js.number_of_float y);
        incr n
      in
      t.leg_ends <-
        Array.of_list
          (List.map
             (fun l ->
               let k = Array.length l.xy / 2 in
               for i = 0 to k - 1 do
                 let x = l.xy.(2 * i) and y = l.xy.((2 * i) + 1) in
                 (* A leg starts where the last one ended. *)
                 if not (i = 0 && x =. fst !joint && y =. snd !joint) then
                   put x y;
                 joint := (x, y)
               done;
               !n - 1)
             legs);
      t.poly_n <- !n;
      t.version <- t.version + 1;
      t.status <- 0

(* The other ways between the two stops, once the route is shown. The slots may hold
   other stops: those of a leg computed before this one. *)
let search t gen (best : leg) =
  t.searches <- t.searches + 1;
  t.searching <- true;
  t.search_ms <- 0.;
  let r = t.routing in
  let timed f =
    let t0 = now () in
    let v = f () in
    t.search_ms <- Float.max t.search_ms (now () -. t0);
    v
  in
  let found = ref 0 in
  let step () =
    let st, n =
      timed (fun () ->
          Routing.alternatives r ~metric:t.profile ~max:max_alternatives)
    in
    if st = 2 then `Fetch (Routing.needed r)
    else begin
      found := n;
      `Done
    end
  in
  let drive = drive ~background:true in
  drive_both ~background:true t gen (snap_step t 0 best.a)
    (snap_step t 1 best.b) (fun _ ->
      drive t gen step (fun _ ->
          t.searching <- false;
          let legs =
            List.init !found Fun.id
            |> List.filter_map (fun i ->
                timed (fun () ->
                    if Routing.alternative r i = 0 then
                      Some (read_leg t best.a best.b)
                    else None))
          in
          if not (List.is_empty legs) then begin
            t.choices <- Array.of_list (best :: legs);
            update_alternatives t;
            t.on_change ()
          end))

let search_later t ~delay_ms =
  let gen = t.gen in
  match all_legs t with
  | Some [ best ]
    when t.status = 0
         && best.length_dm /. 10.
            <=. max_search_m
                  (String.lowercase_ascii (profile_names t).(t.profile)) ->
      ignore
        (Dom_html.window##setTimeout
           (Js.wrap_callback (fun () -> if gen = t.gen then search t gen best))
           (Js.float delay_ms))
  | _ -> ()

(* Computes what is missing, one leg after the other, then shows the route. *)
let update ?(delay_ms = search_delay_ms) t =
  t.gen <- t.gen + 1;
  let gen = t.gen in
  t.status <- 2;
  t.searching <- false;
  (* Starts again with the best route. *)
  t.legs <-
    List.map
      (fun l -> if Array.memq l t.choices then t.choices.(0) else l)
      t.legs;
  t.choices <- [||];
  let stops = Array.to_list t.stops |> List.filter_map Fun.id in
  t.legs <-
    List.filter (fun l -> List.memq l.a stops && List.memq l.b stops) t.legs;
  let finished = ref false in
  let rec go async i =
    if i < last t then
      match (t.stops.(i), t.stops.(i + 1)) with
      | Some a, Some b when Option.is_none (leg_of t a b) ->
          drive_both t gen (snap_step t 0 a) (snap_step t 1 b) (fun a0 ->
              drive t gen (route_step t a b) (fun a1 ->
                  go (async || a0 || a1) (i + 1)))
      | Some p, None when not p.tried ->
          drive t gen (snap_step t 0 p) (fun a -> go (async || a) (i + 1))
      | None, Some p when not p.tried ->
          drive t gen (snap_step t 1 p) (fun a -> go (async || a) (i + 1))
      | _ -> go async (i + 1)
    else begin
      finished := true;
      Option.iter (assemble t) (all_legs t);
      finish ~notify:async t;
      search_later t ~delay_ms
    end
  in
  go false 0;
  (* While async work is pending, clear any previous route and show the query point. *)
  if (not !finished) && t.status = 2 then begin
    update_route t;
    update_markers t
  end;
  t.on_change ()

(* Everything again: another profile, or the runtime's slots were used by a test. *)
let restart t =
  t.legs <- [];
  Array.fill t.slots 0 2 None;
  Array.iter
    (Option.iter (fun (p : stop) ->
         p.snap <- None;
         p.tried <- false))
    t.stops;
  update t

let new_stop ?label x y =
  Some { qx = x; qy = y; label; snap = None; tried = false }

let set_point ?label ?delay_ms t i x y =
  if i >= 0 && i <= last t then begin
    t.stops.(i) <- new_stop ?label x y;
    update ?delay_ms t
  end

let set_stops t pts =
  let pts = List.filteri (fun i _ -> i < max_stops) pts in
  if List.length pts >= 2 then begin
    t.stops <- Array.of_list (List.map (fun (x, y) -> new_stop x y) pts);
    update t
  end

let click t x y =
  set_point t (if Option.is_none t.stops.(0) then 0 else last t) x y

let set_profile t k =
  if k >= 0 && k < Array.length (profile_names t) then begin
    customize t k;
    t.profile <- k;
    restart t
  end

let clear t =
  t.stops <- [| None; None |];
  update t

let clear_point t i =
  if i >= 0 && i <= last t then begin
    if last t > 1 then
      t.stops <-
        Array.of_list (List.filteri (fun j _ -> j <> i) (Array.to_list t.stops))
    else t.stops.(i) <- None;
    update t
  end

let swap t =
  let n = Array.length t.stops in
  t.stops <- Array.init n (fun i -> t.stops.(n - 1 - i));
  update t

let move_earlier t i =
  if i >= 1 && i <= last t then begin
    let p = t.stops.(i) in
    t.stops.(i) <- t.stops.(i - 1);
    t.stops.(i - 1) <- p;
    update t
  end

let complete t = Array.for_all Option.is_some t.stops
let can_add_stop t = complete t && Array.length t.stops < max_stops

let insert_stop ?label t i x y =
  if can_add_stop t && i >= 1 && i <= last t then begin
    let n = Array.length t.stops in
    t.stops <-
      Array.init (n + 1) (fun j ->
          if j < i then t.stops.(j)
          else if j = i then new_stop ?label x y
          else t.stops.(j - 1));
    update t
  end

let best_place t x y =
  let best = ref 1 and least = ref infinity in
  for i = 1 to last t do
    match (t.stops.(i - 1), t.stops.(i)) with
    | Some a, Some b ->
        let detour =
          Float.hypot (x -. a.qx) (y -. a.qy)
          +. Float.hypot (x -. b.qx) (y -. b.qy)
          -. Float.hypot (a.qx -. b.qx) (a.qy -. b.qy)
        in
        if detour <. !least then begin
          least := detour;
          best := i
        end
    | _ -> ()
  done;
  !best

let select_alternative t i =
  if i >= 0 && i < Array.length t.choices then begin
    let l = t.choices.(i) in
    t.legs <- List.map (fun k -> if Array.memq k t.choices then l else k) t.legs;
    assemble t [ l ];
    finish ~notify:false t
  end

let status t = t.status
let pending t = t.pending
let failed_leg t = if t.status = 1 then Some t.failed_leg else None

let sum t f =
  if t.status <> 0 then None
  else Option.map (List.fold_left (fun acc l -> acc +. f l) 0.) (all_legs t)

let distance_m t = sum t (fun l -> l.length_dm /. 10.)
let duration_s t = sum t (fun l -> l.time /. 10.)

let duration_to t i =
  if t.status <> 0 then None
  else
    Option.map
      (fun legs ->
        List.filteri (fun j _ -> j < i) legs
        |> List.fold_left (fun acc l -> acc +. (l.time /. 10.)) 0.)
      (all_legs t)

let stop_at t i = if i >= 0 && i <= last t then t.stops.(i) else None
let point t i = Option.map (fun (p : stop) -> (p.qx, p.qy)) (stop_at t i)
let label t i = Option.bind (stop_at t i) (fun (p : stop) -> p.label)

let poly_point t i =
  ( Js.float_of_number (Typed_array.unsafe_get t.poly (2 * i)),
    Js.float_of_number (Typed_array.unsafe_get t.poly ((2 * i) + 1)) )

let route_bounds t =
  let min_x = ref infinity
  and min_y = ref infinity
  and max_x = ref neg_infinity
  and max_y = ref neg_infinity in
  let add x y =
    if Float.is_finite x && Float.is_finite y then begin
      if x <. !min_x then min_x := x;
      if x >. !max_x then max_x := x;
      if y <. !min_y then min_y := y;
      if y >. !max_y then max_y := y
    end
  in
  if t.status = 0 then
    for i = 0 to t.poly_n - 1 do
      let x, y = poly_point t i in
      add x y
    done;
  Array.iter
    (Option.iter (fun (p : stop) ->
         match p.snap with Some s -> add s.x s.y | None -> add p.qx p.qy))
    t.stops;
  if !min_x <=. !max_x && !min_y <=. !max_y then
    Some (!min_x, !min_y, !max_x, !max_y)
  else None

let route_key t = (t.version, t.poly_n, Option.value (distance_m t) ~default:0.)

let samples t =
  if t.status <> 0 then []
  else
    Elevation_profile.resample t.poly_n (fun i ->
        let x, y = poly_point t i in
        (x, y, nan))

let polyline t =
  if t.status <> 0 then []
  else
    List.init t.poly_n (poly_point t)
    |> List.filter (fun (x, _) ->
        Float.is_finite x && not (Map_pack.is_break x))

(* The point ending the segment nearest to a position, of a line of [n] points, and its
   distance: less than [within]. *)
let nearest (qx, qy) ~within n point =
  let best = ref within and at = ref (-1) in
  for i = 1 to n - 1 do
    let x0, y0 = point (i - 1) and x1, y1 = point i in
    let dx = x1 -. x0 and dy = y1 -. y0 in
    let d2 = (dx *. dx) +. (dy *. dy) in
    let q =
      if d2 >. 0. then
        Float.max 0.
          (Float.min 1. ((((qx -. x0) *. dx) +. ((qy -. y0) *. dy)) /. d2))
      else 0.
    in
    let d = Float.hypot (x0 +. (q *. dx) -. qx) (y0 +. (q *. dy) -. qy) in
    if d <. !best then begin
      best := d;
      at := i
    end
  done;
  if !at < 0 then None else Some (!at, !best)

let on_route t p ~within =
  if t.status <> 0 then None else nearest p ~within t.poly_n (poly_point t)

let on_screen_route t cam p =
  on_route t (Camera.of_screen cam p) ~within:(7. /. Camera.pixels_per_unit cam)

let leg_at t cam p =
  if not (can_add_stop t) then None
  else
    Option.bind (on_screen_route t cam p) (fun (at, _) ->
        Array.find_index (fun e -> at <= e) t.leg_ends)

let alternative_at t cam ~touch p =
  if Array.length t.choices = 0 || Option.is_some (on_screen_route t cam p) then
    None
  else
    let within = (if touch then 16. else 10.) /. Camera.pixels_per_unit cam in
    let p = Camera.of_screen cam p in
    List.fold_left
      (fun best (i, l) ->
        let within = Option.fold ~none:within ~some:snd best in
        match
          nearest p ~within
            (Array.length l.xy / 2)
            (fun k -> (l.xy.(2 * k), l.xy.((2 * k) + 1)))
        with
        | Some (_, d) -> Some (i, d)
        | None -> best)
      None (others t)
    |> Option.map fst

(* Farther than a position is often wrong. *)
let astray_m = 50.

let follow t x y =
  let chosen =
    Array.length t.choices > 0 && not (List.memq t.choices.(0) t.legs)
  and at_start =
    match t.stops.(0) with
    | Some p -> Float.hypot (x -. p.qx) (y -. p.qy) <=. astray_m
    | None -> false
  in
  if
    not
      (chosen
      && (at_start || Option.is_some (on_route t (x, y) ~within:astray_m)))
  then set_point ~delay_ms:follow_delay_ms t 0 x y

let marker_at t cam (px, py) =
  let near i =
    match t.stops.(i) with
    | None -> false
    | Some p ->
        let x, y = marker_position t i p in
        let sx, sy = Camera.to_screen cam (x, y) in
        Float.hypot (sx -. px) (sy -. py) <=. marker_radius +. 6.
  in
  List.find_opt near
    (last t :: 0 :: List.init (max 0 (last t - 1)) (fun i -> i + 1))

(* ---- HUD ---- *)

(* Loaded cells of group [g] (all groups: -1). *)
let loaded_cells t g = Routing.loaded_cells t.routing g

let duration ds =
  if (not (Float.is_finite ds)) || ds <. 0. then "-"
  else
    let s = int_of_float (Float.round (ds /. 10.)) in
    if s < 60 then Printf.sprintf "%d s" s
    else if s < 3600 then Printf.sprintf "%d min %02d s" (s / 60) (s mod 60)
    else
      let mins = (s + 30) / 60 in
      Printf.sprintf "%d h %02d min" (mins / 60) (mins mod 60)

let hud_lines t =
  let r = t.routing in
  let name = (profile_names t).(t.profile) in
  let custom =
    String.concat " "
      (List.filter_map Fun.id
         (Array.to_list
            (Array.mapi
               (fun k ms ->
                 if Float.is_nan ms || k >= Array.length (profile_names t) then
                   None
                 else
                   Some (Printf.sprintf "%s %.1f ms" (profile_names t).(k) ms))
               t.customize_ms)))
  in
  let route =
    match t.status with
    | 0 ->
        Printf.sprintf "route %s: %.2f km, %s (%s, %d points)" name
          (Option.value (distance_m t) ~default:0. /. 1e3)
          (duration (Option.value (duration_s t) ~default:0. *. 10.))
          (match t.legs with l :: _ -> l.how | [] -> "")
          t.poly_n
    | 1 -> Printf.sprintf "route %s: no route between these points" name
    | 2 when Option.is_none t.stops.(0) ->
        Printf.sprintf "route %s: click to set the origin" name
    | 2 when Option.is_none t.stops.(last t) ->
        Printf.sprintf "route %s: click to set the destination" name
    | 2 -> Printf.sprintf "route %s: fetching routing data..." name
    | s -> Printf.sprintf "route %s: error %d" name s
  in
  (* performance.now() is coarse (0.1 ms in Chrome without cross-origin isolation). *)
  let ms x =
    if Float.is_nan x then "-"
    else if x <. 0.1 then "<0.1 ms"
    else Printf.sprintf "%.1f ms" x
  in
  [
    route;
    Printf.sprintf
      "snap %s · route %s (queries + unpack + polyline) · customise %s"
      (ms t.snap_ms) (ms t.route_ms) custom;
  ]
  @
  match Routing.cells r with
  | None -> []
  | Some c ->
      let g = c.manifest.c_metric_group.(t.profile) in
      let loaded = loaded_cells t g
      and pieces = Routing.loaded_pieces r g
      and total = c.manifest.c_chunks_bytes in
      [
        Printf.sprintf
          "group %d: %d/%d cells, %d/%d pieces · fetched %.2f of %.1f MB (%d \
           requests%s%s) · customise: %d cells %s"
          g loaded
          c.manifest.c_group_cells.(g)
          pieces
          c.manifest.c_group_pieces.(g)
          (c.fetched /. 1e6) (total /. 1e6) c.fetches
          (if c.store_hits > 0 then
             Printf.sprintf ", %d chunks, %.2f MB from the store" c.store_hits
               (c.store_bytes /. 1e6)
           else "")
          (if t.pending > 0 then Printf.sprintf ", %d in flight" t.pending
           else "")
          c.custom_cells (ms c.cell_ms);
      ]

(* ---- Test hook ---- *)

let log t =
  let n = min t.logged log_capacity in
  let a = new%js Typed_array.float64Array (n * log_fields) in
  for e = 0 to n - 1 do
    let src = (t.logged - n + e) mod log_capacity * log_fields in
    for i = 0 to log_fields - 1 do
      Typed_array.set a
        ((e * log_fields) + i)
        (Js.number_of_float t.log.{src + i})
    done
  done;
  a

let clear_log t = t.logged <- 0
let inj = Js.Unsafe.inject
let jfloat x = inj (Js.number_of_float x)

let state t =
  let r = t.routing in
  let slot i =
    match t.stops.(i) with
    | None -> inj Js.null
    | Some p ->
        let s = p.snap in
        inj
          (Js.Unsafe.obj
             [|
               ("qx", jfloat p.qx);
               ("qy", jfloat p.qy);
               ("found", inj (Js.bool (Option.is_some s)));
               ("x", jfloat (match s with Some s -> s.x | None -> nan));
               ("y", jfloat (match s with Some s -> s.y | None -> nan));
               ( "edge",
                 jfloat (match s with Some s -> float s.edge | None -> 0.) );
               ("dist", jfloat (match s with Some s -> s.dist | None -> nan));
             |])
  in
  inj
    (Js.Unsafe.obj
       [|
         ("profile", inj (Js.string (profile_names t).(t.profile)));
         ("metric", jfloat (float t.profile));
         ("origin", slot 0);
         ("destination", slot (last t));
         ("stops", inj (Js.array (Array.init (last t + 1) slot)));
         ("status", jfloat (float t.status));
         ("cost", jfloat (Option.value (sum t (fun l -> l.cost)) ~default:0.));
         ("time", jfloat (Option.value (duration_s t) ~default:0. *. 10.));
         ("lengthDm", jfloat (Option.value (distance_m t) ~default:0. *. 10.));
         ("points", jfloat (float (if t.status = 0 then t.poly_n else 0)));
         ("alignedSegments", jfloat (float (Overlay.matched t.route_layer)));
         ("snapMs", jfloat t.snap_ms);
         ("routeMs", jfloat t.route_ms);
         ( "customizeMs",
           inj (Js.array (Array.map Js.number_of_float t.customize_ms)) );
         ("logged", jfloat (float t.logged));
         ("viewsMade", jfloat (float (Routing.views_made r)));
         ("memoryBytes", jfloat (float (Routing.memory_bytes r)));
         ("pending", jfloat (float t.pending));
         ("searches", jfloat (float t.searches));
         ("searching", inj (Js.bool t.searching));
         ("searchMs", jfloat t.search_ms);
         ( "cells",
           match Routing.cells r with
           | None -> inj Js.null
           | Some c ->
               inj
                 (Js.Unsafe.obj
                    [|
                      ("count", jfloat (float c.manifest.c_cells));
                      ("loaded", jfloat (float (loaded_cells t (-1))));
                      ("pieces", jfloat (float c.manifest.c_pieces));
                      ( "loadedPieces",
                        jfloat (float (Routing.loaded_pieces r (-1))) );
                      ("pages", jfloat (float (Array.length c.manifest.c_pages)));
                      ( "loadedPages",
                        jfloat
                          (float
                             (Array.fold_left
                                (fun a b -> if b then a + 1 else a)
                                0 c.page_loaded)) );
                      ( "group",
                        jfloat (float c.manifest.c_metric_group.(t.profile)) );
                      ( "groups",
                        inj
                          (Js.array
                             (Array.init c.manifest.c_groups (fun g ->
                                  inj
                                    (Js.Unsafe.obj
                                       [|
                                         ( "cells",
                                           jfloat
                                             (float
                                                c.manifest.c_group_cells.(g)) );
                                         ( "loaded",
                                           jfloat (float (loaded_cells t g)) );
                                         ( "pieces",
                                           jfloat
                                             (float
                                                c.manifest.c_group_pieces.(g))
                                         );
                                         ( "loadedPieces",
                                           jfloat
                                             (float (Routing.loaded_pieces r g))
                                         );
                                         ( "skeleton",
                                           inj
                                             (Js.bool
                                                (Routing.loaded_pieces r g > 0))
                                         );
                                       |])))) );
                      ("fetched", jfloat c.fetched);
                      ("fetches", jfloat (float c.fetches));
                      ("storeHits", jfloat (float c.store_hits));
                      ("storeBytes", jfloat c.store_bytes);
                      ("total", jfloat c.manifest.c_chunks_bytes);
                      ("cellMs", jfloat c.cell_ms);
                      ("tMs", jfloat 0.);
                      ("customCells", jfloat (float c.custom_cells));
                      ("hybrid", inj Js._true);
                    |]) );
         ("runtimeBytes", jfloat (float (Routing.runtime_bytes r)));
         ("zeroCopy", inj (Js.bool (Routing.record r 48 =. 1.)));
       |])

let alternatives t =
  let one l =
    inj
      (Js.Unsafe.obj
         [|
           ("selected", inj (Js.bool (List.memq l t.legs)));
           ("cost", jfloat l.cost);
           ("time", jfloat l.time);
           ("lengthDm", jfloat l.length_dm);
           ("xy", inj (Js.array (Array.map Js.number_of_float l.xy)));
         |])
  in
  inj (Js.array (Array.map one t.choices))

let route_many t (queries : Js.Unsafe.any) =
  let r = t.routing in
  let qs : Js.Unsafe.any Js.js_array Js.t = Js.Unsafe.coerce queries in
  let n = qs##.length in
  let results = new%js Typed_array.float64Array (16 * n) in
  let routes = ref 0 and sum_cost = ref 0. and sum_length = ref 0. in
  let snap_ms = ref 0. and route_ms = ref 0. and attempted = ref 0 in
  for i = 0 to n - 1 do
    let q : Js.number Js.t Js.js_array Js.t =
      Js.Unsafe.coerce
        (Js.Optdef.get (Js.array_get qs i) (fun () ->
             invalid_arg "Route_ui.route_many: missing query"))
    in
    let f j =
      Js.float_of_number
        (Js.Optdef.get (Js.array_get q j) (fun () -> Js.number_of_float nan))
    in
    let k = int_of_float (f 0) in
    customize t k;
    let t0 = now () in
    let s0 =
      Routing.snap r ~slot:0 ~metric:k ~x:(f 1) ~y:(f 2) ~max_dist:(f 5)
    in
    let s1 =
      Routing.snap r ~slot:1 ~metric:k ~x:(f 3) ~y:(f 4) ~max_dist:(f 5)
    in
    let t1 = now () in
    snap_ms := !snap_ms +. (t1 -. t0);
    let st =
      if s0 = 0 && s1 = 0 then begin
        let st = Routing.route r ~metric:k in
        route_ms := !route_ms +. (now () -. t1);
        incr attempted;
        st
      end
      else -4
    in
    let ok = st = 0 in
    if ok then begin
      incr routes;
      sum_cost := !sum_cost +. Routing.cost r;
      sum_length := !sum_length +. Routing.length_dm r
    end;
    let g v = if ok then v else 0. in
    let a = Routing.snapped r 0 and b = Routing.snapped r 1 in
    List.iteri
      (fun j v -> Typed_array.set results ((16 * i) + j) (Js.number_of_float v))
      [
        float s0;
        float s1;
        float st;
        g (Routing.cost r);
        g (Routing.length_dm r);
        g (float (Routing.points r));
        g (float (Routing.path_arcs r));
        g (float (Routing.kind r));
        float a.edge;
        float a.seg;
        float b.edge;
        float b.seg;
        a.x;
        a.y;
        b.x;
        b.y;
      ]
  done;
  (* The markers' snaps were overwritten: restore them. *)
  restart t;
  inj
    (Js.Unsafe.obj
       [|
         ("results", inj results);
         ("count", jfloat (float n));
         ("routes", jfloat (float !routes));
         ("attempted", jfloat (float !attempted));
         ("sumCost", jfloat !sum_cost);
         ("sumLength", jfloat !sum_length);
         ("snapMs", jfloat !snap_ms);
         ("routeMs", jfloat !route_ms);
         ("viewsMade", jfloat (float (Routing.views_made r)));
         ("memoryBytes", jfloat (float (Routing.memory_bytes r)));
       |])

let timings t (queries : Js.Unsafe.any) ~runs =
  let r = t.routing in
  let qs : Js.Unsafe.any Js.js_array Js.t = Js.Unsafe.coerce queries in
  let n = qs##.length in
  let q =
    Array.init n (fun i ->
        let q : Js.number Js.t Js.js_array Js.t =
          Js.Unsafe.coerce
            (Js.Optdef.get (Js.array_get qs i) (fun () ->
                 invalid_arg "Route_ui.timings: missing query"))
        in
        Array.init 6 (fun j ->
            Js.float_of_number
              (Js.Optdef.get (Js.array_get q j) (fun () ->
                   Js.number_of_float nan))))
  in
  Array.iter (fun a -> customize t (int_of_float a.(0))) q;
  (* Each block snaps both points of every query, then does the step measured [reps]
     times on that snap (so that a step's time is not lost in the noise of the snaps'
     when the blocks are subtracted); the minimum of [runs] blocks. *)
  let reps = 8 in
  let block step =
    let best = ref infinity in
    for _ = 1 to runs do
      let t0 = now () in
      Array.iter
        (fun a ->
          let k = int_of_float a.(0) in
          if
            Routing.snap r ~slot:0 ~metric:k ~x:a.(1) ~y:a.(2) ~max_dist:a.(5)
            = 0
            && Routing.snap r ~slot:1 ~metric:k ~x:a.(3) ~y:a.(4)
                 ~max_dist:a.(5)
               = 0
          then
            for _ = 1 to reps do
              step k
            done)
        q;
      best := Float.min !best (now () -. t0)
    done;
    !best
  in
  let snaps = block (fun _ -> ()) in
  (* Per step: the block minus the snaps' block, over [reps]. *)
  let per x = (x -. snaps) /. float reps in
  let costs =
    block (fun k -> ignore (Routing.route ~cost_only:true r ~metric:k))
  in
  let routes = block (fun k -> ignore (Routing.route r ~metric:k)) in
  let customize_ms =
    Array.init (Routing.metric_count r) (fun k ->
        let best = ref infinity in
        for _ = 1 to runs do
          let t0 = now () in
          Routing.customize r k;
          best := Float.min !best (now () -. t0)
        done;
        !best)
  in
  restart t;
  let us x = jfloat (1000. *. x /. float (max 1 n)) in
  inj
    (Js.Unsafe.obj
       [|
         ("count", jfloat (float n));
         ("snapUs", jfloat (1000. *. snaps /. float (max 1 (2 * n))));
         ("queryUs", us (per costs));
         ("unpackUs", us (per routes -. per costs));
         ("routeUs", us (per routes));
         ( "customizeMs",
           inj (Js.array (Array.map Js.number_of_float customize_ms)) );
       |])
