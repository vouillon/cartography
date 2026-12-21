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
let marker_fill = [| colour 0 160 80; colour 232 56 13 |]
let marker_radius = 7.
let log_capacity = 4096
let log_fields = 21

type point = { qx : float; qy : float }

type t = {
  overlays : Overlay.t;
  routing : Routing.t;
  dx : float;
  dy : float;
  mutable shifted_poly : Typed_array.float32Array Js.t;
  on_change : unit -> unit;
  mutable profile : int;
  points : point option array;  (** Query points of slots 0 and 1. *)
  snapped : bool array;
      (** Whether the runtime's snap record matches [points.(i)] and [profile].
      *)
  route_layer : Overlay.layer;
  marker_layer : Overlay.layer;
  markers : Typed_array.float32Array Js.t;  (** o, o, break, d, d, break *)
  mutable snap_ms : float;
  mutable route_ms : float;
  customize_ms : float array;  (** Per metric; nan until customised. *)
  mutable status : int;  (** Of the last route; 2: none attempted. *)
  log : (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t;
  mutable logged : int;
  mutable gen : int;
      (** Bumped by every new request: older async ones give up. *)
  mutable pending : int;  (** Async requests (cell fetches) in progress. *)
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

let create ?(dx = 0.) ?(dy = 0.) ?(prefetch = false) ?(on_change = Fun.id)
    overlays routing ~profile =
  let markers = new%js Typed_array.float32Array 12 in
  let t =
    {
      overlays;
      routing;
      dx;
      dy;
      shifted_poly = new%js Typed_array.float32Array 0;
      on_change;
      profile;
      points = [| None; None |];
      snapped = [| false; false |];
      (* The texture grows with the routes (Overlay.set_points): the bound on a route's
         points, all of the pack's shape points, is too large a texture for a country. *)
      route_layer =
        Overlay.layer overlays
          ~capacity:
            (min 65_536
               (match Routing.cells routing with
               | None -> Routing.polyline_capacity routing
               | Some c ->
                   c.manifest.c_points + (2 * c.manifest.c_max_edge_points) + 4));
      marker_layer = Overlay.layer overlays ~capacity:6;
      markers;
      snap_ms = nan;
      route_ms = nan;
      customize_ms = Array.make (Routing.metric_count routing) nan;
      status = 2;
      log =
        Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout
          (log_capacity * log_fields);
      logged = 0;
      gen = 0;
      pending = 0;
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

let snapped_for t slot (p : point) =
  if not t.snapped.(slot) then None
  else
    let s = Routing.snapped t.routing slot in
    if s.found && s.qx =. p.qx -. t.dx && s.qy =. p.qy -. t.dy then
      if t.dx =. 0. && t.dy =. 0. then Some s
      else
        Some
          {
            s with
            qx = s.qx +. t.dx;
            qy = s.qy +. t.dy;
            x = s.x +. t.dx;
            y = s.y +. t.dy;
          }
    else None

let marker_position t slot (p : point) =
  match Overlay.endpoint t.route_layer slot with
  | Some xy -> xy
  | None -> (
      match snapped_for t slot p with
      | Some s -> (s.x, s.y)
      | None -> (p.qx, p.qy))

let update_markers t =
  let set i x y =
    Typed_array.set t.markers (2 * i) (Js.number_of_float x);
    Typed_array.set t.markers ((2 * i) + 1) (Js.number_of_float y)
  in
  let batches = ref [] in
  Array.iteri
    (fun slot p ->
      Option.iter
        (fun (p : point) ->
          let x, y = marker_position t slot p in
          set (3 * slot) x y;
          set ((3 * slot) + 1) x y;
          set ((3 * slot) + 2) Map_pack.break Map_pack.break;
          let first = 3 * slot in
          batches :=
            ( `Outline,
              {
                Overlay.first;
                count = 2;
                colour = marker_outline;
                width_px = (2. *. marker_radius) +. 4.;
                style = Stroke;
              } )
            :: ( `Fill,
                 {
                   Overlay.first;
                   count = 2;
                   colour = marker_fill.(slot);
                   width_px = 2. *. marker_radius;
                   style = Stroke;
                 } )
            :: !batches)
        p)
    t.points;
  Overlay.set_points t.overlays t.marker_layer t.markers ~points:6;
  (* Outlines first, then fills, so a marker's outline never covers the other's fill. *)
  let pick k =
    List.filter_map
      (fun (k', b) -> if k == k' then Some b else None)
      (List.rev !batches)
  in
  Overlay.set_batches t.marker_layer (pick `Outline @ pick `Fill)

let update_route t =
  let r = t.routing in
  if t.status = 0 then begin
    let n = Routing.points r in
    let pts =
      if t.dx =. 0. && t.dy =. 0. then Routing.polyline r
      else begin
        let need = 2 * n in
        if t.shifted_poly##.length < need then
          t.shifted_poly <- new%js Typed_array.float32Array (max 256 need);
        let src = Routing.polyline_xy r in
        let dst = t.shifted_poly and dx = t.dx and dy = t.dy in
        for i = 0 to n - 1 do
          let x = src.{2 * i} and y = src.{(2 * i) + 1} in
          let x' = if Float.is_finite x then x +. dx else x
          and y' = if Float.is_finite y then y +. dy else y in
          Typed_array.set dst (2 * i) (Js.number_of_float x');
          Typed_array.set dst ((2 * i) + 1) (Js.number_of_float y')
        done;
        dst
      end
    in
    let smooth =
      match String.lowercase_ascii (profile_names t).(t.profile) with
      | "car" | "bicycle" | "bike" | "cycling" | "foot" | "walk" | "walking" ->
          true
      | _ -> false
    in
    let n =
      Overlay.set_route t.overlays t.route_layer pts ~points:n ~smooth
        ~on_align:(fun () -> update_markers t)
    in
    Overlay.set_batches t.route_layer
      [
        {
          first = 0;
          count = n;
          colour = route_shadow;
          width_px = 9.;
          style = Shadow 3.5;
        };
        {
          first = 0;
          count = n;
          colour = route_casing;
          width_px = 9.;
          style = Stroke;
        };
        {
          first = 0;
          count = n;
          colour = route_inline;
          width_px = 5.5;
          style = Stroke;
        };
        {
          first = 0;
          count = n;
          colour = route_chevron;
          width_px = 5.8;
          style = Chevrons 72.;
        };
      ]
  end
  else Overlay.set_batches t.route_layer []

let finish ~notify t =
  update_route t;
  update_markers t;
  if notify then t.on_change ()

(* ---- Snapping and routing ---- *)

let log_entry t =
  let r = t.routing in
  let base = t.logged mod log_capacity * log_fields in
  let put i v = t.log.{base + i} <- v in
  let s0 = Routing.snapped r 0 and s1 = Routing.snapped r 1 in
  let ok = t.status = 0 in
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
      float t.status;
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

(* Runs [step] until it is done; [`Fetch f] fetches what [f] says (a cell, or the
   skeleton of the profile's group), customises the profile and tries again (unless a
   newer request came meanwhile). Bounded to avoid looping forever if the runtime keeps
   asking for cells already loaded. *)
let max_drive_steps = 64

let drive t gen step k =
  let rec loop async n =
    match step () with
    | `Done -> k async
    | `Fetch _ when n >= max_drive_steps ->
        Gl.report "routing: exceeded cell fetch limit while resolving route";
        t.status <- -1;
        finish ~notify:async t
    | `Fetch f ->
        t.pending <- t.pending + 1;
        ignore
          (f ()
          |> Promise.map (fun () ->
              t.pending <- t.pending - 1;
              if gen = t.gen then
                match customize t t.profile with
                | () -> loop true (n + 1)
                | exception Failure msg ->
                    Gl.report msg;
                    t.status <- -1;
                    finish ~notify:true t)
          |> Promise.catch (fun e ->
              t.pending <- t.pending - 1;
              report_fetch_error e;
              t.on_change ();
              Promise.resolve ()))
  in
  loop false 0

let fetch_needed t () =
  Routing.fetch_needed t.routing (Routing.needed t.routing)

let snap_step t slot () =
  match t.points.(slot) with
  | None -> `Done
  | Some p ->
      let t0 = now () in
      let s =
        Routing.snap t.routing ~slot ~metric:t.profile ~x:(p.qx -. t.dx)
          ~y:(p.qy -. t.dy) ~max_dist:Float.infinity
      in
      t.snap_ms <- now () -. t0;
      if s = 2 then `Fetch (fetch_needed t)
      else begin
        t.snapped.(slot) <- true;
        if s < 0 then Gl.report (Printf.sprintf "routing: rt_snap error %d" s);
        `Done
      end

let route_step t () =
  let r = t.routing in
  match t.points with
  | [| Some p0; Some p1 |]
    when Option.is_some (snapped_for t 0 p0)
         && Option.is_some (snapped_for t 1 p1) ->
      customize t t.profile;
      let t0 = now () in
      t.status <- Routing.route r ~metric:t.profile;
      t.route_ms <- now () -. t0;
      if t.status = 2 then `Fetch (fetch_needed t)
      else begin
        if t.status < 0 then
          Gl.report (Printf.sprintf "routing: rt_route error %d" t.status);
        log_entry t;
        `Done
      end
  | _ ->
      t.status <- 2;
      `Done

let reroute_gen ?(async = false) t gen =
  drive t gen (route_step t) (fun a -> finish ~notify:(async || a) t)

let reroute t =
  t.gen <- t.gen + 1;
  reroute_gen t t.gen

(* Synchronous snap, for the test hooks (every needed cell loaded). *)
let snap_slot t slot = ignore (snap_step t slot ())

let set_point t slot x y =
  t.points.(slot) <- Some { qx = x; qy = y };
  t.snapped.(slot) <- false;
  t.gen <- t.gen + 1;
  let gen = t.gen in
  t.status <- 2;
  (* The other slot is snapped again too: a request it started may have been
     superseded by this one while fetching a cell. *)
  drive t gen (snap_step t slot) (fun a0 ->
      drive t gen
        (snap_step t (1 - slot))
        (fun a1 -> reroute_gen ~async:(a0 || a1) t gen));
  (* While async work is pending, clear any previous route and show the query point. *)
  if t.status = 2 then begin
    update_route t;
    update_markers t
  end;
  t.on_change ()

let click t x y = set_point t (if Option.is_none t.points.(0) then 0 else 1) x y

let set_profile t k =
  if k >= 0 && k < Array.length (profile_names t) then begin
    customize t k;
    t.profile <- k;
    t.gen <- t.gen + 1;
    let gen = t.gen in
    t.snapped.(0) <- false;
    t.snapped.(1) <- false;
    t.status <- 2;
    drive t gen (snap_step t 0) (fun a0 ->
        drive t gen (snap_step t 1) (fun a1 ->
            reroute_gen ~async:(a0 || a1) t gen));
    if t.status = 2 then begin
      update_route t;
      update_markers t
    end;
    t.on_change ()
  end

let clear t =
  t.gen <- t.gen + 1;
  t.points.(0) <- None;
  t.points.(1) <- None;
  t.snapped.(0) <- false;
  t.snapped.(1) <- false;
  t.status <- 2;
  update_route t;
  update_markers t;
  t.on_change ()

let clear_point t slot =
  if slot = 0 || slot = 1 then begin
    t.gen <- t.gen + 1;
    t.points.(slot) <- None;
    t.snapped.(slot) <- false;
    t.status <- 2;
    update_route t;
    update_markers t;
    t.on_change ()
  end

let swap t =
  let p0 = t.points.(0) and p1 = t.points.(1) in
  t.points.(0) <- p1;
  t.points.(1) <- p0;
  t.snapped.(0) <- false;
  t.snapped.(1) <- false;
  t.gen <- t.gen + 1;
  let gen = t.gen in
  t.status <- 2;
  drive t gen (snap_step t 0) (fun a0 ->
      drive t gen (snap_step t 1) (fun a1 ->
          reroute_gen ~async:(a0 || a1) t gen));
  if t.status = 2 then begin
    update_route t;
    update_markers t
  end;
  t.on_change ()

let status t = t.status
let pending t = t.pending

let distance_m t =
  if t.status = 0 then Some (Routing.length_dm t.routing /. 10.) else None

let duration_s t =
  if t.status = 0 then Some (Routing.cost t.routing /. 10.) else None

let point t slot =
  if slot = 0 || slot = 1 then
    Option.map (fun (p : point) -> (p.qx, p.qy)) t.points.(slot)
  else None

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
  if t.status = 0 then begin
    let n = Routing.points t.routing in
    let xy = Routing.polyline_xy t.routing in
    for i = 0 to n - 1 do
      add (xy.{2 * i} +. t.dx) (xy.{(2 * i) + 1} +. t.dy)
    done
  end;
  for slot = 0 to 1 do
    match t.points.(slot) with
    | None -> ()
    | Some p -> (
        match snapped_for t slot p with
        | Some s -> add s.x s.y
        | None -> add p.qx p.qy)
  done;
  if !min_x <=. !max_x && !min_y <=. !max_y then
    Some (!min_x, !min_y, !max_x, !max_y)
  else None

let elevation_stats t sample =
  if t.status <> 0 then None
  else
    let n = Routing.points t.routing in
    if n < 2 then None
    else
      let xy = Routing.polyline_xy t.routing in
      let dx = t.dx and dy = t.dy in
      let total = ref 0 and hits = ref 0 in
      let ascent = ref 0. and descent = ref 0. in
      let anchor = ref nan in
      let feed fx fy =
        incr total;
        match sample ~fx ~fy with
        | None -> ()
        | Some h when Float.is_finite h ->
            incr hits;
            if Float.is_nan !anchor then anchor := h
            else
              let dh = h -. !anchor in
              if dh >=. 3. then begin
                ascent := !ascent +. dh;
                anchor := h
              end
              else if dh <=. -3. then begin
                descent := !descent -. dh;
                anchor := h
              end
        | Some _ -> ()
      in
      let step_m = 30. in
      let acc_d = ref step_m in
      let prev_x = ref nan and prev_y = ref nan in
      for i = 0 to n - 1 do
        let x = xy.{2 * i} +. dx and y = xy.{(2 * i) + 1} +. dy in
        if Float.is_finite x && Float.is_finite y then
          begin if Float.is_nan !prev_x then begin
            feed x y;
            acc_d := 0.;
            prev_x := x;
            prev_y := y
          end
          else begin
            let seg = Float.hypot (x -. !prev_x) (y -. !prev_y) in
            if seg >. 0. then begin
              let rem = ref seg in
              let cur_x = ref !prev_x and cur_y = ref !prev_y in
              let ux = (x -. !prev_x) /. seg and uy = (y -. !prev_y) /. seg in
              while !acc_d +. !rem >=. step_m do
                let take = step_m -. !acc_d in
                cur_x := !cur_x +. (ux *. take);
                cur_y := !cur_y +. (uy *. take);
                rem := !rem -. take;
                acc_d := 0.;
                feed !cur_x !cur_y
              done;
              acc_d := !acc_d +. !rem;
              prev_x := x;
              prev_y := y
            end
          end
          end
        else begin
          prev_x := nan;
          prev_y := nan
        end
      done;
      if Float.is_finite !prev_x then feed !prev_x !prev_y;
      if !total >= 2 && !hits * 4 >= !total * 3 then Some (!ascent, !descent)
      else None

let marker_at t cam (px, py) =
  let near slot =
    match t.points.(slot) with
    | None -> false
    | Some p ->
        let x, y = marker_position t slot p in
        let sx, sy = Camera.to_screen cam (x, y) in
        Float.hypot (sx -. px) (sy -. py) <=. marker_radius +. 6.
  in
  if near 1 then Some 1 else if near 0 then Some 0 else None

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
        Printf.sprintf "route %s: %.2f km, %s (%s, %d arcs, %d points)" name
          (Routing.length_dm r /. 1e4)
          (duration (Routing.cost r))
          (if Routing.kind r = 1 then "along one edge"
           else Printf.sprintf "%d CCH queries" (Routing.queries r))
          (Routing.path_arcs r) (Routing.points r)
    | 1 -> Printf.sprintf "route %s: no route between these points" name
    | 2 when Option.is_none t.points.(0) ->
        Printf.sprintf "route %s: click to set the origin" name
    | 2 -> Printf.sprintf "route %s: click to set the destination" name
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
    match t.points.(i) with
    | None -> inj Js.null
    | Some p ->
        let s = snapped_for t i p in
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
         ("destination", slot 1);
         ("status", jfloat (float t.status));
         ("cost", jfloat (Routing.cost r));
         ("lengthDm", jfloat (Routing.length_dm r));
         ("points", jfloat (float (Routing.points r)));
         ("alignedSegments", jfloat (float (Overlay.matched t.route_layer)));
         ("snapMs", jfloat t.snap_ms);
         ("routeMs", jfloat t.route_ms);
         ( "customizeMs",
           inj (Js.array (Array.map Js.number_of_float t.customize_ms)) );
         ("logged", jfloat (float t.logged));
         ("viewsMade", jfloat (float (Routing.views_made r)));
         ("memoryBytes", jfloat (float (Routing.memory_bytes r)));
         ("pending", jfloat (float t.pending));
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
  t.snapped.(0) <- false;
  t.snapped.(1) <- false;
  snap_slot t 0;
  snap_slot t 1;
  reroute t;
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
  t.snapped.(0) <- false;
  t.snapped.(1) <- false;
  snap_slot t 0;
  snap_slot t 1;
  reroute t;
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
