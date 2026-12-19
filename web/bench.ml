open Js_of_ocaml
open Map_format

type key = { lon : float; lat : float; zoom : float }
type path = { name : string; keys : key list; frames : int; doc : string }

let k lon lat zoom = { lon; lat; zoom }

let view name doc lon lat zoom =
  { name; keys = [ k lon lat zoom ]; frames = 240; doc }

let paths =
  [
    {
      name = "lux-zoom";
      keys = [ k 6.13 49.78 8.5; k 6.1300 49.6116 13.0; k 6.1310 49.6110 17.0 ];
      frames = 480;
      doc = "Luxembourg, country to city to street";
    };
    {
      name = "lux-pan";
      keys = [ k 6.1180 49.6080 16.5; k 6.1450 49.6150 16.5 ];
      frames = 480;
      doc = "Luxembourg city centre, street level";
    };
    {
      name = "lux-mid";
      keys = [ k 5.95 49.52 12.0; k 6.30 49.80 12.0 ];
      frames = 480;
      doc = "Luxembourg, zoom 12, south-west to north-east";
    };
    view "lux-country" "Luxembourg, the country" 6.13 49.78 9.3;
    view "lux-region" "Luxembourg, a region" 5.98 49.50 11.8;
    view "lux-city" "Luxembourg, the city" 6.1300 49.6116 13.0;
    view "lux-street" "Luxembourg, a street" 6.1310 49.6110 16.5;
    {
      name = "paris-zoom";
      keys = [ k 2.35 48.85 9.0; k 2.3488 48.8534 13.0; k 2.3499 48.8530 17.0 ];
      frames = 480;
      doc = "Ile-de-France to Paris to a street";
    };
    {
      name = "paris-pan";
      keys = [ k 2.3300 48.8530 16.5; k 2.3650 48.8570 16.5 ];
      frames = 480;
      doc = "Paris centre, street level";
    };
    {
      name = "paris-mid";
      keys = [ k 2.20 48.80 12.0; k 2.50 48.92 12.0 ];
      frames = 480;
      doc = "Paris, zoom 12, west to east";
    };
    view "paris-city" "Paris, the city" 2.3488 48.8534 13.0;
    view "paris-street" "Paris, a street" 2.3499 48.8530 16.5;
    {
      name = "monaco-pan";
      keys = [ k 7.4150 43.7320 16.0; k 7.4300 43.7400 16.0 ];
      frames = 120;
      doc = "Monaco, street level (tests)";
    };
  ]

let find name = List.find_opt (fun p -> String.equal p.name name) paths

type mode = Warm | Cold

type env = {
  gl : Gl.ctx;
  canvas : Dom_html.canvasElement Js.t;
  cam : Camera.t;
  frame : Map_pack.frame;
  loader : Chunk_loader.t option;
  labels : (unit -> Label_layer.stats) option;
  render : unit -> Renderer.stats;
  resize : unit -> unit;
  hold : bool -> unit;
  decoder : string;
  map : string;
}

let now () = Js.to_float Performance.performance##now

let raf f =
  ignore
    (Dom_html.window##requestAnimationFrame
       (Js.wrap_callback (fun ts -> f (Js.to_float ts))))

(* ---- The camera along a path ---- *)

let place env path ~frames i =
  let keys = Array.of_list path.keys in
  let nk = Array.length keys in
  let a, b, t =
    if nk = 1 || frames <= 1 then (keys.(0), keys.(0), 0.)
    else
      let u = float i /. float (frames - 1) *. float (nk - 1) in
      let s = min (nk - 2) (int_of_float u) in
      (keys.(s), keys.(s + 1), u -. float s)
  in
  let lerp p q = p +. (t *. (q -. p)) in
  let f = env.frame in
  env.cam.cx <-
    lerp (Mercator.x_of_lon a.lon) (Mercator.x_of_lon b.lon) -. f.origin_x;
  env.cam.cy <-
    lerp (Mercator.y_of_lat a.lat) (Mercator.y_of_lat b.lat) -. f.origin_y;
  env.cam.zoom <-
    Float.min Camera.max_zoom (Float.max Camera.min_zoom (lerp a.zoom b.zoom))

(* ---- GPU time: one timer query around each whole frame ---- *)

type timer = {
  available : bool;
  begin_ : unit -> unit;
  end_ : unit -> unit;
  poll : unit -> Js.Unsafe.any Js.Opt.t;
  dispose : unit -> unit;
}

let timer gl =
  let o =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         {|(function (gl) {
             var ext = gl.getExtension('EXT_disjoint_timer_query_webgl2');
             var qs = [], disjoint = false;
             if (ext) gl.getParameter(ext.GPU_DISJOINT_EXT);
             function clear() {
               qs.forEach(function (q) { gl.deleteQuery(q); });
               qs = [];
             }
             return {
               available: !!ext,
               begin: function () { if (!ext) return; var q = gl.createQuery(); gl.beginQuery(ext.TIME_ELAPSED_EXT, q); qs.push(q); },
               end: function () { if (ext) gl.endQuery(ext.TIME_ELAPSED_EXT); },
               poll: function () {
                 if (!ext) return { ms: [], disjoint: false };
                 if (gl.getParameter(ext.GPU_DISJOINT_EXT)) disjoint = true;
                 for (var i = 0; i < qs.length; i++) if (!gl.getQueryParameter(qs[i], gl.QUERY_RESULT_AVAILABLE)) return null;
                 var ms = qs.map(function (q) { return gl.getQueryParameter(q, gl.QUERY_RESULT) / 1e6; });
                 clear();
                 return { ms: ms, disjoint: disjoint };
               },
               dispose: clear
             }; })|})
      [| Js.Unsafe.inject gl |]
  in
  {
    available = Js.to_bool (Js.Unsafe.get o (Js.string "available"));
    begin_ =
      (fun () -> ignore (Js.Unsafe.meth_call o "begin" [||] : Js.Unsafe.any));
    end_ = (fun () -> ignore (Js.Unsafe.meth_call o "end" [||] : Js.Unsafe.any));
    poll = (fun () -> Js.Unsafe.meth_call o "poll" [||]);
    dispose =
      (fun () -> ignore (Js.Unsafe.meth_call o "dispose" [||] : Js.Unsafe.any));
  }

(* ---- Statistics ---- *)

let percentile sorted p =
  let n = Array.length sorted in
  if n = 0 then nan
  else
    sorted.(max 0 (min (n - 1) (int_of_float (Float.ceil (p *. float n)) - 1)))

let num x = Js.Unsafe.inject (Js.number_of_float x)
let str s = Js.Unsafe.inject (Js.string s)
let obj l = Js.Unsafe.inject (Js.Unsafe.obj (Array.of_list l))
let round3 x = if Float.is_nan x then x else Float.round (x *. 1000.) /. 1000.

let summary values =
  let s = Array.of_list values in
  Array.sort Float.compare s;
  let n = Array.length s in
  let mean = if n = 0 then nan else Array.fold_left ( +. ) 0. s /. float n in
  let q p = round3 (percentile s p) in
  ( obj
      [
        ("n", num (float n));
        ("mean", num (round3 mean));
        ("p50", num (q 0.5));
        ("p90", num (q 0.9));
        ("p95", num (q 0.95));
        ("p99", num (q 0.99));
        ("max", num (q 1.));
      ],
    fun p -> percentile s p )

let fmt x = if Float.is_nan x then "n/a" else Printf.sprintf "%.1f" x

(* ---- Showing the result ---- *)

let show lines json =
  let doc = Dom_html.document in
  let div =
    match Js.Opt.to_option (doc##getElementById (Js.string "bench")) with
    | Some d -> d
    | None ->
        let d = Dom_html.createDiv doc in
        d##.id := Js.string "bench";
        d##setAttribute (Js.string "style")
          (Js.string
             "position:fixed;left:0;right:0;bottom:0;max-height:70%;overflow:auto;z-index:3;padding:8px;background:rgba(255,255,255,0.94);color:#111;font:13px/1.35 \
              ui-monospace,monospace;white-space:pre-wrap;word-break:break-all;border-top:2px \
              solid #333");
        Dom.appendChild doc##.body d;
        d
  in
  div##.textContent :=
    Js.some (Js.string (String.concat "\n" lines ^ "\n\n" ^ json))

(* ---- A run ---- *)

let running = ref false

let of_spec (spec : Js.Unsafe.any) =
  let mode_of = function
    | Some "cold" -> Ok (Some Cold)
    | Some "warm" | None -> Ok None
    | Some m -> Error ("bench: unknown mode " ^ m)
  in
  match Js.to_string (Js.typeof spec) with
  | "string" -> (
      let name = Js.to_string (Js.Unsafe.coerce spec) in
      match find name with
      | Some p -> Ok (p, None, None)
      | None -> Error ("bench: no path named " ^ name))
  | "object" when Js.Unsafe.equals spec Js.null ->
      Error "bench: argument is null"
  | "object" -> (
      let field f = Js.Optdef.to_option (Js.Unsafe.get spec (Js.string f)) in
      let string_field f =
        Option.map (fun v -> Js.to_string (Js.Unsafe.coerce v)) (field f)
      in
      let int_field f =
        Option.bind (field f) (fun v ->
            let x = Js.float_of_number (Js.Unsafe.coerce v) in
            if Float.is_finite x then Some (int_of_float x) else None)
      in
      let name = Option.value (string_field "name") ~default:"custom" in
      let frames = int_field "frames" in
      match mode_of (string_field "mode") with
      | Error e -> Error e
      | Ok mode -> (
          match field "path" with
          | Some p ->
              let is_array =
                Js.to_bool
                  (Js.Unsafe.meth_call Js.Unsafe.global##._Array "isArray"
                     [| p |])
              in
              if not is_array then
                Error "bench: path must be [[lon, lat, zoom], ...]"
              else
                let a : Js.number Js.t Js.js_array Js.t Js.js_array Js.t =
                  Js.Unsafe.coerce p
                in
                let keys =
                  List.init a##.length (fun i ->
                      let e =
                        Js.Optdef.get (Js.array_get a i) (fun () ->
                            Js.array [||])
                      in
                      let c j =
                        Js.float_of_number
                          (Js.Optdef.get (Js.array_get e j) (fun () ->
                               Js.number_of_float nan))
                      in
                      { lon = c 0; lat = c 1; zoom = c 2 })
                in
                if
                  List.is_empty keys
                  || List.exists
                       (fun k ->
                         (not (Float.is_finite k.lon))
                         || (not (Float.is_finite k.lat))
                         || not (Float.is_finite k.zoom))
                       keys
                then Error "bench: path must be [[lon, lat, zoom], ...]"
                else
                  Ok
                    ( {
                        name;
                        keys;
                        frames = Option.value frames ~default:240;
                        doc = "custom";
                      },
                      mode,
                      frames )
          | None -> (
              match find name with
              | Some p -> Ok (p, mode, frames)
              | None -> Error ("bench: no path named " ^ name))))
  | t -> Error ("bench: argument of type " ^ t)

(* The browser's long animation frames and long tasks (over 50 ms) during a run, for
   [detail]: a PerformanceObserver of each, where supported. *)
let observe_long_frames () =
  Js.Unsafe.fun_call
    (Js.Unsafe.js_expr
       {|(function () {
           var out = { loaf: [], longtask: [], unsupported: [] }, obs = [];
           function loaf(e) {
             return { start: e.startTime, duration: e.duration, blocking: e.blockingDuration, renderStart: e.renderStart,
                      styleStart: e.styleAndLayoutStart,
                      scripts: (e.scripts || []).map(function (s) {
                        return { type: s.invokerType, invoker: s.invoker, start: s.startTime, exec: s.executionStart,
                                 duration: s.duration, layout: s.forcedStyleAndLayoutDuration }; }) };
           }
           function take(list) {
             list.getEntries().forEach(function (e) {
               if (e.entryType === 'long-animation-frame') out.loaf.push(loaf(e));
               else out.longtask.push({ start: e.startTime, duration: e.duration });
             });
           }
           ['long-animation-frame', 'longtask'].forEach(function (type) {
             try { var o = new PerformanceObserver(take); o.observe({ type: type }); obs.push(o); }
             catch (e) { out.unsupported.push(type); }
           });
           return function () {
             obs.forEach(function (o) { take({ getEntries: function () { return o.takeRecords(); } }); o.disconnect(); });
             return out;
           };
         })|})
    [||]

let visibility () =
  Js.to_string (Js.Unsafe.get Dom_html.document (Js.string "visibilityState"))

let js_error msg =
  Promise.error_of_any
    (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg)))

let run env ?(mode = Warm) ?frames ?(cache_mb = 1000.) ?(detail = false) path =
  if !running then Promise.reject (js_error "a benchmark is already running")
  else begin
    running := true;
    let promise, resolve, reject = Promise.with_resolvers () in
    let frames = max 1 (Option.value frames ~default:path.frames) in
    let started = now () and visibility_before = visibility () in
    env.hold true;
    let old_limit =
      Option.map (fun l -> (Chunk_loader.stats l).limit_bytes) env.loader
    in
    let dispose_timer = ref ignore in
    let cleaned = ref false in
    let cleanup () =
      if not !cleaned then begin
        cleaned := true;
        !dispose_timer ();
        (match (env.loader, old_limit) with
        | Some l, Some lim -> Chunk_loader.set_limit l lim
        | _ -> ());
        env.hold false;
        running := false
      end
    in
    let safe_raf f =
      raf (fun ts ->
          try f ts
          with exn ->
            cleanup ();
            reject (js_error ("bench: " ^ Printexc.to_string exn)))
    in
    (* At most 1000 MB: an int holds 31 bits under wasm_of_ocaml. *)
    Option.iter
      (fun l ->
        Chunk_loader.set_limit l
          (int_of_float (Float.min 1000. cache_mb *. 1048576.)))
      env.loader;
    let fetched () =
      match env.loader with
      | Some l -> (Chunk_loader.stats l).fetched_bytes
      | None -> 0.
    in
    let uploads () =
      match env.loader with
      | Some l -> (Chunk_loader.stats l).uploads
      | None -> 0
    in
    let settled () =
      match env.loader with
      | None -> true
      | Some l ->
          Chunk_loader.update l env.cam;
          Chunk_loader.settled l
    in
    (* 1. The refresh period, nothing drawn. *)
    let stamps = ref [] in
    let rec calibrate k ts =
      stamps := ts :: !stamps;
      if k < 40 then safe_raf (calibrate (k + 1)) else warm_up ()
    (* 2. Warm: every frame of the path, loaded and drawn once. *)
    and warm_up () =
      let t0 = now () in
      (* Chunk timings: those of the warm-up (warm), of the run (cold). *)
      Option.iter Chunk_loader.clear_timings env.loader;
      match (mode, env.loader) with
      | Warm, Some l ->
          Chunk_loader.forget_tier l;
          let i = ref 0 and drawn_uploads = ref (-1) in
          let rec tick _ =
            let budget = now () +. 40. in
            let waiting = ref false in
            (* The canvas may still change size (a phone settling its layout). *)
            env.resize ();
            while (not !waiting) && !i < frames && now () <. budget do
              place env path ~frames !i;
              if settled () then begin
                if uploads () <> !drawn_uploads then begin
                  ignore (env.render () : Renderer.stats);
                  drawn_uploads := uploads ()
                end;
                incr i
              end
              else waiting := true
            done;
            if !i < frames then safe_raf tick
            else measure ~warm_ms:(now () -. t0)
          in
          safe_raf tick
      | Cold, Some l ->
          Chunk_loader.reset l;
          measure ~warm_ms:0.
      | _, None -> measure ~warm_ms:0.
    (* 3. The measured walk. *)
    and measure ~warm_ms =
      Option.iter Chunk_loader.forget_tier env.loader;
      let timer = timer env.gl in
      dispose_timer := timer.dispose;
      let fetched0 = fetched () and uploads0 = uploads () in
      let ts = Array.make frames 0.
      and cpu = Array.make frames 0.
      and entry = Array.make frames 0.
      and lcpu = Array.make frames 0.
      and lparts = Array.make frames [||] in
      let measure_start = now () in
      let long_frames =
        if detail then Some (observe_long_frames ()) else None
      in
      let calls = Array.make frames 0
      and tris = Array.make frames 0
      and incomplete = ref 0 in
      (* Labels: the time of each placement and of each layout during the walk. *)
      let label0 = Option.map (fun f -> f ()) env.labels in
      let places = ref []
      and layouts = ref []
      and last_label = ref label0
      and label_cpu = ref []
      and new_jobs = ref [] in
      (* Sets of label chunks placed during the walk: latency and work until shown. *)
      let jobs = ref [] and job_work = ref [] and job_frames = ref [] in
      let t_start = ref 0. in
      let rec frame i stamp =
        if i = 0 then t_start := now ();
        ts.(i) <- stamp;
        entry.(i) <- now ();
        place env path ~frames i;
        timer.begin_ ();
        let t0 = now () in
        let s = env.render () in
        cpu.(i) <- now () -. t0;
        timer.end_ ();
        calls.(i) <- s.draw_calls;
        tris.(i) <- s.triangles;
        (match (env.labels, !last_label) with
        | Some f, Some (b : Label_layer.stats) ->
            let a = f () in
            if a.placements > b.placements then places := a.place_ms :: !places;
            if a.layouts > b.layouts then layouts := a.layout_ms :: !layouts;
            if a.jobs > b.jobs then begin
              jobs := a.job_ms :: !jobs;
              job_work := a.job_work_ms :: !job_work;
              job_frames := float a.job_frames :: !job_frames
            end;
            if a.new_jobs > b.new_jobs then
              new_jobs := a.new_job_ms :: !new_jobs;
            label_cpu := (a.update_ms +. a.draw_ms) :: !label_cpu;
            lcpu.(i) <- a.update_ms +. a.draw_ms;
            (let f = a.frame in
             lparts.(i) <-
               [|
                 f.f_place;
                 f.f_apply;
                 f.f_read;
                 f.f_raster;
                 f.f_atlas;
                 f.f_layout;
                 f.f_upload;
                 f.f_reset;
                 f.f_readback;
                 float f.f_texts;
                 float f.f_uploads;
               |]);
            last_label := Some a
        | _ -> ());
        (match env.loader with
        | Some l when not (Chunk_loader.stats l).complete -> incr incomplete
        | _ -> ());
        if i + 1 < frames then safe_raf (frame (i + 1))
        else begin
          let path_end = now () in
          let fetched_run = fetched () -. fetched0
          and uploads_run = uploads () - uploads0 in
          (* 4. The last view until settled. *)
          let rec settle _ =
            if settled () || now () -. path_end >. 60000. then begin
              let settle_ms = now () -. path_end in
              let t_poll = now () in
              (* 5. The GPU times, once available. *)
              let rec gpu _ =
                match Js.Opt.to_option (timer.poll ()) with
                | None when now () -. t_poll <. 5000. -> safe_raf gpu
                | r ->
                    if Option.is_none r then timer.dispose ();
                    finish ~warm_ms ~path_ms:(path_end -. !t_start) ~settle_ms
                      ~fetched_run ~uploads_run r
              in
              safe_raf gpu
            end
            else begin
              ignore (env.render () : Renderer.stats);
              safe_raf settle
            end
          in
          settle 0.
        end
      and finish ~warm_ms ~path_ms ~settle_ms ~fetched_run ~uploads_run gpu =
        let period =
          let s = Array.of_list !stamps in
          Array.sort Float.compare s;
          let iv =
            Array.init (Array.length s - 1) (fun i -> s.(i + 1) -. s.(i))
          in
          Array.sort Float.compare iv;
          percentile iv 0.5
        in
        let intervals =
          List.init (frames - 1) (fun i -> ts.(i + 1) -. ts.(i))
        in
        let dropped =
          if not (period >. 0.) then 0
          else
            List.fold_left
              (fun a iv ->
                if iv >. 1.5 *. period then
                  a + int_of_float (Float.round (iv /. period)) - 1
                else a)
              0 intervals
        in
        let frame_s, frame_q = summary intervals in
        let cpu_s, cpu_q = summary (Array.to_list cpu) in
        (* Frames over 16 ms: intervals longer than 16.7 ms by more than a twentieth
           of a frame (the timestamps' jitter), and main-thread CPU over 16 ms. *)
        let frames_over =
          if not (period >. 0.) then 0
          else
            List.length (List.filter (fun iv -> iv >. period *. 1.05) intervals)
        and cpu_over_16 =
          Array.fold_left (fun a c -> if c >. 16. then a + 1 else a) 0 cpu
        in
        let gpu_ms, gpu_state =
          match gpu with
          | None ->
              ( [],
                if timer.available then "results not available"
                else "no EXT_disjoint_timer_query_webgl2" )
          | Some r ->
              let ms : Js.number Js.t Js.js_array Js.t =
                Js.Unsafe.get r (Js.string "ms")
              in
              let l =
                List.init ms##.length (fun i ->
                    Js.float_of_number
                      (Js.Optdef.get (Js.array_get ms i) (fun () ->
                           Js.number_of_float nan)))
              in
              let disjoint =
                Js.to_bool (Js.Unsafe.get r (Js.string "disjoint"))
              in
              if not timer.available then
                ([], "no EXT_disjoint_timer_query_webgl2")
              else if disjoint then ([], "disjoint (discarded)")
              else (l, "EXT_disjoint_timer_query_webgl2, one query per frame")
        in
        let gpu_s, gpu_q = summary gpu_ms in
        let place_s, place_q = summary !places
        and layout_s, layout_q = summary !layouts in
        let lcpu_s, lcpu_q = summary !label_cpu in
        let newjob_s, newjob_q = summary !new_jobs in
        let job_s, job_q = summary !jobs
        and jobw_s, _ = summary !job_work
        and jobf_s, _ = summary !job_frames in
        let label_end = Option.map (fun f -> f ()) env.labels in
        let label_fields, label_lines =
          match label_end with
          | None -> ([], [])
          | Some (s : Label_layer.stats) ->
              ( [
                  ("labelsDrawn", num (float s.drawn));
                  ("labelsPlaced", num (float s.placed));
                  ("labelCandidates", num (float s.candidates));
                  ("labelsDropped", num (float s.dropped));
                  ("placements", num (float (List.length !places)));
                  ("placeMs", place_s);
                  ("labelLayouts", num (float (List.length !layouts)));
                  ("labelLayoutMs", layout_s);
                  ("labelCpuMs", lcpu_s);
                  ("labelNewJobs", num (float (List.length !new_jobs)));
                  ("labelNewJobMs", newjob_s);
                  ("labelJobs", num (float (List.length !jobs)));
                  ("labelJobMs", job_s);
                  ("labelJobWorkMs", jobw_s);
                  ("labelJobFrames", jobf_s);
                  ("atlasEvictions", num (float s.atlas.evictions));
                  ("atlasBytes", num (float s.atlas.bytes));
                  ("atlasEntries", num (float s.atlas.entries));
                  ("atlasUsed", num s.atlas.used);
                  ("atlasResets", num (float s.atlas.resets));
                  ("glyphRasterMs", num (round3 s.atlas.raster_ms));
                  ("textsMeasured", num (float s.atlas.measured));
                  ("textsMeasureMs", num (round3 s.atlas.measure_ms));
                  ("poisPlaced", num (float s.pois));
                  ("poiCandidates", num (float s.poi_candidates));
                ],
                [
                  Printf.sprintf
                    "labels: CPU per frame (update and draw) p50 %s p95 %s max \
                     %s ms"
                    (fmt (lcpu_q 0.5))
                    (fmt (lcpu_q 0.95))
                    (fmt (lcpu_q 1.));
                  Printf.sprintf
                    "labels: %d sets placed, from loaded to shown p50 %s max \
                     %s ms"
                    (List.length !jobs)
                    (fmt (job_q 0.5))
                    (fmt (job_q 1.));
                  Printf.sprintf
                    "labels: %d new sets taken, p50 %s max %s ms each"
                    (List.length !new_jobs)
                    (fmt (newjob_q 0.5))
                    (fmt (newjob_q 1.));
                  Printf.sprintf
                    "labels: %d drawn, %d placed of %d (%d dropped) · %d \
                     placements p50 %s max %s ms · %d layouts p50 %s p95 %s \
                     max %s ms · atlas %d texts, %.1f MB, %.0f%% used, %d \
                     resets, %d shelves evicted"
                    s.drawn s.placed s.candidates s.dropped
                    (List.length !places)
                    (fmt (place_q 0.5))
                    (fmt (place_q 1.))
                    (List.length !layouts)
                    (fmt (layout_q 0.5))
                    (fmt (layout_q 0.95))
                    (fmt (layout_q 1.))
                    s.atlas.entries
                    (float s.atlas.bytes /. 1048576.)
                    (100. *. s.atlas.used) s.atlas.resets s.atlas.evictions;
                ] )
        in
        let timings =
          match env.loader with Some l -> Chunk_loader.timings l | None -> []
        in
        let field f = List.map f timings in
        let read_s, read_q =
          summary (field (fun (t : Chunk_loader.timing) -> t.read_ms))
        in
        let dec_s, dec_q =
          summary (field (fun (t : Chunk_loader.timing) -> t.decode_ms))
        in
        let up_s, up_q =
          summary (field (fun (t : Chunk_loader.timing) -> t.upload_ms))
        in
        let check_s, _ =
          summary (field (fun (t : Chunk_loader.timing) -> t.check_ms))
        in
        let calls_s, calls_q =
          summary (Array.to_list (Array.map float calls))
        in
        let tris_s, _ = summary (Array.to_list (Array.map float tris)) in
        let ls = Option.map Chunk_loader.stats env.loader in
        let cached =
          match ls with Some s -> float s.cached_bytes | None -> nan
        in
        let valid = mode == Cold || (fetched_run =. 0. && uploads_run = 0) in
        let build =
          match Sys.backend_type with
          | Other s -> s
          | Native -> "native"
          | Bytecode -> "bytecode"
        in
        let w = env.canvas##.width and h = env.canvas##.height in
        let renderer = Gl.renderer_name env.gl in
        let ua = Js.to_string Dom_html.window##.navigator##.userAgent in
        let mode_name = match mode with Warm -> "warm" | Cold -> "cold" in
        (* detail: every frame, every answer handled, every request and the browser's
           long frames, in ms of performance.now () (runStart: the first frame). *)
        let detail_fields =
          if not detail then []
          else
            let arr l = Js.Unsafe.inject (Js.array (Array.of_list l)) in
            let nums l = arr (List.map (fun x -> num (round3 x)) l) in
            let deliveries =
              match env.loader with
              | Some l -> Chunk_loader.deliveries l
              | None -> []
            in
            let requests : Js.Unsafe.any =
              match env.loader with
              | Some l ->
                  Js.Unsafe.fun_call
                    (Js.Unsafe.js_expr
                       "(function (l, t) { return l.filter(function (r) { \
                        return r[4] >= t; }); })")
                    [| Chunk_loader.log l; num measure_start |]
              | None -> arr []
            in
            [
              ("runStart", num (round3 !t_start));
              ( "frameLog",
                arr
                  (List.init frames (fun i ->
                       nums
                         ([ ts.(i); entry.(i); cpu.(i); lcpu.(i) ]
                         @ Array.to_list lparts.(i)))) );
              ( "deliveryLog",
                arr
                  (List.map
                     (fun (d : Chunk_loader.delivery) ->
                       nums
                         [
                           d.at;
                           float d.chunks;
                           float d.bytes;
                           (match d.source with
                           | Network -> 0.
                           | Store -> 1.
                           | Queue -> 2.);
                           d.receive_ms;
                           d.evict_ms;
                           d.refill_ms;
                           d.total_ms;
                         ])
                     deliveries) );
              ( "chunkLog",
                arr
                  (List.map
                     (fun (c : Chunk_loader.timing) ->
                       nums
                         [
                           c.at;
                           float c.chunk;
                           float c.nth;
                           float c.length;
                           float c.triangles;
                           c.read_ms;
                           c.decode_ms;
                           c.upload_ms;
                           c.check_ms;
                         ])
                     timings) );
              ("requestLog", requests);
              ( "longFrames",
                match long_frames with
                | Some stop -> Js.Unsafe.fun_call stop [||]
                | None -> arr [] );
            ]
        in
        let result =
          obj
            ([
               ("name", str path.name);
               ("doc", str path.doc);
               ("mode", str mode_name);
               ("frames", num (float frames));
               ("map", str env.map);
               ("decoder", str env.decoder);
               ("build", str build);
               ("profile", str Build_info.profile);
               ("userAgent", str ua);
               ("renderer", str renderer);
               ( "canvas",
                 obj [ ("width", num (float w)); ("height", num (float h)) ] );
               ("cssWidth", num env.cam.width);
               ("cssHeight", num env.cam.height);
               ("dpr", num env.cam.dpr);
               ("refreshMs", num (round3 period));
               ("frameMs", frame_s);
               ("dropped", num (float dropped));
               ("framesOver", num (float frames_over));
               ("cpuOver16", num (float cpu_over_16));
               ("cpuMs", cpu_s);
               ("gpuMs", gpu_s);
               ("gpu", str gpu_state);
               ("drawCalls", calls_s);
               ("triangles", tris_s);
               ("incompleteFrames", num (float !incomplete));
               ("pathMs", num (round3 path_ms));
               ("settleMs", num (round3 settle_ms));
               ("warmupMs", num (round3 warm_ms));
               ("chunks", num (float (List.length timings)));
               ("chunkReadMs", read_s);
               ("chunkDecodeMs", dec_s);
               ("chunkUploadMs", up_s);
               ("chunkCheckMs", check_s);
               ("fetchedBytes", num fetched_run);
               ("uploadsDuringRun", num (float uploads_run));
               ("gpuBytesCached", num cached);
               ("valid", Js.Unsafe.inject (Js.bool valid));
               ("visibilityBefore", str visibility_before);
               ("visibilityAfter", str (visibility ()));
               ("totalMs", num (round3 (now () -. started)));
             ]
            @ label_fields @ detail_fields)
        in
        let json : Js.js_string Js.t =
          Js.Unsafe.fun_call
            (Js.Unsafe.js_expr "(function (o) { return JSON.stringify(o); })")
            [| result |]
        in
        let lines =
          [
            Printf.sprintf "bench %s (%s, %d frames): %s" path.name mode_name
              frames path.doc;
            Printf.sprintf "%s decoder · %s %s · %dx%d px at dpr %g" env.decoder
              build Build_info.profile w h env.cam.dpr;
            renderer;
            Printf.sprintf
              "refresh %.2f ms · frame p50 %s p90 %s p95 %s p99 %s max %s ms · \
               %d dropped"
              period
              (fmt (frame_q 0.5))
              (fmt (frame_q 0.9))
              (fmt (frame_q 0.95))
              (fmt (frame_q 0.99))
              (fmt (frame_q 1.))
              dropped;
            Printf.sprintf
              "CPU to issue p50 %s p95 %s max %s ms · GPU p50 %s p95 %s max %s \
               ms (%s)"
              (fmt (cpu_q 0.5))
              (fmt (cpu_q 0.95))
              (fmt (cpu_q 1.))
              (fmt (gpu_q 0.5))
              (fmt (gpu_q 0.95))
              (fmt (gpu_q 1.))
              gpu_state;
            Printf.sprintf
              "draw calls p50 %s max %s · %d frames incomplete · settled %.0f \
               ms after the path"
              (fmt (calls_q 0.5))
              (fmt (calls_q 1.))
              !incomplete settle_ms;
            Printf.sprintf
              "chunks %d: read p50 %s, decode p50 %s p95 %s max %s, upload p50 \
               %s p95 %s max %s ms"
              (List.length timings)
              (fmt (read_q 0.5))
              (fmt (dec_q 0.5))
              (fmt (dec_q 0.95))
              (fmt (dec_q 1.))
              (fmt (up_q 0.5))
              (fmt (up_q 0.95))
              (fmt (up_q 1.));
            Printf.sprintf
              "fetched %.2f MB during the run · GPU cache %.1f MB · %s"
              (fetched_run /. 1048576.) (cached /. 1048576.)
              (if valid then "valid"
               else "INVALID: chunks loaded during a warm run");
          ]
          @ label_lines
        in
        show lines (Js.to_string json);
        Js.Unsafe.set
          (Js.Unsafe.get Js.Unsafe.global (Js.string "__map"))
          (Js.string "benchResult") result;
        cleanup ();
        resolve result
      in
      safe_raf (frame 0)
    in
    safe_raf (calibrate 0);
    promise
  end
