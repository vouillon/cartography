(** Benchmark mode (M6c): a scripted, deterministic pan or zoom path, drawn once
    per animation frame, with the camera a function of the frame number (not of
    the time), so that every run draws the same frames whatever the device.

    {b Modes.} [Warm] (default): the path is first walked without measuring,
    waiting at each step until its chunks are loaded and drawing it once (so
    that every chunk has been drawn before: drivers upload lazily), then walked
    again, measured; a run during which a chunk was fetched or uploaded is
    flagged invalid. [Cold]: the cache is emptied first (every chunk freed,
    requests aborted; the server sends [no-store], so nothing comes from the
    HTTP cache), and the measured walk includes the loading; the view at the end
    of the path is then drawn until it is settled.

    {b Measured} (see {!result} in [web/README.md]): the refresh period of the
    display (median of 40 animation frames with nothing drawn); frame times from
    the [requestAnimationFrame] timestamps (p50, p90, p95, p99, max) and the
    frames dropped (intervals of more than 1.5 periods count
    [round (interval / period) - 1]); the CPU time to issue each frame; the GPU
    time of each frame by one [EXT_disjoint_timer_query_webgl2] query around the
    whole frame, when the device has the extension (per-pass queries are
    meaningless on tilers such as Mali); draw calls and triangles per frame; per
    chunk received: read, decode and upload times on the main thread; bytes
    fetched; GPU bytes cached; time to settled; the canvas size in device
    pixels, the device pixel ratio, the GPU, the triangle decoder, the build
    (wasm or js, release or dev), and [document.visibilityState] before and
    after.

    The result is a JSON object, left in [window.__map.benchResult] and shown on
    the page when the run ends (so that a person holding a phone can read it).
*)

open Js_of_ocaml

type key = { lon : float; lat : float; zoom : float }

type path = {
  name : string;
  keys : key list;  (** Evenly spaced over the frames; one key: a fixed view. *)
  frames : int;
  doc : string;
}

val paths : path list
(** The named paths: [lux-zoom] (country to street), [lux-pan] (street level
    across the city centre), [lux-mid] (zoom 12), the four views [lux-country],
    [lux-region], [lux-city], [lux-street]; the same for Paris ([paris-zoom],
    [paris-pan], [paris-mid], [paris-city], [paris-street]); and [monaco-pan]
    (tests). *)

val find : string -> path option

type mode = Warm | Cold

type env = {
  gl : Gl.ctx;
  canvas : Dom_html.canvasElement Js.t;
  cam : Camera.t;
  frame : Map_format.Map_pack.frame;
  loader : Chunk_loader.t option;
      (** [None] for a map pack (M6a): nothing loads. *)
  labels : (unit -> Label_layer.stats) option;
      (** Chunked maps with labels (M9). *)
  render : unit -> Renderer.stats;
      (** Draws one frame now, as the page does. *)
  resize : unit -> unit;
      (** Follows the canvas size (as drawing a frame does). *)
  hold : bool -> unit;
      (** [true]: the page's own redraws (chunks arriving, input) are suspended.
      *)
  decoder : string;
      (** The decoder of coded triangles: [wasm], [ocaml] or [bytes]; [pack] for
          an M6a pack. *)
  map : string;  (** The URL of the map. *)
}

val run :
  env ->
  ?mode:mode ->
  ?frames:int ->
  ?cache_mb:float ->
  ?detail:bool ->
  path ->
  Js.Unsafe.any Promise.t
(** Runs a benchmark (one at a time: a second call while one runs fails); the
    promise gives the result object. [cache_mb] (default 1000, the most an OCaml
    int holds in bytes under wasm_of_ocaml, so that the whole path stays loaded)
    is the cache limit during the run; the previous one is restored after.
    [detail] (default [false]; [benchdetail=1] in the URL) adds the run's
    timeline to the result, times in ms of [performance.now ()]: [runStart] (the
    first frame); [frameLog], per frame
    [[rAF stamp, callback entry, CPU ms, labels CPU ms, then its parts
     ({!Label_layer.frame}): place, apply, read, raster, atlas, layout, upload,
     reset, readback, texts, uploads]]; [deliveryLog], per answer handled
    ({!Chunk_loader.deliveries})
    [[start, chunks, bytes, source (0 HTTP, 1 store, 2 queue), receive ms, evict
     ms, refill ms, total ms]]; [chunkLog], per chunk read
    ({!Chunk_loader.timings})
    [[start, chunk, position in its task, bytes, triangles, read ms, decode ms,
     upload ms, of which getError ms]]; [requestLog], the HTTP requests made
    during the run ({!Chunk_loader.log}); [longFrames], the browser's long
    animation frames and long tasks (over 50 ms;
    [{ loaf, longtask, unsupported }]). *)

val of_spec : Js.Unsafe.any -> (path * mode option * int option, string) result
(** A path from the argument of [__map.bench]: a name, or an object
    [{ name, path: [[lon, lat, zoom], ...], frames, mode: "warm" | "cold" }]
    (with [path], a path of its own; without, the named one). *)
