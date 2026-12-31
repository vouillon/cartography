(** Off-main-thread v3 geometry chunk decoder pool ([web/decode_worker.js]),
    running a pre-compiled [data/tricodec.wasm] (ABI v4) across one or more
    dedicated Web Workers and transferring recycled renderer-ready buffers back
    to the main thread. When connected to the offline store via
    [?make_store_port], OPFS reads and verified HTTP range fetches stream
    directly from [store_worker.js] into each decode worker without an
    intermediate main-thread hop. *)

open Js_of_ocaml

type t
type prestarted

val prestart : ?script:string -> count:int -> unit -> prestarted option
(** Spawns [count] decode workers early at startup so their scripts load in
    parallel with manifest and Wasm fetches. *)

val discard_prestarted : prestarted -> unit
(** Terminates pre-started workers if they are not used (e.g. non-v3 pack or
    [decodeworker=0]). *)

val create :
  ?script:string ->
  ?prestarted:prestarted ->
  ?count:int ->
  ?make_store_port:(unit -> Js.Unsafe.any option) ->
  ?tall_config:
    float * int array * int array * float array * float array * int array ->
  wasm_module:Tri_wasm.module_ ->
  buckets:int ->
  dashed:bool array ->
  has_offset:bool array ->
  smoothing:Tri_wasm.smoothing option ->
  unit ->
  t option
(** Initializes a pool of decode workers with the pre-compiled [wasm_module],
    the manifest's dashed/offset masks, and optional per-worker [MessagePort]s
    to [store_worker.js]. Reuses [prestarted] workers when supplied. Returns
    [None] if [Worker] is unavailable or no worker starts. *)

val share : ?tall:bool -> t -> t
(** Returns an independent client handle sharing the same underlying worker pool
    (with its own cancellation generation and optional [tall] extrusion toggle).
*)

val alive : t -> bool
(** [false] if all workers failed to initialize or crashed; callers should fall
    back to synchronous main-thread decoding. *)

val has_store_port : t -> bool
(** [true] when at least one alive worker is connected directly to
    [store_worker.js]. *)

val cancel : t -> generation:int -> unit
(** Drops any pending callbacks from older generations and asks every alive
    worker to abort/skip queued jobs from older generations. *)

val decode :
  t ->
  generation:int ->
  chunk:int ->
  buf:Typed_array.arrayBuffer Js.t ->
  pos:int ->
  len:int ->
  transfer:bool ->
  points:int ->
  features:int ->
  on_result:(Tri_wasm.decoded -> float -> (unit -> unit) -> unit) ->
  on_error:(string -> unit) ->
  on_dead:(unit -> unit) ->
  unit
(** Dispatches a v3 geometry prefix already on the main thread to the least-busy
    worker. The third argument of [on_result] recycles the transferred output
    buffer back to the worker after upload. *)

val decode_store :
  t ->
  generation:int ->
  chunk:int ->
  key:string ->
  len:int ->
  points:int ->
  features:int ->
  verify:bool ->
  on_result:(Tri_wasm.decoded -> float -> (unit -> unit) -> unit) ->
  on_miss:(unit -> unit) ->
  on_error:(string -> unit) ->
  on_dead:(unit -> unit) ->
  unit ->
  unit
(** Reads [key] from [store_worker.js] over a worker's direct port and decodes
    it in that worker. Returns an abort function. *)

val fetch_decode :
  t ->
  generation:int ->
  url:string ->
  first:float ->
  last:float ->
  items:(int * string * float * int * int * int) list ->
  on_fetch_done:
    (bytes:int -> ok_chunks:int list -> stale_chunks:int list -> unit) ->
  on_chunk_result:(int -> Tri_wasm.decoded -> float -> (unit -> unit) -> unit) ->
  on_chunk_error:(int -> string -> unit) ->
  on_fetch_error:(string -> unit) ->
  on_dead:(fetched:bool -> remaining_chunks:int list -> unit) ->
  unit ->
  unit
(** Fetches [[first..last]] of [url] through [store_worker.js] over a worker's
    direct port, verifies and stores every item
    [(chunk, key, offset, len, points, features)], and decodes each valid chunk
    directly in that worker. Returns an abort function. *)
