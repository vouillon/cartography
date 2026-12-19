(** Off-main-thread v3 geometry chunk decoder ([web/decode_worker.js]), running
    [data/tricodec.wasm] (ABI v4) in a dedicated Web Worker and transferring
    renderer-ready buffers back to the main thread. When connected to the
    offline store via [?store_port], OPFS reads and verified HTTP range fetches
    stream directly from [store_worker.js] into the decode worker without an
    intermediate main-thread hop. *)

open Js_of_ocaml

type t

val create :
  ?script:string ->
  ?store_port:Js.Unsafe.any ->
  wasm:Typed_array.arrayBuffer Js.t ->
  buckets:int ->
  dashed:bool array ->
  has_offset:bool array ->
  unit ->
  t option
(** Spawns the worker and initializes [tricodec.wasm] with the manifest's dashed
    and offset masks (and optional [MessagePort] to [store_worker.js]). Returns
    [None] if [Worker] is unavailable or fails to start. *)

val alive : t -> bool
(** [false] if the worker failed to initialize or crashed; callers should fall
    back to synchronous main-thread decoding. *)

val has_store_port : t -> bool
(** [true] when the worker is alive and connected directly to [store_worker.js]. *)

val cancel : t -> generation:int -> unit
(** Drops any pending callbacks from older generations and asks the worker to
    abort/skip queued jobs from older generations. *)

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
  on_result:(Tri_wasm.decoded -> float -> unit) ->
  on_error:(string -> unit) ->
  on_dead:(unit -> unit) ->
  unit
(** Dispatches a v3 geometry prefix already on the main thread to the worker.
    When [transfer] is [true] and the slice covers all of [buf], [buf] is
    transferred zero-copy; otherwise [[pos .. pos + len)] is copied and
    transferred. *)

val decode_store :
  t ->
  generation:int ->
  chunk:int ->
  key:string ->
  len:int ->
  points:int ->
  features:int ->
  verify:bool ->
  on_result:(Tri_wasm.decoded -> float -> unit) ->
  on_miss:(unit -> unit) ->
  on_error:(string -> unit) ->
  on_dead:(unit -> unit) ->
  unit ->
  unit
(** Reads [key] from [store_worker.js] over the direct port and decodes it in
    the worker. Returns an abort function that cancels pending callbacks and
    tells the worker to skip decoding if the store read has not returned yet. *)

val fetch_decode :
  t ->
  generation:int ->
  url:string ->
  first:float ->
  last:float ->
  items:(int * string * float * int * int * int) list ->
  on_fetch_done:
    (bytes:int -> ok_chunks:int list -> stale_chunks:int list -> unit) ->
  on_chunk_result:(int -> Tri_wasm.decoded -> float -> unit) ->
  on_chunk_error:(int -> string -> unit) ->
  on_fetch_error:(string -> unit) ->
  on_dead:(fetched:bool -> remaining_chunks:int list -> unit) ->
  unit ->
  unit
(** Fetches [[first..last]] of [url] through [store_worker.js] over the direct
    port, verifies and stores every item [(chunk, key, offset, len, points,
    features)], and decodes each valid chunk directly in the decode worker.
    Returns an abort function. *)
