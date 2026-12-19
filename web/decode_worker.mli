(** Off-main-thread v3 geometry chunk decoder ([web/decode_worker.js]), running
    [data/tricodec.wasm] (ABI v4) in a dedicated Web Worker and transferring
    renderer-ready buffers back to the main thread. *)

open Js_of_ocaml

type t

val create :
  ?script:string ->
  wasm:Typed_array.arrayBuffer Js.t ->
  buckets:int ->
  dashed:bool array ->
  has_offset:bool array ->
  unit ->
  t option
(** Spawns the worker and initializes [tricodec.wasm] with the manifest's dashed
    and offset masks. Returns [None] if [Worker] is unavailable or fails to
    start. *)

val alive : t -> bool
(** [false] if the worker failed to initialize or crashed; callers should fall
    back to synchronous main-thread decoding. *)

val cancel : t -> generation:int -> unit
(** Drops any pending callbacks from older generations and asks the worker to
    skip queued jobs from older generations. *)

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
(** Dispatches a v3 geometry prefix to the worker. When [transfer] is [true] and
    the slice covers all of [buf], [buf] is transferred zero-copy; otherwise
    [[pos .. pos + len)] is copied and transferred. *)
