(** Regional DEMPACK1 directory, range I/O and worker decoding. Tiles with
    identical content share a blob index. Flat tiles are omitted. *)

open Js_of_ocaml

type tile = { z : int; x : int; y : int; index : int }

type decoded = {
  index : int;
  base : float;
  step : float;
  samples : Typed_array.uint16Array Js.t;
  labels : Typed_array.float32Array Js.t;
}

type t

val open_pack :
  labels:bool ->
  store:Store.t option ->
  url:string ->
  on_ready:(t -> unit) ->
  on_tile:(decoded -> unit) ->
  on_failure:(int -> unit) ->
  on_error:(string -> unit) ->
  unit

val tiles : t -> tile array
val levels : t -> int * int
val count : t -> int

val request : t -> wanted:(int -> bool) -> int list -> unit
(** One completion per requested blob. Obsolete replies are dropped before
    decoding and reported through [on_failure] to release the request. *)

val region :
  t ->
  Map_format.Map_pack.frame ->
  Map_format.Map_chunk.box ->
  string * (string * float * int) list
(** The URL and distinct (store key, offset, length) triples for all zoom levels
    intersecting a map-relative region. A whole-file download is already held as
    the manifest and has no separate blobs to pin. *)
