(** DEMPACK2 directory, range I/O and worker decoding. Tiles with identical
    content share a blob index. With [include_flat], index -1 denotes constant
    coverage, which masks lower priority terrain. *)

open Js_of_ocaml

type tile = { z : int; x : int; y : int; index : int }

type decoded = {
  index : int;
  base : float;
  step : float;
  samples : Typed_array.uint16Array Js.t;
  labels : Typed_array.float32Array Js.t;
  payload : Typed_array.arrayBuffer Js.t option;
}

type t

val open_pack :
  labels:bool ->
  include_flat:bool ->
  store:Store.t option ->
  url:string ->
  on_ready:(t -> unit) ->
  on_tile:(decoded -> unit) ->
  on_failure:(int -> unit) ->
  on_error:(string -> unit) ->
  unit

val tiles : t -> tile array
val levels : t -> int * int

val inside_footprint : t -> int -> int -> int -> bool
(** Whether a native cell lies inside a sparse overlay's original rectangle. *)

val count : t -> int
val paged : t -> bool
val stats : t -> int * int

val window :
  ?aside:int ->
  t ->
  int ->
  int ->
  int ->
  int ->
  int ->
  on_change:(unit -> unit) ->
  (tile list * int) option
(** [window t z left top right bottom] returns the covered tiles and number of
    distinct blobs in a half-open rectangle, or [None] while loading. The last
    rectangle of each level is kept, for each value of [aside] (0 to 2): two asked in
    turn at the same place would be read for ever. Call
    [request] on indices from the selected window. *)

val blended_labels :
  t ->
  detail:Typed_array.arrayBuffer Js.t ->
  parent:Typed_array.arrayBuffer Js.t ->
  x:float ->
  y:float ->
  scale:float ->
  mask:int ->
  width:float ->
  Typed_array.float32Array Js.t Promise.t
(** Evaluate contour candidates using two compressed tiles and the same
    normalized parent UV transform as the renderer. *)

val request : t -> retain:bool -> wanted:(int -> bool) -> int list -> unit
(** One completion per requested blob. Obsolete replies are dropped before
    decoding and reported through [on_failure] to release the request. *)

val region :
  t ->
  halo:bool ->
  Map_format.Map_pack.frame ->
  Map_format.Map_chunk.box ->
  (string * (string * float * int) list * (string * float * int) list) list
  Promise.t
(** Per-part URLs and distinct (store key, part-local offset, length) triples
    for payloads and pages at all zoom levels intersecting a map-relative
    region. [halo] includes one extra cell of directory pages only. A whole-file
    download is already held as the manifest and has no separate blobs to pin. *)
