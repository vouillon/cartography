open Js_of_ocaml
(** Zoom selection and shared GPU indices for mounted DEM archives. *)

type t

type blend = { parent : int; mask : int; u : float; v : float; scale : float }
(** Coarser payload under a detail tile. Mask bits in order from low to high are
    W, E, N, S, NW, NE, SW, SE, in the detail tile's native grid. The high byte
    uses the same order for short transitions at sparse holes. *)

type tile = {
  z : int;
  x : int;
  y : int;
  level : int;
  index : int;
  blend : blend option;
}
(** Draw the cell [z/x/y] from a native [level] tile. Its index is unique across
    the stack. A negative index is a pending cell. *)

val open_packs :
  labels:bool ->
  store:Store.t option ->
  urls:string list ->
  on_ready:(t -> unit) ->
  on_tile:(Dem_source.decoded -> unit) ->
  on_failure:(int -> unit) ->
  on_error:(string -> unit) ->
  unit

val levels : t -> int * int
val count : t -> int
val stats : t -> int * int

type window = Pending | Too_many | Ready of tile list

val window :
  ?aside:int ->
  t ->
  int ->
  int ->
  int ->
  int ->
  int ->
  capacity:int ->
  on_change:(unit -> unit) ->
  window
(** Choose the finest covering tile per cell, breaking ties in URL order.
    [aside]: as for {!Dem_source.window}. *)

val find : t -> int -> int -> int -> int option
(** Native lookup for resident ancestor fallback. *)

val changes : t -> int
(** Different when {!find} may have another answer in this stack. *)

val request : t -> wanted:(int -> bool) -> int list -> unit

val blended_labels :
  t ->
  int ->
  blend ->
  detail:Typed_array.arrayBuffer Js.t ->
  parent:Typed_array.arrayBuffer Js.t ->
  width:float ->
  Typed_array.float32Array Js.t Promise.t

val region :
  t ->
  Map_format.Map_pack.frame ->
  Map_format.Map_chunk.box ->
  (string * (string * float * int) list * (string * float * int) list) list
  Promise.t
(** Payloads and directory pages by archive, in priority order. *)
