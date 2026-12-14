(** On-demand terrain for a regional pack. The frame update protects visible
    tiles in the GPU LRU, uploads up to four decoded slices and requests missing
    tiles. The draw pass can sample resident ancestors meanwhile. *)

type t

val create :
  Gl.ctx ->
  store:Store.t option ->
  url:string ->
  capacity:int ->
  on_change:(unit -> unit) ->
  t

val directory : t -> Dem_source.t option Js_of_ocaml.Promise.t
val settled : t -> bool
val ready : t -> bool
val update : t -> Map_format.Map_pack.frame -> Camera.t -> unit
val stats : t -> Js_of_ocaml.Js.Unsafe.any

val draw : t -> Map_format.Map_pack.frame -> Camera.t -> int
(** Draw the visible tiles, returning the number of draws. Expects premultiplied
    blending. Changes the program, VAO and texture unit 0. *)
