(** Optional terrain for a small regional pack. One worker decodes the pack,
    then up to four slices are uploaded per animation frame. The layer becomes
    visible as a whole. A failed load leaves the vector map usable. *)

type t

val create :
  Gl.ctx -> store:Store.t option -> url:string -> on_change:(unit -> unit) -> t

val settled : t -> bool
val ready : t -> bool

val draw : t -> Map_format.Map_pack.frame -> Camera.t -> int
(** Draw the visible native tiles, returning the number of draws. Expects
    premultiplied blending. Changes the program, VAO and texture unit 0. *)
