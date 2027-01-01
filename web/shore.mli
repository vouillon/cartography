(** The shade of the water along its shores: the water polygons drawn as a mask
    at a fraction of the resolution, blurred, and turned into a strength.
    Texture unit 3 is its own. *)

type t
type pending

val start : Gl.ctx -> pending
val finish : Gl.ctx -> pending -> t
val create : Gl.ctx -> t

val tint : string
(** A fragment shader for the fills of the water: [u_colour] (premultiplied)
    times the strength, read in [u_shore] (unit 3) through [u_map] ({!mapping}).
*)

val extent : w:float -> h:float -> dpr:float -> float * float
(** The size covered by the mask of a view of [w] by [h], in device pixels: at
    most the view, around its centre. *)

val begin_mask : t -> w:float -> h:float -> dpr:float -> unit
(** Binds and clears the mask. The water is to be drawn in it in white, without
    blending. *)

val end_mask :
  t ->
  w:float ->
  h:float ->
  sigma:float ->
  dpr:float ->
  bw:int ->
  bh:int ->
  unit
(** Blurs it, by [sigma] CSS pixels, and leaves the strength in unit 3 and the
    screen bound, its viewport [bw] by [bh], with blending. A vertex array must
    be bound. *)

val bind : t -> unit
(** Re-binds the blurred strength texture to unit 3 and leaves unit 0 active. *)

val mapping : w:float -> h:float -> dpr:float -> float * float * float * float
(** [u_map]: the scale and the offset. *)
