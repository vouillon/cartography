(** A prototype: the map tilted, over the relief of the ground. Its pictures seen from
    above are laid on a mesh; the buildings and the names are then drawn over it
    ({!Perspective}). *)

type t

val create : Gl.ctx -> t option

type views = {
  near : Camera.t;
  middle : Camera.t;
  afar : Camera.t;
  near_box : float * float * float;
  middle_box : float * float * float;
  afar_box : float * float * float;
}
(** Views from above: around the centre, twice as wide at half the resolution, and four
    times from the zoom below. The boxes: half the sizes and how far the centre is up,
    CSS pixels. *)

val views : Camera.t -> views

val perspective :
  t ->
  Camera.t ->
  views ->
  px_per_metre:float ->
  float * float * float ->
  Perspective.t
(** For things placed in the box of a view. *)

val draw_heights : t -> (unit -> unit) -> unit
(** The function draws those of [afar]. *)

val take : t -> int -> unit
(** The picture just drawn on the canvas is that of [near] (0), [middle] (1) or [afar]
    (2). *)

val draw :
  t -> Camera.t -> views -> Perspective.t -> haze:float * float * float -> unit
(** The ground. The perspective: of [afar]. *)
