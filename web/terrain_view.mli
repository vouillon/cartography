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
  h0:float ->
  px_per_metre:float ->
  float * float * float ->
  Perspective.t
(** For things placed in the box of a view. *)

val update :
  t ->
  Camera.t ->
  views ->
  version:int ->
  h0:float ->
  heights:(Camera.t -> unit) ->
  picture:(int -> Camera.t -> unit) ->
  bool
(** Draws again some of the pictures, on the canvas: that of [near] (0), [middle] (1) or
    [afar] (2, with the heights, above [h0]); whether others are still of another view or
    version. *)

val draw :
  t -> Camera.t -> views -> Perspective.t -> haze:float * float * float -> unit
(** The ground. The perspective: of [afar]. *)
