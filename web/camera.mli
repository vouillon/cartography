(** The view: Web Mercator, north up, no rotation.

    Positions are Mercator metres relative to the pack's origin
    ({!Map_format.Map_pack.frame}), in float64; only the small differences to
    the view centre reach the GPU as float32. Screen positions are CSS pixels
    from the top left of the canvas, [y] down; device pixels are CSS pixels
    times [dpr]. *)

type t = {
  mutable cx : float;
  mutable cy : float;  (** View centre. *)
  mutable zoom : float;
      (** Web-map zoom: the world is [256 * 2{^zoom}] CSS pixels wide. *)
  mutable width : float;
  mutable height : float;  (** Canvas size, CSS pixels. *)
  mutable dpr : float;
}

val create : unit -> t
val min_zoom : float
val max_zoom : float

val pixels_per_unit : t -> float
(** CSS pixels per Mercator metre. *)

val to_screen : t -> float * float -> float * float
val of_screen : t -> float * float -> float * float

val pan : t -> dx:float -> dy:float -> unit
(** Moves the map by a screen offset (CSS pixels): what was under [(x, y)] is
    then under [(x + dx, y + dy)]. *)

val zoom_at : t -> float * float -> float -> unit
(** [zoom_at c p dz] changes the zoom by [dz], keeping the point under the
    screen position [p] in place. *)

val clamp_zoom : float -> float
(** Within [[min_zoom, max_zoom]]. *)

val zoom_to :
  t ->
  centre:float * float ->
  anchor:float * float ->
  float * float ->
  float ->
  unit
(** [zoom_to c ~centre ~anchor p z]: from the view centre [centre], zoom [z]
    (clamped) with the frame point [anchor] under the screen position [p]. With
    [centre] and [anchor] taken before a change of zoom, the result does not
    depend on the camera in between, and is exactly that of {!zoom_at} for the
    same change (the wheel's easing lands where a direct zoom would). *)

val fit : t -> min_x:float -> min_y:float -> max_x:float -> max_y:float -> unit
(** Centres on a box and zooms so that it fills the canvas (with a small
    margin). *)
