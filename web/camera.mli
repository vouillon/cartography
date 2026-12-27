(** The view: Web Mercator, turned by a bearing (0: north up), seen from above.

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
  mutable bearing : float;
      (** The direction at the top of the screen, degrees clockwise from north,
          in [\[0, 360)]. Change it with {!set_bearing}. *)
  mutable cos : float;
  mutable sin : float;  (** Of the bearing; exactly 1 and 0 to the north. *)
  mutable label_bearing : float;
      (** The bearing the labels are placed for: that of the view, but while it
          turns, when they only follow it ({!Label_layer}). *)
  mutable label_zoom : float;  (** Likewise, the zoom. *)
  mutable pitch : float;
      (** Degrees from the vertical; 0: seen from above. {!set_pitch}. *)
  mutable tcos : float;
  mutable tsin : float;  (** Of the pitch. *)
  mutable ground : float -> float -> float;
      (** The ground at a point of the frame above that at the centre, Mercator
          metres; only when tilted. *)
  mutable ground_above : float -> float -> float -> float;
      (** [ground_above floor x y]: like {!ground}, but may return an upper
          bound [<= floor] without interpolating when the covering DEM tile
          cannot exceed [floor]. *)
  mutable flat_ground : bool;
      (** [true] when {!ground} is identically 0 (no relief), allowing O(1)
          raycasts and horizon occlusion checks. *)
  mutable max_ground : float;
      (** Upper bound on {!ground} everywhere in the loaded terrain, Mercator
          metres; allows {!behind} to skip raymarching when no terrain can
          exceed the ray. *)
}

val create : unit -> t
val min_zoom : float
val max_zoom : float

val pixels_per_unit : t -> float
(** CSS pixels per Mercator metre. *)

val set_bearing : t -> float -> unit
(** About the centre of the view. *)

val max_pitch : float
val set_pitch : t -> float -> unit

val rise : t -> float
(** How much of its height the ground is drawn with: next to nothing when seen
    from above, as the flat map, then more with the pitch, up to 1. Never 0. *)

val tilted : t -> bool

val eye_distance : t -> float
(** From the centre of the view, CSS pixels. *)

val hold : t -> float * float -> float * float -> unit
(** Moves the map: this point of the ground is then at this position. *)

val behind : ?limit:float -> t -> float * float -> float
(** Tilted: by how much the ground hides this point, over the height of the eye;
    negative when it is in sight. Stops early as soon as a sample exceeds
    [limit]. *)

val away : t -> float * float -> float
(** Its distance from the eye, that of the centre being 1. *)

val near_screen : t -> margin:float -> float * float -> bool
(** In the view tilted or this close, and not too far away for a name. *)

val on_plane : t -> float -> float * float -> float * float
(** The point of the frame seen at a position of the screen, were the ground
    flat, so many CSS pixels above the centre. *)

val difference : float -> float -> float
(** [difference a b]: from bearing [a] to [b] the shortest way, in
    [(-180, 180\]]. *)

val rotation : float -> float * float
(** The cosine and the sine of a bearing. *)

val turn : t -> float -> float -> float * float
(** From east and north to right and up on the screen (no change of scale). *)

val unturn : t -> float -> float -> float * float
(** The inverse of {!turn}. *)

val offset : t -> float * float -> float * float
(** A frame point from the centre of the screen: CSS pixels, right and up. *)

val to_screen : t -> float * float -> float * float
val of_screen : t -> float * float -> float * float

val pan : t -> dx:float -> dy:float -> unit
(** Moves the map by a screen offset (CSS pixels): what was under [(x, y)] is
    then under [(x + dx, y + dy)]. *)

val zoom_at : t -> float * float -> float -> unit
(** [zoom_at c p dz] changes the zoom by [dz], keeping the point under the
    screen position [p] in place. *)

val turn_at : t -> float * float -> float -> unit
(** [turn_at c p d] adds [d] degrees to the bearing, keeping the point under the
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

val extent : t -> float -> float -> float * float
(** The width and height, along east and north, of the box around a box of the
    given width and height on the screen (or the reverse). *)

val view_box : t -> margin:float -> float * float * float * float
(** The box [(min_x, min_y, max_x, max_y)], in the frame, around the view
    widened by [margin] of its size on each side. *)

type region = {
  planes : float array;  (** As {!Map_format.Label_place.in_region}. *)
  corners : (float * float) array;
}

val region : t -> margin:float -> region
(** Where labels may be seen: {!view_box} from above; tilted, only the ground
    {!near_screen} accepts (its box is over a hundred screens large at 60°),
    each side at least 100 pixels out unless [margin] is 0. *)

val inside : region -> region -> bool
(** The first is in the second. *)

val meets :
  t ->
  margin:float ->
  min_x:float ->
  min_y:float ->
  max_x:float ->
  max_y:float ->
  bool
(** Whether a box of the frame meets the view, seen from above. *)

val sees :
  t ->
  margin:float ->
  min_x:float ->
  min_y:float ->
  max_x:float ->
  max_y:float ->
  bool
(** Whether a box of the frame that meets {!view_box} also meets the view
    itself, which is smaller when turned. *)

val fit : t -> min_x:float -> min_y:float -> max_x:float -> max_y:float -> unit
(** Centres on a box and zooms so that it fills the canvas (with a small
    margin). *)
