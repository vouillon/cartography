open Js_of_ocaml

(** The buildings with their height, seen from above as on an aerial photograph:
    the roofs lean away from the centre of the view, over walls made in the
    vertex shader from the outlines of the fills (no geometry of their own). *)

type t

val create : Gl.ctx -> width:int -> grain:string option -> t
(** [width]: of the textures of points, a power of 2. [grain]: the GLSL of
    [vec4 paper_fill(vec4)], the grain of the paper. *)

val from_zoom : float
(** Flat at this zoom, their whole height 0.7 further. *)

val metres : cls:string -> level:int -> float
(** The height drawn, from the level of {!Map_format.Building_height}, else
    likely for the class. *)

val extent : cls:string -> bucket:int -> (float * float) option
(** The heights drawn of the foot and of the roof of a building or a part
    ({!Map_format.Building_height.part}); [None] for a building drawn by its
    parts. *)

val lift :
  metres:float -> px_per_metre:float -> dpr:float -> zoom:float -> float
(** Of a roof: the part of the distance from the ground to the eye. *)

val grown : zoom:float -> float
(** From 0 at {!from_zoom} to 1. *)

type part =
  | Contact  (** The soft shade on the ground around them. *)
  | Shadow  (** Theirs on the ground. *)
  | Roofs
  | Walls
  | Edges
  | Slopes  (** The roofs that are not flat ({!Slopes}). *)
  | Slope_walls

val program : t -> part -> WebGL.program Js.t
val use : t -> part -> cam:Camera.t -> ppu:float -> w:float -> h:float -> unit

val set_colour : t -> part -> Map_format.Map_pack.colour -> lift:float -> unit
(** That of the roof, for the last three parts. *)

val set_contact :
  t -> metres:float -> px_per_metre:float -> dpr:float -> zoom:float -> unit
(** The reach and the strength, as a coverage. *)

val set_chunk :
  t -> part -> texture:WebGL.texture Js.t -> float -> float -> unit
(** The points, and the centre of the view in their coordinates. *)

val draw_outlines : t -> part -> first:int -> count:int -> unit
(** The walls or edges along these points. *)

val corners_texture : Gl.ctx -> width:int -> Bytes.t -> WebGL.texture Js.t
(** Of {!Slopes.corners}, as wide as those of points. *)

val set_corners : t -> part -> texture:WebGL.texture Js.t -> shift:int -> unit
(** For the last two parts: the corner of the point [i] is at [i + shift]. *)

val set_slope : t -> Camera.t -> dark:bool -> base:float -> unit
(** For {!Slopes}: the light, and the lift of their low edge. *)

val set_walls : t -> part -> dark:bool -> base:float -> metres:float -> unit
(** Their shades, darker with the height; the lift of their foot. *)

val shadow_px : metres:float -> px_per_metre:float -> dpr:float -> float
(** The length of a shadow, device pixels. *)

val set_shadow : t -> zoom:float -> float * float -> unit
(** For {!Shadow}: where the shadows end, Mercator metres from the building; a
    coverage as {!set_contact}. *)

val set_shadow_end : t -> zoom:float -> unit
(** For {!Roofs}: the fills, moved there, as the ends of the shadows. *)

val draw_shade :
  t ->
  w:int ->
  h:int ->
  blend_max:WebGL.blendMode ->
  dark:bool ->
  (unit -> unit) ->
  unit
(** The shade on the ground, from the coverage that the function draws
    ({!Contact} and {!Shadow}), in a target of half this size. *)
