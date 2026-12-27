open Js_of_ocaml

(** The buildings with their height, seen from above as on an aerial photograph:
    the roofs lean away from the centre of the view, over walls made in the
    vertex shader from the outlines of the fills (no geometry of their own). *)

type t

val create : Gl.ctx -> quads:Quads.t -> width:int -> grain:string option -> t
(** [width]: of the textures of points, a power of 2. [grain]: the GLSL of
    [vec4 paper_fill(vec4)], the grain of the paper. *)

val flat_rate : zoom:float -> float
(** In the map seen from above: the part of the distance to the eye that a
    building goes up, per CSS pixel of its height. *)

val from_zoom : float
(** Flat at this zoom, their whole height 0.7 further. *)

val metres : cls:string -> level:int -> float
(** The height drawn, from the level of {!Map_format.Building_height}, else
    likely for the class. *)

val extent : cls:string -> bucket:int -> (float * float) option
(** The heights drawn of the foot and of the roof of a building or a part
    ({!Map_format.Building_height.part}); [None] for a building drawn by its
    parts. *)

val grown : zoom:float -> float
(** From 0 at {!from_zoom} to 1. *)

type part =
  | Contact  (** The soft shade on the ground around them. *)
  | Shadow  (** Those of the walls on the ground. *)
  | Shadow_ends  (** Those of the roofs: fills. *)
  | Roofs
  | Bevel  (** Ungrained roof pass for bevel stencil and sunlit highlight. *)
  | Walls
  | Edges
  | Slopes  (** The roofs that are not flat ({!Slopes}). *)
  | Slope_walls

val program : t -> part -> WebGL.program Js.t

val set_styles :
  t -> (float * float * Map_format.Map_pack.colour * int) array -> unit
(** The rows of {!rows_texture}: the metres of the foot and of the roof
    ({!extent}), the colour, and the rank: of two at the same place the lowest
    is seen. *)

type view = {
  cam : Camera.t;
  ppu : float;
  w : float;
  h : float;
  px_per_metre : float;
  tilt : Perspective.t option;
  dark : bool;
  towards : float * float;
      (** Where a shadow goes on the ground, Mercator metres a pixel. *)
  phase : float -> float * float;
      (** Of the grain on the ground at a whole zoom. *)
  grain_px : float -> float;  (** The units of the grain a pixel, there. *)
}

val use : t -> part -> view -> unit
(** Before the chunks and the runs of a part. *)

val set_over : t -> Map_format.Map_pack.colour option -> unit
(** For {!Roofs}, after {!use}: all of this colour instead of theirs. *)

val set_bevel : t -> float -> float -> unit
(** For {!Roofs}, after {!use}: shift in clip units [(dx, dy)] independent of
    roof height. Reset to [(0., 0.)] by {!use}. *)

val set_chunk :
  t ->
  part ->
  points:WebGL.texture Js.t ->
  rows:WebGL.texture Js.t ->
  corners:WebGL.texture Js.t option ->
  bases:WebGL.texture Js.t ->
  float ->
  float ->
  unit
(** The textures, and the centre of the view in the coordinates of the points.
*)

val set_range : t -> part -> float * float -> unit
(** In a view tilted, the lowest and the highest heights of the chunk, metres.
*)

val set_run : t -> part -> rows:int -> corners:int -> unit
(** The point [i] is at [i + rows] in its texture, [i + corners] in that of the
    corners. *)

val draw_outlines : t -> part -> first:int -> count:int -> unit
(** The walls or edges along these points. *)

val rows_texture : Gl.ctx -> width:int -> Bytes.t -> WebGL.texture Js.t
(** Two bytes per point, the low one first: the row of its style. As wide as the
    textures of points. *)

val rows_texture_of_view :
  Gl.ctx ->
  width:int ->
  Typed_array.uint8Array Js.t ->
  int ->
  WebGL.texture Js.t
(** Zero-copy {!rows_texture} from a row-padded [Uint8Array] view ([2 * padded]
    bytes). *)

val corners_texture : Gl.ctx -> width:int -> Bytes.t -> WebGL.texture Js.t
(** Of {!Slopes.corners}. *)

val corners_texture_of_view :
  Gl.ctx ->
  width:int ->
  Typed_array.uint8Array Js.t ->
  int ->
  WebGL.texture Js.t
(** Zero-copy {!corners_texture} from a row-padded [Uint8Array] view
    ([4 * padded] bytes). *)

val bases_texture : Gl.ctx -> width:int -> Bytes.t -> WebGL.texture Js.t
(** Of {!Bases.places}. *)

val bases_texture_of_view :
  Gl.ctx ->
  width:int ->
  Typed_array.int16Array Js.t ->
  int ->
  WebGL.texture Js.t
(** The same, of row-padded data: two numbers a point. *)

val shadow_px : metres:float -> px_per_metre:float -> dpr:float -> float
(** The length of a shadow, device pixels. *)

val make_contact :
  t -> view -> blend_max:WebGL.blendMode -> (view -> unit) -> unit
(** The soft shade around the buildings, from their fills ({!Contact}) that the
    function draws for the view given. Before {!make_shade}, that restores the
    screen. *)

val make_shade :
  t -> w:int -> h:int -> blend_max:WebGL.blendMode -> (unit -> unit) -> unit
(** The coverage of the shadows on the ground, that the function draws
    ({!Shadow} and {!Shadow_ends}), in a target of half this size. Before
    anything is drawn on the screen: a phone draws by tiles, and would have to
    save it and to read it again. *)

val draw_shade :
  ?preserve_alpha:bool -> t -> view -> contact:bool -> w:int -> h:int -> unit
(** Both, over what is on the screen; [contact]: with the first. When
    [preserve_alpha] is true, the destination alpha channel is left intact. *)
