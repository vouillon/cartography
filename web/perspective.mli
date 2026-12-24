open Js_of_ocaml

(** The view tilted, for the shaders that place things from above ({!Terrain_view}). *)

type t = {
  matrix : float array;
      (** From the clip space of a view from above and metres above the ground at the
          centre. *)
  heights : WebGL.texture Js.t;  (** Of the ground, metres. *)
  map : float * float * float * float;
      (** From this clip space to the texture: scales and offsets. *)
  eye : float * float * float;  (** In this space. *)
}

val unit_ : int
(** The texture unit of the heights; {!Terrain_view} uses the next three. *)

val glsl : string
(** For a vertex shader: [int u_tilted], [vec4 tilted(vec2 p, float metres)] and
    [bool hidden(vec2 p)]. *)

val make :
  Camera.t ->
  half_width:float ->
  half_height:float ->
  y:float ->
  px_per_metre:float ->
  heights:WebGL.texture Js.t ->
  height_view:float * float * float ->
  t
(** Of a view from above of these dimensions, whose centre is [y] above that of the
    camera; [height_view]: those of the texture. CSS pixels at the camera's zoom. *)

val set : Gl.ctx -> WebGL.program Js.t -> t option -> unit
(** For the program in use. *)
