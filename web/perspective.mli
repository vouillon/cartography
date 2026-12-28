open Js_of_ocaml

(** The view tilted, for the shaders that place things from above
    ({!Terrain_view}). *)

type layer = {
  map : (float * float * float) * (float * float * float);
      (** From [(x, y, 1)] in the clip space of the view from above to the
          texture. *)
  above : float;  (** To add to the heights read. *)
  box : (float * float * float) * (float * float * float);
      (** Likewise, to the part of the ground it is there for, from 0 to 1. *)
  middle : float * float;  (** In the texture, of the view as it is now. *)
}

type t = {
  matrix : float array;
      (** From the clip space of a view from above and metres above the ground
          at the centre. *)
  heights : WebGL.texture Js.t;  (** Of the ground, metres. *)
  layers : layer list;  (** Those of the texture, the finest first. *)
  eye : float * float * float;  (** In this space. *)
  raise_ : float * float;
      (** What stands on the ground: by how much it is raised, and how much of
          the true height of what is very high. *)
}

val sees : t -> low:float -> high:float -> (float * float) list -> bool
(** Whether something may be on the screen of what stands on a part of the
    ground, from its corners in the clip space of the view from above and its
    heights, metres. *)

val sees_min_w :
  t -> low:float -> high:float -> (float * float) list -> float option
(** Like {!sees}, returning the smallest positive clip [w] of the corners when
    visible, or [None] when completely outside the frustum. *)

val unit_ : int
(** The texture unit of the heights; {!Terrain_view} uses the next twelve. *)

type locs

val locs : Gl.ctx -> WebGL.program Js.t -> locs
(** Caches the uniform locations of a program that includes {!glsl} and binds
    [u_heights] to {!unit_}. *)

val glsl : string
(** For a vertex shader: [int u_tilted] and [vec4 tilted(vec2 p, float metres)],
    with the 4-layer [ground] lookup unrolled so Mali keeps uniform arrays in
    uniform registers instead of spilling to Load/Store. *)

val glsl_loop : string
(** Compact looped variant of {!glsl} for uniform-heavy vertex shaders (e.g.
    {!Extrude}) where unrolling would exceed Mali's 128 uniform registers. *)

val make :
  Camera.t ->
  half_width:float ->
  half_height:float ->
  y:float ->
  px_per_metre:float ->
  flat:float ->
  heights:WebGL.texture Js.t ->
  layers:layer list ->
  t
(** Of a view from above of these dimensions, whose centre is [y] above that of
    the camera. CSS pixels at the camera's zoom. *)

val set : Gl.ctx -> locs -> t option -> unit
(** For the program in use. *)
