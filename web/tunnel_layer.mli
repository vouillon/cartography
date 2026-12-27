open Map_format

(** 3D underground X-ray tunnels ([tunnel_major], [tunnel_minor], [tunnel_rail])
    rendered in the tilted view's raised pass at their interpolated
    portal-to-portal elevation using [GL_GREATER] depth testing so mountain
    tunnels pierce through the base of the terrain rather than draping over
    ridges and glaciers. *)

type kind = Major | Minor | Rail

type polyline = {
  kind : kind;
  pts : float array;
      (** Interleaved frame coordinates [x0; y0; x1; y1; ...]. *)
  start_edge : bool;
      (** True when the start point lies on the chunk boundary (likely continues
          in a neighbouring chunk rather than being a surface portal). *)
  end_edge : bool;
      (** True when the end point lies on the chunk boundary. *)
}

type t

val from_zoom : float
(** Minimum zoom at which major tunnels are drawn (matches 2D style: 12.0). *)

val create : Gl.ctx -> Map_pack.frame -> t

val extract :
  kind:kind ->
  box:Map_chunk.box ->
  origin_x:float ->
  origin_y:float ->
  read:(int -> float) ->
  first:int ->
  count:int ->
  polyline list
(** Extracts whole tunnel polylines (split on break markers) from a chunk
    group's point range into frame coordinates, tagging chunk-boundary ends. *)

val draw_3d :
  t ->
  Camera.t ->
  view_zoom:float ->
  tilt:Perspective.t ->
  theme:Map_theme.t ->
  h0:float ->
  ground:(float -> float -> float) ->
  ground_stamp:int ->
  chunks:(int * polyline list) list ->
  int * int
(** Draws 3D underground dashed X-ray tunnels for the visible chunks,
    rebuilding the GPU mesh only when visible chunks or ground heights change.
    Returns [(draw_calls, triangles)]. *)

val version : t -> int
(** Monotonic counter incremented whenever the 3D tunnel geometry rebuilds. *)

val deep_height_at :
  t -> x:float -> y:float -> tx:float -> ty:float -> float option
(** If frame point [(x, y)] with unit road tangent [(tx, ty)] lies along a deep
    underground 3D tunnel (overburden >= 25 m), returns [Some h_abs] (the
    tunnel's true underground elevation in metres) so tunnel road labels and
    shields align with the 3D underground line instead of floating on ridges. *)
