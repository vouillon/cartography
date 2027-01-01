open Map_format

(** 3D underground X-ray tunnels ([tunnel_major], [tunnel_minor], [tunnel_rail],
    [tunnel_water], [tunnel_cycleway], [tunnel_track], [tunnel_footway])
    rendered in the tilted view's raised pass at their interpolated
    portal-to-portal elevation using [GL_GREATER] depth testing so mountain
    tunnels pierce through the base of the terrain rather than draping over
    ridges and glaciers. *)

type kind = Major | Minor | Rail | Water | Cycleway | Track | Footway

type polyline = {
  kind : kind;
  pts : float array;  (** Interleaved frame coordinates [x0; y0; x1; y1; ...]. *)
}

type end_buf

val make_end_buf : unit -> end_buf

val add_ends :
  end_buf ->
  origin_x:float ->
  origin_y:float ->
  read:(int -> float) ->
  first:int ->
  count:int ->
  unit
(** Appends the start and end coordinates (in map frame coordinates) of each
    polyline in the given point range to [end_buf]. Used to detect true surface
    tunnel portals where a tunnel meets a non-tunnel road or railway. *)

val finish_ends : end_buf -> float array

type chunk_data = {
  c_id : int;
  c_tier : int;
  c_box : Map_chunk.box;
  c_tunnels : polyline list;
  c_road_ends : float array;
  c_rail_ends : float array;
  c_water_ends : float array;
  c_path_ends : float array;
}

type t

val from_zoom : float
(** Minimum zoom at which major tunnels are drawn (matches 2D style: 12.0). *)

val create : Gl.ctx -> Map_pack.frame -> t

val extract :
  kind:kind ->
  origin_x:float ->
  origin_y:float ->
  read:(int -> float) ->
  first:int ->
  count:int ->
  polyline list
(** Extracts whole tunnel polylines (split on break markers) from a chunk
    group's point range into frame coordinates. *)

val draw_3d :
  ?fast:bool ->
  t ->
  Camera.t ->
  view_zoom:float ->
  tilt:Perspective.t ->
  theme:Map_theme.t ->
  h0:float ->
  ground_nan:(float -> float -> float) ->
  ground_stamp:int ->
  distant_ground_stamp:int ->
  context_stamp:int ->
  visible:chunk_data list ->
  context:(unit -> chunk_data list) ->
  int * int
(** Draws 3D underground dashed X-ray tunnels for the visible chunks. Uses all
    loaded same-tier and coarser-tier chunks from [context] plus surface
    road/rail portal connectivity and a persistent resolved-tunnel guide cache
    so long mountain tunnels keep a stable elevation even when their portals are
    outside the visible frustum. [ground_nan x y] returns the absolute terrain
    elevation in metres at frame point [(x, y)], or [Float.nan] when no resident
    DEM tile covers it: the ground is drawn at sea level there, and the tunnels
    just below. Returns [(draw_calls, triangles)]. *)

val hide : t -> unit
(** No tunnel in view: forgets those built, for {!deep_height_at} too. *)

val stale : t -> bool
(** Whether the last {!draw_3d} put a build off ([fast], less than 220 ms after
    another): another frame must be asked for, even if nothing moves any more.
*)

val version : t -> int
(** Monotonic counter incremented whenever the tunnels of {!deep_height_at} may
    have changed. *)

val debug_summary : t -> string
(** Compact diagnostic summary of currently built 3D tunnels and guides. *)

val deep_height_at :
  t -> x:float -> y:float -> tx:float -> ty:float -> float option
(** If frame point [(x, y)] with unit road tangent [(tx, ty)] lies along a deep
    underground 3D tunnel (overburden >= 25 m), returns [Some h_abs] (the
    tunnel's true underground elevation in metres) so tunnel road labels and
    shields align with the 3D underground line instead of floating on ridges. *)
