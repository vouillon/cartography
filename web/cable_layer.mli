open Map_format

(** 3D aerialways ([aerialway=*]) and high-voltage power lines ([power=line])
    rendered in the tilted view's raised pass as elevated cables with parabolic
    catenary sag across valleys, thin vertical pylons at support vertices, and
    ground-pinned cross-ticks along aerialways. *)

type kind = Aerialway | Power_line

type polyline = {
  kind : kind;
  pts : float array;  (** Interleaved frame coordinates [x0; y0; x1; y1; ...]. *)
}

type t

val aerialway_from_zoom : float
(** Minimum zoom at which aerialways are drawn (matches 2D style: 12.0). *)

val power_from_zoom : float
(** Minimum zoom at which power lines are drawn (matches 2D style: 14.0). *)

val create : Gl.ctx -> Map_pack.frame -> t

val extract :
  kind:kind ->
  origin_x:float ->
  origin_y:float ->
  read:(int -> float) ->
  first:int ->
  count:int ->
  polyline list
(** Extracts whole cable polylines (split on break markers) from a chunk group's
    point range into frame coordinates. *)

val draw_3d :
  ?fast:bool ->
  t ->
  Camera.t ->
  view_zoom:float ->
  tilt:Perspective.t ->
  cover:(float * float * float) array ->
  theme:Map_theme.t ->
  h0:float ->
  ground:(float -> float -> float) ->
  ground_stamp:int ->
  chunks:(int * polyline list) list ->
  int * int
(** Draws 3D cables, thin pylons, and aerialway ticks for the visible chunks,
    rebuilding the GPU mesh only when visible chunks or ground heights change.
    ([fast], the view moving: at most every 220 ms, see {!stale}). [cover]: as
    {!Terrain_view.cover}, where they are drawn; further, the pictures of the
    ground have them. Returns [(draw_calls, triangles)]. *)

val stale : t -> bool
(** The last {!draw_3d} put a build off: a frame is needed once it is still. *)

val hide : t -> unit
(** Marks 3D cables as not drawn on the current frame (so {!has_pylon} returns
    [false] and {!version} advances if power pylons were previously shown). *)

val version : t -> int
(** Monotonic counter that changes whenever the set of drawn vertical power
    pylons changes. *)

val has_pylon : t -> x:float -> y:float -> bool
(** Whether a vertical 3D power pylon is currently drawn near frame coordinates
    [(x, y)], used to suppress redundant 2D pylon POI icons. *)
