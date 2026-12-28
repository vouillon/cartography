(** Trees, seen from above: a crown of about 4.5 metres with its shadow, at its
    size on the ground, over the map and under the labels. From zoom 16.5
    ({!opacity}), those mapped one by one and those along the lines of trees
    ({!Map_format.Trees}). *)

open Map_format

type t

val create : Gl.ctx -> Map_pack.frame -> t

val opacity : zoom:float -> float
(** 0 up to zoom 16.5, 1 from 17: lines of trees are drawn as dots before. *)

val ground : Map_pack.frame -> float -> float
(** Mercator metres per metre on the ground, at a [y] of the frame. *)

val spacing : float
(** Metres on the ground between two trees of a line. *)

val bush_spacing : float
(** Metres on the ground between two bushes along a hedge. *)

type hedge = { origin_x : float; origin_y : float; points : Map_pack.float32s }
(** Lines of hedges from an origin in the frame, separated by breaks. *)

val set_trees : t -> version:int -> (unit -> float array list) -> unit
(** Those mapped one by one, in frame coordinates, read again when [version]
    changes. *)

val leaves : Map_theme.t -> Map_pack.colour
(** The colour of the broadleaved trees, and of the hedges. *)

val shadow : Map_theme.t -> float
(** The opacity of the shadows (black). *)

val draw :
  ?shadows_only:bool ->
  t ->
  Camera.t ->
  size:int * int ->
  theme:Map_theme.t ->
  rows:(int * float array) list ->
  mask:(unit -> bool) ->
  int
(** The draw calls. [rows]: by geometry chunk, frame coordinates. [mask], called
    only if there are trees to draw, puts 1 in the stencil buffer where the
    shadows must not be drawn (the buildings); false if it could not. When
    [shadows_only] is true, only the ground shadows are drawn (for 3D ground
    pictures whose crowns are drawn by {!draw_3d}). *)

val draw_3d :
  ?z_range:float * float ->
  t ->
  Camera.t ->
  tilt:Perspective.t ->
  theme:Map_theme.t ->
  rows:(int * float array) list ->
  hedges:(int * hedge list) list ->
  int
(** Draws 3D trees (broadleaved and conifer) and 3D hedge bushes with depth
    testing in the tilted view; no more than some thousands of bushes, the
    nearest to the eye. Returns the number of draw calls. *)

val count : t -> int
(** Trees in the last buffer. *)

val build_ms : t -> float
(** The longest time spent making it. *)
