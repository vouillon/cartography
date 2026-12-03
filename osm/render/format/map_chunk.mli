(** A map chunk (M6b): a contiguous run of the features of one tier, in Hilbert order,
    ready to draw with no decoding. Chunks are stored one after the other in the data
    file of a map ({!Map_manifest}), each at an offset that is a multiple of 64, and
    fetched by HTTP range.

    A {!Container} with magic ["OSMCHUNK"], version 1, and these sections:

    {v
    name        type  elements      contents
    chunk       f64   8             tier, origin_x, origin_y, min_x, min_y, max_x, max_y, 0
    points      f32   2 per point   x, y relative to the origin; break points (1e30)
                                    end each polyline and closed ring
    groups      i32   10 per group  cls, bucket, point_first, point_count, index_first,
                                    index_count, ring_first, ring_count, feature_first,
                                    feature_count
    indices     u16   3 per         triangles (optional): indices into points; u32 when
             or u32   triangle      the chunk has more than 65,535 points
    tri_topology u8   bytes         triangles coded by Tri_codec (optional, with tri_bits):
    tri_bits    u8    bytes         the walks of the features and two bits per triangle;
                                    they decode to the same index buffer as [indices]
    ring_first  i32   1 per ring    first point of each filled ring (optional, with
    ring_count  i32   1 per ring    ring_count): the rings, for stencil-then-cover fans
    feat_point  i32   1 per feature first point of each feature
    feat_info   i32   1 per feature cls | bucket << 8 | type << 12 | piece << 14 (type: 0 node,
                                    1 way, 2 relation, 3 sea)
    feat_id     f64   1 per feature OSM id
    v}

    {b Coordinates} are Web Mercator metres relative to the chunk's origin (frame
    coordinates of {!Map_pack.frame}, rounded to the metre), stored as [float32]: the
    client passes [camera - origin] (computed in float64) to the shaders, so precision
    depends on the chunk's extent only: at most [2{^ -24}] of it (6 mm for a chunk 100 km
    wide).

    {b Draw groups.} The features are sorted by draw group ([cls], then [bucket], the
    layering bucket of {!Map_manifest.layer}), then Hilbert key. Each group present has
    one entry, sorted, with the ranges of its points, triangle indices, rings and
    features. Within a group's points:
    - a class with a stroke layer stores each part (open polyline, or closed ring with
      its first point repeated at the end) followed by a break point, so a stroke batch
      draws the whole range as segments (as {!Map_pack} [line_xy]);
    - a class with a fill only stores its rings as their points alone (no closing point,
      no break): only triangles and rings refer to them.
    Triangles of the triangulation path index the points of the chunk (a group's
    triangles refer to its own points). They are stored as indices, or coded
    ({!Tri_codec}: a quarter of a byte per triangle plus a few bytes per feature), or
    both; either way a group's [index_first] and [index_count] are its range in the
    index buffer (the [indices] section, or the buffer the coded sections decode to). Rings (stencil path) are ranges of points: the
    vertices of one closed ring, in order (counter-clockwise outer rings, clockwise
    holes), to draw as a triangle fan.

    A feature is a row of a tier table: a whole OSM feature, or one piece of a
    shattered one ([piece] = 1). Its points run from [feat_point] to the next feature's
    (or the group's end). *)

type float32s = Container.float32s
type float64s = Container.float64s
type int32s = Container.int32s

type box = { min_x : float; min_y : float; max_x : float; max_y : float }
(** Closed; frame coordinates. *)

val empty_box : box
(** [min > max]: the box of nothing. *)

val union : box -> box -> box
val is_empty : box -> bool
val intersects : box -> box -> bool
val contains : box -> box -> bool

type group = {
  cls : int;
  bucket : int;
  point_first : int;
  point_count : int;
  index_first : int;
  index_count : int;  (** Indices: 3 per triangle. *)
  ring_first : int;
  ring_count : int;
  feature_first : int;
  feature_count : int;
}

type indices = No_indices | U16 of Container.uint16s | U32 of int32s

type coded = {
  topology : string;  (** Section [tri_topology]: varints, see {!Tri_codec}. *)
  bits : string;  (** Section [tri_bits]: two bits per triangle, four to a byte. *)
}

type t = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : box;  (** Bounds of the points (frame coordinates). *)
  points : float32s;
  groups : group array;
  indices : indices;
  coded : coded option;  (** The triangles, coded ({!Tri_codec.decode} gives the indices). *)
  ring_first : int32s;  (** Empty when the chunk has no rings section. *)
  ring_count : int32s;
  feat_point : int32s;
  feat_info : int32s;
  feat_id : float64s;
}

val magic : string
val version : int

val max_u16_points : int
(** 65,535: up to this many points, indices are [u16] (index 65,535 is WebGL2's
    primitive restart index, so never used). *)

val has_rings : t -> bool
val has_indices : t -> bool
val has_coded : t -> bool

val triangle_count : t -> int
(** From the groups: what the indices or the coded triangles hold. *)

val points : t -> int

val index_count : t -> int
(** The length of the [indices] section (0 without it). *)

val index_get : t -> int -> int

(** {1 Feature info} *)

type osm_type =
  | Node
  | Way
  | Relation
  | Sea  (** A piece of geometry/sea (not an OSM element: its id is the piece's). *)

val info : cls:int -> bucket:int -> osm_type:osm_type -> piece:bool -> int32
val info_cls : int32 -> int
val info_bucket : int32 -> int
val info_osm_type : int32 -> osm_type
val info_piece : int32 -> bool

(** {1 Reading and writing} *)

val to_bytes : t -> bytes

val read : ?indices:bool -> Container.source -> t
(** Reads and {!check}s a chunk.
    @raise Container.Format_error *)

val check : ?indices:bool -> t -> unit
(** Section sizes; groups sorted by [(cls, bucket)], unique, with ranges within their
    sections and contiguous in group order; index values within the points (unless
    [~indices:false]); rings within their group's points, of at least 3 points, none
    touching a break point; features within their group's points.
    @raise Container.Format_error otherwise. *)

val group_bounds : t -> group -> box
(** Bounds of the points of a group (frame coordinates), break points skipped. *)
