(** A map chunk (M6b): a contiguous run of the features of one tier, in Hilbert
    order, ready to draw once its triangles are decoded. Chunks are stored one
    after the other in the data file of a map ({!Map_manifest}), each at an
    offset that is a multiple of 64, and fetched by HTTP range.

    A {!Container} with magic ["OSMCHUNK"], version 2, and these sections:

    {v
    name         type  elements      contents
    chunk        f64   8             tier, origin_x, origin_y, min_x, min_y, max_x, max_y, 0
    points       f32   2 per point   x, y relative to the origin; break points (1e30)
                                     end each polyline and closed ring
    groups       i32   8 per group   cls, bucket, point_first, point_count, index_first,
                                     index_count, feature_first, feature_count
    tri_topology u8    bytes         the triangles of the filled areas, coded by
    tri_bits     u8    bytes         Tri_codec: the walks of the features and two bits
                                     per triangle (both empty without triangles)
    feat_point   i32   1 per feature first point of each feature
    feat_info    i32   1 per feature cls | bucket << 8 | type << 12 | piece << 14 (type: 0 node,
                                     1 way, 2 relation, 3 sea)
    feat_id      f64   1 per feature OSM id
    v}

    Version 1 (M6b, M6c) also had explicit triangle indices ([indices]) and
    rings for stencil-then-cover fills ([ring_first], [ring_count], and two more
    ints per group); {!read} rejects it with a message saying to rebuild the
    map.

    {b Coordinates} are Web Mercator metres relative to the chunk's origin
    (frame coordinates of {!Map_pack.frame}, rounded to the metre), stored as
    [float32]: the client passes [camera - origin] (computed in float64) to the
    shaders, so precision depends on the chunk's extent only: at most [2{^ -24}]
    of it (6 mm for a chunk 100 km wide).

    {b Draw groups.} The features are sorted by draw group ([cls], then
    [bucket], the layering bucket of {!Map_manifest.layer}), then Hilbert key.
    Each group present has one entry, sorted, with the ranges of its points,
    triangle indices and features. Within a group's points:
    - a class with a stroke layer stores each part (open polyline, or closed
      ring with its first point repeated at the end) followed by a break point,
      so a stroke batch draws the whole range as segments (as {!Map_pack}
      [line_xy]);
    - a class with a fill only stores its rings as their points alone (no
      closing point, no break): only triangles refer to them. Triangles index
      the points of the chunk (a group's triangles refer to its own points).
      They are stored coded ({!Tri_codec}: a quarter of a byte per triangle plus
      a few bytes per feature; a feature the codec cannot take keeps explicit
      indices inline in [tri_topology]), and decoded to an index buffer by the
      client ([u16], or [u32] when the chunk has more than 65,535 points); a
      group's [index_first] and [index_count] are its range in that buffer.

    A feature is a row of a tier table: a whole OSM feature, or one piece of a
    shattered one ([piece] = 1). Its points run from [feat_point] to the next
    feature's (or the group's end). *)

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
  feature_first : int;
  feature_count : int;
}

type indices =
  | U16 of Container.uint16s
  | U32 of int32s  (** A decoded index buffer ({!Tri_codec.decode}). *)

type coded = {
  topology : string;  (** Section [tri_topology]: varints, see {!Tri_codec}. *)
  bits : string;
      (** Section [tri_bits]: two bits per triangle, four to a byte. *)
}

type t = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : box;  (** Bounds of the points (frame coordinates). *)
  points : float32s;
  groups : group array;
  coded : coded;  (** The triangles ({!Tri_codec.decode} gives the indices). *)
  feat_point : int32s;
  feat_info : int32s;
  feat_id : float64s;
}

val magic : string
val version : int

val max_u16_points : int
(** 65,535: up to this many points, indices are [u16] (index 65,535 is WebGL2's
    primitive restart index, so never used). *)

val triangle_count : t -> int
(** From the groups: what the coded triangles hold. *)

val points : t -> int
val index_get : indices -> int -> int

(** {1 Feature info} *)

type osm_type =
  | Node
  | Way
  | Relation
  | Sea
      (** A piece of geometry/sea (not an OSM element: its id is the piece's).
      *)

val info : cls:int -> bucket:int -> osm_type:osm_type -> piece:bool -> int32
val info_cls : int32 -> int
val info_bucket : int32 -> int
val info_osm_type : int32 -> osm_type
val info_piece : int32 -> bool

(** {1 Reading and writing} *)

val to_bytes_with :
  blit:(bytes -> int -> Container.payload -> unit) -> t -> bytes

val to_bytes : t -> bytes

val read : Container.source -> t
(** Reads and {!check}s a chunk.
    @raise Container.Format_error, also on a chunk of format version 1 *)

val check : t -> unit
(** Section sizes; groups sorted by [(cls, bucket)], unique, with ranges within
    their sections and contiguous in group order (index ranges: into the decoded
    buffer, the sum of the groups' [index_count]); features within their group's
    points. The coded streams are checked by {!Tri_codec.decode}.
    @raise Container.Format_error otherwise. *)

val group_bounds : t -> group -> box
(** Bounds of the points of a group (frame coordinates), break points skipped.
*)
