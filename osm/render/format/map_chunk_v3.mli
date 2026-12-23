(** Reference codec of map chunk format v3 ("Map Chunk Format v3", §4): the
    OCaml oracle of the Rust decoder (tricodec-rs, [chunk_v3.rs]).

    Points are integers in units of [quantum] metres from the chunk's origin
    (itself a multiple of [quantum]): per group, an anchor per feature (its
    first vertex, a delta from the previous feature's anchor) and the other
    vertices of its parts as deltas from the previous stored vertex of the
    feature, zigzag values coded by {!Rice32} (sections [pt_anchors_rice] and
    [pt_deltas_rice]; a chunk of the first format-3 maps, whose [pt_anchors] and
    [pt_deltas] were BP32, is refused). A group's [layout] says how the stored
    vertices unpack to the GPU points of v2: [Raw] as they are, [Open] each part
    followed by a break, [Closed] each part followed by its first vertex and a
    break.

    The chunk (§4.1, "Container change" of 2026-12-08): a {e geometry prefix}
    (magic ["OSMCHUNK"], version 4 or 5 as a u32, the header of 8 f64, the
    groups as varints, the byte lengths of its six or seven sections, then
    [part_lens], [multi_parts], [pt_anchors_rice], [pt_deltas_rice],
    [tri_topology] and [tri_bits], with an additional [routes] section in
    version 5, unpadded), everything drawing needs, decodable alone; then a
    {e tail} (the length of [feat_info_rle], [feat_info_rle], [feat_id_delta] to
    the chunk's end), fetched only for the metadata. Version 2 (format 2) and
    version 3 (format 3 in the shared {!Container}, either coding of the points)
    are refused with a message saying to rebuild the map. *)

type layout = Raw | Open | Closed

type group = {
  cls : int;
  bucket : int;
  layout : layout;
  point_first : int;  (** Unpacked GPU points, as in v2. *)
  point_count : int;
  index_first : int;
  index_count : int;
  feature_first : int;
  feature_count : int;
}

type coded = { topology : string; bits : string }

type head = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : Map_chunk.box;
  quantum : float;
  groups : group array;
}
(** What drawing a chunk needs besides its decoded points and indices. *)

type t = {
  head : head;
  part_lens : int array;  (** Stored vertices per part. *)
  routes : string;
      (** Empty, or two membership bits per feature, low bits first. *)
  multi_parts : (int * int) array;
      (** [(feature, extra parts)] of the features of 2 parts or more,
          ascending. *)
  anchors : int array;  (** Signed: 2 per feature. *)
  deltas : int array;
      (** Signed: 2 per stored vertex other than the anchors. *)
  coded : coded;
  feat_info : int array;
      (** 3 bits per feature: OSM type code [lor] piece [lsl 2]. *)
  feat_id : int64 array;
}

val magic : string

val version : int
(** Latest header version. Chunks without routes still use version 4. *)

val route_flags : string -> int -> int
(** Bicycle (1) and hiking (2) membership of a feature. *)

val format : int
(** The manifest's chunk format of these chunks: 3. *)

val features : head -> int

val points : head -> int
(** Unpacked GPU points. *)

val index_count : head -> int

val to_bytes : t -> bytes
(** The whole chunk, prefix and tail.
    @raise Container.Format_error if {!check} fails. *)

val to_bytes_with : encode_rice_zigzag:(int array -> string) -> t -> bytes
(** Like {!to_bytes}, using [encode_rice_zigzag] in place of
    {!Rice32.encode_zigzag} for the anchor and delta streams. *)

val to_bytes_sub :
  encode_rice_zigzag:(int array -> int -> string) ->
  routes:string ->
  head:head ->
  part_lens:int array ->
  part_lens_len:int ->
  multi_parts:(int * int) array ->
  multi_parts_len:int ->
  anchors:int array ->
  anchors_len:int ->
  deltas:int array ->
  deltas_len:int ->
  coded:coded ->
  feat_info:int array ->
  feat_id:int64 array ->
  nf:int ->
  bytes
(** Like {!to_bytes_with}, encoding prefix slices of caller-owned reusable
    arrays without allocating exact-sized intermediate copies. *)

val to_bytes_flat :
  encode_rice_zigzag:(int array -> int -> string) ->
  routes:string ->
  head:head ->
  part_lens:int array ->
  part_lens_len:int ->
  mp_feat:int array ->
  mp_extra:int array ->
  multi_parts_len:int ->
  anchors:int array ->
  anchors_len:int ->
  deltas:int array ->
  deltas_len:int ->
  coded:coded ->
  feat_info:int array ->
  feat_id:(int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  nf:int ->
  bytes
(** Like {!to_bytes_sub}, with unboxed [feat_id] bigarray and flat [mp_feat] /
    [mp_extra] arrays to avoid per-feature heap boxing. *)

val geometry_to_string : t -> string
(** The geometry prefix alone, from what {!read_geometry} gives: the same bytes
    (the coding has no choice left).
    @raise Container.Format_error if {!check_geometry} fails. *)

val tail_to_string : info:int array -> ids:string -> string
(** The tail from the [feat_info] codes and the bytes of [feat_id_delta], as
    {!read_tail} gives them. *)

val read_tail : string -> int array * string
(** The inverse, from the tail alone; the ids are counted, not decoded.
    @raise Container.Format_error *)

val read : Container.source -> t
(** The whole chunk (prefix and tail, exactly) decoded, every check of §4.7
    made.
    @raise Container.Format_error *)

val read_head : Container.source -> head
(** The geometry prefix at the start of the source (the prefix alone, or more:
    the bytes after it are not read): the header, the groups and the section
    lengths checked, and the counts against what the sections can hold (§4.7
    items 1 to 3), no stream decoded: the upload path when the streams are
    decoded by the Rust decoder (which checks them). *)

val geometry_length : Container.source -> int
(** The length of the geometry prefix at the start of the source (checked as by
    {!read_head}). *)

val read_geometry : Container.source -> t
(** The geometry prefix at the start of the source decoded and checked (as
    {!read}), without the metadata: [feat_info] and [feat_id] empty. *)

val read_metadata : Container.source -> head -> int array * int64 array
(** The lazy metadata from the tail alone (the chunk's bytes after its geometry
    prefix): [feat_info] codes and [feat_id] (§4.6), checked. *)

val sections : Container.source -> (string * string) list
(** The bytes of a whole chunk in order (their concatenation is the chunk):
    ["header"] (magic, version, the chunk header), ["groups and lengths"], the
    six or seven sections of the prefix, ["tail length"], ["feat_info_rle"],
    ["feat_id_delta"]. *)

val check : t -> unit

val check_geometry : t -> unit
(** {!check} but the metadata. *)

val of_chunk : quantum:float -> Map_chunk.t -> t
(** A v2 chunk's points quantised (to the global grid of [quantum], the origin
    the middle of their quantised bounds), the same GPU points unpacked in the
    same order (triangles unchanged). Layout per group, from the points: [Raw]
    if the group has no break; [Closed] if every part is a ring (at least 4
    points, the last equal to the first), stored without its closing vertex;
    [Open] otherwise. Linear.
    @raise Invalid_argument
      if the v2 chunk cannot be represented (a part too short for its layout, a
      feature without points or not ending with a break in a group with breaks,
      [feat_info] of another class or bucket than its group). *)

val to_chunk : t -> Map_chunk.t
(** The v2 representation: points as [f32] of [(float x) *. quantum] ([x] the
    32-bit wrapped integer coordinate), breaks and closing vertices restored.
    Without the metadata ({!read_geometry}), [feat_info] holds the group's class
    and bucket only (OSM type code 0, not a piece) and [feat_id] is [nan]. *)

val info_code : Map_chunk.osm_type -> piece:bool -> int
(** A feature's 3-bit [feat_info] code. *)

val v2_groups : head -> Map_chunk.group array

val info_value : group -> int -> int32
(** The v2 [feat_info] of a feature of the group from its 3-bit code. *)

val wrap32 : int -> int
