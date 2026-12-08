(** Reference codec of map chunk format v3 ("Map Chunk Format v3", §4): the OCaml
    oracle of the Rust decoder (tricodec-rs, [chunk_v3.rs]).

    Points are integers in units of [quantum] metres from the chunk's origin (itself a
    multiple of [quantum]): per group, an anchor per feature (its first vertex, a delta
    from the previous feature's anchor) and the other vertices of its parts as deltas
    from the previous stored vertex of the feature, zigzag values coded by {!Rice32}
    (sections [pt_anchors_rice] and [pt_deltas_rice]; a chunk of the first format-3
    maps, whose [pt_anchors] and [pt_deltas] were BP32, is refused). A group's
    [layout] says how the stored vertices unpack to the GPU points of v2: [Raw] as they
    are, [Open] each part followed by a break, [Closed] each part followed by its first
    vertex and a break. *)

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
  multi_parts : (int * int) array;  (** [(feature, extra parts)] of the features of 2 parts or more, ascending. *)
  anchors : int array;  (** Signed: 2 per feature. *)
  deltas : int array;  (** Signed: 2 per stored vertex other than the anchors. *)
  coded : coded;
  feat_info : int array;  (** 3 bits per feature: OSM type code [lor] piece [lsl 2]. *)
  feat_id : int64 array;
}

val magic : string
val version : int

val features : head -> int
val points : head -> int
(** Unpacked GPU points. *)

val index_count : head -> int

val to_bytes : t -> bytes
(** @raise Container.Format_error if {!check} fails. *)

val read : Container.source -> t
(** The whole chunk decoded, every check of §4.7 made. @raise Container.Format_error *)

val read_head : Container.source -> head
(** The container, the sections present with their types, the [chunk] header and the
    groups checked (§4.7 items 1 to 3), no stream decoded: the upload path when the
    streams are decoded by the Rust decoder (which checks them). *)

val read_metadata : Container.source -> head -> int array * int64 array
(** The lazy metadata: [feat_info] codes and [feat_id] (§4.6), checked. *)

val check : t -> unit

val of_chunk : quantum:float -> Map_chunk.t -> t
(** A v2 chunk's points quantised (to the global grid of [quantum], the origin the
    middle of their quantised bounds), the same GPU points unpacked in the same order
    (triangles unchanged). Layout per group, from the points: [Raw] if the group has no
    break; [Closed] if every part is a ring (at least 4 points, the last equal to the
    first), stored without its closing vertex; [Open] otherwise. Linear.
    @raise Invalid_argument if the v2 chunk cannot be represented (a part too short for
    its layout, a feature without points or not ending with a break in a group with
    breaks, [feat_info] of another class or bucket than its group). *)

val to_chunk : t -> Map_chunk.t
(** The v2 representation: points as [f32] of [(float x) *. quantum] ([x] the 32-bit
    wrapped integer coordinate), breaks and closing vertices restored. *)

val info_code : Map_chunk.osm_type -> piece:bool -> int
(** A feature's 3-bit [feat_info] code. *)

val v2_groups : head -> Map_chunk.group array
val info_value : group -> int -> int32
(** The v2 [feat_info] of a feature of the group from its 3-bit code. *)

val wrap32 : int -> int
