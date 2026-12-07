(** Reference codec for the phase-1 map chunk format v3. *)

type layout = Raw | Open | Closed

type group = {
  cls : int;
  bucket : int;
  layout : layout;
  point_first : int;
  point_count : int;
  index_first : int;
  index_count : int;
  feature_first : int;
  feature_count : int;
}

type coded = { topology : string; bits : string }

type t = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : Map_chunk.box;
  quantum : float;
  groups : group array;
  part_lens : int array;
  multi_parts : (int * int) list;
  anchors : int array;
  deltas : int array;
  coded : coded;
  feat_info : int array;
  feat_id : int64 array;
}

val magic : string
val version : int
val to_bytes : t -> bytes
val read : Container.source -> t
val check : t -> unit

val of_chunk : quantum:float -> fill:(int -> bool) -> Map_chunk.t -> t
(** Converts an existing v2 chunk to v3 coordinates and metadata. The
    conversion preserves point ordering and triangle streams; [fill] identifies
    classes whose closed stroked rings use the [Closed] layout. *)

val to_chunk : t -> Map_chunk.t
(** Expands v3 geometry and metadata into the existing renderer-facing chunk
    representation. *)
