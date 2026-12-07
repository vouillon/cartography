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
