(** Hot decoding loops of the PBF reader.

    Each kernel decodes one packed protobuf field, the bytes
    [src.[pos .. pos + len - 1]], into a typed off-heap buffer starting at
    index [dst_pos], and returns the number of elements written. These are
    the functions a native (Rust) implementation may later replace, so
    their interface is limited to strings, integers and buffers.

    Contract: the source range must lie within [src] ([Invalid_argument]
    otherwise). Malformed input (truncated or over-long varints, values out
    of the allowed range, inconsistent structure) raises {!Wire.Malformed}.
    The destination must be large enough ([Invalid_argument] otherwise);
    callers size it beforehand with {!Wire.packed_count}. *)

open Engine_buffer

val delta_zigzag : string -> pos:int -> len:int -> int64s -> dst_pos:int -> int
(** Packed, delta-coded [sint64] (ids, way refs, member ids). The running
    sum starts at 0. *)

val delta_coords :
  string ->
  pos:int ->
  len:int ->
  int32s ->
  dst_pos:int ->
  offset:int ->
  granularity:int ->
  int
(** Packed, delta-coded [sint64] coordinates (DenseNodes lat or lon). Each
    raw value [r] is converted to [(offset + granularity * r) / 100], i.e.
    from nanodegrees to units of 1e-7 degrees. Raises {!Wire.Malformed} if
    the division is not exact or the result does not fit in an [int32].
    Requires [granularity > 0] and [|offset| < 2^61]. *)

val coord : offset:int -> granularity:int -> int -> int32
(** The same conversion for one raw value (plain [Node]s). *)

val string_ids : string -> pos:int -> len:int -> int32s -> dst_pos:int -> strings:int -> int
(** Packed unsigned string-table indices (keys, values, roles). Each must be
    below [strings], the size of the string table. *)

val member_types : string -> pos:int -> len:int -> uint8s -> dst_pos:int -> int
(** Packed relation member types: 0 (node), 1 (way) or 2 (relation). *)

val dense_tags :
  string ->
  pos:int ->
  len:int ->
  nodes:int ->
  offsets:int32s ->
  offsets_pos:int ->
  keys:int32s ->
  values:int32s ->
  tags_pos:int ->
  strings:int ->
  int
(** DenseNodes [keys_vals]: for each of [nodes] nodes, [(key value)* 0].
    Writes, for node [i], [offsets.{offsets_pos + i}] = the index in
    [keys]/[values] of its first tag, and its tags from [tags_pos] on.
    Returns the number of tags. Raises {!Wire.Malformed} unless the field
    holds exactly [nodes] terminated lists. Exception to the general
    contract: [keys] and [values] are sized by the caller from the number of
    varints ([(varints - nodes) / 2] tags), which a malformed field can
    exceed; running out of room raises {!Wire.Malformed}. *)
