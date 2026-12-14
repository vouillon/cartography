(** The kernels of the column-file encodings, over buffers of 64-bit words.

    Bit packing stores [len] values of [width] bits (0 to 64) one after the
    other, least significant bits first, in [packed_words ~len ~width] words.
    Integer arithmetic is modulo 2{^ 64}, so every [int64] round-trips, whatever
    its range.

    Each kernel works on the given ranges and raises [Invalid_argument] if one
    is out of bounds; it allocates nothing proportional to [len]. This signature
    is the seam for a future Rust implementation (the OCaml one, {!Codec}, stays
    as the reference). *)

open Engine_buffer

module type S = sig
  val packed_words : len:int -> width:int -> int

  val bit_width : int64 -> int
  (** Number of significant bits of the value read as unsigned (0 for 0, 64 for
      a negative value). *)

  val min_max : int64s -> pos:int -> len:int -> int64 * int64
  (** Signed minimum and maximum of a non-empty range. *)

  val min_max_i32 : int32s -> pos:int -> len:int -> int32 * int32
  (** Signed minimum and maximum of a non-empty 32-bit range. *)

  val delta_min_max : int64s -> pos:int -> len:int -> int64 * int64
  (** Signed minimum and maximum of the [len - 1] differences [x.{i+1} - x.{i}]
      (wrapping) of a range of at least 2 elements. *)

  val pack :
    int64s ->
    pos:int ->
    len:int ->
    base:int64 ->
    width:int ->
    int64s ->
    dst:int ->
    unit
  (** Packs the low [width] bits of each [x.{i} - base] into words [dst ...]. *)

  val pack_deltas :
    int64s ->
    pos:int ->
    len:int ->
    base:int64 ->
    width:int ->
    int64s ->
    dst:int ->
    unit
  (** Packs the [len - 1] values [x.{i+1} - x.{i} - base]. *)

  val unpack :
    int64s ->
    pos:int ->
    width:int ->
    base:int64 ->
    int64s ->
    dst:int ->
    len:int ->
    unit
  (** [unpack words ~pos ~width ~base out ~dst ~len]: [out.{dst + k}] is [base]
      plus the [k]-th packed value. *)

  val prefix_sum : int64s -> pos:int -> len:int -> unit
  (** In place, inclusive, wrapping: element [i] becomes the sum of elements
      [pos..i]. *)

  val pack_bits : uint8s -> pos:int -> len:int -> int64s -> dst:int -> unit
  (** One bit per byte: set when the byte is not 0. *)

  val unpack_bits : int64s -> pos:int -> uint8s -> dst:int -> len:int -> unit
  (** Bytes 0 or 1. *)

  val count_zero_bytes : uint8s -> pos:int -> len:int -> int

  val checksum : int64s -> pos:int -> len:int -> int
  (** A hash of the words, to detect corruption (Column_file v1, FNV-1a). *)

  val checksum_v2 : int64s -> pos:int -> len:int -> int
  (** Fast 8-lane striped checksum (Column_file v2). *)
end
