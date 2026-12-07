(** Block bit-packing of unsigned 32-bit values in blocks of at most 32. *)

exception Format_error of string

val encode : int array -> string
(** Encodes values using one byte of bit width followed by tightly packed
    little-endian bits for each block. Values must be non-negative and fit in
    an unsigned 32-bit integer. *)

val decode : string -> count:int -> int array
(** Decodes exactly [count] values. Trailing bytes, non-zero padding bits,
    truncated blocks, and invalid bit widths raise {!Format_error}. *)

val zigzag32 : int -> int
val unzigzag32 : int -> int

val put_uleb128 : Buffer.t -> int64 -> unit
val get_uleb128 : string -> pos:int ref -> int64

val encode_rle3 : int array -> string
(** Encodes values in [0..7] as a three-bit value and a run length in
    [1..32]. Adjacent equal values are coalesced. *)

val decode_rle3 : string -> count:int -> int array

val encode_deltas64 : int64 array -> string
(** Encodes signed values as zigzag-encoded unsigned LEB128 deltas. *)

val decode_deltas64 : string -> count:int -> int64 array

val encode_multi_parts : (int * int) list -> string
(** Encodes ascending feature indices and positive extra-part counts. *)

val decode_multi_parts : string -> (int * int) list
