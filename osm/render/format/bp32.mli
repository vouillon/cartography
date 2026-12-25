(** Block bit-packing of unsigned 32-bit values in blocks of at most 32 (map
    chunk format v3, §4.3): per block a byte of bit width [bw <= 32], then the
    values packed tightly, little-endian bit order, zero padding bits up to the
    next byte.

    Native ints throughout: natively, 32 values of a full block are unpacked
    with one unaligned 64-bit load each; with 31- or 32-bit ints (wasm_of_ocaml,
    js_of_ocaml) blocks wider than [Sys.int_size - 8] bits go through [Int64],
    and a value that does not fit in an [int] there raises {!Format_error}. *)

exception Format_error of string

val encode : int array -> string
(** Values must be in [0 .. 2{^32} - 1].
    @raise Invalid_argument otherwise *)

val encode_len : int array -> int -> string
(** Like {!encode}, encoding [values.(0 .. len - 1)]. *)

val decode : string -> count:int -> int array
(** Decodes exactly [count] values from the whole string. Trailing bytes,
    non-zero padding bits, truncated blocks, and invalid bit widths raise
    {!Format_error}; a [count] the string cannot hold (one header byte per 32
    values) is refused before anything is allocated. *)

val encode_u32 : int64 array -> string
(** Like {!encode}, for unsigned 32-bit values held in [int64] (works for the
    full [0 .. 2{^32} - 1] range on 31- and 32-bit platforms as well).
    @raise Invalid_argument if any value is outside [0 .. 2{^32} - 1] *)

val decode_u32 : string -> count:int -> int64 array
(** Like {!decode}, returning unsigned 32-bit values in [0 .. 2{^32} - 1] as
    [int64]. *)

val decode_into :
  string -> pos:int -> len:int -> count:int -> int array -> dst:int -> unit
(** [decode] of the bytes [pos .. pos + len - 1] into
    [out.(dst .. dst + count - 1)]. *)

val unpack_block :
  string -> src:int -> n:int -> bw:int -> int array -> dst:int -> unit
(** One block: its [n <= 32] values of width [bw <= 32], whose
    [(n * bw + 7) / 8] bytes start at [src] (in the string: the caller checks),
    into [out.(dst .. dst + n - 1)]. Non-zero padding bits raise
    {!Format_error}. (The remainders of {!Rice32}.) *)

val decode_zigzag : string -> count:int -> int array
(** {!decode} then {!unzigzag32}: signed values. *)

val zigzag32 : int -> int
(** A signed 32-bit value to [0 .. 2{^32} - 1].
    @raise Invalid_argument outside the [i32] range *)

val unzigzag32 : int -> int
val zigzag64 : int64 -> int64
val unzigzag64 : int64 -> int64

val put_uleb128 : Buffer.t -> int64 -> unit
(** The value as unsigned (up to 10 bytes). *)

val get_uleb128 : string -> pos:int ref -> int64
(** Up to 10 bytes (the value's bits beyond 64 must be zero), advancing [pos].
    Truncated or overlong: {!Format_error}. *)

val put_uleb_int : Buffer.t -> int -> unit
(** A non-negative [int].
    @raise Invalid_argument on a negative value *)

val get_uleb_int : string -> pos:int ref -> int
(** {!get_uleb128}, a value above [max_int] refused ({!Format_error}). *)

val encode_rle3 : int array -> string
(** Encodes values in [0..7] as a three-bit value and a run length in [1..32].
    Adjacent equal values are coalesced. *)

val encode_rle3_len : int array -> int -> string
(** Like {!encode_rle3}, encoding [values.(0 .. len - 1)]. *)

val decode_rle3 : string -> count:int -> int array

val encode_deltas64 : int64 array -> string
(** Encodes signed values as zigzag-encoded unsigned LEB128 deltas (two's
    complement, wrapping: every [int64] sequence round-trips). *)

val encode_deltas64_len : int64 array -> int -> string
(** Like {!encode_deltas64}, encoding [values.(0 .. len - 1)]. *)

val encode_deltas64_ba :
  (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int ->
  string
(** Like {!encode_deltas64_len}, reading from an unboxed [int64] bigarray. *)

val decode_deltas64 : string -> count:int -> int64 array

val encode_multi_parts : (int * int) array -> string
(** Encodes ascending feature indices and positive extra-part counts: pairs
    [(index delta, extra)], the first delta from 0. *)

val encode_multi_parts_len : (int * int) array -> int -> string
(** Like {!encode_multi_parts}, encoding [entries.(0 .. len - 1)]. *)

val encode_multi_parts_flat : int array -> int array -> int -> string
(** Like {!encode_multi_parts_len}, taking parallel [feature] and [extra]
    arrays. *)

val decode_multi_parts : string -> (int * int) array
(** The entries, in order; checks that indices increase and extras are positive
    (not that they are below the feature count). *)

(**/**)

module For_testing : sig
  val path : int ref
  (** 0 (default): the fastest path for each block; 1: never the 64-bit loads;
      2: always the [Int64] accumulator (the paths of the 32- and 31-bit
      platforms). *)
end
