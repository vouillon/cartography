(** Split-stream Rice coding of unsigned 32-bit values in blocks of 32, a
    parameter [k] per block (map chunk format v3, §4.3.1 of "Map Chunk Format
    v3": [pt_anchors_rice], [pt_deltas_rice]). Each value is [q * 2{^k} + r]:
    the remainders [r] are packed [k] bits each per block as BP32 packs a block
    (the block's [k] in place of its width byte); the quotients go in unary
    ([min q 16] zero bits, then a one) to a stream of their own, before the
    blocks; a quotient of 16 or more is an escape, whose [q - 16] goes to a
    third stream after the blocks (6 bits of length [l], then [l] bits). A
    stream:

    {v
    U        uleb128   bytes of the unary stream
    unary    U bytes   the quotients of the N values, padded with zero bits to a byte
    blocks             per block of m values (32, the last one 1 to 32):
                         k : u8 (0 .. 32), then (m k + 7) / 8 bytes of remainders
    escapes  the rest  per value of quotient >= 16, in order: l (6 bits, 0 .. 32), then
                       q - 16 in l bits; padded with zero bits to a byte
    v}

    Bits are little-endian throughout (bit [j] of byte [i] is bit [8 i + j] of
    its stream; a field's low bit first). The encoder chooses per block the [k]
    in [0 .. w] ([w] the bit length of the block's largest value) of fewest bits
    (remainders padded to a byte, unary and escape bits), the smallest such [k];
    and [l] the bit length of [q - 16].

    Native ints throughout, as {!Bp32}: with 32- or 31-bit ints (js_of_ocaml,
    wasm_of_ocaml), a value that does not fit in an [int] raises
    {!Bp32.Format_error}. Every error of a stream raises {!Bp32.Format_error}.
*)

val encode : int array -> string
(** Values must be in [0 .. 2{^32} - 1].
    @raise Invalid_argument otherwise *)

val encode_zigzag : int array -> string
(** {!Bp32.zigzag32} then {!encode}: signed 32-bit values without allocating an
    intermediate array. *)

val decode : string -> count:int -> int array
(** Exactly [count] values from the whole string. Refused (with
    {!Bp32.Format_error}): a unary stream longer than the rest, or not of
    exactly [count] ones, or with more than 16 zero bits before a one, or ending
    with a zero byte; a block truncated, of [k > 32], or with non-zero padding
    bits; a value of 2{^ 32} or more; an escape truncated or of length over 32;
    an escape stream not ending with its last escape (trailing bytes, non-zero
    padding bits). A [count] the string cannot hold (a bit per value) is refused
    before anything is allocated. *)

val decode_into :
  string -> pos:int -> len:int -> count:int -> int array -> dst:int -> unit
(** [decode] of the bytes [pos .. pos + len - 1] into
    [out.(dst .. dst + count - 1)]. *)

val decode_zigzag : string -> count:int -> int array
(** {!decode} then {!Bp32.unzigzag32}: signed values. *)

(**/**)

module For_testing : sig
  val int_bits : int ref
  (** [Sys.int_size] (default), or a smaller int size to simulate (31 or 32):
      values that would not fit in such an [int] are then refused. *)
end
