(** Protocol Buffers wire format: the primitives the PBF decoder needs.

    Reading is done through a cursor over a range of an immutable string. Every
    read checks the range: malformed or truncated input raises {!Malformed},
    never reads outside the range. Functions that are called once per field
    return plain [int]s rather than tuples, so that parsing does not allocate.

    Integer policy: values are decoded into native 63-bit [int]s. A varint of up
    to 10 bytes is accepted and its 64-bit value is taken modulo 2{^ 63}, so
    [int64] fields (including negative ones, which take 10 bytes) and [sint64]
    fields are exact whenever the value lies in \[-2{^ 62}, 2{^ 62}). OSM ids
    and coordinates are far inside this range. *)

exception Malformed of string
(** The input does not follow the protobuf wire format, or a PBF message does
    not follow its schema. *)

exception Unsupported of string
(** Valid input that this reader does not handle: lzma, lz4, zstd or bzip2
    compression, repeated scalar fields that are not packed or that occur twice,
    unsupported required features. *)

val unsupported : ('a, unit, string, 'b) format4 -> 'a

val malformed : ('a, unit, string, 'b) format4 -> 'a
(** [malformed fmt ...] raises {!Malformed} with a formatted message. *)

(** {1 Cursors} *)

type cursor = private { buf : string; mutable pos : int; mutable limit : int }
(** Reads [buf] from [pos] (inclusive) to [limit] (exclusive). The private type
    guarantees [0 <= pos <= limit <= String.length buf]. *)

val cursor : ?pos:int -> ?len:int -> string -> cursor
(** Cursor over [len] bytes of the string from [pos] (default: the whole
    string).
    @raise Invalid_argument if the range is not within the string. *)

val reset : cursor -> pos:int -> len:int -> unit
(** Repositions [cursor] over [\[pos, pos + len)] of its underlying string
    without allocating.
    @raise Invalid_argument if the range is not within the string. *)

val at_end : cursor -> bool

(** {1 Scalars} *)

val varint : cursor -> int
(** Unsigned varint (at most 10 bytes). *)

val zigzag : int -> int
(** Zigzag decoding: [0, 1, 2, 3, ...] to [0, -1, 1, -2, ...]. *)

val sint : cursor -> int
(** [zigzag (varint c)], i.e. [sint32] / [sint64]. *)

val fixed32 : cursor -> int
(** Little-endian unsigned 32-bit integer. *)

val fixed64 : cursor -> int64
(** Little-endian 64-bit integer. *)

(** {1 Fields}

    A field starts with a key, [(field_number lsl 3) lor wire_type]. *)

val wt_varint : int
val wt_fixed64 : int
val wt_length_delimited : int
val wt_fixed32 : int

val key : cursor -> int
(** Reads a key. Wire types 3 and 4 (groups), 6 and 7 are rejected, as is field
    number 0. *)

val field_number : int -> int
val wire_type : int -> int

val expect : int -> int -> unit
(** [expect key wire_type] raises {!Malformed} if [key] does not have this wire
    type. *)

val skip : cursor -> int -> unit
(** [skip c key] skips the value of the field whose key was just read. *)

val length_delimited : cursor -> int
(** Reads the length prefix of a length-delimited value, checks that the value
    lies within the cursor's range, moves the cursor past it and returns its
    start: the value is [buf.[start .. c.pos - 1]]. *)

val string : cursor -> string
(** A length-delimited value, copied. *)

(** {1 Packed repeated fields} *)

val packed_count : string -> pos:int -> len:int -> int
(** Number of varints in a packed field: the bytes below 0x80. Raises
    {!Malformed} if the last byte does not end a varint.
    @raise Invalid_argument if the range is not within the string. *)

val packed_iter : (int -> unit) -> string -> pos:int -> len:int -> unit
(** Calls the function on each (unsigned) varint of a packed field. *)
