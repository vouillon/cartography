(** Flat section container: a header, a section table, and typed payloads
    aligned on 64 bytes, all little-endian. The same layout as
    [routing-rs/cch/src/flat.rs] (shared by the routing graph and CCH files),
    with four more element types ([u16], [f32], [f64], [u64]).

    {v
    offset  size  field
         0     8  magic            format-specific, e.g. "OSMPACK\000"
         8     4  version          u32, format-specific
        12     4  section_count    u32
        16     8  file_len         u64, total length in bytes (detects truncation)
        24     8  reserved         zero
        32  48*k  section table, one entry per section:
                  +0  name     [u8; 24]  ASCII, NUL-padded, unique in the file
                  +24 dtype    u32       1 = u8, 2 = u16, 4 = u32, 5 = i32,
                                       6 = f32, 7 = f64, 8 = u64
                  +28 reserved u32       zero
                  +32 offset   u64       byte offset of the payload, multiple of 64
                  +40 count    u64       number of elements (not bytes)
      ...         payloads, zero padding between them
    v}

    Because every payload is 64-byte aligned, a reader holding the file in one
    buffer (an mmap, a browser [ArrayBuffer]) can view each section as a typed
    array in place: see {!source}. *)

type int32s = (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t
type int64s = (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t

type float32s =
  (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t

type float64s =
  (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t

type uint16s =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

exception Format_error of string

type dtype = U8 | U16 | U32 | I32 | F32 | F64 | U64

val dtype_code : dtype -> int
val dtype_size : dtype -> int
val dtype_name : dtype -> string

(** {1 Writing} *)

type payload =
  | Bytes of string  (** [u8] *)
  | U16 of uint16s
  | U32 of int32s
      (** [u32], stored in [int32] (values read back with {!to_u32}). *)
  | I32 of int32s
  | F32 of float32s
  | F64 of float64s
  | U64 of int64s  (** [u64], stored in [int64]. *)

val blit_payload : bytes -> int -> payload -> unit
(** Writes [payload] in little-endian wire format at byte offset [off] of [b].
*)

val to_bytes_with :
  blit:(bytes -> int -> payload -> unit) ->
  magic:string ->
  version:int ->
  (string * payload) list ->
  bytes
(** Like {!to_bytes}, using [blit] to write each section payload into the output
    buffer. *)

val to_bytes : magic:string -> version:int -> (string * payload) list -> bytes
(** The whole file. Section names are at most 24 bytes and distinct.
    @raise Invalid_argument otherwise, or if the magic is not 8 bytes. *)

(** {1 Reading} *)

type source = {
  length : int;  (** Bytes. *)
  sub_string : pos:int -> len:int -> string;
  uint16s : pos:int -> len:int -> uint16s;
  int32s : pos:int -> len:int -> int32s;
  float32s : pos:int -> len:int -> float32s;
  float64s : pos:int -> len:int -> float64s;
}
(** Access to the bytes of a file. The [int32s], [float32s] and [float64s]
    functions (and [uint16s]) give [len] little-endian elements starting at byte
    [pos] (a multiple of 64): a view in place where the platform allows it (a
    typed array over the browser's [ArrayBuffer], see [web/]), a decoded copy
    otherwise ({!source_of_string}). *)

val source_of_string : string -> source
(** Copies each section out when it is read. Portable (no Unix). *)

val sub_source : source -> pos:int -> len:int -> source
(** The bytes [pos .. pos + len - 1] of a source as a source of their own ([pos]
    a multiple of 64, so that the sections of a container stored there stay
    aligned): a chunk inside a data file or inside the body of a range request
    covering several chunks.
    @raise Format_error if the range is out of the source or misaligned. *)

type entry = { name : string; dtype : dtype; offset : int; count : int }
type t

val read : ?older:string -> magic:string -> version:int -> source -> t
(** Checks the header (magic, version, length) and the section table (alignment,
    bounds).
    @raise Format_error
      otherwise; for a file of an older version, with the message [older] when
      given (what to do about it). *)

val entries : t -> entry list
val find : t -> string -> entry option

val bytes : t -> string -> string
(** The payload of a [u8] section, as a string.
    @raise Format_error if the section is missing or of another type. *)

val u16s : t -> string -> uint16s
val u32s : t -> string -> int32s
val i32s : t -> string -> int32s
val f32s : t -> string -> float32s
val f64s : t -> string -> float64s
val u64s : t -> string -> int64s

val to_u32 : int32 -> int
(** The unsigned value.
    @raise Format_error
      if it does not fit in an [int] (above [2{^30} - 1] with wasm_of_ocaml's
      31-bit integers, [2{^31} - 1] with js_of_ocaml's). *)
