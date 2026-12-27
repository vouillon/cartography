(** Streaming writer of the flat section container shared by the OSMGRAPH,
    OSMCCH and routing pack files (the layout of {!Map_format.Container}: a
    32-byte header, a 48-byte entry per section, payloads aligned on 64 bytes,
    little-endian).

    {!Map_format.Container.to_bytes} builds the whole file in memory, a second
    copy of every payload; at the scale of a country the routing pack is several
    gigabytes. Here the sizes are declared first, the header and table written,
    then each payload is streamed to the channel in turn (from an array, a
    Bigarray or another file). The bytes are the same as [Container.to_bytes] on
    the same sections. *)

type section = {
  name : string;  (** At most 24 bytes, distinct in a file. *)
  dtype : int;
      (** {!Map_format.Container.dtype_code}: 1 = u8, 4 = u32, 5 = i32, 6 = f32,
          7 = f64, 8 = u64. *)
  count : int;  (** Elements. *)
  write : Out_channel.t -> unit;  (** Writes exactly [count] elements. *)
}

type planned = {
  header : bytes;  (** The 32-byte header + 48-byte-per-section table. *)
  offsets : int array;
      (** Byte offset of each section payload, 64-byte aligned. *)
  lengths : int array;  (** Byte length of each section payload. *)
  file_len : int;  (** Total file length in bytes. *)
}

val plan : magic:string -> version:int -> (string * int * int) list -> planned
(** [plan ~magic ~version specs] validates [(name, dtype, count)] specs and
    computes the exact header bytes and section byte offsets of {!write}, for
    random-access / striped writers that populate sections out of order. *)

val write : Out_channel.t -> magic:string -> version:int -> section list -> int
(** Writes the file at the current position of the channel (which must be 0 for
    the offsets to be right); returns its length.
    @raise Invalid_argument
      on a bad magic or section name, or a payload of the wrong length. *)

val write_file : string -> magic:string -> version:int -> section list -> int
(** Like {!write}, creating the file at the given path and writing its sections
    in parallel across {!Engine_pool.Pool} at their planned offsets when
    parallelism is enabled; output is byte-identical to {!write}. *)

(** {1 Payloads} *)

val ints_u32 : int array -> Out_channel.t -> unit
(** Each value's low 32 bits (so [0xFFFFFFFF] and [-1] give the same bytes). *)

val int32s :
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Out_channel.t ->
  unit

val int64s :
  (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Out_channel.t ->
  unit

val int64s_u32 :
  (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Out_channel.t ->
  unit
(** Each value's low 32 bits as little-endian [u32]. *)

val float32s :
  (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Out_channel.t ->
  unit

val floats_f64 : float array -> Out_channel.t -> unit
val string : string -> Out_channel.t -> unit

val file : string -> Out_channel.t -> unit
(** The bytes of a file, copied in blocks. *)

val file_length : string -> int
