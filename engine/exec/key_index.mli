(** Lookup of rows by a unique integer key: the build side of a lookup join.

    The keys are kept sorted (they usually already are: a check, no sort), with
    a radix directory over their range: the range is cut into about as many
    buckets as there are keys, and the directory gives the first key of each
    bucket. Dense keys (range close to the count) make it a direct array, one
    key per bucket; sparse or clustered keys cost a short search within a
    bucket. Memory: 12 bytes per key plus 4 per bucket. *)

type t

val build : ?unique:bool -> int Column.t -> t
(** The index of the non-null values of the column, mapped to their rows.
    @raise Invalid_argument
      if a value appears twice and [unique] (the default) is true; when it is
      false, the first row of each value is kept. *)

val find : t -> int -> int
(** The row holding the key, or [-1]. *)

val find_batch :
  t ->
  Engine_buffer.int64s ->
  pos:int ->
  len:int ->
  out:Engine_buffer.int32s ->
  dst:int ->
  unit
(** Batch lookup of [probes.{pos .. pos + len - 1}], writing the matched row
    index (or [-1l]) into [out.{dst .. dst + len - 1}]. *)

val length : t -> int
val bytes : t -> int

val free : t -> unit
(** Immediately frees the off-heap buffers backing the index. Caller must not
    probe the index afterwards. *)

val build_chunks : ?unique:bool -> int Column.t array -> t
(** The same over the rows of several chunks, numbered in order across them. *)

val bytes_per_row : int
(** {!bytes} per indexed row, about (for the memory budget); building it takes
    12 more per row, briefly, when the keys are not sorted. *)

val max_rows : int
(** Maximum row count a single index can address ([2^31 - 1], bounded by 32-bit
    row ids). *)
