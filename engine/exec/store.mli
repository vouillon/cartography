(** Buffered rows of a pipeline breaker, within the memory budget.

    Batches are kept in memory (compacted, as chunks) while the budget allows;
    when a reservation fails, the chunks held so far are written to a run in the
    query's scratch space and their memory released. Reading gives back the same
    rows in the same order, wherever they are, in the chunks added, except that
    a chunk written to disk is cut into pieces of about 1 MB at most (so that a
    reader holding one chunk of each of many stores holds little); strings keep
    their dictionaries (they are written as codes, the dictionaries stay in
    memory). *)

type t

val create : ?first_keys:int list -> Scratch.t -> Type.any array -> t
(** A store for rows of these column types. When [first_keys] is non-empty, row
    0 of those key columns is retained in memory per chunk so {!first_keys} can
    return it without decoding disk pages. *)

val of_table : Scratch.t -> Type.any array -> Table.t -> int list -> t
(** [of_table scratch types table columns]: the chunks of a stored table (these
    columns, of these types), read where they are, without a copy: for a join's
    right side that is a plain scan. Nothing can be added; it counts as
    {!spilled} (its rows are not in memory) and freeing it leaves the table
    alone. *)

val add : t -> Batch.t -> unit
val add_columns : t -> Column.any array -> unit

val add_to_disk : t -> Column.any array -> unit
(** Appends a chunk directly to disk (for runs that are written once and read
    later). *)

val add_to_disk_destroy : t -> Column.any array -> unit
(** Like {!add_to_disk}, but synchronously releases the chunk's backing buffers
    via {!Column.try_destroy} after writing. Caller must exclusively own [cols].
*)

val types : t -> Type.any array

val length : t -> int
(** Rows. *)

val spilled : t -> bool
val memory_bytes : t -> int

val chunk_count : t -> int
(** Chunks (after which nothing can be added). *)

val chunk_lengths : t -> int array
(** Rows of each chunk (after which nothing can be added). *)

val read : t -> int -> Column.any array
(** Chunk [i], in the order added (decoded from disk, or the one in memory). *)

val read_columns : t -> int -> int list -> Column.any array
(** [read_columns t i positions]: the columns at these positions of chunk [i]
    (only those are decoded). Once closed (by {!chunk_count}, {!chunk_lengths}
    or a first read), a store may be read from several domains at once. *)

val resident : t -> int -> bool
(** Chunk [i] is one the store holds in memory (not read from disk or a table).
*)

val iter : t -> (Column.any array -> unit) -> unit

val iter_seq : t -> (Column.any array -> unit) -> unit
(** Like {!iter}, but always decodes disk chunks sequentially on the calling
    domain (avoiding nested pool prefetching when called inside parallel tasks).
*)

val to_columns : t -> Column.any array
(** All the rows, as one chunk in memory (outside the budget). *)

val free : t -> unit
(** Releases the memory and removes the files. *)

val columns_bytes : Column.any array -> int
val columns_length : Column.any array -> int

val spill : t -> unit
(** Moves the chunks held in memory to the scratch files, releasing their
    reservation. *)

val spill_destroy : t -> unit
(** Like {!spill}, but synchronously releases every spilled chunk's backing
    buffers via {!Column.try_destroy} after encoding and writing. Caller must
    exclusively own all chunks stored in [t]. *)

val advise_before : t -> int -> int ref -> unit
(** [advise_before t chunk last_byte]: advises the OS ([MADV_DONTNEED]) on disk
    chunks strictly before [chunk] in batches of 16 MiB, advancing [last_byte].
    Safe for sequential single-pass consumers like merge runs. *)

val set_on_spill : (unit -> unit) -> unit
(** Registers a hook invoked when a store spills to disk (used by {!Exec} to
    re-tune GC custom-memory pacing mid-query). *)

val disk_chunk_bytes : int
(** Target byte size of a chunk written to disk. *)

val table_key_zone : t -> int -> (int -> Table.zone) option
(** When the store wraps a stored table ({!of_table}), returns a function giving
    {!Table.zone} of column [pos] in chunk [c] without decoding any page. *)

val advise_chunk : t -> int -> unit
(** Advises the OS to prefetch chunk [c] when the store wraps a stored table. *)

val first_keys : t -> keys:int list -> (int -> Column.any array) option
(** When the store was created with [~first_keys:keys], returns a function
    giving a 1-row array containing row 0 of each key column in [keys] for chunk
    [c] without decoding any disk page. *)
