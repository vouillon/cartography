(** Streaming verification of a declared sort order and of unique keys, over the
    rows of a table as they are written.

    The order is checked between consecutive rows, across chunks. A unique key
    is checked within each run of rows that agree on the longest prefix of the
    sort order made of key columns: those runs are adjacent, so only one run's
    keys are kept in memory. A key not covered by any prefix of the order is
    checked over the whole table, with all its values in memory. Nulls are equal
    to each other, as everywhere in the engine. *)

type t

val create :
  table:string ->
  names:string array ->
  sorted_by:int list ->
  unique:int list list ->
  t

val checked_in_order : sorted_by:int list -> int list -> bool
(** The key is made of columns of a prefix of the sort order: it is checked
    between neighbouring rows, without keeping keys in memory. *)

val add : t -> Column.any array -> unit
(** The next rows.
    @raise Storage_error.Error
      naming the table, the columns and the offending rows. *)

val can_parallel : t -> bool
(** True when every declared constraint is purely adjacent-row (sorted order and
    unique keys covered by a prefix of [sorted_by]), so intra-chunk and boundary
    verification can run asynchronously on a worker domain via {!prepare_chunk}.
*)

val prepare_chunk : t -> Column.any array -> unit -> unit
(** Advances [t]'s row cursor and previous-row reference synchronously and
    returns a pure, thread-safe verification thunk checking the boundary against
    the previous chunk and all rows within the chunk. Caller must only invoke
    when {!can_parallel} is true, and must await thunks in FIFO order to
    preserve exact first-error reporting. *)
