(** K-way merge of sorted sources with a loser tree. *)

type source

val source : (unit -> Column.any array option) -> source
(** A source reading chunks (all with the same columns) in order, until [None]. *)

val merge :
  batch_size:int -> keys:int list -> Type.any array -> source array -> (Batch.t -> unit) -> unit
(** [merge ~batch_size ~keys types sources emit]: the rows of every source, each sorted by
    the columns at [keys], in that order (nulls first). Between equal rows, those of a
    lower-numbered source come first: merging the runs of a stable sort in input order
    gives the order of the stable sort. Output batches have at most [batch_size] rows. *)

val merge_sink :
  batch_size:int ->
  keys:int list ->
  stream_idx:int ->
  Type.any array ->
  source array ->
  Sink.t ->
  Sink.t
(** Push-driven k-way merge: returns a sink receiving sorted batches for source
    [stream_idx] and merging them on the fly with the remaining pull [sources], preserving
    exact source-index tie-breaking order. *)

val compare_rows : int list -> Column.any array -> int -> Column.any array -> int -> int

(** {1 Parallel merge} *)

type run
(** A sorted run whose chunks can be read in any order, from several domains. *)

val run_of_chunks : Column.any array array -> run
val run_of_store : keys:int list -> Store.t -> run
(** [keys]: the key positions (only those columns are decoded to find the ranges). *)

val run_chunks : run -> int
(** Its non-empty chunks. *)

val parallel_merge :
  ?scratch:Scratch.t ->
  ?window:int ->
  batch_size:int ->
  keys:int list ->
  range_rows:int ->
  Type.any array ->
  run array ->
  (Batch.t -> unit) ->
  unit
(** The rows of {!merge} over the runs, in the same order: cut into ranges of keys of
    about [range_rows] rows (splitters among the first rows of the runs' chunks; equal
    keys always in one range), each range merged by a pool task, the outputs emitted in
    order (each counted in the budget of [scratch] until emitted). A range never adds
    strings to a database's dictionary ({!Dict.persistent}: the order would depend on
    scheduling); a range that would is merged on the calling domain with all the rows
    after it, as {!merge} does, so that the rows and the strings added come in the same
    order. *)
