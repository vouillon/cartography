(** Key-range parallelism for streaming operators whose output for a run of
    input rows equal on some keys depends only on that run, in order: [group_by]
    (the run is a group) and [window] (a partition).

    The input, whose runs are adjacent, is cut into chunks of about
    {!Settings.chunk_rows} rows, at run boundaries (a run is never split; a run
    larger than a chunk makes a larger chunk). Each chunk is processed by a
    fresh instance of the operator in a task of the domain pool; the calling
    domain pushes the outputs downstream in chunk order, so the output rows are
    those of one instance over the whole input, in the same order. At most
    [domains + 1] chunks are in flight; their input batches are counted in the
    memory budget meanwhile.

    A string column (of [columns]) whose first batch has a database's dictionary
    ({!Dict.persistent}) and a later batch another one would make tasks add
    strings to the database's dictionary in an order depending on scheduling:
    when a chunk has such a batch, the remaining input runs in one instance on
    the calling domain (made with [~prime] the first batch, so that it takes the
    same dictionaries as an instance that had seen the whole input). *)

val sink :
  scratch:Scratch.t ->
  keys:int list ->
  columns:int list ->
  make:(prime:Batch.t option -> Sink.t -> Sink.t) ->
  Sink.t ->
  Sink.t
(** [keys] must not be empty. [columns]: the input columns whose strings the
    operator copies into builders sharing the column's dictionary (keys,
    arguments of [min], [max], [first], [last], [list], [lag], [lead]): those
    checked for dictionaries. *)

val sink_with_release :
  scratch:Scratch.t ->
  keys:int list ->
  columns:int list ->
  make:(prime:Batch.t option -> Sink.t -> Sink.t * (unit -> unit)) ->
  Sink.t ->
  Sink.t
(** Like {!sink}, except [make] also returns a cleanup thunk invoked when each
    worker task (or sequential fallback) finishes, allowing downstream stages
    such as shared merge joins to release decoded right chunks immediately. *)
