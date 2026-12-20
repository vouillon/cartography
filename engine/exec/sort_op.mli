(** External sort within the memory budget: buffered batches are sorted
    ({!Permutation}) and emitted, or, beyond the budget, written as sorted runs
    (by tasks of the domain pool) and merged with a loser tree ({!Merge}).
    Stable; the order does not depend on the budget. *)

val sort :
  batch_size:int ->
  scratch:Scratch.t ->
  keys:int list ->
  Type.any array ->
  Sink.t ->
  Sink.t
(** [sort ~batch_size ~scratch ~keys types sink]: the sink receiving the input
    (columns of [types]), which pushes its rows sorted by the columns at [keys]
    to [sink]. *)

val merge_runs :
  ?max_fan_in:int ->
  ?on_run_done:(int -> unit) ->
  batch_size:int ->
  scratch:Scratch.t ->
  keys:int list ->
  rows:int ->
  bytes:int ->
  Type.any array ->
  Merge.run array ->
  (unit -> Merge.source array) ->
  (Batch.t -> unit) ->
  unit
(** [merge_runs ~batch_size ~scratch ~keys ~rows ~bytes types runs sources emit]:
    the sorted runs merged in order and passed to [emit] (stable: the earlier
    run first on equal keys). When [Array.length runs] exceeds the bounded
    fan-in cap (default 8..256 chosen from the memory budget, or [max_fan_in]
    when provided), runs are merged in contiguous stable multi-pass groups into
    temporary scratch stores (coalesced to [Store.disk_chunk_bytes], invoking
    [on_run_done i] as soon as input run [i] is consumed so its disk space can
    be freed incrementally). Each pass uses {!Merge.parallel_merge} when there
    are several ranges' worth of rows within the budget, else one loser tree.
    Same rows in the same order either way. *)
