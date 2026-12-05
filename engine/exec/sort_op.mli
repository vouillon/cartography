(** External sort within the memory budget: buffered batches are sorted ({!Permutation})
    and emitted, or, beyond the budget, written as sorted runs (by tasks of the domain
    pool) and merged with a loser tree ({!Merge}). Stable; the order does not depend on
    the budget. *)

val sort :
  batch_size:int -> scratch:Scratch.t -> keys:int list -> Type.any array -> Sink.t -> Sink.t
(** [sort ~batch_size ~scratch ~keys types sink]: the sink receiving the input (columns of
    [types]), which pushes its rows sorted by the columns at [keys] to [sink]. *)

val merge_runs :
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
(** [merge_runs ~batch_size ~scratch ~keys ~rows ~bytes types runs sources emit]: the
    sorted runs merged in order and passed to [emit] (stable: the earlier run first on
    equal keys). By ranges of keys on the domain pool ({!Merge.parallel_merge}) when there
    are several ranges' worth of rows ([rows] in all, about [bytes] of data), else by one
    loser tree over [sources ()] (the same runs). Same rows in the same order either way. *)
