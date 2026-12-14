(** Sorted group-aggregate: the input has the rows of each group adjacent.
    Batches are compacted, groups found as runs of equal keys (a typed loop for
    one int key without nulls), and each aggregate fed runs of rows (typed loops
    for count, sum, xor, lists; user-defined aggregates see a group within one
    batch as slices of the batch, without copy). *)

val group_by :
  ?scratch:Scratch.t ->
  ?prime:Batch.t ->
  batch_size:int ->
  Schema.t ->
  int list ->
  Rexpr.any_agg array ->
  Sink.t ->
  Sink.t

val can_hash_agg :
  Schema.t -> int list -> int list -> Rexpr.any_agg array -> bool
(** Whether a [Group_by] immediately above a [Sort] on the same key can run
    through {!hash_group_by} (single [int] or [string] key, associative scalar
    aggregates). *)

val hash_group_by :
  scratch:Scratch.t ->
  batch_size:int ->
  Schema.t ->
  int list ->
  Rexpr.any_agg array ->
  Sink.t ->
  Sink.t
(** Hash aggregation with automatic spill-to-sort fallback: accumulates groups
    in an open-addressed table up to a bounded cap, emitting in exact sorted key
    order without sorting the input rows when cardinality fits, and flushing
    partial aggregates into {!Sort_op.sort} + {!group_by} otherwise. *)
