(** Sorted group-aggregate: the input has the rows of each group adjacent. Batches are
    compacted, groups found as runs of equal keys (a typed loop for one int key without
    nulls), and each aggregate fed runs of rows (typed loops for count, sum, xor, lists;
    user-defined aggregates see a group within one batch as slices of the batch,
    without copy). *)

val group_by :
  batch_size:int -> Schema.t -> int list -> Rexpr.any_agg array -> Sink.t -> Sink.t
(** [group_by ~batch_size schema keys aggs sink]: the sink receiving the input (of schema
    [schema]); one row per group pushed to [sink], keys then aggregates. *)
