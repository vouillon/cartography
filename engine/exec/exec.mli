(** The executor: runs a physical plan, pushing batches.

    A plan runs as push-based pipelines. A source (a scan, or the output of a pipeline
    breaker) pushes batches of at most [batch_size] rows into a chain of sinks. Scan,
    filter, project, merge join (probe side), group_by, distinct, window (holding one
    batch back) and limit (which stops its input early) stream; sort and the build (right)
    side of a merge join break the pipeline: their input is first collected in memory.

    Row order is deterministic: a sort is stable, a merge join emits rows in the order of
    its left input and, for each left row, the matching right rows in their order; within
    a group, aggregates see rows in input order. *)

type sink = { push : Batch.t -> unit; finish : unit -> unit }

val default_batch_size : int
(** 4096. *)

val run : ?batch_size:int -> Physical.t -> sink -> unit

val collect : ?batch_size:int -> Physical.t -> Column.any array
(** All the rows of the plan's output, one column per output column. *)
