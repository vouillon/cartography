(** The executor: runs a physical plan, pushing batches.

    A plan runs as push-based pipelines. A source (a scan, or the output of a
    pipeline breaker) pushes batches of at most [batch_size] rows into a chain
    of sinks. Scan, filter, project, the left side of joins, group_by, distinct,
    window (holding one batch back) and limit (which stops its input early)
    stream; sort and the right side of joins break the pipeline: their input is
    first collected, in a {!Store} within the memory budget ({!Settings}).
    Beyond it, a sort merges sorted runs ({!Sort_op}), a merge join reads its
    right side back from scratch files, a lookup join is partitioned by key
    range ({!Join_op}). Scratch files live in a per-query directory under the
    [.tmp/] of the database of the first stored table the plan scans (the
    system's temporary directory otherwise), removed when [run] returns or
    raises.

    With several domains ({!Settings.set_domains}), chains of filters and
    projections over a scan run row group by row group on the domain pool,
    results pushed downstream in row group order; runs of an external sort are
    sorted and written, and partitions of a lookup join joined, by pool tasks;
    pages of written tables are encoded by pool tasks (in
    {!Engine_storage.Table_file}). User functions in such filters and
    projections may run on any domain.

    Row order is deterministic, and the same whatever the budget and the number
    of domains: a sort is stable, a merge join emits rows in the order of its
    left input and, for each left row, the matching right rows in their order; a
    lookup join emits its left rows in their order; within a group, aggregates
    see rows in input order. *)

type sink = Sink.t = { push : Batch.t -> unit; finish : unit -> unit }

val default_batch_size : int
(** 4096. *)

val tune_gc : unit -> unit
(** Tunes OCaml's GC custom-block parameters and glibc's mmap threshold for the
    current memory budget ({!Settings.memory}), respecting any user
    [OCAMLRUNPARAM] overrides. *)

val reclaim_memory : unit -> unit
(** Stops idle worker domains, trims pooled storage buffers, compacts the OCaml
    major heap, and calls [malloc_trim(0)] so unused memory is returned to the
    OS before invoking memory-intensive external tools. *)

val run : ?batch_size:int -> Physical.t -> sink -> unit

val collect : ?batch_size:int -> Physical.t -> Column.any array
(** All the rows of the plan's output, one column per output column. *)
