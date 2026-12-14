(** Execution settings, global to the process. *)

val set_memory : int option -> unit
(** The memory budget, in bytes: how much the pipeline breakers running at the
    same time (sort buffers, join build sides) may hold in memory before
    spilling to scratch files; [None] (the default) is no limit. See
    {!Engine.Config.set_memory_budget} for what is counted.
    @raise Invalid_argument if not positive. *)

val memory : unit -> int option

val set_domains : int -> unit
(** Number of domains running a query (default 1: everything in the calling
    domain).
    @raise Invalid_argument if less than 1. *)

val domains : unit -> int

val parse_size : string -> int option
(** ["512"], ["64k"], ["64M"], ["2G"] (powers of 1024). *)

val set_chunk_rows : int -> unit
(** Rows per chunk of the input of a parallel [group_by] or [window] (default
    65,536): the input, sorted by the keys, is cut into chunks of about that
    many rows at key boundaries, aggregated by pool tasks. An in-memory sort of
    more than 4 times as many rows sorts runs on the pool, then merges them.
    Small values are for tests.
    @raise Invalid_argument if less than 1. *)

val chunk_rows : unit -> int
