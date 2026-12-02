(** Execution settings, global to the process. *)

val set_memory : int option -> unit
(** The memory budget, in bytes: how much the pipeline breakers running at the same time
    (sort buffers, join build sides) may hold in memory before spilling to scratch files;
    [None] (the default) is no limit. Batches flowing through streaming operators, the
    result of [Q.to_table], dictionaries and the index of a lookup join's build side
    (12 to 16 bytes per row, counted with its partition) are outside the budget.
    @raise Invalid_argument if not positive. *)

val memory : unit -> int option

val set_domains : int -> unit
(** Number of domains running a query (default 1: everything in the calling domain).
    @raise Invalid_argument if less than 1. *)

val domains : unit -> int

val parse_size : string -> int option
(** ["512"], ["64k"], ["64M"], ["2G"] (powers of 1024). *)
