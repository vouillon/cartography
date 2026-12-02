(** Accounting of the memory budget ({!Settings.memory}), shared by every pipeline
    breaker of every query running in the process. *)

val try_reserve : int -> bool
(** Reserves bytes if they fit within the budget (always, without a budget). *)

val force : int -> unit
(** Reserves bytes even beyond the budget: a breaker always holds at least the batch
    it is processing. *)

val release : int -> unit
val reserved : unit -> int
