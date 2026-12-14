(** Accounting of the memory budget ({!Settings.memory}), shared by every
    pipeline breaker of every query running in the process. *)

val try_reserve : int -> bool
(** Reserves bytes if they fit within the budget (always, without a budget). *)

val force : ?site:string -> int -> unit
(** Reserves bytes even beyond the budget: a breaker always holds at least the
    batch it is processing. [site] names the caller in {!over_budget}. *)

val over_budget : unit -> (string * int * int) list
(** The call sites of {!force} that took the reservations beyond the budget
    since the start or the last {!reset_peak}:
    [(site, largest excess in bytes, times)], the largest excess first. *)

val release : int -> unit
val reserved : unit -> int

val peak : unit -> int
(** The largest reservation since the start or the last {!reset_peak}. *)

val reset_peak : unit -> unit

val available : unit -> int
(** Bytes still free in the budget ([max_int] without a budget; negative when
    forced beyond it). *)
