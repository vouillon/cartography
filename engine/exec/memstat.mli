(** Memory of the process, split by kind (Linux: [/proc/self/status]; zeros
    elsewhere).

    - [anon]: anonymous resident pages: the OCaml heap, column buffers
      (bigarrays, also those dead but not yet collected) and malloc'd memory.
      What the budget is about.
    - [file]: resident pages of mapped files (stored tables read through
      [mmap]): clean, reclaimable by the kernel under pressure, not the budget's
      business.
    - [shmem]: resident shared memory (files of a tmpfs, such as [/tmp],
      mapped).
    - [heap]: the OCaml major heap (part of [anon]).
    - [reserved]: bytes reserved in the memory budget by the running queries. *)

type usage = { anon : int; file : int; shmem : int; heap : int; reserved : int }

val current : unit -> usage

val track : unit -> unit
(** Starts sampling {!current} every 50 ms on a thread (once; later calls do
    nothing), so that {!peak} sees short peaks. *)

val peak : unit -> usage
(** The largest value of each field since {!reset_peak} (or the start), sampled.
    Each field is its own maximum (they need not be simultaneous). *)

val reset_peak : unit -> unit

val to_string : usage -> string
(** ["anon 1.23 GB, file 0.45 GB, ..."]. *)

val over_budget : unit -> string
(** The operators whose forced reservations took the budget's reservations
    beyond it since {!reset_peak}, the largest excess first
    (["store chunk +0.12 GB (3x), ..."]), or [""]. *)
