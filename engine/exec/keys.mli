(** Row comparisons over several columns, specialised once (per pair of batches)
    to the representation of the columns, then called per row. *)

val equal_on :
  Column.any array -> Column.any array -> int list -> int -> int -> bool
(** [equal_on a b positions i j]: row [i] of [a] and row [j] of [b] are equal on
    the columns at [positions] (of both), nulls being equal to each other. *)

val compare_pairs :
  Column.any array ->
  int list ->
  Column.any array ->
  int list ->
  int ->
  int ->
  int
(** [compare_pairs a a_keys b b_keys i j] compares row [i] of [a] on [a_keys]
    with row [j] of [b] on [b_keys], lexicographically (nulls first). *)

val compare_on :
  Column.any array -> Column.any array -> int list -> int -> int -> int

val run_starts : Column.any array -> int list -> int -> int array
(** [run_starts cols positions n]: the first row of each run of consecutive rows
    equal on [positions], among rows [\[0, n)], increasing (starting with 0 when
    [n > 0]). *)

val run_starts_into : Column.any array -> int list -> int -> int array -> int
(** Like {!run_starts}, writing into [out] (must have length at least [n]) and
    returning the number of runs. *)

val last_run_start : Column.any array -> int list -> int -> int
(** The first row of the last run among rows [\[0, n)] (0 when [n <= 1]). *)

val compact : Batch.t -> Batch.t
(** The selected rows of a batch, gathered: a batch without selection. *)
