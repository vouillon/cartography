(** Window functions over an input sorted by partition then by the window's
    order. Each batch is held back until the first row of the next one is known.
*)

val window : int list -> Rexpr.any_win array -> Sink.t -> Sink.t
(** [window within funcs sink]: the input rows, each with one more column per
    function. *)

val is_all_index : Rexpr.any_win array -> bool
(** Whether [funcs] is non-empty and consists solely of [Rexpr.Index]. *)

val fill_index_batch : base:int -> nfuncs:int -> Batch.t -> Batch.t
(** Compacts [b] (if it has a selection) and appends [nfuncs] copies of the monotonic
    [base .. base + rows - 1] integer column. *)
