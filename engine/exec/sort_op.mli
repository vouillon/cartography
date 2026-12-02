(** External sort within the memory budget: buffered batches are sorted ({!Permutation})
    and emitted, or, beyond the budget, written as sorted runs (by tasks of the domain
    pool) and merged with a loser tree ({!Merge}). Stable; the order does not depend on
    the budget. *)

val sort :
  batch_size:int -> scratch:Scratch.t -> keys:int list -> Type.any array -> Sink.t -> Sink.t
(** [sort ~batch_size ~scratch ~keys types sink]: the sink receiving the input (columns of
    [types]), which pushes its rows sorted by the columns at [keys] to [sink]. *)
