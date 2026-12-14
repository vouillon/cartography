(** Window functions over an input sorted by partition then by the window's
    order. Each batch is held back until the first row of the next one is known.
*)

val window : int list -> Rexpr.any_win array -> Sink.t -> Sink.t
(** [window within funcs sink]: the input rows, each with one more column per
    function. *)
