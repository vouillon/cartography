(** The generic evaluator of resolved expressions: row by row, through options. Slow,
    but simple: the oracle of {!Eval}'s typed paths, which also falls back to it for
    the rarer operators. Same semantics as {!Eval} (see there), except that rows not
    selected in the batch are null. *)

val int_op : Expr.int_op -> int -> int -> int option
val float_op : Expr.float_op -> float -> float -> float
val test : Expr.cmp -> int -> bool

val eval : 'a Rexpr.t -> Batch.t -> 'a Column.t
