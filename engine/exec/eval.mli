(** Evaluation of resolved expressions over a batch.

    Each operator of an expression is applied to whole columns: [eval] returns a
    column of the batch's physical length, with a value at each selected row
    (the values at the other rows are unspecified). Common cases ([int],
    [float], [bool] columns, string codes) run typed loops over the buffers; the
    others fall back to {!Eval_ref}.

    Null semantics: operators return null when an argument is null, except
    [is_null], [coalesce], [if_] (a null condition takes the else branch), and
    [&&] / [||], which follow three-valued logic ([false && null] is [false],
    [true || null] is [true]). Integer division or modulo by zero gives null.
    [list_min] and [list_max] of an empty list give null. *)

val eval : 'a Rexpr.t -> Batch.t -> 'a Column.t

val filter : bool Rexpr.t -> Batch.t -> Batch.t option
(** The batch restricted to the rows where the predicate is true (not false, not
    null), or [None] if there are none. *)
