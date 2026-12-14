(** Errors in queries, detected when the plan is built (unknown or ambiguous
    columns, type mismatches, ...) or when declared table properties do not
    hold. *)

exception Error of string

val fail : ('a, unit, string, 'b) format4 -> 'a
(** [fail fmt ...] raises [Error] with the formatted message. *)
