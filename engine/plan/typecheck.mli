(** Resolution and type checking of expressions against a schema.

    Every leaf of an expression has a type known at this point: constants and
    descriptors carry theirs, [col "name"] takes the type of the column it
    resolves to. Types are computed bottom-up and checked against what each
    operator requires (both sides of a comparison agree, arithmetic is on [int],
    a function gets its declared argument types). This makes the unchecked type
    parameter of [col] safe: a mismatch is a plan-time error, never a wrong
    value. *)

val expr : context:string -> Schema.t -> 'a Expr.t -> Rexpr.any
(** Resolves a scalar expression.
    @raise Error.Error
      on unknown or ambiguous columns, type errors, or an aggregate outside a
      group_by. *)

val check : context:string -> Schema.t -> 'a Type.t -> 'b Expr.t -> 'a Rexpr.t
(** Same, and checks the type. *)

val agg : context:string -> Schema.t -> 'a Expr.t -> Rexpr.any_agg
(** Resolves an item of an aggregate list (an aggregate, possibly under [as_]).
    @raise Error.Error if it is not an aggregate. *)

val aggs :
  context:string ->
  Schema.t ->
  'a Expr.t ->
  [ `Single of Rexpr.any_agg
  | `Record of (string * Type.any * Rexpr.any_agg) list ]
(** An item of an aggregate list: a single aggregate (see {!agg}), or a
    multi-output aggregate resolved as one [Rexpr.Field] per output (name, type,
    field), all sharing one fresh record. *)

val win : context:string -> Schema.t -> 'a Expr.t -> Rexpr.any_win
(** A window function (possibly under [as_]).
    @raise Error.Error if the expression is not one. *)
