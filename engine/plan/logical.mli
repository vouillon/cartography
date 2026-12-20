(** Logical plans: what a query computes, with names resolved and schemas
    checked. Each constructor checks its arguments against the schema of its
    input, so errors are reported where the query is written. *)

type join_kind = Inner | Left | Semi | Anti

type row_emitter = {
  record : Expr.record_out;
  commit : unit -> unit;
}

type row_fn = Batch.t -> row_emitter -> int -> unit
(** A row function at run time: given a batch of the evaluated inputs (no
    selection) and the batch's row emitter, returns a 1-argument per-row
    function invoked for each row index (calling [emit.commit ()] once per
    output row). *)

type t = private { node : node; schema : Schema.t }

and node =
  | Scan of Table.t
  | Filter of bool Rexpr.t * t
  | Project of Rexpr.any array * t  (** One expression per output column. *)
  | Join of { kind : join_kind; keys : (int * int) list; left : t; right : t }
      (** Key positions in the left and right inputs. *)
  | Order_by of int list * t
  | Group_by of { keys : int list; aggs : Rexpr.any_agg array; input : t }
  | Distinct of t
  | Window of {
      within : int list;
      order_by : int list;
      funcs : Rexpr.any_win array;
      input : t;
    }  (** Output: the input columns, then one column per function. *)
  | Limit of int * t
  | Union of t list  (** At least one input; same column names and types. *)
  | Flat_map of {
      name : string;
      inputs : Rexpr.any array;  (** Over the input's columns. *)
      outputs : (string * Type.any) array;  (** Bound to [origin]. *)
      origin : Expr.table_id;
      ordinal : bool;
      at_most_one : bool;
      f : row_fn;
      input : t;
    }
      (** Output: the input columns, repeated for each row the function emits,
          then the outputs, then the ordinal (the rank of the row among those of
          its input row). *)

val scan : Table.t -> t
val filter : bool Expr.t -> t -> t
val select : Exprs.t -> t -> t
val with_column : string -> 'a Expr.t -> t -> t

val join : join_kind -> on:On.t -> t -> t -> t
(** [join kind ~on right left]: the left input comes last, for [|>]. *)

val order_by : Exprs.t -> t -> t
val group_by : Exprs.t -> Exprs.t -> t -> t
val distinct : t -> t
val window : within:Exprs.t -> order_by:Exprs.t -> Exprs.t -> t -> t
val limit : int -> t -> t

val flat_map :
  name:string ->
  ?ordinal:string ->
  ?at_most_one:bool ->
  origin:Expr.table_id ->
  outputs:(string * Type.any) list ->
  Exprs.t ->
  (Schema.t -> row_fn) ->
  t ->
  t
(** [flat_map ~name ~origin ~outputs inputs make q]: [make] receives the schema
    of the evaluated inputs (named like select items). *)

val union : t list -> t
(** The rows of each input in turn. The inputs must have the same column names
    and types, in the same order. Output columns are new (fresh ids, no alias);
    a column keeps its origin when every input has the same. *)

val bind : Table.def -> t -> t
(** The same rows, with the columns of the declaration, in its order: each
    declared column is the output column of the same name and type, whose
    descriptor then refers to it. *)

val reorder : int list -> t -> t
(** The columns at these positions, unchanged (same ids, names, origins). *)

val alias : string -> t -> t
val join_kind_name : join_kind -> string
