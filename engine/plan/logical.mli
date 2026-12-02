(** Logical plans: what a query computes, with names resolved and schemas checked. Each
    constructor checks its arguments against the schema of its input, so errors are
    reported where the query is written. *)

type join_kind = Inner | Left | Semi | Anti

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

val union : t list -> t
(** The rows of each input in turn. The inputs must have the same column names and
    types, in the same order. Output columns are new (fresh ids, no alias); a column keeps
    its origin when every input has the same. *)

val bind : Table.def -> t -> t
(** The same rows, with the columns of the declaration, in its order: each declared
    column is the output column of the same name and type, whose descriptor then refers
    to it. *)

val alias : string -> t -> t
val join_kind_name : join_kind -> string
