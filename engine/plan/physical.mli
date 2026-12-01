(** Physical plans and the planner.

    Each edge of a physical plan carries properties of the rows flowing on it, stated on
    column ids (see {!Schema}):
    - [sorted_by]: rows are in lexicographic order of these columns (nulls first);
    - [unique]: no two rows agree on all columns of any of these keys.

    The planner propagates them bottom-up and uses them to:
    - drop an [order_by] whose order already holds;
    - run [group_by] and [distinct] as streaming operators over sorted input, sorting only
      when needed;
    - always join by merge, sorting only the inputs that are not already sorted on the
      join keys (in some common order of the key pairs). *)

type props = { sorted_by : int list; unique : int list list }

type op =
  | Scan of Table.t
  | Filter of bool Rexpr.t
  | Project of Rexpr.any array
  | Sort of int list  (** Key positions in the input; stable. *)
  | Merge_join of {
      kind : Logical.join_kind;
      left_keys : int list;
      right_keys : int list;
    }  (** Inputs: left, right. Both sorted on the keys, pairwise. *)
  | Group_by of { keys : int list; aggs : Rexpr.any_agg array }
      (** Input: rows with equal keys are adjacent. *)
  | Distinct  (** Input: equal rows are adjacent. *)

type t = { op : op; schema : Schema.t; props : props; inputs : t list }

val plan : Logical.t -> t

val satisfies : props -> int list -> bool
(** Whether rows with these properties are sorted by the given column ids. True when the
    ids are a prefix of [sorted_by], or when a prefix of them is, and that prefix covers a
    unique key. *)

val sorted_by_positions : t -> int list
val unique_positions : t -> int list list

val to_string : t -> string
(** The plan as an indented tree, one operator per line, with the properties of its
    output. *)
