(** Physical plans and the planner.

    Each edge of a physical plan carries properties of the rows flowing on it,
    stated on column ids (see {!Schema}):
    - [sorted_by]: rows are in lexicographic order of these columns (nulls
      first);
    - [unique]: no two rows agree on all columns of any of these keys;
    - [monotone]: columns of [sorted_by] that may be skipped: removing one of
      them from [sorted_by] gives an order the rows also have. A window's
      running count is such a column: rows sorted by [(way, seq)] are also
      sorted by [(way, count, seq)] when the count never decreases along [seq]
      within a way.

    The planner propagates them bottom-up and uses them to:
    - drop an [order_by] whose order already holds;
    - run [group_by], [distinct] and [window] as streaming operators over sorted
      input, sorting only when needed;
    - join by merge when both inputs are sorted on the join keys (in some common
      order of the key pairs); otherwise, when there is one [int] key and the
      right input is unique on it (or for a semi or anti join), by lookup: the
      right input is indexed on its key and the left one streams in its own
      order, which the output keeps; otherwise by merge, sorting the inputs that
      are not sorted on the keys.

    Then it prunes columns: every operator, down to the scans, carries only the
    columns used above it, so a scan of a stored table decodes only those. *)

type props = {
  sorted_by : int list;
  unique : int list list;
  monotone : int list;
}

type op =
  | Scan of { table : Table.t; columns : int list }
      (** [columns]: positions in the table of the columns read, increasing. *)
  | Filter of bool Rexpr.t
  | Project of Rexpr.any array
  | Sort of int list  (** Key positions in the input; stable. *)
  | Merge_join of {
      kind : Logical.join_kind;
      left_keys : int list;
      right_keys : int list;
    }  (** Inputs: left, right. Both sorted on the keys, pairwise. *)
  | Lookup_join of {
      kind : Logical.join_kind;
      left_key : int;
      right_key : int;
      out_left : int array;
      out_right : int array;
    }
      (** Inputs: left (streamed, in any order), right (indexed on its key,
          which is unique for inner and left joins). The output is in the left
          order. *)
  | Group_by of { keys : int list; aggs : Rexpr.any_agg array }
      (** Input: rows with equal keys are adjacent. *)
  | Distinct  (** Input: equal rows are adjacent. *)
  | Window of {
      within : int list;
      order_by : string list;
      funcs : Rexpr.any_win array;
    }
      (** Input: sorted by the partition keys [within], then the window's order
          ([order_by], column names for display: those columns need not be
          read); the output appends one column per function. *)
  | Limit of int
  | Union  (** The rows of each input in turn. *)
  | Merge_union of int list
      (** K-way stable merge of inputs each already sorted by the key positions.
      *)
  | Flat_map of {
      name : string;
      inputs : Rexpr.any array;
          (** Arguments of the function, over the input. *)
      passthrough : int list;  (** Input columns repeated on each output row. *)
      outputs : (string * Type.any) array;  (** Declared outputs. *)
      origin : Expr.table_id;  (** Their declaration. *)
      kept : int list;  (** Indices of the outputs emitted, increasing. *)
      ordinal : bool;  (** Whether the ordinal column is emitted (last). *)
      f : Logical.row_fn;
    }
      (** Zero or more output rows per input row, in input order. Output: the
          passthrough columns, the kept outputs, the ordinal. *)

type t = { op : op; schema : Schema.t; props : props; inputs : t list }

val set_lookup_joins : bool -> unit
(** [false] makes the planner join by merge only (Strategy A of the design
    note), for benchmarks; default [true]. *)

val plan : Logical.t -> t
(** @raise Error.Error
      if a window's order is not total: its input is not provably unique on its
      partition and order keys. *)

val satisfies : props -> int list -> bool
(** Whether rows with these properties are sorted by the given column ids: when
    they match a prefix of [sorted_by] (skipping [monotone] columns), or when a
    prefix of them does and covers a unique key. *)

val sorted_by_positions : t -> int list
val unique_positions : t -> int list list
val monotone_positions : t -> int list

val to_string : t -> string
(** The plan as an indented tree, one operator per line, with the properties of
    its output. *)
