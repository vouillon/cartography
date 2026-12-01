(** A generic columnar query engine.

    Open this module to write queries:
    {[
    open Engine

    let highways =
      Q.scan Way_tags.table
      |> Q.filter E.(Way_tags.key = string "highway")
      |> Q.select [ Way_tags.way; Way_tags.value |> as_ "category" ]
    ]}

    - Columns have logical types ({!Type}); how they are stored is not part of the API.
    - A query ({!Q.t}) is a value. Column references are checked when the query is built,
      before any data is read; nothing runs until the query is turned into a table or
      iterated.
    - The planner owns sort order: it knows which inputs are sorted or unique, sorts only
      when needed and always joins by merge.

    Every error in a query (unknown or ambiguous column, type mismatch, ...) raises
    {!Query_error} with a message naming the column and listing the available ones. *)

exception Query_error of string

(** Logical types. *)
module Type : sig
  type 'a t = 'a Engine_core.Type.t

  val int : int t
  val float : float t
  val bool : bool t
  val string : string t
  val list : 'a t -> 'a list t
  val to_string : 'a t -> string
end

(** Dynamically typed values, for printing and tests. *)
module Value : sig
  type t = Engine_core.Value.t =
    | Null
    | Int of int
    | Float of float
    | Bool of bool
    | String of string
    | List of t list

  val compare : t -> t -> int
  (** Nulls first. *)

  val to_string : t -> string
end

(** Expressions: typed computations over the columns of a row.

    Open locally to write them: [E.(Way_tags.key = string "highway")].

    Null semantics: an operator on a null argument returns null, except {!is_null},
    {!coalesce}, {!if_} (a null condition takes the else branch) and [&&] / [||]
    (three-valued logic: [false && null] is [false]). Integer division or modulo by zero
    is null. A filter keeps the rows where the condition is true, not null. *)
module E : sig
  type 'a t = 'a Engine_plan.Expr.t
  type any = Engine_plan.Expr.any = Any : 'a t -> any

  (** {1 Constants} *)

  val int : int -> int t
  val float : float -> float t
  val bool : bool -> bool t
  val string : string -> string t

  (** {1 Columns} *)

  val col : ?ty:'a Type.t -> string -> 'a t
  (** [col "name"] or [col "alias.name"]: a column referred to by name, typically a
      computed or renamed one (table columns are better referred to by their descriptor,
      e.g. [Way_nodes.way]). Its type is checked when the query is built. [~ty] is only
      needed to read the column from OCaml code ({!Row.get}, {!Group.column}). *)

  val as_ : string -> 'a t -> 'a t
  (** [e |> as_ "name"] names an item of a select or aggregate list. *)

  (** {1 Arithmetic} *)

  val ( + ) : int t -> int t -> int t
  val ( - ) : int t -> int t -> int t
  val ( * ) : int t -> int t -> int t
  val ( / ) : int t -> int t -> int t
  val ( mod ) : int t -> int t -> int t
  val ( +. ) : float t -> float t -> float t
  val ( -. ) : float t -> float t -> float t
  val ( *. ) : float t -> float t -> float t
  val ( /. ) : float t -> float t -> float t
  val to_float : int t -> float t

  val to_int : bool t -> int t
  (** [true] is 1, [false] is 0. *)

  (** {1 Comparisons and logic}

      Comparisons use the engine's order on each type (byte order on strings,
      lexicographic on lists). Comparing a string column with a constant for equality
      looks the constant up once in the column's dictionary. *)

  val ( = ) : 'a t -> 'a t -> bool t
  val ( <> ) : 'a t -> 'a t -> bool t
  val ( < ) : 'a t -> 'a t -> bool t
  val ( <= ) : 'a t -> 'a t -> bool t
  val ( > ) : 'a t -> 'a t -> bool t
  val ( >= ) : 'a t -> 'a t -> bool t
  val ( && ) : bool t -> bool t -> bool t
  val ( || ) : bool t -> bool t -> bool t
  val not : bool t -> bool t
  val is_null : 'a t -> bool t

  val coalesce : 'a t -> 'a t -> 'a t
  (** The first argument, or the second where the first is null. *)

  val if_ : bool t -> then_:'a t -> else_:'a t -> 'a t

  (** {1 Lists} *)

  val list_length : 'a list t -> int t

  val list_min : 'a list t -> 'a t
  (** Smallest element; null for an empty list. *)

  val list_max : 'a list t -> 'a t

  (** {1 User functions} *)

  val func1 : string -> 'a Type.t -> 'b Type.t -> ('a -> 'b) -> 'a t -> 'b t
  (** [func1 name arg_type result_type f x] applies [f] to each non-null value. The name
      is used by [Q.explain]. *)

  val func2 :
    string ->
    'a Type.t ->
    'b Type.t ->
    'c Type.t ->
    ('a -> 'b -> 'c) ->
    'a t ->
    'b t ->
    'c t
end

val col : ?ty:'a Type.t -> string -> 'a E.t
(** {!E.col}. *)

val as_ : string -> 'a E.t -> 'a E.t
(** {!E.as_}. *)

(** Lists of expressions of different types, written as list literals:
    [Q.select [ Way_tags.way; Way_tags.value |> as_ "category" ]].

    The literal syntax works where the list is a function argument (its type is then
    known). Opening [Engine] does not bring these constructors into scope, so ordinary
    lists are unaffected. To build such a list by program, use {!of_list}. *)
module Exprs : sig
  type t = Engine_plan.Exprs.t = [] : t | ( :: ) : 'a E.t * t -> t

  val of_list : E.any list -> t
end

(** Join conditions: lists of [(left, right)] column pairs of the same type, written
    [~on:[ Way_nodes.node, Nodes.id ]]. *)
module On : sig
  type t = Engine_plan.On.t = [] : t | ( :: ) : ('a E.t * 'a E.t) * t -> t
  type pair = Engine_plan.On.pair = Pair : 'a E.t * 'a E.t -> pair

  val of_list : pair list -> t
end

(** Read-only views of some rows of a column. *)
module Slice : sig
  type 'a t = 'a Engine_core.Slice.t

  val length : 'a t -> int
  val is_null : 'a t -> int -> bool

  val get : 'a t -> int -> 'a
  (** @raise Invalid_argument on a null. *)

  val get_opt : 'a t -> int -> 'a option
  val to_list : 'a t -> 'a list
end

(** Output of a user-defined aggregate. *)
module Builder : sig
  type 'a t = 'a Engine_core.Column.Builder.t

  val add : 'a t -> 'a -> unit
  val add_null : 'a t -> unit
end

(** The rows of one group, as seen by a user-defined aggregate. *)
module Group : sig
  type t = Engine_plan.Expr.group

  val length : t -> int

  val column : t -> 'a E.t -> 'a Slice.t
  (** The values of one of the inputs declared in {!Agg.udf}, in input order. The
      expression must be one of these inputs (the same value, or a reference to the same
      column) and its type must be known: a descriptor, or [col ~ty "name"].
      @raise Query_error otherwise. *)
end

(** Aggregates, for the aggregate list of {!Q.group_by}.

    Each has a default output name: ["count"] for {!count}, the name of the UDF, or the
    name of the argument column (e.g. [Agg.list Nodes.lon] is named ["lon"]). Use [as_]
    for another name, which is required when the argument is a computed expression. The
    output is a new column: it is no longer bound to the table of its argument, so refer
    to it with [col "name"].

    Nulls are skipped by {!sum}, {!min}, {!max} and {!list}, which return null when the
    group has no non-null value ({!list} returns an empty list). {!first} and {!last}
    return the value of the first or last row, null or not. Rows of a group are seen in
    the order of the input. *)
module Agg : sig
  val count : int E.t
  (** Number of rows. *)

  val sum : int E.t -> int E.t
  val sum_float : float E.t -> float E.t
  val min : 'a E.t -> 'a E.t
  val max : 'a E.t -> 'a E.t
  val first : 'a E.t -> 'a E.t
  val last : 'a E.t -> 'a E.t
  val list : 'a E.t -> 'a list E.t

  val udf : string -> 'a Type.t -> Exprs.t -> (Group.t -> 'a Builder.t -> unit) -> 'a E.t
  (** [udf name result_type inputs f]: for each group, [f group out] reads the inputs of
      the group with {!Group.column} and adds exactly one value (possibly null) to [out].
  *)
end

(** Tables: declarations of named, typed columns, and in-memory data.

    {[
    module Way_nodes = struct
      let def = Table.define "way_nodes"
      let way = Table.int def "way"
      let seq = Table.int def "seq"
      let node = Table.int def "node"
    end
    ]}
    [Way_nodes.way] is a column descriptor, bound to its table: it refers to that column
    wherever it flows in a query, as long as it is neither renamed nor computed. *)
module Table : sig
  type def = Engine_plan.Table.def
  type t = Engine_plan.Table.t

  val define : string -> def
  val int : def -> string -> int E.t
  val float : def -> string -> float E.t
  val bool : def -> string -> bool E.t
  val string : def -> string -> string E.t
  val list : def -> 'a Type.t -> string -> 'a list E.t
  val column : def -> 'a Type.t -> string -> 'a E.t

  type values

  val values : 'a E.t -> 'a list -> values
  (** [values Way_nodes.way [ 1; 1; 2 ]]: the data of one column. *)

  val values_opt : 'a E.t -> 'a option list -> values
  (** Same, [None] being null. *)

  val build : ?sorted_by:Exprs.t -> ?unique:Exprs.t -> def -> values list -> t
  (** A table with one {!values} per declared column. [~sorted_by] declares the row order
      (lexicographic, nulls first) and [~unique] a key; both are verified, and then used
      by the planner.
      @raise Query_error if a column is missing or a declaration is false. *)

  val name : t -> string
  val length : t -> int
  val column_names : t -> string list
  val to_rows : t -> Value.t list list

  val to_string : ?max_rows:int -> t -> string
  (** Aligned text with a header line. *)
end

(** Physical plans, for inspection. *)
module Plan : sig
  type t
  type join_kind = Engine_plan.Logical.join_kind = Inner | Left | Semi | Anti

  type operator =
    | Scan of string  (** Table name. *)
    | Filter
    | Project
    | Sort
    | Merge_join of join_kind
    | Group_by
    | Distinct

  val operator : t -> operator
  val inputs : t -> t list

  val columns : t -> string list
  (** Output columns, qualified (["way_nodes.way"], ["rc.uses"], ...). *)

  val sorted_by : t -> string list
  (** The output is sorted by these columns. *)

  val unique : t -> string list list
  (** The output has no two rows equal on any of these keys. *)

  val sorted_by_positions : t -> int list
  val unique_positions : t -> int list list

  val count : (operator -> bool) -> t -> int
  (** Number of operators satisfying the predicate, e.g. [Plan.count (( = ) Plan.Sort) p].
  *)

  val to_string : t -> string
end

(** One batch of query results (see {!Q.iter_batches}). *)
module Batch : sig
  type t

  val length : t -> int

  val column : t -> 'a E.t -> 'a Slice.t
  (** The rows of the batch for a column, given by its descriptor or by [col ~ty "name"].
      @raise Query_error
        if the column is unknown or its type is not known or does not match. *)
end

(** One row of query results (see {!Q.iter_rows}). *)
module Row : sig
  type t

  val get : t -> 'a E.t -> 'a
  (** The value of a column, given as for {!Batch.column}.
      @raise Invalid_argument if it is null. *)

  val get_opt : t -> 'a E.t -> 'a option
  val values : t -> Value.t list
end

(** Queries. *)
module Q : sig
  type t
  (** A query. Building one checks column references and types against the schemas of its
      inputs; nothing is read until it is run by {!to_table}, {!to_rows}, {!iter_batches}
      or {!iter_rows}. *)

  val scan : Table.t -> t

  val filter : bool E.t -> t -> t
  (** Keeps the rows where the condition is true. *)

  val select : Exprs.t -> t -> t
  (** [select items q]: one output column per item. An item is a column reference, or any
      expression named with [as_]. *)

  val with_column : string -> 'a E.t -> t -> t
  (** Adds a computed column. The name must be new. *)

  val join : on:On.t -> t -> t -> t
  (** [left |> join ~on:[ l1, r1; ... ] right]: inner equi-join; the left member of each
      pair refers to the left input, the right member to the right input. The output has
      the columns of both inputs; refer to a column present on both sides by its
      descriptor (the left one wins when only one side is aliased) or as
      [col "alias.name"]. Null keys never match. *)

  val left_join : on:On.t -> t -> t -> t
  (** Same, and keeps the left rows without a match, with nulls on the right. *)

  val semi_join : on:On.t -> t -> t -> t
  (** The left rows that have a match, each once, with the left columns. *)

  val anti_join : on:On.t -> t -> t -> t
  (** The left rows that have no match. *)

  val order_by : Exprs.t -> t -> t
  (** Sorts by the given columns, ascending, nulls first. The sort is stable. Nothing is
      done when the input is already in that order. *)

  val group_by : Exprs.t -> Exprs.t -> t -> t
  (** [group_by keys aggregates q]: one row per distinct value of the key columns, with
      the keys then the aggregates (see {!Agg}). Nulls in keys form their own group. With
      no keys, exactly one row, even for an empty input.

      Groups come out in key order, but the order of the key columns is the planner's
      choice (it reuses an existing order of the input); follow with {!order_by} to fix
      it, which costs nothing when it already holds. *)

  val distinct : t -> t
  (** Removes duplicate rows (nulls are equal to each other). The output order is
      unspecified. *)

  val alias : string -> t -> t
  (** [alias "a" q]: the columns of [q] can then be referred to as [col "a.name"], and a
      descriptor that also matches a non-aliased column refers to that one. Needed when a
      table appears twice. *)

  val columns : t -> string list
  (** Output columns, qualified as in {!Plan.columns}. *)

  val plan : t -> Plan.t

  val explain : t -> string
  (** The physical plan with the properties of each operator's output. *)

  val to_table : ?batch_size:int -> t -> Table.t
  (** Runs the query. Output column names must be distinct. [?batch_size] (default 4096)
      is for tests. *)

  val to_rows : ?batch_size:int -> t -> Value.t list list
  val iter_batches : ?batch_size:int -> (Batch.t -> unit) -> t -> unit
  val iter_rows : ?batch_size:int -> (Row.t -> unit) -> t -> unit
end
