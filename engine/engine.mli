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
      when needed, and joins by merge or by lookup (see {!Q.join}).
    - Queries run within a memory budget, spilling to scratch files beyond it, and on
      several domains (see {!Config}); results do not depend on either.

    Every error in a query (unknown or ambiguous column, type mismatch, ...) raises
    {!Query_error} with a message naming the column and listing the available ones. Errors
    in stored data raise {!Storage_error}.

    Tables live in memory ({!Table.build}) or in a database directory ({!Db}); queries are
    the same over both. *)

exception Query_error of string

exception Storage_error of string
(** A stored table or database is missing, truncated, corrupted, or does not match its
    declaration; or data written to a table does not satisfy its declared order. *)

(** Execution settings, global to the process. *)
module Config : sig
  val set_memory_budget : int option -> unit
  (** The memory budget, in bytes (default [None]: no limit). It bounds what the pipeline
      breakers running at the same time (sort buffers, join build sides) hold in memory:
      beyond it, sorts write sorted runs to scratch files and merge them, merge joins read
      their right input back from scratch files, and lookup joins whose right input does
      not fit are partitioned by key range. Results do not depend on the budget. Outside
      the budget: batches flowing through streaming operators (a few per operator), the
      result of {!Q.to_table}, string dictionaries, and the index of a lookup join's
      partition (12 to 16 bytes per row). Scratch files go to the [.tmp/] directory of
      the database of the first stored table a query reads (the system temporary
      directory for in-memory tables), and are removed when the query ends.
      @raise Invalid_argument if not positive. *)

  val memory_budget : unit -> int option

  val set_domains : int -> unit
  (** Number of domains running queries (default 1). *)

  val domains : unit -> int

  val parse_size : string -> int option
  (** ["512"], ["64k"], ["64M"], ["2G"] (powers of 1024). *)

  (** On its first query, the engine sets the GC's [custom_major_ratio] to 200 (unless
      [OCAMLRUNPARAM] sets [M]): column buffers are short-lived bigarrays, and with the
      default ratio their memory makes the major GC run far more often than the OCaml
      heap needs (measured: 14% fewer instructions, 30% fewer cycles, 14% more peak RSS
      on the routing extraction of Luxembourg). *)

  val scratch_peak : unit -> int
  (** The largest peak of scratch files (bytes) of the queries run so far. *)
end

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

(** The arguments of a user function ({!E.func}), with their types, written as a list
    literal: [[ (Type.int, Nodes.lon); (Type.(list string), col "keys") ]] (the
    parentheses may be left out). As for {!Exprs}, opening [Engine] does not bring these
    constructors into scope. *)
module Args : sig
  type (_, _) t =
    | [] : ('r, 'r) t
    | ( :: ) : ('a Type.t * 'a Engine_plan.Expr.t) * ('f, 'r) t -> ('a -> 'f, 'r) t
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

  val null : 'a Type.t -> 'a t
  (** The null value of a type. *)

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

  val list_append : 'a list t -> 'a t -> 'a list t
  (** [list_append l x]: [l] with [x] added at the end; null if [l] or [x] is null. *)

  (** {1 User functions} *)

  val func : string -> 'r Type.t -> ('f, 'r) Args.t -> 'f -> 'r t
  (** [func name result_type [ (ty1, x1); ...; (tyn, xn) ] f] applies
      [f : ty1 -> ... -> tyn -> result] to the values of its arguments, row by row; the
      result is null when an argument is null. The types are checked against the
      arguments when the query is built. The name is used by [Q.explain]:
      {[
      E.func "independent" Type.bool
        [ Type.(list string), col "keys"; Type.(list string), col "values" ]
        (fun keys values -> ...)
      ]} *)

  val func1 : string -> 'a Type.t -> 'b Type.t -> ('a -> 'b) -> 'a t -> 'b t
  (** [func1 name arg_type result_type f x] is [func name result_type [ (arg_type, x) ] f].
  *)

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

(** The output row of a multi-output aggregate ({!Agg.udf_record}), for one group. *)
module Record : sig
  type t

  val set : t -> 'a E.t -> 'a -> unit
  (** [set r Out.col v] sets an output, given by a descriptor of the output declaration
      (or [col ~ty "name"]). Outputs not set are null; setting twice keeps the last value.
      @raise Query_error if it is not an output. *)

  val set_opt : t -> 'a E.t -> 'a option -> unit
  (** [None] is null. *)
end

(** Aggregates, for the aggregate list of {!Q.group_by}.

    Each has a default output name: ["count"] for {!count}, the name of the UDF, or the
    name of the argument column (e.g. [Agg.list Nodes.lon] is named ["lon"]). When that
    name is already taken, by a key or by the default name of another aggregate of the
    list, it is prefixed by the aggregate's name: [[ Agg.min v; Agg.max v ]] are named
    ["min_v"] and ["max_v"]. Use [as_] for another name, which is required when the
    argument is a computed expression. The output is a new column: it is no longer bound
    to the table of its argument, so refer to it with [col "name"].

    Nulls are skipped by {!sum}, {!xor}, {!min}, {!max} and {!list}, which return null
    when the group has no non-null value ({!list} returns an empty list). {!first} and
    {!last} return the value of the first or last row, null or not. Rows of a group are
    seen in the order of the input. *)
module Agg : sig
  val count : int E.t
  (** Number of rows. *)

  val sum : int E.t -> int E.t
  (** Wraps around on overflow, modulo 2{^ 63} (OCaml [int] arithmetic). *)

  val xor : int E.t -> int E.t
  (** Bitwise exclusive or. *)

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

  type record
  (** A multi-output aggregate: not a column type, it stands for several columns. *)

  val udf_record :
    string -> Engine_plan.Table.def -> Exprs.t -> (Group.t -> Record.t -> unit) -> record E.t
  (** [udf_record name outputs inputs f]: an aggregate with one output column per column
      of the declaration [outputs], computed together once per group: [f group r] reads
      the inputs as for {!udf} and sets outputs with {!Record.set}.
      {[
      module Shape = struct
        let def = Table.define "shape"
        let lons = Table.list def Type.int "lons"
        let lats = Table.list def Type.int "lats"
      end

      let shape =
        Agg.udf_record "shape" Shape.def [ Way_nodes.seq; Nodes.lon; Nodes.lat ]
          (fun g r -> Record.set r Shape.lons ...; Record.set r Shape.lats ...)

      ... |> Q.group_by [ Way_nodes.way ] [ shape; Agg.count ]
      ]}
      In the aggregate list, it gives the output columns in declaration order, named like
      them (it takes no [as_]), and bound to the declaration: [Shape.lons] then refers to
      the output. Outputs that the query does not use are still set by [f] but not kept.
      The declaration must be complete when [udf_record] is called.
      @raise Query_error if the declaration has no column. *)
end

(** Window functions, for the list of {!Q.window}.

    A window function computes a value for each row from the rows of its partition (the
    rows with the same [~within] keys), taken in the window's [~order_by] order:
    {[
    way_nodes
    |> Q.window ~within:[ Way_nodes.way ] ~order_by:[ Way_nodes.seq ]
         [ Win.is_first; Win.lead Way_nodes.node |> as_ "next_node" ]
    ]}
    {!index}, {!is_first} and {!is_last} are named after themselves by default; the
    others need [as_]. *)
module Win : sig
  val index : int E.t
  (** Position of the row in its partition, from 0. *)

  val is_first : bool E.t
  (** The row is the first of its partition. *)

  val is_last : bool E.t

  val running_sum : ?exclusive:bool -> int E.t -> int E.t
  (** Sum of the values from the start of the partition up to this row, included (or
      excluded with [~exclusive:true], so the first row gets 0). Nulls count as 0; the
      result is never null. *)

  val running_count : ?exclusive:bool -> bool E.t -> int E.t
  (** Number of rows where the condition is true, from the start of the partition up to
      this row, included (or excluded with [~exclusive:true]). The planner knows it never
      decreases along the window's order: the output is sorted by [~within], then the
      count, then [~order_by] (so a [group_by] on [~within] and the count needs no sort). *)

  val lag : 'a E.t -> 'a E.t
  (** The value on the previous row of the partition; null on the first row. *)

  val lead : 'a E.t -> 'a E.t
  (** The value on the next row of the partition; null on the last row. *)
end

(** Columns built from off-heap buffers, without going through OCaml lists: the input of
    {!Table.of_column} for loaders that produce data in bulk.

    The buffers are shared, not copied (except by {!ints_of_int32s}), and must not be
    modified afterwards. [?validity], when given, has one byte per row, 0 meaning null.
    @raise Invalid_argument if lengths, codes or offsets are inconsistent. *)
module Column : sig
  type 'a t = 'a Engine_core.Column.t

  val length : 'a t -> int
  val ints : ?validity:Engine_buffer.uint8s -> Engine_buffer.int64s -> int t
  val ints_of_int32s : ?validity:Engine_buffer.uint8s -> Engine_buffer.int32s -> int t
  val floats : ?validity:Engine_buffer.uint8s -> Engine_buffer.float64s -> float t

  val bools : ?validity:Engine_buffer.uint8s -> Engine_buffer.uint8s -> bool t
  (** A non-zero byte is [true]. *)

  type dictionary
  (** A table of strings, which string columns index. *)

  val dictionary : string array -> dictionary
  (** The array may contain duplicates. *)

  val strings :
    ?validity:Engine_buffer.uint8s -> dictionary -> Engine_buffer.int32s -> string t
  (** [strings d indices]: row [i] is the string at index [indices.{i}] of the array [d]
      was made from. Columns made from the same dictionary share it. *)

  val lists : ?validity:Engine_buffer.uint8s -> Engine_buffer.int64s -> 'a t -> 'a list t
  (** [lists offsets elements]: row [i] holds elements [offsets.{i}] to
      [offsets.{i+1} - 1]. *)

  val of_list : 'a Type.t -> 'a list -> 'a t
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

  val of_column : 'a E.t -> 'a Column.t -> values
  (** [of_column Nodes.id (Column.ints ids)]. *)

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
  (** Aligned text with a header line. Of a stored table, only the row groups holding the
      rows shown are read. *)

  val slice : t -> (int * int) list -> t
  (** [slice t [ (a1, b1); (a2, b2); ... ]]: the rows [\[a1, b1)], then [\[a2, b2)],
      ... of [t] (positions from 0, in the table's order). The slice has the declaration
      of [t], so the same descriptors refer to its columns, and keeps its order and
      unique keys. Scanning it reads only the row groups of a stored table that hold some
      of these rows, each once, and only the columns the query uses:
      {[
      Q.scan (Table.slice lines [ (256, 512) ]) |> Q.select [ Lines.osm_id ]
      ]}
      @raise Invalid_argument
        if the ranges are not increasing, disjoint and within the table. *)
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
    | Lookup_join of join_kind  (** Merge or lookup join (see {!Q.join}). *)
    | Group_by
    | Distinct
    | Window
    | Limit
    | Union

  val operator : t -> operator

  val scanned_columns : t -> string list option
  (** Of a scan: the columns it reads (only those used by the plan). *)

  val inputs : t -> t list

  val columns : t -> string list
  (** Output columns, qualified (["way_nodes.way"], ["rc.uses"], ...). *)

  val sorted_by : t -> string list
  (** The output is sorted by these columns. *)

  val unique : t -> string list list
  (** The output has no two rows equal on any of these keys. *)

  val sorted_by_positions : t -> int list

  val monotone_positions : t -> int list
  (** Columns of [sorted_by] that may be left out: the output is also sorted by
      [sorted_by] without any one of them (a window's running count). *)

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
  (** Keeps the rows where the condition is true.

      Directly over a scan of a stored table, the condition prunes row groups by their
      zone maps: a row group is not read when a conjunct [c op k] ([c] an [int] column,
      [k] a constant, [op] a comparison, either side) is false for every value between
      the minimum and the maximum of [c] in that group. *)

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
      [col "alias.name"]. Null keys never match.

      The planner joins by merge when both inputs are sorted on the keys. Otherwise, with
      one [int] key pair and a right input known unique on its key (a declared key, a
      [group_by] on it, ...), it joins by lookup: the right input is indexed on its key
      and the left input streams through in its own order, which the output keeps (so
      [way_nodes |> join ~on:[ Way_nodes.node, Nodes.id ] nodes] stays in [(way, seq)]
      order); a right input too large for the memory budget is partitioned by key range.
      Semi and anti joins on one [int] key take the lookup too (the right input need not
      be unique). In the other cases, the inputs not sorted on the keys are sorted, then
      merged. [Q.explain] shows the choice. *)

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

  val window : within:Exprs.t -> order_by:Exprs.t -> Exprs.t -> t -> t
  (** [window ~within ~order_by funcs q]: the rows of [q], each with one more column per
      window function (see {!Win}), computed over its partition (the rows with the same
      [~within] keys; [~within:[]] makes the whole input one partition) in the order of
      [~order_by].

      The order must be total: the planner must know that no two rows agree on all the
      [~within] and [~order_by] columns (e.g. [Way_nodes.way], [Way_nodes.seq], a unique
      key of the base table), so that the result never depends on the order rows happened
      to arrive in. Otherwise [Query_error], raised here.

      The output is sorted by [~within] (the order of the keys being the planner's choice,
      as for {!group_by}), then [~order_by]. The input is sorted that way first, unless it
      already is; then the operator streams, holding one batch back. *)

  val limit : int -> t -> t
  (** [limit n q]: the first [n] rows of [q], in its output order. Reading stops once they
      are produced. *)

  val union : t list -> t
  (** [union [ q1; q2; ... ]]: the rows of [q1], then those of [q2], ... (union all: no
      duplicate is removed). The inputs must have the same column names and types in the
      same order (use {!select} to align them). The output columns are new: refer to them
      by name ([col "name"]), or by the descriptors of a declaration when every input was
      bound to it ({!bind}). The planner knows no order or unique key of the result. *)

  val bind : Table.def -> t -> t
  (** [bind def q]: the same rows, with the columns of the declaration [def] in its order;
      [q] must have exactly the declared columns (by name, with the same types). The
      descriptors of [def] then refer to them, e.g. to read results with
      [Row.get r Edges.source] instead of [Row.get r (col ~ty:Type.int "source")]. *)

  val alias : string -> t -> t
  (** [alias "a" q]: the columns of [q] can then be referred to as [col "a.name"], and a
      descriptor that also matches a non-aliased column refers to that one. Needed when a
      table appears twice. *)

  val columns : t -> string list
  (** Output columns, qualified as in {!Plan.columns}. *)

  val plan : t -> Plan.t

  val explain : t -> string
  (** The physical plan with the properties of each operator's output. *)

  val to_table : ?batch_size:int -> ?def:Table.def -> t -> Table.t
  (** Runs the query. Output column names must be distinct. The table records the order
      and unique keys the planner knows of the output. With [~def], the result is the
      table of that declaration (see {!bind}), so its descriptors refer to its columns.
      [?batch_size] (default 4096) is for tests. *)

  val to_rows : ?batch_size:int -> t -> Value.t list list
  val iter_batches : ?batch_size:int -> (Batch.t -> unit) -> t -> unit
  val iter_rows : ?batch_size:int -> (Row.t -> unit) -> t -> unit
end

(** Databases: directories of stored tables.

    {[
    let db = Db.open_ "monaco.db" in
    let nodes = Db.table db "base/nodes" ~def:Nodes.def in
    Q.scan nodes |> Q.filter E.(Nodes.lat > int 437_000_000) |> Q.to_rows
    ]}

    A stored table is a {!Table.t} like any other: scans stream it from disk, one row
    group (65,536 rows) at a time, through memory mapping. Its declared order and unique
    keys were verified when it was written and are used by the planner.

    All string columns of a database share one dictionary, so equal strings of different
    tables of a database have equal integer codes: equality (filters on a constant, join
    and group_by keys) is decided on codes; only ordering compares bytes.

    Writing is atomic per table: a table appears complete or not at all. A database has
    one writer at a time (not enforced). *)
module Db : sig
  type t

  val create : string -> t
  (** Opens the database in this directory, creating it if needed.
      @raise Storage_error if the directory is not empty and not a database. *)

  val open_ : string -> t
  (** @raise Storage_error if the directory is not a database. *)

  val path : t -> string

  val tables : t -> string list
  (** Paths of the tables (e.g. ["base/nodes"]), sorted. *)

  val mem : t -> string -> bool

  val table : ?def:Table.def -> t -> string -> Table.t
  (** [table ~def db path]: the stored table, bound to the declaration [def], whose
      descriptors can then be used in queries; [def] must declare exactly the stored
      columns, with the same types (in any order). Without [~def], columns are referred to
      by name ([col "id"]).
      @raise Storage_error if the table is missing or corrupted, or does not match [def].
  *)

  val drop : t -> string -> unit

  val attachment : t -> string -> string -> string
  (** [attachment db table name]: the path of a file attached to a table, for data
      derived from it (e.g. a spatial index), which the caller writes and reads. It lives
      in the table's directory, so replacing or dropping the table removes it.
      @raise Storage_error if the table does not exist.
      @raise Invalid_argument
        if [name] is not made of letters a-z, digits, ['_'] and ['-']. *)

  val materialize : ?row_group_size:int -> t -> string -> Q.t -> unit
  (** [materialize db path q] runs the query and streams its output into the table [path]
      (replacing it if it exists). The table records the order and unique keys the planner
      knows of the output. Output column names must be distinct. [?row_group_size] is for
      tests. *)

  (** Streaming writers, for loaders. *)
  module Writer : sig
    type db := t
    type t

    val create :
      ?sorted_by:Exprs.t ->
      ?unique:Exprs.t ->
      ?row_group_size:int ->
      db ->
      string ->
      Table.def ->
      t
    (** [create db path def] starts writing the table [path] with the columns of [def].
        [~sorted_by] and [~unique] declare properties as in {!Table.build}; they are
        verified as rows are added. *)

    val add : t -> Table.values list -> unit
    (** Appends rows: one {!Table.values} per column of the declaration, all of the same
        length, typically {!Table.of_column}.
        @raise Storage_error
          if the rows break the declared order or keys (the writer is then aborted). *)

    val add_batch : t -> Batch.t -> unit
    (** Appends the rows of a query batch, taking each column of the declaration from the
        batch column of the same name. *)

    val rows : t -> int

    val commit : t -> unit
    (** Makes the table visible, replacing any previous table of that path. *)

    val abort : t -> unit
    (** Discards what was written. *)
  end

  type column_info = { name : string; ty : string; bytes : int }

  type info = {
    rows : int;
    row_groups : int;
    row_group_size : int;
    columns : column_info list;
    sorted_by : string list;
    unique : string list list;
    bytes : int;  (** Every file of the table. *)
  }

  val info : t -> string -> info

  val dictionary_info : t -> int * int
  (** Strings and bytes on disk of the database dictionary. *)
end
