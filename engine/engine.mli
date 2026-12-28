(** A generic columnar query engine.

    Open this module to write queries:
    {[
    open Engine

    let highways =
      Q.scan Way_tags.table
      |> Q.filter E.(Way_tags.key = string "highway")
      |> Q.select [ Way_tags.way; Way_tags.value |> as_ "category" ]
    ]}

    - Columns have logical types ({!Type}); how they are stored is not part of
      the API.
    - A query ({!Q.t}) is a value. Column references are checked when the query
      is built, before any data is read; nothing runs until the query is turned
      into a table or iterated.
    - The planner owns sort order: it knows which inputs are sorted or unique,
      sorts only when needed, and joins by merge or by lookup (see {!Q.join}).
    - Queries run within a memory budget, spilling to scratch files beyond it,
      and on several domains (see {!Config}); results do not depend on either.

    Every error in a query (unknown or ambiguous column, type mismatch, ...)
    raises {!Query_error} with a message naming the column and listing the
    available ones. Errors in stored data raise {!Storage_error}.

    Tables live in memory ({!Table.build}) or in a database directory ({!Db});
    queries are the same over both. *)

exception Query_error of string

exception Storage_error of string
(** A stored table or database is missing, truncated, corrupted, or does not
    match its declaration; or data written to a table does not satisfy its
    declared order. *)

(** Execution settings, global to the process. *)
module Config : sig
  val set_memory_budget : int option -> unit
  (** The memory budget, in bytes (default [None]: no limit). It bounds what the
      pipeline breakers running at the same time hold in memory: beyond it,
      sorts write sorted runs to scratch files and merge them, merge joins read
      their right input back from scratch files, and lookup joins whose right
      input does not fit together with its index (16 bytes per row) are
      partitioned by key range, each partition (rows and index) taking at most
      [budget / (2 * domains)], since as many are joined at once. Results do not
      depend on the budget.

      Also counted, but held whatever the budget (other operators then spill
      earlier): the input batches a user-defined aggregate holds for a group
      spanning several batches; the results of parallel tasks waiting to be
      pushed downstream (at most [2 * domains] row groups of a parallel scan,
      [domains + 1] chunks of a parallel [group_by] or [window], the sorted runs
      of a parallel in-memory sort); the result of {!Q.to_table} while the query
      runs.

      Not counted: batches flowing through streaming operators (a few per
      operator), string dictionaries, OCaml values built by user functions, the
      output builders of a [group_by] (up to 4,096 groups), dead column buffers
      not yet collected by the GC, and resident pages of mapped tables
      (reclaimable: see {!Memory}).

      Scratch files go to the [.tmp/] directory of the database of the first
      stored table a query reads (the system temporary directory for in-memory
      tables), and are removed when the query ends.
      @raise Invalid_argument if not positive. *)

  val memory_budget : unit -> int option

  val set_domains : int -> unit
  (** Number of domains running queries (default 1). *)

  val domains : unit -> int

  val parse_size : string -> int option
  (** ["512"], ["64k"], ["64M"], ["2G"] (powers of 1024). *)

  val tune_gc : unit -> unit
  (** Applies GC and allocator tuning for the current memory budget (also run
      automatically on {!set_memory_budget} and before queries). *)

  (** On its first query, the engine tunes the memory management of column
      buffers (bigarrays, short-lived). Without a memory budget, it sets the
      GC's [custom_major_ratio] to 200 (unless [OCAMLRUNPARAM] sets [M]): their
      memory then makes the major GC run far less often (measured: 14% fewer
      instructions, 30% fewer cycles, 14% more peak RSS on the routing
      extraction of Luxembourg). With a budget set by then, memory comes first:
      the ratio is 100 only, and buffers of 16 kB or more are allocated as
      mappings of their own (glibc's [M_MMAP_THRESHOLD], unless
      [MALLOC_MMAP_THRESHOLD_] is set), returned to the system when freed: with
      the default threshold, freed buffers fragment malloc's arenas, which kept
      3.4 GB of free memory in the process on the Île-de-France assembly. This
      costs CPU time (Île-de-France assembly, [--memory 2G]: one domain, 2.0 GB
      of anonymous memory and 197-215 s of CPU, against 2.2 GB and 157 s with
      the default threshold and 2.7 GB and 139 s with neither setting; four
      domains, 2.2 GB against 2.55 GB): setting
      [MALLOC_MMAP_THRESHOLD_=33554432] trades the memory back for the time. The
      ratio matters too, mostly with several domains: on four, 100 rather than
      the GC's default of 44 took the routing extraction from 78 s to 67 s of
      CPU (anonymous memory 1.64 to 1.74 GB) and left the assembly at 232 s (2.2
      to 2.3 GB); the figures above were measured at 44. *)

  val scratch_peak : unit -> int
  (** The largest peak of scratch files (bytes) of the queries run so far. *)

  val set_parallel_chunk_rows : int -> unit
  (** With several domains, a [group_by] or a [window] (with partition keys)
      runs on all of them: its input, sorted by the keys, is cut at key
      boundaries into chunks of about this many rows (default 65,536),
      aggregated by tasks, the results put back in order. An in-memory sort of
      more than 4 times as many rows sorts parts on tasks and merges them. Small
      values are for tests. *)
end

(** Memory of the process, split by kind (Linux: [/proc/self/status]).

    - [anon]: anonymous resident memory: the OCaml heap, column buffers
      (bigarrays, including dead ones not yet collected) and other malloc'd
      memory. This is what the memory budget bounds, up to the consumers it does
      not see (see {!Config.set_memory_budget}).
    - [file]: resident pages of mapped files (stored tables are read through
      [mmap]): clean and reclaimable by the kernel, outside the budget.
    - [shmem]: resident shared memory (e.g. mapped files of a tmpfs such as
      [/tmp]).
    - [heap]: the OCaml major heap (part of [anon]).
    - [reserved]: bytes reserved in the budget by running queries. *)
module Memory : sig
  type usage = Engine_exec.Memstat.usage = {
    anon : int;
    file : int;
    shmem : int;
    heap : int;
    reserved : int;
  }

  val current : unit -> usage

  val track : unit -> unit
  (** Starts sampling every 50 ms on a thread, so that {!peak} sees short peaks.
  *)

  val peak : unit -> usage
  (** The largest value of each field since {!reset_peak}. *)

  val reset_peak : unit -> unit
  val to_string : usage -> string

  val over_budget : unit -> string
  (** The operators whose forced reservations went beyond the budget since
      {!reset_peak}, the largest excess first, or [""]. *)

  val reclaim : unit -> unit
  (** Stops idle pool worker domains, trims pooled storage buffers, compacts the
      OCaml major heap, and calls [malloc_trim(0)] to return unused anonymous
      memory to the OS (for example before running a heavy external process). *)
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

(** The arguments of a user function ({!E.func}), with their types, written as a
    list literal: [[ (Type.int, Nodes.lon); (Type.(list string), col "keys") ]]
    (the parentheses may be left out). As for {!Exprs}, opening [Engine] does
    not bring these constructors into scope. *)
module Args : sig
  type (_, _) t =
    | [] : ('r, 'r) t
    | ( :: ) :
        ('a Type.t * 'a Engine_plan.Expr.t) * ('f, 'r) t
        -> ('a -> 'f, 'r) t
end

(** Expressions: typed computations over the columns of a row.

    Open locally to write them: [E.(Way_tags.key = string "highway")].

    Null semantics: an operator on a null argument returns null, except
    {!is_null}, {!coalesce}, {!if_} (a null condition takes the else branch) and
    [&&] / [||] (three-valued logic: [false && null] is [false]). Integer
    division or modulo by zero is null. A filter keeps the rows where the
    condition is true, not null. *)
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
  (** [col "name"] or [col "alias.name"]: a column referred to by name,
      typically a computed or renamed one (table columns are better referred to
      by their descriptor, e.g. [Way_nodes.way]). Its type is checked when the
      query is built. [~ty] is only needed to read the column from OCaml code
      ({!Row.get}, {!Group.column}). *)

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
      lexicographic on lists). Comparing a string column with a constant for
      equality looks the constant up once in the column's dictionary. *)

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
  (** [list_append l x]: [l] with [x] added at the end; null if [l] or [x] is
      null. *)

  (** {1 User functions} *)

  val func : string -> 'r Type.t -> ('f, 'r) Args.t -> 'f -> 'r t
  (** [func name result_type [ (ty1, x1); ...; (tyn, xn) ] f] applies
      [f : ty1 -> ... -> tyn -> result] to the values of its arguments, row by
      row; the result is null when an argument is null. The types are checked
      against the arguments when the query is built. The name is used by
      [Q.explain]:
      {[
      E.func "independent" Type.bool
        [ Type.(list string), col "keys"; Type.(list string), col "values" ]
        (fun keys values -> ...)
      ]} *)

  val func1 : string -> 'a Type.t -> 'b Type.t -> ('a -> 'b) -> 'a t -> 'b t
  (** [func1 name arg_type result_type f x] is
      [func name result_type [ (arg_type, x) ] f]. *)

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

    The literal syntax works where the list is a function argument (its type is
    then known). Opening [Engine] does not bring these constructors into scope,
    so ordinary lists are unaffected. To build such a list by program, use
    {!of_list}. *)
module Exprs : sig
  type t = Engine_plan.Exprs.t = [] : t | ( :: ) : 'a E.t * t -> t

  val of_list : E.any list -> t
end

(** Join conditions: lists of [(left, right)] column pairs of the same type,
    written [~on:[ Way_nodes.node, Nodes.id ]]. *)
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

  val get_int_array : int list t -> int -> int array
  (** Reads an [int list] row directly into an [int array] without an
      intermediate list. *)

  val get_int_array_opt : int list t -> int -> int array option
  val list_length : 'a list t -> int -> int
  val int_list_min_max_opt : int list t -> int -> (int * int) option
  val to_list : 'a t -> 'a list

  module Int : sig
    type view = Engine_core.Slice.Int.view

    val of_slice : int t -> view
    val is_null : view -> int -> bool
    val get : view -> int -> int
  end

  module Bool : sig
    type view = Engine_core.Slice.Bool.view

    val of_slice : bool t -> view
    val is_null : view -> int -> bool
    val get : view -> int -> bool
  end

  module Float : sig
    type view = Engine_core.Slice.Float.view

    val of_slice : float t -> view
    val is_null : view -> int -> bool
    val get : view -> int -> float
  end

  module String_codes : sig
    type codes = Engine_core.Slice.String_codes.codes
    type dict_key = Engine_core.Slice.String_codes.dict_key

    val of_slice : string t -> codes
    val same_dict : codes -> codes -> bool
    val dict_key : codes -> dict_key
    val same_dict_key : dict_key -> codes -> bool
    val dict_size : codes -> int
    val find_code : codes -> string -> int
    val get_string : codes -> int -> string
    val code : codes -> int -> int
  end

  module Int_list : sig
    type elems = I64 of Engine_buffer.int64s | I32 of Engine_buffer.int32s
    type view

    val of_slice : int list t -> view
    val is_contiguous : view -> bool
    val elems : view -> elems
    val row_start : view -> int -> int
    val row_end : view -> int -> int
    val elem : view -> int -> int
  end

  module String_list_codes : sig
    type codes = Engine_core.Slice.String_list_codes.codes
    type dict_key = Engine_core.Slice.String_list_codes.dict_key

    val of_slice : string list t -> codes
    val same_dict : codes -> codes -> bool
    val dict_key : codes -> dict_key
    val same_dict_key : dict_key -> codes -> bool
    val dict_size : codes -> int
    val find_code : codes -> string -> int
    val get_string : codes -> int -> string
    val row_start : codes -> int -> int
    val row_end : codes -> int -> int
    val code : codes -> int -> int
  end
end

(** Output of a user-defined aggregate. *)
module Builder : sig
  type 'a t = 'a Engine_core.Column.Builder.t

  val add : 'a t -> 'a -> unit
  val add_int_array : int list t -> int array -> unit
  val add_int_subarray : int list t -> int array -> pos:int -> len:int -> unit
  val add_null : 'a t -> unit
end

(** The rows of one group, as seen by a user-defined aggregate. *)
module Group : sig
  type t = Engine_plan.Expr.group

  val length : t -> int

  val column : t -> 'a E.t -> 'a Slice.t
  (** The values of one of the inputs declared in {!Agg.udf}, in input order.
      The expression must be one of these inputs (the same value, or a reference
      to the same column) and its type must be known: a descriptor, or
      [col ~ty "name"].
      @raise Query_error otherwise. *)
end

(** The output row of a multi-output aggregate ({!Agg.udf_record}), for one
    group. *)
module Record : sig
  type t

  val set : t -> 'a E.t -> 'a -> unit
  (** [set r Out.col v] sets an output, given by a descriptor of the output
      declaration (or [col ~ty "name"]). Outputs not set are null; setting twice
      keeps the last value.
      @raise Query_error if it is not an output. *)

  val set_opt : t -> 'a E.t -> 'a option -> unit
  (** [None] is null. *)

  val set_int : t -> int E.t -> int -> unit
  val set_bool : t -> bool E.t -> bool -> unit
  val set_float : t -> float E.t -> float -> unit
  val set_string : t -> string E.t -> string -> unit
  val set_int_array : t -> int list E.t -> int array -> unit

  val set_int_subarray : t -> int list E.t -> int array -> int -> int -> unit
  (** Sets an [int list] output directly from an [int array], avoiding
      intermediate lists. *)

  val set_int32_subarray :
    t -> int list E.t -> Engine_buffer.int32s -> int -> int -> unit
  (** Sets an [int list] output directly from an [int32] bigarray slice. *)

  val set_float_array : t -> float list E.t -> float array -> unit
  (** Sets a [float list] output directly from a [float array], avoiding
      intermediate lists. *)

  val set_slice_as_list : t -> 'a list E.t -> 'a Slice.t -> unit
  (** Sets an ['a list] output directly from an ['a Slice.t], copying buffers in
      bulk without intermediate OCaml lists or string allocations. *)

  val copy_from : t -> 'a E.t -> 'a Slice.t -> int -> unit
  (** Copies row [k] of a slice directly into an output column without
      intermediate OCaml allocations. *)
end

(** Aggregates, for the aggregate list of {!Q.group_by}.

    Each has a default output name: ["count"] for {!count}, the name of the UDF,
    or the name of the argument column (e.g. [Agg.list Nodes.lon] is named
    ["lon"]). When that name is already taken, by a key or by the default name
    of another aggregate of the list, it is prefixed by the aggregate's name:
    [[ Agg.min v; Agg.max v ]] are named ["min_v"] and ["max_v"]. Use [as_] for
    another name, which is required when the argument is a computed expression.
    The output is a new column: it is no longer bound to the table of its
    argument, so refer to it with [col "name"].

    Nulls are skipped by {!sum}, {!xor}, {!min}, {!max} and {!list}, which
    return null when the group has no non-null value ({!list} returns an empty
    list). {!first} and {!last} return the value of the first or last row, null
    or not. Rows of a group are seen in the order of the input. *)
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

  val udf :
    string ->
    'a Type.t ->
    Exprs.t ->
    (Group.t -> 'a Builder.t -> unit) ->
    'a E.t
  (** [udf name result_type inputs f]: for each group, [f group out] reads the
      inputs of the group with {!Group.column} and adds exactly one value
      (possibly null) to [out].

      {b User functions must be domain-safe.} With [Config.set_domains n > 1],
      groups are aggregated on several domains at once (as are the rows of
      {!E.func} and {!Q.flat_map}): a function must not mutate state shared
      between calls (a counter, a cache, a buffer reused across calls), unless
      it is an [Atomic] or protected by a [Mutex], and must not depend on the
      order of calls. State built once before the query runs and only read
      afterwards (a [Hashtbl] of rules filled at module initialisation) is fine.
      Results are then the same on any number of domains. *)

  type record
  (** A multi-output aggregate: not a column type, it stands for several
      columns. *)

  val udf_record :
    string ->
    Engine_plan.Table.def ->
    Exprs.t ->
    (Group.t -> Record.t -> unit) ->
    record E.t
  (** [udf_record name outputs inputs f]: an aggregate with one output column
      per column of the declaration [outputs], computed together once per group:
      [f group r] reads the inputs as for {!udf} and sets outputs with
      {!Record.set}.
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
      In the aggregate list, it gives the output columns in declaration order,
      named like them (it takes no [as_]), and bound to the declaration:
      [Shape.lons] then refers to the output. Outputs that the query does not
      use are still set by [f] but not kept. The declaration must be complete
      when [udf_record] is called.
      @raise Query_error if the declaration has no column. *)
end

(** Window functions, for the list of {!Q.window}.

    A window function computes a value for each row from the rows of its
    partition (the rows with the same [~within] keys), taken in the window's
    [~order_by] order:
    {[
    way_nodes
    |> Q.window ~within:[ Way_nodes.way ] ~order_by:[ Way_nodes.seq ]
         [ Win.is_first; Win.lead Way_nodes.node |> as_ "next_node" ]
    ]}
    {!index}, {!is_first} and {!is_last} are named after themselves by default;
    the others need [as_]. *)
module Win : sig
  val index : int E.t
  (** Position of the row in its partition, from 0. *)

  val is_first : bool E.t
  (** The row is the first of its partition. *)

  val is_last : bool E.t

  val has_peers : bool E.t
  (** True when the row's partition has two or more rows. Order-independent: a
      window using only {!has_peers} needs no [~order_by]. *)

  val running_sum : ?exclusive:bool -> int E.t -> int E.t
  (** Sum of the values from the start of the partition up to this row, included
      (or excluded with [~exclusive:true], so the first row gets 0). Nulls count
      as 0; the result is never null. *)

  val running_count : ?exclusive:bool -> bool E.t -> int E.t
  (** Number of rows where the condition is true, from the start of the
      partition up to this row, included (or excluded with [~exclusive:true]).
      The planner knows it never decreases along the window's order: the output
      is sorted by [~within], then the count, then [~order_by] (so a [group_by]
      on [~within] and the count needs no sort). *)

  val lag : 'a E.t -> 'a E.t
  (** The value on the previous row of the partition; null on the first row. *)

  val lead : 'a E.t -> 'a E.t
  (** The value on the next row of the partition; null on the last row. *)
end

(** Columns built from off-heap buffers, without going through OCaml lists: the
    input of {!Table.of_column} for loaders that produce data in bulk.

    The buffers are shared, not copied (except by {!ints_of_int32s}), and must
    not be modified afterwards. [?validity], when given, has one byte per row, 0
    meaning null.
    @raise Invalid_argument if lengths, codes or offsets are inconsistent. *)
module Column : sig
  type 'a t = 'a Engine_core.Column.t

  val length : 'a t -> int
  val ints : ?validity:Engine_buffer.uint8s -> Engine_buffer.int64s -> int t

  val ints_of_int32s :
    ?validity:Engine_buffer.uint8s -> Engine_buffer.int32s -> int t

  val floats :
    ?validity:Engine_buffer.uint8s -> Engine_buffer.float64s -> float t

  val bools : ?validity:Engine_buffer.uint8s -> Engine_buffer.uint8s -> bool t
  (** A non-zero byte is [true]. *)

  type dictionary
  (** A table of strings, which string columns index. *)

  val dictionary : string array -> dictionary
  (** The array may contain duplicates. *)

  val packed_dictionary : string -> Engine_buffer.int32s -> dictionary
  (** A read-mostly dictionary built directly from packed UTF-8 bytes and
      increasing [n + 1] offsets, without allocating per-string OCaml values or
      hashing up front. *)

  val strings :
    ?validity:Engine_buffer.uint8s ->
    dictionary ->
    Engine_buffer.int32s ->
    string t
  (** [strings d indices]: row [i] is the string at index [indices.{i}] of the
      array [d] was made from. Columns made from the same dictionary share it.
  *)

  val lists :
    ?validity:Engine_buffer.uint8s -> Engine_buffer.int64s -> 'a t -> 'a list t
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
    [Way_nodes.way] is a column descriptor, bound to its table: it refers to
    that column wherever it flows in a query, as long as it is neither renamed
    nor computed. *)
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

  val build :
    ?chunk_rows:int ->
    ?sorted_by:Exprs.t ->
    ?unique:Exprs.t ->
    def ->
    values list ->
    t
  (** A table with one {!values} per declared column. [~sorted_by] declares the
      row order (lexicographic, nulls first) and [~unique] a key; both are
      verified, and then used by the planner.
      @raise Query_error if a column is missing or a declaration is false. *)

  val name : t -> string
  val length : t -> int
  val column_names : t -> string list

  val release : t -> unit
  (** Releases backing file mappings of a stored table (no-op for in-memory
      tables). Caller must not read from the table afterwards. *)

  val to_rows : t -> Value.t list list

  val to_string : ?max_rows:int -> t -> string
  (** Aligned text with a header line. Of a stored table, only the row groups
      holding the rows shown are read. *)

  val slice : t -> (int * int) list -> t
  (** [slice t [ (a1, b1); (a2, b2); ... ]]: the rows [\[a1, b1)], then
      [\[a2, b2)], ... of [t] (positions from 0, in the table's order). The
      slice has the declaration of [t], so the same descriptors refer to its
      columns, and keeps its order and unique keys. Scanning it reads only the
      row groups of a stored table that hold some of these rows, each once, and
      only the columns the query uses:
      {[
      Q.scan (Table.slice lines [ (256, 512) ]) |> Q.select [ Lines.osm_id ]
      ]}
      @raise Invalid_argument
        if the ranges are not increasing, disjoint and within the table. *)

  val with_int8_column :
    t ->
    name:string ->
    Engine_buffer.uint8s ->
    decode:(int -> int) ->
    ?keep:(int -> bool) ->
    unit ->
    t * int E.t
  (** Appends a virtual integer column backed by a 1-byte-per-row buffer (mapped
      via [decode]), optionally filtering rows with [keep] at chunk granularity
      so chunks without matching rows are skipped before reading from storage.
  *)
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
    | Flat_map of string
        (** A row function ({!Q.flat_map}, {!Q.unnest}), by name. *)

  val operator : t -> operator

  val scanned_columns : t -> string list option
  (** Of a scan: the columns it reads (only those used by the plan). *)

  val inputs : t -> t list

  val columns : t -> string list
  (** Output columns, qualified (["way_nodes.way"], ["rc.uses"], ...). *)

  val sorted_by : t -> string list
  (** The output is sorted by these columns. *)

  val unique : t -> string list list
  (** The output has no two rows equal on any of these keys. The empty key means
      at most one row (a {!Q.group_by} without keys). *)

  val sorted_by_positions : t -> int list

  val monotone_positions : t -> int list
  (** Columns of [sorted_by] that may be left out: the output is also sorted by
      [sorted_by] without any one of them (a window's running count). *)

  val unique_positions : t -> int list list

  val count : (operator -> bool) -> t -> int
  (** Number of operators satisfying the predicate, e.g.
      [Plan.count (( = ) Plan.Sort) p]. *)

  val to_string : t -> string
end

(** One batch of query results (see {!Q.iter_batches}). *)
module Batch : sig
  type t

  val length : t -> int

  val column : t -> 'a E.t -> 'a Slice.t
  (** The rows of the batch for a column, given by its descriptor or by
      [col ~ty "name"].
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

  val get_int_array : t -> int list E.t -> int array
  (** Reads an [int list] column directly into an [int array] without an
      intermediate list. *)

  val get_int_array_opt : t -> int list E.t -> int array option
  val list_length : t -> 'a list E.t -> int
  val int_list_min_max_opt : t -> int list E.t -> (int * int) option
  val values : t -> Value.t list
end

(** The output rows of a row function ({!Q.flat_map}), for one input row. *)
module Rows : sig
  type t

  val add : t -> (Record.t -> unit) -> unit
  (** [add out (fun r -> Record.set r Out.c v; ...)] emits one output row, its
      outputs set with {!Record.set} (outputs not set are null). *)

  val record : t -> Record.t
  (** Direct handle to the staging output record for zero-closure emission:
      populate fields with {!Record} setters and finalize with {!commit}. *)

  val commit : t -> unit
  (** Emits the row currently staged in {!record} and resets its field tags. *)
end

(** Queries. *)
module Q : sig
  type t
  (** A query. Building one checks column references and types against the
      schemas of its inputs; nothing is read until it is run by {!to_table},
      {!to_rows}, {!iter_batches} or {!iter_rows}. *)

  val scan : Table.t -> t

  val filter : bool E.t -> t -> t
  (** Keeps the rows where the condition is true.

      Directly over a scan of a stored table, the condition prunes row groups by
      their zone maps: a row group is not read when a conjunct [c op k] ([c] an
      [int] column, [k] a constant, [op] a comparison, either side) is false for
      every value between the minimum and the maximum of [c] in that group. *)

  val select : Exprs.t -> t -> t
  (** [select items q]: one output column per item. An item is a column
      reference, or any expression named with [as_]. *)

  val with_column : string -> 'a E.t -> t -> t
  (** Adds a computed column. The name must be new. *)

  val join : on:On.t -> t -> t -> t
  (** [left |> join ~on:[ l1, r1; ... ] right]: inner equi-join; the left member
      of each pair refers to the left input, the right member to the right
      input. The output has the columns of both inputs; refer to a column
      present on both sides by its descriptor (the left one wins when only one
      side is aliased) or as [col "alias.name"]. Null keys never match.

      The planner joins by merge when both inputs are sorted on the keys.
      Otherwise, with one [int] key pair and a right input known unique on its
      key (a declared key, a [group_by] on it, ...), it joins by lookup: the
      right input is indexed on its key and the left input streams through in
      its own order, which the output keeps (so
      [way_nodes |> join ~on:[ Way_nodes.node, Nodes.id ] nodes] stays in
      [(way, seq)] order); a right input too large for the memory budget is
      partitioned by key range. Semi and anti joins on one [int] key take the
      lookup too (the right input need not be unique). In the other cases, the
      inputs not sorted on the keys are sorted, then merged. [Q.explain] shows
      the choice. *)

  val left_join : on:On.t -> t -> t -> t
  (** Same, and keeps the left rows without a match, with nulls on the right. *)

  val semi_join : on:On.t -> t -> t -> t
  (** The left rows that have a match, each once, with the left columns. *)

  val anti_join : on:On.t -> t -> t -> t
  (** The left rows that have no match. *)

  val order_by : Exprs.t -> t -> t
  (** Sorts by the given columns, ascending, nulls first. The sort is stable.
      Nothing is done when the input is already in that order. *)

  val group_by : Exprs.t -> Exprs.t -> t -> t
  (** [group_by keys aggregates q]: one row per distinct value of the key
      columns, with the keys then the aggregates (see {!Agg}). Nulls in keys
      form their own group. With no keys, exactly one row, even for an empty
      input.

      Groups come out in key order, but the order of the key columns is the
      planner's choice (it reuses an existing order of the input); follow with
      {!order_by} to fix it, which costs nothing when it already holds. *)

  val distinct : t -> t
  (** Removes duplicate rows (nulls are equal to each other). The output order
      is unspecified. *)

  val window : within:Exprs.t -> order_by:Exprs.t -> Exprs.t -> t -> t
  (** [window ~within ~order_by funcs q]: the rows of [q], each with one more
      column per window function (see {!Win}), computed over its partition (the
      rows with the same [~within] keys; [~within:[]] makes the whole input one
      partition) in the order of [~order_by].

      The order must be total: the planner must know that no two rows agree on
      all the [~within] and [~order_by] columns (e.g. [Way_nodes.way],
      [Way_nodes.seq], a unique key of the base table), so that the result never
      depends on the order rows happened to arrive in. Otherwise [Query_error],
      raised here.

      The output is sorted by [~within] (the order of the keys being the
      planner's choice, as for {!group_by}), then [~order_by]. The input is
      sorted that way first, unless it already is; then the operator streams,
      holding one batch back. *)

  val limit : int -> t -> t
  (** [limit n q]: the first [n] rows of [q], in its output order. Reading stops
      once they are produced. *)

  val flat_map :
    ?ordinal:string ->
    ?at_most_one:bool ->
    string ->
    Table.def ->
    Exprs.t ->
    (Row.t -> Rows.t -> unit) ->
    t ->
    t
  (** [flat_map name outputs inputs f q]: a row function, giving zero or more
      rows per row of [q]. For each row, [f row out] reads the inputs with
      {!Row.get} (an input is a column reference, or an expression named with
      [as_]; only they can be read) and emits rows with {!Rows.add}:
      {[
      module Piece = struct
        let def = Table.define "piece"
        let lons = Table.list def Type.int "lons"
        let lats = Table.list def Type.int "lats"
      end

      Q.scan shapes
      |> Q.flat_map ~ordinal:"piece" "split" Piece.def [ Shapes.lons; Shapes.lats ]
           (fun row out ->
             List.iter
               (fun (xs, ys) -> Rows.add out (fun r -> Record.set r Piece.lons xs; Record.set r Piece.lats ys))
               (split (Row.get row Shapes.lons) (Row.get row Shapes.lats)))
      ]}
      Output: the columns of [q], repeated on each row emitted from a row, then
      one column per column of the declaration [outputs] (bound to it:
      [Piece.lons] refers to the output, while [Shapes.lons] still refers to the
      input column), then with [~ordinal:"name"] an [int] column numbering the
      rows emitted from one input row from 0. A row from which [f] emits nothing
      is left out. Columns not used above are not carried (the function still
      runs on every row).

      Rows come out in the order of [q], those from one row together and in the
      order emitted. The planner knows the order of [q] still holds (followed by
      the ordinal when no two rows of [q] agree on that order) and, with the
      ordinal, that each unique key of [q] plus the ordinal is unique (so after
      a [group_by] without keys, the ordinal alone).

      The function may run on several domains at once, on different rows (see
      {!Agg.udf}); it must not depend on the order of calls.
      @raise Query_error
        if an input is not a reference nor named, or two outputs (or the
        ordinal) have the same name, or the ordinal's name is taken by a column
        of [q]. *)

  val flat_map_batch :
    ?ordinal:string ->
    ?at_most_one:bool ->
    string ->
    Table.def ->
    Exprs.t ->
    (Batch.t -> Rows.t -> int -> unit) ->
    t ->
    t
  (** Like {!flat_map}, but receives each input {!Batch.t} once so columns can
      be resolved via {!Batch.column} per batch instead of per row. *)

  val unnest : ?ordinal:string -> Exprs.t -> t -> t
  (** [unnest [ l1; l2; ... ] q]: one row per element of the list columns [l1],
      [l2], ... of each row of [q], taken in parallel: the [k]-th output row of
      an input row holds the [k]-th element of each list (null for a list
      shorter than the longest one). The list columns are replaced by columns of
      their element type, with the same names (refer to them with
      [col ~ty "name"]); the other columns are repeated. A row whose lists are
      all empty or null gives no row. [~ordinal] adds the position [k], as for
      {!flat_map}, of which this is a special case:
      {[
      Q.scan ways |> Q.unnest ~ordinal:"seq" [ Ways.lons; Ways.lats ]
      (* one row per vertex *)
      ]} *)

  val union : t list -> t
  (** [union [ q1; q2; ... ]]: the rows of [q1], then those of [q2], ... (union
      all: no duplicate is removed). The inputs must have the same column names
      and types in the same order (use {!select} to align them). The output
      columns are new: refer to them by name ([col "name"]), or by the
      descriptors of a declaration when every input was bound to it ({!bind}).
      The planner knows no order or unique key of the result, except when a
      column is a constant in each input ([E.string "relation"]), the constants
      increasing strictly from input to input: the result is then sorted by that
      column, then by what every input is sorted by, and unique on it with a key
      unique in every input. *)

  val bind : Table.def -> t -> t
  (** [bind def q]: the same rows, with the columns of the declaration [def] in
      its order; [q] must have exactly the declared columns (by name, with the
      same types). The descriptors of [def] then refer to them, e.g. to read
      results with [Row.get r Edges.source] instead of
      [Row.get r (col ~ty:Type.int "source")]. *)

  val alias : string -> t -> t
  (** [alias "a" q]: the columns of [q] can then be referred to as
      [col "a.name"], and a descriptor that also matches a non-aliased column
      refers to that one. Needed when a table appears twice. *)

  val columns : t -> string list
  (** Output columns, qualified as in {!Plan.columns}. *)

  val plan : t -> Plan.t

  val explain : t -> string
  (** The physical plan with the properties of each operator's output. *)

  val to_table : ?batch_size:int -> ?def:Table.def -> t -> Table.t
  (** Runs the query. Output column names must be distinct. The table records
      the order and unique keys the planner knows of the output. With [~def],
      the result is the table of that declaration (see {!bind}), so its
      descriptors refer to its columns. [?batch_size] (default 4096) is for
      tests. *)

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

    A stored table is a {!Table.t} like any other: scans stream it from disk,
    one row group (65,536 rows) at a time, through memory mapping. Its declared
    order and unique keys were verified when it was written and are used by the
    planner.

    All string columns of a database share one dictionary, so equal strings of
    different tables of a database have equal integer codes: equality (filters
    on a constant, join and group_by keys) is decided on codes; only ordering
    compares bytes.

    Writing is atomic per table: a table appears complete or not at all. A
    database has one writer at a time (not enforced). *)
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
  (** [table ~def db path]: the stored table, bound to the declaration [def],
      whose descriptors can then be used in queries; [def] must declare exactly
      the stored columns, with the same types (in any order). Without [~def],
      columns are referred to by name ([col "id"]).
      @raise Storage_error
        if the table is missing or corrupted, or does not match [def]. *)

  val drop : t -> string -> unit

  val attachment : t -> string -> string -> string
  (** [attachment db table name]: the path of a file attached to a table, for
      data derived from it (e.g. a spatial index), which the caller writes and
      reads. It lives in the table's directory, so replacing or dropping the
      table removes it.
      @raise Storage_error if the table does not exist.
      @raise Invalid_argument
        if [name] is not made of letters a-z, digits, ['_'] and ['-']. *)

  val materialize :
    ?row_group_size:int -> ?unique:Exprs.t -> t -> string -> Q.t -> unit
  (** [materialize db path q] runs the query and streams its output into the
      table [path] (replacing it if it exists). The table records the order and
      unique keys the planner knows of the output, plus any extra [~unique] key
      (verified while writing). Output column names must be distinct.
      [?row_group_size] is for tests. *)

  (** Streaming writers, for loaders. *)
  module Writer : sig
    type db := t
    type t

    val create :
      ?sorted_by:Exprs.t ->
      ?unique:Exprs.t ->
      ?trusted_order:bool ->
      ?row_group_size:int ->
      db ->
      string ->
      Table.def ->
      t
    (** [create db path def] starts writing the table [path] with the columns of
        [def]. [~sorted_by] and [~unique] declare properties as in
        {!Table.build}; they are verified as rows are added. *)

    val add : t -> Table.values list -> unit
    (** Appends rows: one {!Table.values} per column of the declaration, all of
        the same length, typically {!Table.of_column}.
        @raise Storage_error
          if the rows break the declared order or keys (the writer is then
          aborted). *)

    val add_batch : t -> Batch.t -> unit
    (** Appends the rows of a query batch, taking each column of the declaration
        from the batch column of the same name. *)

    val add_batch_rows : t -> Batch.t -> int array -> unit
    (** Appends the selected logical rows (0-based indices into [b], in
        increasing order) of a query batch. *)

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

  val pre_intern : t -> Column.dictionary -> unit
  (** Lock-free parallel pre-interning of an exclusively-owned dictionary
      against the database dictionary's frozen hot-prefix snapshot. *)
end
