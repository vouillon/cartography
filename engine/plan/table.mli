(** Tables: a declaration (name and typed columns) and in-memory data.

    A declaration gives the column descriptors that queries use:
    {[
    module Way_nodes = struct
      let def = Table.define "way_nodes"
      let way = Table.int def "way"
      let seq = Table.int def "seq"
      let node = Table.int def "node"
    end
    ]}
    Data is attached to a declaration by {!build}, which also verifies the declared sort
    order and uniqueness. *)

type def
(** A table declaration. *)

type t
(** A table: a declaration plus data, with verified properties. The data is either in
    memory or read chunk by chunk (e.g. row groups of a stored table). *)

val define : string -> def

val column : def -> 'a Type.t -> string -> 'a Expr.t
(** [column def ty name] declares a column and returns its descriptor.
    @raise Error.Error if the name is empty, contains a dot, or is already declared. *)

val int : def -> string -> int Expr.t
val float : def -> string -> float Expr.t
val bool : def -> string -> bool Expr.t
val string : def -> string -> string Expr.t
val list : def -> 'a Type.t -> string -> 'a list Expr.t
val def_name : def -> string
val def_id : def -> Expr.table_id

(** {1 Data} *)

type values
(** The values of one column. *)

val values : 'a Expr.t -> 'a list -> values
(** [values descriptor l].
    @raise Error.Error if the expression is not a column descriptor. *)

val values_opt : 'a Expr.t -> 'a option list -> values
(** Same, with [None] for null. *)

val of_column : 'a Expr.t -> 'a Column.t -> values
(** [of_column descriptor c]. *)

val bind : what:string -> def -> values list -> Column.any array
(** The columns of the values, in declaration order.
    @raise Error.Error
      when a column is missing, given twice or not of this table, or lengths differ. *)

val key_positions : what:string -> def -> Exprs.t -> int list
(** Positions in declaration order of the given descriptors of [def].
    @raise Error.Error if one is not a descriptor of [def]. *)

val declared : def -> (string * Type.any) list
(** The declared columns, in order. *)

val build : ?sorted_by:Exprs.t -> ?unique:Exprs.t -> def -> values list -> t
(** Builds a table with exactly the declared columns. [~sorted_by] declares that rows are
    sorted by these columns, in lexicographic order (nulls first); [~unique] that no two
    rows have the same values in these columns. Both are verified.
    @raise Error.Error
      when a column is missing or given twice, lengths differ, or a declared property does
      not hold. *)

val make :
  ?sorted_by:int list -> ?unique:int list list -> name:string -> (string * Column.any) list -> t
(** A table from columns, with a new declaration (query results). The properties, given
    as positions, are not verified (the planner established them). *)

val of_columns :
  def -> Column.any array -> sorted_by:int list -> unique:int list list -> t
(** A table of the declaration [def] from columns in declaration order, with properties
    as positions, not verified (query results). *)

val chunked :
  def ->
  length:int ->
  chunks:int ->
  read:(int -> int list -> Column.any array) ->
  sorted_by:int list ->
  unique:int list list ->
  t
(** A table whose data is read on demand: [read i columns] gives chunk [i] (of
    [chunks]), one column per position of [columns] (positions in declaration order). The chunks together hold [length]
    rows. Properties are given as positions and are not verified here (the caller has done
    it, e.g. when writing the data). *)

val define_like : string -> (string * Type.any) list -> def
(** A new declaration with these columns. *)

(** {1 Accessors} *)

val name : t -> string
val id : t -> Expr.table_id
val length : t -> int
val column_names : t -> string list

val schema : t -> (string * Type.any) array
(** Column names and types. *)

val iter_chunks : ?columns:int list -> t -> (Column.any array -> unit) -> unit
(** Calls the function on the data, chunk by chunk, in row order (an in-memory table is a
    single chunk). With [~columns] (positions), only those columns are read and passed, in
    that order. *)

val sorted_by : t -> int list
(** Positions of the declared sort columns. *)

val unique : t -> int list list
(** Positions of the declared unique keys. *)

val to_rows : t -> Value.t list list

val to_string : ?max_rows:int -> t -> string
(** The table as aligned text, with a header line. Only the chunks holding the first
    [max_rows] rows are read. *)

val format : header:string list -> ?total:int -> string list list -> string
(** Aligned text for a header and rows of cells; [total], when greater than the number of
    rows, adds a line ["... (total rows)"]. *)
