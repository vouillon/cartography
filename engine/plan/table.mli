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
(** A table: a declaration plus data, with verified properties. *)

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

(** {1 Data} *)

type values
(** The values of one column. *)

val values : 'a Expr.t -> 'a list -> values
(** [values descriptor l].
    @raise Error.Error if the expression is not a column descriptor. *)

val values_opt : 'a Expr.t -> 'a option list -> values
(** Same, with [None] for null. *)

val build : ?sorted_by:Exprs.t -> ?unique:Exprs.t -> def -> values list -> t
(** Builds a table with exactly the declared columns. [~sorted_by] declares that rows are
    sorted by these columns, in lexicographic order (nulls first); [~unique] that no two
    rows have the same values in these columns. Both are verified.
    @raise Error.Error
      when a column is missing or given twice, lengths differ, or a declared property does
      not hold. *)

val make : name:string -> (string * Column.any) list -> t
(** A table from columns, with a new declaration and no declared properties (query
    results). *)

(** {1 Accessors} *)

val name : t -> string
val id : t -> Expr.table_id
val length : t -> int
val column_names : t -> string list
val columns : t -> (string * Column.any) array

val sorted_by : t -> int list
(** Positions of the declared sort columns. *)

val unique : t -> int list list
(** Positions of the declared unique keys. *)

val to_rows : t -> Value.t list list

val to_string : ?max_rows:int -> t -> string
(** The table as aligned text, with a header line. *)
