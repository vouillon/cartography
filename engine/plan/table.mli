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
    Data is attached to a declaration by {!build}, which also verifies the
    declared sort order and uniqueness. *)

type def
(** A table declaration. *)

type t
(** A table: a declaration plus data, with verified properties. The data is
    either in memory or read chunk by chunk (e.g. row groups of a stored table).
*)

val define : string -> def

val column : def -> 'a Type.t -> string -> 'a Expr.t
(** [column def ty name] declares a column and returns its descriptor.
    @raise Error.Error
      if the name is empty, contains a dot, or is already declared. *)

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
      when a column is missing, given twice or not of this table, or lengths
      differ. *)

val key_positions : what:string -> def -> Exprs.t -> int list
(** Positions in declaration order of the given descriptors of [def].
    @raise Error.Error if one is not a descriptor of [def]. *)

val declared : def -> (string * Type.any) list
(** The declared columns, in order. *)

val build :
  ?chunk_rows:int ->
  ?sorted_by:Exprs.t ->
  ?unique:Exprs.t ->
  def ->
  values list ->
  t
(** Builds a table with exactly the declared columns. [~sorted_by] declares that
    rows are sorted by these columns, in lexicographic order (nulls first);
    [~unique] that no two rows have the same values in these columns. Both are
    verified.
    @raise Error.Error
      when a column is missing or given twice, lengths differ, or a declared
      property does not hold. *)

val make :
  ?sorted_by:int list ->
  ?unique:int list list ->
  name:string ->
  (string * Column.any) list ->
  t
(** A table from columns, with a new declaration (query results). The
    properties, given as positions, are not verified (the planner established
    them). *)

val of_columns :
  def -> Column.any array -> sorted_by:int list -> unique:int list list -> t
(** A table of the declaration [def] from columns in declaration order, with
    properties as positions, not verified (query results). *)

(** What is known of the values of a column in a chunk, to skip chunks (zone
    maps). *)
type zone =
  | Unknown  (** No information. *)
  | No_value
      (** Every value of the column in the chunk is null (or there is no row).
      *)
  | Range of int64 * int64
      (** Minimum and maximum of the non-null values, of an [int] column. *)

val chunked :
  def ->
  length:int ->
  chunk_rows:int ->
  read:(int -> int list -> Column.any array) ->
  ?zone:(int -> int -> zone) ->
  ?advise:(int -> int list -> unit) ->
  ?dict:Dict.t ->
  ?scratch:string ->
  ?release:(unit -> unit) ->
  sorted_by:int list ->
  unique:int list list ->
  unit ->
  t
(** A table whose data is read on demand, in chunks of [chunk_rows] rows (the
    last may be shorter): [read i columns] gives chunk [i], one column per
    position of [columns] (positions in declaration order), and [zone i j] what
    is known of column [j] in chunk [i] (default {!Unknown}). Properties are
    given as positions and are not verified here (the caller has done it, e.g.
    when writing the data). *)

val define_like : string -> (string * Type.any) list -> def
(** A new declaration with these columns. *)

(** {1 Accessors} *)

val name : t -> string
val id : t -> Expr.table_id
val length : t -> int
val column_names : t -> string list

val schema : t -> (string * Type.any) array
(** Column names and types. *)

val iter_chunks :
  ?columns:int list ->
  ?keep:(int -> bool) ->
  t ->
  (Column.any array -> unit) ->
  unit
(** Calls the function on the data, chunk by chunk, in row order (an in-memory
    table is a single chunk). With [~columns] (positions), only those columns
    are read and passed, in that order. With [~keep], only the chunks [i] such
    that [keep i] are read. *)

val read_chunk : ?columns:int list -> t -> int -> Column.any array
(** [read_chunk t i]: chunk [i] (all columns, or those at the positions
    [columns]). *)

val advise_chunk : ?columns:int list -> t -> int -> unit
(** [advise_chunk t i]: advises the OS to prefetch chunk [i] (no-op for
    in-memory tables). *)

val chunk_count : t -> int

val chunk_start : t -> int -> int
(** The first row of a chunk ([chunk_start t (chunk_count t)] is the length). *)

val zone : t -> chunk:int -> column:int -> zone
(** {!Unknown} for in-memory tables. *)

val dict : t -> Dict.t option
(** Shared dictionary backing string columns of a stored table (for string-code
    zone-map pruning), if any. *)

val release : t -> unit
(** Releases any backing file mappings held by a stored table. Idempotent and a
    no-op for in-memory tables. Caller must not read the table afterwards. *)

val slice : t -> (int * int) list -> t
(** [slice t [ (a1, b1); (a2, b2); ... ]]: the rows [\[a1, b1)], then
    [\[a2, b2)], ... of [t]: the same declaration (its descriptors refer to the
    slice's columns), order and unique keys (a subsequence keeps them). Reading
    the slice reads only the chunks of [t] holding some of these rows, each once
    (one chunk of the slice per chunk of [t] touched), and keeps their zones
    (still true of a subset).
    @raise Invalid_argument
      if the ranges are not increasing, disjoint and within the table (empty
      ranges are allowed). *)

val with_int8_column :
  t ->
  name:string ->
  Engine_buffer.uint8s ->
  decode:(int -> int) ->
  ?keep:(int -> bool) ->
  unit ->
  t * int Expr.t
(** Appends a virtual integer column backed by [vals] (one byte per row of [t],
    mapped via [decode]), optionally filtering rows with [keep] at chunk
    granularity so chunks without matching rows are never read from storage. *)

val sorted_by : t -> int list
(** Positions of the declared sort columns. *)

val scratch : t -> string option
(** Where queries reading this table may write temporary files ([?scratch] of
    {!chunked}: the [.tmp/] directory of the table's database). *)

val unique : t -> int list list
(** Positions of the declared unique keys. *)

val to_rows : t -> Value.t list list

val to_string : ?max_rows:int -> t -> string
(** The table as aligned text, with a header line. Only the chunks holding the
    first [max_rows] rows are read. *)

val format : header:string list -> ?total:int -> string list list -> string
(** Aligned text for a header and rows of cells; [total], when greater than the
    number of rows, adds a line ["... (total rows)"]. *)
