(** Databases: directories of stored tables sharing one string dictionary.

    Layout of a database directory:
    - [osm-ng.db]: marker and format version;
    - [_strings/]: the database dictionary ({!Engine_storage.Dict_file});
    - one directory per table, named by the table's path ("base/nodes" is
      [base/nodes/]), holding a manifest and column files
      ({!Engine_storage.Table_file});
    - [.tmp/]: tables being written.

    Every string column of every table holds codes of the database dictionary,
    so comparing strings for equality across tables of a database compares
    codes.

    A table is written into [.tmp/] and renamed into place once complete (after
    the new strings of the dictionary are on disk), so readers never see a
    partial table. A database has a single writer at a time; nothing enforces
    it. *)

type t

val create : string -> t
(** Opens the database in this directory, creating it (and its parents) if
    needed.
    @raise Storage_error.Error
      if the directory exists, is not empty and is not a database. *)

val open_ : string -> t
(** @raise Storage_error.Error if the directory is not a database. *)

val path : t -> string
val dict : t -> Dict.t

val tables : t -> string list
(** Paths of the tables, sorted. *)

val mem : t -> string -> bool

val table : ?def:Table.def -> t -> string -> Table.t
(** A stored table, read row group by row group when scanned. With [~def], the
    table is bound to that declaration (its descriptors refer to the table's
    columns), which must declare the same columns with the same types; otherwise
    a declaration is made from the manifest, named after the last component of
    the path.
    @raise Storage_error.Error
      if the table is missing, corrupted or does not match [def]. *)

val attachment : t -> string -> string -> string
(** [attachment db table name]: the path of a file attached to a table, for data
    derived from it (e.g. a spatial index). It lives in the table's directory,
    so replacing or dropping the table removes it. The file itself is the
    caller's: it may not exist.
    @raise Storage_error if the table does not exist.
    @raise Invalid_argument
      if [name] is not made of letters a-z, digits, '_' and '-'. *)

val drop : t -> string -> unit

(** Streaming table writers. *)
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
  (** [create db path def] starts writing a table with the columns of [def]. *)

  val create_columns :
    ?row_group_size:int ->
    ?trusted_order:bool ->
    ?trusted_unique:int list list ->
    sorted_by:int list ->
    unique:int list list ->
    db ->
    string ->
    (string * Type.any) list ->
    t
  (** The same, by column positions. [~trusted_unique]: keys recorded without
      verification (known from the query producing the rows). *)

  val add : t -> Table.values list -> unit
  (** One value list per declared column, all of the same length. *)

  val add_columns : t -> Column.any array -> unit
  (** Columns in declaration order. *)

  val rows : t -> int

  val commit : t -> unit
  (** Completes the table and moves it into place, replacing any table of that
      path. *)

  val abort : t -> unit
  (** Removes what was written. *)
end

val materialize :
  ?row_group_size:int -> ?unique:Exprs.t -> t -> string -> Logical.t -> unit
(** Runs the query, streaming its output into a new table, which records the
    sort order and unique keys the planner knows of the output (verified while
    writing), plus any extra [~unique] key declared by the caller (always
    verified while writing). *)

type column_info = { name : string; ty : string; bytes : int }

type info = {
  rows : int;
  row_groups : int;
  row_group_size : int;
  columns : column_info list;
  sorted_by : string list;
  unique : string list list;
  bytes : int;  (** All files of the table. *)
}

val info : t -> string -> info

val dictionary_info : t -> int * int
(** Number of strings and bytes on disk of the dictionary. *)
