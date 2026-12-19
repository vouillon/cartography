(** A stored table: a directory holding a {!Manifest} and one {!Column_file} per
    column.

    Rows are split into row groups of [row_group_size] rows (the last one may be
    shorter); each column file holds one page per row group. String columns hold
    codes of the dictionary given when writing and reading (the database
    dictionary). *)

val default_row_group_size : int
(** 65,536. *)

(** {1 Writing} *)

type writer

val create :
  trusted_order:bool ->
  trusted_unique:int list list ->
  dir:string ->
  name:string ->
  dict:Dict.t ->
  columns:(string * Type.any) list ->
  sorted_by:int list ->
  unique:int list list ->
  row_group_size:int ->
  writer
(** Starts writing a table into [dir] (an existing, empty directory). [name] is
    for error messages. Strings are recoded into [dict] as they are added. The
    order and the [unique] keys are verified as rows are added; [trusted_unique]
    keys (known from the query that produces the rows) are recorded without
    verification. *)

val set_budget :
  writer ->
  available:(unit -> int) ->
  reserve:(int -> unit) ->
  release:(int -> unit) ->
  unit
(** Hooks memory-budget accounting and backpressure into an open writer. Must be
    called before any {!add}. *)

val add : writer -> Column.any array -> unit
(** Appends rows: one column per declared column, of the declared types and of
    the same length. The declared order and keys are verified (see
    {!Order_check}).
    @raise Storage_error.Error
      if they do not hold or a column has the wrong type. *)

val rows : writer -> int

val finish : writer -> Manifest.t
(** Writes the last row group, the column files' directories and the manifest.
    The manifest's [dictionary] is the current size of [dict]: the caller must
    make those strings durable. *)

val abort : writer -> unit
(** Closes the files, leaving the directory to be removed by the caller. *)

(** {1 Reading} *)

type t

val open_ : dir:string -> dict:Dict.t -> t
(** Reads the manifest and maps the column files.
    @raise Storage_error.Error
      if they are missing, inconsistent or corrupted, or if the table refers to
      strings not in [dict]. *)

val manifest : t -> Manifest.t

val read : t -> int -> Column.any array
(** Decodes row group [i], all columns. *)

val read_column : t -> int -> int -> Column.any
(** [read_column t i j] decodes column [j] of row group [i]. *)

val advise_column : t -> int -> int -> unit
(** [advise_column t i j] initiates asynchronous readahead ([MADV_WILLNEED]) for
    column [j] of row group [i]. *)

val zone : t -> int -> int -> (int64 * int64) option
(** [zone t i j]: the zone map of column [j] in row group [i] (see
    {!Page.zone}). *)

val column_bytes : string -> Manifest.t -> int list
(** Size on disk of each column file of the table in this directory. *)

val release : t -> unit
(** Immediately releases and unmaps all column files backing [t]. Caller must
    not read from [t] afterwards. *)
