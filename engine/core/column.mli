(** Immutable columns of values of one logical type, over off-heap buffers.

    Physical representation (private to the engine, never visible in the query
    API):
    - [int]: one [int64] buffer;
    - [float]: one [float64] buffer;
    - [bool]: one [uint8] buffer (0 or 1);
    - [string]: [int32] codes into a {!Dict.t};
    - [list of T]: [int64] offsets ([length + 1] of them, absolute positions in
      the child) and a child column holding all elements.

    A column may contain nulls; they are recorded by an optional validity buffer
    ([uint8], 0 means null). The value stored under a null is meaningless. *)

type _ data =
  | Ints : Engine_buffer.int64s -> int data
  | Ints32 : Engine_buffer.int32s -> int data
  | Floats : Engine_buffer.float64s -> float data
  | Bools : Engine_buffer.uint8s -> bool data
  | Strings : { codes : Engine_buffer.int32s; dict : Dict.t } -> string data
  | Lists : { offsets : Engine_buffer.int64s; values : 'a t } -> 'a list data

and 'a t

type any = Any : 'a t -> any

val ty : 'a t -> 'a Type.t
val length : _ t -> int
val data : 'a t -> 'a data
val validity : _ t -> Engine_buffer.uint8s option
val is_null : _ t -> int -> bool

val bytes : _ t -> int
(** Size of the column's buffers (a view counts the rows it shows; dictionaries
    are not counted): for memory accounting. *)

val get : 'a t -> int -> 'a
(** The value at a row. Meaningless if the row is null. *)

val getter : 'a t -> int -> 'a
(** Specialised row reader for repeated calls over the same column. Meaningless
    if the row is null; caller guarantees [0 <= i < length c]. *)

val get_int_array : int list t -> int -> int array
(** Reads an [int list] row directly into an [int array] without an intermediate
    list. Meaningless if the row is null. *)

val list_length : 'a list t -> int -> int
(** O(1) element count of a list row. Meaningless if the row is null. *)

val int_list_min_max_opt : int list t -> int -> (int * int) option
(** Scans an [int list] row directly over its off-heap buffer for [(min, max)],
    returning [None] if the row is null or empty. Zero heap allocation. *)

val get_opt : 'a t -> int -> 'a option
val value : 'a t -> int -> Value.t

val sub : 'a t -> pos:int -> len:int -> 'a t
(** A view of rows [\[pos, pos + len)], sharing the buffers. *)

val cast : 'a Type.t -> any -> 'a t
(** @raise Invalid_argument if the column has another type. *)

val dict : _ t -> Dict.t option
(** The dictionary of a string column, or of the strings inside a list column.
*)

val compare_at : 'a t -> int -> 'a t -> int -> int
(** [compare_at a i b j] compares row [i] of [a] with row [j] of [b]: nulls
    first, then {!Type.compare}. Strings of the same dictionary with the same
    code are equal without looking at the strings. *)

val gather : 'a t -> int array -> 'a t
(** [gather c rows] has the rows of [c] at the given indices, in that order. An
    index of [-1] gives a null. Strings keep the dictionary of [c].
    @raise Invalid_argument if an index is out of [\[-1, length c)]. *)

val validate_gather_rows : length:int -> int array -> bool
(** Validates that every index in [rows] is in [\[-1, length)], returning [true]
    iff at least one index is [-1].
    @raise Invalid_argument if any index is out of bounds. *)

val gather_unchecked : missing:bool -> ?len:int -> 'a t -> int array -> 'a t
(** Like {!gather}, skipping bounds validation and [-1] scanning. Caller
    guarantees every index in [rows.(0 .. len - 1)] is in [0 .. length c - 1]
    (or [-1] only when [missing = true]). [len] defaults to [Array.length rows].
*)

val chunk_gatherer : 'a t array -> int array -> int array -> 'a t
(** [chunk_gatherer chunks] is [gather_chunks chunks], with what depends only on
    the chunks computed once (for many calls over the same chunks). *)

val chunk_gatherer_unchecked :
  'a t array -> nulls:bool -> ?len:int -> int array -> int array -> 'a t
(** Like {!chunk_gatherer}, skipping per-column bounds validation and null
    scanning. Caller guarantees [len <= Array.length ids] and
    [len <= Array.length offsets], every [ids.(k)] is [-1] (only when
    [nulls = true]) or in [0 .. Array.length chunks - 1], and for non-null
    entries [offsets.(k)] is in [0 .. length chunks.(ids.(k)) - 1]. [len]
    defaults to [Array.length ids]. *)

val gather_chunks : 'a t array -> int array -> int array -> 'a t
(** [gather_chunks chunks ids offsets]: row [k] is row [offsets.(k)] of
    [chunks.(ids.(k))], or null when [ids.(k) = -1]. The chunks must not be
    empty.
    @raise Invalid_argument if an index is out of bounds. *)

val comparator : 'a t -> 'a t -> int -> int -> int
(** [comparator a b] is [compare_at a _ b _], specialised once to the
    representation of the columns: apply it to the columns, then call the result
    per row. *)

val equality : 'a t -> 'a t -> int -> int -> bool
(** [equality a b i j] is [compare_at a i b j = 0] (nulls equal to each other),
    with string codes of a shared dictionary compared as integers. *)

val can_defer_intern : Dict.t -> 'a t -> bool
(** Whether foreign strings in this column can be pre-interned via
    {!intern_dict} so code remapping can run lock-free in parallel workers. *)

val intern_dict : Dict.t -> 'a t -> pos:int -> len:int -> unit
(** Interns strings referenced in [\[pos, pos + len)] into the destination
    dictionary in exact first-seen order without copying or rewriting the column
    buffers. *)

val with_dict : Dict.t -> 'a t -> 'a t
(** The same values, with every string (including inside lists) coded in the
    given dictionary, adding strings to it as needed. Returns the column itself
    when it already uses that dictionary. *)

val try_destroy : 'a t -> unit
(** Immediately frees uniquely-owned, non-proxied off-heap buffers backing the
    column (leaving shared dictionaries untouched). Caller must guarantee no
    other live reference reads from the column afterwards. *)

val of_list : 'a Type.t -> 'a list -> 'a t
val of_options : 'a Type.t -> 'a option list -> 'a t

(** {1 Columns over existing buffers}

    The buffers are shared, not copied. [validity], when given, has one byte per
    row, 0 meaning null.
    @raise Invalid_argument
      if lengths, string codes or list offsets are inconsistent. *)

val of_ints : ?validity:Engine_buffer.uint8s -> Engine_buffer.int64s -> int t
val of_ints32 : ?validity:Engine_buffer.uint8s -> Engine_buffer.int32s -> int t

val to_int64s : int t -> Engine_buffer.int64s
(** Returns the underlying [int64] buffer directly, or widens an [Ints32]
    column. *)

val of_floats :
  ?validity:Engine_buffer.uint8s -> Engine_buffer.float64s -> float t

val of_bools : ?validity:Engine_buffer.uint8s -> Engine_buffer.uint8s -> bool t
(** Any non-zero byte is [true]. *)

val of_codes :
  ?validity:Engine_buffer.uint8s -> Dict.t -> Engine_buffer.int32s -> string t
(** Codes under nulls are not checked. *)

val of_codes_unchecked :
  ?validity:Engine_buffer.uint8s -> Dict.t -> Engine_buffer.int32s -> string t
(** Like {!of_codes}, skipping code range validation (caller must have
    validated). *)

val of_offsets :
  ?validity:Engine_buffer.uint8s -> Engine_buffer.int64s -> 'a t -> 'a list t
(** [of_offsets offsets values]: row [i] holds elements [offsets.{i}] to
    [offsets.{i+1} - 1] of [values], which must have no nulls. *)

val of_offsets_unchecked :
  ?validity:Engine_buffer.uint8s -> Engine_buffer.int64s -> 'a t -> 'a list t
(** Like {!of_offsets}, skipping offset monotonicity/bounds validation. *)

(** Growable columns. *)
module Builder : sig
  type 'col column := 'col t
  type any_column := any
  type 'a t
  type any = Any : 'a t -> any

  val create : ?capacity:int -> ?dict:Dict.t -> 'a Type.t -> 'a t
  (** [?capacity] is the number of rows expected (the builder grows as needed
      beyond). [?dict] is the dictionary of the strings of the column (also
      inside lists): giving the dictionary of the source columns makes
      {!add_from} and {!append} copy codes instead of strings. *)

  val ty : 'a t -> 'a Type.t
  val length : _ t -> int
  val add : 'a t -> 'a -> unit
  val add_int : int t -> int -> unit
  val add_float : float t -> float -> unit
  val add_bool : bool t -> bool -> unit
  val add_string : string t -> string -> unit
  val add_int_array : int list t -> int array -> unit
  val add_int_subarray : int list t -> int array -> pos:int -> len:int -> unit

  val add_int32_subarray :
    int list t -> Engine_buffer.int32s -> pos:int -> len:int -> unit

  val add_float_array : float list t -> float array -> unit

  type 'a slice_cache
  type any_slice_cache = Any_slice_cache : 'a slice_cache -> any_slice_cache

  val make_slice_cache : unit -> 'a slice_cache
  val clear_slice_cache : any_slice_cache -> unit

  val commit_ints :
    int t array ->
    int array ->
    int array ->
    int array ->
    int ->
    int slice_cache array ->
    any_column array ->
    int array ->
    unit

  val commit_bools :
    bool t array ->
    int array ->
    int array ->
    int array ->
    int ->
    bool slice_cache array ->
    any_column array ->
    int array ->
    unit

  val commit_floats :
    float t array ->
    int array ->
    int array ->
    float array ->
    int ->
    float slice_cache array ->
    any_column array ->
    int array ->
    unit

  val commit_strings :
    string t array ->
    int array ->
    int array ->
    string array ->
    int ->
    string slice_cache array ->
    any_column array ->
    int array ->
    unit

  val commit_int_lists :
    int list t array ->
    int array ->
    int array ->
    int array array ->
    Engine_buffer.int32s array ->
    int array ->
    int array ->
    (unit -> unit) array ->
    int ->
    int list slice_cache array ->
    any_column array ->
    int array ->
    unit

  val add_list_from_column :
    'a list t -> 'a column -> pos:int -> len:int -> unit
  (** Appends rows [\[pos, pos + len)] of a column as one list row, copying
      buffers in bulk. *)

  val add_list_from_rows : 'a list t -> 'a column -> int array -> int -> unit
  (** Appends the given physical row indices of a column as one list row. *)

  val add_null : _ t -> unit

  val add_from : 'a t -> 'a column -> int -> unit
  (** Appends row [i] of the column, null or not. *)

  val append : 'a t -> 'a column -> pos:int -> len:int -> unit
  (** Appends rows [\[pos, pos + len)] of the column, copying buffers in bulk.
  *)

  val append_rows : 'a t -> 'a column -> int array -> int -> unit
  (** [append_rows b c rows len]: appends rows [rows.(0) .. rows.(len - 1)] of
      [c] directly into [b] without allocating an intermediate gathered column.
  *)

  val finish : 'a t -> 'a column
  (** The column of the values added so far. The builder must not be used
      afterwards. *)
end
