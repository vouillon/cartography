(** Immutable columns of values of one logical type, over off-heap buffers.

    Physical representation (private to the engine, never visible in the query API):
    - [int]: one [int64] buffer;
    - [float]: one [float64] buffer;
    - [bool]: one [uint8] buffer (0 or 1);
    - [string]: [int32] codes into a {!Dict.t};
    - [list of T]: [int64] offsets ([length + 1] of them, absolute positions in the child)
      and a child column holding all elements.

    A column may contain nulls; they are recorded by an optional validity buffer ([uint8],
    0 means null). The value stored under a null is meaningless. *)

type _ data =
  | Ints : Engine_buffer.int64s -> int data
  | Floats : Engine_buffer.float64s -> float data
  | Bools : Engine_buffer.uint8s -> bool data
  | Strings : { codes : Engine_buffer.int32s; dict : Dict.t } -> string data
  | Lists : { offsets : Engine_buffer.int64s; values : 'a t } -> 'a list data

and 'a t

type any = Any : 'a t -> any

val ty : 'a t -> 'a Type.t
val length : _ t -> int
val data : 'a t -> 'a data
val is_null : _ t -> int -> bool

val get : 'a t -> int -> 'a
(** The value at a row. Meaningless if the row is null. *)

val get_opt : 'a t -> int -> 'a option
val value : 'a t -> int -> Value.t

val sub : 'a t -> pos:int -> len:int -> 'a t
(** A view of rows [\[pos, pos + len)], sharing the buffers. *)

val cast : 'a Type.t -> any -> 'a t
(** @raise Invalid_argument if the column has another type. *)

val compare_at : 'a t -> int -> 'a t -> int -> int
(** [compare_at a i b j] compares row [i] of [a] with row [j] of [b]: nulls first, then
    {!Type.compare}. Strings are compared through their codes only when both columns share
    a dictionary. *)

val gather : 'a t -> int array -> 'a t
(** [gather c rows] has the rows of [c] at the given indices, in that order. An index of
    [-1] gives a null. Strings keep the dictionary of [c]. *)

val of_list : 'a Type.t -> 'a list -> 'a t
val of_options : 'a Type.t -> 'a option list -> 'a t

(** Growable columns. *)
module Builder : sig
  type 'col column := 'col t
  type 'a t
  type any = Any : 'a t -> any

  val create : ?dict:Dict.t -> 'a Type.t -> 'a t
  (** [?dict] is the dictionary of a string column: giving the dictionary of the source
      columns makes {!add_from} copy codes instead of strings. *)

  val ty : 'a t -> 'a Type.t
  val length : _ t -> int
  val add : 'a t -> 'a -> unit
  val add_null : _ t -> unit

  val add_from : 'a t -> 'a column -> int -> unit
  (** Appends row [i] of the column, null or not. *)

  val finish : 'a t -> 'a column
  (** The column of the values added so far. The builder must not be used afterwards. *)
end
