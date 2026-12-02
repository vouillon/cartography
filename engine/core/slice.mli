(** Read-only views of some rows of a column. *)

type 'a t
type any = Any : 'a t -> any

val of_column : 'a Column.t -> 'a t
(** All the rows of the column. *)

val of_range : 'a Column.t -> pos:int -> len:int -> 'a t
(** Rows [\[pos, pos + len)] of the column, without copying.
    @raise Invalid_argument if they are not within the column. *)

val of_batch : Batch.t -> 'a Column.t -> 'a t
(** The selected rows of a column of the batch. *)

val ty : 'a t -> 'a Type.t
val length : 'a t -> int
val is_null : 'a t -> int -> bool

val get : 'a t -> int -> 'a
(** @raise Invalid_argument if the value is null or out of bounds. *)

val get_opt : 'a t -> int -> 'a option

val to_list : 'a t -> 'a list
(** @raise Invalid_argument if a value is null. *)
