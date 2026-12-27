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

val get_int_array : int list t -> int -> int array
(** Reads an [int list] row directly into an [int array] without an intermediate
    list.
    @raise Invalid_argument if the value is null or out of bounds. *)

val get_int_array_opt : int list t -> int -> int array option

val list_length : 'a list t -> int -> int
(** O(1) element count of a list row.
    @raise Invalid_argument if the value is null or out of bounds. *)

val int_list_min_max_opt : int list t -> int -> (int * int) option
(** Scans an [int list] row directly for [(min, max)]; [None] if null or empty.
*)

val to_list : 'a t -> 'a list
(** @raise Invalid_argument if a value is null. *)

val append_as_list : 'a list Column.Builder.t -> 'a t -> unit
(** Appends all elements of the slice as a single list row into the builder,
    copying buffers in bulk without intermediate OCaml lists. *)

val column_and_row : 'a t -> int -> 'a Column.t * int
(** Underlying column and physical row index for row [k].
    @raise Invalid_argument if [k] is out of bounds. *)

val column : 'a t -> 'a Column.t
(** Underlying column of the slice. *)

val physical : 'a t -> int -> int
(** Physical row index in {!column} for logical row [k].
    @raise Invalid_argument if [k] is out of bounds. *)

(** Direct read-only view over an [int] slice, avoiding polymorphic dispatch. *)
module Int : sig
  type view

  val of_slice : int t -> view
  val is_null : view -> int -> bool
  val get : view -> int -> int
end

(** Direct read-only view over a [bool] slice, avoiding polymorphic dispatch. *)
module Bool : sig
  type view

  val of_slice : bool t -> view
  val is_null : view -> int -> bool
  val get : view -> int -> bool
end

(** Direct read-only view over a [float] slice, avoiding polymorphic dispatch.
*)
module Float : sig
  type view

  val of_slice : float t -> view
  val is_null : view -> int -> bool
  val get : view -> int -> float
end

(** Direct read-only view over the dictionary codes of a [string] slice. *)
module String_codes : sig
  type codes
  type dict_key

  val of_slice : string t -> codes
  val same_dict : codes -> codes -> bool
  val dict_key : codes -> dict_key
  val same_dict_key : dict_key -> codes -> bool
  val dict_size : codes -> int
  val find_code : codes -> string -> int
  val get_string : codes -> int -> string
  val code : codes -> int -> int
end

(** Direct read-only view over an [int list] slice, for zero-allocation element
    access. *)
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

(** Direct read-only view over the dictionary codes of a [string list] slice,
    for zero-allocation scanning and dictionary-code matching. *)
module String_list_codes : sig
  type codes
  type dict_key

  val of_slice : string list t -> codes
  val same_dict : codes -> codes -> bool
  val dict_key : codes -> dict_key
  val same_dict_key : dict_key -> codes -> bool
  val dict_size : codes -> int

  val find_code : codes -> string -> int
  (** Dictionary code of the string, or [-1] if absent. *)

  val get_string : codes -> int -> string
  val row_start : codes -> int -> int
  val row_end : codes -> int -> int
  val code : codes -> int -> int
end
