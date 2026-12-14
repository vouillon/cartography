(** Batches: the unit of work of the executor.

    A batch holds one column per field of its schema, all of the same physical
    length, and an optional selection vector. When present, the selection lists,
    in increasing order, the physical rows that are part of the batch; the other
    rows are to be ignored (a filter only computes a selection, it does not
    copy). Columns computed for a batch have a value at every selected row;
    values at unselected rows are unspecified. *)

type t = {
  length : int;  (** Physical length of every column. *)
  columns : Column.any array;
  selection : Engine_buffer.int32s option;
}

val rows : t -> int
(** Number of selected rows. *)

val row : t -> int -> int
(** [row b k] is the physical index of the [k]-th selected row. *)

val iter_rows : t -> (int -> unit) -> unit
(** Calls the function on the physical index of each selected row, in order. *)

val active : t -> bool array
(** [active b] tells, for each physical row, whether it is selected. *)

val select : t -> int list -> t option
(** [select b rows] keeps the given physical rows (in increasing order), or
    returns [None] if the list is empty. *)
