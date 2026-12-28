(** Expressions, as written by the user.

    An ['a t] computes a value of type ['a] per row (or per group, for
    aggregates). Column references are resolved, and the types of untyped
    references checked, when the expression is placed in a query (see
    {!Typecheck}). *)

type table_id = { id : int; table : string }
(** Identity of a table declaration. *)

type 'a column_ref = {
  table : table_id;
  name : string;
  ty : 'a Type.t;
  index : int;
}
(** A column descriptor, bound to its table (with its 0-based declaration
    index). *)

type int_op = Add | Sub | Mul | Div | Mod
type float_op = Fadd | Fsub | Fmul | Fdiv
type cmp = Eq | Ne | Lt | Le | Gt | Ge

type record =
  | Record
      (** The (phantom) type of a multi-output aggregate: it is not a column
          type, the aggregate stands for several columns. *)

type _ t =
  | Const : 'a Type.t * 'a -> 'a t
  | Null : 'a Type.t -> 'a t
  | Column : 'a column_ref -> 'a t
  | Name : string * 'a Type.t option -> 'a t
      (** [col "name"] or [col "alias.name"], optionally typed. *)
  | As : string * 'a t -> 'a t
  | Int_op : int_op * int t * int t -> int t
  | Float_op : float_op * float t * float t -> float t
  | Compare : cmp * 'a t * 'a t -> bool t
  | And : bool t * bool t -> bool t
  | Or : bool t * bool t -> bool t
  | Not : bool t -> bool t
  | Is_null : 'a t -> bool t
  | Coalesce : 'a t * 'a t -> 'a t
  | If : bool t * 'a t * 'a t -> 'a t
  | Float_of_int : int t -> float t
  | Int_of_bool : bool t -> int t
  | List_length : 'a list t -> int t
  | List_min : 'a list t -> 'a t
  | List_max : 'a list t -> 'a t
  | List_append : 'a list t * 'a t -> 'a list t
  | Func : {
      name : string;
      ret : 'r Type.t;
      args : ('f, 'r) args;
      f : 'f;
    }
      -> 'r t
      (** A user function of any number of arguments: [f] has type
          ['a1 -> ... -> 'an -> 'r]. *)
  | Agg : 'a agg -> 'a t
  | Win : 'a win -> 'a t

(** The arguments of a user function, with their types. *)
and (_, _) args =
  | Nil : ('r, 'r) args
  | Arg : 'a Type.t * 'a t * ('f, 'r) args -> ('a -> 'f, 'r) args

and _ agg =
  | Count : int agg
  | Sum : int t -> int agg
  | Xor : int t -> int agg
  | Sum_float : float t -> float agg
  | Min : 'a t -> 'a agg
  | Max : 'a t -> 'a agg
  | First : 'a t -> 'a agg
  | Last : 'a t -> 'a agg
  | List : 'a t -> 'a list agg
  | Udf : {
      name : string;
      ret : 'a Type.t;
      inputs : any list;
      f : group -> 'a Column.Builder.t -> unit;
    }
      -> 'a agg
  | Udf_record : record_udf -> record agg
      (** Several output columns, computed together once per group. *)

and record_udf = {
  r_name : string;
  origin : table_id;  (** The declaration of the outputs. *)
  outputs : (string * Type.any) list;
  r_inputs : any list;
  r_f : group -> record_out -> unit;
}

and record_out = {
  out_name : string;
  out_origin : table_id;
  fields : (string * Type.any) array;
  tags : int array;
  int_vals : int array;
  float_vals : float array;
  str_vals : string array;
  arr_vals : int array array;
  ba32_vals : Engine_buffer.int32s array;
  arr_pos : int array;
  arr_len : int array;
  slice_cols : Column.any array;
  slice_rows : int array;
  slots : slot array;
}
(** The output row of a multi-output aggregate or flat_map, for one group/row.
    Primitives are staged in unboxed/immediate arrays to avoid per-field
    allocations and write barriers. *)

and slot =
  | Unset
  | Set : 'a Type.t * 'a -> slot
  | Set_float_array : float array -> slot
  | Set_slice_list : Slice.any -> slot

(** Window functions: computed for each row from the rows of its partition, in
    the window's order (see [Q.window]). *)
and _ win =
  | Index : int win
  | Is_first : bool win
  | Is_last : bool win
  | Has_peers : bool win
  | Running_sum : { exclusive : bool; x : int t } -> int win
  | Running_count : { exclusive : bool; cond : bool t } -> int win
  | Lag : 'a t -> 'a win
  | Lead : 'a t -> 'a win

and any = Any : 'a t -> any

and group = { mutable length : int; exprs : any array; get : int -> Slice.any }
(** What a user-defined aggregate sees: the rows of one group, with slices
    constructed lazily on demand by input index. *)

val static_type : 'a t -> 'a Type.t option
(** The type of an expression when it is known without a schema, that is unless
    it depends on an untyped [col "name"]. *)

val same_ref : 'a t -> 'b t -> bool
(** Physical equality, or two references to the same column (same descriptor, or
    same [col] name). *)

val describe : 'a t -> string
(** A short description for error messages. *)

val default_name : 'a t -> string option
(** The output name of an expression in a select list, an aggregate list or a
    window list: the [as_] name, the column name of a reference, ["count"], the
    name of a UDF, the column name of the argument of a built-in aggregate on a
    column, or ["index"], ["is_first"], ["is_last"]. [None] for other computed
    expressions. *)

val agg_prefixed_name : 'a t -> string option
(** For a built-in aggregate on a column without [as_]: its name prefixed by the
    aggregate's ([min_v] for [Agg.min v]), used when the default name is taken.
*)

val cmp_name : cmp -> string
(** ["="], ["<>"], ... *)

val record_out : record_udf -> record_out
(** A fresh output row, every field unset (null). *)

val reset_record_out : record_out -> unit
(** Resets every field tag of an output row to unset (null), for reuse across
    rows/groups. *)

val clear_record_out_refs : record_out -> unit
(** Drops heap references held in staging arrays after a batch flushes. *)

val record_set_some : record_out -> 'a t -> 'a -> unit
(** Like {!record_set} with [Some v], avoiding an option allocation. *)

val record_set_int : record_out -> int t -> int -> unit
val record_set_bool : record_out -> bool t -> bool -> unit
val record_set_float : record_out -> float t -> float -> unit
val record_set_string : record_out -> string t -> string -> unit

val record_set : record_out -> 'a t -> 'a option -> unit
(** Sets a field, given by a descriptor of the output declaration or by
    [col ~ty "name"]; [None] makes it null.
    @raise Error.Error if it is not an output or its type differs. *)

val record_set_int_array : record_out -> int list t -> int array -> unit

val record_set_int_subarray :
  record_out -> int list t -> int array -> int -> int -> unit
(** Sets an [int list] field directly from an [int array], avoiding intermediate
    lists. *)

val record_set_int32_subarray :
  record_out -> int list t -> Engine_buffer.int32s -> int -> int -> unit
(** Sets an [int list] field directly from an [int32] bigarray slice. *)

val record_set_float_array : record_out -> float list t -> float array -> unit
(** Sets a [float list] field directly from a [float array], avoiding
    intermediate lists. *)

val record_set_slice_as_list : record_out -> 'a list t -> 'a Slice.t -> unit
(** Sets an ['a list] field directly from an ['a Slice.t], copying buffers in
    bulk without intermediate OCaml lists or string allocations. *)

val record_set_from_slice : record_out -> 'a t -> 'a Slice.t -> int -> unit
(** Copies row [k] of a slice directly into an output column without
    intermediate OCaml allocations. *)

val set_slot_int : record_out -> int -> int -> unit
val set_slot_float : record_out -> int -> float -> unit
val set_slot_bool : record_out -> int -> bool -> unit
val set_slot_string : record_out -> int -> string -> unit
val set_slot_from_column : record_out -> int -> 'a Column.t -> int -> unit

val make_slot_writer :
  clear_tag:bool -> record_out -> int -> 'a Column.Builder.t -> unit -> unit
(** Builds a specialized writer that appends field [k] of [record_out] into
    [builder] without per-row type dispatch. If [clear_tag] is true, resets
    [tags.(k)] to 0. *)

val copy_slot_to_builder : record_out -> int -> 'a Column.Builder.t -> unit
(** Appends field [k] of [record_out] into [builder]. *)
