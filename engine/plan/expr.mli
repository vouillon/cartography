(** Expressions, as written by the user.

    An ['a t] computes a value of type ['a] per row (or per group, for aggregates). Column
    references are resolved, and the types of untyped references checked, when the
    expression is placed in a query (see {!Typecheck}). *)

type table_id = { id : int; table : string }
(** Identity of a table declaration. *)

type 'a column_ref = { table : table_id; name : string; ty : 'a Type.t; index : int }
(** A column descriptor, bound to its table (with its 0-based declaration index). *)

type int_op = Add | Sub | Mul | Div | Mod
type float_op = Fadd | Fsub | Fmul | Fdiv
type cmp = Eq | Ne | Lt | Le | Gt | Ge

type record = Record
(** The (phantom) type of a multi-output aggregate: it is not a column type, the aggregate
    stands for several columns. *)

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
  | Func : { name : string; ret : 'r Type.t; args : ('f, 'r) args; f : 'f } -> 'r t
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

(** The output row of a multi-output aggregate, for one group. *)
and record_out = {
  out_name : string;
  out_origin : table_id;
  fields : (string * Type.any) array;
  slots : slot array;
}

and slot =
  | Unset
  | Set : 'a Type.t * 'a -> slot
  | Set_int_array of int array
  | Set_from_slice : 'a Type.t * 'a Column.t * int -> slot

(** Window functions: computed for each row from the rows of its partition, in the
    window's order (see [Q.window]). *)
and _ win =
  | Index : int win
  | Is_first : bool win
  | Is_last : bool win
  | Running_sum : { exclusive : bool; x : int t } -> int win
  | Running_count : { exclusive : bool; cond : bool t } -> int win
  | Lag : 'a t -> 'a win
  | Lead : 'a t -> 'a win

and any = Any : 'a t -> any

and group = { length : int; inputs : (any * Slice.any) list }
(** What a user-defined aggregate sees: the rows of one group, as one slice per declared
    input. *)

val static_type : 'a t -> 'a Type.t option
(** The type of an expression when it is known without a schema, that is unless it depends
    on an untyped [col "name"]. *)

val same_ref : 'a t -> 'b t -> bool
(** Physical equality, or two references to the same column (same descriptor, or same
    [col] name). *)

val describe : 'a t -> string
(** A short description for error messages. *)

val default_name : 'a t -> string option
(** The output name of an expression in a select list, an aggregate list or a window list:
    the [as_] name, the column name of a reference, ["count"], the name of a UDF, the column
    name of the argument of a built-in aggregate on a column, or ["index"], ["is_first"],
    ["is_last"]. [None] for other computed expressions. *)

val agg_prefixed_name : 'a t -> string option
(** For a built-in aggregate on a column without [as_]: its name prefixed by the
    aggregate's ([min_v] for [Agg.min v]), used when the default name is taken. *)

val cmp_name : cmp -> string
(** ["="], ["<>"], ... *)

val record_out : record_udf -> record_out
(** A fresh output row, every field unset (null). *)

val reset_record_out : record_out -> unit
(** Resets every field of an output row to unset (null), for reuse across rows/groups. *)

val record_set : record_out -> 'a t -> 'a option -> unit
(** Sets a field, given by a descriptor of the output declaration or by [col ~ty "name"];
    [None] makes it null.
    @raise Error.Error if it is not an output or its type differs. *)

val record_set_int_array : record_out -> int list t -> int array -> unit
(** Sets an [int list] field directly from an [int array], avoiding intermediate lists. *)

val record_set_from_slice : record_out -> 'a t -> 'a Slice.t -> int -> unit
(** Copies row [k] of a slice directly into an output column without intermediate OCaml
    allocations. *)
