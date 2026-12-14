(** Resolved expressions: column references replaced by positions in the input
    batch, every node typed with its actual runtime type. Produced by
    {!Typecheck}, evaluated by the executor. *)

type _ t =
  | Const : 'a Type.t * 'a -> 'a t
  | Null : 'a Type.t -> 'a t
  | Input : 'a Type.t * int -> 'a t  (** Column at this position. *)
  | Int_op : Expr.int_op * int t * int t -> int t
  | Float_op : Expr.float_op * float t * float t -> float t
  | Compare : Expr.cmp * 'a t * 'a t -> bool t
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

and (_, _) args =
  | Nil : ('r, 'r) args
  | Arg : 'a t * ('f, 'r) args -> ('a -> 'f, 'r) args

type any = Any : 'a t -> any

val ty : 'a t -> 'a Type.t

(** Resolved aggregates. *)
type _ agg =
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
      inputs : (Expr.any * any) list;
      f : Expr.group -> 'a Column.Builder.t -> unit;
    }
      -> 'a agg
  | Field : { record : record; index : int; ty : 'a Type.t } -> 'a agg

and record = {
  uid : int;
  name : string;
  inputs : (Expr.any * any) list;
  outputs : (string * Type.any) array;
  udf : Expr.record_udf;
}
(** A multi-output aggregate, shared by the [Field]s that read its outputs (one
    per output column kept). Fields with the same [uid] are computed together.
*)

type any_agg = Any_agg : 'a agg -> any_agg

val agg_ty : 'a agg -> 'a Type.t

val to_string : (int -> string) -> 'a t -> string
(** Prints an expression, naming input columns with the given function. *)

val agg_to_string : (int -> string) -> 'a agg -> string

(** Resolved window functions. *)
type _ win =
  | Index : int win
  | Is_first : bool win
  | Is_last : bool win
  | Has_peers : bool win
  | Running_sum : { exclusive : bool; x : int t } -> int win
  | Running_count : { exclusive : bool; cond : bool t } -> int win
  | Lag : 'a t -> 'a win
  | Lead : 'a t -> 'a win

type any_win = Any_win : 'a win -> any_win

val win_ty : 'a win -> 'a Type.t
val win_to_string : (int -> string) -> 'a win -> string

val is_counter : 'a win -> bool
(** [Index] and [Running_count]: non-decreasing along the window's order within
    a partition. *)

(** {1 Input positions}

    For projection pushdown: the input positions an expression reads, and the
    same expression reading its inputs at other positions. *)

val inputs : 'a t -> int list
val agg_inputs : 'a agg -> int list
val win_inputs : 'a win -> int list
val map_inputs : (int -> int) -> 'a t -> 'a t
val map_agg_inputs : (int -> int) -> 'a agg -> 'a agg
val map_win_inputs : (int -> int) -> 'a win -> 'a win
