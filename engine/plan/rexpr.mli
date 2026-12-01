(** Resolved expressions: column references replaced by positions in the input batch,
    every node typed with its actual runtime type. Produced by {!Typecheck}, evaluated by
    the executor. *)

type _ t =
  | Const : 'a Type.t * 'a -> 'a t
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
  | Func1 : { name : string; ret : 'b Type.t; f : 'a -> 'b; x : 'a t } -> 'b t
  | Func2 : {
      name : string;
      ret : 'c Type.t;
      f : 'a -> 'b -> 'c;
      x : 'a t;
      y : 'b t;
    }
      -> 'c t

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

type any_agg = Any_agg : 'a agg -> any_agg

val agg_ty : 'a agg -> 'a Type.t

val to_string : (int -> string) -> 'a t -> string
(** Prints an expression, naming input columns with the given function. *)

val agg_to_string : (int -> string) -> 'a agg -> string
