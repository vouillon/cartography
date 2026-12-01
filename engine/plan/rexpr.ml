type _ t =
  | Const : 'a Type.t * 'a -> 'a t
  | Input : 'a Type.t * int -> 'a t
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

let rec ty : type a. a t -> a Type.t = function
  | Const (ty, _) -> ty
  | Input (ty, _) -> ty
  | Int_op _ -> Type.Int
  | Int_of_bool _ -> Type.Int
  | List_length _ -> Type.Int
  | Float_op _ -> Type.Float
  | Float_of_int _ -> Type.Float
  | Compare _ -> Type.Bool
  | And _ -> Type.Bool
  | Or _ -> Type.Bool
  | Not _ -> Type.Bool
  | Is_null _ -> Type.Bool
  | Coalesce (a, _) -> ty a
  | If (_, a, _) -> ty a
  | List_min l | List_max l -> ( match ty l with Type.List t -> t)
  | Func1 { ret; _ } -> ret
  | Func2 { ret; _ } -> ret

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

let agg_ty : type a. a agg -> a Type.t = function
  | Count -> Type.Int
  | Sum _ -> Type.Int
  | Xor _ -> Type.Int
  | Sum_float _ -> Type.Float
  | Min e | Max e | First e | Last e -> ty e
  | List e -> Type.List (ty e)
  | Udf { ret; _ } -> ret

let int_op = function
  | Expr.Add -> "+"
  | Expr.Sub -> "-"
  | Expr.Mul -> "*"
  | Expr.Div -> "/"
  | Expr.Mod -> "mod"

let float_op = function
  | Expr.Fadd -> "+."
  | Expr.Fsub -> "-."
  | Expr.Fmul -> "*."
  | Expr.Fdiv -> "/."

let to_string name e =
  let rec go : type a. a t -> string = function
    | Const (ty, v) -> (
        match ty with
        | Type.String -> Printf.sprintf "%S" v
        | _ -> Value.to_string (Value.of_typed ty v))
    | Input (_, i) -> name i
    | Int_op (op, a, b) -> Printf.sprintf "(%s %s %s)" (go a) (int_op op) (go b)
    | Float_op (op, a, b) -> Printf.sprintf "(%s %s %s)" (go a) (float_op op) (go b)
    | Compare (op, a, b) -> Printf.sprintf "(%s %s %s)" (go a) (Expr.cmp_name op) (go b)
    | And (a, b) -> Printf.sprintf "(%s && %s)" (go a) (go b)
    | Or (a, b) -> Printf.sprintf "(%s || %s)" (go a) (go b)
    | Not a -> Printf.sprintf "not %s" (go a)
    | Is_null a -> Printf.sprintf "is_null(%s)" (go a)
    | Coalesce (a, b) -> Printf.sprintf "coalesce(%s, %s)" (go a) (go b)
    | If (c, a, b) -> Printf.sprintf "if(%s, %s, %s)" (go c) (go a) (go b)
    | Float_of_int a -> Printf.sprintf "to_float(%s)" (go a)
    | Int_of_bool a -> Printf.sprintf "to_int(%s)" (go a)
    | List_length a -> Printf.sprintf "list_length(%s)" (go a)
    | List_min a -> Printf.sprintf "list_min(%s)" (go a)
    | List_max a -> Printf.sprintf "list_max(%s)" (go a)
    | Func1 { name; x; _ } -> Printf.sprintf "%s(%s)" name (go x)
    | Func2 { name; x; y; _ } -> Printf.sprintf "%s(%s, %s)" name (go x) (go y)
  in
  go e

let agg_to_string (type a) name (a : a agg) =
  let call f e = Printf.sprintf "%s(%s)" f (to_string name e) in
  match a with
  | Count -> "count"
  | Sum e -> call "sum" e
  | Xor e -> call "xor" e
  | Sum_float e -> call "sum_float" e
  | Min e -> call "min" e
  | Max e -> call "max" e
  | First e -> call "first" e
  | Last e -> call "last" e
  | List e -> call "list" e
  | Udf { name = n; inputs; _ } ->
      Printf.sprintf "%s(%s)" n
        (String.concat ", " (List.map (fun (_, Any e) -> to_string name e) inputs))
