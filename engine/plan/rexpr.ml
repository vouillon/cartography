type _ t =
  | Const : 'a Type.t * 'a -> 'a t
  | Null : 'a Type.t -> 'a t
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

let rec ty : type a. a t -> a Type.t = function
  | Const (ty, _) -> ty
  | Null ty -> ty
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
  | List_append (l, _) -> ty l
  | Func { ret; _ } -> ret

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

type any_agg = Any_agg : 'a agg -> any_agg

let agg_ty : type a. a agg -> a Type.t = function
  | Count -> Type.Int
  | Sum _ -> Type.Int
  | Xor _ -> Type.Int
  | Sum_float _ -> Type.Float
  | Min e | Max e | First e | Last e -> ty e
  | List e -> Type.List (ty e)
  | Udf { ret; _ } -> ret
  | Field { ty; _ } -> ty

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
    | Null _ -> "null"
    | Int_op (op, a, b) -> Printf.sprintf "(%s %s %s)" (go a) (int_op op) (go b)
    | Float_op (op, a, b) ->
        Printf.sprintf "(%s %s %s)" (go a) (float_op op) (go b)
    | Compare (op, a, b) ->
        Printf.sprintf "(%s %s %s)" (go a) (Expr.cmp_name op) (go b)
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
    | List_append (l, x) -> Printf.sprintf "list_append(%s, %s)" (go l) (go x)
    | Func { name; args; _ } ->
        Printf.sprintf "%s(%s)" name (String.concat ", " (go_args args))
  and go_args : type f r. (f, r) args -> string list = function
    | Nil -> []
    | Arg (x, rest) -> go x :: go_args rest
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
        (String.concat ", "
           (List.map (fun (_, Any e) -> to_string name e) inputs))
  | Field { record; index; _ } ->
      Printf.sprintf "%s(%s).%s" record.name
        (String.concat ", "
           (List.map (fun (_, Any e) -> to_string name e) record.inputs))
        (fst record.outputs.(index))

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

let win_ty : type a. a win -> a Type.t = function
  | Index -> Type.Int
  | Running_sum _ -> Type.Int
  | Running_count _ -> Type.Int
  | Is_first -> Type.Bool
  | Is_last -> Type.Bool
  | Has_peers -> Type.Bool
  | Lag e | Lead e -> ty e

let win_to_string (type a) name (w : a win) =
  let excl exclusive = if exclusive then ", exclusive" else "" in
  match w with
  | Index -> "index"
  | Is_first -> "is_first"
  | Is_last -> "is_last"
  | Has_peers -> "has_peers"
  | Running_sum { exclusive; x } ->
      Printf.sprintf "running_sum(%s%s)" (to_string name x) (excl exclusive)
  | Running_count { exclusive; cond } ->
      Printf.sprintf "running_count(%s%s)" (to_string name cond)
        (excl exclusive)
  | Lag e -> Printf.sprintf "lag(%s)" (to_string name e)
  | Lead e -> Printf.sprintf "lead(%s)" (to_string name e)

let is_counter (type a) (w : a win) =
  match w with Index | Running_count _ -> true | _ -> false

let inputs e =
  let acc = ref [] in
  let rec go : type a. a t -> unit = function
    | Const _ | Null _ -> ()
    | Input (_, i) -> acc := i :: !acc
    | Int_op (_, a, b) ->
        go a;
        go b
    | Float_op (_, a, b) ->
        go a;
        go b
    | Compare (_, a, b) ->
        go a;
        go b
    | And (a, b) | Or (a, b) ->
        go a;
        go b
    | Not a -> go a
    | Is_null a -> go a
    | Coalesce (a, b) ->
        go a;
        go b
    | If (c, a, b) ->
        go c;
        go a;
        go b
    | Float_of_int a -> go a
    | Int_of_bool a -> go a
    | List_length a -> go a
    | List_min a | List_max a -> go a
    | List_append (l, x) ->
        go l;
        go x
    | Func { args; _ } -> go_args args
  and go_args : type f r. (f, r) args -> unit = function
    | Nil -> ()
    | Arg (x, rest) ->
        go x;
        go_args rest
  in
  go e;
  List.sort_uniq compare !acc

let rec map_inputs : type a. (int -> int) -> a t -> a t =
 fun f e ->
  let m e = map_inputs f e in
  match e with
  | Const _ | Null _ -> e
  | Input (ty, i) -> Input (ty, f i)
  | Int_op (op, a, b) -> Int_op (op, m a, m b)
  | Float_op (op, a, b) -> Float_op (op, m a, m b)
  | Compare (op, a, b) -> Compare (op, m a, m b)
  | And (a, b) -> And (m a, m b)
  | Or (a, b) -> Or (m a, m b)
  | Not a -> Not (m a)
  | Is_null a -> Is_null (m a)
  | Coalesce (a, b) -> Coalesce (m a, m b)
  | If (c, a, b) -> If (m c, m a, m b)
  | Float_of_int a -> Float_of_int (m a)
  | Int_of_bool a -> Int_of_bool (m a)
  | List_length a -> List_length (m a)
  | List_min a -> List_min (m a)
  | List_max a -> List_max (m a)
  | List_append (l, x) -> List_append (m l, m x)
  | Func r -> Func { r with args = map_args f r.args }

and map_args : type g r. (int -> int) -> (g, r) args -> (g, r) args =
 fun f -> function
  | Nil -> Nil
  | Arg (x, rest) -> Arg (map_inputs f x, map_args f rest)

let agg_inputs (type a) (a : a agg) =
  match a with
  | Count -> []
  | Sum e | Xor e -> inputs e
  | Sum_float e -> inputs e
  | Min e | Max e | First e | Last e -> inputs e
  | List e -> inputs e
  | Udf { inputs = l; _ } | Field { record = { inputs = l; _ }; _ } ->
      List.sort_uniq compare (List.concat_map (fun (_, Any e) -> inputs e) l)

let map_agg_inputs (type a) f (a : a agg) : a agg =
  let m e = map_inputs f e in
  match a with
  | Count -> Count
  | Sum e -> Sum (m e)
  | Xor e -> Xor (m e)
  | Sum_float e -> Sum_float (m e)
  | Min e -> Min (m e)
  | Max e -> Max (m e)
  | First e -> First (m e)
  | Last e -> Last (m e)
  | List e -> List (m e)
  | Udf r ->
      Udf
        { r with inputs = List.map (fun (x, Any e) -> (x, Any (m e))) r.inputs }
  | Field r ->
      (* Every field of a record is mapped with the same function: the copies stay
         equivalent, and are still recognised by [uid]. *)
      let inputs =
        List.map (fun (x, Any e) -> (x, Any (m e))) r.record.inputs
      in
      Field { r with record = { r.record with inputs } }

let win_inputs (type a) (w : a win) =
  match w with
  | Index | Is_first | Is_last | Has_peers -> []
  | Running_sum { x; _ } -> inputs x
  | Running_count { cond; _ } -> inputs cond
  | Lag e | Lead e -> inputs e

let map_win_inputs (type a) f (w : a win) : a win =
  match w with
  | Index -> Index
  | Is_first -> Is_first
  | Is_last -> Is_last
  | Has_peers -> Has_peers
  | Running_sum r -> Running_sum { r with x = map_inputs f r.x }
  | Running_count r -> Running_count { r with cond = map_inputs f r.cond }
  | Lag e -> Lag (map_inputs f e)
  | Lead e -> Lead (map_inputs f e)
