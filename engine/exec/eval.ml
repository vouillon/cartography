open Rexpr
module A = Bigarray.Array1

let int_op op x y =
  match op with
  | Expr.Add -> Some (x + y)
  | Expr.Sub -> Some (x - y)
  | Expr.Mul -> Some (x * y)
  | Expr.Div -> if y = 0 then None else Some (x / y)
  | Expr.Mod -> if y = 0 then None else Some (x mod y)

let float_op op x y =
  match op with
  | Expr.Fadd -> x +. y
  | Expr.Fsub -> x -. y
  | Expr.Fmul -> x *. y
  | Expr.Fdiv -> x /. y

let test op c =
  match op with
  | Expr.Eq -> c = 0
  | Expr.Ne -> c <> 0
  | Expr.Lt -> c < 0
  | Expr.Le -> c <= 0
  | Expr.Gt -> c > 0
  | Expr.Ge -> c >= 0

(* Evaluated arguments of a user function, typed like its arguments. *)
type (_, _) cols = Nil : ('r, 'r) cols | Cons : 'a Column.t * ('f, 'r) cols -> ('a -> 'f, 'r) cols

let rec apply : type f r. (f, r) cols -> f -> int -> r option =
 fun cols f i ->
  match cols with
  | Nil -> Some f
  | Cons (c, rest) -> (
      match Column.get_opt c i with None -> None | Some v -> apply rest (f v) i)

let eval e (b : Batch.t) =
  let n = b.length in
  let active = Batch.active b in
  (* A column with [f i] at each selected row [i]; [None] is null. *)
  let build ty f =
    let out = Column.Builder.create ty in
    for i = 0 to n - 1 do
      match if active.(i) then f i else None with
      | Some v -> Column.Builder.add out v
      | None -> Column.Builder.add_null out
    done;
    Column.Builder.finish out
  in
  let map1 ty x f = build ty (fun i -> Option.bind (Column.get_opt x i) f) in
  let map2 ty x y f =
    build ty (fun i ->
        match (Column.get_opt x i, Column.get_opt y i) with
        | Some a, Some b -> f a b
        | _ -> None)
  in
  (* [column = "constant"] on a dictionary column: one dictionary lookup,
     then code comparisons. *)
  let string_equals op (c : string Column.t) s =
    match Column.data c with
    | Column.Strings { codes; dict } ->
        let code = Dict.find dict s in
        build Type.Bool (fun i ->
            if Column.is_null c i then None
            else
              let eq =
                match code with
                | Some k -> Int32.to_int (A.get codes i) = k
                | None -> false
              in
              Some (if op = Expr.Eq then eq else not eq))
  in
  let extremum ty pick l =
    match l with
    | [] -> None
    | h :: t ->
        Some (List.fold_left (fun a x -> if pick (Type.compare ty x a) then x else a) h t)
  in
  let rec go : type a. a Rexpr.t -> a Column.t = function
    | Input (ty, i) -> Column.cast ty b.columns.(i)
    | Const (ty, v) -> build ty (fun _ -> Some v)
    | Null ty -> build ty (fun _ -> None)
    | Int_op (op, x, y) -> map2 Type.Int (go x) (go y) (int_op op)
    | Float_op (op, x, y) ->
        map2 Type.Float (go x) (go y) (fun a b -> Some (float_op op a b))
    | Compare (((Expr.Eq | Expr.Ne) as op), x, Const (Type.String, s)) ->
        string_equals op (go x) s
    | Compare (((Expr.Eq | Expr.Ne) as op), Const (Type.String, s), x) ->
        string_equals op (go x) s
    | Compare (op, x, y) ->
        let x = go x and y = go y in
        build Type.Bool (fun i ->
            if Column.is_null x i || Column.is_null y i then None
            else Some (test op (Column.compare_at x i y i)))
    | And (x, y) ->
        let x = go x and y = go y in
        build Type.Bool (fun i ->
            match (Column.get_opt x i, Column.get_opt y i) with
            | Some false, _ | _, Some false -> Some false
            | Some true, Some true -> Some true
            | _ -> None)
    | Or (x, y) ->
        let x = go x and y = go y in
        build Type.Bool (fun i ->
            match (Column.get_opt x i, Column.get_opt y i) with
            | Some true, _ | _, Some true -> Some true
            | Some false, Some false -> Some false
            | _ -> None)
    | Not x -> map1 Type.Bool (go x) (fun v -> Some (not v))
    | Is_null x ->
        let x = go x in
        build Type.Bool (fun i -> Some (Column.is_null x i))
    | Coalesce (x, y) ->
        let ty = Rexpr.ty x and x = go x and y = go y in
        build ty (fun i ->
            match Column.get_opt x i with Some v -> Some v | None -> Column.get_opt y i)
    | If (c, x, y) ->
        let ty = Rexpr.ty x and c = go c and x = go x and y = go y in
        build ty (fun i ->
            match Column.get_opt c i with
            | Some true -> Column.get_opt x i
            | _ -> Column.get_opt y i)
    | Float_of_int x -> map1 Type.Float (go x) (fun v -> Some (float_of_int v))
    | Int_of_bool x -> map1 Type.Int (go x) (fun v -> Some (if v then 1 else 0))
    | List_length x -> map1 Type.Int (go x) (fun l -> Some (List.length l))
    | List_min x ->
        let (Type.List ty) = Rexpr.ty x in
        map1 ty (go x) (extremum ty (fun c -> c < 0))
    | List_max x ->
        let (Type.List ty) = Rexpr.ty x in
        map1 ty (go x) (extremum ty (fun c -> c > 0))
    | List_append (l, x) ->
        let ty = Rexpr.ty l in
        map2 ty (go l) (go x) (fun l x -> Some (l @ [ x ]))
    | Func { ret; args; f; _ } ->
        let cols = columns args in
        build ret (fun i -> apply cols f i)
  (* The arguments, evaluated; a null argument gives a null result. *)
  and columns : type f r. (f, r) Rexpr.args -> (f, r) cols = function
    | Rexpr.Nil -> Nil
    | Rexpr.Arg (x, rest) -> Cons (go x, columns rest)
  in
  go e

let filter pred b =
  let m = eval pred b in
  let rows = ref [] in
  Batch.iter_rows b (fun i -> if Column.get_opt m i = Some true then rows := i :: !rows);
  Batch.select b (List.rev !rows)
