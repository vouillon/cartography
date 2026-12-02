(* Typed, batch-at-a-time evaluation.

   An expression evaluates to a value [v]: a column of the batch's physical length, or
   a scalar (a constant, which is never broadcast unless an operator needs a column).
   Each operator dispatches once per batch on the representation of its arguments:
   [int], [float] and [bool] columns and string codes go through typed loops over the
   buffers; other cases (lists, strings compared for order, user functions) fall back to
   the generic, row-by-row evaluator [Eval_ref], which is also the oracle of the typed
   paths in tests.

   Typed loops run over every physical row, selected or not: they cannot fail, and the
   values under unselected rows are never read. The generic fallback runs only on
   selected rows, since user functions may fail on rows a filter has removed. *)

open Rexpr
module A = Bigarray.Array1
module B = Engine_buffer

type 'a v = Col of 'a Column.t | Scalar of 'a option

type (_, _) cols =
  | Nil : ('r, 'r) cols
  | Cons : 'a Column.t * ('f, 'r) cols -> ('a -> 'f, 'r) cols

(* ---- Building blocks ---- *)

let ones n =
  let v = B.create B.uint8 n in
  A.fill v 1;
  v

(* The rows valid in both. *)
let and_validity n (a : B.uint8s option) (b : B.uint8s option) =
  match (a, b) with
  | None, None -> None
  | Some v, None | None, Some v -> Some v
  | Some x, Some y ->
      let v = B.create B.uint8 n in
      for i = 0 to n - 1 do
        A.unsafe_set v i (A.unsafe_get x i land A.unsafe_get y i)
      done;
      Some v

(* A column of [n] copies of a value (or nulls). *)
let constant : type a. a Type.t -> int -> a option -> a Column.t =
 fun ty n v ->
  match v with
  | None ->
      let b = Column.Builder.create ty in
      for _ = 1 to n do
        Column.Builder.add_null b
      done;
      Column.Builder.finish b
  | Some x -> (
      match ty with
      | Type.Int ->
          let buf = B.create B.int64 n in
          A.fill buf (Int64.of_int x);
          Column.of_ints buf
      | Type.Float ->
          let buf = B.create B.float64 n in
          A.fill buf x;
          Column.of_floats buf
      | Type.Bool ->
          let buf = B.create B.uint8 n in
          A.fill buf (if x then 1 else 0);
          Column.of_bools buf
      | Type.String ->
          let d = Dict.create () in
          let code = Dict.add d x in
          let buf = B.create B.int32 n in
          A.fill buf (Int32.of_int code);
          Column.of_codes d buf
      | Type.List _ ->
          let b = Column.Builder.create ty in
          for _ = 1 to n do
            Column.Builder.add b x
          done;
          Column.Builder.finish b)

let column ty n = function Col c -> c | Scalar v -> constant ty n v

(* A batch whose only column is [c]: to run the generic evaluator on one argument. *)
let generic1 (b : Batch.t) ty (x : 'a v) (f : 'a Rexpr.t -> 'r Rexpr.t) : 'r v =
  let c = column ty b.length x in
  let b' = { b with columns = [| Column.Any c |] } in
  Col (Eval_ref.eval (f (Input (ty, 0))) b')

let generic2 (b : Batch.t) tx (x : 'a v) ty (y : 'b v)
    (f : 'a Rexpr.t -> 'b Rexpr.t -> 'r Rexpr.t) : 'r v =
  let cx = column tx b.length x and cy = column ty b.length y in
  let b' = { b with columns = [| Column.Any cx; Column.Any cy |] } in
  Col (Eval_ref.eval (f (Input (tx, 0)) (Input (ty, 1))) b')

let ints (c : int Column.t) = match Column.data c with Column.Ints x -> x
let floats (c : float Column.t) = match Column.data c with Column.Floats x -> x
let bools (c : bool Column.t) = match Column.data c with Column.Bools x -> x

(* ---- Arithmetic ---- *)

(* [x op y] at every row; division by zero is null. *)
let int_op_cols op n (x : B.int64s) (y : B.int64s) validity =
  let out = B.create B.int64 n in
  let zero = ref false in
  (match op with
  | Expr.Add ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (Int64.of_int (Int64.to_int (A.unsafe_get x i) + Int64.to_int (A.unsafe_get y i)))
      done
  | Expr.Sub ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (Int64.of_int (Int64.to_int (A.unsafe_get x i) - Int64.to_int (A.unsafe_get y i)))
      done
  | Expr.Mul ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (Int64.of_int (Int64.to_int (A.unsafe_get x i) * Int64.to_int (A.unsafe_get y i)))
      done
  | Expr.Div | Expr.Mod ->
      let div = op = Expr.Div in
      for i = 0 to n - 1 do
        let b = Int64.to_int (A.unsafe_get y i) in
        if b = 0 then begin
          zero := true;
          A.unsafe_set out i 0L
        end
        else
          let a = Int64.to_int (A.unsafe_get x i) in
          A.unsafe_set out i (Int64.of_int (if div then a / b else a mod b))
      done);
  let validity =
    if not !zero then validity
    else
      let v = match validity with Some v -> B.sub v ~pos:0 ~len:n | None -> ones n in
      let v' = B.create B.uint8 n in
      for i = 0 to n - 1 do
        A.unsafe_set v' i
          (if Int64.equal (A.unsafe_get y i) 0L then 0 else A.unsafe_get v i)
      done;
      Some v'
  in
  Column.of_ints ?validity out

let int_op_const op n (x : B.int64s) k validity =
  let out = B.create B.int64 n in
  (match op with
  | Expr.Add ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (Int64.of_int (Int64.to_int (A.unsafe_get x i) + k))
      done
  | Expr.Sub ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (Int64.of_int (Int64.to_int (A.unsafe_get x i) - k))
      done
  | Expr.Mul ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (Int64.of_int (Int64.to_int (A.unsafe_get x i) * k))
      done
  | Expr.Div ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (Int64.of_int (Int64.to_int (A.unsafe_get x i) / k))
      done
  | Expr.Mod ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (Int64.of_int (Int64.to_int (A.unsafe_get x i) mod k))
      done);
  Column.of_ints ?validity out

let float_op_cols op n (x : B.float64s) (y : B.float64s) validity =
  let out = B.create B.float64 n in
  (match op with
  | Expr.Fadd -> for i = 0 to n - 1 do A.unsafe_set out i (A.unsafe_get x i +. A.unsafe_get y i) done
  | Expr.Fsub -> for i = 0 to n - 1 do A.unsafe_set out i (A.unsafe_get x i -. A.unsafe_get y i) done
  | Expr.Fmul -> for i = 0 to n - 1 do A.unsafe_set out i (A.unsafe_get x i *. A.unsafe_get y i) done
  | Expr.Fdiv -> for i = 0 to n - 1 do A.unsafe_set out i (A.unsafe_get x i /. A.unsafe_get y i) done);
  Column.of_floats ?validity out

(* ---- Comparisons ---- *)

(* [table.(c + 1)] is the outcome of a comparison whose [compare] is [c]. *)
let outcome (op : Expr.cmp) =
  match op with
  | Eq -> [| 0; 1; 0 |]
  | Ne -> [| 1; 0; 1 |]
  | Lt -> [| 1; 0; 0 |]
  | Le -> [| 1; 1; 0 |]
  | Gt -> [| 0; 0; 1 |]
  | Ge -> [| 0; 1; 1 |]

let cmp_ints op n (x : B.int64s) (y : B.int64s) validity =
  let t = outcome op and out = B.create B.uint8 n in
  for i = 0 to n - 1 do
    let c = Int.compare (Int64.to_int (A.unsafe_get x i)) (Int64.to_int (A.unsafe_get y i)) in
    A.unsafe_set out i (Array.unsafe_get t (c + 1))
  done;
  Column.of_bools ?validity out

let cmp_int_const op n (x : B.int64s) k validity =
  let t = outcome op and out = B.create B.uint8 n in
  for i = 0 to n - 1 do
    let c = Int.compare (Int64.to_int (A.unsafe_get x i)) k in
    A.unsafe_set out i (Array.unsafe_get t (c + 1))
  done;
  Column.of_bools ?validity out

let cmp_floats op n (x : B.float64s) (y : B.float64s) validity =
  let t = outcome op and out = B.create B.uint8 n in
  for i = 0 to n - 1 do
    let c = Float.compare (A.unsafe_get x i) (A.unsafe_get y i) in
    A.unsafe_set out i (Array.unsafe_get t (c + 1))
  done;
  Column.of_bools ?validity out

let cmp_bools op n (x : B.uint8s) (y : B.uint8s) validity =
  let t = outcome op and out = B.create B.uint8 n in
  for i = 0 to n - 1 do
    let a = if A.unsafe_get x i <> 0 then 1 else 0
    and b = if A.unsafe_get y i <> 0 then 1 else 0 in
    A.unsafe_set out i (Array.unsafe_get t (Int.compare a b + 1))
  done;
  Column.of_bools ?validity out

(* Equality of string codes: [k] is the code of the constant, or -1 when the constant
   is not in the column's dictionary (then nothing is equal). *)
let codes_equal ~equal n (x : B.int32s) k validity =
  let out = B.create B.uint8 n in
  let yes = if equal then 1 else 0 and no = if equal then 0 else 1 in
  for i = 0 to n - 1 do
    A.unsafe_set out i (if Int32.to_int (A.unsafe_get x i) = k then yes else no)
  done;
  Column.of_bools ?validity out

let codes_equal_cols ~equal n (x : B.int32s) (y : B.int32s) validity =
  let out = B.create B.uint8 n in
  let yes = if equal then 1 else 0 and no = if equal then 0 else 1 in
  for i = 0 to n - 1 do
    A.unsafe_set out i (if Int32.equal (A.unsafe_get x i) (A.unsafe_get y i) then yes else no)
  done;
  Column.of_bools ?validity out

(* ---- The evaluator ---- *)

let flip (c : Expr.cmp) : Expr.cmp =
  match c with Lt -> Gt | Le -> Ge | Gt -> Lt | Ge -> Le | Eq -> Eq | Ne -> Ne

let rec go : type a. Batch.t -> a Rexpr.t -> a v =
 fun b e ->
  let n = b.length in
  match e with
  | Input (ty, i) -> Col (Column.cast ty b.columns.(i))
  | Const (_, v) -> Scalar (Some v)
  | Null _ -> Scalar None
  | Int_op (op, x, y) -> int_op b op (go b x) (go b y)
  | Float_op (op, x, y) -> (
      match (go b x, go b y) with
      | Scalar None, _ | _, Scalar None -> Scalar None
      | Scalar (Some p), Scalar (Some q) -> Scalar (Some (Eval_ref.float_op op p q))
      | x, y ->
          let cx = column Type.Float n x and cy = column Type.Float n y in
          let validity = and_validity n (Column.validity cx) (Column.validity cy) in
          Col (float_op_cols op n (floats cx) (floats cy) validity))
  | Compare (op, x, y) -> compare b op (Rexpr.ty x) (go b x) (go b y)
  | And (x, y) -> logic b ~is_and:true (go b x) (go b y)
  | Or (x, y) -> logic b ~is_and:false (go b x) (go b y)
  | Not x -> (
      match go b x with
      | Scalar v -> Scalar (Option.map not v)
      | Col c ->
          let x = bools c and out = B.create B.uint8 n in
          for i = 0 to n - 1 do
            A.unsafe_set out i (if A.unsafe_get x i = 0 then 1 else 0)
          done;
          Col (Column.of_bools ?validity:(Column.validity c) out))
  | Is_null x -> (
      match go b x with
      | Scalar v -> Scalar (Some (v = None))
      | Col c -> (
          match Column.validity c with
          | None -> Scalar (Some false)
          | Some v ->
              let out = B.create B.uint8 n in
              for i = 0 to n - 1 do
                A.unsafe_set out i (if A.unsafe_get v i = 0 then 1 else 0)
              done;
              Col (Column.of_bools out)))
  | Coalesce (x, y) -> (
      let ty = Rexpr.ty x in
      match go b x with
      | Scalar (Some _) as v -> v
      | Scalar None -> go b y
      | Col c when Column.validity c = None -> Col c
      | x -> generic2 b ty x ty (go b y) (fun x y -> Coalesce (x, y)))
  | If (c, x, y) -> (
      let ty = Rexpr.ty x in
      match go b c with
      | Scalar (Some true) -> go b x
      | Scalar (Some false | None) -> go b y
      | Col cc ->
          let x = column ty n (go b x) and y = column ty n (go b y) in
          (* A dictionary shared by both branches is kept (codes are copied); otherwise a
             fresh one: a shared dictionary is never added to here, as this may run on
             several domains at once. *)
          let dict =
            match (Column.dict x, Column.dict y) with
            | Some a, Some b when a == b -> Some a
            | _ -> None
          in
          let out = Column.Builder.create ~capacity:n ?dict ty in
          let cond = bools cc and valid = Column.validity cc in
          for i = 0 to n - 1 do
            let t =
              A.unsafe_get cond i <> 0
              && match valid with None -> true | Some v -> A.unsafe_get v i <> 0
            in
            Column.Builder.add_from out (if t then x else y) i
          done;
          Col (Column.Builder.finish out))
  | Float_of_int x -> (
      match go b x with
      | Scalar v -> Scalar (Option.map float_of_int v)
      | Col c ->
          let x = ints c and out = B.create B.float64 n in
          for i = 0 to n - 1 do
            A.unsafe_set out i (Int64.to_float (A.unsafe_get x i))
          done;
          Col (Column.of_floats ?validity:(Column.validity c) out))
  | Int_of_bool x -> (
      match go b x with
      | Scalar v -> Scalar (Option.map (fun v -> if v then 1 else 0) v)
      | Col c ->
          let x = bools c and out = B.create B.int64 n in
          for i = 0 to n - 1 do
            A.unsafe_set out i (if A.unsafe_get x i <> 0 then 1L else 0L)
          done;
          Col (Column.of_ints ?validity:(Column.validity c) out))
  | List_length x -> (
      match go b x with
      | Scalar v -> Scalar (Option.map List.length v)
      | Col c -> (
          match Column.data c with
          | Column.Lists { offsets; _ } ->
              let out = B.create B.int64 n in
              for i = 0 to n - 1 do
                A.unsafe_set out i
                  (Int64.sub (A.unsafe_get offsets (i + 1)) (A.unsafe_get offsets i))
              done;
              Col (Column.of_ints ?validity:(Column.validity c) out)))
  | List_min x -> list_extremum b ~min:true x
  | List_max x -> list_extremum b ~min:false x
  | List_append (l, x) ->
      let tl = Rexpr.ty l and tx = Rexpr.ty x in
      generic2 b tl (go b l) tx (go b x) (fun l x -> List_append (l, x))
  | Func { ret; args; f; _ } -> Col (func b ret args f)

and int_op : Batch.t -> Expr.int_op -> int v -> int v -> int v =
 fun b op x y ->
  let n = b.Batch.length in
  match (x, y) with
  | Scalar None, _ | _, Scalar None -> Scalar None
  | Scalar (Some p), Scalar (Some q) -> Scalar (Eval_ref.int_op op p q)
  | Col cx, Scalar (Some k) when (op <> Expr.Div && op <> Expr.Mod) || k <> 0 ->
      Col (int_op_const op n (ints cx) k (Column.validity cx))
  | x, y ->
      let cx = column Type.Int n x and cy = column Type.Int n y in
      let validity = and_validity n (Column.validity cx) (Column.validity cy) in
      Col (int_op_cols op n (ints cx) (ints cy) validity)

and compare : type a. Batch.t -> Expr.cmp -> a Type.t -> a v -> a v -> bool v =
 fun b op ty x y ->
  let n = b.length in
  match (x, y) with
  | Scalar None, _ | _, Scalar None -> Scalar None
  | Scalar (Some p), Scalar (Some q) ->
      Scalar (Some (Eval_ref.test op (Type.compare ty p q)))
  | Scalar _, Col _ -> compare b (flip op) ty y x
  | Col cx, Scalar (Some k) -> (
      let validity = Column.validity cx in
      match (Column.data cx, op) with
      | Column.Ints x, _ -> Col (cmp_int_const op n x k validity)
      | Column.Strings { codes; dict }, (Eq | Ne) ->
          let k = match Dict.find dict k with Some c -> c | None -> -1 in
          Col (codes_equal ~equal:(op = Eq) n codes k validity)
      | _ -> generic2 b ty x ty y (fun x y -> Compare (op, x, y)))
  | Col cx, Col cy -> (
      let validity = and_validity n (Column.validity cx) (Column.validity cy) in
      match (Column.data cx, Column.data cy, op) with
      | Column.Ints p, Column.Ints q, _ -> Col (cmp_ints op n p q validity)
      | Column.Floats p, Column.Floats q, _ -> Col (cmp_floats op n p q validity)
      | Column.Bools p, Column.Bools q, _ -> Col (cmp_bools op n p q validity)
      | Column.Strings p, Column.Strings q, (Eq | Ne) when p.dict == q.dict ->
          Col (codes_equal_cols ~equal:(op = Eq) n p.codes q.codes validity)
      | _ -> generic2 b ty x ty y (fun x y -> Compare (op, x, y)))

(* Three-valued [&&] and [||]: [false && null] is [false], [true || null] is [true]. *)
and logic : Batch.t -> is_and:bool -> bool v -> bool v -> bool v =
 fun b ~is_and x y ->
  let n = b.Batch.length in
  let absorbing = not is_and (* false for &&, true for || *) in
  match (x, y) with
  | Scalar (Some v), other | other, Scalar (Some v) ->
      if v = absorbing then Scalar (Some absorbing) else other
  | Scalar None, Scalar None -> Scalar None
  | x, y ->
      let cx = column Type.Bool n x and cy = column Type.Bool n y in
      let px = bools cx and py = bools cy in
      let out = B.create B.uint8 n in
      (match (Column.validity cx, Column.validity cy) with
      | None, None ->
          if is_and then
            for i = 0 to n - 1 do
              A.unsafe_set out i
                (if A.unsafe_get px i <> 0 && A.unsafe_get py i <> 0 then 1 else 0)
            done
          else
            for i = 0 to n - 1 do
              A.unsafe_set out i
                (if A.unsafe_get px i <> 0 || A.unsafe_get py i <> 0 then 1 else 0)
            done;
          Col (Column.of_bools out)
      | vx, vy ->
          let valid = B.create B.uint8 n in
          let ab = if absorbing then 1 else 0 in
          for i = 0 to n - 1 do
            let okx = match vx with None -> true | Some v -> A.unsafe_get v i <> 0 in
            let oky = match vy with None -> true | Some v -> A.unsafe_get v i <> 0 in
            let bx = if A.unsafe_get px i <> 0 then 1 else 0
            and by = if A.unsafe_get py i <> 0 then 1 else 0 in
            if (okx && bx = ab) || (oky && by = ab) then begin
              A.unsafe_set out i ab;
              A.unsafe_set valid i 1
            end
            else if okx && oky then begin
              A.unsafe_set out i (1 - ab);
              A.unsafe_set valid i 1
            end
            else begin
              A.unsafe_set out i 0;
              A.unsafe_set valid i 0
            end
          done;
          Col (Column.of_bools ~validity:valid out))

(* Minimum or maximum of int lists, typed; other element types are generic. *)
and list_extremum : type a. Batch.t -> min:bool -> a list Rexpr.t -> a v =
 fun b ~min x ->
  let n = b.length in
  let generic xv =
    let ty = Rexpr.ty x in
    generic1 b ty xv (fun x -> if min then List_min x else List_max x)
  in
  match go b x with
  | Scalar _ as v -> generic v
  | Col c as v -> (
      match Column.data c with
      | Column.Lists { offsets; values } -> (
          match Column.data values with
          | Column.Ints elts ->
              let out = B.create B.int64 n and valid = B.create B.uint8 n in
              let has_null = ref false in
              for i = 0 to n - 1 do
                let lo = Int64.to_int (A.unsafe_get offsets i)
                and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
                let ok = hi > lo && not (Column.is_null c i) in
                if not ok then begin
                  has_null := true;
                  A.unsafe_set out i 0L;
                  A.unsafe_set valid i 0
                end
                else begin
                  let m = ref (Int64.to_int (A.unsafe_get elts lo)) in
                  for k = lo + 1 to hi - 1 do
                    let e = Int64.to_int (A.unsafe_get elts k) in
                    if (min && e < !m) || ((not min) && e > !m) then m := e
                  done;
                  A.unsafe_set out i (Int64.of_int !m);
                  A.unsafe_set valid i 1
                end
              done;
              Col (Column.of_ints ?validity:(if !has_null then Some valid else None) out)
          | _ -> generic v))

(* User functions: arguments evaluated as columns, then [f] applied at each selected row
   where no argument is null, values read without options. *)
and func : type f r. Batch.t -> r Type.t -> (f, r) Rexpr.args -> f -> r Column.t =
 fun b ret args f ->
  let n = b.length in
  let cols = columns b args in
  let active = Batch.active b in
  let out = Column.Builder.create ~capacity:n ret in
  for i = 0 to n - 1 do
    if active.(i) && valid cols i then Column.Builder.add out (apply cols f i)
    else Column.Builder.add_null out
  done;
  Column.Builder.finish out

and columns : type f r. Batch.t -> (f, r) Rexpr.args -> (f, r) cols =
 fun b -> function
  | Rexpr.Nil -> Nil
  | Rexpr.Arg (x, rest) ->
      let c = column (Rexpr.ty x) b.length (go b x) in
      Cons (c, columns b rest)

(* Evaluated arguments of a user function, typed like its arguments. *)
and valid : type f r. (f, r) cols -> int -> bool =
 fun cols i ->
  match cols with Nil -> true | Cons (c, rest) -> (not (Column.is_null c i)) && valid rest i

and apply : type f r. (f, r) cols -> f -> int -> r =
 fun cols f i -> match cols with Nil -> f | Cons (c, rest) -> apply rest (f (Column.get c i)) i

let eval e b =
  match go b e with Col c -> c | Scalar v -> constant (Rexpr.ty e) b.length v

let filter pred (b : Batch.t) =
  let keep_value (c : bool Column.t) =
    let x = bools c in
    match Column.validity c with
    | None -> fun i -> A.unsafe_get x i <> 0
    | Some v -> fun i -> A.unsafe_get x i <> 0 && A.unsafe_get v i <> 0
  in
  match go b pred with
  | Scalar (Some true) -> if Batch.rows b > 0 then Some b else None
  | Scalar (Some false | None) -> None
  | Col c ->
      let keep = keep_value c in
      let rows = Batch.rows b in
      let sel = B.create B.int32 rows in
      let k = ref 0 in
      (match b.selection with
      | None ->
          for i = 0 to b.length - 1 do
            if keep i then begin
              A.unsafe_set sel !k (Int32.of_int i);
              incr k
            end
          done
      | Some s ->
          for j = 0 to rows - 1 do
            let i = Int32.to_int (A.unsafe_get s j) in
            if keep i then begin
              A.unsafe_set sel !k (Int32.of_int i);
              incr k
            end
          done);
      if !k = 0 then None
      else if !k = b.length then Some { b with selection = None }
      else Some { b with selection = Some (B.sub sel ~pos:0 ~len:!k) }
