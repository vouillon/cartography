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
module K = Engine_kernels.Active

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

let ints (c : int Column.t) = Column.to_int64s c

let floats (c : float Column.t) =
  match Column.data c with Column.Floats x -> x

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
          (Int64.of_int
             (Int64.to_int (A.unsafe_get x i) + Int64.to_int (A.unsafe_get y i)))
      done
  | Expr.Sub ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (Int64.of_int
             (Int64.to_int (A.unsafe_get x i) - Int64.to_int (A.unsafe_get y i)))
      done
  | Expr.Mul ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (Int64.of_int
             (Int64.to_int (A.unsafe_get x i) * Int64.to_int (A.unsafe_get y i)))
      done
  | Expr.Div | Expr.Mod ->
      let div = match op with Expr.Div -> true | _ -> false in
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
      let v =
        match validity with Some v -> B.sub v ~pos:0 ~len:n | None -> ones n
      in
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
        A.unsafe_set out i
          (Int64.of_int (Int64.to_int (A.unsafe_get x i) mod k))
      done);
  Column.of_ints ?validity out

let float_op_cols op n (x : B.float64s) (y : B.float64s) validity =
  let out = B.create B.float64 n in
  (match op with
  | Expr.Fadd ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (A.unsafe_get x i +. A.unsafe_get y i)
      done
  | Expr.Fsub ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (A.unsafe_get x i -. A.unsafe_get y i)
      done
  | Expr.Fmul ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (A.unsafe_get x i *. A.unsafe_get y i)
      done
  | Expr.Fdiv ->
      for i = 0 to n - 1 do
        A.unsafe_set out i (A.unsafe_get x i /. A.unsafe_get y i)
      done);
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

let cmp_ints (op : Expr.cmp) n (x : B.int64s) (y : B.int64s) validity =
  let out = B.create B.uint8 n in
  (match op with
  | Eq ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.equal (A.unsafe_get x i) (A.unsafe_get y i) then 1 else 0)
      done
  | Ne ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.equal (A.unsafe_get x i) (A.unsafe_get y i) then 0 else 1)
      done
  | Lt ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) < Int64.to_int (A.unsafe_get y i)
           then 1
           else 0)
      done
  | Le ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) <= Int64.to_int (A.unsafe_get y i)
           then 1
           else 0)
      done
  | Gt ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) > Int64.to_int (A.unsafe_get y i)
           then 1
           else 0)
      done
  | Ge ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) >= Int64.to_int (A.unsafe_get y i)
           then 1
           else 0)
      done);
  Column.of_bools ?validity out

let cmp_int_const (op : Expr.cmp) n (x : B.int64s) k validity =
  let out = B.create B.uint8 n in
  (match op with
  | Eq ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) = k then 1 else 0)
      done
  | Ne ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) <> k then 1 else 0)
      done
  | Lt ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) < k then 1 else 0)
      done
  | Le ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) <= k then 1 else 0)
      done
  | Gt ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) > k then 1 else 0)
      done
  | Ge ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int64.to_int (A.unsafe_get x i) >= k then 1 else 0)
      done);
  Column.of_bools ?validity out

let cmp_int32_const (op : Expr.cmp) n (x : B.int32s) k validity =
  let out = B.create B.uint8 n in
  (match op with
  | Eq ->
      if k >= -0x8000_0000 && k <= 0x7fff_ffff then
        Engine_kernels.Active.eq_i32_const x ~len:n ~k ~equal:true ~out
      else B.unsafe_fill_u8 out 0 n 0
  | Ne ->
      if k >= -0x8000_0000 && k <= 0x7fff_ffff then
        Engine_kernels.Active.eq_i32_const x ~len:n ~k ~equal:false ~out
      else B.unsafe_fill_u8 out 0 n 1
  | Lt ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.to_int (A.unsafe_get x i) < k then 1 else 0)
      done
  | Le ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.to_int (A.unsafe_get x i) <= k then 1 else 0)
      done
  | Gt ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.to_int (A.unsafe_get x i) > k then 1 else 0)
      done
  | Ge ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.to_int (A.unsafe_get x i) >= k then 1 else 0)
      done);
  Column.of_bools ?validity out

let cmp_ints32 (op : Expr.cmp) n (x : B.int32s) (y : B.int32s) validity =
  let out = B.create B.uint8 n in
  (match op with
  | Eq ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.equal (A.unsafe_get x i) (A.unsafe_get y i) then 1 else 0)
      done
  | Ne ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if not (Int32.equal (A.unsafe_get x i) (A.unsafe_get y i)) then 1
           else 0)
      done
  | Lt ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.to_int (A.unsafe_get x i) < Int32.to_int (A.unsafe_get y i)
           then 1
           else 0)
      done
  | Le ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.to_int (A.unsafe_get x i) <= Int32.to_int (A.unsafe_get y i)
           then 1
           else 0)
      done
  | Gt ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.to_int (A.unsafe_get x i) > Int32.to_int (A.unsafe_get y i)
           then 1
           else 0)
      done
  | Ge ->
      for i = 0 to n - 1 do
        A.unsafe_set out i
          (if Int32.to_int (A.unsafe_get x i) >= Int32.to_int (A.unsafe_get y i)
           then 1
           else 0)
      done);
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
  Engine_kernels.Active.eq_i32_const x ~len:n ~k ~equal ~out;
  Column.of_bools ?validity out

let codes_equal_cols ~equal n (x : B.int32s) (y : B.int32s) validity =
  let out = B.create B.uint8 n in
  let yes = if equal then 1 else 0 and no = if equal then 0 else 1 in
  for i = 0 to n - 1 do
    A.unsafe_set out i
      (if Int32.equal (A.unsafe_get x i) (A.unsafe_get y i) then yes else no)
  done;
  Column.of_bools ?validity out

(* Domain-local cache for [Dict.find dict k] in string equality comparisons: avoids
   acquiring [Dict.t.lock] and re-hashing on every 4,096-row batch. Once a string has a
   non-negative code in [dict], that code never changes; negative results are only
   reused while [Dict.size dict] is unchanged. *)
type find_entry = {
  mutable f_dict : Dict.t option;
  mutable f_str : string;
  mutable f_code : int;
  mutable f_size : int;
}

let find_cache_size = 16

let find_cache =
  Domain.DLS.new_key (fun () ->
      Array.init find_cache_size (fun _ ->
          { f_dict = None; f_str = ""; f_code = -1; f_size = -1 }))

let dict_find_cached dict s =
  let cache = Domain.DLS.get find_cache in
  let slot = String.hash s land (find_cache_size - 1) in
  let e = Array.unsafe_get cache slot in
  match e.f_dict with
  | Some d when d == dict && String.equal e.f_str s ->
      if e.f_code >= 0 || Dict.size dict = e.f_size then e.f_code
      else begin
        let sz = Dict.size dict in
        let code = match Dict.find dict s with Some c -> c | None -> -1 in
        e.f_code <- code;
        e.f_size <- sz;
        code
      end
  | _ ->
      let sz = Dict.size dict in
      let code = match Dict.find dict s with Some c -> c | None -> -1 in
      e.f_dict <- Some dict;
      e.f_str <- s;
      e.f_code <- code;
      e.f_size <- sz;
      code

(* Domain-local memo cache for 1-arg [string -> bool] user functions over dictionary
   columns (e.g., [Rules.kept_key], [Rules.significant_key]): evaluates [f] once per
   distinct dictionary code instead of once per row. *)
type str_bool_cache = {
  mutable sb_fn : Obj.t;
  mutable sb_dict : Dict.t option;
  sb_codes : int array;
  sb_vals : bool array;
}

let str_bool_slots = 1024
let str_bool_entries = 8

let str_bool_dls =
  Domain.DLS.new_key (fun () ->
      ( Array.init str_bool_entries (fun _ ->
            {
              sb_fn = Obj.repr ();
              sb_dict = None;
              sb_codes = Array.make str_bool_slots (-1);
              sb_vals = Array.make str_bool_slots false;
            }),
        ref 0 ))

let get_str_bool_cache (f : string -> bool) (dict : Dict.t) =
  let entries, next = Domain.DLS.get str_bool_dls in
  let fn = Obj.repr f in
  let rec find i =
    if i >= str_bool_entries then begin
      let slot = !next land (str_bool_entries - 1) in
      incr next;
      let e = Array.unsafe_get entries slot in
      e.sb_fn <- fn;
      e.sb_dict <- Some dict;
      Array.fill e.sb_codes 0 str_bool_slots (-1);
      e
    end
    else
      let e = Array.unsafe_get entries i in
      match e.sb_dict with
      | Some d when d == dict && e.sb_fn == fn -> e
      | _ -> find (i + 1)
  in
  find 0

(* Typed [coalesce] and [if_] helpers for primitive and shared-dict string columns. *)
let coalesce_typed (type a) n (cx : a Column.t) (vy : a v) : a Column.t option =
  match Column.validity cx with
  | None -> Some cx
  | Some vx -> (
      match (Column.data cx, vy) with
      | Column.Ints32 x, Scalar (Some k)
        when k >= -0x8000_0000 && k <= 0x7fff_ffff ->
          let out = B.create B.int32 n and k32 = Int32.of_int k in
          for i = 0 to n - 1 do
            A.unsafe_set out i
              (if A.unsafe_get vx i <> 0 then A.unsafe_get x i else k32)
          done;
          Some (Column.of_ints32 out)
      | Column.Ints32 x, Scalar (Some k) ->
          let out = B.create B.int64 n and k64 = Int64.of_int k in
          for i = 0 to n - 1 do
            A.unsafe_set out i
              (if A.unsafe_get vx i <> 0 then Int64.of_int32 (A.unsafe_get x i)
               else k64)
          done;
          Some (Column.of_ints out)
      | Column.Ints32 x, Col cy -> (
          match Column.data cy with
          | Column.Ints32 y -> (
              let out = B.create B.int32 n in
              match Column.validity cy with
              | None ->
                  for i = 0 to n - 1 do
                    A.unsafe_set out i
                      (if A.unsafe_get vx i <> 0 then A.unsafe_get x i
                       else A.unsafe_get y i)
                  done;
                  Some (Column.of_ints32 out)
              | Some v_y ->
                  let v = B.create B.uint8 n and has_null = ref false in
                  for i = 0 to n - 1 do
                    if A.unsafe_get vx i <> 0 then begin
                      A.unsafe_set out i (A.unsafe_get x i);
                      A.unsafe_set v i 1
                    end
                    else if A.unsafe_get v_y i <> 0 then begin
                      A.unsafe_set out i (A.unsafe_get y i);
                      A.unsafe_set v i 1
                    end
                    else begin
                      A.unsafe_set out i 0l;
                      A.unsafe_set v i 0;
                      has_null := true
                    end
                  done;
                  Some
                    (Column.of_ints32
                       ?validity:(if !has_null then Some v else None)
                       out))
          | Column.Ints y -> (
              let out = B.create B.int64 n in
              match Column.validity cy with
              | None ->
                  for i = 0 to n - 1 do
                    A.unsafe_set out i
                      (if A.unsafe_get vx i <> 0 then
                         Int64.of_int32 (A.unsafe_get x i)
                       else A.unsafe_get y i)
                  done;
                  Some (Column.of_ints out)
              | Some v_y ->
                  let v = B.create B.uint8 n and has_null = ref false in
                  for i = 0 to n - 1 do
                    if A.unsafe_get vx i <> 0 then begin
                      A.unsafe_set out i (Int64.of_int32 (A.unsafe_get x i));
                      A.unsafe_set v i 1
                    end
                    else if A.unsafe_get v_y i <> 0 then begin
                      A.unsafe_set out i (A.unsafe_get y i);
                      A.unsafe_set v i 1
                    end
                    else begin
                      A.unsafe_set out i 0L;
                      A.unsafe_set v i 0;
                      has_null := true
                    end
                  done;
                  Some
                    (Column.of_ints
                       ?validity:(if !has_null then Some v else None)
                       out)))
      | Column.Ints x, Scalar (Some k) ->
          let out = B.create B.int64 n and k64 = Int64.of_int k in
          for i = 0 to n - 1 do
            A.unsafe_set out i
              (if A.unsafe_get vx i <> 0 then A.unsafe_get x i else k64)
          done;
          Some (Column.of_ints out)
      | Column.Ints x, Col cy -> (
          let y = ints cy in
          let out = B.create B.int64 n in
          match Column.validity cy with
          | None ->
              for i = 0 to n - 1 do
                A.unsafe_set out i
                  (if A.unsafe_get vx i <> 0 then A.unsafe_get x i
                   else A.unsafe_get y i)
              done;
              Some (Column.of_ints out)
          | Some v_y ->
              let v = B.create B.uint8 n and has_null = ref false in
              for i = 0 to n - 1 do
                if A.unsafe_get vx i <> 0 then begin
                  A.unsafe_set out i (A.unsafe_get x i);
                  A.unsafe_set v i 1
                end
                else if A.unsafe_get v_y i <> 0 then begin
                  A.unsafe_set out i (A.unsafe_get y i);
                  A.unsafe_set v i 1
                end
                else begin
                  A.unsafe_set out i 0L;
                  A.unsafe_set v i 0;
                  has_null := true
                end
              done;
              Some
                (Column.of_ints
                   ?validity:(if !has_null then Some v else None)
                   out))
      | Column.Floats x, Scalar (Some k) ->
          let out = B.create B.float64 n in
          for i = 0 to n - 1 do
            A.unsafe_set out i
              (if A.unsafe_get vx i <> 0 then A.unsafe_get x i else k)
          done;
          Some (Column.of_floats out)
      | Column.Floats x, Col cy -> (
          let y = floats cy in
          let out = B.create B.float64 n in
          match Column.validity cy with
          | None ->
              for i = 0 to n - 1 do
                A.unsafe_set out i
                  (if A.unsafe_get vx i <> 0 then A.unsafe_get x i
                   else A.unsafe_get y i)
              done;
              Some (Column.of_floats out)
          | Some v_y ->
              let v = B.create B.uint8 n and has_null = ref false in
              for i = 0 to n - 1 do
                if A.unsafe_get vx i <> 0 then begin
                  A.unsafe_set out i (A.unsafe_get x i);
                  A.unsafe_set v i 1
                end
                else if A.unsafe_get v_y i <> 0 then begin
                  A.unsafe_set out i (A.unsafe_get y i);
                  A.unsafe_set v i 1
                end
                else begin
                  A.unsafe_set out i 0.;
                  A.unsafe_set v i 0;
                  has_null := true
                end
              done;
              Some
                (Column.of_floats
                   ?validity:(if !has_null then Some v else None)
                   out))
      | Column.Bools x, Scalar (Some k) ->
          let out = B.create B.uint8 n and kb = if k then 1 else 0 in
          for i = 0 to n - 1 do
            A.unsafe_set out i
              (if A.unsafe_get vx i <> 0 then
                 if A.unsafe_get x i <> 0 then 1 else 0
               else kb)
          done;
          Some (Column.of_bools out)
      | Column.Bools x, Col cy -> (
          let y = bools cy in
          let out = B.create B.uint8 n in
          match Column.validity cy with
          | None ->
              for i = 0 to n - 1 do
                let raw =
                  if A.unsafe_get vx i <> 0 then A.unsafe_get x i
                  else A.unsafe_get y i
                in
                A.unsafe_set out i (if raw <> 0 then 1 else 0)
              done;
              Some (Column.of_bools out)
          | Some v_y ->
              let v = B.create B.uint8 n and has_null = ref false in
              for i = 0 to n - 1 do
                if A.unsafe_get vx i <> 0 then begin
                  A.unsafe_set out i (if A.unsafe_get x i <> 0 then 1 else 0);
                  A.unsafe_set v i 1
                end
                else if A.unsafe_get v_y i <> 0 then begin
                  A.unsafe_set out i (if A.unsafe_get y i <> 0 then 1 else 0);
                  A.unsafe_set v i 1
                end
                else begin
                  A.unsafe_set out i 0;
                  A.unsafe_set v i 0;
                  has_null := true
                end
              done;
              Some
                (Column.of_bools
                   ?validity:(if !has_null then Some v else None)
                   out))
      | Column.Strings { codes = xc; dict = xd }, Col cy -> (
          match Column.data cy with
          | Column.Strings { codes = yc; dict = yd } when xd == yd -> (
              let out = B.create B.int32 n in
              match Column.validity cy with
              | None ->
                  for i = 0 to n - 1 do
                    A.unsafe_set out i
                      (if A.unsafe_get vx i <> 0 then A.unsafe_get xc i
                       else A.unsafe_get yc i)
                  done;
                  Some (Column.of_codes xd out)
              | Some v_y ->
                  let v = B.create B.uint8 n and has_null = ref false in
                  for i = 0 to n - 1 do
                    if A.unsafe_get vx i <> 0 then begin
                      A.unsafe_set out i (A.unsafe_get xc i);
                      A.unsafe_set v i 1
                    end
                    else if A.unsafe_get v_y i <> 0 then begin
                      A.unsafe_set out i (A.unsafe_get yc i);
                      A.unsafe_set v i 1
                    end
                    else begin
                      A.unsafe_set out i 0l;
                      A.unsafe_set v i 0;
                      has_null := true
                    end
                  done;
                  Some
                    (Column.of_codes
                       ?validity:(if !has_null then Some v else None)
                       xd out))
          | _ -> None)
      | _, Scalar None -> Some cx
      | _ -> None)

let if_typed (type a) n (cc : bool Column.t) (x : a Column.t) (y : a Column.t) :
    a Column.t option =
  let cond = bools cc and cvalid = Column.validity cc in
  let vx = Column.validity x and vy = Column.validity y in
  let make_validity () =
    match (vx, vy) with
    | None, None -> None
    | _ ->
        let v = B.create B.uint8 n and has_null = ref false in
        for i = 0 to n - 1 do
          let t =
            A.unsafe_get cond i <> 0
            &&
            match cvalid with
            | None -> true
            | Some cv -> A.unsafe_get cv i <> 0
          in
          let ok =
            if t then match vx with None -> 1 | Some v' -> A.unsafe_get v' i
            else match vy with None -> 1 | Some v' -> A.unsafe_get v' i
          in
          if ok = 0 then has_null := true;
          A.unsafe_set v i ok
        done;
        if !has_null then Some v else None
  in
  let if_ints64 (xs : B.int64s) (ys : B.int64s) =
    let out = B.create B.int64 n in
    for i = 0 to n - 1 do
      let t =
        A.unsafe_get cond i <> 0
        && match cvalid with None -> true | Some cv -> A.unsafe_get cv i <> 0
      in
      A.unsafe_set out i (if t then A.unsafe_get xs i else A.unsafe_get ys i)
    done;
    Some (Column.of_ints ?validity:(make_validity ()) out)
  in
  match (Column.data x, Column.data y) with
  | Column.Ints32 xs, Column.Ints32 ys ->
      let out = B.create B.int32 n in
      for i = 0 to n - 1 do
        let t =
          A.unsafe_get cond i <> 0
          &&
          match cvalid with
          | None -> true
          | Some cv -> A.unsafe_get cv i <> 0
        in
        A.unsafe_set out i (if t then A.unsafe_get xs i else A.unsafe_get ys i)
      done;
      Some (Column.of_ints32 ?validity:(make_validity ()) out)
  | Column.Ints xs, Column.Ints ys -> if_ints64 xs ys
  | Column.Ints xs, Column.Ints32 _ -> if_ints64 xs (ints y)
  | Column.Ints32 _, Column.Ints ys -> if_ints64 (ints x) ys
  | Column.Floats xs, Column.Floats ys ->
      let out = B.create B.float64 n in
      for i = 0 to n - 1 do
        let t =
          A.unsafe_get cond i <> 0
          &&
          match cvalid with
          | None -> true
          | Some cv -> A.unsafe_get cv i <> 0
        in
        A.unsafe_set out i (if t then A.unsafe_get xs i else A.unsafe_get ys i)
      done;
      Some (Column.of_floats ?validity:(make_validity ()) out)
  | Column.Bools xs, Column.Bools ys ->
      let out = B.create B.uint8 n in
      for i = 0 to n - 1 do
        let t =
          A.unsafe_get cond i <> 0
          &&
          match cvalid with
          | None -> true
          | Some cv -> A.unsafe_get cv i <> 0
        in
        let raw = if t then A.unsafe_get xs i else A.unsafe_get ys i in
        A.unsafe_set out i (if raw <> 0 then 1 else 0)
      done;
      Some (Column.of_bools ?validity:(make_validity ()) out)
  | ( Column.Strings { codes = xs; dict = xd },
      Column.Strings { codes = ys; dict = yd } )
    when xd == yd ->
      let out = B.create B.int32 n in
      for i = 0 to n - 1 do
        let t =
          A.unsafe_get cond i <> 0
          &&
          match cvalid with
          | None -> true
          | Some cv -> A.unsafe_get cv i <> 0
        in
        A.unsafe_set out i (if t then A.unsafe_get xs i else A.unsafe_get ys i)
      done;
      Some (Column.of_codes ?validity:(make_validity ()) xd out)
  | _ -> None

(* Vectorized [list_append] for int lists (the hot path in routing edge assembly). *)
let list_append_typed (type a) n (cl : a list Column.t) (cx : a Column.t) :
    a list Column.t option =
  match (Column.data cl, Column.data cx) with
  | Column.Lists { offsets; values }, Column.Ints32 xs -> (
      match Column.data values with
      | Column.Ints32 elts ->
          let validity =
            and_validity n (Column.validity cl) (Column.validity cx)
          in
          let out_off = B.create B.int64 (n + 1) in
          A.unsafe_set out_off 0 0L;
          let total = ref 0 in
          for i = 0 to n - 1 do
            let ok =
              match validity with
              | None -> true
              | Some v -> A.unsafe_get v i <> 0
            in
            if ok then begin
              let lo = Int64.to_int (A.unsafe_get offsets i)
              and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
              total := !total + (hi - lo) + 1
            end;
            A.unsafe_set out_off (i + 1) (Int64.of_int !total)
          done;
          let out_elts = B.create B.int32 !total in
          let p = ref 0 in
          for i = 0 to n - 1 do
            let ok =
              match validity with
              | None -> true
              | Some v -> A.unsafe_get v i <> 0
            in
            if ok then begin
              let lo = Int64.to_int (A.unsafe_get offsets i)
              and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
              let len = hi - lo in
              if len < 32 then
                for k = 0 to len - 1 do
                  A.unsafe_set out_elts (!p + k) (A.unsafe_get elts (lo + k))
                done
              else A.blit (A.sub elts lo len) (A.sub out_elts !p len);
              A.unsafe_set out_elts (!p + len) (A.unsafe_get xs i);
              p := !p + len + 1
            end
          done;
          Some (Column.of_offsets ?validity out_off (Column.of_ints32 out_elts))
      | Column.Ints elts ->
          let validity =
            and_validity n (Column.validity cl) (Column.validity cx)
          in
          let out_off = B.create B.int64 (n + 1) in
          A.unsafe_set out_off 0 0L;
          let total = ref 0 in
          for i = 0 to n - 1 do
            let ok =
              match validity with
              | None -> true
              | Some v -> A.unsafe_get v i <> 0
            in
            if ok then begin
              let lo = Int64.to_int (A.unsafe_get offsets i)
              and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
              total := !total + (hi - lo) + 1
            end;
            A.unsafe_set out_off (i + 1) (Int64.of_int !total)
          done;
          let out_elts = B.create B.int64 !total in
          let p = ref 0 in
          for i = 0 to n - 1 do
            let ok =
              match validity with
              | None -> true
              | Some v -> A.unsafe_get v i <> 0
            in
            if ok then begin
              let lo = Int64.to_int (A.unsafe_get offsets i)
              and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
              let len = hi - lo in
              if len < 32 then
                for k = 0 to len - 1 do
                  A.unsafe_set out_elts (!p + k) (A.unsafe_get elts (lo + k))
                done
              else A.blit (A.sub elts lo len) (A.sub out_elts !p len);
              A.unsafe_set out_elts (!p + len)
                (Int64.of_int32 (A.unsafe_get xs i));
              p := !p + len + 1
            end
          done;
          Some (Column.of_offsets ?validity out_off (Column.of_ints out_elts)))
  | Column.Lists { offsets; values }, Column.Ints xs ->
      let elts = Column.to_int64s values in
      let validity = and_validity n (Column.validity cl) (Column.validity cx) in
      let out_off = B.create B.int64 (n + 1) in
      A.unsafe_set out_off 0 0L;
      let total = ref 0 in
      for i = 0 to n - 1 do
        let ok =
          match validity with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        if ok then begin
          let lo = Int64.to_int (A.unsafe_get offsets i)
          and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
          total := !total + (hi - lo) + 1
        end;
        A.unsafe_set out_off (i + 1) (Int64.of_int !total)
      done;
      let out_elts = B.create B.int64 !total in
      let p = ref 0 in
      for i = 0 to n - 1 do
        let ok =
          match validity with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        if ok then begin
          let lo = Int64.to_int (A.unsafe_get offsets i)
          and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
          let len = hi - lo in
          if len < 32 then
            for k = 0 to len - 1 do
              A.unsafe_set out_elts (!p + k) (A.unsafe_get elts (lo + k))
            done
          else A.blit (A.sub elts lo len) (A.sub out_elts !p len);
          A.unsafe_set out_elts (!p + len) (A.unsafe_get xs i);
          p := !p + len + 1
        end
      done;
      Some (Column.of_offsets ?validity out_off (Column.of_ints out_elts))
  | _ -> None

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
      | Scalar (Some p), Scalar (Some q) ->
          Scalar (Some (Eval_ref.float_op op p q))
      | x, y ->
          let cx = column Type.Float n x and cy = column Type.Float n y in
          let validity =
            and_validity n (Column.validity cx) (Column.validity cy)
          in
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
      | Scalar v -> Scalar (Some (Option.is_none v))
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
      | Col c when Option.is_none (Column.validity c) -> Col c
      | Col c as xv -> (
          let yv = go b y in
          match coalesce_typed n c yv with
          | Some res -> Col res
          | None -> generic2 b ty xv ty yv (fun x y -> Coalesce (x, y))))
  | If (c, x, y) -> (
      let ty = Rexpr.ty x in
      match go b c with
      | Scalar (Some true) -> go b x
      | Scalar (Some false | None) -> go b y
      | Col cc -> (
          let x = column ty n (go b x) and y = column ty n (go b y) in
          match if_typed n cc x y with
          | Some res -> Col res
          | None ->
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
                  &&
                  match valid with
                  | None -> true
                  | Some v -> A.unsafe_get v i <> 0
                in
                Column.Builder.add_from out (if t then x else y) i
              done;
              Col (Column.Builder.finish out)))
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
                  (Int64.sub
                     (A.unsafe_get offsets (i + 1))
                     (A.unsafe_get offsets i))
              done;
              Col (Column.of_ints ?validity:(Column.validity c) out)))
  | List_min x -> list_extremum b ~min:true x
  | List_max x -> list_extremum b ~min:false x
  | List_append (l, x) -> (
      let tl = Rexpr.ty l and tx = Rexpr.ty x in
      let vl = go b l and vx = go b x in
      match (vl, vx) with
      | Scalar None, _ | _, Scalar None -> Scalar None
      | _ -> (
          let cl = column tl n vl and cx = column tx n vx in
          match list_append_typed n cl cx with
          | Some res -> Col res
          | None ->
              generic2 b tl (Col cl) tx (Col cx) (fun l x -> List_append (l, x))
          ))
  | Func { ret; args; f; _ } -> Col (func b ret args f)

and int_op : Batch.t -> Expr.int_op -> int v -> int v -> int v =
 fun b op x y ->
  let n = b.Batch.length in
  match (x, y) with
  | Scalar None, _ | _, Scalar None -> Scalar None
  | Scalar (Some p), Scalar (Some q) -> Scalar (Eval_ref.int_op op p q)
  | Col cx, Scalar (Some k)
    when (match op with Expr.Div | Expr.Mod -> false | _ -> true) || k <> 0 ->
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
      | Column.Ints32 x, _ -> Col (cmp_int32_const op n x k validity)
      | Column.Strings { codes; dict }, (Eq | Ne) ->
          let k = dict_find_cached dict k in
          Col
            (codes_equal
               ~equal:(match op with Eq -> true | _ -> false)
               n codes k validity)
      | _ -> generic2 b ty x ty y (fun x y -> Compare (op, x, y)))
  | Col cx, Col cy -> (
      let validity = and_validity n (Column.validity cx) (Column.validity cy) in
      match (Column.data cx, Column.data cy, op) with
      | Column.Ints p, Column.Ints q, _ -> Col (cmp_ints op n p q validity)
      | Column.Ints32 p, Column.Ints32 q, _ ->
          Col (cmp_ints32 op n p q validity)
      | Column.Ints p, Column.Ints32 _, _ ->
          Col (cmp_ints op n p (ints cy) validity)
      | Column.Ints32 _, Column.Ints q, _ ->
          Col (cmp_ints op n (ints cx) q validity)
      | Column.Floats p, Column.Floats q, _ ->
          Col (cmp_floats op n p q validity)
      | Column.Bools p, Column.Bools q, _ -> Col (cmp_bools op n p q validity)
      | Column.Strings p, Column.Strings q, (Eq | Ne) when p.dict == q.dict ->
          Col
            (codes_equal_cols
               ~equal:(match op with Eq -> true | _ -> false)
               n p.codes q.codes validity)
      | _ -> generic2 b ty x ty y (fun x y -> Compare (op, x, y)))

(* Three-valued [&&] and [||]: [false && null] is [false], [true || null] is [true]. *)
and logic : Batch.t -> is_and:bool -> bool v -> bool v -> bool v =
 fun b ~is_and x y ->
  let n = b.Batch.length in
  let absorbing = not is_and (* false for &&, true for || *) in
  match (x, y) with
  | Scalar (Some v), other | other, Scalar (Some v) ->
      if Bool.equal v absorbing then Scalar (Some absorbing) else other
  | Scalar None, Scalar None -> Scalar None
  | x, y -> (
      let cx = column Type.Bool n x and cy = column Type.Bool n y in
      let px = bools cx and py = bools cy in
      let out = B.create B.uint8 n in
      match (Column.validity cx, Column.validity cy) with
      | None, None ->
          ignore
            (Engine_kernels.Active.bool_logic ~is_and ~px ~vx:None ~py ~vy:None
               ~out ~valid_out:None ~len:n);
          Col (Column.of_bools out)
      | vx, vy ->
          let valid = B.create B.uint8 n in
          let has_null =
            Engine_kernels.Active.bool_logic ~is_and ~px ~vx ~py ~vy ~out
              ~valid_out:(Some valid) ~len:n
          in
          Col
            (if has_null then Column.of_bools ~validity:valid out
             else Column.of_bools out))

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
          | Column.Ints32 elts ->
              let out = B.create B.int32 n and valid = B.create B.uint8 n in
              let has_null = ref false in
              for i = 0 to n - 1 do
                let lo = Int64.to_int (A.unsafe_get offsets i)
                and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
                let ok = hi > lo && not (Column.is_null c i) in
                if not ok then begin
                  has_null := true;
                  A.unsafe_set out i 0l;
                  A.unsafe_set valid i 0
                end
                else begin
                  let m = ref (Int32.to_int (A.unsafe_get elts lo)) in
                  for k = lo + 1 to hi - 1 do
                    let e = Int32.to_int (A.unsafe_get elts k) in
                    if (min && e < !m) || ((not min) && e > !m) then m := e
                  done;
                  A.unsafe_set out i (Int32.of_int !m);
                  A.unsafe_set valid i 1
                end
              done;
              Col
                (Column.of_ints32
                   ?validity:(if !has_null then Some valid else None)
                   out)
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
              Col
                (Column.of_ints
                   ?validity:(if !has_null then Some valid else None)
                   out)
          | _ -> generic v))

(* User functions: arguments evaluated as columns, then [f] applied at each selected row
   where no argument is null, values read without options. *)
and func : type f r. Batch.t -> r Type.t -> (f, r) Rexpr.args -> f -> r Column.t
    =
 fun b ret args f ->
  let n = b.length in
  (* Fast path: 1-arg [string -> bool] over a dictionary column memoized by dict code. *)
  match (ret, args) with
  | Type.Bool, Rexpr.Arg (arg_expr, Rexpr.Nil) -> (
      match Rexpr.ty arg_expr with
      | Type.String -> (
          let cx = column Type.String n (go b arg_expr) in
          match Column.data cx with
          | Column.Strings { codes; dict } -> (
              let cache = get_str_bool_cache f dict in
              let c_codes = cache.sb_codes and c_vals = cache.sb_vals in
              let out = B.create B.uint8 n in
              let eval_code code =
                let slot = code land (str_bool_slots - 1) in
                if Array.unsafe_get c_codes slot = code then
                  Array.unsafe_get c_vals slot
                else begin
                  let v = f (Dict.get dict code) in
                  Array.unsafe_set c_codes slot code;
                  Array.unsafe_set c_vals slot v;
                  v
                end
              in
              match (b.selection, Column.validity cx) with
              | None, None ->
                  for i = 0 to n - 1 do
                    let v = eval_code (Int32.to_int (A.unsafe_get codes i)) in
                    A.unsafe_set out i (if v then 1 else 0)
                  done;
                  Column.of_bools out
              | None, Some vx ->
                  let valid = B.create B.uint8 n and has_null = ref false in
                  for i = 0 to n - 1 do
                    if A.unsafe_get vx i <> 0 then begin
                      let v = eval_code (Int32.to_int (A.unsafe_get codes i)) in
                      A.unsafe_set out i (if v then 1 else 0);
                      A.unsafe_set valid i 1
                    end
                    else begin
                      A.unsafe_set out i 0;
                      A.unsafe_set valid i 0;
                      has_null := true
                    end
                  done;
                  Column.of_bools
                    ?validity:(if !has_null then Some valid else None)
                    out
              | Some sel, vx ->
                  let valid = B.create B.uint8 n in
                  A.fill out 0;
                  A.fill valid 0;
                  let m = A.dim sel in
                  let all_valid = ref (m = n) in
                  for k = 0 to m - 1 do
                    let i = Int32.to_int (A.unsafe_get sel k) in
                    let ok =
                      match vx with
                      | None -> true
                      | Some v -> A.unsafe_get v i <> 0
                    in
                    if ok then begin
                      let v = eval_code (Int32.to_int (A.unsafe_get codes i)) in
                      A.unsafe_set out i (if v then 1 else 0);
                      A.unsafe_set valid i 1
                    end
                    else all_valid := false
                  done;
                  Column.of_bools
                    ?validity:(if !all_valid then None else Some valid)
                    out))
      | _ -> func_generic b ret args f)
  | Type.Int, Rexpr.Arg (e0, Rexpr.Arg (e1, Rexpr.Nil)) -> (
      match (Rexpr.ty e0, Rexpr.ty e1) with
      | Type.Int, Type.Int -> (
          let c0 = column Type.Int n (go b e0)
          and c1 = column Type.Int n (go b e1) in
          let v0 = Column.validity c0 and v1 = Column.validity c1 in
          match (b.selection, v0, v1) with
          | None, None, None ->
              if Stdlib.( == ) f K.hilbert_of_lon_lat then (
                let out = B.create B.int64 n in
                (match (Column.data c0, Column.data c1) with
                | Column.Ints32 a0, Column.Ints32 a1 ->
                    if
                      not
                        (K.hilbert_of_lon_lat_i32_batch ~lons:a0 ~lats:a1
                           ~dst:out ~len:n)
                    then
                      for i = 0 to n - 1 do
                        A.unsafe_set out i
                          (Int64.of_int
                             (f
                                (Int32.to_int (A.unsafe_get a0 i))
                                (Int32.to_int (A.unsafe_get a1 i))))
                      done
                | Column.Ints a0, Column.Ints a1 ->
                    if
                      not
                        (K.hilbert_of_lon_lat_i64_batch ~lons:a0 ~lats:a1
                           ~dst:out ~len:n)
                    then
                      for i = 0 to n - 1 do
                        A.unsafe_set out i
                          (Int64.of_int
                             (f
                                (Int64.to_int (A.unsafe_get a0 i))
                                (Int64.to_int (A.unsafe_get a1 i))))
                      done
                | Column.Ints32 a0, Column.Ints a1 ->
                    for i = 0 to n - 1 do
                      A.unsafe_set out i
                        (Int64.of_int
                           (f
                              (Int32.to_int (A.unsafe_get a0 i))
                              (Int64.to_int (A.unsafe_get a1 i))))
                    done
                | Column.Ints a0, Column.Ints32 a1 ->
                    for i = 0 to n - 1 do
                      A.unsafe_set out i
                        (Int64.of_int
                           (f
                              (Int64.to_int (A.unsafe_get a0 i))
                              (Int32.to_int (A.unsafe_get a1 i))))
                    done);
                Column.of_ints out)
              else begin
                let out = Column.Builder.create ~capacity:n Type.Int in
                (match (Column.data c0, Column.data c1) with
                | Column.Ints32 a0, Column.Ints32 a1 ->
                    for i = 0 to n - 1 do
                      Column.Builder.add_int out
                        (f
                           (Int32.to_int (A.unsafe_get a0 i))
                           (Int32.to_int (A.unsafe_get a1 i)))
                    done
                | Column.Ints a0, Column.Ints a1 ->
                    for i = 0 to n - 1 do
                      Column.Builder.add_int out
                        (f
                           (Int64.to_int (A.unsafe_get a0 i))
                           (Int64.to_int (A.unsafe_get a1 i)))
                    done
                | Column.Ints32 a0, Column.Ints a1 ->
                    for i = 0 to n - 1 do
                      Column.Builder.add_int out
                        (f
                           (Int32.to_int (A.unsafe_get a0 i))
                           (Int64.to_int (A.unsafe_get a1 i)))
                    done
                | Column.Ints a0, Column.Ints32 a1 ->
                    for i = 0 to n - 1 do
                      Column.Builder.add_int out
                        (f
                           (Int64.to_int (A.unsafe_get a0 i))
                           (Int32.to_int (A.unsafe_get a1 i)))
                    done);
                Column.Builder.finish out
              end
          | None, None, Some v1 -> (
              let valid = B.create B.uint8 n in
              let has_null = ref false in
              let lo32 = Int32.to_int Int32.min_int
              and hi32 = Int32.to_int Int32.max_int in
              let run get0 get1 =
                let out32 = B.create B.int32 n in
                let i = ref 0 in
                let overflow = ref false in
                while !i < n && not !overflow do
                  let idx = !i in
                  if A.unsafe_get v1 idx <> 0 then begin
                    let y = f (get0 idx) (get1 idx) in
                    if y >= lo32 && y <= hi32 then begin
                      A.unsafe_set out32 idx (Int32.of_int y);
                      A.unsafe_set valid idx 1;
                      incr i
                    end
                    else overflow := true
                  end
                  else begin
                    A.unsafe_set out32 idx 0l;
                    A.unsafe_set valid idx 0;
                    has_null := true;
                    incr i
                  end
                done;
                if not !overflow then
                  Column.of_ints32
                    ?validity:(if !has_null then Some valid else None)
                    out32
                else begin
                  let out64 = B.create B.int64 n in
                  for k = 0 to !i - 1 do
                    A.unsafe_set out64 k
                      (Int64.of_int (Int32.to_int (A.unsafe_get out32 k)))
                  done;
                  ignore (B.try_destroy out32);
                  for k = !i to n - 1 do
                    if A.unsafe_get v1 k <> 0 then begin
                      A.unsafe_set out64 k (Int64.of_int (f (get0 k) (get1 k)));
                      A.unsafe_set valid k 1
                    end
                    else begin
                      A.unsafe_set out64 k 0L;
                      A.unsafe_set valid k 0;
                      has_null := true
                    end
                  done;
                  Column.of_ints
                    ?validity:(if !has_null then Some valid else None)
                    out64
                end
              in
              match (Column.data c0, Column.data c1) with
              | Column.Ints32 a0, Column.Ints32 a1 ->
                  run
                    (fun i -> Int32.to_int (A.unsafe_get a0 i))
                    (fun i -> Int32.to_int (A.unsafe_get a1 i))
              | Column.Ints a0, Column.Ints a1 ->
                  run
                    (fun i -> Int64.to_int (A.unsafe_get a0 i))
                    (fun i -> Int64.to_int (A.unsafe_get a1 i))
              | Column.Ints32 a0, Column.Ints a1 ->
                  run
                    (fun i -> Int32.to_int (A.unsafe_get a0 i))
                    (fun i -> Int64.to_int (A.unsafe_get a1 i))
              | Column.Ints a0, Column.Ints32 a1 ->
                  run
                    (fun i -> Int64.to_int (A.unsafe_get a0 i))
                    (fun i -> Int32.to_int (A.unsafe_get a1 i)))
          | None, _, _ ->
              let g0 = Column.getter c0 and g1 = Column.getter c1 in
              let[@inline always] ok (v : B.uint8s option) i =
                match v with
                | None -> true
                | Some buf -> A.unsafe_get buf i <> 0
              in
              let out = Column.Builder.create ~capacity:n Type.Int in
              for i = 0 to n - 1 do
                if ok v0 i && ok v1 i then
                  Column.Builder.add_int out (f (g0 i) (g1 i))
                else Column.Builder.add_null out
              done;
              Column.Builder.finish out
          | Some _, _, _ ->
              let g0 = Column.getter c0 and g1 = Column.getter c1 in
              let[@inline always] ok (v : B.uint8s option) i =
                match v with
                | None -> true
                | Some buf -> A.unsafe_get buf i <> 0
              in
              let active = Batch.active b in
              let out = Column.Builder.create ~capacity:n Type.Int in
              for i = 0 to n - 1 do
                if Array.unsafe_get active i && ok v0 i && ok v1 i then
                  Column.Builder.add_int out (f (g0 i) (g1 i))
                else Column.Builder.add_null out
              done;
              Column.Builder.finish out)
      | _ -> func_generic b ret args f)
  | _ -> func_generic b ret args f

and func_generic : type f r.
    Batch.t -> r Type.t -> (f, r) Rexpr.args -> f -> r Column.t =
 fun b ret args f ->
  let n = b.length in
  let cols = columns b args in
  (* Fast path helper: runs [call i] for each row [0..n-1] without validity checks when
     there is no selection and no argument column has nulls. *)
  let[@inline always] run_dense (type r) (ret : r Type.t) (call : int -> r) :
      r Column.t =
    match ret with
    | Type.Int ->
        let out = Column.Builder.create ~capacity:n Type.Int in
        for i = 0 to n - 1 do
          Column.Builder.add_int out (call i)
        done;
        Column.Builder.finish out
    | Type.Float ->
        let buf = B.create B.float64 n in
        for i = 0 to n - 1 do
          A.unsafe_set buf i (call i)
        done;
        Column.of_floats buf
    | Type.Bool ->
        let buf = B.create B.uint8 n in
        for i = 0 to n - 1 do
          A.unsafe_set buf i (if call i then 1 else 0)
        done;
        Column.of_bools buf
    | Type.String ->
        let out = Column.Builder.create ~capacity:n Type.String in
        for i = 0 to n - 1 do
          Column.Builder.add_string out (call i)
        done;
        Column.Builder.finish out
    | Type.List _ ->
        let out = Column.Builder.create ~capacity:n ret in
        for i = 0 to n - 1 do
          Column.Builder.add out (call i)
        done;
        Column.Builder.finish out
  in
  let[@inline always] col_ok (v : B.uint8s option) i =
    match v with None -> true | Some buf -> A.unsafe_get buf i <> 0
  in
  match cols with
  | Cons (c0, Nil) -> (
      let g0 = Column.getter c0 and v0 = Column.validity c0 in
      match (b.selection, v0) with
      | None, None -> run_dense ret (fun i -> f (g0 i))
      | None, Some bv0 ->
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if A.unsafe_get bv0 i <> 0 then Column.Builder.add out (f (g0 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out
      | Some _, _ ->
          let active = Batch.active b in
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if Array.unsafe_get active i && col_ok v0 i then
              Column.Builder.add out (f (g0 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out)
  | Cons (c0, Cons (c1, Nil)) -> (
      let g0 = Column.getter c0 and g1 = Column.getter c1 in
      let v0 = Column.validity c0 and v1 = Column.validity c1 in
      match (b.selection, v0, v1) with
      | None, None, None -> run_dense ret (fun i -> f (g0 i) (g1 i))
      | None, _, _ ->
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if col_ok v0 i && col_ok v1 i then
              Column.Builder.add out (f (g0 i) (g1 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out
      | Some _, _, _ ->
          let active = Batch.active b in
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if Array.unsafe_get active i && col_ok v0 i && col_ok v1 i then
              Column.Builder.add out (f (g0 i) (g1 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out)
  | Cons (c0, Cons (c1, Cons (c2, Nil))) -> (
      let g0 = Column.getter c0
      and g1 = Column.getter c1
      and g2 = Column.getter c2 in
      let v0 = Column.validity c0
      and v1 = Column.validity c1
      and v2 = Column.validity c2 in
      match (b.selection, v0, v1, v2) with
      | None, None, None, None ->
          run_dense ret (fun i -> f (g0 i) (g1 i) (g2 i))
      | None, _, _, _ ->
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if col_ok v0 i && col_ok v1 i && col_ok v2 i then
              Column.Builder.add out (f (g0 i) (g1 i) (g2 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out
      | Some _, _, _, _ ->
          let active = Batch.active b in
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if
              Array.unsafe_get active i && col_ok v0 i && col_ok v1 i
              && col_ok v2 i
            then Column.Builder.add out (f (g0 i) (g1 i) (g2 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out)
  | Cons (c0, Cons (c1, Cons (c2, Cons (c3, Nil)))) -> (
      let g0 = Column.getter c0 and g1 = Column.getter c1 in
      let g2 = Column.getter c2 and g3 = Column.getter c3 in
      let v0 = Column.validity c0 and v1 = Column.validity c1 in
      let v2 = Column.validity c2 and v3 = Column.validity c3 in
      match (b.selection, v0, v1, v2, v3) with
      | None, None, None, None, None ->
          run_dense ret (fun i -> f (g0 i) (g1 i) (g2 i) (g3 i))
      | None, _, _, _, _ ->
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if col_ok v0 i && col_ok v1 i && col_ok v2 i && col_ok v3 i then
              Column.Builder.add out (f (g0 i) (g1 i) (g2 i) (g3 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out
      | Some _, _, _, _, _ ->
          let active = Batch.active b in
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if
              Array.unsafe_get active i && col_ok v0 i && col_ok v1 i
              && col_ok v2 i && col_ok v3 i
            then Column.Builder.add out (f (g0 i) (g1 i) (g2 i) (g3 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out)
  | Cons (c0, Cons (c1, Cons (c2, Cons (c3, Cons (c4, Nil))))) -> (
      let g0 = Column.getter c0
      and g1 = Column.getter c1
      and g2 = Column.getter c2 in
      let g3 = Column.getter c3 and g4 = Column.getter c4 in
      let v0 = Column.validity c0
      and v1 = Column.validity c1
      and v2 = Column.validity c2 in
      let v3 = Column.validity c3 and v4 = Column.validity c4 in
      match (b.selection, v0, v1, v2, v3, v4) with
      | None, None, None, None, None, None ->
          run_dense ret (fun i -> f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i))
      | None, _, _, _, _, _ ->
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if
              col_ok v0 i && col_ok v1 i && col_ok v2 i && col_ok v3 i
              && col_ok v4 i
            then Column.Builder.add out (f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out
      | Some _, _, _, _, _, _ ->
          let active = Batch.active b in
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if
              Array.unsafe_get active i && col_ok v0 i && col_ok v1 i
              && col_ok v2 i && col_ok v3 i && col_ok v4 i
            then Column.Builder.add out (f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out)
  | Cons (c0, Cons (c1, Cons (c2, Cons (c3, Cons (c4, Cons (c5, Nil)))))) -> (
      let g0 = Column.getter c0
      and g1 = Column.getter c1
      and g2 = Column.getter c2 in
      let g3 = Column.getter c3
      and g4 = Column.getter c4
      and g5 = Column.getter c5 in
      let v0 = Column.validity c0
      and v1 = Column.validity c1
      and v2 = Column.validity c2 in
      let v3 = Column.validity c3
      and v4 = Column.validity c4
      and v5 = Column.validity c5 in
      match (b.selection, v0, v1, v2, v3, v4, v5) with
      | None, None, None, None, None, None, None ->
          run_dense ret (fun i -> f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i) (g5 i))
      | None, _, _, _, _, _, _ ->
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if
              col_ok v0 i && col_ok v1 i && col_ok v2 i && col_ok v3 i
              && col_ok v4 i && col_ok v5 i
            then
              Column.Builder.add out
                (f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i) (g5 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out
      | Some _, _, _, _, _, _, _ ->
          let active = Batch.active b in
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if
              Array.unsafe_get active i && col_ok v0 i && col_ok v1 i
              && col_ok v2 i && col_ok v3 i && col_ok v4 i && col_ok v5 i
            then
              Column.Builder.add out
                (f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i) (g5 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out)
  | Cons
      (c0, Cons (c1, Cons (c2, Cons (c3, Cons (c4, Cons (c5, Cons (c6, Nil)))))))
    -> (
      let g0 = Column.getter c0
      and g1 = Column.getter c1
      and g2 = Column.getter c2 in
      let g3 = Column.getter c3
      and g4 = Column.getter c4
      and g5 = Column.getter c5 in
      let g6 = Column.getter c6 in
      let v0 = Column.validity c0
      and v1 = Column.validity c1
      and v2 = Column.validity c2 in
      let v3 = Column.validity c3
      and v4 = Column.validity c4
      and v5 = Column.validity c5 in
      let v6 = Column.validity c6 in
      match (b.selection, v0, v1, v2, v3, v4, v5, v6) with
      | None, None, None, None, None, None, None, None ->
          run_dense ret (fun i ->
              f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i) (g5 i) (g6 i))
      | None, _, _, _, _, _, _, _ ->
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if
              col_ok v0 i && col_ok v1 i && col_ok v2 i && col_ok v3 i
              && col_ok v4 i && col_ok v5 i && col_ok v6 i
            then
              Column.Builder.add out
                (f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i) (g5 i) (g6 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out
      | Some _, _, _, _, _, _, _, _ ->
          let active = Batch.active b in
          let out = Column.Builder.create ~capacity:n ret in
          for i = 0 to n - 1 do
            if
              Array.unsafe_get active i && col_ok v0 i && col_ok v1 i
              && col_ok v2 i && col_ok v3 i && col_ok v4 i && col_ok v5 i
              && col_ok v6 i
            then
              Column.Builder.add out
                (f (g0 i) (g1 i) (g2 i) (g3 i) (g4 i) (g5 i) (g6 i))
            else Column.Builder.add_null out
          done;
          Column.Builder.finish out)
  | _ ->
      let out = Column.Builder.create ~capacity:n ret in
      (match b.selection with
      | None ->
          for i = 0 to n - 1 do
            if valid cols i then Column.Builder.add out (apply cols f i)
            else Column.Builder.add_null out
          done
      | Some _ ->
          let active = Batch.active b in
          for i = 0 to n - 1 do
            if Array.unsafe_get active i && valid cols i then
              Column.Builder.add out (apply cols f i)
            else Column.Builder.add_null out
          done);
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
  match cols with
  | Nil -> true
  | Cons (c, rest) -> (not (Column.is_null c i)) && valid rest i

and apply : type f r. (f, r) cols -> f -> int -> r =
 fun cols f i ->
  match cols with
  | Nil -> f
  | Cons (c, rest) -> apply rest (f (Column.get c i)) i

let eval e b =
  match go b e with Col c -> c | Scalar v -> constant (Rexpr.ty e) b.length v

let filter pred (b : Batch.t) =
  match go b pred with
  | Scalar (Some true) -> if Batch.rows b > 0 then Some b else None
  | Scalar (Some false | None) -> None
  | Col c ->
      let rows = Batch.rows b in
      let sel = B.create B.int32 rows in
      let k =
        Engine_kernels.Active.filter_indices ~cond:(bools c)
          ~valid:(Column.validity c) ~sel:b.selection ~len:rows ~out_sel:sel
      in
      if k = 0 then None
      else if k = b.length then Some { b with selection = None }
      else Some { b with selection = Some (B.sub sel ~pos:0 ~len:k) }
