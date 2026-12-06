type table_id = { id : int; table : string }
type 'a column_ref = { table : table_id; name : string; ty : 'a Type.t; index : int }
type int_op = Add | Sub | Mul | Div | Mod
type float_op = Fadd | Fsub | Fmul | Fdiv
type cmp = Eq | Ne | Lt | Le | Gt | Ge
type record = Record

type _ t =
  | Const : 'a Type.t * 'a -> 'a t
  | Null : 'a Type.t -> 'a t
  | Column : 'a column_ref -> 'a t
  | Name : string * 'a Type.t option -> 'a t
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
  | Agg : 'a agg -> 'a t
  | Win : 'a win -> 'a t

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

and record_udf = {
  r_name : string;
  origin : table_id;
  outputs : (string * Type.any) list;
  r_inputs : any list;
  r_f : group -> record_out -> unit;
}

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

let rec static_type : type a. a t -> a Type.t option = function
  | Const (ty, _) -> Some ty
  | Null ty -> Some ty
  | Column c -> Some c.ty
  | Name (_, ty) -> ty
  | As (_, e) -> static_type e
  | Int_op _ -> Some Type.Int
  | Int_of_bool _ -> Some Type.Int
  | List_length _ -> Some Type.Int
  | Float_op _ -> Some Type.Float
  | Float_of_int _ -> Some Type.Float
  | Compare _ -> Some Type.Bool
  | And _ -> Some Type.Bool
  | Or _ -> Some Type.Bool
  | Not _ -> Some Type.Bool
  | Is_null _ -> Some Type.Bool
  | Coalesce (a, b) | If (_, a, b) -> (
      match static_type a with Some ty -> Some ty | None -> static_type b)
  | List_min l | List_max l -> (
      match static_type l with Some (Type.List ty) -> Some ty | None -> None)
  | List_append (l, x) -> (
      match static_type l with
      | Some ty -> Some ty
      | None -> Option.map (fun ty -> Type.List ty) (static_type x))
  | Func { ret; _ } -> Some ret
  | Agg a -> (
      match a with
      | Count -> Some Type.Int
      | Sum _ -> Some Type.Int
      | Xor _ -> Some Type.Int
      | Sum_float _ -> Some Type.Float
      | Min e | Max e | First e | Last e -> static_type e
      | List e -> Option.map (fun ty -> Type.List ty) (static_type e)
      | Udf { ret; _ } -> Some ret
      | Udf_record _ -> None)
  | Win w -> (
      match w with
      | Index -> Some Type.Int
      | Running_sum _ -> Some Type.Int
      | Running_count _ -> Some Type.Int
      | Is_first -> Some Type.Bool
      | Is_last -> Some Type.Bool
      | Lag e | Lead e -> static_type e)

let rec strip : type a. a t -> any = function As (_, e) -> strip e | e -> Any e

let same_ref a b =
  Obj.repr a == Obj.repr b
  ||
  match (strip a, strip b) with
  | Any (Column c), Any (Column d) -> c.table.id = d.table.id && c.index = d.index
  | Any (Name (n, _)), Any (Name (m, _)) -> n = m
  | _ -> false

let cmp_name = function
  | Eq -> "="
  | Ne -> "<>"
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="

let rec describe : type a. a t -> string = function
  | Const (Type.String, v) -> Printf.sprintf "%S" v
  | Const (ty, v) -> Value.to_string (Value.of_typed ty v)
  | Null _ -> "null"
  | Column c -> c.table.table ^ "." ^ c.name
  | Name (n, _) -> Printf.sprintf "col %S" n
  | As (n, e) -> Printf.sprintf "%s as %s" (describe e) n
  | Int_op _ | Float_op _ | And _ | Or _ | Not _ -> "an arithmetic or boolean expression"
  | Compare (op, a, b) ->
      Printf.sprintf "(%s %s %s)" (describe a) (cmp_name op) (describe b)
  | Is_null e -> Printf.sprintf "is_null(%s)" (describe e)
  | Coalesce _ -> "coalesce(...)"
  | If _ -> "if_(...)"
  | Float_of_int e -> Printf.sprintf "to_float(%s)" (describe e)
  | Int_of_bool e -> Printf.sprintf "to_int(%s)" (describe e)
  | List_length e -> Printf.sprintf "list_length(%s)" (describe e)
  | List_min e -> Printf.sprintf "list_min(%s)" (describe e)
  | List_max e -> Printf.sprintf "list_max(%s)" (describe e)
  | List_append (l, x) -> Printf.sprintf "list_append(%s, %s)" (describe l) (describe x)
  | Win w -> win_describe w
  | Func { name; _ } -> name ^ "(...)"
  | Agg (Udf { name; _ }) -> "Agg.udf " ^ name
  | Agg (Udf_record { r_name; _ }) -> "Agg.udf_record " ^ r_name
  | Agg a -> (
      match agg_arg a with
      | Some (Any e) -> agg_name a ^ "(" ^ describe e ^ ")"
      | None -> agg_name a)

and win_describe : type a. a win -> string = function
  | Index -> "Win.index"
  | Is_first -> "Win.is_first"
  | Is_last -> "Win.is_last"
  | Running_sum { x; _ } -> Printf.sprintf "Win.running_sum(%s)" (describe x)
  | Running_count { cond; _ } -> Printf.sprintf "Win.running_count(%s)" (describe cond)
  | Lag e -> Printf.sprintf "Win.lag(%s)" (describe e)
  | Lead e -> Printf.sprintf "Win.lead(%s)" (describe e)

and agg_name : type a. a agg -> string = function
  | Count -> "Agg.count"
  | Sum _ -> "Agg.sum"
  | Xor _ -> "Agg.xor"
  | Sum_float _ -> "Agg.sum_float"
  | Min _ -> "Agg.min"
  | Max _ -> "Agg.max"
  | First _ -> "Agg.first"
  | Last _ -> "Agg.last"
  | List _ -> "Agg.list"
  | Udf _ -> "Agg.udf"
  | Udf_record _ -> "Agg.udf_record"

and agg_arg : type a. a agg -> any option = function
  | Count | Udf _ | Udf_record _ -> None
  | Sum e | Xor e -> Some (Any e)
  | Sum_float e -> Some (Any e)
  | Min e -> Some (Any e)
  | Max e -> Some (Any e)
  | First e -> Some (Any e)
  | Last e -> Some (Any e)
  | List e -> Some (Any e)

let strip_as : type a. a t -> a t = function As (_, e) -> e | e -> e

let ref_name : type a. a t -> string option = function
  | Column c -> Some c.name
  | Name (n, _) -> (
      match String.index_opt n '.' with
      | Some i -> Some (String.sub n (i + 1) (String.length n - i - 1))
      | None -> Some n)
  | _ -> None

let default_name : type a. a t -> string option = function
  | As (n, _) -> Some n
  | (Column _ | Name _) as e -> ref_name e
  | Agg Count -> Some "count"
  | Agg (Udf { name; _ }) -> Some name
  | Agg (Udf_record { r_name; _ }) -> Some r_name
  | Agg a -> (
      match agg_arg a with Some (Any e) -> ref_name (strip_as e) | None -> None)
  | Win Index -> Some "index"
  | Win Is_first -> Some "is_first"
  | Win Is_last -> Some "is_last"
  | _ -> None

let agg_prefixed_name : type a. a t -> string option = function
  | Agg (Count | Udf _ | Udf_record _) -> None
  | Agg a as e -> (
      match default_name e with
      | Some n ->
          let fn = agg_name a in
          let fn = String.sub fn 4 (String.length fn - 4) (* drop "Agg." *) in
          Some (fn ^ "_" ^ n)
      | None -> None)
  | _ -> None

(* ---- Outputs of a multi-output aggregate ---- *)

let record_out (r : record_udf) =
  let fields = Array.of_list r.outputs in
  {
    out_name = r.r_name;
    out_origin = r.origin;
    fields;
    slots = Array.make (Array.length fields) Unset;
  }

let reset_record_out (out : record_out) =
  Array.fill out.slots 0 (Array.length out.slots) Unset

let record_set : type a. record_out -> a t -> a option -> unit =
 fun out e v ->
  match e with
  | Column c when c.table.id = out.out_origin.id && c.index < Array.length out.slots -> (
      match v with
      | Some v -> Array.unsafe_set out.slots c.index (Set (c.ty, v))
      | None -> Array.unsafe_set out.slots c.index Unset)
  | _ ->
  let name =
    match e with
    | Column c when c.table.id = out.out_origin.id -> c.name
    | Name (n, _) -> n
    | _ -> (
        match strip e with
        | Any (Column c) when c.table.id = out.out_origin.id -> c.name
        | Any (Column c) ->
            Error.fail "Record.set (%s): %s.%s is not an output; the outputs are the columns of %s"
              out.out_name c.table.table c.name out.out_origin.table
        | Any (Name (n, _)) -> n
        | _ -> Error.fail "Record.set (%s): %s is not an output column" out.out_name (describe e))
  in
  let fields = out.fields in
  let n = Array.length fields in
  let rec find k =
    if k >= n then
      Error.fail "Record.set (%s): no output %s; the outputs are %s" out.out_name name
        (String.concat ", " (Array.to_list (Array.map fst fields)))
    else if fst (Array.unsafe_get fields k) = name then k
    else find (k + 1)
  in
  let k = find 0 in
  let (Type.Any declared) = snd (Array.unsafe_get fields k) in
  match static_type e with
  | None ->
      Error.fail "Record.set (%s): the type of %s is not known here; write col ~ty" out.out_name
        (describe e)
  | Some ty -> (
      match Type.equal ty declared with
      | None ->
          Error.fail "Record.set (%s): %s has type %s, used as %s" out.out_name name
            (Type.to_string declared) (Type.to_string ty)
      | Some Equal -> (
          match v with
          | Some v -> Array.unsafe_set out.slots k (Set (ty, v))
          | None -> Array.unsafe_set out.slots k Unset))

let record_set_int_array (out : record_out) (e : int list t) (arr : int array) =
  match e with
  | Column c when c.table.id = out.out_origin.id && c.index < Array.length out.slots ->
      Array.unsafe_set out.slots c.index (Set_int_array arr)
  | _ ->
  let name =
    match e with
    | Column c when c.table.id = out.out_origin.id -> c.name
    | Name (n, _) -> n
    | _ -> (
        match strip e with
        | Any (Column c) when c.table.id = out.out_origin.id -> c.name
        | Any (Column c) ->
            Error.fail "Record.set_int_array (%s): %s.%s is not an output; the outputs are the columns of %s"
              out.out_name c.table.table c.name out.out_origin.table
        | Any (Name (n, _)) -> n
        | _ -> Error.fail "Record.set_int_array (%s): %s is not an output column" out.out_name (describe e))
  in
  let fields = out.fields in
  let n = Array.length fields in
  let rec find k =
    if k >= n then
      Error.fail "Record.set_int_array (%s): no output %s; the outputs are %s" out.out_name name
        (String.concat ", " (Array.to_list (Array.map fst fields)))
    else if fst (Array.unsafe_get fields k) = name then k
    else find (k + 1)
  in
  let k = find 0 in
  let (Type.Any declared) = snd (Array.unsafe_get fields k) in
  match Type.equal (Type.List Type.Int) declared with
  | None ->
      Error.fail "Record.set_int_array (%s): %s has type %s, used as int list" out.out_name name
        (Type.to_string declared)
  | Some Equal -> Array.unsafe_set out.slots k (Set_int_array arr)

let record_set_from_slice (type a) (out : record_out) (e : a t) (slice : a Slice.t) (row : int) =
  let col, phys = Slice.column_and_row slice row in
  match e with
  | Column c when c.table.id = out.out_origin.id && c.index < Array.length out.slots ->
      Array.unsafe_set out.slots c.index (Set_from_slice (Column.ty col, col, phys))
  | _ ->
      let name =
        match e with
        | Column c when c.table.id = out.out_origin.id -> c.name
        | Name (n, _) -> n
        | _ -> (
            match strip e with
            | Any (Column c) when c.table.id = out.out_origin.id -> c.name
            | Any (Column c) ->
                Error.fail
                  "Record.copy_from (%s): %s.%s is not an output; the outputs are the columns of %s"
                  out.out_name c.table.table c.name out.out_origin.table
            | Any (Name (n, _)) -> n
            | _ -> Error.fail "Record.copy_from (%s): %s is not an output column" out.out_name (describe e))
      in
      let fields = out.fields in
      let n = Array.length fields in
      let rec find k =
        if k >= n then
          Error.fail "Record.copy_from (%s): no output %s; the outputs are %s" out.out_name name
            (String.concat ", " (Array.to_list (Array.map fst fields)))
        else if fst (Array.unsafe_get fields k) = name then k
        else find (k + 1)
      in
      let k = find 0 in
      let (Type.Any declared) = snd (Array.unsafe_get fields k) in
      match Type.equal (Column.ty col) declared with
      | None ->
          Error.fail "Record.copy_from (%s): %s has type %s, used as %s" out.out_name name
            (Type.to_string declared) (Type.to_string (Column.ty col))
      | Some Equal -> Array.unsafe_set out.slots k (Set_from_slice (Column.ty col, col, phys))
