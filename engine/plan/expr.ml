type table_id = { id : int; table : string }

type 'a column_ref = {
  table : table_id;
  name : string;
  ty : 'a Type.t;
  index : int;
}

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
  | Func : {
      name : string;
      ret : 'r Type.t;
      args : ('f, 'r) args;
      f : 'f;
    }
      -> 'r t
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

and slot =
  | Unset
  | Set : 'a Type.t * 'a -> slot
  | Set_float_array : float array -> slot
  | Set_slice_list : Slice.any -> slot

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
      | Has_peers -> Some Type.Bool
      | Lag e | Lead e -> static_type e)

let rec strip : type a. a t -> any = function
  | As (_, e) -> strip e
  | e -> Any e

let same_ref a b =
  Obj.repr a == Obj.repr b
  ||
  match (strip a, strip b) with
  | Any (Column c), Any (Column d) ->
      c.table.id = d.table.id && c.index = d.index
  | Any (Name (n, _)), Any (Name (m, _)) -> String.equal n m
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
  | Int_op _ | Float_op _ | And _ | Or _ | Not _ ->
      "an arithmetic or boolean expression"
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
  | List_append (l, x) ->
      Printf.sprintf "list_append(%s, %s)" (describe l) (describe x)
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
  | Has_peers -> "Win.has_peers"
  | Running_sum { x; _ } -> Printf.sprintf "Win.running_sum(%s)" (describe x)
  | Running_count { cond; _ } ->
      Printf.sprintf "Win.running_count(%s)" (describe cond)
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
      match agg_arg a with
      | Some (Any e) -> ref_name (strip_as e)
      | None -> None)
  | Win Index -> Some "index"
  | Win Is_first -> Some "is_first"
  | Win Is_last -> Some "is_last"
  | Win Has_peers -> Some "has_peers"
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

let dummy_col =
  Column.Any (Column.of_bools (Engine_buffer.create Engine_buffer.uint8 0))

let empty_ba32 = Engine_buffer.create Engine_buffer.int32 0

let record_out (r : record_udf) =
  let fields = Array.of_list r.outputs in
  let n = Array.length fields in
  {
    out_name = r.r_name;
    out_origin = r.origin;
    fields;
    tags = Array.make n 0;
    int_vals = Array.make n 0;
    float_vals = Array.make n 0.;
    str_vals = Array.make n "";
    arr_vals = Array.make n [||];
    ba32_vals = Array.make n empty_ba32;
    arr_pos = Array.make n 0;
    arr_len = Array.make n 0;
    slice_cols = Array.make n dummy_col;
    slice_rows = Array.make n 0;
    slots = Array.make n Unset;
  }

let reset_record_out (out : record_out) =
  Array.fill out.tags 0 (Array.length out.tags) 0

let clear_record_out_refs (out : record_out) =
  let n = Array.length out.tags in
  Array.fill out.str_vals 0 n "";
  Array.fill out.arr_vals 0 n [||];
  Array.fill out.ba32_vals 0 n empty_ba32;
  Array.fill out.slice_cols 0 n dummy_col;
  Array.fill out.slots 0 n Unset

let write_val : type a. record_out -> int -> a Type.t -> a -> unit =
 fun out k ty v ->
  match ty with
  | Type.Int ->
      Array.unsafe_set out.int_vals k v;
      Array.unsafe_set out.tags k 1
  | Type.Float ->
      Array.unsafe_set out.float_vals k v;
      Array.unsafe_set out.tags k 2
  | Type.Bool ->
      Array.unsafe_set out.int_vals k (Bool.to_int v);
      Array.unsafe_set out.tags k 3
  | Type.String ->
      Array.unsafe_set out.str_vals k v;
      Array.unsafe_set out.tags k 4
  | Type.List _ ->
      Array.unsafe_set out.slots k (Set (ty, v));
      Array.unsafe_set out.tags k 7

let set_slot_int (out : record_out) k v =
  Array.unsafe_set out.int_vals k v;
  Array.unsafe_set out.tags k 1

let set_slot_float (out : record_out) k v =
  Array.unsafe_set out.float_vals k v;
  Array.unsafe_set out.tags k 2

let set_slot_bool (out : record_out) k v =
  Array.unsafe_set out.int_vals k (Bool.to_int v);
  Array.unsafe_set out.tags k 3

let set_slot_string (out : record_out) k v =
  Array.unsafe_set out.str_vals k v;
  Array.unsafe_set out.tags k 4

let set_slot_from_column (type a) (out : record_out) k (col : a Column.t)
    (phys : int) =
  let (Column.Any prev) = Array.unsafe_get out.slice_cols k in
  if Obj.repr prev != Obj.repr col then
    Array.unsafe_set out.slice_cols k (Column.Any col);
  Array.unsafe_set out.slice_rows k phys;
  Array.unsafe_set out.tags k 6

let find_field_index ~fn (out : record_out) (e : _ t) =
  let name =
    match e with
    | Column c when c.table.id = out.out_origin.id -> c.name
    | Name (n, _) -> n
    | _ -> (
        match strip e with
        | Any (Column c) when c.table.id = out.out_origin.id -> c.name
        | Any (Column c) ->
            Error.fail
              "%s (%s): %s.%s is not an output; the outputs are the columns of \
               %s"
              fn out.out_name c.table.table c.name out.out_origin.table
        | Any (Name (n, _)) -> n
        | _ ->
            Error.fail "%s (%s): %s is not an output column" fn out.out_name
              (describe e))
  in
  let fields = out.fields in
  let n = Array.length fields in
  let rec find k =
    if k >= n then
      Error.fail "%s (%s): no output %s; the outputs are %s" fn out.out_name
        name
        (String.concat ", " (Array.to_list (Array.map fst fields)))
    else if String.equal (fst (Array.unsafe_get fields k)) name then k
    else find (k + 1)
  in
  (name, find 0)

let record_set_some : type a. record_out -> a t -> a -> unit =
 fun out e v ->
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      write_val out c.index c.ty v
  | _ -> (
      let name, k = find_field_index ~fn:"Record.set" out e in
      let (Type.Any declared) = snd (Array.unsafe_get out.fields k) in
      match static_type e with
      | None ->
          Error.fail
            "Record.set (%s): the type of %s is not known here; write col ~ty"
            out.out_name (describe e)
      | Some ty -> (
          match Type.equal ty declared with
          | None ->
              Error.fail "Record.set (%s): %s has type %s, used as %s"
                out.out_name name (Type.to_string declared) (Type.to_string ty)
          | Some Equal -> write_val out k ty v))

let[@inline] record_set_int (out : record_out) (e : int t) (v : int) =
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      let idx = c.index in
      Array.unsafe_set out.int_vals idx v;
      Array.unsafe_set out.tags idx 1
  | _ -> record_set_some out e v

let[@inline] record_set_bool (out : record_out) (e : bool t) (v : bool) =
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      let idx = c.index in
      Array.unsafe_set out.int_vals idx (Bool.to_int v);
      Array.unsafe_set out.tags idx 3
  | _ -> record_set_some out e v

let[@inline] record_set_float (out : record_out) (e : float t) (v : float) =
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      let idx = c.index in
      Array.unsafe_set out.float_vals idx v;
      Array.unsafe_set out.tags idx 2
  | _ -> record_set_some out e v

let[@inline] record_set_string (out : record_out) (e : string t) (v : string) =
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      let idx = c.index in
      Array.unsafe_set out.str_vals idx v;
      Array.unsafe_set out.tags idx 4
  | _ -> record_set_some out e v

let record_set : type a. record_out -> a t -> a option -> unit =
 fun out e v ->
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags -> (
      match v with
      | Some v -> write_val out c.index c.ty v
      | None -> Array.unsafe_set out.tags c.index 0)
  | _ -> (
      let name, k = find_field_index ~fn:"Record.set" out e in
      let (Type.Any declared) = snd (Array.unsafe_get out.fields k) in
      match static_type e with
      | None ->
          Error.fail
            "Record.set (%s): the type of %s is not known here; write col ~ty"
            out.out_name (describe e)
      | Some ty -> (
          match Type.equal ty declared with
          | None ->
              Error.fail "Record.set (%s): %s has type %s, used as %s"
                out.out_name name (Type.to_string declared) (Type.to_string ty)
          | Some Equal -> (
              match v with
              | Some v -> write_val out k ty v
              | None -> Array.unsafe_set out.tags k 0)))

let[@inline never] record_set_int_subarray_slow (out : record_out)
    (e : int list t) (arr : int array) (pos : int) (len : int) =
  let name, k = find_field_index ~fn:"Record.set_int_subarray" out e in
  let (Type.Any declared) = snd (Array.unsafe_get out.fields k) in
  match Type.equal (Type.List Type.Int) declared with
  | None ->
      Error.fail
        "Record.set_int_subarray (%s): %s has type %s, used as int list"
        out.out_name name (Type.to_string declared)
  | Some Equal ->
      Array.unsafe_set out.arr_vals k arr;
      Array.unsafe_set out.arr_pos k pos;
      Array.unsafe_set out.arr_len k len;
      Array.unsafe_set out.tags k 5

let[@inline] record_set_int_subarray (out : record_out) (e : int list t)
    (arr : int array) (pos : int) (len : int) =
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      let idx = c.index in
      Array.unsafe_set out.arr_vals idx arr;
      Array.unsafe_set out.arr_pos idx pos;
      Array.unsafe_set out.arr_len idx len;
      Array.unsafe_set out.tags idx 5
  | _ -> record_set_int_subarray_slow out e arr pos len

let[@inline] record_set_int_array (out : record_out) (e : int list t)
    (arr : int array) =
  record_set_int_subarray out e arr 0 (Array.length arr)

let[@inline never] record_set_int32_subarray_slow (out : record_out)
    (e : int list t) (ba : Engine_buffer.int32s) (pos : int) (len : int) =
  let name, k = find_field_index ~fn:"Record.set_int32_subarray" out e in
  let (Type.Any declared) = snd (Array.unsafe_get out.fields k) in
  match Type.equal (Type.List Type.Int) declared with
  | None ->
      Error.fail
        "Record.set_int32_subarray (%s): %s has type %s, used as int list"
        out.out_name name (Type.to_string declared)
  | Some Equal ->
      Array.unsafe_set out.ba32_vals k ba;
      Array.unsafe_set out.arr_pos k pos;
      Array.unsafe_set out.arr_len k len;
      Array.unsafe_set out.tags k 8

let[@inline] record_set_int32_subarray (out : record_out) (e : int list t)
    (ba : Engine_buffer.int32s) (pos : int) (len : int) =
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      let idx = c.index in
      Array.unsafe_set out.ba32_vals idx ba;
      Array.unsafe_set out.arr_pos idx pos;
      Array.unsafe_set out.arr_len idx len;
      Array.unsafe_set out.tags idx 8
  | _ -> record_set_int32_subarray_slow out e ba pos len

let record_set_float_array (out : record_out) (e : float list t)
    (arr : float array) =
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      let idx = c.index in
      Array.unsafe_set out.slots idx (Set_float_array arr);
      Array.unsafe_set out.tags idx 7
  | _ -> (
      let name, k = find_field_index ~fn:"Record.set_float_array" out e in
      let (Type.Any declared) = snd (Array.unsafe_get out.fields k) in
      match Type.equal (Type.List Type.Float) declared with
      | None ->
          Error.fail
            "Record.set_float_array (%s): %s has type %s, used as float list"
            out.out_name name (Type.to_string declared)
      | Some Equal ->
          Array.unsafe_set out.slots k (Set_float_array arr);
          Array.unsafe_set out.tags k 7)

let record_set_slice_as_list (type a) (out : record_out) (e : a list t)
    (slice : a Slice.t) =
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      let idx = c.index in
      Array.unsafe_set out.slots idx (Set_slice_list (Slice.Any slice));
      Array.unsafe_set out.tags idx 7
  | _ -> (
      let name, k = find_field_index ~fn:"Record.set_slice_as_list" out e in
      let (Type.Any declared) = snd (Array.unsafe_get out.fields k) in
      match Type.equal (Type.List (Slice.ty slice)) declared with
      | None ->
          Error.fail "Record.set_slice_as_list (%s): %s has type %s, used as %s"
            out.out_name name (Type.to_string declared)
            (Type.to_string (Type.List (Slice.ty slice)))
      | Some Equal ->
          Array.unsafe_set out.slots k (Set_slice_list (Slice.Any slice));
          Array.unsafe_set out.tags k 7)

let record_set_from_slice (type a) (out : record_out) (e : a t)
    (slice : a Slice.t) (row : int) =
  let col = Slice.column slice and phys = Slice.physical slice row in
  match e with
  | Column c
    when c.table.id = out.out_origin.id && c.index < Array.length out.tags ->
      set_slot_from_column out c.index col phys
  | _ -> (
      let name, k = find_field_index ~fn:"Record.copy_from" out e in
      let (Type.Any declared) = snd (Array.unsafe_get out.fields k) in
      match Type.equal (Column.ty col) declared with
      | None ->
          Error.fail "Record.copy_from (%s): %s has type %s, used as %s"
            out.out_name name (Type.to_string declared)
            (Type.to_string (Column.ty col))
      | Some Equal -> set_slot_from_column out k col phys)

let make_slot_writer (type a) ~clear_tag (out : record_out) (k : int)
    (bld : a Column.Builder.t) : unit -> unit =
  let tags = out.tags in
  let slice_cols = out.slice_cols and slice_rows = out.slice_rows in
  let ty = Column.Builder.ty bld in
  let cached_any = ref dummy_col in
  let cached_col : a Column.t option ref = ref None in
  let add_from_slice () =
    let any = Array.unsafe_get slice_cols k in
    let col =
      match !cached_col with
      | Some c when any == !cached_any -> c
      | _ -> (
          let (Column.Any c) = any in
          match Type.equal (Column.ty c) ty with
          | Some Equal ->
              cached_any := any;
              cached_col := Some c;
              c
          | None -> assert false)
    in
    Column.Builder.add_from bld col (Array.unsafe_get slice_rows k)
  in
  match ty with
  | Type.Int ->
      let int_vals = out.int_vals in
      fun () ->
        let t = Array.unsafe_get tags k in
        if clear_tag then Array.unsafe_set tags k 0;
        if t = 1 then Column.Builder.add_int bld (Array.unsafe_get int_vals k)
        else if t = 0 then Column.Builder.add_null bld
        else if t = 6 then add_from_slice ()
        else assert false
  | Type.Float ->
      let float_vals = out.float_vals in
      fun () ->
        let t = Array.unsafe_get tags k in
        if clear_tag then Array.unsafe_set tags k 0;
        if t = 2 then
          Column.Builder.add_float bld (Array.unsafe_get float_vals k)
        else if t = 0 then Column.Builder.add_null bld
        else if t = 6 then add_from_slice ()
        else assert false
  | Type.Bool ->
      let int_vals = out.int_vals in
      fun () ->
        let t = Array.unsafe_get tags k in
        if clear_tag then Array.unsafe_set tags k 0;
        if t = 3 then
          Column.Builder.add_bool bld (Array.unsafe_get int_vals k <> 0)
        else if t = 0 then Column.Builder.add_null bld
        else if t = 6 then add_from_slice ()
        else assert false
  | Type.String ->
      let str_vals = out.str_vals in
      fun () ->
        let t = Array.unsafe_get tags k in
        if clear_tag then Array.unsafe_set tags k 0;
        if t = 4 then
          Column.Builder.add_string bld (Array.unsafe_get str_vals k)
        else if t = 0 then Column.Builder.add_null bld
        else if t = 6 then add_from_slice ()
        else assert false
  | Type.List Type.Int -> (
      let arr_vals = out.arr_vals
      and ba32_vals = out.ba32_vals
      and arr_pos = out.arr_pos
      and arr_len = out.arr_len in
      let slots = out.slots in
      fun () ->
        let t = Array.unsafe_get tags k in
        if clear_tag then Array.unsafe_set tags k 0;
        if t = 8 then
          Column.Builder.add_int32_subarray bld
            (Array.unsafe_get ba32_vals k)
            ~pos:(Array.unsafe_get arr_pos k)
            ~len:(Array.unsafe_get arr_len k)
        else if t = 5 then
          Column.Builder.add_int_subarray bld
            (Array.unsafe_get arr_vals k)
            ~pos:(Array.unsafe_get arr_pos k)
            ~len:(Array.unsafe_get arr_len k)
        else if t = 6 then add_from_slice ()
        else if t = 0 then Column.Builder.add_null bld
        else
          match Array.unsafe_get slots k with
          | Set (ty', v) -> (
              match Type.equal ty' (Type.List Type.Int) with
              | Some Equal -> Column.Builder.add bld v
              | None -> assert false)
          | Set_slice_list (Slice.Any s) -> (
              match Type.equal (Slice.ty s) Type.Int with
              | Some Equal -> Slice.append_as_list bld s
              | None -> assert false)
          | Set_float_array _ -> assert false
          | Unset -> Column.Builder.add_null bld)
  | _ -> (
      let slots = out.slots in
      fun () ->
        let t = Array.unsafe_get tags k in
        if clear_tag then Array.unsafe_set tags k 0;
        if t = 0 then Column.Builder.add_null bld
        else if t = 6 then add_from_slice ()
        else
          match Array.unsafe_get slots k with
          | Set (ty', v) -> (
              match Type.equal ty' ty with
              | Some Equal -> Column.Builder.add bld v
              | None -> assert false)
          | Set_float_array arr -> (
              match Type.equal (Type.List Type.Float) ty with
              | Some Equal -> Column.Builder.add_float_array bld arr
              | None -> assert false)
          | Set_slice_list (Slice.Any s) -> (
              match Type.equal (Type.List (Slice.ty s)) ty with
              | Some Equal -> Slice.append_as_list bld s
              | None -> assert false)
          | Unset -> Column.Builder.add_null bld)

let copy_slot_to_builder (type a) (out : record_out) (k : int)
    (bld : a Column.Builder.t) =
  let t = Array.unsafe_get out.tags k in
  if t = 0 then Column.Builder.add_null bld
  else
    match Column.Builder.ty bld with
    | Type.Int ->
        if t = 1 then
          Column.Builder.add_int bld (Array.unsafe_get out.int_vals k)
        else if t = 6 then
          let (Column.Any col) = Array.unsafe_get out.slice_cols k in
          match Type.equal (Column.ty col) Type.Int with
          | Some Equal ->
              Column.Builder.add_from bld col
                (Array.unsafe_get out.slice_rows k)
          | None -> assert false
        else assert false
    | Type.Float ->
        if t = 2 then
          Column.Builder.add_float bld (Array.unsafe_get out.float_vals k)
        else if t = 6 then
          let (Column.Any col) = Array.unsafe_get out.slice_cols k in
          match Type.equal (Column.ty col) Type.Float with
          | Some Equal ->
              Column.Builder.add_from bld col
                (Array.unsafe_get out.slice_rows k)
          | None -> assert false
        else assert false
    | Type.Bool ->
        if t = 3 then
          Column.Builder.add_bool bld (Array.unsafe_get out.int_vals k <> 0)
        else if t = 6 then
          let (Column.Any col) = Array.unsafe_get out.slice_cols k in
          match Type.equal (Column.ty col) Type.Bool with
          | Some Equal ->
              Column.Builder.add_from bld col
                (Array.unsafe_get out.slice_rows k)
          | None -> assert false
        else assert false
    | Type.String ->
        if t = 4 then
          Column.Builder.add_string bld (Array.unsafe_get out.str_vals k)
        else if t = 6 then
          let (Column.Any col) = Array.unsafe_get out.slice_cols k in
          match Type.equal (Column.ty col) Type.String with
          | Some Equal ->
              Column.Builder.add_from bld col
                (Array.unsafe_get out.slice_rows k)
          | None -> assert false
        else assert false
    | Type.List Type.Int -> (
        if t = 8 then
          Column.Builder.add_int32_subarray bld
            (Array.unsafe_get out.ba32_vals k)
            ~pos:(Array.unsafe_get out.arr_pos k)
            ~len:(Array.unsafe_get out.arr_len k)
        else if t = 5 then
          Column.Builder.add_int_subarray bld
            (Array.unsafe_get out.arr_vals k)
            ~pos:(Array.unsafe_get out.arr_pos k)
            ~len:(Array.unsafe_get out.arr_len k)
        else if t = 6 then
          let (Column.Any col) = Array.unsafe_get out.slice_cols k in
          match Type.equal (Column.ty col) (Type.List Type.Int) with
          | Some Equal ->
              Column.Builder.add_from bld col
                (Array.unsafe_get out.slice_rows k)
          | None -> assert false
        else
          match Array.unsafe_get out.slots k with
          | Set (ty', v) -> (
              match Type.equal ty' (Type.List Type.Int) with
              | Some Equal -> Column.Builder.add bld v
              | None -> assert false)
          | Set_slice_list (Slice.Any s) -> (
              match Type.equal (Slice.ty s) Type.Int with
              | Some Equal -> Slice.append_as_list bld s
              | None -> assert false)
          | Set_float_array _ -> assert false
          | Unset -> Column.Builder.add_null bld)
    | ty -> (
        if t = 6 then
          let (Column.Any col) = Array.unsafe_get out.slice_cols k in
          match Type.equal (Column.ty col) ty with
          | Some Equal ->
              Column.Builder.add_from bld col
                (Array.unsafe_get out.slice_rows k)
          | None -> assert false
        else
          match Array.unsafe_get out.slots k with
          | Set (ty', v) -> (
              match Type.equal ty' ty with
              | Some Equal -> Column.Builder.add bld v
              | None -> assert false)
          | Set_float_array arr -> (
              match Type.equal (Type.List Type.Float) ty with
              | Some Equal -> Column.Builder.add_float_array bld arr
              | None -> assert false)
          | Set_slice_list (Slice.Any s) -> (
              match Type.equal (Type.List (Slice.ty s)) ty with
              | Some Equal -> Slice.append_as_list bld s
              | None -> assert false)
          | Unset -> Column.Builder.add_null bld)
