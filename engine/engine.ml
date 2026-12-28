module D = Engine_core
module P = Engine_plan
module X = Engine_exec

exception Query_error = P.Error.Error
exception Storage_error = Engine_storage.Storage_error.Error

module Config = struct
  module S = Engine_exec.Settings

  let set_memory_budget m =
    S.set_memory m;
    Engine_exec.Exec.tune_gc ()

  let memory_budget = S.memory
  let set_domains = S.set_domains
  let domains = S.domains
  let parse_size = S.parse_size
  let tune_gc = Engine_exec.Exec.tune_gc
  let scratch_peak () = Atomic.get Engine_exec.Scratch.max_peak
  let set_parallel_chunk_rows = S.set_chunk_rows
end

module Memory = struct
  include Engine_exec.Memstat

  let reclaim = Engine_exec.Exec.reclaim_memory
end

module Type = struct
  type 'a t = 'a D.Type.t

  let int = D.Type.Int
  let float = D.Type.Float
  let bool = D.Type.Bool
  let string = D.Type.String
  let list ty = D.Type.List ty
  let to_string = D.Type.to_string
end

module Value = struct
  include D.Value
end

module Args = struct
  type (_, _) t =
    | [] : ('r, 'r) t
    | ( :: ) : ('a Type.t * 'a P.Expr.t) * ('f, 'r) t -> ('a -> 'f, 'r) t

  let rec to_expr : type f r. (f, r) t -> (f, r) P.Expr.args = function
    | [] -> P.Expr.Nil
    | (ty, x) :: rest -> P.Expr.Arg (ty, x, to_expr rest)
end

module E = struct
  open P.Expr

  type 'a t = 'a P.Expr.t
  type any = P.Expr.any = Any : 'a t -> any

  let int x = Const (D.Type.Int, x)
  let float x = Const (D.Type.Float, x)
  let bool x = Const (D.Type.Bool, x)
  let string x = Const (D.Type.String, x)
  let null ty = Null ty
  let col ?ty name = Name (name, ty)
  let as_ name e = As (name, e)
  let ( + ) a b = Int_op (Add, a, b)
  let ( - ) a b = Int_op (Sub, a, b)
  let ( * ) a b = Int_op (Mul, a, b)
  let ( / ) a b = Int_op (Div, a, b)
  let ( mod ) a b = Int_op (Mod, a, b)
  let ( +. ) a b = Float_op (Fadd, a, b)
  let ( -. ) a b = Float_op (Fsub, a, b)
  let ( *. ) a b = Float_op (Fmul, a, b)
  let ( /. ) a b = Float_op (Fdiv, a, b)
  let to_float a = Float_of_int a
  let to_int a = Int_of_bool a
  let ( = ) a b = Compare (Eq, a, b)
  let ( <> ) a b = Compare (Ne, a, b)
  let ( < ) a b = Compare (Lt, a, b)
  let ( <= ) a b = Compare (Le, a, b)
  let ( > ) a b = Compare (Gt, a, b)
  let ( >= ) a b = Compare (Ge, a, b)
  let ( && ) a b = And (a, b)
  let ( || ) a b = Or (a, b)
  let not a = Not a
  let is_null a = Is_null a
  let coalesce a b = Coalesce (a, b)
  let if_ c ~then_ ~else_ = If (c, then_, else_)
  let list_length l = List_length l
  let list_min l = List_min l
  let list_max l = List_max l
  let list_append l x = List_append (l, x)
  let func name ret args f = Func { name; ret; args = Args.to_expr args; f }
  let func1 name arg ret f x = func name ret [ (arg, x) ] f
  let func2 name arg1 arg2 ret f x y = func name ret [ (arg1, x); (arg2, y) ] f
end

let col = E.col
let as_ = E.as_

module Exprs = struct
  type t = P.Exprs.t = [] : t | ( :: ) : 'a E.t * t -> t

  let of_list = P.Exprs.of_list
end

module On = struct
  type t = P.On.t = [] : t | ( :: ) : ('a E.t * 'a E.t) * t -> t
  type pair = P.On.pair = Pair : 'a E.t * 'a E.t -> pair

  let of_list = P.On.of_list
end

module Slice = struct
  type 'a t = 'a D.Slice.t

  let length = D.Slice.length
  let is_null = D.Slice.is_null
  let get = D.Slice.get
  let get_opt = D.Slice.get_opt
  let get_int_array = D.Slice.get_int_array
  let get_int_array_opt = D.Slice.get_int_array_opt
  let list_length = D.Slice.list_length
  let int_list_min_max_opt = D.Slice.int_list_min_max_opt
  let to_list = D.Slice.to_list

  module Int = D.Slice.Int
  module Bool = D.Slice.Bool
  module Float = D.Slice.Float
  module String_codes = D.Slice.String_codes
  module Int_list = D.Slice.Int_list
  module String_list_codes = D.Slice.String_list_codes
end

module Builder = struct
  type 'a t = 'a D.Column.Builder.t

  let add = D.Column.Builder.add
  let add_int_array = D.Column.Builder.add_int_array
  let add_int_subarray = D.Column.Builder.add_int_subarray
  let add_null = D.Column.Builder.add_null
end

(* The static type of a column reference used from OCaml code. *)
let static_type ~context e =
  match P.Expr.static_type e with
  | Some ty -> ty
  | None ->
      P.Error.fail
        "%s: the type of %s is not known here; write col ~ty:Type.int (or \
         another type)"
        context (P.Expr.describe e)

let cast_column ~context (type a) (ty : a D.Type.t) (D.Column.Any c) :
    a D.Column.t =
  match D.Type.equal (D.Column.ty c) ty with
  | Some Equal -> c
  | None ->
      P.Error.fail "%s: the column has type %s, not %s" context
        (D.Type.to_string (D.Column.ty c))
        (D.Type.to_string ty)

module Group = struct
  type t = P.Expr.group

  let length (g : t) = g.length

  let column (type a) (g : t) (e : a E.t) : a Slice.t =
    let context = "Group.column" in
    let ty = static_type ~context e in
    let exprs = g.exprs in
    let n = Array.length exprs in
    let rec find k =
      if k = n then
        P.Error.fail "%s: %s is not one of the inputs declared in Agg.udf"
          context (P.Expr.describe e)
      else
        let (P.Expr.Any x) = Array.unsafe_get exprs k in
        if P.Expr.same_ref x e then k else find (k + 1)
    in
    let k = find 0 in
    let (D.Slice.Any s) = g.get k in
    match D.Type.equal (D.Slice.ty s) ty with
    | Some Equal -> s
    | None ->
        P.Error.fail "%s: %s has type %s, not %s" context (P.Expr.describe e)
          (D.Type.to_string (D.Slice.ty s))
          (D.Type.to_string ty)
end

module Record = struct
  type t = P.Expr.record_out

  let set r e v = P.Expr.record_set_some r e v
  let set_opt r e v = P.Expr.record_set r e v
  let[@inline] set_int r e v = P.Expr.record_set_int r e v
  let[@inline] set_bool r e v = P.Expr.record_set_bool r e v
  let[@inline] set_float r e v = P.Expr.record_set_float r e v
  let[@inline] set_string r e v = P.Expr.record_set_string r e v
  let[@inline] set_int_array r e arr = P.Expr.record_set_int_array r e arr

  let[@inline] set_int_subarray r e arr pos len =
    P.Expr.record_set_int_subarray r e arr pos len

  let[@inline] set_int32_subarray r e ba pos len =
    P.Expr.record_set_int32_subarray r e ba pos len

  let set_float_array r e arr = P.Expr.record_set_float_array r e arr
  let set_slice_as_list r e s = P.Expr.record_set_slice_as_list r e s
  let copy_from r e s row = P.Expr.record_set_from_slice r e s row
end

module Agg = struct
  open P.Expr

  type record = P.Expr.record

  let count = Agg Count
  let sum e = Agg (Sum e)
  let xor e = Agg (Xor e)
  let sum_float e = Agg (Sum_float e)
  let min e = Agg (Min e)
  let max e = Agg (Max e)
  let first e = Agg (First e)
  let last e = Agg (Last e)
  let list e = Agg (List e)

  let udf name ret inputs f =
    Agg (Udf { name; ret; inputs = P.Exprs.to_list inputs; f })

  let udf_record name def inputs f =
    if List.is_empty (P.Table.declared def) then
      P.Error.fail "Agg.udf_record %s: the declaration %s has no column" name
        (P.Table.def_name def);
    Agg
      (Udf_record
         {
           r_name = name;
           origin = P.Table.def_id def;
           outputs = P.Table.declared def;
           r_inputs = P.Exprs.to_list inputs;
           r_f = f;
         })
end

module Win = struct
  open P.Expr

  let index = Win Index
  let is_first = Win Is_first
  let is_last = Win Is_last
  let has_peers = Win Has_peers
  let running_sum ?(exclusive = false) x = Win (Running_sum { exclusive; x })

  let running_count ?(exclusive = false) cond =
    Win (Running_count { exclusive; cond })

  let lag x = Win (Lag x)
  let lead x = Win (Lead x)
end

module Column = struct
  module C = D.Column
  module B = Engine_buffer

  type 'a t = 'a C.t

  let length = C.length
  let ints ?validity b = C.of_ints ?validity b

  let ints_of_int32s ?validity (b : B.int32s) =
    let dst = B.create B.int32 (B.length b) in
    Bigarray.Array1.blit b dst;
    C.of_ints32 ?validity dst

  let floats ?validity b = C.of_floats ?validity b
  let bools ?validity b = C.of_bools ?validity b

  type dictionary = { dict : D.Dict.t; codes : int array; identity : bool }

  let dictionary table =
    let dict, codes, identity = D.Dict.of_array table in
    { dict; codes; identity }

  let packed_dictionary data offsets =
    let dict = D.Dict.of_packed_strings ~data ~offsets in
    { dict; codes = [||]; identity = true }

  let strings ?validity { dict; codes; identity } indices =
    let n = if identity then D.Dict.size dict else Array.length codes in
    let len = B.length indices in
    let indices =
      if identity then begin
        let bad =
          Engine_kernels.Active.check_bounds_i32 indices ~pos:0 ~len ~limit:n
        in
        if bad >= 0 then
          let k = Int32.to_int (Bigarray.Array1.unsafe_get indices bad) in
          invalid_arg
            (Printf.sprintf
               "Column.strings: index %d at row %d, table of %d strings" k bad n)
        else indices
      end
      else begin
        let out = B.create B.int32 len in
        let bad =
          Engine_kernels.Active.remap_codes_i32 indices ~pos:0 ~len ~codes
            ~dst:out ~dpos:0
        in
        if bad >= 0 then
          let k = Int32.to_int (Bigarray.Array1.unsafe_get indices bad) in
          invalid_arg
            (Printf.sprintf
               "Column.strings: index %d at row %d, table of %d strings" k bad n)
        else out
      end
    in
    C.of_codes_unchecked ?validity dict indices

  let lists ?validity offsets values = C.of_offsets ?validity offsets values
  let of_list = C.of_list
end

module Table = struct
  include P.Table
end

module Plan = struct
  type t = P.Physical.t
  type join_kind = P.Logical.join_kind = Inner | Left | Semi | Anti

  type operator =
    | Scan of string
    | Filter
    | Project
    | Sort
    | Merge_join of join_kind
    | Lookup_join of join_kind
    | Group_by
    | Distinct
    | Window
    | Limit
    | Union
    | Flat_map of string

  let operator (p : t) =
    match p.op with
    | P.Physical.Scan { table; _ } -> Scan (P.Table.name table)
    | P.Physical.Filter _ -> Filter
    | P.Physical.Project _ -> Project
    | P.Physical.Sort _ -> Sort
    | P.Physical.Merge_join { kind; _ } -> Merge_join kind
    | P.Physical.Lookup_join { kind; _ } -> Lookup_join kind
    | P.Physical.Group_by _ -> Group_by
    | P.Physical.Distinct -> Distinct
    | P.Physical.Window _ -> Window
    | P.Physical.Limit _ -> Limit
    | P.Physical.Union | P.Physical.Merge_union _ -> Union
    | P.Physical.Flat_map { name; _ } -> Flat_map name

  let scanned_columns (p : t) =
    match p.op with
    | P.Physical.Scan { table; columns } ->
        let names = Array.of_list (P.Table.column_names table) in
        Some (List.map (fun i -> names.(i)) columns)
    | _ -> None

  let inputs (p : t) = p.inputs

  let names (p : t) positions =
    List.map (fun i -> P.Schema.display p.schema.(i)) positions

  let columns (p : t) = Array.to_list (Array.map P.Schema.display p.schema)
  let sorted_by_positions = P.Physical.sorted_by_positions
  let monotone_positions = P.Physical.monotone_positions
  let unique_positions = P.Physical.unique_positions
  let sorted_by p = names p (sorted_by_positions p)
  let unique p = List.map (names p) (unique_positions p)

  let rec count f p =
    List.fold_left
      (fun n i -> n + count f i)
      (if f (operator p) then 1 else 0)
      (inputs p)

  let to_string = P.Physical.to_string
end

module Batch = struct
  type t = { schema : P.Schema.t; batch : D.Batch.t }

  let length b = D.Batch.rows b.batch

  let column (type a) b (e : a E.t) : a Slice.t =
    let context = "Batch.column" in
    let ty = static_type ~context e in
    let i = P.Schema.resolve ~context b.schema e in
    D.Slice.of_batch b.batch (cast_column ~context ty b.batch.columns.(i))
end

module Row = struct
  type t = { batch : Batch.t; row : int (* physical *) }

  let get_opt (type a) r (e : a E.t) : a option =
    let context = "Row.get" in
    let ty = static_type ~context e in
    let i = P.Schema.resolve ~context r.batch.schema e in
    D.Column.get_opt (cast_column ~context ty r.batch.batch.columns.(i)) r.row

  let get r e =
    match get_opt r e with
    | Some v -> v
    | None -> invalid_arg ("Row.get: null value for " ^ P.Expr.describe e)

  let get_int_array_opt r (e : int list E.t) =
    let context = "Row.get_int_array" in
    let i = P.Schema.resolve ~context r.batch.schema e in
    let c = cast_column ~context D.Type.(List Int) r.batch.batch.columns.(i) in
    if D.Column.is_null c r.row then None
    else Some (D.Column.get_int_array c r.row)

  let get_int_array r e =
    match get_int_array_opt r e with
    | Some v -> v
    | None ->
        invalid_arg ("Row.get_int_array: null value for " ^ P.Expr.describe e)

  let list_length (type a) r (e : a list E.t) =
    let context = "Row.list_length" in
    let ty = static_type ~context e in
    let i = P.Schema.resolve ~context r.batch.schema e in
    let c = cast_column ~context ty r.batch.batch.columns.(i) in
    if D.Column.is_null c r.row then
      invalid_arg ("Row.list_length: null value for " ^ P.Expr.describe e)
    else D.Column.list_length c r.row

  let int_list_min_max_opt r (e : int list E.t) =
    let context = "Row.int_list_min_max_opt" in
    let i = P.Schema.resolve ~context r.batch.schema e in
    let c = cast_column ~context D.Type.(List Int) r.batch.batch.columns.(i) in
    D.Column.int_list_min_max_opt c r.row

  let values r =
    Array.to_list
      (Array.map
         (fun (D.Column.Any c) -> D.Column.value c r.row)
         r.batch.batch.columns)
end

module Rows = struct
  type t = P.Logical.row_emitter

  let[@inline] record (t : t) = t.record
  let[@inline] commit (t : t) = t.commit ()

  let[@inline] add (t : t) f =
    f t.record;
    t.commit ()
end

module Q = struct
  type t = P.Logical.t

  let scan = P.Logical.scan
  let filter = P.Logical.filter
  let select = P.Logical.select
  let with_column = P.Logical.with_column
  let join ~on = P.Logical.join Inner ~on
  let left_join ~on = P.Logical.join Left ~on
  let semi_join ~on = P.Logical.join Semi ~on
  let anti_join ~on = P.Logical.join Anti ~on
  let order_by = P.Logical.order_by
  let group_by = P.Logical.group_by
  let distinct = P.Logical.distinct

  (* Planned at once, so that an order that is not total is reported where the
     window is written. *)
  let window ~within ~order_by funcs q =
    let w = P.Logical.window ~within ~order_by funcs q in
    ignore (P.Physical.plan w : P.Physical.t);
    w

  let limit = P.Logical.limit

  let flat_map ?ordinal ?at_most_one name def inputs f q =
    P.Logical.flat_map ~name ?ordinal ?at_most_one ~origin:(P.Table.def_id def)
      ~outputs:(P.Table.declared def) inputs
      (fun schema b emit ->
        let batch = { Batch.schema; batch = b } in
        fun row -> f { Row.batch; row } emit)
      q

  let flat_map_batch ?ordinal ?at_most_one name def inputs f q =
    P.Logical.flat_map ~name ?ordinal ?at_most_one ~origin:(P.Table.def_id def)
      ~outputs:(P.Table.declared def) inputs
      (fun schema b emit -> f { Batch.schema; batch = b } emit)
      q

  (* One output per list, of its element type, named like it; then the input's other
     columns and the outputs in the input's column order. *)
  let unnest ?ordinal lists (q : t) =
    let context = "Q.unnest" in
    let lists = P.Exprs.to_list lists in
    if List.is_empty lists then P.Error.fail "%s: no list column" context;
    let positions =
      List.map
        (fun (P.Expr.Any e) -> P.Schema.resolve ~context q.schema e)
        lists
    in
    let def = P.Table.define "unnest" in
    List.iter
      (fun i ->
        match q.schema.(i).ty with
        | D.Type.Any (D.Type.List elt) ->
            ignore (P.Table.column def elt q.schema.(i).name : _ P.Expr.t)
        | D.Type.Any ty ->
            P.Error.fail "%s: %s has type %s, not a list" context
              (P.Schema.display q.schema.(i))
              (D.Type.to_string ty))
      positions;
    let fm =
      P.Logical.flat_map ~name:"unnest" ?ordinal ~origin:(P.Table.def_id def)
        ~outputs:(P.Table.declared def) (P.Exprs.of_list lists)
        (fun _ (b : D.Batch.t) (emit : P.Logical.row_emitter) ->
          let r = emit.P.Logical.record in
          let ncols = Array.length b.columns in
          let cols =
            Array.mapi
              (fun j (D.Column.Any c) ->
                match D.Column.data c with
                | D.Column.Lists { offsets; values } ->
                    let val_opt = D.Column.validity c in
                    let set_elt : int -> unit =
                      match D.Column.data values with
                      | D.Column.Ints buf ->
                          fun idx ->
                            P.Expr.set_slot_int r j
                              (Int64.to_int
                                 (Bigarray.Array1.unsafe_get buf idx))
                      | D.Column.Ints32 buf ->
                          fun idx ->
                            P.Expr.set_slot_int r j
                              (Int32.to_int
                                 (Bigarray.Array1.unsafe_get buf idx))
                      | D.Column.Floats buf ->
                          fun idx ->
                            P.Expr.set_slot_float r j
                              (Bigarray.Array1.unsafe_get buf idx)
                      | D.Column.Bools buf ->
                          fun idx ->
                            P.Expr.set_slot_bool r j
                              (Bigarray.Array1.unsafe_get buf idx <> 0)
                      | D.Column.Strings _ ->
                          fun idx -> P.Expr.set_slot_from_column r j values idx
                      | D.Column.Lists _ ->
                          fun idx -> P.Expr.set_slot_from_column r j values idx
                    in
                    (offsets, val_opt, set_elt)
                | _ -> assert false)
              b.columns
          in
          let los = Array.make ncols 0 and lens = Array.make ncols 0 in
          fun row ->
            let n = ref 0 in
            for j = 0 to ncols - 1 do
              let offsets, val_opt, _ = Array.unsafe_get cols j in
              let is_null =
                match val_opt with
                | None -> false
                | Some v -> Bigarray.Array1.unsafe_get v row = 0
              in
              if is_null then begin
                Array.unsafe_set los j 0;
                Array.unsafe_set lens j 0
              end
              else begin
                let lo =
                  Int64.to_int (Bigarray.Array1.unsafe_get offsets row)
                in
                let hi =
                  Int64.to_int (Bigarray.Array1.unsafe_get offsets (row + 1))
                in
                let len = hi - lo in
                Array.unsafe_set los j lo;
                Array.unsafe_set lens j len;
                if len > !n then n := len
              end
            done;
            for k = 0 to !n - 1 do
              for j = 0 to ncols - 1 do
                if k < Array.unsafe_get lens j then
                  let _, _, set_elt = Array.unsafe_get cols j in
                  set_elt (Array.unsafe_get los j + k)
              done;
              emit.commit ()
            done)
        q
    in
    let w = Array.length q.schema in
    let rec index x = function
      | [] -> None
      | y :: r -> if x = y then Some 0 else Option.map succ (index x r)
    in
    let order =
      List.init w (fun i ->
          match index i positions with Some j -> w + j | None -> i)
      @
      match ordinal with
      | Some _ -> [ w + List.length positions ]
      | None -> []
    in
    P.Logical.reorder order fm

  let union = P.Logical.union
  let bind = P.Logical.bind
  let alias = P.Logical.alias
  let columns (q : t) = Array.to_list (Array.map P.Schema.display q.schema)
  let plan = P.Physical.plan
  let explain q = Plan.to_string (plan q)

  let iter_batches ?batch_size f (q : t) =
    X.Exec.run ?batch_size (plan q)
      {
        push = (fun batch -> f { Batch.schema = q.schema; batch });
        finish = ignore;
      }

  let iter_rows ?batch_size f q =
    iter_batches ?batch_size
      (fun b -> D.Batch.iter_rows b.batch (fun row -> f { Row.batch = b; row }))
      q

  let to_rows ?batch_size q =
    let rows = ref [] in
    iter_rows ?batch_size (fun r -> rows := Row.values r :: !rows) q;
    List.rev !rows

  let to_table ?batch_size ?def (q : t) =
    let q = match def with Some d -> bind d q | None -> q in
    Array.iter
      (fun (e : P.Schema.entry) ->
        match
          List.filter
            (fun (e' : P.Schema.entry) -> String.equal e'.name e.name)
            (Array.to_list q.schema)
        with
        | _ :: _ :: _ as l ->
            P.Error.fail
              "Q.to_table: several output columns are named %s (%s); rename \
               with Q.select ... as_"
              e.name
              (String.concat ", " (List.map P.Schema.display l))
        | _ -> ())
      q.schema;
    let p = plan q in
    let columns = X.Exec.collect ?batch_size p in
    let sorted_by = P.Physical.sorted_by_positions p
    and unique = P.Physical.unique_positions p in
    match def with
    | Some d -> P.Table.of_columns d columns ~sorted_by ~unique
    | None ->
        P.Table.make ~sorted_by ~unique ~name:"result"
          (Array.to_list
             (Array.mapi
                (fun i (e : P.Schema.entry) -> (e.name, columns.(i)))
                q.schema))
end

module Db = struct
  module Db = Engine_db.Db

  type t = Db.t

  let create = Db.create
  let open_ = Db.open_
  let path = Db.path
  let tables = Db.tables
  let mem = Db.mem
  let table = Db.table
  let drop = Db.drop
  let attachment = Db.attachment
  let materialize = Db.materialize

  module Writer = struct
    type t = { w : Db.Writer.t; def : P.Table.def; name : string }

    let create ?sorted_by ?unique ?trusted_order ?row_group_size db name def =
      {
        w =
          Db.Writer.create ?sorted_by ?unique ?trusted_order ?row_group_size db
            name def;
        def;
        name;
      }

    let add w values = Db.Writer.add w.w values
    let rows w = Db.Writer.rows w.w
    let commit w = Db.Writer.commit w.w
    let abort w = Db.Writer.abort w.w

    let resolve_batch_columns w (b : Batch.t) =
      let column (name, _) =
        match
          List.filter
            (fun i -> String.equal b.schema.(i).P.Schema.name name)
            (List.init (Array.length b.schema) Fun.id)
        with
        | [ i ] -> b.batch.columns.(i)
        | l ->
            Db.Writer.abort w.w;
            P.Error.fail
              "Db.Writer.add_batch %s: %d batch columns are named %s (in %s)"
              w.name (List.length l) name
              (P.Schema.describe b.schema)
      in
      Array.of_list (List.map column (P.Table.declared w.def))

    let add_batch w (b : Batch.t) =
      let columns = resolve_batch_columns w b in
      let columns =
        match b.batch.selection with
        | None -> columns
        | Some _ ->
            let rows =
              Array.init (D.Batch.rows b.batch) (D.Batch.row b.batch)
            in
            Array.map
              (fun (D.Column.Any c) ->
                D.Column.Any (D.Column.gather_unchecked ~missing:false c rows))
              columns
      in
      Db.Writer.add_columns w.w columns

    let add_batch_rows w (b : Batch.t) (rows : int array) =
      let m = Array.length rows in
      if m = 0 then ()
      else if
        m = D.Batch.rows b.batch
        && Array.unsafe_get rows 0 = 0
        && Array.unsafe_get rows (m - 1) = m - 1
      then add_batch w b
      else
        let columns = resolve_batch_columns w b in
        let phys =
          match b.batch.selection with
          | None -> rows
          | Some _ ->
              Array.init m (fun i ->
                  D.Batch.row b.batch (Array.unsafe_get rows i))
        in
        let columns =
          Array.map
            (fun (D.Column.Any c) ->
              D.Column.Any (D.Column.gather_unchecked ~missing:false c phys))
            columns
        in
        Db.Writer.add_columns w.w columns
  end

  type column_info = Db.column_info = {
    name : string;
    ty : string;
    bytes : int;
  }

  type info = Db.info = {
    rows : int;
    row_groups : int;
    row_group_size : int;
    columns : column_info list;
    sorted_by : string list;
    unique : string list list;
    bytes : int;
  }

  let info = Db.info
  let dictionary_info = Db.dictionary_info

  let pre_intern db (src : Column.dictionary) =
    Engine_core.Dict.pre_intern ~dst:(Db.dict db) ~src:src.dict
end
