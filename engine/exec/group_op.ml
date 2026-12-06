module A = Bigarray.Array1
module B = Engine_buffer
module Builder = Column.Builder

(* The state of one aggregate over the current group. Batches are compacted (no
   selection); a group is given as runs of rows, possibly across batches. *)
type accumulator = {
  prepare : Batch.t -> unit;  (** Evaluates the arguments on a new batch. *)
  add : int -> int -> unit;  (** Rows [\[lo, hi)] of the batch are in the current group. *)
  emit : unit -> unit;  (** Appends the group's result to the output; resets. *)
  take : unit -> Column.any;  (** The output so far; starts a new one. *)
}

(* ---- The rows of a group, for user-defined aggregates ---- *)

type group_rows = {
  g_prepare : Batch.t -> unit;
  g_add : int -> int -> unit;
  g_group : unit -> Expr.group;  (** The group so far; starts a new one. *)
}

(* A group within one batch is shown as slices of the batch's columns, without copying;
   one spanning several batches is copied into new columns. *)
(* A group spanning several batches keeps them alive until it ends: their bytes are
   reserved in the budget meanwhile (forced: the group must be held whole), so that other
   operators spill earlier. *)
let group_rows ?scratch (inputs : (Expr.any * Rexpr.any) list) =
  let inputs = Array.of_list inputs in
  let cols = ref [||] and pieces = ref [] in
  let held = ref 0 and counted = ref false in
  let hold () =
    match scratch with
    | Some s when not !counted ->
        counted := true;
        let n = Store.columns_bytes !cols in
        Scratch.force ~site:"group state" s n;
        held := !held + n
    | _ -> ()
  in
  let release () =
    (match scratch with Some s -> Scratch.release s !held | None -> ());
    held := 0
  in
  let slice k ps : Slice.any =
    let _, Rexpr.Any e = inputs.(k) in
    let ty = Rexpr.ty e in
    match ps with
    | [ ((cs : Column.any array), lo, hi) ] ->
        Slice.Any (Slice.of_range (Column.cast ty cs.(k)) ~pos:lo ~len:(hi - lo))
    | _ ->
        (* The pieces' dictionary if they share one: never adding strings to a shared
           dictionary (groups are aggregated on several domains). *)
        let dict_of ((cs : Column.any array), _, _) =
          let (Column.Any c) = cs.(k) in
          Column.dict c
        in
        let dict =
          match ps with
          | p :: rest ->
              let d = dict_of p in
              if List.for_all (fun p' -> match (dict_of p', d) with Some a, Some b -> a == b | _ -> false) rest
              then d
              else None
          | [] -> None
        in
        let b = Builder.create ?dict ty in
        List.iter
          (fun ((cs : Column.any array), lo, hi) ->
            Builder.append b (Column.cast ty cs.(k)) ~pos:lo ~len:(hi - lo))
          ps;
        Slice.Any (Slice.of_column (Builder.finish b))
  in
  {
    g_prepare =
      (fun b ->
        cols := Array.map (fun (_, Rexpr.Any e) -> Column.Any (Eval.eval e b)) inputs;
        counted := false);
    g_add =
      (fun lo hi ->
        if hi > lo then begin
          (* The group started in an earlier batch: this one is held too. *)
          (match !pieces with (c, _, _) :: _ when c != !cols -> hold () | _ -> ());
          pieces := (!cols, lo, hi) :: !pieces
        end);
    g_group =
      (fun () ->
        let ps = List.rev !pieces in
        pieces := [];
        release ();
        let length = List.fold_left (fun n (_, lo, hi) -> n + hi - lo) 0 ps in
        {
          Expr.length;
          inputs = Array.to_list (Array.mapi (fun k (e, _) -> (e, slice k ps)) inputs);
        });
  }

(* A multi-output aggregate, shared by its fields within one group_by. *)
type record_state = {
  rows : group_rows;
  mutable owner : int option;  (** The field that computes the record. *)
  mutable out : Expr.record_out option;  (** Of the last group. *)
}

(* ---- Built-in aggregates ---- *)

(* Growable int64 buffer. *)
type offsets = { mutable buf : B.int64s; mutable len : int }

let push_offset o v =
  if o.len = A.dim o.buf then begin
    let buf = B.create B.int64 (2 * o.len) in
    A.blit o.buf (A.sub buf 0 o.len);
    o.buf <- buf
  end;
  A.unsafe_set o.buf o.len (Int64.of_int v);
  o.len <- o.len + 1

let accumulator (type a) ?scratch records (agg : a Rexpr.agg) =
  let ty = Rexpr.agg_ty agg in
  (* The output builder shares the dictionary of the argument (known once a batch is
     seen), so that strings pass through as codes. *)
  let dict = ref None in
  let out = ref None in
  let builder () =
    match !out with
    | Some b -> b
    | None ->
        let b = Builder.create ?dict:!dict ty in
        out := Some b;
        b
  in
  let take () =
    let c = Builder.finish (builder ()) in
    out := None;
    Column.Any c
  in
  (* The argument evaluated on the current batch. *)
  let arg e =
    let col = ref None in
    ( (fun b ->
        let c = Eval.eval e b in
        if !dict = None then dict := Column.dict c;
        col := Some c),
      fun () -> Option.get !col )
  in
  let make prepare add emit = { prepare; add; emit; take } in
  (* Sum-like folds over int columns, skipping nulls; null when no value. *)
  let int_fold e f (result : int option -> unit) =
    let prepare, col = arg e in
    let acc = ref 0 and seen = ref false in
    make prepare
      (fun lo hi ->
        let c = col () in
        match (Column.data c, Column.validity c) with
        | Column.Ints x, None ->
            if hi > lo then seen := true;
            let s = ref !acc in
            for i = lo to hi - 1 do
              s := f !s (Int64.to_int (A.unsafe_get x i))
            done;
            acc := !s
        | Column.Ints x, Some v ->
            for i = lo to hi - 1 do
              if A.unsafe_get v i <> 0 then begin
                seen := true;
                acc := f !acc (Int64.to_int (A.unsafe_get x i))
              end
            done
        | Column.Ints32 x, None ->
            if hi > lo then seen := true;
            let s = ref !acc in
            for i = lo to hi - 1 do
              s := f !s (Int32.to_int (A.unsafe_get x i))
            done;
            acc := !s
        | Column.Ints32 x, Some v ->
            for i = lo to hi - 1 do
              if A.unsafe_get v i <> 0 then begin
                seen := true;
                acc := f !acc (Int32.to_int (A.unsafe_get x i))
              end
            done)
      (fun () ->
        result (if !seen then Some !acc else None);
        acc := 0;
        seen := false)
  in
  let result_int (b : int Builder.t) = function
    | Some v -> Builder.add b v
    | None -> Builder.add_null b
  in
  (* Keeps a reference to the chosen row, copied to the output at the end of the
     group. *)
  let chosen e choose =
    let prepare, col = arg e in
    let row = ref None in
    make prepare
      (fun lo hi -> if hi > lo then row := choose !row (col ()) lo hi)
      (fun () ->
        (match !row with
        | Some (c, i) -> Builder.add_from (builder ()) c i
        | None -> Builder.add_null (builder ()));
        row := None)
  in
  let extremum e better =
    chosen e (fun row c lo hi ->
        let cmp = Column.comparator c c in
        let best = ref (-1) in
        for i = lo to hi - 1 do
          if (not (Column.is_null c i)) && (!best < 0 || better (cmp i !best)) then best := i
        done;
        if !best < 0 then row
        else
          match row with
          | Some (c', i') when not (better (Column.compare_at c !best c' i')) -> row
          | _ -> Some (c, !best))
  in
  match agg with
  | Rexpr.Count ->
      let n = ref 0 in
      make ignore
        (fun lo hi -> n := !n + hi - lo)
        (fun () ->
          Builder.add (builder ()) !n;
          n := 0)
  | Rexpr.Sum e -> int_fold e ( + ) (fun r -> result_int (builder ()) r)
  | Rexpr.Xor e -> int_fold e ( lxor ) (fun r -> result_int (builder ()) r)
  | Rexpr.Sum_float e ->
      let prepare, col = arg e in
      let acc = ref 0. and seen = ref false in
      make prepare
        (fun lo hi ->
          let c = col () in
          match Column.data c with
          | Column.Floats x ->
              for i = lo to hi - 1 do
                if not (Column.is_null c i) then begin
                  seen := true;
                  acc := !acc +. A.unsafe_get x i
                end
              done)
        (fun () ->
          if !seen then Builder.add (builder ()) !acc else Builder.add_null (builder ());
          acc := 0.;
          seen := false)
  | Rexpr.Min e -> extremum e (fun c -> c < 0)
  | Rexpr.Max e -> extremum e (fun c -> c > 0)
  | Rexpr.First e -> chosen e (fun row c lo _ -> if row = None then Some (c, lo) else row)
  | Rexpr.Last e -> chosen e (fun _ c _ hi -> Some (c, hi - 1))
  | Rexpr.List e ->
      (* Elements are appended to one builder per output batch; each group adds an
         offset. *)
      let prepare, col = arg e in
      let (Type.List elt) = ty in
      let elems = ref None and offsets = ref None in
      let elements () =
        match !elems with
        | Some b -> b
        | None ->
            let b = Builder.create ?dict:!dict elt in
            elems := Some b;
            b
      in
      let offs () =
        match !offsets with
        | Some o -> o
        | None ->
            let o = { buf = B.create B.int64 64; len = 0 } in
            push_offset o 0;
            offsets := Some o;
            o
      in
      {
        prepare;
        add =
          (fun lo hi ->
            let c = col () and b = elements () in
            match Column.validity c with
            | None -> Builder.append b c ~pos:lo ~len:(hi - lo)
            | Some _ ->
                for i = lo to hi - 1 do
                  if not (Column.is_null c i) then Builder.add_from b c i
                done);
        emit = (fun () -> push_offset (offs ()) (Builder.length (elements ())));
        take =
          (fun () ->
            let o = offs () and values = Builder.finish (elements ()) in
            elems := None;
            offsets := None;
            Column.Any (Column.of_offsets (B.sub o.buf ~pos:0 ~len:o.len) values));
      }
  | Rexpr.Udf { name; inputs; f; _ } ->
      let rows = group_rows ?scratch inputs in
      make rows.g_prepare rows.g_add (fun () ->
          let out = builder () in
          let before = Builder.length out in
          f (rows.g_group ()) out;
          let added = Builder.length out - before in
          if added <> 1 then
            Error.fail
              "Agg.udf %s: the function must add exactly one value per group, it added %d"
              name added)
  | Rexpr.Field { record; index; _ } ->
      (* The record is computed by the first of its fields (see [group_by]); every field
         copies its own output. *)
      let shared = Option.get (Hashtbl.find_opt records record.uid) in
      let owner = shared.owner = None in
      if owner then begin
        shared.owner <- Some index;
        shared.out <- Some (Expr.record_out record.udf)
      end;
      let out = Option.get shared.out in
      make
        (if owner then shared.rows.g_prepare else ignore)
        (if owner then shared.rows.g_add else fun _ _ -> ())
        (fun () ->
          if owner then begin
            Expr.reset_record_out out;
            record.udf.r_f (shared.rows.g_group ()) out
          end;
          match Array.unsafe_get out.slots index with
          | Expr.Unset -> Builder.add_null (builder ())
          | Expr.Set (ty', v) -> (
              match Type.equal ty' ty with
              | Some Equal -> Builder.add (builder ()) v
              | None -> assert false (* checked by Record.set *))
          | Expr.Set_int_array arr -> (
              match Type.equal (Type.List Type.Int) ty with
              | Some Equal -> Builder.add_int_array (builder ()) arr
              | None -> assert false)
          | Expr.Set_from_slice (ty', col, phys) -> (
              match Type.equal ty' ty with
              | Some Equal -> Builder.add_from (builder ()) col phys
              | None -> assert false))

(* ---- The operator ---- *)

let group_by ?scratch ?prime ~batch_size (schema : Schema.t) keys aggs (sink : Sink.t) =
  let records = Hashtbl.create 4 in
  Array.iter
    (fun (Rexpr.Any_agg a) ->
      match a with
      | Rexpr.Field { record; _ } when not (Hashtbl.mem records record.uid) ->
          Hashtbl.add records record.uid
            { rows = group_rows ?scratch record.inputs; owner = None; out = None }
      | _ -> ())
    aggs;
  (* In order: the first field of a record computes it before the others copy it. *)
  let accs = Array.map (fun (Rexpr.Any_agg a) -> accumulator ?scratch records a) aggs in
  let key_types = List.map (fun k -> schema.(k).Schema.ty) keys in
  (* Key builders share the dictionaries of the input's key columns. *)
  let key_dicts = ref (List.map (fun _ -> None) keys) in
  let key_builders = ref None in
  let builders () =
    match !key_builders with
    | Some bs -> bs
    | None ->
        let bs =
          Array.of_list
            (List.map2
               (fun (Type.Any ty) dict -> Builder.Any (Builder.create ?dict ty))
               key_types !key_dicts)
        in
        key_builders := Some bs;
        bs
  in
  (* The first row of the current group, and the last row seen. *)
  let current = ref None and last = ref None and groups = ref 0 in
  let flush () =
    if !groups > 0 then begin
      let columns =
        Array.append
          (Array.map (fun (Builder.Any b) -> Column.Any (Builder.finish b)) (builders ()))
          (Array.map (fun a -> a.take ()) accs)
      in
      sink.push { length = !groups; columns; selection = None };
      key_builders := None;
      groups := 0
    end
  in
  let close_group () =
    (match !current with
    | Some ((b : Batch.t), i) ->
        let bs = builders () in
        List.iteri
          (fun k key ->
            let (Builder.Any bld) = bs.(k) in
            Builder.add_from bld (Column.cast (Builder.ty bld) b.columns.(key)) i)
          keys
    | None -> ());
    Array.iter (fun a -> a.emit ()) accs;
    incr groups;
    if !groups >= batch_size then flush ()
  in
  let dicts_set = ref false in
  let set_dicts (b : Batch.t) =
    dicts_set := true;
    key_dicts :=
      List.map
        (fun k ->
          let (Column.Any c) = b.columns.(k) in
          Column.dict c)
        keys
  in
  (* Dictionaries taken from [prime] as if it had been the first batch. *)
  Option.iter
    (fun (b : Batch.t) ->
      let b = Keys.compact b in
      if b.length > 0 then begin
        set_dicts b;
        Array.iter (fun a -> a.prepare b) accs
      end)
    prime;
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then begin
      if not !dicts_set then set_dicts b;
      Array.iter (fun a -> a.prepare b) accs;
      let starts = Keys.run_starts b.columns keys n in
      let continues =
        match !last with
        | Some ((lb : Batch.t), li) -> Keys.equal_on lb.columns b.columns keys li 0
        | None -> false
      in
      let runs = Array.length starts in
      for r = 0 to runs - 1 do
        let lo = starts.(r) and hi = if r + 1 < runs then starts.(r + 1) else n in
        if not (r = 0 && continues) then begin
          if Option.is_some !current then close_group ();
          current := Some (b, lo)
        end;
        Array.iter (fun a -> a.add lo hi) accs
      done;
      last := Some (b, n - 1)
    end
  in
  let finish () =
    (* Without keys, there is exactly one group, even for an empty input. *)
    if !current <> None || keys = [] then close_group ();
    flush ();
    sink.finish ()
  in
  { Sink.push; finish }

(* ---- Hash aggregation fast path with bounded-memory spill-to-sort fallback ---- *)

type hash_agg_kind =
  | HCount
  | HSum of int Rexpr.t
  | HXor of int Rexpr.t
  | HMin of int Rexpr.t
  | HMax of int Rexpr.t

let classify_agg (Rexpr.Any_agg a) =
  match a with
  | Rexpr.Count -> Some HCount
  | Rexpr.Sum e -> Some (HSum e)
  | Rexpr.Xor e -> Some (HXor e)
  | Rexpr.Min e -> (
      match Type.equal (Rexpr.ty e) Type.Int with
      | Some Equal -> Some (HMin e)
      | None -> None)
  | Rexpr.Max e -> (
      match Type.equal (Rexpr.ty e) Type.Int with
      | Some Equal -> Some (HMax e)
      | None -> None)
  | _ -> None

let can_hash_agg (schema : Schema.t) keys sort_keys aggs =
  match (keys, sort_keys) with
  | [ k ], [ sk ] when k = sk -> (
      match schema.(k).Schema.ty with
      | Type.Any Type.Int | Type.Any Type.String ->
          Array.for_all (fun a -> Option.is_some (classify_agg a)) aggs
      | _ -> false)
  | _ -> false

type hash_agg_state = {
  kind : hash_agg_kind;
  mutable vals : int array;
  mutable has : bytes;
}

let grow_int_array a cap =
  let a' = Array.make cap 0 in
  Array.blit a 0 a' 0 (Array.length a);
  a'

let grow_bytes b cap =
  let b' = Bytes.make cap '\000' in
  Bytes.blit b 0 b' 0 (Bytes.length b);
  b'

let hash_int x =
  let h = ((x lxor (x lsr 30)) * 0xbf58476d1ce4e5b) land max_int in
  h lxor (h lsr 27)

let hash_group_by ~scratch ~batch_size (schema : Schema.t) keys aggs (sink : Sink.t) =
  let key_col = List.hd keys in
  let key_ty = schema.(key_col).Schema.ty in
  let is_string_key = match key_ty with Type.Any Type.String -> true | _ -> false in
  let kinds = Array.map (fun a -> Option.get (classify_agg a)) aggs in
  let naggs = Array.length kinds in
  let max_groups =
    if Budget.available () < 4 * 1024 * 1024 then 4096 else 65_536
  in
  let init_cap = 256 in
  let cap = ref init_cap in
  let g_keys = ref (Array.make init_cap 0) in
  let states =
    Array.map
      (fun kind ->
        {
          kind;
          vals = Array.make init_cap 0;
          has = (match kind with HCount -> Bytes.empty | _ -> Bytes.make init_cap '\000');
        })
      kinds
  in
  let ngroups = ref 0 in
  let null_gid = ref (-1) in
  let ht_size = ref 512 in
  let ht_keys = ref (Array.make 512 0) in
  let ht_gids = ref (Array.make 512 (-1)) in
  let base_dict : Dict.t option ref = ref None in
  let rows_seen = ref 0 in
  let bypass = ref false in
  let fallback : Sink.t option ref = ref None in
  let ensure_group_cap needed =
    if needed > !cap then begin
      let cap' = max needed (!cap * 2) in
      g_keys := grow_int_array !g_keys cap';
      for j = 0 to naggs - 1 do
        let st = Array.unsafe_get states j in
        st.vals <- grow_int_array st.vals cap';
        match st.kind with
        | HCount -> ()
        | _ -> st.has <- grow_bytes st.has cap'
      done;
      cap := cap'
    end
  in
  let rehash () =
    let old_k = !ht_keys and old_g = !ht_gids in
    let new_sz = !ht_size * 2 in
    let new_k = Array.make new_sz 0 and new_g = Array.make new_sz (-1) in
    let mask = new_sz - 1 in
    for i = 0 to Array.length old_g - 1 do
      let g = Array.unsafe_get old_g i in
      if g >= 0 then begin
        let k = Array.unsafe_get old_k i in
        let slot = ref (hash_int k land mask) in
        while Array.unsafe_get new_g !slot >= 0 do
          slot := (!slot + 1) land mask
        done;
        Array.unsafe_set new_k !slot k;
        Array.unsafe_set new_g !slot g
      end
    done;
    ht_size := new_sz;
    ht_keys := new_k;
    ht_gids := new_g
  in
  let alloc_gid key =
    let g = !ngroups in
    ensure_group_cap (g + 1);
    Array.unsafe_set !g_keys g key;
    for j = 0 to naggs - 1 do
      let st = Array.unsafe_get states j in
      Array.unsafe_set st.vals g 0;
      match st.kind with HCount -> () | _ -> Bytes.unsafe_set st.has g '\000'
    done;
    ngroups := g + 1;
    g
  in
  let find_or_add key =
    if (!ngroups + 1) * 2 >= !ht_size then rehash ();
    let mask = !ht_size - 1 in
    let hk = !ht_keys and hg = !ht_gids in
    let slot = ref (hash_int key land mask) in
    let rec probe () =
      let g = Array.unsafe_get hg !slot in
      if g < 0 then begin
        let g = alloc_gid key in
        Array.unsafe_set hk !slot key;
        Array.unsafe_set hg !slot g;
        g
      end
      else if Array.unsafe_get hk !slot = key then g
      else begin
        slot := (!slot + 1) land mask;
        probe ()
      end
    in
    probe ()
  in
  let get_null_gid () =
    if !null_gid >= 0 then !null_gid
    else begin
      let g = alloc_gid 0 in
      null_gid := g;
      g
    end
  in
  let ensure_fallback () =
    match !fallback with
    | Some s -> s
    | None ->
        let partial_schema =
          Array.init (1 + naggs) (fun i ->
              if i = 0 then schema.(key_col)
              else
                {
                  Schema.id = Schema.fresh_id ();
                  name = Printf.sprintf "_p%d" i;
                  ty = Type.Any Type.Int;
                  origin = None;
                  alias = None;
                })
        in
        let partial_types = Array.map (fun (e : Schema.entry) -> e.ty) partial_schema in
        let final_aggs =
          Array.mapi
            (fun j k ->
              let inp = Rexpr.Input (Type.Int, 1 + j) in
              match k with
              | HCount | HSum _ -> Rexpr.Any_agg (Rexpr.Sum inp)
              | HXor _ -> Rexpr.Any_agg (Rexpr.Xor inp)
              | HMin _ -> Rexpr.Any_agg (Rexpr.Min inp)
              | HMax _ -> Rexpr.Any_agg (Rexpr.Max inp))
            kinds
        in
        let final_gb = group_by ~scratch ~batch_size partial_schema [ 0 ] final_aggs sink in
        let s = Sort_op.sort ~batch_size ~scratch ~keys:[ 0 ] partial_types final_gb in
        fallback := Some s;
        s
  in
  let emit_gids (order : int array) (target : Sink.t) =
    let total = Array.length order in
    let ng = !null_gid in
    let pos = ref 0 in
    while !pos < total do
      let n = min batch_size (total - !pos) in
      let has_null =
        ng >= 0 && !pos = 0 && Array.unsafe_get order 0 = ng
      in
      let key_col_out =
        let validity =
          if not has_null then None
          else
            let v = B.create B.uint8 n in
            A.unsafe_set v 0 0;
            for k = 1 to n - 1 do
              A.unsafe_set v k 1
            done;
            Some v
        in
        if is_string_key then
          let dict = Option.get !base_dict in
          let codes = B.create B.int32 n in
          for k = 0 to n - 1 do
            let g = Array.unsafe_get order (!pos + k) in
            A.unsafe_set codes k (if g = ng then 0l else Int32.of_int (Array.unsafe_get !g_keys g))
          done;
          Column.Any (Column.of_codes_unchecked ?validity dict codes)
        else
          let buf = B.create B.int64 n in
          for k = 0 to n - 1 do
            let g = Array.unsafe_get order (!pos + k) in
            A.unsafe_set buf k (if g = ng then 0L else Int64.of_int (Array.unsafe_get !g_keys g))
          done;
          Column.Any (Column.of_ints ?validity buf)
      in
      let cols = Array.make (1 + naggs) key_col_out in
      for j = 0 to naggs - 1 do
        let st = Array.unsafe_get states j in
        let buf = B.create B.int64 n in
        match st.kind with
        | HCount ->
            for k = 0 to n - 1 do
              let g = Array.unsafe_get order (!pos + k) in
              A.unsafe_set buf k (Int64.of_int (Array.unsafe_get st.vals g))
            done;
            cols.(1 + j) <- Column.Any (Column.of_ints buf)
        | _ ->
            let any_null = ref false in
            for k = 0 to n - 1 do
              let g = Array.unsafe_get order (!pos + k) in
              if Bytes.unsafe_get st.has g = '\000' then any_null := true
              else A.unsafe_set buf k (Int64.of_int (Array.unsafe_get st.vals g))
            done;
            let validity =
              if not !any_null then None
              else
                let v = B.create B.uint8 n in
                for k = 0 to n - 1 do
                  let g = Array.unsafe_get order (!pos + k) in
                  A.unsafe_set v k (if Bytes.unsafe_get st.has g = '\000' then 0 else 1)
                done;
                Some v
            in
            cols.(1 + j) <- Column.Any (Column.of_ints ?validity buf)
      done;
      target.push { Batch.length = n; columns = cols; selection = None };
      pos := !pos + n
    done
  in
  let flush_to_fallback () =
    let total = !ngroups in
    if total > 0 then begin
      let sort_sink = ensure_fallback () in
      let ng = !null_gid in
      let order =
        if ng < 0 then Array.init total Fun.id
        else begin
          let a = Array.make total 0 in
          a.(0) <- ng;
          let idx = ref 1 in
          for g = 0 to total - 1 do
            if g <> ng then begin
              Array.unsafe_set a !idx g;
              incr idx
            end
          done;
          a
        end
      in
      emit_gids order sort_sink;
      ngroups := 0;
      null_gid := -1;
      Array.fill !ht_gids 0 !ht_size (-1)
    end
  in
  let forward_batch (b : Batch.t) =
    let sort_sink = ensure_fallback () in
    let n = b.length in
    let cols = Array.make (1 + naggs) b.columns.(key_col) in
    for j = 0 to naggs - 1 do
      cols.(1 + j) <-
        (match Array.unsafe_get kinds j with
        | HCount ->
            let ones = B.create B.int64 n in
            for i = 0 to n - 1 do
              A.unsafe_set ones i 1L
            done;
            Column.Any (Column.of_ints ones)
        | HSum e | HXor e | HMin e | HMax e -> Column.Any (Eval.eval e b))
    done;
    sort_sink.push { Batch.length = n; columns = cols; selection = None }
  in
  let gids_buf = ref (Array.make 4096 0) in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then begin
      if !bypass then forward_batch b
      else begin
        let dict_ok =
          if not is_string_key then true
          else
            let kc = Column.cast Type.String b.columns.(key_col) in
            let (Column.Strings { dict; _ }) = Column.data kc in
            match !base_dict with
            | None ->
                base_dict := Some dict;
                true
            | Some d -> d == dict
        in
        if not dict_ok then begin
          flush_to_fallback ();
          bypass := true;
          forward_batch b
        end
        else begin
          rows_seen := !rows_seen + n;
          if Array.length !gids_buf < n then gids_buf := Array.make n 0;
          let gids = !gids_buf in
          let eval_cols =
            Array.map
              (fun k ->
                match k with
                | HCount -> None
                | HSum e | HXor e | HMin e | HMax e -> Some (Eval.eval e b))
              kinds
          in
          let apply_range lo hi =
            for j = 0 to naggs - 1 do
              let st = Array.unsafe_get states j in
              let vals = st.vals in
              match st.kind with
              | HCount ->
                  for i = lo to hi - 1 do
                    let g = Array.unsafe_get gids i in
                    Array.unsafe_set vals g (Array.unsafe_get vals g + 1)
                  done
              | HSum _ -> (
                  let c = Option.get (Array.unsafe_get eval_cols j) in
                  let xs = Column.to_int64s c in
                  let has = st.has in
                  match Column.validity c with
                  | None ->
                      for i = lo to hi - 1 do
                        let g = Array.unsafe_get gids i in
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if Bytes.unsafe_get has g = '\000' then begin
                          Array.unsafe_set vals g v;
                          Bytes.unsafe_set has g '\001'
                        end
                        else Array.unsafe_set vals g (Array.unsafe_get vals g + v)
                      done
                  | Some vbuf ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get vbuf i <> 0 then begin
                          let g = Array.unsafe_get gids i in
                          let v = Int64.to_int (A.unsafe_get xs i) in
                          if Bytes.unsafe_get has g = '\000' then begin
                            Array.unsafe_set vals g v;
                            Bytes.unsafe_set has g '\001'
                          end
                          else Array.unsafe_set vals g (Array.unsafe_get vals g + v)
                        end
                      done)
              | HXor _ -> (
                  let c = Option.get (Array.unsafe_get eval_cols j) in
                  let xs = Column.to_int64s c in
                  let has = st.has in
                  match Column.validity c with
                  | None ->
                      for i = lo to hi - 1 do
                        let g = Array.unsafe_get gids i in
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if Bytes.unsafe_get has g = '\000' then begin
                          Array.unsafe_set vals g v;
                          Bytes.unsafe_set has g '\001'
                        end
                        else Array.unsafe_set vals g (Array.unsafe_get vals g lxor v)
                      done
                  | Some vbuf ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get vbuf i <> 0 then begin
                          let g = Array.unsafe_get gids i in
                          let v = Int64.to_int (A.unsafe_get xs i) in
                          if Bytes.unsafe_get has g = '\000' then begin
                            Array.unsafe_set vals g v;
                            Bytes.unsafe_set has g '\001'
                          end
                          else Array.unsafe_set vals g (Array.unsafe_get vals g lxor v)
                        end
                      done)
              | HMin _ -> (
                  let c = Option.get (Array.unsafe_get eval_cols j) in
                  let xs = Column.to_int64s c in
                  let has = st.has in
                  match Column.validity c with
                  | None ->
                      for i = lo to hi - 1 do
                        let g = Array.unsafe_get gids i in
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if Bytes.unsafe_get has g = '\000' || v < Array.unsafe_get vals g then begin
                          Array.unsafe_set vals g v;
                          Bytes.unsafe_set has g '\001'
                        end
                      done
                  | Some vbuf ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get vbuf i <> 0 then begin
                          let g = Array.unsafe_get gids i in
                          let v = Int64.to_int (A.unsafe_get xs i) in
                          if Bytes.unsafe_get has g = '\000' || v < Array.unsafe_get vals g then begin
                            Array.unsafe_set vals g v;
                            Bytes.unsafe_set has g '\001'
                          end
                        end
                      done)
              | HMax _ -> (
                  let c = Option.get (Array.unsafe_get eval_cols j) in
                  let xs = Column.to_int64s c in
                  let has = st.has in
                  match Column.validity c with
                  | None ->
                      for i = lo to hi - 1 do
                        let g = Array.unsafe_get gids i in
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if Bytes.unsafe_get has g = '\000' || v > Array.unsafe_get vals g then begin
                          Array.unsafe_set vals g v;
                          Bytes.unsafe_set has g '\001'
                        end
                      done
                  | Some vbuf ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get vbuf i <> 0 then begin
                          let g = Array.unsafe_get gids i in
                          let v = Int64.to_int (A.unsafe_get xs i) in
                          if Bytes.unsafe_get has g = '\000' || v > Array.unsafe_get vals g then begin
                            Array.unsafe_set vals g v;
                            Bytes.unsafe_set has g '\001'
                          end
                        end
                      done)
            done
          in
          let pos = ref 0 in
          if is_string_key then begin
            let kc = Column.cast Type.String b.columns.(key_col) in
            let (Column.Strings { codes; _ }) = Column.data kc in
            let kval = Column.validity kc in
            let seg_start = ref 0 in
            while !pos < n do
              let i = !pos in
              let g =
                match kval with
                | Some v when A.unsafe_get v i = 0 -> get_null_gid ()
                | _ -> find_or_add (Int32.to_int (A.unsafe_get codes i))
              in
              Array.unsafe_set gids i g;
              incr pos;
              if !ngroups >= max_groups
                 || (!ngroups = 8192 && !rows_seen < 12_288)
              then begin
                apply_range !seg_start !pos;
                let low_reduction = !rows_seen < !ngroups * 2 in
                flush_to_fallback ();
                seg_start := !pos;
                if low_reduction then begin
                  bypass := true;
                  if !pos < n then begin
                    let rem = n - !pos in
                    let sub_cols =
                      Array.map
                        (fun (Column.Any c) -> Column.Any (Column.sub c ~pos:!pos ~len:rem))
                        b.columns
                    in
                    forward_batch { Batch.length = rem; columns = sub_cols; selection = None };
                    pos := n
                  end
                end
              end
            done;
            if !seg_start < !pos then apply_range !seg_start !pos
          end
          else begin
            let kc = Column.cast Type.Int b.columns.(key_col) in
            let xs = Column.to_int64s kc in
            let kval = Column.validity kc in
            let seg_start = ref 0 in
            while !pos < n do
              let i = !pos in
              let g =
                match kval with
                | Some v when A.unsafe_get v i = 0 -> get_null_gid ()
                | _ -> find_or_add (Int64.to_int (A.unsafe_get xs i))
              in
              Array.unsafe_set gids i g;
              incr pos;
              if !ngroups >= max_groups
                 || (!ngroups = 8192 && !rows_seen < 12_288)
              then begin
                apply_range !seg_start !pos;
                let low_reduction = !rows_seen < !ngroups * 2 in
                flush_to_fallback ();
                seg_start := !pos;
                if low_reduction then begin
                  bypass := true;
                  if !pos < n then begin
                    let rem = n - !pos in
                    let sub_cols =
                      Array.map
                        (fun (Column.Any c) -> Column.Any (Column.sub c ~pos:!pos ~len:rem))
                        b.columns
                    in
                    forward_batch { Batch.length = rem; columns = sub_cols; selection = None };
                    pos := n
                  end
                end
              end
            done;
            if !seg_start < !pos then apply_range !seg_start !pos
          end
        end
      end
    end
  in
  let finish () =
    match !fallback with
    | Some sort_sink ->
        flush_to_fallback ();
        sort_sink.finish ()
    | None ->
        let total = !ngroups in
        if total > 0 then begin
          let ng = !null_gid in
          let non_null_n = if ng >= 0 then total - 1 else total in
          let non_null = Array.make non_null_n 0 in
          let idx = ref 0 in
          for g = 0 to total - 1 do
            if g <> ng then begin
              Array.unsafe_set non_null !idx g;
              incr idx
            end
          done;
          let keys_arr = !g_keys in
          if is_string_key then begin
            let dict = Option.get !base_dict in
            Array.sort
              (fun a b ->
                Dict.compare dict (Array.unsafe_get keys_arr a) dict (Array.unsafe_get keys_arr b))
              non_null
          end
          else
            Array.sort
              (fun a b -> Int.compare (Array.unsafe_get keys_arr a) (Array.unsafe_get keys_arr b))
              non_null;
          let order =
            if ng < 0 then non_null
            else begin
              let a = Array.make total 0 in
              a.(0) <- ng;
              Array.blit non_null 0 a 1 non_null_n;
              a
            end
          in
          emit_gids order sink
        end;
        sink.finish ()
  in
  { Sink.push; finish }
