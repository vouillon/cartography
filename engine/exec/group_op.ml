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
