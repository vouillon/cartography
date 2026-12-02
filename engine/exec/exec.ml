module Builder = Column.Builder

type sink = { push : Batch.t -> unit; finish : unit -> unit }

let default_batch_size = 4096

(* ---- Helpers on packed columns ---- *)

let compare_any (Column.Any a) i b j =
  Column.compare_at a i (Column.cast (Column.ty a) b) j

let add_from (Builder.Any b) c i = Builder.add_from b (Column.cast (Builder.ty b) c) i
let finish_any (Builder.Any b) = Column.Any (Builder.finish b)
let builder_for (Type.Any ty) = Builder.Any (Builder.create ty)

(* A builder that copies codes from strings of this column's dictionary. *)
let builder_like (Column.Any c) =
  Builder.Any (Builder.create ?dict:(Column.dict c) (Column.ty c))

let any_dict (Column.Any c) = Column.dict c
let gather_any (Column.Any c) rows = Column.Any (Column.gather c rows)
let column_length (Column.Any c) = Column.length c

(* Rows [i] and [j] agree on the given columns. *)
let same_on (cols_a : Column.any array) i (cols_b : Column.any array) j positions =
  List.for_all (fun k -> compare_any cols_a.(k) i cols_b.(k) j = 0) positions

(* Pushes materialised columns as batches, rows taken in [order]. *)
let emit ~batch_size (columns : Column.any array) order sink =
  let n = Array.length order in
  let pos = ref 0 in
  while !pos < n do
    let len = min batch_size (n - !pos) in
    let rows = Array.sub order !pos len in
    sink.push
      {
        length = len;
        columns = Array.map (fun c -> gather_any c rows) columns;
        selection = None;
      };
    pos := !pos + len
  done;
  sink.finish ()

(* ---- Sources and streaming operators ---- *)

(* Chunks of a stored table (row groups) are read one at a time; those for which
   [keep] is false are skipped. *)
let scan ?keep ~batch_size table columns sink =
  Table.iter_chunks ~columns ?keep table (fun columns ->
      let n = if Array.length columns = 0 then 0 else column_length columns.(0) in
      let pos = ref 0 in
      while !pos < n do
        let len = min batch_size (n - !pos) in
        let sub (Column.Any c) = Column.Any (Column.sub c ~pos:!pos ~len) in
        sink.push { length = len; columns = Array.map sub columns; selection = None };
        pos := !pos + len
      done);
  sink.finish ()

(* ---- Zone maps ----

   A filter right above a scan skips the chunks where one of the conjuncts of its
   condition, of the form [column op constant] on an int column, is false for every
   value in the chunk's [min, max] range (or where the column is all null, since a
   comparison with null is never true). The filter still runs on the chunks kept. *)

let rec conjuncts (e : bool Rexpr.t) =
  match e with Rexpr.And (a, b) -> conjuncts a @ conjuncts b | e -> [ e ]

let flip (c : Expr.cmp) : Expr.cmp =
  match c with Lt -> Gt | Le -> Ge | Gt -> Lt | Ge -> Le | Eq -> Eq | Ne -> Ne

(* [(position in the scan's output, op, constant)]. *)
let int_input : type a. a Rexpr.t -> int option = function
  | Rexpr.Input (Type.Int, i) -> Some i
  | _ -> None

let int_const : type a. a Rexpr.t -> int option = function
  | Rexpr.Const (Type.Int, c) -> Some (c : int)
  | _ -> None

let int_bound (e : bool Rexpr.t) =
  match e with
  | Rexpr.Compare (cmp, a, b) -> (
      match (int_input a, int_const b, int_const a, int_input b) with
      | Some i, Some c, _, _ -> Some (i, cmp, c)
      | _, _, Some c, Some i -> Some (i, flip cmp, c)
      | _ -> None)
  | _ -> None

let may_hold (cmp : Expr.cmp) c (mn, mx) =
  match cmp with
  | Eq -> mn <= c && c <= mx
  | Ne -> not (mn = c && mx = c)
  | Lt -> mn < c
  | Le -> mn <= c
  | Gt -> mx > c
  | Ge -> mx >= c

let zone_filter table columns preds =
  let columns = Array.of_list columns in
  match List.filter_map int_bound (List.concat_map conjuncts preds) with
  | [] -> None
  | bounds ->
      Some
        (fun chunk ->
          List.for_all
            (fun (i, cmp, c) ->
              match Table.zone table ~chunk ~column:columns.(i) with
              | Table.Unknown -> true
              | Table.No_value -> false
              | Table.Range (mn, mx) -> may_hold cmp c (Int64.to_int mn, Int64.to_int mx))
            bounds)

(* A chain of filters over a scan: the scan and the conditions, outermost first. *)
let rec filtered_scan (p : Physical.t) =
  match (p.op, p.inputs) with
  | Physical.Scan { table; columns }, [] -> Some (table, columns, [])
  | Physical.Filter pred, [ input ] ->
      Option.map (fun (t, c, preds) -> (t, c, pred :: preds)) (filtered_scan input)
  | _ -> None

let filter pred sink =
  { sink with push = (fun b -> Option.iter sink.push (Eval.filter pred b)) }

let project exprs sink =
  {
    sink with
    push =
      (fun b ->
        sink.push
          {
            b with
            columns = Array.map (fun (Rexpr.Any e) -> Column.Any (Eval.eval e b)) exprs;
          });
  }

(* Input: equal rows are adjacent. Keeps the first row of each run. *)
let distinct sink =
  let previous = ref None in
  let all b = List.init (Array.length b.Batch.columns) Fun.id in
  {
    sink with
    push =
      (fun b ->
        let keep = ref [] in
        Batch.iter_rows b (fun i ->
            (match !previous with
            | Some (pb, pi) when same_on pb.Batch.columns pi b.columns i (all b) -> ()
            | _ -> keep := i :: !keep);
            previous := Some (b, i));
        Option.iter sink.push (Batch.select b (List.rev !keep)));
  }

(* ---- Collecting ---- *)

let collector (schema : Schema.t) =
  let builders = ref None in
  let get b =
    match !builders with
    | Some bs -> bs
    | None ->
        let bs = Array.map builder_like b.Batch.columns in
        builders := Some bs;
        bs
  in
  let push (b : Batch.t) =
    let bs = get b in
    match b.selection with
    | None ->
        Array.iteri
          (fun k (Builder.Any bld) ->
            Builder.append bld
              (Column.cast (Builder.ty bld) b.columns.(k))
              ~pos:0 ~len:b.length)
          bs
    | Some _ ->
        Batch.iter_rows b (fun i ->
            Array.iteri (fun k bld -> add_from bld b.columns.(k) i) bs)
  in
  let result () =
    match !builders with
    | Some bs -> Array.map finish_any bs
    | None -> Array.map (fun (e : Schema.entry) -> finish_any (builder_for e.ty)) schema
  in
  ({ push; finish = ignore }, result)

(* ---- Merge join ---- *)

let merge_join ~batch_size kind left_keys right_keys (right : Column.any array) sink =
  let m = if Array.length right = 0 then 0 else column_length right.(0) in
  let keys = List.combine left_keys right_keys in
  let compare_rows (b : Batch.t) i j =
    let rec go = function
      | [] -> 0
      | (l, r) :: ks ->
          let c = compare_any b.columns.(l) i right.(r) j in
          if c <> 0 then c else go ks
    in
    go keys
  in
  let null_key (b : Batch.t) i =
    List.exists
      (fun l ->
        let (Column.Any c) = b.columns.(l) in
        Column.is_null c i)
      left_keys
  in
  (* Left rows come in key order, so the start of the matching run of right
     rows only moves forward. The last run is cached for duplicate left keys. *)
  let lo = ref 0 and run = ref (-1, -1) in
  let matches b i =
    if null_key b i then (0, 0)
    else begin
      while !lo < m && compare_rows b i !lo > 0 do
        incr lo
      done;
      let start, stop = !run in
      if start = !lo && stop > start && compare_rows b i start = 0 then (start, stop)
      else begin
        let hi = ref !lo in
        while !hi < m && compare_rows b i !hi = 0 do
          incr hi
        done;
        run := (!lo, !hi);
        (!lo, !hi)
      end
    end
  in
  let push_pairs (b : Batch.t) pairs =
    let pairs = Array.of_list pairs in
    let n = Array.length pairs in
    let pos = ref 0 in
    while !pos < n do
      let len = min batch_size (n - !pos) in
      let chunk = Array.sub pairs !pos len in
      let lrows = Array.map fst chunk and rrows = Array.map snd chunk in
      sink.push
        {
          length = len;
          columns =
            Array.append
              (Array.map (fun c -> gather_any c lrows) b.columns)
              (Array.map (fun c -> gather_any c rrows) right);
          selection = None;
        };
      pos := !pos + len
    done
  in
  let push (b : Batch.t) =
    match kind with
    | Logical.Semi | Logical.Anti ->
        let keep = ref [] in
        Batch.iter_rows b (fun i ->
            let lo, hi = matches b i in
            if hi > lo = (kind = Logical.Semi) then keep := i :: !keep);
        Option.iter sink.push (Batch.select b (List.rev !keep))
    | Logical.Inner | Logical.Left ->
        let pairs = ref [] in
        Batch.iter_rows b (fun i ->
            let lo, hi = matches b i in
            if hi > lo then
              for j = lo to hi - 1 do
                pairs := (i, j) :: !pairs
              done
            else if kind = Logical.Left then pairs := (i, -1) :: !pairs);
        push_pairs b (List.rev !pairs)
  in
  { sink with push }

(* ---- Group by ---- *)

(* The state of one aggregate over the current group. *)
type accumulator = {
  prepare : Batch.t -> unit;  (** Evaluates the arguments on a new batch. *)
  step : int -> unit;  (** Adds a row of the current batch. *)
  emit : unit -> unit;  (** Appends the group's result to the output; resets. *)
  take : unit -> Column.any;  (** The output so far; starts a new one. *)
}

(* The rows of the current group for the inputs of a user-defined aggregate. *)
type group_rows = {
  g_prepare : Batch.t -> unit;
  g_step : int -> unit;
  g_group : unit -> Expr.group;  (** The group so far; starts a new one. *)
}

let group_rows (inputs : (Expr.any * Rexpr.any) list) =
  let inputs = Array.of_list inputs in
  (* Builders take the dictionaries of the input columns, so that strings are copied as
     codes. *)
  let dicts = Array.make (Array.length inputs) None in
  let builders () =
    Array.mapi
      (fun k (_, Rexpr.Any e) -> Builder.Any (Builder.create ?dict:dicts.(k) (Rexpr.ty e)))
      inputs
  in
  let rows = ref None and count = ref 0 and cols = ref [||] in
  let get () =
    match !rows with
    | Some r -> r
    | None ->
        let r = builders () in
        rows := Some r;
        r
  in
  {
    g_prepare =
      (fun b ->
        cols := Array.map (fun (_, Rexpr.Any e) -> Column.Any (Eval.eval e b)) inputs;
        Array.iteri (fun k c -> if dicts.(k) = None then dicts.(k) <- any_dict c) !cols);
    g_step =
      (fun i ->
        incr count;
        let r = get () in
        Array.iteri (fun k bld -> add_from bld !cols.(k) i) r);
    g_group =
      (fun () ->
        let r = get () in
        let inputs =
          Array.to_list
            (Array.mapi
               (fun k bld ->
                 let (Column.Any c) = finish_any bld in
                 (fst inputs.(k), Slice.Any (Slice.of_column c)))
               r)
        in
        let g = { Expr.length = !count; inputs } in
        rows := None;
        count := 0;
        g);
  }

(* A multi-output aggregate, shared by its fields within one group_by. *)
type record_state = {
  rows : group_rows;
  mutable owner : int option;  (** The field that computes the record. *)
  mutable out : Expr.record_out option;  (** Of the last group. *)
}

let accumulator records (Rexpr.Any_agg agg) =
  let ty = Rexpr.agg_ty agg in
  (* The output builder shares the dictionary of the argument (known once a
     batch is seen), so that strings pass through as codes. *)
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
  let arg e =
    let col = ref None in
    ( (fun b ->
        let c = Eval.eval e b in
        if !dict = None then dict := Column.dict c;
        col := Some c),
      fun () -> Option.get !col )
  in
  let make prepare step emit = { prepare; step; emit; take } in
  let add_opt = function
    | Some v -> Builder.add (builder ()) v
    | None -> Builder.add_null (builder ())
  in
  let fold e init f result =
    let prepare, col = arg e in
    let state = ref init in
    make prepare
      (fun i -> Option.iter (fun v -> state := f !state v) (Column.get_opt (col ()) i))
      (fun () ->
        add_opt (result !state);
        state := init)
  in
  (* Keeps a reference to the chosen row, copied to the output at the end of
     the group. *)
  let choose e keep =
    let prepare, col = arg e in
    let row = ref None in
    make prepare
      (fun i ->
        let c = col () in
        match !row with
        | Some (c', i') when not (keep c' i' c i) -> ()
        | _ -> row := Some (c, i))
      (fun () ->
        (match !row with
        | Some (c, i) -> Builder.add_from (builder ()) c i
        | None -> Builder.add_null (builder ()));
        row := None)
  in
  let pick e take_first = choose e (fun _ _ _ _ -> not take_first) in
  let extremum e better =
    let prepare, step, emit =
      let a =
        choose e (fun c' i' c i ->
            (not (Column.is_null c i))
            && (Column.is_null c' i' || better (Column.compare_at c i c' i')))
      in
      (a.prepare, a.step, a.emit)
    in
    make prepare step emit
  in
  match agg with
  | Rexpr.Count ->
      let n = ref 0 in
      make ignore
        (fun _ -> incr n)
        (fun () ->
          Builder.add (builder ()) !n;
          n := 0)
  | Rexpr.Sum e -> fold e None (fun s v -> Some (Option.value s ~default:0 + v)) Fun.id
  | Rexpr.Xor e -> fold e None (fun s v -> Some (Option.value s ~default:0 lxor v)) Fun.id
  | Rexpr.Sum_float e ->
      fold e None (fun s v -> Some (Option.value s ~default:0. +. v)) Fun.id
  | Rexpr.Min e -> extremum e (fun c -> c < 0)
  | Rexpr.Max e -> extremum e (fun c -> c > 0)
  | Rexpr.First e -> pick e true
  | Rexpr.Last e -> pick e false
  | Rexpr.List e ->
      (* Elements are copied as they come, then wrapped as one list. *)
      let prepare, col = arg e in
      let (Type.List elt) = ty in
      let elems = ref None in
      let elements () =
        match !elems with
        | Some b -> b
        | None ->
            let b = Builder.create ?dict:!dict elt in
            elems := Some b;
            b
      in
      make prepare
        (fun i ->
          let c = col () in
          if not (Column.is_null c i) then Builder.add_from (elements ()) c i)
        (fun () ->
          let values = Builder.finish (elements ()) in
          elems := None;
          let offsets =
            Engine_buffer.init Engine_buffer.int64 2 (fun k ->
                if k = 0 then 0L else Int64.of_int (Column.length values))
          in
          Builder.append (builder ()) (Column.of_offsets offsets values) ~pos:0 ~len:1)
  | Rexpr.Udf { name; inputs; f; _ } ->
      let rows = group_rows inputs in
      make rows.g_prepare rows.g_step (fun () ->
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
      if owner then shared.owner <- Some index;
      make
        (if owner then shared.rows.g_prepare else ignore)
        (if owner then shared.rows.g_step else ignore)
        (fun () ->
          if owner then begin
            let out = Expr.record_out record.udf in
            record.udf.r_f (shared.rows.g_group ()) out;
            shared.out <- Some out
          end;
          let out = Option.get shared.out in
          match out.slots.(index) with
          | Expr.Unset -> Builder.add_null (builder ())
          | Expr.Set (ty', v) -> (
              match Type.equal ty' ty with
              | Some Equal -> Builder.add (builder ()) v
              | None -> assert false (* checked by Record.set *)))

let group_by ~batch_size (schema : Schema.t) keys aggs sink =
  let records = Hashtbl.create 4 in
  Array.iter
    (fun (Rexpr.Any_agg a) ->
      match a with
      | Rexpr.Field { record; _ } when not (Hashtbl.mem records record.uid) ->
          Hashtbl.add records record.uid
            { rows = group_rows record.inputs; owner = None; out = None }
      | _ -> ())
    aggs;
  (* In order: the first field of a record computes it before the others copy it. *)
  let accs = Array.map (accumulator records) aggs in
  let key_types = List.map (fun k -> schema.(k).Schema.ty) keys in
  (* Key builders share the dictionaries of the input's key columns. *)
  let key_dicts = ref (List.map (fun _ -> None) keys) in
  let new_key_builders () =
    Array.of_list
      (List.map2
         (fun (Type.Any ty) dict -> Builder.Any (Builder.create ?dict ty))
         key_types !key_dicts)
  in
  let key_builders = ref None in
  let builders () =
    match !key_builders with
    | Some bs -> bs
    | None ->
        let bs = new_key_builders () in
        key_builders := Some bs;
        bs
  in
  let current = ref None (* first row of the current group *) and groups = ref 0 in
  let flush () =
    if !groups > 0 then begin
      let columns =
        Array.append
          (Array.map finish_any (builders ()))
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
        List.iteri (fun k key -> add_from bs.(k) b.columns.(key) i) keys
    | None -> ());
    Array.iter (fun a -> a.emit ()) accs;
    incr groups;
    if !groups >= batch_size then flush ()
  in
  let push (b : Batch.t) =
    if Option.is_none !current then
      key_dicts := List.map (fun k -> any_dict b.columns.(k)) keys;
    Array.iter (fun a -> a.prepare b) accs;
    Batch.iter_rows b (fun i ->
        (match !current with
        | Some (cb, ci) when same_on cb.Batch.columns ci b.columns i keys -> ()
        | Some _ ->
            close_group ();
            current := Some (b, i)
        | None -> current := Some (b, i));
        Array.iter (fun a -> a.step i) accs)
  in
  let finish () =
    (* Without keys, there is exactly one group, even for an empty input. *)
    if !current <> None || keys = [] then close_group ();
    flush ();
    sink.finish ()
  in
  { push; finish }

(* ---- Window ---- *)

(* A batch received but not emitted yet: its rows (without selection), the
   evaluated arguments of the functions, and where partitions start. *)
type pending = { batch : Batch.t; args : Column.any option array; starts : bool array }

let compact (b : Batch.t) =
  match b.selection with
  | None -> b
  | Some _ ->
      let rows = Array.init (Batch.rows b) (Batch.row b) in
      {
        length = Array.length rows;
        columns = Array.map (fun c -> gather_any c rows) b.columns;
        selection = None;
      }

(* Input sorted by partition, then by the window's order. Each batch is
   held back until the first row of the next one is known, which tells
   whether its last row ends a partition and gives [lead] its value. *)
let window within (funcs : Rexpr.any_win array) sink =
  let arg (Rexpr.Any_win w) b : Column.any option =
    let ev e = Some (Column.Any (Eval.eval e b)) in
    match w with
    | Rexpr.Running_sum { x; _ } -> ev x
    | Rexpr.Running_count { cond; _ } -> ev cond
    | Rexpr.Lag e | Rexpr.Lead e -> ev e
    | Rexpr.Index | Rexpr.Is_first | Rexpr.Is_last -> None
  in
  (* State carried from row to row, across batches. *)
  let counters = Array.make (Array.length funcs) 0 in
  let previous = ref None (* the last emitted batch *) in
  let pending = ref None in
  let emit p ~last_ends ~(next : pending option) =
    let n = p.batch.length in
    let ends i = if i < n - 1 then p.starts.(i + 1) else last_ends in
    let column k (Rexpr.Any_win w) =
      let ty = Rexpr.win_ty w in
      let args = Option.map (Column.cast ty) in
      let out =
        Builder.create ?dict:(Option.bind p.args.(k) any_dict) ty
      in
      let add_from (c : Column.any option) i = add_from (Builder.Any out) (Option.get c) i in
      (match w with
      | Rexpr.Index ->
          for i = 0 to n - 1 do
            counters.(k) <- (if p.starts.(i) then 0 else counters.(k) + 1);
            Builder.add out counters.(k)
          done
      | Rexpr.Is_first -> for i = 0 to n - 1 do Builder.add out p.starts.(i) done
      | Rexpr.Is_last -> for i = 0 to n - 1 do Builder.add out (ends i) done
      | Rexpr.Running_sum { exclusive; _ } ->
          let x = Column.cast Type.Int (Option.get p.args.(k)) in
          for i = 0 to n - 1 do
            if p.starts.(i) then counters.(k) <- 0;
            let before = counters.(k) in
            counters.(k) <- before + Option.value (Column.get_opt x i) ~default:0;
            Builder.add out (if exclusive then before else counters.(k))
          done
      | Rexpr.Running_count { exclusive; _ } ->
          let c = Column.cast Type.Bool (Option.get p.args.(k)) in
          for i = 0 to n - 1 do
            if p.starts.(i) then counters.(k) <- 0;
            let before = counters.(k) in
            if Column.get_opt c i = Some true then counters.(k) <- before + 1;
            Builder.add out (if exclusive then before else counters.(k))
          done
      | Rexpr.Lag _ ->
          ignore (args None : _ option);
          for i = 0 to n - 1 do
            if p.starts.(i) then Builder.add_null out
            else if i > 0 then add_from p.args.(k) (i - 1)
            else
              let q = Option.get !previous in
              add_from q.args.(k) (q.batch.length - 1)
          done
      | Rexpr.Lead _ ->
          for i = 0 to n - 1 do
            if ends i then Builder.add_null out
            else if i < n - 1 then add_from p.args.(k) (i + 1)
            else add_from (Option.get next).args.(k) 0
          done);
      Column.Any (Builder.finish out)
    in
    sink.push
      {
        length = n;
        columns = Array.append p.batch.columns (Array.mapi column funcs);
        selection = None;
      };
    previous := Some p
  in
  let push (b : Batch.t) =
    if Batch.rows b > 0 then begin
      let b = compact b in
      let starts =
        Array.init b.length (fun i ->
            if i > 0 then not (same_on b.columns (i - 1) b.columns i within)
            else
              match !pending with
              | None -> true
              | Some p -> not (same_on p.batch.columns (p.batch.length - 1) b.columns 0 within))
      in
      let e = { batch = b; args = Array.map (fun f -> arg f b) funcs; starts } in
      Option.iter (fun p -> emit p ~last_ends:starts.(0) ~next:(Some e)) !pending;
      pending := Some e
    end
  in
  let finish () =
    Option.iter (fun p -> emit p ~last_ends:true ~next:None) !pending;
    pending := None;
    sink.finish ()
  in
  { push; finish }

(* ---- Plans ---- *)

let rec run ?(batch_size = default_batch_size) (p : Physical.t) sink =
  match (p.op, p.inputs) with
  | Physical.Scan { table; columns }, [] -> scan ~batch_size table columns sink
  | Physical.Filter pred, [ input ] -> (
      match filtered_scan p with
      | Some (table, columns, preds) ->
          let sink = List.fold_left (fun sink pred -> filter pred sink) sink preds in
          scan ?keep:(zone_filter table columns preds) ~batch_size table columns sink
      | None -> run ~batch_size input (filter pred sink))
  | Physical.Project exprs, [ input ] -> run ~batch_size input (project exprs sink)
  | Physical.Sort keys, [ input ] ->
      let columns = collect ~batch_size input in
      let n = if Array.length columns = 0 then 0 else column_length columns.(0) in
      let order = Array.init n Fun.id in
      let compare i j =
        let rec go = function
          | [] -> 0
          | k :: ks ->
              let c = compare_any columns.(k) i columns.(k) j in
              if c <> 0 then c else go ks
        in
        go keys
      in
      Array.stable_sort compare order;
      emit ~batch_size columns order sink
  | Physical.Merge_join { kind; left_keys; right_keys }, [ left; right ] ->
      let right = collect ~batch_size right in
      run ~batch_size left (merge_join ~batch_size kind left_keys right_keys right sink)
  | Physical.Group_by { keys; aggs }, [ input ] ->
      run ~batch_size input (group_by ~batch_size input.schema keys aggs sink)
  | Physical.Distinct, [ input ] -> run ~batch_size input (distinct sink)
  | Physical.Window { within; funcs; _ }, [ input ] ->
      run ~batch_size input (window within funcs sink)
  | Physical.Limit n, [ input ] ->
      (* Stops the input once [n] rows have gone through. *)
      let exception Done in
      let seen = ref 0 in
      let push (b : Batch.t) =
        let k = Batch.rows b in
        if !seen + k <= n then begin
          seen := !seen + k;
          sink.push b
        end
        else begin
          let rows = List.init (n - !seen) (Batch.row b) in
          seen := n;
          Option.iter sink.push (Batch.select b rows)
        end;
        if !seen >= n then raise Done
      in
      (if n > 0 then
         try run ~batch_size input { push; finish = ignore } with Done -> ());
      sink.finish ()
  | Physical.Union, inputs ->
      (* Each input in turn, finished once at the end. *)
      List.iter (fun input -> run ~batch_size input { sink with finish = ignore }) inputs;
      sink.finish ()
  | _ -> invalid_arg "Exec.run: malformed plan"

and collect ?batch_size p =
  let sink, result = collector p.schema in
  run ?batch_size p sink;
  result ()
