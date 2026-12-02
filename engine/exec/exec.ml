module Builder = Column.Builder

type sink = Sink.t = { push : Batch.t -> unit; finish : unit -> unit }

let default_batch_size = 4096

(* ---- Helpers on packed columns ---- *)

let finish_any (Builder.Any b) = Column.Any (Builder.finish b)
let builder_for (Type.Any ty) = Builder.Any (Builder.create ty)

(* A builder that copies codes from strings of this column's dictionary. *)
let builder_like (Column.Any c) =
  Builder.Any (Builder.create ?dict:(Column.dict c) (Column.ty c))

let column_length (Column.Any c) = Column.length c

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
let distinct (sink : sink) =
  let previous = ref None in
  {
    sink with
    push =
      (fun b ->
        let b = Keys.compact b in
        let all = List.init (Array.length b.columns) Fun.id in
        let starts = Keys.run_starts b.columns all b.length in
        let starts =
          match !previous with
          | Some (pb : Batch.t) when Array.length starts > 0
                                    && Keys.equal_on pb.columns b.columns all (pb.length - 1) 0 ->
              Array.sub starts 1 (Array.length starts - 1)
          | _ -> starts
        in
        if b.length > 0 then previous := Some b;
        if Array.length starts > 0 then
          sink.push
            {
              b with
              selection =
                Some
                  (Engine_buffer.init Engine_buffer.int32 (Array.length starts) (fun k ->
                       Int32.of_int starts.(k)));
            });
  }

(* ---- Parallel scans ----

   A chain of filters and projections over a scan runs chunk by chunk (row groups) on the
   worker domains: each task reads a chunk, cuts it into batches and runs the chain on
   them; the calling domain pushes the results downstream in chunk order. *)

(* The scan, and the operators above it, bottom-up. *)
let rec fragment (p : Physical.t) =
  match (p.op, p.inputs) with
  | Physical.Scan { table; columns }, [] -> Some (table, columns, [])
  | (Physical.Filter _ | Physical.Project _), [ input ] ->
      Option.map (fun (t, c, ops) -> (t, c, ops @ [ p.op ])) (fragment input)
  | _ -> None

let apply_ops ops (b : Batch.t) =
  List.fold_left
    (fun b op ->
      match (b, op) with
      | None, _ -> None
      | Some b, Physical.Filter pred -> Eval.filter pred b
      | Some (b : Batch.t), Physical.Project exprs ->
          Some
            {
              b with
              columns = Array.map (fun (Rexpr.Any e) -> Column.Any (Eval.eval e b)) exprs;
            }
      | Some _, _ -> invalid_arg "Exec.apply_ops")
    (Some b) ops

let parallel_scan ~batch_size table columns ops sink =
  let rec leading = function Physical.Filter p :: rest -> p :: leading rest | _ -> [] in
  let keep = Option.value (zone_filter table columns (leading ops)) ~default:(fun _ -> true) in
  let chunks =
    Array.of_list (List.filter keep (List.init (Table.chunk_count table) Fun.id))
  in
  Engine_pool.Pool.map_ordered ~n:(Array.length chunks)
    (fun k ->
      let cols = Table.read_chunk ~columns table chunks.(k) in
      let n = if Array.length cols = 0 then 0 else column_length cols.(0) in
      let out = ref [] and pos = ref 0 in
      while !pos < n do
        let len = min batch_size (n - !pos) in
        let sub (Column.Any c) = Column.Any (Column.sub c ~pos:!pos ~len) in
        Option.iter
          (fun b -> out := b :: !out)
          (apply_ops ops { length = len; columns = Array.map sub cols; selection = None });
        pos := !pos + len
      done;
      List.rev !out)
    (fun _ batches -> List.iter sink.push batches);
  sink.finish ()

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
    let b = Keys.compact b in
    let bs = get b in
    Array.iteri
      (fun k (Builder.Any bld) ->
        Builder.append bld (Column.cast (Builder.ty bld) b.columns.(k)) ~pos:0 ~len:b.length)
      bs
  in
  let result () =
    match !builders with
    | Some bs -> Array.map finish_any bs
    | None -> Array.map (fun (e : Schema.entry) -> finish_any (builder_for e.ty)) schema
  in
  ({ push; finish = ignore }, result)

(* ---- Plans ---- *)

type ctx = { batch_size : int; scratch : Scratch.t }

let types (schema : Schema.t) = Array.map (fun (e : Schema.entry) -> e.ty) schema

let rec run_ctx ctx (p : Physical.t) sink =
  let batch_size = ctx.batch_size in
  match (p.op, p.inputs) with
  | (Physical.Scan _ | Physical.Filter _ | Physical.Project _), _
    when Engine_pool.Pool.parallel () && Option.is_some (fragment p) ->
      let table, columns, ops = Option.get (fragment p) in
      if Table.chunk_count table > 1 then parallel_scan ~batch_size table columns ops sink
      else run_sequential ctx p sink
  | _ -> run_sequential ctx p sink

and run_sequential ctx (p : Physical.t) sink =
  let batch_size = ctx.batch_size in
  match (p.op, p.inputs) with
  | Physical.Scan { table; columns }, [] -> scan ~batch_size table columns sink
  | Physical.Filter pred, [ input ] -> (
      match filtered_scan p with
      | Some (table, columns, preds) ->
          let sink = List.fold_left (fun sink pred -> filter pred sink) sink preds in
          scan ?keep:(zone_filter table columns preds) ~batch_size table columns sink
      | None -> run_ctx ctx input (filter pred sink))
  | Physical.Project exprs, [ input ] -> run_ctx ctx input (project exprs sink)
  | Physical.Sort keys, [ input ] ->
      run_ctx ctx input
        (Sort_op.sort ~batch_size ~scratch:ctx.scratch ~keys (types input.schema) sink)
  | Physical.Merge_join { kind; left_keys; right_keys }, [ left; right ] ->
      let store = store ctx right in
      if Store.spilled store then
        Fun.protect
          ~finally:(fun () -> Store.free store)
          (fun () ->
            run_ctx ctx left
              (Join_op.merge_join ~batch_size kind left_keys right_keys (types right.schema)
                 (Join_op.right_of_store store) sink))
      else
        in_memory ctx.scratch store (fun right_columns ->
            run_ctx ctx left
              (Join_op.merge_join ~batch_size kind left_keys right_keys (types right.schema)
                 (Join_op.right_of_columns right_columns) sink))
  | Physical.Lookup_join { kind; left_key; right_key }, [ left; right ] -> (
      let store = store ctx right in
      match Settings.memory () with
      | Some budget when Store.spilled store ->
          run_ctx ctx left
            (Join_op.lookup_join_partitioned ~batch_size ~scratch:ctx.scratch ~budget kind
               left_key right_key (types left.schema) (types right.schema) store sink)
      | _ ->
          in_memory ctx.scratch store (fun right_columns ->
              run_ctx ctx left (Join_op.lookup_join kind left_key right_key right_columns sink)))
  | Physical.Group_by { keys; aggs }, [ input ] ->
      run_ctx ctx input (Group_op.group_by ~batch_size input.schema keys aggs sink)
  | Physical.Distinct, [ input ] -> run_ctx ctx input (distinct sink)
  | Physical.Window { within; funcs; _ }, [ input ] ->
      run_ctx ctx input (Window_op.window within funcs sink)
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
      (if n > 0 then try run_ctx ctx input { push; finish = ignore } with Done -> ());
      sink.finish ()
  | Physical.Union, inputs ->
      (* Each input in turn, finished once at the end. *)
      List.iter (fun input -> run_ctx ctx input { sink with finish = ignore }) inputs;
      sink.finish ()
  | _ -> invalid_arg "Exec.run: malformed plan"

(* The rows of a store that did not spill, as one chunk: the chunks are concatenated and
   dropped, the reservation moves to the concatenation until [f] returns. *)
and in_memory scratch store f =
  let columns = Store.to_columns store in
  let bytes = Store.columns_bytes columns in
  Store.free store;
  Scratch.force scratch bytes;
  Fun.protect ~finally:(fun () -> Scratch.release scratch bytes) (fun () -> f columns)

(* The rows of a plan in a store, within the memory budget. *)
and store ctx (p : Physical.t) =
  let st = Store.create ctx.scratch (types p.schema) in
  (try run_ctx ctx p { push = Store.add st; finish = ignore }
   with e ->
     Store.free st;
     raise e);
  st

(* Scratch files go to the [.tmp/] of the first stored table the plan reads. *)
let rec scratch_root (p : Physical.t) =
  match p.op with
  | Physical.Scan { table; _ } -> Table.scratch table
  | _ -> List.find_map scratch_root p.inputs

let default_scratch () = Filename.concat (Filename.get_temp_dir_name ()) "osm-ng-scratch"

(* Column buffers are bigarrays, mostly short-lived. The GC accounts for their memory
   by speeding up the major collector (a full cycle per [custom_major_ratio]% of the
   heap allocated in buffers): with the default (44) and a small heap, it marked the
   heap hundreds of times per query. Raised once, unless OCAMLRUNPARAM sets it. *)
let gc_tuned = Atomic.make false

let tune_gc () =
  if not (Atomic.exchange gc_tuned true) then
    (let set_by_user =
       match Sys.getenv_opt "OCAMLRUNPARAM" with
       | Some p -> List.exists (fun o -> String.length o > 0 && o.[0] = 'M') (String.split_on_char ',' p)
       | None -> false
     in
     if not set_by_user then Gc.set { (Gc.get ()) with custom_major_ratio = 200 })

let run ?(batch_size = default_batch_size) (p : Physical.t) sink =
  tune_gc ();
  let root = match scratch_root p with Some r -> r | None -> default_scratch () in
  Scratch.with_scratch root (fun scratch -> run_ctx { batch_size; scratch } p sink)

let collect ?batch_size (p : Physical.t) =
  let sink, result = collector p.schema in
  run ?batch_size p sink;
  result ()
