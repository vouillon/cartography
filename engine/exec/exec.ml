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
      let n =
        if Array.length columns = 0 then 0 else column_length columns.(0)
      in
      let pos = ref 0 in
      while !pos < n do
        let len = min batch_size (n - !pos) in
        let sub (Column.Any c) = Column.Any (Column.sub c ~pos:!pos ~len) in
        sink.push
          { length = len; columns = Array.map sub columns; selection = None };
        pos := !pos + len
      done);
  sink.finish ()

(* ---- Zone maps ----

   A filter right above a scan skips the chunks where its condition cannot hold for any
   row in the chunk, using per-chunk min/max ranges for int, bool, and (code-range) string
   columns, or [No_value] for all-null chunks. The filter still runs on the chunks kept. *)

let flip (c : Expr.cmp) : Expr.cmp =
  match c with Lt -> Gt | Le -> Ge | Gt -> Lt | Ge -> Le | Eq -> Eq | Ne -> Ne

let int_input : type a. a Rexpr.t -> int option = function
  | Rexpr.Input (Type.Int, i) -> Some i
  | _ -> None

let int_const : type a. a Rexpr.t -> int option = function
  | Rexpr.Const (Type.Int, c) -> Some (c : int)
  | _ -> None

let str_input : type a. a Rexpr.t -> int option = function
  | Rexpr.Input (Type.String, i) -> Some i
  | _ -> None

let str_const : type a. a Rexpr.t -> string option = function
  | Rexpr.Const (Type.String, s) -> Some (s : string)
  | _ -> None

let may_hold (cmp : Expr.cmp) (c : int) ((mn : int), (mx : int)) =
  match cmp with
  | Eq -> mn <= c && c <= mx
  | Ne -> not (mn = c && mx = c)
  | Lt -> mn < c
  | Le -> mn <= c
  | Gt -> mx > c
  | Ge -> mx >= c

type zone_pred =
  | Z_true
  | Z_false
  | Z_int of int * Expr.cmp * int
  | Z_str_eq of int * int
  | Z_str_ne of int * int
  | Z_bool of int * bool
  | Z_and of zone_pred * zone_pred
  | Z_or of zone_pred * zone_pred

let rec compile_zone_pred dict (e : bool Rexpr.t) =
  match e with
  | Rexpr.And (a, b) -> (
      match (compile_zone_pred dict a, compile_zone_pred dict b) with
      | Z_false, _ | _, Z_false -> Z_false
      | Z_true, p | p, Z_true -> p
      | pa, pb -> Z_and (pa, pb))
  | Rexpr.Or (a, b) -> (
      match (compile_zone_pred dict a, compile_zone_pred dict b) with
      | Z_true, _ | _, Z_true -> Z_true
      | Z_false, p | p, Z_false -> p
      | pa, pb -> Z_or (pa, pb))
  | Rexpr.Input (Type.Bool, i) -> Z_bool (i, true)
  | Rexpr.Not (Rexpr.Input (Type.Bool, i)) -> Z_bool (i, false)
  | Rexpr.Compare (cmp, a, b) -> (
      match (int_input a, int_const b, int_const a, int_input b) with
      | Some i, Some c, _, _ -> Z_int (i, cmp, c)
      | _, _, Some c, Some i -> Z_int (i, flip cmp, c)
      | _ -> (
          match (dict, cmp) with
          | Some d, (Expr.Eq | Expr.Ne) -> (
              let sc =
                match (str_input a, str_const b, str_const a, str_input b) with
                | Some i, Some s, _, _ -> Some (i, s)
                | _, _, Some s, Some i -> Some (i, s)
                | _ -> None
              in
              match sc with
              | None -> Z_true
              | Some (i, s) -> (
                  match (Dict.find d s, cmp) with
                  | None, Expr.Eq -> Z_false
                  | None, Expr.Ne -> Z_true
                  | Some code, Expr.Eq -> Z_str_eq (i, code)
                  | Some code, Expr.Ne -> Z_str_ne (i, code)
                  | _ -> Z_true))
          | _ -> Z_true))
  | _ -> Z_true

let rec eval_zone_pred table columns chunk = function
  | Z_true -> true
  | Z_false -> false
  | Z_int (i, cmp, c) -> (
      match Table.zone table ~chunk ~column:columns.(i) with
      | Table.Unknown -> true
      | Table.No_value -> false
      | Table.Range (mn, mx) -> may_hold cmp c (Int64.to_int mn, Int64.to_int mx)
      )
  | Z_str_eq (i, code) -> (
      match Table.zone table ~chunk ~column:columns.(i) with
      | Table.Unknown -> true
      | Table.No_value -> false
      | Table.Range (mn, mx) ->
          let mn = Int64.to_int mn and mx = Int64.to_int mx in
          mn <= code && code <= mx)
  | Z_str_ne (i, code) -> (
      match Table.zone table ~chunk ~column:columns.(i) with
      | Table.Unknown -> true
      | Table.No_value -> false
      | Table.Range (mn, mx) ->
          let mn = Int64.to_int mn and mx = Int64.to_int mx in
          not (mn = code && mx = code))
  | Z_bool (i, want) -> (
      match Table.zone table ~chunk ~column:columns.(i) with
      | Table.Unknown -> true
      | Table.No_value -> false
      | Table.Range (mn, mx) ->
          if want then Int64.compare mx 0L <> 0 else Int64.compare mn 0L = 0)
  | Z_and (a, b) ->
      eval_zone_pred table columns chunk a
      && eval_zone_pred table columns chunk b
  | Z_or (a, b) ->
      eval_zone_pred table columns chunk a
      || eval_zone_pred table columns chunk b

let zone_filter table columns preds =
  let columns = Array.of_list columns in
  let dict = Table.dict table in
  let compiled =
    List.fold_left
      (fun acc e ->
        match (acc, compile_zone_pred dict e) with
        | Z_false, _ | _, Z_false -> Z_false
        | Z_true, p | p, Z_true -> p
        | a, b -> Z_and (a, b))
      Z_true preds
  in
  match compiled with
  | Z_true -> None
  | Z_false -> Some (fun _ -> false)
  | pred -> Some (fun chunk -> eval_zone_pred table columns chunk pred)

(* A chain of filters over a scan: the scan and the conditions, outermost first. *)
let rec filtered_scan (p : Physical.t) =
  match (p.op, p.inputs) with
  | Physical.Scan { table; columns }, [] -> Some (table, columns, [])
  | Physical.Filter pred, [ input ] ->
      Option.map
        (fun (t, c, preds) -> (t, c, pred :: preds))
        (filtered_scan input)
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
            columns =
              Array.map (fun (Rexpr.Any e) -> Column.Any (Eval.eval e b)) exprs;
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
          | Some (pb : Batch.t)
            when Array.length starts > 0
                 && Keys.equal_on pb.columns b.columns all (pb.length - 1) 0 ->
              Array.sub starts 1 (Array.length starts - 1)
          | _ -> starts
        in
        if b.length > 0 then previous := Some b;
        if Array.length starts > 0 then begin
          let n = Array.length starts in
          let sel = Engine_buffer.create Engine_buffer.int32 n in
          for k = 0 to n - 1 do
            Bigarray.Array1.unsafe_set sel k
              (Int32.of_int (Array.unsafe_get starts k))
          done;
          sink.push { b with selection = Some sel }
        end);
  }

(* ---- Parallel scans ----

   A chain of filters and projections over a scan runs chunk by chunk (row groups) on the
   worker domains: each task reads a chunk, cuts it into batches and runs the chain on
   them; the calling domain pushes the results downstream in chunk order. *)

(* The scan, and the streaming operators above it that work row by row, bottom-up. *)
let rec fragment (p : Physical.t) =
  match (p.op, p.inputs) with
  | Physical.Scan { table; columns }, [] -> Some (table, columns, [])
  | (Physical.Filter _ | Physical.Project _ | Physical.Flat_map _), [ input ] ->
      Option.map (fun (t, c, ops) -> (t, c, ops @ [ p.op ])) (fragment input)
  | _ -> None

(* The operators of a fragment as a chain of sinks into [sink], bottom-up. *)
let chain ~batch_size ops (sink : Sink.t) =
  List.fold_right
    (fun op sink ->
      match op with
      | Physical.Filter pred -> filter pred sink
      | Physical.Project exprs -> project exprs sink
      | Physical.Flat_map
          { name; inputs; passthrough; outputs; origin; kept; ordinal; f } ->
          Flat_map_op.flat_map ~batch_size ~inputs ~passthrough ~outputs ~kept
            ~ordinal ~name ~origin f sink
      | Physical.Window { within; funcs; _ } ->
          Window_op.window within funcs sink
      | _ -> invalid_arg "Exec.chain")
    ops sink

(* The row groups of [table] kept by the leading filters' zone maps, each read and run
   through the chain made by [make] (the chain's sink, and what to release when the
   task ends) in a pool task. When leading filters reference a strict subset of [columns],
   late materialization reads only the filter columns first and skips reading wide payload
   columns ([lons], [lats], [rings], [tag_keys], [text], etc.) on chunks where no row
   passes the filters. *)
let parallel_chunks ?(finish_piece = false) ?make_after_preds ~batch_size
    ~scratch ~preds table columns make sink =
  let keep =
    Option.value (zone_filter table columns preds) ~default:(fun _ -> true)
  in
  let chunks =
    Array.of_list
      (List.filter keep (List.init (Table.chunk_count table) Fun.id))
  in
  let cols_arr = Array.of_list columns in
  let n_cols = Array.length cols_arr in
  let late =
    if finish_piece || List.is_empty preds || n_cols <= 1 then None
    else
      let pred_pos =
        Array.of_list
          (List.sort_uniq Int.compare (List.concat_map Rexpr.inputs preds))
      in
      let np = Array.length pred_pos in
      if np = 0 || np >= n_cols then None
      else begin
        let pos_map = Array.make n_cols (-1) in
        Array.iteri (fun j p -> pos_map.(p) <- j) pred_pos;
        let remapped_preds =
          List.map (Rexpr.map_inputs (fun p -> pos_map.(p))) preds
        in
        let pred_table_cols = List.init np (fun j -> cols_arr.(pred_pos.(j))) in
        let rest_pos_list = ref [] in
        for p = n_cols - 1 downto 0 do
          if pos_map.(p) < 0 then rest_pos_list := p :: !rest_pos_list
        done;
        let rest_pos = Array.of_list !rest_pos_list in
        let rest_table_cols = List.map (fun p -> cols_arr.(p)) !rest_pos_list in
        Some
          (pred_pos, pred_table_cols, rest_pos, rest_table_cols, remapped_preds)
      end
  in
  let max_window = 2 * Engine_pool.Pool.domains () in
  let budget_max_window = Engine_pool.Pool.domains () + 1 in
  let est_chunk = ref 0 in
  let window_fn () =
    match Settings.memory () with
    | None -> max_window
    | Some m ->
        if !est_chunk = 0 then 1
        else
          let avail = Budget.available () in
          let allowance = max (m / 8) (min (m / 3) (avail / 2)) in
          max 1 (min budget_max_window (allowance / !est_chunk))
  in
  let nk = Array.length chunks in
  Engine_pool.Pool.map_ordered ~n:nk ~window_fn
    (fun k ->
      match late with
      | Some
          (pred_pos, pred_table_cols, rest_pos, rest_table_cols, remapped_preds)
        ->
          if k + 2 < nk then
            Table.advise_chunk ~columns:pred_table_cols table chunks.(k + 2);
          let pred_cols =
            Table.read_chunk ~columns:pred_table_cols table chunks.(k)
          in
          let pred_bytes = Store.columns_bytes pred_cols in
          let n = column_length pred_cols.(0) in
          (* Evaluate leading filters per slice on filter columns only. *)
          let kept_slices = ref [] and pos = ref 0 in
          while !pos < n do
            let len = min batch_size (n - !pos) in
            let sub (Column.Any c) = Column.Any (Column.sub c ~pos:!pos ~len) in
            let b0 =
              {
                Batch.length = len;
                columns = Array.map sub pred_cols;
                selection = None;
              }
            in
            let rec apply b = function
              | [] -> Some b
              | p :: ps -> (
                  match Eval.filter p b with
                  | None -> None
                  | Some b' -> apply b' ps)
            in
            (match apply b0 remapped_preds with
            | None -> ()
            | Some b' ->
                kept_slices := (!pos, len, b'.selection) :: !kept_slices);
            pos := !pos + len
          done;
          if List.is_empty !kept_slices then begin
            Array.iter (fun (Column.Any c) -> Column.try_destroy c) pred_cols;
            ([], 0, max 1 (pred_bytes / 2))
          end
          else begin
            let rest_cols =
              Table.read_chunk ~columns:rest_table_cols table chunks.(k)
            in
            let in_bytes = pred_bytes + Store.columns_bytes rest_cols in
            let cols = Array.make n_cols pred_cols.(0) in
            Array.iteri
              (fun j p ->
                Array.unsafe_set cols p (Array.unsafe_get pred_cols j))
              pred_pos;
            Array.iteri
              (fun j p ->
                Array.unsafe_set cols p (Array.unsafe_get rest_cols j))
              rest_pos;
            let out = ref [] in
            let make_late = Option.value make_after_preds ~default:make in
            let local, release =
              make_late
                {
                  push = (fun b -> out := Keys.compact b :: !out);
                  finish = ignore;
                }
            in
            Fun.protect ~finally:release (fun () ->
                List.iter
                  (fun (p, len, sel) ->
                    let sub (Column.Any c) =
                      Column.Any (Column.sub c ~pos:p ~len)
                    in
                    local.push
                      {
                        length = len;
                        columns = Array.map sub cols;
                        selection = sel;
                      })
                  (List.rev !kept_slices));
            let bytes =
              List.fold_left
                (fun n (b : Batch.t) -> n + Store.columns_bytes b.columns)
                0 !out
            in
            Scratch.force ~site:"parallel scan output" scratch bytes;
            (List.rev !out, bytes, bytes + (in_bytes / 2))
          end
      | None ->
          if k + 2 < nk then Table.advise_chunk ~columns table chunks.(k + 2);
          let cols = Table.read_chunk ~columns table chunks.(k) in
          let in_bytes = Store.columns_bytes cols in
          let n = if Array.length cols = 0 then 0 else column_length cols.(0) in
          let out = ref [] and pos = ref 0 in
          let local, release =
            make
              {
                push = (fun b -> out := Keys.compact b :: !out);
                finish = ignore;
              }
          in
          Fun.protect ~finally:release (fun () ->
              while !pos < n do
                let len = min batch_size (n - !pos) in
                let sub (Column.Any c) =
                  Column.Any (Column.sub c ~pos:!pos ~len)
                in
                local.push
                  {
                    length = len;
                    columns = Array.map sub cols;
                    selection = None;
                  };
                pos := !pos + len
              done;
              if finish_piece then local.finish ());
          (* Results waiting to be pushed are counted in the budget; [window_fn] caps
             the number of in-flight row groups using buffered output bytes plus half
             of transient input chunk bytes to balance parallelism and peak RSS. *)
          let bytes =
            List.fold_left
              (fun n (b : Batch.t) -> n + Store.columns_bytes b.columns)
              0 !out
          in
          Scratch.force ~site:"parallel scan output" scratch bytes;
          (List.rev !out, bytes, bytes + (in_bytes / 2)))
    (fun _ (batches, bytes, foot_bytes) ->
      let b = max 1 foot_bytes in
      (* Jump up immediately on larger chunks (e.g. relation multipolygons), decay
         smoothly on smaller chunks so one outlier chunk does not lock the rest of the
         scan to window = 1. *)
      est_chunk := if b >= !est_chunk then b else max b ((!est_chunk + b) / 2);
      Fun.protect
        ~finally:(fun () -> Scratch.release scratch bytes)
        (fun () -> List.iter sink.push batches));
  sink.finish ()

let rec split_leading = function
  | Physical.Filter p :: rest ->
      let ps, tail = split_leading rest in
      (p :: ps, tail)
  | rest -> ([], rest)

let leading ops = fst (split_leading ops)

let parallel_scan ~batch_size ~scratch table columns ops sink =
  let preds, rest = split_leading ops in
  parallel_chunks ~batch_size ~scratch ~preds
    ~make_after_preds:(fun s -> (chain ~batch_size rest s, ignore))
    table columns
    (fun s -> (chain ~batch_size ops s, ignore))
    sink

(* ---- Ordered tasks ----

   A sink that cuts its input into pieces of about [Settings.chunk_rows ()] rows (whole
   batches), runs the chain made by [make] over each piece in a pool task, and pushes
   the outputs downstream in input order: for streaming operators above a source that
   is not a scan (a group by, a sort, another join). At most [domains] pieces are in
   flight; a piece's input and output are counted in the budget until pushed. [abort]
   waits for the pieces in flight (before the stores they read are freed, when the
   query stops early or fails). *)
let ordered_tasks ?(finish_piece = false) ~scratch make (sink : Sink.t) =
  let chunk_rows = Settings.chunk_rows () in
  (* With a budget, pieces of long rows are cut smaller, so that the pieces in flight
     take a small part of it. *)
  let max_bytes =
    match Settings.memory () with
    | Some m -> max (1 lsl 20) (m / (4 * Engine_pool.Pool.domains ()))
    | None -> max_int
  in
  let pending = ref [] and rows = ref 0 and bytes = ref 0 in
  let in_flight = Queue.create () in
  let last_out_bytes = ref 0 in
  let drain_one () =
    let task, n = Queue.pop in_flight in
    let outputs, out_bytes =
      Fun.protect
        ~finally:(fun () -> Scratch.release scratch n)
        (fun () -> Engine_pool.Pool.await task)
    in
    last_out_bytes := out_bytes;
    Fun.protect
      ~finally:(fun () -> Scratch.release scratch out_bytes)
      (fun () -> List.iter sink.push outputs)
  in
  let submit () =
    if not (List.is_empty !pending) then begin
      let batches = List.rev !pending and n = !bytes in
      pending := [];
      rows := 0;
      bytes := 0;
      Scratch.force ~site:"task piece input" scratch n;
      let task =
        Engine_pool.Pool.async (fun () ->
            let out = ref [] in
            let local, release =
              make
                {
                  push = (fun b -> out := Keys.compact b :: !out);
                  finish = ignore;
                }
            in
            Fun.protect ~finally:release (fun () ->
                List.iter local.push batches;
                if finish_piece then local.finish ());
            let out_bytes =
              List.fold_left
                (fun n (b : Batch.t) -> n + Store.columns_bytes b.columns)
                0 !out
            in
            Scratch.force ~site:"task piece output" scratch out_bytes;
            (List.rev !out, out_bytes))
      in
      Queue.push (task, n) in_flight;
      let d = Engine_pool.Pool.domains () in
      let max_in_flight =
        match Settings.memory () with
        | Some _ ->
            let est_piece = max (max 1 n) !last_out_bytes in
            max 1 (min d (Budget.available () / max 1 (2 * est_piece)))
        | None -> d
      in
      while Queue.length in_flight > max_in_flight do
        drain_one ()
      done
    end
  in
  let push (b : Batch.t) =
    if Batch.rows b > 0 then begin
      pending := b :: !pending;
      rows := !rows + Batch.rows b;
      bytes := !bytes + Store.columns_bytes b.columns;
      if !rows >= chunk_rows || !bytes >= max_bytes then submit ()
    end
  in
  let finish () =
    submit ();
    while not (Queue.is_empty in_flight) do
      drain_one ()
    done;
    sink.finish ()
  in
  let abort () =
    Queue.iter
      (fun (task, n) ->
        (try
           let _, out_bytes = Engine_pool.Pool.await task in
           Scratch.release scratch out_bytes
         with _ -> ());
        Scratch.release scratch n)
      in_flight;
    Queue.clear in_flight
  in
  ({ Sink.push; finish }, abort)

(* ---- Collecting ---- *)

let collector ?scratch (schema : Schema.t) =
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
    (* The result is counted in the budget until the query ends. *)
    Option.iter
      (fun s ->
        Scratch.force ~site:"collected result" s (Store.columns_bytes b.columns))
      scratch;
    Array.iteri
      (fun k (Builder.Any bld) ->
        Builder.append bld
          (Column.cast (Builder.ty bld) b.columns.(k))
          ~pos:0 ~len:b.length)
      bs
  in
  let result () =
    match !builders with
    | Some bs -> Array.map finish_any bs
    | None ->
        Array.map
          (fun (e : Schema.entry) -> finish_any (builder_for e.ty))
          schema
  in
  ({ push; finish = ignore }, result)

(* ---- Plans ---- *)

type ctx = { batch_size : int; scratch : Scratch.t }

(* ---- Pipelines through joins ----

   The streaming operators above a source, joins included: filters, projections, row
   functions, merge joins and lookup joins whose right side is in memory. Their right
   sides are collected first (as a sequential run does, top-down); then the left rows
   are cut into pieces (the row groups of a scan, or pieces of the source's output, see
   {!ordered_tasks}) and each piece runs through the whole chain in a pool task, outputs
   pushed downstream in order. Each left row gives the same output rows as in a
   sequential run (a merge join seeks its first key in the shared right side), and
   pieces are whole batches: the output is the same, batch for batch. *)

type stage =
  | Row of Physical.op  (** A filter, projection or row function. *)
  | Merge of {
      kind : Logical.join_kind;
      left_keys : int list;
      right_keys : int list;
      right_types : Type.any array;
      shared : Join_op.shared;
    }
  | Lookup of {
      kind : Logical.join_kind;
      left_key : int;
      out_left : int array;
      prepared : Join_op.lookup;
    }

(* The source under the stages. *)
type base = Plan of Physical.t | Partitioned of Physical.t * Store.t

(* For one task: the stages as sinks into [sink], bottom-up, and what to release when the
   task ends (the chunks its merge joins decoded). *)
let stage_chain ~batch_size stages sink =
  let releases = ref [] in
  let s =
    List.fold_right
      (fun stage sink ->
        match stage with
        | Row op -> chain ~batch_size [ op ] sink
        | Merge { kind; left_keys; right_keys; right_types; shared } ->
            let right, release = Join_op.shared_view shared in
            releases := release :: !releases;
            Join_op.merge_join ~batch_size kind left_keys right_keys right_types
              right sink
        | Lookup { kind; left_key; out_left; prepared } ->
            Join_op.lookup_sink ~out_left prepared kind left_key sink)
      stages sink
  in
  (s, fun () -> List.iter (fun f -> f ()) !releases)

let rec split_leading_stages = function
  | Row (Physical.Filter p) :: rest ->
      let ps, tail = split_leading_stages rest in
      (p :: ps, tail)
  | rest -> ([], rest)

(* A join or compute-heavy stage ([Flat_map] or [Project] calling a user function such as
   [Spatial.Hilbert.expr]) among the streaming operators above the source of [p]. *)
let rec has_join_or_compute (p : Physical.t) =
  match (p.op, p.inputs) with
  | Physical.Flat_map _, [ _ ] -> true
  | Physical.Project exprs, [ input ] ->
      Array.exists
        (function Rexpr.Any (Rexpr.Func _) -> true | _ -> false)
        exprs
      || has_join_or_compute input
  | Physical.Filter _, [ input ] -> has_join_or_compute input
  | (Physical.Merge_join _ | Physical.Lookup_join _), [ _; _ ] -> true
  | _ -> false

let types (schema : Schema.t) =
  Array.map (fun (e : Schema.entry) -> e.ty) schema

(* Whether the right side of a lookup join, in [store], is joined in memory: its rows and
   their index fit in the budget (the index then reserved, [Key_index.bytes_per_row] a
   row); otherwise the join is partitioned. An empty right side always is, without
   reservation: when other operators held more than the budget, even its index of 0
   bytes did not fit, and partitioning spilled every left row only to merge them back
   for no right row. Joined in memory over one empty chunk, the left rows stream through
   as they come: none for an inner or semi join, all for a left join (with nulls) or an
   anti join, in their order, as without a budget. *)
let fits_in_memory scratch store =
  let rows = Store.length store in
  rows = 0
  || rows <= Key_index.max_rows
     && (not (Store.spilled store))
     && Scratch.try_reserve scratch (Key_index.bytes_per_row * rows)

(* Fusable chain of streaming operators (plus any subsequent [Window] on the exact same
   partition keys) sitting directly above a partitioned [Group_by] or [Window]: running
   the entire chain inside one {!Chunked.sink} worker task eliminates intermediate chunk
   cuts and moves post-group/post-window projections and filters off the coordinator. *)
type chunked_base =
  | C_group of {
      keys : int list;
      aggs : Rexpr.any_agg array;
      input : Physical.t;
    }
  | C_window of {
      within : int list;
      funcs : Rexpr.any_win array;
      input : Physical.t;
    }

let map_keys_back_one (op : Physical.op) (in_width : int) (ks : int list) =
  let rec go acc = function
    | [] -> Some (List.rev acc)
    | k :: rest -> (
        match op with
        | Physical.Filter _ -> go (k :: acc) rest
        | Physical.Project exprs -> (
            if k < 0 || k >= Array.length exprs then None
            else
              match exprs.(k) with
              | Rexpr.Any (Rexpr.Input (_, src)) -> go (src :: acc) rest
              | _ -> None)
        | Physical.Flat_map { passthrough; _ } ->
            if k < 0 || k >= List.length passthrough then None
            else go (List.nth passthrough k :: acc) rest
        | Physical.Window _ ->
            if k < 0 || k >= in_width then None else go (k :: acc) rest
        | _ -> None)
  in
  go [] ks

let rec map_keys_back (ops : (Physical.op * int) list) ks =
  match ops with
  | [] -> Some ks
  | (op, in_width) :: rest -> (
      match map_keys_back_one op in_width ks with
      | None -> None
      | Some ks' -> map_keys_back rest ks')

let rec peel_chunked (p : Physical.t) :
    (chunked_base * (Physical.op * int) list) option =
  match (p.op, p.inputs) with
  | (Physical.Filter _ | Physical.Project _ | Physical.Flat_map _), [ input ]
    -> (
      match peel_chunked input with
      | Some (base, ops) -> Some (base, (p.op, Array.length input.schema) :: ops)
      | None -> None)
  | Physical.Window { within; funcs; _ }, [ input ]
    when not (List.is_empty within) -> (
      match peel_chunked input with
      | Some ((C_window w_base as base), ops) -> (
          let w_in_width = Array.length w_base.input.schema in
          match
            map_keys_back
              (ops
              @ [
                  ( Physical.Window
                      {
                        within = w_base.within;
                        funcs = w_base.funcs;
                        order_by = [];
                      },
                    w_in_width );
                ])
              within
          with
          | Some ks when List.equal Int.equal ks w_base.within ->
              Some (base, (p.op, Array.length input.schema) :: ops)
          | _ -> Some (C_window { within; funcs; input }, []))
      | _ -> Some (C_window { within; funcs; input }, []))
  | Physical.Group_by { keys; aggs }, [ input ] when not (List.is_empty keys) ->
      let is_hash_agg =
        match input with
        | { op = Physical.Sort sort_keys; schema = sort_schema; _ } ->
            Group_op.can_hash_agg sort_schema keys sort_keys aggs
        | _ -> false
      in
      if is_hash_agg then None else Some (C_group { keys; aggs; input }, [])
  | _ -> None

let has_string_ty (Type.Any ty) =
  match ty with Type.String | Type.List Type.String -> true | _ -> false

let rec run_ctx ctx (p : Physical.t) sink =
  let batch_size = ctx.batch_size in
  match (p.op, p.inputs) with
  | ( ( Physical.Scan _ | Physical.Filter _ | Physical.Project _
      | Physical.Flat_map _ ),
      _ )
    when Engine_pool.Pool.parallel () && Option.is_some (fragment p) ->
      let table, columns, ops = Option.get (fragment p) in
      if Table.chunk_count table > 1 then
        parallel_scan ~batch_size ~scratch:ctx.scratch table columns ops sink
      else run_sequential ctx p sink
  | ( ( Physical.Filter _ | Physical.Project _ | Physical.Flat_map _
      | Physical.Window _ ),
      _ )
    when Engine_pool.Pool.parallel () && Option.is_some (peel_chunked p) -> (
      let base, ops_rev = Option.get (peel_chunked p) in
      let ops = List.rev_map fst ops_rev in
      let has_extra_window =
        List.exists (function Physical.Window _ -> true | _ -> false) ops
      in
      match base with
      | C_group { keys; aggs; input } ->
          let columns =
            keys
            @ List.concat_map
                (fun (Rexpr.Any_agg a) ->
                  match a with
                  | Rexpr.Min _ | Rexpr.Max _ | Rexpr.First _ | Rexpr.Last _
                  | Rexpr.List _ ->
                      Rexpr.agg_inputs a
                  | _ -> [])
                (Array.to_list aggs)
          in
          let make ~prime sink =
            let sink = chain ~batch_size ops sink in
            Group_op.group_by ~scratch:ctx.scratch ?prime ~batch_size
              input.schema keys aggs sink
          in
          run_ctx ctx input
            (Chunked.sink ~scratch:ctx.scratch ~keys ~columns ~make sink)
      | C_window { within; funcs; input } ->
          let columns =
            if has_extra_window then
              within
              @ List.filter_map
                  (fun i ->
                    if has_string_ty input.schema.(i).Schema.ty then Some i
                    else None)
                  (List.init (Array.length input.schema) Fun.id)
            else
              within
              @ List.concat_map
                  (fun (Rexpr.Any_win w) ->
                    match w with
                    | Rexpr.Lag _ | Rexpr.Lead _ -> Rexpr.win_inputs w
                    | _ -> [])
                  (Array.to_list funcs)
          in
          let make ~prime:_ sink =
            let sink = chain ~batch_size ops sink in
            Window_op.window within funcs sink
          in
          run_ctx ctx input
            (Chunked.sink ~scratch:ctx.scratch ~keys:within ~columns ~make sink)
      )
  | ( ( Physical.Filter _ | Physical.Project _ | Physical.Flat_map _
      | Physical.Merge_join _ | Physical.Lookup_join _ ),
      _ )
    when Engine_pool.Pool.parallel () && has_join_or_compute p ->
      run_pipeline ctx p sink
  | _ -> run_sequential ctx p sink

and run_pipeline ctx p sink =
  let cleanups = ref [] in
  let feed = { sink with finish = ignore } in
  Fun.protect
    ~finally:(fun () -> List.iter (fun f -> f ()) !cleanups)
    (fun () ->
      let base, stages = gather ctx cleanups p [] in
      let make = stage_chain ~batch_size:ctx.batch_size stages in
      match base with
      | Plan { op = Physical.Scan { table; columns }; inputs = []; _ }
        when Table.chunk_count table > 1 ->
          let preds, rest_stages = split_leading_stages stages in
          parallel_chunks ~batch_size:ctx.batch_size ~scratch:ctx.scratch ~preds
            ~make_after_preds:
              (stage_chain ~batch_size:ctx.batch_size rest_stages)
            table columns make feed
      | Plan source -> (
          match peel_chunked source with
          | Some (base_c, ops_rev) -> (
              (* Fuse the downstream join/compute stages directly into the [Chunked.sink]
                 worker tasks, eliminating an entire [ordered_tasks] intermediate queue,
                 compaction pass, and coordinator round-trip (e.g., assemble [ways],
                 [points], [relations]). *)
              let batch_size = ctx.batch_size in
              let ops = List.rev_map fst ops_rev in
              let has_extra_window =
                List.exists
                  (function Physical.Window _ -> true | _ -> false)
                  ops
              in
              match base_c with
              | C_group { keys; aggs; input } ->
                  let columns =
                    keys
                    @ List.concat_map
                        (fun (Rexpr.Any_agg a) ->
                          match a with
                          | Rexpr.Min _ | Rexpr.Max _ | Rexpr.First _
                          | Rexpr.Last _ | Rexpr.List _ ->
                              Rexpr.agg_inputs a
                          | _ -> [])
                        (Array.to_list aggs)
                  in
                  let make_fused ~prime s =
                    let st_sink, rel = make s in
                    let op_sink = chain ~batch_size ops st_sink in
                    ( Group_op.group_by ~scratch:ctx.scratch ?prime ~batch_size
                        input.schema keys aggs op_sink,
                      rel )
                  in
                  run_ctx ctx input
                    (Chunked.sink_with_release ~scratch:ctx.scratch ~keys
                       ~columns ~make:make_fused feed)
              | C_window { within; funcs; input } ->
                  let columns =
                    if has_extra_window then
                      within
                      @ List.filter_map
                          (fun i ->
                            if has_string_ty input.schema.(i).Schema.ty then
                              Some i
                            else None)
                          (List.init (Array.length input.schema) Fun.id)
                    else
                      within
                      @ List.concat_map
                          (fun (Rexpr.Any_win w) ->
                            match w with
                            | Rexpr.Lag _ | Rexpr.Lead _ -> Rexpr.win_inputs w
                            | _ -> [])
                          (Array.to_list funcs)
                  in
                  let make_fused ~prime:_ s =
                    let st_sink, rel = make s in
                    let op_sink = chain ~batch_size ops st_sink in
                    (Window_op.window within funcs op_sink, rel)
                  in
                  run_ctx ctx input
                    (Chunked.sink_with_release ~scratch:ctx.scratch ~keys:within
                       ~columns ~make:make_fused feed))
          | None -> (
              let s, abort = ordered_tasks ~scratch:ctx.scratch make feed in
              try run_ctx ctx source s
              with e ->
                let bt = Printexc.get_raw_backtrace () in
                abort ();
                Printexc.raise_with_backtrace e bt))
      | Partitioned (join, store) when List.is_empty stages ->
          lookup_partitioned ctx join store feed
      | Partitioned (join, store) -> (
          let s, abort = ordered_tasks ~scratch:ctx.scratch make feed in
          try lookup_partitioned ctx join store s
          with e ->
            let bt = Printexc.get_raw_backtrace () in
            abort ();
            Printexc.raise_with_backtrace e bt));
  sink.finish ()

(* The stages above the source of [p], bottom-up, their right sides collected (what to
   free at the end added to [cleanups]); [stages]: those above [p]. *)
and gather ctx cleanups (p : Physical.t) stages =
  match (p.op, p.inputs) with
  | (Physical.Filter _ | Physical.Project _ | Physical.Flat_map _), [ input ] ->
      gather ctx cleanups input (Row p.op :: stages)
  | Physical.Merge_join { kind; left_keys; right_keys }, [ left; right ] ->
      let store =
        match right.op with
        | Physical.Scan { table; columns } ->
            Store.of_table ctx.scratch (types right.schema) table columns
        | _ ->
            let s = store ctx right in
            (match Settings.memory () with
            | Some m when Budget.available () < m / 2 -> Store.spill s
            | _ -> ());
            s
      in
      cleanups := (fun () -> Store.free store) :: !cleanups;
      let shared = Join_op.share ~scratch:ctx.scratch store right_keys in
      cleanups := (fun () -> Join_op.unshare shared) :: !cleanups;
      gather ctx cleanups left
        (Merge
           {
             kind;
             left_keys;
             right_keys;
             right_types = types right.schema;
             shared;
           }
        :: stages)
  | ( Physical.Lookup_join { kind; left_key; right_key; out_left; out_right },
      [ left; right ] ) -> (
      match large_table ctx right with
      | Some store -> (Partitioned (p, store), stages)
      | None -> (
          let store = store ctx right in
          let too_many_rows = Store.length store > Key_index.max_rows in
          let index_bytes = Key_index.bytes_per_row * Store.length store in
          let fits = fits_in_memory ctx.scratch store in
          match (too_many_rows, Settings.memory ()) with
          | (true, _ | false, Some _) when not fits ->
              Store.spill store;
              (Partitioned (p, store), stages)
          | _ ->
              if not fits then
                Scratch.force ~site:"lookup index" ctx.scratch index_bytes;
              cleanups :=
                (fun () ->
                  Scratch.release ctx.scratch index_bytes;
                  Store.free store)
                :: !cleanups;
              let chunks =
                match Store.chunk_count store with
                | 0 -> [| Store.to_columns store |]
                | n -> Array.init n (Store.read store)
              in
              let prepared =
                Join_op.lookup_prepare ~out_right kind right_key chunks
              in
              cleanups := (fun () -> Join_op.lookup_free prepared) :: !cleanups;
              gather ctx cleanups left
                (Lookup { kind; left_key; out_left; prepared } :: stages)))
  | _ -> (Plan p, stages)

(* A lookup join whose right side, in [store] (which it frees), is partitioned. *)
and lookup_partitioned ctx (p : Physical.t) store sink =
  match (p.op, p.inputs) with
  | ( Physical.Lookup_join { kind; left_key; right_key; out_left; out_right },
      [ left; right ] ) ->
      let budget =
        match Settings.memory () with
        | Some b -> b
        | None -> Key_index.bytes_per_row * 1_000_000_000
      in
      let sorted =
        match right.props.sorted_by with
        | id :: _ -> id = right.schema.(right_key).Schema.id
        | [] -> false
      in
      run_ctx ctx left
        (Join_op.lookup_join_partitioned ~sorted ~out_left ~out_right
           ~batch_size:ctx.batch_size ~scratch:ctx.scratch ~budget kind left_key
           right_key (types left.schema) (types right.schema) store sink)
  | _ -> invalid_arg "Exec.lookup_partitioned"

and run_sequential ctx (p : Physical.t) sink =
  let batch_size = ctx.batch_size in
  match (p.op, p.inputs) with
  | Physical.Scan { table; columns }, [] -> scan ~batch_size table columns sink
  | Physical.Filter pred, [ input ] -> (
      match filtered_scan p with
      | Some (table, columns, preds) ->
          let sink =
            List.fold_left (fun sink pred -> filter pred sink) sink preds
          in
          scan
            ?keep:(zone_filter table columns preds)
            ~batch_size table columns sink
      | None -> run_ctx ctx input (filter pred sink))
  | Physical.Project exprs, [ input ] -> run_ctx ctx input (project exprs sink)
  | Physical.Sort keys, [ input ] ->
      run_ctx ctx input
        (Sort_op.sort ~batch_size ~scratch:ctx.scratch ~keys
           (types input.schema) sink)
  | Physical.Merge_join { kind; left_keys; right_keys }, [ left; right ] ->
      (* The right rows stay in the chunks of their store (in memory or spilled), read in
         order: never concatenated. A stored table is read where it is (France: copying
         the way shapes, 4 GB, took a few minutes on one domain). *)
      let store =
        match right.op with
        | Physical.Scan { table; columns } ->
            Store.of_table ctx.scratch (types right.schema) table columns
        | _ -> store ctx right
      in
      Fun.protect
        ~finally:(fun () -> Store.free store)
        (fun () ->
          run_ctx ctx left
            (Join_op.merge_join ~batch_size kind left_keys right_keys
               (types right.schema)
               (Join_op.right_of_store store)
               { sink with finish = ignore }));
      sink.finish ()
  | ( Physical.Lookup_join { kind; left_key; right_key; out_left; out_right },
      [ left; right ] ) -> (
      match large_table ctx right with
      | Some store ->
          (* A stored table too large for the budget or 32-bit Key_index: partitioned
             straight from its chunks, without copying it to scratch files first. *)
          lookup_partitioned ctx p store sink
      | None -> (
          (* The right rows and their index must fit in the budget together: otherwise the
             join is partitioned by key range. *)
          let store = store ctx right in
          let too_many_rows = Store.length store > Key_index.max_rows in
          let index_bytes = Key_index.bytes_per_row * Store.length store in
          let fits = fits_in_memory ctx.scratch store in
          match (too_many_rows, Settings.memory ()) with
          | (true, _ | false, Some _) when not fits ->
              Store.spill store;
              lookup_partitioned ctx p store sink
          | _ ->
              if not fits then
                Scratch.force ~site:"lookup index" ctx.scratch index_bytes;
              Fun.protect
                ~finally:(fun () ->
                  Scratch.release ctx.scratch index_bytes;
                  Store.free store)
                (fun () ->
                  let chunks =
                    match Store.chunk_count store with
                    | 0 -> [| Store.to_columns store |]
                    | n -> Array.init n (Store.read store)
                  in
                  let prepared =
                    Join_op.lookup_prepare ~out_right kind right_key chunks
                  in
                  Fun.protect
                    ~finally:(fun () -> Join_op.lookup_free prepared)
                    (fun () ->
                      run_ctx ctx left
                        (Join_op.lookup_sink ~out_left prepared kind left_key
                           { sink with finish = ignore })));
              sink.finish ()))
  | ( Physical.Group_by { keys; aggs },
      [
        {
          op = Physical.Sort sort_keys;
          inputs = [ raw ];
          schema = sort_schema;
          _;
        };
      ] )
    when Group_op.can_hash_agg sort_schema keys sort_keys aggs ->
      if Engine_pool.Pool.parallel () then begin
        let partial_schema, final_aggs =
          Group_op.hash_partial_spec sort_schema keys aggs
        in
        let final_sink =
          Group_op.parallel_hash_group_by ~scratch:ctx.scratch ~batch_size
            partial_schema [ 0 ] final_aggs sink
        in
        let make_partial s =
          ( Group_op.partial_hash_group_by ~batch_size sort_schema keys aggs s,
            ignore )
        in
        match fragment raw with
        | Some (table, columns, ops) when Table.chunk_count table > 1 ->
            parallel_chunks ~finish_piece:true ~batch_size ~scratch:ctx.scratch
              ~preds:(leading ops) table columns
              (fun s ->
                let p, rel = make_partial s in
                (chain ~batch_size ops p, rel))
              final_sink
        | _ -> (
            let s, abort =
              ordered_tasks ~finish_piece:true ~scratch:ctx.scratch make_partial
                final_sink
            in
            try run_ctx ctx raw s
            with e ->
              let bt = Printexc.get_raw_backtrace () in
              abort ();
              Printexc.raise_with_backtrace e bt)
      end
      else
        run_ctx ctx raw
          (Group_op.hash_group_by ~scratch:ctx.scratch ~batch_size sort_schema
             keys aggs sink)
  | Physical.Group_by { keys; aggs }, [ input ] ->
      let make ~prime sink =
        Group_op.group_by ~scratch:ctx.scratch ?prime ~batch_size input.schema
          keys aggs sink
      in
      run_ctx ctx input
        (if (not (List.is_empty keys)) && Engine_pool.Pool.parallel () then
           let columns =
             keys
             @ List.concat_map
                 (fun (Rexpr.Any_agg a) ->
                   match a with
                   | Rexpr.Min _ | Rexpr.Max _ | Rexpr.First _ | Rexpr.Last _
                   | Rexpr.List _ ->
                       Rexpr.agg_inputs a
                   | _ -> [])
                 (Array.to_list aggs)
           in
           Chunked.sink ~scratch:ctx.scratch ~keys ~columns ~make sink
         else make ~prime:None sink)
  | Physical.Distinct, [ input ] -> run_ctx ctx input (distinct sink)
  | Physical.Window { within; funcs; _ }, [ input ] ->
      if (not (List.is_empty within)) && Engine_pool.Pool.parallel () then
        run_ctx ctx input
          (Chunked.sink ~scratch:ctx.scratch ~keys:within
             ~columns:
               (within
               @ List.concat_map
                   (fun (Rexpr.Any_win w) ->
                     match w with
                     | Rexpr.Lag _ | Rexpr.Lead _ -> Rexpr.win_inputs w
                     | _ -> [])
                   (Array.to_list funcs))
             ~make:(fun ~prime:_ sink -> Window_op.window within funcs sink)
             sink)
      else if
        List.is_empty within
        && Engine_pool.Pool.parallel ()
        && Window_op.is_all_index funcs
      then begin
        (* Global [Win.index]: assign exact monotonic offsets in O(1) and fill index
           columns (and compact any selection) in parallel across an ordered window. *)
        let counter = ref 0 and nfuncs = Array.length funcs in
        let max_q = 2 * Engine_pool.Pool.domains () in
        let q = Queue.create () in
        let drain_to k =
          while Queue.length q > k do
            sink.push (Engine_pool.Pool.await (Queue.pop q))
          done
        in
        let push (b : Batch.t) =
          let n = Batch.rows b in
          if n > 0 then begin
            let base = !counter in
            counter := base + n;
            Queue.push
              (Engine_pool.Pool.async (fun () ->
                   Window_op.fill_index_batch ~base ~nfuncs b))
              q;
            drain_to max_q
          end
        in
        let finish () =
          drain_to 0;
          sink.finish ()
        in
        Fun.protect
          ~finally:(fun () ->
            while not (Queue.is_empty q) do
              try ignore (Engine_pool.Pool.await (Queue.pop q)) with _ -> ()
            done)
          (fun () -> run_ctx ctx input { Sink.push; finish })
      end
      else run_ctx ctx input (Window_op.window within funcs sink)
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
         try run_ctx ctx input { push; finish = ignore } with Done -> ());
      sink.finish ()
  | ( Physical.Flat_map
        { name; inputs; passthrough; outputs; origin; kept; ordinal; f },
      [ input ] ) ->
      run_ctx ctx input
        (Flat_map_op.flat_map ~batch_size ~inputs ~passthrough ~outputs ~kept
           ~ordinal ~name ~origin f sink)
  | Physical.Union, inputs ->
      (* Each input in turn, finished once at the end. *)
      List.iter
        (fun input -> run_ctx ctx input { sink with finish = ignore })
        inputs;
      sink.finish ()
  | Physical.Merge_union keys, inputs -> (
      match inputs with
      | [] -> sink.finish ()
      | [ input ] -> run_ctx ctx input sink
      | _ ->
          let inp = Array.of_list inputs in
          let k = Array.length inp in
          let ts = types p.schema in
          (* Stream one already-sorted non-Scan input live (avoiding copying it to a
             store); materialize/open the remaining inputs as stores. *)
          let is_scan (n : Physical.t) =
            match n.op with Physical.Scan _ -> true | _ -> false
          in
          let is_sort (n : Physical.t) =
            match n.op with Physical.Sort _ -> true | _ -> false
          in
          let all_scans = Array.for_all is_scan inp in
          if all_scans && Engine_pool.Pool.parallel () then begin
            let scan_stores =
              Array.map
                (fun (n : Physical.t) ->
                  match n.op with
                  | Physical.Scan { table; columns } ->
                      Store.of_table ctx.scratch ts table columns
                  | _ -> assert false)
                inp
            in
            let total_rows =
              Array.fold_left (fun s st -> s + Store.length st) 0 scan_stores
            in
            if total_rows >= 262_144 then begin
              let runs = Array.map (Merge.run_of_store ~keys) scan_stores in
              let total_bytes =
                Array.fold_left
                  (fun s st ->
                    let r = Store.length st in
                    if r = 0 then s
                    else
                      let c0 = Store.read st 0 in
                      let b0 = Store.columns_bytes c0
                      and n0 = max 1 (Store.columns_length c0) in
                      Array.iter (fun (Column.Any c) -> Column.try_destroy c) c0;
                      s + (r * ((b0 + n0 - 1) / n0)))
                  0 scan_stores
              in
              let sources () =
                Array.map
                  (fun st ->
                    let nchunks = Store.chunk_count st in
                    let c = ref 0 in
                    Merge.source (fun () ->
                        if !c < nchunks then begin
                          let cols = Store.read st !c in
                          incr c;
                          Some cols
                        end
                        else None))
                  scan_stores
              in
              Sort_op.merge_runs ~batch_size ~scratch:ctx.scratch ~keys
                ~rows:total_rows ~bytes:total_bytes ts runs sources sink.push;
              sink.finish ()
            end
            else begin
              let sources =
                Array.init k (fun j ->
                    if j = 0 then Merge.source (fun () -> None)
                    else
                      let st = scan_stores.(j) in
                      let nchunks = Store.chunk_count st in
                      let c = ref 0 in
                      Merge.source (fun () ->
                          if !c < nchunks then begin
                            let cols = Store.read st !c in
                            incr c;
                            Some cols
                          end
                          else None))
              in
              run_ctx ctx inp.(0)
                (Merge.merge_sink ~batch_size ~keys ~stream_idx:0 ts sources
                   sink)
            end
          end
          else begin
            let stream_idx =
              let rec find pred i =
                if i >= k then None
                else if pred inp.(i) then Some i
                else find pred (i + 1)
              in
              match find (fun n -> (not (is_scan n)) && not (is_sort n)) 0 with
              | Some i -> i
              | None -> (
                  match find (fun n -> not (is_scan n)) 0 with
                  | Some i -> i
                  | None -> 0)
            in
            let stores = Array.make k None in
            let free_stores () = Array.iter (Option.iter Store.free) stores in
            Fun.protect ~finally:free_stores (fun () ->
                let sources =
                  Array.init k (fun j ->
                      if j = stream_idx then Merge.source (fun () -> None)
                      else
                        let st =
                          match inp.(j).op with
                          | Physical.Scan { table; columns } ->
                              Store.of_table ctx.scratch ts table columns
                          | _ -> store ctx inp.(j)
                        in
                        stores.(j) <- Some st;
                        let nchunks = Store.chunk_count st in
                        let c = ref 0 in
                        Merge.source (fun () ->
                            if !c < nchunks then begin
                              let cols = Store.read st !c in
                              incr c;
                              Some cols
                            end
                            else None))
                in
                run_ctx ctx inp.(stream_idx)
                  (Merge.merge_sink ~batch_size ~keys ~stream_idx ts sources
                     sink))
          end)
  | _ -> invalid_arg "Exec.run: malformed plan"

(* A plain scan of a stored table (several chunks) whose rows and index would take more
   than the budget, estimated from its first chunk: as a store read in place. (A smaller
   one is copied into a store, which joins in memory if it fits.) *)
and large_table ctx (p : Physical.t) =
  match p.op with
  | Physical.Scan { table; columns } when Table.chunk_count table > 1 -> (
      if Table.length table > Key_index.max_rows then
        Some (Store.of_table ctx.scratch (types p.schema) table columns)
      else
        match Settings.memory () with
        | Some budget ->
            let first = Table.read_chunk ~columns table 0 in
            let rows = Store.columns_length first in
            let per_row =
              if rows = 0 then 0.
              else float (Store.columns_bytes first) /. float rows
            in
            let estimate =
              (per_row +. float Key_index.bytes_per_row)
              *. float (Table.length table)
            in
            if estimate >. float budget then
              Some (Store.of_table ctx.scratch (types p.schema) table columns)
            else None
        | None -> None)
  | _ -> None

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

let default_scratch () =
  Filename.concat (Filename.get_temp_dir_name ()) "osm-ng-scratch"

(* Column buffers are bigarrays, mostly short-lived. OCaml 5 paces major GC against
   off-heap allocations using [custom_major_ratio] (a percentage of the current OCaml
   major heap). Because the major heap ranges from ~20 MB (tiny extracts, [load]) to
   ~0.5–1 GB (large France queries), a fixed high ratio either thrashes GC on small
   heaps or lets gigabytes of dead bigarrays pile up on large heaps. We therefore
   compute [custom_major_ratio] dynamically at query boundaries from a budget-scaled
   dead-bigarray byte target divided by the current major heap size, while keeping
   [custom_minor_max_size] modest on budgeted runs and respecting [OCAMLRUNPARAM]. *)
let last_tuned_mem : int option option Atomic.t = Atomic.make None

external set_mmap_threshold : int -> bool = "osmng_set_mmap_threshold"
external malloc_trim : unit -> bool = "osmng_malloc_trim"

let set_by_user c =
  match Sys.getenv_opt "OCAMLRUNPARAM" with
  | Some p ->
      List.exists
        (fun o -> String.length o > 0 && Char.equal o.[0] c)
        (String.split_on_char ',' p)
  | None -> false

let gc_params_for mem =
  let heap_bytes =
    max (12 lsl 20) ((Gc.quick_stat ()).heap_words * (Sys.word_size / 8))
  in
  let d = max 1 (Engine_pool.Pool.domains ()) in
  let word_bytes = Sys.word_size / 8 in
  let cap_minor base =
    let total_cap_bytes =
      match mem with
      | Some m -> min (512 lsl 20) (max (16 lsl 20) (m / 32))
      | None -> 512 lsl 20
    in
    min base (max 262_144 (total_cap_bytes / (d * word_bytes)))
  in
  match mem with
  | Some m when m < 64 lsl 20 -> (262_144, 100, 100, 70_000, 120)
  | Some m when m < 256 lsl 20 ->
      let dead_target = min (128 lsl 20) (max (48 lsl 20) (m / 8)) in
      let maj_r = max 80 (min 800 (dead_target * 100 / heap_bytes)) in
      let min_max = min 524_288 (max 262_144 (m / 512)) in
      (cap_minor 1_048_576, maj_r, 150, min_max, 120)
  | Some m when m < 2 lsl 30 ->
      let dead_target = min (256 lsl 20) (max (64 lsl 20) (m / 8)) in
      let maj_r = max 80 (min 1200 (dead_target * 100 / heap_bytes)) in
      let min_max = min 1_048_576 (max 262_144 (m / 256)) in
      (cap_minor 1_048_576, maj_r, 250, min_max, 120)
  | Some m ->
      let dead_target = min (512 lsl 20) (max (192 lsl 20) (m / 8)) in
      let maj_r = max 150 (min 2000 (dead_target * 100 / heap_bytes)) in
      let min_max = min (4 lsl 20) (max (512 lsl 10) (m / 1024)) in
      (cap_minor 2_097_152, maj_r, 400, min_max, 200)
  | None ->
      let dead_target = 512 lsl 20 in
      let maj_r = max 150 (min 2000 (dead_target * 100 / heap_bytes)) in
      (cap_minor 2_097_152, maj_r, 500, 4 lsl 20, 200)

let tune_gc () =
  let mem = Settings.memory () in
  let budget_changed =
    match Atomic.get last_tuned_mem with
    | Some prev -> not (Option.equal Int.equal prev mem)
    | None -> true
  in
  let minor, maj_r, min_r, min_max, overhead = gc_params_for mem in
  let cur = Gc.get () in
  let target_maj = if set_by_user 'M' then cur.custom_major_ratio else maj_r in
  if budget_changed || abs (target_maj - cur.custom_major_ratio) >= 20 then begin
    let next =
      {
        cur with
        minor_heap_size =
          (if set_by_user 's' then cur.minor_heap_size else minor);
        space_overhead =
          (if set_by_user 'o' then cur.space_overhead else overhead);
        custom_major_ratio = target_maj;
        custom_minor_ratio =
          (if set_by_user 'm' then cur.custom_minor_ratio else min_r);
        custom_minor_max_size =
          (if set_by_user 'n' then cur.custom_minor_max_size else min_max);
      }
    in
    if
      next.minor_heap_size <> cur.minor_heap_size
      || next.space_overhead <> cur.space_overhead
      || next.custom_major_ratio <> cur.custom_major_ratio
      || next.custom_minor_ratio <> cur.custom_minor_ratio
      || next.custom_minor_max_size <> cur.custom_minor_max_size
    then Gc.set next
  end;
  if budget_changed then begin
    Atomic.set last_tuned_mem (Some mem);
    if Option.is_none (Sys.getenv_opt "MALLOC_MMAP_THRESHOLD_") then begin
      let thresh =
        match mem with
        | Some m -> min (2 lsl 20) (max (256 lsl 10) (m / 2048))
        | None -> 2 lsl 20
      in
      ignore (set_mmap_threshold thresh : bool)
    end
  end

let () = Store.set_on_spill tune_gc

let reclaim_memory () =
  Engine_pool.Pool.stop_workers ();
  Engine_storage.Words.trim_pool ();
  Gc.compact ();
  ignore (malloc_trim () : bool)

let with_ctx ?(batch_size = default_batch_size) (p : Physical.t) f =
  tune_gc ();
  let root =
    match scratch_root p with Some r -> r | None -> default_scratch ()
  in
  let query_peak = ref 0 in
  Fun.protect
    ~finally:(fun () ->
      match Settings.memory () with
      | Some m ->
          (* Only collect and trim when THIS query actually moved substantial
             budgeted memory (never on tiny follow-up scans after a previous
             heavy query raised the process-wide [Budget.peak]), and only pay
             for a full double-cycle [Gc.full_major] when actual anonymous RSS
             is approaching the budget. *)
          let qp = !query_peak in
          if qp >= m / 4 then begin
            Engine_storage.Words.trim_pool ();
            let anon = (Memstat.current ()).anon in
            if qp >= m / 2 && anon >= m * 3 / 4 then Gc.full_major ()
            else if anon >= m / 2 then Gc.major ();
            ignore (malloc_trim () : bool)
          end
          else if (Memstat.current ()).anon >= m / 2 then
            ignore (malloc_trim () : bool)
      | None -> ())
    (fun () ->
      Scratch.with_scratch root (fun scratch ->
          Fun.protect
            ~finally:(fun () -> query_peak := Scratch.reserved_peak scratch)
            (fun () -> f { batch_size; scratch })))

let run ?batch_size (p : Physical.t) sink =
  with_ctx ?batch_size p (fun ctx -> run_ctx ctx p sink)

let collect ?batch_size (p : Physical.t) =
  with_ctx ?batch_size p (fun ctx ->
      let sink, result = collector ~scratch:ctx.scratch p.schema in
      run_ctx ctx p sink;
      result ())
