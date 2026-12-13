(* External sort.

   Batches are buffered (compacted) within the memory budget. When the budget is
   exhausted, the buffer is sorted and written as a run to the scratch space; at the end,
   the runs are merged with a loser tree. Without spilling, the buffer is sorted and
   emitted directly. Sorting a buffer: its key columns are concatenated and sorted by
   {!Permutation.sort} (radix for integer, boolean and string keys); the other columns
   are gathered from the buffered chunks, a batch at a time. *)

let concat (chunks : Column.any array array) j =
  let (Column.Any c0) = chunks.(0).(j) in
  let total = Array.fold_left (fun n cols -> n + Store.columns_length cols) 0 chunks in
  (* The chunks' dictionary if they share one (never adding to a shared one: runs are
     sorted on several domains). *)
  let shared =
    Array.for_all
      (fun (cols : Column.any array) ->
        match (cols.(j), Column.dict c0) with
        | Column.Any c, Some d -> ( match Column.dict c with Some d' -> d == d' | None -> false)
        | _, None -> true)
      chunks
  in
  let dict = if shared then Column.dict c0 else None in
  let b = Column.Builder.create ~capacity:total ?dict (Column.ty c0) in
  Array.iter
    (fun (cols : Column.any array) ->
      let c = Column.cast (Column.ty c0) cols.(j) in
      Column.Builder.append b c ~pos:0 ~len:(Column.length c))
    chunks;
  Column.Any (Column.Builder.finish b)

(* The sort permutation of buffered chunks, as global row numbers. *)
let permutation (chunks : Column.any array array) keys =
  if Array.length chunks = 1 then Permutation.sort_order chunks.(0) keys
  else
    let key_columns = Array.of_list (List.map (concat chunks) keys) in
    Permutation.sort_order key_columns (List.init (List.length keys) Fun.id)

(* Emits the rows of [chunks] in [order], in batches of [batch_size]. *)
let emit_sorted ~batch_size (chunks : Column.any array array) (order : Permutation.order)
    (emit : Column.any array -> unit) =
  let nchunks = Array.length chunks in
  let starts =
    let s = Array.make (nchunks + 1) 0 in
    Array.iteri (fun i cols -> s.(i + 1) <- s.(i) + Store.columns_length cols) chunks;
    s
  in
  let uniform =
    if nchunks <= 1 then 0
    else
      let l0 = starts.(1) in
      let ok = ref (l0 > 0 && starts.(nchunks) - starts.(nchunks - 1) <= l0) in
      for c = 1 to nchunks - 2 do
        if starts.(c + 1) - starts.(c) <> l0 then ok := false
      done;
      if !ok then l0 else 0
  in
  let uniform_shift =
    if uniform > 0 && uniform land (uniform - 1) = 0 then
      let rec ctz x s = if x <= 1 then s else ctz (x lsr 1) (s + 1) in
      ctz uniform 0
    else -1
  in
  let n =
    match order with
    | Permutation.Identity n -> n
    | I32 idx -> Bigarray.Array1.dim idx
    | Arr a -> Array.length a
  in
  let width = if nchunks = 0 then 0 else Array.length chunks.(0) in
  let gatherers =
    Array.init width (fun j ->
        let (Column.Any c0) = chunks.(0).(j) in
        let ty = Column.ty c0 in
        let g =
          Column.chunk_gatherer_unchecked
            (Array.map (fun (cols : Column.any array) -> Column.cast ty cols.(j)) chunks)
        in
        fun ~len ids offsets -> Column.Any (g ~nulls:false ~len ids offsets))
  in
  match order with
  | Permutation.Arr arr when nchunks = 1 && n > 0 && n <= batch_size ->
      if
        not
          (Engine_kernels.Active.split_chunk_order ~order:arr ~base:0 ~len:n ~starts ~nchunks:1
             ~uniform_shift:(-1) ~uniform:0 ~ids:[||] ~offs:arr)
      then invalid_arg "Sort_op.emit_sorted: index out of bounds";
      emit (Array.map (fun g -> g ~len:n [||] arr) gatherers)
  | Permutation.Identity _ ->
      let full_len = min batch_size n in
      let full_ids = if nchunks <= 1 then [||] else Array.make full_len 0 in
      let full_offs = Array.make full_len 0 in
      let pos = ref 0 in
      let cur_chunk = ref 0 in
      while !pos < n do
        let base = !pos in
        let len = min batch_size (n - base) in
        if nchunks <= 1 then
          for k = 0 to len - 1 do
            Array.unsafe_set full_offs k (base + k)
          done
        else begin
          let c = ref !cur_chunk in
          let c_start = ref (Array.unsafe_get starts !c) in
          let c_end = ref (Array.unsafe_get starts (!c + 1)) in
          for k = 0 to len - 1 do
            let r = base + k in
            while r >= !c_end do
              incr c;
              c_start := !c_end;
              c_end := Array.unsafe_get starts (!c + 1)
            done;
            Array.unsafe_set full_ids k !c;
            Array.unsafe_set full_offs k (r - !c_start)
          done;
          cur_chunk := !c
        end;
        emit (Array.map (fun g -> g ~len full_ids full_offs) gatherers);
        pos := base + len
      done
  | Permutation.I32 idx ->
      let full_len = min batch_size n in
      let full_ids = if nchunks <= 1 then [||] else Array.make full_len 0 in
      let full_offs = Array.make full_len 0 in
      let pos = ref 0 in
      while !pos < n do
        let base = !pos in
        let len = min batch_size (n - base) in
        if
          not
            (Engine_kernels.Active.split_chunk_order_i32 ~order:idx ~base ~len ~starts ~nchunks
               ~uniform_shift ~uniform ~ids:full_ids ~offs:full_offs)
        then invalid_arg "Sort_op.emit_sorted: index out of bounds";
        emit (Array.map (fun g -> g ~len full_ids full_offs) gatherers);
        pos := base + len
      done
  | Permutation.Arr arr ->
      let full_len = min batch_size n in
      let full_ids = if nchunks <= 1 then [||] else Array.make full_len 0 in
      let full_offs = Array.make full_len 0 in
      let pos = ref 0 in
      while !pos < n do
        let base = !pos in
        let len = min batch_size (n - base) in
        if
          not
            (Engine_kernels.Active.split_chunk_order ~order:arr ~base ~len ~starts ~nchunks
               ~uniform_shift ~uniform ~ids:full_ids ~offs:full_offs)
        then invalid_arg "Sort_op.emit_sorted: index out of bounds";
        emit (Array.map (fun g -> g ~len full_ids full_offs) gatherers);
        pos := base + len
      done

(* Runs whose last row is not after the next run's first row: their concatenation is
   sorted (and stable), no merge needed. *)
let in_sequence keys (runs : Store.t array) =
  let ok = ref true in
  for i = 0 to Array.length runs - 2 do
    if !ok then begin
      let a = runs.(i) and b = runs.(i + 1) in
      let last = Store.read a (Store.chunk_count a - 1) and first = Store.read b 0 in
      if Merge.compare_rows keys last (Store.columns_length last - 1) first 0 > 0 then ok := false
    end
  done;
  !ok

(* A buffer large enough, on several domains, when the copy its sorted runs make fits in
   the budget: the chunks cut into one group per domain, of about equal rows. *)
let parallel_min_rows () = 4 * Settings.chunk_rows ()

let parallel_groups_of ~scratch ~bytes (cs : Column.any array array) =
  let rows = Array.fold_left (fun n c -> n + Store.columns_length c) 0 cs in
  let d = Engine_pool.Pool.domains () in
  if
    (not (Engine_pool.Pool.parallel ()))
    || rows < parallel_min_rows () || Array.length cs < 2
    || not (Scratch.try_reserve scratch bytes)
  then None
  else begin
    let target = (rows + d - 1) / d in
    let groups = ref [] and current = ref [] and n = ref 0 in
    Array.iter
      (fun c ->
        current := c :: !current;
        n := !n + Store.columns_length c;
        if !n >= target then begin
          groups := Array.of_list (List.rev !current) :: !groups;
          current := [];
          n := 0
        end)
      cs;
    if not (List.is_empty !current) then groups := Array.of_list (List.rev !current) :: !groups;
    Some (Array.of_list (List.rev !groups))
  end

(* Bytes per row that sorting a buffer takes besides the buffer, counted with it: the
   key columns concatenated and normalised (8 bytes each per key), the radix sort's keys,
   indices and their temporary copies (24 bytes), and the permutation (8 bytes). Without
   them a buffer the size of the budget took about twice the budget while sorted, and
   with a run sorting on each domain the anonymous memory of a France-sized sort
   (way nodes joined with nodes, --memory 4G) reached 8 GB. *)
let sort_bytes_per_row keys = (16 * List.length keys) + 32

(* Rows of a range and concurrency window of a parallel final merge, or [None] to merge
   on one domain. Tries [domains + 1] ranges in flight within 2/3 of the currently
   available budget, stepping the window down toward 2 under tight budgets rather than
   collapsing straight to serial. *)
let range_plan ~avail ~rows ~bytes ~runs ~chunks =
  let d = Engine_pool.Pool.domains () in
  let target = (rows + (4 * d) - 1) / (4 * d) in
  let row_bytes = max 1 (if rows > 0 then bytes / rows else 1) in
  let by_chunks = if chunks = 0 then 0 else runs * ((rows + chunks - 1) / chunks) in
  (* Not ranges of a few rows: each costs a search in every run. *)
  let min_r = max by_chunks (min 1024 target) in
  let rec try_w w =
    if w < 2 then None
    else
      let cap =
        match avail with
        | Some a when rows > 0 && bytes > 0 -> (a * 2) / (3 * w * row_bytes)
        | _ -> max_int
      in
      let r = max min_r (min target cap) in
      if r <= cap && rows >= 2 * r then Some (r, w)
      else try_w (w - 1)
  in
  try_w (d + 1)

(* The runs merged in order: by ranges of keys on the domain pool when there are several
   ranges' worth of rows, by one loser tree otherwise. Same rows, same order. *)
let merge_runs ~batch_size ~scratch ~keys ~rows ~bytes types (runs : Merge.run array) sources emit =
  let chunks = Array.fold_left (fun n r -> n + Merge.run_chunks r) 0 runs in
  let serial () = Merge.merge ~batch_size ~keys types (sources ()) emit in
  let avail =
    match Settings.memory () with
    | Some m -> Some (min m (max 0 (Budget.available ())))
    | None -> None
  in
  match range_plan ~avail ~rows ~bytes ~runs:(Array.length runs) ~chunks with
  | Some (range_rows, w) when Engine_pool.Pool.parallel () && Array.length runs > 1 ->
      (* The outputs of the ranges in flight, reserved beforehand (stepping [w] down if
         needed, falling back to one domain if even 2 ranges do not fit). *)
      let row_bytes = max 1 (bytes / max 1 rows) in
      let rec reserve w =
        if w < 2 then serial ()
        else
          let held = min bytes (w * range_rows * row_bytes) in
          if Scratch.try_reserve scratch held then
            Fun.protect
              ~finally:(fun () -> Scratch.release scratch held)
              (fun () -> Merge.parallel_merge ~window:w ~batch_size ~keys ~range_rows types runs emit)
          else reserve (w - 1)
      in
      reserve w
  | _ -> serial ()

let sort ~batch_size ~scratch ~keys (types : Type.any array) (sink : Sink.t) =
  (* [bytes]: reserved for the buffer and its sort; [data]: the buffer's own;
     [buf_rows]: rows buffered in the current run (capped below 2^31 for 32-bit radix idx). *)
  let chunks = ref [] and bytes = ref 0 and data = ref 0 and buf_rows = ref 0 in
  let max_run_rows = 1_000_000_000 in
  let per_row = sort_bytes_per_row keys in
  (* Runs being written (in order), and runs written (in reverse order). *)
  let pending = Queue.create () and written = ref [] in
  (* Rows and bytes of the runs written. *)
  let run_rows = ref 0 and run_bytes = ref 0 in
  let buffered () = Array.of_list (List.rev !chunks) in
  let release () =
    Scratch.release scratch !bytes;
    bytes := 0;
    data := 0;
    buf_rows := 0;
    chunks := []
  in
  let await_oldest () = written := Engine_pool.Pool.await (Queue.pop pending) :: !written in
  (* Runs are sorted and written by tasks of the domain pool while the next one fills;
     each keeps its memory reserved until written. When the first spill is large (e.g.
     a full budget buffered before spilling began), it is split into several sub-runs
     sorted concurrently so worker domains do not sit idle behind a single huge sort. *)
  let launch_run cs reserved =
    let task =
      Engine_pool.Pool.async (fun () ->
          let run = Store.create scratch types in
          Fun.protect
            ~finally:(fun () -> Scratch.release scratch reserved)
            (fun () ->
              emit_sorted ~batch_size cs (permutation cs keys) (Store.add_to_disk run);
              ignore (Store.chunk_count run : int);
              run))
    in
    (* If the query fails, the task is waited for before the scratch space goes. *)
    Scratch.on_cleanup scratch (fun () -> Store.free (Engine_pool.Pool.await task));
    Queue.push task pending;
    while Queue.length pending >= Engine_pool.Pool.domains () do
      await_oldest ()
    done
  in
  let write_run () =
    let cs = buffered () and reserved = !bytes in
    run_bytes := !run_bytes + !data;
    run_rows := !run_rows + !buf_rows;
    bytes := 0;
    data := 0;
    buf_rows := 0;
    chunks := [];
    let d = Engine_pool.Pool.domains () in
    let split_k =
      match Settings.memory () with
      | Some m when Engine_pool.Pool.parallel () && Array.length cs >= 2 && reserved > m / 2 ->
          min (min d 4) (Array.length cs)
      | _ -> 1
    in
    if split_k <= 1 then launch_run cs reserved
    else begin
      let total = Array.length cs in
      let rem_reserved = ref reserved in
      for g = 0 to split_k - 1 do
        let lo = g * total / split_k and hi = (g + 1) * total / split_k in
        let sub = Array.sub cs lo (hi - lo) in
        let res_g =
          if g = split_k - 1 then !rem_reserved
          else
            let r =
              Array.fold_left
                (fun acc cols ->
                  acc + Store.columns_bytes cols + (per_row * Store.columns_length cols))
                0 sub
            in
            let r = min !rem_reserved r in
            rem_reserved := !rem_reserved - r;
            r
        in
        launch_run sub res_g
      done
    end
  in
  let push (b : Batch.t) =
    let cols = (Keys.compact b).columns in
    let nrows = Store.columns_length cols in
    if nrows > 0 then begin
      let d = Store.columns_bytes cols in
      let n = d + (per_row * nrows) in
      if (not (List.is_empty !chunks)) && !buf_rows + nrows > max_run_rows then write_run ();
      (* Once spilling has begun, cap individual runs to ~budget / min(d+1, 8) (at least
         32 MB) so multiple domains sort and write runs concurrently while staying within
         the budget. *)
      (match Settings.memory () with
      | Some m
        when ((not (List.is_empty !written)) || not (Queue.is_empty pending))
             && (not (List.is_empty !chunks))
             && !bytes + n > max (min (32 lsl 20) (m / 3)) (m / max 3 (min (Engine_pool.Pool.domains () + 1) 8))
        ->
          write_run ()
      | _ -> ());
      let rec reserve () =
        if Scratch.try_reserve scratch n then ()
        else if not (List.is_empty !chunks) then begin
          write_run ();
          reserve ()
        end
        else if not (Queue.is_empty pending) then begin
          await_oldest ();
          reserve ()
        end
        else Scratch.force ~site:"sort buffer" scratch n
      in
      reserve ();
      chunks := cols :: !chunks;
      bytes := !bytes + n;
      data := !data + d;
      buf_rows := !buf_rows + nrows
    end
  in
  (* The sorted copies of the parallel path: the buffer's size (its sort temporaries are
     already counted). *)
  let parallel_groups cs = parallel_groups_of ~scratch ~bytes:!data cs in
  let finish () =
    let to_sink cols =
      sink.push { Batch.length = Store.columns_length cols; columns = cols; selection = None }
    in
    if Queue.is_empty pending && List.is_empty !written then begin
      if not (List.is_empty !chunks) then begin
        let cs = buffered () in
        Fun.protect ~finally:release (fun () ->
            match parallel_groups cs with
            | Some groups ->
                (* Runs sorted by pool tasks, kept in memory (their bytes reserved), merged
                   stably in input order. *)
                let copy = !data in
                Fun.protect
                  ~finally:(fun () -> Scratch.release scratch copy)
                  (fun () ->
                    let runs =
                      Array.make (Array.length groups) [||]
                    in
                    Engine_pool.Pool.iter ~n:(Array.length groups) (fun g ->
                        let out = ref [] in
                        emit_sorted ~batch_size groups.(g) (permutation groups.(g) keys)
                          (fun cols -> out := cols :: !out);
                        runs.(g) <- Array.of_list (List.rev !out));
                    let sources () =
                      Array.map
                        (fun run ->
                          let i = ref 0 in
                          Merge.source (fun () ->
                              if !i < Array.length run then begin
                                incr i;
                                Some run.(!i - 1)
                              end
                              else None))
                        runs
                    in
                    (* On one domain: merged by ranges, the runs in memory took 0.5 GB more
                       (IdF [polygons] at 4 GB) for no gain in wall time. *)
                    Merge.merge ~batch_size ~keys types (sources ()) sink.push)
            | None -> emit_sorted ~batch_size cs (permutation cs keys) to_sink)
      end
    end
    else begin
      if not (List.is_empty !chunks) then write_run ();
      while not (Queue.is_empty pending) do
        await_oldest ()
      done;
      let runs = Array.of_list (List.rev !written) in
      Fun.protect
        ~finally:(fun () -> Array.iter Store.free runs)
        (fun () ->
          if in_sequence keys runs then Array.iter (fun r -> Store.iter r to_sink) runs
          else
            let sources () =
              Array.map
                (fun r ->
                  let i = ref 0 in
                  Merge.source (fun () ->
                      if !i < Store.chunk_count r then begin
                        incr i;
                        Some (Store.read r (!i - 1))
                      end
                      else None))
                runs
            in
            merge_runs ~batch_size ~scratch ~keys ~rows:!run_rows ~bytes:!run_bytes types
              (Array.map (Merge.run_of_store ~keys) runs) sources sink.push)
    end;
    sink.finish ()
  in
  { Sink.push; finish }
