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

(* A buffer large enough, on several domains: the chunks cut into one group per domain,
   of about equal rows. Each group is sorted in place by index only (using the sort
   temporaries already reserved in the buffer's budget) and then range-merged directly
   into final output batches with a single gather pass and no intermediate data copy. *)
let parallel_min_rows () = 4 * Settings.chunk_rows ()

let parallel_groups_of (cs : Column.any array array) keys =
  let rows = Array.fold_left (fun n c -> n + Store.columns_length c) 0 cs in
  let d = Engine_pool.Pool.domains () in
  if
    (not (Engine_pool.Pool.parallel ()))
    || List.is_empty keys || rows < parallel_min_rows () || Array.length cs < 2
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
    let gs = Array.of_list (List.rev !groups) in
    if Array.length gs >= 2 then Some gs else None
  end

let[@inline always] perm_at (order : Permutation.order) i =
  match order with
  | Permutation.Identity _ -> i
  | Permutation.I32 a -> Int32.to_int (Bigarray.Array1.unsafe_get a i)
  | Permutation.Arr a -> Array.unsafe_get a i

let empty_i64 = Engine_buffer.create Engine_buffer.int64 0
let empty_i32 = Engine_buffer.create Engine_buffer.int32 0

let emit_parallel_in_memory ~batch_size ~scratch ~keys ~data_bytes (cs : Column.any array array)
    (groups : Column.any array array array) (emit : Batch.t -> unit) =
  let module A = Bigarray.Array1 in
  let ng = Array.length groups in
  let nchunks = Array.length cs in
  let nkeys = List.length keys in
  let key_ids = List.init nkeys Fun.id in
  let rest_key_ids = List.tl key_ids in
  let rest_after_k1 = match rest_key_ids with _ :: r -> r | [] -> [] in
  let cs_starts =
    let s = Array.make (nchunks + 1) 0 in
    Array.iteri (fun i cols -> s.(i + 1) <- s.(i) + Store.columns_length cols) cs;
    s
  in
  let total_rows = cs_starts.(nchunks) in
  let uniform =
    let l0 = cs_starts.(1) in
    let ok = ref (l0 > 0 && cs_starts.(nchunks) - cs_starts.(nchunks - 1) <= l0) in
    for c = 1 to nchunks - 2 do
      if cs_starts.(c + 1) - cs_starts.(c) <> l0 then ok := false
    done;
    if !ok then l0 else 0
  in
  let uniform_shift =
    if uniform > 0 && uniform land (uniform - 1) = 0 then
      let rec ctz x s = if x <= 1 then s else ctz (x lsr 1) (s + 1) in
      ctz uniform 0
    else -1
  in
  let g_len = Array.map (fun g -> Array.fold_left (fun n c -> n + Store.columns_length c) 0 g) groups in
  let g_row_base = Array.make ng 0 in
  for g = 1 to ng - 1 do
    g_row_base.(g) <- g_row_base.(g - 1) + g_len.(g - 1)
  done;
  (* Phase 1: sort each group's key columns on the pool (zero copy of payload columns). *)
  let g_keys = Array.make ng [||] in
  let g_order = Array.make ng (Permutation.Identity 0) in
  Engine_pool.Pool.iter ~n:ng (fun g ->
      let grp = groups.(g) in
      let kcols =
        if Array.length grp = 1 then Array.of_list (List.map (fun k -> grp.(0).(k)) keys)
        else Array.of_list (List.map (concat grp) keys)
      in
      let ord = Permutation.sort_order kcols key_ids in
      g_keys.(g) <- kcols;
      g_order.(g) <- ord);
  (* Detect unboxed int fast paths for key 0 (and key 1) across all groups. *)
  let extract_int_mode pos =
    let has64 = ref false and has32 = ref false and has_other = ref false in
    let b64 = Array.make ng empty_i64 and b32 = Array.make ng empty_i32 in
    for g = 0 to ng - 1 do
      let (Column.Any c) = g_keys.(g).(pos) in
      match (Column.data c, Column.validity c) with
      | Column.Ints x, None ->
          has64 := true;
          b64.(g) <- x
      | Column.Ints32 x, None ->
          has32 := true;
          b32.(g) <- x
      | _ -> has_other := true
    done;
    let mode =
      if !has_other || (!has64 && !has32) then 2
      else if !has32 then 1
      else 0
    in
    (mode, b64, b32)
  in
  let k0_mode, k0_i64, k0_i32 = extract_int_mode 0 in
  let k1_mode, k1_i64, k1_i32 =
    if nkeys >= 2 && k0_mode < 2 then extract_int_mode 1
    else (2, Array.make ng empty_i64, Array.make ng empty_i32)
  in
  let cmp_entry ga ra gb rb = Merge.compare_rows key_ids g_keys.(ga) ra g_keys.(gb) rb in
  (* Stateless chunk gatherers over [cs], shared lock-free across all range tasks. *)
  let width = Array.length cs.(0) in
  let gatherers =
    Array.init width (fun j ->
        let (Column.Any c0) = cs.(0).(j) in
        let ty = Column.ty c0 in
        let g =
          Column.chunk_gatherer_unchecked
            (Array.map (fun (cols : Column.any array) -> Column.cast ty cols.(j)) cs)
        in
        fun ~len ids offsets -> Column.Any (g ~nulls:false ~len ids offsets))
  in
  let merge_range lo_arr hi_arr push_cols =
    let pos = Array.copy lo_arr in
    let alive = Array.make ng false in
    let cur_raw = Array.make ng 0 in
    let cur_k0 = Array.make ng max_int in
    let cur_k1 = Array.make ng 0 in
    let alive_count = ref 0 in
    let load_cur g =
      let raw = perm_at (Array.unsafe_get g_order g) (Array.unsafe_get pos g) in
      Array.unsafe_set cur_raw g raw;
      if k0_mode = 0 then
        Array.unsafe_set cur_k0 g (Int64.to_int (A.unsafe_get (Array.unsafe_get k0_i64 g) raw))
      else if k0_mode = 1 then
        Array.unsafe_set cur_k0 g (Int32.to_int (A.unsafe_get (Array.unsafe_get k0_i32 g) raw));
      if k1_mode = 0 then
        Array.unsafe_set cur_k1 g (Int64.to_int (A.unsafe_get (Array.unsafe_get k1_i64 g) raw))
      else if k1_mode = 1 then
        Array.unsafe_set cur_k1 g (Int32.to_int (A.unsafe_get (Array.unsafe_get k1_i32 g) raw))
    in
    for g = 0 to ng - 1 do
      if pos.(g) < hi_arr.(g) then begin
        alive.(g) <- true;
        incr alive_count;
        load_cur g
      end
    done;
    if !alive_count > 0 then begin
      let beats a b =
        if not (Array.unsafe_get alive a) then false
        else if not (Array.unsafe_get alive b) then true
        else if k0_mode < 2 then
          let ka = Array.unsafe_get cur_k0 a and kb = Array.unsafe_get cur_k0 b in
          if ka < kb then true
          else if ka > kb then false
          else if nkeys = 1 then a < b
          else if k1_mode < 2 then
            let k1a = Array.unsafe_get cur_k1 a and k1b = Array.unsafe_get cur_k1 b in
            if k1a < k1b then true
            else if k1a > k1b then false
            else if List.is_empty rest_after_k1 then a < b
            else
              let c =
                Merge.compare_rows rest_after_k1 (Array.unsafe_get g_keys a)
                  (Array.unsafe_get cur_raw a) (Array.unsafe_get g_keys b)
                  (Array.unsafe_get cur_raw b)
              in
              c < 0 || (c = 0 && a < b)
          else
            let c =
              Merge.compare_rows rest_key_ids (Array.unsafe_get g_keys a)
                (Array.unsafe_get cur_raw a) (Array.unsafe_get g_keys b)
                (Array.unsafe_get cur_raw b)
            in
            c < 0 || (c = 0 && a < b)
        else
          let c =
            Merge.compare_rows key_ids (Array.unsafe_get g_keys a) (Array.unsafe_get cur_raw a)
              (Array.unsafe_get g_keys b) (Array.unsafe_get cur_raw b)
          in
          c < 0 || (c = 0 && a < b)
      in
      let tree = Array.make ng (-1) in
      let winner = ref (-1) in
      let replay i =
        let w = ref i in
        let p = ref ((ng + i) lsr 1) in
        while !p > 0 do
          let l = Array.unsafe_get tree !p in
          if l < 0 then begin
            Array.unsafe_set tree !p !w;
            w := -1;
            p := 0
          end
          else begin
            if not (beats !w l) then begin
              Array.unsafe_set tree !p !w;
              w := l
            end;
            p := !p lsr 1
          end
        done;
        if !w >= 0 then winner := !w
      in
      for g = 0 to ng - 1 do
        replay g
      done;
      let global_rows = Array.make batch_size 0 in
      let ids = Array.make batch_size 0 in
      let offs = Array.make batch_size 0 in
      let buf_n = ref 0 in
      let flush () =
        let len = !buf_n in
        if len > 0 then begin
          if
            not
              (Engine_kernels.Active.split_chunk_order ~order:global_rows ~base:0 ~len
                 ~starts:cs_starts ~nchunks ~uniform_shift ~uniform ~ids ~offs)
          then invalid_arg "Sort_op.emit_parallel_in_memory: index out of bounds";
          let cols = Array.map (fun g -> g ~len ids offs) gatherers in
          push_cols cols;
          buf_n := 0
        end
      in
      while !alive_count > 0 do
        let w = !winner in
        let raw = Array.unsafe_get cur_raw w in
        Array.unsafe_set global_rows !buf_n (Array.unsafe_get g_row_base w + raw);
        buf_n := !buf_n + 1;
        if !buf_n = batch_size then flush ();
        let nxt = Array.unsafe_get pos w + 1 in
        Array.unsafe_set pos w nxt;
        if nxt < Array.unsafe_get hi_arr w then load_cur w
        else begin
          Array.unsafe_set alive w false;
          Array.unsafe_set cur_k0 w max_int;
          decr alive_count
        end;
        if !alive_count > 0 then replay w
      done;
      flush ()
    end
  in
  (* Phase 2: plan parallel ranges within currently available memory budget. *)
  let d = Engine_pool.Pool.domains () in
  let row_bytes = max 1 (data_bytes / max 1 total_rows) in
  let target = max batch_size ((total_rows + (4 * d) - 1) / (4 * d)) in
  let avail =
    match Settings.memory () with
    | Some m -> Some (min m (max 0 (Budget.available ())))
    | None -> None
  in
  let rec plan_w w =
    if w < 2 then None
    else
      let cap =
        match avail with
        | Some a -> (a * 2) / (3 * w * row_bytes)
        | None -> max_int
      in
      let r = min target cap in
      if r >= batch_size && total_rows >= 2 * r then Some (r, w)
      else plan_w (w - 1)
  in
  let run_serial () =
    let lo = Array.make ng 0 in
    merge_range lo g_len (fun cols ->
        emit { Batch.length = Store.columns_length cols; columns = cols; selection = None })
  in
  match plan_w (d + 1) with
  | None -> run_serial ()
  | Some (range_rows, w) -> (
      let rec reserve w =
        if w < 2 then None
        else
          let held = min data_bytes (w * range_rows * row_bytes) in
          if Scratch.try_reserve scratch held then Some (w, held)
          else reserve (w - 1)
      in
      match reserve w with
      | None -> run_serial ()
      | Some (w, held) ->
          Fun.protect
            ~finally:(fun () -> Scratch.release scratch held)
            (fun () ->
              (* Sample every [range_rows / ng] rows per group to form balanced splitters. *)
              let step = max 1 (range_rows / ng) in
              let sample_list = ref [] in
              for g = 0 to ng - 1 do
                let len = g_len.(g) in
                let i = ref step in
                while !i < len do
                  sample_list := (g, perm_at g_order.(g) !i) :: !sample_list;
                  i := !i + step
                done
              done;
              let samples = Array.of_list !sample_list in
              Array.stable_sort
                (fun (ga, ra) (gb, rb) ->
                  let c = cmp_entry ga ra gb rb in
                  if c <> 0 then c else Int.compare ga gb)
                samples;
              let splitters_rev = ref [] in
              let last_s = ref None in
              let n_samples = Array.length samples in
              let idx = ref (ng - 1) in
              while !idx < n_samples do
                let sg, srow = samples.(!idx) in
                let is_dup =
                  match !last_s with
                  | Some (pg, prow) -> cmp_entry pg prow sg srow = 0
                  | None -> false
                in
                if not is_dup then begin
                  splitters_rev := (sg, srow) :: !splitters_rev;
                  last_s := Some (sg, srow)
                end;
                idx := !idx + ng
              done;
              let splitters = Array.of_list (List.rev !splitters_rev) in
              let nranges = Array.length splitters + 1 in
              if nranges <= 1 then run_serial ()
              else begin
                let bounds = Array.make_matrix (nranges + 1) ng 0 in
                for g = 0 to ng - 1 do
                  bounds.(nranges).(g) <- g_len.(g)
                done;
                Engine_pool.Pool.iter ~n:(Array.length splitters) (fun p ->
                    let sg, srow = splitters.(p) in
                    for g = 0 to ng - 1 do
                      let ord = g_order.(g) in
                      let a = ref 0 and b = ref g_len.(g) in
                      while !a < !b do
                        let mid = (!a + !b) lsr 1 in
                        if cmp_entry g (perm_at ord mid) sg srow < 0 then a := mid + 1
                        else b := mid
                      done;
                      bounds.(p + 1).(g) <- !a
                    done);
                Engine_pool.Pool.map_ordered ~n:nranges ~window:w
                  (fun p ->
                    let out = ref [] in
                    merge_range bounds.(p) bounds.(p + 1) (fun cols ->
                        out :=
                          { Batch.length = Store.columns_length cols; columns = cols; selection = None }
                          :: !out);
                    List.rev !out)
                  (fun _ batches -> List.iter emit batches)
              end))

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
          let run = Store.create ~first_keys:keys scratch types in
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
          min (min d 16) (Array.length cs)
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
      (* Once spilling has begun, cap individual runs to ~budget / min(d+1, 32) (at least
         32 MB) so all worker domains sort and write runs concurrently while staying within
         the budget. *)
      (match Settings.memory () with
      | Some m
        when ((not (List.is_empty !written)) || not (Queue.is_empty pending))
             && (not (List.is_empty !chunks))
             && !bytes + n > max (min (32 lsl 20) (m / 3)) (m / max 3 (min (Engine_pool.Pool.domains () + 1) 32))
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
  let finish () =
    let to_sink cols =
      sink.push { Batch.length = Store.columns_length cols; columns = cols; selection = None }
    in
    if Queue.is_empty pending && List.is_empty !written then begin
      if not (List.is_empty !chunks) then begin
        let cs = buffered () in
        let data_bytes = !data in
        Fun.protect ~finally:release (fun () ->
            match parallel_groups_of cs keys with
            | Some groups ->
                emit_parallel_in_memory ~batch_size ~scratch ~keys ~data_bytes cs groups sink.push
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
