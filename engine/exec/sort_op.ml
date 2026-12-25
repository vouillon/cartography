(* External sort.

   Batches are buffered (compacted) within the memory budget. When the budget is
   exhausted, the buffer is sorted and written as a run to the scratch space; at the end,
   the runs are merged with a loser tree. Without spilling, the buffer is sorted and
   emitted directly. Sorting a buffer: its key columns are concatenated and sorted by
   {!Permutation.sort} (radix for integer, boolean and string keys); the other columns
   are gathered from the buffered chunks, a batch at a time. *)

let concat (chunks : Column.any array array) j =
  let (Column.Any c0) = chunks.(0).(j) in
  let total =
    Array.fold_left (fun n cols -> n + Store.columns_length cols) 0 chunks
  in
  (* The chunks' dictionary if they share one (never adding to a shared one: runs are
     sorted on several domains). *)
  let shared =
    Array.for_all
      (fun (cols : Column.any array) ->
        match (cols.(j), Column.dict c0) with
        | Column.Any c, Some d -> (
            match Column.dict c with Some d' -> d == d' | None -> false)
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
let emit_sorted ~batch_size (chunks : Column.any array array)
    (order : Permutation.order) (emit : Column.any array -> unit) =
  let nchunks = Array.length chunks in
  let starts =
    let s = Array.make (nchunks + 1) 0 in
    Array.iteri
      (fun i cols -> s.(i + 1) <- s.(i) + Store.columns_length cols)
      chunks;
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
            (Array.map
               (fun (cols : Column.any array) -> Column.cast ty cols.(j))
               chunks)
        in
        fun ~len ids offsets -> Column.Any (g ~nulls:false ~len ids offsets))
  in
  match order with
  | Permutation.Arr arr when nchunks = 1 && n > 0 && n <= batch_size ->
      if
        not
          (Engine_kernels.Active.split_chunk_order ~order:arr ~base:0 ~len:n
             ~starts ~nchunks:1 ~uniform_shift:(-1) ~uniform:0 ~ids:[||]
             ~offs:arr)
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
            (Engine_kernels.Active.split_chunk_order_i32 ~order:idx ~base ~len
               ~starts ~nchunks ~uniform_shift ~uniform ~ids:full_ids
               ~offs:full_offs)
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
            (Engine_kernels.Active.split_chunk_order ~order:arr ~base ~len
               ~starts ~nchunks ~uniform_shift ~uniform ~ids:full_ids
               ~offs:full_offs)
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
      let last = Store.read a (Store.chunk_count a - 1)
      and first = Store.read b 0 in
      if
        Merge.compare_rows keys last (Store.columns_length last - 1) first 0 > 0
      then ok := false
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
    || List.is_empty keys
    || rows < parallel_min_rows ()
    || Array.length cs < 2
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
    if not (List.is_empty !current) then
      groups := Array.of_list (List.rev !current) :: !groups;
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

let gather_sorted_i64 (src : Engine_buffer.int64s) (ord : Permutation.order) =
  let module A = Bigarray.Array1 in
  match ord with
  | Permutation.Identity _ -> src
  | Permutation.I32 idx ->
      let n = A.dim idx in
      let dst = Engine_buffer.create Engine_buffer.int64 n in
      for i = 0 to n - 1 do
        A.unsafe_set dst i
          (A.unsafe_get src (Int32.to_int (A.unsafe_get idx i)))
      done;
      dst
  | Permutation.Arr a ->
      let n = Array.length a in
      let dst = Engine_buffer.create Engine_buffer.int64 n in
      for i = 0 to n - 1 do
        A.unsafe_set dst i (A.unsafe_get src (Array.unsafe_get a i))
      done;
      dst

let gather_sorted_i32 (src : Engine_buffer.int32s) (ord : Permutation.order) =
  let module A = Bigarray.Array1 in
  match ord with
  | Permutation.Identity _ -> src
  | Permutation.I32 idx ->
      let n = A.dim idx in
      let dst = Engine_buffer.create Engine_buffer.int32 n in
      for i = 0 to n - 1 do
        A.unsafe_set dst i
          (A.unsafe_get src (Int32.to_int (A.unsafe_get idx i)))
      done;
      dst
  | Permutation.Arr a ->
      let n = Array.length a in
      let dst = Engine_buffer.create Engine_buffer.int32 n in
      for i = 0 to n - 1 do
        A.unsafe_set dst i (A.unsafe_get src (Array.unsafe_get a i))
      done;
      dst

let emit_parallel_in_memory ~batch_size ~scratch ~keys ~data_bytes
    (cs : Column.any array array) (groups : Column.any array array array)
    (emit : Batch.t -> unit) =
  let module A = Bigarray.Array1 in
  let ng = Array.length groups in
  let nchunks = Array.length cs in
  let nkeys = List.length keys in
  let key_ids = List.init nkeys Fun.id in
  let cs_starts =
    let s = Array.make (nchunks + 1) 0 in
    Array.iteri
      (fun i cols -> s.(i + 1) <- s.(i) + Store.columns_length cols)
      cs;
    s
  in
  let total_rows = cs_starts.(nchunks) in
  let uniform =
    let l0 = cs_starts.(1) in
    let ok =
      ref (l0 > 0 && cs_starts.(nchunks) - cs_starts.(nchunks - 1) <= l0)
    in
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
  let g_len =
    Array.map
      (fun g -> Array.fold_left (fun n c -> n + Store.columns_length c) 0 g)
      groups
  in
  let g_row_base = Array.make ng 0 in
  for g = 1 to ng - 1 do
    g_row_base.(g) <- g_row_base.(g - 1) + g_len.(g - 1)
  done;
  (* Phase 1: sort each group's key columns on the pool (zero copy of payload columns).
     For 1- or 2-key non-null int sorts, also materialize contiguous sorted key arrays
     so Phase 2 range merges run directly through the Rust [osmk_merge_drain*] kernels
     with sequential key reads. *)
  let g_keys = Array.make ng [||] in
  let g_order = Array.make ng (Permutation.Identity 0) in
  let k0_i64 = Array.make ng empty_i64 and k0_i32 = Array.make ng empty_i32 in
  let k0_is32 = Array.make ng false and k0_kind = Array.make ng 3 in
  let k1_i64 = Array.make ng empty_i64 and k1_i32 = Array.make ng empty_i32 in
  let k1_is32 = Array.make ng false and k1_kind = Array.make ng 3 in
  Engine_pool.Pool.iter ~n:ng (fun g ->
      let grp = groups.(g) in
      let kcols =
        if Array.length grp = 1 then
          Array.of_list (List.map (fun k -> grp.(0).(k)) keys)
        else Array.of_list (List.map (concat grp) keys)
      in
      let ord = Permutation.sort_order kcols key_ids in
      g_keys.(g) <- kcols;
      g_order.(g) <- ord;
      let (Column.Any c0) = kcols.(0) in
      (match (Column.data c0, Column.validity c0) with
      | Column.Ints x, None ->
          k0_i64.(g) <- gather_sorted_i64 x ord;
          k0_is32.(g) <- false;
          k0_kind.(g) <- 0
      | Column.Ints32 x, None ->
          k0_i32.(g) <- gather_sorted_i32 x ord;
          k0_is32.(g) <- true;
          k0_kind.(g) <- 1
      | _ -> k0_kind.(g) <- 3);
      if nkeys >= 2 && k0_kind.(g) < 3 then begin
        let (Column.Any c1) = kcols.(1) in
        match (Column.data c1, Column.validity c1) with
        | Column.Ints x, None ->
            k1_i64.(g) <- gather_sorted_i64 x ord;
            k1_is32.(g) <- false;
            k1_kind.(g) <- 0
        | Column.Ints32 x, None ->
            k1_i32.(g) <- gather_sorted_i32 x ord;
            k1_is32.(g) <- true;
            k1_kind.(g) <- 1
        | _ -> k1_kind.(g) <- 3
      end);
  let summarize_mode kinds =
    let has64 = ref false and has32 = ref false and has_other = ref false in
    for g = 0 to ng - 1 do
      match kinds.(g) with
      | 0 -> has64 := true
      | 1 -> has32 := true
      | _ -> has_other := true
    done;
    if !has_other then 3
    else if !has64 && !has32 then 2
    else if !has32 then 1
    else 0
  in
  let k0_mode = summarize_mode k0_kind in
  let k1_mode =
    if nkeys >= 2 && k0_mode <= 2 then summarize_mode k1_kind else 3
  in
  let fast1 = nkeys = 1 && k0_mode <= 2 in
  let fast2 = nkeys = 2 && k0_mode <= 2 && k1_mode <= 2 in
  let prefix1 = nkeys > 1 && k0_mode <= 2 && k1_mode > 2 in
  let prefix2 = nkeys > 2 && k0_mode <= 2 && k1_mode <= 2 in
  let rest_key_ids_1 = if nkeys > 1 then List.tl key_ids else [] in
  let rest_key_ids_2 = if nkeys > 2 then List.tl rest_key_ids_1 else [] in
  let cmp_entry ga ra gb rb =
    Merge.compare_rows key_ids g_keys.(ga) ra g_keys.(gb) rb
  in
  (* Stateless chunk gatherers over [cs], shared lock-free across all range tasks. *)
  let width = Array.length cs.(0) in
  let gatherers =
    Array.init width (fun j ->
        let (Column.Any c0) = cs.(0).(j) in
        let ty = Column.ty c0 in
        let g =
          Column.chunk_gatherer_unchecked
            (Array.map
               (fun (cols : Column.any array) -> Column.cast ty cols.(j))
               cs)
        in
        fun ~len ids offsets -> Column.Any (g ~nulls:false ~len ids offsets))
  in
  let merge_range lo_arr hi_arr push_cols =
    let pos = Array.copy lo_arr in
    let alive = Array.make ng false in
    let alive_count = ref 0 in
    let global_rows = Array.make batch_size 0 in
    let ids = Array.make batch_size 0 in
    let offs = Array.make batch_size 0 in
    if fast1 || fast2 || prefix1 || prefix2 then begin
      let cur_k0 = Array.make ng max_int in
      let cur_k1 = Array.make ng 0 in
      for g = 0 to ng - 1 do
        let p = Array.unsafe_get pos g in
        if p < Array.unsafe_get hi_arr g then begin
          Array.unsafe_set alive g true;
          incr alive_count;
          Array.unsafe_set cur_k0 g
            (if Array.unsafe_get k0_is32 g then
               Int32.to_int (A.unsafe_get (Array.unsafe_get k0_i32 g) p)
             else Int64.to_int (A.unsafe_get (Array.unsafe_get k0_i64 g) p));
          if fast2 || prefix2 then
            Array.unsafe_set cur_k1 g
              (if Array.unsafe_get k1_is32 g then
                 Int32.to_int (A.unsafe_get (Array.unsafe_get k1_i32 g) p)
               else Int64.to_int (A.unsafe_get (Array.unsafe_get k1_i64 g) p))
        end
      done;
      if !alive_count > 0 then begin
        let beats_fast a b =
          if not (Array.unsafe_get alive a) then false
          else if not (Array.unsafe_get alive b) then true
          else
            let ka = Array.unsafe_get cur_k0 a
            and kb = Array.unsafe_get cur_k0 b in
            if ka <> kb then ka < kb
            else if fast1 then a < b
            else if fast2 then
              let k1a = Array.unsafe_get cur_k1 a
              and k1b = Array.unsafe_get cur_k1 b in
              if k1a <> k1b then k1a < k1b else a < b
            else if prefix1 then
              let ra =
                perm_at (Array.unsafe_get g_order a) (Array.unsafe_get pos a)
              and rb =
                perm_at (Array.unsafe_get g_order b) (Array.unsafe_get pos b)
              in
              let c =
                Merge.compare_rows rest_key_ids_1
                  (Array.unsafe_get g_keys a)
                  ra
                  (Array.unsafe_get g_keys b)
                  rb
              in
              c < 0 || (c = 0 && a < b)
            else
              let k1a = Array.unsafe_get cur_k1 a
              and k1b = Array.unsafe_get cur_k1 b in
              if k1a <> k1b then k1a < k1b
              else
                let ra =
                  perm_at (Array.unsafe_get g_order a) (Array.unsafe_get pos a)
                and rb =
                  perm_at (Array.unsafe_get g_order b) (Array.unsafe_get pos b)
                in
                let c =
                  Merge.compare_rows rest_key_ids_2
                    (Array.unsafe_get g_keys a)
                    ra
                    (Array.unsafe_get g_keys b)
                    rb
                in
                c < 0 || (c = 0 && a < b)
        in
        let tree = Array.make ng 0 in
        let rec build node =
          if node >= ng then node - ng
          else
            let l = build (2 * node) and r = build ((2 * node) + 1) in
            if beats_fast l r then begin
              Array.unsafe_set tree node r;
              l
            end
            else begin
              Array.unsafe_set tree node l;
              r
            end
        in
        let winner = ref (build 1) in
        let replay_fast_from w0 node0 =
          let rec up w node =
            if node >= 1 then
              let other = Array.unsafe_get tree node in
              if beats_fast other w then begin
                Array.unsafe_set tree node w;
                up other (node lsr 1)
              end
              else up w (node lsr 1)
            else w
          in
          up w0 node0
        in
        let replay_fast w0 = replay_fast_from w0 ((w0 + ng) lsr 1) in
        let buf_src = Array.make batch_size 0 in
        let buf_row = Array.make batch_size 0 in
        let drain_state = [| 0; 0; -1; 0 |] in
        let buf_n = ref 0 in
        let batch_src = ref (-1) in
        let flush_fast () =
          let len = !buf_n in
          if len > 0 then begin
            let bsrc = !batch_src in
            if bsrc >= 0 then begin
              let base_g = Array.unsafe_get g_row_base bsrc in
              let r0 = Array.unsafe_get buf_row 0 in
              match Array.unsafe_get g_order bsrc with
              | Permutation.Identity _ ->
                  let start = base_g + r0 in
                  for i = 0 to len - 1 do
                    Array.unsafe_set global_rows i (start + i)
                  done
              | Permutation.I32 a ->
                  for i = 0 to len - 1 do
                    Array.unsafe_set global_rows i
                      (base_g + Int32.to_int (A.unsafe_get a (r0 + i)))
                  done
              | Permutation.Arr a ->
                  for i = 0 to len - 1 do
                    Array.unsafe_set global_rows i
                      (base_g + Array.unsafe_get a (r0 + i))
                  done
            end
            else
              for i = 0 to len - 1 do
                let g = Array.unsafe_get buf_src i in
                let r = Array.unsafe_get buf_row i in
                let raw = perm_at (Array.unsafe_get g_order g) r in
                Array.unsafe_set global_rows i
                  (Array.unsafe_get g_row_base g + raw)
              done;
            if
              not
                (Engine_kernels.Active.split_chunk_order ~order:global_rows
                   ~base:0 ~len ~starts:cs_starts ~nchunks ~uniform_shift
                   ~uniform ~ids ~offs)
            then
              invalid_arg "Sort_op.emit_parallel_in_memory: index out of bounds";
            let cols = Array.map (fun g -> g ~len ids offs) gatherers in
            push_cols cols;
            buf_n := 0;
            batch_src := -1
          end
        in
        let use_prefix = ref (prefix1 || prefix2) in
        let short_ties = ref 0 in
        while !alive_count > 0 do
          if fast1 || fast2 || !use_prefix then begin
            let bn0 = !buf_n in
            Array.unsafe_set drain_state 0 !winner;
            Array.unsafe_set drain_state 1 bn0;
            Array.unsafe_set drain_state 2 !batch_src;
            Array.unsafe_set drain_state 3 0;
            if fast1 then
              Engine_kernels.Active.merge_drain1 ~k:ng ~batch_size ~k0_mode
                ~k0_i64 ~k0_i32 ~k0_is32 ~src_pos:pos ~src_len:hi_arr ~alive
                ~tree ~cur_k0 ~buf_src ~buf_row ~state:drain_state
            else if fast2 then
              Engine_kernels.Active.merge_drain2 ~k:ng ~batch_size ~k0_mode
                ~k1_mode ~k0_i64 ~k0_i32 ~k0_is32 ~k1_i64 ~k1_i32 ~k1_is32
                ~src_pos:pos ~src_len:hi_arr ~alive ~tree ~cur_k0 ~cur_k1
                ~buf_src ~buf_row ~state:drain_state
            else if prefix1 then
              Engine_kernels.Active.merge_drain1 ~k:ng ~batch_size
                ~k0_mode:(k0_mode lor 4) ~k0_i64 ~k0_i32 ~k0_is32 ~src_pos:pos
                ~src_len:hi_arr ~alive ~tree ~cur_k0 ~buf_src ~buf_row
                ~state:drain_state
            else
              Engine_kernels.Active.merge_drain2 ~k:ng ~batch_size
                ~k0_mode:(k0_mode lor 4) ~k1_mode ~k0_i64 ~k0_i32 ~k0_is32
                ~k1_i64 ~k1_i32 ~k1_is32 ~src_pos:pos ~src_len:hi_arr ~alive
                ~tree ~cur_k0 ~cur_k1 ~buf_src ~buf_row ~state:drain_state;
            let w = Array.unsafe_get drain_state 0 in
            let bn1 = Array.unsafe_get drain_state 1 in
            buf_n := bn1;
            batch_src := Array.unsafe_get drain_state 2;
            let rnode = Array.unsafe_get drain_state 3 in
            if rnode > 0 then begin
              if bn1 - bn0 < 4 then begin
                incr short_ties;
                if !short_ties >= 8 then use_prefix := false
              end
              else short_ties := 0;
              winner := replay_fast_from w rnode
            end
            else if Array.unsafe_get pos w >= Array.unsafe_get hi_arr w then begin
              Array.unsafe_set alive w false;
              Array.unsafe_set cur_k0 w max_int;
              decr alive_count;
              if !alive_count > 0 then winner := replay_fast w
            end
            else begin
              short_ties := 0;
              winner := w
            end;
            if !buf_n >= batch_size then flush_fast ()
          end
          else begin
            let w = !winner in
            let p = Array.unsafe_get pos w in
            let bn = !buf_n in
            Array.unsafe_set buf_src bn w;
            Array.unsafe_set buf_row bn p;
            let bsrc = !batch_src in
            if bsrc <> -2 then
              batch_src :=
                if bsrc = -1 then w else if bsrc = w then bsrc else -2;
            let bn' = bn + 1 in
            buf_n := bn';
            let p' = p + 1 in
            Array.unsafe_set pos w p';
            if p' < Array.unsafe_get hi_arr w then begin
              Array.unsafe_set cur_k0 w
                (if Array.unsafe_get k0_is32 w then
                   Int32.to_int (A.unsafe_get (Array.unsafe_get k0_i32 w) p')
                 else Int64.to_int (A.unsafe_get (Array.unsafe_get k0_i64 w) p'));
              if prefix2 then
                Array.unsafe_set cur_k1 w
                  (if Array.unsafe_get k1_is32 w then
                     Int32.to_int (A.unsafe_get (Array.unsafe_get k1_i32 w) p')
                   else
                     Int64.to_int (A.unsafe_get (Array.unsafe_get k1_i64 w) p'));
              winner := replay_fast w
            end
            else begin
              Array.unsafe_set alive w false;
              Array.unsafe_set cur_k0 w max_int;
              decr alive_count;
              if !alive_count > 0 then winner := replay_fast w
            end;
            if bn' >= batch_size then flush_fast ()
          end
        done;
        flush_fast ()
      end
    end
    else begin
      let cur_raw = Array.make ng 0 in
      for g = 0 to ng - 1 do
        if pos.(g) < hi_arr.(g) then begin
          alive.(g) <- true;
          incr alive_count;
          cur_raw.(g) <- perm_at g_order.(g) pos.(g)
        end
      done;
      if !alive_count > 0 then begin
        let beats a b =
          if not (Array.unsafe_get alive a) then false
          else if not (Array.unsafe_get alive b) then true
          else
            let c =
              Merge.compare_rows key_ids
                (Array.unsafe_get g_keys a)
                (Array.unsafe_get cur_raw a)
                (Array.unsafe_get g_keys b)
                (Array.unsafe_get cur_raw b)
            in
            c < 0 || (c = 0 && a < b)
        in
        let tree = Array.make ng 0 in
        let rec build node =
          if node >= ng then node - ng
          else
            let l = build (2 * node) and r = build ((2 * node) + 1) in
            if beats l r then begin
              Array.unsafe_set tree node r;
              l
            end
            else begin
              Array.unsafe_set tree node l;
              r
            end
        in
        let winner = ref (build 1) in
        let replay w0 =
          let rec up w node =
            if node >= 1 then
              let other = Array.unsafe_get tree node in
              if beats other w then begin
                Array.unsafe_set tree node w;
                up other (node lsr 1)
              end
              else up w (node lsr 1)
            else w
          in
          winner := up w0 ((w0 + ng) lsr 1)
        in
        let buf_n = ref 0 in
        let flush () =
          let len = !buf_n in
          if len > 0 then begin
            if
              not
                (Engine_kernels.Active.split_chunk_order ~order:global_rows
                   ~base:0 ~len ~starts:cs_starts ~nchunks ~uniform_shift
                   ~uniform ~ids ~offs)
            then
              invalid_arg "Sort_op.emit_parallel_in_memory: index out of bounds";
            let cols = Array.map (fun g -> g ~len ids offs) gatherers in
            push_cols cols;
            buf_n := 0
          end
        in
        while !alive_count > 0 do
          let w = !winner in
          let raw = Array.unsafe_get cur_raw w in
          Array.unsafe_set global_rows !buf_n
            (Array.unsafe_get g_row_base w + raw);
          buf_n := !buf_n + 1;
          if !buf_n = batch_size then flush ();
          let nxt = Array.unsafe_get pos w + 1 in
          Array.unsafe_set pos w nxt;
          if nxt < Array.unsafe_get hi_arr w then
            Array.unsafe_set cur_raw w
              (perm_at (Array.unsafe_get g_order w) nxt)
          else begin
            Array.unsafe_set alive w false;
            decr alive_count
          end;
          if !alive_count > 0 then replay w
        done;
        flush ()
      end
    end
  in
  (* Phase 2: plan parallel ranges within currently available memory budget.
     Aim for ~16 MiB ranges (at least [4 * d], at most [16 * d] ranges) so an in-memory
     sort occupying most of the budget still keeps full [w = d + 1] parallelism instead
     of falling back to [run_serial]. *)
  let d = Engine_pool.Pool.domains () in
  let row_bytes = max 1 (data_bytes / max 1 total_rows) in
  let want_ranges = min (16 * d) (max (4 * d) (data_bytes / (16 lsl 20))) in
  let target = max batch_size ((total_rows + want_ranges - 1) / want_ranges) in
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
        | Some a -> a * 2 / (3 * w * row_bytes)
        | None -> max_int
      in
      let r = min target cap in
      if r >= batch_size && total_rows >= 2 * r then Some (r, w)
      else plan_w (w - 1)
  in
  let run_serial () =
    let lo = Array.make ng 0 in
    merge_range lo g_len (fun cols ->
        emit
          {
            Batch.length = Store.columns_length cols;
            columns = cols;
            selection = None;
          })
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
              (* Sample every [range_rows / ng] rows per group to form balanced composite
                 [(key, group, pos)] splitters (splitting heavy-hitter equal keys across
                 domains while remaining bit-exact stable). *)
              let step = max 1 (range_rows / ng) in
              let sample_list = ref [] in
              for g = 0 to ng - 1 do
                let len = g_len.(g) in
                let i = ref step in
                while !i < len do
                  sample_list := (g, !i, perm_at g_order.(g) !i) :: !sample_list;
                  i := !i + step
                done
              done;
              let samples = Array.of_list !sample_list in
              Array.stable_sort
                (fun (ga, pa, ra) (gb, pb, rb) ->
                  let c = cmp_entry ga ra gb rb in
                  if c <> 0 then c
                  else
                    let cg = Int.compare ga gb in
                    if cg <> 0 then cg else Int.compare pa pb)
                samples;
              let splitters_rev = ref [] in
              let n_samples = Array.length samples in
              let idx = ref (ng - 1) in
              while !idx < n_samples do
                splitters_rev := samples.(!idx) :: !splitters_rev;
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
                    let sg, spos, srow = splitters.(p) in
                    for g = 0 to ng - 1 do
                      if g = sg then bounds.(p + 1).(g) <- spos
                      else begin
                        let ord = g_order.(g) in
                        let a = ref 0 and b = ref g_len.(g) in
                        if g < sg then
                          while !a < !b do
                            let mid = (!a + !b) lsr 1 in
                            if cmp_entry g (perm_at ord mid) sg srow <= 0 then
                              a := mid + 1
                            else b := mid
                          done
                        else
                          while !a < !b do
                            let mid = (!a + !b) lsr 1 in
                            if cmp_entry g (perm_at ord mid) sg srow < 0 then
                              a := mid + 1
                            else b := mid
                          done;
                        bounds.(p + 1).(g) <- !a
                      end
                    done);
                Engine_pool.Pool.map_ordered ~n:nranges ~window:w
                  (fun p ->
                    let out = ref [] in
                    merge_range bounds.(p)
                      bounds.(p + 1)
                      (fun cols ->
                        out :=
                          {
                            Batch.length = Store.columns_length cols;
                            columns = cols;
                            selection = None;
                          }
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

(* Rows of a range and concurrency window of a parallel merge pass, or [None] to merge on
   one domain. Accounts for both output batches and per-range decoded run cursors
   ([runs * avg_chunk_bytes]), stepping the window down toward 2 under tight budgets
   rather than collapsing straight to serial. *)
let range_plan ~avail ~rows ~bytes ~runs ~chunks =
  let d = Engine_pool.Pool.domains () in
  let row_bytes = max 1 (if rows > 0 then bytes / rows else 1) in
  (* Aim for ~32 MiB ranges (at least [4 * d] ranges), never letting [max_ranges_by_splits]
     force Planet-scale merges above 64 MiB per range. *)
  let max_ranges_by_splits = max (4 * d) (min (16 * d) (2048 / max 1 runs)) in
  let by_bytes = max (4 * d) (bytes / (32 lsl 20)) in
  let min_ranges_64m = max (4 * d) ((bytes + (64 lsl 20) - 1) / (64 lsl 20)) in
  let want_ranges = max min_ranges_64m (min max_ranges_by_splits by_bytes) in
  let target = max 1 ((rows + want_ranges - 1) / want_ranges) in
  let avg_chunk_bytes = if chunks = 0 then 0 else max 4096 (bytes / chunks) in
  let cursor_per_w = min bytes (runs * avg_chunk_bytes) in
  (* Not ranges of a few rows: each costs a search in every run, without letting
     [runs * chunk_rows] collapse mid-sized merges to 1 domain. *)
  let min_r = min target (max 1024 (runs * 1024)) in
  let rec try_w w =
    if w < 2 then None
    else
      let cap =
        match avail with
        | Some a when rows > 0 && bytes > 0 ->
            let per_w = (a * 2 / (3 * w)) - cursor_per_w in
            if per_w <= 0 then 0 else per_w / row_bytes
        | _ -> max_int
      in
      let r = max min_r (min target cap) in
      if cap > 0 && r <= cap && rows >= 2 * r then Some (r, w) else try_w (w - 1)
  in
  try_w (d + 1)

(* Single pass of at most [fan_in] runs merged in order: by composite [(key, run, row)]
   ranges on the domain pool when several ranges fit in budget, else one loser tree. *)
let merge_single_pass ~batch_size ~scratch ~keys ~rows ~bytes types
    (runs : Merge.run array) sources emit =
  let nr = Array.length runs in
  let chunks = Array.fold_left (fun n r -> n + Merge.run_chunks r) 0 runs in
  let serial () = Merge.merge ~batch_size ~keys types (sources ()) emit in
  let avail =
    match Settings.memory () with
    | Some m -> Some (min m (max 0 (Budget.available ())))
    | None -> None
  in
  match range_plan ~avail ~rows ~bytes ~runs:nr ~chunks with
  | Some (range_rows, w) when Engine_pool.Pool.parallel () && nr > 1 ->
      (* Reserve both output batches and per-range run cursors beforehand (stepping [w]
         down if needed, falling back to one domain if even 2 ranges do not fit). *)
      let row_bytes = max 1 (bytes / max 1 rows) in
      let avg_chunk_bytes =
        if chunks = 0 then 0 else max 4096 (bytes / chunks)
      in
      let cursor_per_w = min bytes (nr * avg_chunk_bytes) in
      let rec reserve w =
        if w < 2 then serial ()
        else
          let per_w = min bytes (range_rows * row_bytes) + cursor_per_w in
          let held = min (2 * bytes) (w * per_w) in
          if Scratch.try_reserve scratch held then
            Fun.protect
              ~finally:(fun () -> Scratch.release scratch held)
              (fun () ->
                Merge.parallel_merge ~window:w ~batch_size ~keys ~range_rows
                  types runs emit)
          else reserve (w - 1)
      in
      reserve w
  | _ -> serial ()

(* Concatenate a small list of chunks (~1 MiB total) into one, preserving any dictionary
   shared by all chunks (never mutating a shared dictionary). *)
let concat_chunks (types : Type.any array) (chunks : Column.any array list) =
  match chunks with
  | [ c ] -> c
  | _ ->
      let chunks = Array.of_list chunks in
      Array.mapi
        (fun j (Type.Any ty) ->
          let dicts =
            Array.map
              (fun (cols : Column.any array) ->
                match cols.(j) with Column.Any c -> Column.dict c)
              chunks
          in
          let dict =
            if
              Array.length dicts > 0
              && Array.for_all
                   (fun d ->
                     match (d, dicts.(0)) with
                     | Some a, Some b -> a == b
                     | _ -> false)
                   dicts
            then dicts.(0)
            else None
          in
          let total =
            Array.fold_left (fun n c -> n + Store.columns_length c) 0 chunks
          in
          let b = Column.Builder.create ~capacity:total ?dict ty in
          Array.iter
            (fun (cols : Column.any array) ->
              let c = Column.cast ty cols.(j) in
              Column.Builder.append b c ~pos:0 ~len:(Column.length c))
            chunks;
          Column.Any (Column.Builder.finish b))
        types

(* Bounded fan-in multi-pass merge: when [Array.length runs] exceeds [fan_in] (8..256,
   sized to keep [4 * (d + 1) * fan_in * avg_chunk_bytes <= budget]), iteratively merges
   the smallest-row contiguous slice of runs needed to bring the count to a clean multiple
   of [fan_in - 1] above [fan_in] (Knuth optimal partial first pass, preserving exact
   stability). Emitted batches are coalesced to [Store.disk_chunk_bytes] and spilled in
   parallel rather than written as tiny unbuffered chunks, and consumed input runs are
   freed immediately to minimize peak scratch disk usage. *)
let merge_runs ?max_fan_in ?on_run_done ~batch_size ~scratch ~keys ~rows ~bytes
    types (runs : Merge.run array) sources emit =
  let total_chunks =
    Array.fold_left (fun n r -> n + Merge.run_chunks r) 0 runs
  in
  let avg_chunk_bytes =
    if total_chunks = 0 then 0 else max 4096 (bytes / total_chunks)
  in
  let d = Engine_pool.Pool.domains () in
  let max_default_fan_in = if d >= 16 then 128 else 256 in
  let default_fan_in =
    match Settings.memory () with
    | None -> max_default_fan_in
    | Some m ->
        if avg_chunk_bytes <= 0 then max_default_fan_in
        else
          max 8
            (min max_default_fan_in (m / max 1 (4 * (d + 1) * avg_chunk_bytes)))
  in
  let fan_in = max 2 (Option.value max_fan_in ~default:default_fan_in) in
  let nr0 = Array.length runs in
  if nr0 <= fan_in then
    merge_single_pass ~batch_size ~scratch ~keys ~rows ~bytes types runs sources
      emit
  else begin
    let spill_thresh =
      match Settings.memory () with
      | Some m -> min (64 lsl 20) (max (4 * Store.disk_chunk_bytes) (m / 16))
      | None -> 64 lsl 20
    in
    let orig_idx = ref (Array.init nr0 (fun i -> i)) in
    let owned : Store.t option array ref = ref (Array.make nr0 None) in
    let cur_runs = ref runs in
    let cur_rows = ref rows in
    let cur_bytes = ref bytes in
    let free_entry orig_i own_opt =
      match own_opt with
      | Some st -> Store.free st
      | None -> if orig_i >= 0 then Option.iter (fun f -> f orig_i) on_run_done
    in
    Fun.protect
      ~finally:(fun () -> Array.iter (Option.iter Store.free) !owned)
      (fun () ->
        while Array.length !cur_runs > fan_in do
          let rs = !cur_runs in
          let nr = Array.length rs in
          let excess = nr - fan_in in
          let rem = excess mod (fan_in - 1) in
          let k = if rem = 0 then fan_in else rem + 1 in
          (* Pick the contiguous slice of length [k] with the fewest rows so we write
             minimal intermediate data while keeping exact run-order stability. *)
          let run_r = Array.map Merge.run_rows rs in
          let win = ref 0 in
          for i = 0 to k - 1 do
            win := !win + Array.unsafe_get run_r i
          done;
          let best_lo = ref 0 and best_rows = ref !win in
          for lo = 1 to nr - k do
            win :=
              !win
              - Array.unsafe_get run_r (lo - 1)
              + Array.unsafe_get run_r (lo + k - 1);
            if !win < !best_rows then begin
              best_rows := !win;
              best_lo := lo
            end
          done;
          let lo = !best_lo in
          let sub_runs = Array.sub rs lo k in
          let sub_rows = !best_rows in
          let sub_bytes =
            if !cur_rows > 0 then
              max 1
                (Int64.to_int
                   (Int64.div
                      (Int64.mul (Int64.of_int !cur_bytes)
                         (Int64.of_int sub_rows))
                      (Int64.of_int !cur_rows)))
            else max 1 (!cur_bytes * k / nr)
          in
          let out_store = Store.create ~first_keys:keys scratch types in
          let out_added = ref false in
          let sub_bytes_actual = ref 0 in
          Fun.protect
            ~finally:(fun () -> if not !out_added then Store.free out_store)
            (fun () ->
              let buf = ref [] and buf_bytes = ref 0 in
              let flush_buf () =
                if not (List.is_empty !buf) then begin
                  let chunk = concat_chunks types (List.rev !buf) in
                  buf := [];
                  buf_bytes := 0;
                  Store.add_columns out_store chunk;
                  if Store.memory_bytes out_store >= spill_thresh then
                    Store.spill out_store
                end
              in
              let sub_sources () = Array.map Merge.source_of_run sub_runs in
              merge_single_pass ~batch_size ~scratch ~keys ~rows:sub_rows
                ~bytes:sub_bytes types sub_runs sub_sources
                (fun (b : Batch.t) ->
                  let cols = (Keys.compact b).columns in
                  if Store.columns_length cols > 0 then begin
                    let cb = Store.columns_bytes cols in
                    sub_bytes_actual := !sub_bytes_actual + cb;
                    buf := cols :: !buf;
                    buf_bytes := !buf_bytes + cb;
                    if !buf_bytes >= Store.disk_chunk_bytes then flush_buf ()
                  end);
              flush_buf ();
              Store.spill out_store;
              ignore (Store.chunk_count out_store : int);
              let merged = Merge.run_of_store ~keys out_store in
              let oi = !orig_idx and ow = !owned in
              let new_nr = nr - k + 1 in
              let next_rs =
                Array.init new_nr (fun i ->
                    if i < lo then rs.(i)
                    else if i = lo then merged
                    else rs.(i + k - 1))
              in
              let next_oi =
                Array.init new_nr (fun i ->
                    if i < lo then oi.(i)
                    else if i = lo then -1
                    else oi.(i + k - 1))
              in
              let next_ow =
                Array.init new_nr (fun i ->
                    if i < lo then ow.(i)
                    else if i = lo then Some out_store
                    else ow.(i + k - 1))
              in
              cur_runs := next_rs;
              orig_idx := next_oi;
              owned := next_ow;
              out_added := true;
              cur_bytes := max 1 (!cur_bytes - sub_bytes + !sub_bytes_actual);
              for i = lo to lo + k - 1 do
                free_entry oi.(i) ow.(i)
              done)
        done;
        let final_rs = !cur_runs in
        let final_sources () = Array.map Merge.source_of_run final_rs in
        merge_single_pass ~batch_size ~scratch ~keys ~rows:!cur_rows
          ~bytes:!cur_bytes types final_rs final_sources emit;
        let oi = !orig_idx and ow = !owned in
        for i = 0 to Array.length final_rs - 1 do
          free_entry oi.(i) ow.(i)
        done)
  end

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
  let await_oldest () =
    written := Engine_pool.Pool.await (Queue.pop pending) :: !written
  in
  (* Runs are sorted and written by tasks of the domain pool while the next one fills;
     each keeps its memory reserved until written. When the first spill is large (e.g.
     a full budget buffered before spilling began), it is split into several sub-runs
     sorted concurrently so worker domains do not sit idle behind a single huge sort. *)
  let launch_run cs reserved =
    let total_rows =
      Array.fold_left (fun acc cols -> acc + Store.columns_length cols) 0 cs
    in
    let total_bytes =
      Array.fold_left (fun acc cols -> acc + Store.columns_bytes cols) 0 cs
    in
    let avg_row = max 1 (total_bytes / max 1 total_rows) in
    let disk_batch =
      max batch_size (min 65_536 (Store.disk_chunk_bytes / avg_row))
    in
    let task =
      Engine_pool.Pool.async (fun () ->
          let run = Store.create ~first_keys:keys scratch types in
          Fun.protect
            ~finally:(fun () -> Scratch.release scratch reserved)
            (fun () ->
              emit_sorted ~batch_size:disk_batch cs (permutation cs keys)
                (Store.add_to_disk_destroy run);
              ignore (Store.chunk_count run : int);
              run))
    in
    (* If the query fails, the task is waited for before the scratch space goes. *)
    Scratch.on_cleanup scratch (fun () ->
        Store.free (Engine_pool.Pool.await task));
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
      | Some m
        when Engine_pool.Pool.parallel ()
             && Array.length cs >= 2
             && reserved > m / 2 ->
          let max_by_size = max 2 (reserved / (4 lsl 20)) in
          min (min d max_by_size) (Array.length cs)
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
                  acc + Store.columns_bytes cols
                  + (per_row * Store.columns_length cols))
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
      if (not (List.is_empty !chunks)) && !buf_rows + nrows > max_run_rows then
        write_run ();
      (* Once spilling has begun, cap individual runs to ~budget / (d + 1) (at least
         32 MB, or m / 3 under small budgets) so all worker domains sort and write runs
         concurrently across high core counts while bounded multi-pass merge handles the
         resulting run count cleanly. *)
      (match Settings.memory () with
      | Some m
        when ((not (List.is_empty !written)) || not (Queue.is_empty pending))
             && (not (List.is_empty !chunks))
             && !bytes + n
                > max
                    (min (32 lsl 20) (m / 3))
                    (m / max 3 (Engine_pool.Pool.domains () + 1)) ->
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
      sink.push
        {
          Batch.length = Store.columns_length cols;
          columns = cols;
          selection = None;
        }
    in
    if Queue.is_empty pending && List.is_empty !written then
      begin if not (List.is_empty !chunks) then begin
        let cs = buffered () in
        let data_bytes = !data in
        Fun.protect ~finally:release (fun () ->
            match parallel_groups_of cs keys with
            | Some groups ->
                emit_parallel_in_memory ~batch_size ~scratch ~keys ~data_bytes
                  cs groups sink.push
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
          if in_sequence keys runs then
            Array.iter (fun r -> Store.iter r to_sink) runs
          else
            let sources () =
              Array.map
                (fun r ->
                  let i = ref 0 and last_advised = ref 0 in
                  Merge.source (fun () ->
                      let cur = !i in
                      if cur > 0 then Store.advise_before r cur last_advised;
                      if cur < Store.chunk_count r then begin
                        incr i;
                        Some (Store.read r cur)
                      end
                      else None))
                runs
            in
            merge_runs
              ~on_run_done:(fun i -> Store.free runs.(i))
              ~batch_size ~scratch ~keys ~rows:!run_rows ~bytes:!run_bytes types
              (Array.map (Merge.run_of_store ~keys) runs)
              sources sink.push)
    end;
    sink.finish ()
  in
  { Sink.push; finish }
