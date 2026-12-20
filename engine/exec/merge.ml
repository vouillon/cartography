module A = Bigarray.Array1

(* ---- Row comparison across chunks ---- *)

let compare_column (Column.Any a) i b j =
  let b = Column.cast (Column.ty a) b in
  match
    (Column.data a, Column.data b, Column.validity a, Column.validity b)
  with
  | Column.Ints x, Column.Ints y, None, None ->
      Int.compare
        (Int64.to_int (A.unsafe_get x i))
        (Int64.to_int (A.unsafe_get y j))
  | Column.Ints32 x, Column.Ints32 y, None, None ->
      Int.compare
        (Int32.to_int (A.unsafe_get x i))
        (Int32.to_int (A.unsafe_get y j))
  | _ -> Column.compare_at a i b j

let compare_rows keys (a : Column.any array) i (b : Column.any array) j =
  let rec go = function
    | [] -> 0
    | k :: ks ->
        let c = compare_column a.(k) i b.(k) j in
        if c <> 0 then c else go ks
  in
  go keys

(* ---- Sources ---- *)

type key_col =
  | K_i64 of Engine_buffer.int64s
  | K_i32 of Engine_buffer.int32s
  | K_other

let extract_key_col (cols : Column.any array) k =
  let (Column.Any c) = Array.unsafe_get cols k in
  match (Column.data c, Column.validity c) with
  | Column.Ints x, None -> K_i64 x
  | Column.Ints32 x, None -> K_i32 x
  | _ -> K_other

type source = {
  next : unit -> Column.any array option;
      (** The next chunk, or [None] at the end. *)
  mutable cols : Column.any array;
  mutable len : int;
  mutable borrowed : bool;
}

let source next = { next; cols = [||]; len = 0; borrowed = false }

(* Moves to the next non-empty chunk; false at the end. *)
let rec refill s =
  let next = s.next () in
  s.borrowed <- false;
  match next with
  | None ->
      s.len <- 0;
      false
  | Some cols ->
      let n = Store.columns_length cols in
      if n = 0 then refill s
      else begin
        s.cols <- cols;
        s.len <- n;
        true
      end

let empty_i64 = Engine_buffer.create Engine_buffer.int64 0
let empty_i32 = Engine_buffer.create Engine_buffer.int32 0

(* ---- Shared merge state (used by [merge], [parallel_merge], and [merge_sink]) ---- *)

(* Loser tree: sources are the leaves; each internal node keeps the loser of the match
   played there, [winner] the overall winner. An exhausted source loses every match;
   between equal rows, the lower source index wins, which makes the merge stable when
   sources are runs in input order.

   Hot paths:
   - Exhausted sources have [alive_b.(i) = false] and [cur_k0.(i) = max_int]. When the
     replaying winner [w] is alive and all alive sources have fast non-null int keys,
     [replay_alive1] / [replay_alive2] walk the tree in unboxed registers without calling
     the [beats] closure or chasing [sources.(i)] records.
   - Winning rows are buffered as [(buf_src, buf_row)] pairs up to [batch_size] (flushing
     before any source chunk is replaced) and materialized once per batch via cached
     [Column.chunk_gatherer_unchecked] (or single-source slice copy / zero-copy). *)

let copy_slice (types : Type.any array) (cols : Column.any array) ~pos ~len =
  Array.mapi
    (fun j (Type.Any ty) ->
      let c = Column.cast ty (Array.unsafe_get cols j) in
      let b = Column.Builder.create ~capacity:len ?dict:(Column.dict c) ty in
      Column.Builder.append b c ~pos ~len;
      Column.Any (Column.Builder.finish b))
    types

type merge_state = {
  k : int;
  batch_size : int;
  keys : int list;
  types : Type.any array;
  sources : source array;
  emit : Batch.t -> unit;
  k0_idx : int;
  k1_idx : int;
  rest_keys : int list;
  k0_col : key_col array;
  k1_col : key_col array;
  k0_i64 : Engine_buffer.int64s array;
  k0_i32 : Engine_buffer.int32s array;
  k1_i64 : Engine_buffer.int64s array;
  k1_i32 : Engine_buffer.int32s array;
  k0_is32 : bool array;
  k1_is32 : bool array;
  k0_fast : bool array;
  k1_fast : bool array;
  cur_k0 : int array;
  cur_k1 : int array;
  src_pos : int array;
  src_len : int array;
  alive_b : bool array;
  (* 0 = all alive K_i64, 1 = all alive K_i32, 2 = mixed K_i64/K_i32, 3 = slow *)
  mutable k0_mode : int;
  mutable k1_mode : int;
  tree : int array;
  mutable winner : int;
  buf_src : int array;
  buf_row : int array;
  mutable buf_n : int;
  mutable batch_src : int;
  drain_state : int array;
  mutable gatherers :
    (len:int -> int array -> int array -> Column.any) array option;
}

let create_state ~batch_size ~keys (types : Type.any array)
    (sources : source array) (emit : Batch.t -> unit) =
  let k = Array.length sources in
  let is_int_col idx =
    match types.(idx) with Type.Any Type.Int -> true | _ -> false
  in
  let k0_idx, k1_idx, rest_keys =
    match keys with
    | k0 :: k1 :: rest when is_int_col k0 && is_int_col k1 -> (k0, k1, rest)
    | k0 :: rest when is_int_col k0 -> (k0, -1, rest)
    | _ -> (-1, -1, keys)
  in
  {
    k;
    batch_size;
    keys;
    types;
    sources;
    emit;
    k0_idx;
    k1_idx;
    rest_keys;
    k0_col = Array.make k K_other;
    k1_col = Array.make k K_other;
    k0_i64 = Array.make k empty_i64;
    k0_i32 = Array.make k empty_i32;
    k1_i64 = Array.make k empty_i64;
    k1_i32 = Array.make k empty_i32;
    k0_is32 = Array.make k false;
    k1_is32 = Array.make k false;
    k0_fast = Array.make k false;
    k1_fast = Array.make k false;
    cur_k0 = Array.make k max_int;
    cur_k1 = Array.make k 0;
    src_pos = Array.make k 0;
    src_len = Array.make k 0;
    alive_b = Array.make k false;
    k0_mode = 3;
    k1_mode = 3;
    tree = Array.make (max 1 k) (-1);
    winner = -1;
    buf_src = Array.make (max 1 batch_size) 0;
    buf_row = Array.make (max 1 batch_size) 0;
    buf_n = 0;
    batch_src = -1;
    drain_state = [| 0; 0; -1; 0 |];
    gatherers = None;
  }

let recompute_modes st =
  let k = st.k in
  if st.k0_idx < 0 then begin
    st.k0_mode <- 3;
    st.k1_mode <- 3
  end
  else begin
    let has0_64 = ref false
    and has0_32 = ref false
    and has0_other = ref false in
    let has1_64 = ref false
    and has1_32 = ref false
    and has1_other = ref (st.k1_idx < 0) in
    for i = 0 to k - 1 do
      if Array.unsafe_get st.alive_b i then begin
        (match Array.unsafe_get st.k0_col i with
        | K_i64 _ -> has0_64 := true
        | K_i32 _ -> has0_32 := true
        | K_other -> has0_other := true);
        if st.k1_idx >= 0 then
          match Array.unsafe_get st.k1_col i with
          | K_i64 _ -> has1_64 := true
          | K_i32 _ -> has1_32 := true
          | K_other -> has1_other := true
      end
    done;
    st.k0_mode <-
      (if !has0_other then 3
       else if !has0_64 && !has0_32 then 2
       else if !has0_32 then 1
       else 0);
    st.k1_mode <-
      (if !has1_other then 3
       else if !has1_64 && !has1_32 then 2
       else if !has1_32 then 1
       else 0)
  end

let refresh_pos_slow st i =
  let p = Array.unsafe_get st.src_pos i in
  if p < Array.unsafe_get st.src_len i then begin
    if Array.unsafe_get st.k0_fast i then begin
      let v =
        match Array.unsafe_get st.k0_col i with
        | K_i64 x -> Int64.to_int (A.unsafe_get x p)
        | K_i32 x -> Int32.to_int (A.unsafe_get x p)
        | K_other -> 0
      in
      Array.unsafe_set st.cur_k0 i v
    end;
    if Array.unsafe_get st.k1_fast i then begin
      let v =
        match Array.unsafe_get st.k1_col i with
        | K_i64 x -> Int64.to_int (A.unsafe_get x p)
        | K_i32 x -> Int32.to_int (A.unsafe_get x p)
        | K_other -> 0
      in
      Array.unsafe_set st.cur_k1 i v
    end
  end

let mark_exhausted st i =
  let s = Array.unsafe_get st.sources i in
  Array.unsafe_set st.src_pos i s.len;
  Array.unsafe_set st.src_len i s.len;
  Array.unsafe_set st.alive_b i false;
  Array.unsafe_set st.k0_col i K_other;
  Array.unsafe_set st.k1_col i K_other;
  Array.unsafe_set st.k0_i64 i empty_i64;
  Array.unsafe_set st.k0_i32 i empty_i32;
  Array.unsafe_set st.k1_i64 i empty_i64;
  Array.unsafe_set st.k1_i32 i empty_i32;
  Array.unsafe_set st.k0_is32 i false;
  Array.unsafe_set st.k1_is32 i false;
  Array.unsafe_set st.k0_fast i false;
  Array.unsafe_set st.k1_fast i false;
  Array.unsafe_set st.cur_k0 i max_int;
  st.gatherers <- None;
  recompute_modes st

let setup_cols st i cols len =
  Array.unsafe_set st.src_pos i 0;
  Array.unsafe_set st.src_len i len;
  Array.unsafe_set st.alive_b i true;
  if st.k0_idx >= 0 then begin
    let kc = extract_key_col cols st.k0_idx in
    Array.unsafe_set st.k0_col i kc;
    match kc with
    | K_i64 x ->
        Array.unsafe_set st.k0_i64 i x;
        Array.unsafe_set st.k0_is32 i false;
        Array.unsafe_set st.k0_fast i true;
        Array.unsafe_set st.cur_k0 i (Int64.to_int (A.unsafe_get x 0))
    | K_i32 x ->
        Array.unsafe_set st.k0_i32 i x;
        Array.unsafe_set st.k0_is32 i true;
        Array.unsafe_set st.k0_fast i true;
        Array.unsafe_set st.cur_k0 i (Int32.to_int (A.unsafe_get x 0))
    | K_other ->
        Array.unsafe_set st.k0_is32 i false;
        Array.unsafe_set st.k0_fast i false;
        Array.unsafe_set st.cur_k0 i 0
  end;
  if st.k1_idx >= 0 then begin
    let kc = extract_key_col cols st.k1_idx in
    Array.unsafe_set st.k1_col i kc;
    match kc with
    | K_i64 x ->
        Array.unsafe_set st.k1_i64 i x;
        Array.unsafe_set st.k1_is32 i false;
        Array.unsafe_set st.k1_fast i true;
        Array.unsafe_set st.cur_k1 i (Int64.to_int (A.unsafe_get x 0))
    | K_i32 x ->
        Array.unsafe_set st.k1_i32 i x;
        Array.unsafe_set st.k1_is32 i true;
        Array.unsafe_set st.k1_fast i true;
        Array.unsafe_set st.cur_k1 i (Int32.to_int (A.unsafe_get x 0))
    | K_other ->
        Array.unsafe_set st.k1_is32 i false;
        Array.unsafe_set st.k1_fast i false;
        Array.unsafe_set st.cur_k1 i 0
  end;
  st.gatherers <- None;
  recompute_modes st

let refill_i st i =
  st.gatherers <- None;
  let s = Array.unsafe_get st.sources i in
  let ok = refill s in
  if ok then setup_cols st i s.cols s.len
  else begin
    s.cols <- [||];
    mark_exhausted st i
  end;
  ok

let beats_general st a b =
  if not (Array.unsafe_get st.alive_b a) then false
  else if not (Array.unsafe_get st.alive_b b) then true
  else
    let k0_idx = st.k0_idx and k1_idx = st.k1_idx in
    if
      k0_idx >= 0
      && Array.unsafe_get st.k0_fast a
      && Array.unsafe_get st.k0_fast b
    then
      let ka = Array.unsafe_get st.cur_k0 a
      and kb = Array.unsafe_get st.cur_k0 b in
      if ka <> kb then ka < kb
      else if k1_idx < 0 && List.is_empty st.rest_keys then a < b
      else if
        k1_idx >= 0
        && Array.unsafe_get st.k1_fast a
        && Array.unsafe_get st.k1_fast b
      then
        let k1a = Array.unsafe_get st.cur_k1 a
        and k1b = Array.unsafe_get st.cur_k1 b in
        if k1a <> k1b then k1a < k1b
        else if List.is_empty st.rest_keys then a < b
        else
          let sa = Array.unsafe_get st.sources a
          and sb = Array.unsafe_get st.sources b in
          let c =
            compare_rows st.rest_keys sa.cols
              (Array.unsafe_get st.src_pos a)
              sb.cols
              (Array.unsafe_get st.src_pos b)
          in
          c < 0 || (c = 0 && a < b)
      else
        let sa = Array.unsafe_get st.sources a
        and sb = Array.unsafe_get st.sources b in
        let tail =
          if k1_idx >= 0 then k1_idx :: st.rest_keys else st.rest_keys
        in
        let c =
          compare_rows tail sa.cols
            (Array.unsafe_get st.src_pos a)
            sb.cols
            (Array.unsafe_get st.src_pos b)
        in
        c < 0 || (c = 0 && a < b)
    else
      let sa = Array.unsafe_get st.sources a
      and sb = Array.unsafe_get st.sources b in
      let c =
        compare_rows st.keys sa.cols
          (Array.unsafe_get st.src_pos a)
          sb.cols
          (Array.unsafe_get st.src_pos b)
      in
      c < 0 || (c = 0 && a < b)

let build_tree st =
  let k = st.k and tree = st.tree in
  if k = 0 then st.winner <- -1
  else if k = 1 then st.winner <- 0
  else begin
    let rec build node =
      if node >= k then node - k
      else
        let l = build (2 * node) and r = build ((2 * node) + 1) in
        if beats_general st l r then begin
          Array.unsafe_set tree node r;
          l
        end
        else begin
          Array.unsafe_set tree node l;
          r
        end
    in
    st.winner <- build 1
  end

let replay_general_from st w0 node0 =
  let tree = st.tree in
  let rec up w node =
    if node >= 1 then
      let other = Array.unsafe_get tree node in
      if beats_general st other w then begin
        Array.unsafe_set tree node w;
        up other (node lsr 1)
      end
      else up w (node lsr 1)
    else w
  in
  st.winner <- up w0 node0

let replay_general st =
  let w = st.winner in
  replay_general_from st w ((w + st.k) lsr 1)

let[@inline always] replay_alive1 ~k ~tree ~cur_k0 ~alive_b w kw =
  let rec up w kw node =
    if node >= 1 then
      let other = Array.unsafe_get tree node in
      let ko = Array.unsafe_get cur_k0 other in
      if ko < kw || (ko = kw && other < w && Array.unsafe_get alive_b other)
      then begin
        Array.unsafe_set tree node w;
        up other ko (node lsr 1)
      end
      else up w kw (node lsr 1)
    else w
  in
  up w kw ((w + k) lsr 1)

let[@inline always] replay_alive2 ~k ~tree ~cur_k0 ~cur_k1 ~alive_b w kw0 kw1 =
  let rec up w kw0 kw1 node =
    if node >= 1 then
      let other = Array.unsafe_get tree node in
      let ko0 = Array.unsafe_get cur_k0 other in
      if ko0 < kw0 then begin
        Array.unsafe_set tree node w;
        up other ko0 (Array.unsafe_get cur_k1 other) (node lsr 1)
      end
      else if ko0 = kw0 && Array.unsafe_get alive_b other then
        let ko1 = Array.unsafe_get cur_k1 other in
        if ko1 < kw1 || (ko1 = kw1 && other < w) then begin
          Array.unsafe_set tree node w;
          up other ko0 ko1 (node lsr 1)
        end
        else up w kw0 kw1 (node lsr 1)
      else up w kw0 kw1 (node lsr 1)
    else w
  in
  up w kw0 kw1 ((w + k) lsr 1)

let build_gatherers st (fallback_cols : Column.any array) =
  let k = st.k and sources = st.sources and alive_b = st.alive_b in
  Array.mapi
    (fun j (Type.Any ty) ->
      let fb = Column.cast ty (Array.unsafe_get fallback_cols j) in
      let chunks =
        Array.init k (fun i ->
            if Array.unsafe_get alive_b i then
              Column.cast ty
                (Array.unsafe_get (Array.unsafe_get sources i).cols j)
            else fb)
      in
      let g = Column.chunk_gatherer_unchecked chunks in
      fun ~len ids offsets -> Column.Any (g ~nulls:false ~len ids offsets))
    st.types

let flush_buf st =
  let n = st.buf_n in
  if n > 0 then begin
    let bsrc = st.batch_src in
    if bsrc >= 0 then begin
      (* All [n] rows came from one source in a single chunk, hence contiguous. *)
      let sw = Array.unsafe_get st.sources bsrc in
      let start = Array.unsafe_get st.buf_row 0 in
      let columns =
        if start = 0 && n = sw.len then begin
          sw.borrowed <- true;
          sw.cols
        end
        else copy_slice st.types sw.cols ~pos:start ~len:n
      in
      st.emit { Batch.length = n; columns; selection = None }
    end
    else begin
      let gs =
        match st.gatherers with
        | Some gs -> gs
        | None ->
            let fb =
              (Array.unsafe_get st.sources (Array.unsafe_get st.buf_src 0)).cols
            in
            let gs = build_gatherers st fb in
            st.gatherers <- Some gs;
            gs
      in
      let columns = Array.map (fun g -> g ~len:n st.buf_src st.buf_row) gs in
      st.emit { Batch.length = n; columns; selection = None }
    end;
    st.buf_n <- 0;
    st.batch_src <- -1
  end

(* Drains rows until [alive_b.(stop_idx)] becomes false (for [merge_sink.push], [stream_idx];
   for [merge_gen] and [merge_sink.finish], [stream_idx = -1] meaning drain until [winner]
   is exhausted). *)
let drain_until st ~stream_idx =
  let k = st.k in
  if k = 0 then ()
  else if k = 1 then begin
    let s = Array.unsafe_get st.sources 0 in
    let batch_size = st.batch_size in
    let rec loop () =
      let p = Array.unsafe_get st.src_pos 0
      and len = Array.unsafe_get st.src_len 0 in
      if p < len then begin
        let n = min batch_size (len - p) in
        let columns =
          if p = 0 && n = len then begin
            s.borrowed <- true;
            s.cols
          end
          else copy_slice st.types s.cols ~pos:p ~len:n
        in
        st.emit { Batch.length = n; columns; selection = None };
        let p' = p + n in
        Array.unsafe_set st.src_pos 0 p';
        if p' >= len then
          if stream_idx = 0 then mark_exhausted st 0
          else if refill_i st 0 then loop ()
          else ()
        else loop ()
      end
    in
    if Array.unsafe_get st.alive_b 0 then loop ()
  end
  else begin
    let batch_size = st.batch_size in
    let buf_src = st.buf_src and buf_row = st.buf_row in
    let src_pos = st.src_pos and src_len = st.src_len in
    let tree = st.tree
    and cur_k0 = st.cur_k0
    and cur_k1 = st.cur_k1
    and alive_b = st.alive_b in
    let k0_i64 = st.k0_i64 and k0_i32 = st.k0_i32 and k0_is32 = st.k0_is32 in
    let k1_i64 = st.k1_i64 and k1_i32 = st.k1_i32 and k1_is32 = st.k1_is32 in
    let drain_state = st.drain_state in
    let fast1 = st.k0_idx >= 0 && st.k1_idx < 0 && List.is_empty st.rest_keys in
    let fast2 =
      st.k0_idx >= 0 && st.k1_idx >= 0 && List.is_empty st.rest_keys
    in
    let prefix1 =
      st.k0_idx >= 0 && st.k1_idx < 0 && not (List.is_empty st.rest_keys)
    in
    let prefix2 =
      st.k0_idx >= 0 && st.k1_idx >= 0 && not (List.is_empty st.rest_keys)
    in
    let rec loop_slow w bn bsrc =
      let p = Array.unsafe_get src_pos w in
      Array.unsafe_set buf_src bn w;
      Array.unsafe_set buf_row bn p;
      let bsrc =
        if bsrc = -2 then -2
        else if bsrc = -1 then w
        else if bsrc = w then bsrc
        else -2
      in
      let bn' = bn + 1 and p' = p + 1 in
      Array.unsafe_set src_pos w p';
      if p' < Array.unsafe_get src_len w then begin
        refresh_pos_slow st w;
        st.winner <- w;
        replay_general st;
        let w' = st.winner in
        if bn' < batch_size then loop_slow w' bn' bsrc
        else begin
          st.buf_n <- bn';
          st.batch_src <- bsrc
        end
      end
      else begin
        st.winner <- w;
        st.buf_n <- bn';
        st.batch_src <- bsrc
      end
    in
    let keep_going () =
      if stream_idx >= 0 then Array.unsafe_get alive_b stream_idx
      else Array.unsafe_get alive_b st.winner
    in
    let use_prefix = ref (prefix1 || prefix2) in
    let short_ties = ref 0 in
    while keep_going () do
      let w = st.winner in
      let rnode = ref 0 in
      if fast1 && st.k0_mode <= 2 then begin
        Array.unsafe_set drain_state 0 w;
        Array.unsafe_set drain_state 1 st.buf_n;
        Array.unsafe_set drain_state 2 st.batch_src;
        Engine_kernels.Active.merge_drain1 ~k ~batch_size ~k0_mode:st.k0_mode
          ~k0_i64 ~k0_i32 ~k0_is32 ~src_pos ~src_len ~alive:alive_b ~tree
          ~cur_k0 ~buf_src ~buf_row ~state:drain_state;
        st.winner <- Array.unsafe_get drain_state 0;
        st.buf_n <- Array.unsafe_get drain_state 1;
        st.batch_src <- Array.unsafe_get drain_state 2
      end
      else if fast2 && st.k0_mode <= 2 && st.k1_mode <= 2 then begin
        Array.unsafe_set drain_state 0 w;
        Array.unsafe_set drain_state 1 st.buf_n;
        Array.unsafe_set drain_state 2 st.batch_src;
        Engine_kernels.Active.merge_drain2 ~k ~batch_size ~k0_mode:st.k0_mode
          ~k1_mode:st.k1_mode ~k0_i64 ~k0_i32 ~k0_is32 ~k1_i64 ~k1_i32 ~k1_is32
          ~src_pos ~src_len ~alive:alive_b ~tree ~cur_k0 ~cur_k1 ~buf_src
          ~buf_row ~state:drain_state;
        st.winner <- Array.unsafe_get drain_state 0;
        st.buf_n <- Array.unsafe_get drain_state 1;
        st.batch_src <- Array.unsafe_get drain_state 2
      end
      else if !use_prefix && prefix1 && st.k0_mode <= 2 then begin
        let bn0 = st.buf_n in
        Array.unsafe_set drain_state 0 w;
        Array.unsafe_set drain_state 1 bn0;
        Array.unsafe_set drain_state 2 st.batch_src;
        Array.unsafe_set drain_state 3 0;
        Engine_kernels.Active.merge_drain1 ~k ~batch_size
          ~k0_mode:(st.k0_mode lor 4) ~k0_i64 ~k0_i32 ~k0_is32 ~src_pos ~src_len
          ~alive:alive_b ~tree ~cur_k0 ~buf_src ~buf_row ~state:drain_state;
        st.winner <- Array.unsafe_get drain_state 0;
        let bn1 = Array.unsafe_get drain_state 1 in
        st.buf_n <- bn1;
        st.batch_src <- Array.unsafe_get drain_state 2;
        let rn = Array.unsafe_get drain_state 3 in
        rnode := rn;
        if rn > 0 && bn1 - bn0 < 4 then begin
          incr short_ties;
          if !short_ties >= 8 then use_prefix := false
        end
        else short_ties := 0
      end
      else if !use_prefix && prefix2 && st.k0_mode <= 2 && st.k1_mode <= 2 then begin
        let bn0 = st.buf_n in
        Array.unsafe_set drain_state 0 w;
        Array.unsafe_set drain_state 1 bn0;
        Array.unsafe_set drain_state 2 st.batch_src;
        Array.unsafe_set drain_state 3 0;
        Engine_kernels.Active.merge_drain2 ~k ~batch_size
          ~k0_mode:(st.k0_mode lor 4) ~k1_mode:st.k1_mode ~k0_i64 ~k0_i32
          ~k0_is32 ~k1_i64 ~k1_i32 ~k1_is32 ~src_pos ~src_len ~alive:alive_b
          ~tree ~cur_k0 ~cur_k1 ~buf_src ~buf_row ~state:drain_state;
        st.winner <- Array.unsafe_get drain_state 0;
        let bn1 = Array.unsafe_get drain_state 1 in
        st.buf_n <- bn1;
        st.batch_src <- Array.unsafe_get drain_state 2;
        let rn = Array.unsafe_get drain_state 3 in
        rnode := rn;
        if rn > 0 && bn1 - bn0 < 4 then begin
          incr short_ties;
          if !short_ties >= 8 then use_prefix := false
        end
        else short_ties := 0
      end
      else loop_slow w st.buf_n st.batch_src;
      if !rnode > 0 then begin
        replay_general_from st st.winner !rnode;
        if st.buf_n >= batch_size then flush_buf st
      end
      else begin
        let w = st.winner in
        if Array.unsafe_get src_pos w >= Array.unsafe_get src_len w then begin
          (* Flush before [sources.(w).cols] is replaced or cleared. *)
          flush_buf st;
          if w = stream_idx then mark_exhausted st w
          else begin
            ignore (refill_i st w : bool);
            if Array.unsafe_get alive_b w then
              begin if fast1 && st.k0_mode <= 2 then
                st.winner <-
                  replay_alive1 ~k ~tree ~cur_k0 ~alive_b w
                    (Array.unsafe_get cur_k0 w)
              else if fast2 && st.k0_mode <= 2 && st.k1_mode <= 2 then
                st.winner <-
                  replay_alive2 ~k ~tree ~cur_k0 ~cur_k1 ~alive_b w
                    (Array.unsafe_get cur_k0 w)
                    (Array.unsafe_get cur_k1 w)
              else replay_general st
              end
            else replay_general st
          end
        end
        else if st.buf_n >= batch_size then flush_buf st
      end
    done
  end

(* [strict] is preserved in the signature for [parallel_merge]; [flush_buf] never mutates
   a source's dictionary (shared dicts are reused read-only; mixed dicts remap into fresh
   transient dicts), so concurrent merges are always deterministic. *)
let merge_gen ~strict:_ ~batch_size ~keys (types : Type.any array)
    (sources : source array) (emit : Batch.t -> unit) =
  let st = create_state ~batch_size ~keys types sources emit in
  for i = 0 to st.k - 1 do
    ignore (refill_i st i : bool)
  done;
  build_tree st;
  drain_until st ~stream_idx:(-1);
  flush_buf st

let merge ~batch_size ~keys types sources emit =
  merge_gen ~strict:false ~batch_size ~keys types sources emit

let merge_sink ~batch_size ~keys ~stream_idx (types : Type.any array)
    (sources : source array) (sink : Sink.t) : Sink.t =
  let st = create_state ~batch_size ~keys types sources sink.push in
  for i = 0 to st.k - 1 do
    if i <> stream_idx then ignore (refill_i st i : bool)
  done;
  let started = ref false in
  let stream_src = Array.unsafe_get sources stream_idx in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    if b.length > 0 then begin
      stream_src.cols <- b.columns;
      stream_src.len <- b.length;
      setup_cols st stream_idx b.columns b.length;
      if not !started then begin
        started := true;
        build_tree st
      end
      else if st.k > 1 then replay_general st;
      drain_until st ~stream_idx;
      flush_buf st;
      stream_src.cols <- [||];
      st.gatherers <- None
    end
  in
  let finish () =
    if st.k > 0 then begin
      if not !started then build_tree st else if st.k > 1 then replay_general st;
      drain_until st ~stream_idx:(-1)
    end;
    flush_buf st;
    sink.finish ()
  in
  { Sink.push; finish }

(* ---- Parallel merge ----

   The rows are cut into ranges of keys: splitter keys are taken among the first rows of
   the runs' chunks, spaced by rows; in every run, a range starts at the first row whose
   key is not below its splitter. Rows with equal keys are thus in the same range, and
   within a range the runs keep their numbers: each range merged on its own (a pool
   task) gives the rows of the whole merge in that range, in the same order. *)

type run = {
  lengths : int array;  (** Rows of each chunk, none empty. *)
  read : int -> Column.any array;
      (** Chunk [c] (several domains may read at once). *)
  read_keys : int -> Column.any array;
      (** Chunk [c] with at least its key columns (the others may be anything).
      *)
  read_first : (int -> Column.any array) option;
      (** Optional cached 1-row key snapshot of row 0 of chunk [c] (no disk
          decode). *)
  advise_before : (int -> int ref -> unit) option;
      (** Optional MADV_DONTNEED callback for chunks strictly before [c]. *)
  resident : int -> bool;
      (** Whether chunk [c] is resident in memory (must not be destroyed). *)
}

let destroy_cols (cols : Column.any array) =
  Array.iter (fun (Column.Any col) -> Column.try_destroy col) cols

(* The non-empty chunks of [lengths], numbered anew. *)
let non_empty ?advise_before ?(resident = fun _ -> true) lengths read read_keys
    read_first =
  let ids =
    Array.of_list
      (List.filter
         (fun c -> lengths.(c) > 0)
         (List.init (Array.length lengths) Fun.id))
  in
  let advise_before =
    Option.map
      (fun adv c last_advised ->
        let orig =
          if c <= 0 then 0
          else if c < Array.length ids then ids.(c)
          else Array.length lengths
        in
        adv orig last_advised)
      advise_before
  in
  {
    lengths = Array.map (fun c -> lengths.(c)) ids;
    read = (fun c -> read ids.(c));
    read_keys = (fun c -> read_keys ids.(c));
    read_first = Option.map (fun rf c -> rf ids.(c)) read_first;
    advise_before;
    resident = (fun c -> resident ids.(c));
  }

let run_chunks r = Array.length r.lengths
let run_rows r = Array.fold_left ( + ) 0 r.lengths

let source_of_run r =
  let n = Array.length r.lengths and i = ref 0 in
  let prev_owned = ref None in
  let rec s =
    {
      next =
        (fun () ->
          (match !prev_owned with
          | Some prev when not s.borrowed -> destroy_cols prev
          | _ -> ());
          prev_owned := None;
          if !i < n then begin
            let c = !i in
            incr i;
            let cols = r.read c in
            if not (r.resident c) then prev_owned := Some cols;
            Some cols
          end
          else None);
      cols = [||];
      len = 0;
      borrowed = false;
    }
  in
  s

let run_of_chunks (cs : Column.any array array) =
  non_empty
    (Array.map Store.columns_length cs)
    (fun c -> cs.(c))
    (fun c -> cs.(c))
    None

let run_of_store ~keys st =
  let width = Array.length (Store.types st) in
  non_empty ~advise_before:(Store.advise_before st)
    ~resident:(Store.resident st) (Store.chunk_lengths st) (Store.read st)
    (fun c ->
      let cols = Store.read_columns st c keys in
      (* Only the key positions are compared. *)
      let a = Array.make width cols.(0) in
      List.iteri (fun k p -> a.(p) <- cols.(k)) keys;
      a)
    (Store.first_keys st ~keys)

(* The first row's key columns of [cols], as 1-row copies (the chunk can go); the other
   positions hold one of them (never compared). *)
let first_row keys (cols : Column.any array) =
  let copy p =
    match cols.(p) with Column.Any c -> Column.Any (Column.gather c [| 0 |])
  in
  let a = Array.make (Array.length cols) (copy (List.hd keys)) in
  List.iter (fun p -> a.(p) <- copy p) keys;
  a

let parallel_merge ?scratch ?window ~batch_size ~keys ~range_rows
    (types : Type.any array) (runs : run array) (emit : Batch.t -> unit) =
  let nr = Array.length runs in
  let starts =
    Array.map
      (fun r ->
        let s = Array.make (Array.length r.lengths + 1) 0 in
        Array.iteri (fun c l -> s.(c + 1) <- s.(c) + l) r.lengths;
        s)
      runs
  in
  (* The first row of every chunk: read directly from cached per-chunk snapshots when
     available, otherwise decoded on the domain pool. *)
  let index =
    Array.of_list
      (List.concat
         (List.init nr (fun r ->
              List.init (Array.length runs.(r).lengths) (fun c -> (r, c)))))
  in
  let firsts =
    Array.map (fun r -> Array.make (Array.length r.lengths) [||]) runs
  in
  if Array.for_all (fun r -> Option.is_some r.read_first) runs then
    for r = 0 to nr - 1 do
      let rf = Option.get runs.(r).read_first in
      let fr = firsts.(r) in
      for c = 0 to Array.length fr - 1 do
        fr.(c) <- rf c
      done
    done
  else
    Engine_pool.Pool.iter ~n:(Array.length index) (fun k ->
        let r, c = index.(k) in
        firsts.(r).(c) <-
          (match runs.(r).read_first with
          | Some rf -> rf c
          | None -> first_row keys (runs.(r).read_keys c)));
  let samples = Array.copy index in
  Array.stable_sort
    (fun (r, c) (r', c') ->
      compare_rows keys firsts.(r).(c) 0 firsts.(r').(c') 0)
    samples;
  (* Splitters: a new range at the first sample after [range_rows] rows. Because [samples]
     is stably sorted in ascending [(key, run, chunk)] order (matching the exact total
     order of a stable merge), we do NOT skip equal keys: a heavy-hitter key spanning many
     chunks/runs is split across parallel ranges by [(key, run, row)] while remaining
     bit-for-bit identical to {!merge}. *)
  let splitters = ref [] and acc = ref 0 in
  Array.iter
    (fun (r, c) ->
      if !acc >= range_rows then begin
        splitters := (r, c) :: !splitters;
        acc := 0
      end;
      acc := !acc + runs.(r).lengths.(c))
    samples;
  let splitters = Array.of_list (List.rev !splitters) in
  let ranges = Array.length splitters + 1 in
  (* [bounds.(p).(r)]: the first row of run [r] in range [p]. *)
  let bounds = Array.make_matrix (ranges + 1) nr 0 in
  for r = 0 to nr - 1 do
    bounds.(ranges).(r) <- starts.(r).(Array.length runs.(r).lengths)
  done;
  Engine_pool.Pool.iter ~n:(Array.length splitters) (fun p ->
      let sr, sc = splitters.(p) in
      let s = firsts.(sr).(sc) in
      for r = 0 to nr - 1 do
        if r = sr then bounds.(p + 1).(r) <- starts.(r).(sc)
        else if r < sr then begin
          (* Upper bound: runs before [sr] win ties on [s], so every row [<= s] belongs
             to the range before this splitter. *)
          let lo = ref (-1) and hi = ref (Array.length runs.(r).lengths - 1) in
          while !lo < !hi do
            let mid = (!lo + !hi + 1) / 2 in
            if compare_rows keys firsts.(r).(mid) 0 s 0 <= 0 then lo := mid
            else hi := mid - 1
          done;
          let c = !lo in
          bounds.(p + 1).(r) <-
            (if c < 0 then 0
             else begin
               let cols = runs.(r).read_keys c in
               let a = ref 0 and b = ref runs.(r).lengths.(c) in
               while !a < !b do
                 let mid = (!a + !b) / 2 in
                 if compare_rows keys cols mid s 0 <= 0 then a := mid + 1
                 else b := mid
               done;
               if not (runs.(r).resident c) then destroy_cols cols;
               starts.(r).(c) + !a
             end)
        end
        else begin
          (* Lower bound: runs after [sr] lose ties on [s], so every row [< s] belongs
             to the range before this splitter. *)
          let lo = ref (-1) and hi = ref (Array.length runs.(r).lengths - 1) in
          while !lo < !hi do
            let mid = (!lo + !hi + 1) / 2 in
            if compare_rows keys firsts.(r).(mid) 0 s 0 < 0 then lo := mid
            else hi := mid - 1
          done;
          let c = !lo in
          bounds.(p + 1).(r) <-
            (if c < 0 then 0
             else begin
               let cols = runs.(r).read_keys c in
               let a = ref 0 and b = ref runs.(r).lengths.(c) in
               while !a < !b do
                 let mid = (!a + !b) / 2 in
                 if compare_rows keys cols mid s 0 < 0 then a := mid + 1
                 else b := mid
               done;
               if not (runs.(r).resident c) then destroy_cols cols;
               starts.(r).(c) + !a
             end)
        end
      done);
  (* Rows [a, b) of run [r], chunk by chunk. Non-resident decoded disk chunks are
     destroyed synchronously once [Merge] advances past them without zero-copy borrowing. *)
  let source r a b =
    let st = starts.(r) in
    let pos = ref a in
    let prev_owned = ref None in
    let rec s =
      {
        next =
          (fun () ->
            (match !prev_owned with
            | Some prev when not s.borrowed -> destroy_cols prev
            | _ -> ());
            prev_owned := None;
            if !pos >= b then None
            else begin
              let lo = ref 0 and hi = ref (Array.length st - 2) in
              while !lo < !hi do
                let mid = (!lo + !hi + 1) / 2 in
                if st.(mid) <= !pos then lo := mid else hi := mid - 1
              done;
              let c = !lo in
              let cols = runs.(r).read c in
              if not (runs.(r).resident c) then prev_owned := Some cols;
              let off = !pos - st.(c) in
              let len = min (b - !pos) (st.(c + 1) - !pos) in
              pos := !pos + len;
              if off = 0 && len = runs.(r).lengths.(c) then Some cols
              else
                Some
                  (Array.map
                     (fun (Column.Any col) ->
                       Column.Any (Column.sub col ~pos:off ~len))
                     cols)
            end);
        cols = [||];
        len = 0;
        borrowed = false;
      }
    in
    s
  in
  (* A range's output waits in memory until pushed (counted in the budget: [forced.(p)]
     until then). *)
  let force n =
    Option.iter (fun s -> Scratch.force ~site:"merge range output" s n) scratch
  in
  let release n = Option.iter (fun s -> Scratch.release s n) scratch in
  let forced = Array.make ranges 0 and emitted = ref 0 in
  let release_unemitted () =
    for p = !emitted to ranges - 1 do
      release forced.(p);
      forced.(p) <- 0
    done
  in
  let last_advised = Array.init nr (fun _ -> ref 0) in
  let advise_range_done p =
    for r = 0 to nr - 1 do
      match runs.(r).advise_before with
      | None -> ()
      | Some adv ->
          let pos = bounds.(p + 1).(r) in
          let st = starts.(r) in
          let nc = Array.length st - 1 in
          if nc > 0 && pos > 0 then begin
            let c =
              if pos >= st.(nc) then nc
              else begin
                let lo = ref 0 and hi = ref (nc - 1) in
                while !lo < !hi do
                  let mid = (!lo + !hi + 1) / 2 in
                  if st.(mid) <= pos then lo := mid else hi := mid - 1
                done;
                !lo
              end
            in
            if c > 0 then adv c last_advised.(r)
          end
    done
  in
  let window =
    max 1 (Option.value window ~default:(Engine_pool.Pool.domains () + 1))
  in
  match
    Engine_pool.Pool.map_ordered ~n:ranges ~window
      (fun p ->
        let out = ref [] and bytes = ref 0 in
        merge_gen ~strict:true ~batch_size ~keys types
          (Array.init nr (fun r -> source r bounds.(p).(r) bounds.(p + 1).(r)))
          (fun b ->
            bytes := !bytes + Store.columns_bytes b.columns;
            out := b :: !out);
        force !bytes;
        forced.(p) <- !bytes;
        List.rev !out)
      (fun p batches ->
        let bytes = forced.(p) in
        forced.(p) <- 0;
        emitted := p + 1;
        Fun.protect
          ~finally:(fun () ->
            release bytes;
            advise_range_done p)
          (fun () -> List.iter emit batches))
  with
  | () -> ()
  | exception e ->
      let bt = Printexc.get_raw_backtrace () in
      release_unemitted ();
      Printexc.raise_with_backtrace e bt
