module A = Bigarray.Array1

(* ---- Row comparison across chunks ---- *)

let compare_column (Column.Any a) i b j =
  let b = Column.cast (Column.ty a) b in
  match (Column.data a, Column.data b, Column.validity a, Column.validity b) with
  | Column.Ints x, Column.Ints y, None, None ->
      Int.compare (Int64.to_int (A.unsafe_get x i)) (Int64.to_int (A.unsafe_get y j))
  | Column.Ints32 x, Column.Ints32 y, None, None ->
      Int.compare (Int32.to_int (A.unsafe_get x i)) (Int32.to_int (A.unsafe_get y j))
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
  next : unit -> Column.any array option;  (** The next chunk, or [None] at the end. *)
  mutable cols : Column.any array;
  mutable pos : int;
  mutable len : int;
}

let source next = { next; cols = [||]; pos = 0; len = 0 }

(* Moves to the next non-empty chunk; false at the end. *)
let rec refill s =
  match s.next () with
  | None ->
      s.len <- 0;
      false
  | Some cols ->
      let n = Store.columns_length cols in
      if n = 0 then refill s
      else begin
        s.cols <- cols;
        s.pos <- 0;
        s.len <- n;
        true
      end

let alive s = s.pos < s.len

(* ---- Loser tree ----

   Sources are the leaves; each internal node keeps the loser of the match played there,
   [winner] the overall winner. An exhausted source loses every match; between equal
   rows, the lower source index wins, which makes the merge stable when sources are
   runs in input order. *)

(* [strict]: never mutates a database's persistent dictionary ({!Dict.set_persistent}),
   since merges running concurrently across domains would add strings in scheduling order. *)
let merge_gen ~strict ~batch_size ~keys (types : Type.any array) (sources : source array)
    (emit : Batch.t -> unit) =
  let k = Array.length sources in
  let is_int_col idx = match types.(idx) with Type.Any Type.Int -> true | _ -> false in
  let k0_idx, k1_idx, rest_keys =
    match keys with
    | k0 :: k1 :: rest when is_int_col k0 && is_int_col k1 -> (k0, k1, rest)
    | k0 :: rest when is_int_col k0 -> (k0, -1, rest)
    | _ -> (-1, -1, keys)
  in
  let k0_col = Array.make k K_other in
  let k1_col = Array.make k K_other in
  let k0_fast = Array.make k false in
  let k1_fast = Array.make k false in
  let cur_k0 = Array.make k 0 in
  let cur_k1 = Array.make k 0 in
  let refresh_pos i =
    let s = Array.unsafe_get sources i in
    let p = s.pos in
    if p < s.len then begin
      if Array.unsafe_get k0_fast i then begin
        let v =
          match Array.unsafe_get k0_col i with
          | K_i64 x -> Int64.to_int (A.unsafe_get x p)
          | K_i32 x -> Int32.to_int (A.unsafe_get x p)
          | K_other -> 0
        in
        Array.unsafe_set cur_k0 i v
      end;
      if Array.unsafe_get k1_fast i then begin
        let v =
          match Array.unsafe_get k1_col i with
          | K_i64 x -> Int64.to_int (A.unsafe_get x p)
          | K_i32 x -> Int32.to_int (A.unsafe_get x p)
          | K_other -> 0
        in
        Array.unsafe_set cur_k1 i v
      end
    end
  in
  let refill_i i =
    let s = Array.unsafe_get sources i in
    let ok = refill s in
    if ok then begin
      if k0_idx >= 0 then begin
        let kc = extract_key_col s.cols k0_idx in
        Array.unsafe_set k0_col i kc;
        Array.unsafe_set k0_fast i (kc <> K_other)
      end;
      if k1_idx >= 0 then begin
        let kc = extract_key_col s.cols k1_idx in
        Array.unsafe_set k1_col i kc;
        Array.unsafe_set k1_fast i (kc <> K_other)
      end;
      refresh_pos i
    end
    else begin
      Array.unsafe_set k0_col i K_other;
      Array.unsafe_set k1_col i K_other;
      Array.unsafe_set k0_fast i false;
      Array.unsafe_set k1_fast i false
    end;
    ok
  in
  for i = 0 to k - 1 do
    ignore (refill_i i : bool)
  done;
  (* [beats a b]: source [a]'s current row comes before source [b]'s. *)
  let beats =
    if k0_idx >= 0 && k1_idx < 0 && rest_keys = [] then
      fun a b ->
        let sa = Array.unsafe_get sources a and sb = Array.unsafe_get sources b in
        if sa.pos >= sa.len then false
        else if sb.pos >= sb.len then true
        else if Array.unsafe_get k0_fast a && Array.unsafe_get k0_fast b then
          let ka = Array.unsafe_get cur_k0 a and kb = Array.unsafe_get cur_k0 b in
          ka < kb || (ka = kb && a < b)
        else
          let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
          c < 0 || (c = 0 && a < b)
    else if k0_idx >= 0 && k1_idx >= 0 && rest_keys = [] then
      fun a b ->
        let sa = Array.unsafe_get sources a and sb = Array.unsafe_get sources b in
        if sa.pos >= sa.len then false
        else if sb.pos >= sb.len then true
        else if Array.unsafe_get k0_fast a && Array.unsafe_get k0_fast b then
          let ka = Array.unsafe_get cur_k0 a and kb = Array.unsafe_get cur_k0 b in
          if ka <> kb then ka < kb
          else if Array.unsafe_get k1_fast a && Array.unsafe_get k1_fast b then
            let k1a = Array.unsafe_get cur_k1 a and k1b = Array.unsafe_get cur_k1 b in
            k1a < k1b || (k1a = k1b && a < b)
          else
            let c = compare_column sa.cols.(k1_idx) sa.pos sb.cols.(k1_idx) sb.pos in
            c < 0 || (c = 0 && a < b)
        else
          let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
          c < 0 || (c = 0 && a < b)
    else if k0_idx >= 0 then
      fun a b ->
        let sa = Array.unsafe_get sources a and sb = Array.unsafe_get sources b in
        if sa.pos >= sa.len then false
        else if sb.pos >= sb.len then true
        else if Array.unsafe_get k0_fast a && Array.unsafe_get k0_fast b then
          let ka = Array.unsafe_get cur_k0 a and kb = Array.unsafe_get cur_k0 b in
          if ka <> kb then ka < kb
          else if k1_idx >= 0 && Array.unsafe_get k1_fast a && Array.unsafe_get k1_fast b then
            let k1a = Array.unsafe_get cur_k1 a and k1b = Array.unsafe_get cur_k1 b in
            if k1a <> k1b then k1a < k1b
            else
              let c = compare_rows rest_keys sa.cols sa.pos sb.cols sb.pos in
              c < 0 || (c = 0 && a < b)
          else
            let tail = if k1_idx >= 0 then k1_idx :: rest_keys else rest_keys in
            let c = compare_rows tail sa.cols sa.pos sb.cols sb.pos in
            c < 0 || (c = 0 && a < b)
        else
          let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
          c < 0 || (c = 0 && a < b)
    else
      fun a b ->
        let sa = Array.unsafe_get sources a and sb = Array.unsafe_get sources b in
        if sa.pos >= sa.len then false
        else if sb.pos >= sb.len then true
        else
          let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
          c < 0 || (c = 0 && a < b)
  in
  let tree = Array.make (max 1 k) (-1) in
  (* Builds the tree: plays every match bottom-up; returns the winner of a subtree. *)
  let rec build node =
    if node >= k then node - k
    else
      let l = build (2 * node) and r = build ((2 * node) + 1) in
      if beats l r then begin
        tree.(node) <- r;
        l
      end
      else begin
        tree.(node) <- l;
        r
      end
  in
  let winner = ref (if k = 0 then -1 else if k = 1 then 0 else build 1) in
  (* After the winner advanced: replays its path to the root. *)
  let replay () =
    let w = ref !winner and node = ref ((!winner + k) / 2) in
    while !node >= 1 do
      let other = Array.unsafe_get tree !node in
      if beats other !w then begin
        Array.unsafe_set tree !node !w;
        w := other
      end;
      node := !node lsr 1
    done;
    winner := !w
  in
  (* Output: runs of consecutive rows of one chunk are appended at once. *)
  let builders = ref None in
  let rows = ref 0 in
  (* The builders' dictionaries that are a database's (must never be mutated concurrently
     when [strict] is true). On a dict mismatch, flush the batch if reasonably full, or
     switch the next batch to transient per-batch dicts so parallel merge never stalls. *)
  let persistent = ref [] in
  let use_transient = ref false in
  let builder_set (cols : Column.any array) =
    match !builders with
    | Some bs -> bs
    | None ->
        persistent := [];
        let transient = !use_transient in
        use_transient := false;
        let bs =
          Array.mapi
            (fun j (Type.Any ty) ->
              let dict = match cols.(j) with Column.Any c -> Column.dict c in
              let dict =
                match dict with
                | Some d when strict && Dict.persistent d ->
                    if transient then None
                    else begin
                      persistent := (j, d) :: !persistent;
                      Some d
                    end
                | _ -> dict
              in
              Column.Builder.Any (Column.Builder.create ~capacity:batch_size ?dict ty))
            types
        in
        builders := Some bs;
        bs
  in
  let flush () =
    match !builders with
    | Some bs when !rows > 0 ->
        emit
          {
            Batch.length = !rows;
            columns = Array.map (fun (Column.Builder.Any b) -> Column.Any (Column.Builder.finish b)) bs;
            selection = None;
          };
        builders := None;
        rows := 0
    | _ -> ()
  in
  let append (s : source) pos len =
    let mismatch =
      !builders <> None
      && List.exists
           (fun (j, d) ->
             match s.cols.(j) with
             | Column.Any c -> (
                 match Column.dict c with Some d' when d' == d -> false | _ -> true))
           !persistent
    in
    if mismatch then begin
      if !rows < 256 then use_transient := true;
      flush ()
    end;
    let bs = builder_set s.cols in
    Array.iteri
      (fun j (Column.Builder.Any b) ->
        Column.Builder.append b (Column.cast (Column.Builder.ty b) s.cols.(j)) ~pos ~len)
      bs;
    rows := !rows + len;
    if !rows >= batch_size then flush ()
  in
  if k > 0 then
    while alive sources.(!winner) do
      let w = !winner in
      let s = sources.(w) in
      (* Rows of the winner while it keeps winning, up to the end of its chunk or of the
         output batch. *)
      let start = s.pos in
      let limit = min s.len (start + (batch_size - !rows)) in
      s.pos <- start + 1;
      if k > 1 then begin
        let continue = ref true in
        while !continue && s.pos < limit do
          refresh_pos w;
          replay ();
          if !winner = w then s.pos <- s.pos + 1 else continue := false
        done
      end
      else s.pos <- limit;
      append s start (s.pos - start);
      (* If another source took over, the tree is up to date (and [s] still has a row in
         its chunk). Otherwise the winner moved past its last replay: refill, replay. *)
      if !winner = w then begin
        if s.pos >= s.len then ignore (refill_i w : bool) else refresh_pos w;
        if k > 1 then replay ()
      end
    done;
  flush ()

let merge ~batch_size ~keys types sources emit = merge_gen ~strict:false ~batch_size ~keys types sources emit

let merge_sink ~batch_size ~keys ~stream_idx (types : Type.any array) (sources : source array)
    (sink : Sink.t) : Sink.t =
  let k = Array.length sources in
  let is_int_col idx = match types.(idx) with Type.Any Type.Int -> true | _ -> false in
  let k0_idx, k1_idx, rest_keys =
    match keys with
    | k0 :: k1 :: rest when is_int_col k0 && is_int_col k1 -> (k0, k1, rest)
    | k0 :: rest when is_int_col k0 -> (k0, -1, rest)
    | _ -> (-1, -1, keys)
  in
  let k0_col = Array.make k K_other in
  let k1_col = Array.make k K_other in
  let k0_fast = Array.make k false in
  let k1_fast = Array.make k false in
  let cur_k0 = Array.make k 0 in
  let cur_k1 = Array.make k 0 in
  let refresh_pos i =
    let s = Array.unsafe_get sources i in
    let p = s.pos in
    if p < s.len then begin
      if Array.unsafe_get k0_fast i then begin
        let v =
          match Array.unsafe_get k0_col i with
          | K_i64 x -> Int64.to_int (A.unsafe_get x p)
          | K_i32 x -> Int32.to_int (A.unsafe_get x p)
          | K_other -> 0
        in
        Array.unsafe_set cur_k0 i v
      end;
      if Array.unsafe_get k1_fast i then begin
        let v =
          match Array.unsafe_get k1_col i with
          | K_i64 x -> Int64.to_int (A.unsafe_get x p)
          | K_i32 x -> Int32.to_int (A.unsafe_get x p)
          | K_other -> 0
        in
        Array.unsafe_set cur_k1 i v
      end
    end
  in
  let setup_cols i cols =
    if k0_idx >= 0 then begin
      let kc = extract_key_col cols k0_idx in
      Array.unsafe_set k0_col i kc;
      Array.unsafe_set k0_fast i (kc <> K_other)
    end;
    if k1_idx >= 0 then begin
      let kc = extract_key_col cols k1_idx in
      Array.unsafe_set k1_col i kc;
      Array.unsafe_set k1_fast i (kc <> K_other)
    end;
    refresh_pos i
  in
  let refill_i i =
    let s = Array.unsafe_get sources i in
    let ok = refill s in
    if ok then setup_cols i s.cols
    else begin
      Array.unsafe_set k0_col i K_other;
      Array.unsafe_set k1_col i K_other;
      Array.unsafe_set k0_fast i false;
      Array.unsafe_set k1_fast i false
    end;
    ok
  in
  for i = 0 to k - 1 do
    if i <> stream_idx then ignore (refill_i i : bool)
  done;
  let beats =
    if k0_idx >= 0 && k1_idx < 0 && rest_keys = [] then
      fun a b ->
        let sa = Array.unsafe_get sources a and sb = Array.unsafe_get sources b in
        if sa.pos >= sa.len then false
        else if sb.pos >= sb.len then true
        else if Array.unsafe_get k0_fast a && Array.unsafe_get k0_fast b then
          let ka = Array.unsafe_get cur_k0 a and kb = Array.unsafe_get cur_k0 b in
          ka < kb || (ka = kb && a < b)
        else
          let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
          c < 0 || (c = 0 && a < b)
    else if k0_idx >= 0 && k1_idx >= 0 && rest_keys = [] then
      fun a b ->
        let sa = Array.unsafe_get sources a and sb = Array.unsafe_get sources b in
        if sa.pos >= sa.len then false
        else if sb.pos >= sb.len then true
        else if Array.unsafe_get k0_fast a && Array.unsafe_get k0_fast b then
          let ka = Array.unsafe_get cur_k0 a and kb = Array.unsafe_get cur_k0 b in
          if ka <> kb then ka < kb
          else if Array.unsafe_get k1_fast a && Array.unsafe_get k1_fast b then
            let k1a = Array.unsafe_get cur_k1 a and k1b = Array.unsafe_get cur_k1 b in
            k1a < k1b || (k1a = k1b && a < b)
          else
            let c = compare_column sa.cols.(k1_idx) sa.pos sb.cols.(k1_idx) sb.pos in
            c < 0 || (c = 0 && a < b)
        else
          let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
          c < 0 || (c = 0 && a < b)
    else if k0_idx >= 0 then
      fun a b ->
        let sa = Array.unsafe_get sources a and sb = Array.unsafe_get sources b in
        if sa.pos >= sa.len then false
        else if sb.pos >= sb.len then true
        else if Array.unsafe_get k0_fast a && Array.unsafe_get k0_fast b then
          let ka = Array.unsafe_get cur_k0 a and kb = Array.unsafe_get cur_k0 b in
          if ka <> kb then ka < kb
          else if k1_idx >= 0 && Array.unsafe_get k1_fast a && Array.unsafe_get k1_fast b then
            let k1a = Array.unsafe_get cur_k1 a and k1b = Array.unsafe_get cur_k1 b in
            if k1a <> k1b then k1a < k1b
            else
              let c = compare_rows rest_keys sa.cols sa.pos sb.cols sb.pos in
              c < 0 || (c = 0 && a < b)
          else
            let tail = if k1_idx >= 0 then k1_idx :: rest_keys else rest_keys in
            let c = compare_rows tail sa.cols sa.pos sb.cols sb.pos in
            c < 0 || (c = 0 && a < b)
        else
          let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
          c < 0 || (c = 0 && a < b)
    else
      fun a b ->
        let sa = Array.unsafe_get sources a and sb = Array.unsafe_get sources b in
        if sa.pos >= sa.len then false
        else if sb.pos >= sb.len then true
        else
          let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
          c < 0 || (c = 0 && a < b)
  in
  let tree = Array.make (max 1 k) (-1) in
  let rec build node =
    if node >= k then node - k
    else
      let l = build (2 * node) and r = build ((2 * node) + 1) in
      if beats l r then begin
        tree.(node) <- r;
        l
      end
      else begin
        tree.(node) <- l;
        r
      end
  in
  let started = ref false in
  let winner = ref (-1) in
  let replay () =
    let w = ref !winner and node = ref ((!winner + k) / 2) in
    while !node >= 1 do
      let other = Array.unsafe_get tree !node in
      if beats other !w then begin
        Array.unsafe_set tree !node !w;
        w := other
      end;
      node := !node lsr 1
    done;
    winner := !w
  in
  let builders = ref None in
  let rows = ref 0 in
  let persistent = ref [] in
  let use_transient = ref false in
  let builder_set (cols : Column.any array) =
    match !builders with
    | Some bs -> bs
    | None ->
        persistent := [];
        let transient = !use_transient in
        use_transient := false;
        let bs =
          Array.mapi
            (fun j (Type.Any ty) ->
              let dict = match cols.(j) with Column.Any c -> Column.dict c in
              let dict =
                match dict with
                | Some d when Dict.persistent d ->
                    if transient then None
                    else begin
                      persistent := (j, d) :: !persistent;
                      Some d
                    end
                | _ -> dict
              in
              Column.Builder.Any (Column.Builder.create ~capacity:batch_size ?dict ty))
            types
        in
        builders := Some bs;
        bs
  in
  let flush () =
    match !builders with
    | Some bs when !rows > 0 ->
        sink.push
          {
            Batch.length = !rows;
            columns = Array.map (fun (Column.Builder.Any b) -> Column.Any (Column.Builder.finish b)) bs;
            selection = None;
          };
        builders := None;
        rows := 0
    | _ -> ()
  in
  let append (s : source) pos len =
    let mismatch =
      !builders <> None
      && List.exists
           (fun (j, d) ->
             match s.cols.(j) with
             | Column.Any c -> (
                 match Column.dict c with Some d' when d' == d -> false | _ -> true))
           !persistent
    in
    if mismatch then begin
      if !rows < 256 then use_transient := true;
      flush ()
    end;
    let bs = builder_set s.cols in
    Array.iteri
      (fun j (Column.Builder.Any b) ->
        Column.Builder.append b (Column.cast (Column.Builder.ty b) s.cols.(j)) ~pos ~len)
      bs;
    rows := !rows + len;
    if !rows >= batch_size then flush ()
  in
  let stream_src = Array.unsafe_get sources stream_idx in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    if b.length > 0 then begin
      stream_src.cols <- b.columns;
      stream_src.pos <- 0;
      stream_src.len <- b.length;
      setup_cols stream_idx b.columns;
      if not !started then begin
        started := true;
        winner := if k = 1 then 0 else build 1
      end
      else if k > 1 then replay ();
      while alive stream_src do
        let w = !winner in
        let sw = Array.unsafe_get sources w in
        let start = sw.pos in
        let limit = min sw.len (start + (batch_size - !rows)) in
        sw.pos <- start + 1;
        if k > 1 then begin
          let continue = ref true in
          while !continue && sw.pos < limit do
            refresh_pos w;
            replay ();
            if !winner = w then sw.pos <- sw.pos + 1 else continue := false
          done
        end
        else sw.pos <- limit;
        append sw start (sw.pos - start);
        if !winner = w then begin
          if w = stream_idx then begin
            if sw.pos < sw.len then begin
              refresh_pos w;
              if k > 1 then replay ()
            end
          end
          else begin
            if sw.pos >= sw.len then ignore (refill_i w : bool) else refresh_pos w;
            if k > 1 then replay ()
          end
        end
      done;
      stream_src.cols <- [||]
    end
  in
  let finish () =
    if k > 0 then begin
      if not !started then winner := if k = 1 then 0 else build 1
      else if k > 1 then replay ();
      while alive (Array.unsafe_get sources !winner) do
        let w = !winner in
        let sw = Array.unsafe_get sources w in
        let start = sw.pos in
        let limit = min sw.len (start + (batch_size - !rows)) in
        sw.pos <- start + 1;
        if k > 1 then begin
          let continue = ref true in
          while !continue && sw.pos < limit do
            refresh_pos w;
            replay ();
            if !winner = w then sw.pos <- sw.pos + 1 else continue := false
          done
        end
        else sw.pos <- limit;
        append sw start (sw.pos - start);
        if !winner = w then begin
          if sw.pos >= sw.len then ignore (refill_i w : bool) else refresh_pos w;
          if k > 1 then replay ()
        end
      done
    end;
    flush ();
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
  read : int -> Column.any array;  (** Chunk [c] (several domains may read at once). *)
  read_keys : int -> Column.any array;
      (** Chunk [c] with at least its key columns (the others may be anything). *)
}

(* The non-empty chunks of [lengths], numbered anew. *)
let non_empty lengths read read_keys =
  let ids = Array.of_list (List.filter (fun c -> lengths.(c) > 0) (List.init (Array.length lengths) Fun.id)) in
  { lengths = Array.map (fun c -> lengths.(c)) ids; read = (fun c -> read ids.(c)); read_keys = (fun c -> read_keys ids.(c)) }

let run_chunks r = Array.length r.lengths

let run_of_chunks (cs : Column.any array array) =
  non_empty (Array.map Store.columns_length cs) (fun c -> cs.(c)) (fun c -> cs.(c))

let run_of_store ~keys st =
  let width = Array.length (Store.types st) in
  non_empty (Store.chunk_lengths st) (Store.read st) (fun c ->
      let cols = Store.read_columns st c keys in
      (* Only the key positions are compared. *)
      let a = Array.make width cols.(0) in
      List.iteri (fun k p -> a.(p) <- cols.(k)) keys;
      a)

(* The first row's key columns of [cols], as 1-row copies (the chunk can go); the other
   positions hold one of them (never compared). *)
let first_row keys (cols : Column.any array) =
  let copy p = match cols.(p) with Column.Any c -> Column.Any (Column.gather c [| 0 |]) in
  let a = Array.make (Array.length cols) (copy (List.hd keys)) in
  List.iter (fun p -> a.(p) <- copy p) keys;
  a

let parallel_merge ?scratch ~batch_size ~keys ~range_rows (types : Type.any array) (runs : run array)
    (emit : Batch.t -> unit) =
  let nr = Array.length runs in
  let starts =
    Array.map
      (fun r ->
        let s = Array.make (Array.length r.lengths + 1) 0 in
        Array.iteri (fun c l -> s.(c + 1) <- s.(c) + l) r.lengths;
        s)
      runs
  in
  (* The first row of every chunk, decoded on the domain pool. *)
  let index =
    Array.of_list (List.concat (List.init nr (fun r -> List.init (Array.length runs.(r).lengths) (fun c -> (r, c)))))
  in
  let firsts = Array.map (fun r -> Array.make (Array.length r.lengths) [||]) runs in
  Engine_pool.Pool.iter ~n:(Array.length index) (fun k ->
      let r, c = index.(k) in
      firsts.(r).(c) <- first_row keys (runs.(r).read_keys c));
  let samples = Array.copy index in
  Array.stable_sort (fun (r, c) (r', c') -> compare_rows keys firsts.(r).(c) 0 firsts.(r').(c') 0) samples;
  (* Splitters: a new range at the first sample after [range_rows] rows (distinct keys). *)
  let splitters = ref [] and acc = ref 0 in
  Array.iter
    (fun (r, c) ->
      let f = firsts.(r).(c) in
      if !acc >= range_rows then begin
        match !splitters with
        | s :: _ when compare_rows keys s 0 f 0 = 0 -> ()
        | _ ->
            splitters := f :: !splitters;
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
      let s = splitters.(p) in
      for r = 0 to nr - 1 do
        (* The last chunk whose first row is below [s], then its first row not below. *)
        let lo = ref (-1) and hi = ref (Array.length runs.(r).lengths - 1) in
        while !lo < !hi do
          let mid = (!lo + !hi + 1) / 2 in
          if compare_rows keys firsts.(r).(mid) 0 s 0 < 0 then lo := mid else hi := mid - 1
        done;
        let c = !lo in
        bounds.(p + 1).(r) <-
          (if c < 0 then 0
           else begin
             let cols = runs.(r).read_keys c in
             let a = ref 0 and b = ref runs.(r).lengths.(c) in
             while !a < !b do
               let mid = (!a + !b) / 2 in
               if compare_rows keys cols mid s 0 < 0 then a := mid + 1 else b := mid
             done;
             starts.(r).(c) + !a
           end)
      done);
  (* Rows [a, b) of run [r], chunk by chunk. *)
  let source r a b =
    let st = starts.(r) in
    let pos = ref a in
    {
      next =
        (fun () ->
          if !pos >= b then None
          else begin
            let lo = ref 0 and hi = ref (Array.length st - 2) in
            while !lo < !hi do
              let mid = (!lo + !hi + 1) / 2 in
              if st.(mid) <= !pos then lo := mid else hi := mid - 1
            done;
            let c = !lo in
            let cols = runs.(r).read c in
            let off = !pos - st.(c) in
            let len = min (b - !pos) (st.(c + 1) - !pos) in
            pos := !pos + len;
            if off = 0 && len = runs.(r).lengths.(c) then Some cols
            else Some (Array.map (fun (Column.Any col) -> Column.Any (Column.sub col ~pos:off ~len)) cols)
          end);
      cols = [||];
      pos = 0;
      len = 0;
    }
  in
  (* A range's output waits in memory until pushed (counted in the budget: [forced.(p)]
     until then). *)
  let force n = Option.iter (fun s -> Scratch.force ~site:"merge range output" s n) scratch in
  let release n = Option.iter (fun s -> Scratch.release s n) scratch in
  let forced = Array.make ranges 0 and emitted = ref 0 in
  let release_unemitted () =
    for p = !emitted to ranges - 1 do
      release forced.(p);
      forced.(p) <- 0
    done
  in
  match
    Engine_pool.Pool.map_ordered ~n:ranges ~window:(Engine_pool.Pool.domains () + 1)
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
        Fun.protect ~finally:(fun () -> release bytes) (fun () -> List.iter emit batches))
  with
  | () -> ()
  | exception e ->
      let bt = Printexc.get_raw_backtrace () in
      release_unemitted ();
      Printexc.raise_with_backtrace e bt
