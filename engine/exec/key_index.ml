module A = Bigarray.Array1
module B = Engine_buffer

type t = {
  keys : B.int64s;  (** Sorted. *)
  rows : B.int32s;  (** [rows.{p}]: the row holding [keys.{p}]. *)
  min : int;
  max : int;
  shift : int;
  dir : B.int32s;  (** [dir.{b}]: first position whose bucket is [>= b]; [buckets + 1]. *)
  size : int;
}

let bit_width x =
  let rec go x n = if x = 0 then n else go (x lsr 1) (n + 1) in
  go x 0

let length t = t.size

let bytes t = (8 * A.dim t.keys) + (4 * A.dim t.rows) + (4 * A.dim t.dir)

let bytes_per_row = 16
let max_rows = Int32.to_int Int32.max_int

let build_chunks ?(unique = true) (chunks : int Column.t array) =
  let nchunks = Array.length chunks in
  let parallel = Engine_pool.Pool.parallel () in
  let out_starts = Array.make (nchunks + 1) 0 in
  let row_starts = Array.make (nchunks + 1) 0 in
  let c_counts = Array.make nchunks 0 in
  for c = 0 to nchunks - 1 do
    let col = chunks.(c) in
    let n = Column.length col in
    row_starts.(c + 1) <- row_starts.(c) + n;
    let cnt =
      match Column.validity col with
      | None -> n
      | Some v -> n - Engine_kernels.Active.count_zero_bytes v ~pos:0 ~len:n
    in
    c_counts.(c) <- cnt;
    out_starts.(c + 1) <- out_starts.(c) + cnt
  done;
  if row_starts.(nchunks) > max_rows then
    invalid_arg
      (Printf.sprintf "Key_index.build_chunks: %d rows exceed 32-bit index limit (%d)"
         row_starts.(nchunks) max_rows);
  let size = out_starts.(nchunks) in
  let keys = B.create B.int64 size and rows = B.create B.int32 size in
  let c_min = Array.make nchunks max_int in
  let c_max = Array.make nchunks min_int in
  let c_first = Array.make nchunks 0 in
  let c_last = Array.make nchunks 0 in
  let c_sorted = Array.make nchunks true in
  let fill_chunk c =
    let col = chunks.(c) in
    let x = Column.to_int64s col in
    let n = Column.length col in
    let base = row_starts.(c) in
    let dst = ref out_starts.(c) in
    let mn = ref max_int and mx = ref min_int and sorted = ref true in
    let prev = ref min_int and first = ref 0 and have = ref false in
    (match Column.validity col with
    | None ->
        if n > 0 then begin
          let v0 = Int64.to_int (A.unsafe_get x 0) in
          first := v0;
          mn := v0;
          mx := v0;
          prev := v0;
          have := true;
          A.unsafe_set keys !dst (Int64.of_int v0);
          A.unsafe_set rows !dst (Int32.of_int base);
          let d0 = !dst in
          for i = 1 to n - 1 do
            let v = Int64.to_int (A.unsafe_get x i) in
            if v < !prev then sorted := false;
            if v < !mn then mn := v;
            if v > !mx then mx := v;
            prev := v;
            A.unsafe_set keys (d0 + i) (Int64.of_int v);
            A.unsafe_set rows (d0 + i) (Int32.of_int (base + i))
          done
        end
    | Some v_buf ->
        for i = 0 to n - 1 do
          if A.unsafe_get v_buf i <> 0 then begin
            let v = Int64.to_int (A.unsafe_get x i) in
            if not !have then begin
              first := v;
              have := true
            end
            else if v < !prev then sorted := false;
            if v < !mn then mn := v;
            if v > !mx then mx := v;
            prev := v;
            A.unsafe_set keys !dst (Int64.of_int v);
            A.unsafe_set rows !dst (Int32.of_int (base + i));
            incr dst
          end
        done);
    c_min.(c) <- !mn;
    c_max.(c) <- !mx;
    c_first.(c) <- !first;
    c_last.(c) <- !prev;
    c_sorted.(c) <- !sorted
  in
  if parallel && nchunks >= 2 && size >= 65_536 then Engine_pool.Pool.iter ~n:nchunks fill_chunk
  else
    for c = 0 to nchunks - 1 do
      fill_chunk c
    done;
  let mn = ref max_int and mx = ref min_int and sorted = ref true in
  let have_prev = ref false and prev_last = ref min_int in
  for c = 0 to nchunks - 1 do
    if c_counts.(c) > 0 then begin
      if c_min.(c) < !mn then mn := c_min.(c);
      if c_max.(c) > !mx then mx := c_max.(c);
      if not c_sorted.(c) then sorted := false;
      if !have_prev && c_first.(c) < !prev_last then sorted := false;
      prev_last := c_last.(c);
      have_prev := true
    end
  done;
  if not !sorted then begin
    (* Radix sort of (key - min) with the rows. *)
    let base = !mn in
    let base64 = Int64.of_int base in
    for p = 0 to size - 1 do
      A.unsafe_set keys p (Int64.sub (A.unsafe_get keys p) base64)
    done;
    let bits = Permutation.bit_width (Int64.sub (Int64.of_int !mx) base64) in
    Engine_kernels.Active.radix_sort keys rows (B.create B.int64 size) (B.create B.int32 size)
      ~len:size ~bits;
    for p = 0 to size - 1 do
      A.unsafe_set keys p (Int64.add (A.unsafe_get keys p) base64)
    done
  end;
  (* Duplicates: an error, or the first row of each key is kept (the sort is stable). *)
  let size =
    let w = ref (min size 1) in
    for p = 1 to size - 1 do
      if Int64.equal (A.unsafe_get keys p) (A.unsafe_get keys (!w - 1)) then begin
        if unique then invalid_arg "Key_index.build: duplicate key"
      end
      else begin
        if !w <> p then begin
          A.unsafe_set keys !w (A.unsafe_get keys p);
          A.unsafe_set rows !w (A.unsafe_get rows p)
        end;
        incr w
      end
    done;
    !w
  in
  (* About one bucket per key: a direct array when keys are dense. *)
  let mn = !mn and mx = !mx in
  let range = if size = 0 then 0 else mx - mn in
  let log_buckets = bit_width (max 1 size) in
  let shift = max 0 (bit_width range - log_buckets) in
  let buckets = if size = 0 then 0 else (range lsr shift) + 1 in
  let dir = B.create B.int32 (buckets + 1) in
  if parallel && buckets >= 65_536 then begin
    let parts = Engine_pool.Pool.domains () in
    let per = (buckets + 1 + parts - 1) / parts in
    Engine_pool.Pool.iter ~n:parts (fun t ->
        let b0 = t * per in
        let b1 = min buckets (b0 + per - 1) in
        if b0 <= b1 then begin
          (* Binary search for the first key with bucket >= b0. *)
          let lo = ref 0 and hi = ref size in
          while !lo < !hi do
            let mid = (!lo + !hi) lsr 1 in
            if (Int64.to_int (A.unsafe_get keys mid) - mn) lsr shift < b0 then lo := mid + 1
            else hi := mid
          done;
          let p = ref !lo in
          for b = b0 to b1 do
            while !p < size && (Int64.to_int (A.unsafe_get keys !p) - mn) lsr shift < b do
              incr p
            done;
            A.unsafe_set dir b (Int32.of_int !p)
          done
        end)
  end
  else begin
    let p = ref 0 in
    for b = 0 to buckets do
      while !p < size && (Int64.to_int (A.unsafe_get keys !p) - mn) lsr shift < b do
        incr p
      done;
      A.unsafe_set dir b (Int32.of_int !p)
    done
  end;
  { keys; rows; min = mn; max = mx; shift; dir; size }

let find t key =
  if t.size = 0 || key < t.min || key > t.max then -1
  else
    let b = (key - t.min) lsr t.shift in
    let lo = Int32.to_int (A.unsafe_get t.dir b)
    and hi = Int32.to_int (A.unsafe_get t.dir (b + 1)) in
    if hi - lo <= 8 then begin
      let r = ref (-1) and p = ref lo in
      while !p < hi do
        let k = Int64.to_int (A.unsafe_get t.keys !p) in
        if k = key then begin
          r := Int32.to_int (A.unsafe_get t.rows !p);
          p := hi
        end
        else if k > key then p := hi
        else incr p
      done;
      !r
    end
    else begin
      let lo = ref lo and hi = ref hi in
      while !hi - !lo > 1 do
        let mid = (!lo + !hi) / 2 in
        if Int64.to_int (A.unsafe_get t.keys mid) <= key then lo := mid else hi := mid
      done;
      if Int64.to_int (A.unsafe_get t.keys !lo) = key then Int32.to_int (A.unsafe_get t.rows !lo)
      else -1
    end

let find_batch t probes ~pos ~len ~out ~dst =
  Engine_kernels.Active.key_index_probe ~keys:t.keys ~rows:t.rows ~dir:t.dir ~min:t.min
    ~max:t.max ~shift:t.shift ~size:t.size ~probes ~pos ~len ~out ~dst

let build ?unique c = build_chunks ?unique [| c |]
