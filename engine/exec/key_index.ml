module A = Bigarray.Array1
module B = Engine_buffer

type t = {
  keys : B.int64s;  (** Sorted. *)
  rows : B.int32s;  (** [rows.{p}]: the row holding [keys.{p}]. *)
  min : int;
  max : int;
  shift : int;
  dir : B.int32s;
      (** [dir.{b}]: first position whose bucket is [>= b]; [buckets + 1]. *)
  size : int;
}

let bit_width x =
  let rec go x n = if x = 0 then n else go (x lsr 1) (n + 1) in
  go x 0

let length t = t.size
let bytes t = (8 * A.dim t.keys) + (4 * A.dim t.rows) + (4 * A.dim t.dir)
let bytes_per_row = 16
let max_rows = Int32.to_int Int32.max_int
let empty_i32 = B.create B.int32 0

let free t =
  ignore (B.try_destroy t.keys : bool);
  ignore (B.try_destroy t.rows : bool);
  ignore (B.try_destroy t.dir : bool)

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
      (Printf.sprintf
         "Key_index.build_chunks: %d rows exceed 32-bit index limit (%d)"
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
    let n = Column.length col in
    let base_row = row_starts.(c) and dpos = out_starts.(c) in
    let stats = Array.make 6 0 in
    (match Column.data col with
    | Column.Ints x ->
        Engine_kernels.Active.key_index_fill_i64 ~src:x
          ~valid:(Column.validity col) ~n ~base_row ~dst_keys:keys
          ~dst_rows:rows ~dpos ~out_stats:stats
    | Column.Ints32 x ->
        Engine_kernels.Active.key_index_fill_i32 ~src:x
          ~valid:(Column.validity col) ~n ~base_row ~dst_keys:keys
          ~dst_rows:rows ~dpos ~out_stats:stats);
    c_min.(c) <- stats.(0);
    c_max.(c) <- stats.(1);
    c_first.(c) <- stats.(2);
    c_last.(c) <- stats.(3);
    c_sorted.(c) <- stats.(4) <> 0
  in
  if parallel && nchunks >= 2 && size >= 65_536 then
    Engine_pool.Pool.iter ~n:nchunks fill_chunk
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
  let raw_size = size in
  let was_sorted = !sorted in
  if not was_sorted then begin
    (* Radix sort of (key - min) with the rows. *)
    let base = !mn in
    let base64 = Int64.of_int base in
    Engine_kernels.Active.add_const_i64 keys ~pos:0 ~len:size
      ~delta:(Int64.neg base64);
    let bits = Permutation.bit_width (Int64.sub (Int64.of_int !mx) base64) in
    let tk = B.create B.int64 size and ti = B.create B.int32 size in
    Engine_kernels.Active.radix_sort keys rows tk ti ~len:size ~bits;
    ignore (B.try_destroy tk : bool);
    ignore (B.try_destroy ti : bool);
    Engine_kernels.Active.add_const_i64 keys ~pos:0 ~len:size ~delta:base64
  end;
  (* Duplicates: an error, or the first row of each key is kept (the sort is stable). *)
  let size =
    let w =
      Engine_kernels.Active.key_index_dedup_i64 ~keys ~rows ~len:size ~unique
    in
    if w < 0 then invalid_arg "Key_index.build: duplicate key";
    w
  in
  (* When input was already sorted with no nulls and no duplicates removed,
     rows[p] == p for every position: release [rows] immediately so probes
     skip the third DRAM stream and avoid 25% index memory overhead. *)
  let rows =
    if was_sorted && raw_size = row_starts.(nchunks) && size = raw_size then begin
      ignore (B.try_destroy rows : bool);
      empty_i32
    end
    else rows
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
        if b0 <= b1 then
          Engine_kernels.Active.key_index_build_dir ~keys ~size ~min:mn ~shift
            ~dir ~b0 ~b1)
  end
  else
    Engine_kernels.Active.key_index_build_dir ~keys ~size ~min:mn ~shift ~dir
      ~b0:0 ~b1:buckets;
  { keys; rows; min = mn; max = mx; shift; dir; size }

let find t key =
  if t.size = 0 || key < t.min || key > t.max then -1
  else
    let b = (key - t.min) lsr t.shift in
    let lo = Int32.to_int (A.unsafe_get t.dir b)
    and hi = Int32.to_int (A.unsafe_get t.dir (b + 1)) in
    let identity = A.dim t.rows = 0 in
    if hi - lo <= 8 then begin
      let r = ref (-1) and p = ref lo in
      while !p < hi do
        let k = Int64.to_int (A.unsafe_get t.keys !p) in
        if k = key then begin
          r := if identity then !p else Int32.to_int (A.unsafe_get t.rows !p);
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
        if Int64.to_int (A.unsafe_get t.keys mid) <= key then lo := mid
        else hi := mid
      done;
      if Int64.to_int (A.unsafe_get t.keys !lo) = key then
        if identity then !lo else Int32.to_int (A.unsafe_get t.rows !lo)
      else -1
    end

let find_batch t probes ~pos ~len ~out ~dst =
  Engine_kernels.Active.key_index_probe ~keys:t.keys ~rows:t.rows ~dir:t.dir
    ~min:t.min ~max:t.max ~shift:t.shift ~size:t.size ~probes ~pos ~len ~out
    ~dst

let build ?unique c = build_chunks ?unique [| c |]
