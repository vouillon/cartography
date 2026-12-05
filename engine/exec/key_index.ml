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

let build_chunks ?(unique = true) (chunks : int Column.t array) =
  (* Non-null keys with their rows (numbered across the chunks), sorted by key. *)
  let count = ref 0 in
  Array.iter
    (fun c ->
      match Column.validity c with
      | None -> count := !count + Column.length c
      | Some _ ->
          for i = 0 to Column.length c - 1 do
            if not (Column.is_null c i) then incr count
          done)
    chunks;
  let size = !count in
  let keys = B.create B.int64 size and rows = B.create B.int32 size in
  let k = ref 0 and sorted = ref true and mn = ref max_int and mx = ref min_int in
  let base = ref 0 in
  Array.iter
    (fun c ->
      let x = match Column.data c with Column.Ints x -> x in
      let n = Column.length c in
      for i = 0 to n - 1 do
        if not (Column.is_null c i) then begin
          let v = Int64.to_int (A.unsafe_get x i) in
          if !k > 0 && v < Int64.to_int (A.unsafe_get keys (!k - 1)) then sorted := false;
          if v < !mn then mn := v;
          if v > !mx then mx := v;
          A.unsafe_set keys !k (Int64.of_int v);
          A.unsafe_set rows !k (Int32.of_int (!base + i));
          incr k
        end
      done;
      base := !base + n)
    chunks;
  if not !sorted then begin
    (* Radix sort of (key - min) with the rows. *)
    let base = !mn in
    for p = 0 to size - 1 do
      A.unsafe_set keys p (Int64.sub (A.unsafe_get keys p) (Int64.of_int base))
    done;
    let bits = Permutation.bit_width (Int64.sub (Int64.of_int !mx) (Int64.of_int base)) in
    Engine_kernels.Active.radix_sort keys rows (B.create B.int64 size) (B.create B.int32 size)
      ~len:size ~bits;
    for p = 0 to size - 1 do
      A.unsafe_set keys p (Int64.add (A.unsafe_get keys p) (Int64.of_int base))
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
        A.unsafe_set keys !w (A.unsafe_get keys p);
        A.unsafe_set rows !w (A.unsafe_get rows p);
        incr w
      end
    done;
    !w
  in
  (* About one bucket per key: a direct array when keys are dense. *)
  let range = if size = 0 then 0 else !mx - !mn in
  let log_buckets = bit_width (max 1 size) in
  let shift = max 0 (bit_width range - log_buckets) in
  let buckets = if size = 0 then 0 else (range lsr shift) + 1 in
  let dir = B.create B.int32 (buckets + 1) in
  let p = ref 0 in
  for b = 0 to buckets do
    while !p < size && (Int64.to_int (A.unsafe_get keys !p) - !mn) lsr shift < b do
      incr p
    done;
    A.unsafe_set dir b (Int32.of_int !p)
  done;
  { keys; rows; min = !mn; max = !mx; shift; dir; size }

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
