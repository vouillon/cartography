module A = Bigarray.Array1

(* The buffer types must be written out: with an inferred, polymorphic
   Bigarray kind, ocamlopt cannot inline the element accesses and calls a
   boxing C primitive per element. *)

let sum_int32 (b : Engine_buffer.int32s) ~pos ~len =
  Engine_buffer.check_range b ~pos ~len;
  let acc = ref 0 in
  for i = pos to pos + len - 1 do
    acc := !acc + Int32.to_int (A.unsafe_get b i)
  done;
  !acc

let delta_decode_int64 (b : Engine_buffer.int64s) ~pos ~len =
  Engine_buffer.check_range b ~pos ~len;
  for i = pos + 1 to pos + len - 1 do
    A.unsafe_set b i (Int64.add (A.unsafe_get b (i - 1)) (A.unsafe_get b i))
  done

(* LSD radix sort on 11-bit digits. One pass over the keys counts the digits of every
   position; a position where every key has the same digit is skipped (keys within a
   small range need few passes). *)
let digit_bits = 11
let buckets = 1 lsl digit_bits

let radix_sort (keys : Engine_buffer.int64s) (idx : Engine_buffer.int32s)
    (tmp_keys : Engine_buffer.int64s) (tmp_idx : Engine_buffer.int32s) ~len
    ~bits =
  if bits < 0 || bits > 64 then invalid_arg "radix_sort: bits";
  Engine_buffer.check_range keys ~pos:0 ~len;
  Engine_buffer.check_range idx ~pos:0 ~len;
  Engine_buffer.check_range tmp_keys ~pos:0 ~len;
  Engine_buffer.check_range tmp_idx ~pos:0 ~len;
  if len > 1 && bits > 0 then begin
    let passes = (bits + digit_bits - 1) / digit_bits in
    let counts = Array.make (passes * buckets) 0 in
    for i = 0 to len - 1 do
      let k = A.unsafe_get keys i in
      for p = 0 to passes - 1 do
        let d =
          Int64.to_int (Int64.shift_right_logical k (p * digit_bits))
          land (buckets - 1)
        in
        let c = (p * buckets) + d in
        Array.unsafe_set counts c (Array.unsafe_get counts c + 1)
      done
    done;
    let in_tmp = ref false in
    let first = A.unsafe_get keys 0 in
    for p = 0 to passes - 1 do
      let base = p * buckets and shift = p * digit_bits in
      let d0 =
        Int64.to_int (Int64.shift_right_logical first shift) land (buckets - 1)
      in
      if counts.(base + d0) <> len then begin
        let sum = ref 0 in
        for d = 0 to buckets - 1 do
          let c = counts.(base + d) in
          counts.(base + d) <- !sum;
          sum := !sum + c
        done;
        let sk, si, dk, di =
          if !in_tmp then (tmp_keys, tmp_idx, keys, idx)
          else (keys, idx, tmp_keys, tmp_idx)
        in
        for i = 0 to len - 1 do
          let k = A.unsafe_get sk i in
          let c =
            base
            + Int64.to_int (Int64.shift_right_logical k shift)
              land (buckets - 1)
          in
          let pos = Array.unsafe_get counts c in
          Array.unsafe_set counts c (pos + 1);
          A.unsafe_set dk pos k;
          A.unsafe_set di pos (A.unsafe_get si i)
        done;
        in_tmp := not !in_tmp
      end
    done;
    if !in_tmp then begin
      A.blit (A.sub tmp_keys 0 len) (A.sub keys 0 len);
      A.blit (A.sub tmp_idx 0 len) (A.sub idx 0 len)
    end
  end

let packed_words ~len ~width = ((len * width) + 63) / 64

let mask width =
  if width >= 64 then -1L else Int64.pred (Int64.shift_left 1L width)

let min_max_int64 (x : Engine_buffer.int64s) ~pos ~len =
  Engine_buffer.check_range x ~pos ~len;
  if len = 0 then invalid_arg "min_max_int64: empty range";
  let mn = ref (A.unsafe_get x pos) and mx = ref (A.unsafe_get x pos) in
  for i = pos + 1 to pos + len - 1 do
    let v = A.unsafe_get x i in
    if Int64.compare v !mn < 0 then mn := v;
    if Int64.compare v !mx > 0 then mx := v
  done;
  (!mn, !mx)

let min_max_int32 (x : Engine_buffer.int32s) ~pos ~len =
  Engine_buffer.check_range x ~pos ~len;
  if len = 0 then invalid_arg "min_max_int32: empty range";
  let mn = ref (A.unsafe_get x pos) and mx = ref (A.unsafe_get x pos) in
  for i = pos + 1 to pos + len - 1 do
    let v = A.unsafe_get x i in
    if Int32.compare v !mn < 0 then mn := v;
    if Int32.compare v !mx > 0 then mx := v
  done;
  (!mn, !mx)

let delta_min_max_int64 (x : Engine_buffer.int64s) ~pos ~len =
  Engine_buffer.check_range x ~pos ~len;
  if len < 2 then invalid_arg "delta_min_max_int64: fewer than 2 elements";
  let d0 = Int64.sub (A.unsafe_get x (pos + 1)) (A.unsafe_get x pos) in
  let mn = ref d0 and mx = ref d0 in
  for i = pos + 1 to pos + len - 2 do
    let d = Int64.sub (A.unsafe_get x (i + 1)) (A.unsafe_get x i) in
    if Int64.compare d !mn < 0 then mn := d;
    if Int64.compare d !mx > 0 then mx := d
  done;
  (!mn, !mx)

let put (words : Engine_buffer.int64s) dst width k v =
  let bit = k * width in
  let w = dst + (bit lsr 6) and shift = bit land 63 in
  A.unsafe_set words w
    (Int64.logor (A.unsafe_get words w) (Int64.shift_left v shift));
  if shift + width > 64 then
    A.unsafe_set words (w + 1)
      (Int64.logor
         (A.unsafe_get words (w + 1))
         (Int64.shift_right_logical v (64 - shift)))

let zero (words : Engine_buffer.int64s) ~dst ~n =
  for i = dst to dst + n - 1 do
    A.unsafe_set words i 0L
  done

let pack_int64 (x : Engine_buffer.int64s) ~pos ~len ~base ~width
    (words : Engine_buffer.int64s) ~dst =
  if width < 0 || width > 64 then invalid_arg "pack_int64: width";
  Engine_buffer.check_range x ~pos ~len;
  let n = packed_words ~len ~width in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  zero words ~dst ~n;
  if width > 0 then begin
    let m = mask width in
    for k = 0 to len - 1 do
      put words dst width k
        (Int64.logand (Int64.sub (A.unsafe_get x (pos + k)) base) m)
    done
  end

let pack_deltas_int64 (x : Engine_buffer.int64s) ~pos ~len ~base ~width
    (words : Engine_buffer.int64s) ~dst =
  if width < 0 || width > 64 then invalid_arg "pack_deltas_int64: width";
  Engine_buffer.check_range x ~pos ~len;
  let count = max 0 (len - 1) in
  let n = packed_words ~len:count ~width in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  zero words ~dst ~n;
  if width > 0 then begin
    let m = mask width in
    for k = 0 to count - 1 do
      let d =
        Int64.sub (A.unsafe_get x (pos + k + 1)) (A.unsafe_get x (pos + k))
      in
      put words dst width k (Int64.logand (Int64.sub d base) m)
    done
  end

let unpack_int64 (words : Engine_buffer.int64s) ~pos ~width ~base
    (out : Engine_buffer.int64s) ~dst ~len =
  if width < 0 || width > 64 then invalid_arg "unpack_int64: width";
  Engine_buffer.check_range words ~pos ~len:(packed_words ~len ~width);
  Engine_buffer.check_range out ~pos:dst ~len;
  if width = 0 then
    for k = 0 to len - 1 do
      A.unsafe_set out (dst + k) base
    done
  else if width = 64 then
    for k = 0 to len - 1 do
      A.unsafe_set out (dst + k) (Int64.add base (A.unsafe_get words (pos + k)))
    done
  else begin
    let m = mask width in
    for k = 0 to len - 1 do
      let bit = k * width in
      let w = pos + (bit lsr 6) and shift = bit land 63 in
      let lo = Int64.shift_right_logical (A.unsafe_get words w) shift in
      let v =
        if shift + width > 64 then
          Int64.logor lo
            (Int64.shift_left (A.unsafe_get words (w + 1)) (64 - shift))
        else lo
      in
      A.unsafe_set out (dst + k) (Int64.add base (Int64.logand v m))
    done
  end

let pack_bits (bytes : Engine_buffer.uint8s) ~pos ~len
    (words : Engine_buffer.int64s) ~dst =
  Engine_buffer.check_range bytes ~pos ~len;
  let n = packed_words ~len ~width:1 in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  zero words ~dst ~n;
  for k = 0 to len - 1 do
    if A.unsafe_get bytes (pos + k) <> 0 then begin
      let w = dst + (k lsr 6) in
      A.unsafe_set words w
        (Int64.logor (A.unsafe_get words w) (Int64.shift_left 1L (k land 63)))
    end
  done

let unpack_bits (words : Engine_buffer.int64s) ~pos
    (bytes : Engine_buffer.uint8s) ~dst ~len =
  Engine_buffer.check_range words ~pos ~len:(packed_words ~len ~width:1);
  Engine_buffer.check_range bytes ~pos:dst ~len;
  for k = 0 to len - 1 do
    let w = A.unsafe_get words (pos + (k lsr 6)) in
    A.unsafe_set bytes (dst + k)
      (Int64.to_int (Int64.logand (Int64.shift_right_logical w (k land 63)) 1L))
  done

let count_zero_bytes (bytes : Engine_buffer.uint8s) ~pos ~len =
  Engine_buffer.check_range bytes ~pos ~len;
  let n = ref 0 in
  for k = pos to pos + len - 1 do
    if A.unsafe_get bytes k = 0 then incr n
  done;
  !n

let checksum_int64 (words : Engine_buffer.int64s) ~pos ~len =
  Engine_buffer.check_range words ~pos ~len;
  let prime = 0x100000001b3 in
  let h = ref 0x4bf29ce484222325 in
  for i = pos to pos + len - 1 do
    let w = A.unsafe_get words i in
    h := !h lxor (Int64.to_int w land 0xffff_ffff) * prime;
    h := !h lxor Int64.to_int (Int64.shift_right_logical w 32) * prime
  done;
  !h land max_int

let key_index_probe ~(keys : Engine_buffer.int64s)
    ~(rows : Engine_buffer.int32s) ~(dir : Engine_buffer.int32s) ~min ~max
    ~shift ~size ~(probes : Engine_buffer.int64s) ~pos ~len
    ~(out : Engine_buffer.int32s) ~dst =
  if size < 0 || shift < 0 || shift >= 64 then
    invalid_arg "key_index_probe: args";
  Engine_buffer.check_range keys ~pos:0 ~len:size;
  let identity = A.dim rows = 0 in
  if not identity then Engine_buffer.check_range rows ~pos:0 ~len:size;
  if size > 0 then begin
    let buckets = ((max - min) lsr shift) + 1 in
    Engine_buffer.check_range dir ~pos:0 ~len:(buckets + 1)
  end;
  Engine_buffer.check_range probes ~pos ~len;
  Engine_buffer.check_range out ~pos:dst ~len;
  if size = 0 then
    for i = 0 to len - 1 do
      A.unsafe_set out (dst + i) (-1l)
    done
  else
    for i = 0 to len - 1 do
      let key = Int64.to_int (A.unsafe_get probes (pos + i)) in
      let res =
        if key < min || key > max then -1l
        else
          let b = (key - min) lsr shift in
          let lo = Int32.to_int (A.unsafe_get dir b)
          and hi = Int32.to_int (A.unsafe_get dir (b + 1)) in
          if hi - lo <= 8 then begin
            let r = ref (-1l) and p = ref lo in
            while !p < hi do
              let k = Int64.to_int (A.unsafe_get keys !p) in
              if k = key then begin
                r := if identity then Int32.of_int !p else A.unsafe_get rows !p;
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
              if Int64.to_int (A.unsafe_get keys mid) <= key then lo := mid
              else hi := mid
            done;
            if Int64.to_int (A.unsafe_get keys !lo) = key then
              if identity then Int32.of_int !lo else A.unsafe_get rows !lo
            else -1l
          end
      in
      A.unsafe_set out (dst + i) res
    done

let unpack_int32 (words : Engine_buffer.int64s) ~pos ~width ~base
    (out : Engine_buffer.int32s) ~dst ~len =
  if width < 0 || width > 64 then invalid_arg "unpack_int32: width";
  let n = packed_words ~len ~width in
  Engine_buffer.check_range words ~pos ~len:n;
  Engine_buffer.check_range out ~pos:dst ~len;
  if width = 0 then begin
    let b32 = Int64.to_int32 base in
    for k = 0 to len - 1 do
      A.unsafe_set out (dst + k) b32
    done
  end
  else begin
    let m = mask width in
    for k = 0 to len - 1 do
      let bit = k * width in
      let w = pos + (bit lsr 6) and shift = bit land 63 in
      let lo = Int64.shift_right_logical (A.unsafe_get words w) shift in
      let raw =
        if shift + width <= 64 then lo
        else
          Int64.logor lo
            (Int64.shift_left (A.unsafe_get words (w + 1)) (64 - shift))
      in
      A.unsafe_set out (dst + k)
        (Int64.to_int32 (Int64.add base (Int64.logand raw m)))
    done
  end

let delta_decode_int32 (b : Engine_buffer.int32s) ~pos ~len =
  Engine_buffer.check_range b ~pos ~len;
  for i = pos + 1 to pos + len - 1 do
    A.unsafe_set b i (Int32.add (A.unsafe_get b (i - 1)) (A.unsafe_get b i))
  done

let delta_min_max_int32 (x : Engine_buffer.int32s) ~pos ~len =
  Engine_buffer.check_range x ~pos ~len;
  if len < 2 then invalid_arg "delta_min_max_int32: fewer than 2 elements";
  let d0 =
    Int64.sub
      (Int64.of_int32 (A.unsafe_get x (pos + 1)))
      (Int64.of_int32 (A.unsafe_get x pos))
  in
  let mn = ref d0 and mx = ref d0 in
  for i = pos + 1 to pos + len - 2 do
    let d =
      Int64.sub
        (Int64.of_int32 (A.unsafe_get x (i + 1)))
        (Int64.of_int32 (A.unsafe_get x i))
    in
    if Int64.compare d !mn < 0 then mn := d;
    if Int64.compare d !mx > 0 then mx := d
  done;
  (!mn, !mx)

let pack_int32 (x : Engine_buffer.int32s) ~pos ~len ~base ~width
    (words : Engine_buffer.int64s) ~dst =
  if width < 0 || width > 64 then invalid_arg "pack_int32: width";
  Engine_buffer.check_range x ~pos ~len;
  let n = packed_words ~len ~width in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  for i = 0 to n - 1 do
    A.unsafe_set words (dst + i) 0L
  done;
  if width > 0 then begin
    let m = mask width in
    for k = 0 to len - 1 do
      let v =
        Int64.logand
          (Int64.sub (Int64.of_int32 (A.unsafe_get x (pos + k))) base)
          m
      in
      let bit = k * width in
      let w = dst + (bit lsr 6) and shift = bit land 63 in
      A.unsafe_set words w
        (Int64.logor (A.unsafe_get words w) (Int64.shift_left v shift));
      if shift + width > 64 then
        A.unsafe_set words (w + 1)
          (Int64.logor
             (A.unsafe_get words (w + 1))
             (Int64.shift_right_logical v (64 - shift)))
    done
  end

let pack_deltas_int32 (x : Engine_buffer.int32s) ~pos ~len ~base ~width
    (words : Engine_buffer.int64s) ~dst =
  if width < 0 || width > 64 then invalid_arg "pack_deltas_int32: width";
  Engine_buffer.check_range x ~pos ~len;
  let count = max 0 (len - 1) in
  let n = packed_words ~len:count ~width in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  for i = 0 to n - 1 do
    A.unsafe_set words (dst + i) 0L
  done;
  if width > 0 then begin
    let m = mask width in
    for k = 0 to count - 1 do
      let d =
        Int64.sub
          (Int64.of_int32 (A.unsafe_get x (pos + k + 1)))
          (Int64.of_int32 (A.unsafe_get x (pos + k)))
      in
      let v = Int64.logand (Int64.sub d base) m in
      let bit = k * width in
      let w = dst + (bit lsr 6) and shift = bit land 63 in
      A.unsafe_set words w
        (Int64.logor (A.unsafe_get words w) (Int64.shift_left v shift));
      if shift + width > 64 then
        A.unsafe_set words (w + 1)
          (Int64.logor
             (A.unsafe_get words (w + 1))
             (Int64.shift_right_logical v (64 - shift)))
    done
  end

let count_runs_bounded_int64 (x : Engine_buffer.int64s) ~pos ~len ~limit =
  Engine_buffer.check_range x ~pos ~len;
  if len = 0 then 0
  else
    let r = ref 1 and prev = ref (A.unsafe_get x pos) in
    let i = ref (pos + 1) and stop = pos + len in
    while !i < stop && !r <= limit do
      let v = A.unsafe_get x !i in
      if not (Int64.equal v !prev) then begin
        incr r;
        prev := v
      end;
      incr i
    done;
    !r

let count_runs_bounded_int32 (x : Engine_buffer.int32s) ~pos ~len ~limit =
  Engine_buffer.check_range x ~pos ~len;
  if len = 0 then 0
  else
    let r = ref 1 and prev = ref (A.unsafe_get x pos) in
    let i = ref (pos + 1) and stop = pos + len in
    while !i < stop && !r <= limit do
      let v = A.unsafe_get x !i in
      if not (Int32.equal v !prev) then begin
        incr r;
        prev := v
      end;
      incr i
    done;
    !r

let unpack_delta_int32_checked (words : Engine_buffer.int64s) ~pos ~width ~base
    ~acc (out : Engine_buffer.int32s) ~dst ~len =
  if width < 0 || width > 64 then
    invalid_arg "unpack_delta_int32_checked: width";
  let n = packed_words ~len ~width in
  Engine_buffer.check_range words ~pos ~len:n;
  Engine_buffer.check_range out ~pos:dst ~len;
  let mn = Int64.of_int32 Int32.min_int and mx = Int64.of_int32 Int32.max_int in
  let acc = ref (Int64.of_int acc) in
  let m = mask width in
  let ok = ref true and k = ref 0 in
  while !ok && !k < len do
    let d =
      if width = 0 then base
      else
        let bit = !k * width in
        let w = pos + (bit lsr 6) and shift = bit land 63 in
        let lo = Int64.shift_right_logical (A.unsafe_get words w) shift in
        let raw =
          if shift + width <= 64 then lo
          else
            Int64.logor lo
              (Int64.shift_left (A.unsafe_get words (w + 1)) (64 - shift))
        in
        Int64.add base (Int64.logand raw m)
    in
    let next = Int64.add !acc d in
    if Int64.compare next mn < 0 || Int64.compare next mx > 0 then ok := false
    else begin
      acc := next;
      A.unsafe_set out (dst + !k) (Int64.to_int32 next);
      incr k
    end
  done;
  !ok

let lengths_to_offsets_int64 (src : Engine_buffer.int64s) ~pos
    (offsets : Engine_buffer.int64s) ~len ~max_elements =
  Engine_buffer.check_range src ~pos ~len;
  Engine_buffer.check_range offsets ~pos:0 ~len:(len + 1);
  A.unsafe_set offsets 0 0L;
  let acc = ref 0L and res = ref (-1) and i = ref 0 in
  while !res = -1 && !i < len do
    let l = A.unsafe_get src (pos + !i) in
    if Int64.compare l 0L < 0 || Int64.compare l max_elements > 0 then res := !i
    else begin
      let next = Int64.add !acc l in
      if Int64.compare next max_elements > 0 then res := -2
      else begin
        acc := next;
        A.unsafe_set offsets (!i + 1) next;
        incr i
      end
    end
  done;
  !res

let try_narrow_i64_to_i32 (src : Engine_buffer.int64s) ~pos
    (dst : Engine_buffer.int32s) ~dst:dpos ~len =
  Engine_buffer.check_range src ~pos ~len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  let mn = Int64.of_int32 Int32.min_int and mx = Int64.of_int32 Int32.max_int in
  let rec go i =
    if i = len then true
    else
      let v = A.unsafe_get src (pos + i) in
      if Int64.compare v mn < 0 || Int64.compare v mx > 0 then false
      else begin
        A.unsafe_set dst (dpos + i) (Int64.to_int32 v);
        go (i + 1)
      end
  in
  go 0

let dict_build_index
    ~(data : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t)
    ~(ends : Engine_buffer.int64s) ~n ~(slots : Engine_buffer.int32s) =
  let slen = A.dim slots in
  if n < 0 || slen <= 0 || slen land (slen - 1) <> 0 || slen <= n then
    invalid_arg "dict_build_index: invalid args";
  A.fill slots (-1l);
  let mask = slen - 1 in
  let start i = if i = 0 then 0 else Int64.to_int (A.unsafe_get ends (i - 1)) in
  let stop i = Int64.to_int (A.unsafe_get ends i) in
  let rec eq_bytes oa ob len k =
    k = len
    || Char.equal (A.unsafe_get data (oa + k)) (A.unsafe_get data (ob + k))
       && eq_bytes oa ob len (k + 1)
  in
  let dup = ref (-1) in
  let code = ref 0 in
  while !dup < 0 && !code < n do
    let c = !code in
    let o = start c in
    let len = stop c - o in
    let h = ref 0x4bf29ce484222325 in
    for k = 0 to len - 1 do
      h := !h lxor Char.code (A.unsafe_get data (o + k)) * 0x100000001b3
    done;
    let rec go i =
      let s = A.unsafe_get slots i in
      if Int32.equal s (-1l) then A.unsafe_set slots i (Int32.of_int c)
      else
        let sc = Int32.to_int s in
        let so = start sc in
        if stop sc - so = len && eq_bytes so o len 0 then dup := c
        else go ((i + 1) land mask)
    in
    go (!h land max_int land mask);
    incr code
  done;
  !dup

let check_sorted_int64 (x : Engine_buffer.int64s) ~pos ~len ~strict =
  Engine_buffer.check_range x ~pos ~len;
  let rec go i =
    if i >= len then 0
    else
      let c =
        Int64.compare (A.unsafe_get x (pos + i - 1)) (A.unsafe_get x (pos + i))
      in
      if c > 0 then i else if strict && c = 0 then -i else go (i + 1)
  in
  if len <= 1 then 0 else go 1

let check_sorted_int32 (x : Engine_buffer.int32s) ~pos ~len ~strict =
  Engine_buffer.check_range x ~pos ~len;
  let rec go i =
    if i >= len then 0
    else
      let c =
        Int32.compare (A.unsafe_get x (pos + i - 1)) (A.unsafe_get x (pos + i))
      in
      if c > 0 then i else if strict && c = 0 then -i else go (i + 1)
  in
  if len <= 1 then 0 else go 1

let check_sorted_int64_int64 (x0 : Engine_buffer.int64s)
    (x1 : Engine_buffer.int64s) ~pos ~len ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range x1 ~pos ~len;
  let rec go i =
    if i >= len then 0
    else
      let c0 =
        Int64.compare
          (A.unsafe_get x0 (pos + i - 1))
          (A.unsafe_get x0 (pos + i))
      in
      if c0 > 0 then i
      else if c0 = 0 then
        let c1 =
          Int64.compare
            (A.unsafe_get x1 (pos + i - 1))
            (A.unsafe_get x1 (pos + i))
        in
        if c1 > 0 then i else if strict && c1 = 0 then -i else go (i + 1)
      else go (i + 1)
  in
  if len <= 1 then 0 else go 1

let check_sorted_int64_int32 (x0 : Engine_buffer.int64s)
    (x1 : Engine_buffer.int32s) ~pos ~len ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range x1 ~pos ~len;
  let rec go i =
    if i >= len then 0
    else
      let c0 =
        Int64.compare
          (A.unsafe_get x0 (pos + i - 1))
          (A.unsafe_get x0 (pos + i))
      in
      if c0 > 0 then i
      else if c0 = 0 then
        let c1 =
          Int32.compare
            (A.unsafe_get x1 (pos + i - 1))
            (A.unsafe_get x1 (pos + i))
        in
        if c1 > 0 then i else if strict && c1 = 0 then -i else go (i + 1)
      else go (i + 1)
  in
  if len <= 1 then 0 else go 1

let check_sorted_int32_int32 (x0 : Engine_buffer.int32s)
    (x1 : Engine_buffer.int32s) ~pos ~len ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range x1 ~pos ~len;
  let rec go i =
    if i >= len then 0
    else
      let c0 =
        Int32.compare
          (A.unsafe_get x0 (pos + i - 1))
          (A.unsafe_get x0 (pos + i))
      in
      if c0 > 0 then i
      else if c0 = 0 then
        let c1 =
          Int32.compare
            (A.unsafe_get x1 (pos + i - 1))
            (A.unsafe_get x1 (pos + i))
        in
        if c1 > 0 then i else if strict && c1 = 0 then -i else go (i + 1)
      else go (i + 1)
  in
  if len <= 1 then 0 else go 1

let pbf_packed_count s ~pos ~len =
  if pos < 0 || len < 0 || pos > String.length s - len then
    invalid_arg "pbf_packed_count: range out of string";
  let n = ref 0 in
  for i = pos to pos + len - 1 do
    if Char.code (String.unsafe_get s i) < 0x80 then incr n
  done;
  !n

(* Reference PBF decode kernels return -1 so [Osm_pbf.Kernels] executes its pure-OCaml
   implementation (which is itself the reference oracle). *)
let pbf_delta_zigzag _s ~pos:_ ~len:_ _dst ~dst_pos:_ = -1

let pbf_delta_coords _s ~pos:_ ~len:_ _dst ~dst_pos:_ ~offset:_ ~granularity:_ =
  -1

let pbf_string_ids _s ~pos:_ ~len:_ _dst ~dst_pos:_ ~strings:_ = -1

let pbf_dense_tags _s ~pos:_ ~len:_ ~nodes:_ ~offsets:_ ~offsets_pos:_ ~keys:_
    ~values:_ ~tags_pos:_ ~strings:_ =
  -1

let pbf_scan_way_group _s ~pos:_ ~len:_ ~way_buf:_ ~way_off:_ ~stats:_ = -1

let pbf_fill_ways _s ~way_buf:_ ~n_ways:_ ~nstrings:_ ~ids:_ ~ref_offsets:_
    ~refs:_ ~tag_offsets:_ ~tag_keys:_ ~tag_vals:_ ~totals:_ =
  -1

let runs_of_int64 (x : Engine_buffer.int64s) ~pos ~len
    ~(values : Engine_buffer.int64s) ~(lengths : Engine_buffer.int64s) ~r =
  Engine_buffer.check_range x ~pos ~len;
  Engine_buffer.check_range values ~pos:0 ~len:r;
  Engine_buffer.check_range lengths ~pos:0 ~len:r;
  if len > 0 then begin
    let k = ref 0 in
    let cur = ref (A.unsafe_get x pos) and rlen = ref 1 in
    for i = pos + 1 to pos + len - 1 do
      let v = A.unsafe_get x i in
      if Int64.equal v !cur then incr rlen
      else begin
        A.unsafe_set values !k !cur;
        A.unsafe_set lengths !k (Int64.of_int !rlen);
        incr k;
        cur := v;
        rlen := 1
      end
    done;
    A.unsafe_set values !k !cur;
    A.unsafe_set lengths !k (Int64.of_int !rlen)
  end

let runs_of_int32 (x : Engine_buffer.int32s) ~pos ~len
    ~(values : Engine_buffer.int64s) ~(lengths : Engine_buffer.int64s) ~r =
  Engine_buffer.check_range x ~pos ~len;
  Engine_buffer.check_range values ~pos:0 ~len:r;
  Engine_buffer.check_range lengths ~pos:0 ~len:r;
  if len > 0 then begin
    let k = ref 0 in
    let cur = ref (A.unsafe_get x pos) and rlen = ref 1 in
    for i = pos + 1 to pos + len - 1 do
      let v = A.unsafe_get x i in
      if Int32.equal v !cur then incr rlen
      else begin
        A.unsafe_set values !k (Int64.of_int32 !cur);
        A.unsafe_set lengths !k (Int64.of_int !rlen);
        incr k;
        cur := v;
        rlen := 1
      end
    done;
    A.unsafe_set values !k (Int64.of_int32 !cur);
    A.unsafe_set lengths !k (Int64.of_int !rlen)
  end

let check_len rows len =
  if len < 0 || len > Array.length rows then invalid_arg "gather kernel: len"

let check_chunk_lens ids offsets len =
  if len < 0 || len > Array.length ids || len > Array.length offsets then
    invalid_arg "gather_chunks kernel: len"

let gather_i64 ~(src : Engine_buffer.int64s) ~rows ~(dst : Engine_buffer.int64s)
    ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  if not missing then
    for k = 0 to len - 1 do
      A.unsafe_set dst (dpos + k) (A.unsafe_get src (Array.unsafe_get rows k))
    done
  else
    for k = 0 to len - 1 do
      let i = Array.unsafe_get rows k in
      A.unsafe_set dst (dpos + k) (if i >= 0 then A.unsafe_get src i else 0L)
    done

let gather_f64 ~(src : Engine_buffer.float64s) ~rows
    ~(dst : Engine_buffer.float64s) ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  if not missing then
    for k = 0 to len - 1 do
      A.unsafe_set dst (dpos + k) (A.unsafe_get src (Array.unsafe_get rows k))
    done
  else
    for k = 0 to len - 1 do
      let i = Array.unsafe_get rows k in
      A.unsafe_set dst (dpos + k) (if i >= 0 then A.unsafe_get src i else 0.)
    done

let gather_i32 ~(src : Engine_buffer.int32s) ~rows ~(dst : Engine_buffer.int32s)
    ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  if not missing then
    for k = 0 to len - 1 do
      A.unsafe_set dst (dpos + k) (A.unsafe_get src (Array.unsafe_get rows k))
    done
  else
    for k = 0 to len - 1 do
      let i = Array.unsafe_get rows k in
      A.unsafe_set dst (dpos + k) (if i >= 0 then A.unsafe_get src i else 0l)
    done

let gather_i32_to_i64 ~(src : Engine_buffer.int32s) ~rows
    ~(dst : Engine_buffer.int64s) ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  if not missing then
    for k = 0 to len - 1 do
      A.unsafe_set dst (dpos + k)
        (Int64.of_int32 (A.unsafe_get src (Array.unsafe_get rows k)))
    done
  else
    for k = 0 to len - 1 do
      let i = Array.unsafe_get rows k in
      A.unsafe_set dst (dpos + k)
        (if i >= 0 then Int64.of_int32 (A.unsafe_get src i) else 0L)
    done

let gather_bool ~(src : Engine_buffer.uint8s) ~rows
    ~(dst : Engine_buffer.uint8s) ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  if not missing then
    for k = 0 to len - 1 do
      A.unsafe_set dst (dpos + k)
        (if A.unsafe_get src (Array.unsafe_get rows k) <> 0 then 1 else 0)
    done
  else
    for k = 0 to len - 1 do
      let i = Array.unsafe_get rows k in
      A.unsafe_set dst (dpos + k)
        (if i >= 0 && A.unsafe_get src i <> 0 then 1 else 0)
    done

let gather_validity ~(src : Engine_buffer.uint8s) ~rows
    ~(dst : Engine_buffer.uint8s) ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  let has_null = ref false in
  if not missing then
    for k = 0 to len - 1 do
      let ok = A.unsafe_get src (Array.unsafe_get rows k) in
      A.unsafe_set dst (dpos + k) ok;
      if ok = 0 then has_null := true
    done
  else
    for k = 0 to len - 1 do
      let i = Array.unsafe_get rows k in
      let ok = if i >= 0 then A.unsafe_get src i else 0 in
      A.unsafe_set dst (dpos + k) ok;
      if ok = 0 then has_null := true
    done;
  !has_null

let validity_from_rows ~rows ~(dst : Engine_buffer.uint8s) ~dpos ~len =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  let has_null = ref false in
  for k = 0 to len - 1 do
    if Array.unsafe_get rows k < 0 then begin
      has_null := true;
      A.unsafe_set dst (dpos + k) 0
    end
    else A.unsafe_set dst (dpos + k) 1
  done;
  !has_null

let gather_list_offsets ~(src_offs : Engine_buffer.int64s) ~rows
    ~(dst_offs : Engine_buffer.int64s) ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst_offs ~pos:dpos ~len:(len + 1);
  let total = ref (Int64.to_int (A.unsafe_get dst_offs dpos)) in
  if not missing then
    for k = 0 to len - 1 do
      let i = Array.unsafe_get rows k in
      total :=
        !total
        + Int64.to_int (A.unsafe_get src_offs (i + 1))
        - Int64.to_int (A.unsafe_get src_offs i);
      A.unsafe_set dst_offs (dpos + 1 + k) (Int64.of_int !total)
    done
  else
    for k = 0 to len - 1 do
      let i = Array.unsafe_get rows k in
      if i >= 0 then
        total :=
          !total
          + Int64.to_int (A.unsafe_get src_offs (i + 1))
          - Int64.to_int (A.unsafe_get src_offs i);
      A.unsafe_set dst_offs (dpos + 1 + k) (Int64.of_int !total)
    done;
  !total

let gather_list_i64 ~(src_offs : Engine_buffer.int64s)
    ~(src_vals : Engine_buffer.int64s) ~rows ~(dst : Engine_buffer.int64s) ~dpos
    ~len ~missing =
  check_len rows len;
  let pos = ref dpos in
  for k = 0 to len - 1 do
    let i = Array.unsafe_get rows k in
    if (not missing) || i >= 0 then begin
      let lo = Int64.to_int (A.unsafe_get src_offs i) in
      let hi = Int64.to_int (A.unsafe_get src_offs (i + 1)) in
      let m = hi - lo in
      if m > 0 then begin
        let p = !pos in
        for e = 0 to m - 1 do
          A.unsafe_set dst (p + e) (A.unsafe_get src_vals (lo + e))
        done;
        pos := p + m
      end
    end
  done

let gather_list_f64 ~(src_offs : Engine_buffer.int64s)
    ~(src_vals : Engine_buffer.float64s) ~rows ~(dst : Engine_buffer.float64s)
    ~dpos ~len ~missing =
  check_len rows len;
  let pos = ref dpos in
  for k = 0 to len - 1 do
    let i = Array.unsafe_get rows k in
    if (not missing) || i >= 0 then begin
      let lo = Int64.to_int (A.unsafe_get src_offs i) in
      let hi = Int64.to_int (A.unsafe_get src_offs (i + 1)) in
      let m = hi - lo in
      if m > 0 then begin
        let p = !pos in
        for e = 0 to m - 1 do
          A.unsafe_set dst (p + e) (A.unsafe_get src_vals (lo + e))
        done;
        pos := p + m
      end
    end
  done

let gather_list_i32 ~(src_offs : Engine_buffer.int64s)
    ~(src_vals : Engine_buffer.int32s) ~rows ~(dst : Engine_buffer.int32s) ~dpos
    ~len ~missing =
  check_len rows len;
  let pos = ref dpos in
  for k = 0 to len - 1 do
    let i = Array.unsafe_get rows k in
    if (not missing) || i >= 0 then begin
      let lo = Int64.to_int (A.unsafe_get src_offs i) in
      let hi = Int64.to_int (A.unsafe_get src_offs (i + 1)) in
      let m = hi - lo in
      if m > 0 then begin
        let p = !pos in
        for e = 0 to m - 1 do
          A.unsafe_set dst (p + e) (A.unsafe_get src_vals (lo + e))
        done;
        pos := p + m
      end
    end
  done

let gather_list_i32_to_i64 ~(src_offs : Engine_buffer.int64s)
    ~(src_vals : Engine_buffer.int32s) ~rows ~(dst : Engine_buffer.int64s) ~dpos
    ~len ~missing =
  check_len rows len;
  let pos = ref dpos in
  for k = 0 to len - 1 do
    let i = Array.unsafe_get rows k in
    if (not missing) || i >= 0 then begin
      let lo = Int64.to_int (A.unsafe_get src_offs i) in
      let hi = Int64.to_int (A.unsafe_get src_offs (i + 1)) in
      let m = hi - lo in
      if m > 0 then begin
        let p = !pos in
        for e = 0 to m - 1 do
          A.unsafe_set dst (p + e)
            (Int64.of_int32 (A.unsafe_get src_vals (lo + e)))
        done;
        pos := p + m
      end
    end
  done

let gather_list_bool ~(src_offs : Engine_buffer.int64s)
    ~(src_vals : Engine_buffer.uint8s) ~rows ~(dst : Engine_buffer.uint8s) ~dpos
    ~len ~missing =
  check_len rows len;
  let pos = ref dpos in
  for k = 0 to len - 1 do
    let i = Array.unsafe_get rows k in
    if (not missing) || i >= 0 then begin
      let lo = Int64.to_int (A.unsafe_get src_offs i) in
      let hi = Int64.to_int (A.unsafe_get src_offs (i + 1)) in
      let m = hi - lo in
      if m > 0 then begin
        let p = !pos in
        for e = 0 to m - 1 do
          A.unsafe_set dst (p + e)
            (if A.unsafe_get src_vals (lo + e) <> 0 then 1 else 0)
        done;
        pos := p + m
      end
    end
  done

let gather_chunks_i64 ~(chunks : Engine_buffer.int64s Chunk_ptrs.t) ~ids
    ~offsets ~(dst : Engine_buffer.int64s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let src = chunks.bufs in
  if not nulls then
    for k = 0 to len - 1 do
      let s = Array.unsafe_get src (Array.unsafe_get ids k) in
      A.unsafe_set dst k (A.unsafe_get s (Array.unsafe_get offsets k))
    done
  else
    for k = 0 to len - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then
        A.unsafe_set dst k
          (A.unsafe_get (Array.unsafe_get src c) (Array.unsafe_get offsets k))
      else A.unsafe_set dst k 0L
    done

let gather_chunks_f64 ~(chunks : Engine_buffer.float64s Chunk_ptrs.t) ~ids
    ~offsets ~(dst : Engine_buffer.float64s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let src = chunks.bufs in
  if not nulls then
    for k = 0 to len - 1 do
      let s = Array.unsafe_get src (Array.unsafe_get ids k) in
      A.unsafe_set dst k (A.unsafe_get s (Array.unsafe_get offsets k))
    done
  else
    for k = 0 to len - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then
        A.unsafe_set dst k
          (A.unsafe_get (Array.unsafe_get src c) (Array.unsafe_get offsets k))
      else A.unsafe_set dst k 0.
    done

let gather_chunks_i32 ~(chunks : Engine_buffer.int32s Chunk_ptrs.t) ~ids
    ~offsets ~(dst : Engine_buffer.int32s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let src = chunks.bufs in
  if not nulls then
    for k = 0 to len - 1 do
      let s = Array.unsafe_get src (Array.unsafe_get ids k) in
      A.unsafe_set dst k (A.unsafe_get s (Array.unsafe_get offsets k))
    done
  else
    for k = 0 to len - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then
        A.unsafe_set dst k
          (A.unsafe_get (Array.unsafe_get src c) (Array.unsafe_get offsets k))
      else A.unsafe_set dst k 0l
    done

let gather_chunks_bool ~(chunks : Engine_buffer.uint8s Chunk_ptrs.t) ~ids
    ~offsets ~(dst : Engine_buffer.uint8s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let src = chunks.bufs in
  if not nulls then
    for k = 0 to len - 1 do
      let s = Array.unsafe_get src (Array.unsafe_get ids k) in
      A.unsafe_set dst k
        (if A.unsafe_get s (Array.unsafe_get offsets k) <> 0 then 1 else 0)
    done
  else
    for k = 0 to len - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then
        A.unsafe_set dst k
          (if
             A.unsafe_get (Array.unsafe_get src c) (Array.unsafe_get offsets k)
             <> 0
           then 1
           else 0)
      else A.unsafe_set dst k 0
    done

let gather_chunks_int_mixed ~(chunks : Chunk_ptrs.mixed_int) ~ids ~offsets
    ~(dst : Engine_buffer.int64s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let src = chunks.bufs in
  if not nulls then
    for k = 0 to len - 1 do
      let o = Array.unsafe_get offsets k in
      let v =
        match Array.unsafe_get src (Array.unsafe_get ids k) with
        | B64 b -> A.unsafe_get b o
        | B32 b -> Int64.of_int32 (A.unsafe_get b o)
      in
      A.unsafe_set dst k v
    done
  else
    for k = 0 to len - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then begin
        let o = Array.unsafe_get offsets k in
        let v =
          match Array.unsafe_get src c with
          | B64 b -> A.unsafe_get b o
          | B32 b -> Int64.of_int32 (A.unsafe_get b o)
        in
        A.unsafe_set dst k v
      end
      else A.unsafe_set dst k 0L
    done

let gather_chunks_validity ~(chunks : Engine_buffer.uint8s option Chunk_ptrs.t)
    ~ids ~offsets ~(dst : Engine_buffer.uint8s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let validities = chunks.bufs in
  let has_null = ref false in
  for k = 0 to len - 1 do
    let c = Array.unsafe_get ids k in
    let ok =
      if nulls && c < 0 then 0
      else
        match Array.unsafe_get validities c with
        | None -> 1
        | Some cv -> A.unsafe_get cv (Array.unsafe_get offsets k)
    in
    if ok = 0 then has_null := true;
    A.unsafe_set dst k ok
  done;
  !has_null

let build_list_offsets_chunks ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~(dst_offs : Engine_buffer.int64s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst_offs ~pos:0 ~len:(len + 1);
  let offs = chunk_offs.bufs and vals = validities.bufs in
  A.unsafe_set dst_offs 0 0L;
  let total = ref 0 in
  if no_validity && not nulls then
    for k = 0 to len - 1 do
      let co = Array.unsafe_get offs (Array.unsafe_get ids k) in
      let row = Array.unsafe_get offsets k in
      total :=
        !total
        + Int64.to_int (A.unsafe_get co (row + 1))
        - Int64.to_int (A.unsafe_get co row);
      A.unsafe_set dst_offs (k + 1) (Int64.of_int !total)
    done
  else
    for k = 0 to len - 1 do
      let c = Array.unsafe_get ids k in
      if (not nulls) || c >= 0 then begin
        let row = Array.unsafe_get offsets k in
        let is_valid =
          if no_validity then true
          else
            match Array.unsafe_get vals c with
            | None -> true
            | Some v -> A.unsafe_get v row <> 0
        in
        if is_valid then begin
          let co = Array.unsafe_get offs c in
          total :=
            !total
            + Int64.to_int (A.unsafe_get co (row + 1))
            - Int64.to_int (A.unsafe_get co row)
        end
      end;
      A.unsafe_set dst_offs (k + 1) (Int64.of_int !total)
    done;
  !total

let gather_list_chunks_i32 ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Engine_buffer.int32s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~(dst : Engine_buffer.int32s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  let offs = chunk_offs.bufs
  and bufs = chunk_vals.bufs
  and vals = validities.bufs in
  let pos = ref 0 in
  for k = 0 to len - 1 do
    let c = Array.unsafe_get ids k in
    if (not nulls) || c >= 0 then begin
      let row = Array.unsafe_get offsets k in
      let is_valid =
        if no_validity then true
        else
          match Array.unsafe_get vals c with
          | None -> true
          | Some v -> A.unsafe_get v row <> 0
      in
      if is_valid then begin
        let co = Array.unsafe_get offs c in
        let lo = Int64.to_int (A.unsafe_get co row) in
        let hi = Int64.to_int (A.unsafe_get co (row + 1)) in
        let m = hi - lo in
        if m > 0 then begin
          let src = Array.unsafe_get bufs c and p = !pos in
          for e = 0 to m - 1 do
            A.unsafe_set dst (p + e) (A.unsafe_get src (lo + e))
          done;
          pos := p + m
        end
      end
    end
  done

let gather_list_chunks_i64 ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Engine_buffer.int64s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~(dst : Engine_buffer.int64s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  let offs = chunk_offs.bufs
  and bufs = chunk_vals.bufs
  and vals = validities.bufs in
  let pos = ref 0 in
  for k = 0 to len - 1 do
    let c = Array.unsafe_get ids k in
    if (not nulls) || c >= 0 then begin
      let row = Array.unsafe_get offsets k in
      let is_valid =
        if no_validity then true
        else
          match Array.unsafe_get vals c with
          | None -> true
          | Some v -> A.unsafe_get v row <> 0
      in
      if is_valid then begin
        let co = Array.unsafe_get offs c in
        let lo = Int64.to_int (A.unsafe_get co row) in
        let hi = Int64.to_int (A.unsafe_get co (row + 1)) in
        let m = hi - lo in
        if m > 0 then begin
          let src = Array.unsafe_get bufs c and p = !pos in
          for e = 0 to m - 1 do
            A.unsafe_set dst (p + e) (A.unsafe_get src (lo + e))
          done;
          pos := p + m
        end
      end
    end
  done

let gather_list_chunks_f64 ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Engine_buffer.float64s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~(dst : Engine_buffer.float64s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  let offs = chunk_offs.bufs
  and bufs = chunk_vals.bufs
  and vals = validities.bufs in
  let pos = ref 0 in
  for k = 0 to len - 1 do
    let c = Array.unsafe_get ids k in
    if (not nulls) || c >= 0 then begin
      let row = Array.unsafe_get offsets k in
      let is_valid =
        if no_validity then true
        else
          match Array.unsafe_get vals c with
          | None -> true
          | Some v -> A.unsafe_get v row <> 0
      in
      if is_valid then begin
        let co = Array.unsafe_get offs c in
        let lo = Int64.to_int (A.unsafe_get co row) in
        let hi = Int64.to_int (A.unsafe_get co (row + 1)) in
        let m = hi - lo in
        if m > 0 then begin
          let src = Array.unsafe_get bufs c and p = !pos in
          for e = 0 to m - 1 do
            A.unsafe_set dst (p + e) (A.unsafe_get src (lo + e))
          done;
          pos := p + m
        end
      end
    end
  done

let gather_list_chunks_int_mixed
    ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Chunk_ptrs.mixed_int)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~(dst : Engine_buffer.int64s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  let offs = chunk_offs.bufs
  and bufs = chunk_vals.bufs
  and vals = validities.bufs in
  let pos = ref 0 in
  for k = 0 to len - 1 do
    let c = Array.unsafe_get ids k in
    if (not nulls) || c >= 0 then begin
      let row = Array.unsafe_get offsets k in
      let is_valid =
        if no_validity then true
        else
          match Array.unsafe_get vals c with
          | None -> true
          | Some v -> A.unsafe_get v row <> 0
      in
      if is_valid then begin
        let co = Array.unsafe_get offs c in
        let lo = Int64.to_int (A.unsafe_get co row) in
        let hi = Int64.to_int (A.unsafe_get co (row + 1)) in
        let m = hi - lo in
        if m > 0 then begin
          let p = !pos in
          (match Array.unsafe_get bufs c with
          | B64 b ->
              for e = 0 to m - 1 do
                A.unsafe_set dst (p + e) (A.unsafe_get b (lo + e))
              done
          | B32 b ->
              for e = 0 to m - 1 do
                A.unsafe_set dst (p + e)
                  (Int64.of_int32 (A.unsafe_get b (lo + e)))
              done);
          pos := p + m
        end
      end
    end
  done

let gather_list_chunks_bool ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Engine_buffer.uint8s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~(dst : Engine_buffer.uint8s) ~len ~nulls =
  check_chunk_lens ids offsets len;
  let offs = chunk_offs.bufs
  and bufs = chunk_vals.bufs
  and vals = validities.bufs in
  let pos = ref 0 in
  for k = 0 to len - 1 do
    let c = Array.unsafe_get ids k in
    if (not nulls) || c >= 0 then begin
      let row = Array.unsafe_get offsets k in
      let is_valid =
        if no_validity then true
        else
          match Array.unsafe_get vals c with
          | None -> true
          | Some v -> A.unsafe_get v row <> 0
      in
      if is_valid then begin
        let co = Array.unsafe_get offs c in
        let lo = Int64.to_int (A.unsafe_get co row) in
        let hi = Int64.to_int (A.unsafe_get co (row + 1)) in
        let m = hi - lo in
        if m > 0 then begin
          let src = Array.unsafe_get bufs c and p = !pos in
          for e = 0 to m - 1 do
            A.unsafe_set dst (p + e)
              (if A.unsafe_get src (lo + e) <> 0 then 1 else 0)
          done;
          pos := p + m
        end
      end
    end
  done

let bit_width64 (v : int64) =
  if Int64.equal v 0L then 0
  else
    let x = ref v and n = ref 1 in
    if not (Int64.equal (Int64.shift_right_logical !x 32) 0L) then (
      n := !n + 32;
      x := Int64.shift_right_logical !x 32);
    if not (Int64.equal (Int64.shift_right_logical !x 16) 0L) then (
      n := !n + 16;
      x := Int64.shift_right_logical !x 16);
    if not (Int64.equal (Int64.shift_right_logical !x 8) 0L) then (
      n := !n + 8;
      x := Int64.shift_right_logical !x 8);
    if not (Int64.equal (Int64.shift_right_logical !x 4) 0L) then (
      n := !n + 4;
      x := Int64.shift_right_logical !x 4);
    if not (Int64.equal (Int64.shift_right_logical !x 2) 0L) then (
      n := !n + 2;
      x := Int64.shift_right_logical !x 2);
    if not (Int64.equal (Int64.shift_right_logical !x 1) 0L) then n := !n + 1;
    !n

let page_plan_int64 (x : Engine_buffer.int64s) ~pos ~len ~runs_allowed
    ~(frame_bases : Engine_buffer.int64s) ~(frame_widths : Engine_buffer.uint8s)
    ~(delta_bases : Engine_buffer.int64s) ~(delta_widths : Engine_buffer.uint8s)
    ~(stats : Engine_buffer.int64s) =
  Engine_buffer.check_range x ~pos ~len;
  let nb_f = (len + 127) / 128 in
  let nb_d = if len > 1 then (len - 1 + 127) / 128 else 0 in
  Engine_buffer.check_range frame_bases ~pos:0 ~len:nb_f;
  Engine_buffer.check_range frame_widths ~pos:0 ~len:nb_f;
  Engine_buffer.check_range delta_bases ~pos:0 ~len:nb_d;
  Engine_buffer.check_range delta_widths ~pos:0 ~len:nb_d;
  Engine_buffer.check_range stats ~pos:0 ~len:5;
  if len = 0 then begin
    A.unsafe_set stats 0 1L;
    A.unsafe_set stats 1 0L;
    A.unsafe_set stats 2 0L;
    A.unsafe_set stats 3 0L;
    A.unsafe_set stats 4 0L
  end
  else begin
    let frame_cost = ref 1 in
    let delta_cost = ref (if len > 1 then 2 else 0) in
    let omin = ref (A.unsafe_get x pos) and omax = ref (A.unsafe_get x pos) in
    for b = 0 to nb_f - 1 do
      let p = pos + (b * 128) in
      let m = min 128 (pos + len - p) in
      let mn, mx = min_max_int64 x ~pos:p ~len:m in
      if Int64.compare mn !omin < 0 then omin := mn;
      if Int64.compare mx !omax > 0 then omax := mx;
      let w = bit_width64 (Int64.sub mx mn) in
      A.unsafe_set frame_bases b mn;
      A.unsafe_set frame_widths b w;
      frame_cost := !frame_cost + 2 + packed_words ~len:m ~width:w
    done;
    let n_deltas = len - 1 in
    for b = 0 to nb_d - 1 do
      let k = b * 128 in
      let m = min 128 (n_deltas - k) in
      let dmn, dmx = delta_min_max_int64 x ~pos:(pos + k) ~len:(m + 1) in
      let dw = bit_width64 (Int64.sub dmx dmn) in
      A.unsafe_set delta_bases b dmn;
      A.unsafe_set delta_widths b dw;
      delta_cost := !delta_cost + 2 + packed_words ~len:m ~width:dw
    done;
    let r =
      if runs_allowed && len > 1 then
        count_runs_bounded_int64 x ~pos ~len ~limit:(len / 2)
      else 0
    in
    A.unsafe_set stats 0 (Int64.of_int !frame_cost);
    A.unsafe_set stats 1 (Int64.of_int !delta_cost);
    A.unsafe_set stats 2 (Int64.of_int r);
    A.unsafe_set stats 3 !omin;
    A.unsafe_set stats 4 !omax
  end

let page_plan_int32 (x : Engine_buffer.int32s) ~pos ~len ~runs_allowed
    ~(frame_bases : Engine_buffer.int64s) ~(frame_widths : Engine_buffer.uint8s)
    ~(delta_bases : Engine_buffer.int64s) ~(delta_widths : Engine_buffer.uint8s)
    ~(stats : Engine_buffer.int64s) =
  Engine_buffer.check_range x ~pos ~len;
  let nb_f = (len + 127) / 128 in
  let nb_d = if len > 1 then (len - 1 + 127) / 128 else 0 in
  Engine_buffer.check_range frame_bases ~pos:0 ~len:nb_f;
  Engine_buffer.check_range frame_widths ~pos:0 ~len:nb_f;
  Engine_buffer.check_range delta_bases ~pos:0 ~len:nb_d;
  Engine_buffer.check_range delta_widths ~pos:0 ~len:nb_d;
  Engine_buffer.check_range stats ~pos:0 ~len:5;
  if len = 0 then begin
    A.unsafe_set stats 0 1L;
    A.unsafe_set stats 1 0L;
    A.unsafe_set stats 2 0L;
    A.unsafe_set stats 3 0L;
    A.unsafe_set stats 4 0L
  end
  else begin
    let frame_cost = ref 1 in
    let delta_cost = ref (if len > 1 then 2 else 0) in
    let omin = ref (A.unsafe_get x pos) and omax = ref (A.unsafe_get x pos) in
    for b = 0 to nb_f - 1 do
      let p = pos + (b * 128) in
      let m = min 128 (pos + len - p) in
      let mn32, mx32 = min_max_int32 x ~pos:p ~len:m in
      if Int32.compare mn32 !omin < 0 then omin := mn32;
      if Int32.compare mx32 !omax > 0 then omax := mx32;
      let mn = Int64.of_int32 mn32 and mx = Int64.of_int32 mx32 in
      let w = bit_width64 (Int64.sub mx mn) in
      A.unsafe_set frame_bases b mn;
      A.unsafe_set frame_widths b w;
      frame_cost := !frame_cost + 2 + packed_words ~len:m ~width:w
    done;
    let n_deltas = len - 1 in
    for b = 0 to nb_d - 1 do
      let k = b * 128 in
      let m = min 128 (n_deltas - k) in
      let dmn, dmx = delta_min_max_int32 x ~pos:(pos + k) ~len:(m + 1) in
      let dw = bit_width64 (Int64.sub dmx dmn) in
      A.unsafe_set delta_bases b dmn;
      A.unsafe_set delta_widths b dw;
      delta_cost := !delta_cost + 2 + packed_words ~len:m ~width:dw
    done;
    let r =
      if runs_allowed && len > 1 then
        count_runs_bounded_int32 x ~pos ~len ~limit:(len / 2)
      else 0
    in
    A.unsafe_set stats 0 (Int64.of_int !frame_cost);
    A.unsafe_set stats 1 (Int64.of_int !delta_cost);
    A.unsafe_set stats 2 (Int64.of_int r);
    A.unsafe_set stats 3 (Int64.of_int32 !omin);
    A.unsafe_set stats 4 (Int64.of_int32 !omax)
  end

let pack_frame_plan_int64 (x : Engine_buffer.int64s) ~pos ~len
    ~(bases : Engine_buffer.int64s) ~(widths : Engine_buffer.uint8s)
    ~(words : Engine_buffer.int64s) ~dst ~cost =
  Engine_buffer.check_range x ~pos ~len;
  let nb = (len + 127) / 128 in
  Engine_buffer.check_range bases ~pos:0 ~len:nb;
  Engine_buffer.check_range widths ~pos:0 ~len:nb;
  Engine_buffer.check_range words ~pos:dst ~len:cost;
  let o = ref dst in
  A.unsafe_set words !o 1L;
  incr o;
  for b = 0 to nb - 1 do
    let p = pos + (b * 128) in
    let m = min 128 (pos + len - p) in
    let base = A.unsafe_get bases b and width = A.unsafe_get widths b in
    A.unsafe_set words !o base;
    A.unsafe_set words (!o + 1) (Int64.of_int width);
    o := !o + 2;
    let nw = packed_words ~len:m ~width in
    if nw > 0 then pack_int64 x ~pos:p ~len:m ~base ~width words ~dst:!o;
    o := !o + nw
  done

let pack_delta_plan_int64 (x : Engine_buffer.int64s) ~pos ~len
    ~(bases : Engine_buffer.int64s) ~(widths : Engine_buffer.uint8s)
    ~(words : Engine_buffer.int64s) ~dst ~cost =
  if len < 1 then invalid_arg "pack_delta_plan_int64: len";
  Engine_buffer.check_range x ~pos ~len;
  let n = len - 1 in
  let nb = if n > 0 then (n + 127) / 128 else 0 in
  Engine_buffer.check_range bases ~pos:0 ~len:nb;
  Engine_buffer.check_range widths ~pos:0 ~len:nb;
  Engine_buffer.check_range words ~pos:dst ~len:cost;
  let o = ref dst in
  A.unsafe_set words !o 2L;
  A.unsafe_set words (!o + 1) (A.unsafe_get x pos);
  o := !o + 2;
  for b = 0 to nb - 1 do
    let k = b * 128 in
    let m = min 128 (n - k) in
    let base = A.unsafe_get bases b and width = A.unsafe_get widths b in
    A.unsafe_set words !o base;
    A.unsafe_set words (!o + 1) (Int64.of_int width);
    o := !o + 2;
    let nw = packed_words ~len:m ~width in
    if nw > 0 then
      pack_deltas_int64 x ~pos:(pos + k) ~len:(m + 1) ~base ~width words ~dst:!o;
    o := !o + nw
  done

let pack_frame_plan_int32 (x : Engine_buffer.int32s) ~pos ~len
    ~(bases : Engine_buffer.int64s) ~(widths : Engine_buffer.uint8s)
    ~(words : Engine_buffer.int64s) ~dst ~cost =
  Engine_buffer.check_range x ~pos ~len;
  let nb = (len + 127) / 128 in
  Engine_buffer.check_range bases ~pos:0 ~len:nb;
  Engine_buffer.check_range widths ~pos:0 ~len:nb;
  Engine_buffer.check_range words ~pos:dst ~len:cost;
  let o = ref dst in
  A.unsafe_set words !o 1L;
  incr o;
  for b = 0 to nb - 1 do
    let p = pos + (b * 128) in
    let m = min 128 (pos + len - p) in
    let base = A.unsafe_get bases b and width = A.unsafe_get widths b in
    A.unsafe_set words !o base;
    A.unsafe_set words (!o + 1) (Int64.of_int width);
    o := !o + 2;
    let nw = packed_words ~len:m ~width in
    if nw > 0 then pack_int32 x ~pos:p ~len:m ~base ~width words ~dst:!o;
    o := !o + nw
  done

let pack_delta_plan_int32 (x : Engine_buffer.int32s) ~pos ~len
    ~(bases : Engine_buffer.int64s) ~(widths : Engine_buffer.uint8s)
    ~(words : Engine_buffer.int64s) ~dst ~cost =
  if len < 1 then invalid_arg "pack_delta_plan_int32: len";
  Engine_buffer.check_range x ~pos ~len;
  let n = len - 1 in
  let nb = if n > 0 then (n + 127) / 128 else 0 in
  Engine_buffer.check_range bases ~pos:0 ~len:nb;
  Engine_buffer.check_range widths ~pos:0 ~len:nb;
  Engine_buffer.check_range words ~pos:dst ~len:cost;
  let o = ref dst in
  A.unsafe_set words !o 2L;
  A.unsafe_set words (!o + 1) (Int64.of_int32 (A.unsafe_get x pos));
  o := !o + 2;
  for b = 0 to nb - 1 do
    let k = b * 128 in
    let m = min 128 (n - k) in
    let base = A.unsafe_get bases b and width = A.unsafe_get widths b in
    A.unsafe_set words !o base;
    A.unsafe_set words (!o + 1) (Int64.of_int width);
    o := !o + 2;
    let nw = packed_words ~len:m ~width in
    if nw > 0 then
      pack_deltas_int32 x ~pos:(pos + k) ~len:(m + 1) ~base ~width words ~dst:!o;
    o := !o + nw
  done

let decode_blocks_int64 (words : Engine_buffer.int64s) ~pos ~stop
    ~(out : Engine_buffer.int64s) ~dst ~count =
  if pos < 0 || stop < pos || stop > Engine_buffer.length words then
    invalid_arg "decode_blocks_int64: words range";
  Engine_buffer.check_range out ~pos:dst ~len:count;
  let rec go p pos =
    if p >= count then pos
    else if stop - pos < 2 then -1
    else
      let m = min 128 (count - p) in
      let base = A.unsafe_get words pos in
      let w64 = A.unsafe_get words (pos + 1) in
      if Int64.compare w64 0L < 0 || Int64.compare w64 64L > 0 then -1
      else
        let width = Int64.to_int w64 in
        let pos = pos + 2 in
        let nw = packed_words ~len:m ~width in
        if stop - pos < nw then -1
        else begin
          unpack_int64 words ~pos ~width ~base out ~dst:(dst + p) ~len:m;
          go (p + m) (pos + nw)
        end
  in
  go 0 pos

let decode_blocks_int32 (words : Engine_buffer.int64s) ~pos ~stop
    ~(out : Engine_buffer.int32s) ~dst ~count =
  if pos < 0 || stop < pos || stop > Engine_buffer.length words then
    invalid_arg "decode_blocks_int32: words range";
  Engine_buffer.check_range out ~pos:dst ~len:count;
  let rec go p pos =
    if p >= count then pos
    else if stop - pos < 2 then -1
    else
      let m = min 128 (count - p) in
      let base = A.unsafe_get words pos in
      let w64 = A.unsafe_get words (pos + 1) in
      if Int64.compare w64 0L < 0 || Int64.compare w64 64L > 0 then -1
      else
        let width = Int64.to_int w64 in
        let pos = pos + 2 in
        let nw = packed_words ~len:m ~width in
        if stop - pos < nw then -1
        else begin
          unpack_int32 words ~pos ~width ~base out ~dst:(dst + p) ~len:m;
          go (p + m) (pos + nw)
        end
  in
  go 0 pos

let decode_delta_blocks_int32_checked (words : Engine_buffer.int64s) ~pos ~stop
    ~acc ~(out : Engine_buffer.int32s) ~dst ~count =
  if pos < 0 || stop < pos || stop > Engine_buffer.length words then
    invalid_arg "decode_delta_blocks_int32_checked: words range";
  Engine_buffer.check_range out ~pos:dst ~len:count;
  let rec go p pos acc =
    if p >= count then pos
    else if stop - pos < 2 then -1
    else
      let m = min 128 (count - p) in
      let base = A.unsafe_get words pos in
      let w64 = A.unsafe_get words (pos + 1) in
      if Int64.compare w64 0L < 0 || Int64.compare w64 64L > 0 then -1
      else
        let width = Int64.to_int w64 in
        let pos = pos + 2 in
        let nw = packed_words ~len:m ~width in
        if stop - pos < nw then -1
        else if
          unpack_delta_int32_checked words ~pos ~width ~base ~acc out
            ~dst:(dst + p) ~len:m
        then
          go (p + m) (pos + nw)
            (Int32.to_int (A.unsafe_get out (dst + p + m - 1)))
        else -2
  in
  go 0 pos acc

let dict_probe_string
    ~(base_data :
       (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    ~(base_ends : Engine_buffer.int64s) ~base
    ~(tail_data :
       (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    ~(tail_ends : Engine_buffer.int64s) ~(slots : Engine_buffer.int32s) s =
  let s_len = String.length s in
  let h = ref 0x4bf29ce484222325 in
  for k = 0 to s_len - 1 do
    h := !h lxor Char.code (String.unsafe_get s k) * 0x100000001b3
  done;
  let mask = A.dim slots - 1 in
  let rec eq_bytes
      (buf :
        (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
      o k =
    k = s_len
    || Char.equal (A.unsafe_get buf (o + k)) (String.unsafe_get s k)
       && eq_bytes buf o (k + 1)
  in
  let rec go i =
    let c = A.unsafe_get slots i in
    if Int32.equal c (-1l) then -i - 1
    else
      let cu = Int32.to_int c in
      let buf, o, len =
        if cu < base then
          let o =
            if cu = 0 then 0 else Int64.to_int (A.unsafe_get base_ends (cu - 1))
          in
          (base_data, o, Int64.to_int (A.unsafe_get base_ends cu) - o)
        else
          let j = cu - base in
          let o =
            if j = 0 then 0 else Int64.to_int (A.unsafe_get tail_ends (j - 1))
          in
          (tail_data, o, Int64.to_int (A.unsafe_get tail_ends j) - o)
      in
      if len = s_len && eq_bytes buf o 0 then cu else go ((i + 1) land mask)
  in
  go (!h land max_int land mask)

let dict_probe_chars
    ~(base_data :
       (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    ~(base_ends : Engine_buffer.int64s) ~base
    ~(tail_data :
       (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    ~(tail_ends : Engine_buffer.int64s) ~(slots : Engine_buffer.int32s)
    (src :
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    ~pos ~len =
  let h = ref 0x4bf29ce484222325 in
  for k = 0 to len - 1 do
    h := !h lxor Char.code (A.unsafe_get src (pos + k)) * 0x100000001b3
  done;
  let mask = A.dim slots - 1 in
  let rec eq_bytes
      (buf :
        (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
      o k =
    k = len
    || Char.equal (A.unsafe_get buf (o + k)) (A.unsafe_get src (pos + k))
       && eq_bytes buf o (k + 1)
  in
  let rec go i =
    let c = A.unsafe_get slots i in
    if Int32.equal c (-1l) then -i - 1
    else
      let cu = Int32.to_int c in
      let buf, o, blen =
        if cu < base then
          let o =
            if cu = 0 then 0 else Int64.to_int (A.unsafe_get base_ends (cu - 1))
          in
          (base_data, o, Int64.to_int (A.unsafe_get base_ends cu) - o)
        else
          let j = cu - base in
          let o =
            if j = 0 then 0 else Int64.to_int (A.unsafe_get tail_ends (j - 1))
          in
          (tail_data, o, Int64.to_int (A.unsafe_get tail_ends j) - o)
      in
      if blen = len && eq_bytes buf o 0 then cu else go ((i + 1) land mask)
  in
  go (!h land max_int land mask)

let blit_string_to_chars s
    (dst :
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    ~dpos =
  let len = String.length s in
  if dpos < 0 || dpos > A.dim dst - len then
    invalid_arg "blit_string_to_chars: range";
  for k = 0 to len - 1 do
    A.unsafe_set dst (dpos + k) (String.unsafe_get s k)
  done

let compare_chars
    (b1 :
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    o1 n1
    (b2 :
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    o2 n2 =
  let n = min n1 n2 in
  let rec go k =
    if k = n then Int.compare n1 n2
    else
      let a = A.unsafe_get b1 (o1 + k) and b = A.unsafe_get b2 (o2 + k) in
      if Char.equal a b then go (k + 1) else Char.compare a b
  in
  go 0

let expand_owners ~(ids : Engine_buffer.int64s)
    ~(offsets : Engine_buffer.int32s) ~n ~(owner : Engine_buffer.int64s) =
  if n > 0 then begin
    Engine_buffer.check_range ids ~pos:0 ~len:n;
    Engine_buffer.check_range offsets ~pos:0 ~len:(n + 1);
    for i = 0 to n - 1 do
      let id = A.unsafe_get ids i in
      let lo = Int32.to_int (A.unsafe_get offsets i) in
      let hi = Int32.to_int (A.unsafe_get offsets (i + 1)) in
      for k = lo to hi - 1 do
        A.unsafe_set owner k id
      done
    done
  end

let expand_owners_seq ~(ids : Engine_buffer.int64s)
    ~(offsets : Engine_buffer.int32s) ~n ~(owner : Engine_buffer.int64s)
    ~(seq : Engine_buffer.int32s) =
  if n > 0 then begin
    Engine_buffer.check_range ids ~pos:0 ~len:n;
    Engine_buffer.check_range offsets ~pos:0 ~len:(n + 1);
    for i = 0 to n - 1 do
      let id = A.unsafe_get ids i in
      let lo = Int32.to_int (A.unsafe_get offsets i) in
      let hi = Int32.to_int (A.unsafe_get offsets (i + 1)) in
      for k = lo to hi - 1 do
        A.unsafe_set owner k id;
        A.unsafe_set seq k (Int32.of_int (k - lo))
      done
    done
  end

let bool_logic ~is_and ~(px : Engine_buffer.uint8s)
    ~(vx : Engine_buffer.uint8s option) ~(py : Engine_buffer.uint8s)
    ~(vy : Engine_buffer.uint8s option) ~(out : Engine_buffer.uint8s)
    ~(valid_out : Engine_buffer.uint8s option) ~len =
  match (vx, vy) with
  | None, None ->
      if is_and then
        for i = 0 to len - 1 do
          A.unsafe_set out i
            (if A.unsafe_get px i <> 0 && A.unsafe_get py i <> 0 then 1 else 0)
        done
      else
        for i = 0 to len - 1 do
          A.unsafe_set out i
            (if A.unsafe_get px i <> 0 || A.unsafe_get py i <> 0 then 1 else 0)
        done;
      false
  | _ ->
      let vout = Option.get valid_out in
      let ab = if is_and then 0 else 1 in
      let non_ab = 1 - ab in
      let has_null = ref false in
      for i = 0 to len - 1 do
        let okx =
          match vx with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        let oky =
          match vy with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        let bx = if A.unsafe_get px i <> 0 then 1 else 0 in
        let by = if A.unsafe_get py i <> 0 then 1 else 0 in
        if (okx && bx = ab) || (oky && by = ab) then begin
          A.unsafe_set out i ab;
          A.unsafe_set vout i 1
        end
        else if okx && oky then begin
          A.unsafe_set out i non_ab;
          A.unsafe_set vout i 1
        end
        else begin
          has_null := true;
          A.unsafe_set out i 0;
          A.unsafe_set vout i 0
        end
      done;
      !has_null

let eq_i32_const (src : Engine_buffer.int32s) ~len ~k ~equal
    ~(out : Engine_buffer.uint8s) =
  let yes = if equal then 1 else 0 and no = if equal then 0 else 1 in
  for i = 0 to len - 1 do
    A.unsafe_set out i
      (if Int32.to_int (A.unsafe_get src i) = k then yes else no)
  done

let filter_indices ~(cond : Engine_buffer.uint8s)
    ~(valid : Engine_buffer.uint8s option) ~(sel : Engine_buffer.int32s option)
    ~len ~(out_sel : Engine_buffer.int32s) =
  let k = ref 0 in
  (match sel with
  | None -> (
      match valid with
      | None ->
          for i = 0 to len - 1 do
            if A.unsafe_get cond i <> 0 then begin
              A.unsafe_set out_sel !k (Int32.of_int i);
              incr k
            end
          done
      | Some v ->
          for i = 0 to len - 1 do
            if A.unsafe_get cond i <> 0 && A.unsafe_get v i <> 0 then begin
              A.unsafe_set out_sel !k (Int32.of_int i);
              incr k
            end
          done)
  | Some s -> (
      match valid with
      | None ->
          for j = 0 to len - 1 do
            let i = Int32.to_int (A.unsafe_get s j) in
            if A.unsafe_get cond i <> 0 then begin
              A.unsafe_set out_sel !k (Int32.of_int i);
              incr k
            end
          done
      | Some v ->
          for j = 0 to len - 1 do
            let i = Int32.to_int (A.unsafe_get s j) in
            if A.unsafe_get cond i <> 0 && A.unsafe_get v i <> 0 then begin
              A.unsafe_set out_sel !k (Int32.of_int i);
              incr k
            end
          done));
  !k

let partition_of_ref (lower : Engine_buffer.int64s) parts k =
  let lo = ref 0 and hi = ref (parts - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) lsr 1 in
    if Int64.compare (A.unsafe_get lower mid) k <= 0 then lo := mid
    else hi := mid - 1
  done;
  !lo

let partition_keys_i64 ~(keys : Engine_buffer.int64s)
    ~(valid : Engine_buffer.uint8s option) ~len ~(lower : Engine_buffer.int64s)
    ~parts ~(part_ids : Engine_buffer.int32s) ~(counts : Engine_buffer.int32s) =
  if len > 0 && parts > 0 then
    match valid with
    | None ->
        for i = 0 to len - 1 do
          let p = partition_of_ref lower parts (A.unsafe_get keys i) in
          A.unsafe_set part_ids i (Int32.of_int p);
          A.unsafe_set counts p (Int32.add (A.unsafe_get counts p) 1l)
        done
    | Some v ->
        for i = 0 to len - 1 do
          let p =
            if A.unsafe_get v i = 0 then 0
            else partition_of_ref lower parts (A.unsafe_get keys i)
          in
          A.unsafe_set part_ids i (Int32.of_int p);
          A.unsafe_set counts p (Int32.add (A.unsafe_get counts p) 1l)
        done

let partition_keys_i32 ~(keys : Engine_buffer.int32s)
    ~(valid : Engine_buffer.uint8s option) ~len ~(lower : Engine_buffer.int64s)
    ~parts ~(part_ids : Engine_buffer.int32s) ~(counts : Engine_buffer.int32s) =
  if len > 0 && parts > 0 then
    match valid with
    | None ->
        for i = 0 to len - 1 do
          let p =
            partition_of_ref lower parts (Int64.of_int32 (A.unsafe_get keys i))
          in
          A.unsafe_set part_ids i (Int32.of_int p);
          A.unsafe_set counts p (Int32.add (A.unsafe_get counts p) 1l)
        done
    | Some v ->
        for i = 0 to len - 1 do
          let p =
            if A.unsafe_get v i = 0 then 0
            else
              partition_of_ref lower parts
                (Int64.of_int32 (A.unsafe_get keys i))
          in
          A.unsafe_set part_ids i (Int32.of_int p);
          A.unsafe_set counts p (Int32.add (A.unsafe_get counts p) 1l)
        done

let window_index ~(starts : Engine_buffer.uint8s) ~len ~init
    ~(out : Engine_buffer.int64s) =
  let c = ref init in
  for i = 0 to len - 1 do
    c := if A.unsafe_get starts i <> 0 then 0 else !c + 1;
    A.unsafe_set out i (Int64.of_int !c)
  done;
  !c

let window_running_count ~(starts : Engine_buffer.uint8s)
    ~(cond : Engine_buffer.uint8s) ~(valid : Engine_buffer.uint8s option) ~len
    ~init ~exclusive ~(out : Engine_buffer.int64s) =
  let acc = ref init in
  for i = 0 to len - 1 do
    if A.unsafe_get starts i <> 0 then acc := 0;
    let before = !acc in
    let ok =
      A.unsafe_get cond i <> 0
      && match valid with None -> true | Some v -> A.unsafe_get v i <> 0
    in
    if ok then acc := before + 1;
    A.unsafe_set out i (Int64.of_int (if exclusive then before else !acc))
  done;
  !acc

let window_has_peers ~(starts : Engine_buffer.uint8s) ~len ~last_ends
    ~(out : Engine_buffer.uint8s) =
  if len > 0 then begin
    for i = 0 to len - 2 do
      A.unsafe_set out i
        (if A.unsafe_get starts i <> 0 && A.unsafe_get starts (i + 1) <> 0 then
           0
         else 1)
    done;
    A.unsafe_set out (len - 1)
      (if A.unsafe_get starts (len - 1) <> 0 && last_ends then 0 else 1)
  end

let window_lag_validity ~(starts : Engine_buffer.uint8s)
    ~(a_val : Engine_buffer.uint8s option) ~len ~(out : Engine_buffer.uint8s) =
  let has_null = ref false in
  (match a_val with
  | None ->
      for i = 1 to len - 1 do
        if A.unsafe_get starts i <> 0 then begin
          A.unsafe_set out i 0;
          has_null := true
        end
        else A.unsafe_set out i 1
      done
  | Some av ->
      for i = 1 to len - 1 do
        if A.unsafe_get starts i <> 0 then begin
          A.unsafe_set out i 0;
          has_null := true
        end
        else begin
          let ok = A.unsafe_get av (i - 1) in
          if ok = 0 then has_null := true;
          A.unsafe_set out i ok
        end
      done);
  !has_null

let window_lead_validity ~(starts : Engine_buffer.uint8s)
    ~(a_val : Engine_buffer.uint8s option) ~len ~(out : Engine_buffer.uint8s) =
  let has_null = ref false in
  (match a_val with
  | None ->
      for i = 0 to len - 2 do
        if A.unsafe_get starts (i + 1) <> 0 then begin
          A.unsafe_set out i 0;
          has_null := true
        end
        else A.unsafe_set out i 1
      done
  | Some av ->
      for i = 0 to len - 2 do
        if A.unsafe_get starts (i + 1) <> 0 then begin
          A.unsafe_set out i 0;
          has_null := true
        end
        else begin
          let ok = A.unsafe_get av (i + 1) in
          if ok = 0 then has_null := true;
          A.unsafe_set out i ok
        end
      done);
  !has_null

let window_lag_i64 ~(starts : Engine_buffer.uint8s)
    ~(src : Engine_buffer.int64s) ~len ~(dst : Engine_buffer.int64s) =
  for i = 1 to len - 1 do
    A.unsafe_set dst i
      (if A.unsafe_get starts i <> 0 then 0L else A.unsafe_get src (i - 1))
  done

let window_lag_f64 ~(starts : Engine_buffer.uint8s)
    ~(src : Engine_buffer.float64s) ~len ~(dst : Engine_buffer.float64s) =
  for i = 1 to len - 1 do
    A.unsafe_set dst i
      (if A.unsafe_get starts i <> 0 then 0. else A.unsafe_get src (i - 1))
  done

let window_lag_i32 ~(starts : Engine_buffer.uint8s)
    ~(src : Engine_buffer.int32s) ~len ~(dst : Engine_buffer.int32s) =
  for i = 1 to len - 1 do
    A.unsafe_set dst i
      (if A.unsafe_get starts i <> 0 then 0l else A.unsafe_get src (i - 1))
  done

let window_lead_i64 ~(starts : Engine_buffer.uint8s)
    ~(src : Engine_buffer.int64s) ~len ~(dst : Engine_buffer.int64s) =
  for i = 0 to len - 2 do
    A.unsafe_set dst i
      (if A.unsafe_get starts (i + 1) <> 0 then 0L else A.unsafe_get src (i + 1))
  done

let window_lead_f64 ~(starts : Engine_buffer.uint8s)
    ~(src : Engine_buffer.float64s) ~len ~(dst : Engine_buffer.float64s) =
  for i = 0 to len - 2 do
    A.unsafe_set dst i
      (if A.unsafe_get starts (i + 1) <> 0 then 0. else A.unsafe_get src (i + 1))
  done

let window_lead_i32 ~(starts : Engine_buffer.uint8s)
    ~(src : Engine_buffer.int32s) ~len ~(dst : Engine_buffer.int32s) =
  for i = 0 to len - 2 do
    A.unsafe_set dst i
      (if A.unsafe_get starts (i + 1) <> 0 then 0l else A.unsafe_get src (i + 1))
  done

let frame_blocks_fit_i32 (words : Engine_buffer.int64s) ~pos ~stop ~count =
  if pos < 0 || stop < pos || stop > Engine_buffer.length words || count < 0
  then invalid_arg "frame_blocks_fit_i32: range";
  let min32 = Int64.of_int32 Int32.min_int
  and max32 = Int64.of_int32 Int32.max_int in
  let rec go p off =
    if p >= count then 1
    else if stop - off < 2 then -1
    else
      let m = min 128 (count - p) in
      let base = A.unsafe_get words off
      and w64 = A.unsafe_get words (off + 1) in
      if Int64.compare w64 0L < 0 || Int64.compare w64 64L > 0 then -1
      else
        let w = Int64.to_int w64 in
        let off = off + 2 in
        let nw = packed_words ~len:m ~width:w in
        if stop - off < nw then -1
        else if
          w <= 32
          && Int64.compare base min32 >= 0
          && Int64.compare base max32 <= 0
          && Int64.compare (Int64.sub max32 base)
               (if w = 32 then 0xFFFF_FFFFL
                else Int64.pred (Int64.shift_left 1L w))
             >= 0
        then go (p + m) (off + nw)
        else 0
  in
  go 0 pos

let rle_expand_i64 ~(values : Engine_buffer.int64s)
    ~(lengths : Engine_buffer.int64s) ~r ~(out : Engine_buffer.int64s) ~dst ~n =
  Engine_buffer.check_range values ~pos:0 ~len:r;
  Engine_buffer.check_range lengths ~pos:0 ~len:r;
  Engine_buffer.check_range out ~pos:dst ~len:n;
  let rec go k p =
    if k >= r then if p = n then -1 else -(p + 2)
    else
      let l = A.unsafe_get lengths k in
      if Int64.compare l 1L < 0 || Int64.compare l (Int64.of_int (n - p)) > 0
      then k
      else
        let li = Int64.to_int l and v = A.unsafe_get values k in
        for i = 0 to li - 1 do
          A.unsafe_set out (dst + p + i) v
        done;
        go (k + 1) (p + li)
  in
  go 0 0

let rle_expand_i32 ~(values : Engine_buffer.int64s)
    ~(lengths : Engine_buffer.int64s) ~r ~(out : Engine_buffer.int32s) ~dst ~n =
  Engine_buffer.check_range values ~pos:0 ~len:r;
  Engine_buffer.check_range lengths ~pos:0 ~len:r;
  Engine_buffer.check_range out ~pos:dst ~len:n;
  let rec go k p =
    if k >= r then if p = n then -1 else -(p + 2)
    else
      let l = A.unsafe_get lengths k in
      if Int64.compare l 1L < 0 || Int64.compare l (Int64.of_int (n - p)) > 0
      then k
      else
        let li = Int64.to_int l
        and v = Int64.to_int32 (A.unsafe_get values k) in
        for i = 0 to li - 1 do
          A.unsafe_set out (dst + p + i) v
        done;
        go (k + 1) (p + li)
  in
  go 0 0

let slice_i32_to_int_array (src : Engine_buffer.int32s) ~pos ~len =
  Engine_buffer.check_range src ~pos ~len;
  if len = 0 then [||]
  else
    let out = Array.make len 0 in
    for k = 0 to len - 1 do
      Array.unsafe_set out k (Int32.to_int (A.unsafe_get src (pos + k)))
    done;
    out

let slice_i64_to_int_array (src : Engine_buffer.int64s) ~pos ~len =
  Engine_buffer.check_range src ~pos ~len;
  if len = 0 then [||]
  else
    let out = Array.make len 0 in
    for k = 0 to len - 1 do
      Array.unsafe_set out k (Int64.to_int (A.unsafe_get src (pos + k)))
    done;
    out

let try_copy_int_array_to_i32 (arr : int array) ~pos
    ~(dst : Engine_buffer.int32s) ~dpos ~len =
  if pos < 0 || len < 0 || pos + len > Array.length arr then
    invalid_arg "try_copy_int_array_to_i32: arr range";
  Engine_buffer.check_range dst ~pos:dpos ~len;
  let rec go k =
    if k >= len then len
    else
      let v = Array.unsafe_get arr (pos + k) in
      if v >= -0x8000_0000 && v <= 0x7fff_ffff then begin
        A.unsafe_set dst (dpos + k) (Int32.of_int v);
        go (k + 1)
      end
      else k
  in
  go 0

let copy_int_array_to_i64 (arr : int array) ~pos ~(dst : Engine_buffer.int64s)
    ~dpos ~len =
  if pos < 0 || len < 0 || pos + len > Array.length arr then
    invalid_arg "copy_int_array_to_i64: arr range";
  Engine_buffer.check_range dst ~pos:dpos ~len;
  for k = 0 to len - 1 do
    A.unsafe_set dst (dpos + k) (Int64.of_int (Array.unsafe_get arr (pos + k)))
  done

let[@inline always] spread31 v =
  let x = v lor (v lsl 16) land 0x0000_FFFF_0000_FFFF in
  let x = x lor (x lsl 8) land 0x00FF_00FF_00FF_00FF in
  let x = x lor (x lsl 4) land 0x0F0F_0F0F_0F0F_0F0F in
  let x = x lor (x lsl 2) land 0x3333_3333_3333_3333 in
  x lor (x lsl 1) land 0x5555_5555_5555_5555

let hilbert_key ~order x y =
  if order < 1 || order > 31 then invalid_arg "Hilbert.key: order";
  let n = 1 lsl order in
  if x < 0 || x >= n || y < 0 || y >= n then
    invalid_arg "Hilbert.key: coordinates";
  let m = n - 1 in
  let a = x lxor y in
  let b = m lxor a in
  let c = m lxor (x lor y) in
  let d = x land (m lxor y) in
  let aa = a lor (b lsr 1) in
  let bb = (a lsr 1) lxor a in
  let cc = (c lsr 1) lxor (b land (d lsr 1)) lxor c in
  let dd = a land (c lsr 1) lxor (d lsr 1) lxor d in
  let aa, bb, cc, dd =
    if order <= 2 then (aa, bb, cc, dd)
    else
      let ab = aa lxor bb in
      ( aa land (aa lsr 2) lxor (bb land (bb lsr 2)),
        aa land (bb lsr 2) lxor (bb land (ab lsr 2)),
        cc lxor (aa land (cc lsr 2)) lxor (bb land (dd lsr 2)),
        dd lxor (bb land (cc lsr 2)) lxor (ab land (dd lsr 2)) )
  in
  let aa, bb, cc, dd =
    if order <= 4 then (aa, bb, cc, dd)
    else
      let ab = aa lxor bb in
      ( aa land (aa lsr 4) lxor (bb land (bb lsr 4)),
        aa land (bb lsr 4) lxor (bb land (ab lsr 4)),
        cc lxor (aa land (cc lsr 4)) lxor (bb land (dd lsr 4)),
        dd lxor (bb land (cc lsr 4)) lxor (ab land (dd lsr 4)) )
  in
  let aa, bb, cc, dd =
    if order <= 8 then (aa, bb, cc, dd)
    else
      let ab = aa lxor bb in
      ( aa land (aa lsr 8) lxor (bb land (bb lsr 8)),
        aa land (bb lsr 8) lxor (bb land (ab lsr 8)),
        cc lxor (aa land (cc lsr 8)) lxor (bb land (dd lsr 8)),
        dd lxor (bb land (cc lsr 8)) lxor (ab land (dd lsr 8)) )
  in
  let cc, dd =
    if order <= 16 then (cc, dd)
    else
      let ab = aa lxor bb in
      ( cc lxor (aa land (cc lsr 16)) lxor (bb land (dd lsr 16)),
        dd lxor (bb land (cc lsr 16)) lxor (ab land (dd lsr 16)) )
  in
  let fa = cc lxor (cc lsr 1) in
  let fb = dd lxor (dd lsr 1) in
  let i0 = x lxor y in
  let i1 = fb lor (m lxor (i0 lor fa)) in
  (spread31 i1 lsl 1) lor spread31 i0

let hilbert_of_lon_lat lon lat =
  hilbert_key ~order:31 ((lon + 1_800_000_000) / 2) (lat + 900_000_000)

let hilbert_of_lon_lat_i32_batch ~(lons : Engine_buffer.int32s)
    ~(lats : Engine_buffer.int32s) ~(dst : Engine_buffer.int64s) ~len =
  Engine_buffer.check_range lons ~pos:0 ~len;
  Engine_buffer.check_range lats ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let rec go i =
    if i >= len then true
    else
      let lon = Int32.to_int (A.unsafe_get lons i)
      and lat = Int32.to_int (A.unsafe_get lats i) in
      let x = (lon + 1_800_000_000) / 2 and y = lat + 900_000_000 in
      if lon < -1_800_000_000 || x >= 0x8000_0000 || y < 0 || y >= 0x8000_0000
      then false
      else begin
        A.unsafe_set dst i (Int64.of_int (hilbert_key ~order:31 x y));
        go (i + 1)
      end
  in
  go 0

let hilbert_of_lon_lat_i64_batch ~(lons : Engine_buffer.int64s)
    ~(lats : Engine_buffer.int64s) ~(dst : Engine_buffer.int64s) ~len =
  Engine_buffer.check_range lons ~pos:0 ~len;
  Engine_buffer.check_range lats ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let rec go i =
    if i >= len then true
    else
      let lon = Int64.to_int (A.unsafe_get lons i)
      and lat = Int64.to_int (A.unsafe_get lats i) in
      let x = (lon + 1_800_000_000) / 2 and y = lat + 900_000_000 in
      if lon < -1_800_000_000 || x >= 0x8000_0000 || y < 0 || y >= 0x8000_0000
      then false
      else begin
        A.unsafe_set dst i (Int64.of_int (hilbert_key ~order:31 x y));
        go (i + 1)
      end
  in
  go 0

let check_sorted_i64_small_dict (x0 : Engine_buffer.int64s)
    (codes : Engine_buffer.int32s) ~(small_tail : string array) ~tail_size ~pos
    ~len ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range codes ~pos ~len;
  if tail_size < 0 || tail_size > Array.length small_tail then
    invalid_arg "check_sorted_i64_small_dict: tail_size";
  if len <= 1 then 0
  else
    let rec go i p0 p1 =
      if i >= len then 0
      else
        let c0 = A.unsafe_get x0 (pos + i)
        and c1 = Int32.to_int (A.unsafe_get codes (pos + i)) in
        let d0 = Int64.compare c0 p0 in
        if d0 < 0 then i
        else if d0 = 0 then
          if c1 = p1 then if strict then -i else go (i + 1) c0 c1
          else if p1 < 0 || p1 >= tail_size || c1 < 0 || c1 >= tail_size then
            -(len + 1)
          else
            let cmp =
              String.compare
                (Array.unsafe_get small_tail p1)
                (Array.unsafe_get small_tail c1)
            in
            if cmp > 0 then i
            else if strict && cmp = 0 then -i
            else go (i + 1) c0 c1
        else go (i + 1) c0 c1
    in
    go 1 (A.unsafe_get x0 pos) (Int32.to_int (A.unsafe_get codes pos))

let check_sorted_i32_small_dict (x0 : Engine_buffer.int32s)
    (codes : Engine_buffer.int32s) ~(small_tail : string array) ~tail_size ~pos
    ~len ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range codes ~pos ~len;
  if tail_size < 0 || tail_size > Array.length small_tail then
    invalid_arg "check_sorted_i32_small_dict: tail_size";
  if len <= 1 then 0
  else
    let rec go i p0 p1 =
      if i >= len then 0
      else
        let c0 = Int32.to_int (A.unsafe_get x0 (pos + i))
        and c1 = Int32.to_int (A.unsafe_get codes (pos + i)) in
        if c0 < p0 then i
        else if c0 = p0 then
          if c1 = p1 then if strict then -i else go (i + 1) c0 c1
          else if p1 < 0 || p1 >= tail_size || c1 < 0 || c1 >= tail_size then
            -(len + 1)
          else
            let cmp =
              String.compare
                (Array.unsafe_get small_tail p1)
                (Array.unsafe_get small_tail c1)
            in
            if cmp > 0 then i
            else if strict && cmp = 0 then -i
            else go (i + 1) c0 c1
        else go (i + 1) c0 c1
    in
    go 1
      (Int32.to_int (A.unsafe_get x0 pos))
      (Int32.to_int (A.unsafe_get codes pos))

let[@inline always] offheap_cmp
    (base_data : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t)
    (base_ends : Engine_buffer.int64s) base_n
    (tail_data : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t)
    (tail_ends : Engine_buffer.int64s) c1 c2 =
  let slice c =
    if c < base_n then
      let s =
        if c = 0 then 0 else Int64.to_int (A.unsafe_get base_ends (c - 1))
      in
      (base_data, s, Int64.to_int (A.unsafe_get base_ends c) - s)
    else
      let j = c - base_n in
      let s =
        if j = 0 then 0 else Int64.to_int (A.unsafe_get tail_ends (j - 1))
      in
      (tail_data, s, Int64.to_int (A.unsafe_get tail_ends j) - s)
  in
  let b1, o1, n1 = slice c1 and b2, o2, n2 = slice c2 in
  compare_chars b1 o1 n1 b2 o2 n2

let check_sorted_i64_offheap_dict (x0 : Engine_buffer.int64s)
    (codes : Engine_buffer.int32s) ~pos ~len ~strict
    ~(base_data : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t)
    ~(base_ends : Engine_buffer.int64s) ~base_n
    ~(tail_data : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t)
    ~(tail_ends : Engine_buffer.int64s) ~tail_n =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range codes ~pos ~len;
  Engine_buffer.check_range base_ends ~pos:0 ~len:base_n;
  Engine_buffer.check_range tail_ends ~pos:0 ~len:tail_n;
  let total = base_n + tail_n in
  if len <= 1 then 0
  else
    let rec go i p0 p1 =
      if i >= len then 0
      else
        let c0 = A.unsafe_get x0 (pos + i)
        and c1 = Int32.to_int (A.unsafe_get codes (pos + i)) in
        let d0 = Int64.compare c0 p0 in
        if d0 < 0 then i
        else if d0 = 0 then
          if c1 = p1 then if strict then -i else go (i + 1) c0 c1
          else if p1 < 0 || p1 >= total || c1 < 0 || c1 >= total then -(len + 1)
          else
            let cmp =
              offheap_cmp base_data base_ends base_n tail_data tail_ends p1 c1
            in
            if cmp > 0 then i
            else if strict && cmp = 0 then -i
            else go (i + 1) c0 c1
        else go (i + 1) c0 c1
    in
    go 1 (A.unsafe_get x0 pos) (Int32.to_int (A.unsafe_get codes pos))

let check_sorted_i32_offheap_dict (x0 : Engine_buffer.int32s)
    (codes : Engine_buffer.int32s) ~pos ~len ~strict
    ~(base_data : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t)
    ~(base_ends : Engine_buffer.int64s) ~base_n
    ~(tail_data : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t)
    ~(tail_ends : Engine_buffer.int64s) ~tail_n =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range codes ~pos ~len;
  Engine_buffer.check_range base_ends ~pos:0 ~len:base_n;
  Engine_buffer.check_range tail_ends ~pos:0 ~len:tail_n;
  let total = base_n + tail_n in
  if len <= 1 then 0
  else
    let rec go i p0 p1 =
      if i >= len then 0
      else
        let c0 = Int32.to_int (A.unsafe_get x0 (pos + i))
        and c1 = Int32.to_int (A.unsafe_get codes (pos + i)) in
        if c0 < p0 then i
        else if c0 = p0 then
          if c1 = p1 then if strict then -i else go (i + 1) c0 c1
          else if p1 < 0 || p1 >= total || c1 < 0 || c1 >= total then -(len + 1)
          else
            let cmp =
              offheap_cmp base_data base_ends base_n tail_data tail_ends p1 c1
            in
            if cmp > 0 then i
            else if strict && cmp = 0 then -i
            else go (i + 1) c0 c1
        else go (i + 1) c0 c1
    in
    go 1
      (Int32.to_int (A.unsafe_get x0 pos))
      (Int32.to_int (A.unsafe_get codes pos))

let check_bounds_i32 (src : Engine_buffer.int32s) ~pos ~len ~limit =
  Engine_buffer.check_range src ~pos ~len;
  let rec go i =
    if i >= len then -1
    else
      let v = Int32.to_int (A.unsafe_get src (pos + i)) in
      if v < 0 || v >= limit then i else go (i + 1)
  in
  go 0

let remap_codes_i32 (src : Engine_buffer.int32s) ~pos ~len ~(codes : int array)
    ~(dst : Engine_buffer.int32s) ~dpos =
  Engine_buffer.check_range src ~pos ~len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  let n = Array.length codes in
  let rec go i =
    if i >= len then -1
    else
      let k = Int32.to_int (A.unsafe_get src (pos + i)) in
      if k < 0 || k >= n then i
      else begin
        A.unsafe_set dst (dpos + i) (Int32.of_int (Array.unsafe_get codes k));
        go (i + 1)
      end
  in
  go 0

let key_index_fill_i64 ~(src : Engine_buffer.int64s)
    ~(valid : Engine_buffer.uint8s option) ~n ~base_row
    ~(dst_keys : Engine_buffer.int64s) ~(dst_rows : Engine_buffer.int32s) ~dpos
    ~(out_stats : int array) =
  Engine_buffer.check_range src ~pos:0 ~len:n;
  (match valid with
  | None -> ()
  | Some v -> Engine_buffer.check_range v ~pos:0 ~len:n);
  if Array.length out_stats < 6 then invalid_arg "key_index_fill_i64: out_stats";
  let mn = ref max_int and mx = ref min_int and sorted = ref true in
  let prev = ref min_int and first = ref 0 and cnt = ref 0 in
  (match valid with
  | None ->
      if n > 0 then begin
        let v0 = Int64.to_int (A.unsafe_get src 0) in
        first := v0;
        mn := v0;
        mx := v0;
        prev := v0;
        A.unsafe_set dst_keys dpos (Int64.of_int v0);
        A.unsafe_set dst_rows dpos (Int32.of_int base_row);
        for i = 1 to n - 1 do
          let v = Int64.to_int (A.unsafe_get src i) in
          if v < !prev then sorted := false;
          if v < !mn then mn := v;
          if v > !mx then mx := v;
          prev := v;
          A.unsafe_set dst_keys (dpos + i) (Int64.of_int v);
          A.unsafe_set dst_rows (dpos + i) (Int32.of_int (base_row + i))
        done;
        cnt := n
      end
  | Some vb ->
      let have = ref false in
      for i = 0 to n - 1 do
        if A.unsafe_get vb i <> 0 then begin
          let v = Int64.to_int (A.unsafe_get src i) in
          if not !have then begin
            first := v;
            mn := v;
            mx := v;
            have := true
          end
          else begin
            if v < !prev then sorted := false;
            if v < !mn then mn := v;
            if v > !mx then mx := v
          end;
          prev := v;
          A.unsafe_set dst_keys (dpos + !cnt) (Int64.of_int v);
          A.unsafe_set dst_rows (dpos + !cnt) (Int32.of_int (base_row + i));
          incr cnt
        end
      done);
  Array.unsafe_set out_stats 0 !mn;
  Array.unsafe_set out_stats 1 !mx;
  Array.unsafe_set out_stats 2 !first;
  Array.unsafe_set out_stats 3 !prev;
  Array.unsafe_set out_stats 4 (if !sorted then 1 else 0);
  Array.unsafe_set out_stats 5 !cnt

let key_index_fill_i32 ~(src : Engine_buffer.int32s)
    ~(valid : Engine_buffer.uint8s option) ~n ~base_row
    ~(dst_keys : Engine_buffer.int64s) ~(dst_rows : Engine_buffer.int32s) ~dpos
    ~(out_stats : int array) =
  Engine_buffer.check_range src ~pos:0 ~len:n;
  (match valid with
  | None -> ()
  | Some v -> Engine_buffer.check_range v ~pos:0 ~len:n);
  if Array.length out_stats < 6 then invalid_arg "key_index_fill_i32: out_stats";
  let mn = ref max_int and mx = ref min_int and sorted = ref true in
  let prev = ref min_int and first = ref 0 and cnt = ref 0 in
  (match valid with
  | None ->
      if n > 0 then begin
        let v0 = Int32.to_int (A.unsafe_get src 0) in
        first := v0;
        mn := v0;
        mx := v0;
        prev := v0;
        A.unsafe_set dst_keys dpos (Int64.of_int v0);
        A.unsafe_set dst_rows dpos (Int32.of_int base_row);
        for i = 1 to n - 1 do
          let v = Int32.to_int (A.unsafe_get src i) in
          if v < !prev then sorted := false;
          if v < !mn then mn := v;
          if v > !mx then mx := v;
          prev := v;
          A.unsafe_set dst_keys (dpos + i) (Int64.of_int v);
          A.unsafe_set dst_rows (dpos + i) (Int32.of_int (base_row + i))
        done;
        cnt := n
      end
  | Some vb ->
      let have = ref false in
      for i = 0 to n - 1 do
        if A.unsafe_get vb i <> 0 then begin
          let v = Int32.to_int (A.unsafe_get src i) in
          if not !have then begin
            first := v;
            mn := v;
            mx := v;
            have := true
          end
          else begin
            if v < !prev then sorted := false;
            if v < !mn then mn := v;
            if v > !mx then mx := v
          end;
          prev := v;
          A.unsafe_set dst_keys (dpos + !cnt) (Int64.of_int v);
          A.unsafe_set dst_rows (dpos + !cnt) (Int32.of_int (base_row + i));
          incr cnt
        end
      done);
  Array.unsafe_set out_stats 0 !mn;
  Array.unsafe_set out_stats 1 !mx;
  Array.unsafe_set out_stats 2 !first;
  Array.unsafe_set out_stats 3 !prev;
  Array.unsafe_set out_stats 4 (if !sorted then 1 else 0);
  Array.unsafe_set out_stats 5 !cnt

let add_const_i64 (buf : Engine_buffer.int64s) ~pos ~len ~delta =
  Engine_buffer.check_range buf ~pos ~len;
  if Int64.compare delta 0L <> 0 then
    for i = 0 to len - 1 do
      A.unsafe_set buf (pos + i) (Int64.add (A.unsafe_get buf (pos + i)) delta)
    done

let key_index_dedup_i64 ~(keys : Engine_buffer.int64s)
    ~(rows : Engine_buffer.int32s) ~len ~unique =
  Engine_buffer.check_range keys ~pos:0 ~len;
  Engine_buffer.check_range rows ~pos:0 ~len;
  if len <= 1 then len
  else
    let rec go p w =
      if p >= len then w
      else if Int64.equal (A.unsafe_get keys p) (A.unsafe_get keys (w - 1)) then
        if unique then -1 else go (p + 1) w
      else begin
        if w <> p then begin
          A.unsafe_set keys w (A.unsafe_get keys p);
          A.unsafe_set rows w (A.unsafe_get rows p)
        end;
        go (p + 1) (w + 1)
      end
    in
    go 1 1

let key_index_build_dir ~(keys : Engine_buffer.int64s) ~size ~min:mn ~shift
    ~(dir : Engine_buffer.int32s) ~b0 ~b1 =
  Engine_buffer.check_range keys ~pos:0 ~len:size;
  if b0 <= b1 then begin
    Engine_buffer.check_range dir ~pos:b0 ~len:(b1 - b0 + 1);
    let p =
      if b0 = 0 then ref 0
      else
        let lo = ref 0 and hi = ref size in
        while !lo < !hi do
          let mid = (!lo + !hi) lsr 1 in
          if (Int64.to_int (A.unsafe_get keys mid) - mn) lsr shift < b0 then
            lo := mid + 1
          else hi := mid
        done;
        ref !lo
    in
    for b = b0 to b1 do
      while
        !p < size && (Int64.to_int (A.unsafe_get keys !p) - mn) lsr shift < b
      do
        incr p
      done;
      A.unsafe_set dir b (Int32.of_int !p)
    done
  end

let split_chunk_order ~(order : int array) ~base ~len ~(starts : int array)
    ~nchunks ~uniform_shift ~uniform ~(ids : int array) ~(offs : int array) =
  if base < 0 || len < 0 || base + len > Array.length order then
    invalid_arg "split_chunk_order: order range";
  if nchunks < 1 || Array.length starts < nchunks + 1 then
    invalid_arg "split_chunk_order: starts";
  if nchunks > 1 && Array.length ids < len then
    invalid_arg "split_chunk_order: ids";
  if Array.length offs < len then invalid_arg "split_chunk_order: offs";
  let total = Array.unsafe_get starts nchunks in
  let ok = ref true in
  if nchunks = 1 then begin
    let k = ref 0 in
    while !ok && !k < len do
      let r = Array.unsafe_get order (base + !k) in
      if r < 0 || r >= total then ok := false
      else begin
        Array.unsafe_set offs !k r;
        incr k
      end
    done
  end
  else if uniform_shift >= 0 then begin
    let mask = uniform - 1 in
    let k = ref 0 in
    while !ok && !k < len do
      let r = Array.unsafe_get order (base + !k) in
      if r < 0 || r >= total then ok := false
      else begin
        Array.unsafe_set ids !k (r lsr uniform_shift);
        Array.unsafe_set offs !k (r land mask);
        incr k
      end
    done
  end
  else if uniform > 0 then begin
    let k = ref 0 in
    while !ok && !k < len do
      let r = Array.unsafe_get order (base + !k) in
      if r < 0 || r >= total then ok := false
      else begin
        let c = r / uniform in
        Array.unsafe_set ids !k c;
        Array.unsafe_set offs !k (r - (c * uniform));
        incr k
      end
    done
  end
  else begin
    let k = ref 0 in
    while !ok && !k < len do
      let r = Array.unsafe_get order (base + !k) in
      if r < 0 || r >= total then ok := false
      else begin
        let lo = ref 0 and hi = ref (nchunks - 1) in
        while !lo < !hi do
          let mid = (!lo + !hi + 1) lsr 1 in
          if Array.unsafe_get starts mid <= r then lo := mid else hi := mid - 1
        done;
        let c = !lo in
        Array.unsafe_set ids !k c;
        Array.unsafe_set offs !k (r - Array.unsafe_get starts c);
        incr k
      end
    done
  end;
  !ok

let split_chunk_order_i32 ~(order : Engine_buffer.int32s) ~base ~len
    ~(starts : int array) ~nchunks ~uniform_shift ~uniform ~(ids : int array)
    ~(offs : int array) =
  if base < 0 || len < 0 || base + len > A.dim order then
    invalid_arg "split_chunk_order_i32: order range";
  if nchunks < 1 || Array.length starts < nchunks + 1 then
    invalid_arg "split_chunk_order_i32: starts";
  if nchunks > 1 && Array.length ids < len then
    invalid_arg "split_chunk_order_i32: ids";
  if Array.length offs < len then invalid_arg "split_chunk_order_i32: offs";
  let total = Array.unsafe_get starts nchunks in
  let ok = ref true in
  if nchunks = 1 then begin
    let k = ref 0 in
    while !ok && !k < len do
      let r = Int32.to_int (A.unsafe_get order (base + !k)) in
      if r < 0 || r >= total then ok := false
      else begin
        Array.unsafe_set offs !k r;
        incr k
      end
    done
  end
  else if uniform_shift >= 0 then begin
    let mask = uniform - 1 in
    let k = ref 0 in
    while !ok && !k < len do
      let r = Int32.to_int (A.unsafe_get order (base + !k)) in
      if r < 0 || r >= total then ok := false
      else begin
        Array.unsafe_set ids !k (r lsr uniform_shift);
        Array.unsafe_set offs !k (r land mask);
        incr k
      end
    done
  end
  else if uniform > 0 then begin
    let k = ref 0 in
    while !ok && !k < len do
      let r = Int32.to_int (A.unsafe_get order (base + !k)) in
      if r < 0 || r >= total then ok := false
      else begin
        let c = r / uniform in
        Array.unsafe_set ids !k c;
        Array.unsafe_set offs !k (r - (c * uniform));
        incr k
      end
    done
  end
  else begin
    let k = ref 0 in
    while !ok && !k < len do
      let r = Int32.to_int (A.unsafe_get order (base + !k)) in
      if r < 0 || r >= total then ok := false
      else begin
        let lo = ref 0 and hi = ref (nchunks - 1) in
        while !lo < !hi do
          let mid = (!lo + !hi + 1) lsr 1 in
          if Array.unsafe_get starts mid <= r then lo := mid else hi := mid - 1
        done;
        let c = !lo in
        Array.unsafe_set ids !k c;
        Array.unsafe_set offs !k (r - Array.unsafe_get starts c);
        incr k
      end
    done
  end;
  !ok

let merge_semi_anti ~(lx64 : Engine_buffer.int64s)
    ~(lx32 : Engine_buffer.int32s) ~lx_is_i64 ~(sel : Engine_buffer.int32s)
    ~has_sel ~nrows ~(rx64 : Engine_buffer.int64s)
    ~(rx32 : Engine_buffer.int32s) ~rx_is_i64 ~base ~lim ~semi
    ~(out_sel : Engine_buffer.int32s) ~(state : int array) =
  let[@inline always] row_of idx =
    if has_sel then Int32.to_int (A.unsafe_get sel idx) else idx
  in
  let[@inline always] lv_of row =
    if lx_is_i64 then Int64.to_int (A.unsafe_get lx64 row)
    else Int32.to_int (A.unsafe_get lx32 row)
  in
  let[@inline always] rv_of idx =
    if rx_is_i64 then Int64.to_int (A.unsafe_get rx64 idx)
    else Int32.to_int (A.unsafe_get rx32 idx)
  in
  let i = ref state.(0) and cur_lo = ref state.(1) in
  let hp = ref (state.(2) <> 0)
  and pv = ref state.(3)
  and pm = ref (state.(4) <> 0) in
  let out_n = ref state.(5) in
  let cont = ref true in
  while !cont && !i < nrows do
    let row = row_of !i in
    let lv = lv_of row in
    if !hp && !pv = lv then begin
      if Bool.equal !pm semi then begin
        A.unsafe_set out_sel !out_n (Int32.of_int row);
        incr out_n
      end;
      incr i
    end
    else begin
      let p = ref !cur_lo in
      if !p < lim && rv_of (!p - base) < lv then begin
        let step = ref 1 in
        while !p < lim && rv_of (!p - base) < lv do
          let nxt = !p + !step in
          if nxt < lim && rv_of (nxt - base) < lv then begin
            p := nxt;
            step := !step lsl 1
          end
          else begin
            let a = ref (!p + 1) and b = ref (min lim nxt) in
            while !a < !b do
              let mid = (!a + !b) lsr 1 in
              if rv_of (mid - base) < lv then a := mid + 1 else b := mid
            done;
            p := !a
          end
        done
      end;
      cur_lo := !p;
      if !p < lim then begin
        let matched = rv_of (!p - base) = lv in
        hp := true;
        pv := lv;
        pm := matched;
        if Bool.equal matched semi then begin
          A.unsafe_set out_sel !out_n (Int32.of_int row);
          incr out_n
        end;
        incr i
      end
      else cont := false
    end
  done;
  state.(0) <- !i;
  state.(1) <- !cur_lo;
  state.(2) <- (if !hp then 1 else 0);
  state.(3) <- !pv;
  state.(4) <- (if !pm then 1 else 0);
  state.(5) <- !out_n

let merge_inner_left ~(lx64 : Engine_buffer.int64s)
    ~(lx32 : Engine_buffer.int32s) ~lx_is_i64 ~(sel : Engine_buffer.int32s)
    ~has_sel ~nrows ~(rx64 : Engine_buffer.int64s)
    ~(rx32 : Engine_buffer.int32s) ~rx_is_i64 ~base ~lim ~is_left
    ~(lrows : int array) ~(rrows : int array) ~(state : int array) =
  let cap = min (Array.length lrows) (Array.length rrows) in
  let[@inline always] row_of idx =
    if has_sel then Int32.to_int (A.unsafe_get sel idx) else idx
  in
  let[@inline always] lv_of row =
    if lx_is_i64 then Int64.to_int (A.unsafe_get lx64 row)
    else Int32.to_int (A.unsafe_get lx32 row)
  in
  let[@inline always] rv_of idx =
    if rx_is_i64 then Int64.to_int (A.unsafe_get rx64 idx)
    else Int32.to_int (A.unsafe_get rx32 idx)
  in
  let i = ref state.(0) and cur_lo = ref state.(1) in
  let cur_rs = ref state.(2) and cur_re = ref state.(3) in
  let hp = ref (state.(4) <> 0)
  and pv = ref state.(5)
  and out_n = ref state.(6) in
  let need = ref 0 and reason = ref 0 in
  while !reason = 0 && !i < nrows do
    let row = row_of !i in
    let lv = lv_of row in
    if !hp && !pv = lv then begin
      let rs = !cur_rs and re = !cur_re in
      if re > rs then begin
        let cnt = re - rs in
        if !out_n + cnt > cap then begin
          need := cnt;
          reason := 1
        end
        else begin
          for j = rs to re - 1 do
            Array.unsafe_set lrows !out_n row;
            Array.unsafe_set rrows !out_n j;
            incr out_n
          done;
          incr i
        end
      end
      else if is_left then
        begin if !out_n + 1 > cap then begin
          need := 1;
          reason := 1
        end
        else begin
          Array.unsafe_set lrows !out_n row;
          Array.unsafe_set rrows !out_n (-1);
          incr out_n;
          incr i
        end
        end
      else incr i
    end
    else begin
      let p = ref !cur_lo in
      if !p < lim && rv_of (!p - base) < lv then begin
        let step = ref 1 in
        while !p < lim && rv_of (!p - base) < lv do
          let nxt = !p + !step in
          if nxt < lim && rv_of (nxt - base) < lv then begin
            p := nxt;
            step := !step lsl 1
          end
          else begin
            let a = ref (!p + 1) and b = ref (min lim nxt) in
            while !a < !b do
              let mid = (!a + !b) lsr 1 in
              if rv_of (mid - base) < lv then a := mid + 1 else b := mid
            done;
            p := !a
          end
        done
      end;
      cur_lo := !p;
      if !p >= lim then reason := 3
      else if rv_of (!p - base) = lv then begin
        let q = ref (!p + 1) in
        while !q < lim && rv_of (!q - base) = lv do
          incr q
        done;
        if !q < lim then begin
          let cnt = !q - !p in
          cur_rs := !p;
          cur_re := !q;
          hp := true;
          pv := lv;
          if !out_n + cnt > cap then begin
            need := cnt;
            reason := 1
          end
          else begin
            for j = !p to !q - 1 do
              Array.unsafe_set lrows !out_n row;
              Array.unsafe_set rrows !out_n j;
              incr out_n
            done;
            incr i
          end
        end
        else reason := 2
      end
      else begin
        cur_rs := !p;
        cur_re := !p;
        hp := true;
        pv := lv;
        if is_left then
          begin if !out_n + 1 > cap then begin
            need := 1;
            reason := 1
          end
          else begin
            Array.unsafe_set lrows !out_n row;
            Array.unsafe_set rrows !out_n (-1);
            incr out_n;
            incr i
          end
          end
        else incr i
      end
    end
  done;
  state.(0) <- !i;
  state.(1) <- !cur_lo;
  state.(2) <- !cur_rs;
  state.(3) <- !cur_re;
  state.(4) <- (if !hp then 1 else 0);
  state.(5) <- !pv;
  state.(6) <- !out_n;
  state.(7) <- !need;
  !reason

let blit_f32_to_bytes
    (src : (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t)
    dst ~off =
  let n = A.dim src in
  if off < 0 || off + (4 * n) > Bytes.length dst then
    invalid_arg "blit_f32_to_bytes: range";
  for i = 0 to n - 1 do
    Bytes.set_int32_le dst
      (off + (4 * i))
      (Int32.bits_of_float (A.unsafe_get src i))
  done

let blit_i32_to_bytes
    (src : (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t) dst
    ~off =
  let n = A.dim src in
  if off < 0 || off + (4 * n) > Bytes.length dst then
    invalid_arg "blit_i32_to_bytes: range";
  for i = 0 to n - 1 do
    Bytes.set_int32_le dst (off + (4 * i)) (A.unsafe_get src i)
  done

let blit_f64_to_bytes
    (src : (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t)
    dst ~off =
  let n = A.dim src in
  if off < 0 || off + (8 * n) > Bytes.length dst then
    invalid_arg "blit_f64_to_bytes: range";
  for i = 0 to n - 1 do
    Bytes.set_int64_le dst
      (off + (8 * i))
      (Int64.bits_of_float (A.unsafe_get src i))
  done

let cksum_v2_seeds =
  [|
    0x9e37_79b1_85eb_ca87L;
    0xc2b2_ae3d_27d4_eb4fL;
    0x1656_67b1_9e37_79f9L;
    0x85eb_ca77_c2b2_ae63L;
    0x27d4_eb2f_1656_67c5L;
    0x94d0_49bb_1331_11ebL;
    0xbf58_476d_1ce4_e5b9L;
    0x4bf2_9ce4_8422_2325L;
  |]

let[@inline always] cksum_v2_step a w =
  let x = Int64.logxor w a in
  let prod =
    Int64.mul (Int64.logand x 0xffff_ffffL) (Int64.shift_right_logical x 32)
  in
  let rot =
    Int64.logor (Int64.shift_left w 32) (Int64.shift_right_logical w 32)
  in
  Int64.add (Int64.add a rot) prod

let checksum_v2_int64 (words : Engine_buffer.int64s) ~pos ~len =
  Engine_buffer.check_range words ~pos ~len;
  let a0 = ref cksum_v2_seeds.(0)
  and a1 = ref cksum_v2_seeds.(1)
  and a2 = ref cksum_v2_seeds.(2)
  and a3 = ref cksum_v2_seeds.(3)
  and a4 = ref cksum_v2_seeds.(4)
  and a5 = ref cksum_v2_seeds.(5)
  and a6 = ref cksum_v2_seeds.(6)
  and a7 = ref cksum_v2_seeds.(7) in
  let i = ref 0 in
  while !i + 8 <= len do
    let p = pos + !i in
    a0 := cksum_v2_step !a0 (A.unsafe_get words p);
    a1 := cksum_v2_step !a1 (A.unsafe_get words (p + 1));
    a2 := cksum_v2_step !a2 (A.unsafe_get words (p + 2));
    a3 := cksum_v2_step !a3 (A.unsafe_get words (p + 3));
    a4 := cksum_v2_step !a4 (A.unsafe_get words (p + 4));
    a5 := cksum_v2_step !a5 (A.unsafe_get words (p + 5));
    a6 := cksum_v2_step !a6 (A.unsafe_get words (p + 6));
    a7 := cksum_v2_step !a7 (A.unsafe_get words (p + 7));
    i := !i + 8
  done;
  let acc = [| !a0; !a1; !a2; !a3; !a4; !a5; !a6; !a7 |] in
  let j = ref 0 in
  while !i < len do
    let idx = !j in
    acc.(idx) <- cksum_v2_step acc.(idx) (A.unsafe_get words (pos + !i));
    incr i;
    incr j
  done;
  let p1 = 0x9e37_79b1_85eb_ca87L
  and p2 = 0xc2b2_ae3d_27d4_eb4fL
  and p3 = 0x1656_67b1_9e37_79f9L
  and p4 = 0x94d0_49bb_1331_11ebL in
  let h =
    ref (Int64.logxor (Int64.mul (Int64.of_int len) p1) 0x4bf2_9ce4_8422_2325L)
  in
  for k = 0 to 7 do
    let a = acc.(k) in
    let m = Int64.mul (Int64.logxor a (Int64.shift_right_logical a 33)) p2 in
    h := Int64.mul (Int64.logxor !h m) p3
  done;
  let x = !h in
  let x = Int64.mul (Int64.logxor x (Int64.shift_right_logical x 33)) p4 in
  let x = Int64.mul (Int64.logxor x (Int64.shift_right_logical x 29)) p1 in
  let x = Int64.logxor x (Int64.shift_right_logical x 32) in
  Int64.to_int (Int64.logand x 0x3fff_ffff_ffff_ffffL)

let merge_drain1 ~k ~batch_size ~k0_mode ~(k0_i64 : Engine_buffer.int64s array)
    ~(k0_i32 : Engine_buffer.int32s array) ~k0_is32 ~src_pos ~src_len ~alive
    ~tree ~cur_k0 ~buf_src ~buf_row ~state =
  let stop_on_tie = k0_mode land 4 <> 0 in
  let m0 = k0_mode land 3 in
  let rec up w kw node =
    if node >= 1 then
      let other = Array.unsafe_get tree node in
      let ko = Array.unsafe_get cur_k0 other in
      if stop_on_tie then
        if ko < kw then begin
          Array.unsafe_set tree node w;
          up other ko (node lsr 1)
        end
        else if ko = kw && Array.unsafe_get alive other then (w, node)
        else up w kw (node lsr 1)
      else if ko < kw || (ko = kw && other < w && Array.unsafe_get alive other)
      then begin
        Array.unsafe_set tree node w;
        up other ko (node lsr 1)
      end
      else up w kw (node lsr 1)
    else (w, 0)
  in
  let rec loop w bn bsrc =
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
      let kw =
        if m0 = 1 || (m0 <> 0 && Array.unsafe_get k0_is32 w) then
          Int32.to_int (A.unsafe_get (Array.unsafe_get k0_i32 w) p')
        else Int64.to_int (A.unsafe_get (Array.unsafe_get k0_i64 w) p')
      in
      Array.unsafe_set cur_k0 w kw;
      let w', rnode = up w kw ((w + k) lsr 1) in
      if rnode > 0 then begin
        state.(0) <- w';
        state.(1) <- bn';
        state.(2) <- bsrc;
        state.(3) <- rnode
      end
      else if bn' < batch_size then loop w' bn' bsrc
      else begin
        state.(0) <- w';
        state.(1) <- bn';
        state.(2) <- bsrc;
        if stop_on_tie then state.(3) <- 0
      end
    end
    else begin
      state.(0) <- w;
      state.(1) <- bn';
      state.(2) <- bsrc;
      if stop_on_tie then state.(3) <- 0
    end
  in
  loop state.(0) state.(1) state.(2)

let merge_drain2 ~k ~batch_size ~k0_mode ~k1_mode
    ~(k0_i64 : Engine_buffer.int64s array)
    ~(k0_i32 : Engine_buffer.int32s array) ~k0_is32
    ~(k1_i64 : Engine_buffer.int64s array)
    ~(k1_i32 : Engine_buffer.int32s array) ~k1_is32 ~src_pos ~src_len ~alive
    ~tree ~cur_k0 ~cur_k1 ~buf_src ~buf_row ~state =
  let stop_on_tie = k0_mode land 4 <> 0 in
  let m0 = k0_mode land 3 in
  let rec up w kw0 kw1 node =
    if node >= 1 then
      let other = Array.unsafe_get tree node in
      let ko0 = Array.unsafe_get cur_k0 other in
      if ko0 < kw0 then begin
        Array.unsafe_set tree node w;
        up other ko0 (Array.unsafe_get cur_k1 other) (node lsr 1)
      end
      else if ko0 = kw0 && Array.unsafe_get alive other then
        let ko1 = Array.unsafe_get cur_k1 other in
        if stop_on_tie then
          if ko1 < kw1 then begin
            Array.unsafe_set tree node w;
            up other ko0 ko1 (node lsr 1)
          end
          else if ko1 = kw1 then (w, node)
          else up w kw0 kw1 (node lsr 1)
        else if ko1 < kw1 || (ko1 = kw1 && other < w) then begin
          Array.unsafe_set tree node w;
          up other ko0 ko1 (node lsr 1)
        end
        else up w kw0 kw1 (node lsr 1)
      else up w kw0 kw1 (node lsr 1)
    else (w, 0)
  in
  let rec loop w bn bsrc =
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
      let kw0 =
        if m0 = 1 || (m0 <> 0 && Array.unsafe_get k0_is32 w) then
          Int32.to_int (A.unsafe_get (Array.unsafe_get k0_i32 w) p')
        else Int64.to_int (A.unsafe_get (Array.unsafe_get k0_i64 w) p')
      in
      let kw1 =
        if k1_mode = 1 || (k1_mode <> 0 && Array.unsafe_get k1_is32 w) then
          Int32.to_int (A.unsafe_get (Array.unsafe_get k1_i32 w) p')
        else Int64.to_int (A.unsafe_get (Array.unsafe_get k1_i64 w) p')
      in
      Array.unsafe_set cur_k0 w kw0;
      Array.unsafe_set cur_k1 w kw1;
      let w', rnode = up w kw0 kw1 ((w + k) lsr 1) in
      if rnode > 0 then begin
        state.(0) <- w';
        state.(1) <- bn';
        state.(2) <- bsrc;
        state.(3) <- rnode
      end
      else if bn' < batch_size then loop w' bn' bsrc
      else begin
        state.(0) <- w';
        state.(1) <- bn';
        state.(2) <- bsrc;
        if stop_on_tie then state.(3) <- 0
      end
    end
    else begin
      state.(0) <- w;
      state.(1) <- bn';
      state.(2) <- bsrc;
      if stop_on_tie then state.(3) <- 0
    end
  in
  loop state.(0) state.(1) state.(2)

let bit_width_norm x =
  let rec go x n =
    if Int64.equal x 0L then n else go (Int64.shift_right_logical x 1) (n + 1)
  in
  go x 0

let normalize_i64 ~(src : Engine_buffer.int64s)
    ~(valid : Engine_buffer.uint8s option) ~len ~(dst : Engine_buffer.int64s) =
  let ok i =
    match valid with None -> true | Some v -> A.unsafe_get v i <> 0
  in
  let mn = ref max_int and mx = ref min_int and any = ref false in
  for i = 0 to len - 1 do
    if ok i then begin
      let v = Int64.to_int (A.unsafe_get src i) in
      any := true;
      if v < !mn then mn := v;
      if v > !mx then mx := v
    end
  done;
  let nulls = if Option.is_none valid then 0L else 1L in
  if not !any then begin
    for i = 0 to len - 1 do
      A.unsafe_set dst i 0L
    done;
    0
  end
  else begin
    let base = Int64.of_int !mn in
    for i = 0 to len - 1 do
      A.unsafe_set dst i
        (if ok i then
           Int64.add
             (Int64.sub (Int64.of_int (Int64.to_int (A.unsafe_get src i))) base)
             nulls
         else 0L)
    done;
    bit_width_norm (Int64.add (Int64.sub (Int64.of_int !mx) base) nulls)
  end

let normalize_i32 ~(src : Engine_buffer.int32s)
    ~(valid : Engine_buffer.uint8s option) ~len ~(dst : Engine_buffer.int64s) =
  let ok i =
    match valid with None -> true | Some v -> A.unsafe_get v i <> 0
  in
  let mn = ref max_int and mx = ref min_int and any = ref false in
  for i = 0 to len - 1 do
    if ok i then begin
      let v = Int32.to_int (A.unsafe_get src i) in
      any := true;
      if v < !mn then mn := v;
      if v > !mx then mx := v
    end
  done;
  let nulls = if Option.is_none valid then 0L else 1L in
  if not !any then begin
    for i = 0 to len - 1 do
      A.unsafe_set dst i 0L
    done;
    0
  end
  else begin
    let base = Int64.of_int !mn in
    for i = 0 to len - 1 do
      A.unsafe_set dst i
        (if ok i then
           Int64.add
             (Int64.sub (Int64.of_int32 (A.unsafe_get src i)) base)
             nulls
         else 0L)
    done;
    bit_width_norm (Int64.add (Int64.sub (Int64.of_int !mx) base) nulls)
  end

let run_starts_i64 ~(src : Engine_buffer.int64s) ~len ~out =
  if len <= 0 then 0
  else begin
    Array.unsafe_set out 0 0;
    let count = ref 1 in
    for i = 1 to len - 1 do
      if not (Int64.equal (A.unsafe_get src (i - 1)) (A.unsafe_get src i)) then begin
        Array.unsafe_set out !count i;
        incr count
      end
    done;
    !count
  end

let run_starts_i32 ~(src : Engine_buffer.int32s) ~len ~out =
  if len <= 0 then 0
  else begin
    Array.unsafe_set out 0 0;
    let count = ref 1 in
    for i = 1 to len - 1 do
      if not (Int32.equal (A.unsafe_get src (i - 1)) (A.unsafe_get src i)) then begin
        Array.unsafe_set out !count i;
        incr count
      end
    done;
    !count
  end

let shift_offsets_i64 ~(src : Engine_buffer.int64s) ~pos
    ~(dst : Engine_buffer.int64s) ~dpos ~len ~shift =
  for k = 0 to len - 1 do
    A.unsafe_set dst (dpos + k) (Int64.add (A.unsafe_get src (pos + k)) shift)
  done

let widen_i32_to_i64 ~(src : Engine_buffer.int32s) ~pos
    ~(dst : Engine_buffer.int64s) ~dpos ~len =
  for k = 0 to len - 1 do
    A.unsafe_set dst (dpos + k) (Int64.of_int32 (A.unsafe_get src (pos + k)))
  done

let rice32_encode_zigzag_len (values : int array) (n : int) : string =
  if n < 0 || n > Array.length values then
    invalid_arg "rice32_encode_zigzag_len";
  let cap = 16 in
  let bit_length_loop v =
    let n = ref 0 and x = ref v in
    if !x lsr 16 <> 0 then begin
      n := 16;
      x := !x lsr 16
    end;
    while !x <> 0 do
      incr n;
      x := !x lsr 1
    done;
    !n
  in
  let byte_length = Array.init 256 bit_length_loop in
  let bit_length v =
    if v < 0x100 then Array.unsafe_get byte_length v
    else if v < 0x10000 then 8 + Array.unsafe_get byte_length (v lsr 8)
    else if v < 0x1000000 then 16 + Array.unsafe_get byte_length (v lsr 16)
    else 24 + Array.unsafe_get byte_length (v lsr 24)
  in
  let cost a m k limit =
    let bits = ref (((m * k) + 7) land lnot 7) and i = ref 0 in
    while !i < m && !bits <= limit do
      let q = Array.unsafe_get a !i lsr k in
      bits :=
        !bits + if q < cap then q + 1 else cap + 1 + 6 + bit_length (q - cap);
      incr i
    done;
    !bits
  in
  let put_bits buf cur nbits v n =
    let mask = if n >= 32 then 0xffff_ffff else (1 lsl n) - 1 in
    cur := !cur lor ((v land mask) lsl !nbits);
    nbits := !nbits + n;
    while !nbits >= 8 do
      Buffer.add_uint8 buf (!cur land 0xff);
      cur := !cur lsr 8;
      nbits := !nbits - 8
    done
  in
  let flush_bits buf cur nbits =
    if !nbits > 0 then begin
      Buffer.add_uint8 buf !cur;
      cur := 0;
      nbits := 0
    end
  in
  let unary = Buffer.create ((n / 2) + 16) in
  let blocks = Buffer.create ((2 * n) + 16) in
  let esc = Buffer.create 16 in
  let u_cur = ref 0 and u_nbits = ref 0 in
  let e_cur = ref 0 and e_nbits = ref 0 in
  let blk = Array.make 32 0 in
  let first = ref 0 in
  while !first < n do
    let m = Int.min 32 (n - !first) in
    let o = ref 0 in
    for j = 0 to m - 1 do
      let d = Array.unsafe_get values (!first + j) in
      if d < -(1 lsl 31) || d >= 1 lsl 31 then
        invalid_arg "Bp32.zigzag32: outside the i32 range";
      let z = if d >= 0 then d lsl 1 else (-d lsl 1) - 1 in
      Array.unsafe_set blk j z;
      o := !o lor z
    done;
    let w = bit_length !o in
    let best = ref 0 and best_bits = ref max_int in
    for k = 0 to w do
      let c = cost blk m k (!best_bits - 1) in
      if c < !best_bits then begin
        best := k;
        best_bits := c
      end
    done;
    let k = !best in
    let b_cur = ref 0 and b_nbits = ref 0 in
    Buffer.add_uint8 blocks k;
    let mask = if k >= 32 then 0xffff_ffff else (1 lsl k) - 1 in
    for j = 0 to m - 1 do
      let v = Array.unsafe_get blk j in
      let q = v lsr k in
      if k > 0 then put_bits blocks b_cur b_nbits (v land mask) k;
      let c = Int.min q cap in
      put_bits unary u_cur u_nbits (1 lsl c) (c + 1);
      if q >= cap then begin
        let d = q - cap in
        let l = bit_length d in
        put_bits esc e_cur e_nbits l 6;
        if l > 0 then put_bits esc e_cur e_nbits d l
      end
    done;
    flush_bits blocks b_cur b_nbits;
    first := !first + m
  done;
  flush_bits unary u_cur u_nbits;
  flush_bits esc e_cur e_nbits;
  let ulen = Buffer.length unary in
  let out =
    Buffer.create (10 + ulen + Buffer.length blocks + Buffer.length esc)
  in
  let u = ref ulen in
  let cont = ref true in
  while !cont do
    let b = !u land 0x7f in
    u := !u lsr 7;
    if !u = 0 then begin
      Buffer.add_uint8 out b;
      cont := false
    end
    else Buffer.add_uint8 out (b lor 0x80)
  done;
  Buffer.add_buffer out unary;
  Buffer.add_buffer out blocks;
  Buffer.add_buffer out esc;
  Buffer.contents out

let rice32_encode_zigzag values =
  rice32_encode_zigzag_len values (Array.length values)

let dict_probe_batch ~base_data ~base_ends ~base ~tail_data ~tail_ends ~slots
    ~src_data ~src_ends ~src_ids ~len ~out_codes =
  for k = 0 to len - 1 do
    let sc = Int32.to_int (A.unsafe_get src_ids k) in
    let o =
      if sc = 0 then 0 else Int64.to_int (A.unsafe_get src_ends (sc - 1))
    in
    let e = Int64.to_int (A.unsafe_get src_ends sc) in
    let r =
      dict_probe_chars ~base_data ~base_ends ~base ~tail_data ~tail_ends ~slots
        src_data ~pos:o ~len:(e - o)
    in
    A.unsafe_set out_codes k (Int32.of_int r)
  done

let dict_collect_misses ~src_codes ~valid ~pos ~len ~remap ~out_uniq =
  let rlen = A.dim remap in
  let nu = ref 0 in
  (match valid with
  | None ->
      for k = 0 to len - 1 do
        let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
        if sc >= 0 && sc < rlen && Int32.equal (A.unsafe_get remap sc) (-1l)
        then begin
          A.unsafe_set remap sc (-2l);
          A.unsafe_set out_uniq !nu (Int32.of_int sc);
          incr nu
        end
      done
  | Some v ->
      for k = 0 to len - 1 do
        if A.unsafe_get v (pos + k) <> 0 then begin
          let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
          if sc >= 0 && sc < rlen && Int32.equal (A.unsafe_get remap sc) (-1l)
          then begin
            A.unsafe_set remap sc (-2l);
            A.unsafe_set out_uniq !nu (Int32.of_int sc);
            incr nu
          end
        end
      done);
  !nu

let dict_remap_codes ~src_codes ~valid ~pos ~dst_codes ~dpos ~len ~remap =
  let rlen = A.dim remap in
  match valid with
  | None ->
      let rec loop k =
        if k >= len then len
        else
          let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
          if sc >= 0 && sc < rlen then begin
            let dc = A.unsafe_get remap sc in
            if Int32.compare dc 0l >= 0 then begin
              A.unsafe_set dst_codes (dpos + k) dc;
              loop (k + 1)
            end
            else k
          end
          else k
      in
      loop 0
  | Some v ->
      let rec loop k =
        if k >= len then len
        else if A.unsafe_get v (pos + k) = 0 then begin
          A.unsafe_set dst_codes (dpos + k) 0l;
          loop (k + 1)
        end
        else
          let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
          if sc >= 0 && sc < rlen then begin
            let dc = A.unsafe_get remap sc in
            if Int32.compare dc 0l >= 0 then begin
              A.unsafe_set dst_codes (dpos + k) dc;
              loop (k + 1)
            end
            else k
          end
          else k
      in
      loop 0

let csr_add_degrees ~tails ~len ~deg =
  Engine_buffer.check_range tails ~pos:0 ~len;
  for i = 0 to len - 1 do
    let u = Int32.to_int (A.unsafe_get tails i) land 0xFFFF_FFFF in
    A.unsafe_set deg u (Int32.succ (A.unsafe_get deg u))
  done

let csr_scatter_arcs ~tails ~heads ~lengths ~arc_edges ~w_flat ~w_stride ~np
    ~len ~first_out ~cursor ~out_head ~out_length ~out_arc_edge
    ~(out_metrics : Engine_buffer.int32s Chunk_ptrs.t) =
  Engine_buffer.check_range tails ~pos:0 ~len;
  let mbufs = out_metrics.bufs in
  for i = 0 to len - 1 do
    let u = Int32.to_int (A.unsafe_get tails i) land 0xFFFF_FFFF in
    let k = Int32.to_int (A.unsafe_get cursor u) land 0xFFFF_FFFF in
    A.unsafe_set cursor u (Int32.of_int (k + 1));
    let a = Int64.to_int (A.unsafe_get first_out u) + k in
    A.unsafe_set out_head a (A.unsafe_get heads i);
    A.unsafe_set out_length a (A.unsafe_get lengths i);
    if A.dim out_arc_edge > 0 then
      A.unsafe_set out_arc_edge a (A.unsafe_get arc_edges i);
    for p = 0 to np - 1 do
      A.unsafe_set (Array.unsafe_get mbufs p) a
        (A.unsafe_get w_flat ((p * w_stride) + i))
    done
  done

let csr_sort_tails ~u_start ~u_end ~first_out ~arc_edge ~head ~length
    ~(out_metrics : Engine_buffer.int32s Chunk_ptrs.t) =
  let mbufs = out_metrics.bufs in
  let np = Array.length mbufs in
  let u32 x = Int32.to_int x land 0xFFFF_FFFF in
  let saved_m = Array.make np 0l in
  for u = u_start to u_end - 1 do
    let lo = Int64.to_int (A.unsafe_get first_out u) in
    let hi = Int64.to_int (A.unsafe_get first_out (u + 1)) in
    for i = lo + 1 to hi - 1 do
      let ki = A.unsafe_get arc_edge i in
      let ku = u32 ki in
      if u32 (A.unsafe_get arc_edge (i - 1)) > ku then begin
        let hv = A.unsafe_get head i in
        let lv = A.unsafe_get length i in
        for p = 0 to np - 1 do
          Array.unsafe_set saved_m p (A.unsafe_get (Array.unsafe_get mbufs p) i)
        done;
        let j = ref i in
        while !j > lo && u32 (A.unsafe_get arc_edge (!j - 1)) > ku do
          A.unsafe_set arc_edge !j (A.unsafe_get arc_edge (!j - 1));
          A.unsafe_set head !j (A.unsafe_get head (!j - 1));
          A.unsafe_set length !j (A.unsafe_get length (!j - 1));
          for p = 0 to np - 1 do
            let mp = Array.unsafe_get mbufs p in
            A.unsafe_set mp !j (A.unsafe_get mp (!j - 1))
          done;
          decr j
        done;
        A.unsafe_set arc_edge !j ki;
        A.unsafe_set head !j hv;
        A.unsafe_set length !j lv;
        for p = 0 to np - 1 do
          A.unsafe_set (Array.unsafe_get mbufs p) !j
            (Array.unsafe_get saved_m p)
        done
      end
    done
  done

let pbf_sort_tags ~sdata ~soffs ~ns ~offsets ~keys ~vals =
  let total = A.dim keys in
  let n = A.dim offsets - 1 in
  if total > 1 && n > 0 && ns > 0 then begin
    let get32 a i = Int32.to_int (A.unsafe_get a i) in
    let cmp_id a b =
      let sa = get32 soffs a and la = get32 soffs (a + 1) - get32 soffs a in
      let sb = get32 soffs b and lb = get32 soffs (b + 1) - get32 soffs b in
      let m = min la lb in
      let i = ref 0 in
      while
        !i < m
        && Char.equal
             (String.unsafe_get sdata (sa + !i))
             (String.unsafe_get sdata (sb + !i))
      do
        incr i
      done;
      if !i = m then Int.compare la lb
      else
        Char.compare
          (String.unsafe_get sdata (sa + !i))
          (String.unsafe_get sdata (sb + !i))
    in
    let ranks = Array.make ns (-1) in
    let uniq = ref [] in
    for k = 0 to total - 1 do
      let kid = get32 keys k in
      if ranks.(kid) < 0 then begin
        ranks.(kid) <- 0;
        uniq := kid :: !uniq
      end
    done;
    let sorted = Array.of_list !uniq in
    let nk = Array.length sorted in
    if nk > 1 then begin
      Array.sort cmp_id sorted;
      let r = ref 0 in
      ranks.(sorted.(0)) <- 0;
      for i = 1 to nk - 1 do
        if cmp_id sorted.(i) sorted.(i - 1) <> 0 then incr r;
        ranks.(sorted.(i)) <- !r
      done;
      if !r > 0 then
        for i = 0 to n - 1 do
          let lo = get32 offsets i and hi = get32 offsets (i + 1) in
          for a = lo + 1 to hi - 1 do
            let ka = A.unsafe_get keys a in
            let ra = ranks.(Int32.to_int ka) in
            let kprev = A.unsafe_get keys (a - 1) in
            if ranks.(Int32.to_int kprev) > ra then begin
              let va = A.unsafe_get vals a in
              A.unsafe_set keys a kprev;
              A.unsafe_set vals a (A.unsafe_get vals (a - 1));
              let j = ref (a - 2) in
              while
                !j >= lo && ranks.(Int32.to_int (A.unsafe_get keys !j)) > ra
              do
                A.unsafe_set keys (!j + 1) (A.unsafe_get keys !j);
                A.unsafe_set vals (!j + 1) (A.unsafe_get vals !j);
                decr j
              done;
              A.unsafe_set keys (!j + 1) ka;
              A.unsafe_set vals (!j + 1) va
            end
          done
        done
    end
  end

let zlib_deflate_raw ~fallback s = fallback s
