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
    (tmp_keys : Engine_buffer.int64s) (tmp_idx : Engine_buffer.int32s) ~len ~bits =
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
          Int64.to_int (Int64.shift_right_logical k (p * digit_bits)) land (buckets - 1)
        in
        let c = (p * buckets) + d in
        Array.unsafe_set counts c (Array.unsafe_get counts c + 1)
      done
    done;
    let in_tmp = ref false in
    let first = A.unsafe_get keys 0 in
    for p = 0 to passes - 1 do
      let base = p * buckets and shift = p * digit_bits in
      let d0 = Int64.to_int (Int64.shift_right_logical first shift) land (buckets - 1) in
      if counts.(base + d0) <> len then begin
        let sum = ref 0 in
        for d = 0 to buckets - 1 do
          let c = counts.(base + d) in
          counts.(base + d) <- !sum;
          sum := !sum + c
        done;
        let sk, si, dk, di =
          if !in_tmp then (tmp_keys, tmp_idx, keys, idx) else (keys, idx, tmp_keys, tmp_idx)
        in
        for i = 0 to len - 1 do
          let k = A.unsafe_get sk i in
          let c = base + (Int64.to_int (Int64.shift_right_logical k shift) land (buckets - 1)) in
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
