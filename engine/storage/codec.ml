module A = Bigarray.Array1
module B = Engine_buffer

(* Buffer parameters are annotated with their full types: without, accesses compile to
   generic, allocating C calls (caml_ba_get_N) instead of inline loads. *)

let packed_words ~len ~width = ((len * width) + 63) / 64

let bit_width v =
  let rec go v n =
    if Int64.equal v 0L then n else go (Int64.shift_right_logical v 1) (n + 1)
  in
  go v 0

let check name b ~pos ~len =
  try B.check_range b ~pos ~len
  with Invalid_argument msg -> invalid_arg (Printf.sprintf "Codec.%s: %s" name msg)

let min_max (x : B.int64s) ~pos ~len =
  check "min_max" x ~pos ~len;
  if len = 0 then invalid_arg "Codec.min_max: empty range";
  let mn = ref (A.unsafe_get x pos) and mx = ref (A.unsafe_get x pos) in
  for i = pos + 1 to pos + len - 1 do
    let v = A.unsafe_get x i in
    if Int64.compare v !mn < 0 then mn := v;
    if Int64.compare v !mx > 0 then mx := v
  done;
  (!mn, !mx)

let delta_min_max (x : B.int64s) ~pos ~len =
  check "delta_min_max" x ~pos ~len;
  if len < 2 then invalid_arg "Codec.delta_min_max: fewer than 2 elements";
  let d0 = Int64.sub (A.unsafe_get x (pos + 1)) (A.unsafe_get x pos) in
  let mn = ref d0 and mx = ref d0 in
  for i = pos + 1 to pos + len - 2 do
    let d = Int64.sub (A.unsafe_get x (i + 1)) (A.unsafe_get x i) in
    if Int64.compare d !mn < 0 then mn := d;
    if Int64.compare d !mx > 0 then mx := d
  done;
  (!mn, !mx)

let mask width = if width >= 64 then -1L else Int64.pred (Int64.shift_left 1L width)

(* Writes value [k] (already offset) into the zeroed words at [dst]. *)
let put (words : B.int64s) dst width k v =
  let bit = k * width in
  let w = dst + (bit lsr 6) and shift = bit land 63 in
  A.unsafe_set words w (Int64.logor (A.unsafe_get words w) (Int64.shift_left v shift));
  if shift + width > 64 then
    A.unsafe_set words (w + 1)
      (Int64.logor
         (A.unsafe_get words (w + 1))
         (Int64.shift_right_logical v (64 - shift)))

let zero (words : B.int64s) ~dst ~n =
  for i = dst to dst + n - 1 do
    A.unsafe_set words i 0L
  done

let pack (x : B.int64s) ~pos ~len ~base ~width (words : B.int64s) ~dst =
  if width < 0 || width > 64 then invalid_arg "Codec.pack: width";
  check "pack" x ~pos ~len;
  let n = packed_words ~len ~width in
  check "pack" words ~pos:dst ~len:n;
  zero words ~dst ~n;
  if width > 0 then begin
    let m = mask width in
    for k = 0 to len - 1 do
      put words dst width k (Int64.logand (Int64.sub (A.unsafe_get x (pos + k)) base) m)
    done
  end

let pack_deltas (x : B.int64s) ~pos ~len ~base ~width (words : B.int64s) ~dst =
  if width < 0 || width > 64 then invalid_arg "Codec.pack_deltas: width";
  check "pack_deltas" x ~pos ~len;
  let count = max 0 (len - 1) in
  let n = packed_words ~len:count ~width in
  check "pack_deltas" words ~pos:dst ~len:n;
  zero words ~dst ~n;
  if width > 0 then begin
    let m = mask width in
    for k = 0 to count - 1 do
      let d = Int64.sub (A.unsafe_get x (pos + k + 1)) (A.unsafe_get x (pos + k)) in
      put words dst width k (Int64.logand (Int64.sub d base) m)
    done
  end

let unpack (words : B.int64s) ~pos ~width ~base (out : B.int64s) ~dst ~len =
  if width < 0 || width > 64 then invalid_arg "Codec.unpack: width";
  check "unpack" words ~pos ~len:(packed_words ~len ~width);
  check "unpack" out ~pos:dst ~len;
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
          Int64.logor lo (Int64.shift_left (A.unsafe_get words (w + 1)) (64 - shift))
        else lo
      in
      A.unsafe_set out (dst + k) (Int64.add base (Int64.logand v m))
    done
  end

let prefix_sum (x : B.int64s) ~pos ~len =
  check "prefix_sum" x ~pos ~len;
  for i = pos + 1 to pos + len - 1 do
    A.unsafe_set x i (Int64.add (A.unsafe_get x i) (A.unsafe_get x (i - 1)))
  done

let pack_bits (bytes : B.uint8s) ~pos ~len (words : B.int64s) ~dst =
  check "pack_bits" bytes ~pos ~len;
  let n = packed_words ~len ~width:1 in
  check "pack_bits" words ~pos:dst ~len:n;
  zero words ~dst ~n;
  for k = 0 to len - 1 do
    if A.unsafe_get bytes (pos + k) <> 0 then begin
      let w = dst + (k lsr 6) in
      A.unsafe_set words w
        (Int64.logor (A.unsafe_get words w) (Int64.shift_left 1L (k land 63)))
    end
  done

let unpack_bits (words : B.int64s) ~pos (bytes : B.uint8s) ~dst ~len =
  check "unpack_bits" words ~pos ~len:(packed_words ~len ~width:1);
  check "unpack_bits" bytes ~pos:dst ~len;
  for k = 0 to len - 1 do
    let w = A.unsafe_get words (pos + (k lsr 6)) in
    A.unsafe_set bytes (dst + k)
      (Int64.to_int (Int64.logand (Int64.shift_right_logical w (k land 63)) 1L))
  done

let count_zero_bytes (bytes : B.uint8s) ~pos ~len =
  check "count_zero_bytes" bytes ~pos ~len;
  let n = ref 0 in
  for k = pos to pos + len - 1 do
    if A.unsafe_get bytes k = 0 then incr n
  done;
  !n

(* FNV-style mixing of both 32-bit halves of each word, on native ints. *)
let checksum (words : B.int64s) ~pos ~len =
  check "checksum" words ~pos ~len;
  let prime = 0x100000001b3 in
  let h = ref 0x4bf29ce484222325 in
  for i = pos to pos + len - 1 do
    let w = A.unsafe_get words i in
    h := !h lxor (Int64.to_int w land 0xffff_ffff) * prime;
    h := !h lxor Int64.to_int (Int64.shift_right_logical w 32) * prime
  done;
  !h land max_int
