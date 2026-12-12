module B = Engine_buffer
module K = Engine_kernels.Active

let packed_words ~len ~width = ((len * width) + 63) / 64

let bit_width (v : int64) =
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

let min_max = K.min_max_int64
let min_max_i32 = K.min_max_int32
let delta_min_max = K.delta_min_max_int64
let pack = K.pack_int64
let pack_deltas = K.pack_deltas_int64
let unpack = K.unpack_int64
let prefix_sum = K.delta_decode_int64
let pack_bits = K.pack_bits
let unpack_bits = K.unpack_bits
let count_zero_bytes = K.count_zero_bytes
let checksum = K.checksum_int64
let checksum_v2 = K.checksum_v2_int64
