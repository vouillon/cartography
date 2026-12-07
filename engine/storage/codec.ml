module B = Engine_buffer
module K = Engine_kernels.Active

let packed_words ~len ~width = ((len * width) + 63) / 64

let bit_width v =
  let rec go v n =
    if Int64.equal v 0L then n else go (Int64.shift_right_logical v 1) (n + 1)
  in
  go v 0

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
