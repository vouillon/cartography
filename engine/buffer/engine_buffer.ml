module A = Bigarray.Array1

type ('a, 'b) t = ('a, 'b, Bigarray.c_layout) A.t

type int32s = (int32, Bigarray.int32_elt) t
type int64s = (int64, Bigarray.int64_elt) t
type uint8s = (int, Bigarray.int8_unsigned_elt) t
type float64s = (float, Bigarray.float64_elt) t

let int32 = Bigarray.int32
let int64 = Bigarray.int64
let uint8 = Bigarray.int8_unsigned
let float64 = Bigarray.float64
let create kind n = A.create kind Bigarray.c_layout n
let init kind n f = A.init kind Bigarray.c_layout n f
let length = A.dim

let check_range b ~pos ~len =
  if pos < 0 || len < 0 || pos > A.dim b - len then
    invalid_arg
      (Printf.sprintf "Engine_buffer: range [%d, %d+%d) out of [0, %d)" pos pos
         len (A.dim b))

let sub b ~pos ~len =
  check_range b ~pos ~len;
  A.sub b pos len
