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
(* One loop per kind of element, so that each is compiled with inline accesses (a
   loop polymorphic in the kind makes a C call and an allocation per element). *)
let init (type a b) (kind : (a, b) Bigarray.kind) n (f : int -> a) : (a, b) t =
  let b : (a, b) t = create kind n in
  (match kind with
  | Bigarray.Int32 ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done
  | Bigarray.Int64 ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done
  | Bigarray.Int8_unsigned ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done
  | Bigarray.Float64 ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done
  | _ ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done);
  b
let length = A.dim

let check_range b ~pos ~len =
  if pos < 0 || len < 0 || pos > A.dim b - len then
    invalid_arg
      (Printf.sprintf "Engine_buffer: range [%d, %d+%d) out of [0, %d)" pos pos
         len (A.dim b))

let sub b ~pos ~len =
  check_range b ~pos ~len;
  A.sub b pos len
