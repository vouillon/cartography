module A = Bigarray.Array1
module B = Engine_buffer

type 'a t = {
  bufs : 'a array;
  ptrs : B.int64s;
}

type int_buf =
  | B32 of B.int32s
  | B64 of B.int64s

type mixed_int = {
  bufs : int_buf array;
  ptrs : B.int64s;
  is64 : B.uint8s;
}

external ba_data_addr :
  ('a, 'b, Bigarray.c_layout) A.t -> (int64[@unboxed])
  = "caml_osmk_ba_data_addr_byte" "caml_osmk_ba_data_addr"
[@@noalloc]

let of_ba_array (bufs : ('a, 'b, Bigarray.c_layout) A.t array) =
  let n = Array.length bufs in
  let ptrs = B.create B.int64 n in
  for i = 0 to n - 1 do
    A.unsafe_set ptrs i (ba_data_addr (Array.unsafe_get bufs i))
  done;
  { bufs; ptrs }

let of_i64 bufs = of_ba_array bufs
let of_f64 bufs = of_ba_array bufs
let of_i32 bufs = of_ba_array bufs
let of_u8 bufs = of_ba_array bufs

let of_u8_opt (bufs : B.uint8s option array) =
  let n = Array.length bufs in
  let ptrs = B.create B.int64 n in
  for i = 0 to n - 1 do
    let p =
      match Array.unsafe_get bufs i with
      | None -> 0L
      | Some b -> ba_data_addr b
    in
    A.unsafe_set ptrs i p
  done;
  { bufs; ptrs }

let of_mixed_int (bufs : int_buf array) =
  let n = Array.length bufs in
  let ptrs = B.create B.int64 n in
  let is64 = B.create B.uint8 n in
  for i = 0 to n - 1 do
    match Array.unsafe_get bufs i with
    | B32 b ->
        A.unsafe_set ptrs i (ba_data_addr b);
        A.unsafe_set is64 i 0
    | B64 b ->
        A.unsafe_set ptrs i (ba_data_addr b);
        A.unsafe_set is64 i 1
  done;
  { bufs; ptrs; is64 }
