(** Pre-extracted off-heap Bigarray data addresses for multi-chunk gather kernels.
    Each value retains the backing array of Bigarrays so the GC keeps every buffer live. *)

type 'a t = {
  bufs : 'a array;
  ptrs : Engine_buffer.int64s;
}

type int_buf =
  | B32 of Engine_buffer.int32s
  | B64 of Engine_buffer.int64s

type mixed_int = {
  bufs : int_buf array;
  ptrs : Engine_buffer.int64s;
  is64 : Engine_buffer.uint8s;
}

val of_i64 : Engine_buffer.int64s array -> Engine_buffer.int64s t
val of_f64 : Engine_buffer.float64s array -> Engine_buffer.float64s t
val of_i32 : Engine_buffer.int32s array -> Engine_buffer.int32s t
val of_u8 : Engine_buffer.uint8s array -> Engine_buffer.uint8s t
val of_u8_opt : Engine_buffer.uint8s option array -> Engine_buffer.uint8s option t
val of_mixed_int : int_buf array -> mixed_int
