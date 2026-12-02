(* The C stubs in rust_stubs.c only turn the Bigarray into a data pointer and
   call the Rust function. They neither allocate, raise nor release the runtime
   lock, which makes [@@noalloc] valid. Bounds are checked here, before the
   call, because the stubs and Rust trust their arguments. *)

external sum_int32_unsafe :
  Engine_buffer.int32s -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_sum_int32_byte" "caml_osmk_sum_int32"
[@@noalloc]

external delta_decode_int64_unsafe :
  Engine_buffer.int64s -> (int[@untagged]) -> (int[@untagged]) -> unit
  = "caml_osmk_delta_decode_int64_byte" "caml_osmk_delta_decode_int64"
[@@noalloc]

let sum_int32 b ~pos ~len =
  Engine_buffer.check_range b ~pos ~len;
  sum_int32_unsafe b pos len

let delta_decode_int64 b ~pos ~len =
  Engine_buffer.check_range b ~pos ~len;
  delta_decode_int64_unsafe b pos len

(* A long kernel: the stub releases the runtime lock above a size threshold, so it is
   not [@@noalloc]. *)
external radix_sort_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  int ->
  int ->
  unit = "caml_osmk_radix_sort_byte" "caml_osmk_radix_sort"

let radix_sort keys idx tmp_keys tmp_idx ~len ~bits =
  if bits < 0 || bits > 64 then invalid_arg "radix_sort: bits";
  Engine_buffer.check_range keys ~pos:0 ~len;
  Engine_buffer.check_range idx ~pos:0 ~len;
  Engine_buffer.check_range tmp_keys ~pos:0 ~len;
  Engine_buffer.check_range tmp_idx ~pos:0 ~len;
  radix_sort_unsafe keys idx tmp_keys tmp_idx len bits
