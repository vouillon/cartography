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

let packed_words ~len ~width = ((len * width) + 63) / 64

external min_max_int64_unsafe : Engine_buffer.int64s -> int -> int -> int64 * int64
  = "caml_osmk_min_max_int64"

external min_max_int32_unsafe : Engine_buffer.int32s -> int -> int -> int32 * int32
  = "caml_osmk_min_max_int32"

external delta_min_max_int64_unsafe : Engine_buffer.int64s -> int -> int -> int64 * int64
  = "caml_osmk_delta_min_max_int64"

external delta_min_max_int32_unsafe : Engine_buffer.int32s -> int -> int -> int64 * int64
  = "caml_osmk_delta_min_max_int32"

external pack_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_int64_byte" "caml_osmk_pack_int64"
[@@noalloc]

external pack_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_int32_byte" "caml_osmk_pack_int32"
[@@noalloc]

external pack_deltas_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_deltas_int64_byte" "caml_osmk_pack_deltas_int64"
[@@noalloc]

external pack_deltas_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_deltas_int32_byte" "caml_osmk_pack_deltas_int32"
[@@noalloc]

external count_runs_bounded_int64_unsafe :
  Engine_buffer.int64s -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_count_runs_bounded_int64_byte" "caml_osmk_count_runs_bounded_int64"
[@@noalloc]

external count_runs_bounded_int32_unsafe :
  Engine_buffer.int32s -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_count_runs_bounded_int32_byte" "caml_osmk_count_runs_bounded_int32"
[@@noalloc]

external unpack_delta_int32_checked_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_unpack_delta_int32_checked_byte" "caml_osmk_unpack_delta_int32_checked"
[@@noalloc]

external lengths_to_offsets_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  (int[@untagged]) = "caml_osmk_lengths_to_offsets_int64_byte" "caml_osmk_lengths_to_offsets_int64"
[@@noalloc]

external unpack_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_unpack_int64_byte" "caml_osmk_unpack_int64"
[@@noalloc]

external unpack_int32_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_unpack_int32_byte" "caml_osmk_unpack_int32"
[@@noalloc]

external delta_decode_int32_unsafe :
  Engine_buffer.int32s -> (int[@untagged]) -> (int[@untagged]) -> unit
  = "caml_osmk_delta_decode_int32_byte" "caml_osmk_delta_decode_int32"
[@@noalloc]

external try_narrow_i64_to_i32_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_try_narrow_i64_to_i32_byte" "caml_osmk_try_narrow_i64_to_i32"
[@@noalloc]

external pack_bits_unsafe :
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_bits_byte" "caml_osmk_pack_bits"
[@@noalloc]

external unpack_bits_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_unpack_bits_byte" "caml_osmk_unpack_bits"
[@@noalloc]

external count_zero_bytes_unsafe :
  Engine_buffer.uint8s -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_count_zero_bytes_byte" "caml_osmk_count_zero_bytes"
[@@noalloc]

external checksum_int64_unsafe :
  Engine_buffer.int64s -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_checksum_int64_byte" "caml_osmk_checksum_int64"
[@@noalloc]

external key_index_probe_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  unit = "caml_osmk_key_index_probe_byte" "caml_osmk_key_index_probe"
[@@noalloc]

external dict_build_index_unsafe :
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  int ->
  Engine_buffer.int32s ->
  int = "caml_osmk_dict_build_index"

external check_sorted_int64_unsafe :
  Engine_buffer.int64s -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_check_sorted_int64_byte" "caml_osmk_check_sorted_int64"
[@@noalloc]

external check_sorted_int32_unsafe :
  Engine_buffer.int32s -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_check_sorted_int32_byte" "caml_osmk_check_sorted_int32"
[@@noalloc]

external check_sorted_int64_int64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_check_sorted_int64_int64_byte" "caml_osmk_check_sorted_int64_int64"
[@@noalloc]

external check_sorted_int64_int32_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_check_sorted_int64_int32_byte" "caml_osmk_check_sorted_int64_int32"
[@@noalloc]

external check_sorted_int32_int32_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_check_sorted_int32_int32_byte" "caml_osmk_check_sorted_int32_int32"
[@@noalloc]

let min_max_int64 x ~pos ~len =
  Engine_buffer.check_range x ~pos ~len;
  if len = 0 then invalid_arg "min_max_int64: empty range";
  min_max_int64_unsafe x pos len

let min_max_int32 x ~pos ~len =
  Engine_buffer.check_range x ~pos ~len;
  if len = 0 then invalid_arg "min_max_int32: empty range";
  min_max_int32_unsafe x pos len

let delta_min_max_int64 x ~pos ~len =
  Engine_buffer.check_range x ~pos ~len;
  if len < 2 then invalid_arg "delta_min_max_int64: fewer than 2 elements";
  delta_min_max_int64_unsafe x pos len

let delta_min_max_int32 x ~pos ~len =
  Engine_buffer.check_range x ~pos ~len;
  if len < 2 then invalid_arg "delta_min_max_int32: fewer than 2 elements";
  delta_min_max_int32_unsafe x pos len

let pack_int64 x ~pos ~len ~base ~width words ~dst =
  if width < 0 || width > 64 then invalid_arg "pack_int64: width";
  Engine_buffer.check_range x ~pos ~len;
  let n = packed_words ~len ~width in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  pack_int64_unsafe x pos len base width words dst

let pack_int32 x ~pos ~len ~base ~width words ~dst =
  if width < 0 || width > 64 then invalid_arg "pack_int32: width";
  Engine_buffer.check_range x ~pos ~len;
  let n = packed_words ~len ~width in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  pack_int32_unsafe x pos len base width words dst

let pack_deltas_int64 x ~pos ~len ~base ~width words ~dst =
  if width < 0 || width > 64 then invalid_arg "pack_deltas_int64: width";
  Engine_buffer.check_range x ~pos ~len;
  let count = max 0 (len - 1) in
  let n = packed_words ~len:count ~width in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  pack_deltas_int64_unsafe x pos len base width words dst

let pack_deltas_int32 x ~pos ~len ~base ~width words ~dst =
  if width < 0 || width > 64 then invalid_arg "pack_deltas_int32: width";
  Engine_buffer.check_range x ~pos ~len;
  let count = max 0 (len - 1) in
  let n = packed_words ~len:count ~width in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  pack_deltas_int32_unsafe x pos len base width words dst

let count_runs_bounded_int64 x ~pos ~len ~limit =
  Engine_buffer.check_range x ~pos ~len;
  if limit < 0 then invalid_arg "count_runs_bounded_int64: limit";
  count_runs_bounded_int64_unsafe x pos len limit

let count_runs_bounded_int32 x ~pos ~len ~limit =
  Engine_buffer.check_range x ~pos ~len;
  if limit < 0 then invalid_arg "count_runs_bounded_int32: limit";
  count_runs_bounded_int32_unsafe x pos len limit

let unpack_delta_int32_checked words ~pos ~width ~base ~acc out ~dst ~len =
  if width < 0 || width > 64 then invalid_arg "unpack_delta_int32_checked: width";
  Engine_buffer.check_range words ~pos ~len:(packed_words ~len ~width);
  Engine_buffer.check_range out ~pos:dst ~len;
  unpack_delta_int32_checked_unsafe words pos width base acc out dst len <> 0

let lengths_to_offsets_int64 src ~pos offsets ~len ~max_elements =
  Engine_buffer.check_range src ~pos ~len;
  Engine_buffer.check_range offsets ~pos:0 ~len:(len + 1);
  lengths_to_offsets_int64_unsafe src pos offsets len max_elements

let unpack_int64 words ~pos ~width ~base out ~dst ~len =
  if width < 0 || width > 64 then invalid_arg "unpack_int64: width";
  Engine_buffer.check_range words ~pos ~len:(packed_words ~len ~width);
  Engine_buffer.check_range out ~pos:dst ~len;
  unpack_int64_unsafe words pos width base out dst len

let unpack_int32 words ~pos ~width ~base out ~dst ~len =
  if width < 0 || width > 64 then invalid_arg "unpack_int32: width";
  Engine_buffer.check_range words ~pos ~len:(packed_words ~len ~width);
  Engine_buffer.check_range out ~pos:dst ~len;
  unpack_int32_unsafe words pos width base out dst len

let delta_decode_int32 b ~pos ~len =
  Engine_buffer.check_range b ~pos ~len;
  delta_decode_int32_unsafe b pos len

let try_narrow_i64_to_i32 src ~pos dst ~dst:dpos ~len =
  Engine_buffer.check_range src ~pos ~len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  try_narrow_i64_to_i32_unsafe src pos dst dpos len <> 0

let pack_bits bytes ~pos ~len words ~dst =
  Engine_buffer.check_range bytes ~pos ~len;
  let n = packed_words ~len ~width:1 in
  Engine_buffer.check_range words ~pos:dst ~len:n;
  pack_bits_unsafe bytes pos len words dst

let unpack_bits words ~pos bytes ~dst ~len =
  Engine_buffer.check_range words ~pos ~len:(packed_words ~len ~width:1);
  Engine_buffer.check_range bytes ~pos:dst ~len;
  unpack_bits_unsafe words pos bytes dst len

let count_zero_bytes bytes ~pos ~len =
  Engine_buffer.check_range bytes ~pos ~len;
  count_zero_bytes_unsafe bytes pos len

let checksum_int64 words ~pos ~len =
  Engine_buffer.check_range words ~pos ~len;
  checksum_int64_unsafe words pos len

let key_index_probe ~keys ~rows ~dir ~min ~max ~shift ~size ~probes ~pos ~len ~out ~dst =
  if size < 0 || shift < 0 || shift >= 64 then invalid_arg "key_index_probe: args";
  Engine_buffer.check_range keys ~pos:0 ~len:size;
  Engine_buffer.check_range rows ~pos:0 ~len:size;
  if size > 0 then begin
    let buckets = ((max - min) lsr shift) + 1 in
    Engine_buffer.check_range dir ~pos:0 ~len:(buckets + 1)
  end;
  Engine_buffer.check_range probes ~pos ~len;
  Engine_buffer.check_range out ~pos:dst ~len;
  key_index_probe_unsafe keys rows dir min max shift size probes pos len out dst

let dict_build_index ~data ~ends ~n ~slots =
  let slen = Bigarray.Array1.dim slots in
  if n < 0 || slen <= 0 || slen land (slen - 1) <> 0 || slen <= n then
    invalid_arg "dict_build_index: invalid args";
  Engine_buffer.check_range ends ~pos:0 ~len:n;
  if n > 0 then begin
    let total = Int64.to_int (Bigarray.Array1.get ends (n - 1)) in
    if total < 0 || total > Bigarray.Array1.dim data then invalid_arg "dict_build_index: ends past data"
  end;
  dict_build_index_unsafe data ends n slots

let check_sorted_int64 x ~pos ~len ~strict =
  Engine_buffer.check_range x ~pos ~len;
  check_sorted_int64_unsafe x pos len (if strict then 1 else 0)

let check_sorted_int32 x ~pos ~len ~strict =
  Engine_buffer.check_range x ~pos ~len;
  check_sorted_int32_unsafe x pos len (if strict then 1 else 0)

let check_sorted_int64_int64 x0 x1 ~pos ~len ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range x1 ~pos ~len;
  check_sorted_int64_int64_unsafe x0 x1 pos len (if strict then 1 else 0)

let check_sorted_int64_int32 x0 x1 ~pos ~len ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range x1 ~pos ~len;
  check_sorted_int64_int32_unsafe x0 x1 pos len (if strict then 1 else 0)

let check_sorted_int32_int32 x0 x1 ~pos ~len ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range x1 ~pos ~len;
  check_sorted_int32_int32_unsafe x0 x1 pos len (if strict then 1 else 0)
