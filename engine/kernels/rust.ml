(* The C stubs in rust_stubs.c only turn the Bigarray into a data pointer and
   call the Rust function. They neither allocate, raise nor release the runtime
   lock, which makes [@@noalloc] valid. Bounds are checked here, before the
   call, because the stubs and Rust trust their arguments. *)

external sum_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_sum_int32_byte" "caml_osmk_sum_int32"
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

external min_max_int64_unsafe :
  Engine_buffer.int64s -> int -> int -> int64 * int64
  = "caml_osmk_min_max_int64"

external min_max_int32_unsafe :
  Engine_buffer.int32s -> int -> int -> int32 * int32
  = "caml_osmk_min_max_int32"

external delta_min_max_int64_unsafe :
  Engine_buffer.int64s -> int -> int -> int64 * int64
  = "caml_osmk_delta_min_max_int64"

external delta_min_max_int32_unsafe :
  Engine_buffer.int32s -> int -> int -> int64 * int64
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
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_count_runs_bounded_int64_byte"
    "caml_osmk_count_runs_bounded_int64"
[@@noalloc]

external count_runs_bounded_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_count_runs_bounded_int32_byte"
    "caml_osmk_count_runs_bounded_int32"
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
  (int[@untagged])
  = "caml_osmk_unpack_delta_int32_checked_byte"
    "caml_osmk_unpack_delta_int32_checked"
[@@noalloc]

external lengths_to_offsets_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  (int[@untagged])
  = "caml_osmk_lengths_to_offsets_int64_byte"
    "caml_osmk_lengths_to_offsets_int64"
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
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_count_zero_bytes_byte" "caml_osmk_count_zero_bytes"
[@@noalloc]

external checksum_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_checksum_int64_byte" "caml_osmk_checksum_int64"
[@@noalloc]

external key_index_probe_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  int ->
  int ->
  int ->
  int ->
  Engine_buffer.int64s ->
  int ->
  int ->
  Engine_buffer.int32s ->
  int ->
  unit = "caml_osmk_key_index_probe_byte" "caml_osmk_key_index_probe"

external dict_build_index_unsafe :
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  int ->
  Engine_buffer.int32s ->
  int = "caml_osmk_dict_build_index"

external check_sorted_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_int64_byte" "caml_osmk_check_sorted_int64"
[@@noalloc]

external check_sorted_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_int32_byte" "caml_osmk_check_sorted_int32"
[@@noalloc]

external check_sorted_int64_int64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_int64_int64_byte"
    "caml_osmk_check_sorted_int64_int64"
[@@noalloc]

external check_sorted_int64_int32_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_int64_int32_byte"
    "caml_osmk_check_sorted_int64_int32"
[@@noalloc]

external check_sorted_int32_int32_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_int32_int32_byte"
    "caml_osmk_check_sorted_int32_int32"
[@@noalloc]

external pbf_packed_count_unsafe :
  string -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_pbf_packed_count_byte" "caml_osmk_pbf_packed_count"
[@@noalloc]

external pbf_delta_zigzag_unsafe :
  string ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_pbf_delta_zigzag_byte" "caml_osmk_pbf_delta_zigzag"
[@@noalloc]

external pbf_delta_coords_unsafe :
  string ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_pbf_delta_coords_byte" "caml_osmk_pbf_delta_coords"
[@@noalloc]

external pbf_string_ids_unsafe :
  string ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_pbf_string_ids_byte" "caml_osmk_pbf_string_ids"
[@@noalloc]

external pbf_dense_tags_unsafe :
  string ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_pbf_dense_tags_byte" "caml_osmk_pbf_dense_tags"
[@@noalloc]

external pbf_scan_way_group_unsafe :
  string ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged])
  = "caml_osmk_pbf_scan_way_group_byte" "caml_osmk_pbf_scan_way_group"
[@@noalloc]

external pbf_fill_ways_unsafe :
  string ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) = "caml_osmk_pbf_fill_ways_byte" "caml_osmk_pbf_fill_ways"
[@@noalloc]

external runs_of_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_runs_of_int64_byte" "caml_osmk_runs_of_int64"
[@@noalloc]

external runs_of_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_runs_of_int32_byte" "caml_osmk_runs_of_int32"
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
  if width < 0 || width > 64 then
    invalid_arg "unpack_delta_int32_checked: width";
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

let key_index_probe ~keys ~rows ~dir ~min ~max ~shift ~size ~probes ~pos ~len
    ~out ~dst =
  if size < 0 || shift < 0 || shift >= 64 then
    invalid_arg "key_index_probe: args";
  Engine_buffer.check_range keys ~pos:0 ~len:size;
  if Bigarray.Array1.dim rows <> 0 then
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
    if total < 0 || total > Bigarray.Array1.dim data then
      invalid_arg "dict_build_index: ends past data"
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

let check_str s ~pos ~len =
  if pos < 0 || len < 0 || pos > String.length s - len then
    invalid_arg "pbf kernel: range out of string"

let pbf_packed_count s ~pos ~len =
  check_str s ~pos ~len;
  pbf_packed_count_unsafe s pos len

let pbf_delta_zigzag s ~pos ~len dst ~dst_pos =
  check_str s ~pos ~len;
  if len > 0 && Char.code (String.unsafe_get s (pos + len - 1)) >= 0x80 then -1
  else
    let dim = Bigarray.Array1.dim dst in
    if dst_pos < 0 || dst_pos > dim then -1
    else pbf_delta_zigzag_unsafe s pos len dst dst_pos (dim - dst_pos)

let pbf_delta_coords s ~pos ~len dst ~dst_pos ~offset ~granularity =
  check_str s ~pos ~len;
  if len > 0 && Char.code (String.unsafe_get s (pos + len - 1)) >= 0x80 then -1
  else
    let dim = Bigarray.Array1.dim dst in
    if dst_pos < 0 || dst_pos > dim then -1
    else
      pbf_delta_coords_unsafe s pos len dst dst_pos (dim - dst_pos) offset
        granularity

let pbf_string_ids s ~pos ~len dst ~dst_pos ~strings =
  check_str s ~pos ~len;
  if len > 0 && Char.code (String.unsafe_get s (pos + len - 1)) >= 0x80 then -1
  else
    let dim = Bigarray.Array1.dim dst in
    if dst_pos < 0 || dst_pos > dim then -1
    else pbf_string_ids_unsafe s pos len dst dst_pos (dim - dst_pos) strings

let pbf_dense_tags s ~pos ~len ~nodes ~offsets ~offsets_pos ~keys ~values
    ~tags_pos ~strings =
  check_str s ~pos ~len;
  if
    nodes < 0
    || (len > 0 && Char.code (String.unsafe_get s (pos + len - 1)) >= 0x80)
  then -1
  else
    let odim = Bigarray.Array1.dim offsets in
    let kdim = Bigarray.Array1.dim keys and vdim = Bigarray.Array1.dim values in
    let tdim = min kdim vdim in
    if offsets_pos < 0 || offsets_pos > odim || tags_pos < 0 || tags_pos > tdim
    then -1
    else
      pbf_dense_tags_unsafe s pos len nodes offsets offsets_pos
        (odim - offsets_pos) keys values tags_pos (tdim - tags_pos) strings

let pbf_scan_way_group s ~pos ~len ~way_buf ~way_off ~stats =
  check_str s ~pos ~len;
  if way_off < 0 || Bigarray.Array1.dim stats < 3 then -1
  else
    let cap_ways = Bigarray.Array1.dim way_buf / 7 in
    pbf_scan_way_group_unsafe s pos len way_buf way_off cap_ways stats

let pbf_fill_ways s ~way_buf ~n_ways ~nstrings ~ids ~ref_offsets ~refs
    ~tag_offsets ~tag_keys ~tag_vals ~totals =
  if n_ways < 0 || Bigarray.Array1.dim totals < 2 then -1
  else if n_ways = 0 then begin
    Bigarray.Array1.unsafe_set totals 0 0L;
    Bigarray.Array1.unsafe_set totals 1 0L;
    0
  end
  else if
    Bigarray.Array1.dim way_buf < n_ways * 7
    || Bigarray.Array1.dim ids < n_ways
    || Bigarray.Array1.dim ref_offsets < n_ways
    || Bigarray.Array1.dim tag_offsets < n_ways
  then -1
  else
    let refs_cap = Bigarray.Array1.dim refs in
    let tags_cap =
      min (Bigarray.Array1.dim tag_keys) (Bigarray.Array1.dim tag_vals)
    in
    pbf_fill_ways_unsafe s (String.length s) way_buf n_ways nstrings ids
      ref_offsets refs refs_cap tag_offsets tag_keys tag_vals tags_cap totals

let runs_of_int64 x ~pos ~len ~values ~lengths ~r =
  Engine_buffer.check_range x ~pos ~len;
  Engine_buffer.check_range values ~pos:0 ~len:r;
  Engine_buffer.check_range lengths ~pos:0 ~len:r;
  if len > 0 then begin
    if r <= 0 then invalid_arg "runs_of_int64: r";
    runs_of_int64_unsafe x pos len values lengths
  end

let runs_of_int32 x ~pos ~len ~values ~lengths ~r =
  Engine_buffer.check_range x ~pos ~len;
  Engine_buffer.check_range values ~pos:0 ~len:r;
  Engine_buffer.check_range lengths ~pos:0 ~len:r;
  if len > 0 then begin
    if r <= 0 then invalid_arg "runs_of_int32: r";
    runs_of_int32_unsafe x pos len values lengths
  end

external gather_i64_unsafe :
  Engine_buffer.int64s ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_u64_byte" "caml_osmk_gather_u64"
[@@noalloc]

external gather_f64_unsafe :
  Engine_buffer.float64s ->
  int array ->
  Engine_buffer.float64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_u64_byte" "caml_osmk_gather_u64"
[@@noalloc]

external gather_i32_unsafe :
  Engine_buffer.int32s ->
  int array ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_u32_byte" "caml_osmk_gather_u32"
[@@noalloc]

external gather_i32_to_i64_unsafe :
  Engine_buffer.int32s ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_i32_to_i64_byte" "caml_osmk_gather_i32_to_i64"
[@@noalloc]

external gather_bool_unsafe :
  Engine_buffer.uint8s ->
  int array ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_bool_byte" "caml_osmk_gather_bool"
[@@noalloc]

external gather_validity_unsafe :
  Engine_buffer.uint8s ->
  int array ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_gather_validity_byte" "caml_osmk_gather_validity"
[@@noalloc]

external validity_from_rows_unsafe :
  int array ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_validity_from_rows_byte" "caml_osmk_validity_from_rows"
[@@noalloc]

external gather_list_offsets_unsafe :
  Engine_buffer.int64s ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_gather_list_offsets_byte" "caml_osmk_gather_list_offsets"
[@@noalloc]

external gather_list_i64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_list_u64_byte" "caml_osmk_gather_list_u64"
[@@noalloc]

external gather_list_f64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.float64s ->
  int array ->
  Engine_buffer.float64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_list_u64_byte" "caml_osmk_gather_list_u64"
[@@noalloc]

external gather_list_i32_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  int array ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_list_u32_byte" "caml_osmk_gather_list_u32"
[@@noalloc]

external gather_list_i32_to_i64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit
  = "caml_osmk_gather_list_i32_to_i64_byte" "caml_osmk_gather_list_i32_to_i64"
[@@noalloc]

external gather_list_bool_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  int array ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_list_bool_byte" "caml_osmk_gather_list_bool"
[@@noalloc]

external gather_chunks_i64_unsafe :
  Engine_buffer.int64s ->
  int array ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_chunks_u64_byte" "caml_osmk_gather_chunks_u64"
[@@noalloc]

external gather_chunks_f64_unsafe :
  Engine_buffer.int64s ->
  int array ->
  int array ->
  Engine_buffer.float64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_chunks_u64_byte" "caml_osmk_gather_chunks_u64"
[@@noalloc]

external gather_chunks_i32_unsafe :
  Engine_buffer.int64s ->
  int array ->
  int array ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_chunks_u32_byte" "caml_osmk_gather_chunks_u32"
[@@noalloc]

external gather_chunks_bool_unsafe :
  Engine_buffer.int64s ->
  int array ->
  int array ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_gather_chunks_bool_byte" "caml_osmk_gather_chunks_bool"
[@@noalloc]

external gather_chunks_int_mixed_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  int array ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit
  = "caml_osmk_gather_chunks_int_mixed_byte" "caml_osmk_gather_chunks_int_mixed"
[@@noalloc]

external gather_chunks_validity_unsafe :
  Engine_buffer.int64s ->
  int array ->
  int array ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_gather_chunks_validity_byte" "caml_osmk_gather_chunks_validity"
[@@noalloc]

external build_list_offsets_chunks_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  int array ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_build_list_offsets_chunks_byte"
    "caml_osmk_build_list_offsets_chunks"
[@@noalloc]

external gather_list_chunks_i32_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  int array ->
  int array ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit
  = "caml_osmk_gather_list_chunks_u32_byte" "caml_osmk_gather_list_chunks_u32"
[@@noalloc]

external gather_list_chunks_i64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  int array ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit
  = "caml_osmk_gather_list_chunks_u64_byte" "caml_osmk_gather_list_chunks_u64"
[@@noalloc]

external gather_list_chunks_f64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  int array ->
  int array ->
  Engine_buffer.float64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit
  = "caml_osmk_gather_list_chunks_u64_byte" "caml_osmk_gather_list_chunks_u64"
[@@noalloc]

external gather_list_chunks_int_mixed_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  int array ->
  int array ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit
  = "caml_osmk_gather_list_chunks_int_mixed_byte"
    "caml_osmk_gather_list_chunks_int_mixed"
[@@noalloc]

external gather_list_chunks_bool_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  int array ->
  int array ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit
  = "caml_osmk_gather_list_chunks_bool_byte" "caml_osmk_gather_list_chunks_bool"
[@@noalloc]

let check_len rows len =
  if len < 0 || len > Array.length rows then invalid_arg "gather kernel: len"

let gather_i64 ~src ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  gather_i64_unsafe src rows dst dpos len (if missing then 1 else 0)

let gather_f64 ~src ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  gather_f64_unsafe src rows dst dpos len (if missing then 1 else 0)

let gather_i32 ~src ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  gather_i32_unsafe src rows dst dpos len (if missing then 1 else 0)

let gather_i32_to_i64 ~src ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  gather_i32_to_i64_unsafe src rows dst dpos len (if missing then 1 else 0)

let gather_bool ~src ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  gather_bool_unsafe src rows dst dpos len (if missing then 1 else 0)

let gather_validity ~src ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  gather_validity_unsafe src rows dst dpos len (if missing then 1 else 0) <> 0

let validity_from_rows ~rows ~dst ~dpos ~len =
  check_len rows len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  validity_from_rows_unsafe rows dst dpos len <> 0

let gather_list_offsets ~src_offs ~rows ~dst_offs ~dpos ~len ~missing =
  check_len rows len;
  Engine_buffer.check_range dst_offs ~pos:dpos ~len:(len + 1);
  gather_list_offsets_unsafe src_offs rows dst_offs dpos len
    (if missing then 1 else 0)

let gather_list_i64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  if dpos < 0 || dpos > Engine_buffer.length dst then
    invalid_arg "gather_list_i64: dpos";
  gather_list_i64_unsafe src_offs src_vals rows dst dpos len
    (if missing then 1 else 0)

let gather_list_f64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  if dpos < 0 || dpos > Engine_buffer.length dst then
    invalid_arg "gather_list_f64: dpos";
  gather_list_f64_unsafe src_offs src_vals rows dst dpos len
    (if missing then 1 else 0)

let gather_list_i32 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  if dpos < 0 || dpos > Engine_buffer.length dst then
    invalid_arg "gather_list_i32: dpos";
  gather_list_i32_unsafe src_offs src_vals rows dst dpos len
    (if missing then 1 else 0)

let gather_list_i32_to_i64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  if dpos < 0 || dpos > Engine_buffer.length dst then
    invalid_arg "gather_list_i32_to_i64: dpos";
  gather_list_i32_to_i64_unsafe src_offs src_vals rows dst dpos len
    (if missing then 1 else 0)

let gather_list_bool ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  check_len rows len;
  if dpos < 0 || dpos > Engine_buffer.length dst then
    invalid_arg "gather_list_bool: dpos";
  gather_list_bool_unsafe src_offs src_vals rows dst dpos len
    (if missing then 1 else 0)

let check_chunk_lens ids offsets len =
  if len < 0 || len > Array.length ids || len > Array.length offsets then
    invalid_arg "gather_chunks kernel: len"

let gather_chunks_i64 ~(chunks : Engine_buffer.int64s Chunk_ptrs.t) ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  gather_chunks_i64_unsafe chunks.ptrs ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunks)

let gather_chunks_f64 ~(chunks : Engine_buffer.float64s Chunk_ptrs.t) ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  gather_chunks_f64_unsafe chunks.ptrs ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunks)

let gather_chunks_i32 ~(chunks : Engine_buffer.int32s Chunk_ptrs.t) ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  gather_chunks_i32_unsafe chunks.ptrs ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunks)

let gather_chunks_bool ~(chunks : Engine_buffer.uint8s Chunk_ptrs.t) ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  gather_chunks_bool_unsafe chunks.ptrs ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunks)

let gather_chunks_int_mixed ~(chunks : Chunk_ptrs.mixed_int) ~ids ~offsets ~dst
    ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  gather_chunks_int_mixed_unsafe chunks.ptrs chunks.is64 ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunks)

let gather_chunks_validity ~(chunks : Engine_buffer.uint8s option Chunk_ptrs.t)
    ~ids ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  let r =
    gather_chunks_validity_unsafe chunks.ptrs ids offsets dst len
      (if nulls then 1 else 0)
    <> 0
  in
  ignore (Sys.opaque_identity chunks);
  r

let build_list_offsets_chunks ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~dst_offs ~len ~nulls =
  check_chunk_lens ids offsets len;
  Engine_buffer.check_range dst_offs ~pos:0 ~len:(len + 1);
  let r =
    build_list_offsets_chunks_unsafe chunk_offs.ptrs validities.ptrs
      (if no_validity then 1 else 0)
      ids offsets dst_offs len
      (if nulls then 1 else 0)
  in
  ignore (Sys.opaque_identity chunk_offs);
  ignore (Sys.opaque_identity validities);
  r

let gather_list_chunks_i32 ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Engine_buffer.int32s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  gather_list_chunks_i32_unsafe chunk_offs.ptrs chunk_vals.ptrs validities.ptrs
    (if no_validity then 1 else 0)
    ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunk_offs);
  ignore (Sys.opaque_identity chunk_vals);
  ignore (Sys.opaque_identity validities)

let gather_list_chunks_i64 ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Engine_buffer.int64s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  gather_list_chunks_i64_unsafe chunk_offs.ptrs chunk_vals.ptrs validities.ptrs
    (if no_validity then 1 else 0)
    ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunk_offs);
  ignore (Sys.opaque_identity chunk_vals);
  ignore (Sys.opaque_identity validities)

let gather_list_chunks_f64 ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Engine_buffer.float64s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  gather_list_chunks_f64_unsafe chunk_offs.ptrs chunk_vals.ptrs validities.ptrs
    (if no_validity then 1 else 0)
    ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunk_offs);
  ignore (Sys.opaque_identity chunk_vals);
  ignore (Sys.opaque_identity validities)

let gather_list_chunks_int_mixed
    ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Chunk_ptrs.mixed_int)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  gather_list_chunks_int_mixed_unsafe chunk_offs.ptrs chunk_vals.ptrs
    chunk_vals.is64 validities.ptrs
    (if no_validity then 1 else 0)
    ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunk_offs);
  ignore (Sys.opaque_identity chunk_vals);
  ignore (Sys.opaque_identity validities)

let gather_list_chunks_bool ~(chunk_offs : Engine_buffer.int64s Chunk_ptrs.t)
    ~(chunk_vals : Engine_buffer.uint8s Chunk_ptrs.t)
    ~(validities : Engine_buffer.uint8s option Chunk_ptrs.t) ~no_validity ~ids
    ~offsets ~dst ~len ~nulls =
  check_chunk_lens ids offsets len;
  gather_list_chunks_bool_unsafe chunk_offs.ptrs chunk_vals.ptrs validities.ptrs
    (if no_validity then 1 else 0)
    ids offsets dst len
    (if nulls then 1 else 0);
  ignore (Sys.opaque_identity chunk_offs);
  ignore (Sys.opaque_identity chunk_vals);
  ignore (Sys.opaque_identity validities)

external page_plan_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_page_plan_i64_byte" "caml_osmk_page_plan_i64"
[@@noalloc]

external page_plan_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_page_plan_i32_byte" "caml_osmk_page_plan_i32"
[@@noalloc]

external pack_frame_plan_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_frame_plan_i64_byte" "caml_osmk_pack_frame_plan_i64"
[@@noalloc]

external pack_delta_plan_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_delta_plan_i64_byte" "caml_osmk_pack_delta_plan_i64"
[@@noalloc]

external pack_frame_plan_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_frame_plan_i32_byte" "caml_osmk_pack_frame_plan_i32"
[@@noalloc]

external pack_delta_plan_int32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pack_delta_plan_i32_byte" "caml_osmk_pack_delta_plan_i32"
[@@noalloc]

external decode_blocks_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_decode_blocks_i64_byte" "caml_osmk_decode_blocks_i64"
[@@noalloc]

external decode_blocks_int32_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_decode_blocks_i32_byte" "caml_osmk_decode_blocks_i32"
[@@noalloc]

external decode_delta_blocks_int32_checked_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_decode_delta_blocks_i32_checked_byte"
    "caml_osmk_decode_delta_blocks_i32_checked"
[@@noalloc]

external page_plan_int64_rel :
  Engine_buffer.int64s ->
  int ->
  int ->
  int ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_page_plan_i64_rel_byte" "caml_osmk_page_plan_i64_rel"

external page_plan_int32_rel :
  Engine_buffer.int32s ->
  int ->
  int ->
  int ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_page_plan_i32_rel_byte" "caml_osmk_page_plan_i32_rel"

external pack_frame_plan_int64_rel :
  Engine_buffer.int64s ->
  int ->
  int ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  int ->
  unit
  = "caml_osmk_pack_frame_plan_i64_rel_byte" "caml_osmk_pack_frame_plan_i64_rel"

external pack_delta_plan_int64_rel :
  Engine_buffer.int64s ->
  int ->
  int ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  int ->
  unit
  = "caml_osmk_pack_delta_plan_i64_rel_byte" "caml_osmk_pack_delta_plan_i64_rel"

external pack_frame_plan_int32_rel :
  Engine_buffer.int32s ->
  int ->
  int ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  int ->
  unit
  = "caml_osmk_pack_frame_plan_i32_rel_byte" "caml_osmk_pack_frame_plan_i32_rel"

external pack_delta_plan_int32_rel :
  Engine_buffer.int32s ->
  int ->
  int ->
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  int ->
  unit
  = "caml_osmk_pack_delta_plan_i32_rel_byte" "caml_osmk_pack_delta_plan_i32_rel"

external decode_blocks_int64_rel :
  Engine_buffer.int64s ->
  int ->
  int ->
  Engine_buffer.int64s ->
  int ->
  int ->
  int = "caml_osmk_decode_blocks_i64_rel_byte" "caml_osmk_decode_blocks_i64_rel"

external decode_blocks_int32_rel :
  Engine_buffer.int64s ->
  int ->
  int ->
  Engine_buffer.int32s ->
  int ->
  int ->
  int = "caml_osmk_decode_blocks_i32_rel_byte" "caml_osmk_decode_blocks_i32_rel"

external decode_delta_blocks_int32_checked_rel :
  Engine_buffer.int64s ->
  int ->
  int ->
  int ->
  Engine_buffer.int32s ->
  int ->
  int ->
  int
  = "caml_osmk_decode_delta_blocks_i32_checked_rel_byte"
    "caml_osmk_decode_delta_blocks_i32_checked_rel"

let page_rel_threshold = 16_384

let page_plan_int64 x ~pos ~len ~runs_allowed ~frame_bases ~frame_widths
    ~delta_bases ~delta_widths ~stats =
  Engine_buffer.check_range x ~pos ~len;
  let nb_f = (len + 127) / 128 in
  let nb_d = if len > 1 then (len - 1 + 127) / 128 else 0 in
  Engine_buffer.check_range frame_bases ~pos:0 ~len:nb_f;
  Engine_buffer.check_range frame_widths ~pos:0 ~len:nb_f;
  Engine_buffer.check_range delta_bases ~pos:0 ~len:nb_d;
  Engine_buffer.check_range delta_widths ~pos:0 ~len:nb_d;
  Engine_buffer.check_range stats ~pos:0 ~len:5;
  let ra = if runs_allowed then 1 else 0 in
  if len >= page_rel_threshold then
    page_plan_int64_rel x pos len ra frame_bases frame_widths delta_bases
      delta_widths stats
  else
    page_plan_int64_unsafe x pos len ra frame_bases frame_widths delta_bases
      delta_widths stats

let page_plan_int32 x ~pos ~len ~runs_allowed ~frame_bases ~frame_widths
    ~delta_bases ~delta_widths ~stats =
  Engine_buffer.check_range x ~pos ~len;
  let nb_f = (len + 127) / 128 in
  let nb_d = if len > 1 then (len - 1 + 127) / 128 else 0 in
  Engine_buffer.check_range frame_bases ~pos:0 ~len:nb_f;
  Engine_buffer.check_range frame_widths ~pos:0 ~len:nb_f;
  Engine_buffer.check_range delta_bases ~pos:0 ~len:nb_d;
  Engine_buffer.check_range delta_widths ~pos:0 ~len:nb_d;
  Engine_buffer.check_range stats ~pos:0 ~len:5;
  let ra = if runs_allowed then 1 else 0 in
  if len >= page_rel_threshold then
    page_plan_int32_rel x pos len ra frame_bases frame_widths delta_bases
      delta_widths stats
  else
    page_plan_int32_unsafe x pos len ra frame_bases frame_widths delta_bases
      delta_widths stats

let pack_frame_plan_int64 x ~pos ~len ~bases ~widths ~words ~dst ~cost =
  Engine_buffer.check_range x ~pos ~len;
  let nb = (len + 127) / 128 in
  Engine_buffer.check_range bases ~pos:0 ~len:nb;
  Engine_buffer.check_range widths ~pos:0 ~len:nb;
  Engine_buffer.check_range words ~pos:dst ~len:cost;
  if len >= page_rel_threshold then
    pack_frame_plan_int64_rel x pos len bases widths words dst
  else pack_frame_plan_int64_unsafe x pos len bases widths words dst

let pack_delta_plan_int64 x ~pos ~len ~bases ~widths ~words ~dst ~cost =
  if len < 1 then invalid_arg "pack_delta_plan_int64: len";
  Engine_buffer.check_range x ~pos ~len;
  let nb = if len > 1 then (len - 1 + 127) / 128 else 0 in
  Engine_buffer.check_range bases ~pos:0 ~len:nb;
  Engine_buffer.check_range widths ~pos:0 ~len:nb;
  Engine_buffer.check_range words ~pos:dst ~len:cost;
  if len >= page_rel_threshold then
    pack_delta_plan_int64_rel x pos len bases widths words dst
  else pack_delta_plan_int64_unsafe x pos len bases widths words dst

let pack_frame_plan_int32 x ~pos ~len ~bases ~widths ~words ~dst ~cost =
  Engine_buffer.check_range x ~pos ~len;
  let nb = (len + 127) / 128 in
  Engine_buffer.check_range bases ~pos:0 ~len:nb;
  Engine_buffer.check_range widths ~pos:0 ~len:nb;
  Engine_buffer.check_range words ~pos:dst ~len:cost;
  if len >= page_rel_threshold then
    pack_frame_plan_int32_rel x pos len bases widths words dst
  else pack_frame_plan_int32_unsafe x pos len bases widths words dst

let pack_delta_plan_int32 x ~pos ~len ~bases ~widths ~words ~dst ~cost =
  if len < 1 then invalid_arg "pack_delta_plan_int32: len";
  Engine_buffer.check_range x ~pos ~len;
  let nb = if len > 1 then (len - 1 + 127) / 128 else 0 in
  Engine_buffer.check_range bases ~pos:0 ~len:nb;
  Engine_buffer.check_range widths ~pos:0 ~len:nb;
  Engine_buffer.check_range words ~pos:dst ~len:cost;
  if len >= page_rel_threshold then
    pack_delta_plan_int32_rel x pos len bases widths words dst
  else pack_delta_plan_int32_unsafe x pos len bases widths words dst

let decode_blocks_int64 words ~pos ~stop ~out ~dst ~count =
  if pos < 0 || stop < pos || stop > Engine_buffer.length words then
    invalid_arg "decode_blocks_int64: words range";
  Engine_buffer.check_range out ~pos:dst ~len:count;
  if count >= page_rel_threshold then
    decode_blocks_int64_rel words pos stop out dst count
  else decode_blocks_int64_unsafe words pos stop out dst count

let decode_blocks_int32 words ~pos ~stop ~out ~dst ~count =
  if pos < 0 || stop < pos || stop > Engine_buffer.length words then
    invalid_arg "decode_blocks_int32: words range";
  Engine_buffer.check_range out ~pos:dst ~len:count;
  if count >= page_rel_threshold then
    decode_blocks_int32_rel words pos stop out dst count
  else decode_blocks_int32_unsafe words pos stop out dst count

let decode_delta_blocks_int32_checked words ~pos ~stop ~acc ~out ~dst ~count =
  if pos < 0 || stop < pos || stop > Engine_buffer.length words then
    invalid_arg "decode_delta_blocks_int32_checked: words range";
  Engine_buffer.check_range out ~pos:dst ~len:count;
  if count >= page_rel_threshold then
    decode_delta_blocks_int32_checked_rel words pos stop acc out dst count
  else decode_delta_blocks_int32_checked_unsafe words pos stop acc out dst count

external dict_probe_string_unsafe :
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  string ->
  (int[@untagged])
  = "caml_osmk_dict_probe_string_byte" "caml_osmk_dict_probe_string"
[@@noalloc]

external dict_probe_chars_unsafe :
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_dict_probe_chars_byte" "caml_osmk_dict_probe_chars"
[@@noalloc]

external blit_string_to_chars_unsafe :
  string ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int[@untagged]) ->
  unit = "caml_osmk_blit_string_to_chars_byte" "caml_osmk_blit_string_to_chars"
[@@noalloc]

external compare_chars_unsafe :
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_compare_chars_byte" "caml_osmk_compare_chars"
[@@noalloc]

external expand_owners_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_expand_owners_byte" "caml_osmk_expand_owners"
[@@noalloc]

external expand_owners_seq_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  unit = "caml_osmk_expand_owners_seq_byte" "caml_osmk_expand_owners_seq"
[@@noalloc]

let dict_probe_string ~base_data ~base_ends ~base ~tail_data ~tail_ends ~slots s
    =
  dict_probe_string_unsafe base_data base_ends base tail_data tail_ends slots s

let dict_probe_chars ~base_data ~base_ends ~base ~tail_data ~tail_ends ~slots
    src ~pos ~len =
  dict_probe_chars_unsafe base_data base_ends base tail_data tail_ends slots src
    pos len

let blit_string_to_chars s dst ~dpos =
  let len = String.length s in
  if dpos < 0 || dpos > Bigarray.Array1.dim dst - len then
    invalid_arg "blit_string_to_chars: range";
  blit_string_to_chars_unsafe s dst dpos

let compare_chars b1 o1 n1 b2 o2 n2 = compare_chars_unsafe b1 o1 n1 b2 o2 n2

let expand_owners ~ids ~offsets ~n ~owner =
  if n > 0 then begin
    Engine_buffer.check_range ids ~pos:0 ~len:n;
    Engine_buffer.check_range offsets ~pos:0 ~len:(n + 1);
    expand_owners_unsafe ids offsets n owner
  end

let expand_owners_seq ~ids ~offsets ~n ~owner ~seq =
  if n > 0 then begin
    Engine_buffer.check_range ids ~pos:0 ~len:n;
    Engine_buffer.check_range offsets ~pos:0 ~len:(n + 1);
    expand_owners_seq_unsafe ids offsets n owner seq
  end

external bool_logic_unsafe :
  (int[@untagged]) ->
  Engine_buffer.uint8s ->
  Engine_buffer.uint8s option ->
  Engine_buffer.uint8s ->
  Engine_buffer.uint8s option ->
  Engine_buffer.uint8s ->
  Engine_buffer.uint8s option ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_bool_logic_byte" "caml_osmk_bool_logic"
[@@noalloc]

external eq_i32_const_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.uint8s ->
  unit = "caml_osmk_eq_i32_const_byte" "caml_osmk_eq_i32_const"
[@@noalloc]

external filter_indices_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.uint8s option ->
  Engine_buffer.int32s option ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) = "caml_osmk_filter_indices_byte" "caml_osmk_filter_indices"
[@@noalloc]

external partition_keys_i64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.uint8s option ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  unit = "caml_osmk_partition_keys_i64_byte" "caml_osmk_partition_keys_i64"
[@@noalloc]

external partition_keys_i32_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.uint8s option ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  unit = "caml_osmk_partition_keys_i32_byte" "caml_osmk_partition_keys_i32"
[@@noalloc]

external window_index_unsafe :
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) = "caml_osmk_window_index_byte" "caml_osmk_window_index"
[@@noalloc]

external window_running_count_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.uint8s ->
  Engine_buffer.uint8s option ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged])
  = "caml_osmk_window_running_count_byte" "caml_osmk_window_running_count"
[@@noalloc]

external window_has_peers_unsafe :
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.uint8s ->
  unit = "caml_osmk_window_has_peers_byte" "caml_osmk_window_has_peers"
[@@noalloc]

external window_lag_validity_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.uint8s option ->
  (int[@untagged]) ->
  Engine_buffer.uint8s ->
  (int[@untagged])
  = "caml_osmk_window_lag_validity_byte" "caml_osmk_window_lag_validity"
[@@noalloc]

external window_lead_validity_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.uint8s option ->
  (int[@untagged]) ->
  Engine_buffer.uint8s ->
  (int[@untagged])
  = "caml_osmk_window_lead_validity_byte" "caml_osmk_window_lead_validity"
[@@noalloc]

external window_lag_i64_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_window_lag_u64_byte" "caml_osmk_window_lag_u64"
[@@noalloc]

external window_lag_f64_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.float64s ->
  (int[@untagged]) ->
  Engine_buffer.float64s ->
  unit = "caml_osmk_window_lag_u64_byte" "caml_osmk_window_lag_u64"
[@@noalloc]

external window_lag_i32_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  unit = "caml_osmk_window_lag_u32_byte" "caml_osmk_window_lag_u32"
[@@noalloc]

external window_lead_i64_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_window_lead_u64_byte" "caml_osmk_window_lead_u64"
[@@noalloc]

external window_lead_f64_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.float64s ->
  (int[@untagged]) ->
  Engine_buffer.float64s ->
  unit = "caml_osmk_window_lead_u64_byte" "caml_osmk_window_lead_u64"
[@@noalloc]

external window_lead_i32_unsafe :
  Engine_buffer.uint8s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  unit = "caml_osmk_window_lead_u32_byte" "caml_osmk_window_lead_u32"
[@@noalloc]

let bool_logic ~is_and ~px ~vx ~py ~vy ~out ~valid_out ~len =
  Engine_buffer.check_range px ~pos:0 ~len;
  Engine_buffer.check_range py ~pos:0 ~len;
  Engine_buffer.check_range out ~pos:0 ~len;
  Option.iter (fun v -> Engine_buffer.check_range v ~pos:0 ~len) vx;
  Option.iter (fun v -> Engine_buffer.check_range v ~pos:0 ~len) vy;
  Option.iter (fun v -> Engine_buffer.check_range v ~pos:0 ~len) valid_out;
  bool_logic_unsafe (if is_and then 1 else 0) px vx py vy out valid_out len <> 0

let eq_i32_const src ~len ~k ~equal ~out =
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range out ~pos:0 ~len;
  eq_i32_const_unsafe src len k (if equal then 1 else 0) out

let filter_indices ~cond ~valid ~sel ~len ~out_sel =
  Engine_buffer.check_range out_sel ~pos:0 ~len;
  filter_indices_unsafe cond valid sel len out_sel

let partition_keys_i64 ~keys ~valid ~len ~lower ~parts ~part_ids ~counts =
  Engine_buffer.check_range keys ~pos:0 ~len;
  Option.iter (fun v -> Engine_buffer.check_range v ~pos:0 ~len) valid;
  Engine_buffer.check_range lower ~pos:0 ~len:parts;
  Engine_buffer.check_range part_ids ~pos:0 ~len;
  Engine_buffer.check_range counts ~pos:0 ~len:parts;
  partition_keys_i64_unsafe keys valid len lower parts part_ids counts

let partition_keys_i32 ~keys ~valid ~len ~lower ~parts ~part_ids ~counts =
  Engine_buffer.check_range keys ~pos:0 ~len;
  Option.iter (fun v -> Engine_buffer.check_range v ~pos:0 ~len) valid;
  Engine_buffer.check_range lower ~pos:0 ~len:parts;
  Engine_buffer.check_range part_ids ~pos:0 ~len;
  Engine_buffer.check_range counts ~pos:0 ~len:parts;
  partition_keys_i32_unsafe keys valid len lower parts part_ids counts

let window_index ~starts ~len ~init ~out =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range out ~pos:0 ~len;
  window_index_unsafe starts len init out

let window_running_count ~starts ~cond ~valid ~len ~init ~exclusive ~out =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range cond ~pos:0 ~len;
  Option.iter (fun v -> Engine_buffer.check_range v ~pos:0 ~len) valid;
  Engine_buffer.check_range out ~pos:0 ~len;
  window_running_count_unsafe starts cond valid len init
    (if exclusive then 1 else 0)
    out

let window_has_peers ~starts ~len ~last_ends ~out =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range out ~pos:0 ~len;
  window_has_peers_unsafe starts len (if last_ends then 1 else 0) out

let window_lag_validity ~starts ~a_val ~len ~out =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Option.iter (fun v -> Engine_buffer.check_range v ~pos:0 ~len) a_val;
  Engine_buffer.check_range out ~pos:0 ~len;
  window_lag_validity_unsafe starts a_val len out <> 0

let window_lead_validity ~starts ~a_val ~len ~out =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Option.iter (fun v -> Engine_buffer.check_range v ~pos:0 ~len) a_val;
  Engine_buffer.check_range out ~pos:0 ~len;
  window_lead_validity_unsafe starts a_val len out <> 0

let window_lag_i64 ~starts ~src ~len ~dst =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  window_lag_i64_unsafe starts src len dst

let window_lag_f64 ~starts ~src ~len ~dst =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  window_lag_f64_unsafe starts src len dst

let window_lag_i32 ~starts ~src ~len ~dst =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  window_lag_i32_unsafe starts src len dst

let window_lead_i64 ~starts ~src ~len ~dst =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  window_lead_i64_unsafe starts src len dst

let window_lead_f64 ~starts ~src ~len ~dst =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  window_lead_f64_unsafe starts src len dst

let window_lead_i32 ~starts ~src ~len ~dst =
  Engine_buffer.check_range starts ~pos:0 ~len;
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  window_lead_i32_unsafe starts src len dst

external frame_blocks_fit_i32_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_frame_blocks_fit_i32_byte" "caml_osmk_frame_blocks_fit_i32"
[@@noalloc]

external rle_expand_i64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_rle_expand_i64_byte" "caml_osmk_rle_expand_i64"
[@@noalloc]

external rle_expand_i32_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmk_rle_expand_i32_byte" "caml_osmk_rle_expand_i32"
[@@noalloc]

external slice_i32_to_int_array_unsafe :
  Engine_buffer.int32s -> int -> int -> int array
  = "caml_osmk_slice_i32_to_int_array"

external slice_i64_to_int_array_unsafe :
  Engine_buffer.int64s -> int -> int -> int array
  = "caml_osmk_slice_i64_to_int_array"

external try_copy_int_array_to_i32_unsafe :
  int array ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_try_copy_int_array_to_i32_byte"
    "caml_osmk_try_copy_int_array_to_i32"
[@@noalloc]

external copy_int_array_to_i64_unsafe :
  int array ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit
  = "caml_osmk_copy_int_array_to_i64_byte" "caml_osmk_copy_int_array_to_i64"
[@@noalloc]

let frame_blocks_fit_i32 words ~pos ~stop ~count =
  if pos < 0 || stop < pos || stop > Engine_buffer.length words || count < 0
  then invalid_arg "frame_blocks_fit_i32: range";
  frame_blocks_fit_i32_unsafe words pos stop count

let rle_expand_i64 ~values ~lengths ~r ~out ~dst ~n =
  Engine_buffer.check_range values ~pos:0 ~len:r;
  Engine_buffer.check_range lengths ~pos:0 ~len:r;
  Engine_buffer.check_range out ~pos:dst ~len:n;
  rle_expand_i64_unsafe values lengths r out dst n

let rle_expand_i32 ~values ~lengths ~r ~out ~dst ~n =
  Engine_buffer.check_range values ~pos:0 ~len:r;
  Engine_buffer.check_range lengths ~pos:0 ~len:r;
  Engine_buffer.check_range out ~pos:dst ~len:n;
  rle_expand_i32_unsafe values lengths r out dst n

let slice_i32_to_int_array src ~pos ~len =
  Engine_buffer.check_range src ~pos ~len;
  slice_i32_to_int_array_unsafe src pos len

let slice_i64_to_int_array src ~pos ~len =
  Engine_buffer.check_range src ~pos ~len;
  slice_i64_to_int_array_unsafe src pos len

let try_copy_int_array_to_i32 arr ~pos ~dst ~dpos ~len =
  if pos < 0 || len < 0 || pos + len > Array.length arr then
    invalid_arg "try_copy_int_array_to_i32: arr range";
  Engine_buffer.check_range dst ~pos:dpos ~len;
  try_copy_int_array_to_i32_unsafe arr pos dst dpos len

external hilbert_key_unsafe :
  (int[@untagged]) -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmk_hilbert_key_byte" "caml_osmk_hilbert_key"
[@@noalloc]

external hilbert_of_lon_lat_i32_batch_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_hilbert_of_lon_lat_i32_batch_byte"
    "caml_osmk_hilbert_of_lon_lat_i32_batch"
[@@noalloc]

external hilbert_of_lon_lat_i64_batch_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_hilbert_of_lon_lat_i64_batch_byte"
    "caml_osmk_hilbert_of_lon_lat_i64_batch"
[@@noalloc]

let copy_int_array_to_i64 arr ~pos ~dst ~dpos ~len =
  if pos < 0 || len < 0 || pos + len > Array.length arr then
    invalid_arg "copy_int_array_to_i64: arr range";
  Engine_buffer.check_range dst ~pos:dpos ~len;
  copy_int_array_to_i64_unsafe arr pos dst dpos len

let hilbert_key ~order x y =
  if order < 1 || order > 31 then invalid_arg "Hilbert.key: order";
  let n = 1 lsl order in
  if x < 0 || x >= n || y < 0 || y >= n then
    invalid_arg "Hilbert.key: coordinates";
  hilbert_key_unsafe order x y

let hilbert_of_lon_lat lon lat =
  let lon = max (-1_800_000_000) (min 1_800_000_000 lon)
  and lat = max (-900_000_000) (min 900_000_000 lat) in
  let x = (lon + 1_800_000_000) / 2 and y = lat + 900_000_000 in
  hilbert_key_unsafe 31 x y

let hilbert_of_lon_lat_i32_batch ~lons ~lats ~dst ~len =
  Engine_buffer.check_range lons ~pos:0 ~len;
  Engine_buffer.check_range lats ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  hilbert_of_lon_lat_i32_batch_unsafe lons lats dst len <> 0

let hilbert_of_lon_lat_i64_batch ~lons ~lats ~dst ~len =
  Engine_buffer.check_range lons ~pos:0 ~len;
  Engine_buffer.check_range lats ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  hilbert_of_lon_lat_i64_batch_unsafe lons lats dst len <> 0

external check_sorted_i64_small_dict_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  string array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_i64_small_dict_byte"
    "caml_osmk_check_sorted_i64_small_dict"
[@@noalloc]

external check_sorted_i32_small_dict_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  string array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_i32_small_dict_byte"
    "caml_osmk_check_sorted_i32_small_dict"
[@@noalloc]

external check_sorted_i64_offheap_dict_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_i64_offheap_dict_byte"
    "caml_osmk_check_sorted_i64_offheap_dict"
[@@noalloc]

external check_sorted_i32_offheap_dict_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_sorted_i32_offheap_dict_byte"
    "caml_osmk_check_sorted_i32_offheap_dict"
[@@noalloc]

external check_bounds_i32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_check_bounds_i32_byte" "caml_osmk_check_bounds_i32"
[@@noalloc]

external remap_codes_i32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_remap_codes_i32_byte" "caml_osmk_remap_codes_i32"
[@@noalloc]

let check_sorted_i64_small_dict x0 codes ~small_tail ~tail_size ~pos ~len
    ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range codes ~pos ~len;
  if tail_size < 0 || tail_size > Array.length small_tail then
    invalid_arg "check_sorted_i64_small_dict: tail_size";
  check_sorted_i64_small_dict_unsafe x0 codes small_tail tail_size pos len
    (if strict then 1 else 0)

let check_sorted_i32_small_dict x0 codes ~small_tail ~tail_size ~pos ~len
    ~strict =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range codes ~pos ~len;
  if tail_size < 0 || tail_size > Array.length small_tail then
    invalid_arg "check_sorted_i32_small_dict: tail_size";
  check_sorted_i32_small_dict_unsafe x0 codes small_tail tail_size pos len
    (if strict then 1 else 0)

let check_sorted_i64_offheap_dict x0 codes ~pos ~len ~strict ~base_data
    ~base_ends ~base_n ~tail_data ~tail_ends ~tail_n =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range codes ~pos ~len;
  Engine_buffer.check_range base_ends ~pos:0 ~len:base_n;
  Engine_buffer.check_range tail_ends ~pos:0 ~len:tail_n;
  check_sorted_i64_offheap_dict_unsafe x0 codes pos len
    (if strict then 1 else 0)
    base_data base_ends base_n tail_data tail_ends tail_n

let check_sorted_i32_offheap_dict x0 codes ~pos ~len ~strict ~base_data
    ~base_ends ~base_n ~tail_data ~tail_ends ~tail_n =
  Engine_buffer.check_range x0 ~pos ~len;
  Engine_buffer.check_range codes ~pos ~len;
  Engine_buffer.check_range base_ends ~pos:0 ~len:base_n;
  Engine_buffer.check_range tail_ends ~pos:0 ~len:tail_n;
  check_sorted_i32_offheap_dict_unsafe x0 codes pos len
    (if strict then 1 else 0)
    base_data base_ends base_n tail_data tail_ends tail_n

let check_bounds_i32 src ~pos ~len ~limit =
  Engine_buffer.check_range src ~pos ~len;
  check_bounds_i32_unsafe src pos len limit

let remap_codes_i32 src ~pos ~len ~codes ~dst ~dpos =
  Engine_buffer.check_range src ~pos ~len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  remap_codes_i32_unsafe src pos len codes dst dpos

external key_index_fill_i64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.uint8s option ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  int array ->
  unit = "caml_osmk_key_index_fill_i64_byte" "caml_osmk_key_index_fill_i64"
[@@noalloc]

external key_index_fill_i32_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.uint8s option ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  int array ->
  unit = "caml_osmk_key_index_fill_i32_byte" "caml_osmk_key_index_fill_i32"
[@@noalloc]

external add_const_i64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  unit = "caml_osmk_add_const_i64_byte" "caml_osmk_add_const_i64"
[@@noalloc]

external key_index_dedup_i64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_key_index_dedup_i64_byte" "caml_osmk_key_index_dedup_i64"
[@@noalloc]

external key_index_build_dir_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_key_index_build_dir_byte" "caml_osmk_key_index_build_dir"
[@@noalloc]

external split_chunk_order_unsafe :
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  int array ->
  (int[@untagged])
  = "caml_osmk_split_chunk_order_byte" "caml_osmk_split_chunk_order"
[@@noalloc]

external split_chunk_order_i32_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  int array ->
  (int[@untagged])
  = "caml_osmk_split_chunk_order_i32_byte" "caml_osmk_split_chunk_order_i32"
[@@noalloc]

external merge_semi_anti_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  int array ->
  unit = "caml_osmk_merge_semi_anti_byte" "caml_osmk_merge_semi_anti"
[@@noalloc]

external merge_inner_left_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  int array ->
  int array ->
  (int[@untagged])
  = "caml_osmk_merge_inner_left_byte" "caml_osmk_merge_inner_left"
[@@noalloc]

let key_index_fill_i64 ~src ~valid ~n ~base_row ~dst_keys ~dst_rows ~dpos
    ~out_stats =
  Engine_buffer.check_range src ~pos:0 ~len:n;
  (match valid with
  | None -> ()
  | Some v -> Engine_buffer.check_range v ~pos:0 ~len:n);
  if Array.length out_stats < 6 then invalid_arg "key_index_fill_i64: out_stats";
  key_index_fill_i64_unsafe src valid n base_row dst_keys dst_rows dpos
    out_stats

let key_index_fill_i32 ~src ~valid ~n ~base_row ~dst_keys ~dst_rows ~dpos
    ~out_stats =
  Engine_buffer.check_range src ~pos:0 ~len:n;
  (match valid with
  | None -> ()
  | Some v -> Engine_buffer.check_range v ~pos:0 ~len:n);
  if Array.length out_stats < 6 then invalid_arg "key_index_fill_i32: out_stats";
  key_index_fill_i32_unsafe src valid n base_row dst_keys dst_rows dpos
    out_stats

external add_const_i64_rel : Engine_buffer.int64s -> int -> int -> int64 -> unit
  = "caml_osmk_add_const_i64_rel"

external key_index_dedup_i64_rel :
  Engine_buffer.int64s -> Engine_buffer.int32s -> int -> int -> int
  = "caml_osmk_key_index_dedup_i64_rel"

external key_index_build_dir_rel :
  Engine_buffer.int64s ->
  int ->
  int ->
  int ->
  Engine_buffer.int32s ->
  int ->
  int ->
  unit
  = "caml_osmk_key_index_build_dir_rel_byte" "caml_osmk_key_index_build_dir_rel"

let add_const_i64 buf ~pos ~len ~delta =
  Engine_buffer.check_range buf ~pos ~len;
  if len >= page_rel_threshold then add_const_i64_rel buf pos len delta
  else add_const_i64_unsafe buf pos len delta

let key_index_dedup_i64 ~keys ~rows ~len ~unique =
  Engine_buffer.check_range keys ~pos:0 ~len;
  Engine_buffer.check_range rows ~pos:0 ~len;
  let u = if unique then 1 else 0 in
  if len >= page_rel_threshold then key_index_dedup_i64_rel keys rows len u
  else key_index_dedup_i64_unsafe keys rows len u

let key_index_build_dir ~keys ~size ~min ~shift ~dir ~b0 ~b1 =
  Engine_buffer.check_range keys ~pos:0 ~len:size;
  if b0 <= b1 then Engine_buffer.check_range dir ~pos:b0 ~len:(b1 - b0 + 1);
  if b1 - b0 >= page_rel_threshold then
    key_index_build_dir_rel keys size min shift dir b0 b1
  else key_index_build_dir_unsafe keys size min shift dir b0 b1

let split_chunk_order ~order ~base ~len ~starts ~nchunks ~uniform_shift ~uniform
    ~ids ~offs =
  if base < 0 || len < 0 || base + len > Array.length order then
    invalid_arg "split_chunk_order: order range";
  if nchunks < 1 || Array.length starts < nchunks + 1 then
    invalid_arg "split_chunk_order: starts";
  if nchunks > 1 && Array.length ids < len then
    invalid_arg "split_chunk_order: ids";
  if Array.length offs < len then invalid_arg "split_chunk_order: offs";
  split_chunk_order_unsafe order base len starts nchunks uniform_shift uniform
    ids offs
  <> 0

let split_chunk_order_i32 ~order ~base ~len ~starts ~nchunks ~uniform_shift
    ~uniform ~ids ~offs =
  if base < 0 || len < 0 || base + len > Bigarray.Array1.dim order then
    invalid_arg "split_chunk_order_i32: order range";
  if nchunks < 1 || Array.length starts < nchunks + 1 then
    invalid_arg "split_chunk_order_i32: starts";
  if nchunks > 1 && Array.length ids < len then
    invalid_arg "split_chunk_order_i32: ids";
  if Array.length offs < len then invalid_arg "split_chunk_order_i32: offs";
  split_chunk_order_i32_unsafe order base len starts nchunks uniform_shift
    uniform ids offs
  <> 0

let merge_semi_anti ~lx64 ~lx32 ~lx_is_i64 ~sel ~has_sel ~nrows ~rx64 ~rx32
    ~rx_is_i64 ~base ~lim ~semi ~out_sel ~state =
  if Array.length state < 6 then invalid_arg "merge_semi_anti: state";
  merge_semi_anti_unsafe lx64 lx32
    (if lx_is_i64 then 1 else 0)
    sel
    (if has_sel then 1 else 0)
    nrows rx64 rx32
    (if rx_is_i64 then 1 else 0)
    base lim
    (if semi then 1 else 0)
    out_sel state

let merge_inner_left ~lx64 ~lx32 ~lx_is_i64 ~sel ~has_sel ~nrows ~rx64 ~rx32
    ~rx_is_i64 ~base ~lim ~is_left ~lrows ~rrows ~state =
  if Array.length state < 8 then invalid_arg "merge_inner_left: state";
  merge_inner_left_unsafe lx64 lx32
    (if lx_is_i64 then 1 else 0)
    sel
    (if has_sel then 1 else 0)
    nrows rx64 rx32
    (if rx_is_i64 then 1 else 0)
    base lim
    (if is_left then 1 else 0)
    lrows rrows state

external blit_f32_to_bytes_unsafe :
  (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  bytes ->
  int ->
  unit = "caml_osmk_blit_f32_to_bytes"
[@@noalloc]

external blit_i32_to_bytes_unsafe :
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  bytes ->
  int ->
  unit = "caml_osmk_blit_i32_to_bytes"
[@@noalloc]

external blit_f64_to_bytes_unsafe :
  (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  bytes ->
  int ->
  unit = "caml_osmk_blit_f64_to_bytes"
[@@noalloc]

let blit_f32_to_bytes src dst ~off =
  let n = Bigarray.Array1.dim src in
  if off < 0 || off + (4 * n) > Bytes.length dst then
    invalid_arg "blit_f32_to_bytes: range";
  if Sys.big_endian then Reference.blit_f32_to_bytes src dst ~off
  else blit_f32_to_bytes_unsafe src dst off

let blit_i32_to_bytes src dst ~off =
  let n = Bigarray.Array1.dim src in
  if off < 0 || off + (4 * n) > Bytes.length dst then
    invalid_arg "blit_i32_to_bytes: range";
  if Sys.big_endian then Reference.blit_i32_to_bytes src dst ~off
  else blit_i32_to_bytes_unsafe src dst off

let blit_f64_to_bytes src dst ~off =
  let n = Bigarray.Array1.dim src in
  if off < 0 || off + (8 * n) > Bytes.length dst then
    invalid_arg "blit_f64_to_bytes: range";
  if Sys.big_endian then Reference.blit_f64_to_bytes src dst ~off
  else blit_f64_to_bytes_unsafe src dst off

external checksum_v2_int64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmk_checksum_v2_int64_byte" "caml_osmk_checksum_v2_int64"
[@@noalloc]

external checksum_v2_int64_rel : Engine_buffer.int64s -> int -> int -> int
  = "caml_osmk_checksum_v2_int64_rel"

let checksum_v2_int64 words ~pos ~len =
  Engine_buffer.check_range words ~pos ~len;
  if len >= page_rel_threshold then checksum_v2_int64_rel words pos len
  else checksum_v2_int64_unsafe words pos len

external merge_drain1_unsafe :
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s array ->
  Engine_buffer.int32s array ->
  bool array ->
  int array ->
  int array ->
  bool array ->
  int array ->
  int array ->
  int array ->
  int array ->
  int array ->
  unit = "caml_osmk_merge_drain1_byte" "caml_osmk_merge_drain1"
[@@noalloc]

let merge_drain1 ~k ~batch_size ~k0_mode ~k0_i64 ~k0_i32 ~k0_is32 ~src_pos
    ~src_len ~alive ~tree ~cur_k0 ~buf_src ~buf_row ~state =
  if k < 2 || k > 256 then
    Reference.merge_drain1 ~k ~batch_size ~k0_mode ~k0_i64 ~k0_i32 ~k0_is32
      ~src_pos ~src_len ~alive ~tree ~cur_k0 ~buf_src ~buf_row ~state
  else
    merge_drain1_unsafe k batch_size k0_mode k0_i64 k0_i32 k0_is32 src_pos
      src_len alive tree cur_k0 buf_src buf_row state

external merge_drain2_unsafe :
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s array ->
  Engine_buffer.int32s array ->
  bool array ->
  Engine_buffer.int64s array ->
  Engine_buffer.int32s array ->
  bool array ->
  int array ->
  int array ->
  bool array ->
  int array ->
  int array ->
  int array ->
  int array ->
  int array ->
  int array ->
  unit = "caml_osmk_merge_drain2_byte" "caml_osmk_merge_drain2"
[@@noalloc]

let merge_drain2 ~k ~batch_size ~k0_mode ~k1_mode ~k0_i64 ~k0_i32 ~k0_is32
    ~k1_i64 ~k1_i32 ~k1_is32 ~src_pos ~src_len ~alive ~tree ~cur_k0 ~cur_k1
    ~buf_src ~buf_row ~state =
  if k < 2 || k > 256 then
    Reference.merge_drain2 ~k ~batch_size ~k0_mode ~k1_mode ~k0_i64 ~k0_i32
      ~k0_is32 ~k1_i64 ~k1_i32 ~k1_is32 ~src_pos ~src_len ~alive ~tree ~cur_k0
      ~cur_k1 ~buf_src ~buf_row ~state
  else
    merge_drain2_unsafe k batch_size k0_mode k1_mode k0_i64 k0_i32 k0_is32
      k1_i64 k1_i32 k1_is32 src_pos src_len alive tree cur_k0 cur_k1 buf_src
      buf_row state

external normalize_i64_unsafe :
  Engine_buffer.int64s ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) = "caml_osmk_normalize_i64_byte" "caml_osmk_normalize_i64"
[@@noalloc]

external normalize_i32_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) = "caml_osmk_normalize_i32_byte" "caml_osmk_normalize_i32"
[@@noalloc]

let empty_u8_norm = Engine_buffer.create Engine_buffer.uint8 0

let normalize_i64 ~src ~valid ~len ~dst =
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  match valid with
  | None -> normalize_i64_unsafe src empty_u8_norm 0 len dst
  | Some v ->
      Engine_buffer.check_range v ~pos:0 ~len;
      normalize_i64_unsafe src v 1 len dst

let normalize_i32 ~src ~valid ~len ~dst =
  Engine_buffer.check_range src ~pos:0 ~len;
  Engine_buffer.check_range dst ~pos:0 ~len;
  match valid with
  | None -> normalize_i32_unsafe src empty_u8_norm 0 len dst
  | Some v ->
      Engine_buffer.check_range v ~pos:0 ~len;
      normalize_i32_unsafe src v 1 len dst

external run_starts_i64_unsafe :
  Engine_buffer.int64s -> (int[@untagged]) -> int array -> (int[@untagged])
  = "caml_osmk_run_starts_i64_byte" "caml_osmk_run_starts_i64"
[@@noalloc]

external run_starts_i32_unsafe :
  Engine_buffer.int32s -> (int[@untagged]) -> int array -> (int[@untagged])
  = "caml_osmk_run_starts_i32_byte" "caml_osmk_run_starts_i32"
[@@noalloc]

let run_starts_i64 ~src ~len ~out =
  Engine_buffer.check_range src ~pos:0 ~len;
  if len > Array.length out then invalid_arg "run_starts_i64: out";
  run_starts_i64_unsafe src len out

let run_starts_i32 ~src ~len ~out =
  Engine_buffer.check_range src ~pos:0 ~len;
  if len > Array.length out then invalid_arg "run_starts_i32: out";
  run_starts_i32_unsafe src len out

external shift_offsets_i64_unsafe :
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int64[@unboxed]) ->
  unit = "caml_osmk_shift_offsets_i64_byte" "caml_osmk_shift_offsets_i64"
[@@noalloc]

let shift_offsets_i64 ~src ~pos ~dst ~dpos ~len ~shift =
  Engine_buffer.check_range src ~pos ~len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  shift_offsets_i64_unsafe src pos dst dpos len shift

external widen_i32_to_i64_unsafe :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_osmk_widen_i32_to_i64_byte" "caml_osmk_widen_i32_to_i64"
[@@noalloc]

let widen_i32_to_i64 ~src ~pos ~dst ~dpos ~len =
  Engine_buffer.check_range src ~pos ~len;
  Engine_buffer.check_range dst ~pos:dpos ~len;
  widen_i32_to_i64_unsafe src pos dst dpos len

external rice32_encode_zigzag : int array -> string
  = "caml_osmk_rice32_encode_zigzag"

external rice32_encode_zigzag_len : int array -> int -> string
  = "caml_osmk_rice32_encode_zigzag_len"

external dict_probe_batch_unsafe :
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  int ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  int ->
  Engine_buffer.int32s ->
  unit = "caml_osmk_dict_probe_batch_byte" "caml_osmk_dict_probe_batch"

let dict_probe_batch ~base_data ~base_ends ~base ~tail_data ~tail_ends ~slots
    ~src_data ~src_ends ~src_ids ~len ~out_codes =
  Engine_buffer.check_range src_ids ~pos:0 ~len;
  Engine_buffer.check_range out_codes ~pos:0 ~len;
  dict_probe_batch_unsafe base_data base_ends base tail_data tail_ends slots
    src_data src_ends src_ids len out_codes

external dict_collect_misses_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged])
  = "caml_osmk_dict_collect_misses_byte" "caml_osmk_dict_collect_misses"
[@@noalloc]

let empty_u8_dict = Engine_buffer.create Engine_buffer.uint8 0

let dict_collect_misses ~src_codes ~valid ~pos ~len ~remap ~out_uniq =
  Engine_buffer.check_range src_codes ~pos ~len;
  let v, hv =
    match valid with
    | None -> (empty_u8_dict, 0)
    | Some v ->
        Engine_buffer.check_range v ~pos ~len;
        (v, 1)
  in
  if Bigarray.Array1.dim out_uniq < Bigarray.Array1.dim remap then
    invalid_arg "dict_collect_misses: out_uniq too small";
  dict_collect_misses_unsafe src_codes v hv pos len remap out_uniq

external dict_remap_codes_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.uint8s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged])
  = "caml_osmk_dict_remap_codes_byte" "caml_osmk_dict_remap_codes"
[@@noalloc]

let dict_remap_codes ~src_codes ~valid ~pos ~dst_codes ~dpos ~len ~remap =
  Engine_buffer.check_range src_codes ~pos ~len;
  Engine_buffer.check_range dst_codes ~pos:dpos ~len;
  let v, hv =
    match valid with
    | None -> (empty_u8_dict, 0)
    | Some v ->
        Engine_buffer.check_range v ~pos ~len;
        (v, 1)
  in
  dict_remap_codes_unsafe src_codes v hv pos dst_codes dpos len remap

external csr_add_degrees_unsafe :
  Engine_buffer.int32s -> int -> Engine_buffer.int32s -> unit
  = "caml_osmk_csr_add_degrees"

let csr_add_degrees ~tails ~len ~deg =
  Engine_buffer.check_range tails ~pos:0 ~len;
  csr_add_degrees_unsafe tails len deg

external csr_scatter_arcs_unsafe :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  int ->
  int ->
  int ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int64s ->
  unit = "caml_osmk_csr_scatter_arcs_byte" "caml_osmk_csr_scatter_arcs"

let csr_scatter_arcs ~tails ~heads ~lengths ~arc_edges ~w_flat ~w_stride ~np
    ~len ~first_out ~cursor ~out_head ~out_length ~out_arc_edge
    ~(out_metrics : Engine_buffer.int32s Chunk_ptrs.t) =
  Engine_buffer.check_range tails ~pos:0 ~len;
  Engine_buffer.check_range heads ~pos:0 ~len;
  Engine_buffer.check_range lengths ~pos:0 ~len;
  Engine_buffer.check_range arc_edges ~pos:0 ~len;
  if np <> Array.length out_metrics.bufs then invalid_arg "csr_scatter_arcs: np";
  if np > 0 && w_stride < len then invalid_arg "csr_scatter_arcs: w_stride";
  if np > 0 then Engine_buffer.check_range w_flat ~pos:0 ~len:(np * w_stride);
  csr_scatter_arcs_unsafe tails heads lengths arc_edges w_flat w_stride np len
    first_out cursor out_head out_length out_arc_edge out_metrics.ptrs;
  ignore (Sys.opaque_identity out_metrics.bufs)

external csr_sort_tails_unsafe :
  int ->
  int ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int64s ->
  int ->
  unit = "caml_osmk_csr_sort_tails_byte" "caml_osmk_csr_sort_tails"

let csr_sort_tails ~u_start ~u_end ~first_out ~arc_edge ~head ~length
    ~(out_metrics : Engine_buffer.int32s Chunk_ptrs.t) =
  if u_start < 0 || u_end < u_start || u_end >= Engine_buffer.length first_out
  then invalid_arg "csr_sort_tails: range";
  let np = Array.length out_metrics.bufs in
  csr_sort_tails_unsafe u_start u_end first_out arc_edge head length
    out_metrics.ptrs np;
  ignore (Sys.opaque_identity out_metrics.bufs)

external pbf_sort_tags_unsafe :
  string ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  unit = "caml_osmk_pbf_sort_tags_byte" "caml_osmk_pbf_sort_tags"
[@@noalloc]

let pbf_sort_tags ~sdata ~soffs ~ns ~offsets ~keys ~vals =
  let total = Engine_buffer.length keys in
  let n_entities = Engine_buffer.length offsets - 1 in
  if total > 1 && n_entities > 0 && ns > 0 then begin
    if Engine_buffer.length vals < total then invalid_arg "pbf_sort_tags: vals";
    if Engine_buffer.length soffs < ns + 1 then
      invalid_arg "pbf_sort_tags: soffs";
    pbf_sort_tags_unsafe sdata (String.length sdata) soffs ns offsets n_entities
      keys vals total
  end

external zlib_deflate_raw_unsafe : string -> string
  = "caml_osmk_zlib_deflate_raw"

let zlib_deflate_raw ~fallback:_ s = zlib_deflate_raw_unsafe s
