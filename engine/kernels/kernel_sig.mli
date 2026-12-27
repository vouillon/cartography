(** The signature shared by every implementation of the kernels.

    A kernel works on the range [\[pos, pos + len)] of its buffers and raises
    [Invalid_argument] if that range is out of bounds. *)

module type S = sig
  val sum_int32 : Engine_buffer.int32s -> pos:int -> len:int -> int
  (** Sum of the elements. Exact for [len < 2{^31}], which keeps the sum within
      63 bits. *)

  val delta_decode_int64 : Engine_buffer.int64s -> pos:int -> len:int -> unit
  (** In-place inclusive prefix sum, i.e. delta decoding with the first element
      as base: element [i] becomes the sum of elements [pos..i]. Arithmetic
      wraps modulo 2{^ 64}. *)

  val radix_sort :
    Engine_buffer.int64s ->
    Engine_buffer.int32s ->
    Engine_buffer.int64s ->
    Engine_buffer.int32s ->
    len:int ->
    bits:int ->
    unit
  (** [radix_sort keys idx tmp_keys tmp_idx ~len ~bits] sorts the first [len]
      pairs [(keys.{i}, idx.{i})] by key, the key read as an unsigned 64-bit
      integer, of which only the low [bits] bits (0 to 64) may be non-zero. The
      sort is stable: pairs with equal keys keep their order. The result is in
      [keys] and [idx]; [tmp_keys] and [tmp_idx], of at least [len] elements,
      are scratch space. *)

  val min_max_int64 :
    Engine_buffer.int64s -> pos:int -> len:int -> int64 * int64

  val min_max_int32 :
    Engine_buffer.int32s -> pos:int -> len:int -> int32 * int32

  val delta_min_max_int64 :
    Engine_buffer.int64s -> pos:int -> len:int -> int64 * int64

  val delta_min_max_int32 :
    Engine_buffer.int32s -> pos:int -> len:int -> int64 * int64

  val pack_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    len:int ->
    base:int64 ->
    width:int ->
    Engine_buffer.int64s ->
    dst:int ->
    unit

  val pack_int32 :
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    base:int64 ->
    width:int ->
    Engine_buffer.int64s ->
    dst:int ->
    unit

  val pack_deltas_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    len:int ->
    base:int64 ->
    width:int ->
    Engine_buffer.int64s ->
    dst:int ->
    unit

  val pack_deltas_int32 :
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    base:int64 ->
    width:int ->
    Engine_buffer.int64s ->
    dst:int ->
    unit

  val count_runs_bounded_int64 :
    Engine_buffer.int64s -> pos:int -> len:int -> limit:int -> int

  val count_runs_bounded_int32 :
    Engine_buffer.int32s -> pos:int -> len:int -> limit:int -> int

  val unpack_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    width:int ->
    base:int64 ->
    Engine_buffer.int64s ->
    dst:int ->
    len:int ->
    unit

  val unpack_int32 :
    Engine_buffer.int64s ->
    pos:int ->
    width:int ->
    base:int64 ->
    Engine_buffer.int32s ->
    dst:int ->
    len:int ->
    unit

  val unpack_delta_int32_checked :
    Engine_buffer.int64s ->
    pos:int ->
    width:int ->
    base:int64 ->
    acc:int ->
    Engine_buffer.int32s ->
    dst:int ->
    len:int ->
    bool

  val delta_decode_int32 : Engine_buffer.int32s -> pos:int -> len:int -> unit

  val lengths_to_offsets_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    Engine_buffer.int64s ->
    len:int ->
    max_elements:int64 ->
    int

  val try_narrow_i64_to_i32 :
    Engine_buffer.int64s ->
    pos:int ->
    Engine_buffer.int32s ->
    dst:int ->
    len:int ->
    bool

  val pack_bits :
    Engine_buffer.uint8s ->
    pos:int ->
    len:int ->
    Engine_buffer.int64s ->
    dst:int ->
    unit

  val unpack_bits :
    Engine_buffer.int64s ->
    pos:int ->
    Engine_buffer.uint8s ->
    dst:int ->
    len:int ->
    unit

  val count_zero_bytes : Engine_buffer.uint8s -> pos:int -> len:int -> int
  val checksum_int64 : Engine_buffer.int64s -> pos:int -> len:int -> int

  val key_index_probe :
    keys:Engine_buffer.int64s ->
    rows:Engine_buffer.int32s ->
    dir:Engine_buffer.int32s ->
    min:int ->
    max:int ->
    shift:int ->
    size:int ->
    probes:Engine_buffer.int64s ->
    pos:int ->
    len:int ->
    out:Engine_buffer.int32s ->
    dst:int ->
    unit

  val dict_build_index :
    data:(char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    ends:Engine_buffer.int64s ->
    n:int ->
    slots:Engine_buffer.int32s ->
    int

  val check_sorted_int64 :
    Engine_buffer.int64s -> pos:int -> len:int -> strict:bool -> int

  val check_sorted_int32 :
    Engine_buffer.int32s -> pos:int -> len:int -> strict:bool -> int

  val check_sorted_int64_int64 :
    Engine_buffer.int64s ->
    Engine_buffer.int64s ->
    pos:int ->
    len:int ->
    strict:bool ->
    int

  val check_sorted_int64_int32 :
    Engine_buffer.int64s ->
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    strict:bool ->
    int

  val check_sorted_int32_int32 :
    Engine_buffer.int32s ->
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    strict:bool ->
    int

  val pbf_packed_count : string -> pos:int -> len:int -> int

  val pbf_delta_zigzag :
    string -> pos:int -> len:int -> Engine_buffer.int64s -> dst_pos:int -> int

  val pbf_delta_coords :
    string ->
    pos:int ->
    len:int ->
    Engine_buffer.int32s ->
    dst_pos:int ->
    offset:int ->
    granularity:int ->
    int

  val pbf_string_ids :
    string ->
    pos:int ->
    len:int ->
    Engine_buffer.int32s ->
    dst_pos:int ->
    strings:int ->
    int

  val pbf_dense_tags :
    string ->
    pos:int ->
    len:int ->
    nodes:int ->
    offsets:Engine_buffer.int32s ->
    offsets_pos:int ->
    keys:Engine_buffer.int32s ->
    values:Engine_buffer.int32s ->
    tags_pos:int ->
    strings:int ->
    int

  val pbf_scan_way_group :
    string ->
    pos:int ->
    len:int ->
    way_buf:Engine_buffer.int64s ->
    way_off:int ->
    stats:Engine_buffer.int64s ->
    int

  val pbf_fill_ways :
    string ->
    way_buf:Engine_buffer.int64s ->
    n_ways:int ->
    nstrings:int ->
    ids:Engine_buffer.int64s ->
    ref_offsets:Engine_buffer.int32s ->
    refs:Engine_buffer.int64s ->
    tag_offsets:Engine_buffer.int32s ->
    tag_keys:Engine_buffer.int32s ->
    tag_vals:Engine_buffer.int32s ->
    totals:Engine_buffer.int64s ->
    int

  val runs_of_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    len:int ->
    values:Engine_buffer.int64s ->
    lengths:Engine_buffer.int64s ->
    r:int ->
    unit

  val runs_of_int32 :
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    values:Engine_buffer.int64s ->
    lengths:Engine_buffer.int64s ->
    r:int ->
    unit

  val gather_i64 :
    src:Engine_buffer.int64s ->
    rows:int array ->
    dst:Engine_buffer.int64s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_f64 :
    src:Engine_buffer.float64s ->
    rows:int array ->
    dst:Engine_buffer.float64s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_i32 :
    src:Engine_buffer.int32s ->
    rows:int array ->
    dst:Engine_buffer.int32s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_i32_to_i64 :
    src:Engine_buffer.int32s ->
    rows:int array ->
    dst:Engine_buffer.int64s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_bool :
    src:Engine_buffer.uint8s ->
    rows:int array ->
    dst:Engine_buffer.uint8s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_validity :
    src:Engine_buffer.uint8s ->
    rows:int array ->
    dst:Engine_buffer.uint8s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    bool

  val validity_from_rows :
    rows:int array -> dst:Engine_buffer.uint8s -> dpos:int -> len:int -> bool

  val gather_list_offsets :
    src_offs:Engine_buffer.int64s ->
    rows:int array ->
    dst_offs:Engine_buffer.int64s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    int

  val gather_list_i64 :
    src_offs:Engine_buffer.int64s ->
    src_vals:Engine_buffer.int64s ->
    rows:int array ->
    dst:Engine_buffer.int64s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_list_f64 :
    src_offs:Engine_buffer.int64s ->
    src_vals:Engine_buffer.float64s ->
    rows:int array ->
    dst:Engine_buffer.float64s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_list_i32 :
    src_offs:Engine_buffer.int64s ->
    src_vals:Engine_buffer.int32s ->
    rows:int array ->
    dst:Engine_buffer.int32s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_list_i32_to_i64 :
    src_offs:Engine_buffer.int64s ->
    src_vals:Engine_buffer.int32s ->
    rows:int array ->
    dst:Engine_buffer.int64s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_list_bool :
    src_offs:Engine_buffer.int64s ->
    src_vals:Engine_buffer.uint8s ->
    rows:int array ->
    dst:Engine_buffer.uint8s ->
    dpos:int ->
    len:int ->
    missing:bool ->
    unit

  val gather_chunks_i64 :
    chunks:Engine_buffer.int64s Chunk_ptrs.t ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.int64s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_chunks_f64 :
    chunks:Engine_buffer.float64s Chunk_ptrs.t ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.float64s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_chunks_i32 :
    chunks:Engine_buffer.int32s Chunk_ptrs.t ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.int32s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_chunks_bool :
    chunks:Engine_buffer.uint8s Chunk_ptrs.t ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.uint8s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_chunks_int_mixed :
    chunks:Chunk_ptrs.mixed_int ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.int64s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_chunks_validity :
    chunks:Engine_buffer.uint8s option Chunk_ptrs.t ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.uint8s ->
    len:int ->
    nulls:bool ->
    bool

  val build_list_offsets_chunks :
    chunk_offs:Engine_buffer.int64s Chunk_ptrs.t ->
    validities:Engine_buffer.uint8s option Chunk_ptrs.t ->
    no_validity:bool ->
    ids:int array ->
    offsets:int array ->
    dst_offs:Engine_buffer.int64s ->
    len:int ->
    nulls:bool ->
    int

  val gather_list_chunks_i32 :
    chunk_offs:Engine_buffer.int64s Chunk_ptrs.t ->
    chunk_vals:Engine_buffer.int32s Chunk_ptrs.t ->
    validities:Engine_buffer.uint8s option Chunk_ptrs.t ->
    no_validity:bool ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.int32s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_list_chunks_i64 :
    chunk_offs:Engine_buffer.int64s Chunk_ptrs.t ->
    chunk_vals:Engine_buffer.int64s Chunk_ptrs.t ->
    validities:Engine_buffer.uint8s option Chunk_ptrs.t ->
    no_validity:bool ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.int64s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_list_chunks_f64 :
    chunk_offs:Engine_buffer.int64s Chunk_ptrs.t ->
    chunk_vals:Engine_buffer.float64s Chunk_ptrs.t ->
    validities:Engine_buffer.uint8s option Chunk_ptrs.t ->
    no_validity:bool ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.float64s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_list_chunks_int_mixed :
    chunk_offs:Engine_buffer.int64s Chunk_ptrs.t ->
    chunk_vals:Chunk_ptrs.mixed_int ->
    validities:Engine_buffer.uint8s option Chunk_ptrs.t ->
    no_validity:bool ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.int64s ->
    len:int ->
    nulls:bool ->
    unit

  val gather_list_chunks_bool :
    chunk_offs:Engine_buffer.int64s Chunk_ptrs.t ->
    chunk_vals:Engine_buffer.uint8s Chunk_ptrs.t ->
    validities:Engine_buffer.uint8s option Chunk_ptrs.t ->
    no_validity:bool ->
    ids:int array ->
    offsets:int array ->
    dst:Engine_buffer.uint8s ->
    len:int ->
    nulls:bool ->
    unit

  val page_plan_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    len:int ->
    runs_allowed:bool ->
    frame_bases:Engine_buffer.int64s ->
    frame_widths:Engine_buffer.uint8s ->
    delta_bases:Engine_buffer.int64s ->
    delta_widths:Engine_buffer.uint8s ->
    stats:Engine_buffer.int64s ->
    unit

  val page_plan_int32 :
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    runs_allowed:bool ->
    frame_bases:Engine_buffer.int64s ->
    frame_widths:Engine_buffer.uint8s ->
    delta_bases:Engine_buffer.int64s ->
    delta_widths:Engine_buffer.uint8s ->
    stats:Engine_buffer.int64s ->
    unit

  val pack_frame_plan_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    len:int ->
    bases:Engine_buffer.int64s ->
    widths:Engine_buffer.uint8s ->
    words:Engine_buffer.int64s ->
    dst:int ->
    cost:int ->
    unit

  val pack_delta_plan_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    len:int ->
    bases:Engine_buffer.int64s ->
    widths:Engine_buffer.uint8s ->
    words:Engine_buffer.int64s ->
    dst:int ->
    cost:int ->
    unit

  val pack_frame_plan_int32 :
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    bases:Engine_buffer.int64s ->
    widths:Engine_buffer.uint8s ->
    words:Engine_buffer.int64s ->
    dst:int ->
    cost:int ->
    unit

  val pack_delta_plan_int32 :
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    bases:Engine_buffer.int64s ->
    widths:Engine_buffer.uint8s ->
    words:Engine_buffer.int64s ->
    dst:int ->
    cost:int ->
    unit

  val decode_blocks_int64 :
    Engine_buffer.int64s ->
    pos:int ->
    stop:int ->
    out:Engine_buffer.int64s ->
    dst:int ->
    count:int ->
    int

  val decode_blocks_int32 :
    Engine_buffer.int64s ->
    pos:int ->
    stop:int ->
    out:Engine_buffer.int32s ->
    dst:int ->
    count:int ->
    int

  val decode_delta_blocks_int32_checked :
    Engine_buffer.int64s ->
    pos:int ->
    stop:int ->
    acc:int ->
    out:Engine_buffer.int32s ->
    dst:int ->
    count:int ->
    int

  val dict_probe_string :
    base_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    base_ends:Engine_buffer.int64s ->
    base:int ->
    tail_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    tail_ends:Engine_buffer.int64s ->
    slots:Engine_buffer.int32s ->
    string ->
    int

  val dict_probe_chars :
    base_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    base_ends:Engine_buffer.int64s ->
    base:int ->
    tail_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    tail_ends:Engine_buffer.int64s ->
    slots:Engine_buffer.int32s ->
    (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    pos:int ->
    len:int ->
    int

  val blit_string_to_chars :
    string ->
    (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    dpos:int ->
    unit

  val compare_chars :
    (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    int ->
    int ->
    (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    int ->
    int ->
    int

  val expand_owners :
    ids:Engine_buffer.int64s ->
    offsets:Engine_buffer.int32s ->
    n:int ->
    owner:Engine_buffer.int64s ->
    unit

  val expand_owners_seq :
    ids:Engine_buffer.int64s ->
    offsets:Engine_buffer.int32s ->
    n:int ->
    owner:Engine_buffer.int64s ->
    seq:Engine_buffer.int32s ->
    unit

  val bool_logic :
    is_and:bool ->
    px:Engine_buffer.uint8s ->
    vx:Engine_buffer.uint8s option ->
    py:Engine_buffer.uint8s ->
    vy:Engine_buffer.uint8s option ->
    out:Engine_buffer.uint8s ->
    valid_out:Engine_buffer.uint8s option ->
    len:int ->
    bool

  val eq_i32_const :
    Engine_buffer.int32s ->
    len:int ->
    k:int ->
    equal:bool ->
    out:Engine_buffer.uint8s ->
    unit

  val filter_indices :
    cond:Engine_buffer.uint8s ->
    valid:Engine_buffer.uint8s option ->
    sel:Engine_buffer.int32s option ->
    len:int ->
    out_sel:Engine_buffer.int32s ->
    int

  val partition_keys_i64 :
    keys:Engine_buffer.int64s ->
    valid:Engine_buffer.uint8s option ->
    len:int ->
    lower:Engine_buffer.int64s ->
    parts:int ->
    part_ids:Engine_buffer.int32s ->
    counts:Engine_buffer.int32s ->
    unit

  val partition_keys_i32 :
    keys:Engine_buffer.int32s ->
    valid:Engine_buffer.uint8s option ->
    len:int ->
    lower:Engine_buffer.int64s ->
    parts:int ->
    part_ids:Engine_buffer.int32s ->
    counts:Engine_buffer.int32s ->
    unit

  val window_index :
    starts:Engine_buffer.uint8s ->
    len:int ->
    init:int ->
    out:Engine_buffer.int64s ->
    int

  val window_running_count :
    starts:Engine_buffer.uint8s ->
    cond:Engine_buffer.uint8s ->
    valid:Engine_buffer.uint8s option ->
    len:int ->
    init:int ->
    exclusive:bool ->
    out:Engine_buffer.int64s ->
    int

  val window_has_peers :
    starts:Engine_buffer.uint8s ->
    len:int ->
    last_ends:bool ->
    out:Engine_buffer.uint8s ->
    unit

  val window_lag_validity :
    starts:Engine_buffer.uint8s ->
    a_val:Engine_buffer.uint8s option ->
    len:int ->
    out:Engine_buffer.uint8s ->
    bool

  val window_lead_validity :
    starts:Engine_buffer.uint8s ->
    a_val:Engine_buffer.uint8s option ->
    len:int ->
    out:Engine_buffer.uint8s ->
    bool

  val window_lag_i64 :
    starts:Engine_buffer.uint8s ->
    src:Engine_buffer.int64s ->
    len:int ->
    dst:Engine_buffer.int64s ->
    unit

  val window_lag_f64 :
    starts:Engine_buffer.uint8s ->
    src:Engine_buffer.float64s ->
    len:int ->
    dst:Engine_buffer.float64s ->
    unit

  val window_lag_i32 :
    starts:Engine_buffer.uint8s ->
    src:Engine_buffer.int32s ->
    len:int ->
    dst:Engine_buffer.int32s ->
    unit

  val window_lead_i64 :
    starts:Engine_buffer.uint8s ->
    src:Engine_buffer.int64s ->
    len:int ->
    dst:Engine_buffer.int64s ->
    unit

  val window_lead_f64 :
    starts:Engine_buffer.uint8s ->
    src:Engine_buffer.float64s ->
    len:int ->
    dst:Engine_buffer.float64s ->
    unit

  val window_lead_i32 :
    starts:Engine_buffer.uint8s ->
    src:Engine_buffer.int32s ->
    len:int ->
    dst:Engine_buffer.int32s ->
    unit

  val frame_blocks_fit_i32 :
    Engine_buffer.int64s -> pos:int -> stop:int -> count:int -> int

  val rle_expand_i64 :
    values:Engine_buffer.int64s ->
    lengths:Engine_buffer.int64s ->
    r:int ->
    out:Engine_buffer.int64s ->
    dst:int ->
    n:int ->
    int

  val rle_expand_i32 :
    values:Engine_buffer.int64s ->
    lengths:Engine_buffer.int64s ->
    r:int ->
    out:Engine_buffer.int32s ->
    dst:int ->
    n:int ->
    int

  val slice_i32_to_int_array :
    Engine_buffer.int32s -> pos:int -> len:int -> int array

  val slice_i64_to_int_array :
    Engine_buffer.int64s -> pos:int -> len:int -> int array

  val try_copy_int_array_to_i32 :
    int array ->
    pos:int ->
    dst:Engine_buffer.int32s ->
    dpos:int ->
    len:int ->
    int

  val copy_int_array_to_i64 :
    int array ->
    pos:int ->
    dst:Engine_buffer.int64s ->
    dpos:int ->
    len:int ->
    unit

  val hilbert_key : order:int -> int -> int -> int
  val hilbert_of_lon_lat : int -> int -> int

  val hilbert_of_lon_lat_i32_batch :
    lons:Engine_buffer.int32s ->
    lats:Engine_buffer.int32s ->
    dst:Engine_buffer.int64s ->
    len:int ->
    bool

  val hilbert_of_lon_lat_i64_batch :
    lons:Engine_buffer.int64s ->
    lats:Engine_buffer.int64s ->
    dst:Engine_buffer.int64s ->
    len:int ->
    bool

  val check_sorted_i64_small_dict :
    Engine_buffer.int64s ->
    Engine_buffer.int32s ->
    small_tail:string array ->
    tail_size:int ->
    pos:int ->
    len:int ->
    strict:bool ->
    int

  val check_sorted_i32_small_dict :
    Engine_buffer.int32s ->
    Engine_buffer.int32s ->
    small_tail:string array ->
    tail_size:int ->
    pos:int ->
    len:int ->
    strict:bool ->
    int

  val check_sorted_i64_offheap_dict :
    Engine_buffer.int64s ->
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    strict:bool ->
    base_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    base_ends:Engine_buffer.int64s ->
    base_n:int ->
    tail_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    tail_ends:Engine_buffer.int64s ->
    tail_n:int ->
    int

  val check_sorted_i32_offheap_dict :
    Engine_buffer.int32s ->
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    strict:bool ->
    base_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    base_ends:Engine_buffer.int64s ->
    base_n:int ->
    tail_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    tail_ends:Engine_buffer.int64s ->
    tail_n:int ->
    int

  val check_bounds_i32 :
    Engine_buffer.int32s -> pos:int -> len:int -> limit:int -> int

  val remap_codes_i32 :
    Engine_buffer.int32s ->
    pos:int ->
    len:int ->
    codes:int array ->
    dst:Engine_buffer.int32s ->
    dpos:int ->
    int

  val key_index_fill_i64 :
    src:Engine_buffer.int64s ->
    valid:Engine_buffer.uint8s option ->
    n:int ->
    base_row:int ->
    dst_keys:Engine_buffer.int64s ->
    dst_rows:Engine_buffer.int32s ->
    dpos:int ->
    out_stats:int array ->
    unit

  val key_index_fill_i32 :
    src:Engine_buffer.int32s ->
    valid:Engine_buffer.uint8s option ->
    n:int ->
    base_row:int ->
    dst_keys:Engine_buffer.int64s ->
    dst_rows:Engine_buffer.int32s ->
    dpos:int ->
    out_stats:int array ->
    unit

  val add_const_i64 :
    Engine_buffer.int64s -> pos:int -> len:int -> delta:int64 -> unit

  val key_index_dedup_i64 :
    keys:Engine_buffer.int64s ->
    rows:Engine_buffer.int32s ->
    len:int ->
    unique:bool ->
    int

  val key_index_build_dir :
    keys:Engine_buffer.int64s ->
    size:int ->
    min:int ->
    shift:int ->
    dir:Engine_buffer.int32s ->
    b0:int ->
    b1:int ->
    unit

  val split_chunk_order :
    order:int array ->
    base:int ->
    len:int ->
    starts:int array ->
    nchunks:int ->
    uniform_shift:int ->
    uniform:int ->
    ids:int array ->
    offs:int array ->
    bool

  val split_chunk_order_i32 :
    order:Engine_buffer.int32s ->
    base:int ->
    len:int ->
    starts:int array ->
    nchunks:int ->
    uniform_shift:int ->
    uniform:int ->
    ids:int array ->
    offs:int array ->
    bool

  val merge_semi_anti :
    lx64:Engine_buffer.int64s ->
    lx32:Engine_buffer.int32s ->
    lx_is_i64:bool ->
    sel:Engine_buffer.int32s ->
    has_sel:bool ->
    nrows:int ->
    rx64:Engine_buffer.int64s ->
    rx32:Engine_buffer.int32s ->
    rx_is_i64:bool ->
    base:int ->
    lim:int ->
    semi:bool ->
    out_sel:Engine_buffer.int32s ->
    state:int array ->
    unit

  val merge_inner_left :
    lx64:Engine_buffer.int64s ->
    lx32:Engine_buffer.int32s ->
    lx_is_i64:bool ->
    sel:Engine_buffer.int32s ->
    has_sel:bool ->
    nrows:int ->
    rx64:Engine_buffer.int64s ->
    rx32:Engine_buffer.int32s ->
    rx_is_i64:bool ->
    base:int ->
    lim:int ->
    is_left:bool ->
    lrows:int array ->
    rrows:int array ->
    state:int array ->
    int

  val blit_f32_to_bytes :
    (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    bytes ->
    off:int ->
    unit

  val blit_i32_to_bytes :
    (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    bytes ->
    off:int ->
    unit

  val blit_f64_to_bytes :
    (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    bytes ->
    off:int ->
    unit

  val checksum_v2_int64 : Engine_buffer.int64s -> pos:int -> len:int -> int

  val merge_drain1 :
    k:int ->
    batch_size:int ->
    k0_mode:int ->
    k0_i64:Engine_buffer.int64s array ->
    k0_i32:Engine_buffer.int32s array ->
    k0_is32:bool array ->
    src_pos:int array ->
    src_len:int array ->
    alive:bool array ->
    tree:int array ->
    cur_k0:int array ->
    buf_src:int array ->
    buf_row:int array ->
    state:int array ->
    unit

  val merge_drain2 :
    k:int ->
    batch_size:int ->
    k0_mode:int ->
    k1_mode:int ->
    k0_i64:Engine_buffer.int64s array ->
    k0_i32:Engine_buffer.int32s array ->
    k0_is32:bool array ->
    k1_i64:Engine_buffer.int64s array ->
    k1_i32:Engine_buffer.int32s array ->
    k1_is32:bool array ->
    src_pos:int array ->
    src_len:int array ->
    alive:bool array ->
    tree:int array ->
    cur_k0:int array ->
    cur_k1:int array ->
    buf_src:int array ->
    buf_row:int array ->
    state:int array ->
    unit

  val normalize_i64 :
    src:Engine_buffer.int64s ->
    valid:Engine_buffer.uint8s option ->
    len:int ->
    dst:Engine_buffer.int64s ->
    int

  val normalize_i32 :
    src:Engine_buffer.int32s ->
    valid:Engine_buffer.uint8s option ->
    len:int ->
    dst:Engine_buffer.int64s ->
    int

  val run_starts_i64 :
    src:Engine_buffer.int64s -> len:int -> out:int array -> int

  val run_starts_i32 :
    src:Engine_buffer.int32s -> len:int -> out:int array -> int

  val shift_offsets_i64 :
    src:Engine_buffer.int64s ->
    pos:int ->
    dst:Engine_buffer.int64s ->
    dpos:int ->
    len:int ->
    shift:int64 ->
    unit

  val widen_i32_to_i64 :
    src:Engine_buffer.int32s ->
    pos:int ->
    dst:Engine_buffer.int64s ->
    dpos:int ->
    len:int ->
    unit

  val rice32_encode_zigzag : int array -> string
  (** Zigzag + blocked Rice32 encoder bit-exact with
      [Map_format.Rice32.encode_zigzag]. *)

  val rice32_encode_zigzag_len : int array -> int -> string
  (** Like {!rice32_encode_zigzag}, encoding [values.(0 .. len - 1)]. *)

  val dict_probe_batch :
    base_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    base_ends:Engine_buffer.int64s ->
    base:int ->
    tail_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    tail_ends:Engine_buffer.int64s ->
    slots:Engine_buffer.int32s ->
    src_data:
      (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
    src_ends:Engine_buffer.int64s ->
    src_ids:Engine_buffer.int32s ->
    len:int ->
    out_codes:Engine_buffer.int32s ->
    unit
  (** Batch-probes [len] strings from [(src_data, src_ends)] at indices
      [src_ids.{0..len-1}], writing matching destination codes ([>= 0]) or
      [-(slot + 1)] on miss into [out_codes]. *)

  val dict_collect_misses :
    src_codes:Engine_buffer.int32s ->
    valid:Engine_buffer.uint8s option ->
    pos:int ->
    len:int ->
    remap:Engine_buffer.int32s ->
    out_uniq:Engine_buffer.int32s ->
    int
  (** Scans [src_codes.{pos..pos+len-1}], marking each first-seen unmapped code
      ([remap.{sc} = -1l]) as [-2l] and appending it to [out_uniq]. Returns the
      count collected. *)

  val dict_remap_codes :
    src_codes:Engine_buffer.int32s ->
    valid:Engine_buffer.uint8s option ->
    pos:int ->
    dst_codes:Engine_buffer.int32s ->
    dpos:int ->
    len:int ->
    remap:Engine_buffer.int32s ->
    int
  (** Remaps [src_codes.{pos..pos+len-1}] through [remap] into
      [dst_codes.{dpos..}], stopping at the first unmapped code and returning
      the count remapped. *)

  val csr_add_degrees :
    tails:Engine_buffer.int32s -> len:int -> deg:Engine_buffer.int32s -> unit
  (** Increments [deg.{tails.{i}}] for [i] in [0..len-1] (atomically under
      Rust). *)

  val csr_scatter_arcs :
    tails:Engine_buffer.int32s ->
    heads:Engine_buffer.int32s ->
    lengths:Engine_buffer.int32s ->
    arc_edges:Engine_buffer.int32s ->
    w_flat:Engine_buffer.int32s ->
    w_stride:int ->
    np:int ->
    len:int ->
    first_out:Engine_buffer.int64s ->
    cursor:Engine_buffer.int32s ->
    out_head:Engine_buffer.int32s ->
    out_length:Engine_buffer.int32s ->
    out_arc_edge:Engine_buffer.int32s ->
    out_metrics:Engine_buffer.int32s Chunk_ptrs.t ->
    unit
  (** Scatters [len] packed arcs into CSR output arrays using [first_out] +
      [cursor] (atomically under Rust). *)

  val csr_sort_tails :
    u_start:int ->
    u_end:int ->
    first_out:Engine_buffer.int64s ->
    arc_edge:Engine_buffer.int32s ->
    head:Engine_buffer.int32s ->
    length:Engine_buffer.int32s ->
    out_metrics:Engine_buffer.int32s Chunk_ptrs.t ->
    unit
  (** Sorts each vertex [u] in [u_start..u_end-1]'s adjacency list by unsigned
      32-bit [arc_edge] ascending. *)

  val pbf_sort_tags :
    sdata:string ->
    soffs:Engine_buffer.int32s ->
    ns:int ->
    offsets:Engine_buffer.int32s ->
    keys:Engine_buffer.int32s ->
    vals:Engine_buffer.int32s ->
    unit
  (** Sorts each entity's tag slice [(keys, vals)] in place by lexicographic
      order of the packed PBF string table [(sdata, soffs)], preserving relative
      order on equal keys. *)

  val zlib_deflate_raw : fallback:(string -> string) -> string -> string
  (** Raw DEFLATE (RFC 1951, zlib level 6) bit-for-bit identical to
      [Map_format.Zlib_deflate.raw]; delegates to [fallback] under the OCaml
      reference implementation. *)
end
