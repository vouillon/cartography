type impl = Ocaml | Rust

let impl =
  ref
    (match Sys.getenv_opt "OSMNG_KERNELS" with
    | Some "ocaml" -> Ocaml
    | _ -> Rust)

let set i = impl := i
let current () = !impl

let sum_int32 b ~pos ~len =
  match !impl with
  | Ocaml -> Reference.sum_int32 b ~pos ~len
  | Rust -> Rust.sum_int32 b ~pos ~len

let delta_decode_int64 b ~pos ~len =
  match !impl with
  | Ocaml -> Reference.delta_decode_int64 b ~pos ~len
  | Rust -> Rust.delta_decode_int64 b ~pos ~len

let radix_sort keys idx tmp_keys tmp_idx ~len ~bits =
  match !impl with
  | Ocaml -> Reference.radix_sort keys idx tmp_keys tmp_idx ~len ~bits
  | Rust -> Rust.radix_sort keys idx tmp_keys tmp_idx ~len ~bits

let min_max_int64 x ~pos ~len =
  match !impl with
  | Ocaml -> Reference.min_max_int64 x ~pos ~len
  | Rust -> Rust.min_max_int64 x ~pos ~len

let min_max_int32 x ~pos ~len =
  match !impl with
  | Ocaml -> Reference.min_max_int32 x ~pos ~len
  | Rust -> Rust.min_max_int32 x ~pos ~len

let delta_min_max_int64 x ~pos ~len =
  match !impl with
  | Ocaml -> Reference.delta_min_max_int64 x ~pos ~len
  | Rust -> Rust.delta_min_max_int64 x ~pos ~len

let delta_min_max_int32 x ~pos ~len =
  match !impl with
  | Ocaml -> Reference.delta_min_max_int32 x ~pos ~len
  | Rust -> Rust.delta_min_max_int32 x ~pos ~len

let pack_int64 x ~pos ~len ~base ~width words ~dst =
  match !impl with
  | Ocaml -> Reference.pack_int64 x ~pos ~len ~base ~width words ~dst
  | Rust -> Rust.pack_int64 x ~pos ~len ~base ~width words ~dst

let pack_int32 x ~pos ~len ~base ~width words ~dst =
  match !impl with
  | Ocaml -> Reference.pack_int32 x ~pos ~len ~base ~width words ~dst
  | Rust -> Rust.pack_int32 x ~pos ~len ~base ~width words ~dst

let pack_deltas_int64 x ~pos ~len ~base ~width words ~dst =
  match !impl with
  | Ocaml -> Reference.pack_deltas_int64 x ~pos ~len ~base ~width words ~dst
  | Rust -> Rust.pack_deltas_int64 x ~pos ~len ~base ~width words ~dst

let pack_deltas_int32 x ~pos ~len ~base ~width words ~dst =
  match !impl with
  | Ocaml -> Reference.pack_deltas_int32 x ~pos ~len ~base ~width words ~dst
  | Rust -> Rust.pack_deltas_int32 x ~pos ~len ~base ~width words ~dst

let count_runs_bounded_int64 x ~pos ~len ~limit =
  match !impl with
  | Ocaml -> Reference.count_runs_bounded_int64 x ~pos ~len ~limit
  | Rust -> Rust.count_runs_bounded_int64 x ~pos ~len ~limit

let count_runs_bounded_int32 x ~pos ~len ~limit =
  match !impl with
  | Ocaml -> Reference.count_runs_bounded_int32 x ~pos ~len ~limit
  | Rust -> Rust.count_runs_bounded_int32 x ~pos ~len ~limit

let unpack_int64 words ~pos ~width ~base out ~dst ~len =
  match !impl with
  | Ocaml -> Reference.unpack_int64 words ~pos ~width ~base out ~dst ~len
  | Rust -> Rust.unpack_int64 words ~pos ~width ~base out ~dst ~len

let unpack_int32 words ~pos ~width ~base out ~dst ~len =
  match !impl with
  | Ocaml -> Reference.unpack_int32 words ~pos ~width ~base out ~dst ~len
  | Rust -> Rust.unpack_int32 words ~pos ~width ~base out ~dst ~len

let unpack_delta_int32_checked words ~pos ~width ~base ~acc out ~dst ~len =
  match !impl with
  | Ocaml ->
      Reference.unpack_delta_int32_checked words ~pos ~width ~base ~acc out ~dst
        ~len
  | Rust ->
      Rust.unpack_delta_int32_checked words ~pos ~width ~base ~acc out ~dst ~len

let delta_decode_int32 b ~pos ~len =
  match !impl with
  | Ocaml -> Reference.delta_decode_int32 b ~pos ~len
  | Rust -> Rust.delta_decode_int32 b ~pos ~len

let lengths_to_offsets_int64 src ~pos offsets ~len ~max_elements =
  match !impl with
  | Ocaml ->
      Reference.lengths_to_offsets_int64 src ~pos offsets ~len ~max_elements
  | Rust -> Rust.lengths_to_offsets_int64 src ~pos offsets ~len ~max_elements

let try_narrow_i64_to_i32 src ~pos dst ~dst:dpos ~len =
  match !impl with
  | Ocaml -> Reference.try_narrow_i64_to_i32 src ~pos dst ~dst:dpos ~len
  | Rust -> Rust.try_narrow_i64_to_i32 src ~pos dst ~dst:dpos ~len

let pack_bits bytes ~pos ~len words ~dst =
  match !impl with
  | Ocaml -> Reference.pack_bits bytes ~pos ~len words ~dst
  | Rust -> Rust.pack_bits bytes ~pos ~len words ~dst

let unpack_bits words ~pos bytes ~dst ~len =
  match !impl with
  | Ocaml -> Reference.unpack_bits words ~pos bytes ~dst ~len
  | Rust -> Rust.unpack_bits words ~pos bytes ~dst ~len

let count_zero_bytes bytes ~pos ~len =
  match !impl with
  | Ocaml -> Reference.count_zero_bytes bytes ~pos ~len
  | Rust -> Rust.count_zero_bytes bytes ~pos ~len

let checksum_int64 words ~pos ~len =
  match !impl with
  | Ocaml -> Reference.checksum_int64 words ~pos ~len
  | Rust -> Rust.checksum_int64 words ~pos ~len

let key_index_probe ~keys ~rows ~dir ~min ~max ~shift ~size ~probes ~pos ~len
    ~out ~dst =
  match !impl with
  | Ocaml ->
      Reference.key_index_probe ~keys ~rows ~dir ~min ~max ~shift ~size ~probes
        ~pos ~len ~out ~dst
  | Rust ->
      Rust.key_index_probe ~keys ~rows ~dir ~min ~max ~shift ~size ~probes ~pos
        ~len ~out ~dst

let dict_build_index ~data ~ends ~n ~slots =
  match !impl with
  | Ocaml -> Reference.dict_build_index ~data ~ends ~n ~slots
  | Rust -> Rust.dict_build_index ~data ~ends ~n ~slots

let check_sorted_int64 x ~pos ~len ~strict =
  match !impl with
  | Ocaml -> Reference.check_sorted_int64 x ~pos ~len ~strict
  | Rust -> Rust.check_sorted_int64 x ~pos ~len ~strict

let check_sorted_int32 x ~pos ~len ~strict =
  match !impl with
  | Ocaml -> Reference.check_sorted_int32 x ~pos ~len ~strict
  | Rust -> Rust.check_sorted_int32 x ~pos ~len ~strict

let check_sorted_int64_int64 x0 x1 ~pos ~len ~strict =
  match !impl with
  | Ocaml -> Reference.check_sorted_int64_int64 x0 x1 ~pos ~len ~strict
  | Rust -> Rust.check_sorted_int64_int64 x0 x1 ~pos ~len ~strict

let check_sorted_int64_int32 x0 x1 ~pos ~len ~strict =
  match !impl with
  | Ocaml -> Reference.check_sorted_int64_int32 x0 x1 ~pos ~len ~strict
  | Rust -> Rust.check_sorted_int64_int32 x0 x1 ~pos ~len ~strict

let check_sorted_int32_int32 x0 x1 ~pos ~len ~strict =
  match !impl with
  | Ocaml -> Reference.check_sorted_int32_int32 x0 x1 ~pos ~len ~strict
  | Rust -> Rust.check_sorted_int32_int32 x0 x1 ~pos ~len ~strict

let pbf_packed_count s ~pos ~len =
  match !impl with
  | Ocaml -> Reference.pbf_packed_count s ~pos ~len
  | Rust -> Rust.pbf_packed_count s ~pos ~len

let pbf_delta_zigzag s ~pos ~len dst ~dst_pos =
  match !impl with
  | Ocaml -> Reference.pbf_delta_zigzag s ~pos ~len dst ~dst_pos
  | Rust -> Rust.pbf_delta_zigzag s ~pos ~len dst ~dst_pos

let pbf_delta_coords s ~pos ~len dst ~dst_pos ~offset ~granularity =
  match !impl with
  | Ocaml ->
      Reference.pbf_delta_coords s ~pos ~len dst ~dst_pos ~offset ~granularity
  | Rust -> Rust.pbf_delta_coords s ~pos ~len dst ~dst_pos ~offset ~granularity

let pbf_string_ids s ~pos ~len dst ~dst_pos ~strings =
  match !impl with
  | Ocaml -> Reference.pbf_string_ids s ~pos ~len dst ~dst_pos ~strings
  | Rust -> Rust.pbf_string_ids s ~pos ~len dst ~dst_pos ~strings

let pbf_dense_tags s ~pos ~len ~nodes ~offsets ~offsets_pos ~keys ~values
    ~tags_pos ~strings =
  match !impl with
  | Ocaml ->
      Reference.pbf_dense_tags s ~pos ~len ~nodes ~offsets ~offsets_pos ~keys
        ~values ~tags_pos ~strings
  | Rust ->
      Rust.pbf_dense_tags s ~pos ~len ~nodes ~offsets ~offsets_pos ~keys ~values
        ~tags_pos ~strings

let pbf_scan_way_group s ~pos ~len ~way_buf ~way_off ~stats =
  match !impl with
  | Ocaml -> Reference.pbf_scan_way_group s ~pos ~len ~way_buf ~way_off ~stats
  | Rust -> Rust.pbf_scan_way_group s ~pos ~len ~way_buf ~way_off ~stats

let pbf_fill_ways s ~way_buf ~n_ways ~nstrings ~ids ~ref_offsets ~refs
    ~tag_offsets ~tag_keys ~tag_vals ~totals =
  match !impl with
  | Ocaml ->
      Reference.pbf_fill_ways s ~way_buf ~n_ways ~nstrings ~ids ~ref_offsets
        ~refs ~tag_offsets ~tag_keys ~tag_vals ~totals
  | Rust ->
      Rust.pbf_fill_ways s ~way_buf ~n_ways ~nstrings ~ids ~ref_offsets ~refs
        ~tag_offsets ~tag_keys ~tag_vals ~totals

let runs_of_int64 x ~pos ~len ~values ~lengths ~r =
  match !impl with
  | Ocaml -> Reference.runs_of_int64 x ~pos ~len ~values ~lengths ~r
  | Rust -> Rust.runs_of_int64 x ~pos ~len ~values ~lengths ~r

let runs_of_int32 x ~pos ~len ~values ~lengths ~r =
  match !impl with
  | Ocaml -> Reference.runs_of_int32 x ~pos ~len ~values ~lengths ~r
  | Rust -> Rust.runs_of_int32 x ~pos ~len ~values ~lengths ~r

let gather_i64 ~src ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml -> Reference.gather_i64 ~src ~rows ~dst ~dpos ~len ~missing
  | Rust -> Rust.gather_i64 ~src ~rows ~dst ~dpos ~len ~missing

let gather_f64 ~src ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml -> Reference.gather_f64 ~src ~rows ~dst ~dpos ~len ~missing
  | Rust -> Rust.gather_f64 ~src ~rows ~dst ~dpos ~len ~missing

let gather_i32 ~src ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml -> Reference.gather_i32 ~src ~rows ~dst ~dpos ~len ~missing
  | Rust -> Rust.gather_i32 ~src ~rows ~dst ~dpos ~len ~missing

let gather_i32_to_i64 ~src ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml -> Reference.gather_i32_to_i64 ~src ~rows ~dst ~dpos ~len ~missing
  | Rust -> Rust.gather_i32_to_i64 ~src ~rows ~dst ~dpos ~len ~missing

let gather_bool ~src ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml -> Reference.gather_bool ~src ~rows ~dst ~dpos ~len ~missing
  | Rust -> Rust.gather_bool ~src ~rows ~dst ~dpos ~len ~missing

let gather_validity ~src ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml -> Reference.gather_validity ~src ~rows ~dst ~dpos ~len ~missing
  | Rust -> Rust.gather_validity ~src ~rows ~dst ~dpos ~len ~missing

let validity_from_rows ~rows ~dst ~dpos ~len =
  match !impl with
  | Ocaml -> Reference.validity_from_rows ~rows ~dst ~dpos ~len
  | Rust -> Rust.validity_from_rows ~rows ~dst ~dpos ~len

let gather_list_offsets ~src_offs ~rows ~dst_offs ~dpos ~len ~missing =
  match !impl with
  | Ocaml ->
      Reference.gather_list_offsets ~src_offs ~rows ~dst_offs ~dpos ~len
        ~missing
  | Rust ->
      Rust.gather_list_offsets ~src_offs ~rows ~dst_offs ~dpos ~len ~missing

let gather_list_i64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml ->
      Reference.gather_list_i64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len
        ~missing
  | Rust ->
      Rust.gather_list_i64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing

let gather_list_f64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml ->
      Reference.gather_list_f64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len
        ~missing
  | Rust ->
      Rust.gather_list_f64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing

let gather_list_i32 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml ->
      Reference.gather_list_i32 ~src_offs ~src_vals ~rows ~dst ~dpos ~len
        ~missing
  | Rust ->
      Rust.gather_list_i32 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing

let gather_list_i32_to_i64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml ->
      Reference.gather_list_i32_to_i64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len
        ~missing
  | Rust ->
      Rust.gather_list_i32_to_i64 ~src_offs ~src_vals ~rows ~dst ~dpos ~len
        ~missing

let gather_list_bool ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing =
  match !impl with
  | Ocaml ->
      Reference.gather_list_bool ~src_offs ~src_vals ~rows ~dst ~dpos ~len
        ~missing
  | Rust ->
      Rust.gather_list_bool ~src_offs ~src_vals ~rows ~dst ~dpos ~len ~missing

let gather_chunks_i64 ~chunks ~ids ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml -> Reference.gather_chunks_i64 ~chunks ~ids ~offsets ~dst ~len ~nulls
  | Rust -> Rust.gather_chunks_i64 ~chunks ~ids ~offsets ~dst ~len ~nulls

let gather_chunks_f64 ~chunks ~ids ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml -> Reference.gather_chunks_f64 ~chunks ~ids ~offsets ~dst ~len ~nulls
  | Rust -> Rust.gather_chunks_f64 ~chunks ~ids ~offsets ~dst ~len ~nulls

let gather_chunks_i32 ~chunks ~ids ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml -> Reference.gather_chunks_i32 ~chunks ~ids ~offsets ~dst ~len ~nulls
  | Rust -> Rust.gather_chunks_i32 ~chunks ~ids ~offsets ~dst ~len ~nulls

let gather_chunks_bool ~chunks ~ids ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml -> Reference.gather_chunks_bool ~chunks ~ids ~offsets ~dst ~len ~nulls
  | Rust -> Rust.gather_chunks_bool ~chunks ~ids ~offsets ~dst ~len ~nulls

let gather_chunks_int_mixed ~chunks ~ids ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml ->
      Reference.gather_chunks_int_mixed ~chunks ~ids ~offsets ~dst ~len ~nulls
  | Rust -> Rust.gather_chunks_int_mixed ~chunks ~ids ~offsets ~dst ~len ~nulls

let gather_chunks_validity ~chunks ~ids ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml ->
      Reference.gather_chunks_validity ~chunks ~ids ~offsets ~dst ~len ~nulls
  | Rust -> Rust.gather_chunks_validity ~chunks ~ids ~offsets ~dst ~len ~nulls

let build_list_offsets_chunks ~chunk_offs ~validities ~no_validity ~ids ~offsets
    ~dst_offs ~len ~nulls =
  match !impl with
  | Ocaml ->
      Reference.build_list_offsets_chunks ~chunk_offs ~validities ~no_validity
        ~ids ~offsets ~dst_offs ~len ~nulls
  | Rust ->
      Rust.build_list_offsets_chunks ~chunk_offs ~validities ~no_validity ~ids
        ~offsets ~dst_offs ~len ~nulls

let gather_list_chunks_i32 ~chunk_offs ~chunk_vals ~validities ~no_validity ~ids
    ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml ->
      Reference.gather_list_chunks_i32 ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls
  | Rust ->
      Rust.gather_list_chunks_i32 ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls

let gather_list_chunks_i64 ~chunk_offs ~chunk_vals ~validities ~no_validity ~ids
    ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml ->
      Reference.gather_list_chunks_i64 ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls
  | Rust ->
      Rust.gather_list_chunks_i64 ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls

let gather_list_chunks_f64 ~chunk_offs ~chunk_vals ~validities ~no_validity ~ids
    ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml ->
      Reference.gather_list_chunks_f64 ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls
  | Rust ->
      Rust.gather_list_chunks_f64 ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls

let gather_list_chunks_int_mixed ~chunk_offs ~chunk_vals ~validities
    ~no_validity ~ids ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml ->
      Reference.gather_list_chunks_int_mixed ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls
  | Rust ->
      Rust.gather_list_chunks_int_mixed ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls

let gather_list_chunks_bool ~chunk_offs ~chunk_vals ~validities ~no_validity
    ~ids ~offsets ~dst ~len ~nulls =
  match !impl with
  | Ocaml ->
      Reference.gather_list_chunks_bool ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls
  | Rust ->
      Rust.gather_list_chunks_bool ~chunk_offs ~chunk_vals ~validities
        ~no_validity ~ids ~offsets ~dst ~len ~nulls

let page_plan_int64 x ~pos ~len ~runs_allowed ~frame_bases ~frame_widths
    ~delta_bases ~delta_widths ~stats =
  match !impl with
  | Ocaml ->
      Reference.page_plan_int64 x ~pos ~len ~runs_allowed ~frame_bases
        ~frame_widths ~delta_bases ~delta_widths ~stats
  | Rust ->
      Rust.page_plan_int64 x ~pos ~len ~runs_allowed ~frame_bases ~frame_widths
        ~delta_bases ~delta_widths ~stats

let page_plan_int32 x ~pos ~len ~runs_allowed ~frame_bases ~frame_widths
    ~delta_bases ~delta_widths ~stats =
  match !impl with
  | Ocaml ->
      Reference.page_plan_int32 x ~pos ~len ~runs_allowed ~frame_bases
        ~frame_widths ~delta_bases ~delta_widths ~stats
  | Rust ->
      Rust.page_plan_int32 x ~pos ~len ~runs_allowed ~frame_bases ~frame_widths
        ~delta_bases ~delta_widths ~stats

let pack_frame_plan_int64 x ~pos ~len ~bases ~widths ~words ~dst ~cost =
  match !impl with
  | Ocaml ->
      Reference.pack_frame_plan_int64 x ~pos ~len ~bases ~widths ~words ~dst
        ~cost
  | Rust ->
      Rust.pack_frame_plan_int64 x ~pos ~len ~bases ~widths ~words ~dst ~cost

let pack_delta_plan_int64 x ~pos ~len ~bases ~widths ~words ~dst ~cost =
  match !impl with
  | Ocaml ->
      Reference.pack_delta_plan_int64 x ~pos ~len ~bases ~widths ~words ~dst
        ~cost
  | Rust ->
      Rust.pack_delta_plan_int64 x ~pos ~len ~bases ~widths ~words ~dst ~cost

let pack_frame_plan_int32 x ~pos ~len ~bases ~widths ~words ~dst ~cost =
  match !impl with
  | Ocaml ->
      Reference.pack_frame_plan_int32 x ~pos ~len ~bases ~widths ~words ~dst
        ~cost
  | Rust ->
      Rust.pack_frame_plan_int32 x ~pos ~len ~bases ~widths ~words ~dst ~cost

let pack_delta_plan_int32 x ~pos ~len ~bases ~widths ~words ~dst ~cost =
  match !impl with
  | Ocaml ->
      Reference.pack_delta_plan_int32 x ~pos ~len ~bases ~widths ~words ~dst
        ~cost
  | Rust ->
      Rust.pack_delta_plan_int32 x ~pos ~len ~bases ~widths ~words ~dst ~cost

let decode_blocks_int64 words ~pos ~stop ~out ~dst ~count =
  match !impl with
  | Ocaml -> Reference.decode_blocks_int64 words ~pos ~stop ~out ~dst ~count
  | Rust -> Rust.decode_blocks_int64 words ~pos ~stop ~out ~dst ~count

let decode_blocks_int32 words ~pos ~stop ~out ~dst ~count =
  match !impl with
  | Ocaml -> Reference.decode_blocks_int32 words ~pos ~stop ~out ~dst ~count
  | Rust -> Rust.decode_blocks_int32 words ~pos ~stop ~out ~dst ~count

let decode_delta_blocks_int32_checked words ~pos ~stop ~acc ~out ~dst ~count =
  match !impl with
  | Ocaml ->
      Reference.decode_delta_blocks_int32_checked words ~pos ~stop ~acc ~out
        ~dst ~count
  | Rust ->
      Rust.decode_delta_blocks_int32_checked words ~pos ~stop ~acc ~out ~dst
        ~count

let dict_probe_string ~base_data ~base_ends ~base ~tail_data ~tail_ends ~slots s
    =
  match !impl with
  | Ocaml ->
      Reference.dict_probe_string ~base_data ~base_ends ~base ~tail_data
        ~tail_ends ~slots s
  | Rust ->
      Rust.dict_probe_string ~base_data ~base_ends ~base ~tail_data ~tail_ends
        ~slots s

let dict_probe_chars ~base_data ~base_ends ~base ~tail_data ~tail_ends ~slots
    src ~pos ~len =
  match !impl with
  | Ocaml ->
      Reference.dict_probe_chars ~base_data ~base_ends ~base ~tail_data
        ~tail_ends ~slots src ~pos ~len
  | Rust ->
      Rust.dict_probe_chars ~base_data ~base_ends ~base ~tail_data ~tail_ends
        ~slots src ~pos ~len

let blit_string_to_chars s dst ~dpos =
  match !impl with
  | Ocaml -> Reference.blit_string_to_chars s dst ~dpos
  | Rust -> Rust.blit_string_to_chars s dst ~dpos

let compare_chars b1 o1 n1 b2 o2 n2 =
  match !impl with
  | Ocaml -> Reference.compare_chars b1 o1 n1 b2 o2 n2
  | Rust -> Rust.compare_chars b1 o1 n1 b2 o2 n2

let expand_owners ~ids ~offsets ~n ~owner =
  match !impl with
  | Ocaml -> Reference.expand_owners ~ids ~offsets ~n ~owner
  | Rust -> Rust.expand_owners ~ids ~offsets ~n ~owner

let expand_owners_seq ~ids ~offsets ~n ~owner ~seq =
  match !impl with
  | Ocaml -> Reference.expand_owners_seq ~ids ~offsets ~n ~owner ~seq
  | Rust -> Rust.expand_owners_seq ~ids ~offsets ~n ~owner ~seq

let bool_logic ~is_and ~px ~vx ~py ~vy ~out ~valid_out ~len =
  match !impl with
  | Ocaml -> Reference.bool_logic ~is_and ~px ~vx ~py ~vy ~out ~valid_out ~len
  | Rust -> Rust.bool_logic ~is_and ~px ~vx ~py ~vy ~out ~valid_out ~len

let eq_i32_const src ~len ~k ~equal ~out =
  match !impl with
  | Ocaml -> Reference.eq_i32_const src ~len ~k ~equal ~out
  | Rust -> Rust.eq_i32_const src ~len ~k ~equal ~out

let filter_indices ~cond ~valid ~sel ~len ~out_sel =
  match !impl with
  | Ocaml -> Reference.filter_indices ~cond ~valid ~sel ~len ~out_sel
  | Rust -> Rust.filter_indices ~cond ~valid ~sel ~len ~out_sel

let partition_keys_i64 ~keys ~valid ~len ~lower ~parts ~part_ids ~counts =
  match !impl with
  | Ocaml ->
      Reference.partition_keys_i64 ~keys ~valid ~len ~lower ~parts ~part_ids
        ~counts
  | Rust ->
      Rust.partition_keys_i64 ~keys ~valid ~len ~lower ~parts ~part_ids ~counts

let partition_keys_i32 ~keys ~valid ~len ~lower ~parts ~part_ids ~counts =
  match !impl with
  | Ocaml ->
      Reference.partition_keys_i32 ~keys ~valid ~len ~lower ~parts ~part_ids
        ~counts
  | Rust ->
      Rust.partition_keys_i32 ~keys ~valid ~len ~lower ~parts ~part_ids ~counts

let window_index ~starts ~len ~init ~out =
  match !impl with
  | Ocaml -> Reference.window_index ~starts ~len ~init ~out
  | Rust -> Rust.window_index ~starts ~len ~init ~out

let window_running_count ~starts ~cond ~valid ~len ~init ~exclusive ~out =
  match !impl with
  | Ocaml ->
      Reference.window_running_count ~starts ~cond ~valid ~len ~init ~exclusive
        ~out
  | Rust ->
      Rust.window_running_count ~starts ~cond ~valid ~len ~init ~exclusive ~out

let window_has_peers ~starts ~len ~last_ends ~out =
  match !impl with
  | Ocaml -> Reference.window_has_peers ~starts ~len ~last_ends ~out
  | Rust -> Rust.window_has_peers ~starts ~len ~last_ends ~out

let window_lag_validity ~starts ~a_val ~len ~out =
  match !impl with
  | Ocaml -> Reference.window_lag_validity ~starts ~a_val ~len ~out
  | Rust -> Rust.window_lag_validity ~starts ~a_val ~len ~out

let window_lead_validity ~starts ~a_val ~len ~out =
  match !impl with
  | Ocaml -> Reference.window_lead_validity ~starts ~a_val ~len ~out
  | Rust -> Rust.window_lead_validity ~starts ~a_val ~len ~out

let window_lag_i64 ~starts ~src ~len ~dst =
  match !impl with
  | Ocaml -> Reference.window_lag_i64 ~starts ~src ~len ~dst
  | Rust -> Rust.window_lag_i64 ~starts ~src ~len ~dst

let window_lag_f64 ~starts ~src ~len ~dst =
  match !impl with
  | Ocaml -> Reference.window_lag_f64 ~starts ~src ~len ~dst
  | Rust -> Rust.window_lag_f64 ~starts ~src ~len ~dst

let window_lag_i32 ~starts ~src ~len ~dst =
  match !impl with
  | Ocaml -> Reference.window_lag_i32 ~starts ~src ~len ~dst
  | Rust -> Rust.window_lag_i32 ~starts ~src ~len ~dst

let window_lead_i64 ~starts ~src ~len ~dst =
  match !impl with
  | Ocaml -> Reference.window_lead_i64 ~starts ~src ~len ~dst
  | Rust -> Rust.window_lead_i64 ~starts ~src ~len ~dst

let window_lead_f64 ~starts ~src ~len ~dst =
  match !impl with
  | Ocaml -> Reference.window_lead_f64 ~starts ~src ~len ~dst
  | Rust -> Rust.window_lead_f64 ~starts ~src ~len ~dst

let window_lead_i32 ~starts ~src ~len ~dst =
  match !impl with
  | Ocaml -> Reference.window_lead_i32 ~starts ~src ~len ~dst
  | Rust -> Rust.window_lead_i32 ~starts ~src ~len ~dst

let frame_blocks_fit_i32 words ~pos ~stop ~count =
  match !impl with
  | Ocaml -> Reference.frame_blocks_fit_i32 words ~pos ~stop ~count
  | Rust -> Rust.frame_blocks_fit_i32 words ~pos ~stop ~count

let rle_expand_i64 ~values ~lengths ~r ~out ~dst ~n =
  match !impl with
  | Ocaml -> Reference.rle_expand_i64 ~values ~lengths ~r ~out ~dst ~n
  | Rust -> Rust.rle_expand_i64 ~values ~lengths ~r ~out ~dst ~n

let rle_expand_i32 ~values ~lengths ~r ~out ~dst ~n =
  match !impl with
  | Ocaml -> Reference.rle_expand_i32 ~values ~lengths ~r ~out ~dst ~n
  | Rust -> Rust.rle_expand_i32 ~values ~lengths ~r ~out ~dst ~n

let slice_i32_to_int_array src ~pos ~len =
  match !impl with
  | Ocaml -> Reference.slice_i32_to_int_array src ~pos ~len
  | Rust -> Rust.slice_i32_to_int_array src ~pos ~len

let slice_i64_to_int_array src ~pos ~len =
  match !impl with
  | Ocaml -> Reference.slice_i64_to_int_array src ~pos ~len
  | Rust -> Rust.slice_i64_to_int_array src ~pos ~len

let try_copy_int_array_to_i32 arr ~pos ~dst ~dpos ~len =
  match !impl with
  | Ocaml -> Reference.try_copy_int_array_to_i32 arr ~pos ~dst ~dpos ~len
  | Rust -> Rust.try_copy_int_array_to_i32 arr ~pos ~dst ~dpos ~len

let copy_int_array_to_i64 arr ~pos ~dst ~dpos ~len =
  match !impl with
  | Ocaml -> Reference.copy_int_array_to_i64 arr ~pos ~dst ~dpos ~len
  | Rust -> Rust.copy_int_array_to_i64 arr ~pos ~dst ~dpos ~len

let hilbert_key ~order x y =
  match !impl with
  | Ocaml -> Reference.hilbert_key ~order x y
  | Rust -> Rust.hilbert_key ~order x y

let hilbert_of_lon_lat lon lat =
  match !impl with
  | Ocaml -> Reference.hilbert_of_lon_lat lon lat
  | Rust -> Rust.hilbert_of_lon_lat lon lat

let hilbert_of_lon_lat_i32_batch ~lons ~lats ~dst ~len =
  match !impl with
  | Ocaml -> Reference.hilbert_of_lon_lat_i32_batch ~lons ~lats ~dst ~len
  | Rust -> Rust.hilbert_of_lon_lat_i32_batch ~lons ~lats ~dst ~len

let hilbert_of_lon_lat_i64_batch ~lons ~lats ~dst ~len =
  match !impl with
  | Ocaml -> Reference.hilbert_of_lon_lat_i64_batch ~lons ~lats ~dst ~len
  | Rust -> Rust.hilbert_of_lon_lat_i64_batch ~lons ~lats ~dst ~len

let check_sorted_i64_small_dict x0 codes ~small_tail ~tail_size ~pos ~len
    ~strict =
  match !impl with
  | Ocaml ->
      Reference.check_sorted_i64_small_dict x0 codes ~small_tail ~tail_size ~pos
        ~len ~strict
  | Rust ->
      Rust.check_sorted_i64_small_dict x0 codes ~small_tail ~tail_size ~pos ~len
        ~strict

let check_sorted_i32_small_dict x0 codes ~small_tail ~tail_size ~pos ~len
    ~strict =
  match !impl with
  | Ocaml ->
      Reference.check_sorted_i32_small_dict x0 codes ~small_tail ~tail_size ~pos
        ~len ~strict
  | Rust ->
      Rust.check_sorted_i32_small_dict x0 codes ~small_tail ~tail_size ~pos ~len
        ~strict

let check_sorted_i64_offheap_dict x0 codes ~pos ~len ~strict ~base_data
    ~base_ends ~base_n ~tail_data ~tail_ends ~tail_n =
  match !impl with
  | Ocaml ->
      Reference.check_sorted_i64_offheap_dict x0 codes ~pos ~len ~strict
        ~base_data ~base_ends ~base_n ~tail_data ~tail_ends ~tail_n
  | Rust ->
      Rust.check_sorted_i64_offheap_dict x0 codes ~pos ~len ~strict ~base_data
        ~base_ends ~base_n ~tail_data ~tail_ends ~tail_n

let check_sorted_i32_offheap_dict x0 codes ~pos ~len ~strict ~base_data
    ~base_ends ~base_n ~tail_data ~tail_ends ~tail_n =
  match !impl with
  | Ocaml ->
      Reference.check_sorted_i32_offheap_dict x0 codes ~pos ~len ~strict
        ~base_data ~base_ends ~base_n ~tail_data ~tail_ends ~tail_n
  | Rust ->
      Rust.check_sorted_i32_offheap_dict x0 codes ~pos ~len ~strict ~base_data
        ~base_ends ~base_n ~tail_data ~tail_ends ~tail_n

let check_bounds_i32 src ~pos ~len ~limit =
  match !impl with
  | Ocaml -> Reference.check_bounds_i32 src ~pos ~len ~limit
  | Rust -> Rust.check_bounds_i32 src ~pos ~len ~limit

let remap_codes_i32 src ~pos ~len ~codes ~dst ~dpos =
  match !impl with
  | Ocaml -> Reference.remap_codes_i32 src ~pos ~len ~codes ~dst ~dpos
  | Rust -> Rust.remap_codes_i32 src ~pos ~len ~codes ~dst ~dpos

let key_index_fill_i64 ~src ~valid ~n ~base_row ~dst_keys ~dst_rows ~dpos
    ~out_stats =
  match !impl with
  | Ocaml ->
      Reference.key_index_fill_i64 ~src ~valid ~n ~base_row ~dst_keys ~dst_rows
        ~dpos ~out_stats
  | Rust ->
      Rust.key_index_fill_i64 ~src ~valid ~n ~base_row ~dst_keys ~dst_rows ~dpos
        ~out_stats

let key_index_fill_i32 ~src ~valid ~n ~base_row ~dst_keys ~dst_rows ~dpos
    ~out_stats =
  match !impl with
  | Ocaml ->
      Reference.key_index_fill_i32 ~src ~valid ~n ~base_row ~dst_keys ~dst_rows
        ~dpos ~out_stats
  | Rust ->
      Rust.key_index_fill_i32 ~src ~valid ~n ~base_row ~dst_keys ~dst_rows ~dpos
        ~out_stats

let add_const_i64 buf ~pos ~len ~delta =
  match !impl with
  | Ocaml -> Reference.add_const_i64 buf ~pos ~len ~delta
  | Rust -> Rust.add_const_i64 buf ~pos ~len ~delta

let key_index_dedup_i64 ~keys ~rows ~len ~unique =
  match !impl with
  | Ocaml -> Reference.key_index_dedup_i64 ~keys ~rows ~len ~unique
  | Rust -> Rust.key_index_dedup_i64 ~keys ~rows ~len ~unique

let key_index_build_dir ~keys ~size ~min ~shift ~dir ~b0 ~b1 =
  match !impl with
  | Ocaml -> Reference.key_index_build_dir ~keys ~size ~min ~shift ~dir ~b0 ~b1
  | Rust -> Rust.key_index_build_dir ~keys ~size ~min ~shift ~dir ~b0 ~b1

let split_chunk_order ~order ~base ~len ~starts ~nchunks ~uniform_shift ~uniform
    ~ids ~offs =
  match !impl with
  | Ocaml ->
      Reference.split_chunk_order ~order ~base ~len ~starts ~nchunks
        ~uniform_shift ~uniform ~ids ~offs
  | Rust ->
      Rust.split_chunk_order ~order ~base ~len ~starts ~nchunks ~uniform_shift
        ~uniform ~ids ~offs

let split_chunk_order_i32 ~order ~base ~len ~starts ~nchunks ~uniform_shift
    ~uniform ~ids ~offs =
  match !impl with
  | Ocaml ->
      Reference.split_chunk_order_i32 ~order ~base ~len ~starts ~nchunks
        ~uniform_shift ~uniform ~ids ~offs
  | Rust ->
      Rust.split_chunk_order_i32 ~order ~base ~len ~starts ~nchunks
        ~uniform_shift ~uniform ~ids ~offs

let merge_semi_anti ~lx64 ~lx32 ~lx_is_i64 ~sel ~has_sel ~nrows ~rx64 ~rx32
    ~rx_is_i64 ~base ~lim ~semi ~out_sel ~state =
  match !impl with
  | Ocaml ->
      Reference.merge_semi_anti ~lx64 ~lx32 ~lx_is_i64 ~sel ~has_sel ~nrows
        ~rx64 ~rx32 ~rx_is_i64 ~base ~lim ~semi ~out_sel ~state
  | Rust ->
      Rust.merge_semi_anti ~lx64 ~lx32 ~lx_is_i64 ~sel ~has_sel ~nrows ~rx64
        ~rx32 ~rx_is_i64 ~base ~lim ~semi ~out_sel ~state

let merge_inner_left ~lx64 ~lx32 ~lx_is_i64 ~sel ~has_sel ~nrows ~rx64 ~rx32
    ~rx_is_i64 ~base ~lim ~is_left ~lrows ~rrows ~state =
  match !impl with
  | Ocaml ->
      Reference.merge_inner_left ~lx64 ~lx32 ~lx_is_i64 ~sel ~has_sel ~nrows
        ~rx64 ~rx32 ~rx_is_i64 ~base ~lim ~is_left ~lrows ~rrows ~state
  | Rust ->
      Rust.merge_inner_left ~lx64 ~lx32 ~lx_is_i64 ~sel ~has_sel ~nrows ~rx64
        ~rx32 ~rx_is_i64 ~base ~lim ~is_left ~lrows ~rrows ~state

let blit_f32_to_bytes src dst ~off =
  match !impl with
  | Ocaml -> Reference.blit_f32_to_bytes src dst ~off
  | Rust -> Rust.blit_f32_to_bytes src dst ~off

let blit_i32_to_bytes src dst ~off =
  match !impl with
  | Ocaml -> Reference.blit_i32_to_bytes src dst ~off
  | Rust -> Rust.blit_i32_to_bytes src dst ~off

let blit_f64_to_bytes src dst ~off =
  match !impl with
  | Ocaml -> Reference.blit_f64_to_bytes src dst ~off
  | Rust -> Rust.blit_f64_to_bytes src dst ~off

let checksum_v2_int64 words ~pos ~len =
  match !impl with
  | Ocaml -> Reference.checksum_v2_int64 words ~pos ~len
  | Rust -> Rust.checksum_v2_int64 words ~pos ~len

let merge_drain1 ~k ~batch_size ~k0_mode ~k0_i64 ~k0_i32 ~k0_is32 ~src_pos
    ~src_len ~alive ~tree ~cur_k0 ~buf_src ~buf_row ~state =
  match !impl with
  | Ocaml ->
      Reference.merge_drain1 ~k ~batch_size ~k0_mode ~k0_i64 ~k0_i32 ~k0_is32
        ~src_pos ~src_len ~alive ~tree ~cur_k0 ~buf_src ~buf_row ~state
  | Rust ->
      Rust.merge_drain1 ~k ~batch_size ~k0_mode ~k0_i64 ~k0_i32 ~k0_is32
        ~src_pos ~src_len ~alive ~tree ~cur_k0 ~buf_src ~buf_row ~state

let merge_drain2 ~k ~batch_size ~k0_mode ~k1_mode ~k0_i64 ~k0_i32 ~k0_is32
    ~k1_i64 ~k1_i32 ~k1_is32 ~src_pos ~src_len ~alive ~tree ~cur_k0 ~cur_k1
    ~buf_src ~buf_row ~state =
  match !impl with
  | Ocaml ->
      Reference.merge_drain2 ~k ~batch_size ~k0_mode ~k1_mode ~k0_i64 ~k0_i32
        ~k0_is32 ~k1_i64 ~k1_i32 ~k1_is32 ~src_pos ~src_len ~alive ~tree ~cur_k0
        ~cur_k1 ~buf_src ~buf_row ~state
  | Rust ->
      Rust.merge_drain2 ~k ~batch_size ~k0_mode ~k1_mode ~k0_i64 ~k0_i32
        ~k0_is32 ~k1_i64 ~k1_i32 ~k1_is32 ~src_pos ~src_len ~alive ~tree ~cur_k0
        ~cur_k1 ~buf_src ~buf_row ~state

let normalize_i64 ~src ~valid ~len ~dst =
  match !impl with
  | Ocaml -> Reference.normalize_i64 ~src ~valid ~len ~dst
  | Rust -> Rust.normalize_i64 ~src ~valid ~len ~dst

let normalize_i32 ~src ~valid ~len ~dst =
  match !impl with
  | Ocaml -> Reference.normalize_i32 ~src ~valid ~len ~dst
  | Rust -> Rust.normalize_i32 ~src ~valid ~len ~dst

let run_starts_i64 ~src ~len ~out =
  match !impl with
  | Ocaml -> Reference.run_starts_i64 ~src ~len ~out
  | Rust -> Rust.run_starts_i64 ~src ~len ~out

let run_starts_i32 ~src ~len ~out =
  match !impl with
  | Ocaml -> Reference.run_starts_i32 ~src ~len ~out
  | Rust -> Rust.run_starts_i32 ~src ~len ~out

let shift_offsets_i64 ~src ~pos ~dst ~dpos ~len ~shift =
  match !impl with
  | Ocaml -> Reference.shift_offsets_i64 ~src ~pos ~dst ~dpos ~len ~shift
  | Rust -> Rust.shift_offsets_i64 ~src ~pos ~dst ~dpos ~len ~shift

let widen_i32_to_i64 ~src ~pos ~dst ~dpos ~len =
  match !impl with
  | Ocaml -> Reference.widen_i32_to_i64 ~src ~pos ~dst ~dpos ~len
  | Rust -> Rust.widen_i32_to_i64 ~src ~pos ~dst ~dpos ~len

let rice32_encode_zigzag values =
  match !impl with
  | Ocaml -> Reference.rice32_encode_zigzag values
  | Rust -> Rust.rice32_encode_zigzag values

let rice32_encode_zigzag_len values len =
  match !impl with
  | Ocaml -> Reference.rice32_encode_zigzag_len values len
  | Rust -> Rust.rice32_encode_zigzag_len values len

let dict_probe_batch ~base_data ~base_ends ~base ~tail_data ~tail_ends ~slots
    ~src_data ~src_ends ~src_ids ~len ~out_codes =
  match !impl with
  | Ocaml ->
      Reference.dict_probe_batch ~base_data ~base_ends ~base ~tail_data
        ~tail_ends ~slots ~src_data ~src_ends ~src_ids ~len ~out_codes
  | Rust ->
      Rust.dict_probe_batch ~base_data ~base_ends ~base ~tail_data ~tail_ends
        ~slots ~src_data ~src_ends ~src_ids ~len ~out_codes

let dict_collect_misses ~src_codes ~valid ~pos ~len ~remap ~out_uniq =
  match !impl with
  | Ocaml ->
      Reference.dict_collect_misses ~src_codes ~valid ~pos ~len ~remap ~out_uniq
  | Rust ->
      Rust.dict_collect_misses ~src_codes ~valid ~pos ~len ~remap ~out_uniq

let dict_remap_codes ~src_codes ~valid ~pos ~dst_codes ~dpos ~len ~remap =
  match !impl with
  | Ocaml ->
      Reference.dict_remap_codes ~src_codes ~valid ~pos ~dst_codes ~dpos ~len
        ~remap
  | Rust ->
      Rust.dict_remap_codes ~src_codes ~valid ~pos ~dst_codes ~dpos ~len ~remap

let csr_add_degrees ~tails ~len ~deg =
  match !impl with
  | Ocaml -> Reference.csr_add_degrees ~tails ~len ~deg
  | Rust -> Rust.csr_add_degrees ~tails ~len ~deg

let csr_scatter_arcs ~tails ~heads ~lengths ~arc_edges ~w_flat ~w_stride ~np
    ~len ~first_out ~cursor ~out_head ~out_length ~out_arc_edge ~out_metrics =
  match !impl with
  | Ocaml ->
      Reference.csr_scatter_arcs ~tails ~heads ~lengths ~arc_edges ~w_flat
        ~w_stride ~np ~len ~first_out ~cursor ~out_head ~out_length
        ~out_arc_edge ~out_metrics
  | Rust ->
      Rust.csr_scatter_arcs ~tails ~heads ~lengths ~arc_edges ~w_flat ~w_stride
        ~np ~len ~first_out ~cursor ~out_head ~out_length ~out_arc_edge
        ~out_metrics

let csr_sort_tails ~u_start ~u_end ~first_out ~arc_edge ~head ~length
    ~out_metrics =
  match !impl with
  | Ocaml ->
      Reference.csr_sort_tails ~u_start ~u_end ~first_out ~arc_edge ~head
        ~length ~out_metrics
  | Rust ->
      Rust.csr_sort_tails ~u_start ~u_end ~first_out ~arc_edge ~head ~length
        ~out_metrics

let pbf_sort_tags ~sdata ~soffs ~ns ~offsets ~keys ~vals =
  match !impl with
  | Ocaml -> Reference.pbf_sort_tags ~sdata ~soffs ~ns ~offsets ~keys ~vals
  | Rust -> Rust.pbf_sort_tags ~sdata ~soffs ~ns ~offsets ~keys ~vals

let zlib_deflate_raw ~fallback s =
  match !impl with
  | Ocaml -> Reference.zlib_deflate_raw ~fallback s
  | Rust -> Rust.zlib_deflate_raw ~fallback s
