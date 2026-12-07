type impl = Ocaml | Rust

let impl =
  ref (match Sys.getenv_opt "OSMNG_KERNELS" with Some "ocaml" -> Ocaml | _ -> Rust)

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
  | Ocaml -> Reference.unpack_delta_int32_checked words ~pos ~width ~base ~acc out ~dst ~len
  | Rust -> Rust.unpack_delta_int32_checked words ~pos ~width ~base ~acc out ~dst ~len

let delta_decode_int32 b ~pos ~len =
  match !impl with
  | Ocaml -> Reference.delta_decode_int32 b ~pos ~len
  | Rust -> Rust.delta_decode_int32 b ~pos ~len

let lengths_to_offsets_int64 src ~pos offsets ~len ~max_elements =
  match !impl with
  | Ocaml -> Reference.lengths_to_offsets_int64 src ~pos offsets ~len ~max_elements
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

let key_index_probe ~keys ~rows ~dir ~min ~max ~shift ~size ~probes ~pos ~len ~out ~dst =
  match !impl with
  | Ocaml ->
      Reference.key_index_probe ~keys ~rows ~dir ~min ~max ~shift ~size ~probes ~pos ~len
        ~out ~dst
  | Rust ->
      Rust.key_index_probe ~keys ~rows ~dir ~min ~max ~shift ~size ~probes ~pos ~len ~out
        ~dst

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
  | Ocaml -> Reference.pbf_delta_coords s ~pos ~len dst ~dst_pos ~offset ~granularity
  | Rust -> Rust.pbf_delta_coords s ~pos ~len dst ~dst_pos ~offset ~granularity

let pbf_string_ids s ~pos ~len dst ~dst_pos ~strings =
  match !impl with
  | Ocaml -> Reference.pbf_string_ids s ~pos ~len dst ~dst_pos ~strings
  | Rust -> Rust.pbf_string_ids s ~pos ~len dst ~dst_pos ~strings

let pbf_dense_tags s ~pos ~len ~nodes ~offsets ~offsets_pos ~keys ~values ~tags_pos ~strings =
  match !impl with
  | Ocaml ->
      Reference.pbf_dense_tags s ~pos ~len ~nodes ~offsets ~offsets_pos ~keys ~values ~tags_pos
        ~strings
  | Rust ->
      Rust.pbf_dense_tags s ~pos ~len ~nodes ~offsets ~offsets_pos ~keys ~values ~tags_pos
        ~strings

let runs_of_int64 x ~pos ~len ~values ~lengths ~r =
  match !impl with
  | Ocaml -> Reference.runs_of_int64 x ~pos ~len ~values ~lengths ~r
  | Rust -> Rust.runs_of_int64 x ~pos ~len ~values ~lengths ~r

let runs_of_int32 x ~pos ~len ~values ~lengths ~r =
  match !impl with
  | Ocaml -> Reference.runs_of_int32 x ~pos ~len ~values ~lengths ~r
  | Rust -> Rust.runs_of_int32 x ~pos ~len ~values ~lengths ~r
