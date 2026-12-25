/* Glue between OCaml externals and the C ABI of kernels-rs.

   Native stubs take untagged ints and return raw results (see the [@untagged]
   externals in rust.ml); the _byte variants are the boxed versions the
   bytecode interpreter needs. The data pointer is read with Caml_ba_data_val
   here rather than in Rust, so the Bigarray header layout stays an OCaml
   runtime detail. */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/bigarray.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/threads.h>

extern int64_t osmk_sum_i32(const int32_t *src, uintptr_t len);
extern void osmk_delta_decode_i64(int64_t *buf, uintptr_t len);
extern void osmk_radix_sort(uint64_t *keys, uint32_t *idx, uint64_t *tmp_keys,
                            uint32_t *tmp_idx, uintptr_t len, uintptr_t bits);
extern void osmk_min_max_i64(const int64_t *ptr, uintptr_t len, int64_t *out_min,
                             int64_t *out_max);
extern void osmk_min_max_i32(const int32_t *ptr, uintptr_t len, int32_t *out_min,
                             int32_t *out_max);
extern void osmk_delta_min_max_i64(const int64_t *ptr, uintptr_t len, int64_t *out_min,
                                   int64_t *out_max);
extern void osmk_pack_i64(const int64_t *src, uintptr_t len, int64_t base,
                          uintptr_t width, uint64_t *dst);
extern void osmk_pack_deltas_i64(const int64_t *src, uintptr_t len, int64_t base,
                                 uintptr_t width, uint64_t *dst);
extern void osmk_unpack_i64(const uint64_t *words, uintptr_t width, int64_t base,
                            int64_t *out, uintptr_t len);
extern void osmk_unpack_i32(const uint64_t *words, uintptr_t width, int64_t base,
                            int32_t *out, uintptr_t len);
extern void osmk_delta_decode_i32(int32_t *buf, uintptr_t len);
extern uintptr_t osmk_try_narrow_i64_to_i32(const int64_t *src, int32_t *dst,
                                            uintptr_t len);
extern void osmk_pack_bits(const uint8_t *bytes, uintptr_t len, uint64_t *words);
extern void osmk_unpack_bits(const uint64_t *words, uint8_t *bytes, uintptr_t len);
extern uintptr_t osmk_count_zero_bytes(const uint8_t *bytes, uintptr_t len);
extern int64_t osmk_checksum_i64(const uint64_t *words, uintptr_t len);
extern void osmk_key_index_probe(const int64_t *keys, const int32_t *rows,
                                 const int32_t *dir, int64_t min, int64_t max,
                                 uintptr_t shift, uintptr_t size,
                                 const int64_t *probes, uintptr_t len, int32_t *out);
extern int64_t osmk_dict_build_index(const uint8_t *data, const int64_t *ends,
                                     uintptr_t n, int32_t *slots, uintptr_t slots_len);
extern void osmk_delta_min_max_i32(const int32_t *ptr, uintptr_t len, int64_t *out_min,
                                   int64_t *out_max);
extern void osmk_pack_i32(const int32_t *src, uintptr_t len, int64_t base,
                          uintptr_t width, uint64_t *dst);
extern void osmk_pack_deltas_i32(const int32_t *src, uintptr_t len, int64_t base,
                                 uintptr_t width, uint64_t *dst);
extern uintptr_t osmk_count_runs_bounded_i64(const int64_t *ptr, uintptr_t len,
                                             uintptr_t limit);
extern uintptr_t osmk_count_runs_bounded_i32(const int32_t *ptr, uintptr_t len,
                                             uintptr_t limit);
extern uintptr_t osmk_unpack_delta_i32_checked(const uint64_t *words, uintptr_t width,
                                               int64_t base, int64_t acc, int32_t *out,
                                               uintptr_t len);
extern int64_t osmk_lengths_to_offsets_i64(const int64_t *src, int64_t *offsets,
                                           uintptr_t len, int64_t max_elements);
extern int64_t osmk_check_sorted_i64(const int64_t *ptr, uintptr_t len, uintptr_t strict);
extern int64_t osmk_check_sorted_i32(const int32_t *ptr, uintptr_t len, uintptr_t strict);
extern int64_t osmk_check_sorted_i64_i64(const int64_t *p0, const int64_t *p1,
                                         uintptr_t len, uintptr_t strict);
extern int64_t osmk_check_sorted_i64_i32(const int64_t *p0, const int32_t *p1,
                                         uintptr_t len, uintptr_t strict);
extern int64_t osmk_check_sorted_i32_i32(const int32_t *p0, const int32_t *p1,
                                         uintptr_t len, uintptr_t strict);
extern uintptr_t osmk_pbf_packed_count(const uint8_t *ptr, uintptr_t len);
extern int64_t osmk_pbf_delta_zigzag(const uint8_t *src, uintptr_t len, int64_t *dst,
                                     uintptr_t cap);
extern int64_t osmk_pbf_delta_coords(const uint8_t *src, uintptr_t len, int32_t *dst,
                                     uintptr_t cap, int64_t offset, int64_t granularity);
extern int64_t osmk_pbf_string_ids(const uint8_t *src, uintptr_t len, int32_t *dst,
                                   uintptr_t cap, int64_t strings);
extern int64_t osmk_pbf_dense_tags(const uint8_t *src, uintptr_t len, uintptr_t nodes,
                                   int32_t *offsets, uintptr_t offsets_cap, int32_t *keys,
                                   int32_t *values, uintptr_t tags_pos, uintptr_t tags_cap,
                                   int64_t strings);
extern int64_t osmk_pbf_scan_way_group(const uint8_t *src, uintptr_t gpos, uintptr_t glen,
                                       int64_t *out_way_buf, uintptr_t way_off,
                                       uintptr_t out_cap_ways, int64_t *out_stats);
extern int64_t osmk_pbf_fill_ways(const uint8_t *src, uintptr_t src_len,
                                  const int64_t *way_buf, uintptr_t n_ways, int64_t nstrings,
                                  int64_t *dst_ids, int32_t *dst_ref_offs, int64_t *dst_refs,
                                  uintptr_t dst_refs_cap, int32_t *dst_tag_offs,
                                  int32_t *dst_tag_keys, int32_t *dst_tag_vals,
                                  uintptr_t dst_tags_cap, int64_t *out_totals);
extern void osmk_pbf_sort_tags(const uint8_t *sdata, uintptr_t sdata_len, const int32_t *soffs,
                               uintptr_t ns, const int32_t *offsets, uintptr_t n_entities,
                               int32_t *keys, int32_t *vals, uintptr_t total);
extern uintptr_t osmk_zlib_deflate_raw(const uint8_t *src, uintptr_t len,
                                       const uint8_t **out_ptr);
extern void osmk_runs_of_i64(const int64_t *src, uintptr_t len, int64_t *values,
                             int64_t *lengths);
extern void osmk_runs_of_i32(const int32_t *src, uintptr_t len, int64_t *values,
                             int64_t *lengths);
extern void osmk_gather_u64(const uint64_t *src, const int64_t *tagged_rows, uint64_t *dst,
                            uintptr_t len, uintptr_t missing);
extern void osmk_gather_u32(const uint32_t *src, const int64_t *tagged_rows, uint32_t *dst,
                            uintptr_t len, uintptr_t missing);
extern void osmk_gather_i32_to_i64(const int32_t *src, const int64_t *tagged_rows, int64_t *dst,
                                   uintptr_t len, uintptr_t missing);
extern void osmk_gather_bool(const uint8_t *src, const int64_t *tagged_rows, uint8_t *dst,
                             uintptr_t len, uintptr_t missing);
extern uintptr_t osmk_gather_validity(const uint8_t *src, const int64_t *tagged_rows,
                                      uint8_t *dst, uintptr_t len, uintptr_t missing);
extern uintptr_t osmk_validity_from_rows(const int64_t *tagged_rows, uint8_t *dst,
                                         uintptr_t len);
extern int64_t osmk_gather_list_offsets(const int64_t *src_offs, const int64_t *tagged_rows,
                                        int64_t *dst_offs, uintptr_t len, uintptr_t missing);
extern void osmk_gather_list_u64(const int64_t *src_offs, const uint64_t *src_vals,
                                 const int64_t *tagged_rows, uint64_t *dst, uintptr_t len,
                                 uintptr_t missing);
extern void osmk_gather_list_u32(const int64_t *src_offs, const uint32_t *src_vals,
                                 const int64_t *tagged_rows, uint32_t *dst, uintptr_t len,
                                 uintptr_t missing);
extern void osmk_gather_list_i32_to_i64(const int64_t *src_offs, const int32_t *src_vals,
                                        const int64_t *tagged_rows, int64_t *dst, uintptr_t len,
                                        uintptr_t missing);
extern void osmk_gather_list_bool(const int64_t *src_offs, const uint8_t *src_vals,
                                  const int64_t *tagged_rows, uint8_t *dst, uintptr_t len,
                                  uintptr_t missing);
extern void osmk_gather_chunks_u64(const uintptr_t *ptrs, const int64_t *tagged_ids,
                                   const int64_t *tagged_offs, uint64_t *dst, uintptr_t len,
                                   uintptr_t nulls);
extern void osmk_gather_chunks_u32(const uintptr_t *ptrs, const int64_t *tagged_ids,
                                   const int64_t *tagged_offs, uint32_t *dst, uintptr_t len,
                                   uintptr_t nulls);
extern void osmk_gather_chunks_bool(const uintptr_t *ptrs, const int64_t *tagged_ids,
                                    const int64_t *tagged_offs, uint8_t *dst, uintptr_t len,
                                    uintptr_t nulls);
extern void osmk_gather_chunks_int_mixed(const uintptr_t *ptrs, const uint8_t *is64,
                                         const int64_t *tagged_ids, const int64_t *tagged_offs,
                                         int64_t *dst, uintptr_t len, uintptr_t nulls);
extern uintptr_t osmk_gather_chunks_validity(const uintptr_t *val_ptrs,
                                             const int64_t *tagged_ids,
                                             const int64_t *tagged_offs, uint8_t *dst,
                                             uintptr_t len, uintptr_t nulls);
extern int64_t osmk_build_list_offsets_chunks(const uintptr_t *off_ptrs,
                                              const uintptr_t *val_ptrs, uintptr_t no_validity,
                                              const int64_t *tagged_ids,
                                              const int64_t *tagged_offs, int64_t *dst_offs,
                                              uintptr_t len, uintptr_t nulls);
extern void osmk_gather_list_chunks_u32(const uintptr_t *off_ptrs, const uintptr_t *data_ptrs,
                                        const uintptr_t *val_ptrs, uintptr_t no_validity,
                                        const int64_t *tagged_ids, const int64_t *tagged_offs,
                                        uint32_t *dst, uintptr_t len, uintptr_t nulls);
extern void osmk_gather_list_chunks_u64(const uintptr_t *off_ptrs, const uintptr_t *data_ptrs,
                                        const uintptr_t *val_ptrs, uintptr_t no_validity,
                                        const int64_t *tagged_ids, const int64_t *tagged_offs,
                                        uint64_t *dst, uintptr_t len, uintptr_t nulls);
extern void osmk_gather_list_chunks_int_mixed(const uintptr_t *off_ptrs,
                                              const uintptr_t *data_ptrs, const uint8_t *is64,
                                              const uintptr_t *val_ptrs, uintptr_t no_validity,
                                              const int64_t *tagged_ids,
                                              const int64_t *tagged_offs, int64_t *dst,
                                              uintptr_t len, uintptr_t nulls);
extern void osmk_gather_list_chunks_bool(const uintptr_t *off_ptrs, const uintptr_t *data_ptrs,
                                         const uintptr_t *val_ptrs, uintptr_t no_validity,
                                         const int64_t *tagged_ids, const int64_t *tagged_offs,
                                         uint8_t *dst, uintptr_t len, uintptr_t nulls);
extern void osmk_page_plan_i64(const int64_t *src, uintptr_t len, uintptr_t runs_allowed,
                               int64_t *frame_bases, uint8_t *frame_widths,
                               int64_t *delta_bases, uint8_t *delta_widths,
                               int64_t *out_stats);
extern void osmk_page_plan_i32(const int32_t *src, uintptr_t len, uintptr_t runs_allowed,
                               int64_t *frame_bases, uint8_t *frame_widths,
                               int64_t *delta_bases, uint8_t *delta_widths,
                               int64_t *out_stats);
extern void osmk_pack_frame_plan_i64(const int64_t *src, uintptr_t len, const int64_t *bases,
                                     const uint8_t *widths, uint64_t *dst);
extern void osmk_pack_delta_plan_i64(const int64_t *src, uintptr_t len, const int64_t *bases,
                                     const uint8_t *widths, uint64_t *dst);
extern void osmk_pack_frame_plan_i32(const int32_t *src, uintptr_t len, const int64_t *bases,
                                     const uint8_t *widths, uint64_t *dst);
extern void osmk_pack_delta_plan_i32(const int32_t *src, uintptr_t len, const int64_t *bases,
                                     const uint8_t *widths, uint64_t *dst);
extern int64_t osmk_decode_blocks_i64(const uint64_t *words, uintptr_t pos, uintptr_t stop,
                                      int64_t *out, uintptr_t count);
extern int64_t osmk_decode_blocks_i32(const uint64_t *words, uintptr_t pos, uintptr_t stop,
                                      int32_t *out, uintptr_t count);
extern int64_t osmk_decode_delta_blocks_i32_checked(const uint64_t *words, uintptr_t pos,
                                                    uintptr_t stop, int64_t acc, int32_t *out,
                                                    uintptr_t count);
extern int64_t osmk_dict_probe_string(const uint8_t *base_data, const int64_t *base_ends,
                                      uintptr_t base_n, const uint8_t *tail_data,
                                      const int64_t *tail_ends, const int32_t *slots,
                                      uintptr_t slots_len, const uint8_t *s_ptr,
                                      uintptr_t s_len);
extern void osmk_expand_owners(const int64_t *ids, const int32_t *offsets, uintptr_t n,
                               int64_t *owner);
extern void osmk_expand_owners_seq(const int64_t *ids, const int32_t *offsets, uintptr_t n,
                                   int64_t *owner, int32_t *seq);
extern uintptr_t osmk_bool_logic(uintptr_t is_and, const uint8_t *px, const uint8_t *vx,
                                 const uint8_t *py, const uint8_t *vy, uint8_t *out,
                                 uint8_t *valid_out, uintptr_t len);
extern void osmk_eq_i32_const(const int32_t *src, uintptr_t len, int32_t k, uintptr_t equal,
                              uint8_t *out);
extern uintptr_t osmk_filter_indices(const uint8_t *cond, const uint8_t *valid,
                                     const int32_t *sel, uintptr_t len, int32_t *out_sel);
extern void osmk_partition_keys_i64(const int64_t *keys, const uint8_t *valid, uintptr_t len,
                                    const int64_t *lower, uintptr_t parts, int32_t *part_ids,
                                    int32_t *counts);
extern void osmk_partition_keys_i32(const int32_t *keys, const uint8_t *valid, uintptr_t len,
                                    const int64_t *lower, uintptr_t parts, int32_t *part_ids,
                                    int32_t *counts);
extern int64_t osmk_window_index(const uint8_t *starts, uintptr_t len, int64_t init_counter,
                                 int64_t *out);
extern int64_t osmk_window_running_count(const uint8_t *starts, const uint8_t *cond,
                                         const uint8_t *valid, uintptr_t len, int64_t init_acc,
                                         uintptr_t exclusive, int64_t *out);
extern void osmk_window_has_peers(const uint8_t *starts, uintptr_t len, uintptr_t last_ends,
                                  uint8_t *out);
extern uintptr_t osmk_window_lag_validity(const uint8_t *starts, const uint8_t *a_val,
                                          uintptr_t len, uint8_t *out);
extern uintptr_t osmk_window_lead_validity(const uint8_t *starts, const uint8_t *a_val,
                                           uintptr_t len, uint8_t *out);
extern void osmk_window_lag_u64(const uint8_t *starts, const uint64_t *src, uintptr_t len,
                                uint64_t *dst);
extern void osmk_window_lag_u32(const uint8_t *starts, const uint32_t *src, uintptr_t len,
                                uint32_t *dst);
extern void osmk_window_lead_u64(const uint8_t *starts, const uint64_t *src, uintptr_t len,
                                 uint64_t *dst);
extern void osmk_window_lead_u32(const uint8_t *starts, const uint32_t *src, uintptr_t len,
                                 uint32_t *dst);
extern int64_t osmk_frame_blocks_fit_i32(const uint64_t *words, uintptr_t pos, uintptr_t stop,
                                         uintptr_t count);
extern int64_t osmk_rle_expand_i64(const int64_t *values, const int64_t *lengths, uintptr_t r,
                                   int64_t *out, uintptr_t n);
extern int64_t osmk_rle_expand_i32(const int64_t *values, const int64_t *lengths, uintptr_t r,
                                   int32_t *out, uintptr_t n);
extern void osmk_copy_i32_to_tagged_ints(const int32_t *src, int64_t *dst, uintptr_t len);
extern void osmk_copy_i64_to_tagged_ints(const int64_t *src, int64_t *dst, uintptr_t len);
extern uintptr_t osmk_try_copy_tagged_ints_to_i32(const int64_t *src, int32_t *dst, uintptr_t len);
extern void osmk_copy_tagged_ints_to_i64(const int64_t *src, int64_t *dst, uintptr_t len);
extern int64_t osmk_hilbert_key(uint32_t order, uint32_t x, uint32_t y);
extern int32_t osmk_hilbert_of_lon_lat_i32_batch(const int32_t *lons, const int32_t *lats,
                                                 int64_t *dst, uintptr_t len);
extern int32_t osmk_hilbert_of_lon_lat_i64_batch(const int64_t *lons, const int64_t *lats,
                                                 int64_t *dst, uintptr_t len);
extern int64_t osmk_check_sorted_i64_offheap_dict(
    const int64_t *x0, const int32_t *codes, uintptr_t len, uintptr_t strict,
    const uint8_t *base_data, const int64_t *base_ends, uintptr_t base_n,
    const uint8_t *tail_data, const int64_t *tail_ends, uintptr_t tail_n);
extern int64_t osmk_check_sorted_i32_offheap_dict(
    const int32_t *x0, const int32_t *codes, uintptr_t len, uintptr_t strict,
    const uint8_t *base_data, const int64_t *base_ends, uintptr_t base_n,
    const uint8_t *tail_data, const int64_t *tail_ends, uintptr_t tail_n);
extern int64_t osmk_check_bounds_i32(const int32_t *src, uintptr_t len, int32_t limit);
extern int64_t osmk_remap_codes_i32(const int32_t *src, uintptr_t len,
                                    const int64_t *codes_tagged, uintptr_t n_codes,
                                    int32_t *dst);
extern void osmk_key_index_fill_i64(const int64_t *src, const uint8_t *valid, uintptr_t n,
                                    int32_t base_row, int64_t *dst_keys, int32_t *dst_rows,
                                    int64_t *out_stats_tagged);
extern void osmk_key_index_fill_i32(const int32_t *src, const uint8_t *valid, uintptr_t n,
                                    int32_t base_row, int64_t *dst_keys, int32_t *dst_rows,
                                    int64_t *out_stats_tagged);
extern void osmk_add_const_i64(int64_t *buf, uintptr_t len, int64_t delta);
extern int64_t osmk_key_index_dedup_i64(int64_t *keys, int32_t *rows, uintptr_t len,
                                        uintptr_t unique);
extern void osmk_key_index_build_dir(const int64_t *keys, uintptr_t size, int64_t mn,
                                     uint32_t shift, int32_t *dir, uintptr_t b0, uintptr_t b1);
extern int32_t osmk_split_chunk_order(const int64_t *order_tagged, uintptr_t len,
                                      const int64_t *starts_tagged, uintptr_t nchunks,
                                      int64_t uniform_shift, int64_t uniform,
                                      int64_t *ids_tagged, int64_t *offs_tagged);
extern int32_t osmk_split_chunk_order_i32(const int32_t *order, uintptr_t len,
                                          const int64_t *starts_tagged, uintptr_t nchunks,
                                          int64_t uniform_shift, int64_t uniform,
                                          int64_t *ids_tagged, int64_t *offs_tagged);
extern void osmk_merge_semi_anti(const uint8_t *lx, uintptr_t lx_is_i64, const int32_t *sel,
                                 uintptr_t nrows, const uint8_t *rx, uintptr_t rx_is_i64,
                                 uintptr_t base, uintptr_t lim, uintptr_t semi, int32_t *out_sel,
                                 int64_t *state_tagged);
extern int32_t osmk_merge_inner_left(const uint8_t *lx, uintptr_t lx_is_i64, const int32_t *sel,
                                     uintptr_t nrows, const uint8_t *rx, uintptr_t rx_is_i64,
                                     uintptr_t base, uintptr_t lim, uintptr_t is_left,
                                     int64_t *lrows_tagged, int64_t *rrows_tagged, uintptr_t cap,
                                     int64_t *state_tagged);

_Static_assert(sizeof(value) == 8 && sizeof(intnat) == 8 && sizeof(uintptr_t) == 8,
               "64-bit OCaml required");

/* An empty Bigarray may have a NULL data pointer, and NULL + pos is undefined
   in C, so the empty range never computes an address. */

intnat caml_osmk_sum_int32(value ba, intnat pos, intnat len)
{
  if (len == 0) return 0;
  return osmk_sum_i32((const int32_t *)Caml_ba_data_val(ba) + pos, len);
}

value caml_osmk_sum_int32_byte(value ba, value pos, value len)
{
  return Val_long(caml_osmk_sum_int32(ba, Long_val(pos), Long_val(len)));
}

value caml_osmk_delta_decode_int64(value ba, intnat pos, intnat len)
{
  if (len > 0)
    osmk_delta_decode_i64((int64_t *)Caml_ba_data_val(ba) + pos, len);
  return Val_unit;
}

value caml_osmk_delta_decode_int64_byte(value ba, value pos, value len)
{
  return caml_osmk_delta_decode_int64(ba, Long_val(pos), Long_val(len));
}

/* Long kernels release the runtime lock (other domains keep running, and can
   complete a stop-the-world section) once the work is large enough to be worth
   it. Bigarray data lives outside the OCaml heap and never moves; the Bigarray
   values themselves are registered as roots while the lock is released. */

#define OSMK_RELEASE_THRESHOLD 8192

value caml_osmk_radix_sort(value keys, value idx, value tmp_keys, value tmp_idx,
                           value len, value bits)
{
  CAMLparam4(keys, idx, tmp_keys, tmp_idx);
  intnat n = Long_val(len);
  if (n > 1) {
    uint64_t *k = (uint64_t *)Caml_ba_data_val(keys);
    uint32_t *i = (uint32_t *)Caml_ba_data_val(idx);
    uint64_t *tk = (uint64_t *)Caml_ba_data_val(tmp_keys);
    uint32_t *ti = (uint32_t *)Caml_ba_data_val(tmp_idx);
    uintptr_t b = Long_val(bits);
    if (n >= OSMK_RELEASE_THRESHOLD) {
      caml_release_runtime_system();
      osmk_radix_sort(k, i, tk, ti, n, b);
      caml_acquire_runtime_system();
    } else
      osmk_radix_sort(k, i, tk, ti, n, b);
  }
  CAMLreturn(Val_unit);
}

value caml_osmk_radix_sort_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_radix_sort(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

value caml_osmk_min_max_int64(value ba, value pos, value len)
{
  CAMLparam1(ba);
  CAMLlocal3(res, vmin, vmax);
  int64_t mn = 0, mx = 0;
  osmk_min_max_i64((const int64_t *)Caml_ba_data_val(ba) + Long_val(pos), Long_val(len),
                   &mn, &mx);
  vmin = caml_copy_int64(mn);
  vmax = caml_copy_int64(mx);
  res = caml_alloc_tuple(2);
  Store_field(res, 0, vmin);
  Store_field(res, 1, vmax);
  CAMLreturn(res);
}

value caml_osmk_min_max_int32(value ba, value pos, value len)
{
  CAMLparam1(ba);
  CAMLlocal3(res, vmin, vmax);
  int32_t mn = 0, mx = 0;
  osmk_min_max_i32((const int32_t *)Caml_ba_data_val(ba) + Long_val(pos), Long_val(len),
                   &mn, &mx);
  vmin = caml_copy_int32(mn);
  vmax = caml_copy_int32(mx);
  res = caml_alloc_tuple(2);
  Store_field(res, 0, vmin);
  Store_field(res, 1, vmax);
  CAMLreturn(res);
}

value caml_osmk_delta_min_max_int64(value ba, value pos, value len)
{
  CAMLparam1(ba);
  CAMLlocal3(res, vmin, vmax);
  int64_t mn = 0, mx = 0;
  osmk_delta_min_max_i64((const int64_t *)Caml_ba_data_val(ba) + Long_val(pos),
                         Long_val(len), &mn, &mx);
  vmin = caml_copy_int64(mn);
  vmax = caml_copy_int64(mx);
  res = caml_alloc_tuple(2);
  Store_field(res, 0, vmin);
  Store_field(res, 1, vmax);
  CAMLreturn(res);
}

value caml_osmk_pack_int64(value src, intnat pos, intnat len, int64_t base,
                           intnat width, value words, intnat dst)
{
  if (len > 0 && width > 0)
    osmk_pack_i64((const int64_t *)Caml_ba_data_val(src) + pos, len, base, width,
                  (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_int64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_int64(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                              Int64_val(argv[3]), Long_val(argv[4]), argv[5],
                              Long_val(argv[6]));
}

value caml_osmk_pack_deltas_int64(value src, intnat pos, intnat len, int64_t base,
                                  intnat width, value words, intnat dst)
{
  if (len > 1 && width > 0)
    osmk_pack_deltas_i64((const int64_t *)Caml_ba_data_val(src) + pos, len, base, width,
                         (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_deltas_int64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_deltas_int64(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                     Int64_val(argv[3]), Long_val(argv[4]), argv[5],
                                     Long_val(argv[6]));
}

value caml_osmk_unpack_int64(value words, intnat pos, intnat width, int64_t base,
                             value out, intnat dst, intnat len)
{
  if (len > 0) {
    const uint64_t *w = (width == 0) ? NULL : (const uint64_t *)Caml_ba_data_val(words) + pos;
    osmk_unpack_i64(w, width, base, (int64_t *)Caml_ba_data_val(out) + dst, len);
  }
  return Val_unit;
}

value caml_osmk_unpack_int64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_unpack_int64(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                Int64_val(argv[3]), argv[4], Long_val(argv[5]),
                                Long_val(argv[6]));
}

value caml_osmk_unpack_int32(value words, intnat pos, intnat width, int64_t base,
                             value out, intnat dst, intnat len)
{
  if (len > 0) {
    const uint64_t *w = (width == 0) ? NULL : (const uint64_t *)Caml_ba_data_val(words) + pos;
    osmk_unpack_i32(w, width, base, (int32_t *)Caml_ba_data_val(out) + dst, len);
  }
  return Val_unit;
}

value caml_osmk_unpack_int32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_unpack_int32(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                Int64_val(argv[3]), argv[4], Long_val(argv[5]),
                                Long_val(argv[6]));
}

value caml_osmk_delta_decode_int32(value ba, intnat pos, intnat len)
{
  if (len > 0)
    osmk_delta_decode_i32((int32_t *)Caml_ba_data_val(ba) + pos, len);
  return Val_unit;
}

value caml_osmk_delta_decode_int32_byte(value ba, value pos, value len)
{
  return caml_osmk_delta_decode_int32(ba, Long_val(pos), Long_val(len));
}

intnat caml_osmk_try_narrow_i64_to_i32(value src, intnat pos, value dst, intnat dpos,
                                       intnat len)
{
  if (len == 0) return 1;
  return (intnat)osmk_try_narrow_i64_to_i32(
      (const int64_t *)Caml_ba_data_val(src) + pos,
      (int32_t *)Caml_ba_data_val(dst) + dpos, len);
}

value caml_osmk_try_narrow_i64_to_i32_byte(value src, value pos, value dst, value dpos,
                                           value len)
{
  return Val_long(caml_osmk_try_narrow_i64_to_i32(src, Long_val(pos), dst, Long_val(dpos),
                                                  Long_val(len)));
}

value caml_osmk_pack_bits(value bytes, intnat pos, intnat len, value words, intnat dst)
{
  if (len > 0)
    osmk_pack_bits((const uint8_t *)Caml_ba_data_val(bytes) + pos, len,
                   (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_bits_byte(value bytes, value pos, value len, value words, value dst)
{
  return caml_osmk_pack_bits(bytes, Long_val(pos), Long_val(len), words, Long_val(dst));
}

value caml_osmk_unpack_bits(value words, intnat pos, value bytes, intnat dst, intnat len)
{
  if (len > 0)
    osmk_unpack_bits((const uint64_t *)Caml_ba_data_val(words) + pos,
                     (uint8_t *)Caml_ba_data_val(bytes) + dst, len);
  return Val_unit;
}

value caml_osmk_unpack_bits_byte(value words, value pos, value bytes, value dst, value len)
{
  return caml_osmk_unpack_bits(words, Long_val(pos), bytes, Long_val(dst), Long_val(len));
}

intnat caml_osmk_count_zero_bytes(value bytes, intnat pos, intnat len)
{
  if (len == 0) return 0;
  return (intnat)osmk_count_zero_bytes((const uint8_t *)Caml_ba_data_val(bytes) + pos, len);
}

value caml_osmk_count_zero_bytes_byte(value bytes, value pos, value len)
{
  return Val_long(caml_osmk_count_zero_bytes(bytes, Long_val(pos), Long_val(len)));
}

intnat caml_osmk_checksum_int64(value words, intnat pos, intnat len)
{
  if (len == 0) return (intnat)osmk_checksum_i64(NULL, 0);
  return (intnat)osmk_checksum_i64((const uint64_t *)Caml_ba_data_val(words) + pos, len);
}

value caml_osmk_checksum_int64_byte(value words, value pos, value len)
{
  return Val_long(caml_osmk_checksum_int64(words, Long_val(pos), Long_val(len)));
}

value caml_osmk_key_index_probe(value keys, value rows, value dir, value v_min_k,
                                value v_max_k, value v_shift, value v_size, value probes,
                                value v_pos, value v_len, value out, value v_dst)
{
  CAMLparam5(keys, rows, dir, probes, out);
  intnat len = Long_val(v_len);
  if (len > 0) {
    intnat min_k = Long_val(v_min_k);
    intnat max_k = Long_val(v_max_k);
    intnat shift = Long_val(v_shift);
    intnat size = Long_val(v_size);
    intnat pos = Long_val(v_pos);
    intnat dst = Long_val(v_dst);
    const int64_t *k = (size == 0) ? NULL : (const int64_t *)Caml_ba_data_val(keys);
    const int32_t *r =
      (size == 0 || Caml_ba_array_val(rows)->dim[0] == 0)
        ? NULL
        : (const int32_t *)Caml_ba_data_val(rows);
    const int32_t *d = (size == 0) ? NULL : (const int32_t *)Caml_ba_data_val(dir);
    const int64_t *p = (const int64_t *)Caml_ba_data_val(probes) + pos;
    int32_t *o = (int32_t *)Caml_ba_data_val(out) + dst;
    if (len >= 2048 && size >= 16384) {
      caml_release_runtime_system();
      osmk_key_index_probe(k, r, d, min_k, max_k, shift, size, p, len, o);
      caml_acquire_runtime_system();
    } else {
      osmk_key_index_probe(k, r, d, min_k, max_k, shift, size, p, len, o);
    }
  }
  CAMLreturn(Val_unit);
}

value caml_osmk_key_index_probe_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_key_index_probe(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5],
                                   argv[6], argv[7], argv[8], argv[9], argv[10], argv[11]);
}

value caml_osmk_dict_build_index(value data, value ends, value n_val, value slots)
{
  CAMLparam3(data, ends, slots);
  intnat n = Long_val(n_val);
  intnat slots_len = Caml_ba_array_val(slots)->dim[0];
  const uint8_t *d = (n == 0 || Caml_ba_array_val(data)->dim[0] == 0)
                         ? NULL
                         : (const uint8_t *)Caml_ba_data_val(data);
  const int64_t *e = (n == 0) ? NULL : (const int64_t *)Caml_ba_data_val(ends);
  int32_t *s = (slots_len == 0) ? NULL : (int32_t *)Caml_ba_data_val(slots);
  int64_t res;
  if (n >= OSMK_RELEASE_THRESHOLD) {
    caml_release_runtime_system();
    res = osmk_dict_build_index(d, e, (uintptr_t)n, s, (uintptr_t)slots_len);
    caml_acquire_runtime_system();
  } else {
    res = osmk_dict_build_index(d, e, (uintptr_t)n, s, (uintptr_t)slots_len);
  }
  CAMLreturn(Val_long((intnat)res));
}

value caml_osmk_delta_min_max_int32(value ba, value pos, value len)
{
  CAMLparam1(ba);
  CAMLlocal3(res, vmin, vmax);
  int64_t mn = 0, mx = 0;
  osmk_delta_min_max_i32((const int32_t *)Caml_ba_data_val(ba) + Long_val(pos),
                         Long_val(len), &mn, &mx);
  vmin = caml_copy_int64(mn);
  vmax = caml_copy_int64(mx);
  res = caml_alloc_tuple(2);
  Store_field(res, 0, vmin);
  Store_field(res, 1, vmax);
  CAMLreturn(res);
}

value caml_osmk_pack_int32(value src, intnat pos, intnat len, int64_t base,
                           intnat width, value words, intnat dst)
{
  if (len > 0 && width > 0)
    osmk_pack_i32((const int32_t *)Caml_ba_data_val(src) + pos, len, base, width,
                  (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_int32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_int32(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                              Int64_val(argv[3]), Long_val(argv[4]), argv[5],
                              Long_val(argv[6]));
}

value caml_osmk_pack_deltas_int32(value src, intnat pos, intnat len, int64_t base,
                                  intnat width, value words, intnat dst)
{
  if (len > 1 && width > 0)
    osmk_pack_deltas_i32((const int32_t *)Caml_ba_data_val(src) + pos, len, base, width,
                         (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_deltas_int32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_deltas_int32(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                     Int64_val(argv[3]), Long_val(argv[4]), argv[5],
                                     Long_val(argv[6]));
}

intnat caml_osmk_count_runs_bounded_int64(value ba, intnat pos, intnat len, intnat limit)
{
  if (len == 0) return 0;
  return (intnat)osmk_count_runs_bounded_i64(
      (const int64_t *)Caml_ba_data_val(ba) + pos, len, limit);
}

value caml_osmk_count_runs_bounded_int64_byte(value ba, value pos, value len, value limit)
{
  return Val_long(caml_osmk_count_runs_bounded_int64(ba, Long_val(pos), Long_val(len),
                                                     Long_val(limit)));
}

intnat caml_osmk_count_runs_bounded_int32(value ba, intnat pos, intnat len, intnat limit)
{
  if (len == 0) return 0;
  return (intnat)osmk_count_runs_bounded_i32(
      (const int32_t *)Caml_ba_data_val(ba) + pos, len, limit);
}

value caml_osmk_count_runs_bounded_int32_byte(value ba, value pos, value len, value limit)
{
  return Val_long(caml_osmk_count_runs_bounded_int32(ba, Long_val(pos), Long_val(len),
                                                     Long_val(limit)));
}

intnat caml_osmk_unpack_delta_int32_checked(value words, intnat pos, intnat width,
                                            int64_t base, intnat acc, value out,
                                            intnat dst, intnat len)
{
  if (len == 0) return 1;
  const uint64_t *w = (width == 0) ? NULL : (const uint64_t *)Caml_ba_data_val(words) + pos;
  return (intnat)osmk_unpack_delta_i32_checked(
      w, width, base, (int64_t)acc, (int32_t *)Caml_ba_data_val(out) + dst, len);
}

value caml_osmk_unpack_delta_int32_checked_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_unpack_delta_int32_checked(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), Int64_val(argv[3]),
      Long_val(argv[4]), argv[5], Long_val(argv[6]), Long_val(argv[7])));
}

intnat caml_osmk_lengths_to_offsets_int64(value src, intnat pos, value offsets,
                                          intnat len, int64_t max_elements)
{
  const int64_t *s = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(src) + pos;
  int64_t *o = (int64_t *)Caml_ba_data_val(offsets);
  return (intnat)osmk_lengths_to_offsets_i64(s, o, (uintptr_t)len, max_elements);
}

value caml_osmk_lengths_to_offsets_int64_byte(value src, value pos, value offsets,
                                              value len, value max_elements)
{
  return Val_long(caml_osmk_lengths_to_offsets_int64(
      src, Long_val(pos), offsets, Long_val(len), Int64_val(max_elements)));
}

intnat caml_osmk_check_sorted_int64(value ba, intnat pos, intnat len, intnat strict)
{
  if (len <= 1) return 0;
  return (intnat)osmk_check_sorted_i64((const int64_t *)Caml_ba_data_val(ba) + pos,
                                       (uintptr_t)len, (uintptr_t)strict);
}

value caml_osmk_check_sorted_int64_byte(value ba, value pos, value len, value strict)
{
  return Val_long(caml_osmk_check_sorted_int64(ba, Long_val(pos), Long_val(len),
                                               Long_val(strict)));
}

intnat caml_osmk_check_sorted_int32(value ba, intnat pos, intnat len, intnat strict)
{
  if (len <= 1) return 0;
  return (intnat)osmk_check_sorted_i32((const int32_t *)Caml_ba_data_val(ba) + pos,
                                       (uintptr_t)len, (uintptr_t)strict);
}

value caml_osmk_check_sorted_int32_byte(value ba, value pos, value len, value strict)
{
  return Val_long(caml_osmk_check_sorted_int32(ba, Long_val(pos), Long_val(len),
                                               Long_val(strict)));
}

intnat caml_osmk_check_sorted_int64_int64(value b0, value b1, intnat pos, intnat len,
                                          intnat strict)
{
  if (len <= 1) return 0;
  return (intnat)osmk_check_sorted_i64_i64((const int64_t *)Caml_ba_data_val(b0) + pos,
                                           (const int64_t *)Caml_ba_data_val(b1) + pos,
                                           (uintptr_t)len, (uintptr_t)strict);
}

value caml_osmk_check_sorted_int64_int64_byte(value b0, value b1, value pos, value len,
                                              value strict)
{
  return Val_long(caml_osmk_check_sorted_int64_int64(b0, b1, Long_val(pos), Long_val(len),
                                                     Long_val(strict)));
}

intnat caml_osmk_check_sorted_int64_int32(value b0, value b1, intnat pos, intnat len,
                                          intnat strict)
{
  if (len <= 1) return 0;
  return (intnat)osmk_check_sorted_i64_i32((const int64_t *)Caml_ba_data_val(b0) + pos,
                                           (const int32_t *)Caml_ba_data_val(b1) + pos,
                                           (uintptr_t)len, (uintptr_t)strict);
}

value caml_osmk_check_sorted_int64_int32_byte(value b0, value b1, value pos, value len,
                                              value strict)
{
  return Val_long(caml_osmk_check_sorted_int64_int32(b0, b1, Long_val(pos), Long_val(len),
                                                     Long_val(strict)));
}

intnat caml_osmk_check_sorted_int32_int32(value b0, value b1, intnat pos, intnat len,
                                          intnat strict)
{
  if (len <= 1) return 0;
  return (intnat)osmk_check_sorted_i32_i32((const int32_t *)Caml_ba_data_val(b0) + pos,
                                           (const int32_t *)Caml_ba_data_val(b1) + pos,
                                           (uintptr_t)len, (uintptr_t)strict);
}

value caml_osmk_check_sorted_int32_int32_byte(value b0, value b1, value pos, value len,
                                              value strict)
{
  return Val_long(caml_osmk_check_sorted_int32_int32(b0, b1, Long_val(pos), Long_val(len),
                                                     Long_val(strict)));
}

intnat caml_osmk_pbf_packed_count(value s, intnat pos, intnat len)
{
  if (len == 0) return 0;
  return (intnat)osmk_pbf_packed_count((const uint8_t *)String_val(s) + pos, (uintptr_t)len);
}

value caml_osmk_pbf_packed_count_byte(value s, value pos, value len)
{
  return Val_long(caml_osmk_pbf_packed_count(s, Long_val(pos), Long_val(len)));
}

intnat caml_osmk_pbf_delta_zigzag(value s, intnat pos, intnat len, value dst, intnat dst_pos,
                                  intnat cap)
{
  if (len == 0) return 0;
  int64_t *d = (cap == 0) ? NULL : (int64_t *)Caml_ba_data_val(dst) + dst_pos;
  return (intnat)osmk_pbf_delta_zigzag((const uint8_t *)String_val(s) + pos, (uintptr_t)len,
                                       d, (uintptr_t)cap);
}

value caml_osmk_pbf_delta_zigzag_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_pbf_delta_zigzag(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                             argv[3], Long_val(argv[4]), Long_val(argv[5])));
}

intnat caml_osmk_pbf_delta_coords(value s, intnat pos, intnat len, value dst, intnat dst_pos,
                                  intnat cap, intnat offset, intnat granularity)
{
  if (len == 0) return 0;
  int32_t *d = (cap == 0) ? NULL : (int32_t *)Caml_ba_data_val(dst) + dst_pos;
  return (intnat)osmk_pbf_delta_coords((const uint8_t *)String_val(s) + pos, (uintptr_t)len,
                                       d, (uintptr_t)cap, (int64_t)offset,
                                       (int64_t)granularity);
}

value caml_osmk_pbf_delta_coords_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_pbf_delta_coords(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                             argv[3], Long_val(argv[4]), Long_val(argv[5]),
                                             Long_val(argv[6]), Long_val(argv[7])));
}

intnat caml_osmk_pbf_string_ids(value s, intnat pos, intnat len, value dst, intnat dst_pos,
                                intnat cap, intnat strings)
{
  if (len == 0) return 0;
  int32_t *d = (cap == 0) ? NULL : (int32_t *)Caml_ba_data_val(dst) + dst_pos;
  return (intnat)osmk_pbf_string_ids((const uint8_t *)String_val(s) + pos, (uintptr_t)len, d,
                                     (uintptr_t)cap, (int64_t)strings);
}

value caml_osmk_pbf_string_ids_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_pbf_string_ids(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                           argv[3], Long_val(argv[4]), Long_val(argv[5]),
                                           Long_val(argv[6])));
}

intnat caml_osmk_pbf_dense_tags(value s, intnat pos, intnat len, intnat nodes, value offsets,
                                intnat offsets_pos, intnat offsets_cap, value keys,
                                value values, intnat tags_pos, intnat tags_cap,
                                intnat strings)
{
  const uint8_t *sp = (len == 0) ? NULL : (const uint8_t *)String_val(s) + pos;
  int32_t *op = (offsets_cap == 0) ? NULL : (int32_t *)Caml_ba_data_val(offsets) + offsets_pos;
  int32_t *kp = (tags_cap == 0) ? NULL : (int32_t *)Caml_ba_data_val(keys) + tags_pos;
  int32_t *vp = (tags_cap == 0) ? NULL : (int32_t *)Caml_ba_data_val(values) + tags_pos;
  return (intnat)osmk_pbf_dense_tags(sp, (uintptr_t)len, (uintptr_t)nodes, op,
                                     (uintptr_t)offsets_cap, kp, vp, (uintptr_t)tags_pos,
                                     (uintptr_t)tags_cap, (int64_t)strings);
}

value caml_osmk_pbf_dense_tags_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_pbf_dense_tags(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), Long_val(argv[3]), argv[4],
      Long_val(argv[5]), Long_val(argv[6]), argv[7], argv[8], Long_val(argv[9]),
      Long_val(argv[10]), Long_val(argv[11])));
}

intnat caml_osmk_pbf_scan_way_group(value s, intnat gpos, intnat glen, value way_buf,
                                    intnat way_off, intnat out_cap_ways, value stats)
{
  const uint8_t *sp = (glen == 0) ? NULL : (const uint8_t *)String_val(s);
  int64_t *wb = (out_cap_ways == 0) ? NULL : (int64_t *)Caml_ba_data_val(way_buf);
  return (intnat)osmk_pbf_scan_way_group(sp, (uintptr_t)gpos, (uintptr_t)glen, wb,
                                         (uintptr_t)way_off, (uintptr_t)out_cap_ways,
                                         (int64_t *)Caml_ba_data_val(stats));
}

value caml_osmk_pbf_scan_way_group_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_pbf_scan_way_group(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3], Long_val(argv[4]),
      Long_val(argv[5]), argv[6]));
}

intnat caml_osmk_pbf_fill_ways(value s, intnat src_len, value way_buf, intnat n_ways,
                               intnat nstrings, value dst_ids, value dst_ref_offs,
                               value dst_refs, intnat dst_refs_cap, value dst_tag_offs,
                               value dst_tag_keys, value dst_tag_vals, intnat dst_tags_cap,
                               value out_totals)
{
  if (n_ways == 0) {
    int64_t *t = (int64_t *)Caml_ba_data_val(out_totals);
    t[0] = 0;
    t[1] = 0;
    return 0;
  }
  const uint8_t *sp = (src_len == 0) ? NULL : (const uint8_t *)String_val(s);
  int64_t *rp = (dst_refs_cap == 0) ? NULL : (int64_t *)Caml_ba_data_val(dst_refs);
  int32_t *kp = (dst_tags_cap == 0) ? NULL : (int32_t *)Caml_ba_data_val(dst_tag_keys);
  int32_t *vp = (dst_tags_cap == 0) ? NULL : (int32_t *)Caml_ba_data_val(dst_tag_vals);
  return (intnat)osmk_pbf_fill_ways(
      sp, (uintptr_t)src_len, (const int64_t *)Caml_ba_data_val(way_buf), (uintptr_t)n_ways,
      (int64_t)nstrings, (int64_t *)Caml_ba_data_val(dst_ids),
      (int32_t *)Caml_ba_data_val(dst_ref_offs), rp, (uintptr_t)dst_refs_cap,
      (int32_t *)Caml_ba_data_val(dst_tag_offs), kp, vp, (uintptr_t)dst_tags_cap,
      (int64_t *)Caml_ba_data_val(out_totals));
}

value caml_osmk_pbf_fill_ways_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_pbf_fill_ways(
      argv[0], Long_val(argv[1]), argv[2], Long_val(argv[3]), Long_val(argv[4]), argv[5],
      argv[6], argv[7], Long_val(argv[8]), argv[9], argv[10], argv[11], Long_val(argv[12]),
      argv[13]));
}

value caml_osmk_pbf_sort_tags(value sdata, intnat sdata_len, value soffs, intnat ns,
                              value offsets, intnat n_entities, value keys, value vals,
                              intnat total)
{
  if (total > 1 && n_entities > 0 && ns > 0) {
    const uint8_t *sd = (sdata_len == 0) ? NULL : (const uint8_t *)String_val(sdata);
    osmk_pbf_sort_tags(
        sd, (uintptr_t)sdata_len, (const int32_t *)Caml_ba_data_val(soffs), (uintptr_t)ns,
        (const int32_t *)Caml_ba_data_val(offsets), (uintptr_t)n_entities,
        (int32_t *)Caml_ba_data_val(keys), (int32_t *)Caml_ba_data_val(vals),
        (uintptr_t)total);
  }
  return Val_unit;
}

value caml_osmk_pbf_sort_tags_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pbf_sort_tags(
      argv[0], Long_val(argv[1]), argv[2], Long_val(argv[3]), argv[4], Long_val(argv[5]),
      argv[6], argv[7], Long_val(argv[8]));
}

value caml_osmk_runs_of_int64(value src, intnat pos, intnat len, value values, value lengths)
{
  if (len > 0)
    osmk_runs_of_i64((const int64_t *)Caml_ba_data_val(src) + pos, (uintptr_t)len,
                     (int64_t *)Caml_ba_data_val(values),
                     (int64_t *)Caml_ba_data_val(lengths));
  return Val_unit;
}

value caml_osmk_runs_of_int64_byte(value src, value pos, value len, value values, value lengths)
{
  return caml_osmk_runs_of_int64(src, Long_val(pos), Long_val(len), values, lengths);
}

value caml_osmk_runs_of_int32(value src, intnat pos, intnat len, value values, value lengths)
{
  if (len > 0)
    osmk_runs_of_i32((const int32_t *)Caml_ba_data_val(src) + pos, (uintptr_t)len,
                     (int64_t *)Caml_ba_data_val(values),
                     (int64_t *)Caml_ba_data_val(lengths));
  return Val_unit;
}

value caml_osmk_runs_of_int32_byte(value src, value pos, value len, value values, value lengths)
{
  return caml_osmk_runs_of_int32(src, Long_val(pos), Long_val(len), values, lengths);
}

int64_t caml_osmk_ba_data_addr(value ba)
{
  return (int64_t)(uintptr_t)Caml_ba_data_val(ba);
}

value caml_osmk_ba_data_addr_byte(value ba)
{
  return caml_copy_int64(caml_osmk_ba_data_addr(ba));
}

value caml_osmk_gather_u64(value src, value rows, value dst, intnat dpos, intnat len,
                           intnat missing)
{
  if (len > 0)
    osmk_gather_u64((const uint64_t *)Caml_ba_data_val(src), (const int64_t *)Op_val(rows),
                    (uint64_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                    (uintptr_t)missing);
  return Val_unit;
}

value caml_osmk_gather_u64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_u64(argv[0], argv[1], argv[2], Long_val(argv[3]), Long_val(argv[4]),
                              Long_val(argv[5]));
}

value caml_osmk_gather_u32(value src, value rows, value dst, intnat dpos, intnat len,
                           intnat missing)
{
  if (len > 0)
    osmk_gather_u32((const uint32_t *)Caml_ba_data_val(src), (const int64_t *)Op_val(rows),
                    (uint32_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                    (uintptr_t)missing);
  return Val_unit;
}

value caml_osmk_gather_u32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_u32(argv[0], argv[1], argv[2], Long_val(argv[3]), Long_val(argv[4]),
                              Long_val(argv[5]));
}

value caml_osmk_gather_i32_to_i64(value src, value rows, value dst, intnat dpos, intnat len,
                                  intnat missing)
{
  if (len > 0)
    osmk_gather_i32_to_i64((const int32_t *)Caml_ba_data_val(src),
                           (const int64_t *)Op_val(rows),
                           (int64_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                           (uintptr_t)missing);
  return Val_unit;
}

value caml_osmk_gather_i32_to_i64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_i32_to_i64(argv[0], argv[1], argv[2], Long_val(argv[3]),
                                     Long_val(argv[4]), Long_val(argv[5]));
}

value caml_osmk_gather_bool(value src, value rows, value dst, intnat dpos, intnat len,
                            intnat missing)
{
  if (len > 0)
    osmk_gather_bool((const uint8_t *)Caml_ba_data_val(src), (const int64_t *)Op_val(rows),
                     (uint8_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                     (uintptr_t)missing);
  return Val_unit;
}

value caml_osmk_gather_bool_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_bool(argv[0], argv[1], argv[2], Long_val(argv[3]), Long_val(argv[4]),
                               Long_val(argv[5]));
}

intnat caml_osmk_gather_validity(value src, value rows, value dst, intnat dpos, intnat len,
                                 intnat missing)
{
  if (len == 0) return 0;
  return (intnat)osmk_gather_validity((const uint8_t *)Caml_ba_data_val(src),
                                      (const int64_t *)Op_val(rows),
                                      (uint8_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                                      (uintptr_t)missing);
}

value caml_osmk_gather_validity_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_gather_validity(argv[0], argv[1], argv[2], Long_val(argv[3]),
                                            Long_val(argv[4]), Long_val(argv[5])));
}

intnat caml_osmk_validity_from_rows(value rows, value dst, intnat dpos, intnat len)
{
  if (len == 0) return 0;
  return (intnat)osmk_validity_from_rows((const int64_t *)Op_val(rows),
                                         (uint8_t *)Caml_ba_data_val(dst) + dpos,
                                         (uintptr_t)len);
}

value caml_osmk_validity_from_rows_byte(value rows, value dst, value dpos, value len)
{
  return Val_long(
      caml_osmk_validity_from_rows(rows, dst, Long_val(dpos), Long_val(len)));
}

intnat caml_osmk_gather_list_offsets(value src_offs, value rows, value dst_offs, intnat dpos,
                                     intnat len, intnat missing)
{
  int64_t *doff = (int64_t *)Caml_ba_data_val(dst_offs) + dpos;
  if (len == 0) return (intnat)*doff;
  return (intnat)osmk_gather_list_offsets((const int64_t *)Caml_ba_data_val(src_offs),
                                          (const int64_t *)Op_val(rows), doff, (uintptr_t)len,
                                          (uintptr_t)missing);
}

value caml_osmk_gather_list_offsets_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_gather_list_offsets(argv[0], argv[1], argv[2], Long_val(argv[3]),
                                                Long_val(argv[4]), Long_val(argv[5])));
}

value caml_osmk_gather_list_u64(value src_offs, value src_vals, value rows, value dst,
                                intnat dpos, intnat len, intnat missing)
{
  if (len > 0)
    osmk_gather_list_u64((const int64_t *)Caml_ba_data_val(src_offs),
                         (const uint64_t *)Caml_ba_data_val(src_vals),
                         (const int64_t *)Op_val(rows),
                         (uint64_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                         (uintptr_t)missing);
  return Val_unit;
}

value caml_osmk_gather_list_u64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_list_u64(argv[0], argv[1], argv[2], argv[3], Long_val(argv[4]),
                                   Long_val(argv[5]), Long_val(argv[6]));
}

value caml_osmk_gather_list_u32(value src_offs, value src_vals, value rows, value dst,
                                intnat dpos, intnat len, intnat missing)
{
  if (len > 0)
    osmk_gather_list_u32((const int64_t *)Caml_ba_data_val(src_offs),
                         (const uint32_t *)Caml_ba_data_val(src_vals),
                         (const int64_t *)Op_val(rows),
                         (uint32_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                         (uintptr_t)missing);
  return Val_unit;
}

value caml_osmk_gather_list_u32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_list_u32(argv[0], argv[1], argv[2], argv[3], Long_val(argv[4]),
                                   Long_val(argv[5]), Long_val(argv[6]));
}

value caml_osmk_gather_list_i32_to_i64(value src_offs, value src_vals, value rows, value dst,
                                       intnat dpos, intnat len, intnat missing)
{
  if (len > 0)
    osmk_gather_list_i32_to_i64((const int64_t *)Caml_ba_data_val(src_offs),
                                (const int32_t *)Caml_ba_data_val(src_vals),
                                (const int64_t *)Op_val(rows),
                                (int64_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                                (uintptr_t)missing);
  return Val_unit;
}

value caml_osmk_gather_list_i32_to_i64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_list_i32_to_i64(argv[0], argv[1], argv[2], argv[3], Long_val(argv[4]),
                                          Long_val(argv[5]), Long_val(argv[6]));
}

value caml_osmk_gather_list_bool(value src_offs, value src_vals, value rows, value dst,
                                 intnat dpos, intnat len, intnat missing)
{
  if (len > 0)
    osmk_gather_list_bool((const int64_t *)Caml_ba_data_val(src_offs),
                          (const uint8_t *)Caml_ba_data_val(src_vals),
                          (const int64_t *)Op_val(rows),
                          (uint8_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len,
                          (uintptr_t)missing);
  return Val_unit;
}

value caml_osmk_gather_list_bool_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_list_bool(argv[0], argv[1], argv[2], argv[3], Long_val(argv[4]),
                                    Long_val(argv[5]), Long_val(argv[6]));
}

value caml_osmk_gather_chunks_u64(value ptrs, value ids, value offs, value dst, intnat len,
                                  intnat nulls)
{
  if (len > 0)
    osmk_gather_chunks_u64((const uintptr_t *)Caml_ba_data_val(ptrs),
                           (const int64_t *)Op_val(ids), (const int64_t *)Op_val(offs),
                           (uint64_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                           (uintptr_t)nulls);
  return Val_unit;
}

value caml_osmk_gather_chunks_u64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_chunks_u64(argv[0], argv[1], argv[2], argv[3], Long_val(argv[4]),
                                     Long_val(argv[5]));
}

value caml_osmk_gather_chunks_u32(value ptrs, value ids, value offs, value dst, intnat len,
                                  intnat nulls)
{
  if (len > 0)
    osmk_gather_chunks_u32((const uintptr_t *)Caml_ba_data_val(ptrs),
                           (const int64_t *)Op_val(ids), (const int64_t *)Op_val(offs),
                           (uint32_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                           (uintptr_t)nulls);
  return Val_unit;
}

value caml_osmk_gather_chunks_u32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_chunks_u32(argv[0], argv[1], argv[2], argv[3], Long_val(argv[4]),
                                     Long_val(argv[5]));
}

value caml_osmk_gather_chunks_bool(value ptrs, value ids, value offs, value dst, intnat len,
                                   intnat nulls)
{
  if (len > 0)
    osmk_gather_chunks_bool((const uintptr_t *)Caml_ba_data_val(ptrs),
                            (const int64_t *)Op_val(ids), (const int64_t *)Op_val(offs),
                            (uint8_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                            (uintptr_t)nulls);
  return Val_unit;
}

value caml_osmk_gather_chunks_bool_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_chunks_bool(argv[0], argv[1], argv[2], argv[3], Long_val(argv[4]),
                                      Long_val(argv[5]));
}

value caml_osmk_gather_chunks_int_mixed(value ptrs, value is64, value ids, value offs,
                                        value dst, intnat len, intnat nulls)
{
  if (len > 0)
    osmk_gather_chunks_int_mixed((const uintptr_t *)Caml_ba_data_val(ptrs),
                                 (const uint8_t *)Caml_ba_data_val(is64),
                                 (const int64_t *)Op_val(ids), (const int64_t *)Op_val(offs),
                                 (int64_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                                 (uintptr_t)nulls);
  return Val_unit;
}

value caml_osmk_gather_chunks_int_mixed_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_chunks_int_mixed(argv[0], argv[1], argv[2], argv[3], argv[4],
                                           Long_val(argv[5]), Long_val(argv[6]));
}

intnat caml_osmk_gather_chunks_validity(value val_ptrs, value ids, value offs, value dst,
                                        intnat len, intnat nulls)
{
  if (len == 0) return 0;
  return (intnat)osmk_gather_chunks_validity((const uintptr_t *)Caml_ba_data_val(val_ptrs),
                                             (const int64_t *)Op_val(ids),
                                             (const int64_t *)Op_val(offs),
                                             (uint8_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                                             (uintptr_t)nulls);
}

value caml_osmk_gather_chunks_validity_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_gather_chunks_validity(argv[0], argv[1], argv[2], argv[3],
                                                   Long_val(argv[4]), Long_val(argv[5])));
}

intnat caml_osmk_build_list_offsets_chunks(value off_ptrs, value val_ptrs, intnat no_validity,
                                           value ids, value offs, value dst_offs, intnat len,
                                           intnat nulls)
{
  int64_t *doff = (int64_t *)Caml_ba_data_val(dst_offs);
  if (len == 0) {
    *doff = 0;
    return 0;
  }
  return (intnat)osmk_build_list_offsets_chunks(
      (const uintptr_t *)Caml_ba_data_val(off_ptrs),
      (const uintptr_t *)Caml_ba_data_val(val_ptrs), (uintptr_t)no_validity,
      (const int64_t *)Op_val(ids), (const int64_t *)Op_val(offs), doff, (uintptr_t)len,
      (uintptr_t)nulls);
}

value caml_osmk_build_list_offsets_chunks_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_build_list_offsets_chunks(
      argv[0], argv[1], Long_val(argv[2]), argv[3], argv[4], argv[5], Long_val(argv[6]),
      Long_val(argv[7])));
}

value caml_osmk_gather_list_chunks_u32(value off_ptrs, value data_ptrs, value val_ptrs,
                                       intnat no_validity, value ids, value offs, value dst,
                                       intnat len, intnat nulls)
{
  if (len > 0)
    osmk_gather_list_chunks_u32((const uintptr_t *)Caml_ba_data_val(off_ptrs),
                                (const uintptr_t *)Caml_ba_data_val(data_ptrs),
                                (const uintptr_t *)Caml_ba_data_val(val_ptrs),
                                (uintptr_t)no_validity, (const int64_t *)Op_val(ids),
                                (const int64_t *)Op_val(offs),
                                (uint32_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                                (uintptr_t)nulls);
  return Val_unit;
}

value caml_osmk_gather_list_chunks_u32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_list_chunks_u32(argv[0], argv[1], argv[2], Long_val(argv[3]),
                                          argv[4], argv[5], argv[6], Long_val(argv[7]),
                                          Long_val(argv[8]));
}

value caml_osmk_gather_list_chunks_u64(value off_ptrs, value data_ptrs, value val_ptrs,
                                       intnat no_validity, value ids, value offs, value dst,
                                       intnat len, intnat nulls)
{
  if (len > 0)
    osmk_gather_list_chunks_u64((const uintptr_t *)Caml_ba_data_val(off_ptrs),
                                (const uintptr_t *)Caml_ba_data_val(data_ptrs),
                                (const uintptr_t *)Caml_ba_data_val(val_ptrs),
                                (uintptr_t)no_validity, (const int64_t *)Op_val(ids),
                                (const int64_t *)Op_val(offs),
                                (uint64_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                                (uintptr_t)nulls);
  return Val_unit;
}

value caml_osmk_gather_list_chunks_u64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_list_chunks_u64(argv[0], argv[1], argv[2], Long_val(argv[3]),
                                          argv[4], argv[5], argv[6], Long_val(argv[7]),
                                          Long_val(argv[8]));
}

value caml_osmk_gather_list_chunks_int_mixed(value off_ptrs, value data_ptrs, value is64,
                                             value val_ptrs, intnat no_validity, value ids,
                                             value offs, value dst, intnat len, intnat nulls)
{
  if (len > 0)
    osmk_gather_list_chunks_int_mixed((const uintptr_t *)Caml_ba_data_val(off_ptrs),
                                      (const uintptr_t *)Caml_ba_data_val(data_ptrs),
                                      (const uint8_t *)Caml_ba_data_val(is64),
                                      (const uintptr_t *)Caml_ba_data_val(val_ptrs),
                                      (uintptr_t)no_validity, (const int64_t *)Op_val(ids),
                                      (const int64_t *)Op_val(offs),
                                      (int64_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                                      (uintptr_t)nulls);
  return Val_unit;
}

value caml_osmk_gather_list_chunks_int_mixed_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_list_chunks_int_mixed(
      argv[0], argv[1], argv[2], argv[3], Long_val(argv[4]), argv[5], argv[6], argv[7],
      Long_val(argv[8]), Long_val(argv[9]));
}

value caml_osmk_gather_list_chunks_bool(value off_ptrs, value data_ptrs, value val_ptrs,
                                        intnat no_validity, value ids, value offs, value dst,
                                        intnat len, intnat nulls)
{
  if (len > 0)
    osmk_gather_list_chunks_bool((const uintptr_t *)Caml_ba_data_val(off_ptrs),
                                 (const uintptr_t *)Caml_ba_data_val(data_ptrs),
                                 (const uintptr_t *)Caml_ba_data_val(val_ptrs),
                                 (uintptr_t)no_validity, (const int64_t *)Op_val(ids),
                                 (const int64_t *)Op_val(offs),
                                 (uint8_t *)Caml_ba_data_val(dst), (uintptr_t)len,
                                 (uintptr_t)nulls);
  return Val_unit;
}

value caml_osmk_gather_list_chunks_bool_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_gather_list_chunks_bool(argv[0], argv[1], argv[2], Long_val(argv[3]),
                                           argv[4], argv[5], argv[6], Long_val(argv[7]),
                                           Long_val(argv[8]));
}

value caml_osmk_page_plan_i64(value src, intnat pos, intnat len, intnat runs_allowed,
                              value frame_bases, value frame_widths, value delta_bases,
                              value delta_widths, value stats)
{
  const int64_t *sp = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(src) + pos;
  int64_t *fb = (len == 0) ? NULL : (int64_t *)Caml_ba_data_val(frame_bases);
  uint8_t *fw = (len == 0) ? NULL : (uint8_t *)Caml_ba_data_val(frame_widths);
  int64_t *db = (len <= 1) ? NULL : (int64_t *)Caml_ba_data_val(delta_bases);
  uint8_t *dw = (len <= 1) ? NULL : (uint8_t *)Caml_ba_data_val(delta_widths);
  osmk_page_plan_i64(sp, (uintptr_t)len, (uintptr_t)runs_allowed, fb, fw, db, dw,
                     (int64_t *)Caml_ba_data_val(stats));
  return Val_unit;
}

value caml_osmk_page_plan_i64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_page_plan_i64(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                 Long_val(argv[3]), argv[4], argv[5], argv[6], argv[7],
                                 argv[8]);
}

value caml_osmk_page_plan_i32(value src, intnat pos, intnat len, intnat runs_allowed,
                              value frame_bases, value frame_widths, value delta_bases,
                              value delta_widths, value stats)
{
  const int32_t *sp = (len == 0) ? NULL : (const int32_t *)Caml_ba_data_val(src) + pos;
  int64_t *fb = (len == 0) ? NULL : (int64_t *)Caml_ba_data_val(frame_bases);
  uint8_t *fw = (len == 0) ? NULL : (uint8_t *)Caml_ba_data_val(frame_widths);
  int64_t *db = (len <= 1) ? NULL : (int64_t *)Caml_ba_data_val(delta_bases);
  uint8_t *dw = (len <= 1) ? NULL : (uint8_t *)Caml_ba_data_val(delta_widths);
  osmk_page_plan_i32(sp, (uintptr_t)len, (uintptr_t)runs_allowed, fb, fw, db, dw,
                     (int64_t *)Caml_ba_data_val(stats));
  return Val_unit;
}

value caml_osmk_page_plan_i32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_page_plan_i32(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                 Long_val(argv[3]), argv[4], argv[5], argv[6], argv[7],
                                 argv[8]);
}

value caml_osmk_pack_frame_plan_i64(value src, intnat pos, intnat len, value bases,
                                    value widths, value words, intnat dst)
{
  const int64_t *sp = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(src) + pos;
  const int64_t *bp = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(bases);
  const uint8_t *wp = (len == 0) ? NULL : (const uint8_t *)Caml_ba_data_val(widths);
  osmk_pack_frame_plan_i64(sp, (uintptr_t)len, bp, wp,
                           (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_frame_plan_i64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_frame_plan_i64(argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3],
                                       argv[4], argv[5], Long_val(argv[6]));
}

value caml_osmk_pack_delta_plan_i64(value src, intnat pos, intnat len, value bases,
                                    value widths, value words, intnat dst)
{
  const int64_t *bp = (len <= 1) ? NULL : (const int64_t *)Caml_ba_data_val(bases);
  const uint8_t *wp = (len <= 1) ? NULL : (const uint8_t *)Caml_ba_data_val(widths);
  osmk_pack_delta_plan_i64((const int64_t *)Caml_ba_data_val(src) + pos, (uintptr_t)len, bp,
                           wp, (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_delta_plan_i64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_delta_plan_i64(argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3],
                                       argv[4], argv[5], Long_val(argv[6]));
}

value caml_osmk_pack_frame_plan_i32(value src, intnat pos, intnat len, value bases,
                                    value widths, value words, intnat dst)
{
  const int32_t *sp = (len == 0) ? NULL : (const int32_t *)Caml_ba_data_val(src) + pos;
  const int64_t *bp = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(bases);
  const uint8_t *wp = (len == 0) ? NULL : (const uint8_t *)Caml_ba_data_val(widths);
  osmk_pack_frame_plan_i32(sp, (uintptr_t)len, bp, wp,
                           (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_frame_plan_i32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_frame_plan_i32(argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3],
                                       argv[4], argv[5], Long_val(argv[6]));
}

value caml_osmk_pack_delta_plan_i32(value src, intnat pos, intnat len, value bases,
                                    value widths, value words, intnat dst)
{
  const int64_t *bp = (len <= 1) ? NULL : (const int64_t *)Caml_ba_data_val(bases);
  const uint8_t *wp = (len <= 1) ? NULL : (const uint8_t *)Caml_ba_data_val(widths);
  osmk_pack_delta_plan_i32((const int32_t *)Caml_ba_data_val(src) + pos, (uintptr_t)len, bp,
                           wp, (uint64_t *)Caml_ba_data_val(words) + dst);
  return Val_unit;
}

value caml_osmk_pack_delta_plan_i32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_delta_plan_i32(argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3],
                                       argv[4], argv[5], Long_val(argv[6]));
}

intnat caml_osmk_decode_blocks_i64(value words, intnat pos, intnat stop, value out,
                                   intnat dst, intnat count)
{
  if (count == 0) return pos;
  return (intnat)osmk_decode_blocks_i64((const uint64_t *)Caml_ba_data_val(words),
                                        (uintptr_t)pos, (uintptr_t)stop,
                                        (int64_t *)Caml_ba_data_val(out) + dst,
                                        (uintptr_t)count);
}

value caml_osmk_decode_blocks_i64_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_decode_blocks_i64(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                              argv[3], Long_val(argv[4]), Long_val(argv[5])));
}

intnat caml_osmk_decode_blocks_i32(value words, intnat pos, intnat stop, value out,
                                   intnat dst, intnat count)
{
  if (count == 0) return pos;
  return (intnat)osmk_decode_blocks_i32((const uint64_t *)Caml_ba_data_val(words),
                                        (uintptr_t)pos, (uintptr_t)stop,
                                        (int32_t *)Caml_ba_data_val(out) + dst,
                                        (uintptr_t)count);
}

value caml_osmk_decode_blocks_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_decode_blocks_i32(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                              argv[3], Long_val(argv[4]), Long_val(argv[5])));
}

intnat caml_osmk_decode_delta_blocks_i32_checked(value words, intnat pos, intnat stop,
                                                 intnat acc, value out, intnat dst,
                                                 intnat count)
{
  if (count == 0) return pos;
  return (intnat)osmk_decode_delta_blocks_i32_checked(
      (const uint64_t *)Caml_ba_data_val(words), (uintptr_t)pos, (uintptr_t)stop, (int64_t)acc,
      (int32_t *)Caml_ba_data_val(out) + dst, (uintptr_t)count);
}

value caml_osmk_decode_delta_blocks_i32_checked_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_decode_delta_blocks_i32_checked(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), Long_val(argv[3]), argv[4],
      Long_val(argv[5]), Long_val(argv[6])));
}

intnat caml_osmk_dict_probe_string(value base_data, value base_ends, intnat base_n,
                                   value tail_data, value tail_ends, value slots, value s)
{
  const uint8_t *bd = (base_n == 0 || Caml_ba_array_val(base_data)->dim[0] == 0)
                          ? NULL
                          : (const uint8_t *)Caml_ba_data_val(base_data);
  const int64_t *be = (base_n == 0) ? NULL : (const int64_t *)Caml_ba_data_val(base_ends);
  const uint8_t *td = (Caml_ba_array_val(tail_data)->dim[0] == 0)
                          ? NULL
                          : (const uint8_t *)Caml_ba_data_val(tail_data);
  const int64_t *te = (Caml_ba_array_val(tail_ends)->dim[0] == 0)
                          ? NULL
                          : (const int64_t *)Caml_ba_data_val(tail_ends);
  intnat slots_len = Caml_ba_array_val(slots)->dim[0];
  intnat s_len = caml_string_length(s);
  return (intnat)osmk_dict_probe_string(bd, be, (uintptr_t)base_n, td, te,
                                        (const int32_t *)Caml_ba_data_val(slots),
                                        (uintptr_t)slots_len, (const uint8_t *)String_val(s),
                                        (uintptr_t)s_len);
}

value caml_osmk_dict_probe_string_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_dict_probe_string(argv[0], argv[1], Long_val(argv[2]), argv[3],
                                               argv[4], argv[5], argv[6]));
}

intnat caml_osmk_dict_probe_chars(value base_data, value base_ends, intnat base_n,
                                  value tail_data, value tail_ends, value slots,
                                  value src_data, intnat src_pos, intnat src_len)
{
  const uint8_t *bd = (base_n == 0 || Caml_ba_array_val(base_data)->dim[0] == 0)
                          ? NULL
                          : (const uint8_t *)Caml_ba_data_val(base_data);
  const int64_t *be = (base_n == 0) ? NULL : (const int64_t *)Caml_ba_data_val(base_ends);
  const uint8_t *td = (Caml_ba_array_val(tail_data)->dim[0] == 0)
                          ? NULL
                          : (const uint8_t *)Caml_ba_data_val(tail_data);
  const int64_t *te = (Caml_ba_array_val(tail_ends)->dim[0] == 0)
                          ? NULL
                          : (const int64_t *)Caml_ba_data_val(tail_ends);
  intnat slots_len = Caml_ba_array_val(slots)->dim[0];
  const uint8_t *sp = (src_len == 0 || Caml_ba_array_val(src_data)->dim[0] == 0)
                          ? NULL
                          : (const uint8_t *)Caml_ba_data_val(src_data) + src_pos;
  return (intnat)osmk_dict_probe_string(bd, be, (uintptr_t)base_n, td, te,
                                        (const int32_t *)Caml_ba_data_val(slots),
                                        (uintptr_t)slots_len, sp, (uintptr_t)src_len);
}

value caml_osmk_dict_probe_chars_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_dict_probe_chars(argv[0], argv[1], Long_val(argv[2]), argv[3],
                                              argv[4], argv[5], argv[6], Long_val(argv[7]),
                                              Long_val(argv[8])));
}

value caml_osmk_blit_string_to_chars(value s, value dst, intnat dpos)
{
  intnat n = caml_string_length(s);
  if (n > 0)
    memcpy((uint8_t *)Caml_ba_data_val(dst) + dpos, String_val(s), (size_t)n);
  return Val_unit;
}

value caml_osmk_blit_string_to_chars_byte(value s, value dst, value dpos)
{
  return caml_osmk_blit_string_to_chars(s, dst, Long_val(dpos));
}

intnat caml_osmk_compare_chars(value b1, intnat o1, intnat n1, value b2, intnat o2, intnat n2)
{
  intnat n = (n1 < n2) ? n1 : n2;
  if (n > 0) {
    int c = memcmp((const uint8_t *)Caml_ba_data_val(b1) + o1,
                   (const uint8_t *)Caml_ba_data_val(b2) + o2, (size_t)n);
    if (c != 0) return (c < 0) ? -1 : 1;
  }
  return (n1 < n2) ? -1 : ((n1 > n2) ? 1 : 0);
}

value caml_osmk_compare_chars_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_compare_chars(argv[0], Long_val(argv[1]), Long_val(argv[2]),
                                          argv[3], Long_val(argv[4]), Long_val(argv[5])));
}

value caml_osmk_expand_owners(value ids, value offsets, intnat n, value owner)
{
  if (n > 0)
    osmk_expand_owners((const int64_t *)Caml_ba_data_val(ids),
                       (const int32_t *)Caml_ba_data_val(offsets), (uintptr_t)n,
                       (int64_t *)Caml_ba_data_val(owner));
  return Val_unit;
}

value caml_osmk_expand_owners_byte(value ids, value offsets, value n, value owner)
{
  return caml_osmk_expand_owners(ids, offsets, Long_val(n), owner);
}

value caml_osmk_expand_owners_seq(value ids, value offsets, intnat n, value owner, value seq)
{
  if (n > 0)
    osmk_expand_owners_seq((const int64_t *)Caml_ba_data_val(ids),
                           (const int32_t *)Caml_ba_data_val(offsets), (uintptr_t)n,
                           (int64_t *)Caml_ba_data_val(owner),
                           (int32_t *)Caml_ba_data_val(seq));
  return Val_unit;
}

value caml_osmk_expand_owners_seq_byte(value ids, value offsets, value n, value owner, value seq)
{
  return caml_osmk_expand_owners_seq(ids, offsets, Long_val(n), owner, seq);
}

static inline const void *opt_ba_data(value opt)
{
  return Is_long(opt) ? NULL : Caml_ba_data_val(Field(opt, 0));
}

intnat caml_osmk_bool_logic(intnat is_and, value px, value vx_opt, value py, value vy_opt,
                            value out, value valid_out_opt, intnat len)
{
  if (len == 0) return 0;
  return (intnat)osmk_bool_logic((uintptr_t)is_and, (const uint8_t *)Caml_ba_data_val(px),
                                 (const uint8_t *)opt_ba_data(vx_opt),
                                 (const uint8_t *)Caml_ba_data_val(py),
                                 (const uint8_t *)opt_ba_data(vy_opt),
                                 (uint8_t *)Caml_ba_data_val(out),
                                 (uint8_t *)opt_ba_data(valid_out_opt), (uintptr_t)len);
}

value caml_osmk_bool_logic_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_bool_logic(Long_val(argv[0]), argv[1], argv[2], argv[3], argv[4],
                                       argv[5], argv[6], Long_val(argv[7])));
}

value caml_osmk_eq_i32_const(value src, intnat len, intnat k, intnat equal, value out)
{
  if (len > 0)
    osmk_eq_i32_const((const int32_t *)Caml_ba_data_val(src), (uintptr_t)len, (int32_t)k,
                      (uintptr_t)equal, (uint8_t *)Caml_ba_data_val(out));
  return Val_unit;
}

value caml_osmk_eq_i32_const_byte(value src, value len, value k, value equal, value out)
{
  return caml_osmk_eq_i32_const(src, Long_val(len), Long_val(k), Long_val(equal), out);
}

intnat caml_osmk_filter_indices(value cond, value valid_opt, value sel_opt, intnat len,
                                value out_sel)
{
  if (len == 0) return 0;
  return (intnat)osmk_filter_indices((const uint8_t *)Caml_ba_data_val(cond),
                                     (const uint8_t *)opt_ba_data(valid_opt),
                                     (const int32_t *)opt_ba_data(sel_opt), (uintptr_t)len,
                                     (int32_t *)Caml_ba_data_val(out_sel));
}

value caml_osmk_filter_indices_byte(value cond, value valid_opt, value sel_opt, value len,
                                    value out_sel)
{
  return Val_long(
      caml_osmk_filter_indices(cond, valid_opt, sel_opt, Long_val(len), out_sel));
}

value caml_osmk_partition_keys_i64(value keys, value valid_opt, intnat len, value lower,
                                   intnat parts, value part_ids, value counts)
{
  if (len > 0 && parts > 0)
    osmk_partition_keys_i64((const int64_t *)Caml_ba_data_val(keys),
                            (const uint8_t *)opt_ba_data(valid_opt), (uintptr_t)len,
                            (const int64_t *)Caml_ba_data_val(lower), (uintptr_t)parts,
                            (int32_t *)Caml_ba_data_val(part_ids),
                            (int32_t *)Caml_ba_data_val(counts));
  return Val_unit;
}

value caml_osmk_partition_keys_i64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_partition_keys_i64(argv[0], argv[1], Long_val(argv[2]), argv[3],
                                      Long_val(argv[4]), argv[5], argv[6]);
}

value caml_osmk_partition_keys_i32(value keys, value valid_opt, intnat len, value lower,
                                   intnat parts, value part_ids, value counts)
{
  if (len > 0 && parts > 0)
    osmk_partition_keys_i32((const int32_t *)Caml_ba_data_val(keys),
                            (const uint8_t *)opt_ba_data(valid_opt), (uintptr_t)len,
                            (const int64_t *)Caml_ba_data_val(lower), (uintptr_t)parts,
                            (int32_t *)Caml_ba_data_val(part_ids),
                            (int32_t *)Caml_ba_data_val(counts));
  return Val_unit;
}

value caml_osmk_partition_keys_i32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_partition_keys_i32(argv[0], argv[1], Long_val(argv[2]), argv[3],
                                      Long_val(argv[4]), argv[5], argv[6]);
}

intnat caml_osmk_window_index(value starts, intnat len, intnat init_counter, value out)
{
  if (len == 0) return init_counter;
  return (intnat)osmk_window_index((const uint8_t *)Caml_ba_data_val(starts), (uintptr_t)len,
                                   (int64_t)init_counter, (int64_t *)Caml_ba_data_val(out));
}

value caml_osmk_window_index_byte(value starts, value len, value init_counter, value out)
{
  return Val_long(
      caml_osmk_window_index(starts, Long_val(len), Long_val(init_counter), out));
}

intnat caml_osmk_window_running_count(value starts, value cond, value valid_opt, intnat len,
                                      intnat init_acc, intnat exclusive, value out)
{
  if (len == 0) return init_acc;
  return (intnat)osmk_window_running_count((const uint8_t *)Caml_ba_data_val(starts),
                                           (const uint8_t *)Caml_ba_data_val(cond),
                                           (const uint8_t *)opt_ba_data(valid_opt),
                                           (uintptr_t)len, (int64_t)init_acc,
                                           (uintptr_t)exclusive,
                                           (int64_t *)Caml_ba_data_val(out));
}

value caml_osmk_window_running_count_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_window_running_count(argv[0], argv[1], argv[2], Long_val(argv[3]),
                                                 Long_val(argv[4]), Long_val(argv[5]),
                                                 argv[6]));
}

value caml_osmk_window_has_peers(value starts, intnat len, intnat last_ends, value out)
{
  if (len > 0)
    osmk_window_has_peers((const uint8_t *)Caml_ba_data_val(starts), (uintptr_t)len,
                          (uintptr_t)last_ends, (uint8_t *)Caml_ba_data_val(out));
  return Val_unit;
}

value caml_osmk_window_has_peers_byte(value starts, value len, value last_ends, value out)
{
  return caml_osmk_window_has_peers(starts, Long_val(len), Long_val(last_ends), out);
}

intnat caml_osmk_window_lag_validity(value starts, value a_val_opt, intnat len, value out)
{
  if (len <= 1) return 0;
  return (intnat)osmk_window_lag_validity((const uint8_t *)Caml_ba_data_val(starts),
                                          (const uint8_t *)opt_ba_data(a_val_opt),
                                          (uintptr_t)len, (uint8_t *)Caml_ba_data_val(out));
}

value caml_osmk_window_lag_validity_byte(value starts, value a_val_opt, value len, value out)
{
  return Val_long(caml_osmk_window_lag_validity(starts, a_val_opt, Long_val(len), out));
}

intnat caml_osmk_window_lead_validity(value starts, value a_val_opt, intnat len, value out)
{
  if (len <= 1) return 0;
  return (intnat)osmk_window_lead_validity((const uint8_t *)Caml_ba_data_val(starts),
                                           (const uint8_t *)opt_ba_data(a_val_opt),
                                           (uintptr_t)len, (uint8_t *)Caml_ba_data_val(out));
}

value caml_osmk_window_lead_validity_byte(value starts, value a_val_opt, value len, value out)
{
  return Val_long(caml_osmk_window_lead_validity(starts, a_val_opt, Long_val(len), out));
}

value caml_osmk_window_lag_u64(value starts, value src, intnat len, value dst)
{
  if (len > 1)
    osmk_window_lag_u64((const uint8_t *)Caml_ba_data_val(starts),
                        (const uint64_t *)Caml_ba_data_val(src), (uintptr_t)len,
                        (uint64_t *)Caml_ba_data_val(dst));
  return Val_unit;
}

value caml_osmk_window_lag_u64_byte(value starts, value src, value len, value dst)
{
  return caml_osmk_window_lag_u64(starts, src, Long_val(len), dst);
}

value caml_osmk_window_lag_u32(value starts, value src, intnat len, value dst)
{
  if (len > 1)
    osmk_window_lag_u32((const uint8_t *)Caml_ba_data_val(starts),
                        (const uint32_t *)Caml_ba_data_val(src), (uintptr_t)len,
                        (uint32_t *)Caml_ba_data_val(dst));
  return Val_unit;
}

value caml_osmk_window_lag_u32_byte(value starts, value src, value len, value dst)
{
  return caml_osmk_window_lag_u32(starts, src, Long_val(len), dst);
}

value caml_osmk_window_lead_u64(value starts, value src, intnat len, value dst)
{
  if (len > 1)
    osmk_window_lead_u64((const uint8_t *)Caml_ba_data_val(starts),
                         (const uint64_t *)Caml_ba_data_val(src), (uintptr_t)len,
                         (uint64_t *)Caml_ba_data_val(dst));
  return Val_unit;
}

value caml_osmk_window_lead_u64_byte(value starts, value src, value len, value dst)
{
  return caml_osmk_window_lead_u64(starts, src, Long_val(len), dst);
}

value caml_osmk_window_lead_u32(value starts, value src, intnat len, value dst)
{
  if (len > 1)
    osmk_window_lead_u32((const uint8_t *)Caml_ba_data_val(starts),
                         (const uint32_t *)Caml_ba_data_val(src), (uintptr_t)len,
                         (uint32_t *)Caml_ba_data_val(dst));
  return Val_unit;
}

value caml_osmk_window_lead_u32_byte(value starts, value src, value len, value dst)
{
  return caml_osmk_window_lead_u32(starts, src, Long_val(len), dst);
}

intnat caml_osmk_frame_blocks_fit_i32(value words, intnat pos, intnat stop, intnat count)
{
  if (count == 0) return 1;
  return (intnat)osmk_frame_blocks_fit_i32((const uint64_t *)Caml_ba_data_val(words),
                                           (uintptr_t)pos, (uintptr_t)stop, (uintptr_t)count);
}

value caml_osmk_frame_blocks_fit_i32_byte(value words, value pos, value stop, value count)
{
  return Val_long(
      caml_osmk_frame_blocks_fit_i32(words, Long_val(pos), Long_val(stop), Long_val(count)));
}

intnat caml_osmk_rle_expand_i64(value values, value lengths, intnat r, value out, intnat dst,
                                intnat n)
{
  const int64_t *vp = (r > 0) ? (const int64_t *)Caml_ba_data_val(values) : NULL;
  const int64_t *lp = (r > 0) ? (const int64_t *)Caml_ba_data_val(lengths) : NULL;
  int64_t *op = (n > 0) ? (int64_t *)Caml_ba_data_val(out) + dst : NULL;
  return (intnat)osmk_rle_expand_i64(vp, lp, (uintptr_t)r, op, (uintptr_t)n);
}

value caml_osmk_rle_expand_i64_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_rle_expand_i64(argv[0], argv[1], Long_val(argv[2]), argv[3],
                                           Long_val(argv[4]), Long_val(argv[5])));
}

intnat caml_osmk_rle_expand_i32(value values, value lengths, intnat r, value out, intnat dst,
                                intnat n)
{
  const int64_t *vp = (r > 0) ? (const int64_t *)Caml_ba_data_val(values) : NULL;
  const int64_t *lp = (r > 0) ? (const int64_t *)Caml_ba_data_val(lengths) : NULL;
  int32_t *op = (n > 0) ? (int32_t *)Caml_ba_data_val(out) + dst : NULL;
  return (intnat)osmk_rle_expand_i32(vp, lp, (uintptr_t)r, op, (uintptr_t)n);
}

value caml_osmk_rle_expand_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_rle_expand_i32(argv[0], argv[1], Long_val(argv[2]), argv[3],
                                           Long_val(argv[4]), Long_val(argv[5])));
}

value caml_osmk_slice_i32_to_int_array(value ba, value pos_v, value len_v)
{
  CAMLparam1(ba);
  CAMLlocal1(res);
  intnat pos = Long_val(pos_v);
  intnat len = Long_val(len_v);
  if (len == 0) CAMLreturn(Atom(0));
  res = caml_alloc((mlsize_t)len, 0);
  osmk_copy_i32_to_tagged_ints((const int32_t *)Caml_ba_data_val(ba) + pos,
                               (int64_t *)Op_val(res), (uintptr_t)len);
  CAMLreturn(res);
}

value caml_osmk_slice_i64_to_int_array(value ba, value pos_v, value len_v)
{
  CAMLparam1(ba);
  CAMLlocal1(res);
  intnat pos = Long_val(pos_v);
  intnat len = Long_val(len_v);
  if (len == 0) CAMLreturn(Atom(0));
  res = caml_alloc((mlsize_t)len, 0);
  osmk_copy_i64_to_tagged_ints((const int64_t *)Caml_ba_data_val(ba) + pos,
                               (int64_t *)Op_val(res), (uintptr_t)len);
  CAMLreturn(res);
}

intnat caml_osmk_try_copy_int_array_to_i32(value arr, intnat pos, value dst, intnat dpos, intnat len)
{
  if (len == 0) return 0;
  return (intnat)osmk_try_copy_tagged_ints_to_i32(
      (const int64_t *)Op_val(arr) + pos, (int32_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len);
}

value caml_osmk_try_copy_int_array_to_i32_byte(value arr, value pos, value dst, value dpos,
                                               value len)
{
  return Val_long(caml_osmk_try_copy_int_array_to_i32(arr, Long_val(pos), dst, Long_val(dpos),
                                                      Long_val(len)));
}

value caml_osmk_copy_int_array_to_i64(value arr, intnat pos, value dst, intnat dpos, intnat len)
{
  if (len > 0)
    osmk_copy_tagged_ints_to_i64((const int64_t *)Op_val(arr) + pos,
                                 (int64_t *)Caml_ba_data_val(dst) + dpos, (uintptr_t)len);
  return Val_unit;
}

value caml_osmk_copy_int_array_to_i64_byte(value arr, value pos, value dst, value dpos, value len)
{
  return caml_osmk_copy_int_array_to_i64(arr, Long_val(pos), dst, Long_val(dpos), Long_val(len));
}

intnat caml_osmk_hilbert_key(intnat order, intnat x, intnat y)
{
  return (intnat)osmk_hilbert_key((uint32_t)order, (uint32_t)x, (uint32_t)y);
}

value caml_osmk_hilbert_key_byte(value order, value x, value y)
{
  return Val_long(caml_osmk_hilbert_key(Long_val(order), Long_val(x), Long_val(y)));
}

intnat caml_osmk_hilbert_of_lon_lat_i32_batch(value lons, value lats, value dst, intnat len)
{
  if (len == 0) return 1;
  return (intnat)osmk_hilbert_of_lon_lat_i32_batch(
      (const int32_t *)Caml_ba_data_val(lons), (const int32_t *)Caml_ba_data_val(lats),
      (int64_t *)Caml_ba_data_val(dst), (uintptr_t)len);
}

value caml_osmk_hilbert_of_lon_lat_i32_batch_byte(value lons, value lats, value dst, value len)
{
  return Val_long(caml_osmk_hilbert_of_lon_lat_i32_batch(lons, lats, dst, Long_val(len)));
}

intnat caml_osmk_hilbert_of_lon_lat_i64_batch(value lons, value lats, value dst, intnat len)
{
  if (len == 0) return 1;
  return (intnat)osmk_hilbert_of_lon_lat_i64_batch(
      (const int64_t *)Caml_ba_data_val(lons), (const int64_t *)Caml_ba_data_val(lats),
      (int64_t *)Caml_ba_data_val(dst), (uintptr_t)len);
}

value caml_osmk_hilbert_of_lon_lat_i64_batch_byte(value lons, value lats, value dst, value len)
{
  return Val_long(caml_osmk_hilbert_of_lon_lat_i64_batch(lons, lats, dst, Long_val(len)));
}

static inline int cmp_caml_strings(value s1, value s2)
{
  mlsize_t n1 = caml_string_length(s1);
  mlsize_t n2 = caml_string_length(s2);
  mlsize_t m = n1 < n2 ? n1 : n2;
  int c = m > 0 ? memcmp(String_val(s1), String_val(s2), m) : 0;
  if (c != 0) return c;
  return (n1 < n2) ? -1 : (n1 > n2) ? 1 : 0;
}

intnat caml_osmk_check_sorted_i64_small_dict(
    value x0_ba, value codes_ba, value small_tail, intnat tail_size,
    intnat pos, intnat len, intnat strict)
{
  if (len <= 1) return 0;
  const int64_t *x0 = (const int64_t *)Caml_ba_data_val(x0_ba) + pos;
  const int32_t *codes = (const int32_t *)Caml_ba_data_val(codes_ba) + pos;
  int64_t p0 = x0[0];
  int32_t p1 = codes[0];
  for (intnat i = 1; i < len; i++) {
    int64_t c0 = x0[i];
    int32_t c1 = codes[i];
    if (c0 < p0) return i;
    if (c0 == p0) {
      if (c1 == p1) {
        if (strict) return -i;
      } else {
        if (p1 < 0 || p1 >= tail_size || c1 < 0 || c1 >= tail_size) return -(len + 1);
        int cmp = cmp_caml_strings(Field(small_tail, p1), Field(small_tail, c1));
        if (cmp > 0) return i;
        if (strict && cmp == 0) return -i;
      }
    }
    p0 = c0;
    p1 = c1;
  }
  return 0;
}

value caml_osmk_check_sorted_i64_small_dict_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_check_sorted_i64_small_dict(
      argv[0], argv[1], argv[2], Long_val(argv[3]), Long_val(argv[4]),
      Long_val(argv[5]), Long_val(argv[6])));
}

intnat caml_osmk_check_sorted_i32_small_dict(
    value x0_ba, value codes_ba, value small_tail, intnat tail_size,
    intnat pos, intnat len, intnat strict)
{
  if (len <= 1) return 0;
  const int32_t *x0 = (const int32_t *)Caml_ba_data_val(x0_ba) + pos;
  const int32_t *codes = (const int32_t *)Caml_ba_data_val(codes_ba) + pos;
  int32_t p0 = x0[0];
  int32_t p1 = codes[0];
  for (intnat i = 1; i < len; i++) {
    int32_t c0 = x0[i];
    int32_t c1 = codes[i];
    if (c0 < p0) return i;
    if (c0 == p0) {
      if (c1 == p1) {
        if (strict) return -i;
      } else {
        if (p1 < 0 || p1 >= tail_size || c1 < 0 || c1 >= tail_size) return -(len + 1);
        int cmp = cmp_caml_strings(Field(small_tail, p1), Field(small_tail, c1));
        if (cmp > 0) return i;
        if (strict && cmp == 0) return -i;
      }
    }
    p0 = c0;
    p1 = c1;
  }
  return 0;
}

value caml_osmk_check_sorted_i32_small_dict_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_check_sorted_i32_small_dict(
      argv[0], argv[1], argv[2], Long_val(argv[3]), Long_val(argv[4]),
      Long_val(argv[5]), Long_val(argv[6])));
}

intnat caml_osmk_check_sorted_i64_offheap_dict(
    value x0_ba, value codes_ba, intnat pos, intnat len, intnat strict,
    value base_data, value base_ends, intnat base_n,
    value tail_data, value tail_ends, intnat tail_n)
{
  if (len <= 1) return 0;
  return (intnat)osmk_check_sorted_i64_offheap_dict(
      (const int64_t *)Caml_ba_data_val(x0_ba) + pos,
      (const int32_t *)Caml_ba_data_val(codes_ba) + pos,
      (uintptr_t)len, (uintptr_t)strict,
      base_n > 0 ? (const uint8_t *)Caml_ba_data_val(base_data) : NULL,
      base_n > 0 ? (const int64_t *)Caml_ba_data_val(base_ends) : NULL,
      (uintptr_t)base_n,
      tail_n > 0 ? (const uint8_t *)Caml_ba_data_val(tail_data) : NULL,
      tail_n > 0 ? (const int64_t *)Caml_ba_data_val(tail_ends) : NULL,
      (uintptr_t)tail_n);
}

value caml_osmk_check_sorted_i64_offheap_dict_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_check_sorted_i64_offheap_dict(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]), Long_val(argv[4]),
      argv[5], argv[6], Long_val(argv[7]), argv[8], argv[9], Long_val(argv[10])));
}

intnat caml_osmk_check_sorted_i32_offheap_dict(
    value x0_ba, value codes_ba, intnat pos, intnat len, intnat strict,
    value base_data, value base_ends, intnat base_n,
    value tail_data, value tail_ends, intnat tail_n)
{
  if (len <= 1) return 0;
  return (intnat)osmk_check_sorted_i32_offheap_dict(
      (const int32_t *)Caml_ba_data_val(x0_ba) + pos,
      (const int32_t *)Caml_ba_data_val(codes_ba) + pos,
      (uintptr_t)len, (uintptr_t)strict,
      base_n > 0 ? (const uint8_t *)Caml_ba_data_val(base_data) : NULL,
      base_n > 0 ? (const int64_t *)Caml_ba_data_val(base_ends) : NULL,
      (uintptr_t)base_n,
      tail_n > 0 ? (const uint8_t *)Caml_ba_data_val(tail_data) : NULL,
      tail_n > 0 ? (const int64_t *)Caml_ba_data_val(tail_ends) : NULL,
      (uintptr_t)tail_n);
}

value caml_osmk_check_sorted_i32_offheap_dict_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_check_sorted_i32_offheap_dict(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]), Long_val(argv[4]),
      argv[5], argv[6], Long_val(argv[7]), argv[8], argv[9], Long_val(argv[10])));
}

intnat caml_osmk_check_bounds_i32(value src, intnat pos, intnat len, intnat limit)
{
  if (len == 0) return -1;
  const int32_t *p = (const int32_t *)Caml_ba_data_val(src) + pos;
  if (limit >= 2147483648LL) {
    for (intnat i = 0; i < len; i++) {
      if (p[i] < 0) return i;
    }
    return -1;
  }
  int32_t lim32 = limit < 0 ? 0 : (int32_t)limit;
  return (intnat)osmk_check_bounds_i32(p, (uintptr_t)len, lim32);
}

value caml_osmk_check_bounds_i32_byte(value src, value pos, value len, value limit)
{
  return Val_long(caml_osmk_check_bounds_i32(src, Long_val(pos), Long_val(len), Long_val(limit)));
}

intnat caml_osmk_remap_codes_i32(value src, intnat pos, intnat len, value codes, value dst,
                                 intnat dpos)
{
  if (len == 0) return -1;
  mlsize_t n_codes = Wosize_val(codes);
  return (intnat)osmk_remap_codes_i32(
      (const int32_t *)Caml_ba_data_val(src) + pos, (uintptr_t)len,
      (const int64_t *)Op_val(codes), (uintptr_t)n_codes,
      (int32_t *)Caml_ba_data_val(dst) + dpos);
}

value caml_osmk_remap_codes_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_remap_codes_i32(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3], argv[4], Long_val(argv[5])));
}

value caml_osmk_key_index_fill_i64(value src, value valid_opt, intnat n, intnat base_row,
                                   value dst_keys, value dst_rows, intnat dpos, value out_stats)
{
  const uint8_t *vp = Is_block(valid_opt) ? (const uint8_t *)Caml_ba_data_val(Field(valid_opt, 0)) : NULL;
  const int64_t *sp = n > 0 ? (const int64_t *)Caml_ba_data_val(src) : NULL;
  int64_t *dk = n > 0 ? (int64_t *)Caml_ba_data_val(dst_keys) + dpos : NULL;
  int32_t *dr = n > 0 ? (int32_t *)Caml_ba_data_val(dst_rows) + dpos : NULL;
  osmk_key_index_fill_i64(sp, vp, (uintptr_t)n, (int32_t)base_row, dk, dr, (int64_t *)Op_val(out_stats));
  return Val_unit;
}

value caml_osmk_key_index_fill_i64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_key_index_fill_i64(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]),
      argv[4], argv[5], Long_val(argv[6]), argv[7]);
}

value caml_osmk_key_index_fill_i32(value src, value valid_opt, intnat n, intnat base_row,
                                   value dst_keys, value dst_rows, intnat dpos, value out_stats)
{
  const uint8_t *vp = Is_block(valid_opt) ? (const uint8_t *)Caml_ba_data_val(Field(valid_opt, 0)) : NULL;
  const int32_t *sp = n > 0 ? (const int32_t *)Caml_ba_data_val(src) : NULL;
  int64_t *dk = n > 0 ? (int64_t *)Caml_ba_data_val(dst_keys) + dpos : NULL;
  int32_t *dr = n > 0 ? (int32_t *)Caml_ba_data_val(dst_rows) + dpos : NULL;
  osmk_key_index_fill_i32(sp, vp, (uintptr_t)n, (int32_t)base_row, dk, dr, (int64_t *)Op_val(out_stats));
  return Val_unit;
}

value caml_osmk_key_index_fill_i32_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_key_index_fill_i32(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]),
      argv[4], argv[5], Long_val(argv[6]), argv[7]);
}

value caml_osmk_add_const_i64(value buf, intnat pos, intnat len, int64_t delta)
{
  if (len > 0 && delta != 0)
    osmk_add_const_i64((int64_t *)Caml_ba_data_val(buf) + pos, (uintptr_t)len, delta);
  return Val_unit;
}

value caml_osmk_add_const_i64_byte(value buf, value pos, value len, value delta)
{
  return caml_osmk_add_const_i64(buf, Long_val(pos), Long_val(len), Int64_val(delta));
}

intnat caml_osmk_key_index_dedup_i64(value keys, value rows, intnat len, intnat unique)
{
  if (len <= 1) return len;
  return (intnat)osmk_key_index_dedup_i64(
      (int64_t *)Caml_ba_data_val(keys), (int32_t *)Caml_ba_data_val(rows),
      (uintptr_t)len, (uintptr_t)unique);
}

value caml_osmk_key_index_dedup_i64_byte(value keys, value rows, value len, value unique)
{
  return Val_long(caml_osmk_key_index_dedup_i64(keys, rows, Long_val(len), Long_val(unique)));
}

value caml_osmk_key_index_build_dir(value keys, intnat size, intnat mn, intnat shift,
                                    value dir, intnat b0, intnat b1)
{
  if (b0 <= b1) {
    const int64_t *kp = size > 0 ? (const int64_t *)Caml_ba_data_val(keys) : NULL;
    osmk_key_index_build_dir(
        kp, (uintptr_t)size, (int64_t)mn, (uint32_t)shift,
        (int32_t *)Caml_ba_data_val(dir), (uintptr_t)b0, (uintptr_t)b1);
  }
  return Val_unit;
}

value caml_osmk_key_index_build_dir_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_key_index_build_dir(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), Long_val(argv[3]),
      argv[4], Long_val(argv[5]), Long_val(argv[6]));
}

intnat caml_osmk_split_chunk_order(value order, intnat base, intnat len, value starts,
                                   intnat nchunks, intnat uniform_shift, intnat uniform,
                                   value ids, value offs)
{
  if (len == 0) return 1;
  int64_t *id_p = nchunks > 1 ? (int64_t *)Op_val(ids) : NULL;
  return (intnat)osmk_split_chunk_order(
      (const int64_t *)Op_val(order) + base, (uintptr_t)len,
      (const int64_t *)Op_val(starts), (uintptr_t)nchunks,
      (int64_t)uniform_shift, (int64_t)uniform,
      id_p, (int64_t *)Op_val(offs));
}

value caml_osmk_split_chunk_order_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_split_chunk_order(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3], Long_val(argv[4]),
      Long_val(argv[5]), Long_val(argv[6]), argv[7], argv[8]));
}

intnat caml_osmk_split_chunk_order_i32(value order, intnat base, intnat len, value starts,
                                       intnat nchunks, intnat uniform_shift, intnat uniform,
                                       value ids, value offs)
{
  if (len == 0) return 1;
  int64_t *id_p = nchunks > 1 ? (int64_t *)Op_val(ids) : NULL;
  return (intnat)osmk_split_chunk_order_i32(
      (const int32_t *)Caml_ba_data_val(order) + base, (uintptr_t)len,
      (const int64_t *)Op_val(starts), (uintptr_t)nchunks,
      (int64_t)uniform_shift, (int64_t)uniform,
      id_p, (int64_t *)Op_val(offs));
}

value caml_osmk_split_chunk_order_i32_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_split_chunk_order_i32(
      argv[0], Long_val(argv[1]), Long_val(argv[2]), argv[3], Long_val(argv[4]),
      Long_val(argv[5]), Long_val(argv[6]), argv[7], argv[8]));
}

value caml_osmk_merge_semi_anti(
    value lx64, value lx32, intnat lx_is_i64, value sel, intnat has_sel, intnat nrows,
    value rx64, value rx32, intnat rx_is_i64, intnat base, intnat lim, intnat semi,
    value out_sel, value state)
{
  if (nrows == 0 || lim <= base) return Val_unit;
  const uint8_t *lp = lx_is_i64 ? (const uint8_t *)Caml_ba_data_val(lx64)
                                : (const uint8_t *)Caml_ba_data_val(lx32);
  const int32_t *sp = has_sel ? (const int32_t *)Caml_ba_data_val(sel) : NULL;
  const uint8_t *rp = rx_is_i64 ? (const uint8_t *)Caml_ba_data_val(rx64)
                                : (const uint8_t *)Caml_ba_data_val(rx32);
  osmk_merge_semi_anti(
      lp, (uintptr_t)lx_is_i64, sp, (uintptr_t)nrows,
      rp, (uintptr_t)rx_is_i64, (uintptr_t)base, (uintptr_t)lim,
      (uintptr_t)semi, (int32_t *)Caml_ba_data_val(out_sel), (int64_t *)Op_val(state));
  return Val_unit;
}

value caml_osmk_merge_semi_anti_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_merge_semi_anti(
      argv[0], argv[1], Long_val(argv[2]), argv[3], Long_val(argv[4]), Long_val(argv[5]),
      argv[6], argv[7], Long_val(argv[8]), Long_val(argv[9]), Long_val(argv[10]),
      Long_val(argv[11]), argv[12], argv[13]);
}

intnat caml_osmk_merge_inner_left(
    value lx64, value lx32, intnat lx_is_i64, value sel, intnat has_sel, intnat nrows,
    value rx64, value rx32, intnat rx_is_i64, intnat base, intnat lim, intnat is_left,
    value lrows, value rrows, value state)
{
  if (nrows == 0) return 0;
  if (lim <= base) return 3;
  mlsize_t cap_l = Wosize_val(lrows);
  mlsize_t cap_r = Wosize_val(rrows);
  mlsize_t cap = cap_l < cap_r ? cap_l : cap_r;
  const uint8_t *lp = lx_is_i64 ? (const uint8_t *)Caml_ba_data_val(lx64)
                                : (const uint8_t *)Caml_ba_data_val(lx32);
  const int32_t *sp = has_sel ? (const int32_t *)Caml_ba_data_val(sel) : NULL;
  const uint8_t *rp = rx_is_i64 ? (const uint8_t *)Caml_ba_data_val(rx64)
                                : (const uint8_t *)Caml_ba_data_val(rx32);
  return (intnat)osmk_merge_inner_left(
      lp, (uintptr_t)lx_is_i64, sp, (uintptr_t)nrows,
      rp, (uintptr_t)rx_is_i64, (uintptr_t)base, (uintptr_t)lim,
      (uintptr_t)is_left, (int64_t *)Op_val(lrows), (int64_t *)Op_val(rrows),
      (uintptr_t)cap, (int64_t *)Op_val(state));
}

value caml_osmk_merge_inner_left_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_merge_inner_left(
      argv[0], argv[1], Long_val(argv[2]), argv[3], Long_val(argv[4]), Long_val(argv[5]),
      argv[6], argv[7], Long_val(argv[8]), Long_val(argv[9]), Long_val(argv[10]),
      Long_val(argv[11]), argv[12], argv[13], argv[14]));
}

/* SHA-256 (kernels-rs/src/sha256.rs) of [len] bytes of an OCaml string at [pos], into
   the 32 bytes of [out]; [accel] 0 forces the portable code. Bounds checked by the caller
   (sha256.ml). */
extern void osmk_sha256(const uint8_t *ptr, uintptr_t len, uint8_t *out, int32_t accel);

value caml_osmk_sha256(value s, intnat pos, intnat len, value out, intnat accel)
{
  osmk_sha256((const uint8_t *)String_val(s) + pos, len, Bytes_val(out), (int32_t)accel);
  return Val_unit;
}

value caml_osmk_sha256_byte(value s, value pos, value len, value out, value accel)
{
  return caml_osmk_sha256(s, Long_val(pos), Long_val(len), out, Long_val(accel));
}

value caml_osmk_blit_f32_to_bytes(value src, value dst, value off)
{
  intnat n = Caml_ba_array_val(src)->dim[0];
  if (n > 0) memcpy(Bytes_val(dst) + Long_val(off), Caml_ba_data_val(src), (size_t)n * 4);
  return Val_unit;
}

value caml_osmk_blit_i32_to_bytes(value src, value dst, value off)
{
  intnat n = Caml_ba_array_val(src)->dim[0];
  if (n > 0) memcpy(Bytes_val(dst) + Long_val(off), Caml_ba_data_val(src), (size_t)n * 4);
  return Val_unit;
}

value caml_osmk_blit_f64_to_bytes(value src, value dst, value off)
{
  intnat n = Caml_ba_array_val(src)->dim[0];
  if (n > 0) memcpy(Bytes_val(dst) + Long_val(off), Caml_ba_data_val(src), (size_t)n * 8);
  return Val_unit;
}

extern int64_t osmk_checksum_v2_i64(const uint64_t *words, uintptr_t len);

intnat caml_osmk_checksum_v2_int64(value words, intnat pos, intnat len)
{
  if (len == 0) return (intnat)osmk_checksum_v2_i64(NULL, 0);
  return (intnat)osmk_checksum_v2_i64((const uint64_t *)Caml_ba_data_val(words) + pos, len);
}

value caml_osmk_checksum_v2_int64_byte(value words, value pos, value len)
{
  return Val_long(caml_osmk_checksum_v2_int64(words, Long_val(pos), Long_val(len)));
}

extern void osmk_merge_drain1(
    uintptr_t k, uintptr_t batch_size, uintptr_t k0_mode,
    const uint8_t *const *k0_ptrs, const uint8_t *k0_is32,
    int64_t *src_pos, const int64_t *src_len, const int64_t *alive,
    int64_t *tree, int64_t *cur_k0,
    int64_t *buf_src, int64_t *buf_row, int64_t *state);

value caml_osmk_merge_drain1(
    intnat k, intnat batch_size, intnat k0_mode,
    value k0_i64, value k0_i32, value k0_is32,
    value src_pos, value src_len, value alive,
    value tree, value cur_k0,
    value buf_src, value buf_row, value state)
{
  const uint8_t *ptrs[256];
  uint8_t is32[256];
  if (k < 2 || k > 256) return Val_unit;
  intnat m0 = k0_mode & 3;
  for (intnat i = 0; i < k; i++) {
    int b = (m0 == 1) || (m0 != 0 && Long_val(Field(k0_is32, i)) != 0);
    is32[i] = (uint8_t)b;
    ptrs[i] = (const uint8_t *)Caml_ba_data_val(Field(b ? k0_i32 : k0_i64, i));
  }
  osmk_merge_drain1(
      (uintptr_t)k, (uintptr_t)batch_size, (uintptr_t)k0_mode,
      ptrs, is32,
      (int64_t *)Op_val(src_pos), (const int64_t *)Op_val(src_len), (const int64_t *)Op_val(alive),
      (int64_t *)Op_val(tree), (int64_t *)Op_val(cur_k0),
      (int64_t *)Op_val(buf_src), (int64_t *)Op_val(buf_row), (int64_t *)Op_val(state));
  return Val_unit;
}

value caml_osmk_merge_drain1_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_merge_drain1(
      Long_val(argv[0]), Long_val(argv[1]), Long_val(argv[2]),
      argv[3], argv[4], argv[5], argv[6], argv[7], argv[8],
      argv[9], argv[10], argv[11], argv[12], argv[13]);
}

extern void osmk_merge_drain2(
    uintptr_t k, uintptr_t batch_size, uintptr_t k0_mode, uintptr_t k1_mode,
    const uint8_t *const *k0_ptrs, const uint8_t *k0_is32,
    const uint8_t *const *k1_ptrs, const uint8_t *k1_is32,
    int64_t *src_pos, const int64_t *src_len, const int64_t *alive,
    int64_t *tree, int64_t *cur_k0, int64_t *cur_k1,
    int64_t *buf_src, int64_t *buf_row, int64_t *state);

value caml_osmk_merge_drain2(
    intnat k, intnat batch_size, intnat k0_mode, intnat k1_mode,
    value k0_i64, value k0_i32, value k0_is32,
    value k1_i64, value k1_i32, value k1_is32,
    value src_pos, value src_len, value alive,
    value tree, value cur_k0, value cur_k1,
    value buf_src, value buf_row, value state)
{
  const uint8_t *ptrs0[256];
  uint8_t is32_0[256];
  const uint8_t *ptrs1[256];
  uint8_t is32_1[256];
  if (k < 2 || k > 256) return Val_unit;
  intnat m0 = k0_mode & 3;
  for (intnat i = 0; i < k; i++) {
    int b0 = (m0 == 1) || (m0 != 0 && Long_val(Field(k0_is32, i)) != 0);
    is32_0[i] = (uint8_t)b0;
    ptrs0[i] = (const uint8_t *)Caml_ba_data_val(Field(b0 ? k0_i32 : k0_i64, i));
    int b1 = (k1_mode == 1) || (k1_mode != 0 && Long_val(Field(k1_is32, i)) != 0);
    is32_1[i] = (uint8_t)b1;
    ptrs1[i] = (const uint8_t *)Caml_ba_data_val(Field(b1 ? k1_i32 : k1_i64, i));
  }
  osmk_merge_drain2(
      (uintptr_t)k, (uintptr_t)batch_size, (uintptr_t)k0_mode, (uintptr_t)k1_mode,
      ptrs0, is32_0, ptrs1, is32_1,
      (int64_t *)Op_val(src_pos), (const int64_t *)Op_val(src_len), (const int64_t *)Op_val(alive),
      (int64_t *)Op_val(tree), (int64_t *)Op_val(cur_k0), (int64_t *)Op_val(cur_k1),
      (int64_t *)Op_val(buf_src), (int64_t *)Op_val(buf_row), (int64_t *)Op_val(state));
  return Val_unit;
}

value caml_osmk_merge_drain2_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_merge_drain2(
      Long_val(argv[0]), Long_val(argv[1]), Long_val(argv[2]), Long_val(argv[3]),
      argv[4], argv[5], argv[6], argv[7], argv[8], argv[9],
      argv[10], argv[11], argv[12], argv[13], argv[14], argv[15],
      argv[16], argv[17], argv[18]);
}

extern int64_t osmk_normalize_i64(const int64_t *src, const uint8_t *valid, uintptr_t len, uint64_t *dst);
extern int64_t osmk_normalize_i32(const int32_t *src, const uint8_t *valid, uintptr_t len, uint64_t *dst);

intnat caml_osmk_normalize_i64(value src, value valid, intnat has_valid, intnat len, value dst)
{
  const uint8_t *vp = has_valid ? (const uint8_t *)Caml_ba_data_val(valid) : NULL;
  return (intnat)osmk_normalize_i64(
      (const int64_t *)Caml_ba_data_val(src), vp, (uintptr_t)len, (uint64_t *)Caml_ba_data_val(dst));
}

value caml_osmk_normalize_i64_byte(value src, value valid, value has_valid, value len, value dst)
{
  return Val_long(caml_osmk_normalize_i64(src, valid, Long_val(has_valid), Long_val(len), dst));
}

intnat caml_osmk_normalize_i32(value src, value valid, intnat has_valid, intnat len, value dst)
{
  const uint8_t *vp = has_valid ? (const uint8_t *)Caml_ba_data_val(valid) : NULL;
  return (intnat)osmk_normalize_i32(
      (const int32_t *)Caml_ba_data_val(src), vp, (uintptr_t)len, (uint64_t *)Caml_ba_data_val(dst));
}

value caml_osmk_normalize_i32_byte(value src, value valid, value has_valid, value len, value dst)
{
  return Val_long(caml_osmk_normalize_i32(src, valid, Long_val(has_valid), Long_val(len), dst));
}

extern uintptr_t osmk_run_starts_i64(const int64_t *src, uintptr_t len, int64_t *out_t);
extern uintptr_t osmk_run_starts_i32(const int32_t *src, uintptr_t len, int64_t *out_t);

intnat caml_osmk_run_starts_i64(value src, intnat len, value out)
{
  return (intnat)osmk_run_starts_i64(
      (const int64_t *)Caml_ba_data_val(src), (uintptr_t)len, (int64_t *)Op_val(out));
}

value caml_osmk_run_starts_i64_byte(value src, value len, value out)
{
  return Val_long(caml_osmk_run_starts_i64(src, Long_val(len), out));
}

intnat caml_osmk_run_starts_i32(value src, intnat len, value out)
{
  return (intnat)osmk_run_starts_i32(
      (const int32_t *)Caml_ba_data_val(src), (uintptr_t)len, (int64_t *)Op_val(out));
}

value caml_osmk_run_starts_i32_byte(value src, value len, value out)
{
  return Val_long(caml_osmk_run_starts_i32(src, Long_val(len), out));
}

extern void osmk_shift_offsets_i64(const int64_t *src, int64_t *dst, uintptr_t len, int64_t shift);
extern void osmk_widen_i32_to_i64(const int32_t *src, int64_t *dst, uintptr_t len);

value caml_osmk_shift_offsets_i64(value src, intnat pos, value dst, intnat dpos, intnat len, int64_t shift)
{
  if (len > 0)
    osmk_shift_offsets_i64(
        (const int64_t *)Caml_ba_data_val(src) + pos,
        (int64_t *)Caml_ba_data_val(dst) + dpos,
        (uintptr_t)len, shift);
  return Val_unit;
}

value caml_osmk_shift_offsets_i64_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_shift_offsets_i64(
      argv[0], Long_val(argv[1]), argv[2], Long_val(argv[3]), Long_val(argv[4]), Int64_val(argv[5]));
}

value caml_osmk_widen_i32_to_i64(value src, intnat pos, value dst, intnat dpos, intnat len)
{
  if (len > 0)
    osmk_widen_i32_to_i64(
        (const int32_t *)Caml_ba_data_val(src) + pos,
        (int64_t *)Caml_ba_data_val(dst) + dpos,
        (uintptr_t)len);
  return Val_unit;
}

value caml_osmk_widen_i32_to_i64_byte(value src, value pos, value dst, value dpos, value len)
{
  return caml_osmk_widen_i32_to_i64(src, Long_val(pos), dst, Long_val(dpos), Long_val(len));
}

extern intptr_t osmk_rice32_encode_zigzag(const int64_t *src_tagged, uintptr_t len,
                                          const uint8_t **out_ptr);

value caml_osmk_rice32_encode_zigzag(value values)
{
  uintptr_t len = Wosize_val(values);
  const uint8_t *ptr = NULL;
  intptr_t out_len = osmk_rice32_encode_zigzag((const int64_t *)Op_val(values), len, &ptr);
  if (out_len == -2)
    caml_invalid_argument("Bp32.zigzag32: outside the i32 range");
  value res = caml_alloc_string((mlsize_t)out_len);
  if (out_len > 0)
    memcpy(Bytes_val(res), ptr, (size_t)out_len);
  return res;
}

value caml_osmk_rice32_encode_zigzag_len(value values, value v_len)
{
  intnat n = Long_val(v_len);
  if (n < 0 || (uintptr_t)n > Wosize_val(values))
    caml_invalid_argument("rice32_encode_zigzag_len");
  const uint8_t *ptr = NULL;
  intptr_t out_len = osmk_rice32_encode_zigzag((const int64_t *)Op_val(values), (uintptr_t)n, &ptr);
  if (out_len == -2)
    caml_invalid_argument("Bp32.zigzag32: outside the i32 range");
  value res = caml_alloc_string((mlsize_t)out_len);
  if (out_len > 0)
    memcpy(Bytes_val(res), ptr, (size_t)out_len);
  return res;
}

extern void osmk_dict_probe_batch(
    const uint8_t *base_data, const int64_t *base_ends, uintptr_t base_n,
    const uint8_t *tail_data, const int64_t *tail_ends,
    const int32_t *slots, uintptr_t slots_len,
    const uint8_t *src_data, const int64_t *src_ends,
    const int32_t *src_ids, uintptr_t n, int32_t *out_codes);

value caml_osmk_dict_probe_batch(
    value base_data, value base_ends, value base_n_v,
    value tail_data, value tail_ends, value slots,
    value src_data, value src_ends, value src_ids, value len_v, value out_codes)
{
  CAMLparam5(base_data, base_ends, tail_data, tail_ends, slots);
  CAMLxparam4(src_data, src_ends, src_ids, out_codes);
  uintptr_t n = (uintptr_t)Long_val(len_v);
  if (n > 0) {
    uintptr_t base_n = (uintptr_t)Long_val(base_n_v);
    uintptr_t slots_len = (uintptr_t)Caml_ba_array_val(slots)->dim[0];
    const uint8_t *bd = (base_n == 0 || Caml_ba_array_val(base_data)->dim[0] == 0)
                            ? NULL
                            : (const uint8_t *)Caml_ba_data_val(base_data);
    const int64_t *be = (base_n == 0) ? NULL : (const int64_t *)Caml_ba_data_val(base_ends);
    const uint8_t *td = (Caml_ba_array_val(tail_data)->dim[0] == 0)
                            ? NULL
                            : (const uint8_t *)Caml_ba_data_val(tail_data);
    const int64_t *te = (Caml_ba_array_val(tail_ends)->dim[0] == 0)
                            ? NULL
                            : (const int64_t *)Caml_ba_data_val(tail_ends);
    const int32_t *sl = (const int32_t *)Caml_ba_data_val(slots);
    const uint8_t *sd = (Caml_ba_array_val(src_data)->dim[0] == 0)
                            ? NULL
                            : (const uint8_t *)Caml_ba_data_val(src_data);
    const int64_t *se = (const int64_t *)Caml_ba_data_val(src_ends);
    const int32_t *si = (const int32_t *)Caml_ba_data_val(src_ids);
    int32_t *oc = (int32_t *)Caml_ba_data_val(out_codes);
    if (n >= 1024) {
      caml_release_runtime_system();
      osmk_dict_probe_batch(bd, be, base_n, td, te, sl, slots_len, sd, se, si, n, oc);
      caml_acquire_runtime_system();
    } else {
      osmk_dict_probe_batch(bd, be, base_n, td, te, sl, slots_len, sd, se, si, n, oc);
    }
  }
  CAMLreturn(Val_unit);
}

value caml_osmk_dict_probe_batch_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_dict_probe_batch(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5],
      argv[6], argv[7], argv[8], argv[9], argv[10]);
}

extern uintptr_t osmk_dict_collect_misses(
    const int32_t *src_codes, const uint8_t *valid, uintptr_t len,
    int32_t *remap, uintptr_t remap_len, int32_t *out_uniq);

extern uintptr_t osmk_dict_remap_codes(
    const int32_t *src_codes, const uint8_t *valid, int32_t *dst_codes,
    uintptr_t len, const int32_t *remap, uintptr_t remap_len);

intnat caml_osmk_dict_collect_misses(
    value src_codes, value valid, intnat has_valid, intnat pos, intnat len,
    value remap, value out_uniq)
{
  if (len <= 0) return 0;
  const int32_t *sc = (const int32_t *)Caml_ba_data_val(src_codes) + pos;
  const uint8_t *vp = has_valid ? ((const uint8_t *)Caml_ba_data_val(valid) + pos) : NULL;
  int32_t *rm = (int32_t *)Caml_ba_data_val(remap);
  uintptr_t rlen = (uintptr_t)Caml_ba_array_val(remap)->dim[0];
  int32_t *uq = (int32_t *)Caml_ba_data_val(out_uniq);
  return (intnat)osmk_dict_collect_misses(sc, vp, (uintptr_t)len, rm, rlen, uq);
}

value caml_osmk_dict_collect_misses_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_dict_collect_misses(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]), Long_val(argv[4]),
      argv[5], argv[6]));
}

intnat caml_osmk_dict_remap_codes(
    value src_codes, value valid, intnat has_valid, intnat pos,
    value dst_codes, intnat dpos, intnat len, value remap)
{
  if (len <= 0) return 0;
  const int32_t *sc = (const int32_t *)Caml_ba_data_val(src_codes) + pos;
  const uint8_t *vp = has_valid ? ((const uint8_t *)Caml_ba_data_val(valid) + pos) : NULL;
  int32_t *dc = (int32_t *)Caml_ba_data_val(dst_codes) + dpos;
  const int32_t *rm = (const int32_t *)Caml_ba_data_val(remap);
  uintptr_t rlen = (uintptr_t)Caml_ba_array_val(remap)->dim[0];
  return (intnat)osmk_dict_remap_codes(sc, vp, dc, (uintptr_t)len, rm, rlen);
}

value caml_osmk_dict_remap_codes_byte(value *argv, int argn)
{
  (void)argn;
  return Val_long(caml_osmk_dict_remap_codes(
      argv[0], argv[1], Long_val(argv[2]), Long_val(argv[3]),
      argv[4], Long_val(argv[5]), Long_val(argv[6]), argv[7]));
}

extern void osmk_csr_add_degrees(const int32_t *tails, uintptr_t len, int32_t *deg);
extern void osmk_csr_scatter_arcs(
    const int32_t *tails, const int32_t *heads, const int32_t *lengths,
    const int32_t *arc_edges, const int32_t *w_flat, uintptr_t w_stride,
    uintptr_t np, uintptr_t len, const int64_t *first_out, int32_t *cursor,
    int32_t *out_head, int32_t *out_length, int32_t *out_arc_edge,
    const int64_t *out_metric_ptrs);
extern void osmk_csr_sort_tails(
    uintptr_t u_start, uintptr_t u_end, const int64_t *first_out,
    int32_t *arc_edge, int32_t *head, int32_t *length,
    const int64_t *out_metric_ptrs, uintptr_t np);

value caml_osmk_csr_add_degrees(value tails, value len_v, value deg)
{
  CAMLparam2(tails, deg);
  uintptr_t len = (uintptr_t)Long_val(len_v);
  if (len > 0) {
    const int32_t *t = (const int32_t *)Caml_ba_data_val(tails);
    int32_t *d = (int32_t *)Caml_ba_data_val(deg);
    if (len >= 4096) {
      caml_release_runtime_system();
      osmk_csr_add_degrees(t, len, d);
      caml_acquire_runtime_system();
    } else {
      osmk_csr_add_degrees(t, len, d);
    }
  }
  CAMLreturn(Val_unit);
}

value caml_osmk_csr_scatter_arcs(
    value tails, value heads, value lengths, value arc_edges, value w_flat,
    value w_stride_v, value np_v, value len_v, value first_out, value cursor,
    value out_head, value out_length, value out_arc_edge, value out_metric_ptrs)
{
  CAMLparam5(tails, heads, lengths, arc_edges, w_flat);
  CAMLxparam5(first_out, cursor, out_head, out_length, out_arc_edge);
  CAMLxparam1(out_metric_ptrs);
  uintptr_t w_stride = (uintptr_t)Long_val(w_stride_v);
  uintptr_t np = (uintptr_t)Long_val(np_v);
  uintptr_t len = (uintptr_t)Long_val(len_v);
  if (len > 0) {
    const int32_t *t = (const int32_t *)Caml_ba_data_val(tails);
    const int32_t *h = (const int32_t *)Caml_ba_data_val(heads);
    const int32_t *l = (const int32_t *)Caml_ba_data_val(lengths);
    const int32_t *ae = (const int32_t *)Caml_ba_data_val(arc_edges);
    const int32_t *wf = (np == 0) ? NULL : (const int32_t *)Caml_ba_data_val(w_flat);
    const int64_t *fo = (const int64_t *)Caml_ba_data_val(first_out);
    int32_t *cur = (int32_t *)Caml_ba_data_val(cursor);
    int32_t *oh = (int32_t *)Caml_ba_data_val(out_head);
    int32_t *ol = (int32_t *)Caml_ba_data_val(out_length);
    int32_t *oae = (Caml_ba_array_val(out_arc_edge)->dim[0] == 0)
                       ? NULL
                       : (int32_t *)Caml_ba_data_val(out_arc_edge);
    const int64_t *mp = (np == 0) ? NULL : (const int64_t *)Caml_ba_data_val(out_metric_ptrs);
    if (len >= 4096) {
      caml_release_runtime_system();
      osmk_csr_scatter_arcs(t, h, l, ae, wf, w_stride, np, len, fo, cur, oh, ol, oae, mp);
      caml_acquire_runtime_system();
    } else {
      osmk_csr_scatter_arcs(t, h, l, ae, wf, w_stride, np, len, fo, cur, oh, ol, oae, mp);
    }
  }
  CAMLreturn(Val_unit);
}

value caml_osmk_csr_scatter_arcs_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_csr_scatter_arcs(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5], argv[6],
      argv[7], argv[8], argv[9], argv[10], argv[11], argv[12], argv[13]);
}

value caml_osmk_csr_sort_tails(
    value u_start_v, value u_end_v, value first_out, value arc_edge,
    value head, value length, value out_metric_ptrs, value np_v)
{
  CAMLparam5(first_out, arc_edge, head, length, out_metric_ptrs);
  uintptr_t u_start = (uintptr_t)Long_val(u_start_v);
  uintptr_t u_end = (uintptr_t)Long_val(u_end_v);
  uintptr_t np = (uintptr_t)Long_val(np_v);
  if (u_start < u_end) {
    const int64_t *fo = (const int64_t *)Caml_ba_data_val(first_out);
    int32_t *ae = (int32_t *)Caml_ba_data_val(arc_edge);
    int32_t *h = (int32_t *)Caml_ba_data_val(head);
    int32_t *l = (int32_t *)Caml_ba_data_val(length);
    const int64_t *mp = (np == 0) ? NULL : (const int64_t *)Caml_ba_data_val(out_metric_ptrs);
    if (u_end - u_start >= 4096) {
      caml_release_runtime_system();
      osmk_csr_sort_tails(u_start, u_end, fo, ae, h, l, mp, np);
      caml_acquire_runtime_system();
    } else {
      osmk_csr_sort_tails(u_start, u_end, fo, ae, h, l, mp, np);
    }
  }
  CAMLreturn(Val_unit);
}

value caml_osmk_csr_sort_tails_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_csr_sort_tails(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5], argv[6], argv[7]);
}

/* ---- Runtime-lock-releasing variants for large Bigarray-only kernels ---- */

value caml_osmk_page_plan_i64_rel(value src, value v_pos, value v_len, value v_runs_allowed,
                                  value frame_bases, value frame_widths, value delta_bases,
                                  value delta_widths, value stats)
{
  CAMLparam5(src, frame_bases, frame_widths, delta_bases, delta_widths);
  CAMLxparam1(stats);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  intnat runs_allowed = Long_val(v_runs_allowed);
  const int64_t *sp = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(src) + pos;
  int64_t *fb = (len == 0) ? NULL : (int64_t *)Caml_ba_data_val(frame_bases);
  uint8_t *fw = (len == 0) ? NULL : (uint8_t *)Caml_ba_data_val(frame_widths);
  int64_t *db = (len <= 1) ? NULL : (int64_t *)Caml_ba_data_val(delta_bases);
  uint8_t *dw = (len <= 1) ? NULL : (uint8_t *)Caml_ba_data_val(delta_widths);
  int64_t *st = (int64_t *)Caml_ba_data_val(stats);
  caml_release_runtime_system();
  osmk_page_plan_i64(sp, (uintptr_t)len, (uintptr_t)runs_allowed, fb, fw, db, dw, st);
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

value caml_osmk_page_plan_i64_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_page_plan_i64_rel(argv[0], argv[1], argv[2], argv[3], argv[4],
                                     argv[5], argv[6], argv[7], argv[8]);
}

value caml_osmk_page_plan_i32_rel(value src, value v_pos, value v_len, value v_runs_allowed,
                                  value frame_bases, value frame_widths, value delta_bases,
                                  value delta_widths, value stats)
{
  CAMLparam5(src, frame_bases, frame_widths, delta_bases, delta_widths);
  CAMLxparam1(stats);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  intnat runs_allowed = Long_val(v_runs_allowed);
  const int32_t *sp = (len == 0) ? NULL : (const int32_t *)Caml_ba_data_val(src) + pos;
  int64_t *fb = (len == 0) ? NULL : (int64_t *)Caml_ba_data_val(frame_bases);
  uint8_t *fw = (len == 0) ? NULL : (uint8_t *)Caml_ba_data_val(frame_widths);
  int64_t *db = (len <= 1) ? NULL : (int64_t *)Caml_ba_data_val(delta_bases);
  uint8_t *dw = (len <= 1) ? NULL : (uint8_t *)Caml_ba_data_val(delta_widths);
  int64_t *st = (int64_t *)Caml_ba_data_val(stats);
  caml_release_runtime_system();
  osmk_page_plan_i32(sp, (uintptr_t)len, (uintptr_t)runs_allowed, fb, fw, db, dw, st);
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

value caml_osmk_page_plan_i32_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_page_plan_i32_rel(argv[0], argv[1], argv[2], argv[3], argv[4],
                                     argv[5], argv[6], argv[7], argv[8]);
}

value caml_osmk_pack_frame_plan_i64_rel(value src, value v_pos, value v_len, value bases,
                                        value widths, value words, value v_dst)
{
  CAMLparam4(src, bases, widths, words);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  intnat dst = Long_val(v_dst);
  const int64_t *sp = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(src) + pos;
  const int64_t *bp = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(bases);
  const uint8_t *wp = (len == 0) ? NULL : (const uint8_t *)Caml_ba_data_val(widths);
  uint64_t *out = (uint64_t *)Caml_ba_data_val(words) + dst;
  caml_release_runtime_system();
  osmk_pack_frame_plan_i64(sp, (uintptr_t)len, bp, wp, out);
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

value caml_osmk_pack_frame_plan_i64_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_frame_plan_i64_rel(argv[0], argv[1], argv[2], argv[3], argv[4],
                                           argv[5], argv[6]);
}

value caml_osmk_pack_delta_plan_i64_rel(value src, value v_pos, value v_len, value bases,
                                        value widths, value words, value v_dst)
{
  CAMLparam4(src, bases, widths, words);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  intnat dst = Long_val(v_dst);
  const int64_t *sp = (const int64_t *)Caml_ba_data_val(src) + pos;
  const int64_t *bp = (len <= 1) ? NULL : (const int64_t *)Caml_ba_data_val(bases);
  const uint8_t *wp = (len <= 1) ? NULL : (const uint8_t *)Caml_ba_data_val(widths);
  uint64_t *out = (uint64_t *)Caml_ba_data_val(words) + dst;
  caml_release_runtime_system();
  osmk_pack_delta_plan_i64(sp, (uintptr_t)len, bp, wp, out);
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

value caml_osmk_pack_delta_plan_i64_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_delta_plan_i64_rel(argv[0], argv[1], argv[2], argv[3], argv[4],
                                           argv[5], argv[6]);
}

value caml_osmk_pack_frame_plan_i32_rel(value src, value v_pos, value v_len, value bases,
                                        value widths, value words, value v_dst)
{
  CAMLparam4(src, bases, widths, words);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  intnat dst = Long_val(v_dst);
  const int32_t *sp = (len == 0) ? NULL : (const int32_t *)Caml_ba_data_val(src) + pos;
  const int64_t *bp = (len == 0) ? NULL : (const int64_t *)Caml_ba_data_val(bases);
  const uint8_t *wp = (len == 0) ? NULL : (const uint8_t *)Caml_ba_data_val(widths);
  uint64_t *out = (uint64_t *)Caml_ba_data_val(words) + dst;
  caml_release_runtime_system();
  osmk_pack_frame_plan_i32(sp, (uintptr_t)len, bp, wp, out);
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

value caml_osmk_pack_frame_plan_i32_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_frame_plan_i32_rel(argv[0], argv[1], argv[2], argv[3], argv[4],
                                           argv[5], argv[6]);
}

value caml_osmk_pack_delta_plan_i32_rel(value src, value v_pos, value v_len, value bases,
                                        value widths, value words, value v_dst)
{
  CAMLparam4(src, bases, widths, words);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  intnat dst = Long_val(v_dst);
  const int32_t *sp = (const int32_t *)Caml_ba_data_val(src) + pos;
  const int64_t *bp = (len <= 1) ? NULL : (const int64_t *)Caml_ba_data_val(bases);
  const uint8_t *wp = (len <= 1) ? NULL : (const uint8_t *)Caml_ba_data_val(widths);
  uint64_t *out = (uint64_t *)Caml_ba_data_val(words) + dst;
  caml_release_runtime_system();
  osmk_pack_delta_plan_i32(sp, (uintptr_t)len, bp, wp, out);
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

value caml_osmk_pack_delta_plan_i32_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_pack_delta_plan_i32_rel(argv[0], argv[1], argv[2], argv[3], argv[4],
                                           argv[5], argv[6]);
}

value caml_osmk_decode_blocks_i64_rel(value words, value v_pos, value v_stop, value out,
                                      value v_dst, value v_count)
{
  CAMLparam2(words, out);
  intnat pos = Long_val(v_pos);
  intnat stop = Long_val(v_stop);
  intnat dst = Long_val(v_dst);
  intnat count = Long_val(v_count);
  if (count == 0) CAMLreturn(Val_long(pos));
  const uint64_t *wp = (const uint64_t *)Caml_ba_data_val(words);
  int64_t *op = (int64_t *)Caml_ba_data_val(out) + dst;
  caml_release_runtime_system();
  int64_t r = osmk_decode_blocks_i64(wp, (uintptr_t)pos, (uintptr_t)stop, op, (uintptr_t)count);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmk_decode_blocks_i64_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_decode_blocks_i64_rel(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

value caml_osmk_decode_blocks_i32_rel(value words, value v_pos, value v_stop, value out,
                                      value v_dst, value v_count)
{
  CAMLparam2(words, out);
  intnat pos = Long_val(v_pos);
  intnat stop = Long_val(v_stop);
  intnat dst = Long_val(v_dst);
  intnat count = Long_val(v_count);
  if (count == 0) CAMLreturn(Val_long(pos));
  const uint64_t *wp = (const uint64_t *)Caml_ba_data_val(words);
  int32_t *op = (int32_t *)Caml_ba_data_val(out) + dst;
  caml_release_runtime_system();
  int64_t r = osmk_decode_blocks_i32(wp, (uintptr_t)pos, (uintptr_t)stop, op, (uintptr_t)count);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmk_decode_blocks_i32_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_decode_blocks_i32_rel(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

value caml_osmk_decode_delta_blocks_i32_checked_rel(value words, value v_pos, value v_stop,
                                                    value v_acc, value out, value v_dst,
                                                    value v_count)
{
  CAMLparam2(words, out);
  intnat pos = Long_val(v_pos);
  intnat stop = Long_val(v_stop);
  int64_t acc = (int64_t)Long_val(v_acc);
  intnat dst = Long_val(v_dst);
  intnat count = Long_val(v_count);
  if (count == 0) CAMLreturn(Val_long(pos));
  const uint64_t *wp = (const uint64_t *)Caml_ba_data_val(words);
  int32_t *op = (int32_t *)Caml_ba_data_val(out) + dst;
  caml_release_runtime_system();
  int64_t r = osmk_decode_delta_blocks_i32_checked(
      wp, (uintptr_t)pos, (uintptr_t)stop, acc, op, (uintptr_t)count);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmk_decode_delta_blocks_i32_checked_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_decode_delta_blocks_i32_checked_rel(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5], argv[6]);
}

value caml_osmk_checksum_v2_int64_rel(value words, value v_pos, value v_len)
{
  CAMLparam1(words);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  const uint64_t *wp = (len == 0) ? NULL : (const uint64_t *)Caml_ba_data_val(words) + pos;
  caml_release_runtime_system();
  int64_t r = osmk_checksum_v2_i64(wp, (uintptr_t)len);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmk_add_const_i64_rel(value buf, value v_pos, value v_len, value v_delta)
{
  CAMLparam1(buf);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  int64_t delta = Int64_val(v_delta);
  if (len > 0 && delta != 0) {
    int64_t *p = (int64_t *)Caml_ba_data_val(buf) + pos;
    caml_release_runtime_system();
    osmk_add_const_i64(p, (uintptr_t)len, delta);
    caml_acquire_runtime_system();
  }
  CAMLreturn(Val_unit);
}

value caml_osmk_key_index_dedup_i64_rel(value keys, value rows, value v_len, value v_unique)
{
  CAMLparam2(keys, rows);
  intnat len = Long_val(v_len);
  intnat unique = Long_val(v_unique);
  if (len <= 1) CAMLreturn(Val_long(len));
  int64_t *kp = (int64_t *)Caml_ba_data_val(keys);
  int32_t *rp = (int32_t *)Caml_ba_data_val(rows);
  caml_release_runtime_system();
  int64_t r = osmk_key_index_dedup_i64(kp, rp, (uintptr_t)len, (uintptr_t)unique);
  caml_acquire_runtime_system();
  CAMLreturn(Val_long((intnat)r));
}

value caml_osmk_key_index_build_dir_rel(value keys, value v_size, value v_mn, value v_shift,
                                        value dir, value v_b0, value v_b1)
{
  CAMLparam2(keys, dir);
  intnat size = Long_val(v_size);
  intnat mn = Long_val(v_mn);
  intnat shift = Long_val(v_shift);
  intnat b0 = Long_val(v_b0);
  intnat b1 = Long_val(v_b1);
  if (b0 <= b1) {
    const int64_t *kp = size > 0 ? (const int64_t *)Caml_ba_data_val(keys) : NULL;
    int32_t *dp = (int32_t *)Caml_ba_data_val(dir);
    caml_release_runtime_system();
    osmk_key_index_build_dir(kp, (uintptr_t)size, (int64_t)mn, (uint32_t)shift,
                             dp, (uintptr_t)b0, (uintptr_t)b1);
    caml_acquire_runtime_system();
  }
  CAMLreturn(Val_unit);
}

value caml_osmk_key_index_build_dir_rel_byte(value *argv, int argn)
{
  (void)argn;
  return caml_osmk_key_index_build_dir_rel(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5], argv[6]);
}

value caml_osmk_zlib_deflate_raw(value s)
{
  CAMLparam1(s);
  CAMLlocal1(res);
  mlsize_t len = caml_string_length(s);
  const uint8_t *out_ptr = NULL;
  uintptr_t out_len;
  if (len >= 4096) {
    uint8_t *tmp = (uint8_t *)malloc(len);
    if (tmp == NULL) caml_raise_out_of_memory();
    memcpy(tmp, String_val(s), len);
    caml_release_runtime_system();
    out_len = osmk_zlib_deflate_raw(tmp, (uintptr_t)len, &out_ptr);
    caml_acquire_runtime_system();
    free(tmp);
  } else {
    out_len = osmk_zlib_deflate_raw((const uint8_t *)String_val(s),
                                    (uintptr_t)len, &out_ptr);
  }
  res = caml_alloc_string(out_len);
  if (out_len > 0) memcpy((void *)Bytes_val(res), out_ptr, out_len);
  CAMLreturn(res);
}
