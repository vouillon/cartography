/* Glue between OCaml externals and the C ABI of kernels-rs.

   Native stubs take untagged ints and return raw results (see the [@untagged]
   externals in rust.ml); the _byte variants are the boxed versions the
   bytecode interpreter needs. The data pointer is read with Caml_ba_data_val
   here rather than in Rust, so the Bigarray header layout stays an OCaml
   runtime detail. */

#include <stdint.h>
#include <caml/mlvalues.h>
#include <caml/bigarray.h>
#include <caml/memory.h>
#include <caml/threads.h>

extern int64_t osmk_sum_i32(const int32_t *src, uintptr_t len);
extern void osmk_delta_decode_i64(int64_t *buf, uintptr_t len);
extern void osmk_radix_sort(uint64_t *keys, uint32_t *idx, uint64_t *tmp_keys,
                            uint32_t *tmp_idx, uintptr_t len, uintptr_t bits);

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

#define OSMK_RELEASE_THRESHOLD 65536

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
