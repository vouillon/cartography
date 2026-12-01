/* Glue between OCaml externals and the C ABI of kernels-rs.

   Native stubs take untagged ints and return raw results (see the [@untagged]
   externals in rust.ml); the _byte variants are the boxed versions the
   bytecode interpreter needs. The data pointer is read with Caml_ba_data_val
   here rather than in Rust, so the Bigarray header layout stays an OCaml
   runtime detail. */

#include <stdint.h>
#include <caml/mlvalues.h>
#include <caml/bigarray.h>

extern int64_t osmk_sum_i32(const int32_t *src, uintptr_t len);
extern void osmk_delta_decode_i64(int64_t *buf, uintptr_t len);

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
