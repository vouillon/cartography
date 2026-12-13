#include <stdint.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/bigarray.h>

value caml_ebuf_blit_bytes(value src, intnat sbyte, value dst, intnat dbyte, intnat nbytes)
{
  if (nbytes > 0) {
    memmove((char *)Caml_ba_data_val(dst) + dbyte,
            (const char *)Caml_ba_data_val(src) + sbyte,
            (size_t)nbytes);
  }
  return Val_unit;
}

value caml_ebuf_blit_bytes_byte(value src, value sbyte, value dst, value dbyte, value nbytes)
{
  return caml_ebuf_blit_bytes(src, Long_val(sbyte), dst, Long_val(dbyte), Long_val(nbytes));
}

value caml_ebuf_fill_u8(value dst, intnat pos, intnat len, intnat v)
{
  if (len > 0) {
    memset((uint8_t *)Caml_ba_data_val(dst) + pos, (int)(v & 0xff), (size_t)len);
  }
  return Val_unit;
}

value caml_ebuf_fill_u8_byte(value dst, value pos, value len, value v)
{
  return caml_ebuf_fill_u8(dst, Long_val(pos), Long_val(len), Long_val(v));
}

value caml_ebuf_blit_to_bytes(value src, intnat sbyte, value dst, intnat dbyte, intnat nbytes)
{
  if (nbytes > 0) {
    memcpy((char *)Bytes_val(dst) + dbyte,
           (const char *)Caml_ba_data_val(src) + sbyte,
           (size_t)nbytes);
  }
  return Val_unit;
}

value caml_ebuf_blit_to_bytes_byte(value src, value sbyte, value dst, value dbyte, value nbytes)
{
  return caml_ebuf_blit_to_bytes(src, Long_val(sbyte), dst, Long_val(dbyte), Long_val(nbytes));
}

value caml_ebuf_zero_bytes(value dst, intnat dbyte, intnat nbytes)
{
  if (nbytes > 0) {
    memset((char *)Caml_ba_data_val(dst) + dbyte, 0, (size_t)nbytes);
  }
  return Val_unit;
}

value caml_ebuf_zero_bytes_byte(value dst, value dbyte, value nbytes)
{
  return caml_ebuf_zero_bytes(dst, Long_val(dbyte), Long_val(nbytes));
}
