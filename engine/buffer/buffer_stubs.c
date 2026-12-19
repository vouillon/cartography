#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#ifdef __linux__
#include <sys/mman.h>
#include <unistd.h>
#endif
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/custom.h>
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

static size_t ba_elt_size(int flags)
{
  switch (flags & CAML_BA_KIND_MASK) {
  case CAML_BA_UINT8:
  case CAML_BA_SINT8:
  case CAML_BA_CHAR:
    return 1;
  case CAML_BA_UINT16:
  case CAML_BA_SINT16:
    return 2;
  case CAML_BA_INT32:
  case CAML_BA_FLOAT32:
    return 4;
  case CAML_BA_INT64:
  case CAML_BA_FLOAT64:
    return 8;
  default:
    return 0;
  }
}

value caml_ebuf_try_destroy(value v_ba)
{
  struct caml_ba_array *b = Caml_ba_array_val(v_ba);
  if (b->num_dims != 1 || b->dim[0] == 0) return Val_false;
  if (b->proxy != NULL) return Val_false;
  int managed = b->flags & CAML_BA_MANAGED_MASK;
  if (managed == CAML_BA_MANAGED) {
    if (b->data != NULL) free(b->data);
  } else if (managed == CAML_BA_MAPPED_FILE) {
    const struct custom_operations *ops = Custom_ops_val(v_ba);
    if (ops != NULL && ops->finalize != NULL) {
      ops->finalize(v_ba);
    } else {
      return Val_false;
    }
  } else {
    return Val_false;
  }
  b->data = NULL;
  b->flags = (b->flags & ~CAML_BA_MANAGED_MASK) | CAML_BA_EXTERNAL;
  b->dim[0] = 0;
  return Val_true;
}

value caml_ebuf_unsafe_destroy(value v_ba)
{
  struct caml_ba_array *b = Caml_ba_array_val(v_ba);
  if (b->num_dims != 1 || b->dim[0] == 0) return Val_unit;
  if (b->proxy != NULL) {
    caml_failwith("Engine_buffer.unsafe_destroy: buffer has proxy");
  }
  int managed = b->flags & CAML_BA_MANAGED_MASK;
  if (managed == CAML_BA_MANAGED) {
    if (b->data != NULL) free(b->data);
  } else if (managed == CAML_BA_MAPPED_FILE) {
    const struct custom_operations *ops = Custom_ops_val(v_ba);
    if (ops != NULL && ops->finalize != NULL) {
      ops->finalize(v_ba);
    }
  } else {
    caml_failwith("Engine_buffer.unsafe_destroy: buffer is external or already destroyed");
  }
  b->data = NULL;
  b->flags = (b->flags & ~CAML_BA_MANAGED_MASK) | CAML_BA_EXTERNAL;
  b->dim[0] = 0;
  return Val_unit;
}

value caml_ebuf_unsafe_realloc(value v_ba, value v_new_len)
{
  CAMLparam2(v_ba, v_new_len);
  CAMLlocal1(v_out);
  intnat new_len = Long_val(v_new_len);
  if (new_len < 0) caml_invalid_argument("Engine_buffer.unsafe_realloc: negative length");

  struct caml_ba_array *b = Caml_ba_array_val(v_ba);
  if (b->num_dims != 1) {
    caml_invalid_argument("Engine_buffer.unsafe_realloc: expected 1D bigarray");
  }
  size_t elt_size = ba_elt_size(b->flags);
  if (elt_size == 0) {
    caml_invalid_argument("Engine_buffer.unsafe_realloc: unsupported kind");
  }
  int managed = b->flags & CAML_BA_MANAGED_MASK;
  intnat old_len = b->dim[0];

  /* Fast path: uniquely-owned managed non-empty buffer -> in-place realloc. */
  if (managed == CAML_BA_MANAGED && b->proxy == NULL && old_len > 0 && new_len > 0) {
    if ((size_t)new_len > SIZE_MAX / elt_size) caml_raise_out_of_memory();
    void *data = realloc(b->data, (size_t)new_len * elt_size);
    if (data == NULL) caml_raise_out_of_memory();
    /* Update old descriptor before caml_ba_alloc so OOM in caml_ba_alloc stays sound. */
    b->data = data;
    b->dim[0] = new_len;
    intnat dims[1] = { new_len };
    v_out = caml_ba_alloc(b->flags, 1, data, dims);
    /* Re-fetch b in case GC moved v_ba, then detach it. */
    b = Caml_ba_array_val(v_ba);
    b->data = NULL;
    b->flags = (b->flags & ~CAML_BA_MANAGED_MASK) | CAML_BA_EXTERNAL;
    b->dim[0] = 0;
    CAMLreturn(v_out);
  }

  /* Fallback (e.g. shared empty singleton, zero new_len, or proxied/external buffer):
     allocate a fresh managed buffer and copy min(old_len, new_len) elements. */
  int new_flags = (b->flags & ~CAML_BA_MANAGED_MASK) | CAML_BA_MANAGED;
  intnat dims[1] = { new_len };
  v_out = caml_ba_alloc(new_flags, 1, NULL, dims);
  b = Caml_ba_array_val(v_ba);
  intnat copy_len = old_len < new_len ? old_len : new_len;
  if (copy_len > 0 && b->data != NULL) {
    memcpy(Caml_ba_data_val(v_out), b->data, (size_t)copy_len * elt_size);
  }
  if (managed == CAML_BA_MANAGED && b->proxy == NULL && old_len > 0) {
    if (b->data != NULL) free(b->data);
    b->data = NULL;
    b->flags = (b->flags & ~CAML_BA_MANAGED_MASK) | CAML_BA_EXTERNAL;
    b->dim[0] = 0;
  }
  CAMLreturn(v_out);
}

value caml_ebuf_madvise_sequential(value v_ba)
{
#ifdef __linux__
  struct caml_ba_array *b = Caml_ba_array_val(v_ba);
  if (b->num_dims != 1 || b->dim[0] <= 0 || b->data == NULL) return Val_unit;
  if ((b->flags & CAML_BA_MANAGED_MASK) != CAML_BA_MAPPED_FILE) return Val_unit;
  size_t elt_size = ba_elt_size(b->flags);
  if (elt_size == 0) return Val_unit;
  size_t total = (size_t)b->dim[0] * elt_size;
  (void)madvise(b->data, total, MADV_SEQUENTIAL);
#else
  (void)v_ba;
#endif
  return Val_unit;
}

value caml_ebuf_madvise_dontneed(value v_ba, intnat byte_off, intnat byte_len)
{
#ifdef __linux__
  struct caml_ba_array *b = Caml_ba_array_val(v_ba);
  if (b->num_dims != 1 || b->dim[0] <= 0 || b->data == NULL) return Val_unit;
  if ((b->flags & CAML_BA_MANAGED_MASK) != CAML_BA_MAPPED_FILE) return Val_unit;
  if (byte_off < 0 || byte_len <= 0) return Val_unit;
  size_t elt_size = ba_elt_size(b->flags);
  if (elt_size == 0) return Val_unit;
  size_t total = (size_t)b->dim[0] * elt_size;
  if ((size_t)byte_off >= total) return Val_unit;
  size_t end = (size_t)byte_off + (size_t)byte_len;
  if (end > total) end = total;
  long pg = sysconf(_SC_PAGESIZE);
  if (pg <= 0) return Val_unit;
  uintptr_t base = (uintptr_t)b->data;
  uintptr_t lo = base + (size_t)byte_off;
  uintptr_t hi = base + end;
  /* Page-align inward so adjacent unconsumed pages are never dropped, except
     when releasing the entire mapping [0, total) from its page-aligned base. */
  uintptr_t mask = (uintptr_t)pg - 1;
  uintptr_t alo = (byte_off == 0) ? (lo & ~mask) : ((lo + mask) & ~mask);
  uintptr_t ahi = (end == total) ? hi : (hi & ~mask);
  if (ahi > alo) {
    (void)madvise((void *)alo, (size_t)(ahi - alo), MADV_DONTNEED);
  }
#else
  (void)v_ba; (void)byte_off; (void)byte_len;
#endif
  return Val_unit;
}

value caml_ebuf_madvise_dontneed_byte(value v_ba, value v_off, value v_len)
{
  return caml_ebuf_madvise_dontneed(v_ba, Long_val(v_off), Long_val(v_len));
}
