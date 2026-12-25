#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <pthread.h>
#include <stdatomic.h>
#ifdef __GLIBC__
#include <malloc.h>
#endif
#ifdef __linux__
#include <fcntl.h>
#include <sys/mman.h>
#include <unistd.h>
#endif
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/custom.h>
#include <caml/bigarray.h>
#include <caml/threads.h>

/* Bounded, lock-avoiding size-classed buffer cache for 4 KiB .. 1 MiB managed
   Bigarray buffers (quarter-power-of-2 classes: max 14% internal slack, leaving
   > 1 MiB long-lived column buffers exact-sized). Eliminates glibc _int_malloc
   arena lock contention on cross-domain producer/consumer churn. Contended
   trylock calls fall straight through to malloc/free with zero wait. */

#define EBUF_POOL_MIN ((size_t)4096)
#define EBUF_POOL_MAX ((size_t)(1u << 20))
#define EBUF_NUM_CLASSES 33
#define EBUF_MAX_SLOTS 12
#define EBUF_POOL_MAX_BYTES ((size_t)(24u << 20))

static const size_t ebuf_class_sizes[EBUF_NUM_CLASSES] = {
  4u << 10,   5u << 10,   6u << 10,   7u << 10,
  8u << 10,   10u << 10,  12u << 10,  14u << 10,
  16u << 10,  20u << 10,  24u << 10,  28u << 10,
  32u << 10,  40u << 10,  48u << 10,  56u << 10,
  64u << 10,  80u << 10,  96u << 10,  112u << 10,
  128u << 10, 160u << 10, 192u << 10, 224u << 10,
  256u << 10, 320u << 10, 384u << 10, 448u << 10,
  512u << 10, 640u << 10, 768u << 10, 896u << 10,
  1024u << 10
};

static const int ebuf_class_max_slots[EBUF_NUM_CLASSES] = {
  12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12, 12,
  12, 12, 12, 12, 12,
  8,  8,  8,  8,  8,  8,  8,  8,
  4,  4,  4,  4
};

typedef struct __attribute__((aligned(64))) {
  pthread_mutex_t lock;
  _Atomic int count;
  void *slots[EBUF_MAX_SLOTS];
} ebuf_bucket;

static ebuf_bucket ebuf_buckets[EBUF_NUM_CLASSES] = {
  [0 ... EBUF_NUM_CLASSES - 1] = { PTHREAD_MUTEX_INITIALIZER, 0, { NULL } }
};

static _Atomic size_t ebuf_pool_bytes = 0;

static inline int ebuf_class_for_req(size_t req)
{
  if (req <= EBUF_POOL_MIN) return 0;
  size_t x = req - 1;
  int msb = 63 - __builtin_clzll((unsigned long long)x);
  size_t base = (size_t)1 << msb;
  int sub = (int)((x - base) >> (msb - 2)) + 1;
  return 4 * (msb - 12) + sub;
}

#ifdef __GLIBC__
static inline int ebuf_class_for_usable(size_t usable)
{
  if (usable < EBUF_POOL_MIN || usable > EBUF_POOL_MAX + (EBUF_POOL_MAX >> 3))
    return -1;
  int msb = 63 - __builtin_clzll((unsigned long long)usable);
  int cls;
  if (msb >= 20) {
    cls = EBUF_NUM_CLASSES - 1;
  } else {
    size_t base = (size_t)1 << msb;
    int sub = (int)((usable - base) >> (msb - 2));
    cls = 4 * (msb - 12) + sub;
  }
  size_t csz = ebuf_class_sizes[cls];
  if (usable >= csz && usable <= csz + (csz >> 3)) return cls;
  return -1;
}
#endif

static inline void *ebuf_pool_pop(int cls)
{
  ebuf_bucket *b = &ebuf_buckets[cls];
  if (atomic_load_explicit(&b->count, memory_order_relaxed) == 0) return NULL;
  if (pthread_mutex_trylock(&b->lock) != 0) return NULL;
  int c = atomic_load_explicit(&b->count, memory_order_relaxed);
  void *ptr = NULL;
  if (c > 0) {
    c--;
    ptr = b->slots[c];
    b->slots[c] = NULL;
    atomic_store_explicit(&b->count, c, memory_order_relaxed);
    atomic_fetch_sub_explicit(&ebuf_pool_bytes, ebuf_class_sizes[cls],
                              memory_order_relaxed);
  }
  pthread_mutex_unlock(&b->lock);
  return ptr;
}

static inline void ebuf_pool_free(void *ptr)
{
  if (ptr == NULL) return;
#ifdef __GLIBC__
  size_t usable = malloc_usable_size(ptr);
  int cls = ebuf_class_for_usable(usable);
  if (cls >= 0) {
    size_t csz = ebuf_class_sizes[cls];
    ebuf_bucket *b = &ebuf_buckets[cls];
    int max_s = ebuf_class_max_slots[cls];
    if (atomic_load_explicit(&ebuf_pool_bytes, memory_order_relaxed) + csz <= EBUF_POOL_MAX_BYTES
        && atomic_load_explicit(&b->count, memory_order_relaxed) < max_s
        && pthread_mutex_trylock(&b->lock) == 0) {
      int c = atomic_load_explicit(&b->count, memory_order_relaxed);
      if (c < max_s) {
        size_t prev = atomic_fetch_add_explicit(&ebuf_pool_bytes, csz,
                                                memory_order_relaxed);
        if (prev + csz <= EBUF_POOL_MAX_BYTES) {
          b->slots[c] = ptr;
          atomic_store_explicit(&b->count, c + 1, memory_order_relaxed);
          pthread_mutex_unlock(&b->lock);
          return;
        }
        atomic_fetch_sub_explicit(&ebuf_pool_bytes, csz, memory_order_relaxed);
      }
      pthread_mutex_unlock(&b->lock);
    }
  }
#endif
  free(ptr);
}

static value ebuf_create(int kind_flag, size_t elt_size, intnat n)
{
  if (n < 0) caml_invalid_argument("Engine_buffer.create: negative length");
  if ((size_t)n > SIZE_MAX / elt_size) caml_raise_out_of_memory();
  size_t req = (size_t)n * elt_size;
  void *ptr = NULL;
  if (req >= EBUF_POOL_MIN && req <= EBUF_POOL_MAX) {
    int cls = ebuf_class_for_req(req);
    ptr = ebuf_pool_pop(cls);
    if (ptr == NULL) {
      ptr = malloc(ebuf_class_sizes[cls]);
      if (ptr == NULL) caml_raise_out_of_memory();
    }
  } else if (req > 0) {
    ptr = malloc(req);
    if (ptr == NULL) caml_raise_out_of_memory();
  }
  intnat dims[1] = { n };
  return caml_ba_alloc(kind_flag | CAML_BA_C_LAYOUT | CAML_BA_MANAGED, 1, ptr, dims);
}

value caml_ebuf_create_i32(value v_n)
{
  return ebuf_create(CAML_BA_INT32, 4, Long_val(v_n));
}

value caml_ebuf_create_i64(value v_n)
{
  return ebuf_create(CAML_BA_INT64, 8, Long_val(v_n));
}

value caml_ebuf_create_u8(value v_n)
{
  return ebuf_create(CAML_BA_UINT8, 1, Long_val(v_n));
}

value caml_ebuf_create_f64(value v_n)
{
  return ebuf_create(CAML_BA_FLOAT64, 8, Long_val(v_n));
}

value caml_ebuf_trim_cache(value v_unit)
{
  (void)v_unit;
  if (atomic_load_explicit(&ebuf_pool_bytes, memory_order_relaxed) == 0)
    return Val_unit;
  void *to_free[EBUF_MAX_SLOTS];
  for (int cls = 0; cls < EBUF_NUM_CLASSES; cls++) {
    ebuf_bucket *b = &ebuf_buckets[cls];
    if (atomic_load_explicit(&b->count, memory_order_relaxed) == 0) continue;
    pthread_mutex_lock(&b->lock);
    int c = atomic_load_explicit(&b->count, memory_order_relaxed);
    for (int i = 0; i < c; i++) {
      to_free[i] = b->slots[i];
      b->slots[i] = NULL;
    }
    atomic_store_explicit(&b->count, 0, memory_order_relaxed);
    if (c > 0) {
      atomic_fetch_sub_explicit(&ebuf_pool_bytes,
                                (size_t)c * ebuf_class_sizes[cls],
                                memory_order_relaxed);
    }
    pthread_mutex_unlock(&b->lock);
    for (int i = 0; i < c; i++) {
      free(to_free[i]);
    }
  }
  return Val_unit;
}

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
    if (b->data != NULL) ebuf_pool_free(b->data);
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
    if (b->data != NULL) ebuf_pool_free(b->data);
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
    size_t req = (size_t)new_len * elt_size;
    void *data = b->data;
#ifdef __GLIBC__
    if (new_len >= old_len && req <= malloc_usable_size(data)) {
      /* Already fits in the allocated capacity: zero-copy, zero-lock. */
    } else
#endif
    {
      size_t alloc_sz = (req >= EBUF_POOL_MIN && req <= EBUF_POOL_MAX)
        ? ebuf_class_sizes[ebuf_class_for_req(req)]
        : req;
      data = realloc(b->data, alloc_sz);
      if (data == NULL) caml_raise_out_of_memory();
    }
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
    if (b->data != NULL) ebuf_pool_free(b->data);
    b->data = NULL;
    b->flags = (b->flags & ~CAML_BA_MANAGED_MASK) | CAML_BA_EXTERNAL;
    b->dim[0] = 0;
  }
  CAMLreturn(v_out);
}

value caml_ebuf_madvise_sequential(value v_ba)
{
  CAMLparam1(v_ba);
#ifdef __linux__
  struct caml_ba_array *b = Caml_ba_array_val(v_ba);
  if (b->num_dims != 1 || b->dim[0] <= 0 || b->data == NULL) CAMLreturn(Val_unit);
  if ((b->flags & CAML_BA_MANAGED_MASK) != CAML_BA_MAPPED_FILE) CAMLreturn(Val_unit);
  size_t elt_size = ba_elt_size(b->flags);
  if (elt_size == 0) CAMLreturn(Val_unit);
  void *data = b->data;
  size_t total = (size_t)b->dim[0] * elt_size;
  caml_enter_blocking_section();
  (void)madvise(data, total, MADV_SEQUENTIAL);
  caml_leave_blocking_section();
#endif
  CAMLreturn(Val_unit);
}

value caml_ebuf_madvise_willneed(value v_ba, intnat byte_off, intnat byte_len)
{
  CAMLparam1(v_ba);
#ifdef __linux__
  struct caml_ba_array *b = Caml_ba_array_val(v_ba);
  if (b->num_dims != 1 || b->dim[0] <= 0 || b->data == NULL) CAMLreturn(Val_unit);
  if ((b->flags & CAML_BA_MANAGED_MASK) != CAML_BA_MAPPED_FILE) CAMLreturn(Val_unit);
  if (byte_off < 0 || byte_len <= 0) CAMLreturn(Val_unit);
  size_t elt_size = ba_elt_size(b->flags);
  if (elt_size == 0) CAMLreturn(Val_unit);
  size_t total = (size_t)b->dim[0] * elt_size;
  if ((size_t)byte_off >= total) CAMLreturn(Val_unit);
  size_t end = (size_t)byte_off + (size_t)byte_len;
  if (end > total) end = total;
  long pg = sysconf(_SC_PAGESIZE);
  if (pg <= 0) CAMLreturn(Val_unit);
  uintptr_t base = (uintptr_t)b->data;
  uintptr_t mask = (uintptr_t)pg - 1;
  uintptr_t alo = (base + (size_t)byte_off) & ~mask;
  uintptr_t ahi = base + end;
  if (ahi > alo) {
    caml_enter_blocking_section();
    (void)madvise((void *)alo, (size_t)(ahi - alo), MADV_WILLNEED);
    caml_leave_blocking_section();
  }
#else
  (void)byte_off; (void)byte_len;
#endif
  CAMLreturn(Val_unit);
}

value caml_ebuf_madvise_willneed_byte(value v_ba, value v_off, value v_len)
{
  return caml_ebuf_madvise_willneed(v_ba, Long_val(v_off), Long_val(v_len));
}

value caml_ebuf_madvise_dontneed(value v_ba, intnat byte_off, intnat byte_len)
{
  CAMLparam1(v_ba);
#ifdef __linux__
  struct caml_ba_array *b = Caml_ba_array_val(v_ba);
  if (b->num_dims != 1 || b->dim[0] <= 0 || b->data == NULL) CAMLreturn(Val_unit);
  if ((b->flags & CAML_BA_MANAGED_MASK) != CAML_BA_MAPPED_FILE) CAMLreturn(Val_unit);
  if (byte_off < 0 || byte_len <= 0) CAMLreturn(Val_unit);
  size_t elt_size = ba_elt_size(b->flags);
  if (elt_size == 0) CAMLreturn(Val_unit);
  size_t total = (size_t)b->dim[0] * elt_size;
  if ((size_t)byte_off >= total) CAMLreturn(Val_unit);
  size_t end = (size_t)byte_off + (size_t)byte_len;
  if (end > total) end = total;
  long pg = sysconf(_SC_PAGESIZE);
  if (pg <= 0) CAMLreturn(Val_unit);
  uintptr_t base = (uintptr_t)b->data;
  uintptr_t lo = base + (size_t)byte_off;
  uintptr_t hi = base + end;
  /* Page-align inward so adjacent unconsumed pages are never dropped, except
     when releasing the entire mapping [0, total) from its page-aligned base. */
  uintptr_t mask = (uintptr_t)pg - 1;
  uintptr_t alo = (byte_off == 0) ? (lo & ~mask) : ((lo + mask) & ~mask);
  uintptr_t ahi = (end == total) ? hi : (hi & ~mask);
  if (ahi > alo) {
    caml_enter_blocking_section();
    (void)madvise((void *)alo, (size_t)(ahi - alo), MADV_DONTNEED);
    caml_leave_blocking_section();
  }
#else
  (void)byte_off; (void)byte_len;
#endif
  CAMLreturn(Val_unit);
}

value caml_ebuf_madvise_dontneed_byte(value v_ba, value v_off, value v_len)
{
  return caml_ebuf_madvise_dontneed(v_ba, Long_val(v_off), Long_val(v_len));
}

value caml_ebuf_fadvise_dontneed_path(value v_path, intnat byte_off, intnat byte_len)
{
  CAMLparam1(v_path);
#ifdef __linux__
  if (byte_off < 0 || byte_len <= 0) CAMLreturn(Val_unit);
  long pg = sysconf(_SC_PAGESIZE);
  if (pg <= 0) CAMLreturn(Val_unit);
  size_t mask = (size_t)pg - 1;
  size_t lo = (size_t)byte_off;
  size_t hi = lo + (size_t)byte_len;
  size_t alo = (lo == 0) ? 0 : ((lo + mask) & ~mask);
  size_t ahi = hi & ~mask;
  if (ahi <= alo) CAMLreturn(Val_unit);
  char stack_path[512];
  size_t plen = caml_string_length(v_path);
  char *path_copy = plen < sizeof(stack_path) ? stack_path : (char *)malloc(plen + 1);
  if (path_copy != NULL) {
    memcpy(path_copy, String_val(v_path), plen + 1);
    caml_enter_blocking_section();
    int fd = open(path_copy, O_RDONLY);
    if (fd >= 0) {
      (void)posix_fadvise(fd, (off_t)alo, (off_t)(ahi - alo), POSIX_FADV_DONTNEED);
      close(fd);
    }
    caml_leave_blocking_section();
    if (path_copy != stack_path) free(path_copy);
  }
#else
  (void)byte_off; (void)byte_len;
#endif
  CAMLreturn(Val_unit);
}

value caml_ebuf_fadvise_dontneed_path_byte(value v_path, value v_off, value v_len)
{
  return caml_ebuf_fadvise_dontneed_path(v_path, Long_val(v_off), Long_val(v_len));
}
