/* Fast zlib inflation for OSM PBF blobs via libdeflate, using thread-local
   decompressor and scratch buffers and releasing the OCaml runtime lock so
   multi-domain PBF loading never stalls stop-the-world GC barriers. */

#include <libdeflate.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#define MAX_RETAINED_BUF (8u * 1024u * 1024u)

typedef struct {
  struct libdeflate_decompressor *decomp;
  unsigned char *in_buf;
  size_t in_cap;
  unsigned char *out_buf;
  size_t out_cap;
} pbf_inflate_tls;

static pthread_key_t tls_key;
static pthread_once_t tls_once = PTHREAD_ONCE_INIT;

static void destroy_tls(void *ptr)
{
  pbf_inflate_tls *t = (pbf_inflate_tls *)ptr;
  if (!t) return;
  if (t->decomp) libdeflate_free_decompressor(t->decomp);
  free(t->in_buf);
  free(t->out_buf);
  free(t);
}

static void init_tls_key(void)
{
  pthread_key_create(&tls_key, destroy_tls);
}

static pbf_inflate_tls *get_tls(void)
{
  pthread_once(&tls_once, init_tls_key);
  pbf_inflate_tls *t = (pbf_inflate_tls *)pthread_getspecific(tls_key);
  if (!t) {
    t = (pbf_inflate_tls *)calloc(1, sizeof(pbf_inflate_tls));
    if (!t) caml_raise_out_of_memory();
    t->decomp = libdeflate_alloc_decompressor();
    if (!t->decomp) {
      free(t);
      caml_raise_out_of_memory();
    }
    pthread_setspecific(tls_key, t);
  }
  return t;
}

value caml_pbf_inflate_zlib(value v_src, value v_pos, value v_len, value v_raw_size)
{
  CAMLparam1(v_src);
  CAMLlocal1(res);
  intnat pos = Long_val(v_pos);
  intnat len = Long_val(v_len);
  intnat raw_size = Long_val(v_raw_size);
  intnat src_len = caml_string_length(v_src);

  if (pos < 0 || len < 0 || pos > src_len - len || raw_size < 0)
    caml_invalid_argument("Osm_pbf.File.inflate: invalid bounds");

  pbf_inflate_tls *t = get_tls();

  unsigned char *in_buf = NULL;
  int free_in = 0;
  if (len > 0) {
    size_t ulen = (size_t)len;
    if (ulen <= MAX_RETAINED_BUF) {
      if (t->in_cap < ulen) {
        size_t cap = t->in_cap ? t->in_cap : 65536;
        while (cap < ulen) cap *= 2;
        if (cap > MAX_RETAINED_BUF) cap = MAX_RETAINED_BUF;
        unsigned char *p = (unsigned char *)realloc(t->in_buf, cap);
        if (!p) caml_raise_out_of_memory();
        t->in_buf = p;
        t->in_cap = cap;
      }
      in_buf = t->in_buf;
    } else {
      in_buf = (unsigned char *)malloc(ulen);
      if (!in_buf) caml_raise_out_of_memory();
      free_in = 1;
    }
    memcpy(in_buf, Bytes_val(v_src) + pos, ulen);
  }

  unsigned char *out_buf = NULL;
  int free_out = 0;
  if (raw_size > 0) {
    size_t uraw = (size_t)raw_size;
    if (uraw <= MAX_RETAINED_BUF) {
      if (t->out_cap < uraw) {
        size_t cap = t->out_cap ? t->out_cap : 131072;
        while (cap < uraw) cap *= 2;
        if (cap > MAX_RETAINED_BUF) cap = MAX_RETAINED_BUF;
        unsigned char *p = (unsigned char *)realloc(t->out_buf, cap);
        if (!p) {
          if (free_in) free(in_buf);
          caml_raise_out_of_memory();
        }
        t->out_buf = p;
        t->out_cap = cap;
      }
      out_buf = t->out_buf;
    } else {
      out_buf = (unsigned char *)malloc(uraw);
      if (!out_buf) {
        if (free_in) free(in_buf);
        caml_raise_out_of_memory();
      }
      free_out = 1;
    }
  }

  size_t actual_in = 0;
  size_t actual_out = 0;
  enum libdeflate_result rc;

  caml_release_runtime_system();
  rc = libdeflate_zlib_decompress_ex(
      t->decomp,
      in_buf ? (const void *)in_buf : (const void *)"",
      (size_t)len,
      out_buf ? (void *)out_buf : (void *)"",
      (size_t)raw_size,
      &actual_in,
      &actual_out);
  caml_acquire_runtime_system();

  if (free_in) free(in_buf);

  if (rc != LIBDEFLATE_SUCCESS) {
    if (free_out) free(out_buf);
    char err[160];
    if (rc == LIBDEFLATE_INSUFFICIENT_SPACE) {
      snprintf(err, sizeof(err), "zlib: data does not inflate to raw_size %ld", (long)raw_size);
    } else if (rc == LIBDEFLATE_SHORT_OUTPUT) {
      snprintf(err, sizeof(err), "zlib: inflated to %ld bytes, raw_size is %ld",
               (long)actual_out, (long)raw_size);
    } else {
      snprintf(err, sizeof(err), "zlib: inflate: invalid or corrupt stream");
    }
    caml_failwith(err);
  }
  if ((intnat)actual_out != raw_size) {
    if (free_out) free(out_buf);
    char err[160];
    snprintf(err, sizeof(err), "zlib: inflated to %ld bytes, raw_size is %ld",
             (long)actual_out, (long)raw_size);
    caml_failwith(err);
  }
  if ((intnat)actual_in != len) {
    if (free_out) free(out_buf);
    char err[160];
    snprintf(err, sizeof(err), "zlib: %ld trailing bytes after the stream",
             (long)(len - (intnat)actual_in));
    caml_failwith(err);
  }

  res = caml_alloc_initialized_string(
      (mlsize_t)raw_size,
      (const char *)(out_buf ? out_buf : (const unsigned char *)""));
  if (free_out) free(out_buf);
  CAMLreturn(res);
}
