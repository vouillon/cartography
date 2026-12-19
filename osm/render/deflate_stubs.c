/* Thread-local raw-deflate (windowBits = -15) with runtime lock release.
   Produces bit-for-bit identical output to camlzip's Zlib.deflate_init level false
   while releasing the OCaml 5 domain lock during compression and reusing the
   z_stream across chunks. */

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>
#include <stdlib.h>
#include <string.h>
#include <zlib.h>

typedef struct {
  z_stream zs;
  int initialized;
  int level;
  unsigned char *in_buf;
  size_t in_cap;
  unsigned char *out_buf;
  size_t out_cap;
} tls_deflate_t;

static _Thread_local tls_deflate_t tls_def = {0};

static int ensure_buf(unsigned char **buf, size_t *cap, size_t need) {
  if (*cap >= need) return 1;
  size_t next = *cap ? *cap : 65536;
  while (next < need) {
    if (next > ((size_t)-1) / 2) {
      next = need;
      break;
    }
    next *= 2;
  }
  unsigned char *p = (unsigned char *)realloc(*buf, next);
  if (!p) return 0;
  *buf = p;
  *cap = next;
  return 1;
}

static void maybe_trim(unsigned char **buf, size_t *cap) {
  if (*cap > (4u << 20)) {
    free(*buf);
    *buf = NULL;
    *cap = 0;
  }
}

CAMLprim value caml_osm_render_deflate_raw(value v_level, value v_src) {
  CAMLparam2(v_level, v_src);
  int level = Int_val(v_level);
  size_t src_len = (size_t)caml_string_length(v_src);

  tls_deflate_t *st = &tls_def;
  if (src_len > 0) {
    if (!ensure_buf(&st->in_buf, &st->in_cap, src_len)) {
      caml_failwith("deflate_raw: out of memory");
    }
    memcpy(st->in_buf, String_val(v_src), src_len);
  }

  int zerr = Z_OK;
  size_t out_len = 0;
  int oom = 0;

  caml_release_runtime_system();

  if (!st->initialized) {
    memset(&st->zs, 0, sizeof(st->zs));
    zerr = deflateInit2(&st->zs, level, Z_DEFLATED, -15, 8, Z_DEFAULT_STRATEGY);
    if (zerr == Z_OK) {
      st->initialized = 1;
      st->level = level;
    }
  } else if (st->level != level) {
    deflateEnd(&st->zs);
    memset(&st->zs, 0, sizeof(st->zs));
    zerr = deflateInit2(&st->zs, level, Z_DEFLATED, -15, 8, Z_DEFAULT_STRATEGY);
    if (zerr == Z_OK) {
      st->level = level;
    } else {
      st->initialized = 0;
    }
  } else {
    zerr = deflateReset(&st->zs);
  }

  if (zerr == Z_OK) {
    size_t bound = (size_t)deflateBound(&st->zs, (uLong)src_len) + 64;
    if (!ensure_buf(&st->out_buf, &st->out_cap, bound)) {
      oom = 1;
    } else {
      st->zs.next_in = (Bytef *)(src_len > 0 ? st->in_buf : (unsigned char *)"");
      st->zs.avail_in = (uInt)src_len;
      st->zs.next_out = (Bytef *)st->out_buf;
      st->zs.avail_out = (uInt)st->out_cap;
      int ret = deflate(&st->zs, Z_FINISH);
      while (ret == Z_OK || (ret == Z_BUF_ERROR && st->zs.avail_out == 0)) {
        size_t have = st->out_cap - (size_t)st->zs.avail_out;
        if (!ensure_buf(&st->out_buf, &st->out_cap, st->out_cap * 2)) {
          oom = 1;
          break;
        }
        st->zs.next_out = (Bytef *)(st->out_buf + have);
        st->zs.avail_out = (uInt)(st->out_cap - have);
        ret = deflate(&st->zs, Z_FINISH);
      }
      if (!oom) {
        if (ret != Z_STREAM_END) {
          zerr = ret;
        } else {
          out_len = (size_t)st->zs.total_out;
        }
      }
    }
  }

  caml_acquire_runtime_system();

  if (oom) {
    maybe_trim(&st->in_buf, &st->in_cap);
    maybe_trim(&st->out_buf, &st->out_cap);
    caml_failwith("deflate_raw: out of memory");
  }
  if (zerr != Z_OK) {
    maybe_trim(&st->in_buf, &st->in_cap);
    maybe_trim(&st->out_buf, &st->out_cap);
    caml_failwith("deflate_raw: zlib error");
  }

  value res = caml_alloc_initialized_string(
      (mlsize_t)out_len, (const char *)(out_len > 0 ? st->out_buf : (unsigned char *)""));
  maybe_trim(&st->in_buf, &st->in_cap);
  maybe_trim(&st->out_buf, &st->out_cap);
  CAMLreturn(res);
}
