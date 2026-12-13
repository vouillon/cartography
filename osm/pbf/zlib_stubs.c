/* Zlib inflation for OSM PBF blobs, releasing the OCaml runtime lock so
   multi-domain PBF loading does not stall stop-the-world GC barriers inside libz. */

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <zlib.h>

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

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

  unsigned char *in_buf = NULL;
  unsigned char *out_buf = NULL;
  if (len > 0) {
    in_buf = (unsigned char *)malloc((size_t)len);
    if (!in_buf) caml_raise_out_of_memory();
    memcpy(in_buf, Bytes_val(v_src) + pos, (size_t)len);
  }
  if (raw_size > 0) {
    out_buf = (unsigned char *)malloc((size_t)raw_size);
    if (!out_buf) {
      free(in_buf);
      caml_raise_out_of_memory();
    }
  }

  z_stream zs;
  memset(&zs, 0, sizeof(zs));
  zs.next_in = in_buf;
  zs.avail_in = (uInt)len;
  zs.next_out = out_buf;
  zs.avail_out = (uInt)raw_size;

  int rc_init = Z_OK;
  int rc_inf = Z_OK;
  intnat used_out = 0;
  intnat rem_in = 0;
  char err[160];
  err[0] = '\0';

  caml_release_runtime_system();
  rc_init = inflateInit(&zs);
  if (rc_init == Z_OK) {
    rc_inf = inflate(&zs, Z_FINISH);
    used_out = (intnat)zs.total_out;
    rem_in = (intnat)zs.avail_in;
    if (rc_inf != Z_STREAM_END && rc_inf != Z_OK && rc_inf != Z_BUF_ERROR) {
      snprintf(err, sizeof(err), "zlib: inflate: %s", zs.msg ? zs.msg : zError(rc_inf));
    }
    inflateEnd(&zs);
  } else {
    snprintf(err, sizeof(err), "zlib: inflateInit: %s", zs.msg ? zs.msg : zError(rc_init));
  }
  caml_acquire_runtime_system();

  free(in_buf);

  if (rc_init != Z_OK) {
    free(out_buf);
    caml_failwith(err);
  }
  if (err[0] != '\0') {
    free(out_buf);
    caml_failwith(err);
  }
  if (rc_inf != Z_STREAM_END) {
    free(out_buf);
    snprintf(err, sizeof(err), "zlib: data does not inflate to raw_size %ld", (long)raw_size);
    caml_failwith(err);
  }
  if (used_out != raw_size) {
    free(out_buf);
    snprintf(err, sizeof(err), "zlib: inflated to %ld bytes, raw_size is %ld", (long)used_out,
             (long)raw_size);
    caml_failwith(err);
  }
  if (rem_in != 0) {
    free(out_buf);
    snprintf(err, sizeof(err), "zlib: %ld trailing bytes after the stream", (long)rem_in);
    caml_failwith(err);
  }

  res = caml_alloc_initialized_string((mlsize_t)raw_size, (const char *)(out_buf ? out_buf : (const unsigned char *)""));
  free(out_buf);
  CAMLreturn(res);
}
