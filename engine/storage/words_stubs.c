#include <errno.h>
#include <stdint.h>
#include <unistd.h>
#include <caml/mlvalues.h>
#include <caml/bigarray.h>
#include <caml/memory.h>
#include <caml/threads.h>

/* Writes [len] int64 words (little-endian) directly from a Bigarray to [fd],
   returning 0 on success or -errno on failure. Releases the runtime lock for
   writes >= 64 KB so other domains can run concurrently during I/O. */
value caml_words_write_fd(value v_fd, value v_ba, value v_len)
{
  CAMLparam1(v_ba);
  int fd = Int_val(v_fd);
  intnat nwords = Long_val(v_len);
  if (nwords <= 0) CAMLreturn(Val_int(0));

  const char *p = (const char *)Caml_ba_data_val(v_ba);
  size_t remaining = (size_t)nwords * 8;
  int release = remaining >= 65536;
  int err = 0;

  if (release) caml_enter_blocking_section();
  while (remaining > 0) {
    ssize_t w = write(fd, p, remaining);
    if (w < 0) {
      if (errno == EINTR) continue;
      err = errno;
      break;
    }
    if (w == 0) {
      err = EIO;
      break;
    }
    p += w;
    remaining -= (size_t)w;
  }
  if (release) caml_leave_blocking_section();

  CAMLreturn(Val_int(-err));
}
