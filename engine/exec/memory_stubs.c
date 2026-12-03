/* Allocator settings for column buffers (bigarrays, allocated with malloc).

   With glibc's default, buffers below a threshold that grows up to 32 MB come from
   malloc's arenas; freed, they leave holes that are not given back to the system, and
   the process keeps gigabytes of free memory (measured on Ile-de-France: 3.4 GB of
   anonymous memory left after a full major GC, 0.7 GB with a 16 kB threshold). A fixed,
   small threshold makes such buffers separate mappings, unmapped when freed. */

#include <caml/mlvalues.h>
#ifdef __GLIBC__
#include <malloc.h>
#endif

value osmng_set_mmap_threshold(value bytes)
{
#ifdef __GLIBC__
  return Val_bool(mallopt(M_MMAP_THRESHOLD, Int_val(bytes)) == 1);
#else
  (void)bytes;
  return Val_false;
#endif
}
