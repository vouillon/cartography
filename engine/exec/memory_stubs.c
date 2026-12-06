/* Allocator settings for column buffers (bigarrays, allocated with malloc).

   Setting M_MMAP_THRESHOLD to 16 kB avoided glibc arena retention, but forced every
   4K-65K batch bigarray through mmap/munmap + zero-page faults + cross-domain TLB
   shootdowns (~7.8M page faults and ~20 s sys time on IdF). Instead, we set a
   budget-scaled threshold (up to 8 MB, so hot batch bigarrays recycle inside glibc
   arenas while huge arrays still mmap/munmap directly) and call malloc_trim(0) at
   query boundaries to release free arena pages back to the OS via MADV_DONTNEED. */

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

value osmng_malloc_trim(value unit)
{
  (void)unit;
#ifdef __GLIBC__
  return Val_bool(malloc_trim(0) == 1);
#else
  return Val_false;
#endif
}
