/* Allocator settings for column buffers (bigarrays, allocated with malloc).

   Setting M_MMAP_THRESHOLD to 16 kB avoided glibc arena retention, but forced every
   4K-65K batch bigarray through mmap/munmap + zero-page faults + cross-domain TLB
   shootdowns (~7.8M page faults and ~20 s sys time on IdF). Instead, we set a
   budget-scaled M_MMAP_THRESHOLD (up to 8 MB, so hot batch bigarrays recycle inside
   glibc arenas while huge arrays still mmap/munmap directly) together with a matching
   M_TRIM_THRESHOLD (up to 32 MB — without it, explicit M_MMAP_THRESHOLD leaves
   M_TRIM_THRESHOLD stuck at 128 kB and every freed >128 kB chunk calls systrim/MADV_DONTNEED)
   and call malloc_trim(0) at query boundaries to release free arena pages back to the OS. */

#include <caml/mlvalues.h>
#ifdef __GLIBC__
#include <malloc.h>
#endif

value osmng_set_mmap_threshold(value bytes)
{
#ifdef __GLIBC__
  intnat thresh = Int_val(bytes);
  intnat trim = thresh * 4;
  if (trim < (2 << 20)) trim = (2 << 20);
  if (trim > (32 << 20)) trim = (32 << 20);
  int ok1 = mallopt(M_MMAP_THRESHOLD, (int)thresh) == 1;
  int ok2 = mallopt(M_TRIM_THRESHOLD, (int)trim) == 1;
  return Val_bool(ok1 && ok2);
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
