//! Hot kernels behind a C ABI: raw pointers and lengths in, counts or scalars out.
//!
//! Callers guarantee that `ptr` points to `len` initialised, aligned elements.
//! `ptr` may be null when `len == 0` (an empty Bigarray can have a null data
//! pointer), and `slice::from_raw_parts` forbids null even for empty slices,
//! hence the early returns.

/// Sum of `len` int32 values, accumulated in i64 with wrapping.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_sum_i32(ptr: *const i32, len: usize) -> i64 {
    if len == 0 {
        return 0;
    }
    let src = unsafe { std::slice::from_raw_parts(ptr, len) };
    src.iter().fold(0i64, |acc, &x| acc.wrapping_add(x as i64))
}

/// In-place delta decoding (inclusive prefix sum) of `len` int64 values, wrapping.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_delta_decode_i64(ptr: *mut i64, len: usize) {
    if len == 0 {
        return;
    }
    let buf = unsafe { std::slice::from_raw_parts_mut(ptr, len) };
    let mut acc = 0i64;
    for x in buf.iter_mut() {
        acc = acc.wrapping_add(*x);
        *x = acc;
    }
}
