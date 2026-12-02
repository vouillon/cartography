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

/// Stable LSD radix sort of `len` (key, index) pairs by key (unsigned), 11-bit digits;
/// only the low `bits` bits of the keys may be non-zero. Digit positions where every
/// key agrees are skipped. The result ends in `keys`/`idx`; `tmp_*` are scratch.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_radix_sort(
    keys: *mut u64,
    idx: *mut u32,
    tmp_keys: *mut u64,
    tmp_idx: *mut u32,
    len: usize,
    bits: usize,
) {
    if len < 2 || bits == 0 {
        return;
    }
    let (keys, idx, tmp_keys, tmp_idx) = unsafe {
        (
            std::slice::from_raw_parts_mut(keys, len),
            std::slice::from_raw_parts_mut(idx, len),
            std::slice::from_raw_parts_mut(tmp_keys, len),
            std::slice::from_raw_parts_mut(tmp_idx, len),
        )
    };
    radix_sort(keys, idx, tmp_keys, tmp_idx, bits);
}

const DIGIT_BITS: usize = 11;
const BUCKETS: usize = 1 << DIGIT_BITS;

fn radix_sort(keys: &mut [u64], idx: &mut [u32], tmp_keys: &mut [u64], tmp_idx: &mut [u32], bits: usize) {
    let len = keys.len();
    let passes = bits.min(64).div_ceil(DIGIT_BITS);
    let mut counts = vec![0usize; passes * BUCKETS];
    for &k in keys.iter() {
        for p in 0..passes {
            let d = ((k >> (p * DIGIT_BITS)) as usize) & (BUCKETS - 1);
            counts[p * BUCKETS + d] += 1;
        }
    }
    let first = keys[0];
    let mut in_tmp = false;
    for p in 0..passes {
        let shift = p * DIGIT_BITS;
        let count = &mut counts[p * BUCKETS..(p + 1) * BUCKETS];
        let d0 = ((first >> shift) as usize) & (BUCKETS - 1);
        if count[d0] == len {
            continue;
        }
        let mut sum = 0;
        for c in count.iter_mut() {
            let n = *c;
            *c = sum;
            sum += n;
        }
        let (sk, si, dk, di): (&[u64], &[u32], &mut [u64], &mut [u32]) = if in_tmp {
            (&*tmp_keys, &*tmp_idx, &mut *keys, &mut *idx)
        } else {
            (&*keys, &*idx, &mut *tmp_keys, &mut *tmp_idx)
        };
        for i in 0..len {
            let k = sk[i];
            let d = ((k >> shift) as usize) & (BUCKETS - 1);
            let pos = count[d];
            count[d] = pos + 1;
            dk[pos] = k;
            di[pos] = si[i];
        }
        in_tmp = !in_tmp;
    }
    if in_tmp {
        keys.copy_from_slice(tmp_keys);
        idx.copy_from_slice(tmp_idx);
    }
}
