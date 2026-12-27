//! Hot kernels behind a C ABI: raw pointers and lengths in, counts or scalars out.
//!
//! Callers guarantee that `ptr` points to `len` initialised, aligned elements.
//! `ptr` may be null when `len == 0` (an empty Bigarray can have a null data
//! pointer), and `slice::from_raw_parts` forbids null even for empty slices,
//! hence the early returns.

mod codec_simd;
mod csr;
mod deflate;
mod geom;
mod sha256;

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

const RADIX_BITS: usize = 8;
const RADIX_BUCKETS: usize = 1 << RADIX_BITS;
const RADIX_MASK: usize = RADIX_BUCKETS - 1;
const RADIX_BUF_LEN: usize = 8;

#[repr(align(32))]
struct RadixBufs {
    keys: [[u64; RADIX_BUF_LEN]; RADIX_BUCKETS],
    idx: [[u32; RADIX_BUF_LEN]; RADIX_BUCKETS],
}

thread_local! {
    static RADIX_BUFS: std::cell::UnsafeCell<Box<RadixBufs>> = std::cell::UnsafeCell::new(
        Box::new(RadixBufs {
            keys: [[0u64; RADIX_BUF_LEN]; RADIX_BUCKETS],
            idx: [[0u32; RADIX_BUF_LEN]; RADIX_BUCKETS],
        })
    );
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn radix_scatter_buffered_nt_avx2<const K32: bool, const I32: bool>(
    sk: &[u64],
    si: &[u32],
    dk: &mut [u64],
    di: &mut [u32],
    count: &mut [usize; RADIX_BUCKETS],
    shift: usize,
) {
    use std::arch::x86_64::*;
    let len = sk.len();
    let skp = sk.as_ptr();
    let sip = si.as_ptr();
    let dkp = dk.as_mut_ptr();
    let dip = di.as_mut_ptr();
    let mut bpos = [0u8; RADIX_BUCKETS];
    for d in 0..RADIX_BUCKETS {
        bpos[d] = (count[d] & (RADIX_BUF_LEN - 1)) as u8;
    }

    RADIX_BUFS.with(|cell| {
        let bufs = unsafe { &mut *cell.get() };
        for i in 0..len {
            unsafe {
                let k = *skp.add(i);
                let v = *sip.add(i);
                let d = ((k >> shift) as usize) & RADIX_MASK;
                let n = *bpos.get_unchecked(d) as usize;
                *bufs.keys.get_unchecked_mut(d).get_unchecked_mut(n) = k;
                *bufs.idx.get_unchecked_mut(d).get_unchecked_mut(n) = v;
                let n1 = n + 1;
                if n1 == RADIX_BUF_LEN {
                    let cptr = count.get_unchecked_mut(d);
                    let pos = *cptr;
                    let s = pos & (RADIX_BUF_LEN - 1);
                    if s == 0 {
                        if K32 {
                            let kp = bufs.keys.get_unchecked(d).as_ptr() as *const __m256i;
                            let dp = dkp.add(pos) as *mut __m256i;
                            _mm256_stream_si256(dp, _mm256_load_si256(kp));
                            _mm256_stream_si256(dp.add(1), _mm256_load_si256(kp.add(1)));
                        } else {
                            let kp = bufs.keys.get_unchecked(d).as_ptr() as *const __m128i;
                            let dp = dkp.add(pos) as *mut __m128i;
                            _mm_stream_si128(dp, _mm_load_si128(kp));
                            _mm_stream_si128(dp.add(1), _mm_load_si128(kp.add(1)));
                            _mm_stream_si128(dp.add(2), _mm_load_si128(kp.add(2)));
                            _mm_stream_si128(dp.add(3), _mm_load_si128(kp.add(3)));
                        }
                        if I32 {
                            let ip = bufs.idx.get_unchecked(d).as_ptr() as *const __m256i;
                            _mm256_stream_si256(
                                dip.add(pos) as *mut __m256i,
                                _mm256_load_si256(ip),
                            );
                        } else {
                            let ip = bufs.idx.get_unchecked(d).as_ptr() as *const __m128i;
                            let dp = dip.add(pos) as *mut __m128i;
                            _mm_stream_si128(dp, _mm_load_si128(ip));
                            _mm_stream_si128(dp.add(1), _mm_load_si128(ip.add(1)));
                        }
                        *cptr = pos + RADIX_BUF_LEN;
                    } else {
                        let cnt = RADIX_BUF_LEN - s;
                        std::ptr::copy_nonoverlapping(
                            bufs.keys.get_unchecked(d).as_ptr().add(s),
                            dkp.add(pos),
                            cnt,
                        );
                        std::ptr::copy_nonoverlapping(
                            bufs.idx.get_unchecked(d).as_ptr().add(s),
                            dip.add(pos),
                            cnt,
                        );
                        *cptr = pos + cnt;
                    }
                    *bpos.get_unchecked_mut(d) = 0;
                } else {
                    *bpos.get_unchecked_mut(d) = n1 as u8;
                }
            }
        }
        for d in 0..RADIX_BUCKETS {
            unsafe {
                let cptr = count.get_unchecked_mut(d);
                let pos = *cptr;
                let s = pos & (RADIX_BUF_LEN - 1);
                let end = *bpos.get_unchecked(d) as usize;
                if end > s {
                    let cnt = end - s;
                    std::ptr::copy_nonoverlapping(
                        bufs.keys.get_unchecked(d).as_ptr().add(s),
                        dkp.add(pos),
                        cnt,
                    );
                    std::ptr::copy_nonoverlapping(
                        bufs.idx.get_unchecked(d).as_ptr().add(s),
                        dip.add(pos),
                        cnt,
                    );
                    *cptr = pos + cnt;
                }
            }
        }
        _mm_sfence();
    });
}

#[inline(never)]
fn radix_scatter_direct(
    sk: &[u64],
    si: &[u32],
    dk: &mut [u64],
    di: &mut [u32],
    count: &mut [usize; RADIX_BUCKETS],
    shift: usize,
) {
    let len = sk.len();
    let skp = sk.as_ptr();
    let sip = si.as_ptr();
    let dkp = dk.as_mut_ptr();
    let dip = di.as_mut_ptr();
    for i in 0..len {
        unsafe {
            let k = *skp.add(i);
            let d = ((k >> shift) as usize) & RADIX_MASK;
            let cptr = count.get_unchecked_mut(d);
            let pos = *cptr;
            *cptr = pos + 1;
            *dkp.add(pos) = k;
            *dip.add(pos) = *sip.add(i);
        }
    }
}

#[inline(never)]
fn radix_scatter_buffered(
    sk: &[u64],
    si: &[u32],
    dk: &mut [u64],
    di: &mut [u32],
    count: &mut [usize; RADIX_BUCKETS],
    shift: usize,
) {
    let len = sk.len();
    let skp = sk.as_ptr();
    let sip = si.as_ptr();
    let dkp = dk.as_mut_ptr();
    let dip = di.as_mut_ptr();
    let mut blen = [0u8; RADIX_BUCKETS];

    RADIX_BUFS.with(|cell| {
        let bufs = unsafe { &mut *cell.get() };
        for i in 0..len {
            unsafe {
                let k = *skp.add(i);
                let v = *sip.add(i);
                let d = ((k >> shift) as usize) & RADIX_MASK;
                let n = *blen.get_unchecked(d) as usize;
                *bufs.keys.get_unchecked_mut(d).get_unchecked_mut(n) = k;
                *bufs.idx.get_unchecked_mut(d).get_unchecked_mut(n) = v;
                let n1 = n + 1;
                if n1 == RADIX_BUF_LEN {
                    let cptr = count.get_unchecked_mut(d);
                    let pos = *cptr;
                    *cptr = pos + RADIX_BUF_LEN;
                    std::ptr::copy_nonoverlapping(
                        bufs.keys.get_unchecked(d).as_ptr(),
                        dkp.add(pos),
                        RADIX_BUF_LEN,
                    );
                    std::ptr::copy_nonoverlapping(
                        bufs.idx.get_unchecked(d).as_ptr(),
                        dip.add(pos),
                        RADIX_BUF_LEN,
                    );
                    *blen.get_unchecked_mut(d) = 0;
                } else {
                    *blen.get_unchecked_mut(d) = n1 as u8;
                }
            }
        }
        for d in 0..RADIX_BUCKETS {
            let n = unsafe { *blen.get_unchecked(d) } as usize;
            if n > 0 {
                unsafe {
                    let cptr = count.get_unchecked_mut(d);
                    let pos = *cptr;
                    *cptr = pos + n;
                    std::ptr::copy_nonoverlapping(
                        bufs.keys.get_unchecked(d).as_ptr(),
                        dkp.add(pos),
                        n,
                    );
                    std::ptr::copy_nonoverlapping(
                        bufs.idx.get_unchecked(d).as_ptr(),
                        dip.add(pos),
                        n,
                    );
                }
            }
        }
    });
}

fn radix_sort(
    keys: &mut [u64],
    idx: &mut [u32],
    tmp_keys: &mut [u64],
    tmp_idx: &mut [u32],
    bits: usize,
) {
    let len = keys.len();
    let max_passes = bits.min(64).div_ceil(RADIX_BITS);
    let mut counts = [[0usize; RADIX_BUCKETS]; 8];
    let first = unsafe { *keys.get_unchecked(0) };
    let mut prev = first;
    let mut sorted = true;
    let mut or_diff = 0u64;

    macro_rules! hist_loop {
        ($($p:literal),+) => {
            for &k in keys.iter() {
                sorted &= k >= prev;
                prev = k;
                or_diff |= k ^ first;
                $(
                    unsafe {
                        *counts[$p].get_unchecked_mut(((k >> ($p * RADIX_BITS)) as usize) & RADIX_MASK) += 1;
                    }
                )+
            }
        };
    }

    match max_passes {
        0 => return,
        1 => hist_loop!(0),
        2 => hist_loop!(0, 1),
        3 => hist_loop!(0, 1, 2),
        4 => hist_loop!(0, 1, 2, 3),
        5 => hist_loop!(0, 1, 2, 3, 4),
        6 => hist_loop!(0, 1, 2, 3, 4, 5),
        7 => hist_loop!(0, 1, 2, 3, 4, 5, 6),
        _ => hist_loop!(0, 1, 2, 3, 4, 5, 6, 7),
    }

    if sorted || or_diff == 0 {
        return;
    }

    let mut in_tmp = false;
    for p in 0..max_passes {
        let shift = p * RADIX_BITS;
        if ((or_diff >> shift) & (RADIX_MASK as u64)) == 0 {
            continue;
        }
        let count = &mut counts[p];
        let mut sum = 0usize;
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
        if len >= 4096 {
            #[cfg(target_arch = "x86_64")]
            if len >= 131_072
                && (((dk.as_ptr() as usize) | (di.as_ptr() as usize)) & 15) == 0
                && std::arch::is_x86_feature_detected!("avx2")
            {
                let k32 = ((dk.as_ptr() as usize) & 31) == 0;
                let i32 = ((di.as_ptr() as usize) & 31) == 0;
                unsafe {
                    match (k32, i32) {
                        (true, true) => radix_scatter_buffered_nt_avx2::<true, true>(
                            sk, si, dk, di, count, shift,
                        ),
                        (true, false) => radix_scatter_buffered_nt_avx2::<true, false>(
                            sk, si, dk, di, count, shift,
                        ),
                        (false, true) => radix_scatter_buffered_nt_avx2::<false, true>(
                            sk, si, dk, di, count, shift,
                        ),
                        (false, false) => radix_scatter_buffered_nt_avx2::<false, false>(
                            sk, si, dk, di, count, shift,
                        ),
                    }
                }
            } else {
                radix_scatter_buffered(sk, si, dk, di, count, shift);
            }
            #[cfg(not(target_arch = "x86_64"))]
            radix_scatter_buffered(sk, si, dk, di, count, shift);
        } else {
            radix_scatter_direct(sk, si, dk, di, count, shift);
        }
        in_tmp = !in_tmp;
    }
    if in_tmp {
        keys.copy_from_slice(tmp_keys);
        idx.copy_from_slice(tmp_idx);
    }
}

/// Signed minimum and maximum of `len` (>= 1) int64 values.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_min_max_i64(
    ptr: *const i64,
    len: usize,
    out_min: *mut i64,
    out_max: *mut i64,
) {
    let src = unsafe { std::slice::from_raw_parts(ptr, len) };
    let mut mn = src[0];
    let mut mx = src[0];
    for &v in &src[1..] {
        mn = mn.min(v);
        mx = mx.max(v);
    }
    unsafe {
        *out_min = mn;
        *out_max = mx;
    }
}

/// Signed minimum and maximum of `len` (>= 1) int32 values.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_min_max_i32(
    ptr: *const i32,
    len: usize,
    out_min: *mut i32,
    out_max: *mut i32,
) {
    let src = unsafe { std::slice::from_raw_parts(ptr, len) };
    let mut mn = src[0];
    let mut mx = src[0];
    for &v in &src[1..] {
        mn = mn.min(v);
        mx = mx.max(v);
    }
    unsafe {
        *out_min = mn;
        *out_max = mx;
    }
}

/// Signed minimum and maximum of the `len - 1` wrapping differences `x[i+1] - x[i]` (`len >= 2`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_delta_min_max_i64(
    ptr: *const i64,
    len: usize,
    out_min: *mut i64,
    out_max: *mut i64,
) {
    let src = unsafe { std::slice::from_raw_parts(ptr, len) };
    let d0 = src[1].wrapping_sub(src[0]);
    let mut mn = d0;
    let mut mx = d0;
    for i in 1..(len - 1) {
        let d = src[i + 1].wrapping_sub(src[i]);
        mn = mn.min(d);
        mx = mx.max(d);
    }
    unsafe {
        *out_min = mn;
        *out_max = mx;
    }
}

/// Bit-packs `len` values `(src[k] - base)` of `width` bits (0..=64) into `dst` (LSB-first).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_i64(
    src: *const i64,
    len: usize,
    base: i64,
    width: usize,
    dst: *mut u64,
) {
    if len == 0 || width == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::pack_i64_avx2(src, len, base, width, dst) };
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let nwords = (len * width).div_ceil(64);
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, nwords) };
    if width == 64 {
        for i in 0..len {
            dst[i] = src[i].wrapping_sub(base) as u64;
        }
        return;
    }
    let w = width as u32;
    let mask = (1u64 << w) - 1;
    let mut acc: u64 = 0;
    let mut bits: u32 = 0;
    let mut out_i: usize = 0;
    for &x in src {
        let v = (x.wrapping_sub(base) as u64) & mask;
        acc |= v << bits;
        bits += w;
        if bits >= 64 {
            dst[out_i] = acc;
            out_i += 1;
            bits -= 64;
            acc = v >> (w - bits);
        }
    }
    if bits > 0 {
        dst[out_i] = acc;
    }
}

/// Bit-packs `len - 1` deltas `(src[k+1] - src[k] - base)` of `width` bits (0..=64) into `dst`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_deltas_i64(
    src: *const i64,
    len: usize,
    base: i64,
    width: usize,
    dst: *mut u64,
) {
    let count = len.saturating_sub(1);
    if count == 0 || width == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::pack_deltas_i64_avx2(src, len, base, width, dst) };
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let nwords = (count * width).div_ceil(64);
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, nwords) };
    if width == 64 {
        for k in 0..count {
            dst[k] = src[k + 1].wrapping_sub(src[k]).wrapping_sub(base) as u64;
        }
        return;
    }
    let w = width as u32;
    let mask = (1u64 << w) - 1;
    let mut acc: u64 = 0;
    let mut bits: u32 = 0;
    let mut out_i: usize = 0;
    for k in 0..count {
        let d = src[k + 1].wrapping_sub(src[k]);
        let v = (d.wrapping_sub(base) as u64) & mask;
        acc |= v << bits;
        bits += w;
        if bits >= 64 {
            dst[out_i] = acc;
            out_i += 1;
            bits -= 64;
            acc = v >> (w - bits);
        }
    }
    if bits > 0 {
        dst[out_i] = acc;
    }
}

/// Unpacks `len` values of `width` bits (0..=64) from `words` and adds `base` into `out`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_unpack_i64(
    words: *const u64,
    width: usize,
    base: i64,
    out: *mut i64,
    len: usize,
) {
    if len == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::unpack_i64_avx2(words, width, base, out, len) };
        return;
    }
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    if width == 0 {
        out.fill(base);
        return;
    }
    let nwords = (len * width).div_ceil(64);
    let words = unsafe { std::slice::from_raw_parts(words, nwords) };
    if width == 64 {
        for k in 0..len {
            out[k] = base.wrapping_add(words[k] as i64);
        }
        return;
    }
    let mask = (1u64 << (width as u32)) - 1;
    let mut start = 0usize;
    if width <= 56 {
        let end_bit = ((len - 1) * width + 1).min(nwords * 64 - 56);
        let end_bit4 = end_bit.saturating_sub(3 * width);
        let bytes = words.as_ptr() as *const u8;
        let out_ptr = out.as_mut_ptr();
        let mut k = 0usize;
        let mut bit = 0usize;
        while bit < end_bit4 {
            let b0 = bit;
            let b1 = b0 + width;
            let b2 = b1 + width;
            let b3 = b2 + width;
            // SAFETY: b0..b3 < end_bit => k..k+3 < len and (b_i >> 3) + 8 <= nwords * 8.
            let r0 = unsafe { bytes.add(b0 >> 3).cast::<u64>().read_unaligned() }.to_le();
            let r1 = unsafe { bytes.add(b1 >> 3).cast::<u64>().read_unaligned() }.to_le();
            let r2 = unsafe { bytes.add(b2 >> 3).cast::<u64>().read_unaligned() }.to_le();
            let r3 = unsafe { bytes.add(b3 >> 3).cast::<u64>().read_unaligned() }.to_le();
            unsafe {
                *out_ptr.add(k) = base.wrapping_add(((r0 >> (b0 & 7)) & mask) as i64);
                *out_ptr.add(k + 1) = base.wrapping_add(((r1 >> (b1 & 7)) & mask) as i64);
                *out_ptr.add(k + 2) = base.wrapping_add(((r2 >> (b2 & 7)) & mask) as i64);
                *out_ptr.add(k + 3) = base.wrapping_add(((r3 >> (b3 & 7)) & mask) as i64);
            }
            k += 4;
            bit = b3 + width;
        }
        while bit < end_bit {
            // SAFETY: bit <= (len - 1) * width => k < len; bit <= nwords * 64 - 57 => (bit >> 3) + 8 <= nwords * 8.
            let r = unsafe { bytes.add(bit >> 3).cast::<u64>().read_unaligned() }.to_le();
            unsafe { *out_ptr.add(k) = base.wrapping_add(((r >> (bit & 7)) & mask) as i64) };
            k += 1;
            bit += width;
        }
        start = k;
    }
    let w = width as u32;
    let mut bit = start * width;
    for k in start..len {
        let wi = bit >> 6;
        let sh = (bit & 63) as u32;
        let mut v = words[wi] >> sh;
        if sh + w > 64 {
            v |= words[wi + 1] << (64 - sh);
        }
        out[k] = base.wrapping_add((v & mask) as i64);
        bit += width;
    }
}

/// Unpacks `len` unsigned `width`-bit offsets from 64-bit `words`, adding `base`,
/// directly into `i32` output elements (caller guarantees values fit in `i32`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_unpack_i32(
    words: *const u64,
    width: usize,
    base: i64,
    out: *mut i32,
    len: usize,
) {
    if len == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::unpack_i32_avx2(words, width, base, out, len) };
        return;
    }
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    if width == 0 {
        out.fill(base as i32);
        return;
    }
    let nwords = (len * width).div_ceil(64);
    let words = unsafe { std::slice::from_raw_parts(words, nwords) };
    if width == 64 {
        for k in 0..len {
            out[k] = base.wrapping_add(words[k] as i64) as i32;
        }
        return;
    }
    let mask = (1u64 << (width as u32)) - 1;
    let mut start = 0usize;
    if width <= 56 {
        let end_bit = ((len - 1) * width + 1).min(nwords * 64 - 56);
        let end_bit4 = end_bit.saturating_sub(3 * width);
        let bytes = words.as_ptr() as *const u8;
        let out_ptr = out.as_mut_ptr();
        let mut k = 0usize;
        let mut bit = 0usize;
        while bit < end_bit4 {
            let b0 = bit;
            let b1 = b0 + width;
            let b2 = b1 + width;
            let b3 = b2 + width;
            // SAFETY: b0..b3 < end_bit => k..k+3 < len and (b_i >> 3) + 8 <= nwords * 8.
            let r0 = unsafe { bytes.add(b0 >> 3).cast::<u64>().read_unaligned() }.to_le();
            let r1 = unsafe { bytes.add(b1 >> 3).cast::<u64>().read_unaligned() }.to_le();
            let r2 = unsafe { bytes.add(b2 >> 3).cast::<u64>().read_unaligned() }.to_le();
            let r3 = unsafe { bytes.add(b3 >> 3).cast::<u64>().read_unaligned() }.to_le();
            unsafe {
                *out_ptr.add(k) = base.wrapping_add(((r0 >> (b0 & 7)) & mask) as i64) as i32;
                *out_ptr.add(k + 1) = base.wrapping_add(((r1 >> (b1 & 7)) & mask) as i64) as i32;
                *out_ptr.add(k + 2) = base.wrapping_add(((r2 >> (b2 & 7)) & mask) as i64) as i32;
                *out_ptr.add(k + 3) = base.wrapping_add(((r3 >> (b3 & 7)) & mask) as i64) as i32;
            }
            k += 4;
            bit = b3 + width;
        }
        while bit < end_bit {
            // SAFETY: bit <= (len - 1) * width => k < len; bit <= nwords * 64 - 57 => (bit >> 3) + 8 <= nwords * 8.
            let r = unsafe { bytes.add(bit >> 3).cast::<u64>().read_unaligned() }.to_le();
            unsafe { *out_ptr.add(k) = base.wrapping_add(((r >> (bit & 7)) & mask) as i64) as i32 };
            k += 1;
            bit += width;
        }
        start = k;
    }
    let w = width as u32;
    let mut bit = start * width;
    for k in start..len {
        let wi = bit >> 6;
        let sh = (bit & 63) as u32;
        let mut v = words[wi] >> sh;
        if sh + w > 64 {
            v |= words[wi + 1] << (64 - sh);
        }
        out[k] = base.wrapping_add((v & mask) as i64) as i32;
        bit += width;
    }
}

/// In-place inclusive prefix sum on `i32` (wrapping modulo 2^32).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_delta_decode_i32(buf: *mut i32, len: usize) {
    if len <= 1 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if len >= 16 && is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::delta_decode_i32_avx2(buf, len) };
        return;
    }
    let s = unsafe { std::slice::from_raw_parts_mut(buf, len) };
    let mut acc = s[0];
    for x in &mut s[1..] {
        acc = acc.wrapping_add(*x);
        *x = acc;
    }
}

/// Attempts to narrow `len` `i64` elements into `i32`.
/// Returns 1 if every element fits in `[i32::MIN, i32::MAX]`, else 0 (early exit).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_try_narrow_i64_to_i32(
    src: *const i64,
    dst: *mut i32,
    len: usize,
) -> usize {
    if len == 0 {
        return 1;
    }
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, len) };
    let min32 = i32::MIN as i64;
    let max32 = i32::MAX as i64;
    let mut i = 0;
    // Process in chunks of 64 so LLVM auto-vectorizes the narrow + range check.
    while i + 64 <= len {
        let mut ok = true;
        for k in 0..64 {
            let v = src[i + k];
            ok &= (v >= min32) & (v <= max32);
            dst[i + k] = v as i32;
        }
        if !ok {
            return 0;
        }
        i += 64;
    }
    while i < len {
        let v = src[i];
        if v < min32 || v > max32 {
            return 0;
        }
        dst[i] = v as i32;
        i += 1;
    }
    1
}

/// Packs `len` bytes (non-zero -> 1, zero -> 0) into 64-bit words, LSB-first.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_bits(bytes: *const u8, len: usize, words: *mut u64) {
    if len == 0 {
        return;
    }
    let bytes = unsafe { std::slice::from_raw_parts(bytes, len) };
    let nwords = len.div_ceil(64);
    let words = unsafe { std::slice::from_raw_parts_mut(words, nwords) };
    let full = len / 64;
    for w_idx in 0..full {
        let chunk = &bytes[w_idx * 64..(w_idx + 1) * 64];
        let mut word = 0u64;
        for (bit, &b) in chunk.iter().enumerate() {
            word |= ((b != 0) as u64) << bit;
        }
        words[w_idx] = word;
    }
    let rem = len % 64;
    if rem > 0 {
        let chunk = &bytes[full * 64..len];
        let mut word = 0u64;
        for (bit, &b) in chunk.iter().enumerate() {
            word |= ((b != 0) as u64) << bit;
        }
        words[full] = word;
    }
}

/// Unpacks `len` bits from 64-bit words into bytes (0 or 1).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_unpack_bits(words: *const u64, bytes: *mut u8, len: usize) {
    if len == 0 {
        return;
    }
    let nwords = len.div_ceil(64);
    let words = unsafe { std::slice::from_raw_parts(words, nwords) };
    let bytes = unsafe { std::slice::from_raw_parts_mut(bytes, len) };
    let full = len / 64;
    for w_idx in 0..full {
        let mut w = words[w_idx];
        let out = &mut bytes[w_idx * 64..(w_idx + 1) * 64];
        for b in out.iter_mut() {
            *b = (w & 1) as u8;
            w >>= 1;
        }
    }
    let rem = len % 64;
    if rem > 0 {
        let mut w = words[full];
        let out = &mut bytes[full * 64..len];
        for b in out.iter_mut() {
            *b = (w & 1) as u8;
            w >>= 1;
        }
    }
}

/// Counts zero bytes in `bytes[0..len]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_count_zero_bytes(bytes: *const u8, len: usize) -> usize {
    if len == 0 {
        return 0;
    }
    let bytes = unsafe { std::slice::from_raw_parts(bytes, len) };
    let mut n = 0usize;
    for &b in bytes {
        n += (b == 0) as usize;
    }
    n
}

/// FNV-style mixing of both 32-bit halves of each word, matching OCaml's 63-bit Codec.checksum.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_checksum_i64(words: *const u64, len: usize) -> i64 {
    const PRIME: u64 = 0x100000001b3;
    const MASK62: u64 = 0x3fff_ffff_ffff_ffff;
    let mut h: u64 = 0x4bf29ce484222325;
    if len > 0 {
        let words = unsafe { std::slice::from_raw_parts(words, len) };
        for &w in words {
            h = (h ^ (w & 0xffff_ffff)).wrapping_mul(PRIME);
            h = (h ^ (w >> 32)).wrapping_mul(PRIME);
        }
    }
    (h & MASK62) as i64
}

#[inline(always)]
unsafe fn prefetch_t0<T>(p: *const T) {
    #[cfg(target_arch = "x86_64")]
    unsafe {
        core::arch::x86_64::_mm_prefetch(p as *const i8, core::arch::x86_64::_MM_HINT_T0);
    }
    #[cfg(not(target_arch = "x86_64"))]
    let _ = p;
}

#[inline(always)]
fn search_bucket_pos(keys: &[i64], lo: usize, hi: usize, key: i64) -> i32 {
    if lo >= hi || hi > keys.len() {
        return -1;
    }
    let len = hi - lo;
    if len == 1 {
        return if unsafe { *keys.get_unchecked(lo) } == key {
            lo as i32
        } else {
            -1
        };
    }
    let mut lo = lo;
    let mut hi = hi;
    while hi - lo > 1 {
        let mid = (lo + hi) >> 1;
        // SAFETY: lo < mid < hi <= keys.len()
        let le = unsafe { *keys.get_unchecked(mid) } <= key;
        lo = if le { mid } else { lo };
        hi = if le { hi } else { mid };
    }
    // SAFETY: lo < hi <= keys.len()
    if unsafe { *keys.get_unchecked(lo) } == key {
        lo as i32
    } else {
        -1
    }
}

#[inline(always)]
fn search_bucket(keys: &[i64], rows: &[i32], lo: usize, hi: usize, key: i64) -> i32 {
    let p = search_bucket_pos(keys, lo, hi, key);
    if p >= 0 {
        unsafe { *rows.get_unchecked(p as usize) }
    } else {
        -1
    }
}

#[inline(always)]
unsafe fn prefetch_bucket_keys(keys: &[i64], lo: usize, hi: usize, size: usize) {
    if lo < hi && hi <= size {
        let len = hi - lo;
        if len <= 16 {
            let k0 = unsafe { keys.as_ptr().add(lo) };
            unsafe { prefetch_t0(k0) };
            if len > 1 {
                let k1 = unsafe { keys.as_ptr().add(hi - 1) };
                if ((k0 as usize) ^ (k1 as usize)) >= 64 {
                    unsafe { prefetch_t0(k1) };
                }
            }
        } else {
            let mid = (lo + hi) >> 1;
            let lmid = (lo + mid) >> 1;
            let rmid = (mid + hi) >> 1;
            unsafe {
                prefetch_t0(keys.as_ptr().add(mid));
                prefetch_t0(keys.as_ptr().add(lmid));
                prefetch_t0(keys.as_ptr().add(rmid));
            }
        }
    }
}

#[inline(always)]
unsafe fn prefetch_bucket(keys: &[i64], rows: &[i32], lo: usize, hi: usize, size: usize) {
    if lo < hi && hi <= size {
        let len = hi - lo;
        if len <= 16 {
            let k0 = unsafe { keys.as_ptr().add(lo) };
            unsafe { prefetch_t0(k0) };
            if len > 1 {
                let k1 = unsafe { keys.as_ptr().add(hi - 1) };
                if ((k0 as usize) ^ (k1 as usize)) >= 64 {
                    unsafe { prefetch_t0(k1) };
                }
            }
            let r0 = unsafe { rows.as_ptr().add(lo) };
            unsafe { prefetch_t0(r0) };
            if len > 1 {
                let r1 = unsafe { rows.as_ptr().add(hi - 1) };
                if ((r0 as usize) ^ (r1 as usize)) >= 64 {
                    unsafe { prefetch_t0(r1) };
                }
            }
        } else {
            let mid = (lo + hi) >> 1;
            let lmid = (lo + mid) >> 1;
            let rmid = (mid + hi) >> 1;
            unsafe {
                prefetch_t0(keys.as_ptr().add(mid));
                prefetch_t0(keys.as_ptr().add(lmid));
                prefetch_t0(keys.as_ptr().add(rmid));
            }
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn search_bucket_pos_avx2(keys: &[i64], lo: usize, hi: usize, key: i64) -> i32 {
    use core::arch::x86_64::*;
    if lo >= hi || hi > keys.len() {
        return -1;
    }
    let len = hi - lo;
    if len == 1 {
        return if unsafe { *keys.get_unchecked(lo) } == key {
            lo as i32
        } else {
            -1
        };
    }
    let n = keys.len();
    if len <= 4 && lo + 4 <= n {
        let vk = _mm256_set1_epi64x(key);
        let v = unsafe { _mm256_loadu_si256(keys.as_ptr().add(lo) as *const __m256i) };
        let eq = _mm256_cmpeq_epi64(v, vk);
        let mask = (_mm256_movemask_pd(_mm256_castsi256_pd(eq)) as u32) & ((1u32 << len) - 1);
        return if mask != 0 {
            (lo + (31 - mask.leading_zeros()) as usize) as i32
        } else {
            -1
        };
    }
    if len <= 8 && lo + 8 <= n {
        let vk = _mm256_set1_epi64x(key);
        let v0 = unsafe { _mm256_loadu_si256(keys.as_ptr().add(lo) as *const __m256i) };
        let v1 = unsafe { _mm256_loadu_si256(keys.as_ptr().add(lo + 4) as *const __m256i) };
        let m0 = _mm256_movemask_pd(_mm256_castsi256_pd(_mm256_cmpeq_epi64(v0, vk))) as u32;
        let m1 = _mm256_movemask_pd(_mm256_castsi256_pd(_mm256_cmpeq_epi64(v1, vk))) as u32;
        let mask = (m0 | (m1 << 4)) & ((1u32 << len) - 1);
        return if mask != 0 {
            (lo + (31 - mask.leading_zeros()) as usize) as i32
        } else {
            -1
        };
    }
    let mut lo = lo;
    let mut hi = hi;
    while hi - lo > 4 {
        let mid = (lo + hi) >> 1;
        let le = unsafe { *keys.get_unchecked(mid) } <= key;
        lo = if le { mid } else { lo };
        hi = if le { hi } else { mid };
    }
    let rem = hi - lo;
    if lo + 4 <= n {
        let vk = _mm256_set1_epi64x(key);
        let v = unsafe { _mm256_loadu_si256(keys.as_ptr().add(lo) as *const __m256i) };
        let eq = _mm256_cmpeq_epi64(v, vk);
        let mask = (_mm256_movemask_pd(_mm256_castsi256_pd(eq)) as u32) & ((1u32 << rem) - 1);
        return if mask != 0 {
            (lo + (31 - mask.leading_zeros()) as usize) as i32
        } else {
            -1
        };
    }
    while hi - lo > 1 {
        let mid = (lo + hi) >> 1;
        let le = unsafe { *keys.get_unchecked(mid) } <= key;
        lo = if le { mid } else { lo };
        hi = if le { hi } else { mid };
    }
    if unsafe { *keys.get_unchecked(lo) } == key {
        lo as i32
    } else {
        -1
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn key_index_probe_avx2(
    keys: &[i64],
    rows: *const i32,
    dir: &[i32],
    min: i64,
    span_u: u64,
    shift: usize,
    size: usize,
    probes: &[i64],
    out: &mut [i32],
) {
    let len = probes.len();
    const PF_KEY: usize = 32;
    const PF_DIR: usize = 64;

    if rows.is_null() {
        if len < PF_KEY {
            for i in 0..len {
                let key = unsafe { *probes.get_unchecked(i) };
                let diff = key.wrapping_sub(min) as u64;
                if diff > span_u {
                    unsafe { *out.get_unchecked_mut(i) = -1 };
                } else {
                    let b = (diff >> shift) as usize;
                    let lo = unsafe { *dir.get_unchecked(b) } as usize;
                    let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
                    unsafe {
                        *out.get_unchecked_mut(i) = search_bucket_pos_avx2(keys, lo, hi, key)
                    };
                }
            }
            return;
        }
        let mut buf_lo = [0usize; PF_KEY];
        let mut buf_hi = [0usize; PF_KEY];
        for j in 0..len.min(PF_DIR) {
            let diff = unsafe { *probes.get_unchecked(j) }.wrapping_sub(min) as u64;
            if diff <= span_u {
                let b = (diff >> shift) as usize;
                unsafe { prefetch_t0(dir.as_ptr().add(b)) };
            }
        }
        for j in 0..PF_KEY {
            let diff = unsafe { *probes.get_unchecked(j) }.wrapping_sub(min) as u64;
            if diff > span_u {
                buf_lo[j] = usize::MAX;
                buf_hi[j] = 0;
            } else {
                let b = (diff >> shift) as usize;
                let lo = unsafe { *dir.get_unchecked(b) } as usize;
                let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
                buf_lo[j] = lo;
                buf_hi[j] = hi;
                unsafe { prefetch_bucket_keys(keys, lo, hi, size) };
            }
        }
        for i in 0..len {
            let j_dir = i + PF_DIR;
            if j_dir < len {
                let diff = unsafe { *probes.get_unchecked(j_dir) }.wrapping_sub(min) as u64;
                if diff <= span_u {
                    let b = (diff >> shift) as usize;
                    unsafe { prefetch_t0(dir.as_ptr().add(b)) };
                }
            }
            let slot = i & (PF_KEY - 1);
            let lo = buf_lo[slot];
            let hi = buf_hi[slot];
            let key = unsafe { *probes.get_unchecked(i) };
            unsafe {
                *out.get_unchecked_mut(i) = search_bucket_pos_avx2(keys, lo, hi, key);
            }
            let j_key = i + PF_KEY;
            if j_key < len {
                let diff = unsafe { *probes.get_unchecked(j_key) }.wrapping_sub(min) as u64;
                if diff > span_u {
                    buf_lo[slot] = usize::MAX;
                    buf_hi[slot] = 0;
                } else {
                    let b = (diff >> shift) as usize;
                    let lo = unsafe { *dir.get_unchecked(b) } as usize;
                    let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
                    buf_lo[slot] = lo;
                    buf_hi[slot] = hi;
                    unsafe { prefetch_bucket_keys(keys, lo, hi, size) };
                }
            }
        }
        return;
    }

    let rows = unsafe { std::slice::from_raw_parts(rows, size) };
    if len < PF_KEY {
        for i in 0..len {
            let key = unsafe { *probes.get_unchecked(i) };
            let diff = key.wrapping_sub(min) as u64;
            if diff > span_u {
                unsafe { *out.get_unchecked_mut(i) = -1 };
            } else {
                let b = (diff >> shift) as usize;
                let lo = unsafe { *dir.get_unchecked(b) } as usize;
                let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
                let p = unsafe { search_bucket_pos_avx2(keys, lo, hi, key) };
                unsafe {
                    *out.get_unchecked_mut(i) = if p >= 0 {
                        *rows.get_unchecked(p as usize)
                    } else {
                        -1
                    };
                }
            }
        }
        return;
    }

    let mut buf_lo = [0usize; PF_KEY];
    let mut buf_hi = [0usize; PF_KEY];
    for j in 0..len.min(PF_DIR) {
        let diff = unsafe { *probes.get_unchecked(j) }.wrapping_sub(min) as u64;
        if diff <= span_u {
            let b = (diff >> shift) as usize;
            unsafe { prefetch_t0(dir.as_ptr().add(b)) };
        }
    }
    for j in 0..PF_KEY {
        let diff = unsafe { *probes.get_unchecked(j) }.wrapping_sub(min) as u64;
        if diff > span_u {
            buf_lo[j] = usize::MAX;
            buf_hi[j] = 0;
        } else {
            let b = (diff >> shift) as usize;
            let lo = unsafe { *dir.get_unchecked(b) } as usize;
            let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
            buf_lo[j] = lo;
            buf_hi[j] = hi;
            unsafe { prefetch_bucket(keys, rows, lo, hi, size) };
        }
    }
    for i in 0..len {
        let j_dir = i + PF_DIR;
        if j_dir < len {
            let diff = unsafe { *probes.get_unchecked(j_dir) }.wrapping_sub(min) as u64;
            if diff <= span_u {
                let b = (diff >> shift) as usize;
                unsafe { prefetch_t0(dir.as_ptr().add(b)) };
            }
        }
        let slot = i & (PF_KEY - 1);
        let lo = buf_lo[slot];
        let hi = buf_hi[slot];
        let key = unsafe { *probes.get_unchecked(i) };
        let p = unsafe { search_bucket_pos_avx2(keys, lo, hi, key) };
        unsafe {
            *out.get_unchecked_mut(i) = if p >= 0 {
                *rows.get_unchecked(p as usize)
            } else {
                -1
            };
        }
        let j_key = i + PF_KEY;
        if j_key < len {
            let diff = unsafe { *probes.get_unchecked(j_key) }.wrapping_sub(min) as u64;
            if diff > span_u {
                buf_lo[slot] = usize::MAX;
                buf_hi[slot] = 0;
            } else {
                let b = (diff >> shift) as usize;
                let lo = unsafe { *dir.get_unchecked(b) } as usize;
                let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
                buf_lo[slot] = lo;
                buf_hi[slot] = hi;
                unsafe { prefetch_bucket(keys, rows, lo, hi, size) };
            }
        }
    }
}

/// Batch lookup of `len` int64 probe keys into a sorted Key_index directory.
/// When `rows` is null, row mapping is identity (`rows[p] == p`), eliminating the
/// third DRAM prefetch/load stream entirely.
/// Writes the matched row index (or -1 if not found) into `out[0..len]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_key_index_probe(
    keys: *const i64,
    rows: *const i32,
    dir: *const i32,
    min: i64,
    max: i64,
    shift: usize,
    size: usize,
    probes: *const i64,
    len: usize,
    out: *mut i32,
) {
    if len == 0 {
        return;
    }
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    if size == 0 {
        out.fill(-1);
        return;
    }
    let probes = unsafe { std::slice::from_raw_parts(probes, len) };
    let keys = unsafe { std::slice::from_raw_parts(keys, size) };
    let span_u = max.wrapping_sub(min) as u64;
    let buckets = ((span_u >> shift) as usize) + 1;
    let dir = unsafe { std::slice::from_raw_parts(dir, buckets + 1) };

    #[cfg(target_arch = "x86_64")]
    if std::is_x86_feature_detected!("avx2") {
        unsafe {
            key_index_probe_avx2(keys, rows, dir, min, span_u, shift, size, probes, out);
        }
        return;
    }

    const PF_KEY: usize = 32;
    const PF_DIR: usize = 64;

    if rows.is_null() {
        if len < PF_KEY {
            for i in 0..len {
                let key = probes[i];
                let diff = key.wrapping_sub(min) as u64;
                if diff > span_u {
                    out[i] = -1;
                } else {
                    let b = (diff >> shift) as usize;
                    let lo = dir[b] as usize;
                    let hi = dir[b + 1] as usize;
                    out[i] = search_bucket_pos(keys, lo, hi, key);
                }
            }
            return;
        }
        let mut buf_lo = [0usize; PF_KEY];
        let mut buf_hi = [0usize; PF_KEY];
        for j in 0..len.min(PF_DIR) {
            let diff = unsafe { *probes.get_unchecked(j) }.wrapping_sub(min) as u64;
            if diff <= span_u {
                let b = (diff >> shift) as usize;
                unsafe { prefetch_t0(dir.as_ptr().add(b)) };
            }
        }
        for j in 0..PF_KEY {
            let diff = unsafe { *probes.get_unchecked(j) }.wrapping_sub(min) as u64;
            if diff > span_u {
                buf_lo[j] = usize::MAX;
                buf_hi[j] = 0;
            } else {
                let b = (diff >> shift) as usize;
                let lo = unsafe { *dir.get_unchecked(b) } as usize;
                let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
                buf_lo[j] = lo;
                buf_hi[j] = hi;
                unsafe { prefetch_bucket_keys(keys, lo, hi, size) };
            }
        }
        for i in 0..len {
            let j_dir = i + PF_DIR;
            if j_dir < len {
                let diff = unsafe { *probes.get_unchecked(j_dir) }.wrapping_sub(min) as u64;
                if diff <= span_u {
                    let b = (diff >> shift) as usize;
                    unsafe { prefetch_t0(dir.as_ptr().add(b)) };
                }
            }
            let slot = i & (PF_KEY - 1);
            let lo = buf_lo[slot];
            let hi = buf_hi[slot];
            let key = unsafe { *probes.get_unchecked(i) };
            unsafe {
                *out.get_unchecked_mut(i) = search_bucket_pos(keys, lo, hi, key);
            }
            let j_key = i + PF_KEY;
            if j_key < len {
                let diff = unsafe { *probes.get_unchecked(j_key) }.wrapping_sub(min) as u64;
                if diff > span_u {
                    buf_lo[slot] = usize::MAX;
                    buf_hi[slot] = 0;
                } else {
                    let b = (diff >> shift) as usize;
                    let lo = unsafe { *dir.get_unchecked(b) } as usize;
                    let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
                    buf_lo[slot] = lo;
                    buf_hi[slot] = hi;
                    unsafe { prefetch_bucket_keys(keys, lo, hi, size) };
                }
            }
        }
        return;
    }

    let rows = unsafe { std::slice::from_raw_parts(rows, size) };

    if len < PF_KEY {
        for i in 0..len {
            let key = probes[i];
            let diff = key.wrapping_sub(min) as u64;
            if diff > span_u {
                out[i] = -1;
            } else {
                let b = (diff >> shift) as usize;
                let lo = dir[b] as usize;
                let hi = dir[b + 1] as usize;
                out[i] = search_bucket(keys, rows, lo, hi, key);
            }
        }
        return;
    }

    let mut buf_lo = [0usize; PF_KEY];
    let mut buf_hi = [0usize; PF_KEY];

    // Stage 0 prologue: prefetch directory buckets for probes[0..min(len, PF_DIR)].
    for j in 0..len.min(PF_DIR) {
        let diff = unsafe { *probes.get_unchecked(j) }.wrapping_sub(min) as u64;
        if diff <= span_u {
            let b = (diff >> shift) as usize;
            unsafe { prefetch_t0(dir.as_ptr().add(b)) };
        }
    }

    // Stage 1 prologue: read directory bounds and prefetch keys/rows for probes[0..PF_KEY].
    for j in 0..PF_KEY {
        let diff = unsafe { *probes.get_unchecked(j) }.wrapping_sub(min) as u64;
        if diff > span_u {
            buf_lo[j] = usize::MAX;
            buf_hi[j] = 0;
        } else {
            let b = (diff >> shift) as usize;
            let lo = unsafe { *dir.get_unchecked(b) } as usize;
            let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
            buf_lo[j] = lo;
            buf_hi[j] = hi;
            unsafe { prefetch_bucket(keys, rows, lo, hi, size) };
        }
    }

    // Steady-state 3-stage pipeline:
    //   Stage 0: prefetch dir[b] for i + PF_DIR
    //   Stage 2: resolve probe i using pre-fetched keys/rows
    //   Stage 1: read dir[b] for i + PF_KEY and prefetch keys/rows
    for i in 0..len {
        let j_dir = i + PF_DIR;
        if j_dir < len {
            let diff = unsafe { *probes.get_unchecked(j_dir) }.wrapping_sub(min) as u64;
            if diff <= span_u {
                let b = (diff >> shift) as usize;
                unsafe { prefetch_t0(dir.as_ptr().add(b)) };
            }
        }

        let slot = i & (PF_KEY - 1);
        let lo = buf_lo[slot];
        let hi = buf_hi[slot];
        let key = unsafe { *probes.get_unchecked(i) };
        unsafe {
            *out.get_unchecked_mut(i) = search_bucket(keys, rows, lo, hi, key);
        }

        let j_key = i + PF_KEY;
        if j_key < len {
            let diff = unsafe { *probes.get_unchecked(j_key) }.wrapping_sub(min) as u64;
            if diff > span_u {
                buf_lo[slot] = usize::MAX;
                buf_hi[slot] = 0;
            } else {
                let b = (diff >> shift) as usize;
                let lo = unsafe { *dir.get_unchecked(b) } as usize;
                let hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
                buf_lo[slot] = lo;
                buf_hi[slot] = hi;
                unsafe { prefetch_bucket(keys, rows, lo, hi, size) };
            }
        }
    }
}

/// Build an open-addressed hash table of dictionary base strings (`data`, `ends[0..n]`)
/// into `slots[0..slots_len]` (power-of-two length, initialized to `-1` by this kernel).
/// Uses the exact 62-bit FNV-1a hash of `engine/core/dict.ml`.
/// Returns `-1` on success, or the duplicate `code` (`>= 0`) if a string appears twice.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_dict_build_index(
    data: *const u8,
    ends: *const i64,
    n: usize,
    slots: *mut i32,
    slots_len: usize,
) -> i64 {
    if slots_len == 0 {
        return -1;
    }
    let slots = unsafe { std::slice::from_raw_parts_mut(slots, slots_len) };
    slots.fill(-1);
    if n == 0 {
        return -1;
    }
    let ends = unsafe { std::slice::from_raw_parts(ends, n) };
    let total_bytes = ends[n - 1] as usize;
    let data = if total_bytes == 0 {
        &[][..]
    } else {
        unsafe { std::slice::from_raw_parts(data, total_bytes) }
    };
    let mask = slots_len - 1;
    let mut prev_end = 0usize;
    for code in 0..n {
        let end = ends[code] as usize;
        let s = &data[prev_end..end];
        prev_end = end;
        let mut h: u64 = 0x4bf2_9ce4_8422_2325;
        for &b in s {
            h = (h ^ (b as u64)).wrapping_mul(0x0000_0100_0000_01b3);
        }
        let mut i = ((h & 0x3fff_ffff_ffff_ffff) as usize) & mask;
        loop {
            let c = unsafe { *slots.get_unchecked(i) };
            if c < 0 {
                unsafe { *slots.get_unchecked_mut(i) = code as i32 };
                break;
            }
            let cu = c as usize;
            let co = if cu == 0 { 0 } else { ends[cu - 1] as usize };
            let ce = ends[cu] as usize;
            if &data[co..ce] == s {
                return code as i64;
            }
            i = (i + 1) & mask;
        }
    }
    -1
}

/// Signed minimum and maximum of the `len - 1` differences `(x[i+1] as i64) - (x[i] as i64)` (`len >= 2`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_delta_min_max_i32(
    ptr: *const i32,
    len: usize,
    out_min: *mut i64,
    out_max: *mut i64,
) {
    let src = unsafe { std::slice::from_raw_parts(ptr, len) };
    let d0 = (src[1] as i64) - (src[0] as i64);
    let mut mn = d0;
    let mut mx = d0;
    for i in 1..(len - 1) {
        let d = (src[i + 1] as i64) - (src[i] as i64);
        mn = mn.min(d);
        mx = mx.max(d);
    }
    unsafe {
        *out_min = mn;
        *out_max = mx;
    }
}

/// Bit-packs `len` i32 values `((src[k] as i64) - base)` of `width` bits (0..=64) into `dst`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_i32(
    src: *const i32,
    len: usize,
    base: i64,
    width: usize,
    dst: *mut u64,
) {
    if len == 0 || width == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::pack_i32_avx2(src, len, base, width, dst) };
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let nwords = (len * width).div_ceil(64);
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, nwords) };
    if width == 64 {
        for i in 0..len {
            dst[i] = (src[i] as i64).wrapping_sub(base) as u64;
        }
        return;
    }
    let w = width as u32;
    let mask = (1u64 << w) - 1;
    let mut acc: u64 = 0;
    let mut bits: u32 = 0;
    let mut out_i: usize = 0;
    for &x in src {
        let v = ((x as i64).wrapping_sub(base) as u64) & mask;
        acc |= v << bits;
        bits += w;
        if bits >= 64 {
            dst[out_i] = acc;
            out_i += 1;
            bits -= 64;
            acc = v >> (w - bits);
        }
    }
    if bits > 0 {
        dst[out_i] = acc;
    }
}

/// Bit-packs `len - 1` i32 deltas `((src[k+1] as i64) - (src[k] as i64) - base)` of `width` bits.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_deltas_i32(
    src: *const i32,
    len: usize,
    base: i64,
    width: usize,
    dst: *mut u64,
) {
    let count = len.saturating_sub(1);
    if count == 0 || width == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::pack_deltas_i32_avx2(src, len, base, width, dst) };
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let nwords = (count * width).div_ceil(64);
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, nwords) };
    if width == 64 {
        for k in 0..count {
            dst[k] = ((src[k + 1] as i64) - (src[k] as i64)).wrapping_sub(base) as u64;
        }
        return;
    }
    let w = width as u32;
    let mask = (1u64 << w) - 1;
    let mut acc: u64 = 0;
    let mut bits: u32 = 0;
    let mut out_i: usize = 0;
    let mut prev = src[0] as i64;
    for &x in &src[1..] {
        let cur = x as i64;
        let d = cur - prev;
        prev = cur;
        let v = (d.wrapping_sub(base) as u64) & mask;
        acc |= v << bits;
        bits += w;
        if bits >= 64 {
            dst[out_i] = acc;
            out_i += 1;
            bits -= 64;
            acc = v >> (w - bits);
        }
    }
    if bits > 0 {
        dst[out_i] = acc;
    }
}

/// Counts runs of equal i64 values, stopping once the count exceeds `limit`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_count_runs_bounded_i64(
    ptr: *const i64,
    len: usize,
    limit: usize,
) -> usize {
    if len == 0 {
        return 0;
    }
    let src = unsafe { std::slice::from_raw_parts(ptr, len) };
    let mut r = 1usize;
    let mut prev = src[0];
    if r > limit {
        return r;
    }
    for &v in &src[1..] {
        if v != prev {
            r += 1;
            prev = v;
            if r > limit {
                return r;
            }
        }
    }
    r
}

/// Counts runs of equal i32 values, stopping once the count exceeds `limit`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_count_runs_bounded_i32(
    ptr: *const i32,
    len: usize,
    limit: usize,
) -> usize {
    if len == 0 {
        return 0;
    }
    let src = unsafe { std::slice::from_raw_parts(ptr, len) };
    let mut r = 1usize;
    let mut prev = src[0];
    if r > limit {
        return r;
    }
    for &v in &src[1..] {
        if v != prev {
            r += 1;
            prev = v;
            if r > limit {
                return r;
            }
        }
    }
    r
}

/// Fused unpack + 64-bit wrapping prefix sum + i32 range check into `out[0..len]`.
/// Returns 1 if every running sum fits in `[i32::MIN, i32::MAX]`, else 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_unpack_delta_i32_checked(
    words: *const u64,
    width: usize,
    base: i64,
    acc: i64,
    out: *mut i32,
    len: usize,
) -> usize {
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        return unsafe {
            codec_simd::unpack_delta_i32_checked_avx2(words, width, base, acc, out, len)
        };
    }
    unsafe { codec_simd::unpack_delta_i32_checked_scalar(words, width, base, acc, out, len) }
}

/// Validates `len` list lengths in `src[0..len]` and writes prefix-sum offsets into
/// `offsets[0..=len]` (supports in-place when `src == offsets.add(1)`).
/// Returns -1 on success, `i` (>= 0) if `src[i]` is out of `[0, max_elements]`,
/// or -2 if the cumulative offset exceeds `max_elements`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_lengths_to_offsets_i64(
    src: *const i64,
    offsets: *mut i64,
    len: usize,
    max_elements: i64,
) -> i64 {
    unsafe { *offsets = 0 };
    let mut acc = 0i64;
    for i in 0..len {
        let l = unsafe { *src.add(i) };
        if l < 0 || l > max_elements {
            return i as i64;
        }
        acc += l;
        if acc > max_elements {
            return -2;
        }
        unsafe { *offsets.add(i + 1) = acc };
    }
    -1
}

/// Checks whether `src[0..len]` is sorted ascending (strictly if `strict != 0`).
/// Returns 0 if valid, `i` (> 0) if `src[i] < src[i-1]`, or `-i` (< 0) if `strict != 0`
/// and `src[i] == src[i-1]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_sorted_i64(ptr: *const i64, len: usize, strict: usize) -> i64 {
    if len <= 1 {
        return 0;
    }
    let s = unsafe { std::slice::from_raw_parts(ptr, len) };
    let mut prev = s[0];
    if strict != 0 {
        for i in 1..len {
            let cur = s[i];
            if cur <= prev {
                return if cur < prev { i as i64 } else { -(i as i64) };
            }
            prev = cur;
        }
    } else {
        for i in 1..len {
            let cur = s[i];
            if cur < prev {
                return i as i64;
            }
            prev = cur;
        }
    }
    0
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_sorted_i32(ptr: *const i32, len: usize, strict: usize) -> i64 {
    if len <= 1 {
        return 0;
    }
    let s = unsafe { std::slice::from_raw_parts(ptr, len) };
    let mut prev = s[0];
    if strict != 0 {
        for i in 1..len {
            let cur = s[i];
            if cur <= prev {
                return if cur < prev { i as i64 } else { -(i as i64) };
            }
            prev = cur;
        }
    } else {
        for i in 1..len {
            let cur = s[i];
            if cur < prev {
                return i as i64;
            }
            prev = cur;
        }
    }
    0
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_sorted_i64_i64(
    p0_ptr: *const i64,
    p1_ptr: *const i64,
    len: usize,
    strict: usize,
) -> i64 {
    if len <= 1 {
        return 0;
    }
    let s0 = unsafe { std::slice::from_raw_parts(p0_ptr, len) };
    let s1 = unsafe { std::slice::from_raw_parts(p1_ptr, len) };
    let mut p0 = s0[0];
    let mut p1 = s1[0];
    if strict != 0 {
        for i in 1..len {
            let c0 = s0[i];
            let c1 = s1[i];
            if c0 < p0 {
                return i as i64;
            }
            if c0 == p0 {
                if c1 < p1 {
                    return i as i64;
                }
                if c1 == p1 {
                    return -(i as i64);
                }
            }
            p0 = c0;
            p1 = c1;
        }
    } else {
        for i in 1..len {
            let c0 = s0[i];
            let c1 = s1[i];
            if c0 < p0 || (c0 == p0 && c1 < p1) {
                return i as i64;
            }
            p0 = c0;
            p1 = c1;
        }
    }
    0
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_sorted_i64_i32(
    p0_ptr: *const i64,
    p1_ptr: *const i32,
    len: usize,
    strict: usize,
) -> i64 {
    if len <= 1 {
        return 0;
    }
    let s0 = unsafe { std::slice::from_raw_parts(p0_ptr, len) };
    let s1 = unsafe { std::slice::from_raw_parts(p1_ptr, len) };
    let mut p0 = s0[0];
    let mut p1 = s1[0];
    if strict != 0 {
        for i in 1..len {
            let c0 = s0[i];
            let c1 = s1[i];
            if c0 < p0 {
                return i as i64;
            }
            if c0 == p0 {
                if c1 < p1 {
                    return i as i64;
                }
                if c1 == p1 {
                    return -(i as i64);
                }
            }
            p0 = c0;
            p1 = c1;
        }
    } else {
        for i in 1..len {
            let c0 = s0[i];
            let c1 = s1[i];
            if c0 < p0 || (c0 == p0 && c1 < p1) {
                return i as i64;
            }
            p0 = c0;
            p1 = c1;
        }
    }
    0
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_sorted_i32_i32(
    p0_ptr: *const i32,
    p1_ptr: *const i32,
    len: usize,
    strict: usize,
) -> i64 {
    if len <= 1 {
        return 0;
    }
    let s0 = unsafe { std::slice::from_raw_parts(p0_ptr, len) };
    let s1 = unsafe { std::slice::from_raw_parts(p1_ptr, len) };
    let mut p0 = s0[0];
    let mut p1 = s1[0];
    if strict != 0 {
        for i in 1..len {
            let c0 = s0[i];
            let c1 = s1[i];
            if c0 < p0 {
                return i as i64;
            }
            if c0 == p0 {
                if c1 < p1 {
                    return i as i64;
                }
                if c1 == p1 {
                    return -(i as i64);
                }
            }
            p0 = c0;
            p1 = c1;
        }
    } else {
        for i in 1..len {
            let c0 = s0[i];
            let c1 = s1[i];
            if c0 < p0 || (c0 == p0 && c1 < p1) {
                return i as i64;
            }
            p0 = c0;
            p1 = c1;
        }
    }
    0
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn pbf_packed_count_avx2(ptr: *const u8, len: usize) -> usize {
    use std::arch::x86_64::*;
    let mut n = 0usize;
    let mut i = 0usize;
    while i + 32 <= len {
        let v = unsafe { _mm256_loadu_si256(ptr.add(i) as *const __m256i) };
        let mask = _mm256_movemask_epi8(v) as u32;
        n += (!mask).count_ones() as usize;
        i += 32;
    }
    while i + 8 <= len {
        let w = unsafe { ptr.add(i).cast::<u64>().read_unaligned() };
        n += ((!w) & 0x8080_8080_8080_8080u64).count_ones() as usize;
        i += 8;
    }
    while i < len {
        if unsafe { *ptr.add(i) } < 0x80 {
            n += 1;
        }
        i += 1;
    }
    n
}

/// Counts varints in `ptr[0..len]` (bytes with bit 7 clear), using AVX2 / 8-byte SWAR + POPCNT.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pbf_packed_count(ptr: *const u8, len: usize) -> usize {
    #[cfg(target_arch = "x86_64")]
    if len >= 32 && std::arch::is_x86_feature_detected!("avx2") {
        return unsafe { pbf_packed_count_avx2(ptr, len) };
    }
    let mut n = 0usize;
    let mut i = 0usize;
    while i + 8 <= len {
        let w = unsafe { ptr.add(i).cast::<u64>().read_unaligned() };
        n += ((!w) & 0x8080_8080_8080_8080u64).count_ones() as usize;
        i += 8;
    }
    while i < len {
        if unsafe { *ptr.add(i) } < 0x80 {
            n += 1;
        }
        i += 1;
    }
    n
}

/// Reads one varint matching OCaml 63-bit semantics (last byte in buffer must have bit 7 clear).
#[inline(always)]
unsafe fn read_varint63(src: *const u8, i: &mut usize) -> Option<u64> {
    let mut p = *i;
    let b0 = unsafe { *src.add(p) };
    if b0 < 0x80 {
        *i = p + 1;
        return Some(b0 as u64);
    }
    let mut acc = (b0 & 0x7f) as u64;
    let b1 = unsafe { *src.add(p + 1) };
    if b1 < 0x80 {
        *i = p + 2;
        return Some(acc | ((b1 as u64) << 7));
    }
    acc |= ((b1 & 0x7f) as u64) << 7;
    let b2 = unsafe { *src.add(p + 2) };
    if b2 < 0x80 {
        *i = p + 3;
        return Some(acc | ((b2 as u64) << 14));
    }
    acc |= ((b2 & 0x7f) as u64) << 14;
    p += 3;
    let mut shift = 21u32;
    loop {
        let b = unsafe { *src.add(p) };
        p += 1;
        if shift < 63 {
            acc |= ((b & 0x7f) as u64) << shift;
        }
        if b < 0x80 {
            *i = p;
            return Some(acc & 0x7fff_ffff_ffff_ffff);
        }
        if shift >= 63 {
            return None;
        }
        shift += 7;
    }
}

#[inline(always)]
fn zigzag63(v: u64) -> i64 {
    let z = (v >> 1) ^ 0u64.wrapping_sub(v & 1);
    ((z << 1) as i64) >> 1
}

#[inline(always)]
fn wrap63(v: i64) -> i64 {
    (v << 1) >> 1
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "bmi2")]
unsafe fn pbf_delta_zigzag_bmi2(src: *const u8, len: usize, dst: *mut i64, cap: usize) -> i64 {
    use std::arch::x86_64::_pext_u64;
    let mut i = 0usize;
    let mut k = 0usize;
    let mut acc = 0i64;
    while i + 8 <= len && k < cap {
        let w = unsafe { src.add(i).cast::<u64>().read_unaligned() }.to_le();
        let v = if (w & 0x80) == 0 {
            i += 1;
            w & 0x7f
        } else {
            let term = (!w) & 0x8080_8080_8080_8080u64;
            if term != 0 {
                let tz = term.trailing_zeros();
                let payload_mask = 0x7f7f_7f7f_7f7f_7f7fu64 & ((1u64 << tz) - 1);
                i += ((tz + 1) >> 3) as usize;
                _pext_u64(w, payload_mask)
            } else {
                let Some(v) = (unsafe { read_varint63(src, &mut i) }) else {
                    return -1;
                };
                v
            }
        };
        acc = wrap63(acc.wrapping_add(zigzag63(v)));
        unsafe { *dst.add(k) = acc };
        k += 1;
    }
    while i < len {
        if k >= cap {
            return -1;
        }
        let Some(v) = (unsafe { read_varint63(src, &mut i) }) else {
            return -1;
        };
        acc = wrap63(acc.wrapping_add(zigzag63(v)));
        unsafe { *dst.add(k) = acc };
        k += 1;
    }
    k as i64
}

/// Decodes delta-encoded zigzag varints into `dst[0..cap]`.
/// Returns number of decoded values (>= 0), or -1 on malformed varint / capacity overflow.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pbf_delta_zigzag(
    src: *const u8,
    len: usize,
    dst: *mut i64,
    cap: usize,
) -> i64 {
    #[cfg(target_arch = "x86_64")]
    if len >= 16 && std::arch::is_x86_feature_detected!("bmi2") {
        return unsafe { pbf_delta_zigzag_bmi2(src, len, dst, cap) };
    }
    let mut i = 0usize;
    let mut k = 0usize;
    let mut acc = 0i64;
    while i < len {
        if k >= cap {
            return -1;
        }
        let Some(v) = (unsafe { read_varint63(src, &mut i) }) else {
            return -1;
        };
        acc = wrap63(acc.wrapping_add(zigzag63(v)));
        unsafe { *dst.add(k) = acc };
        k += 1;
    }
    k as i64
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "bmi2")]
unsafe fn pbf_delta_coords_unit_bmi2(src: *const u8, len: usize, dst: *mut i32, cap: usize) -> i64 {
    use std::arch::x86_64::_pext_u64;
    let mut i = 0usize;
    let mut k = 0usize;
    let mut raw = 0i64;
    let mut bad = 0i64;
    while i + 8 <= len && k < cap {
        let w = unsafe { src.add(i).cast::<u64>().read_unaligned() }.to_le();
        let term = (!w) & 0x8080_8080_8080_8080u64;
        let v = if term != 0 {
            let tz = term.trailing_zeros();
            let payload_mask = 0x7f7f_7f7f_7f7f_7f7fu64 & ((1u64 << tz) - 1);
            i += ((tz + 1) >> 3) as usize;
            _pext_u64(w, payload_mask)
        } else {
            let Some(v) = (unsafe { read_varint63(src, &mut i) }) else {
                return -1;
            };
            v
        };
        raw = wrap63(raw.wrapping_add(zigzag63(v)));
        let c = raw as i32;
        bad |= raw ^ (c as i64);
        unsafe { *dst.add(k) = c };
        k += 1;
    }
    while i < len {
        if k >= cap {
            return -1;
        }
        let Some(v) = (unsafe { read_varint63(src, &mut i) }) else {
            return -1;
        };
        raw = wrap63(raw.wrapping_add(zigzag63(v)));
        let c = raw as i32;
        bad |= raw ^ (c as i64);
        unsafe { *dst.add(k) = c };
        k += 1;
    }
    if bad != 0 {
        return -1;
    }
    k as i64
}

/// Decodes delta-encoded zigzag coordinates (with `granularity > 0`, `granularity % 100 == 0`,
/// `offset % 100 == 0`) into 1e-7 degree int32s. Returns count (>= 0) or -1 on any error.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pbf_delta_coords(
    src: *const u8,
    len: usize,
    dst: *mut i32,
    cap: usize,
    offset: i64,
    granularity: i64,
) -> i64 {
    if granularity <= 0 || granularity % 100 != 0 || offset % 100 != 0 {
        return -1;
    }
    if granularity == 100 && offset == 0 {
        #[cfg(target_arch = "x86_64")]
        if len >= 16 && std::arch::is_x86_feature_detected!("bmi2") {
            return unsafe { pbf_delta_coords_unit_bmi2(src, len, dst, cap) };
        }
        let mut i = 0usize;
        let mut k = 0usize;
        let mut raw = 0i64;
        let mut bad = 0i64;
        while i < len {
            if k >= cap {
                return -1;
            }
            let Some(v) = (unsafe { read_varint63(src, &mut i) }) else {
                return -1;
            };
            raw = wrap63(raw.wrapping_add(zigzag63(v)));
            let c = raw as i32;
            bad |= raw ^ (c as i64);
            unsafe { *dst.add(k) = c };
            k += 1;
        }
        if bad != 0 {
            return -1;
        }
        return k as i64;
    }
    let bound = (1i64 << 61) / granularity;
    let g = granularity / 100;
    let o = offset / 100;
    let mut i = 0usize;
    let mut k = 0usize;
    let mut raw = 0i64;
    while i < len {
        if k >= cap {
            return -1;
        }
        let Some(v) = (unsafe { read_varint63(src, &mut i) }) else {
            return -1;
        };
        raw = wrap63(raw.wrapping_add(zigzag63(v)));
        if raw > bound || raw < -bound {
            return -1;
        }
        let coord = o + g * raw;
        if coord > i32::MAX as i64 || coord < i32::MIN as i64 {
            return -1;
        }
        unsafe { *dst.add(k) = coord as i32 };
        k += 1;
    }
    k as i64
}

/// Decodes packed string-table indices into `dst[0..cap]`, validating `0 <= v < strings`.
/// Returns count (>= 0) or -1 on any error.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pbf_string_ids(
    src: *const u8,
    len: usize,
    dst: *mut i32,
    cap: usize,
    strings: i64,
) -> i64 {
    let mut i = 0usize;
    let mut k = 0usize;
    while i < len {
        if k >= cap {
            return -1;
        }
        let Some(raw) = (unsafe { read_varint63(src, &mut i) }) else {
            return -1;
        };
        let v = ((raw << 1) as i64) >> 1;
        if v < 0 || v >= strings {
            return -1;
        }
        unsafe { *dst.add(k) = v as i32 };
        k += 1;
    }
    k as i64
}

/// Decodes DenseNodes `keys_vals` into `offsets[0..nodes]` and `keys`/`values` starting at
/// `tags_pos` (with capacity `tags_cap` remaining from `tags_pos`).
/// Returns number of tags decoded (>= 0), or -1 on any error.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pbf_dense_tags(
    src: *const u8,
    len: usize,
    nodes: usize,
    offsets: *mut i32,
    offsets_cap: usize,
    keys: *mut i32,
    values: *mut i32,
    tags_pos: usize,
    tags_cap: usize,
    strings: i64,
) -> i64 {
    if nodes > offsets_cap {
        return -1;
    }
    let mut i = 0usize;
    let mut t = 0usize;
    for n in 0..nodes {
        unsafe { *offsets.add(n) = (tags_pos + t) as i32 };
        if i >= len {
            return -1;
        }
        // Fast path for untagged nodes (~70% of OSM nodes): single 0x00 terminator byte.
        if unsafe { *src.add(i) } == 0 {
            i += 1;
            continue;
        }
        loop {
            if i >= len {
                return -1;
            }
            let Some(rk) = (unsafe { read_varint63(src, &mut i) }) else {
                return -1;
            };
            let k = ((rk << 1) as i64) >> 1;
            if k == 0 {
                break;
            }
            if i >= len {
                return -1;
            }
            let Some(rv) = (unsafe { read_varint63(src, &mut i) }) else {
                return -1;
            };
            let v = ((rv << 1) as i64) >> 1;
            if k < 0 || k >= strings || v < 0 || v >= strings || t >= tags_cap {
                return -1;
            }
            unsafe {
                *keys.add(t) = k as i32;
                *values.add(t) = v as i32;
            }
            t += 1;
        }
    }
    if i != len {
        return -1;
    }
    t as i64
}

/// Reads a bounded 63-bit varint from `src[pos..limit]`, matching OCaml `Wire.varint`.
#[inline(always)]
unsafe fn read_varint63_checked(src: *const u8, pos: &mut usize, limit: usize) -> Option<u64> {
    let mut p = *pos;
    if p >= limit {
        return None;
    }
    let b0 = unsafe { *src.add(p) };
    if b0 < 0x80 {
        *pos = p + 1;
        return Some(b0 as u64);
    }
    let mut acc = (b0 & 0x7f) as u64;
    p += 1;
    let mut shift = 7u32;
    loop {
        if p >= limit {
            return None;
        }
        let b = unsafe { *src.add(p) };
        p += 1;
        if shift < 63 {
            acc |= ((b & 0x7f) as u64) << shift;
        }
        if b < 0x80 {
            *pos = p;
            return Some(acc & 0x7fff_ffff_ffff_ffff);
        }
        if shift >= 63 {
            return None;
        }
        shift += 7;
    }
}

/// Counts varints in a small packed slice `ptr[0..len]`, returning -1 if truncated.
#[inline(always)]
unsafe fn pbf_count_packed_checked(ptr: *const u8, len: usize) -> i64 {
    if len == 0 {
        return 0;
    }
    if unsafe { *ptr.add(len - 1) } >= 0x80 {
        return -1;
    }
    let mut n = 0usize;
    let mut i = 0usize;
    while i + 8 <= len {
        let w = unsafe { ptr.add(i).cast::<u64>().read_unaligned() };
        n += ((!w) & 0x8080_8080_8080_8080u64).count_ones() as usize;
        i += 8;
    }
    while i < len {
        if unsafe { *ptr.add(i) } < 0x80 {
            n += 1;
        }
        i += 1;
    }
    n as i64
}

/// Scans a PrimitiveGroup consisting solely of Way messages (field 3) in `src[gpos..gpos+glen]`.
/// Writes 7 `i64`s per way `[id, k_pos, k_len, v_pos, v_len, r_pos, r_len]` starting at
/// `out_way_buf[way_off * 7 ..]` and writes `[n_ways, total_tags, total_refs]` into `out_stats`.
/// Returns:
/// - `0` on success,
/// - `1` if `out_way_buf` needs more capacity (`way_off + n_ways >= out_cap_ways`),
/// - `-1` on any non-Way element, malformed protobuf, or unsupported encoding (caller falls back).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pbf_scan_way_group(
    src: *const u8,
    gpos: usize,
    glen: usize,
    out_way_buf: *mut i64,
    way_off: usize,
    out_cap_ways: usize,
    out_stats: *mut i64,
) -> i64 {
    let mut pos = gpos;
    let limit = gpos + glen;
    let mut n_ways = 0usize;
    let mut total_tags = 0usize;
    let mut total_refs = 0usize;

    while pos < limit {
        let Some(k) = (unsafe { read_varint63_checked(src, &mut pos, limit) }) else {
            return -1;
        };
        if (k & 7) != 2 || (k >> 3) != 3 {
            return -1;
        }
        let Some(raw_len) = (unsafe { read_varint63_checked(src, &mut pos, limit) }) else {
            return -1;
        };
        let elt_len_i = wrap63(raw_len as i64);
        if elt_len_i < 0 || (elt_len_i as usize) > limit - pos {
            return -1;
        }
        let elt_len = elt_len_i as usize;
        let mut ep = pos;
        let elt_limit = pos + elt_len;
        pos = elt_limit;

        if way_off + n_ways >= out_cap_ways {
            return 1;
        }

        let mut has_id = false;
        let mut id = 0i64;
        let mut k_pos = -1i64;
        let mut k_len = 0i64;
        let mut v_pos = -1i64;
        let mut v_len = 0i64;
        let mut r_pos = -1i64;
        let mut r_len = 0i64;

        while ep < elt_limit {
            let Some(fk) = (unsafe { read_varint63_checked(src, &mut ep, elt_limit) }) else {
                return -1;
            };
            let fwt = fk & 7;
            let ffn = fk >> 3;
            if ffn == 0 {
                return -1;
            }
            match ffn {
                1 => {
                    if fwt != 0 {
                        return -1;
                    }
                    let Some(v) = (unsafe { read_varint63_checked(src, &mut ep, elt_limit) })
                    else {
                        return -1;
                    };
                    id = wrap63(v as i64);
                    has_id = true;
                }
                2 => {
                    if fwt != 2 || k_pos >= 0 {
                        return -1;
                    }
                    let Some(rl) = (unsafe { read_varint63_checked(src, &mut ep, elt_limit) })
                    else {
                        return -1;
                    };
                    let l = wrap63(rl as i64);
                    if l < 0 || (l as usize) > elt_limit - ep {
                        return -1;
                    }
                    k_pos = ep as i64;
                    k_len = l;
                    ep += l as usize;
                }
                3 => {
                    if fwt != 2 || v_pos >= 0 {
                        return -1;
                    }
                    let Some(rl) = (unsafe { read_varint63_checked(src, &mut ep, elt_limit) })
                    else {
                        return -1;
                    };
                    let l = wrap63(rl as i64);
                    if l < 0 || (l as usize) > elt_limit - ep {
                        return -1;
                    }
                    v_pos = ep as i64;
                    v_len = l;
                    ep += l as usize;
                }
                8 => {
                    if fwt != 2 || r_pos >= 0 {
                        return -1;
                    }
                    let Some(rl) = (unsafe { read_varint63_checked(src, &mut ep, elt_limit) })
                    else {
                        return -1;
                    };
                    let l = wrap63(rl as i64);
                    if l < 0 || (l as usize) > elt_limit - ep {
                        return -1;
                    }
                    r_pos = ep as i64;
                    r_len = l;
                    ep += l as usize;
                }
                _ => match fwt {
                    0 => {
                        if unsafe { read_varint63_checked(src, &mut ep, elt_limit) }.is_none() {
                            return -1;
                        }
                    }
                    1 => {
                        if elt_limit - ep < 8 {
                            return -1;
                        }
                        ep += 8;
                    }
                    2 => {
                        let Some(rl) = (unsafe { read_varint63_checked(src, &mut ep, elt_limit) })
                        else {
                            return -1;
                        };
                        let l = wrap63(rl as i64);
                        if l < 0 || (l as usize) > elt_limit - ep {
                            return -1;
                        }
                        ep += l as usize;
                    }
                    5 => {
                        if elt_limit - ep < 4 {
                            return -1;
                        }
                        ep += 4;
                    }
                    _ => return -1,
                },
            }
        }

        if !has_id {
            return -1;
        }
        let nk = if k_pos >= 0 {
            let c = unsafe { pbf_count_packed_checked(src.add(k_pos as usize), k_len as usize) };
            if c < 0 {
                return -1;
            }
            c
        } else {
            0
        };
        let nv = if v_pos >= 0 {
            let c = unsafe { pbf_count_packed_checked(src.add(v_pos as usize), v_len as usize) };
            if c < 0 {
                return -1;
            }
            c
        } else {
            0
        };
        if nk != nv {
            return -1;
        }
        let nr = if r_pos >= 0 {
            let c = unsafe { pbf_count_packed_checked(src.add(r_pos as usize), r_len as usize) };
            if c < 0 {
                return -1;
            }
            c
        } else {
            0
        };

        let base = (way_off + n_ways) * 7;
        unsafe {
            *out_way_buf.add(base) = id;
            *out_way_buf.add(base + 1) = k_pos;
            *out_way_buf.add(base + 2) = k_len;
            *out_way_buf.add(base + 3) = v_pos;
            *out_way_buf.add(base + 4) = v_len;
            *out_way_buf.add(base + 5) = r_pos;
            *out_way_buf.add(base + 6) = r_len;
        }
        n_ways += 1;
        total_tags += nk as usize;
        total_refs += nr as usize;
    }

    unsafe {
        *out_stats.add(0) = n_ways as i64;
        *out_stats.add(1) = total_tags as i64;
        *out_stats.add(2) = total_refs as i64;
    }
    0
}

#[inline(always)]
unsafe fn read_str_id_fast(ptr: *const u8, i: &mut usize, nstrings: i64) -> i32 {
    let b0 = unsafe { *ptr.add(*i) };
    if b0 < 0x80 {
        *i += 1;
        let v = b0 as i64;
        return if v < nstrings { v as i32 } else { -1 };
    }
    let b1 = unsafe { *ptr.add(*i + 1) };
    if b1 < 0x80 {
        *i += 2;
        let v = ((b0 & 0x7f) as i64) | ((b1 as i64) << 7);
        return if v < nstrings { v as i32 } else { -1 };
    }
    let Some(raw) = (unsafe { read_varint63(ptr, i) }) else {
        return -1;
    };
    let v = ((raw << 1) as i64) >> 1;
    if v < 0 || v >= nstrings {
        -1
    } else {
        v as i32
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "bmi2")]
unsafe fn pbf_fill_ways_bmi2(
    src: *const u8,
    src_len: usize,
    way_buf: *const i64,
    n_ways: usize,
    nstrings: i64,
    dst_ids: *mut i64,
    dst_ref_offs: *mut i32,
    dst_refs: *mut i64,
    dst_refs_cap: usize,
    dst_tag_offs: *mut i32,
    dst_tag_keys: *mut i32,
    dst_tag_vals: *mut i32,
    dst_tags_cap: usize,
    out_totals: *mut i64,
) -> i64 {
    use core::arch::x86_64::_pext_u64;
    let mut ref_pos = 0usize;
    let mut tag_pos = 0usize;

    for w in 0..n_ways {
        let base = w * 7;
        let id = unsafe { *way_buf.add(base) };
        let k_pos = unsafe { *way_buf.add(base + 1) };
        let k_len = unsafe { *way_buf.add(base + 2) };
        let v_pos = unsafe { *way_buf.add(base + 3) };
        let v_len = unsafe { *way_buf.add(base + 4) };
        let r_pos = unsafe { *way_buf.add(base + 5) };
        let r_len = unsafe { *way_buf.add(base + 6) };

        unsafe {
            *dst_ids.add(w) = id;
            *dst_ref_offs.add(w) = ref_pos as i32;
        }

        if r_pos >= 0 && r_len > 0 {
            let rp = r_pos as usize;
            let rl = r_len as usize;
            if rp > src_len || rl > src_len - rp {
                return -1;
            }
            let rptr = unsafe { src.add(rp) };
            if unsafe { *rptr.add(rl - 1) } >= 0x80 {
                return -1;
            }
            let mut i = 0usize;
            let mut acc = 0i64;
            let safe_end = rl.saturating_sub(8);
            while i < safe_end {
                if ref_pos >= dst_refs_cap {
                    return -1;
                }
                let word = unsafe { rptr.add(i).cast::<u64>().read_unaligned() };
                let term = (!word) & 0x8080_8080_8080_8080u64;
                if term != 0 {
                    let tz = term.trailing_zeros();
                    let nbytes = ((tz >> 3) + 1) as usize;
                    let mask = 0x7f7f_7f7f_7f7f_7f7fu64 >> (64 - (nbytes << 3));
                    let v = _pext_u64(word, mask);
                    i += nbytes;
                    acc = wrap63(acc.wrapping_add(zigzag63(v)));
                    unsafe { *dst_refs.add(ref_pos) = acc };
                    ref_pos += 1;
                } else {
                    let Some(v) = (unsafe { read_varint63(rptr, &mut i) }) else {
                        return -1;
                    };
                    acc = wrap63(acc.wrapping_add(zigzag63(v)));
                    unsafe { *dst_refs.add(ref_pos) = acc };
                    ref_pos += 1;
                }
            }
            while i < rl {
                if ref_pos >= dst_refs_cap {
                    return -1;
                }
                let Some(v) = (unsafe { read_varint63(rptr, &mut i) }) else {
                    return -1;
                };
                acc = wrap63(acc.wrapping_add(zigzag63(v)));
                unsafe { *dst_refs.add(ref_pos) = acc };
                ref_pos += 1;
            }
        }

        unsafe {
            *dst_tag_offs.add(w) = tag_pos as i32;
        }

        let mut nk = 0usize;
        if k_pos >= 0 && k_len > 0 {
            let kp = k_pos as usize;
            let kl = k_len as usize;
            if kp > src_len || kl > src_len - kp {
                return -1;
            }
            let kptr = unsafe { src.add(kp) };
            if unsafe { *kptr.add(kl - 1) } >= 0x80 {
                return -1;
            }
            let mut i = 0usize;
            while i < kl {
                if tag_pos + nk >= dst_tags_cap {
                    return -1;
                }
                let v = unsafe { read_str_id_fast(kptr, &mut i, nstrings) };
                if v < 0 {
                    return -1;
                }
                unsafe { *dst_tag_keys.add(tag_pos + nk) = v };
                nk += 1;
            }
        }

        let mut nv = 0usize;
        if v_pos >= 0 && v_len > 0 {
            let vp = v_pos as usize;
            let vl = v_len as usize;
            if vp > src_len || vl > src_len - vp {
                return -1;
            }
            let vptr = unsafe { src.add(vp) };
            if unsafe { *vptr.add(vl - 1) } >= 0x80 {
                return -1;
            }
            let mut i = 0usize;
            while i < vl {
                if nv >= nk {
                    return -1;
                }
                let v = unsafe { read_str_id_fast(vptr, &mut i, nstrings) };
                if v < 0 {
                    return -1;
                }
                unsafe { *dst_tag_vals.add(tag_pos + nv) = v };
                nv += 1;
            }
        }
        if nv != nk {
            return -1;
        }
        tag_pos += nk;
    }

    unsafe {
        *out_totals.add(0) = ref_pos as i64;
        *out_totals.add(1) = tag_pos as i64;
    }
    0
}

/// Fills all Way columns for `n_ways` ways from `way_buf` (7 `i64`s per way).
/// Writes `[total_refs, total_tags]` to `out_totals[0..2]` and returns `0` on success,
/// or `-1` on any malformed varint, out-of-range string ID, or capacity overflow.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pbf_fill_ways(
    src: *const u8,
    src_len: usize,
    way_buf: *const i64,
    n_ways: usize,
    nstrings: i64,
    dst_ids: *mut i64,
    dst_ref_offs: *mut i32,
    dst_refs: *mut i64,
    dst_refs_cap: usize,
    dst_tag_offs: *mut i32,
    dst_tag_keys: *mut i32,
    dst_tag_vals: *mut i32,
    dst_tags_cap: usize,
    out_totals: *mut i64,
) -> i64 {
    #[cfg(target_arch = "x86_64")]
    if n_ways > 0 && std::arch::is_x86_feature_detected!("bmi2") {
        return unsafe {
            pbf_fill_ways_bmi2(
                src,
                src_len,
                way_buf,
                n_ways,
                nstrings,
                dst_ids,
                dst_ref_offs,
                dst_refs,
                dst_refs_cap,
                dst_tag_offs,
                dst_tag_keys,
                dst_tag_vals,
                dst_tags_cap,
                out_totals,
            )
        };
    }

    let mut ref_pos = 0usize;
    let mut tag_pos = 0usize;

    for w in 0..n_ways {
        let base = w * 7;
        let id = unsafe { *way_buf.add(base) };
        let k_pos = unsafe { *way_buf.add(base + 1) };
        let k_len = unsafe { *way_buf.add(base + 2) };
        let v_pos = unsafe { *way_buf.add(base + 3) };
        let v_len = unsafe { *way_buf.add(base + 4) };
        let r_pos = unsafe { *way_buf.add(base + 5) };
        let r_len = unsafe { *way_buf.add(base + 6) };

        unsafe {
            *dst_ids.add(w) = id;
            *dst_ref_offs.add(w) = ref_pos as i32;
        }

        if r_pos >= 0 && r_len > 0 {
            let rp = r_pos as usize;
            let rl = r_len as usize;
            if rp > src_len || rl > src_len - rp {
                return -1;
            }
            let rptr = unsafe { src.add(rp) };
            if unsafe { *rptr.add(rl - 1) } >= 0x80 {
                return -1;
            }
            let mut i = 0usize;
            let mut acc = 0i64;
            while i < rl {
                if ref_pos >= dst_refs_cap {
                    return -1;
                }
                let Some(v) = (unsafe { read_varint63(rptr, &mut i) }) else {
                    return -1;
                };
                acc = wrap63(acc.wrapping_add(zigzag63(v)));
                unsafe { *dst_refs.add(ref_pos) = acc };
                ref_pos += 1;
            }
        }

        unsafe {
            *dst_tag_offs.add(w) = tag_pos as i32;
        }

        let mut nk = 0usize;
        if k_pos >= 0 && k_len > 0 {
            let kp = k_pos as usize;
            let kl = k_len as usize;
            if kp > src_len || kl > src_len - kp {
                return -1;
            }
            let kptr = unsafe { src.add(kp) };
            if unsafe { *kptr.add(kl - 1) } >= 0x80 {
                return -1;
            }
            let mut i = 0usize;
            while i < kl {
                if tag_pos + nk >= dst_tags_cap {
                    return -1;
                }
                let v = unsafe { read_str_id_fast(kptr, &mut i, nstrings) };
                if v < 0 {
                    return -1;
                }
                unsafe { *dst_tag_keys.add(tag_pos + nk) = v };
                nk += 1;
            }
        }

        let mut nv = 0usize;
        if v_pos >= 0 && v_len > 0 {
            let vp = v_pos as usize;
            let vl = v_len as usize;
            if vp > src_len || vl > src_len - vp {
                return -1;
            }
            let vptr = unsafe { src.add(vp) };
            if unsafe { *vptr.add(vl - 1) } >= 0x80 {
                return -1;
            }
            let mut i = 0usize;
            while i < vl {
                if nv >= nk {
                    return -1;
                }
                let v = unsafe { read_str_id_fast(vptr, &mut i, nstrings) };
                if v < 0 {
                    return -1;
                }
                unsafe { *dst_tag_vals.add(tag_pos + nv) = v };
                nv += 1;
            }
        }
        if nv != nk {
            return -1;
        }
        tag_pos += nk;
    }

    unsafe {
        *out_totals.add(0) = ref_pos as i64;
        *out_totals.add(1) = tag_pos as i64;
    }
    0
}

struct TagSortScratch {
    ranks: Vec<i32>,
    uniq: Vec<(u64, u32)>,
}

thread_local! {
    static TAG_SORT_SCRATCH: std::cell::RefCell<TagSortScratch> =
        std::cell::RefCell::new(TagSortScratch {
            ranks: vec![-1i32; 256],
            uniq: Vec::with_capacity(64),
        });
}

#[inline(always)]
unsafe fn prefix8_be(sdata: *const u8, sdata_len: usize, a: usize, len: usize) -> u64 {
    if len == 0 {
        return 0;
    }
    if a + 8 <= sdata_len {
        let w = u64::from_be(unsafe { sdata.add(a).cast::<u64>().read_unaligned() });
        if len >= 8 {
            w
        } else {
            w & (!0u64 << ((8 - len) << 3))
        }
    } else {
        let mut w = 0u64;
        let m = len.min(8);
        for k in 0..m {
            w |= (unsafe { *sdata.add(a + k) } as u64) << ((7 - k) << 3);
        }
        w
    }
}

/// Sorts each entity's `(keys, vals)` slice in place by lexicographic order of the
/// packed PBF string table `(sdata, soffs)`, preserving relative order on equal keys.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pbf_sort_tags(
    sdata: *const u8,
    sdata_len: usize,
    soffs: *const i32,
    ns: usize,
    offsets: *const i32,
    n_entities: usize,
    keys: *mut i32,
    vals: *mut i32,
    total: usize,
) {
    if total <= 1 || n_entities == 0 || ns == 0 {
        return;
    }
    let sdata_slice = unsafe { std::slice::from_raw_parts(sdata, sdata_len) };
    TAG_SORT_SCRATCH.with(|cell| {
        let mut sc = cell.borrow_mut();
        if sc.ranks.len() < ns {
            let cap = ns.next_power_of_two().max(256);
            sc.ranks.resize(cap, -1);
        }
        let TagSortScratch { ranks, uniq } = &mut *sc;
        uniq.clear();
        for k in 0..total {
            let kid = unsafe { *keys.add(k) } as usize;
            if kid < ns && unsafe { *ranks.get_unchecked(kid) } < 0 {
                unsafe { *ranks.get_unchecked_mut(kid) = 0 };
                let a = unsafe { *soffs.add(kid) } as usize;
                let b = unsafe { *soffs.add(kid + 1) } as usize;
                let p = unsafe { prefix8_be(sdata, sdata_len, a, b.saturating_sub(a)) };
                uniq.push((p, kid as u32));
            }
        }
        let nk = uniq.len();
        if nk > 1 {
            uniq.sort_unstable_by(|&(p1, id1), &(p2, id2)| {
                p1.cmp(&p2).then_with(|| {
                    let a1 = unsafe { *soffs.add(id1 as usize) } as usize;
                    let b1 = unsafe { *soffs.add(id1 as usize + 1) } as usize;
                    let a2 = unsafe { *soffs.add(id2 as usize) } as usize;
                    let b2 = unsafe { *soffs.add(id2 as usize + 1) } as usize;
                    sdata_slice[a1..b1].cmp(&sdata_slice[a2..b2])
                })
            });
            let mut r = 0i32;
            let (mut prev_p, mut prev_id) = uniq[0];
            unsafe { *ranks.get_unchecked_mut(prev_id as usize) = 0 };
            for i in 1..nk {
                let (p, id) = unsafe { *uniq.get_unchecked(i) };
                let diff = if p != prev_p {
                    true
                } else {
                    let a1 = unsafe { *soffs.add(id as usize) } as usize;
                    let b1 = unsafe { *soffs.add(id as usize + 1) } as usize;
                    let a2 = unsafe { *soffs.add(prev_id as usize) } as usize;
                    let b2 = unsafe { *soffs.add(prev_id as usize + 1) } as usize;
                    sdata_slice[a1..b1] != sdata_slice[a2..b2]
                };
                if diff {
                    r += 1;
                    prev_p = p;
                    prev_id = id;
                }
                unsafe { *ranks.get_unchecked_mut(id as usize) = r };
            }
            if r > 0 {
                let mut lo = unsafe { *offsets.add(0) } as usize;
                for i in 0..n_entities {
                    let hi = unsafe { *offsets.add(i + 1) } as usize;
                    let len = hi.saturating_sub(lo);
                    if len == 2 {
                        let k0 = unsafe { *keys.add(lo) };
                        let k1 = unsafe { *keys.add(lo + 1) };
                        if unsafe { *ranks.get_unchecked(k0 as usize) }
                            > unsafe { *ranks.get_unchecked(k1 as usize) }
                        {
                            unsafe {
                                *keys.add(lo) = k1;
                                *keys.add(lo + 1) = k0;
                                let v0 = *vals.add(lo);
                                *vals.add(lo) = *vals.add(lo + 1);
                                *vals.add(lo + 1) = v0;
                            }
                        }
                    } else if len > 2 {
                        for a in (lo + 1)..hi {
                            let ka = unsafe { *keys.add(a) };
                            let ra = unsafe { *ranks.get_unchecked(ka as usize) };
                            let kprev = unsafe { *keys.add(a - 1) };
                            if unsafe { *ranks.get_unchecked(kprev as usize) } > ra {
                                let va = unsafe { *vals.add(a) };
                                unsafe {
                                    *keys.add(a) = kprev;
                                    *vals.add(a) = *vals.add(a - 1);
                                }
                                let mut j = a - 1;
                                while j > lo {
                                    let kj = unsafe { *keys.add(j - 1) };
                                    if unsafe { *ranks.get_unchecked(kj as usize) } > ra {
                                        unsafe {
                                            *keys.add(j) = kj;
                                            *vals.add(j) = *vals.add(j - 1);
                                        }
                                        j -= 1;
                                    } else {
                                        break;
                                    }
                                }
                                unsafe {
                                    *keys.add(j) = ka;
                                    *vals.add(j) = va;
                                }
                            }
                        }
                    }
                    lo = hi;
                }
            }
        }
        for &(_, id) in uniq.iter() {
            unsafe { *ranks.get_unchecked_mut(id as usize) = -1 };
        }
        if ranks.len() > 262_144 {
            ranks.truncate(4096);
            ranks.shrink_to_fit();
        }
    });
}

/// Extracts RLE `(values, lengths)` for `src[0..len]` into pre-allocated `values[0..r]` and
/// `lengths[0..r]` (caller guarantees `len > 0` and exact run count `r`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_runs_of_i64(
    src: *const i64,
    len: usize,
    values: *mut i64,
    lengths: *mut i64,
) {
    if len == 0 {
        return;
    }
    let s = unsafe { std::slice::from_raw_parts(src, len) };
    let mut cur = s[0];
    let mut run_len = 1i64;
    let mut k = 0usize;
    for &v in &s[1..] {
        if v == cur {
            run_len += 1;
        } else {
            unsafe {
                *values.add(k) = cur;
                *lengths.add(k) = run_len;
            }
            k += 1;
            cur = v;
            run_len = 1;
        }
    }
    unsafe {
        *values.add(k) = cur;
        *lengths.add(k) = run_len;
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_runs_of_i32(
    src: *const i32,
    len: usize,
    values: *mut i64,
    lengths: *mut i64,
) {
    if len == 0 {
        return;
    }
    let s = unsafe { std::slice::from_raw_parts(src, len) };
    let mut cur = s[0];
    let mut run_len = 1i64;
    let mut k = 0usize;
    for &v in &s[1..] {
        if v == cur {
            run_len += 1;
        } else {
            unsafe {
                *values.add(k) = cur as i64;
                *lengths.add(k) = run_len;
            }
            k += 1;
            cur = v;
            run_len = 1;
        }
    }
    unsafe {
        *values.add(k) = cur as i64;
        *lengths.add(k) = run_len;
    }
}

#[inline(always)]
unsafe fn copy_small_u64(src: *const u64, dst: *mut u64, m: usize) {
    if m <= 8 {
        for i in 0..m {
            unsafe { *dst.add(i) = *src.add(i) };
        }
    } else {
        unsafe { std::ptr::copy_nonoverlapping(src, dst, m) };
    }
}

#[inline(always)]
unsafe fn copy_small_u32(src: *const u32, dst: *mut u32, m: usize) {
    if m <= 16 {
        for i in 0..m {
            unsafe { *dst.add(i) = *src.add(i) };
        }
    } else {
        unsafe { std::ptr::copy_nonoverlapping(src, dst, m) };
    }
}

/// Single-chunk gather of 64-bit elements (int64 or float64) indexed by OCaml tagged `int array`.
#[inline(always)]
unsafe fn gather_single_prim<S: Copy, D: Copy, F: Fn(S) -> D>(
    src: *const S,
    rows: &[i64],
    dst: *mut D,
    missing: usize,
    zero: D,
    map: F,
) {
    const PF: usize = 16;
    let len = rows.len();
    if len == 0 {
        return;
    }
    if missing == 0 {
        if len >= PF {
            for j in 0..PF {
                let pi = (unsafe { *rows.get_unchecked(j) } >> 1) as usize;
                unsafe { prefetch_t0(src.add(pi)) };
            }
            for k in 0..len - PF {
                let pi = (unsafe { *rows.get_unchecked(k + PF) } >> 1) as usize;
                unsafe { prefetch_t0(src.add(pi)) };
                let i = (unsafe { *rows.get_unchecked(k) } >> 1) as usize;
                unsafe { *dst.add(k) = map(*src.add(i)) };
            }
            for k in len - PF..len {
                let i = (unsafe { *rows.get_unchecked(k) } >> 1) as usize;
                unsafe { *dst.add(k) = map(*src.add(i)) };
            }
        } else {
            for (k, &tr) in rows.iter().enumerate() {
                let i = (tr >> 1) as usize;
                unsafe { *dst.add(k) = map(*src.add(i)) };
            }
        }
    } else if len >= PF {
        for j in 0..PF {
            let pi = unsafe { *rows.get_unchecked(j) } >> 1;
            if pi >= 0 {
                unsafe { prefetch_t0(src.add(pi as usize)) };
            }
        }
        for k in 0..len - PF {
            let pi = unsafe { *rows.get_unchecked(k + PF) } >> 1;
            if pi >= 0 {
                unsafe { prefetch_t0(src.add(pi as usize)) };
            }
            let i = unsafe { *rows.get_unchecked(k) } >> 1;
            unsafe {
                *dst.add(k) = if i >= 0 {
                    map(*src.add(i as usize))
                } else {
                    zero
                }
            };
        }
        for k in len - PF..len {
            let i = unsafe { *rows.get_unchecked(k) } >> 1;
            unsafe {
                *dst.add(k) = if i >= 0 {
                    map(*src.add(i as usize))
                } else {
                    zero
                }
            };
        }
    } else {
        for (k, &tr) in rows.iter().enumerate() {
            let i = tr >> 1;
            unsafe {
                *dst.add(k) = if i >= 0 {
                    map(*src.add(i as usize))
                } else {
                    zero
                }
            };
        }
    }
}

#[inline(always)]
unsafe fn gather_chunks_prim<S: Copy, D: Copy, F: Fn(S) -> D>(
    ptrs: *const usize,
    ids: &[i64],
    offs: &[i64],
    dst: *mut D,
    nulls: usize,
    zero: D,
    map: F,
) {
    const PF: usize = 64;
    let len = ids.len();
    if len == 0 {
        return;
    }
    if nulls == 0 {
        if len >= PF {
            let mut ring = [std::ptr::null::<S>(); PF];
            for j in 0..PF {
                let c = (unsafe { *ids.get_unchecked(j) } >> 1) as usize;
                let o = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let p = unsafe { (*ptrs.add(c) as *const S).add(o) };
                unsafe { prefetch_t0(p) };
                ring[j] = p;
            }
            let steady = len - PF;
            let mut k = 0usize;
            while k + 4 <= steady {
                let slot = k & (PF - 1);
                unsafe {
                    *dst.add(k) = map(*ring[slot]);
                    *dst.add(k + 1) = map(*ring[slot + 1]);
                    *dst.add(k + 2) = map(*ring[slot + 2]);
                    *dst.add(k + 3) = map(*ring[slot + 3]);
                }
                let nk = k + PF;
                let p0 = unsafe {
                    (*ptrs.add((*ids.get_unchecked(nk) >> 1) as usize) as *const S)
                        .add((*offs.get_unchecked(nk) >> 1) as usize)
                };
                let p1 = unsafe {
                    (*ptrs.add((*ids.get_unchecked(nk + 1) >> 1) as usize) as *const S)
                        .add((*offs.get_unchecked(nk + 1) >> 1) as usize)
                };
                let p2 = unsafe {
                    (*ptrs.add((*ids.get_unchecked(nk + 2) >> 1) as usize) as *const S)
                        .add((*offs.get_unchecked(nk + 2) >> 1) as usize)
                };
                let p3 = unsafe {
                    (*ptrs.add((*ids.get_unchecked(nk + 3) >> 1) as usize) as *const S)
                        .add((*offs.get_unchecked(nk + 3) >> 1) as usize)
                };
                unsafe {
                    prefetch_t0(p0);
                    prefetch_t0(p1);
                    prefetch_t0(p2);
                    prefetch_t0(p3);
                }
                ring[slot] = p0;
                ring[slot + 1] = p1;
                ring[slot + 2] = p2;
                ring[slot + 3] = p3;
                k += 4;
            }
            while k < steady {
                let slot = k & (PF - 1);
                unsafe { *dst.add(k) = map(*ring[slot]) };
                let nk = k + PF;
                let c = (unsafe { *ids.get_unchecked(nk) } >> 1) as usize;
                let o = (unsafe { *offs.get_unchecked(nk) } >> 1) as usize;
                let np = unsafe { (*ptrs.add(c) as *const S).add(o) };
                unsafe { prefetch_t0(np) };
                ring[slot] = np;
                k += 1;
            }
            for k in steady..len {
                unsafe { *dst.add(k) = map(*ring[k & (PF - 1)]) };
            }
        } else {
            for k in 0..len {
                let c = (unsafe { *ids.get_unchecked(k) } >> 1) as usize;
                let o = (unsafe { *offs.get_unchecked(k) } >> 1) as usize;
                let p = unsafe { *ptrs.add(c) } as *const S;
                unsafe { *dst.add(k) = map(*p.add(o)) };
            }
        }
    } else if len >= PF {
        let mut ring = [std::ptr::null::<S>(); PF];
        for j in 0..PF {
            let c = unsafe { *ids.get_unchecked(j) } >> 1;
            if c >= 0 {
                let o = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let p = unsafe { (*ptrs.add(c as usize) as *const S).add(o) };
                unsafe { prefetch_t0(p) };
                ring[j] = p;
            }
        }
        for k in 0..len - PF {
            let slot = k & (PF - 1);
            let p = ring[slot];
            unsafe { *dst.add(k) = if p.is_null() { zero } else { map(*p) } };
            let nk = k + PF;
            let c = unsafe { *ids.get_unchecked(nk) } >> 1;
            if c >= 0 {
                let o = (unsafe { *offs.get_unchecked(nk) } >> 1) as usize;
                let np = unsafe { (*ptrs.add(c as usize) as *const S).add(o) };
                unsafe { prefetch_t0(np) };
                ring[slot] = np;
            } else {
                ring[slot] = std::ptr::null();
            }
        }
        for k in len - PF..len {
            let p = ring[k & (PF - 1)];
            unsafe { *dst.add(k) = if p.is_null() { zero } else { map(*p) } };
        }
    } else {
        for k in 0..len {
            let c = unsafe { *ids.get_unchecked(k) } >> 1;
            if c >= 0 {
                let o = (unsafe { *offs.get_unchecked(k) } >> 1) as usize;
                let p = unsafe { *ptrs.add(c as usize) } as *const S;
                unsafe { *dst.add(k) = map(*p.add(o)) };
            } else {
                unsafe { *dst.add(k) = zero };
            }
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_u64(
    src: *const u64,
    tagged_rows: *const i64,
    dst: *mut u64,
    len: usize,
    missing: usize,
) {
    if len == 0 {
        return;
    }
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    unsafe { gather_single_prim(src, rows, dst, missing, 0u64, |v| v) };
}

/// Single-chunk gather of 32-bit elements (int32 or string codes) indexed by OCaml tagged `int array`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_u32(
    src: *const u32,
    tagged_rows: *const i64,
    dst: *mut u32,
    len: usize,
    missing: usize,
) {
    if len == 0 {
        return;
    }
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    unsafe { gather_single_prim(src, rows, dst, missing, 0u32, |v| v) };
}

/// Single-chunk gather of int32 widened to int64, indexed by OCaml tagged `int array`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_i32_to_i64(
    src: *const i32,
    tagged_rows: *const i64,
    dst: *mut i64,
    len: usize,
    missing: usize,
) {
    if len == 0 {
        return;
    }
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    unsafe { gather_single_prim(src, rows, dst, missing, 0i64, |v| v as i64) };
}

/// Single-chunk gather of bool bytes (normalized to 0/1) indexed by OCaml tagged `int array`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_bool(
    src: *const u8,
    tagged_rows: *const i64,
    dst: *mut u8,
    len: usize,
    missing: usize,
) {
    if len == 0 {
        return;
    }
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    unsafe { gather_single_prim(src, rows, dst, missing, 0u8, |v| (v != 0) as u8) };
}

/// Single-chunk gather of validity bytes; returns 1 if any gathered byte is 0, else 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_validity(
    src: *const u8,
    tagged_rows: *const i64,
    dst: *mut u8,
    len: usize,
    missing: usize,
) -> usize {
    if len == 0 {
        return 0;
    }
    const PF: usize = 16;
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    let mut has_null = 0u8;
    if missing == 0 {
        if len >= PF {
            for j in 0..PF {
                let pi = (unsafe { *rows.get_unchecked(j) } >> 1) as usize;
                unsafe { prefetch_t0(src.add(pi)) };
            }
            for k in 0..len - PF {
                let pi = (unsafe { *rows.get_unchecked(k + PF) } >> 1) as usize;
                unsafe { prefetch_t0(src.add(pi)) };
                let i = (unsafe { *rows.get_unchecked(k) } >> 1) as usize;
                let ok = unsafe { *src.add(i) };
                unsafe { *dst.add(k) = ok };
                has_null |= (ok == 0) as u8;
            }
            for k in len - PF..len {
                let i = (unsafe { *rows.get_unchecked(k) } >> 1) as usize;
                let ok = unsafe { *src.add(i) };
                unsafe { *dst.add(k) = ok };
                has_null |= (ok == 0) as u8;
            }
        } else {
            for (k, &tr) in rows.iter().enumerate() {
                let i = (tr >> 1) as usize;
                let ok = unsafe { *src.add(i) };
                unsafe { *dst.add(k) = ok };
                has_null |= (ok == 0) as u8;
            }
        }
    } else if len >= PF {
        for j in 0..PF {
            let pi = unsafe { *rows.get_unchecked(j) } >> 1;
            if pi >= 0 {
                unsafe { prefetch_t0(src.add(pi as usize)) };
            }
        }
        for k in 0..len - PF {
            let pi = unsafe { *rows.get_unchecked(k + PF) } >> 1;
            if pi >= 0 {
                unsafe { prefetch_t0(src.add(pi as usize)) };
            }
            let i = unsafe { *rows.get_unchecked(k) } >> 1;
            let ok = if i >= 0 {
                unsafe { *src.add(i as usize) }
            } else {
                0
            };
            unsafe { *dst.add(k) = ok };
            has_null |= (ok == 0) as u8;
        }
        for k in len - PF..len {
            let i = unsafe { *rows.get_unchecked(k) } >> 1;
            let ok = if i >= 0 {
                unsafe { *src.add(i as usize) }
            } else {
                0
            };
            unsafe { *dst.add(k) = ok };
            has_null |= (ok == 0) as u8;
        }
    } else {
        for (k, &tr) in rows.iter().enumerate() {
            let i = tr >> 1;
            let ok = if i >= 0 {
                unsafe { *src.add(i as usize) }
            } else {
                0
            };
            unsafe { *dst.add(k) = ok };
            has_null |= (ok == 0) as u8;
        }
    }
    has_null as usize
}

/// Writes `dst[k] = (rows[k] >= 0) as u8` and returns 1 if any entry is < 0, else 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_validity_from_rows(
    tagged_rows: *const i64,
    dst: *mut u8,
    len: usize,
) -> usize {
    if len == 0 {
        return 0;
    }
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    let mut has_null = 0u8;
    for (k, &tr) in rows.iter().enumerate() {
        let ok = (tr >= 0) as u8;
        unsafe { *dst.add(k) = ok };
        has_null |= ok ^ 1;
    }
    has_null as usize
}

/// Builds gathered list offsets in `dst_offs[1..=len]` starting from `dst_offs[0]`, returning final total.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_offsets(
    src_offs: *const i64,
    tagged_rows: *const i64,
    dst_offs: *mut i64,
    len: usize,
    missing: usize,
) -> i64 {
    let mut acc = unsafe { *dst_offs };
    if len == 0 {
        return acc;
    }
    const PF: usize = 16;
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    if missing == 0 {
        if len >= PF {
            for j in 0..PF {
                let pi = (unsafe { *rows.get_unchecked(j) } >> 1) as usize;
                unsafe { prefetch_t0(src_offs.add(pi)) };
            }
            for k in 0..len - PF {
                let pi = (unsafe { *rows.get_unchecked(k + PF) } >> 1) as usize;
                unsafe { prefetch_t0(src_offs.add(pi)) };
                let i = (unsafe { *rows.get_unchecked(k) } >> 1) as usize;
                let lo = unsafe { *src_offs.add(i) };
                let hi = unsafe { *src_offs.add(i + 1) };
                acc += hi - lo;
                unsafe { *dst_offs.add(k + 1) = acc };
            }
            for k in len - PF..len {
                let i = (unsafe { *rows.get_unchecked(k) } >> 1) as usize;
                let lo = unsafe { *src_offs.add(i) };
                let hi = unsafe { *src_offs.add(i + 1) };
                acc += hi - lo;
                unsafe { *dst_offs.add(k + 1) = acc };
            }
        } else {
            for (k, &tr) in rows.iter().enumerate() {
                let i = (tr >> 1) as usize;
                let lo = unsafe { *src_offs.add(i) };
                let hi = unsafe { *src_offs.add(i + 1) };
                acc += hi - lo;
                unsafe { *dst_offs.add(k + 1) = acc };
            }
        }
    } else {
        for k in 0..len {
            if k + PF < len {
                let pi = unsafe { *rows.get_unchecked(k + PF) } >> 1;
                if pi >= 0 {
                    unsafe { prefetch_t0(src_offs.add(pi as usize)) };
                }
            }
            let i = unsafe { *rows.get_unchecked(k) } >> 1;
            if i >= 0 {
                let iu = i as usize;
                let lo = unsafe { *src_offs.add(iu) };
                let hi = unsafe { *src_offs.add(iu + 1) };
                acc += hi - lo;
            }
            unsafe { *dst_offs.add(k + 1) = acc };
        }
    }
    acc
}

/// Single-chunk fused list-element gather (64-bit elements).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_u64(
    src_offs: *const i64,
    src_vals: *const u64,
    tagged_rows: *const i64,
    dst: *mut u64,
    len: usize,
    missing: usize,
) {
    if len == 0 {
        return;
    }
    const PF_DATA: usize = 16;
    const PF_OFF: usize = 32;
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    let mut pos = 0usize;
    if missing == 0 {
        if len >= PF_DATA {
            let mut ring_src = [std::ptr::null::<u64>(); PF_DATA];
            let mut ring_m = [0usize; PF_DATA];
            for j in 0..len.min(PF_OFF) {
                let i = (unsafe { *rows.get_unchecked(j) } >> 1) as usize;
                unsafe { prefetch_t0(src_offs.add(i)) };
            }
            for j in 0..PF_DATA {
                let i = (unsafe { *rows.get_unchecked(j) } >> 1) as usize;
                let lo = unsafe { *src_offs.add(i) } as usize;
                let hi = unsafe { *src_offs.add(i + 1) } as usize;
                let m = hi - lo;
                let s = unsafe { src_vals.add(lo) };
                if m > 0 {
                    unsafe { prefetch_t0(s) };
                }
                ring_src[j] = s;
                ring_m[j] = m;
            }
            for k in 0..len {
                if k + PF_OFF < len {
                    let i = (unsafe { *rows.get_unchecked(k + PF_OFF) } >> 1) as usize;
                    unsafe { prefetch_t0(src_offs.add(i)) };
                }
                let slot = k & (PF_DATA - 1);
                let m = ring_m[slot];
                if m > 0 {
                    unsafe { copy_small_u64(ring_src[slot], dst.add(pos), m) };
                    pos += m;
                }
                if k + PF_DATA < len {
                    let i = (unsafe { *rows.get_unchecked(k + PF_DATA) } >> 1) as usize;
                    let lo = unsafe { *src_offs.add(i) } as usize;
                    let hi = unsafe { *src_offs.add(i + 1) } as usize;
                    let nm = hi - lo;
                    let ns = unsafe { src_vals.add(lo) };
                    if nm > 0 {
                        unsafe { prefetch_t0(ns) };
                    }
                    ring_src[slot] = ns;
                    ring_m[slot] = nm;
                }
            }
            return;
        }
        for &tr in rows {
            let i = (tr >> 1) as usize;
            let lo = unsafe { *src_offs.add(i) } as usize;
            let hi = unsafe { *src_offs.add(i + 1) } as usize;
            let m = hi - lo;
            if m > 0 {
                unsafe { copy_small_u64(src_vals.add(lo), dst.add(pos), m) };
                pos += m;
            }
        }
    } else if len >= PF_DATA {
        let mut ring_src = [std::ptr::null::<u64>(); PF_DATA];
        let mut ring_m = [0usize; PF_DATA];
        for j in 0..len.min(PF_OFF) {
            let pi = unsafe { *rows.get_unchecked(j) } >> 1;
            if pi >= 0 {
                unsafe { prefetch_t0(src_offs.add(pi as usize)) };
            }
        }
        for j in 0..PF_DATA {
            let i = unsafe { *rows.get_unchecked(j) } >> 1;
            if i >= 0 {
                let iu = i as usize;
                let lo = unsafe { *src_offs.add(iu) } as usize;
                let hi = unsafe { *src_offs.add(iu + 1) } as usize;
                let m = hi - lo;
                let s = unsafe { src_vals.add(lo) };
                if m > 0 {
                    unsafe { prefetch_t0(s) };
                }
                ring_src[j] = s;
                ring_m[j] = m;
            }
        }
        for k in 0..len {
            if k + PF_OFF < len {
                let pi = unsafe { *rows.get_unchecked(k + PF_OFF) } >> 1;
                if pi >= 0 {
                    unsafe { prefetch_t0(src_offs.add(pi as usize)) };
                }
            }
            let slot = k & (PF_DATA - 1);
            let m = ring_m[slot];
            if m > 0 {
                unsafe { copy_small_u64(ring_src[slot], dst.add(pos), m) };
                pos += m;
            }
            if k + PF_DATA < len {
                let i = unsafe { *rows.get_unchecked(k + PF_DATA) } >> 1;
                if i >= 0 {
                    let iu = i as usize;
                    let lo = unsafe { *src_offs.add(iu) } as usize;
                    let hi = unsafe { *src_offs.add(iu + 1) } as usize;
                    let nm = hi - lo;
                    let ns = unsafe { src_vals.add(lo) };
                    if nm > 0 {
                        unsafe { prefetch_t0(ns) };
                    }
                    ring_src[slot] = ns;
                    ring_m[slot] = nm;
                } else {
                    ring_m[slot] = 0;
                }
            }
        }
    } else {
        for &tr in rows {
            let i = tr >> 1;
            if i >= 0 {
                let iu = i as usize;
                let lo = unsafe { *src_offs.add(iu) } as usize;
                let hi = unsafe { *src_offs.add(iu + 1) } as usize;
                let m = hi - lo;
                if m > 0 {
                    unsafe { copy_small_u64(src_vals.add(lo), dst.add(pos), m) };
                    pos += m;
                }
            }
        }
    }
}

/// Single-chunk fused list-element gather (32-bit elements).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_u32(
    src_offs: *const i64,
    src_vals: *const u32,
    tagged_rows: *const i64,
    dst: *mut u32,
    len: usize,
    missing: usize,
) {
    if len == 0 {
        return;
    }
    const PF_DATA: usize = 16;
    const PF_OFF: usize = 32;
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    let mut pos = 0usize;
    if missing == 0 {
        if len >= PF_DATA {
            let mut ring_src = [std::ptr::null::<u32>(); PF_DATA];
            let mut ring_m = [0usize; PF_DATA];
            for j in 0..len.min(PF_OFF) {
                let i = (unsafe { *rows.get_unchecked(j) } >> 1) as usize;
                unsafe { prefetch_t0(src_offs.add(i)) };
            }
            for j in 0..PF_DATA {
                let i = (unsafe { *rows.get_unchecked(j) } >> 1) as usize;
                let lo = unsafe { *src_offs.add(i) } as usize;
                let hi = unsafe { *src_offs.add(i + 1) } as usize;
                let m = hi - lo;
                let s = unsafe { src_vals.add(lo) };
                if m > 0 {
                    unsafe { prefetch_t0(s) };
                }
                ring_src[j] = s;
                ring_m[j] = m;
            }
            for k in 0..len {
                if k + PF_OFF < len {
                    let i = (unsafe { *rows.get_unchecked(k + PF_OFF) } >> 1) as usize;
                    unsafe { prefetch_t0(src_offs.add(i)) };
                }
                let slot = k & (PF_DATA - 1);
                let m = ring_m[slot];
                if m > 0 {
                    unsafe { copy_small_u32(ring_src[slot], dst.add(pos), m) };
                    pos += m;
                }
                if k + PF_DATA < len {
                    let i = (unsafe { *rows.get_unchecked(k + PF_DATA) } >> 1) as usize;
                    let lo = unsafe { *src_offs.add(i) } as usize;
                    let hi = unsafe { *src_offs.add(i + 1) } as usize;
                    let nm = hi - lo;
                    let ns = unsafe { src_vals.add(lo) };
                    if nm > 0 {
                        unsafe { prefetch_t0(ns) };
                    }
                    ring_src[slot] = ns;
                    ring_m[slot] = nm;
                }
            }
            return;
        }
        for &tr in rows {
            let i = (tr >> 1) as usize;
            let lo = unsafe { *src_offs.add(i) } as usize;
            let hi = unsafe { *src_offs.add(i + 1) } as usize;
            let m = hi - lo;
            if m > 0 {
                unsafe { copy_small_u32(src_vals.add(lo), dst.add(pos), m) };
                pos += m;
            }
        }
    } else if len >= PF_DATA {
        let mut ring_src = [std::ptr::null::<u32>(); PF_DATA];
        let mut ring_m = [0usize; PF_DATA];
        for j in 0..len.min(PF_OFF) {
            let pi = unsafe { *rows.get_unchecked(j) } >> 1;
            if pi >= 0 {
                unsafe { prefetch_t0(src_offs.add(pi as usize)) };
            }
        }
        for j in 0..PF_DATA {
            let i = unsafe { *rows.get_unchecked(j) } >> 1;
            if i >= 0 {
                let iu = i as usize;
                let lo = unsafe { *src_offs.add(iu) } as usize;
                let hi = unsafe { *src_offs.add(iu + 1) } as usize;
                let m = hi - lo;
                let s = unsafe { src_vals.add(lo) };
                if m > 0 {
                    unsafe { prefetch_t0(s) };
                }
                ring_src[j] = s;
                ring_m[j] = m;
            }
        }
        for k in 0..len {
            if k + PF_OFF < len {
                let pi = unsafe { *rows.get_unchecked(k + PF_OFF) } >> 1;
                if pi >= 0 {
                    unsafe { prefetch_t0(src_offs.add(pi as usize)) };
                }
            }
            let slot = k & (PF_DATA - 1);
            let m = ring_m[slot];
            if m > 0 {
                unsafe { copy_small_u32(ring_src[slot], dst.add(pos), m) };
                pos += m;
            }
            if k + PF_DATA < len {
                let i = unsafe { *rows.get_unchecked(k + PF_DATA) } >> 1;
                if i >= 0 {
                    let iu = i as usize;
                    let lo = unsafe { *src_offs.add(iu) } as usize;
                    let hi = unsafe { *src_offs.add(iu + 1) } as usize;
                    let nm = hi - lo;
                    let ns = unsafe { src_vals.add(lo) };
                    if nm > 0 {
                        unsafe { prefetch_t0(ns) };
                    }
                    ring_src[slot] = ns;
                    ring_m[slot] = nm;
                } else {
                    ring_m[slot] = 0;
                }
            }
        }
    } else {
        for &tr in rows {
            let i = tr >> 1;
            if i >= 0 {
                let iu = i as usize;
                let lo = unsafe { *src_offs.add(iu) } as usize;
                let hi = unsafe { *src_offs.add(iu + 1) } as usize;
                let m = hi - lo;
                if m > 0 {
                    unsafe { copy_small_u32(src_vals.add(lo), dst.add(pos), m) };
                    pos += m;
                }
            }
        }
    }
}

/// Single-chunk fused list-element gather (int32 widened to int64).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_i32_to_i64(
    src_offs: *const i64,
    src_vals: *const i32,
    tagged_rows: *const i64,
    dst: *mut i64,
    len: usize,
    missing: usize,
) {
    if len == 0 {
        return;
    }
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    let mut pos = 0usize;
    for &tr in rows {
        let i = tr >> 1;
        if missing == 0 || i >= 0 {
            let iu = i as usize;
            let lo = unsafe { *src_offs.add(iu) } as usize;
            let hi = unsafe { *src_offs.add(iu + 1) } as usize;
            for e in lo..hi {
                unsafe { *dst.add(pos) = *src_vals.add(e) as i64 };
                pos += 1;
            }
        }
    }
}

/// Single-chunk fused list-element gather (bool bytes normalized to 0/1).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_bool(
    src_offs: *const i64,
    src_vals: *const u8,
    tagged_rows: *const i64,
    dst: *mut u8,
    len: usize,
    missing: usize,
) {
    if len == 0 {
        return;
    }
    let rows = unsafe { std::slice::from_raw_parts(tagged_rows, len) };
    let mut pos = 0usize;
    for &tr in rows {
        let i = tr >> 1;
        if missing == 0 || i >= 0 {
            let iu = i as usize;
            let lo = unsafe { *src_offs.add(iu) } as usize;
            let hi = unsafe { *src_offs.add(iu + 1) } as usize;
            for e in lo..hi {
                unsafe { *dst.add(pos) = (*src_vals.add(e) != 0) as u8 };
                pos += 1;
            }
        }
    }
}

/// Multi-chunk gather of 64-bit elements (int64 or float64).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_chunks_u64(
    ptrs: *const usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut u64,
    len: usize,
    nulls: usize,
) {
    if len == 0 {
        return;
    }
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    unsafe { gather_chunks_prim(ptrs, ids, offs, dst, nulls, 0u64, |v: u64| v) };
}

/// Multi-chunk gather of 32-bit elements (int32 or string codes).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_chunks_u32(
    ptrs: *const usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut u32,
    len: usize,
    nulls: usize,
) {
    if len == 0 {
        return;
    }
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    unsafe { gather_chunks_prim(ptrs, ids, offs, dst, nulls, 0u32, |v: u32| v) };
}

/// Multi-chunk gather of bool bytes (normalized to 0/1).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_chunks_bool(
    ptrs: *const usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut u8,
    len: usize,
    nulls: usize,
) {
    if len == 0 {
        return;
    }
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    unsafe { gather_chunks_prim(ptrs, ids, offs, dst, nulls, 0u8, |v: u8| (v != 0) as u8) };
}

/// Multi-chunk gather of mixed int32/int64 chunks into int64.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_chunks_int_mixed(
    ptrs: *const usize,
    is64: *const u8,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut i64,
    len: usize,
    nulls: usize,
) {
    if len == 0 {
        return;
    }
    const PF: usize = 16;
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    if len >= PF {
        let mut ring_ptr = [0usize; PF];
        let mut ring_tag = [0u8; PF]; // 0 = null, 1 = i32, 2 = i64
        for j in 0..PF {
            let c = unsafe { *ids.get_unchecked(j) } >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let o = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let base = unsafe { *ptrs.add(cu) };
                if unsafe { *is64.add(cu) } != 0 {
                    let p = unsafe { (base as *const i64).add(o) };
                    unsafe { prefetch_t0(p) };
                    ring_ptr[j] = p as usize;
                    ring_tag[j] = 2;
                } else {
                    let p = unsafe { (base as *const i32).add(o) };
                    unsafe { prefetch_t0(p) };
                    ring_ptr[j] = p as usize;
                    ring_tag[j] = 1;
                }
            }
        }
        for k in 0..len - PF {
            let slot = k & (PF - 1);
            let tag = ring_tag[slot];
            let v = if tag == 2 {
                unsafe { *(ring_ptr[slot] as *const i64) }
            } else if tag == 1 {
                unsafe { *(ring_ptr[slot] as *const i32) as i64 }
            } else {
                0
            };
            unsafe { *dst.add(k) = v };

            let nk = k + PF;
            let c = unsafe { *ids.get_unchecked(nk) } >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let o = (unsafe { *offs.get_unchecked(nk) } >> 1) as usize;
                let base = unsafe { *ptrs.add(cu) };
                if unsafe { *is64.add(cu) } != 0 {
                    let p = unsafe { (base as *const i64).add(o) };
                    unsafe { prefetch_t0(p) };
                    ring_ptr[slot] = p as usize;
                    ring_tag[slot] = 2;
                } else {
                    let p = unsafe { (base as *const i32).add(o) };
                    unsafe { prefetch_t0(p) };
                    ring_ptr[slot] = p as usize;
                    ring_tag[slot] = 1;
                }
            } else {
                ring_tag[slot] = 0;
            }
        }
        for k in len - PF..len {
            let slot = k & (PF - 1);
            let tag = ring_tag[slot];
            let v = if tag == 2 {
                unsafe { *(ring_ptr[slot] as *const i64) }
            } else if tag == 1 {
                unsafe { *(ring_ptr[slot] as *const i32) as i64 }
            } else {
                0
            };
            unsafe { *dst.add(k) = v };
        }
        return;
    }
    if nulls == 0 {
        for k in 0..len {
            let c = (unsafe { *ids.get_unchecked(k) } >> 1) as usize;
            let o = (unsafe { *offs.get_unchecked(k) } >> 1) as usize;
            let ptr = unsafe { *ptrs.add(c) };
            let v = if unsafe { *is64.add(c) } != 0 {
                unsafe { *(ptr as *const i64).add(o) }
            } else {
                unsafe { *(ptr as *const i32).add(o) as i64 }
            };
            unsafe { *dst.add(k) = v };
        }
    } else {
        for k in 0..len {
            let c = unsafe { *ids.get_unchecked(k) } >> 1;
            if c >= 0 {
                let cu = c as usize;
                let o = (unsafe { *offs.get_unchecked(k) } >> 1) as usize;
                let ptr = unsafe { *ptrs.add(cu) };
                let v = if unsafe { *is64.add(cu) } != 0 {
                    unsafe { *(ptr as *const i64).add(o) }
                } else {
                    unsafe { *(ptr as *const i32).add(o) as i64 }
                };
                unsafe { *dst.add(k) = v };
            } else {
                unsafe { *dst.add(k) = 0 };
            }
        }
    }
}

/// Multi-chunk validity gather (`val_ptrs[c] == 0` means chunk has no nulls).
/// Returns 1 if any output byte is 0, else 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_chunks_validity(
    val_ptrs: *const usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut u8,
    len: usize,
    nulls: usize,
) -> usize {
    if len == 0 {
        return 0;
    }
    static VALID_ONE: u8 = 1;
    static VALID_ZERO: u8 = 0;
    const PF: usize = 16;
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    let mut has_null = 0u8;
    if len >= PF {
        let mut ring = [&VALID_ONE as *const u8; PF];
        for j in 0..PF {
            let c = unsafe { *ids.get_unchecked(j) } >> 1;
            let p = if nulls != 0 && c < 0 {
                &VALID_ZERO as *const u8
            } else {
                let vp = unsafe { *val_ptrs.add(c as usize) } as *const u8;
                if vp.is_null() {
                    &VALID_ONE as *const u8
                } else {
                    let o = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                    let p = unsafe { vp.add(o) };
                    unsafe { prefetch_t0(p) };
                    p
                }
            };
            ring[j] = p;
        }
        for k in 0..len - PF {
            let slot = k & (PF - 1);
            let ok = unsafe { *ring[slot] };
            unsafe { *dst.add(k) = ok };
            has_null |= (ok == 0) as u8;

            let nk = k + PF;
            let c = unsafe { *ids.get_unchecked(nk) } >> 1;
            ring[slot] = if nulls != 0 && c < 0 {
                &VALID_ZERO as *const u8
            } else {
                let vp = unsafe { *val_ptrs.add(c as usize) } as *const u8;
                if vp.is_null() {
                    &VALID_ONE as *const u8
                } else {
                    let o = (unsafe { *offs.get_unchecked(nk) } >> 1) as usize;
                    let p = unsafe { vp.add(o) };
                    unsafe { prefetch_t0(p) };
                    p
                }
            };
        }
        for k in len - PF..len {
            let ok = unsafe { *ring[k & (PF - 1)] };
            unsafe { *dst.add(k) = ok };
            has_null |= (ok == 0) as u8;
        }
        return has_null as usize;
    }
    if nulls == 0 {
        for k in 0..len {
            let c = (ids[k] >> 1) as usize;
            let vp = unsafe { *val_ptrs.add(c) } as *const u8;
            let ok = if vp.is_null() {
                1u8
            } else {
                let o = (offs[k] >> 1) as usize;
                unsafe { *vp.add(o) }
            };
            unsafe { *dst.add(k) = ok };
            has_null |= (ok == 0) as u8;
        }
    } else {
        for k in 0..len {
            let c = ids[k] >> 1;
            let ok = if c < 0 {
                0u8
            } else {
                let vp = unsafe { *val_ptrs.add(c as usize) } as *const u8;
                if vp.is_null() {
                    1u8
                } else {
                    let o = (offs[k] >> 1) as usize;
                    unsafe { *vp.add(o) }
                }
            };
            unsafe { *dst.add(k) = ok };
            has_null |= (ok == 0) as u8;
        }
    }
    has_null as usize
}

/// Multi-chunk list offset builder. Writes `dst_offs[0] = 0` and `dst_offs[1..=len]`, returning total.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_build_list_offsets_chunks(
    off_ptrs: *const usize,
    val_ptrs: *const usize,
    no_validity: usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst_offs: *mut i64,
    len: usize,
    nulls: usize,
) -> i64 {
    unsafe { *dst_offs = 0 };
    if len == 0 {
        return 0;
    }
    const PF: usize = 16;
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    let mut total = 0i64;
    if no_validity != 0 && nulls == 0 {
        if len >= PF {
            let mut ring = [std::ptr::null::<i64>(); PF];
            for j in 0..PF {
                let c = (unsafe { *ids.get_unchecked(j) } >> 1) as usize;
                let row = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let p = unsafe { (*off_ptrs.add(c) as *const i64).add(row) };
                unsafe { prefetch_t0(p) };
                ring[j] = p;
            }
            for k in 0..len - PF {
                let slot = k & (PF - 1);
                let p = ring[slot];
                total += unsafe { *p.add(1) - *p };
                unsafe { *dst_offs.add(k + 1) = total };

                let nk = k + PF;
                let c = (unsafe { *ids.get_unchecked(nk) } >> 1) as usize;
                let row = (unsafe { *offs.get_unchecked(nk) } >> 1) as usize;
                let np = unsafe { (*off_ptrs.add(c) as *const i64).add(row) };
                unsafe { prefetch_t0(np) };
                ring[slot] = np;
            }
            for k in len - PF..len {
                let p = ring[k & (PF - 1)];
                total += unsafe { *p.add(1) - *p };
                unsafe { *dst_offs.add(k + 1) = total };
            }
            return total;
        }
        for k in 0..len {
            let c = (ids[k] >> 1) as usize;
            let row = (offs[k] >> 1) as usize;
            let co = unsafe { *off_ptrs.add(c) } as *const i64;
            let lo = unsafe { *co.add(row) };
            let hi = unsafe { *co.add(row + 1) };
            total += hi - lo;
            unsafe { *dst_offs.add(k + 1) = total };
        }
    } else if len >= PF {
        static VALID_ONE: u8 = 1;
        let mut ring_off = [std::ptr::null::<i64>(); PF];
        let mut ring_val = [&VALID_ONE as *const u8; PF];
        for j in 0..PF {
            let c = unsafe { *ids.get_unchecked(j) } >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let row = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let p = unsafe { (*off_ptrs.add(cu) as *const i64).add(row) };
                unsafe { prefetch_t0(p) };
                ring_off[j] = p;
                if no_validity == 0 {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    if !vp.is_null() {
                        let vpp = unsafe { vp.add(row) };
                        unsafe { prefetch_t0(vpp) };
                        ring_val[j] = vpp;
                    }
                }
            }
        }
        for k in 0..len - PF {
            let slot = k & (PF - 1);
            let p = ring_off[slot];
            if !p.is_null() && unsafe { *ring_val[slot] } != 0 {
                total += unsafe { *p.add(1) - *p };
            }
            unsafe { *dst_offs.add(k + 1) = total };

            let nk = k + PF;
            let c = unsafe { *ids.get_unchecked(nk) } >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let row = (unsafe { *offs.get_unchecked(nk) } >> 1) as usize;
                let np = unsafe { (*off_ptrs.add(cu) as *const i64).add(row) };
                unsafe { prefetch_t0(np) };
                ring_off[slot] = np;
                if no_validity == 0 {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    if !vp.is_null() {
                        let vpp = unsafe { vp.add(row) };
                        unsafe { prefetch_t0(vpp) };
                        ring_val[slot] = vpp;
                    } else {
                        ring_val[slot] = &VALID_ONE as *const u8;
                    }
                }
            } else {
                ring_off[slot] = std::ptr::null();
            }
        }
        for k in len - PF..len {
            let slot = k & (PF - 1);
            let p = ring_off[slot];
            if !p.is_null() && unsafe { *ring_val[slot] } != 0 {
                total += unsafe { *p.add(1) - *p };
            }
            unsafe { *dst_offs.add(k + 1) = total };
        }
    } else {
        for k in 0..len {
            let c = ids[k] >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let row = (offs[k] >> 1) as usize;
                let is_valid = if no_validity != 0 {
                    true
                } else {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    vp.is_null() || unsafe { *vp.add(row) } != 0
                };
                if is_valid {
                    let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                    let lo = unsafe { *co.add(row) };
                    let hi = unsafe { *co.add(row + 1) };
                    total += hi - lo;
                }
            }
            unsafe { *dst_offs.add(k + 1) = total };
        }
    }
    total
}

/// Multi-chunk fused list-element gather (32-bit elements).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_chunks_u32(
    off_ptrs: *const usize,
    data_ptrs: *const usize,
    val_ptrs: *const usize,
    no_validity: usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut u32,
    len: usize,
    nulls: usize,
) {
    if len == 0 {
        return;
    }
    const PF_DATA: usize = 32;
    const PF_OFF: usize = 64;
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    let mut pos = 0usize;
    if no_validity != 0 && nulls == 0 {
        if len >= PF_OFF {
            let mut ring_src = [std::ptr::null::<u32>(); PF_DATA];
            let mut ring_m = [0usize; PF_DATA];
            for j in 0..PF_OFF {
                let c = (unsafe { *ids.get_unchecked(j) } >> 1) as usize;
                let row = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let co = unsafe { *off_ptrs.add(c) } as *const i64;
                unsafe { prefetch_t0(co.add(row)) };
            }
            for j in 0..PF_DATA {
                let c = (unsafe { *ids.get_unchecked(j) } >> 1) as usize;
                let row = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let co = unsafe { *off_ptrs.add(c) } as *const i64;
                let lo = unsafe { *co.add(row) } as usize;
                let hi = unsafe { *co.add(row + 1) } as usize;
                let m = hi - lo;
                let s = (unsafe { *data_ptrs.add(c) } as *const u32).wrapping_add(lo);
                if m > 0 {
                    unsafe { prefetch_t0(s) };
                }
                ring_src[j] = s;
                ring_m[j] = m;
            }
            for k in 0..len - PF_OFF {
                let c_pf = (unsafe { *ids.get_unchecked(k + PF_OFF) } >> 1) as usize;
                let row_pf = (unsafe { *offs.get_unchecked(k + PF_OFF) } >> 1) as usize;
                let co_pf = unsafe { *off_ptrs.add(c_pf) } as *const i64;
                unsafe { prefetch_t0(co_pf.add(row_pf)) };
                let slot = k & (PF_DATA - 1);
                let m = ring_m[slot];
                if m > 0 {
                    unsafe { copy_small_u32(ring_src[slot], dst.add(pos), m) };
                    pos += m;
                }
                let c = (unsafe { *ids.get_unchecked(k + PF_DATA) } >> 1) as usize;
                let row = (unsafe { *offs.get_unchecked(k + PF_DATA) } >> 1) as usize;
                let co = unsafe { *off_ptrs.add(c) } as *const i64;
                let lo = unsafe { *co.add(row) } as usize;
                let hi = unsafe { *co.add(row + 1) } as usize;
                let nm = hi - lo;
                let ns = (unsafe { *data_ptrs.add(c) } as *const u32).wrapping_add(lo);
                if nm > 0 {
                    unsafe { prefetch_t0(ns) };
                    if nm > 16 {
                        unsafe { prefetch_t0(ns.add(16)) };
                    }
                }
                ring_src[slot] = ns;
                ring_m[slot] = nm;
            }
            for k in len - PF_OFF..len - PF_DATA {
                let slot = k & (PF_DATA - 1);
                let m = ring_m[slot];
                if m > 0 {
                    unsafe { copy_small_u32(ring_src[slot], dst.add(pos), m) };
                    pos += m;
                }
                let c = (unsafe { *ids.get_unchecked(k + PF_DATA) } >> 1) as usize;
                let row = (unsafe { *offs.get_unchecked(k + PF_DATA) } >> 1) as usize;
                let co = unsafe { *off_ptrs.add(c) } as *const i64;
                let lo = unsafe { *co.add(row) } as usize;
                let hi = unsafe { *co.add(row + 1) } as usize;
                let nm = hi - lo;
                let ns = (unsafe { *data_ptrs.add(c) } as *const u32).wrapping_add(lo);
                if nm > 0 {
                    unsafe { prefetch_t0(ns) };
                    if nm > 16 {
                        unsafe { prefetch_t0(ns.add(16)) };
                    }
                }
                ring_src[slot] = ns;
                ring_m[slot] = nm;
            }
            for k in len - PF_DATA..len {
                let slot = k & (PF_DATA - 1);
                let m = ring_m[slot];
                if m > 0 {
                    unsafe { copy_small_u32(ring_src[slot], dst.add(pos), m) };
                    pos += m;
                }
            }
            return;
        }
        for k in 0..len {
            let c = (ids[k] >> 1) as usize;
            let row = (offs[k] >> 1) as usize;
            let co = unsafe { *off_ptrs.add(c) } as *const i64;
            let lo = unsafe { *co.add(row) } as usize;
            let hi = unsafe { *co.add(row + 1) } as usize;
            let m = hi - lo;
            if m > 0 {
                let src = (unsafe { *data_ptrs.add(c) } as *const u32).wrapping_add(lo);
                unsafe { copy_small_u32(src, dst.add(pos), m) };
                pos += m;
            }
        }
    } else if len >= PF_DATA {
        let mut ring_src = [std::ptr::null::<u32>(); PF_DATA];
        let mut ring_m = [0usize; PF_DATA];
        for j in 0..len.min(PF_OFF) {
            let pc = unsafe { *ids.get_unchecked(j) } >> 1;
            if nulls == 0 || pc >= 0 {
                let cu = pc as usize;
                let prow = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                unsafe { prefetch_t0(co.add(prow)) };
                if no_validity == 0 {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    if !vp.is_null() {
                        unsafe { prefetch_t0(vp.add(prow)) };
                    }
                }
            }
        }
        for j in 0..PF_DATA {
            let c = unsafe { *ids.get_unchecked(j) } >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let row = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let is_valid = if no_validity != 0 {
                    true
                } else {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    vp.is_null() || unsafe { *vp.add(row) } != 0
                };
                if is_valid {
                    let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                    let lo = unsafe { *co.add(row) } as usize;
                    let hi = unsafe { *co.add(row + 1) } as usize;
                    let m = hi - lo;
                    let s = (unsafe { *data_ptrs.add(cu) } as *const u32).wrapping_add(lo);
                    if m > 0 {
                        unsafe { prefetch_t0(s) };
                    }
                    ring_src[j] = s;
                    ring_m[j] = m;
                }
            }
        }
        for k in 0..len {
            if k + PF_OFF < len {
                let pc = unsafe { *ids.get_unchecked(k + PF_OFF) } >> 1;
                if nulls == 0 || pc >= 0 {
                    let cu = pc as usize;
                    let prow = (unsafe { *offs.get_unchecked(k + PF_OFF) } >> 1) as usize;
                    let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                    unsafe { prefetch_t0(co.add(prow)) };
                    if no_validity == 0 {
                        let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                        if !vp.is_null() {
                            unsafe { prefetch_t0(vp.add(prow)) };
                        }
                    }
                }
            }
            let slot = k & (PF_DATA - 1);
            let m = ring_m[slot];
            if m > 0 {
                unsafe { copy_small_u32(ring_src[slot], dst.add(pos), m) };
                pos += m;
            }
            if k + PF_DATA < len {
                let c = unsafe { *ids.get_unchecked(k + PF_DATA) } >> 1;
                let mut nm = 0usize;
                if nulls == 0 || c >= 0 {
                    let cu = c as usize;
                    let row = (unsafe { *offs.get_unchecked(k + PF_DATA) } >> 1) as usize;
                    let is_valid = if no_validity != 0 {
                        true
                    } else {
                        let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                        vp.is_null() || unsafe { *vp.add(row) } != 0
                    };
                    if is_valid {
                        let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                        let lo = unsafe { *co.add(row) } as usize;
                        let hi = unsafe { *co.add(row + 1) } as usize;
                        nm = hi - lo;
                        let ns = (unsafe { *data_ptrs.add(cu) } as *const u32).wrapping_add(lo);
                        if nm > 0 {
                            unsafe { prefetch_t0(ns) };
                        }
                        ring_src[slot] = ns;
                    }
                }
                ring_m[slot] = nm;
            }
        }
    } else {
        for k in 0..len {
            let c = ids[k] >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let row = (offs[k] >> 1) as usize;
                let is_valid = if no_validity != 0 {
                    true
                } else {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    vp.is_null() || unsafe { *vp.add(row) } != 0
                };
                if is_valid {
                    let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                    let lo = unsafe { *co.add(row) } as usize;
                    let hi = unsafe { *co.add(row + 1) } as usize;
                    let m = hi - lo;
                    if m > 0 {
                        let src = (unsafe { *data_ptrs.add(cu) } as *const u32).wrapping_add(lo);
                        unsafe { copy_small_u32(src, dst.add(pos), m) };
                        pos += m;
                    }
                }
            }
        }
    }
}

/// Multi-chunk fused list-element gather (64-bit elements: int64 or float64).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_chunks_u64(
    off_ptrs: *const usize,
    data_ptrs: *const usize,
    val_ptrs: *const usize,
    no_validity: usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut u64,
    len: usize,
    nulls: usize,
) {
    if len == 0 {
        return;
    }
    const PF_DATA: usize = 16;
    const PF_OFF: usize = 32;
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    let mut pos = 0usize;
    if no_validity != 0 && nulls == 0 {
        if len >= PF_DATA {
            let mut ring_src = [std::ptr::null::<u64>(); PF_DATA];
            let mut ring_m = [0usize; PF_DATA];
            for j in 0..len.min(PF_OFF) {
                let c = (unsafe { *ids.get_unchecked(j) } >> 1) as usize;
                let row = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let co = unsafe { *off_ptrs.add(c) } as *const i64;
                unsafe { prefetch_t0(co.add(row)) };
            }
            for j in 0..PF_DATA {
                let c = (unsafe { *ids.get_unchecked(j) } >> 1) as usize;
                let row = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let co = unsafe { *off_ptrs.add(c) } as *const i64;
                let lo = unsafe { *co.add(row) } as usize;
                let hi = unsafe { *co.add(row + 1) } as usize;
                let m = hi - lo;
                let s = (unsafe { *data_ptrs.add(c) } as *const u64).wrapping_add(lo);
                if m > 0 {
                    unsafe { prefetch_t0(s) };
                }
                ring_src[j] = s;
                ring_m[j] = m;
            }
            for k in 0..len {
                if k + PF_OFF < len {
                    let c = (unsafe { *ids.get_unchecked(k + PF_OFF) } >> 1) as usize;
                    let row = (unsafe { *offs.get_unchecked(k + PF_OFF) } >> 1) as usize;
                    let co = unsafe { *off_ptrs.add(c) } as *const i64;
                    unsafe { prefetch_t0(co.add(row)) };
                }
                let slot = k & (PF_DATA - 1);
                let m = ring_m[slot];
                if m > 0 {
                    unsafe { copy_small_u64(ring_src[slot], dst.add(pos), m) };
                    pos += m;
                }
                if k + PF_DATA < len {
                    let c = (unsafe { *ids.get_unchecked(k + PF_DATA) } >> 1) as usize;
                    let row = (unsafe { *offs.get_unchecked(k + PF_DATA) } >> 1) as usize;
                    let co = unsafe { *off_ptrs.add(c) } as *const i64;
                    let lo = unsafe { *co.add(row) } as usize;
                    let hi = unsafe { *co.add(row + 1) } as usize;
                    let nm = hi - lo;
                    let ns = (unsafe { *data_ptrs.add(c) } as *const u64).wrapping_add(lo);
                    if nm > 0 {
                        unsafe { prefetch_t0(ns) };
                    }
                    ring_src[slot] = ns;
                    ring_m[slot] = nm;
                }
            }
            return;
        }
        for k in 0..len {
            let c = (ids[k] >> 1) as usize;
            let row = (offs[k] >> 1) as usize;
            let co = unsafe { *off_ptrs.add(c) } as *const i64;
            let lo = unsafe { *co.add(row) } as usize;
            let hi = unsafe { *co.add(row + 1) } as usize;
            let m = hi - lo;
            if m > 0 {
                let src = (unsafe { *data_ptrs.add(c) } as *const u64).wrapping_add(lo);
                unsafe { copy_small_u64(src, dst.add(pos), m) };
                pos += m;
            }
        }
    } else if len >= PF_DATA {
        let mut ring_src = [std::ptr::null::<u64>(); PF_DATA];
        let mut ring_m = [0usize; PF_DATA];
        for j in 0..len.min(PF_OFF) {
            let pc = unsafe { *ids.get_unchecked(j) } >> 1;
            if nulls == 0 || pc >= 0 {
                let cu = pc as usize;
                let prow = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                unsafe { prefetch_t0(co.add(prow)) };
                if no_validity == 0 {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    if !vp.is_null() {
                        unsafe { prefetch_t0(vp.add(prow)) };
                    }
                }
            }
        }
        for j in 0..PF_DATA {
            let c = unsafe { *ids.get_unchecked(j) } >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let row = (unsafe { *offs.get_unchecked(j) } >> 1) as usize;
                let is_valid = if no_validity != 0 {
                    true
                } else {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    vp.is_null() || unsafe { *vp.add(row) } != 0
                };
                if is_valid {
                    let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                    let lo = unsafe { *co.add(row) } as usize;
                    let hi = unsafe { *co.add(row + 1) } as usize;
                    let m = hi - lo;
                    let s = (unsafe { *data_ptrs.add(cu) } as *const u64).wrapping_add(lo);
                    if m > 0 {
                        unsafe { prefetch_t0(s) };
                    }
                    ring_src[j] = s;
                    ring_m[j] = m;
                }
            }
        }
        for k in 0..len {
            if k + PF_OFF < len {
                let pc = unsafe { *ids.get_unchecked(k + PF_OFF) } >> 1;
                if nulls == 0 || pc >= 0 {
                    let cu = pc as usize;
                    let prow = (unsafe { *offs.get_unchecked(k + PF_OFF) } >> 1) as usize;
                    let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                    unsafe { prefetch_t0(co.add(prow)) };
                    if no_validity == 0 {
                        let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                        if !vp.is_null() {
                            unsafe { prefetch_t0(vp.add(prow)) };
                        }
                    }
                }
            }
            let slot = k & (PF_DATA - 1);
            let m = ring_m[slot];
            if m > 0 {
                unsafe { copy_small_u64(ring_src[slot], dst.add(pos), m) };
                pos += m;
            }
            if k + PF_DATA < len {
                let c = unsafe { *ids.get_unchecked(k + PF_DATA) } >> 1;
                let mut nm = 0usize;
                if nulls == 0 || c >= 0 {
                    let cu = c as usize;
                    let row = (unsafe { *offs.get_unchecked(k + PF_DATA) } >> 1) as usize;
                    let is_valid = if no_validity != 0 {
                        true
                    } else {
                        let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                        vp.is_null() || unsafe { *vp.add(row) } != 0
                    };
                    if is_valid {
                        let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                        let lo = unsafe { *co.add(row) } as usize;
                        let hi = unsafe { *co.add(row + 1) } as usize;
                        nm = hi - lo;
                        let ns = (unsafe { *data_ptrs.add(cu) } as *const u64).wrapping_add(lo);
                        if nm > 0 {
                            unsafe { prefetch_t0(ns) };
                        }
                        ring_src[slot] = ns;
                    }
                }
                ring_m[slot] = nm;
            }
        }
    } else {
        for k in 0..len {
            let c = ids[k] >> 1;
            if nulls == 0 || c >= 0 {
                let cu = c as usize;
                let row = (offs[k] >> 1) as usize;
                let is_valid = if no_validity != 0 {
                    true
                } else {
                    let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                    vp.is_null() || unsafe { *vp.add(row) } != 0
                };
                if is_valid {
                    let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                    let lo = unsafe { *co.add(row) } as usize;
                    let hi = unsafe { *co.add(row + 1) } as usize;
                    let m = hi - lo;
                    if m > 0 {
                        let src = (unsafe { *data_ptrs.add(cu) } as *const u64).wrapping_add(lo);
                        unsafe { copy_small_u64(src, dst.add(pos), m) };
                        pos += m;
                    }
                }
            }
        }
    }
}

/// Multi-chunk fused list-element gather (mixed int32/int64 widened to int64).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_chunks_int_mixed(
    off_ptrs: *const usize,
    data_ptrs: *const usize,
    is64: *const u8,
    val_ptrs: *const usize,
    no_validity: usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut i64,
    len: usize,
    nulls: usize,
) {
    if len == 0 {
        return;
    }
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    let mut pos = 0usize;
    for k in 0..len {
        let c = ids[k] >> 1;
        if nulls == 0 || c >= 0 {
            let cu = c as usize;
            let row = (offs[k] >> 1) as usize;
            let is_valid = if no_validity != 0 {
                true
            } else {
                let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                vp.is_null() || unsafe { *vp.add(row) } != 0
            };
            if is_valid {
                let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                let lo = unsafe { *co.add(row) } as usize;
                let hi = unsafe { *co.add(row + 1) } as usize;
                let m = hi - lo;
                if m > 0 {
                    let dp = unsafe { *data_ptrs.add(cu) };
                    if unsafe { *is64.add(cu) } != 0 {
                        let src = (dp as *const u64).wrapping_add(lo);
                        unsafe { copy_small_u64(src, dst.add(pos) as *mut u64, m) };
                    } else {
                        let src = (dp as *const i32).wrapping_add(lo);
                        for e in 0..m {
                            unsafe { *dst.add(pos + e) = *src.add(e) as i64 };
                        }
                    }
                    pos += m;
                }
            }
        }
    }
}

/// Multi-chunk fused list-element gather (bool bytes normalized to 0/1).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_gather_list_chunks_bool(
    off_ptrs: *const usize,
    data_ptrs: *const usize,
    val_ptrs: *const usize,
    no_validity: usize,
    tagged_ids: *const i64,
    tagged_offs: *const i64,
    dst: *mut u8,
    len: usize,
    nulls: usize,
) {
    if len == 0 {
        return;
    }
    let ids = unsafe { std::slice::from_raw_parts(tagged_ids, len) };
    let offs = unsafe { std::slice::from_raw_parts(tagged_offs, len) };
    let mut pos = 0usize;
    for k in 0..len {
        let c = ids[k] >> 1;
        if nulls == 0 || c >= 0 {
            let cu = c as usize;
            let row = (offs[k] >> 1) as usize;
            let is_valid = if no_validity != 0 {
                true
            } else {
                let vp = unsafe { *val_ptrs.add(cu) } as *const u8;
                vp.is_null() || unsafe { *vp.add(row) } != 0
            };
            if is_valid {
                let co = unsafe { *off_ptrs.add(cu) } as *const i64;
                let lo = unsafe { *co.add(row) } as usize;
                let hi = unsafe { *co.add(row + 1) } as usize;
                let m = hi - lo;
                if m > 0 {
                    let src = (unsafe { *data_ptrs.add(cu) } as *const u8).wrapping_add(lo);
                    for e in 0..m {
                        unsafe { *dst.add(pos + e) = (*src.add(e) != 0) as u8 };
                    }
                    pos += m;
                }
            }
        }
    }
}

#[inline(always)]
fn bit_width_u64(diff: u64) -> usize {
    if diff == 0 {
        0
    } else {
        (64 - diff.leading_zeros()) as usize
    }
}

const PAGE_MINIBLOCK: usize = 128;

/// Single-pass page planner for int64: computes frame miniblock `(base, width)` + word cost,
/// delta miniblock `(base, width)` + word cost, bounded run count, and overall `(min, max)`.
/// `out_stats` receives `[frame_cost, delta_cost, runs, overall_min, overall_max]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_page_plan_i64(
    src_ptr: *const i64,
    len: usize,
    runs_allowed: usize,
    frame_bases: *mut i64,
    frame_widths: *mut u8,
    delta_bases: *mut i64,
    delta_widths: *mut u8,
    out_stats: *mut i64,
) {
    if len == 0 {
        unsafe {
            *out_stats.add(0) = 1;
            *out_stats.add(1) = 0;
            *out_stats.add(2) = 0;
            *out_stats.add(3) = 0;
            *out_stats.add(4) = 0;
        }
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe {
            codec_simd::page_plan_i64_avx2(
                src_ptr,
                len,
                runs_allowed,
                frame_bases,
                frame_widths,
                delta_bases,
                delta_widths,
                out_stats,
            )
        };
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    let nb_frame = len.div_ceil(PAGE_MINIBLOCK);
    let n_deltas = len - 1;
    let nb_delta = if n_deltas > 0 {
        n_deltas.div_ceil(PAGE_MINIBLOCK)
    } else {
        0
    };
    let mut frame_cost = 1i64;
    let mut delta_cost = if n_deltas > 0 { 2i64 } else { 0i64 };
    let mut overall_min = src[0];
    let mut overall_max = src[0];
    let limit = len / 2;
    let mut runs = if runs_allowed != 0 && len > 1 {
        1usize
    } else {
        0usize
    };
    let mut prev_run = src[0];

    for b in 0..nb_frame {
        let p = b * PAGE_MINIBLOCK;
        let m = PAGE_MINIBLOCK.min(len - p);
        let blk = &src[p..p + m];
        let mut mn = blk[0];
        let mut mx = blk[0];
        for &v in &blk[1..] {
            mn = mn.min(v);
            mx = mx.max(v);
        }
        overall_min = overall_min.min(mn);
        overall_max = overall_max.max(mx);
        let w = bit_width_u64(mx.wrapping_sub(mn) as u64);
        unsafe {
            *frame_bases.add(b) = mn;
            *frame_widths.add(b) = w as u8;
        }
        frame_cost += 2 + ((m * w).div_ceil(64) as i64);

        if b < nb_delta {
            let md = PAGE_MINIBLOCK.min(n_deltas - p);
            let d0 = src[p + 1].wrapping_sub(src[p]);
            let mut dmn = d0;
            let mut dmx = d0;
            for i in 1..md {
                let d = src[p + i + 1].wrapping_sub(src[p + i]);
                dmn = dmn.min(d);
                dmx = dmx.max(d);
            }
            let dw = bit_width_u64(dmx.wrapping_sub(dmn) as u64);
            unsafe {
                *delta_bases.add(b) = dmn;
                *delta_widths.add(b) = dw as u8;
            }
            delta_cost += 2 + ((md * dw).div_ceil(64) as i64);
        }

        if runs_allowed != 0 && len > 1 && runs <= limit {
            let start = if b == 0 { 1 } else { 0 };
            for &v in &blk[start..] {
                runs += (v != prev_run) as usize;
                prev_run = v;
            }
            if runs > limit {
                runs = limit + 1;
            }
        }
    }

    unsafe {
        *out_stats.add(0) = frame_cost;
        *out_stats.add(1) = delta_cost;
        *out_stats.add(2) = runs as i64;
        *out_stats.add(3) = overall_min;
        *out_stats.add(4) = overall_max;
    }
}

/// Single-pass page planner for int32: computes frame miniblock `(base, width)` + word cost,
/// delta miniblock `(base, width)` + word cost, bounded run count, and overall `(min, max)`.
/// `out_stats` receives `[frame_cost, delta_cost, runs, overall_min, overall_max]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_page_plan_i32(
    src_ptr: *const i32,
    len: usize,
    runs_allowed: usize,
    frame_bases: *mut i64,
    frame_widths: *mut u8,
    delta_bases: *mut i64,
    delta_widths: *mut u8,
    out_stats: *mut i64,
) {
    if len == 0 {
        unsafe {
            *out_stats.add(0) = 1;
            *out_stats.add(1) = 0;
            *out_stats.add(2) = 0;
            *out_stats.add(3) = 0;
            *out_stats.add(4) = 0;
        }
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe {
            codec_simd::page_plan_i32_avx2(
                src_ptr,
                len,
                runs_allowed,
                frame_bases,
                frame_widths,
                delta_bases,
                delta_widths,
                out_stats,
            )
        };
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    let nb_frame = len.div_ceil(PAGE_MINIBLOCK);
    let n_deltas = len - 1;
    let nb_delta = if n_deltas > 0 {
        n_deltas.div_ceil(PAGE_MINIBLOCK)
    } else {
        0
    };
    let mut frame_cost = 1i64;
    let mut delta_cost = if n_deltas > 0 { 2i64 } else { 0i64 };
    let mut overall_min = src[0];
    let mut overall_max = src[0];
    let limit = len / 2;
    let mut runs = if runs_allowed != 0 && len > 1 {
        1usize
    } else {
        0usize
    };
    let mut prev_run = src[0];

    for b in 0..nb_frame {
        let p = b * PAGE_MINIBLOCK;
        let m = PAGE_MINIBLOCK.min(len - p);
        let blk = &src[p..p + m];
        let mut mn32 = blk[0];
        let mut mx32 = blk[0];
        for &v in &blk[1..] {
            mn32 = mn32.min(v);
            mx32 = mx32.max(v);
        }
        overall_min = overall_min.min(mn32);
        overall_max = overall_max.max(mx32);
        let mn = mn32 as i64;
        let mx = mx32 as i64;
        let w = bit_width_u64((mx - mn) as u64);
        unsafe {
            *frame_bases.add(b) = mn;
            *frame_widths.add(b) = w as u8;
        }
        frame_cost += 2 + ((m * w).div_ceil(64) as i64);

        if b < nb_delta {
            let md = PAGE_MINIBLOCK.min(n_deltas - p);
            let d0 = (src[p + 1] as i64) - (src[p] as i64);
            let mut dmn = d0;
            let mut dmx = d0;
            for i in 1..md {
                let d = (src[p + i + 1] as i64) - (src[p + i] as i64);
                dmn = dmn.min(d);
                dmx = dmx.max(d);
            }
            let dw = bit_width_u64(dmx.wrapping_sub(dmn) as u64);
            unsafe {
                *delta_bases.add(b) = dmn;
                *delta_widths.add(b) = dw as u8;
            }
            delta_cost += 2 + ((md * dw).div_ceil(64) as i64);
        }

        if runs_allowed != 0 && len > 1 && runs <= limit {
            let start = if b == 0 { 1 } else { 0 };
            for &v in &blk[start..] {
                runs += (v != prev_run) as usize;
                prev_run = v;
            }
            if runs > limit {
                runs = limit + 1;
            }
        }
    }

    unsafe {
        *out_stats.add(0) = frame_cost;
        *out_stats.add(1) = delta_cost;
        *out_stats.add(2) = runs as i64;
        *out_stats.add(3) = overall_min as i64;
        *out_stats.add(4) = overall_max as i64;
    }
}

/// Fused frame-of-reference encoder over a planned `(bases, widths)` table for int64.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_frame_plan_i64(
    src: *const i64,
    len: usize,
    bases: *const i64,
    widths: *const u8,
    dst: *mut u64,
) {
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::pack_frame_plan_i64_avx2(src, len, bases, widths, dst) };
        return;
    }
    let mut out = 0usize;
    unsafe { *dst.add(out) = 1 };
    out += 1;
    let nb = len.div_ceil(PAGE_MINIBLOCK);
    for b in 0..nb {
        let p = b * PAGE_MINIBLOCK;
        let m = PAGE_MINIBLOCK.min(len - p);
        let base = unsafe { *bases.add(b) };
        let width = unsafe { *widths.add(b) } as usize;
        unsafe {
            *dst.add(out) = base as u64;
            *dst.add(out + 1) = width as u64;
        }
        out += 2;
        if width > 0 {
            let nw = (m * width).div_ceil(64);
            unsafe { osmk_pack_i64(src.add(p), m, base, width, dst.add(out)) };
            out += nw;
        }
    }
}

/// Fused delta encoder over a planned `(bases, widths)` table for int64 (`len >= 1`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_delta_plan_i64(
    src: *const i64,
    len: usize,
    bases: *const i64,
    widths: *const u8,
    dst: *mut u64,
) {
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::pack_delta_plan_i64_avx2(src, len, bases, widths, dst) };
        return;
    }
    let mut out = 0usize;
    unsafe {
        *dst.add(out) = 2;
        *dst.add(out + 1) = (*src) as u64;
    }
    out += 2;
    let n = len - 1;
    let nb = n.div_ceil(PAGE_MINIBLOCK);
    for b in 0..nb {
        let k = b * PAGE_MINIBLOCK;
        let m = PAGE_MINIBLOCK.min(n - k);
        let base = unsafe { *bases.add(b) };
        let width = unsafe { *widths.add(b) } as usize;
        unsafe {
            *dst.add(out) = base as u64;
            *dst.add(out + 1) = width as u64;
        }
        out += 2;
        if width > 0 {
            let nw = (m * width).div_ceil(64);
            unsafe { osmk_pack_deltas_i64(src.add(k), m + 1, base, width, dst.add(out)) };
            out += nw;
        }
    }
}

/// Fused frame-of-reference encoder over a planned `(bases, widths)` table for int32.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_frame_plan_i32(
    src: *const i32,
    len: usize,
    bases: *const i64,
    widths: *const u8,
    dst: *mut u64,
) {
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::pack_frame_plan_i32_avx2(src, len, bases, widths, dst) };
        return;
    }
    let mut out = 0usize;
    unsafe { *dst.add(out) = 1 };
    out += 1;
    let nb = len.div_ceil(PAGE_MINIBLOCK);
    for b in 0..nb {
        let p = b * PAGE_MINIBLOCK;
        let m = PAGE_MINIBLOCK.min(len - p);
        let base = unsafe { *bases.add(b) };
        let width = unsafe { *widths.add(b) } as usize;
        unsafe {
            *dst.add(out) = base as u64;
            *dst.add(out + 1) = width as u64;
        }
        out += 2;
        if width > 0 {
            let nw = (m * width).div_ceil(64);
            unsafe { osmk_pack_i32(src.add(p), m, base, width, dst.add(out)) };
            out += nw;
        }
    }
}

/// Fused delta encoder over a planned `(bases, widths)` table for int32 (`len >= 1`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_pack_delta_plan_i32(
    src: *const i32,
    len: usize,
    bases: *const i64,
    widths: *const u8,
    dst: *mut u64,
) {
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        unsafe { codec_simd::pack_delta_plan_i32_avx2(src, len, bases, widths, dst) };
        return;
    }
    let mut out = 0usize;
    unsafe {
        *dst.add(out) = 2;
        *dst.add(out + 1) = (*src as i64) as u64;
    }
    out += 2;
    let n = len - 1;
    let nb = n.div_ceil(PAGE_MINIBLOCK);
    for b in 0..nb {
        let k = b * PAGE_MINIBLOCK;
        let m = PAGE_MINIBLOCK.min(n - k);
        let base = unsafe { *bases.add(b) };
        let width = unsafe { *widths.add(b) } as usize;
        unsafe {
            *dst.add(out) = base as u64;
            *dst.add(out + 1) = width as u64;
        }
        out += 2;
        if width > 0 {
            let nw = (m * width).div_ceil(64);
            unsafe { osmk_pack_deltas_i32(src.add(k), m + 1, base, width, dst.add(out)) };
            out += nw;
        }
    }
}

/// Decodes all miniblocks of `count` bit-packed values into `out[0..count]` as int64.
/// Returns the new cursor offset `pos` (>= 0), or -1 if truncated or invalid width.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_decode_blocks_i64(
    words: *const u64,
    mut pos: usize,
    stop: usize,
    out: *mut i64,
    count: usize,
) -> i64 {
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        return unsafe { codec_simd::decode_blocks_i64_avx2(words, pos, stop, out, count) };
    }
    let mut p = 0usize;
    while p < count {
        if stop - pos < 2 {
            return -1;
        }
        let m = PAGE_MINIBLOCK.min(count - p);
        let base = unsafe { *words.add(pos) } as i64;
        let w = unsafe { *words.add(pos + 1) };
        if w > 64 {
            return -1;
        }
        let width = w as usize;
        pos += 2;
        let nw = (m * width).div_ceil(64);
        if stop - pos < nw {
            return -1;
        }
        let wp = if width == 0 {
            std::ptr::null()
        } else {
            unsafe { words.add(pos) }
        };
        unsafe { osmk_unpack_i64(wp, width, base, out.add(p), m) };
        pos += nw;
        p += m;
    }
    pos as i64
}

/// Decodes all miniblocks of `count` bit-packed values into `out[0..count]` as int32.
/// Returns the new cursor offset `pos` (>= 0), or -1 if truncated or invalid width.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_decode_blocks_i32(
    words: *const u64,
    mut pos: usize,
    stop: usize,
    out: *mut i32,
    count: usize,
) -> i64 {
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        return unsafe { codec_simd::decode_blocks_i32_avx2(words, pos, stop, out, count) };
    }
    let mut p = 0usize;
    while p < count {
        if stop - pos < 2 {
            return -1;
        }
        let m = PAGE_MINIBLOCK.min(count - p);
        let base = unsafe { *words.add(pos) } as i64;
        let w = unsafe { *words.add(pos + 1) };
        if w > 64 {
            return -1;
        }
        let width = w as usize;
        pos += 2;
        let nw = (m * width).div_ceil(64);
        if stop - pos < nw {
            return -1;
        }
        let wp = if width == 0 {
            std::ptr::null()
        } else {
            unsafe { words.add(pos) }
        };
        unsafe { osmk_unpack_i32(wp, width, base, out.add(p), m) };
        pos += nw;
        p += m;
    }
    pos as i64
}

/// Decodes and prefix-sums all delta miniblocks (`count` deltas) into `out[0..count]` as int32,
/// checking that every accumulated value fits in signed int32.
/// Returns new cursor offset `pos` (>= 0), -1 if malformed/truncated, or -2 on int32 overflow.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_decode_delta_blocks_i32_checked(
    words: *const u64,
    mut pos: usize,
    stop: usize,
    mut acc: i64,
    out: *mut i32,
    count: usize,
) -> i64 {
    #[cfg(target_arch = "x86_64")]
    if is_x86_feature_detected!("avx2") {
        return unsafe {
            codec_simd::decode_delta_blocks_i32_checked_avx2(words, pos, stop, acc, out, count)
        };
    }
    let mut p = 0usize;
    while p < count {
        if stop - pos < 2 {
            return -1;
        }
        let m = PAGE_MINIBLOCK.min(count - p);
        let base = unsafe { *words.add(pos) } as i64;
        let w = unsafe { *words.add(pos + 1) };
        if w > 64 {
            return -1;
        }
        let width = w as usize;
        pos += 2;
        let nw = (m * width).div_ceil(64);
        if stop - pos < nw {
            return -1;
        }
        let wp = if width == 0 {
            std::ptr::null()
        } else {
            unsafe { words.add(pos) }
        };
        if unsafe { osmk_unpack_delta_i32_checked(wp, width, base, acc, out.add(p), m) } == 0 {
            return -2;
        }
        acc = unsafe { *out.add(p + m - 1) } as i64;
        pos += nw;
        p += m;
    }
    pos as i64
}

/// Probes an off-heap dictionary hash table for `s[0..s_len]`.
/// Returns `code >= 0` if present, or `-(empty_slot + 1)` if absent.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_dict_probe_string(
    base_data: *const u8,
    base_ends: *const i64,
    base_n: usize,
    tail_data: *const u8,
    tail_ends: *const i64,
    slots: *const i32,
    slots_len: usize,
    s_ptr: *const u8,
    s_len: usize,
) -> i64 {
    let s = if s_len == 0 {
        &[][..]
    } else {
        unsafe { std::slice::from_raw_parts(s_ptr, s_len) }
    };
    let mut h: u64 = 0x4bf2_9ce4_8422_2325;
    for &b in s {
        h = (h ^ (b as u64)).wrapping_mul(0x0000_0100_0000_01b3);
    }
    let mask = slots_len - 1;
    let mut i = ((h & 0x3fff_ffff_ffff_ffff) as usize) & mask;
    loop {
        let c = unsafe { *slots.add(i) };
        if c < 0 {
            return -(i as i64) - 1;
        }
        let cu = c as usize;
        let (ptr, len) = if cu < base_n {
            let o = if cu == 0 {
                0
            } else {
                unsafe { *base_ends.add(cu - 1) as usize }
            };
            let e = unsafe { *base_ends.add(cu) as usize };
            (base_data.wrapping_add(o), e - o)
        } else {
            let j = cu - base_n;
            let o = if j == 0 {
                0
            } else {
                unsafe { *tail_ends.add(j - 1) as usize }
            };
            let e = unsafe { *tail_ends.add(j) as usize };
            (tail_data.wrapping_add(o), e - o)
        };
        if len == s_len && (len == 0 || unsafe { std::slice::from_raw_parts(ptr, len) } == s) {
            return cu as i64;
        }
        i = (i + 1) & mask;
    }
}

/// Batch-probes an off-heap dictionary hash table for `n` strings identified by
/// `src_ids[0..n]` in a packed source dictionary `(src_data, src_ends)`, with
/// software prefetching 12 slots ahead to hide DRAM latency on large global dicts.
/// Writes `out_codes[k] = code >= 0` on hit, or `-1` on miss.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_dict_probe_batch(
    base_data: *const u8,
    base_ends: *const i64,
    base_n: usize,
    tail_data: *const u8,
    tail_ends: *const i64,
    slots: *const i32,
    slots_len: usize,
    src_data: *const u8,
    src_ends: *const i64,
    src_ids: *const i32,
    n: usize,
    out_codes: *mut i32,
) {
    if n == 0 {
        return;
    }
    const PREFETCH: usize = 12;
    let mask = slots_len - 1;

    #[inline(always)]
    unsafe fn src_slice<'a>(src_data: *const u8, src_ends: *const i64, sc: usize) -> &'a [u8] {
        let o = if sc == 0 {
            0
        } else {
            unsafe { *src_ends.add(sc - 1) as usize }
        };
        let e = unsafe { *src_ends.add(sc) as usize };
        let len = e - o;
        if len == 0 {
            &[]
        } else {
            unsafe { std::slice::from_raw_parts(src_data.add(o), len) }
        }
    }

    #[inline(always)]
    fn fnv_slot(s: &[u8], mask: usize) -> usize {
        let mut h: u64 = 0x4bf2_9ce4_8422_2325;
        for &b in s {
            h = (h ^ (b as u64)).wrapping_mul(0x0000_0100_0000_01b3);
        }
        ((h & 0x3fff_ffff_ffff_ffff) as usize) & mask
    }

    #[inline(always)]
    unsafe fn prefetch_slot(slots: *const i32, idx: usize) {
        #[cfg(target_arch = "x86_64")]
        unsafe {
            std::arch::x86_64::_mm_prefetch(
                slots.add(idx) as *const i8,
                std::arch::x86_64::_MM_HINT_T0,
            );
        }
        #[cfg(not(target_arch = "x86_64"))]
        {
            let _ = (slots, idx);
        }
    }

    // Ring buffer of precomputed initial hash slots so we prefetch 12 probes ahead.
    let mut ring = [0usize; 16];
    let warm = n.min(PREFETCH);
    for k in 0..warm {
        let sc = unsafe { *src_ids.add(k) } as usize;
        let s = unsafe { src_slice(src_data, src_ends, sc) };
        let slot = fnv_slot(s, mask);
        ring[k & 15] = slot;
        unsafe { prefetch_slot(slots, slot) };
    }

    for k in 0..n {
        let ahead = k + PREFETCH;
        if ahead < n {
            let sc_a = unsafe { *src_ids.add(ahead) } as usize;
            let s_a = unsafe { src_slice(src_data, src_ends, sc_a) };
            let slot_a = fnv_slot(s_a, mask);
            ring[ahead & 15] = slot_a;
            unsafe { prefetch_slot(slots, slot_a) };
        }
        let sc = unsafe { *src_ids.add(k) } as usize;
        let s = unsafe { src_slice(src_data, src_ends, sc) };
        let s_len = s.len();
        let mut i = ring[k & 15];
        let found = loop {
            let c = unsafe { *slots.add(i) };
            if c < 0 {
                break if i < 0x8000_0000 {
                    (-(i as i64) - 1) as i32
                } else {
                    -1
                };
            }
            let cu = c as usize;
            let (ptr, len) = if cu < base_n {
                let o = if cu == 0 {
                    0
                } else {
                    unsafe { *base_ends.add(cu - 1) as usize }
                };
                let e = unsafe { *base_ends.add(cu) as usize };
                (base_data.wrapping_add(o), e - o)
            } else {
                let j = cu - base_n;
                let o = if j == 0 {
                    0
                } else {
                    unsafe { *tail_ends.add(j - 1) as usize }
                };
                let e = unsafe { *tail_ends.add(j) as usize };
                (tail_data.wrapping_add(o), e - o)
            };
            if len == s_len && (len == 0 || unsafe { std::slice::from_raw_parts(ptr, len) } == s) {
                break c;
            }
            i = (i + 1) & mask;
        };
        unsafe { *out_codes.add(k) = found };
    }
}

/// Scans `src_codes[0..len]` (skipping rows where `valid` is non-null and 0), marking
/// each first-seen unmapped code (`remap[sc] == -1`) as `-2` and appending `sc` to
/// `out_uniq`. Returns the number of unique misses collected.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_dict_collect_misses(
    src_codes: *const i32,
    valid: *const u8,
    len: usize,
    remap: *mut i32,
    remap_len: usize,
    out_uniq: *mut i32,
) -> usize {
    let mut nu = 0usize;
    if valid.is_null() {
        for k in 0..len {
            let sc = unsafe { *src_codes.add(k) } as usize;
            if sc < remap_len {
                let r = unsafe { *remap.add(sc) };
                if r == -1 {
                    unsafe {
                        *remap.add(sc) = -2;
                        *out_uniq.add(nu) = sc as i32;
                    }
                    nu += 1;
                }
            }
        }
    } else {
        for k in 0..len {
            if unsafe { *valid.add(k) } != 0 {
                let sc = unsafe { *src_codes.add(k) } as usize;
                if sc < remap_len {
                    let r = unsafe { *remap.add(sc) };
                    if r == -1 {
                        unsafe {
                            *remap.add(sc) = -2;
                            *out_uniq.add(nu) = sc as i32;
                        }
                        nu += 1;
                    }
                }
            }
        }
    }
    nu
}

/// Remaps `src_codes[0..len]` through `remap[0..remap_len]` into `dst_codes[0..len]`,
/// writing `0` for null rows when `valid` is non-null. Stops at the first unmapped or
/// out-of-range code and returns the number of elements remapped (`len` if all mapped).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_dict_remap_codes(
    src_codes: *const i32,
    valid: *const u8,
    dst_codes: *mut i32,
    len: usize,
    remap: *const i32,
    remap_len: usize,
) -> usize {
    if valid.is_null() {
        for k in 0..len {
            let sc = unsafe { *src_codes.add(k) } as usize;
            if sc < remap_len {
                let dc = unsafe { *remap.add(sc) };
                if dc >= 0 {
                    unsafe { *dst_codes.add(k) = dc };
                    continue;
                }
            }
            return k;
        }
    } else {
        for k in 0..len {
            if unsafe { *valid.add(k) } == 0 {
                unsafe { *dst_codes.add(k) = 0 };
            } else {
                let sc = unsafe { *src_codes.add(k) } as usize;
                if sc < remap_len {
                    let dc = unsafe { *remap.add(sc) };
                    if dc >= 0 {
                        unsafe { *dst_codes.add(k) = dc };
                        continue;
                    }
                }
                return k;
            }
        }
    }
    len
}

/// Expands CSR `offsets[0..=n]` and `ids[0..n]` into flat `owner[0..total]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_expand_owners(
    ids: *const i64,
    offsets: *const i32,
    n: usize,
    owner: *mut i64,
) {
    if n == 0 {
        return;
    }
    for i in 0..n {
        let id = unsafe { *ids.add(i) };
        let lo = unsafe { *offsets.add(i) } as usize;
        let hi = unsafe { *offsets.add(i + 1) } as usize;
        for k in lo..hi {
            unsafe { *owner.add(k) = id };
        }
    }
}

/// Expands CSR `offsets[0..=n]` and `ids[0..n]` into flat `owner[0..total]` and `seq[0..total]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_expand_owners_seq(
    ids: *const i64,
    offsets: *const i32,
    n: usize,
    owner: *mut i64,
    seq: *mut i32,
) {
    if n == 0 {
        return;
    }
    for i in 0..n {
        let id = unsafe { *ids.add(i) };
        let lo = unsafe { *offsets.add(i) } as usize;
        let hi = unsafe { *offsets.add(i + 1) } as usize;
        for k in lo..hi {
            unsafe {
                *owner.add(k) = id;
                *seq.add(k) = (k - lo) as i32;
            }
        }
    }
}

/// Branchless Kleene 3-valued boolean logic (`is_and != 0` -> AND, `0` -> OR).
/// When `vx` and `vy` are both null, `valid_out` is untouched and 0 is returned.
/// Otherwise writes `valid_out[0..len]` and returns 1 if any output row is null, else 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_bool_logic(
    is_and: usize,
    px: *const u8,
    vx: *const u8,
    py: *const u8,
    vy: *const u8,
    out: *mut u8,
    valid_out: *mut u8,
    len: usize,
) -> usize {
    if len == 0 {
        return 0;
    }
    let px = unsafe { std::slice::from_raw_parts(px, len) };
    let py = unsafe { std::slice::from_raw_parts(py, len) };
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    if vx.is_null() && vy.is_null() {
        if is_and != 0 {
            for i in 0..len {
                out[i] = ((px[i] != 0) & (py[i] != 0)) as u8;
            }
        } else {
            for i in 0..len {
                out[i] = ((px[i] != 0) | (py[i] != 0)) as u8;
            }
        }
        return 0;
    }
    let vout = unsafe { std::slice::from_raw_parts_mut(valid_out, len) };
    let mut any_null = 0u8;
    match (!vx.is_null(), !vy.is_null()) {
        (true, true) => {
            let vx = unsafe { std::slice::from_raw_parts(vx, len) };
            let vy = unsafe { std::slice::from_raw_parts(vy, len) };
            if is_and != 0 {
                for i in 0..len {
                    let okx = vx[i] != 0;
                    let oky = vy[i] != 0;
                    let tx = okx & (px[i] != 0);
                    let ty = oky & (py[i] != 0);
                    let fx = okx & (px[i] == 0);
                    let fy = oky & (py[i] == 0);
                    let both_t = tx & ty;
                    let v = (fx | fy | both_t) as u8;
                    out[i] = both_t as u8;
                    vout[i] = v;
                    any_null |= v ^ 1;
                }
            } else {
                for i in 0..len {
                    let okx = vx[i] != 0;
                    let oky = vy[i] != 0;
                    let tx = okx & (px[i] != 0);
                    let ty = oky & (py[i] != 0);
                    let fx = okx & (px[i] == 0);
                    let fy = oky & (py[i] == 0);
                    let any_t = tx | ty;
                    let v = (any_t | (fx & fy)) as u8;
                    out[i] = any_t as u8;
                    vout[i] = v;
                    any_null |= v ^ 1;
                }
            }
        }
        (true, false) => {
            let vx = unsafe { std::slice::from_raw_parts(vx, len) };
            if is_and != 0 {
                for i in 0..len {
                    let okx = vx[i] != 0;
                    let tx = okx & (px[i] != 0);
                    let fx = okx & (px[i] == 0);
                    let ty = py[i] != 0;
                    let fy = !ty;
                    let both_t = tx & ty;
                    let v = (fx | fy | both_t) as u8;
                    out[i] = both_t as u8;
                    vout[i] = v;
                    any_null |= v ^ 1;
                }
            } else {
                for i in 0..len {
                    let okx = vx[i] != 0;
                    let tx = okx & (px[i] != 0);
                    let fx = okx & (px[i] == 0);
                    let ty = py[i] != 0;
                    let fy = !ty;
                    let any_t = tx | ty;
                    let v = (any_t | (fx & fy)) as u8;
                    out[i] = any_t as u8;
                    vout[i] = v;
                    any_null |= v ^ 1;
                }
            }
        }
        (false, true) => {
            let vy = unsafe { std::slice::from_raw_parts(vy, len) };
            if is_and != 0 {
                for i in 0..len {
                    let tx = px[i] != 0;
                    let fx = !tx;
                    let oky = vy[i] != 0;
                    let ty = oky & (py[i] != 0);
                    let fy = oky & (py[i] == 0);
                    let both_t = tx & ty;
                    let v = (fx | fy | both_t) as u8;
                    out[i] = both_t as u8;
                    vout[i] = v;
                    any_null |= v ^ 1;
                }
            } else {
                for i in 0..len {
                    let tx = px[i] != 0;
                    let fx = !tx;
                    let oky = vy[i] != 0;
                    let ty = oky & (py[i] != 0);
                    let fy = oky & (py[i] == 0);
                    let any_t = tx | ty;
                    let v = (any_t | (fx & fy)) as u8;
                    out[i] = any_t as u8;
                    vout[i] = v;
                    any_null |= v ^ 1;
                }
            }
        }
        (false, false) => unreachable!(),
    }
    any_null as usize
}

/// Vectorized int32 equality/inequality against a constant: `out[i] = ((x[i] == k) == eq) as u8`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_eq_i32_const(
    src: *const i32,
    len: usize,
    k: i32,
    equal: usize,
    out: *mut u8,
) {
    if len == 0 {
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    if equal != 0 {
        for i in 0..len {
            out[i] = (src[i] == k) as u8;
        }
    } else {
        for i in 0..len {
            out[i] = (src[i] != k) as u8;
        }
    }
}

/// Builds a filtered int32 selection buffer from `cond` (and optional `valid` / `sel`).
/// Returns the number of kept rows.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_filter_indices(
    cond: *const u8,
    valid: *const u8,
    sel: *const i32,
    len: usize,
    out_sel: *mut i32,
) -> usize {
    if len == 0 {
        return 0;
    }
    let mut k = 0usize;
    if sel.is_null() {
        let cond = unsafe { std::slice::from_raw_parts(cond, len) };
        if valid.is_null() {
            for (i, &c) in cond.iter().enumerate() {
                if c != 0 {
                    unsafe { *out_sel.add(k) = i as i32 };
                    k += 1;
                }
            }
        } else {
            let valid = unsafe { std::slice::from_raw_parts(valid, len) };
            for i in 0..len {
                if (cond[i] != 0) & (valid[i] != 0) {
                    unsafe { *out_sel.add(k) = i as i32 };
                    k += 1;
                }
            }
        }
    } else {
        let sel = unsafe { std::slice::from_raw_parts(sel, len) };
        if valid.is_null() {
            for &row in sel {
                if unsafe { *cond.add(row as usize) } != 0 {
                    unsafe { *out_sel.add(k) = row };
                    k += 1;
                }
            }
        } else {
            for &row in sel {
                let ru = row as usize;
                if (unsafe { *cond.add(ru) } != 0) & (unsafe { *valid.add(ru) } != 0) {
                    unsafe { *out_sel.add(k) = row };
                    k += 1;
                }
            }
        }
    }
    k
}

#[inline(always)]
fn partition_of_branchless(lower: &[i64], k: i64) -> usize {
    let mut lo = 0usize;
    let mut hi = lower.len() - 1;
    while lo < hi {
        let mid = (lo + hi + 1) >> 1;
        let le = unsafe { *lower.get_unchecked(mid) } <= k;
        lo = if le { mid } else { lo };
        hi = if le { hi } else { mid - 1 };
    }
    lo
}

/// Assigns each int64 key to its sorted range partition (`lower[0..parts]`), writing `part_ids[i]`
/// and incrementing `counts[p]` (caller zeroes `counts[0..parts]`). Nulls go to partition 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_partition_keys_i64(
    keys: *const i64,
    valid: *const u8,
    len: usize,
    lower: *const i64,
    parts: usize,
    part_ids: *mut i32,
    counts: *mut i32,
) {
    if len == 0 || parts == 0 {
        return;
    }
    let keys = unsafe { std::slice::from_raw_parts(keys, len) };
    let lower = unsafe { std::slice::from_raw_parts(lower, parts) };
    let part_ids = unsafe { std::slice::from_raw_parts_mut(part_ids, len) };
    let counts = unsafe { std::slice::from_raw_parts_mut(counts, parts) };
    if valid.is_null() {
        for i in 0..len {
            let p = partition_of_branchless(lower, keys[i]);
            part_ids[i] = p as i32;
            counts[p] += 1;
        }
    } else {
        let valid = unsafe { std::slice::from_raw_parts(valid, len) };
        for i in 0..len {
            let p = if valid[i] == 0 {
                0
            } else {
                partition_of_branchless(lower, keys[i])
            };
            part_ids[i] = p as i32;
            counts[p] += 1;
        }
    }
}

/// Same as `osmk_partition_keys_i64` for int32 keys.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_partition_keys_i32(
    keys: *const i32,
    valid: *const u8,
    len: usize,
    lower: *const i64,
    parts: usize,
    part_ids: *mut i32,
    counts: *mut i32,
) {
    if len == 0 || parts == 0 {
        return;
    }
    let keys = unsafe { std::slice::from_raw_parts(keys, len) };
    let lower = unsafe { std::slice::from_raw_parts(lower, parts) };
    let part_ids = unsafe { std::slice::from_raw_parts_mut(part_ids, len) };
    let counts = unsafe { std::slice::from_raw_parts_mut(counts, parts) };
    if valid.is_null() {
        for i in 0..len {
            let p = partition_of_branchless(lower, keys[i] as i64);
            part_ids[i] = p as i32;
            counts[p] += 1;
        }
    } else {
        let valid = unsafe { std::slice::from_raw_parts(valid, len) };
        for i in 0..len {
            let p = if valid[i] == 0 {
                0
            } else {
                partition_of_branchless(lower, keys[i] as i64)
            };
            part_ids[i] = p as i32;
            counts[p] += 1;
        }
    }
}

/// Branchless window `index` over `starts[0..len]` (0/1 bytes), returning final counter.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_index(
    starts: *const u8,
    len: usize,
    init_counter: i64,
    out: *mut i64,
) -> i64 {
    if len == 0 {
        return init_counter;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    let mut c = init_counter;
    for i in 0..len {
        let mask = (starts[i] as i64) - 1; // 0 if start==1, -1 if start==0
        c = (c + 1) & mask;
        out[i] = c;
    }
    c
}

/// Branchless window `running_count` over `starts[0..len]`, `cond[0..len]`, optional `valid`,
/// returning final counter.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_running_count(
    starts: *const u8,
    cond: *const u8,
    valid: *const u8,
    len: usize,
    init_acc: i64,
    exclusive: usize,
    out: *mut i64,
) -> i64 {
    if len == 0 {
        return init_acc;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let cond = unsafe { std::slice::from_raw_parts(cond, len) };
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    let mut acc = init_acc;
    if valid.is_null() {
        if exclusive != 0 {
            for i in 0..len {
                let mask = (starts[i] as i64) - 1;
                let before = acc & mask;
                out[i] = before;
                acc = before + (cond[i] != 0) as i64;
            }
        } else {
            for i in 0..len {
                let mask = (starts[i] as i64) - 1;
                acc = (acc & mask) + (cond[i] != 0) as i64;
                out[i] = acc;
            }
        }
    } else {
        let valid = unsafe { std::slice::from_raw_parts(valid, len) };
        if exclusive != 0 {
            for i in 0..len {
                let mask = (starts[i] as i64) - 1;
                let before = acc & mask;
                out[i] = before;
                acc = before + ((valid[i] != 0) & (cond[i] != 0)) as i64;
            }
        } else {
            for i in 0..len {
                let mask = (starts[i] as i64) - 1;
                acc = (acc & mask) + ((valid[i] != 0) & (cond[i] != 0)) as i64;
                out[i] = acc;
            }
        }
    }
    acc
}

/// Branchless window `has_peers`: `out[i] = !(starts[i] != 0 && ends[i] != 0)`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_has_peers(
    starts: *const u8,
    len: usize,
    last_ends: usize,
    out: *mut u8,
) {
    if len == 0 {
        return;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    for i in 0..(len - 1) {
        out[i] = !((starts[i] != 0) & (starts[i + 1] != 0)) as u8;
    }
    out[len - 1] = !((starts[len - 1] != 0) & (last_ends != 0)) as u8;
}

/// Branchless window `lag` validity over `starts[1..len]` and optional `a_val`.
/// Caller handles `out[0]`. Returns 1 if any written byte in `1..len` is 0, else 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_lag_validity(
    starts: *const u8,
    a_val: *const u8,
    len: usize,
    out: *mut u8,
) -> usize {
    if len <= 1 {
        return 0;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    let mut has_null = 0u8;
    if a_val.is_null() {
        for i in 1..len {
            let ok = starts[i] ^ 1;
            out[i] = ok;
            has_null |= ok ^ 1;
        }
    } else {
        let av = unsafe { std::slice::from_raw_parts(a_val, len) };
        for i in 1..len {
            let ok = if starts[i] != 0 { 0u8 } else { av[i - 1] };
            out[i] = ok;
            has_null |= (ok == 0) as u8;
        }
    }
    has_null as usize
}

/// Branchless window `lead` validity over `starts[1..len]` and optional `a_val`.
/// Caller handles `out[len - 1]`. Returns 1 if any written byte in `0..len - 1` is 0, else 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_lead_validity(
    starts: *const u8,
    a_val: *const u8,
    len: usize,
    out: *mut u8,
) -> usize {
    if len <= 1 {
        return 0;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    let mut has_null = 0u8;
    if a_val.is_null() {
        for i in 0..(len - 1) {
            let ok = starts[i + 1] ^ 1;
            out[i] = ok;
            has_null |= ok ^ 1;
        }
    } else {
        let av = unsafe { std::slice::from_raw_parts(a_val, len) };
        for i in 0..(len - 1) {
            let ok = if starts[i + 1] != 0 { 0u8 } else { av[i + 1] };
            out[i] = ok;
            has_null |= (ok == 0) as u8;
        }
    }
    has_null as usize
}

/// Branchless window `lag` for 64-bit values (`i64`/`f64`) on `1..len` (caller sets `dst[0]`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_lag_u64(
    starts: *const u8,
    src: *const u64,
    len: usize,
    dst: *mut u64,
) {
    if len <= 1 {
        return;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, len) };
    for i in 1..len {
        let mask = ((starts[i] as i64) - 1) as u64;
        dst[i] = src[i - 1] & mask;
    }
}

/// Branchless window `lag` for 32-bit values on `1..len` (caller sets `dst[0]`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_lag_u32(
    starts: *const u8,
    src: *const u32,
    len: usize,
    dst: *mut u32,
) {
    if len <= 1 {
        return;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, len) };
    for i in 1..len {
        let mask = ((starts[i] as i32) - 1) as u32;
        dst[i] = src[i - 1] & mask;
    }
}

/// Branchless window `lead` for 64-bit values (`i64`/`f64`) on `0..len-1` (caller sets `dst[len-1]`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_lead_u64(
    starts: *const u8,
    src: *const u64,
    len: usize,
    dst: *mut u64,
) {
    if len <= 1 {
        return;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, len) };
    for i in 0..(len - 1) {
        let mask = ((starts[i + 1] as i64) - 1) as u64;
        dst[i] = src[i + 1] & mask;
    }
}

/// Branchless window `lead` for 32-bit values on `0..len-1` (caller sets `dst[len-1]`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_window_lead_u32(
    starts: *const u8,
    src: *const u32,
    len: usize,
    dst: *mut u32,
) {
    if len <= 1 {
        return;
    }
    let starts = unsafe { std::slice::from_raw_parts(starts, len) };
    let src = unsafe { std::slice::from_raw_parts(src, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, len) };
    for i in 0..(len - 1) {
        let mask = ((starts[i + 1] as i32) - 1) as u32;
        dst[i] = src[i + 1] & mask;
    }
}

// =============================================================================
// Item 4: Load fast paths (Order_check (i64|i32, dict), bounds check, remap)
// =============================================================================

#[inline(always)]
unsafe fn offheap_dict_slice<'a>(
    code: i32,
    base_data: *const u8,
    base_ends: *const i64,
    base_n: usize,
    tail_data: *const u8,
    tail_ends: *const i64,
    tail_n: usize,
) -> Option<&'a [u8]> {
    if code < 0 {
        return None;
    }
    let cu = code as usize;
    if cu < base_n {
        let s = if cu == 0 {
            0usize
        } else {
            unsafe { *base_ends.add(cu - 1) as usize }
        };
        let e = unsafe { *base_ends.add(cu) as usize };
        Some(unsafe { std::slice::from_raw_parts(base_data.add(s), e - s) })
    } else {
        let j = cu - base_n;
        if j >= tail_n {
            return None;
        }
        let s = if j == 0 {
            0usize
        } else {
            unsafe { *tail_ends.add(j - 1) as usize }
        };
        let e = unsafe { *tail_ends.add(j) as usize };
        Some(unsafe { std::slice::from_raw_parts(tail_data.add(s), e - s) })
    }
}

/// Checks that `(x0, dict[codes])` is sorted (and strictly increasing if `strict != 0`).
/// Returns `0` if valid, `+i` for order violation at `i`, `-i` for duplicate at `i`,
/// or `-(len as i64) - 1` if a dict code is out of bounds.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_sorted_i64_offheap_dict(
    x0_ptr: *const i64,
    codes_ptr: *const i32,
    len: usize,
    strict: usize,
    base_data: *const u8,
    base_ends: *const i64,
    base_n: usize,
    tail_data: *const u8,
    tail_ends: *const i64,
    tail_n: usize,
) -> i64 {
    if len <= 1 {
        return 0;
    }
    let x0 = unsafe { std::slice::from_raw_parts(x0_ptr, len) };
    let codes = unsafe { std::slice::from_raw_parts(codes_ptr, len) };
    let mut p0 = x0[0];
    let mut p1 = codes[0];
    for i in 1..len {
        let c0 = x0[i];
        let c1 = codes[i];
        if c0 < p0 {
            return i as i64;
        }
        if c0 == p0 {
            if c1 == p1 {
                if strict != 0 {
                    return -(i as i64);
                }
            } else {
                let s_prev = match unsafe {
                    offheap_dict_slice(
                        p1, base_data, base_ends, base_n, tail_data, tail_ends, tail_n,
                    )
                } {
                    Some(s) => s,
                    None => return -(len as i64) - 1,
                };
                let s_cur = match unsafe {
                    offheap_dict_slice(
                        c1, base_data, base_ends, base_n, tail_data, tail_ends, tail_n,
                    )
                } {
                    Some(s) => s,
                    None => return -(len as i64) - 1,
                };
                match s_prev.cmp(s_cur) {
                    std::cmp::Ordering::Greater => return i as i64,
                    std::cmp::Ordering::Equal => {
                        if strict != 0 {
                            return -(i as i64);
                        }
                    }
                    std::cmp::Ordering::Less => {}
                }
            }
        }
        p0 = c0;
        p1 = c1;
    }
    0
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_sorted_i32_offheap_dict(
    x0_ptr: *const i32,
    codes_ptr: *const i32,
    len: usize,
    strict: usize,
    base_data: *const u8,
    base_ends: *const i64,
    base_n: usize,
    tail_data: *const u8,
    tail_ends: *const i64,
    tail_n: usize,
) -> i64 {
    if len <= 1 {
        return 0;
    }
    let x0 = unsafe { std::slice::from_raw_parts(x0_ptr, len) };
    let codes = unsafe { std::slice::from_raw_parts(codes_ptr, len) };
    let mut p0 = x0[0];
    let mut p1 = codes[0];
    for i in 1..len {
        let c0 = x0[i];
        let c1 = codes[i];
        if c0 < p0 {
            return i as i64;
        }
        if c0 == p0 {
            if c1 == p1 {
                if strict != 0 {
                    return -(i as i64);
                }
            } else {
                let s_prev = match unsafe {
                    offheap_dict_slice(
                        p1, base_data, base_ends, base_n, tail_data, tail_ends, tail_n,
                    )
                } {
                    Some(s) => s,
                    None => return -(len as i64) - 1,
                };
                let s_cur = match unsafe {
                    offheap_dict_slice(
                        c1, base_data, base_ends, base_n, tail_data, tail_ends, tail_n,
                    )
                } {
                    Some(s) => s,
                    None => return -(len as i64) - 1,
                };
                match s_prev.cmp(s_cur) {
                    std::cmp::Ordering::Greater => return i as i64,
                    std::cmp::Ordering::Equal => {
                        if strict != 0 {
                            return -(i as i64);
                        }
                    }
                    std::cmp::Ordering::Less => {}
                }
            }
        }
        p0 = c0;
        p1 = c1;
    }
    0
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn check_bounds_i32_avx2(src: *const i32, len: usize, limit: i32) -> i64 {
    use std::arch::x86_64::*;
    let vzero = _mm256_setzero_si256();
    let vlim = _mm256_set1_epi32(limit);
    let mut i = 0usize;
    while i + 8 <= len {
        let v = unsafe { _mm256_loadu_si256(src.add(i) as *const __m256i) };
        let neg = _mm256_cmpgt_epi32(vzero, v);
        let lt_lim = _mm256_cmpgt_epi32(vlim, v);
        let ok = _mm256_andnot_si256(neg, lt_lim);
        if _mm256_movemask_epi8(ok) != -1 {
            break;
        }
        i += 8;
    }
    while i < len {
        let v = unsafe { *src.add(i) };
        if v < 0 || v >= limit {
            return i as i64;
        }
        i += 1;
    }
    -1
}

/// Checks `0 <= src[i] < limit` for all `i in 0..len`. Returns `-1` if all valid, else first bad `i`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_bounds_i32(src: *const i32, len: usize, limit: i32) -> i64 {
    if len == 0 {
        return -1;
    }
    if limit <= 0 {
        return 0;
    }
    #[cfg(target_arch = "x86_64")]
    if len >= 8 && is_x86_feature_detected!("avx2") {
        return unsafe { check_bounds_i32_avx2(src, len, limit) };
    }
    let s = unsafe { std::slice::from_raw_parts(src, len) };
    let ulim = limit as u32;
    for i in 0..len {
        if (s[i] as u32) >= ulim {
            return i as i64;
        }
    }
    -1
}

/// Fused bounds-check and code remap: `dst[i] = (codes_tagged[src[i]] >> 1) as i32`.
/// Returns `-1` if all `0 <= src[i] < n_codes`, else first out-of-bounds index `i`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_remap_codes_i32(
    src: *const i32,
    len: usize,
    codes_tagged: *const i64,
    n_codes: usize,
    dst: *mut i32,
) -> i64 {
    if len == 0 {
        return -1;
    }
    let s = unsafe { std::slice::from_raw_parts(src, len) };
    let codes = unsafe { std::slice::from_raw_parts(codes_tagged, n_codes) };
    let out = unsafe { std::slice::from_raw_parts_mut(dst, len) };
    for i in 0..len {
        let k = s[i];
        if k < 0 || (k as usize) >= n_codes {
            return i as i64;
        }
        out[i] = (codes[k as usize] >> 1) as i32;
    }
    -1
}

// =============================================================================
// Item 5: Execution operator kernels (Key_index, Sort_op, Join_op)
// =============================================================================

/// Fill `(dst_keys, dst_rows)` from an `i64` chunk (with optional validity mask), tracking
/// `[min, max, first, last, sorted, count]` into `out_stats_tagged[0..6]` (tagged OCaml ints).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_key_index_fill_i64(
    src_ptr: *const i64,
    valid_ptr: *const u8,
    n: usize,
    base_row: i32,
    dst_keys: *mut i64,
    dst_rows: *mut i32,
    out_stats_tagged: *mut i64,
) {
    let mut mn = i64::MAX >> 1; // OCaml max_int
    let mut mx = -(i64::MAX >> 1) - 1; // OCaml min_int
    let mut first: i64 = 0;
    let mut prev: i64 = mx;
    let mut sorted: i64 = 1;
    let mut cnt: usize = 0;

    if n > 0 {
        let src = unsafe { std::slice::from_raw_parts(src_ptr, n) };
        if valid_ptr.is_null() {
            let dk = unsafe { std::slice::from_raw_parts_mut(dst_keys, n) };
            let dr = unsafe { std::slice::from_raw_parts_mut(dst_rows, n) };
            let v0 = src[0];
            first = v0;
            mn = v0;
            mx = v0;
            prev = v0;
            dk[0] = v0;
            dr[0] = base_row;
            for i in 1..n {
                let v = src[i];
                if v < prev {
                    sorted = 0;
                }
                if v < mn {
                    mn = v;
                }
                if v > mx {
                    mx = v;
                }
                prev = v;
                dk[i] = v;
                dr[i] = base_row + (i as i32);
            }
            cnt = n;
        } else {
            let valid = unsafe { std::slice::from_raw_parts(valid_ptr, n) };
            let mut have = false;
            for i in 0..n {
                if valid[i] != 0 {
                    let v = src[i];
                    if !have {
                        first = v;
                        mn = v;
                        mx = v;
                        have = true;
                    } else {
                        if v < prev {
                            sorted = 0;
                        }
                        if v < mn {
                            mn = v;
                        }
                        if v > mx {
                            mx = v;
                        }
                    }
                    prev = v;
                    unsafe {
                        *dst_keys.add(cnt) = v;
                        *dst_rows.add(cnt) = base_row + (i as i32);
                    }
                    cnt += 1;
                }
            }
        }
    }

    unsafe {
        *out_stats_tagged.add(0) = (mn << 1) | 1;
        *out_stats_tagged.add(1) = (mx << 1) | 1;
        *out_stats_tagged.add(2) = (first << 1) | 1;
        *out_stats_tagged.add(3) = (prev << 1) | 1;
        *out_stats_tagged.add(4) = (sorted << 1) | 1;
        *out_stats_tagged.add(5) = ((cnt as i64) << 1) | 1;
    }
}

/// Same as `osmk_key_index_fill_i64` directly from an `i32` chunk (avoids `to_int64s` copy).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_key_index_fill_i32(
    src_ptr: *const i32,
    valid_ptr: *const u8,
    n: usize,
    base_row: i32,
    dst_keys: *mut i64,
    dst_rows: *mut i32,
    out_stats_tagged: *mut i64,
) {
    let mut mn = i64::MAX >> 1;
    let mut mx = -(i64::MAX >> 1) - 1;
    let mut first: i64 = 0;
    let mut prev: i64 = mx;
    let mut sorted: i64 = 1;
    let mut cnt: usize = 0;

    if n > 0 {
        let src = unsafe { std::slice::from_raw_parts(src_ptr, n) };
        if valid_ptr.is_null() {
            let dk = unsafe { std::slice::from_raw_parts_mut(dst_keys, n) };
            let dr = unsafe { std::slice::from_raw_parts_mut(dst_rows, n) };
            let v0 = src[0] as i64;
            first = v0;
            mn = v0;
            mx = v0;
            prev = v0;
            dk[0] = v0;
            dr[0] = base_row;
            for i in 1..n {
                let v = src[i] as i64;
                if v < prev {
                    sorted = 0;
                }
                if v < mn {
                    mn = v;
                }
                if v > mx {
                    mx = v;
                }
                prev = v;
                dk[i] = v;
                dr[i] = base_row + (i as i32);
            }
            cnt = n;
        } else {
            let valid = unsafe { std::slice::from_raw_parts(valid_ptr, n) };
            let mut have = false;
            for i in 0..n {
                if valid[i] != 0 {
                    let v = src[i] as i64;
                    if !have {
                        first = v;
                        mn = v;
                        mx = v;
                        have = true;
                    } else {
                        if v < prev {
                            sorted = 0;
                        }
                        if v < mn {
                            mn = v;
                        }
                        if v > mx {
                            mx = v;
                        }
                    }
                    prev = v;
                    unsafe {
                        *dst_keys.add(cnt) = v;
                        *dst_rows.add(cnt) = base_row + (i as i32);
                    }
                    cnt += 1;
                }
            }
        }
    }

    unsafe {
        *out_stats_tagged.add(0) = (mn << 1) | 1;
        *out_stats_tagged.add(1) = (mx << 1) | 1;
        *out_stats_tagged.add(2) = (first << 1) | 1;
        *out_stats_tagged.add(3) = (prev << 1) | 1;
        *out_stats_tagged.add(4) = (sorted << 1) | 1;
        *out_stats_tagged.add(5) = ((cnt as i64) << 1) | 1;
    }
}

/// Add a constant delta in place to an `i64` slice (wrapping).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_add_const_i64(buf_ptr: *mut i64, len: usize, delta: i64) {
    if len == 0 || delta == 0 {
        return;
    }
    let buf = unsafe { std::slice::from_raw_parts_mut(buf_ptr, len) };
    for v in buf.iter_mut() {
        *v = v.wrapping_add(delta);
    }
}

/// Deduplicate sorted `(keys, rows)` in place.
/// Returns new length `>= 0`, or `-1` if `unique != 0` and a duplicate was found.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_key_index_dedup_i64(
    keys_ptr: *mut i64,
    rows_ptr: *mut i32,
    len: usize,
    unique: usize,
) -> i64 {
    if len <= 1 {
        return len as i64;
    }
    let keys = unsafe { std::slice::from_raw_parts_mut(keys_ptr, len) };
    let rows = unsafe { std::slice::from_raw_parts_mut(rows_ptr, len) };
    let mut prev = keys[0];
    if unique != 0 {
        for p in 1..len {
            let k = keys[p];
            if k == prev {
                return -1;
            }
            prev = k;
        }
        return len as i64;
    }
    let mut w = 1usize;
    for p in 1..len {
        let k = keys[p];
        if k != prev {
            if w != p {
                keys[w] = k;
                rows[w] = rows[p];
            }
            prev = k;
            w += 1;
        }
    }
    w as i64
}

/// Build `Key_index` bucket directory entries `dir[b0..=b1]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_key_index_build_dir(
    keys_ptr: *const i64,
    size: usize,
    mn: i64,
    shift: u32,
    dir_ptr: *mut i32,
    b0: usize,
    b1: usize,
) {
    if b0 > b1 {
        return;
    }
    let keys = if size > 0 {
        unsafe { std::slice::from_raw_parts(keys_ptr, size) }
    } else {
        &[]
    };
    let dir = unsafe { std::slice::from_raw_parts_mut(dir_ptr, b1 + 1) };
    let mut p = if b0 == 0 {
        0usize
    } else {
        let mut lo = 0usize;
        let mut hi = size;
        let b0_u = b0 as u64;
        while lo < hi {
            let mid = (lo + hi) >> 1;
            let kb = (keys[mid].wrapping_sub(mn) as u64) >> shift;
            if kb < b0_u {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        lo
    };
    for b in b0..=b1 {
        let b_u = b as u64;
        while p < size && ((keys[p].wrapping_sub(mn) as u64) >> shift) < b_u {
            p += 1;
        }
        dir[b] = p as i32;
    }
}

/// Split `order[base..base+len]` (tagged OCaml ints) into `(ids, offsets)` (tagged OCaml ints)
/// using `starts[0..=nchunks]`. Returns `1` on success, `0` if any index is out of `[0, total)`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_split_chunk_order(
    order_ptr: *const i64,
    len: usize,
    starts_ptr: *const i64,
    nchunks: usize,
    uniform_shift: i64,
    uniform: i64,
    ids_ptr: *mut i64,
    offs_ptr: *mut i64,
) -> i32 {
    if len == 0 {
        return 1;
    }
    let order = unsafe { std::slice::from_raw_parts(order_ptr, len) };
    let starts = unsafe { std::slice::from_raw_parts(starts_ptr, nchunks + 1) };
    let total_tag = starts[nchunks];
    let total_u = total_tag as u64;

    if nchunks == 1 {
        if std::ptr::eq(order_ptr, offs_ptr) {
            for &r_tag in order {
                if (r_tag as u64) >= total_u {
                    return 0;
                }
            }
            return 1;
        }
        let offs = unsafe { std::slice::from_raw_parts_mut(offs_ptr, len) };
        for k in 0..len {
            let r_tag = order[k];
            if (r_tag as u64) >= total_u {
                return 0;
            }
            offs[k] = r_tag;
        }
        return 1;
    }

    let ids = unsafe { std::slice::from_raw_parts_mut(ids_ptr, len) };
    let offs = unsafe { std::slice::from_raw_parts_mut(offs_ptr, len) };
    if uniform_shift >= 0 {
        let sh = uniform_shift as u32;
        let mask = (1u64 << sh) - 1;
        for k in 0..len {
            let r_tag = order[k];
            if (r_tag as u64) >= total_u {
                return 0;
            }
            let r = (r_tag >> 1) as u64;
            ids[k] = (((r >> sh) as i64) << 1) | 1;
            offs[k] = (((r & mask) as i64) << 1) | 1;
        }
    } else if uniform > 0 {
        let u = uniform as u64;
        for k in 0..len {
            let r_tag = order[k];
            if (r_tag as u64) >= total_u {
                return 0;
            }
            let r = (r_tag >> 1) as u64;
            let c = r / u;
            ids[k] = ((c as i64) << 1) | 1;
            offs[k] = (((r - c * u) as i64) << 1) | 1;
        }
    } else if len >= 512 && nchunks >= 8 && total_u > 1 {
        let total_untagged = (total_tag >> 1) as u64;
        const DIR_BITS: u32 = 12;
        const DIR_CAP: usize = 1 << DIR_BITS;
        let shift = (64 - (total_untagged - 1).leading_zeros()).saturating_sub(DIR_BITS);
        let buckets = (((total_untagged - 1) >> shift) as usize) + 1;
        debug_assert!(buckets <= DIR_CAP);
        let mut dir = [0u32; DIR_CAP + 1];
        let hi0 = nchunks - 1;
        let mut cur = 0usize;
        for b in 0..buckets {
            let key_tag = (((b as u64) << shift) as i64) << 1 | 1;
            while cur < hi0 && unsafe { *starts.get_unchecked(cur + 1) } <= key_tag {
                cur += 1;
            }
            dir[b] = cur as u32;
        }
        dir[buckets] = hi0 as u32;
        for k in 0..len {
            let r_tag = unsafe { *order.get_unchecked(k) };
            if (r_tag as u64) >= total_u {
                return 0;
            }
            let b = (((r_tag >> 1) as u64) >> shift) as usize;
            let mut lo = unsafe { *dir.get_unchecked(b) } as usize;
            let mut hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
            if lo < hi {
                if lo + 1 == hi {
                    if unsafe { *starts.get_unchecked(hi) } <= r_tag {
                        lo = hi;
                    }
                } else {
                    while lo < hi {
                        let mid = (lo + hi + 1) >> 1;
                        let le = unsafe { *starts.get_unchecked(mid) } <= r_tag;
                        lo = if le { mid } else { lo };
                        hi = if le { hi } else { mid - 1 };
                    }
                }
            }
            let st = unsafe { *starts.get_unchecked(lo) };
            unsafe {
                *ids.get_unchecked_mut(k) = ((lo as i64) << 1) | 1;
                *offs.get_unchecked_mut(k) = (r_tag - st) | 1;
            }
        }
    } else {
        let hi0 = nchunks - 1;
        for k in 0..len {
            let r_tag = order[k];
            if (r_tag as u64) >= total_u {
                return 0;
            }
            let mut lo = 0usize;
            let mut hi = hi0;
            while lo < hi {
                let mid = (lo + hi + 1) >> 1;
                let le = unsafe { *starts.get_unchecked(mid) } <= r_tag;
                lo = if le { mid } else { lo };
                hi = if le { hi } else { mid - 1 };
            }
            let st = unsafe { *starts.get_unchecked(lo) };
            ids[k] = ((lo as i64) << 1) | 1;
            offs[k] = (r_tag - st) | 1;
        }
    }
    1
}

/// Split `order[0..len]` (untagged `i32` Bigarray) into `(ids, offsets)` (tagged OCaml ints)
/// using `starts[0..=nchunks]`. Returns `1` on success, `0` if any index is out of `[0, total)`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_split_chunk_order_i32(
    order_ptr: *const i32,
    len: usize,
    starts_ptr: *const i64,
    nchunks: usize,
    uniform_shift: i64,
    uniform: i64,
    ids_ptr: *mut i64,
    offs_ptr: *mut i64,
) -> i32 {
    if len == 0 {
        return 1;
    }
    let order = unsafe { std::slice::from_raw_parts(order_ptr, len) };
    let starts = unsafe { std::slice::from_raw_parts(starts_ptr, nchunks + 1) };
    let total = starts[nchunks] >> 1;
    let total_u = total as u64;

    if nchunks == 1 {
        let offs = unsafe { std::slice::from_raw_parts_mut(offs_ptr, len) };
        for k in 0..len {
            let r = order[k] as i64;
            if (r as u64) >= total_u {
                return 0;
            }
            offs[k] = (r << 1) | 1;
        }
        return 1;
    }

    let ids = unsafe { std::slice::from_raw_parts_mut(ids_ptr, len) };
    let offs = unsafe { std::slice::from_raw_parts_mut(offs_ptr, len) };
    if uniform_shift >= 0 {
        let sh = uniform_shift as u32;
        let mask = (1u64 << sh) - 1;
        for k in 0..len {
            let r = order[k] as i64;
            if (r as u64) >= total_u {
                return 0;
            }
            let ru = r as u64;
            ids[k] = (((ru >> sh) as i64) << 1) | 1;
            offs[k] = (((ru & mask) as i64) << 1) | 1;
        }
    } else if uniform > 0 {
        let u = uniform as u64;
        for k in 0..len {
            let r = order[k] as i64;
            if (r as u64) >= total_u {
                return 0;
            }
            let ru = r as u64;
            let c = ru / u;
            ids[k] = ((c as i64) << 1) | 1;
            offs[k] = (((ru - c * u) as i64) << 1) | 1;
        }
    } else if len >= 512 && nchunks >= 8 && total_u > 0 {
        const DIR_BITS: u32 = 12;
        const DIR_CAP: usize = 1 << DIR_BITS;
        let shift = (64 - (total_u - 1).leading_zeros()).saturating_sub(DIR_BITS);
        let buckets = (((total_u - 1) >> shift) as usize) + 1;
        debug_assert!(buckets <= DIR_CAP);
        let mut dir = [0u32; DIR_CAP + 1];
        let hi0 = nchunks - 1;
        let mut cur = 0usize;
        for b in 0..buckets {
            let key_tag = (((b as u64) << shift) as i64) << 1 | 1;
            while cur < hi0 && unsafe { *starts.get_unchecked(cur + 1) } <= key_tag {
                cur += 1;
            }
            dir[b] = cur as u32;
        }
        dir[buckets] = hi0 as u32;
        for k in 0..len {
            let r = unsafe { *order.get_unchecked(k) } as i64;
            let ru = r as u64;
            if ru >= total_u {
                return 0;
            }
            let r_tag = (r << 1) | 1;
            let b = (ru >> shift) as usize;
            let mut lo = unsafe { *dir.get_unchecked(b) } as usize;
            let mut hi = unsafe { *dir.get_unchecked(b + 1) } as usize;
            if lo < hi {
                if lo + 1 == hi {
                    if unsafe { *starts.get_unchecked(hi) } <= r_tag {
                        lo = hi;
                    }
                } else {
                    while lo < hi {
                        let mid = (lo + hi + 1) >> 1;
                        let le = unsafe { *starts.get_unchecked(mid) } <= r_tag;
                        lo = if le { mid } else { lo };
                        hi = if le { hi } else { mid - 1 };
                    }
                }
            }
            let st = unsafe { *starts.get_unchecked(lo) };
            unsafe {
                *ids.get_unchecked_mut(k) = ((lo as i64) << 1) | 1;
                *offs.get_unchecked_mut(k) = (r_tag - st) | 1;
            }
        }
    } else {
        let hi0 = nchunks - 1;
        for k in 0..len {
            let r = order[k] as i64;
            if (r as u64) >= total_u {
                return 0;
            }
            let r_tag = (r << 1) | 1;
            let mut lo = 0usize;
            let mut hi = hi0;
            while lo < hi {
                let mid = (lo + hi + 1) >> 1;
                let le = unsafe { *starts.get_unchecked(mid) } <= r_tag;
                lo = if le { mid } else { lo };
                hi = if le { hi } else { mid - 1 };
            }
            let st = unsafe { *starts.get_unchecked(lo) };
            ids[k] = ((lo as i64) << 1) | 1;
            offs[k] = (r_tag - st) | 1;
        }
    }
    1
}

#[inline(always)]
fn gallop_i64(rx: &[i64], base: usize, lim: usize, p0: usize, lv: i64) -> usize {
    let mut p = p0;
    if p < lim && unsafe { *rx.get_unchecked(p - base) } < lv {
        let mut step = 1usize;
        while p < lim && unsafe { *rx.get_unchecked(p - base) } < lv {
            let nxt = p + step;
            if nxt < lim && unsafe { *rx.get_unchecked(nxt - base) } < lv {
                p = nxt;
                step <<= 1;
            } else {
                let mut a = p + 1;
                let mut b = lim.min(nxt);
                while a < b {
                    let mid = (a + b) >> 1;
                    if unsafe { *rx.get_unchecked(mid - base) } < lv {
                        a = mid + 1;
                    } else {
                        b = mid;
                    }
                }
                p = a;
                break;
            }
        }
    }
    p
}

#[inline(always)]
fn gallop_i32(rx: &[i32], base: usize, lim: usize, p0: usize, lv: i64) -> usize {
    let mut p = p0;
    if p < lim && (unsafe { *rx.get_unchecked(p - base) } as i64) < lv {
        let mut step = 1usize;
        while p < lim && (unsafe { *rx.get_unchecked(p - base) } as i64) < lv {
            let nxt = p + step;
            if nxt < lim && (unsafe { *rx.get_unchecked(nxt - base) } as i64) < lv {
                p = nxt;
                step <<= 1;
            } else {
                let mut a = p + 1;
                let mut b = lim.min(nxt);
                while a < b {
                    let mid = (a + b) >> 1;
                    if (unsafe { *rx.get_unchecked(mid - base) } as i64) < lv {
                        a = mid + 1;
                    } else {
                        b = mid;
                    }
                }
                p = a;
                break;
            }
        }
    }
    p
}

#[inline(always)]
fn merge_semi_anti_impl<FL, FR>(
    nrows: usize,
    sel_ptr: *const i32,
    base: usize,
    lim: usize,
    semi: bool,
    out_sel: *mut i32,
    state: &mut [i64; 6],
    lv_at: FL,
    gallop_and_eq: FR,
) where
    FL: Fn(usize) -> i64,
    FR: Fn(usize, i64) -> (usize, bool),
{
    let mut i = (state[0] >> 1) as usize;
    let mut cur_lo = (state[1] >> 1) as usize;
    let mut hp = (state[2] >> 1) != 0;
    let mut pv = state[3] >> 1;
    let mut pm = (state[4] >> 1) != 0;
    let mut out_n = (state[5] >> 1) as usize;
    let has_sel = !sel_ptr.is_null();

    while i < nrows {
        let row = if has_sel {
            unsafe { *sel_ptr.add(i) as usize }
        } else {
            i
        };
        let lv = lv_at(row);
        if hp && pv == lv {
            if pm == semi {
                unsafe { *out_sel.add(out_n) = row as i32 };
                out_n += 1;
            }
            i += 1;
        } else {
            let (p, matched) = gallop_and_eq(cur_lo, lv);
            cur_lo = p;
            if p < lim {
                hp = true;
                pv = lv;
                pm = matched;
                if matched == semi {
                    unsafe { *out_sel.add(out_n) = row as i32 };
                    out_n += 1;
                }
                i += 1;
            } else {
                let _ = base;
                break;
            }
        }
    }

    state[0] = ((i as i64) << 1) | 1;
    state[1] = ((cur_lo as i64) << 1) | 1;
    state[2] = ((hp as i64) << 1) | 1;
    state[3] = (pv << 1) | 1;
    state[4] = ((pm as i64) << 1) | 1;
    state[5] = ((out_n as i64) << 1) | 1;
}

/// Semi/Anti merge-join chunk step over `(i64|i32) x (i64|i32)` sorted integer keys.
/// `state_tagged`: `[k; cur_lo; hp; pv; pm; out_n]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_merge_semi_anti(
    lx_ptr: *const u8,
    lx_is_i64: usize,
    sel_ptr: *const i32,
    nrows: usize,
    rx_ptr: *const u8,
    rx_is_i64: usize,
    base: usize,
    lim: usize,
    semi: usize,
    out_sel: *mut i32,
    state_tagged: *mut i64,
) {
    let state = unsafe { &mut *(state_tagged as *mut [i64; 6]) };
    let semi_b = semi != 0;
    let rlen = lim - base;
    match (lx_is_i64 != 0, rx_is_i64 != 0) {
        (true, true) => {
            let lx = lx_ptr as *const i64;
            let rx = unsafe { std::slice::from_raw_parts(rx_ptr as *const i64, rlen) };
            merge_semi_anti_impl(
                nrows,
                sel_ptr,
                base,
                lim,
                semi_b,
                out_sel,
                state,
                |r| unsafe { *lx.add(r) },
                |p0, lv| {
                    let p = gallop_i64(rx, base, lim, p0, lv);
                    let m = p < lim && unsafe { *rx.get_unchecked(p - base) } == lv;
                    (p, m)
                },
            );
        }
        (true, false) => {
            let lx = lx_ptr as *const i64;
            let rx = unsafe { std::slice::from_raw_parts(rx_ptr as *const i32, rlen) };
            merge_semi_anti_impl(
                nrows,
                sel_ptr,
                base,
                lim,
                semi_b,
                out_sel,
                state,
                |r| unsafe { *lx.add(r) },
                |p0, lv| {
                    let p = gallop_i32(rx, base, lim, p0, lv);
                    let m = p < lim && (unsafe { *rx.get_unchecked(p - base) } as i64) == lv;
                    (p, m)
                },
            );
        }
        (false, true) => {
            let lx = lx_ptr as *const i32;
            let rx = unsafe { std::slice::from_raw_parts(rx_ptr as *const i64, rlen) };
            merge_semi_anti_impl(
                nrows,
                sel_ptr,
                base,
                lim,
                semi_b,
                out_sel,
                state,
                |r| unsafe { *lx.add(r) as i64 },
                |p0, lv| {
                    let p = gallop_i64(rx, base, lim, p0, lv);
                    let m = p < lim && unsafe { *rx.get_unchecked(p - base) } == lv;
                    (p, m)
                },
            );
        }
        (false, false) => {
            let lx = lx_ptr as *const i32;
            let rx = unsafe { std::slice::from_raw_parts(rx_ptr as *const i32, rlen) };
            merge_semi_anti_impl(
                nrows,
                sel_ptr,
                base,
                lim,
                semi_b,
                out_sel,
                state,
                |r| unsafe { *lx.add(r) as i64 },
                |p0, lv| {
                    let p = gallop_i32(rx, base, lim, p0, lv);
                    let m = p < lim && (unsafe { *rx.get_unchecked(p - base) } as i64) == lv;
                    (p, m)
                },
            );
        }
    }
}

#[inline(always)]
fn merge_inner_left_impl<FL, FG>(
    nrows: usize,
    sel_ptr: *const i32,
    lim: usize,
    left: bool,
    lrows: *mut i64,
    rrows: *mut i64,
    cap: usize,
    state: &mut [i64; 8],
    lv_at: FL,
    gallop_and_scan: FG,
) -> i32
where
    FL: Fn(usize) -> i64,
    FG: Fn(usize, i64) -> (usize, usize), // returns (p, q): if p == lim -> chunk end; if q == p -> no match; if q == lim -> hit chunk boundary
{
    let mut i = (state[0] >> 1) as usize;
    let mut cur_lo = (state[1] >> 1) as usize;
    let mut cur_rs = state[2] >> 1;
    let mut cur_re = state[3] >> 1;
    let mut hp = (state[4] >> 1) != 0;
    let mut pv = state[5] >> 1;
    let mut out_n = (state[6] >> 1) as usize;
    let mut need: usize = 0;
    let mut reason: i32 = 0;
    let has_sel = !sel_ptr.is_null();

    while i < nrows {
        let row = if has_sel {
            unsafe { *sel_ptr.add(i) as usize }
        } else {
            i
        };
        let lv = lv_at(row);
        if hp && pv == lv {
            if cur_re > cur_rs {
                let cnt = (cur_re - cur_rs) as usize;
                if out_n + cnt > cap {
                    need = cnt;
                    reason = 1;
                    break;
                }
                let row_tag = ((row as i64) << 1) | 1;
                for j in cur_rs..cur_re {
                    unsafe {
                        *lrows.add(out_n) = row_tag;
                        *rrows.add(out_n) = (j << 1) | 1;
                    }
                    out_n += 1;
                }
            } else if left {
                if out_n + 1 > cap {
                    need = 1;
                    reason = 1;
                    break;
                }
                unsafe {
                    *lrows.add(out_n) = ((row as i64) << 1) | 1;
                    *rrows.add(out_n) = (-1i64 << 1) | 1;
                }
                out_n += 1;
            }
            i += 1;
        } else {
            let (p, q) = gallop_and_scan(cur_lo, lv);
            cur_lo = p;
            if p >= lim {
                reason = 3;
                break;
            }
            if q > p {
                if q < lim {
                    let cnt = q - p;
                    cur_rs = p as i64;
                    cur_re = q as i64;
                    hp = true;
                    pv = lv;
                    if out_n + cnt > cap {
                        need = cnt;
                        reason = 1;
                        break;
                    }
                    let row_tag = ((row as i64) << 1) | 1;
                    for j in p..q {
                        unsafe {
                            *lrows.add(out_n) = row_tag;
                            *rrows.add(out_n) = ((j as i64) << 1) | 1;
                        }
                        out_n += 1;
                    }
                    i += 1;
                } else {
                    // Equality run reached chunk end: OCaml finishes cross-chunk scan.
                    reason = 2;
                    break;
                }
            } else {
                cur_rs = p as i64;
                cur_re = p as i64;
                hp = true;
                pv = lv;
                if left {
                    if out_n + 1 > cap {
                        need = 1;
                        reason = 1;
                        break;
                    }
                    unsafe {
                        *lrows.add(out_n) = ((row as i64) << 1) | 1;
                        *rrows.add(out_n) = (-1i64 << 1) | 1;
                    }
                    out_n += 1;
                }
                i += 1;
            }
        }
    }

    state[0] = ((i as i64) << 1) | 1;
    state[1] = ((cur_lo as i64) << 1) | 1;
    state[2] = (cur_rs << 1) | 1;
    state[3] = (cur_re << 1) | 1;
    state[4] = ((hp as i64) << 1) | 1;
    state[5] = (pv << 1) | 1;
    state[6] = ((out_n as i64) << 1) | 1;
    state[7] = ((need as i64) << 1) | 1;
    reason
}

/// Inner/Left merge-join chunk step over `(i64|i32) x (i64|i32)` sorted integer keys.
/// `state_tagged`: `[k; cur_lo; cur_rs; cur_re; hp; pv; out_n; need]`.
/// Returns: `0` = done batch, `1` = need output grow (`state[7]`), `2` = eq run hit `lim`, `3` = galloped to `lim`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_merge_inner_left(
    lx_ptr: *const u8,
    lx_is_i64: usize,
    sel_ptr: *const i32,
    nrows: usize,
    rx_ptr: *const u8,
    rx_is_i64: usize,
    base: usize,
    lim: usize,
    is_left: usize,
    lrows_tagged: *mut i64,
    rrows_tagged: *mut i64,
    cap: usize,
    state_tagged: *mut i64,
) -> i32 {
    let state = unsafe { &mut *(state_tagged as *mut [i64; 8]) };
    let left_b = is_left != 0;
    let rlen = lim - base;
    match (lx_is_i64 != 0, rx_is_i64 != 0) {
        (true, true) => {
            let lx = lx_ptr as *const i64;
            let rx = unsafe { std::slice::from_raw_parts(rx_ptr as *const i64, rlen) };
            merge_inner_left_impl(
                nrows,
                sel_ptr,
                lim,
                left_b,
                lrows_tagged,
                rrows_tagged,
                cap,
                state,
                |r| unsafe { *lx.add(r) },
                |p0, lv| {
                    let p = gallop_i64(rx, base, lim, p0, lv);
                    if p < lim && unsafe { *rx.get_unchecked(p - base) } == lv {
                        let mut q = p + 1;
                        while q < lim && unsafe { *rx.get_unchecked(q - base) } == lv {
                            q += 1;
                        }
                        (p, q)
                    } else {
                        (p, p)
                    }
                },
            )
        }
        (true, false) => {
            let lx = lx_ptr as *const i64;
            let rx = unsafe { std::slice::from_raw_parts(rx_ptr as *const i32, rlen) };
            merge_inner_left_impl(
                nrows,
                sel_ptr,
                lim,
                left_b,
                lrows_tagged,
                rrows_tagged,
                cap,
                state,
                |r| unsafe { *lx.add(r) },
                |p0, lv| {
                    let p = gallop_i32(rx, base, lim, p0, lv);
                    if p < lim && (unsafe { *rx.get_unchecked(p - base) } as i64) == lv {
                        let mut q = p + 1;
                        while q < lim && (unsafe { *rx.get_unchecked(q - base) } as i64) == lv {
                            q += 1;
                        }
                        (p, q)
                    } else {
                        (p, p)
                    }
                },
            )
        }
        (false, true) => {
            let lx = lx_ptr as *const i32;
            let rx = unsafe { std::slice::from_raw_parts(rx_ptr as *const i64, rlen) };
            merge_inner_left_impl(
                nrows,
                sel_ptr,
                lim,
                left_b,
                lrows_tagged,
                rrows_tagged,
                cap,
                state,
                |r| unsafe { *lx.add(r) as i64 },
                |p0, lv| {
                    let p = gallop_i64(rx, base, lim, p0, lv);
                    if p < lim && unsafe { *rx.get_unchecked(p - base) } == lv {
                        let mut q = p + 1;
                        while q < lim && unsafe { *rx.get_unchecked(q - base) } == lv {
                            q += 1;
                        }
                        (p, q)
                    } else {
                        (p, p)
                    }
                },
            )
        }
        (false, false) => {
            let lx = lx_ptr as *const i32;
            let rx = unsafe { std::slice::from_raw_parts(rx_ptr as *const i32, rlen) };
            merge_inner_left_impl(
                nrows,
                sel_ptr,
                lim,
                left_b,
                lrows_tagged,
                rrows_tagged,
                cap,
                state,
                |r| unsafe { *lx.add(r) as i64 },
                |p0, lv| {
                    let p = gallop_i32(rx, base, lim, p0, lv);
                    if p < lim && (unsafe { *rx.get_unchecked(p - base) } as i64) == lv {
                        let mut q = p + 1;
                        while q < lim && (unsafe { *rx.get_unchecked(q - base) } as i64) == lv {
                            q += 1;
                        }
                        (p, q)
                    } else {
                        (p, p)
                    }
                },
            )
        }
    }
}

// ---- Fast 8-lane striped AVX2 checksum (Column_file v2) ----

const CKSUM_SEEDS: [u64; 8] = [
    0x9e37_79b1_85eb_ca87,
    0xc2b2_ae3d_27d4_eb4f,
    0x1656_67b1_9e37_79f9,
    0x85eb_ca77_c2b2_ae63,
    0x27d4_eb2f_1656_67c5,
    0x94d0_49bb_1331_11eb,
    0xbf58_476d_1ce4_e5b9,
    0x4bf2_9ce4_8422_2325,
];

#[inline(always)]
fn cksum_v2_finalize(acc: [u64; 8], len: usize) -> i64 {
    const P1: u64 = 0x9e37_79b1_85eb_ca87;
    const P2: u64 = 0xc2b2_ae3d_27d4_eb4f;
    const P3: u64 = 0x1656_67b1_9e37_79f9;
    const P4: u64 = 0x94d0_49bb_1331_11eb;
    const MASK62: u64 = 0x3fff_ffff_ffff_ffff;
    let mut h = (len as u64).wrapping_mul(P1) ^ 0x4bf2_9ce4_8422_2325;
    for &a in &acc {
        let mut m = a ^ (a >> 33);
        m = m.wrapping_mul(P2);
        h = (h ^ m).wrapping_mul(P3);
    }
    h ^= h >> 33;
    h = h.wrapping_mul(P4);
    h ^= h >> 29;
    h = h.wrapping_mul(P1);
    h ^= h >> 32;
    (h & MASK62) as i64
}

#[inline(always)]
fn cksum_v2_step(a: u64, w: u64) -> u64 {
    let x = w ^ a;
    let prod = (x & 0xffff_ffff).wrapping_mul(x >> 32);
    a.wrapping_add(w.rotate_left(32)).wrapping_add(prod)
}

fn checksum_v2_scalar(words: &[u64]) -> i64 {
    let mut acc = CKSUM_SEEDS;
    let mut i = 0;
    let n = words.len();
    while i + 8 <= n {
        for j in 0..8 {
            acc[j] = cksum_v2_step(acc[j], unsafe { *words.get_unchecked(i + j) });
        }
        i += 8;
    }
    let mut j = 0;
    while i < n {
        acc[j] = cksum_v2_step(acc[j], unsafe { *words.get_unchecked(i) });
        i += 1;
        j += 1;
    }
    cksum_v2_finalize(acc, n)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn checksum_v2_avx2(words: &[u64]) -> i64 {
    use core::arch::x86_64::*;
    unsafe {
        let mut acc0 = _mm256_loadu_si256(CKSUM_SEEDS.as_ptr() as *const __m256i);
        let mut acc1 = _mm256_loadu_si256(CKSUM_SEEDS.as_ptr().add(4) as *const __m256i);
        let mut ptr = words.as_ptr();
        let n = words.len();
        let mut rem = n;
        while rem >= 8 {
            let v0 = _mm256_loadu_si256(ptr as *const __m256i);
            let v1 = _mm256_loadu_si256(ptr.add(4) as *const __m256i);

            let x0 = _mm256_xor_si256(v0, acc0);
            let x1 = _mm256_xor_si256(v1, acc1);

            let p0 = _mm256_mul_epu32(x0, _mm256_srli_epi64(x0, 32));
            let p1 = _mm256_mul_epu32(x1, _mm256_srli_epi64(x1, 32));

            let r0 = _mm256_shuffle_epi32(v0, 0xb1);
            let r1 = _mm256_shuffle_epi32(v1, 0xb1);

            acc0 = _mm256_add_epi64(_mm256_add_epi64(acc0, r0), p0);
            acc1 = _mm256_add_epi64(_mm256_add_epi64(acc1, r1), p1);

            ptr = ptr.add(8);
            rem -= 8;
        }
        let mut acc = [0u64; 8];
        _mm256_storeu_si256(acc.as_mut_ptr() as *mut __m256i, acc0);
        _mm256_storeu_si256(acc.as_mut_ptr().add(4) as *mut __m256i, acc1);
        for j in 0..rem {
            acc[j] = cksum_v2_step(acc[j], *ptr.add(j));
        }
        cksum_v2_finalize(acc, n)
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_checksum_v2_i64(words: *const u64, len: usize) -> i64 {
    if len == 0 {
        return cksum_v2_finalize(CKSUM_SEEDS, 0);
    }
    let slice = unsafe { std::slice::from_raw_parts(words, len) };
    #[cfg(target_arch = "x86_64")]
    {
        if len >= 8 && std::arch::is_x86_feature_detected!("avx2") {
            return unsafe { checksum_v2_avx2(slice) };
        }
    }
    checksum_v2_scalar(slice)
}

// ---- Merge loser-tree batch drain (1-key and 2-key) ----

const MERGE_MAX_K: usize = 256;

#[inline(always)]
fn untag_i64(v: i64) -> i64 {
    v >> 1
}

#[inline(always)]
fn tag_i64(v: i64) -> i64 {
    (v << 1) | 1
}

#[inline(always)]
fn to_ocaml_int(v: i64) -> i64 {
    (v << 1) >> 1
}

#[inline(always)]
unsafe fn load_key(
    ptrs: &[core::mem::MaybeUninit<*const u8>; MERGE_MAX_K],
    is32: &[core::mem::MaybeUninit<u8>; MERGE_MAX_K],
    mode: usize,
    w: usize,
    p: usize,
) -> i64 {
    unsafe {
        let ptr = ptrs.get_unchecked(w).assume_init();
        if mode == 1 || (mode != 0 && is32.get_unchecked(w).assume_init() != 0) {
            *(ptr as *const i32).add(p) as i64
        } else {
            to_ocaml_int(*(ptr as *const i64).add(p))
        }
    }
}

#[inline(always)]
unsafe fn merge_drain1_impl<const MODE: usize, const STOP_ON_TIE: bool>(
    k: usize,
    batch_size: usize,
    ptrs: &[core::mem::MaybeUninit<*const u8>; MERGE_MAX_K],
    is32: &[core::mem::MaybeUninit<u8>; MERGE_MAX_K],
    pos: &mut [core::mem::MaybeUninit<usize>; MERGE_MAX_K],
    len: &[core::mem::MaybeUninit<usize>; MERGE_MAX_K],
    alive: &[core::mem::MaybeUninit<bool>; MERGE_MAX_K],
    tree: &mut [core::mem::MaybeUninit<usize>; MERGE_MAX_K],
    cur_k0: &mut [core::mem::MaybeUninit<i64>; MERGE_MAX_K],
    buf_src_t: *mut i64,
    buf_row_t: *mut i64,
    mut w: usize,
    mut bn: usize,
    mut bsrc: i64,
) -> (usize, usize, i64, usize) {
    unsafe {
        loop {
            let p = pos.get_unchecked(w).assume_init();
            *buf_src_t.add(bn) = tag_i64(w as i64);
            *buf_row_t.add(bn) = tag_i64(p as i64);
            let wi = w as i64;
            if bsrc != -2 {
                if bsrc == -1 {
                    bsrc = wi;
                } else if bsrc != wi {
                    bsrc = -2;
                }
            }
            bn += 1;
            let p_next = p + 1;
            pos.get_unchecked_mut(w).write(p_next);
            if p_next < len.get_unchecked(w).assume_init() {
                let mut kw = load_key(ptrs, is32, MODE, w, p_next);
                cur_k0.get_unchecked_mut(w).write(kw);
                let mut node = (w + k) >> 1;
                while node >= 1 {
                    let other = tree.get_unchecked(node).assume_init();
                    let ko = cur_k0.get_unchecked(other).assume_init();
                    if STOP_ON_TIE {
                        if ko < kw {
                            tree.get_unchecked_mut(node).write(w);
                            w = other;
                            kw = ko;
                        } else if ko == kw && alive.get_unchecked(other).assume_init() {
                            return (w, bn, bsrc, node);
                        }
                    } else if ko < kw
                        || (ko == kw && other < w && alive.get_unchecked(other).assume_init())
                    {
                        tree.get_unchecked_mut(node).write(w);
                        w = other;
                        kw = ko;
                    }
                    node >>= 1;
                }
                if bn >= batch_size {
                    return (w, bn, bsrc, 0);
                }
            } else {
                return (w, bn, bsrc, 0);
            }
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_merge_drain1(
    k: usize,
    batch_size: usize,
    k0_mode: usize,
    k0_ptrs_in: *const *const u8,
    k0_is32_in: *const u8,
    src_pos_t: *mut i64,
    src_len_t: *const i64,
    alive_t: *const i64,
    tree_t: *mut i64,
    cur_k0_t: *mut i64,
    buf_src_t: *mut i64,
    buf_row_t: *mut i64,
    state_t: *mut i64,
) {
    if k < 2 || k > MERGE_MAX_K {
        return;
    }
    unsafe {
        let mut ptrs = [core::mem::MaybeUninit::<*const u8>::uninit(); MERGE_MAX_K];
        let mut is32 = [core::mem::MaybeUninit::<u8>::uninit(); MERGE_MAX_K];
        let mut pos = [core::mem::MaybeUninit::<usize>::uninit(); MERGE_MAX_K];
        let mut len = [core::mem::MaybeUninit::<usize>::uninit(); MERGE_MAX_K];
        let mut tree = [core::mem::MaybeUninit::<usize>::uninit(); MERGE_MAX_K];
        let mut cur_k0 = [core::mem::MaybeUninit::<i64>::uninit(); MERGE_MAX_K];
        let mut alive = [core::mem::MaybeUninit::<bool>::uninit(); MERGE_MAX_K];

        for i in 0..k {
            ptrs.get_unchecked_mut(i).write(*k0_ptrs_in.add(i));
            is32.get_unchecked_mut(i).write(*k0_is32_in.add(i));
            pos.get_unchecked_mut(i)
                .write(untag_i64(*src_pos_t.add(i)) as usize);
            len.get_unchecked_mut(i)
                .write(untag_i64(*src_len_t.add(i)) as usize);
            tree.get_unchecked_mut(i)
                .write(untag_i64(*tree_t.add(i)) as usize);
            let al = untag_i64(*alive_t.add(i)) != 0;
            alive.get_unchecked_mut(i).write(al);
            cur_k0.get_unchecked_mut(i).write(if al {
                untag_i64(*cur_k0_t.add(i))
            } else {
                i64::MAX
            });
        }

        let w0 = untag_i64(*state_t.add(0)) as usize;
        let bn0 = untag_i64(*state_t.add(1)) as usize;
        let bsrc0 = untag_i64(*state_t.add(2));
        let stop_on_tie = (k0_mode & 4) != 0;
        let m0 = k0_mode & 3;

        let (w, bn, bsrc, rnode) = match (stop_on_tie, m0) {
            (false, 0) => merge_drain1_impl::<0, false>(
                k,
                batch_size,
                &ptrs,
                &is32,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (false, 1) => merge_drain1_impl::<1, false>(
                k,
                batch_size,
                &ptrs,
                &is32,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (false, _) => merge_drain1_impl::<2, false>(
                k,
                batch_size,
                &ptrs,
                &is32,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (true, 0) => merge_drain1_impl::<0, true>(
                k,
                batch_size,
                &ptrs,
                &is32,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (true, 1) => merge_drain1_impl::<1, true>(
                k,
                batch_size,
                &ptrs,
                &is32,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (true, _) => merge_drain1_impl::<2, true>(
                k,
                batch_size,
                &ptrs,
                &is32,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
        };

        for i in 0..k {
            *src_pos_t.add(i) = tag_i64(pos.get_unchecked(i).assume_init() as i64);
            *tree_t.add(i) = tag_i64(tree.get_unchecked(i).assume_init() as i64);
            if alive.get_unchecked(i).assume_init() {
                *cur_k0_t.add(i) = tag_i64(cur_k0.get_unchecked(i).assume_init());
            }
        }
        *state_t.add(0) = tag_i64(w as i64);
        *state_t.add(1) = tag_i64(bn as i64);
        *state_t.add(2) = tag_i64(bsrc);
        if stop_on_tie {
            *state_t.add(3) = tag_i64(rnode as i64);
        }
    }
}

#[inline(always)]
unsafe fn merge_drain2_impl<const M0: usize, const M1: usize, const STOP_ON_TIE: bool>(
    k: usize,
    batch_size: usize,
    ptrs0: &[core::mem::MaybeUninit<*const u8>; MERGE_MAX_K],
    is32_0: &[core::mem::MaybeUninit<u8>; MERGE_MAX_K],
    ptrs1: &[core::mem::MaybeUninit<*const u8>; MERGE_MAX_K],
    is32_1: &[core::mem::MaybeUninit<u8>; MERGE_MAX_K],
    pos: &mut [core::mem::MaybeUninit<usize>; MERGE_MAX_K],
    len: &[core::mem::MaybeUninit<usize>; MERGE_MAX_K],
    alive: &[core::mem::MaybeUninit<bool>; MERGE_MAX_K],
    tree: &mut [core::mem::MaybeUninit<usize>; MERGE_MAX_K],
    cur_k0: &mut [core::mem::MaybeUninit<i64>; MERGE_MAX_K],
    cur_k1: &mut [core::mem::MaybeUninit<i64>; MERGE_MAX_K],
    buf_src_t: *mut i64,
    buf_row_t: *mut i64,
    mut w: usize,
    mut bn: usize,
    mut bsrc: i64,
) -> (usize, usize, i64, usize) {
    unsafe {
        loop {
            let p = pos.get_unchecked(w).assume_init();
            *buf_src_t.add(bn) = tag_i64(w as i64);
            *buf_row_t.add(bn) = tag_i64(p as i64);
            let wi = w as i64;
            if bsrc != -2 {
                if bsrc == -1 {
                    bsrc = wi;
                } else if bsrc != wi {
                    bsrc = -2;
                }
            }
            bn += 1;
            let p_next = p + 1;
            pos.get_unchecked_mut(w).write(p_next);
            if p_next < len.get_unchecked(w).assume_init() {
                let mut kw0 = load_key(ptrs0, is32_0, M0, w, p_next);
                let mut kw1 = load_key(ptrs1, is32_1, M1, w, p_next);
                cur_k0.get_unchecked_mut(w).write(kw0);
                cur_k1.get_unchecked_mut(w).write(kw1);
                let mut node = (w + k) >> 1;
                while node >= 1 {
                    let other = tree.get_unchecked(node).assume_init();
                    let ko0 = cur_k0.get_unchecked(other).assume_init();
                    if ko0 < kw0 {
                        tree.get_unchecked_mut(node).write(w);
                        w = other;
                        kw0 = ko0;
                        kw1 = cur_k1.get_unchecked(other).assume_init();
                    } else if ko0 == kw0 && alive.get_unchecked(other).assume_init() {
                        let ko1 = cur_k1.get_unchecked(other).assume_init();
                        if STOP_ON_TIE {
                            if ko1 < kw1 {
                                tree.get_unchecked_mut(node).write(w);
                                w = other;
                                kw0 = ko0;
                                kw1 = ko1;
                            } else if ko1 == kw1 {
                                return (w, bn, bsrc, node);
                            }
                        } else if ko1 < kw1 || (ko1 == kw1 && other < w) {
                            tree.get_unchecked_mut(node).write(w);
                            w = other;
                            kw0 = ko0;
                            kw1 = ko1;
                        }
                    }
                    node >>= 1;
                }
                if bn >= batch_size {
                    return (w, bn, bsrc, 0);
                }
            } else {
                return (w, bn, bsrc, 0);
            }
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_merge_drain2(
    k: usize,
    batch_size: usize,
    k0_mode: usize,
    k1_mode: usize,
    k0_ptrs_in: *const *const u8,
    k0_is32_in: *const u8,
    k1_ptrs_in: *const *const u8,
    k1_is32_in: *const u8,
    src_pos_t: *mut i64,
    src_len_t: *const i64,
    alive_t: *const i64,
    tree_t: *mut i64,
    cur_k0_t: *mut i64,
    cur_k1_t: *mut i64,
    buf_src_t: *mut i64,
    buf_row_t: *mut i64,
    state_t: *mut i64,
) {
    if k < 2 || k > MERGE_MAX_K {
        return;
    }
    unsafe {
        let mut ptrs0 = [core::mem::MaybeUninit::<*const u8>::uninit(); MERGE_MAX_K];
        let mut is32_0 = [core::mem::MaybeUninit::<u8>::uninit(); MERGE_MAX_K];
        let mut ptrs1 = [core::mem::MaybeUninit::<*const u8>::uninit(); MERGE_MAX_K];
        let mut is32_1 = [core::mem::MaybeUninit::<u8>::uninit(); MERGE_MAX_K];
        let mut pos = [core::mem::MaybeUninit::<usize>::uninit(); MERGE_MAX_K];
        let mut len = [core::mem::MaybeUninit::<usize>::uninit(); MERGE_MAX_K];
        let mut tree = [core::mem::MaybeUninit::<usize>::uninit(); MERGE_MAX_K];
        let mut cur_k0 = [core::mem::MaybeUninit::<i64>::uninit(); MERGE_MAX_K];
        let mut cur_k1 = [core::mem::MaybeUninit::<i64>::uninit(); MERGE_MAX_K];
        let mut alive = [core::mem::MaybeUninit::<bool>::uninit(); MERGE_MAX_K];

        for i in 0..k {
            ptrs0.get_unchecked_mut(i).write(*k0_ptrs_in.add(i));
            is32_0.get_unchecked_mut(i).write(*k0_is32_in.add(i));
            ptrs1.get_unchecked_mut(i).write(*k1_ptrs_in.add(i));
            is32_1.get_unchecked_mut(i).write(*k1_is32_in.add(i));
            pos.get_unchecked_mut(i)
                .write(untag_i64(*src_pos_t.add(i)) as usize);
            len.get_unchecked_mut(i)
                .write(untag_i64(*src_len_t.add(i)) as usize);
            tree.get_unchecked_mut(i)
                .write(untag_i64(*tree_t.add(i)) as usize);
            let al = untag_i64(*alive_t.add(i)) != 0;
            alive.get_unchecked_mut(i).write(al);
            if al {
                cur_k0
                    .get_unchecked_mut(i)
                    .write(untag_i64(*cur_k0_t.add(i)));
                cur_k1
                    .get_unchecked_mut(i)
                    .write(untag_i64(*cur_k1_t.add(i)));
            } else {
                cur_k0.get_unchecked_mut(i).write(i64::MAX);
                cur_k1.get_unchecked_mut(i).write(0);
            }
        }

        let w0 = untag_i64(*state_t.add(0)) as usize;
        let bn0 = untag_i64(*state_t.add(1)) as usize;
        let bsrc0 = untag_i64(*state_t.add(2));
        let stop_on_tie = (k0_mode & 4) != 0;
        let m0 = k0_mode & 3;

        let (w, bn, bsrc, rnode) = match (stop_on_tie, m0, k1_mode) {
            (false, 0, 0) => merge_drain2_impl::<0, 0, false>(
                k,
                batch_size,
                &ptrs0,
                &is32_0,
                &ptrs1,
                &is32_1,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                &mut cur_k1,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (false, 0, 1) => merge_drain2_impl::<0, 1, false>(
                k,
                batch_size,
                &ptrs0,
                &is32_0,
                &ptrs1,
                &is32_1,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                &mut cur_k1,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (false, 1, 1) => merge_drain2_impl::<1, 1, false>(
                k,
                batch_size,
                &ptrs0,
                &is32_0,
                &ptrs1,
                &is32_1,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                &mut cur_k1,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (false, _, _) => merge_drain2_impl::<2, 2, false>(
                k,
                batch_size,
                &ptrs0,
                &is32_0,
                &ptrs1,
                &is32_1,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                &mut cur_k1,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (true, 0, 0) => merge_drain2_impl::<0, 0, true>(
                k,
                batch_size,
                &ptrs0,
                &is32_0,
                &ptrs1,
                &is32_1,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                &mut cur_k1,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (true, 0, 1) => merge_drain2_impl::<0, 1, true>(
                k,
                batch_size,
                &ptrs0,
                &is32_0,
                &ptrs1,
                &is32_1,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                &mut cur_k1,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (true, 1, 1) => merge_drain2_impl::<1, 1, true>(
                k,
                batch_size,
                &ptrs0,
                &is32_0,
                &ptrs1,
                &is32_1,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                &mut cur_k1,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
            (true, _, _) => merge_drain2_impl::<2, 2, true>(
                k,
                batch_size,
                &ptrs0,
                &is32_0,
                &ptrs1,
                &is32_1,
                &mut pos,
                &len,
                &alive,
                &mut tree,
                &mut cur_k0,
                &mut cur_k1,
                buf_src_t,
                buf_row_t,
                w0,
                bn0,
                bsrc0,
            ),
        };

        for i in 0..k {
            *src_pos_t.add(i) = tag_i64(pos.get_unchecked(i).assume_init() as i64);
            *tree_t.add(i) = tag_i64(tree.get_unchecked(i).assume_init() as i64);
            if alive.get_unchecked(i).assume_init() {
                *cur_k0_t.add(i) = tag_i64(cur_k0.get_unchecked(i).assume_init());
                *cur_k1_t.add(i) = tag_i64(cur_k1.get_unchecked(i).assume_init());
            }
        }
        *state_t.add(0) = tag_i64(w as i64);
        *state_t.add(1) = tag_i64(bn as i64);
        *state_t.add(2) = tag_i64(bsrc);
        if stop_on_tie {
            *state_t.add(3) = tag_i64(rnode as i64);
        }
    }
}

// ---- Permutation normalization (i64 / i32 -> unsigned u64 + bit width) ----

#[inline(always)]
fn norm_bit_width(x: u64) -> i64 {
    if x == 0 {
        0
    } else {
        (64 - x.leading_zeros()) as i64
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn normalize_i64_dense_avx2(src: &[i64], dst: &mut [u64]) -> Option<i64> {
    use core::arch::x86_64::*;
    let n = src.len();
    unsafe {
        let mut vmin = _mm256_set1_epi64x(i64::MAX);
        let mut vmax = _mm256_set1_epi64x(i64::MIN);
        let mut bad = _mm256_setzero_si256();
        let bit62 = _mm256_set1_epi64x(1i64 << 62);
        let mut i = 0usize;
        let ptr = src.as_ptr();
        while i + 4 <= n {
            let v = _mm256_loadu_si256(ptr.add(i) as *const __m256i);
            let shifted = _mm256_srli_epi64(v, 1);
            let diff = _mm256_and_si256(_mm256_xor_si256(v, shifted), bit62);
            bad = _mm256_or_si256(bad, diff);
            let lt = _mm256_cmpgt_epi64(vmin, v);
            vmin = _mm256_blendv_epi8(vmin, v, lt);
            let gt = _mm256_cmpgt_epi64(v, vmax);
            vmax = _mm256_blendv_epi8(vmax, v, gt);
            i += 4;
        }
        if _mm256_testz_si256(bad, bad) == 0 {
            return None;
        }
        let mut mins = [0i64; 4];
        let mut maxs = [0i64; 4];
        _mm256_storeu_si256(mins.as_mut_ptr() as *mut __m256i, vmin);
        _mm256_storeu_si256(maxs.as_mut_ptr() as *mut __m256i, vmax);
        let mut mn = mins[0].min(mins[1]).min(mins[2]).min(mins[3]);
        let mut mx = maxs[0].max(maxs[1]).max(maxs[2]).max(maxs[3]);
        while i < n {
            let raw = *ptr.add(i);
            let v = to_ocaml_int(raw);
            if v != raw {
                return None;
            }
            if v < mn {
                mn = v;
            }
            if v > mx {
                mx = v;
            }
            i += 1;
        }
        let vbase = _mm256_set1_epi64x(mn);
        let dptr = dst.as_mut_ptr();
        let mut j = 0usize;
        while j + 4 <= n {
            let v = _mm256_loadu_si256(ptr.add(j) as *const __m256i);
            let out = _mm256_sub_epi64(v, vbase);
            _mm256_storeu_si256(dptr.add(j) as *mut __m256i, out);
            j += 4;
        }
        let base_u = mn as u64;
        while j < n {
            *dptr.add(j) = (*ptr.add(j) as u64).wrapping_sub(base_u);
            j += 1;
        }
        Some(norm_bit_width((mx as u64).wrapping_sub(base_u)))
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_normalize_i64(
    src_ptr: *const i64,
    valid_ptr: *const u8,
    len: usize,
    dst_ptr: *mut u64,
) -> i64 {
    if len == 0 {
        return 0;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst_ptr, len) };
    if valid_ptr.is_null() {
        #[cfg(target_arch = "x86_64")]
        {
            if len >= 8 && std::arch::is_x86_feature_detected!("avx2") {
                if let Some(w) = unsafe { normalize_i64_dense_avx2(src, dst) } {
                    return w;
                }
            }
        }
        let mut mn = to_ocaml_int(src[0]);
        let mut mx = mn;
        for i in 1..len {
            let v = to_ocaml_int(unsafe { *src.get_unchecked(i) });
            if v < mn {
                mn = v;
            }
            if v > mx {
                mx = v;
            }
        }
        let base = mn as u64;
        for i in 0..len {
            let v = to_ocaml_int(unsafe { *src.get_unchecked(i) }) as u64;
            unsafe { *dst.get_unchecked_mut(i) = v.wrapping_sub(base) };
        }
        norm_bit_width((mx as u64).wrapping_sub(base))
    } else {
        let valid = unsafe { std::slice::from_raw_parts(valid_ptr, len) };
        let mut mn = i64::MAX;
        let mut mx = i64::MIN;
        let mut any = false;
        for i in 0..len {
            if unsafe { *valid.get_unchecked(i) } != 0 {
                let v = to_ocaml_int(unsafe { *src.get_unchecked(i) });
                any = true;
                if v < mn {
                    mn = v;
                }
                if v > mx {
                    mx = v;
                }
            }
        }
        if !any {
            dst.fill(0);
            return 0;
        }
        let base = mn as u64;
        for i in 0..len {
            let out = if unsafe { *valid.get_unchecked(i) } != 0 {
                (to_ocaml_int(unsafe { *src.get_unchecked(i) }) as u64)
                    .wrapping_sub(base)
                    .wrapping_add(1)
            } else {
                0
            };
            unsafe { *dst.get_unchecked_mut(i) = out };
        }
        norm_bit_width((mx as u64).wrapping_sub(base).wrapping_add(1))
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn normalize_i32_dense_avx2(src: &[i32], dst: &mut [u64]) -> i64 {
    use core::arch::x86_64::*;
    let n = src.len();
    unsafe {
        let mut vmin = _mm256_set1_epi32(i32::MAX);
        let mut vmax = _mm256_set1_epi32(i32::MIN);
        let ptr = src.as_ptr();
        let mut i = 0usize;
        while i + 8 <= n {
            let v = _mm256_loadu_si256(ptr.add(i) as *const __m256i);
            vmin = _mm256_min_epi32(vmin, v);
            vmax = _mm256_max_epi32(vmax, v);
            i += 8;
        }
        let mut mins = [0i32; 8];
        let mut maxs = [0i32; 8];
        _mm256_storeu_si256(mins.as_mut_ptr() as *mut __m256i, vmin);
        _mm256_storeu_si256(maxs.as_mut_ptr() as *mut __m256i, vmax);
        let mut mn = mins[0];
        let mut mx = maxs[0];
        for k in 1..8 {
            if mins[k] < mn {
                mn = mins[k];
            }
            if maxs[k] > mx {
                mx = maxs[k];
            }
        }
        while i < n {
            let v = *ptr.add(i);
            if v < mn {
                mn = v;
            }
            if v > mx {
                mx = v;
            }
            i += 1;
        }
        let vbase = _mm256_set1_epi64x(mn as i64);
        let dptr = dst.as_mut_ptr();
        let mut j = 0usize;
        while j + 8 <= n {
            let lo32 = _mm_loadu_si128(ptr.add(j) as *const __m128i);
            let hi32 = _mm_loadu_si128(ptr.add(j + 4) as *const __m128i);
            let lo64 = _mm256_sub_epi64(_mm256_cvtepi32_epi64(lo32), vbase);
            let hi64 = _mm256_sub_epi64(_mm256_cvtepi32_epi64(hi32), vbase);
            _mm256_storeu_si256(dptr.add(j) as *mut __m256i, lo64);
            _mm256_storeu_si256(dptr.add(j + 4) as *mut __m256i, hi64);
            j += 8;
        }
        let base_u = (mn as i64) as u64;
        while j < n {
            *dptr.add(j) = ((*ptr.add(j) as i64) as u64).wrapping_sub(base_u);
            j += 1;
        }
        norm_bit_width(((mx as i64) as u64).wrapping_sub(base_u))
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_normalize_i32(
    src_ptr: *const i32,
    valid_ptr: *const u8,
    len: usize,
    dst_ptr: *mut u64,
) -> i64 {
    if len == 0 {
        return 0;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst_ptr, len) };
    if valid_ptr.is_null() {
        #[cfg(target_arch = "x86_64")]
        {
            if len >= 8 && std::arch::is_x86_feature_detected!("avx2") {
                return unsafe { normalize_i32_dense_avx2(src, dst) };
            }
        }
        let mut mn = src[0];
        let mut mx = mn;
        for i in 1..len {
            let v = unsafe { *src.get_unchecked(i) };
            if v < mn {
                mn = v;
            }
            if v > mx {
                mx = v;
            }
        }
        let base = (mn as i64) as u64;
        for i in 0..len {
            let v = (unsafe { *src.get_unchecked(i) } as i64) as u64;
            unsafe { *dst.get_unchecked_mut(i) = v.wrapping_sub(base) };
        }
        norm_bit_width(((mx as i64) as u64).wrapping_sub(base))
    } else {
        let valid = unsafe { std::slice::from_raw_parts(valid_ptr, len) };
        let mut mn = i32::MAX;
        let mut mx = i32::MIN;
        let mut any = false;
        for i in 0..len {
            if unsafe { *valid.get_unchecked(i) } != 0 {
                let v = unsafe { *src.get_unchecked(i) };
                any = true;
                if v < mn {
                    mn = v;
                }
                if v > mx {
                    mx = v;
                }
            }
        }
        if !any {
            dst.fill(0);
            return 0;
        }
        let base = (mn as i64) as u64;
        for i in 0..len {
            let out = if unsafe { *valid.get_unchecked(i) } != 0 {
                ((unsafe { *src.get_unchecked(i) } as i64) as u64)
                    .wrapping_sub(base)
                    .wrapping_add(1)
            } else {
                0
            };
            unsafe { *dst.get_unchecked_mut(i) = out };
        }
        norm_bit_width(((mx as i64) as u64).wrapping_sub(base).wrapping_add(1))
    }
}

// ---- Keys.run_starts (AVX2 i64 & i32 -> OCaml tagged int array) ----

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn run_starts_i32_avx2(src: &[i32], out_t: *mut i64) -> usize {
    use core::arch::x86_64::*;
    let n = src.len();
    unsafe {
        *out_t = tag_i64(0);
        let mut count = 1usize;
        let ptr = src.as_ptr();
        let mut i = 1usize;
        while i + 8 <= n {
            let cur = _mm256_loadu_si256(ptr.add(i) as *const __m256i);
            let prev = _mm256_loadu_si256(ptr.add(i - 1) as *const __m256i);
            let eq = _mm256_cmpeq_epi32(cur, prev);
            let mask = _mm256_movemask_ps(_mm256_castsi256_ps(eq)) as u32;
            let mut neq = (!mask) & 0xff;
            while neq != 0 {
                let tz = neq.trailing_zeros() as usize;
                *out_t.add(count) = tag_i64((i + tz) as i64);
                count += 1;
                neq &= neq - 1;
            }
            i += 8;
        }
        while i < n {
            if *ptr.add(i) != *ptr.add(i - 1) {
                *out_t.add(count) = tag_i64(i as i64);
                count += 1;
            }
            i += 1;
        }
        count
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_run_starts_i32(
    src_ptr: *const i32,
    len: usize,
    out_t: *mut i64,
) -> usize {
    if len == 0 {
        return 0;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    #[cfg(target_arch = "x86_64")]
    {
        if len >= 16 && std::arch::is_x86_feature_detected!("avx2") {
            return unsafe { run_starts_i32_avx2(src, out_t) };
        }
    }
    unsafe {
        *out_t = tag_i64(0);
        let mut count = 1usize;
        for i in 1..len {
            if *src.get_unchecked(i) != *src.get_unchecked(i - 1) {
                *out_t.add(count) = tag_i64(i as i64);
                count += 1;
            }
        }
        count
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn run_starts_i64_avx2(src: &[i64], out_t: *mut i64) -> usize {
    use core::arch::x86_64::*;
    let n = src.len();
    unsafe {
        *out_t = tag_i64(0);
        let mut count = 1usize;
        let ptr = src.as_ptr();
        let mut i = 1usize;
        while i + 4 <= n {
            let cur = _mm256_loadu_si256(ptr.add(i) as *const __m256i);
            let prev = _mm256_loadu_si256(ptr.add(i - 1) as *const __m256i);
            let eq = _mm256_cmpeq_epi64(cur, prev);
            let mask = _mm256_movemask_pd(_mm256_castsi256_pd(eq)) as u32;
            let mut neq = (!mask) & 0xf;
            while neq != 0 {
                let tz = neq.trailing_zeros() as usize;
                *out_t.add(count) = tag_i64((i + tz) as i64);
                count += 1;
                neq &= neq - 1;
            }
            i += 4;
        }
        while i < n {
            if *ptr.add(i) != *ptr.add(i - 1) {
                *out_t.add(count) = tag_i64(i as i64);
                count += 1;
            }
            i += 1;
        }
        count
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_run_starts_i64(
    src_ptr: *const i64,
    len: usize,
    out_t: *mut i64,
) -> usize {
    if len == 0 {
        return 0;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    #[cfg(target_arch = "x86_64")]
    {
        if len >= 8 && std::arch::is_x86_feature_detected!("avx2") {
            return unsafe { run_starts_i64_avx2(src, out_t) };
        }
    }
    unsafe {
        *out_t = tag_i64(0);
        let mut count = 1usize;
        for i in 1..len {
            if *src.get_unchecked(i) != *src.get_unchecked(i - 1) {
                *out_t.add(count) = tag_i64(i as i64);
                count += 1;
            }
        }
        count
    }
}

// ---- Builder.append helpers: shift_offsets_i64 & widen_i32_to_i64 ----

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn shift_offsets_i64_avx2(src: *const i64, dst: *mut i64, len: usize, shift: i64) {
    use core::arch::x86_64::*;
    unsafe {
        let vshift = _mm256_set1_epi64x(shift);
        let mut i = 0usize;
        while i + 4 <= len {
            let v = _mm256_loadu_si256(src.add(i) as *const __m256i);
            let out = _mm256_add_epi64(v, vshift);
            _mm256_storeu_si256(dst.add(i) as *mut __m256i, out);
            i += 4;
        }
        while i < len {
            *dst.add(i) = (*src.add(i)).wrapping_add(shift);
            i += 1;
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_shift_offsets_i64(
    src: *const i64,
    dst: *mut i64,
    len: usize,
    shift: i64,
) {
    if len == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    {
        if len >= 8 && std::arch::is_x86_feature_detected!("avx2") {
            unsafe { shift_offsets_i64_avx2(src, dst, len, shift) };
            return;
        }
    }
    unsafe {
        for i in 0..len {
            *dst.add(i) = (*src.add(i)).wrapping_add(shift);
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn widen_i32_to_i64_avx2(src: *const i32, dst: *mut i64, len: usize) {
    use core::arch::x86_64::*;
    unsafe {
        let mut i = 0usize;
        while i + 8 <= len {
            let lo = _mm_loadu_si128(src.add(i) as *const __m128i);
            let hi = _mm_loadu_si128(src.add(i + 4) as *const __m128i);
            _mm256_storeu_si256(dst.add(i) as *mut __m256i, _mm256_cvtepi32_epi64(lo));
            _mm256_storeu_si256(dst.add(i + 4) as *mut __m256i, _mm256_cvtepi32_epi64(hi));
            i += 8;
        }
        while i < len {
            *dst.add(i) = *src.add(i) as i64;
            i += 1;
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_widen_i32_to_i64(src: *const i32, dst: *mut i64, len: usize) {
    if len == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    {
        if len >= 8 && std::arch::is_x86_feature_detected!("avx2") {
            unsafe { widen_i32_to_i64_avx2(src, dst, len) };
            return;
        }
    }
    unsafe {
        for i in 0..len {
            *dst.add(i) = *src.add(i) as i64;
        }
    }
}

struct RiceScratch {
    unary: Vec<u8>,
    blocks: Vec<u8>,
    esc: Vec<u8>,
    out: Vec<u8>,
}

impl RiceScratch {
    fn new() -> Self {
        Self {
            unary: Vec::new(),
            blocks: Vec::new(),
            esc: Vec::new(),
            out: Vec::new(),
        }
    }
}

thread_local! {
    static RICE_SCRATCH: std::cell::RefCell<RiceScratch> =
        std::cell::RefCell::new(RiceScratch::new());
}

#[inline(always)]
fn rice_bit_len32(v: u32) -> usize {
    (32 - v.leading_zeros()) as usize
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn rice_load_block_32_avx2(
    src_tagged: *const i64,
    blk: &mut [u32; 32],
) -> (u32, u32, bool, usize) {
    use std::arch::x86_64::*;
    let sign_mask = _mm256_set1_epi64x(i64::MIN);
    let bias_i32 = _mm256_set1_epi64x(0x8000_0000i64);
    let hi32_mask = _mm256_set1_epi64x(-0x1_0000_0000i64);
    let perm_idx = _mm256_setr_epi32(0, 2, 4, 6, 1, 3, 5, 7);
    let p = src_tagged as *const __m256i;
    let out_p = blk.as_mut_ptr() as *mut __m256i;

    let mut bad_v = _mm256_setzero_si256();
    macro_rules! load_group {
        ($g:expr) => {{
            let v0 = unsafe { _mm256_loadu_si256(p.add(2 * $g)) };
            let v1 = unsafe { _mm256_loadu_si256(p.add(2 * $g + 1)) };
            let d0 = _mm256_or_si256(_mm256_srli_epi64::<1>(v0), _mm256_and_si256(v0, sign_mask));
            let d1 = _mm256_or_si256(_mm256_srli_epi64::<1>(v1), _mm256_and_si256(v1, sign_mask));
            bad_v = _mm256_or_si256(
                bad_v,
                _mm256_and_si256(_mm256_add_epi64(d0, bias_i32), hi32_mask),
            );
            bad_v = _mm256_or_si256(
                bad_v,
                _mm256_and_si256(_mm256_add_epi64(d1, bias_i32), hi32_mask),
            );
            let blended = _mm256_blend_epi32::<0xAA>(d0, _mm256_slli_epi64::<32>(d1));
            let x32 = _mm256_permutevar8x32_epi32(blended, perm_idx);
            let z = _mm256_xor_si256(_mm256_slli_epi32::<1>(x32), _mm256_srai_epi32::<31>(x32));
            unsafe { _mm256_storeu_si256(out_p.add($g), z) };
            z
        }};
    }
    let mut z0 = load_group!(0);
    let mut z1 = load_group!(1);
    let mut z2 = load_group!(2);
    let mut z3 = load_group!(3);

    let bad = _mm256_testz_si256(bad_v, bad_v) == 0;
    let o_v = _mm256_or_si256(_mm256_or_si256(z0, z1), _mm256_or_si256(z2, z3));
    let o128 = _mm_or_si128(
        _mm256_castsi256_si128(o_v),
        _mm256_extracti128_si256::<1>(o_v),
    );
    let o64 = _mm_or_si128(o128, _mm_srli_si128::<8>(o128));
    let o32 = _mm_or_si128(o64, _mm_srli_si128::<4>(o64));
    let o = _mm_cvtsi128_si32(o32) as u32;
    if o == 0 {
        return (0, 0, bad, 0);
    }
    // Small-value fast path (o < 16 => w <= 4, zero escapes for every k in 0..=w):
    // evaluate all k = 0..=w directly in YMM registers, avoiding cnt/suf histogram work.
    if o < 16 {
        let w = rice_bit_len32(o);
        let mut best = 0usize;
        let mut best_bits = u32::MAX;
        let mut k = 0usize;
        loop {
            let sum = _mm256_add_epi32(_mm256_add_epi32(z0, z1), _mm256_add_epi32(z2, z3));
            let s128 = _mm_add_epi32(
                _mm256_castsi256_si128(sum),
                _mm256_extracti128_si256::<1>(sum),
            );
            let s64 = _mm_add_epi32(s128, _mm_srli_si128::<8>(s128));
            let s32 = _mm_add_epi32(s64, _mm_srli_si128::<4>(s64));
            let qsum = _mm_cvtsi128_si32(s32) as u32;
            let bits = (32 * k + 32) as u32 + qsum;
            if bits < best_bits {
                best_bits = bits;
                best = k;
            }
            if k == w {
                break;
            }
            z0 = _mm256_srli_epi32::<1>(z0);
            z1 = _mm256_srli_epi32::<1>(z1);
            z2 = _mm256_srli_epi32::<1>(z2);
            z3 = _mm256_srli_epi32::<1>(z3);
            k += 1;
        }
        return (o, 0, bad, best);
    }
    let sum_v = _mm256_add_epi32(
        _mm256_add_epi32(_mm256_srli_epi32::<5>(z0), _mm256_srli_epi32::<5>(z1)),
        _mm256_add_epi32(_mm256_srli_epi32::<5>(z2), _mm256_srli_epi32::<5>(z3)),
    );
    let s128 = _mm_add_epi32(
        _mm256_castsi256_si128(sum_v),
        _mm256_extracti128_si256::<1>(sum_v),
    );
    let s64 = _mm_add_epi32(s128, _mm_srli_si128::<8>(s128));
    let s32 = _mm_add_epi32(s64, _mm_srli_si128::<4>(s64));
    let sum = _mm_cvtsi128_si32(s32) as u32;
    (o, sum, bad, usize::MAX)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn rice_qsum_32_avx2(blk: &[u32; 32], sh: i32) -> u32 {
    use std::arch::x86_64::*;
    let s = _mm_cvtsi32_si128(sh);
    let p = blk.as_ptr() as *const __m256i;
    let v0 = _mm256_srl_epi32(unsafe { _mm256_loadu_si256(p) }, s);
    let v1 = _mm256_srl_epi32(unsafe { _mm256_loadu_si256(p.add(1)) }, s);
    let v2 = _mm256_srl_epi32(unsafe { _mm256_loadu_si256(p.add(2)) }, s);
    let v3 = _mm256_srl_epi32(unsafe { _mm256_loadu_si256(p.add(3)) }, s);
    let sum = _mm256_add_epi32(_mm256_add_epi32(v0, v1), _mm256_add_epi32(v2, v3));
    let hi = _mm256_extracti128_si256::<1>(sum);
    let lo = _mm256_castsi256_si128(sum);
    let s128 = _mm_add_epi32(lo, hi);
    let s64 = _mm_add_epi32(s128, _mm_srli_si128::<8>(s128));
    let s32 = _mm_add_epi32(s64, _mm_srli_si128::<4>(s64));
    _mm_cvtsi128_si32(s32) as u32
}

#[inline(always)]
fn rice_cost_no_esc(blk: &[u32; 32], m: usize, k: usize, use_avx2: bool) -> u32 {
    let mut qsum = 0u32;
    let sh = k as u32;
    if m == 32 {
        #[cfg(target_arch = "x86_64")]
        if use_avx2 {
            qsum = unsafe { rice_qsum_32_avx2(blk, sh as i32) };
            return (((m * k + 7) & !7) + m) as u32 + qsum;
        }
        for i in 0..32 {
            qsum += blk[i] >> sh;
        }
    } else {
        for i in 0..m {
            qsum += blk[i] >> sh;
        }
    }
    (((m * k + 7) & !7) + m) as u32 + qsum
}

#[inline(always)]
fn rice_cost(blk: &[u32; 32], m: usize, o: u32, k: usize, limit: u32, use_avx2: bool) -> u32 {
    if k >= 32 {
        return (((m * k + 7) & !7) + m) as u32;
    }
    if (o >> k) < 16 {
        return rice_cost_no_esc(blk, m, k, use_avx2);
    }
    let mut bits = ((m * k + 7) & !7) as u32;
    let mut i = 0usize;
    while i < m && bits <= limit {
        let q = blk[i] >> k;
        bits += if q < 16 {
            q + 1
        } else {
            23 + rice_bit_len32(q - 16) as u32
        };
        i += 1;
    }
    bits
}

#[inline(always)]
fn rice_choose_k(
    blk: &[u32; 32],
    m: usize,
    o: u32,
    sum: u32,
    cnt: &[u32; 38],
    use_avx2: bool,
) -> usize {
    let w = rice_bit_len32(o);
    if w == 0 {
        return 0;
    }
    let mut suf = [0u32; 38];
    if w >= 5 {
        let mut s = 0u32;
        let mut b = w;
        while b >= 5 {
            s += cnt[b];
            suf[b] = s;
            b -= 1;
        }
    }
    let guess = w.min(rice_bit_len32(sum));
    let mut best = guess;
    let mut best_bits = rice_cost(blk, m, o, guess, u32::MAX, use_avx2);

    let try_k = |k: usize, best: &mut usize, best_bits: &mut u32| {
        let limit = if k < *best {
            *best_bits
        } else {
            *best_bits - 1
        };
        let rem_bits = ((m * k + 7) & !7) as u32;
        let lb = rem_bits
            + (m as u32)
            + cnt[k + 1]
            + (cnt[k + 2] << 1)
            + (cnt[k + 3] << 2)
            + (cnt[k + 4] << 3)
            + 22 * suf[k + 5];
        if lb <= limit {
            let c = if k + 1 >= w {
                lb
            } else {
                rice_cost(blk, m, o, k, limit, use_avx2)
            };
            if c <= limit {
                *best = k;
                *best_bits = c;
            }
        }
    };

    if guess > 0 {
        try_k(guess - 1, &mut best, &mut best_bits);
    }
    if guess < w {
        try_k(guess + 1, &mut best, &mut best_bits);
    }
    let mut k = 0usize;
    while k <= w {
        if k > best && (((m * k + 7) & !7) + m) as u32 >= best_bits {
            break;
        }
        if k != guess && k + 1 != guess && k != guess + 1 {
            try_k(k, &mut best, &mut best_bits);
        }
        k += 1;
    }
    best
}

#[inline(always)]
fn rice_flush_bits(buf: &mut Vec<u8>, mut acc: u64, mut nbits: usize) {
    while nbits >= 8 {
        buf.push((acc & 0xff) as u8);
        acc >>= 8;
        nbits -= 8;
    }
    if nbits > 0 {
        buf.push(acc as u8);
    }
}

/// Encodes OCaml-tagged signed int32 values with zigzag + blocked Rice32 into thread-local
/// scratch, bit-exact with `Map_format.Rice32.encode_zigzag`.
/// Returns byte length on success (`*out_ptr` points to the encoded bytes valid until the
/// next call on this thread), or `-2` if any value is outside `i32::MIN ..= i32::MAX`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_rice32_encode_zigzag(
    src_tagged: *const i64,
    len: usize,
    out_ptr: *mut *const u8,
) -> isize {
    RICE_SCRATCH.with(|cell| {
        let mut sc = cell.borrow_mut();
        sc.unary.clear();
        sc.blocks.clear();
        sc.esc.clear();
        sc.out.clear();

        if len > 0 {
            sc.unary.reserve((len / 2) + 80);
            sc.blocks.reserve((len * 2) + 144);
        }

        #[cfg(target_arch = "x86_64")]
        let use_avx2 = std::arch::is_x86_feature_detected!("avx2");
        #[cfg(not(target_arch = "x86_64"))]
        let use_avx2 = false;

        let mut u_acc: u64 = 0;
        let mut u_bits: usize = 0;
        let mut e_acc: u64 = 0;
        let mut e_bits: usize = 0;

        let mut blk = [0u32; 32];
        let mut first = 0usize;
        while first < len {
            let m = 32usize.min(len - first);
            let mut o: u32 = 0;
            let k = if m == 32 && use_avx2 {
                #[cfg(target_arch = "x86_64")]
                let (o_v, sum_v, bad, k_fast) =
                    unsafe { rice_load_block_32_avx2(src_tagged.add(first), &mut blk) };
                #[cfg(not(target_arch = "x86_64"))]
                let (o_v, sum_v, bad, k_fast) = (0u32, 0u32, false, usize::MAX);
                if bad {
                    return -2;
                }
                o = o_v;
                if k_fast != usize::MAX {
                    k_fast
                } else {
                    let mut cnt = [0u32; 38];
                    let mut j = 0usize;
                    while j < 32 {
                        cnt[rice_bit_len32(blk[j])] += 1;
                        cnt[rice_bit_len32(blk[j + 1])] += 1;
                        cnt[rice_bit_len32(blk[j + 2])] += 1;
                        cnt[rice_bit_len32(blk[j + 3])] += 1;
                        j += 4;
                    }
                    rice_choose_k(&blk, 32, o, sum_v, &cnt, true)
                }
            } else {
                let mut sum: u32 = 0;
                let mut cnt = [0u32; 38];
                let mut bad: i64 = 0;
                for j in 0..m {
                    let d = unsafe { *src_tagged.add(first + j) } >> 1;
                    bad |= d ^ ((d as i32) as i64);
                    let z = ((d << 1) ^ (d >> 31)) as u32;
                    blk[j] = z;
                    o |= z;
                    sum += z >> 5;
                    cnt[rice_bit_len32(z)] += 1;
                }
                if bad != 0 {
                    return -2;
                }
                if o == 0 {
                    0
                } else {
                    rice_choose_k(&blk, m, o, sum, &cnt, use_avx2)
                }
            };

            // Reserve exact per-block upper bounds (+8 bytes for branchless u64 writes).
            sc.unary.reserve(88);
            sc.blocks.reserve(148);
            let mut u_len = sc.unary.len();
            let u_ptr = sc.unary.as_mut_ptr();
            let mut b_len = sc.blocks.len();
            let b_ptr = sc.blocks.as_mut_ptr();
            unsafe {
                *b_ptr.add(b_len) = k as u8;
            }
            b_len += 1;

            if k == 0 {
                if o == 0 {
                    let ones = if m == 32 {
                        0xffff_ffffu64
                    } else {
                        (1u64 << m) - 1
                    };
                    u_acc |= ones << u_bits;
                    u_bits += m;
                    unsafe {
                        (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                    }
                    let adv = u_bits >> 3;
                    u_len += adv;
                    u_acc >>= adv << 3;
                    u_bits &= 7;
                } else if o < 16 {
                    if m == 32 && o <= 7 {
                        let mut j = 0usize;
                        while j < 32 {
                            let c0 = blk[j] as usize;
                            u_acc |= 1u64 << (u_bits + c0);
                            u_bits += c0 + 1;
                            let c1 = blk[j + 1] as usize;
                            u_acc |= 1u64 << (u_bits + c1);
                            u_bits += c1 + 1;
                            let c2 = blk[j + 2] as usize;
                            u_acc |= 1u64 << (u_bits + c2);
                            u_bits += c2 + 1;
                            let c3 = blk[j + 3] as usize;
                            u_acc |= 1u64 << (u_bits + c3);
                            u_bits += c3 + 1;
                            unsafe {
                                (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                            }
                            let adv = u_bits >> 3;
                            u_len += adv;
                            u_acc >>= adv << 3;
                            u_bits &= 7;
                            j += 4;
                        }
                    } else if m == 32 {
                        let mut j = 0usize;
                        while j < 32 {
                            let c0 = blk[j] as usize;
                            u_acc |= 1u64 << (u_bits + c0);
                            u_bits += c0 + 1;
                            let c1 = blk[j + 1] as usize;
                            u_acc |= 1u64 << (u_bits + c1);
                            u_bits += c1 + 1;
                            unsafe {
                                (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                            }
                            let adv = u_bits >> 3;
                            u_len += adv;
                            u_acc >>= adv << 3;
                            u_bits &= 7;
                            j += 2;
                        }
                    } else {
                        for j in 0..m {
                            let c = blk[j] as usize;
                            u_acc |= 1u64 << (u_bits + c);
                            u_bits += c + 1;
                            unsafe {
                                (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                            }
                            let adv = u_bits >> 3;
                            u_len += adv;
                            u_acc >>= adv << 3;
                            u_bits &= 7;
                        }
                    }
                } else {
                    for j in 0..m {
                        let q = blk[j];
                        let c = q.min(16) as usize;
                        u_acc |= 1u64 << (u_bits + c);
                        u_bits += c + 1;
                        unsafe {
                            (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                        }
                        let adv = u_bits >> 3;
                        u_len += adv;
                        u_acc >>= adv << 3;
                        u_bits &= 7;
                        if q >= 16 {
                            let d = q - 16;
                            let l = rice_bit_len32(d);
                            e_acc |= (l as u64) << e_bits;
                            e_bits += 6;
                            if e_bits >= 32 {
                                sc.esc.extend_from_slice(&(e_acc as u32).to_le_bytes());
                                e_acc >>= 32;
                                e_bits -= 32;
                            }
                            if l > 0 {
                                e_acc |= (d as u64) << e_bits;
                                e_bits += l;
                                if e_bits >= 32 {
                                    sc.esc.extend_from_slice(&(e_acc as u32).to_le_bytes());
                                    e_acc >>= 32;
                                    e_bits -= 32;
                                }
                            }
                        }
                    }
                }
            } else if k == 32 {
                // Every q = 0: emit m one-bits to unary and raw u32s to blocks.
                let ones = if m == 32 {
                    0xffff_ffffu64
                } else {
                    (1u64 << m) - 1
                };
                u_acc |= ones << u_bits;
                u_bits += m;
                unsafe {
                    (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                }
                let adv = u_bits >> 3;
                u_len += adv;
                u_acc >>= adv << 3;
                u_bits &= 7;
                for j in 0..m {
                    unsafe {
                        (b_ptr.add(b_len) as *mut u32).write_unaligned(blk[j].to_le());
                    }
                    b_len += 4;
                }
            } else {
                let mask: u64 = (1u64 << k) - 1;
                let mut b_acc: u64 = 0;
                let mut b_bits: usize = 0;
                if (o >> k) < 16 {
                    if m == 32 && k <= 14 && (o >> k) <= 7 {
                        let mut j = 0usize;
                        while j < 32 {
                            let v0 = blk[j];
                            let v1 = blk[j + 1];
                            let v2 = blk[j + 2];
                            let v3 = blk[j + 3];
                            let c0 = (v0 >> k) as usize;
                            let c1 = (v1 >> k) as usize;
                            let c2 = (v2 >> k) as usize;
                            let c3 = (v3 >> k) as usize;
                            let r0 = (v0 as u64) & mask;
                            let r1 = (v1 as u64) & mask;
                            let r2 = (v2 as u64) & mask;
                            let r3 = (v3 as u64) & mask;
                            let packed = r0 | (r1 << k) | (r2 << (2 * k)) | (r3 << (3 * k));
                            b_acc |= packed << b_bits;
                            b_bits += 4 * k;
                            unsafe {
                                (b_ptr.add(b_len) as *mut u64).write_unaligned(b_acc.to_le());
                            }
                            let b_adv = b_bits >> 3;
                            b_len += b_adv;
                            b_acc >>= b_adv << 3;
                            b_bits &= 7;

                            u_acc |= 1u64 << (u_bits + c0);
                            u_bits += c0 + 1;
                            u_acc |= 1u64 << (u_bits + c1);
                            u_bits += c1 + 1;
                            u_acc |= 1u64 << (u_bits + c2);
                            u_bits += c2 + 1;
                            u_acc |= 1u64 << (u_bits + c3);
                            u_bits += c3 + 1;
                            unsafe {
                                (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                            }
                            let u_adv = u_bits >> 3;
                            u_len += u_adv;
                            u_acc >>= u_adv << 3;
                            u_bits &= 7;
                            j += 4;
                        }
                    } else if m == 32 && k <= 28 {
                        let mut j = 0usize;
                        while j < 32 {
                            let v0 = blk[j];
                            let v1 = blk[j + 1];
                            let c0 = (v0 >> k) as usize;
                            let c1 = (v1 >> k) as usize;
                            b_acc |= ((v0 as u64) & mask) << b_bits;
                            b_bits += k;
                            b_acc |= ((v1 as u64) & mask) << b_bits;
                            b_bits += k;
                            unsafe {
                                (b_ptr.add(b_len) as *mut u64).write_unaligned(b_acc.to_le());
                            }
                            let b_adv = b_bits >> 3;
                            b_len += b_adv;
                            b_acc >>= b_adv << 3;
                            b_bits &= 7;

                            u_acc |= 1u64 << (u_bits + c0);
                            u_bits += c0 + 1;
                            u_acc |= 1u64 << (u_bits + c1);
                            u_bits += c1 + 1;
                            unsafe {
                                (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                            }
                            let u_adv = u_bits >> 3;
                            u_len += u_adv;
                            u_acc >>= u_adv << 3;
                            u_bits &= 7;
                            j += 2;
                        }
                    } else {
                        for j in 0..m {
                            let v = blk[j];
                            let c = (v >> k) as usize;
                            b_acc |= ((v as u64) & mask) << b_bits;
                            b_bits += k;
                            unsafe {
                                (b_ptr.add(b_len) as *mut u64).write_unaligned(b_acc.to_le());
                            }
                            let b_adv = b_bits >> 3;
                            b_len += b_adv;
                            b_acc >>= b_adv << 3;
                            b_bits &= 7;

                            u_acc |= 1u64 << (u_bits + c);
                            u_bits += c + 1;
                            unsafe {
                                (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                            }
                            let u_adv = u_bits >> 3;
                            u_len += u_adv;
                            u_acc >>= u_adv << 3;
                            u_bits &= 7;
                        }
                    }
                } else {
                    for j in 0..m {
                        let v = blk[j];
                        let q = v >> k;
                        b_acc |= ((v as u64) & mask) << b_bits;
                        b_bits += k;
                        unsafe {
                            (b_ptr.add(b_len) as *mut u64).write_unaligned(b_acc.to_le());
                        }
                        let b_adv = b_bits >> 3;
                        b_len += b_adv;
                        b_acc >>= b_adv << 3;
                        b_bits &= 7;

                        let c = q.min(16) as usize;
                        u_acc |= 1u64 << (u_bits + c);
                        u_bits += c + 1;
                        unsafe {
                            (u_ptr.add(u_len) as *mut u64).write_unaligned(u_acc.to_le());
                        }
                        let u_adv = u_bits >> 3;
                        u_len += u_adv;
                        u_acc >>= u_adv << 3;
                        u_bits &= 7;
                        if q >= 16 {
                            let d = q - 16;
                            let l = rice_bit_len32(d);
                            e_acc |= (l as u64) << e_bits;
                            e_bits += 6;
                            if e_bits >= 32 {
                                sc.esc.extend_from_slice(&(e_acc as u32).to_le_bytes());
                                e_acc >>= 32;
                                e_bits -= 32;
                            }
                            if l > 0 {
                                e_acc |= (d as u64) << e_bits;
                                e_bits += l;
                                if e_bits >= 32 {
                                    sc.esc.extend_from_slice(&(e_acc as u32).to_le_bytes());
                                    e_acc >>= 32;
                                    e_bits -= 32;
                                }
                            }
                        }
                    }
                }
                if b_bits > 0 {
                    unsafe {
                        *b_ptr.add(b_len) = b_acc as u8;
                    }
                    b_len += 1;
                }
            }
            unsafe {
                sc.unary.set_len(u_len);
                sc.blocks.set_len(b_len);
            }
            first += m;
        }

        rice_flush_bits(&mut sc.unary, u_acc, u_bits);
        rice_flush_bits(&mut sc.esc, e_acc, e_bits);

        let ulen = sc.unary.len();
        let blen = sc.blocks.len();
        let elen = sc.esc.len();
        sc.out.reserve(10 + ulen + blen + elen);
        let mut u = ulen as u64;
        loop {
            let b = (u & 0x7f) as u8;
            u >>= 7;
            if u == 0 {
                sc.out.push(b);
                break;
            } else {
                sc.out.push(b | 0x80);
            }
        }
        let RiceScratch {
            unary,
            blocks,
            esc,
            out,
        } = &mut *sc;
        out.extend_from_slice(unary);
        out.extend_from_slice(blocks);
        out.extend_from_slice(esc);
        unsafe { *out_ptr = out.as_ptr() };
        out.len() as isize
    })
}

#[cfg(test)]
mod item234_tests {
    use super::*;

    #[test]
    fn test_checksum_v2_avx2_matches_scalar() {
        for len in [0usize, 1, 2, 7, 8, 9, 15, 16, 17, 63, 64, 65, 257] {
            let mut words = Vec::with_capacity(len);
            let mut s = 0x1234_5678_9abc_def0u64;
            for _ in 0..len {
                s = s
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                words.push(s);
            }
            let sc = checksum_v2_scalar(&words);
            let fn_res = unsafe { osmk_checksum_v2_i64(words.as_ptr(), len) };
            assert_eq!(sc, fn_res, "len={len}");
        }
    }

    #[test]
    fn test_normalize_i32_and_i64() {
        let a32: Vec<i32> = (-20..50).map(|x| x * 13 - 7).collect();
        let mut out32 = vec![0u64; a32.len()];
        let w32 = unsafe {
            osmk_normalize_i32(
                a32.as_ptr(),
                core::ptr::null(),
                a32.len(),
                out32.as_mut_ptr(),
            )
        };
        let mn32 = *a32.iter().min().unwrap() as i64;
        let mx32 = *a32.iter().max().unwrap() as i64;
        assert_eq!(w32, norm_bit_width((mx32 - mn32) as u64));
        for (i, &x) in a32.iter().enumerate() {
            assert_eq!(out32[i], (x as i64 - mn32) as u64);
        }

        let a64: Vec<i64> = (-20..50).map(|x| x * 1_000_000_003 - 7).collect();
        let mut out64 = vec![0u64; a64.len()];
        let w64 = unsafe {
            osmk_normalize_i64(
                a64.as_ptr(),
                core::ptr::null(),
                a64.len(),
                out64.as_mut_ptr(),
            )
        };
        let mn64 = *a64.iter().min().unwrap();
        let mx64 = *a64.iter().max().unwrap();
        assert_eq!(w64, norm_bit_width((mx64 - mn64) as u64));
        for (i, &x) in a64.iter().enumerate() {
            assert_eq!(out64[i], (x - mn64) as u64);
        }
    }

    #[test]
    fn test_run_starts() {
        let a32 = [1i32, 1, 1, 2, 2, 3, 3, 3, 3, 3, 3, 3, 3, 3, 4, 5, 5, 6];
        let mut out = vec![0i64; a32.len()];
        let c = unsafe { osmk_run_starts_i32(a32.as_ptr(), a32.len(), out.as_mut_ptr()) };
        let got: Vec<i64> = out[..c].iter().map(|&v| untag_i64(v)).collect();
        assert_eq!(got, vec![0, 3, 5, 14, 15, 17]);

        let a64: Vec<i64> = a32.iter().map(|&x| x as i64).collect();
        let c64 = unsafe { osmk_run_starts_i64(a64.as_ptr(), a64.len(), out.as_mut_ptr()) };
        let got64: Vec<i64> = out[..c64].iter().map(|&v| untag_i64(v)).collect();
        assert_eq!(got64, vec![0, 3, 5, 14, 15, 17]);
    }

    #[test]
    fn test_radix_sort_stability_and_edge_cases() {
        for &(len, bits) in &[
            (0usize, 32usize),
            (1, 32),
            (2, 64),
            (17, 16),
            (500, 38),
            (4096, 32),
            (12345, 64),
            (10000, 38),
        ] {
            let mut s = 0x9e37_79b9_7f4a_7c15u64 ^ (len as u64);
            let mask = if bits == 64 {
                u64::MAX
            } else {
                (1u64 << bits) - 1
            };
            let mut keys = Vec::with_capacity(len);
            let mut idx = Vec::with_capacity(len);
            for i in 0..len {
                s = s
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                // Force some duplicate keys to verify stability.
                let k = if i % 7 == 0 && i > 0 {
                    keys[i - 1]
                } else {
                    s & mask
                };
                keys.push(k);
                idx.push(i as u32);
            }
            let mut expected: Vec<(u64, u32)> =
                keys.iter().copied().zip(idx.iter().copied()).collect();
            expected.sort_by_key(|&(k, _)| k);

            let mut tk = vec![0u64; len];
            let mut ti = vec![0u32; len];
            unsafe {
                osmk_radix_sort(
                    keys.as_mut_ptr(),
                    idx.as_mut_ptr(),
                    tk.as_mut_ptr(),
                    ti.as_mut_ptr(),
                    len,
                    bits,
                );
            }
            let got: Vec<(u64, u32)> = keys.iter().copied().zip(idx.iter().copied()).collect();
            assert_eq!(got, expected, "len={len} bits={bits}");

            // Already-sorted re-sort must be a no-op and stay identical.
            unsafe {
                osmk_radix_sort(
                    keys.as_mut_ptr(),
                    idx.as_mut_ptr(),
                    tk.as_mut_ptr(),
                    ti.as_mut_ptr(),
                    len,
                    bits,
                );
            }
            let got2: Vec<(u64, u32)> = keys.iter().copied().zip(idx.iter().copied()).collect();
            assert_eq!(got2, expected, "already-sorted len={len} bits={bits}");
        }
    }

    #[test]
    fn test_split_chunk_order_dir_matches_bsearch() {
        // Non-uniform chunk sizes including empty chunks.
        let lens = [
            0i64, 17, 1000, 0, 3, 50000, 12345, 7, 99999, 0, 4096, 8192, 1, 25000,
        ];
        let nchunks = lens.len();
        let mut starts = vec![0i64; nchunks + 1];
        let mut acc = 0i64;
        for i in 0..nchunks {
            starts[i] = (acc << 1) | 1;
            acc += lens[i];
        }
        starts[nchunks] = (acc << 1) | 1;
        let total = acc as usize;

        let len = 2000usize;
        let mut s = 0x123456789abcdef0u64;
        let mut order_i32 = Vec::with_capacity(len);
        let mut order_tag = Vec::with_capacity(len);
        for _ in 0..len {
            s = s
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            let r = (s as usize) % total;
            order_i32.push(r as i32);
            order_tag.push(((r as i64) << 1) | 1);
        }

        let mut ids1 = vec![0i64; len];
        let mut offs1 = vec![0i64; len];
        let ok1 = unsafe {
            osmk_split_chunk_order_i32(
                order_i32.as_ptr(),
                len,
                starts.as_ptr(),
                nchunks,
                -1,
                0,
                ids1.as_mut_ptr(),
                offs1.as_mut_ptr(),
            )
        };
        assert_eq!(ok1, 1);

        let mut ids2 = vec![0i64; len];
        let mut offs2 = vec![0i64; len];
        let ok2 = unsafe {
            osmk_split_chunk_order(
                order_tag.as_ptr(),
                len,
                starts.as_ptr(),
                nchunks,
                -1,
                0,
                ids2.as_mut_ptr(),
                offs2.as_mut_ptr(),
            )
        };
        assert_eq!(ok2, 1);
        assert_eq!(ids1, ids2);
        assert_eq!(offs1, offs2);

        for k in 0..len {
            let r = order_i32[k] as i64;
            let c = (ids1[k] >> 1) as usize;
            let o = offs1[k] >> 1;
            let st = starts[c] >> 1;
            let en = starts[c + 1] >> 1;
            assert!(r >= st && r < en, "k={k} r={r} c={c} st={st} en={en}");
            assert_eq!(o, r - st);
        }

        // Out of range must return 0.
        order_i32[100] = total as i32;
        assert_eq!(
            unsafe {
                osmk_split_chunk_order_i32(
                    order_i32.as_ptr(),
                    len,
                    starts.as_ptr(),
                    nchunks,
                    -1,
                    0,
                    ids1.as_mut_ptr(),
                    offs1.as_mut_ptr(),
                )
            },
            0
        );
    }

    #[test]
    fn test_pbf_packed_and_delta_varint_bmi2_matches_scalar() {
        fn enc_varint(out: &mut Vec<u8>, mut v: u64) {
            loop {
                let b = (v & 0x7f) as u8;
                v >>= 7;
                if v == 0 {
                    out.push(b);
                    break;
                }
                out.push(b | 0x80);
            }
        }
        fn enc_zigzag(d: i64) -> u64 {
            ((d << 1) ^ (d >> 63)) as u64
        }

        // Mixed 1..=9-byte deltas including negatives and zero.
        let deltas: Vec<i64> = vec![
            0,
            1,
            -1,
            63,
            -64,
            64,
            -65,
            8191,
            -8192,
            123_456,
            -987_654,
            10_000_000,
            -20_000_000,
            1_000_000_000,
            -1_000_000_000,
            1i64 << 40,
            -(1i64 << 40),
            1i64 << 55,
            -(1i64 << 55),
            7,
            -3,
            0,
            42,
            -99,
            1024,
            -2048,
            5,
            6,
            7,
            8,
            9,
            10,
        ];
        let mut buf = Vec::new();
        let mut expected = Vec::new();
        let mut acc = 0i64;
        for &d in &deltas {
            enc_varint(&mut buf, enc_zigzag(d));
            acc = wrap63(acc.wrapping_add(d));
            expected.push(acc);
        }
        assert_eq!(
            unsafe { osmk_pbf_packed_count(buf.as_ptr(), buf.len()) },
            deltas.len()
        );
        let mut out_i64 = vec![0i64; deltas.len()];
        let got = unsafe {
            osmk_pbf_delta_zigzag(buf.as_ptr(), buf.len(), out_i64.as_mut_ptr(), out_i64.len())
        };
        assert_eq!(got, deltas.len() as i64);
        assert_eq!(out_i64, expected);
        // Cap too small -> -1.
        assert_eq!(
            unsafe {
                osmk_pbf_delta_zigzag(
                    buf.as_ptr(),
                    buf.len(),
                    out_i64.as_mut_ptr(),
                    deltas.len() - 1,
                )
            },
            -1
        );

        // Coords: fit in i32.
        let coord_deltas: Vec<i64> = vec![
            488_566_140,
            123,
            -456,
            7890,
            -12345,
            0,
            1,
            -1,
            500_000,
            -250_000,
            -488_566_140,
            -1_800_000_000,
            1_800_000_000,
            23_495_000,
            -12,
            34,
            -56,
            78,
            99999,
            -88888,
            1,
            2,
            3,
            4,
        ];
        let mut cbuf = Vec::new();
        let mut cexp = Vec::new();
        let mut cacc = 0i64;
        for &d in &coord_deltas {
            enc_varint(&mut cbuf, enc_zigzag(d));
            cacc += d;
            cexp.push(cacc as i32);
        }
        let mut out_i32 = vec![0i32; coord_deltas.len()];
        let cg = unsafe {
            osmk_pbf_delta_coords(
                cbuf.as_ptr(),
                cbuf.len(),
                out_i32.as_mut_ptr(),
                out_i32.len(),
                0,
                100,
            )
        };
        assert_eq!(cg, coord_deltas.len() as i64);
        assert_eq!(out_i32, cexp);

        // Overflowing i32 coordinate -> -1.
        let mut obuf = Vec::new();
        enc_varint(&mut obuf, enc_zigzag(3_000_000_000i64));
        for _ in 0..16 {
            enc_varint(&mut obuf, 0);
        }
        let mut oout = vec![0i32; 20];
        assert_eq!(
            unsafe {
                osmk_pbf_delta_coords(obuf.as_ptr(), obuf.len(), oout.as_mut_ptr(), 20, 0, 100)
            },
            -1
        );
    }

    #[test]
    fn test_radix_sort_large_aligned_nt() {
        // Exercise all 4 (K32, I32) non-temporal scatter paths (32B and 16B-only glibc alignments).
        const N: usize = 140_000;
        let mut rng = 0x1234_5678_9abc_def0u64;
        let mut base_keys = Vec::with_capacity(N);
        let mut expected = Vec::with_capacity(N);
        for i in 0..N {
            rng ^= rng << 13;
            rng ^= rng >> 7;
            rng ^= rng << 17;
            let k = if (i & 7) == 0 {
                (rng & 0xff) << 24
            } else {
                rng
            };
            base_keys.push(k);
            expected.push((k, i as u32));
        }
        expected.sort_by_key(|&(k, _)| k);

        let mut keys = vec![0u64; N + 8];
        let mut idx = vec![0u32; N + 16];
        let mut tk = vec![0u64; N + 8];
        let mut ti = vec![0u32; N + 16];

        let k_base = ((32 - (keys.as_ptr() as usize & 31)) & 31) / 8;
        let i_base = ((32 - (idx.as_ptr() as usize & 31)) & 31) / 4;
        let tk_base = ((32 - (tk.as_ptr() as usize & 31)) & 31) / 8;
        let ti_base = ((32 - (ti.as_ptr() as usize & 31)) & 31) / 4;

        for &(k_shift, i_shift) in &[(0usize, 0usize), (0, 4), (2, 0), (2, 4)] {
            let ks = &mut keys[k_base + k_shift..k_base + k_shift + N];
            let is = &mut idx[i_base + i_shift..i_base + i_shift + N];
            let tks = &mut tk[tk_base + k_shift..tk_base + k_shift + N];
            let tis = &mut ti[ti_base + i_shift..ti_base + i_shift + N];
            ks.copy_from_slice(&base_keys);
            for (i, slot) in is.iter_mut().enumerate() {
                *slot = i as u32;
            }
            radix_sort(ks, is, tks, tis, 64);
            for i in 0..N {
                assert_eq!(
                    (ks[i], is[i]),
                    expected[i],
                    "mismatch at {i} for align shifts ({k_shift},{i_shift})"
                );
            }
        }
    }

    #[test]
    fn test_pbf_way_group_scan_and_fill() {
        fn enc_varint(out: &mut Vec<u8>, mut v: u64) {
            loop {
                let b = (v & 0x7f) as u8;
                v >>= 7;
                if v == 0 {
                    out.push(b);
                    break;
                }
                out.push(b | 0x80);
            }
        }
        fn enc_zigzag(d: i64) -> u64 {
            ((d << 1) ^ (d >> 63)) as u64
        }
        fn enc_ld(out: &mut Vec<u8>, field: u64, payload: &[u8]) {
            enc_varint(out, (field << 3) | 2);
            enc_varint(out, payload.len() as u64);
            out.extend_from_slice(payload);
        }

        // Build a PrimitiveGroup with 3 Ways:
        // Way 0: id=100, keys=[1,2], vals=[3,4], refs=[10, 15, 12], plus an Info (field 4) skipped.
        // Way 1: id=200, no tags, refs=[500].
        // Way 2: id=300, keys=[5], vals=[6], no refs.
        let mut group = Vec::new();
        {
            let mut w = Vec::new();
            enc_varint(&mut w, (1 << 3) | 0);
            enc_varint(&mut w, 100);
            let mut ks = Vec::new();
            enc_varint(&mut ks, 1);
            enc_varint(&mut ks, 2);
            enc_ld(&mut w, 2, &ks);
            let mut vs = Vec::new();
            enc_varint(&mut vs, 3);
            enc_varint(&mut vs, 4);
            enc_ld(&mut w, 3, &vs);
            // Info field (field 4, length-delimited) to test skipping.
            enc_ld(&mut w, 4, &[0x08, 0x01]);
            let mut rs = Vec::new();
            enc_varint(&mut rs, enc_zigzag(10));
            enc_varint(&mut rs, enc_zigzag(5));
            enc_varint(&mut rs, enc_zigzag(-3));
            enc_ld(&mut w, 8, &rs);
            enc_ld(&mut group, 3, &w);
        }
        {
            let mut w = Vec::new();
            enc_varint(&mut w, (1 << 3) | 0);
            enc_varint(&mut w, 200);
            let mut rs = Vec::new();
            enc_varint(&mut rs, enc_zigzag(500));
            enc_ld(&mut w, 8, &rs);
            enc_ld(&mut group, 3, &w);
        }
        {
            let mut w = Vec::new();
            enc_varint(&mut w, (1 << 3) | 0);
            enc_varint(&mut w, 300);
            let mut ks = Vec::new();
            enc_varint(&mut ks, 5);
            enc_ld(&mut w, 2, &ks);
            let mut vs = Vec::new();
            enc_varint(&mut vs, 6);
            enc_ld(&mut w, 3, &vs);
            enc_ld(&mut group, 3, &w);
        }

        // Capacity too small -> returns 1.
        let mut way_buf = vec![0i64; 2 * 7];
        let mut stats = [0i64; 3];
        let r_small = unsafe {
            osmk_pbf_scan_way_group(
                group.as_ptr(),
                0,
                group.len(),
                way_buf.as_mut_ptr(),
                0,
                2,
                stats.as_mut_ptr(),
            )
        };
        assert_eq!(r_small, 1);

        // Exact capacity -> returns 0 with exact stats.
        let mut way_buf = vec![0i64; 3 * 7];
        let r = unsafe {
            osmk_pbf_scan_way_group(
                group.as_ptr(),
                0,
                group.len(),
                way_buf.as_mut_ptr(),
                0,
                3,
                stats.as_mut_ptr(),
            )
        };
        assert_eq!(r, 0);
        assert_eq!(stats, [3, 3, 4]);

        // Fill ways.
        let mut ids = vec![0i64; 3];
        let mut ref_offs = vec![0i32; 3];
        let mut refs = vec![0i64; 4];
        let mut tag_offs = vec![0i32; 3];
        let mut tag_keys = vec![0i32; 3];
        let mut tag_vals = vec![0i32; 3];
        let mut totals = [0i64; 2];
        let rf = unsafe {
            osmk_pbf_fill_ways(
                group.as_ptr(),
                group.len(),
                way_buf.as_ptr(),
                3,
                10,
                ids.as_mut_ptr(),
                ref_offs.as_mut_ptr(),
                refs.as_mut_ptr(),
                refs.len(),
                tag_offs.as_mut_ptr(),
                tag_keys.as_mut_ptr(),
                tag_vals.as_mut_ptr(),
                tag_keys.len(),
                totals.as_mut_ptr(),
            )
        };
        assert_eq!(rf, 0);
        assert_eq!(totals, [4, 3]);
        assert_eq!(ids, [100, 200, 300]);
        assert_eq!(ref_offs, [0, 3, 4]);
        assert_eq!(refs, [10, 15, 12, 500]);
        assert_eq!(tag_offs, [0, 2, 2]);
        assert_eq!(tag_keys, [1, 2, 5]);
        assert_eq!(tag_vals, [3, 4, 6]);

        // Out-of-range string ID -> fill returns -1.
        let rf_bad = unsafe {
            osmk_pbf_fill_ways(
                group.as_ptr(),
                group.len(),
                way_buf.as_ptr(),
                3,
                6, // val 6 is out of range [0..6)
                ids.as_mut_ptr(),
                ref_offs.as_mut_ptr(),
                refs.as_mut_ptr(),
                refs.len(),
                tag_offs.as_mut_ptr(),
                tag_keys.as_mut_ptr(),
                tag_vals.as_mut_ptr(),
                tag_keys.len(),
                totals.as_mut_ptr(),
            )
        };
        assert_eq!(rf_bad, -1);

        // Non-way element (field 2 = DenseNodes) -> scan returns -1.
        let mut dense_grp = Vec::new();
        enc_ld(&mut dense_grp, 2, &[0x0a, 0x01, 0x00]);
        let r_dense = unsafe {
            osmk_pbf_scan_way_group(
                dense_grp.as_ptr(),
                0,
                dense_grp.len(),
                way_buf.as_mut_ptr(),
                0,
                3,
                stats.as_mut_ptr(),
            )
        };
        assert_eq!(r_dense, -1);
    }

    #[test]
    fn test_dict_collect_misses_and_remap() {
        let src = [3i32, 1, 3, 0, 2, 1, 4];
        let mut remap = [10i32, -1, -1, 30, -1];
        let mut uniq = [0i32; 5];
        let nu = unsafe {
            osmk_dict_collect_misses(
                src.as_ptr(),
                std::ptr::null(),
                src.len(),
                remap.as_mut_ptr(),
                remap.len(),
                uniq.as_mut_ptr(),
            )
        };
        assert_eq!(nu, 3);
        assert_eq!(&uniq[..3], &[1, 2, 4]);
        assert_eq!(remap, [10, -2, -2, 30, -2]);

        // Now assign codes to 1 and 2, leave 4 unmapped -> remap stops at index 6.
        remap[1] = 11;
        remap[2] = 22;
        let mut dst = [0i32; 7];
        let done = unsafe {
            osmk_dict_remap_codes(
                src.as_ptr(),
                std::ptr::null(),
                dst.as_mut_ptr(),
                src.len(),
                remap.as_ptr(),
                remap.len(),
            )
        };
        assert_eq!(done, 6);
        assert_eq!(&dst[..6], &[30, 11, 30, 10, 22, 11]);

        // With validity masking index 6 as null -> completes all 7.
        let valid = [1u8, 1, 0, 1, 1, 1, 0];
        let done_v = unsafe {
            osmk_dict_remap_codes(
                src.as_ptr(),
                valid.as_ptr(),
                dst.as_mut_ptr(),
                src.len(),
                remap.as_ptr(),
                remap.len(),
            )
        };
        assert_eq!(done_v, 7);
        assert_eq!(dst, [30, 11, 0, 10, 22, 11, 0]);
    }

    #[test]
    fn test_key_index_probe_avx2_matches_scalar() {
        // Test various bucket sizes 1..16, edge positions near end of `keys`, and duplicates.
        let mut keys = Vec::new();
        let mut dir = vec![0i32];
        let shift = 4usize; // bucket width = 16
        let min = 100i64;
        let max = 100 + 64 * 16 - 1;
        for b in 0..64i64 {
            let base = min + b * 16;
            let count = (b as usize) % 13; // sizes 0..12
            for j in 0..count {
                keys.push(base + (j as i64));
            }
            dir.push(keys.len() as i32);
        }
        let rows: Vec<i32> = (0..keys.len() as i32).map(|i| i * 3 + 7).collect();
        let mut probes = Vec::new();
        for k in (min - 5)..=(max + 5) {
            probes.push(k);
        }
        let mut out_id = vec![-99i32; probes.len()];
        let mut out_rows = vec![-99i32; probes.len()];
        unsafe {
            osmk_key_index_probe(
                keys.as_ptr(),
                std::ptr::null(),
                dir.as_ptr(),
                min,
                max,
                shift,
                keys.len(),
                probes.as_ptr(),
                probes.len(),
                out_id.as_mut_ptr(),
            );
            osmk_key_index_probe(
                keys.as_ptr(),
                rows.as_ptr(),
                dir.as_ptr(),
                min,
                max,
                shift,
                keys.len(),
                probes.as_ptr(),
                probes.len(),
                out_rows.as_mut_ptr(),
            );
        }
        for (i, &p) in probes.iter().enumerate() {
            let expected_pos = match keys.binary_search(&p) {
                Ok(idx) => idx as i32,
                Err(_) => -1,
            };
            assert_eq!(out_id[i], expected_pos, "identity mismatch for key {}", p);
            let expected_row = if expected_pos >= 0 {
                rows[expected_pos as usize]
            } else {
                -1
            };
            assert_eq!(out_rows[i], expected_row, "rows mismatch for key {}", p);
        }
    }

    #[test]
    fn test_pbf_sort_tags_stability_and_long_prefixes() {
        let strs = [
            "",
            "highway_long_prefix_b",
            "highway_long_prefix_a",
            "amenity",
            "amenity", // duplicate string ID
            "name",
            "z",
            "a",
        ];
        let mut sdata = Vec::new();
        let mut soffs = vec![0i32];
        for s in strs {
            sdata.extend_from_slice(s.as_bytes());
            soffs.push(sdata.len() as i32);
        }
        // 3 entities: len 2 (swap), len 1 (noop), len 5 (duplicates + long prefix)
        let offsets = [0i32, 2, 3, 8];
        let mut keys = [6i32, 7, 5, 1, 4, 2, 3, 0];
        let mut vals = [100i32, 101, 102, 103, 104, 105, 106, 107];
        unsafe {
            osmk_pbf_sort_tags(
                sdata.as_ptr(),
                sdata.len(),
                soffs.as_ptr(),
                strs.len(),
                offsets.as_ptr(),
                offsets.len() - 1,
                keys.as_mut_ptr(),
                vals.as_mut_ptr(),
                keys.len(),
            );
        }
        // Entity 0: "a" (7,101), "z" (6,100)
        assert_eq!(&keys[0..2], &[7, 6]);
        assert_eq!(&vals[0..2], &[101, 100]);
        // Entity 1: unchanged
        assert_eq!(&keys[2..3], &[5]);
        assert_eq!(&vals[2..3], &[102]);
        // Entity 2: "" (0,107), "amenity" (4,104) before (3,106) preserving stability!,
        //           "highway_long_prefix_a" (2,105), "highway_long_prefix_b" (1,103)
        assert_eq!(&keys[3..8], &[0, 4, 3, 2, 1]);
        assert_eq!(&vals[3..8], &[107, 104, 106, 105, 103]);
    }
}
