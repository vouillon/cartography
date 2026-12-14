//! AVX2-accelerated storage codecs, page planning, RLE expansion, and OCaml int-array
//! conversion kernels, with portable scalar fallbacks.

#[cfg(target_arch = "x86_64")]
use core::arch::x86_64::*;

const PAGE_MINIBLOCK: usize = 128;

#[inline(always)]
fn bit_width_u64(diff: u64) -> usize {
    if diff == 0 {
        0
    } else {
        (64 - diff.leading_zeros()) as usize
    }
}

// ---------------------------------------------------------------------------
// Compile-time shuffle / shift tables for AVX2 bit-unpacking (W = 1..=31)
// ---------------------------------------------------------------------------

#[cfg(target_arch = "x86_64")]
const fn make_shuf32_table() -> [[i8; 32]; 26] {
    let mut table = [[-1i8; 32]; 26];
    let mut w = 1usize;
    while w <= 25 {
        let byte_hi = if w <= 16 { 0 } else { (4 * w) >> 3 };
        let mut j = 0usize;
        while j < 8 {
            let start_bit = j * w;
            let end_bit = start_bit + w - 1;
            let b0 = start_bit >> 3;
            let b_end = end_bit >> 3;
            let base_byte = if j < 4 { 0 } else { byte_hi };
            let mut t = 0usize;
            while t < 4 {
                let b = b0 + t;
                if b <= b_end {
                    table[w][j * 4 + t] = (b - base_byte) as i8;
                } else {
                    table[w][j * 4 + t] = -1i8;
                }
                t += 1;
            }
            j += 1;
        }
        w += 1;
    }
    table
}

#[cfg(target_arch = "x86_64")]
const fn make_shift32_table() -> [[i32; 8]; 26] {
    let mut table = [[0i32; 8]; 26];
    let mut w = 1usize;
    while w <= 25 {
        let mut j = 0usize;
        while j < 8 {
            table[w][j] = ((j * w) & 7) as i32;
            j += 1;
        }
        w += 1;
    }
    table
}

// For W in 26..=31, we unpack 8 elements in two 4-element u64 passes:
// pass A: elements 0..4 relative to byte 0; pass B: elements 4..8 relative to byte (4*W)>>3.
#[cfg(target_arch = "x86_64")]
const fn make_shuf64_table(pass_b: bool) -> [[i8; 32]; 32] {
    let mut table = [[-1i8; 32]; 32];
    let mut w = 26usize;
    while w <= 31 {
        let base_byte = if pass_b { (4 * w) >> 3 } else { 0 };
        let j_off = if pass_b { 4 } else { 0 };
        let mut lane = 0usize;
        while lane < 4 {
            let j = j_off + lane;
            let start_bit = j * w;
            let end_bit = start_bit + w - 1;
            let b0 = start_bit >> 3;
            let b_end = end_bit >> 3;
            let mut t = 0usize;
            while t < 8 {
                let b = b0 + t;
                if b <= b_end {
                    table[w][lane * 8 + t] = (b - base_byte) as i8;
                } else {
                    table[w][lane * 8 + t] = -1i8;
                }
                t += 1;
            }
            lane += 1;
        }
        w += 1;
    }
    table
}

#[cfg(target_arch = "x86_64")]
const fn make_shift64_table(pass_b: bool) -> [[i64; 4]; 32] {
    let mut table = [[0i64; 4]; 32];
    let mut w = 26usize;
    while w <= 31 {
        let j_off = if pass_b { 4 } else { 0 };
        let mut lane = 0usize;
        while lane < 4 {
            let j = j_off + lane;
            table[w][lane] = ((j * w) & 7) as i64;
            lane += 1;
        }
        w += 1;
    }
    table
}

#[cfg(target_arch = "x86_64")]
static SHUF32: [[i8; 32]; 26] = make_shuf32_table();
#[cfg(target_arch = "x86_64")]
static SHIFT32: [[i32; 8]; 26] = make_shift32_table();
#[cfg(target_arch = "x86_64")]
static SHUF64_A: [[i8; 32]; 32] = make_shuf64_table(false);
#[cfg(target_arch = "x86_64")]
static SHIFT64_A: [[i64; 4]; 32] = make_shift64_table(false);
#[cfg(target_arch = "x86_64")]
static SHUF64_B: [[i8; 32]; 32] = make_shuf64_table(true);
#[cfg(target_arch = "x86_64")]
static SHIFT64_B: [[i64; 4]; 32] = make_shift64_table(true);

// ---------------------------------------------------------------------------
// Scalar helpers (portable fallback & tail handling)
// ---------------------------------------------------------------------------

#[inline(always)]
unsafe fn unpack_i64_tail(words: &[u64], width: usize, base: i64, out: &mut [i64], start: usize) {
    let len = out.len();
    if start >= len {
        return;
    }
    let mask = (1u64 << (width as u32)) - 1;
    let mut k = start;
    if width <= 56 {
        let nwords = words.len();
        let end_bit = ((len - 1) * width + 1).min(nwords * 64 - 56);
        let bytes = words.as_ptr() as *const u8;
        let out_ptr = out.as_mut_ptr();
        let mut bit = k * width;
        let end_bit4 = end_bit.saturating_sub(3 * width);
        while bit < end_bit4 {
            let b0 = bit;
            let b1 = b0 + width;
            let b2 = b1 + width;
            let b3 = b2 + width;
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
            let r = unsafe { bytes.add(bit >> 3).cast::<u64>().read_unaligned() }.to_le();
            unsafe { *out_ptr.add(k) = base.wrapping_add(((r >> (bit & 7)) & mask) as i64) };
            k += 1;
            bit += width;
        }
    }
    let w = width as u32;
    let mut bit = k * width;
    for idx in k..len {
        let wi = bit >> 6;
        let sh = (bit & 63) as u32;
        let mut v = words[wi] >> sh;
        if sh + w > 64 {
            v |= words[wi + 1] << (64 - sh);
        }
        out[idx] = base.wrapping_add((v & mask) as i64);
        bit += width;
    }
}

#[inline(always)]
unsafe fn unpack_i32_tail(words: &[u64], width: usize, base: i64, out: &mut [i32], start: usize) {
    let len = out.len();
    if start >= len {
        return;
    }
    let mask = (1u64 << (width as u32)) - 1;
    let mut k = start;
    if width <= 56 {
        let nwords = words.len();
        let end_bit = ((len - 1) * width + 1).min(nwords * 64 - 56);
        let bytes = words.as_ptr() as *const u8;
        let out_ptr = out.as_mut_ptr();
        let mut bit = k * width;
        let end_bit4 = end_bit.saturating_sub(3 * width);
        while bit < end_bit4 {
            let b0 = bit;
            let b1 = b0 + width;
            let b2 = b1 + width;
            let b3 = b2 + width;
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
            let r = unsafe { bytes.add(bit >> 3).cast::<u64>().read_unaligned() }.to_le();
            unsafe { *out_ptr.add(k) = base.wrapping_add(((r >> (bit & 7)) & mask) as i64) as i32 };
            k += 1;
            bit += width;
        }
    }
    let w = width as u32;
    let mut bit = k * width;
    for idx in k..len {
        let wi = bit >> 6;
        let sh = (bit & 63) as u32;
        let mut v = words[wi] >> sh;
        if sh + w > 64 {
            v |= words[wi + 1] << (64 - sh);
        }
        out[idx] = base.wrapping_add((v & mask) as i64) as i32;
        bit += width;
    }
}

#[inline(always)]
fn delta_block_guaranteed_i32(width: usize, base: i64, acc: i64, len: usize) -> bool {
    if width > 32 {
        return false;
    }
    let min32 = i32::MIN as i128;
    let max32 = i32::MAX as i128;
    let acc128 = acc as i128;
    if acc128 < min32 || acc128 > max32 {
        return false;
    }
    let max_u: u64 = if width == 32 {
        0xFFFF_FFFF
    } else {
        (1u64 << (width as u32)) - 1
    };
    // Ensure base + u does not wrap signed i64.
    let min_d = base as i128;
    let max_d = min_d + (max_u as i128);
    if max_d > i64::MAX as i128 {
        return false;
    }
    let m = len as i128;
    let lo = acc128 + if min_d < 0 { m * min_d } else { min_d };
    let hi = acc128 + if max_d > 0 { m * max_d } else { max_d };
    lo >= min32 && hi <= max32
}

pub(crate) unsafe fn unpack_delta_i32_checked_scalar(
    words: *const u64,
    width: usize,
    base: i64,
    mut acc: i64,
    out: *mut i32,
    len: usize,
) -> usize {
    if len == 0 {
        return 1;
    }
    let min32 = i32::MIN as i64;
    let max32 = i32::MAX as i64;
    let out = unsafe { std::slice::from_raw_parts_mut(out, len) };
    if width == 0 {
        if base == 0 {
            if acc < min32 || acc > max32 {
                return 0;
            }
            out.fill(acc as i32);
            return 1;
        }
        for slot in out.iter_mut() {
            acc = acc.wrapping_add(base);
            if acc < min32 || acc > max32 {
                return 0;
            }
            *slot = acc as i32;
        }
        return 1;
    }
    let nwords = (len * width).div_ceil(64);
    let words = unsafe { std::slice::from_raw_parts(words, nwords) };
    if width == 64 {
        for k in 0..len {
            let d = base.wrapping_add(words[k] as i64);
            acc = acc.wrapping_add(d);
            if acc < min32 || acc > max32 {
                return 0;
            }
            out[k] = acc as i32;
        }
        return 1;
    }
    let mask = (1u64 << (width as u32)) - 1;
    let mut start = 0usize;
    if width <= 56 {
        let end_bit = ((len - 1) * width + 1).min(nwords * 64 - 56);
        let bytes = words.as_ptr() as *const u8;
        let out_ptr = out.as_mut_ptr();
        let mut k = 0usize;
        let mut bit = 0usize;
        while bit < end_bit {
            let r = unsafe { bytes.add(bit >> 3).cast::<u64>().read_unaligned() }.to_le();
            let d = base.wrapping_add(((r >> (bit & 7)) & mask) as i64);
            acc = acc.wrapping_add(d);
            if acc < min32 || acc > max32 {
                return 0;
            }
            unsafe { *out_ptr.add(k) = acc as i32 };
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
        let d = base.wrapping_add((v & mask) as i64);
        acc = acc.wrapping_add(d);
        if acc < min32 || acc > max32 {
            return 0;
        }
        out[k] = acc as i32;
        bit += width;
    }
    1
}

// ---------------------------------------------------------------------------
// AVX2 unpacking & delta-prefix-sum kernels
// ---------------------------------------------------------------------------

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn prefix_sum_8_i32_avx2(v: __m256i, acc_vec: &mut __m256i, perm7: __m256i) -> __m256i {
    // Inclusive prefix sum within each 128-bit half:
    let s1 = _mm256_add_epi32(v, _mm256_slli_si256::<4>(v));
    let s2 = _mm256_add_epi32(s1, _mm256_slli_si256::<8>(s1));
    // Propagate lane 3 into lanes 4..7 (zero in lanes 0..3):
    let lo_to_hi = _mm256_permute2x128_si256::<0x08>(s2, s2);
    let p3 = _mm256_shuffle_epi32::<0xFF>(lo_to_hi);
    let local = _mm256_add_epi32(s2, p3);
    let res = _mm256_add_epi32(local, *acc_vec);
    *acc_vec = _mm256_permutevar8x32_epi32(res, perm7);
    res
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn narrow_2x4_i64_to_8_i32_avx2(a: __m256i, b: __m256i) -> __m256i {
    let shuf = _mm256_shuffle_ps(_mm256_castsi256_ps(a), _mm256_castsi256_ps(b), 0x88);
    _mm256_permute4x64_epi64::<0xD8>(_mm256_castps_si256(shuf))
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn delta_decode_i32_avx2(buf: *mut i32, len: usize) {
    if len <= 1 {
        return;
    }
    let mut k = 0usize;
    let mut acc_vec = _mm256_setzero_si256();
    let perm7 = _mm256_set1_epi32(7);
    while k + 8 <= len {
        let p = unsafe { buf.add(k) } as *mut __m256i;
        let v = unsafe { _mm256_loadu_si256(p) };
        let res = unsafe { prefix_sum_8_i32_avx2(v, &mut acc_vec, perm7) };
        unsafe { _mm256_storeu_si256(p, res) };
        k += 8;
    }
    if k < len {
        let mut acc = if k == 0 {
            0i32
        } else {
            unsafe { *buf.add(k - 1) }
        };
        while k < len {
            let p = unsafe { buf.add(k) };
            acc = acc.wrapping_add(unsafe { *p });
            unsafe { *p = acc };
            k += 1;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn unpack_i32_avx2(
    words_ptr: *const u64,
    width: usize,
    base: i64,
    out_ptr: *mut i32,
    len: usize,
) {
    if len == 0 {
        return;
    }
    let out = unsafe { std::slice::from_raw_parts_mut(out_ptr, len) };
    if width == 0 {
        out.fill(base as i32);
        return;
    }
    let nwords = (len * width).div_ceil(64);
    let words = unsafe { std::slice::from_raw_parts(words_ptr, nwords) };
    if width == 64 {
        for k in 0..len {
            out[k] = base.wrapping_add(words[k] as i64) as i32;
        }
        return;
    }
    let bytes = words_ptr as *const u8;
    let nbytes = nwords * 8;
    let base32 = _mm256_set1_epi32(base as i32);
    let mut k = 0usize;
    let mut p = 0usize;

    if width <= 25 {
        let shuf = unsafe { _mm256_loadu_si256(SHUF32[width].as_ptr() as *const __m256i) };
        let shifts = unsafe { _mm256_loadu_si256(SHIFT32[width].as_ptr() as *const __m256i) };
        let mask = _mm256_set1_epi32(((1u32 << (width as u32)) - 1) as i32);
        if width <= 4 {
            while k + 8 <= len && p + 4 <= nbytes {
                let w32 = unsafe { bytes.add(p).cast::<i32>().read_unaligned() };
                let raw = _mm256_set1_epi32(w32);
                let v = _mm256_and_si256(
                    _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                    mask,
                );
                unsafe {
                    _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, _mm256_add_epi32(v, base32))
                };
                k += 8;
                p += width;
            }
        } else if width <= 8 {
            if width == 8 {
                while k + 8 <= len && p + 8 <= nbytes {
                    let v64 = unsafe { _mm_loadl_epi64(bytes.add(p) as *const __m128i) };
                    let v = _mm256_cvtepu8_epi32(v64);
                    unsafe {
                        _mm256_storeu_si256(
                            out_ptr.add(k) as *mut __m256i,
                            _mm256_add_epi32(v, base32),
                        )
                    };
                    k += 8;
                    p += 8;
                }
            } else {
                while k + 8 <= len && p + 8 <= nbytes {
                    let w64 = unsafe { bytes.add(p).cast::<i64>().read_unaligned() };
                    let raw = _mm256_set1_epi64x(w64);
                    let v = _mm256_and_si256(
                        _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                        mask,
                    );
                    unsafe {
                        _mm256_storeu_si256(
                            out_ptr.add(k) as *mut __m256i,
                            _mm256_add_epi32(v, base32),
                        )
                    };
                    k += 8;
                    p += width;
                }
            }
        } else if width <= 16 {
            if width == 16 {
                while k + 8 <= len && p + 16 <= nbytes {
                    let v128 = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                    let v = _mm256_cvtepu16_epi32(v128);
                    unsafe {
                        _mm256_storeu_si256(
                            out_ptr.add(k) as *mut __m256i,
                            _mm256_add_epi32(v, base32),
                        )
                    };
                    k += 8;
                    p += 16;
                }
            } else {
                while k + 8 <= len && p + 16 <= nbytes {
                    let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                    let raw = _mm256_set_m128i(lo, lo);
                    let v = _mm256_and_si256(
                        _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                        mask,
                    );
                    unsafe {
                        _mm256_storeu_si256(
                            out_ptr.add(k) as *mut __m256i,
                            _mm256_add_epi32(v, base32),
                        )
                    };
                    k += 8;
                    p += width;
                }
            }
        } else {
            let byte_hi = (4 * width) >> 3;
            while k + 8 <= len && p + byte_hi + 16 <= nbytes {
                let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                let hi = unsafe { _mm_loadu_si128(bytes.add(p + byte_hi) as *const __m128i) };
                let raw = _mm256_set_m128i(hi, lo);
                let v = _mm256_and_si256(
                    _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                    mask,
                );
                unsafe {
                    _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, _mm256_add_epi32(v, base32))
                };
                k += 8;
                p += width;
            }
        }
    } else if width <= 31 {
        let shuf_a = unsafe { _mm256_loadu_si256(SHUF64_A[width].as_ptr() as *const __m256i) };
        let shift_a = unsafe { _mm256_loadu_si256(SHIFT64_A[width].as_ptr() as *const __m256i) };
        let shuf_b = unsafe { _mm256_loadu_si256(SHUF64_B[width].as_ptr() as *const __m256i) };
        let shift_b = unsafe { _mm256_loadu_si256(SHIFT64_B[width].as_ptr() as *const __m256i) };
        let mask64 = _mm256_set1_epi64x(((1u64 << (width as u32)) - 1) as i64);
        let byte_hi = (4 * width) >> 3;
        while k + 8 <= len && p + byte_hi + 16 <= nbytes {
            let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
            let raw_a = _mm256_set_m128i(lo, lo);
            let va = _mm256_and_si256(
                _mm256_srlv_epi64(_mm256_shuffle_epi8(raw_a, shuf_a), shift_a),
                mask64,
            );
            let hi = unsafe { _mm_loadu_si128(bytes.add(p + byte_hi) as *const __m128i) };
            let raw_b = _mm256_set_m128i(hi, hi);
            let vb = _mm256_and_si256(
                _mm256_srlv_epi64(_mm256_shuffle_epi8(raw_b, shuf_b), shift_b),
                mask64,
            );
            let v32 = unsafe { narrow_2x4_i64_to_8_i32_avx2(va, vb) };
            unsafe {
                _mm256_storeu_si256(
                    out_ptr.add(k) as *mut __m256i,
                    _mm256_add_epi32(v32, base32),
                )
            };
            k += 8;
            p += width;
        }
    } else if width == 32 {
        while k + 8 <= len && p + 32 <= nbytes {
            let v = unsafe { _mm256_loadu_si256(bytes.add(p) as *const __m256i) };
            unsafe {
                _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, _mm256_add_epi32(v, base32))
            };
            k += 8;
            p += 32;
        }
    }

    unsafe { unpack_i32_tail(words, width, base, out, k) };
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn unpack_i64_avx2(
    words_ptr: *const u64,
    width: usize,
    base: i64,
    out_ptr: *mut i64,
    len: usize,
) {
    if len == 0 {
        return;
    }
    let out = unsafe { std::slice::from_raw_parts_mut(out_ptr, len) };
    if width == 0 {
        out.fill(base);
        return;
    }
    let nwords = (len * width).div_ceil(64);
    let words = unsafe { std::slice::from_raw_parts(words_ptr, nwords) };
    if width == 64 {
        let base64 = _mm256_set1_epi64x(base);
        let mut k = 0usize;
        while k + 4 <= len {
            let v = unsafe { _mm256_loadu_si256(words_ptr.add(k) as *const __m256i) };
            unsafe {
                _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, _mm256_add_epi64(v, base64))
            };
            k += 4;
        }
        while k < len {
            out[k] = base.wrapping_add(words[k] as i64);
            k += 1;
        }
        return;
    }

    let bytes = words_ptr as *const u8;
    let nbytes = nwords * 8;
    let base64 = _mm256_set1_epi64x(base);
    let mut k = 0usize;
    let mut p = 0usize;

    #[target_feature(enable = "avx2")]
    #[inline]
    unsafe fn store_8_u32_as_i64(v: __m256i, base64: __m256i, out_ptr: *mut i64, k: usize) {
        let lo = _mm256_cvtepu32_epi64(_mm256_castsi256_si128(v));
        let hi = _mm256_cvtepu32_epi64(_mm256_extracti128_si256::<1>(v));
        unsafe {
            _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, _mm256_add_epi64(lo, base64));
            _mm256_storeu_si256(
                out_ptr.add(k + 4) as *mut __m256i,
                _mm256_add_epi64(hi, base64),
            );
        }
    }

    if width <= 25 {
        let shuf = unsafe { _mm256_loadu_si256(SHUF32[width].as_ptr() as *const __m256i) };
        let shifts = unsafe { _mm256_loadu_si256(SHIFT32[width].as_ptr() as *const __m256i) };
        let mask = _mm256_set1_epi32(((1u32 << (width as u32)) - 1) as i32);
        if width <= 4 {
            while k + 8 <= len && p + 4 <= nbytes {
                let w32 = unsafe { bytes.add(p).cast::<i32>().read_unaligned() };
                let raw = _mm256_set1_epi32(w32);
                let v = _mm256_and_si256(
                    _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                    mask,
                );
                unsafe { store_8_u32_as_i64(v, base64, out_ptr, k) };
                k += 8;
                p += width;
            }
        } else if width <= 8 {
            if width == 8 {
                while k + 8 <= len && p + 8 <= nbytes {
                    let v64 = unsafe { _mm_loadl_epi64(bytes.add(p) as *const __m128i) };
                    let v = _mm256_cvtepu8_epi32(v64);
                    unsafe { store_8_u32_as_i64(v, base64, out_ptr, k) };
                    k += 8;
                    p += 8;
                }
            } else {
                while k + 8 <= len && p + 8 <= nbytes {
                    let w64 = unsafe { bytes.add(p).cast::<i64>().read_unaligned() };
                    let raw = _mm256_set1_epi64x(w64);
                    let v = _mm256_and_si256(
                        _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                        mask,
                    );
                    unsafe { store_8_u32_as_i64(v, base64, out_ptr, k) };
                    k += 8;
                    p += width;
                }
            }
        } else if width <= 16 {
            if width == 16 {
                while k + 8 <= len && p + 16 <= nbytes {
                    let v128 = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                    let v = _mm256_cvtepu16_epi32(v128);
                    unsafe { store_8_u32_as_i64(v, base64, out_ptr, k) };
                    k += 8;
                    p += 16;
                }
            } else {
                while k + 8 <= len && p + 16 <= nbytes {
                    let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                    let raw = _mm256_set_m128i(lo, lo);
                    let v = _mm256_and_si256(
                        _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                        mask,
                    );
                    unsafe { store_8_u32_as_i64(v, base64, out_ptr, k) };
                    k += 8;
                    p += width;
                }
            }
        } else {
            let byte_hi = (4 * width) >> 3;
            while k + 8 <= len && p + byte_hi + 16 <= nbytes {
                let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                let hi = unsafe { _mm_loadu_si128(bytes.add(p + byte_hi) as *const __m128i) };
                let raw = _mm256_set_m128i(hi, lo);
                let v = _mm256_and_si256(
                    _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                    mask,
                );
                unsafe { store_8_u32_as_i64(v, base64, out_ptr, k) };
                k += 8;
                p += width;
            }
        }
    } else if width <= 31 {
        let shuf_a = unsafe { _mm256_loadu_si256(SHUF64_A[width].as_ptr() as *const __m256i) };
        let shift_a = unsafe { _mm256_loadu_si256(SHIFT64_A[width].as_ptr() as *const __m256i) };
        let shuf_b = unsafe { _mm256_loadu_si256(SHUF64_B[width].as_ptr() as *const __m256i) };
        let shift_b = unsafe { _mm256_loadu_si256(SHIFT64_B[width].as_ptr() as *const __m256i) };
        let mask64 = _mm256_set1_epi64x(((1u64 << (width as u32)) - 1) as i64);
        let byte_hi = (4 * width) >> 3;
        while k + 8 <= len && p + byte_hi + 16 <= nbytes {
            let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
            let raw_a = _mm256_set_m128i(lo, lo);
            let va = _mm256_and_si256(
                _mm256_srlv_epi64(_mm256_shuffle_epi8(raw_a, shuf_a), shift_a),
                mask64,
            );
            let hi = unsafe { _mm_loadu_si128(bytes.add(p + byte_hi) as *const __m128i) };
            let raw_b = _mm256_set_m128i(hi, hi);
            let vb = _mm256_and_si256(
                _mm256_srlv_epi64(_mm256_shuffle_epi8(raw_b, shuf_b), shift_b),
                mask64,
            );
            unsafe {
                _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, _mm256_add_epi64(va, base64));
                _mm256_storeu_si256(
                    out_ptr.add(k + 4) as *mut __m256i,
                    _mm256_add_epi64(vb, base64),
                );
            }
            k += 8;
            p += width;
        }
    } else if width == 32 {
        while k + 8 <= len && p + 32 <= nbytes {
            let v = unsafe { _mm256_loadu_si256(bytes.add(p) as *const __m256i) };
            unsafe { store_8_u32_as_i64(v, base64, out_ptr, k) };
            k += 8;
            p += 32;
        }
    }

    unsafe { unpack_i64_tail(words, width, base, out, k) };
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn unpack_delta_i32_checked_avx2(
    words_ptr: *const u64,
    width: usize,
    base: i64,
    acc: i64,
    out_ptr: *mut i32,
    len: usize,
) -> usize {
    if len == 0 {
        return 1;
    }
    if !delta_block_guaranteed_i32(width, base, acc, len) {
        return unsafe {
            unpack_delta_i32_checked_scalar(words_ptr, width, base, acc, out_ptr, len)
        };
    }
    // Every intermediate & final running sum is guaranteed to stay in [i32::MIN, i32::MAX].
    if width == 0 {
        if base == 0 {
            unsafe { std::slice::from_raw_parts_mut(out_ptr, len) }.fill(acc as i32);
            return 1;
        }
        let mut a = acc as i32;
        let b = base as i32;
        for k in 0..len {
            a = a.wrapping_add(b);
            unsafe { *out_ptr.add(k) = a };
        }
        return 1;
    }

    let nwords = (len * width).div_ceil(64);
    let words = unsafe { std::slice::from_raw_parts(words_ptr, nwords) };
    let bytes = words_ptr as *const u8;
    let nbytes = nwords * 8;
    let base32 = _mm256_set1_epi32(base as i32);
    let mut acc_vec = _mm256_set1_epi32(acc as i32);
    let perm7 = _mm256_set1_epi32(7);
    let mut k = 0usize;
    let mut p = 0usize;

    if width <= 25 {
        let shuf = unsafe { _mm256_loadu_si256(SHUF32[width].as_ptr() as *const __m256i) };
        let shifts = unsafe { _mm256_loadu_si256(SHIFT32[width].as_ptr() as *const __m256i) };
        let mask = _mm256_set1_epi32(((1u32 << (width as u32)) - 1) as i32);
        if width <= 4 {
            while k + 8 <= len && p + 4 <= nbytes {
                let w32 = unsafe { bytes.add(p).cast::<i32>().read_unaligned() };
                let raw = _mm256_set1_epi32(w32);
                let d = _mm256_add_epi32(
                    _mm256_and_si256(
                        _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                        mask,
                    ),
                    base32,
                );
                let res = unsafe { prefix_sum_8_i32_avx2(d, &mut acc_vec, perm7) };
                unsafe { _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, res) };
                k += 8;
                p += width;
            }
        } else if width <= 8 {
            if width == 8 {
                while k + 8 <= len && p + 8 <= nbytes {
                    let v64 = unsafe { _mm_loadl_epi64(bytes.add(p) as *const __m128i) };
                    let d = _mm256_add_epi32(_mm256_cvtepu8_epi32(v64), base32);
                    let res = unsafe { prefix_sum_8_i32_avx2(d, &mut acc_vec, perm7) };
                    unsafe { _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, res) };
                    k += 8;
                    p += 8;
                }
            } else {
                while k + 8 <= len && p + 8 <= nbytes {
                    let w64 = unsafe { bytes.add(p).cast::<i64>().read_unaligned() };
                    let raw = _mm256_set1_epi64x(w64);
                    let d = _mm256_add_epi32(
                        _mm256_and_si256(
                            _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                            mask,
                        ),
                        base32,
                    );
                    let res = unsafe { prefix_sum_8_i32_avx2(d, &mut acc_vec, perm7) };
                    unsafe { _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, res) };
                    k += 8;
                    p += width;
                }
            }
        } else if width <= 16 {
            if width == 16 {
                while k + 8 <= len && p + 16 <= nbytes {
                    let v128 = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                    let d = _mm256_add_epi32(_mm256_cvtepu16_epi32(v128), base32);
                    let res = unsafe { prefix_sum_8_i32_avx2(d, &mut acc_vec, perm7) };
                    unsafe { _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, res) };
                    k += 8;
                    p += 16;
                }
            } else {
                while k + 8 <= len && p + 16 <= nbytes {
                    let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                    let raw = _mm256_set_m128i(lo, lo);
                    let d = _mm256_add_epi32(
                        _mm256_and_si256(
                            _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                            mask,
                        ),
                        base32,
                    );
                    let res = unsafe { prefix_sum_8_i32_avx2(d, &mut acc_vec, perm7) };
                    unsafe { _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, res) };
                    k += 8;
                    p += width;
                }
            }
        } else {
            let byte_hi = (4 * width) >> 3;
            while k + 8 <= len && p + byte_hi + 16 <= nbytes {
                let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
                let hi = unsafe { _mm_loadu_si128(bytes.add(p + byte_hi) as *const __m128i) };
                let raw = _mm256_set_m128i(hi, lo);
                let d = _mm256_add_epi32(
                    _mm256_and_si256(
                        _mm256_srlv_epi32(_mm256_shuffle_epi8(raw, shuf), shifts),
                        mask,
                    ),
                    base32,
                );
                let res = unsafe { prefix_sum_8_i32_avx2(d, &mut acc_vec, perm7) };
                unsafe { _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, res) };
                k += 8;
                p += width;
            }
        }
    } else if width <= 31 {
        let shuf_a = unsafe { _mm256_loadu_si256(SHUF64_A[width].as_ptr() as *const __m256i) };
        let shift_a = unsafe { _mm256_loadu_si256(SHIFT64_A[width].as_ptr() as *const __m256i) };
        let shuf_b = unsafe { _mm256_loadu_si256(SHUF64_B[width].as_ptr() as *const __m256i) };
        let shift_b = unsafe { _mm256_loadu_si256(SHIFT64_B[width].as_ptr() as *const __m256i) };
        let mask64 = _mm256_set1_epi64x(((1u64 << (width as u32)) - 1) as i64);
        let byte_hi = (4 * width) >> 3;
        while k + 8 <= len && p + byte_hi + 16 <= nbytes {
            let lo = unsafe { _mm_loadu_si128(bytes.add(p) as *const __m128i) };
            let raw_a = _mm256_set_m128i(lo, lo);
            let va = _mm256_and_si256(
                _mm256_srlv_epi64(_mm256_shuffle_epi8(raw_a, shuf_a), shift_a),
                mask64,
            );
            let hi = unsafe { _mm_loadu_si128(bytes.add(p + byte_hi) as *const __m128i) };
            let raw_b = _mm256_set_m128i(hi, hi);
            let vb = _mm256_and_si256(
                _mm256_srlv_epi64(_mm256_shuffle_epi8(raw_b, shuf_b), shift_b),
                mask64,
            );
            let d = _mm256_add_epi32(unsafe { narrow_2x4_i64_to_8_i32_avx2(va, vb) }, base32);
            let res = unsafe { prefix_sum_8_i32_avx2(d, &mut acc_vec, perm7) };
            unsafe { _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, res) };
            k += 8;
            p += width;
        }
    } else if width == 32 {
        while k + 8 <= len && p + 32 <= nbytes {
            let v = unsafe { _mm256_loadu_si256(bytes.add(p) as *const __m256i) };
            let d = _mm256_add_epi32(v, base32);
            let res = unsafe { prefix_sum_8_i32_avx2(d, &mut acc_vec, perm7) };
            unsafe { _mm256_storeu_si256(out_ptr.add(k) as *mut __m256i, res) };
            k += 8;
            p += 32;
        }
    }

    if k < len {
        let out = unsafe { std::slice::from_raw_parts_mut(out_ptr, len) };
        let mut a = if k == 0 { acc as i32 } else { out[k - 1] };
        unsafe { unpack_i32_tail(words, width, base, out, k) };
        for idx in k..len {
            a = a.wrapping_add(out[idx]);
            out[idx] = a;
        }
    }
    1
}

// ---------------------------------------------------------------------------
// AVX2 bit-packing kernels (W = 1..=32) for i32/i64 & deltas
// ---------------------------------------------------------------------------

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn store_8_packed_u32_avx2(
    v: __m256i,
    width: usize,
    sh1: __m128i,
    sh2: __m128i,
    lo32_mask: __m256i,
    dst_bytes: *mut u8,
    p: usize,
) {
    if width <= 8 {
        let even = _mm256_and_si256(v, lo32_mask);
        let odd = _mm256_srli_epi64::<32>(v);
        let pairs = _mm256_or_si256(even, _mm256_sll_epi64(odd, sh1));
        let hi64 = _mm256_srli_si256::<8>(pairs);
        let quads = _mm256_or_si256(pairs, _mm256_sll_epi64(hi64, sh2));
        let q0 = _mm_cvtsi128_si64(_mm256_castsi256_si128(quads)) as u64;
        let q1 = _mm_cvtsi128_si64(_mm256_extracti128_si256::<1>(quads)) as u64;
        let word = q0 | (q1 << (4 * width));
        unsafe { dst_bytes.add(p).cast::<u64>().write_unaligned(word.to_le()) };
    } else if width <= 16 {
        let even = _mm256_and_si256(v, lo32_mask);
        let odd = _mm256_srli_epi64::<32>(v);
        let pairs = _mm256_or_si256(even, _mm256_sll_epi64(odd, sh1));
        let hi64 = _mm256_srli_si256::<8>(pairs);
        let quads = _mm256_or_si256(pairs, _mm256_sll_epi64(hi64, sh2));
        let q0 = _mm_cvtsi128_si64(_mm256_castsi256_si128(quads)) as u64;
        let q1 = _mm_cvtsi128_si64(_mm256_extracti128_si256::<1>(quads)) as u64;
        let (lo64, hi64) = if width == 16 {
            (q0, q1)
        } else {
            let s = 4 * width;
            (q0 | (q1 << s), q1 >> (64 - s))
        };
        unsafe {
            dst_bytes.add(p).cast::<u64>().write_unaligned(lo64.to_le());
            dst_bytes
                .add(p + 8)
                .cast::<u64>()
                .write_unaligned(hi64.to_le());
        }
    } else if width <= 21 {
        let even = _mm256_and_si256(v, lo32_mask);
        let odd = _mm256_srli_epi64::<32>(v);
        let pairs = _mm256_or_si256(even, _mm256_sll_epi64(odd, sh1));
        let mut tmp = [0u64; 4];
        unsafe { _mm256_storeu_si256(tmp.as_mut_ptr() as *mut __m256i, pairs) };
        let w2 = 2 * width;
        let lo128 = (tmp[0] as u128)
            | ((tmp[1] as u128) << w2)
            | ((tmp[2] as u128) << (2 * w2))
            | ((tmp[3] as u128) << (3 * w2));
        let hi64 = tmp[3] >> (128 - 3 * w2);
        unsafe {
            dst_bytes
                .add(p)
                .cast::<u128>()
                .write_unaligned(lo128.to_le());
            dst_bytes
                .add(p + 16)
                .cast::<u64>()
                .write_unaligned(hi64.to_le());
        }
    } else if width <= 31 {
        let even = _mm256_and_si256(v, lo32_mask);
        let odd = _mm256_srli_epi64::<32>(v);
        let pairs = _mm256_or_si256(even, _mm256_sll_epi64(odd, sh1));
        let mut tmp = [0u64; 4];
        unsafe { _mm256_storeu_si256(tmp.as_mut_ptr() as *mut __m256i, pairs) };
        let w2 = 2 * width;
        let lo128 = (tmp[0] as u128) | ((tmp[1] as u128) << w2) | ((tmp[2] as u128) << (2 * w2));
        let hi128 = ((tmp[2] as u128) >> (128 - 2 * w2)) | ((tmp[3] as u128) << (3 * w2 - 128));
        unsafe {
            dst_bytes
                .add(p)
                .cast::<u128>()
                .write_unaligned(lo128.to_le());
            dst_bytes
                .add(p + 16)
                .cast::<u128>()
                .write_unaligned(hi128.to_le());
        }
    } else {
        unsafe { _mm256_storeu_si256(dst_bytes.add(p) as *mut __m256i, v) };
    }
}

#[inline(always)]
fn pack_store_margin(width: usize) -> usize {
    if width <= 8 {
        8
    } else if width <= 16 {
        16
    } else if width <= 21 {
        24
    } else {
        32
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn pack_i32_avx2(
    src_ptr: *const i32,
    len: usize,
    base: i64,
    width: usize,
    dst_ptr: *mut u64,
) {
    if len == 0 || width == 0 {
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    let nwords = (len * width).div_ceil(64);
    let dst = unsafe { std::slice::from_raw_parts_mut(dst_ptr, nwords) };
    if width == 64 {
        for i in 0..len {
            dst[i] = (src[i] as i64).wrapping_sub(base) as u64;
        }
        return;
    }
    let mut k = 0usize;
    if width <= 32 {
        let dst_bytes = dst_ptr as *mut u8;
        let nbytes = nwords * 8;
        let margin = pack_store_margin(width);
        let base32 = _mm256_set1_epi32(base as i32);
        let mask32 = _mm256_set1_epi32(if width == 32 {
            -1i32
        } else {
            ((1u32 << (width as u32)) - 1) as i32
        });
        let lo32_mask = _mm256_set1_epi64x(0xFFFF_FFFF);
        let sh1 = _mm_cvtsi32_si128(width as i32);
        let sh2 = _mm_cvtsi32_si128((2 * width) as i32);
        let mut p = 0usize;
        if width == 32 {
            while k + 8 <= len && p + 32 <= nbytes {
                let raw = unsafe { _mm256_loadu_si256(src_ptr.add(k) as *const __m256i) };
                let v = _mm256_sub_epi32(raw, base32);
                unsafe { _mm256_storeu_si256(dst_bytes.add(p) as *mut __m256i, v) };
                k += 8;
                p += 32;
            }
        } else {
            while k + 8 <= len && p + margin <= nbytes {
                let raw = unsafe { _mm256_loadu_si256(src_ptr.add(k) as *const __m256i) };
                let v = _mm256_and_si256(_mm256_sub_epi32(raw, base32), mask32);
                unsafe { store_8_packed_u32_avx2(v, width, sh1, sh2, lo32_mask, dst_bytes, p) };
                k += 8;
                p += width;
            }
        }
    }
    if k < len {
        let w = width as u32;
        let mask = (1u64 << w) - 1;
        let bit_pos = k * width;
        let mut out_i = bit_pos >> 6;
        let mut bits = (bit_pos & 63) as u32;
        let mut acc = if bits > 0 {
            dst[out_i] & ((1u64 << bits) - 1)
        } else {
            0
        };
        for &x in &src[k..] {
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
    } else {
        let rem = (len * width) & 63;
        if rem != 0 {
            dst[nwords - 1] &= (1u64 << (rem as u32)) - 1;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn pack_deltas_i32_avx2(
    src_ptr: *const i32,
    len: usize,
    base: i64,
    width: usize,
    dst_ptr: *mut u64,
) {
    let count = len.saturating_sub(1);
    if count == 0 || width == 0 {
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    let nwords = (count * width).div_ceil(64);
    let dst = unsafe { std::slice::from_raw_parts_mut(dst_ptr, nwords) };
    if width == 64 {
        for k in 0..count {
            dst[k] = ((src[k + 1] as i64) - (src[k] as i64)).wrapping_sub(base) as u64;
        }
        return;
    }
    let mut k = 0usize;
    if width <= 32 {
        let dst_bytes = dst_ptr as *mut u8;
        let nbytes = nwords * 8;
        let margin = pack_store_margin(width);
        let base32 = _mm256_set1_epi32(base as i32);
        let mask32 = _mm256_set1_epi32(if width == 32 {
            -1i32
        } else {
            ((1u32 << (width as u32)) - 1) as i32
        });
        let lo32_mask = _mm256_set1_epi64x(0xFFFF_FFFF);
        let sh1 = _mm_cvtsi32_si128(width as i32);
        let sh2 = _mm_cvtsi32_si128((2 * width) as i32);
        let mut p = 0usize;
        if width == 32 {
            while k + 8 <= count && p + 32 <= nbytes {
                let v0 = unsafe { _mm256_loadu_si256(src_ptr.add(k) as *const __m256i) };
                let v1 = unsafe { _mm256_loadu_si256(src_ptr.add(k + 1) as *const __m256i) };
                let v = _mm256_sub_epi32(_mm256_sub_epi32(v1, v0), base32);
                unsafe { _mm256_storeu_si256(dst_bytes.add(p) as *mut __m256i, v) };
                k += 8;
                p += 32;
            }
        } else {
            while k + 8 <= count && p + margin <= nbytes {
                let v0 = unsafe { _mm256_loadu_si256(src_ptr.add(k) as *const __m256i) };
                let v1 = unsafe { _mm256_loadu_si256(src_ptr.add(k + 1) as *const __m256i) };
                let v =
                    _mm256_and_si256(_mm256_sub_epi32(_mm256_sub_epi32(v1, v0), base32), mask32);
                unsafe { store_8_packed_u32_avx2(v, width, sh1, sh2, lo32_mask, dst_bytes, p) };
                k += 8;
                p += width;
            }
        }
    }
    if k < count {
        let w = width as u32;
        let mask = (1u64 << w) - 1;
        let bit_pos = k * width;
        let mut out_i = bit_pos >> 6;
        let mut bits = (bit_pos & 63) as u32;
        let mut acc = if bits > 0 {
            dst[out_i] & ((1u64 << bits) - 1)
        } else {
            0
        };
        let mut prev = src[k] as i64;
        for &x in &src[k + 1..] {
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
    } else {
        let rem = (count * width) & 63;
        if rem != 0 {
            dst[nwords - 1] &= (1u64 << (rem as u32)) - 1;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn pack_i64_avx2(
    src_ptr: *const i64,
    len: usize,
    base: i64,
    width: usize,
    dst_ptr: *mut u64,
) {
    if len == 0 || width == 0 {
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    let nwords = (len * width).div_ceil(64);
    let dst = unsafe { std::slice::from_raw_parts_mut(dst_ptr, nwords) };
    if width == 64 {
        let base64 = _mm256_set1_epi64x(base);
        let mut i = 0usize;
        while i + 4 <= len {
            let v = unsafe { _mm256_loadu_si256(src_ptr.add(i) as *const __m256i) };
            unsafe {
                _mm256_storeu_si256(dst_ptr.add(i) as *mut __m256i, _mm256_sub_epi64(v, base64))
            };
            i += 4;
        }
        while i < len {
            dst[i] = src[i].wrapping_sub(base) as u64;
            i += 1;
        }
        return;
    }
    let mut k = 0usize;
    if width <= 32 {
        let dst_bytes = dst_ptr as *mut u8;
        let nbytes = nwords * 8;
        let margin = pack_store_margin(width);
        let base64 = _mm256_set1_epi64x(base);
        let mask32 = _mm256_set1_epi32(if width == 32 {
            -1i32
        } else {
            ((1u32 << (width as u32)) - 1) as i32
        });
        let lo32_mask = _mm256_set1_epi64x(0xFFFF_FFFF);
        let sh1 = _mm_cvtsi32_si128(width as i32);
        let sh2 = _mm_cvtsi32_si128((2 * width) as i32);
        let mut p = 0usize;
        while k + 8 <= len && p + margin <= nbytes {
            let a = _mm256_sub_epi64(
                unsafe { _mm256_loadu_si256(src_ptr.add(k) as *const __m256i) },
                base64,
            );
            let b = _mm256_sub_epi64(
                unsafe { _mm256_loadu_si256(src_ptr.add(k + 4) as *const __m256i) },
                base64,
            );
            let v = _mm256_and_si256(unsafe { narrow_2x4_i64_to_8_i32_avx2(a, b) }, mask32);
            unsafe { store_8_packed_u32_avx2(v, width, sh1, sh2, lo32_mask, dst_bytes, p) };
            k += 8;
            p += width;
        }
    }
    if k < len {
        let w = width as u32;
        let mask = (1u64 << w) - 1;
        let bit_pos = k * width;
        let mut out_i = bit_pos >> 6;
        let mut bits = (bit_pos & 63) as u32;
        let mut acc = if bits > 0 {
            dst[out_i] & ((1u64 << bits) - 1)
        } else {
            0
        };
        for &x in &src[k..] {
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
    } else {
        let rem = (len * width) & 63;
        if rem != 0 {
            dst[nwords - 1] &= (1u64 << (rem as u32)) - 1;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn pack_deltas_i64_avx2(
    src_ptr: *const i64,
    len: usize,
    base: i64,
    width: usize,
    dst_ptr: *mut u64,
) {
    let count = len.saturating_sub(1);
    if count == 0 || width == 0 {
        return;
    }
    let src = unsafe { std::slice::from_raw_parts(src_ptr, len) };
    let nwords = (count * width).div_ceil(64);
    let dst = unsafe { std::slice::from_raw_parts_mut(dst_ptr, nwords) };
    if width == 64 {
        for k in 0..count {
            dst[k] = src[k + 1].wrapping_sub(src[k]).wrapping_sub(base) as u64;
        }
        return;
    }
    let mut k = 0usize;
    if width <= 32 {
        let dst_bytes = dst_ptr as *mut u8;
        let nbytes = nwords * 8;
        let margin = pack_store_margin(width);
        let base64 = _mm256_set1_epi64x(base);
        let mask32 = _mm256_set1_epi32(if width == 32 {
            -1i32
        } else {
            ((1u32 << (width as u32)) - 1) as i32
        });
        let lo32_mask = _mm256_set1_epi64x(0xFFFF_FFFF);
        let sh1 = _mm_cvtsi32_si128(width as i32);
        let sh2 = _mm_cvtsi32_si128((2 * width) as i32);
        let mut p = 0usize;
        while k + 8 <= count && p + margin <= nbytes {
            let a0 = unsafe { _mm256_loadu_si256(src_ptr.add(k) as *const __m256i) };
            let a1 = unsafe { _mm256_loadu_si256(src_ptr.add(k + 1) as *const __m256i) };
            let b0 = unsafe { _mm256_loadu_si256(src_ptr.add(k + 4) as *const __m256i) };
            let b1 = unsafe { _mm256_loadu_si256(src_ptr.add(k + 5) as *const __m256i) };
            let a = _mm256_sub_epi64(_mm256_sub_epi64(a1, a0), base64);
            let b = _mm256_sub_epi64(_mm256_sub_epi64(b1, b0), base64);
            let v = _mm256_and_si256(unsafe { narrow_2x4_i64_to_8_i32_avx2(a, b) }, mask32);
            unsafe { store_8_packed_u32_avx2(v, width, sh1, sh2, lo32_mask, dst_bytes, p) };
            k += 8;
            p += width;
        }
    }
    if k < count {
        let w = width as u32;
        let mask = (1u64 << w) - 1;
        let bit_pos = k * width;
        let mut out_i = bit_pos >> 6;
        let mut bits = (bit_pos & 63) as u32;
        let mut acc = if bits > 0 {
            dst[out_i] & ((1u64 << bits) - 1)
        } else {
            0
        };
        for idx in k..count {
            let d = src[idx + 1].wrapping_sub(src[idx]);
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
    } else {
        let rem = (count * width) & 63;
        if rem != 0 {
            dst[nwords - 1] &= (1u64 << (rem as u32)) - 1;
        }
    }
}

// ---------------------------------------------------------------------------
// AVX2 page_plan_i32 and page_plan_i64 (single-pass per 128-elem miniblock)
// ---------------------------------------------------------------------------

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn hmin_i32(v: __m256i) -> i32 {
    let hi = _mm256_extracti128_si256::<1>(v);
    let lo = _mm256_castsi256_si128(v);
    let m1 = _mm_min_epi32(lo, hi);
    let m2 = _mm_min_epi32(m1, _mm_shuffle_epi32::<0x4E>(m1));
    let m3 = _mm_min_epi32(m2, _mm_shuffle_epi32::<0xB1>(m2));
    _mm_cvtsi128_si32(m3)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn hmax_i32(v: __m256i) -> i32 {
    let hi = _mm256_extracti128_si256::<1>(v);
    let lo = _mm256_castsi256_si128(v);
    let m1 = _mm_max_epi32(lo, hi);
    let m2 = _mm_max_epi32(m1, _mm_shuffle_epi32::<0x4E>(m1));
    let m3 = _mm_max_epi32(m2, _mm_shuffle_epi32::<0xB1>(m2));
    _mm_cvtsi128_si32(m3)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn hsum_i32(v: __m256i) -> i32 {
    let hi = _mm256_extracti128_si256::<1>(v);
    let lo = _mm256_castsi256_si128(v);
    let s1 = _mm_add_epi32(lo, hi);
    let s2 = _mm_add_epi32(s1, _mm_shuffle_epi32::<0x4E>(s1));
    let s3 = _mm_add_epi32(s2, _mm_shuffle_epi32::<0xB1>(s2));
    _mm_cvtsi128_si32(s3)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn min_i64x4(a: __m256i, b: __m256i) -> __m256i {
    let gt = _mm256_cmpgt_epi64(a, b);
    _mm256_blendv_epi8(a, b, gt)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn max_i64x4(a: __m256i, b: __m256i) -> __m256i {
    let gt = _mm256_cmpgt_epi64(a, b);
    _mm256_blendv_epi8(b, a, gt)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn hminmax_i64(vmin: __m256i, vmax: __m256i) -> (i64, i64) {
    let mut a = [0i64; 4];
    let mut b = [0i64; 4];
    unsafe {
        _mm256_storeu_si256(a.as_mut_ptr() as *mut __m256i, vmin);
        _mm256_storeu_si256(b.as_mut_ptr() as *mut __m256i, vmax);
    }
    let mn = a[0].min(a[1]).min(a[2].min(a[3]));
    let mx = b[0].max(b[1]).max(b[2].max(b[3]));
    (mn, mx)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn hsum_i64(v: __m256i) -> i64 {
    let mut a = [0i64; 4];
    unsafe { _mm256_storeu_si256(a.as_mut_ptr() as *mut __m256i, v) };
    a[0] + a[1] + a[2] + a[3]
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn page_plan_i32_avx2(
    src_ptr: *const i32,
    len: usize,
    runs_allowed: usize,
    frame_bases: *mut i64,
    frame_widths: *mut u8,
    delta_bases: *mut i64,
    delta_widths: *mut u8,
    out_stats: *mut i64,
) {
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

    for b in 0..nb_frame {
        let p = b * PAGE_MINIBLOCK;
        let m = PAGE_MINIBLOCK.min(len - p);
        let count_runs = runs_allowed != 0 && len > 1 && runs <= limit;

        if m == PAGE_MINIBLOCK && p + PAGE_MINIBLOCK < len {
            // Full 128-element miniblock with 128 deltas (src[p..p+129] is in bounds).
            let mut vmin = unsafe { _mm256_loadu_si256(src_ptr.add(p) as *const __m256i) };
            let mut vmax = vmin;
            let v1_0 = unsafe { _mm256_loadu_si256(src_ptr.add(p + 1) as *const __m256i) };
            let mut dmin = _mm256_sub_epi32(v1_0, vmin);
            let mut dmax = dmin;
            let mut eq_acc = if count_runs {
                _mm256_sub_epi32(_mm256_setzero_si256(), _mm256_cmpeq_epi32(vmin, v1_0))
            } else {
                _mm256_setzero_si256()
            };

            if count_runs {
                let mut i = 8usize;
                while i < PAGE_MINIBLOCK {
                    let v0 = unsafe { _mm256_loadu_si256(src_ptr.add(p + i) as *const __m256i) };
                    let v1 =
                        unsafe { _mm256_loadu_si256(src_ptr.add(p + i + 1) as *const __m256i) };
                    vmin = _mm256_min_epi32(vmin, v0);
                    vmax = _mm256_max_epi32(vmax, v0);
                    let d = _mm256_sub_epi32(v1, v0);
                    dmin = _mm256_min_epi32(dmin, d);
                    dmax = _mm256_max_epi32(dmax, d);
                    eq_acc = _mm256_sub_epi32(eq_acc, _mm256_cmpeq_epi32(v0, v1));
                    i += 8;
                }
            } else {
                let mut i = 8usize;
                while i < PAGE_MINIBLOCK {
                    let v0 = unsafe { _mm256_loadu_si256(src_ptr.add(p + i) as *const __m256i) };
                    let v1 =
                        unsafe { _mm256_loadu_si256(src_ptr.add(p + i + 1) as *const __m256i) };
                    vmin = _mm256_min_epi32(vmin, v0);
                    vmax = _mm256_max_epi32(vmax, v0);
                    let d = _mm256_sub_epi32(v1, v0);
                    dmin = _mm256_min_epi32(dmin, d);
                    dmax = _mm256_max_epi32(dmax, d);
                    i += 8;
                }
            }

            let mn32 = unsafe { hmin_i32(vmin) };
            let mx32 = unsafe { hmax_i32(vmax) };
            overall_min = overall_min.min(mn32);
            overall_max = overall_max.max(mx32);
            let mn = mn32 as i64;
            let mx = mx32 as i64;
            let w = bit_width_u64((mx - mn) as u64);
            unsafe {
                *frame_bases.add(b) = mn;
                *frame_widths.add(b) = w as u8;
            }
            frame_cost += 2 + ((PAGE_MINIBLOCK * w).div_ceil(64) as i64);

            // Check whether i32 delta subtraction could have overflowed signed i32.
            let next_v = src[p + PAGE_MINIBLOCK];
            let span_mn = mn32.min(next_v) as i64;
            let span_mx = mx32.max(next_v) as i64;
            let (dmn, dmx) = if span_mx - span_mn <= i32::MAX as i64 {
                (unsafe { hmin_i32(dmin) } as i64, unsafe { hmax_i32(dmax) }
                    as i64)
            } else {
                let d0 = (src[p + 1] as i64) - (src[p] as i64);
                let mut lo = d0;
                let mut hi = d0;
                for i in 1..PAGE_MINIBLOCK {
                    let d = (src[p + i + 1] as i64) - (src[p + i] as i64);
                    lo = lo.min(d);
                    hi = hi.max(d);
                }
                (lo, hi)
            };
            let dw = bit_width_u64(dmx.wrapping_sub(dmn) as u64);
            unsafe {
                *delta_bases.add(b) = dmn;
                *delta_widths.add(b) = dw as u8;
            }
            delta_cost += 2 + ((PAGE_MINIBLOCK * dw).div_ceil(64) as i64);

            if count_runs {
                let eq_cnt = unsafe { hsum_i32(eq_acc) } as usize;
                runs += PAGE_MINIBLOCK - eq_cnt;
                if runs > limit {
                    runs = limit + 1;
                }
            }
        } else {
            // Final partial miniblock (or exact last 128-element miniblock with 127 deltas).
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

                if count_runs {
                    for i in 0..md {
                        runs += (src[p + i + 1] != src[p + i]) as usize;
                    }
                    if runs > limit {
                        runs = limit + 1;
                    }
                }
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

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn page_plan_i64_avx2(
    src_ptr: *const i64,
    len: usize,
    runs_allowed: usize,
    frame_bases: *mut i64,
    frame_widths: *mut u8,
    delta_bases: *mut i64,
    delta_widths: *mut u8,
    out_stats: *mut i64,
) {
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

    for b in 0..nb_frame {
        let p = b * PAGE_MINIBLOCK;
        let m = PAGE_MINIBLOCK.min(len - p);
        let count_runs = runs_allowed != 0 && len > 1 && runs <= limit;

        if m == PAGE_MINIBLOCK && p + PAGE_MINIBLOCK < len {
            let mut vmin = unsafe { _mm256_loadu_si256(src_ptr.add(p) as *const __m256i) };
            let mut vmax = vmin;
            let v1_0 = unsafe { _mm256_loadu_si256(src_ptr.add(p + 1) as *const __m256i) };
            let mut dmin = _mm256_sub_epi64(v1_0, vmin);
            let mut dmax = dmin;
            let mut eq_acc = if count_runs {
                _mm256_sub_epi64(_mm256_setzero_si256(), _mm256_cmpeq_epi64(vmin, v1_0))
            } else {
                _mm256_setzero_si256()
            };

            if count_runs {
                let mut i = 4usize;
                while i < PAGE_MINIBLOCK {
                    let v0 = unsafe { _mm256_loadu_si256(src_ptr.add(p + i) as *const __m256i) };
                    let v1 =
                        unsafe { _mm256_loadu_si256(src_ptr.add(p + i + 1) as *const __m256i) };
                    vmin = unsafe { min_i64x4(vmin, v0) };
                    vmax = unsafe { max_i64x4(vmax, v0) };
                    let d = _mm256_sub_epi64(v1, v0);
                    dmin = unsafe { min_i64x4(dmin, d) };
                    dmax = unsafe { max_i64x4(dmax, d) };
                    eq_acc = _mm256_sub_epi64(eq_acc, _mm256_cmpeq_epi64(v0, v1));
                    i += 4;
                }
            } else {
                let mut i = 4usize;
                while i < PAGE_MINIBLOCK {
                    let v0 = unsafe { _mm256_loadu_si256(src_ptr.add(p + i) as *const __m256i) };
                    let v1 =
                        unsafe { _mm256_loadu_si256(src_ptr.add(p + i + 1) as *const __m256i) };
                    vmin = unsafe { min_i64x4(vmin, v0) };
                    vmax = unsafe { max_i64x4(vmax, v0) };
                    let d = _mm256_sub_epi64(v1, v0);
                    dmin = unsafe { min_i64x4(dmin, d) };
                    dmax = unsafe { max_i64x4(dmax, d) };
                    i += 4;
                }
            }

            let (mn, mx) = unsafe { hminmax_i64(vmin, vmax) };
            overall_min = overall_min.min(mn);
            overall_max = overall_max.max(mx);
            let w = bit_width_u64(mx.wrapping_sub(mn) as u64);
            unsafe {
                *frame_bases.add(b) = mn;
                *frame_widths.add(b) = w as u8;
            }
            frame_cost += 2 + ((PAGE_MINIBLOCK * w).div_ceil(64) as i64);

            let (dmn, dmx) = unsafe { hminmax_i64(dmin, dmax) };
            let dw = bit_width_u64(dmx.wrapping_sub(dmn) as u64);
            unsafe {
                *delta_bases.add(b) = dmn;
                *delta_widths.add(b) = dw as u8;
            }
            delta_cost += 2 + ((PAGE_MINIBLOCK * dw).div_ceil(64) as i64);

            if count_runs {
                let eq_cnt = unsafe { hsum_i64(eq_acc) } as usize;
                runs += PAGE_MINIBLOCK - eq_cnt;
                if runs > limit {
                    runs = limit + 1;
                }
            }
        } else {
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

                if count_runs {
                    for i in 0..md {
                        runs += (src[p + i + 1] != src[p + i]) as usize;
                    }
                    if runs > limit {
                        runs = limit + 1;
                    }
                }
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

// ---------------------------------------------------------------------------
// Whole-page AVX2 loops (single runtime feature check per page!)
// ---------------------------------------------------------------------------

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn pack_frame_plan_i64_avx2(
    src: *const i64,
    len: usize,
    bases: *const i64,
    widths: *const u8,
    dst: *mut u64,
) {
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
            unsafe { pack_i64_avx2(src.add(p), m, base, width, dst.add(out)) };
            out += nw;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn pack_delta_plan_i64_avx2(
    src: *const i64,
    len: usize,
    bases: *const i64,
    widths: *const u8,
    dst: *mut u64,
) {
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
            unsafe { pack_deltas_i64_avx2(src.add(k), m + 1, base, width, dst.add(out)) };
            out += nw;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn pack_frame_plan_i32_avx2(
    src: *const i32,
    len: usize,
    bases: *const i64,
    widths: *const u8,
    dst: *mut u64,
) {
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
            unsafe { pack_i32_avx2(src.add(p), m, base, width, dst.add(out)) };
            out += nw;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn pack_delta_plan_i32_avx2(
    src: *const i32,
    len: usize,
    bases: *const i64,
    widths: *const u8,
    dst: *mut u64,
) {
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
            unsafe { pack_deltas_i32_avx2(src.add(k), m + 1, base, width, dst.add(out)) };
            out += nw;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn decode_blocks_i64_avx2(
    words: *const u64,
    mut pos: usize,
    stop: usize,
    out: *mut i64,
    count: usize,
) -> i64 {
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
        unsafe { unpack_i64_avx2(wp, width, base, out.add(p), m) };
        pos += nw;
        p += m;
    }
    pos as i64
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn decode_blocks_i32_avx2(
    words: *const u64,
    mut pos: usize,
    stop: usize,
    out: *mut i32,
    count: usize,
) -> i64 {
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
        unsafe { unpack_i32_avx2(wp, width, base, out.add(p), m) };
        pos += nw;
        p += m;
    }
    pos as i64
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
pub(crate) unsafe fn decode_delta_blocks_i32_checked_avx2(
    words: *const u64,
    mut pos: usize,
    stop: usize,
    mut acc: i64,
    out: *mut i32,
    count: usize,
) -> i64 {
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
        if unsafe { unpack_delta_i32_checked_avx2(wp, width, base, acc, out.add(p), m) } == 0 {
            return -2;
        }
        acc = unsafe { *out.add(p + m - 1) } as i64;
        pos += nw;
        p += m;
    }
    pos as i64
}

// ---------------------------------------------------------------------------
// RLE expansion & frame_blocks_fit_i32
// ---------------------------------------------------------------------------

/// Pre-scan miniblock headers to check whether all frame-packed values fit in signed `i32`.
/// Returns 1 if all fit, 0 if valid headers but some block may exceed `i32`, -1 if malformed/truncated.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_frame_blocks_fit_i32(
    words: *const u64,
    mut pos: usize,
    stop: usize,
    count: usize,
) -> i64 {
    let min32 = i32::MIN as i64;
    let max32 = i32::MAX as i64;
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
        pos += nw;
        if width > 32 || base < min32 || base > max32 {
            return 0;
        }
        let max_off: i64 = if width == 32 {
            0xFFFF_FFFF
        } else {
            (1i64 << (width as u32)) - 1
        };
        if max32 - base < max_off {
            return 0;
        }
        p += m;
    }
    1
}

/// Expands `r` RLE runs `(values[k], lengths[k])` into `out[0..n]` as `i64`.
/// Returns `-1` on success, `k >= 0` on invalid run length at index `k`, or `-(p + 2)` if total != n.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_rle_expand_i64(
    values: *const i64,
    lengths: *const i64,
    r: usize,
    out: *mut i64,
    n: usize,
) -> i64 {
    let mut p = 0usize;
    for k in 0..r {
        let l = unsafe { *lengths.add(k) };
        if l < 1 || l > (n - p) as i64 {
            return k as i64;
        }
        let li = l as usize;
        let v = unsafe { *values.add(k) };
        if li > 0 {
            unsafe { std::slice::from_raw_parts_mut(out.add(p), li) }.fill(v);
        }
        p += li;
    }
    if p != n {
        return -(p as i64) - 2;
    }
    -1
}

/// Expands `r` RLE runs `(values[k], lengths[k])` into `out[0..n]` as `i32` (caller verified values fit).
/// Returns `-1` on success, `k >= 0` on invalid run length at index `k`, or `-(p + 2)` if total != n.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_rle_expand_i32(
    values: *const i64,
    lengths: *const i64,
    r: usize,
    out: *mut i32,
    n: usize,
) -> i64 {
    let mut p = 0usize;
    for k in 0..r {
        let l = unsafe { *lengths.add(k) };
        if l < 1 || l > (n - p) as i64 {
            return k as i64;
        }
        let li = l as usize;
        let v = unsafe { *values.add(k) } as i32;
        if li > 0 {
            unsafe { std::slice::from_raw_parts_mut(out.add(p), li) }.fill(v);
        }
        p += li;
    }
    if p != n {
        return -(p as i64) - 2;
    }
    -1
}

// ---------------------------------------------------------------------------
// OCaml tagged `int array` <-> Bigarray (i32 / i64) copy kernels
// ---------------------------------------------------------------------------

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn copy_i32_to_tagged_ints_avx2(src: *const i32, dst: *mut i64, len: usize) {
    let ones = _mm256_set1_epi64x(1);
    let mut k = 0usize;
    while k + 4 <= len {
        let v32 = unsafe { _mm_loadu_si128(src.add(k) as *const __m128i) };
        let v64 = _mm256_cvtepi32_epi64(v32);
        let tagged = _mm256_or_si256(_mm256_add_epi64(v64, v64), ones);
        unsafe { _mm256_storeu_si256(dst.add(k) as *mut __m256i, tagged) };
        k += 4;
    }
    while k < len {
        let v = unsafe { *src.add(k) } as i64;
        unsafe { *dst.add(k) = (v << 1) | 1 };
        k += 1;
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn copy_i64_to_tagged_ints_avx2(src: *const i64, dst: *mut i64, len: usize) {
    let ones = _mm256_set1_epi64x(1);
    let mut k = 0usize;
    while k + 4 <= len {
        let v64 = unsafe { _mm256_loadu_si256(src.add(k) as *const __m256i) };
        let tagged = _mm256_or_si256(_mm256_add_epi64(v64, v64), ones);
        unsafe { _mm256_storeu_si256(dst.add(k) as *mut __m256i, tagged) };
        k += 4;
    }
    while k < len {
        let v = unsafe { *src.add(k) };
        unsafe { *dst.add(k) = (v << 1) | 1 };
        k += 1;
    }
}

/// Copies `len` `i32` values into OCaml tagged `int` slots (`(v << 1) | 1`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_copy_i32_to_tagged_ints(src: *const i32, dst: *mut i64, len: usize) {
    if len == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if len >= 4 && is_x86_feature_detected!("avx2") {
        unsafe { copy_i32_to_tagged_ints_avx2(src, dst, len) };
        return;
    }
    for k in 0..len {
        let v = unsafe { *src.add(k) } as i64;
        unsafe { *dst.add(k) = (v << 1) | 1 };
    }
}

/// Copies `len` `i64` values into OCaml tagged `int` slots (`(v << 1) | 1`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_copy_i64_to_tagged_ints(src: *const i64, dst: *mut i64, len: usize) {
    if len == 0 {
        return;
    }
    #[cfg(target_arch = "x86_64")]
    if len >= 4 && is_x86_feature_detected!("avx2") {
        unsafe { copy_i64_to_tagged_ints_avx2(src, dst, len) };
        return;
    }
    for k in 0..len {
        let v = unsafe { *src.add(k) };
        unsafe { *dst.add(k) = (v << 1) | 1 };
    }
}

/// Copies `len` OCaml tagged `int` values into `i32` slots while every value fits in signed `i32`.
/// Returns `len` if all fit, or the first index `k < len` that does not fit (with `0..k` copied).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_try_copy_tagged_ints_to_i32(
    src: *const i64,
    dst: *mut i32,
    len: usize,
) -> usize {
    let min32 = i32::MIN as i64;
    let max32 = i32::MAX as i64;
    let mut k = 0usize;
    while k + 4 <= len {
        let v0 = unsafe { *src.add(k) } >> 1;
        let v1 = unsafe { *src.add(k + 1) } >> 1;
        let v2 = unsafe { *src.add(k + 2) } >> 1;
        let v3 = unsafe { *src.add(k + 3) } >> 1;
        let ok = ((v0 >= min32) & (v0 <= max32))
            & ((v1 >= min32) & (v1 <= max32))
            & ((v2 >= min32) & (v2 <= max32))
            & ((v3 >= min32) & (v3 <= max32));
        if !ok {
            break;
        }
        unsafe {
            *dst.add(k) = v0 as i32;
            *dst.add(k + 1) = v1 as i32;
            *dst.add(k + 2) = v2 as i32;
            *dst.add(k + 3) = v3 as i32;
        }
        k += 4;
    }
    while k < len {
        let v = unsafe { *src.add(k) } >> 1;
        if v < min32 || v > max32 {
            return k;
        }
        unsafe { *dst.add(k) = v as i32 };
        k += 1;
    }
    len
}

/// Copies `len` OCaml tagged `int` values into `i64` slots.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_copy_tagged_ints_to_i64(src: *const i64, dst: *mut i64, len: usize) {
    let mut k = 0usize;
    while k + 4 <= len {
        unsafe {
            *dst.add(k) = *src.add(k) >> 1;
            *dst.add(k + 1) = *src.add(k + 1) >> 1;
            *dst.add(k + 2) = *src.add(k + 2) >> 1;
            *dst.add(k + 3) = *src.add(k + 3) >> 1;
        }
        k += 4;
    }
    while k < len {
        unsafe { *dst.add(k) = *src.add(k) >> 1 };
        k += 1;
    }
}

#[cfg(all(test, target_arch = "x86_64"))]
mod tests {
    use super::*;

    fn lcg(state: &mut u64) -> u64 {
        *state = state
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        *state
    }

    fn pack_i64_ref(src: &[i64], base: i64, width: usize) -> Vec<u64> {
        let len = src.len();
        if len == 0 || width == 0 {
            return vec![];
        }
        let nwords = (len * width).div_ceil(64);
        let mut dst = vec![0u64; nwords];
        if width == 64 {
            for i in 0..len {
                dst[i] = src[i].wrapping_sub(base) as u64;
            }
            return dst;
        }
        let w = width as u32;
        let mask = (1u64 << w) - 1;
        let mut acc = 0u64;
        let mut bits = 0u32;
        let mut out_i = 0usize;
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
        dst
    }

    #[test]
    fn test_avx2_pack_unpack_all_widths() {
        if !is_x86_feature_detected!("avx2") {
            return;
        }
        let mut rng = 0x1234_5678_9abc_def0u64;
        let lens = [
            0usize, 1, 2, 7, 8, 9, 15, 16, 17, 31, 32, 63, 64, 65, 127, 128, 129, 256,
        ];
        for &len in &lens {
            for width in 0..=64usize {
                let mask: u64 = if width == 0 {
                    0
                } else if width == 64 {
                    u64::MAX
                } else {
                    (1u64 << (width as u32)) - 1
                };
                let base64: i64 = (lcg(&mut rng) as i64) >> 10;
                let base32: i64 = if width <= 32 {
                    let span = mask as i64;
                    let lo = i32::MIN as i64;
                    let hi = (i32::MAX as i64) - span;
                    if hi >= lo {
                        lo + ((lcg(&mut rng) % ((hi - lo + 1) as u64)) as i64)
                    } else {
                        lo
                    }
                } else {
                    0
                };

                // Test i64 pack + unpack
                let src64: Vec<i64> = (0..len)
                    .map(|_| base64.wrapping_add((lcg(&mut rng) & mask) as i64))
                    .collect();
                let expected_words = pack_i64_ref(&src64, base64, width);
                let mut got_words = vec![0xDEAD_BEEF_CAFE_BABEu64; expected_words.len()];
                unsafe {
                    pack_i64_avx2(src64.as_ptr(), len, base64, width, got_words.as_mut_ptr());
                }
                assert_eq!(
                    got_words, expected_words,
                    "pack_i64 mismatch len={len} w={width}"
                );

                let mut out64 = vec![0i64; len];
                unsafe {
                    unpack_i64_avx2(
                        expected_words.as_ptr(),
                        width,
                        base64,
                        out64.as_mut_ptr(),
                        len,
                    );
                }
                assert_eq!(out64, src64, "unpack_i64 mismatch len={len} w={width}");

                // Test i32 pack + unpack for width <= 32
                if width <= 32 {
                    let src32: Vec<i32> = (0..len)
                        .map(|_| base32.wrapping_add((lcg(&mut rng) & mask) as i64) as i32)
                        .collect();
                    let src32_as64: Vec<i64> = src32.iter().map(|&x| x as i64).collect();
                    let expected_w32 = pack_i64_ref(&src32_as64, base32, width);
                    let mut got_w32 = vec![0xAAAA_BBBB_CCCC_DDDDu64; expected_w32.len()];
                    unsafe {
                        pack_i32_avx2(src32.as_ptr(), len, base32, width, got_w32.as_mut_ptr());
                    }
                    assert_eq!(
                        got_w32, expected_w32,
                        "pack_i32 mismatch len={len} w={width}"
                    );

                    let mut out32 = vec![0i32; len];
                    unsafe {
                        unpack_i32_avx2(
                            expected_w32.as_ptr(),
                            width,
                            base32,
                            out32.as_mut_ptr(),
                            len,
                        );
                    }
                    assert_eq!(out32, src32, "unpack_i32 mismatch len={len} w={width}");
                }
            }
        }
    }

    #[test]
    fn test_avx2_pack_deltas_and_delta_checked() {
        if !is_x86_feature_detected!("avx2") {
            return;
        }
        let mut rng = 0x9876_5432_10fe_dcba;
        for &len in &[1usize, 2, 8, 9, 16, 17, 64, 128, 129, 257] {
            for width in 0..=32usize {
                let mask: u64 = if width == 0 {
                    0
                } else if width == 32 {
                    0xFFFF_FFFF
                } else {
                    (1u64 << (width as u32)) - 1
                };
                // Generate i32 series whose deltas fit in width bits
                let base_d: i64 = -((mask as i64) / 2).min(100_000);
                let mut cur: i64 = 0;
                let mut vals32 = Vec::with_capacity(len);
                vals32.push(cur as i32);
                let mut deltas = Vec::with_capacity(len - 1);
                for _ in 1..len {
                    let u = (lcg(&mut rng) & mask).min(200_000);
                    let d = base_d + (u as i64);
                    if cur + d > i32::MAX as i64 || cur + d < i32::MIN as i64 {
                        deltas.push(0i64);
                    } else {
                        cur += d;
                        deltas.push(d);
                    }
                    vals32.push(cur as i32);
                }
                if len <= 1 {
                    continue;
                }
                let dmin = *deltas.iter().min().unwrap();
                let dmax = *deltas.iter().max().unwrap();
                let dw = bit_width_u64(dmax.wrapping_sub(dmin) as u64);
                let expected = pack_i64_ref(&deltas, dmin, dw);
                let mut got = vec![0x5555_5555_5555_5555u64; expected.len()];
                unsafe {
                    pack_deltas_i32_avx2(vals32.as_ptr(), len, dmin, dw, got.as_mut_ptr());
                }
                assert_eq!(got, expected, "pack_deltas_i32 mismatch len={len} dw={dw}");

                let mut out_avx = vec![0i32; len - 1];
                let mut out_ref = vec![0i32; len - 1];
                let ok_avx = unsafe {
                    unpack_delta_i32_checked_avx2(
                        expected.as_ptr(),
                        dw,
                        dmin,
                        vals32[0] as i64,
                        out_avx.as_mut_ptr(),
                        len - 1,
                    )
                };
                let ok_ref = unsafe {
                    unpack_delta_i32_checked_scalar(
                        expected.as_ptr(),
                        dw,
                        dmin,
                        vals32[0] as i64,
                        out_ref.as_mut_ptr(),
                        len - 1,
                    )
                };
                assert_eq!(ok_avx, 1);
                assert_eq!(ok_ref, 1);
                assert_eq!(out_avx, &vals32[1..]);
                assert_eq!(out_avx, out_ref);
            }
        }
        // Test overflow detection
        let d = vec![1_000_000_000i64; 10];
        let words = pack_i64_ref(&d, 1_000_000_000, 0);
        let mut out = vec![0i32; 10];
        let ok = unsafe {
            unpack_delta_i32_checked_avx2(words.as_ptr(), 0, 1_000_000_000, 0, out.as_mut_ptr(), 10)
        };
        assert_eq!(ok, 0);
    }

    #[test]
    fn test_avx2_page_plan_matches_scalar() {
        if !is_x86_feature_detected!("avx2") {
            return;
        }
        let mut rng = 0xCAFE_BABE_1234_5678;
        for &len in &[1usize, 2, 127, 128, 129, 130, 255, 256, 257, 300] {
            for &pattern in &[0, 1, 2, 3] {
                let data32: Vec<i32> = (0..len)
                    .map(|i| match pattern {
                        0 => lcg(&mut rng) as i32,
                        1 => ((i / 5) as i32) * 17,
                        2 => {
                            if i % 2 == 0 {
                                i32::MIN
                            } else {
                                i32::MAX
                            }
                        }
                        _ => 42,
                    })
                    .collect();
                let nb_f = len.div_ceil(PAGE_MINIBLOCK);
                let nb_d = if len > 1 {
                    (len - 1).div_ceil(PAGE_MINIBLOCK)
                } else {
                    0
                };
                let (mut fb1, mut fw1, mut db1, mut dw1, mut st1) = (
                    vec![0i64; nb_f],
                    vec![0u8; nb_f],
                    vec![0i64; nb_d],
                    vec![0u8; nb_d],
                    [0i64; 5],
                );
                let (mut fb2, mut fw2, mut db2, mut dw2) = (
                    vec![0i64; nb_f],
                    vec![0u8; nb_f],
                    vec![0i64; nb_d],
                    vec![0u8; nb_d],
                );
                unsafe {
                    page_plan_i32_avx2(
                        data32.as_ptr(),
                        len,
                        1,
                        fb1.as_mut_ptr(),
                        fw1.as_mut_ptr(),
                        db1.as_mut_ptr(),
                        dw1.as_mut_ptr(),
                        st1.as_mut_ptr(),
                    );
                }
                // Scalar reference
                let mut fc = 1i64;
                let mut dc = if len > 1 { 2i64 } else { 0i64 };
                let mut omin = data32[0];
                let mut omax = data32[0];
                for b in 0..nb_f {
                    let p = b * PAGE_MINIBLOCK;
                    let m = PAGE_MINIBLOCK.min(len - p);
                    let mn = *data32[p..p + m].iter().min().unwrap();
                    let mx = *data32[p..p + m].iter().max().unwrap();
                    omin = omin.min(mn);
                    omax = omax.max(mx);
                    let w = bit_width_u64(((mx as i64) - (mn as i64)) as u64);
                    fb2[b] = mn as i64;
                    fw2[b] = w as u8;
                    fc += 2 + ((m * w).div_ceil(64) as i64);
                }
                for b in 0..nb_d {
                    let p = b * PAGE_MINIBLOCK;
                    let m = PAGE_MINIBLOCK.min((len - 1) - p);
                    let mut dmn = (data32[p + 1] as i64) - (data32[p] as i64);
                    let mut dmx = dmn;
                    for i in 1..m {
                        let d = (data32[p + i + 1] as i64) - (data32[p + i] as i64);
                        dmn = dmn.min(d);
                        dmx = dmx.max(d);
                    }
                    let dw = bit_width_u64(dmx.wrapping_sub(dmn) as u64);
                    db2[b] = dmn;
                    dw2[b] = dw as u8;
                    dc += 2 + ((m * dw).div_ceil(64) as i64);
                }
                let mut runs = if len > 1 { 1usize } else { 0usize };
                let limit = len / 2;
                for i in 1..len {
                    if data32[i] != data32[i - 1] {
                        runs += 1;
                        if runs > limit {
                            runs = limit + 1;
                            break;
                        }
                    }
                }
                let st2 = [fc, dc, runs as i64, omin as i64, omax as i64];
                assert_eq!(
                    (&fb1, &fw1, &db1, &dw1, st1),
                    (&fb2, &fw2, &db2, &dw2, st2),
                    "plan_i32 len={len} pat={pattern}"
                );

                // Same for i64
                let data64: Vec<i64> = data32.iter().map(|&x| (x as i64) * 3).collect();
                unsafe {
                    page_plan_i64_avx2(
                        data64.as_ptr(),
                        len,
                        1,
                        fb1.as_mut_ptr(),
                        fw1.as_mut_ptr(),
                        db1.as_mut_ptr(),
                        dw1.as_mut_ptr(),
                        st1.as_mut_ptr(),
                    );
                }
                let mut fc64 = 1i64;
                let mut dc64 = if len > 1 { 2i64 } else { 0i64 };
                let mut omin64 = data64[0];
                let mut omax64 = data64[0];
                for b in 0..nb_f {
                    let p = b * PAGE_MINIBLOCK;
                    let m = PAGE_MINIBLOCK.min(len - p);
                    let mn = *data64[p..p + m].iter().min().unwrap();
                    let mx = *data64[p..p + m].iter().max().unwrap();
                    omin64 = omin64.min(mn);
                    omax64 = omax64.max(mx);
                    let w = bit_width_u64(mx.wrapping_sub(mn) as u64);
                    fb2[b] = mn;
                    fw2[b] = w as u8;
                    fc64 += 2 + ((m * w).div_ceil(64) as i64);
                }
                for b in 0..nb_d {
                    let p = b * PAGE_MINIBLOCK;
                    let m = PAGE_MINIBLOCK.min((len - 1) - p);
                    let mut dmn = data64[p + 1].wrapping_sub(data64[p]);
                    let mut dmx = dmn;
                    for i in 1..m {
                        let d = data64[p + i + 1].wrapping_sub(data64[p + i]);
                        dmn = dmn.min(d);
                        dmx = dmx.max(d);
                    }
                    let dw = bit_width_u64(dmx.wrapping_sub(dmn) as u64);
                    db2[b] = dmn;
                    dw2[b] = dw as u8;
                    dc64 += 2 + ((m * dw).div_ceil(64) as i64);
                }
                let st2 = [fc64, dc64, runs as i64, omin64, omax64];
                assert_eq!(
                    (&fb1, &fw1, &db1, &dw1, st1),
                    (&fb2, &fw2, &db2, &dw2, st2),
                    "plan_i64 len={len} pat={pattern}"
                );
            }
        }
    }
}
