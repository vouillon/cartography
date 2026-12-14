//! Four simultaneous 5/3 inverse lifts with the same signed rounding and
//! reflected neighbours as lift(). The row stride is 260 or 65 samples.
use super::{N, levels, lift};
use core::arch::wasm32::*;

#[inline]
fn load(data: &[i32], i: usize) -> v128 {
    let lanes = &data[i..i + 4];
    // SAFETY: the slice has 16 bytes and v128_load accepts unaligned data.
    unsafe { v128_load(lanes.as_ptr().cast()) }
}

#[inline]
fn store(data: &mut [i32], i: usize, v: v128) {
    let lanes = &mut data[i..i + 4];
    // SAFETY: 16 writable bytes, no alignment requirement.
    unsafe { v128_store(lanes.as_mut_ptr().cast(), v) }
}

#[inline]
fn even(s: v128, left: v128, right: v128) -> v128 {
    let sum = i32x4_add(i32x4_add(left, right), i32x4_splat(2));
    i32x4_sub(s, i32x4_shr(sum, 2))
}

#[inline]
fn odd(d: v128, left: v128, right: v128) -> v128 {
    i32x4_add(d, i32x4_shr(i32x4_add(left, right), 1))
}

fn vertical<const W: usize>(a: &mut [i32], n: usize) {
    let (lo, hi) = (n.div_ceil(2), n / 2);
    let mut col = [i32x4_splat(0); W];
    for x in (0..n / 4 * 4).step_by(4) {
        // Buffer the four interleaved columns before overwriting either
        // half of the source. Keep the previous detail for the next pair.
        let mut d = load(a, lo * W + x);
        let mut s = even(load(a, x), d, d);
        col[0] = s;
        for i in 1..lo {
            let next_d = if i < hi { load(a, (lo + i) * W + x) } else { d };
            let next_s = even(load(a, i * W + x), d, next_d);
            col[2 * i - 1] = odd(d, s, next_s);
            col[2 * i] = next_s;
            s = next_s;
            d = next_d;
        }
        if lo == hi {
            col[n - 1] = odd(d, s, s);
        }
        for (i, &v) in col[..n].iter().enumerate() {
            store(a, i * W + x, v);
        }
    }
    for x in n / 4 * 4..n {
        lift(&mut a[x..], n, W, true);
    }
}

fn horizontal<const W: usize>(a: &mut [i32], n: usize) {
    let (lo, hi) = (n.div_ceil(2), n / 2);
    // Guard values for mirrored end points, plus padding in the last
    // partial vector. Only the valid lanes are interleaved into the row.
    let mut s = [0; N / 2 + 4];
    let mut d = [0; N / 2 + 5];
    for row in a.as_chunks_mut::<W>().0.iter_mut().take(n) {
        d[1..=hi].copy_from_slice(&row[lo..n]);
        d[0] = d[1];
        d[hi + 1] = d[hi];
        for i in (0..lo).step_by(4) {
            store(&mut s, i, even(load(row, i), load(&d, i), load(&d, i + 1)));
        }
        s[lo] = s[lo - 1];
        for i in (0..hi / 4 * 4).step_by(4) {
            let left = load(&s, i);
            let detail = odd(load(&d, i + 1), left, load(&s, i + 1));
            store(row, 2 * i, i32x4_shuffle::<0, 4, 1, 5>(left, detail));
            store(row, 2 * i + 4, i32x4_shuffle::<2, 6, 3, 7>(left, detail));
        }
        for i in hi / 4 * 4..hi {
            row[2 * i] = s[i];
            row[2 * i + 1] = d[i + 1] + ((s[i] + s[i + 1]) >> 1);
        }
        if hi != lo {
            row[n - 1] = s[lo - 1];
        }
    }
}

pub fn inverse<const W: usize>(a: &mut [i32]) {
    for n in levels(W).into_iter().rev() {
        vertical::<W>(a, n);
        horizontal::<W>(a, n);
    }
}

// Scatter a square block into a 260-wide tile. A whole tile is one
// contiguous run (W=SIZE). Each 65-wide block row has one scalar tail.
pub fn pack<const W: usize>(
    a: &[i32],
    out: &mut [u16],
    bias: u16,
    shift: u32,
) -> Option<(u16, u16)> {
    let mut low = i32x4_splat(i32::MAX);
    let mut high = i32x4_splat(i32::MIN);
    let offset = i32x4_splat(bias.into());
    for (i, row) in a.as_chunks::<W>().0.iter().enumerate() {
        let dst = &mut out[i * N..i * N + W];
        for (src, dst) in row
            .as_chunks::<8>()
            .0
            .iter()
            .zip(dst.as_chunks_mut::<8>().0)
        {
            let x = i32x4_add(load(src, 0), offset);
            let y = i32x4_add(load(src, 4), offset);
            low = i32x4_min(low, i32x4_min(x, y));
            high = i32x4_max(high, i32x4_max(x, y));
            let packed = u16x8_shl(u16x8_narrow_i32x4(x, y), shift);
            // SAFETY: each output chunk holds exactly eight u16 values.
            unsafe { v128_store(dst.as_mut_ptr().cast(), packed) };
        }
        for j in W / 8 * 8..W {
            let v = row[j] + i32::from(bias);
            low = i32x4_min(low, i32x4_splat(v));
            high = i32x4_max(high, i32x4_splat(v));
            dst[j] = (v as u16) << shift;
        }
    }
    // Check signed extrema from before narrowing and shifting.
    let mut mins = [0; 4];
    let mut maxs = [0; 4];
    store(&mut mins, 0, low);
    store(&mut maxs, 0, high);
    let lo = u16::try_from(mins.into_iter().min()?).ok()?;
    let hi = u16::try_from(maxs.into_iter().max()?).ok()?;
    (hi <= u16::MAX >> shift).then_some((lo << shift, hi << shift))
}
