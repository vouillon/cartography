//! Split-stream Rice coding of map chunk format v3 (§4.3.1 of "Map Chunk Format v3";
//! the sections `pt_anchors_rice` and `pt_deltas_rice`; the OCaml codec
//! `osm/render/format/rice32.ml` is the oracle). `N` unsigned 32-bit values in blocks of
//! 32 (the last one 1 to 32), a parameter `k` in 0..=32 per block, each value
//! `q * 2^k + r`:
//!
//! ```text
//! U        uleb128   bytes of the unary stream
//! unary    U bytes   per value min(q, 16) zero bits then a one; zero bits to a byte
//! blocks             per block of m values: k (u8), then (m k + 7) / 8 bytes of the
//!                    remainders, k bits each, packed as a BP32 block
//! escapes  the rest  per value of quotient >= 16, in order: l (6 bits, 0..=32), then
//!                    q - 16 in l bits; zero bits to a byte
//! ```
//!
//! Bits little-endian throughout. Decoding, in three passes (item 9b of
//! `bench/m10-france.md`, "Map chunk v3, phase 1"):
//!
//! 1. The unary stream to one byte per quotient, through byte tables, four bytes per
//!    load, store-only with the pending zeros carried in a register ([`unary`]).
//! 2. The blocks: remainders unpacked and combined with the quotients in one pass,
//!    `r | q << k`, the output written once. On wasm32 with `simd128`, a block of
//!    `k <= 25` is BP32's SIMD unpack ORed with the quotients widened and shifted by
//!    `i32x4.shl`; the escapes of each block as a mask (`i8x16.bitmask`), the largest
//!    quotient by `u8x16.max`; a block of `k > 25` (rare) by a plain loop. Otherwise
//!    (natively, and without SIMD) blocks monomorphised per `k`, the quotients ORed
//!    together, and a post-pass over the blocks with a quotient of 16 or more runs
//!    only if one has one.
//! 3. The escapes patched from the escape stream (rare: about 0.1% of the values).
//!
//! Checks (an [`Error`], never a panic or an access outside the slices): every length
//! and read against the section; the unary stream of exactly `N` ones, at most 16 zeros
//! before each, its last byte non-zero; `k <= 32`; padding bits zero; every value below
//! 2^32 (`q << k` checked where it can overflow: `k >= 29`, and escapes); escape lengths
//! up to 32; the escape stream ending with its last escape.

use crate::Error;
use crate::bp32::{self, WINDOW, load64, mask};

/// A quotient of 16 is an escape.
const CAP: u8 = 16;

// ---- 1. The unary stream ----

/// Byte tables of the unary code (q zeros then a one, least significant bit first):
/// `VALS[b]` one byte lane per quotient ending in byte `b` (its zeros within `b`), then
/// the trailing zeros of `b`; `CT[b]` the number of ones of `b` and, in its high byte,
/// the trailing zeros of `b`.
const fn tables() -> ([u64; 256], [u16; 256]) {
    let mut vals = [0u64; 256];
    let mut ct = [0u16; 256];
    let mut b = 0;
    while b < 256 {
        let (mut c, mut z, mut v) = (0u64, 0u64, 0u64);
        let mut bit = 0;
        while bit < 8 {
            if (b >> bit) & 1 == 1 {
                v |= z << (8 * c);
                c += 1;
                z = 0;
            } else {
                z += 1;
            }
            bit += 1;
        }
        if c < 8 {
            v |= z << (8 * c);
        }
        vals[b] = v;
        ct[b] = (c | z << 8) as u16;
        b += 1;
    }
    (vals, ct)
}
static VALS: [u64; 256] = tables().0;
static CT: [u16; 256] = tables().1;

/// The quotients (capped, one byte each) of the `n` values of the unary stream `quot`
/// (exactly its bytes) into `q[..n]`; `q` has at least `n + 32` bytes (bytes past `n`
/// are overwritten). Per byte `b`: `q[pos..pos + 8] = VALS[b] + carry`, `pos += ones`,
/// the carry the zeros since the last one. Checks: the OR of the carries under 32 (lane
/// 0 then stays under 256, so each byte of `q` is its quotient exactly; one over 16 is
/// refused by the combination), exactly `n` ones, the last byte non-zero (it holds the
/// `n`-th one: groups of four bytes go on past it).
#[inline(never)]
pub fn unary(quot: &[u8], n: usize, q: &mut [u8]) -> Result<(), Error> {
    if n == 0 {
        return if quot.is_empty() {
            Ok(())
        } else {
            Err(Error::Mismatch)
        };
    }
    let Some(q) = q.get_mut(..n + 32) else {
        return Err(Error::Scratch);
    };
    let qp = q.as_mut_ptr();
    let (mut pos, mut i, mut carry, mut bad) = (0usize, 0usize, 0u64, 0u64);
    macro_rules! step {
        ($b:expr) => {{
            let b = ($b) as usize & 255;
            // SAFETY: `pos < n` at the start of a group of at most four bytes, each
            // adding at most 8: `pos < n + 24` here, and `q` has `n + 32` bytes.
            unsafe {
                (qp.add(pos) as *mut u64).write_unaligned(VALS[b].wrapping_add(carry).to_le())
            };
            let ct = CT[b];
            pos += (ct & 255) as usize;
            carry = if b == 0 { carry + 8 } else { (ct >> 8) as u64 };
            bad |= carry;
        }};
    }
    while pos < n && i + 4 <= quot.len() {
        let w = u32::from_le_bytes(quot[i..i + 4].try_into().unwrap());
        i += 4;
        step!(w);
        step!(w >> 8);
        step!(w >> 16);
        step!(w >> 24);
    }
    while pos < n && i < quot.len() {
        step!(quot[i]);
        i += 1;
    }
    if bad < 32 && pos == n && i == quot.len() && quot[i - 1] != 0 {
        Ok(())
    } else {
        Err(Error::Mismatch)
    }
}

// ---- 2. Remainders and quotients ----

/// Bits 4 to 7 of every byte: set in an OR of quotient bytes iff one is 16 or more.
#[cfg_attr(
    all(target_arch = "wasm32", target_feature = "simd128"),
    allow(dead_code)
)]
const HIGH: u64 = 0xF0F0_F0F0_F0F0_F0F0;

/// A full block of constant `K` (1 to 32): `o = r | q << K`; for `K >= 29` the bits of
/// the quotients that `q << K` would lose (a value of 2^32 or more), else 0.
#[cfg_attr(
    all(target_arch = "wasm32", target_feature = "simd128"),
    allow(dead_code)
)]
#[inline(always)]
fn block<const K: u32>(w: &[u8; WINDOW], qq: &[u8; 32], o: &mut [u32; 32]) -> u32 {
    let m = mask(K);
    let mut lost = 0u32;
    for i in 0..32 {
        let bit = i * K as usize;
        let r = (load64(w, bit >> 3) >> (bit & 7)) & m;
        o[i] = r as u32 | ((qq[i] as u64) << K) as u32;
        if K >= 29 {
            lost |= (qq[i] as u32) >> (32 - K);
        }
    }
    lost
}

/// [`block`] with `k` (26 to 32) a variable: the wide blocks of the SIMD build, rare
/// (none in the maps measured), one loop instead of seven unrolled ones.
#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
#[inline(never)]
fn block_any(w: &[u8; WINDOW], k: u32, qq: &[u8; 32], o: &mut [u32; 32]) -> u32 {
    let m = mask(k);
    let mut lost = 0u32;
    for i in 0..32 {
        let bit = i * k as usize;
        let r = (load64(w, bit >> 3) >> (bit & 7)) & m;
        let x = (qq[i] as u64) << k;
        o[i] = r as u32 | x as u32;
        lost |= (x >> 32) as u32;
    }
    lost
}

#[cfg_attr(
    all(target_arch = "wasm32", target_feature = "simd128"),
    allow(unused_macros)
)]
macro_rules! dispatch {
    ($k:expr, $w:expr, $qq:expr, $o:expr, [$($K:literal)*]) => {
        match $k {
            $($K => block::<$K>($w, $qq, $o),)*
            _ => 0,
        }
    };
}

/// The OR of 32 quotient bytes, as a u64 (a lane per byte).
#[cfg_attr(
    all(target_arch = "wasm32", target_feature = "simd128"),
    allow(dead_code)
)]
#[inline(always)]
fn or32(qq: &[u8; 32]) -> u64 {
    let w = |j: usize| u64::from_le_bytes(qq[8 * j..8 * j + 8].try_into().unwrap());
    w(0) | w(1) | w(2) | w(3)
}

#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
mod simd {
    use crate::bp32::WINDOW;
    use crate::bp32::simd::{Pat, lanes};
    use core::arch::wasm32::*;

    #[inline(always)]
    pub fn load_q(qq: &[u8; 32]) -> (v128, v128) {
        // SAFETY: `qq` is 32 readable bytes; v128_load has no alignment need.
        unsafe {
            (
                v128_load(qq.as_ptr() as *const v128),
                v128_load(qq.as_ptr().add(16) as *const v128),
            )
        }
    }

    #[inline(always)]
    fn store(o: &mut [u32; 32], at: usize, v: v128) {
        let dst: &mut [u32; 4] = (&mut o[at..at + 4]).try_into().unwrap();
        // SAFETY: `dst` is 16 writable bytes.
        unsafe { v128_store(dst.as_mut_ptr() as *mut v128, v) };
    }

    /// The escape mask (quotients of 16) and byte maximum of 32 quotient bytes.
    #[inline(always)]
    pub fn mask_max(qv0: v128, qv1: v128) -> (u32, v128) {
        let sixteen = u8x16_splat(16);
        let e = i8x16_bitmask(i8x16_eq(qv0, sixteen)) as u32
            | (i8x16_bitmask(i8x16_eq(qv1, sixteen)) as u32) << 16;
        (e, u8x16_max(qv0, qv1))
    }

    /// A full block of `k` in 1..=25: `o = r | q << k`; its escape mask and maximum.
    #[inline(always)]
    pub fn block(
        w: &[u8; WINDOW],
        k: u32,
        p: &Pat,
        qq: &[u8; 32],
        o: &mut [u32; 32],
    ) -> (u32, v128) {
        let kk = k as usize;
        let (qv0, qv1) = load_q(qq);
        let q16 = [
            u16x8_extend_low_u8x16(qv0),
            u16x8_extend_high_u8x16(qv0),
            u16x8_extend_low_u8x16(qv1),
            u16x8_extend_high_u8x16(qv1),
        ];
        for g in 0..4 {
            // `3 * 25 + 12 + 16 < WINDOW`.
            let a = g * kk;
            let r0 = v128_and(lanes(w, a, p.i0, p.m0), p.mask);
            store(
                o,
                8 * g,
                v128_or(r0, i32x4_shl(u32x4_extend_low_u16x8(q16[g]), k)),
            );
            let r1 = v128_and(lanes(w, a + p.b1, p.i1, p.m1), p.mask);
            store(
                o,
                8 * g + 4,
                v128_or(r1, i32x4_shl(u32x4_extend_high_u16x8(q16[g]), k)),
            );
        }
        mask_max(qv0, qv1)
    }

    /// A full block of `k = 0`: `o = q`.
    #[inline(always)]
    pub fn block_k0(qq: &[u8; 32], o: &mut [u32; 32]) -> (u32, v128) {
        let (qv0, qv1) = load_q(qq);
        for (h, qv) in [qv0, qv1].into_iter().enumerate() {
            let lo = u16x8_extend_low_u8x16(qv);
            let hi = u16x8_extend_high_u8x16(qv);
            store(o, 16 * h, u32x4_extend_low_u16x8(lo));
            store(o, 16 * h + 4, u32x4_extend_high_u16x8(lo));
            store(o, 16 * h + 8, u32x4_extend_low_u16x8(hi));
            store(o, 16 * h + 12, u32x4_extend_high_u16x8(hi));
        }
        mask_max(qv0, qv1)
    }

    /// Whether a byte of the maximum exceeds 16.
    #[inline(always)]
    pub fn over16(max: v128) -> bool {
        v128_any_true(u8x16_gt(max, u8x16_splat(16)))
    }
}

/// The blocks (the remainder stream from its first block to the end of the section)
/// combined with the quotients `q` into `out[..n]`. The offset of the escape stream in
/// `blocks`, and whether any value may be escaped (SIMD: the masks in `escm`; else a
/// quotient byte of 16 or more, to be checked by the post-pass).
#[inline(never)]
fn combine(
    blocks: &[u8],
    n: usize,
    q: &[u8],
    out: &mut [u32],
    escm: &mut [u32],
) -> Result<(usize, bool), Error> {
    let mut at = 0usize;
    let mut copy = [0u8; WINDOW];
    let mut lost = 0u32;
    let mut any = 0u64;
    #[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
    let mut vmax = core::arch::wasm32::u8x16_splat(0);
    let _ = &mut *escm;
    let nb = n.div_ceil(32);
    for b in 0..nb {
        let k = *blocks.get(at).ok_or(Error::Varint)? as u32;
        if k > 32 {
            return Err(Error::Container);
        }
        let m = (n - 32 * b).min(32);
        let start = at + 1;
        let payload = (m * k as usize).div_ceil(8);
        if payload > blocks.len() - start {
            return Err(Error::Varint);
        }
        let w: &[u8; WINDOW] = match blocks.get(start..start + WINDOW) {
            Some(s) => s.try_into().unwrap(),
            None => {
                copy.fill(0);
                copy[..payload].copy_from_slice(&blocks[start..start + payload]);
                &copy
            }
        };
        let qq: &[u8; 32] = q[32 * b..32 * b + 32].try_into().unwrap();
        if m == 32 {
            let o: &mut [u32; 32] = (&mut out[32 * b..32 * b + 32]).try_into().unwrap();
            #[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
            {
                let (e, mx) = if k == 0 {
                    simd::block_k0(qq, o)
                } else if k <= bp32::simd::MAX_BW {
                    simd::block(w, k, &bp32::simd::PATS[k as usize], qq, o)
                } else {
                    lost |= block_any(w, k, qq, o);
                    let (qv0, qv1) = simd::load_q(qq);
                    simd::mask_max(qv0, qv1)
                };
                escm[b] = e;
                any |= e as u64;
                vmax = core::arch::wasm32::u8x16_max(vmax, mx);
            }
            #[cfg(not(all(target_arch = "wasm32", target_feature = "simd128")))]
            {
                if k == 0 {
                    for j in 0..32 {
                        o[j] = qq[j] as u32;
                    }
                } else {
                    lost |= dispatch!(k, w, qq, o, [1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32]);
                }
                any |= or32(qq);
            }
        } else {
            // The last block: through a buffer (no write past `n`), the padding checked.
            let mut tmp = [0u32; 32];
            let mut e = 0u32;
            let mut over = 0u64;
            let mut top = 0u8;
            let mk = mask(k);
            for (i, v) in tmp.iter_mut().enumerate().take(m) {
                let r = if k == 0 {
                    0
                } else {
                    (load64(w, (i * k as usize) >> 3) >> ((i * k as usize) & 7)) & mk
                };
                let x = (qq[i] as u64) << k;
                lost |= (x >> 32) as u32 & ((qq[i] < CAP) as u32).wrapping_neg();
                *v = r as u32 | x as u32;
                e |= ((qq[i] == CAP) as u32) << i;
                over |= qq[i] as u64;
                top = top.max(qq[i]);
            }
            let bits = m * k as usize;
            if bits & 7 != 0 && w[payload - 1] >> (bits & 7) != 0 {
                return Err(Error::Container);
            }
            out[32 * b..32 * b + m].copy_from_slice(&tmp[..m]);
            #[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
            {
                escm[b] = e;
                any |= e as u64;
                if top > CAP {
                    return Err(Error::Container);
                }
                let _ = over;
            }
            #[cfg(not(all(target_arch = "wasm32", target_feature = "simd128")))]
            {
                let _ = (e, top);
                any |= over;
            }
        }
        at = start + payload;
    }
    if lost != 0 {
        return Err(Error::Container);
    }
    #[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
    {
        if simd::over16(vmax) {
            return Err(Error::Container);
        }
        Ok((at, any != 0))
    }
    #[cfg(not(all(target_arch = "wasm32", target_feature = "simd128")))]
    Ok((at, any & HIGH != 0))
}

// ---- 3. Escapes ----

/// `n <= 32` bits of `esc` at bit `bit`, or `None` past its end.
#[inline(always)]
fn read(esc: &[u8], bit: usize, n: u32) -> Option<u64> {
    if bit as u64 + n as u64 > 8 * esc.len() as u64 {
        return None;
    }
    let at = bit >> 3;
    let mut w = 0u64;
    for j in 0..6 {
        if let Some(&b) = esc.get(at + j) {
            w |= (b as u64) << (8 * j);
        }
    }
    Some((w >> (bit & 7)) & mask(n))
}

/// Value `i` of quotient 16 at `k`: its escape read at `*bit`, the value rewritten.
#[cold]
fn patch_one(esc: &[u8], bit: &mut usize, i: usize, k: u32, out: &mut [u32]) -> Result<(), Error> {
    let l = read(esc, *bit, 6).ok_or(Error::Varint)? as u32;
    if l > 32 {
        return Err(Error::Container);
    }
    let e = read(esc, *bit + 6, l).ok_or(Error::Varint)?;
    *bit += 6 + l as usize;
    let qv = CAP as u64 + e;
    if qv >> (32 - k) != 0 {
        return Err(Error::Container);
    }
    out[i] = (qv << k) as u32 | (out[i] & mask(k) as u32);
    Ok(())
}

/// The escapes (the stream at `end` of `blocks`): patched in value order, then the
/// stream must end there (its last byte holding the last escape, zero padding bits).
#[cold]
#[inline(never)]
fn escapes(
    blocks: &[u8],
    end: usize,
    n: usize,
    q: &[u8],
    out: &mut [u32],
    escm: &[u32],
) -> Result<(), Error> {
    let esc = &blocks[end..];
    let mut bit = 0usize;
    let mut at = 0usize;
    for b in 0..n.div_ceil(32) {
        // The k of the block (checked by the combination).
        let k = blocks[at] as u32;
        let m = (n - 32 * b).min(32);
        at += 1 + (m * k as usize).div_ceil(8);
        if cfg!(all(target_arch = "wasm32", target_feature = "simd128")) {
            let mut e = escm[b];
            while e != 0 {
                let j = e.trailing_zeros() as usize;
                e &= e - 1;
                patch_one(esc, &mut bit, 32 * b + j, k, out)?;
            }
        } else {
            // A full block whose quotients are all under 16: nothing to patch or refuse.
            if m == 32 && or32(q[32 * b..32 * b + 32].try_into().unwrap()) & HIGH == 0 {
                continue;
            }
            for j in 0..m {
                let qi = q[32 * b + j];
                if qi >= CAP {
                    if qi > CAP {
                        return Err(Error::Container);
                    }
                    patch_one(esc, &mut bit, 32 * b + j, k, out)?;
                }
            }
        }
    }
    end_of(esc, bit)
}

/// The escape stream ends after `bits` bits: whole bytes, zero padding.
#[inline(always)]
fn end_of(esc: &[u8], bits: usize) -> Result<(), Error> {
    let bytes = bits.div_ceil(8);
    if esc.len() != bytes {
        return Err(Error::Mismatch);
    }
    if bits & 7 != 0 && esc[bytes - 1] >> (bits & 7) != 0 {
        return Err(Error::Container);
    }
    Ok(())
}

/// Decodes exactly `n` values from the whole of `bytes` into `out[..n]`, with scratch
/// `q` (at least `n + 32` bytes) and `escm` (at least `ceil(n / 32)`). The number of
/// bytes read (`bytes.len()`).
pub fn decode(
    bytes: &[u8],
    n: usize,
    out: &mut [u32],
    q: &mut [u8],
    escm: &mut [u32],
) -> Result<usize, Error> {
    if out.len() < n {
        return Err(Error::Output);
    }
    if q.len() < n + 32 || escm.len() < n.div_ceil(32) {
        return Err(Error::Scratch);
    }
    let mut at = 0usize;
    let u = bp32::uleb128(bytes, &mut at)?;
    if u > (bytes.len() - at) as u64 {
        return Err(Error::Varint);
    }
    let u = u as usize;
    unary(&bytes[at..at + u], n, q)?;
    let blocks = &bytes[at + u..];
    let (end, any) = combine(blocks, n, q, out, escm)?;
    if any {
        escapes(blocks, end, n, q, out, escm)?;
    } else {
        end_of(&blocks[end..], 0)?;
    }
    Ok(bytes.len())
}
