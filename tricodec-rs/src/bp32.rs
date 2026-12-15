//! BP32 blocks of map chunk format v3 (§4.3 of "Map Chunk Format v3"): a stream of
//! `u32` values in blocks of 32 (the last one 1 to 32), each a byte of bit width
//! `bw <= 32` then the values packed tightly in little-endian bit order, the padding
//! bits of the last byte zero.
//!
//! Decoding works a block at a time on a window of 136 bytes (the block's at most 128
//! payload bytes and 8 more): in place when the stream has that many bytes left,
//! else copied into a zeroed buffer (the last blocks of a stream). Value `i` is then one
//! unaligned 64-bit load at byte `(i * bw) / 8`, a shift and a mask: no branch, no
//! bounds check per value (the byte index is masked to the window). Full blocks are
//! monomorphised per width (the shifts constant). On wasm32 with `simd128`, blocks up to
//! 25 bits wide are unpacked four values at a time (`simd`, its patterns made at compile
//! time). The remainders of the split-stream Rice streams (`rice.rs`) are blocks of
//! this layout.
//!
//! Every check is kept: width, truncated header or payload, non-zero padding bits,
//! exact stream end.
//!
//! This file is also compiled into the routing runtime (`routing-rs/cch/src/bp32.rs`
//! includes it by path: one source, no dependency between the two crates), whose
//! parent module defines an `Error` with the variants used here: keep it free of
//! other `crate::` items.

use super::Error;

/// The bytes a block's values are read from: its payload (at most `4 * 32`) and 8
/// more, so that a 64-bit load at any value's first byte stays inside.
pub const WINDOW: usize = 136;

/// Mask of the low `bw` bits (`bw <= 32`).
#[inline(always)]
pub fn mask(bw: u32) -> u64 {
    (1u64 << bw) - 1
}

/// The 8 bytes at `at` of a window, little-endian (`at` taken modulo 128).
#[inline(always)]
pub fn load64(w: &[u8; WINDOW], at: usize) -> u64 {
    // `at <= 127` (masked), so `at + 8 <= 135 < WINDOW`: the check folds away.
    let at = at & 127;
    u64::from_le_bytes(w[at..at + 8].try_into().unwrap())
}

/// 32 values of a block of constant width `BW` (1 to 32).
#[inline(always)]
fn unpack32<const BW: u32>(w: &[u8; WINDOW], out: &mut [u32; 32]) {
    let m = mask(BW);
    for (i, o) in out.iter_mut().enumerate() {
        let bit = i * BW as usize;
        *o = ((load64(w, bit >> 3) >> (bit & 7)) & m) as u32;
    }
}

/// The first `n` values of a block of width `bw` (1 to 32), into `out[..n]`.
#[inline(always)]
fn unpack_n(w: &[u8; WINDOW], bw: u32, n: usize, out: &mut [u32; 32]) {
    let m = mask(bw);
    for (i, o) in out.iter_mut().enumerate().take(n) {
        let bit = i * bw as usize;
        *o = ((load64(w, bit >> 3) >> (bit & 7)) & m) as u32;
    }
}

macro_rules! dispatch {
    ($bw:expr, $w:expr, $out:expr, [$($k:literal)*]) => {
        match $bw {
            $($k => unpack32::<$k>($w, $out),)*
            _ => unreachable_width(),
        }
    };
}

#[cold]
fn unreachable_width() {}

/// 32 values of a full block of width `bw` (1 to 32).
#[inline]
pub fn unpack_full(w: &[u8; WINDOW], bw: u32, out: &mut [u32; 32]) {
    #[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
    if bw <= simd::MAX_BW {
        return simd::unpack32(w, bw, out);
    }
    dispatch!(bw, w, out, [1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32])
}

/// A reader of a BP32 stream, block by block (the values of each block in a buffer).
pub struct Reader<'a> {
    bytes: &'a [u8],
    at: usize,
    left: usize,
}

impl<'a> Reader<'a> {
    /// A reader of `count` values from the whole of `bytes`.
    pub fn new(bytes: &'a [u8], count: usize) -> Self {
        Reader {
            bytes,
            at: 0,
            left: count,
        }
    }

    /// Values still to read.
    pub fn left(&self) -> usize {
        self.left
    }

    /// The next block into `out`: its number of values (`1..=32`), or `Ok(0)` once all
    /// values are read and the stream ends exactly there.
    #[inline]
    pub fn block(&mut self, out: &mut [u32; 32]) -> Result<usize, Error> {
        if self.left == 0 {
            return if self.at == self.bytes.len() {
                Ok(0)
            } else {
                Err(Error::Mismatch)
            };
        }
        let bytes = self.bytes;
        let bw = *bytes.get(self.at).ok_or(Error::Varint)? as u32;
        if bw > 32 {
            return Err(Error::Container);
        }
        let at = self.at + 1;
        let n = self.left.min(32);
        let payload = (n * bw as usize).div_ceil(8);
        if payload > bytes.len() - at {
            return Err(Error::Varint);
        }
        if bw == 0 {
            out[..n].fill(0);
        } else {
            let mut copy = [0u8; WINDOW];
            let w: &[u8; WINDOW] = match bytes.get(at..at + WINDOW) {
                Some(s) => s.try_into().unwrap(),
                None => {
                    copy[..payload].copy_from_slice(&bytes[at..at + payload]);
                    &copy
                }
            };
            if n == 32 {
                unpack_full(w, bw, out);
            } else {
                unpack_n(w, bw, n, out);
                let bits = n * bw as usize;
                if bits & 7 != 0 && w[payload - 1] >> (bits & 7) != 0 {
                    return Err(Error::Container);
                }
            }
        }
        self.at = at + payload;
        self.left -= n;
        Ok(n)
    }
}

/// Decodes exactly `count` values from the whole of `bytes` into `out[..count]`.
/// The number of bytes read (`bytes.len()`).
pub fn decode(bytes: &[u8], count: usize, out: &mut [u32]) -> Result<usize, Error> {
    if out.len() < count {
        return Err(Error::Output);
    }
    let mut r = Reader::new(bytes, count);
    let mut dst = 0;
    let mut buf = [0u32; 32];
    loop {
        // Straight into the output when it has room for a whole block.
        let n = match out.get_mut(dst..dst + 32) {
            Some(o) => r.block(o.try_into().unwrap())?,
            None => {
                let n = r.block(&mut buf)?;
                out[dst..dst + n].copy_from_slice(&buf[..n]);
                n
            }
        };
        if n == 0 {
            return Ok(bytes.len());
        }
        dst += n;
    }
}

/// Decodes a signed 32-bit zigzag value.
#[inline(always)]
pub fn unzigzag32(value: u32) -> i32 {
    ((value >> 1) as i32) ^ -((value & 1) as i32)
}

/// Reads an unsigned LEB128 value from `bytes` at `at`.
pub fn uleb128(bytes: &[u8], at: &mut usize) -> Result<u64, Error> {
    let mut value = 0u64;
    let mut shift = 0u32;
    loop {
        let byte = *bytes.get(*at).ok_or(Error::Varint)?;
        *at += 1;
        if shift >= 64 || (shift == 63 && byte > 1) {
            return Err(Error::Varint);
        }
        value |= ((byte & 0x7f) as u64) << shift;
        if byte & 0x80 == 0 {
            return Ok(value);
        }
        shift += 7;
    }
}

/// Four values at a time with `simd128` (wasm32): for value `i` of a group of four, the
/// four bytes from its first byte gathered into lane `i` (`i8x16.swizzle` of a 16-byte
/// load at the group's first byte), shifted left by `7 - s` (a multiply: wasm has no
/// per-lane shift) where `s < 8` is its bit offset in that byte, then right by 7 for
/// all lanes, and masked. Lanes hold 32 bits, so `7 + bw <= 32`: widths up to 25. The
/// pattern repeats every 8 values (`8 * bw` bits is a whole number of bytes): the
/// swizzles and multipliers of the two group phases of every width are made at compile
/// time ([`simd::PATS`]; they were made per block before).
#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
pub mod simd {
    use super::WINDOW;
    use core::arch::wasm32::*;

    /// The widest block done here.
    pub const MAX_BW: u32 = 25;

    /// The patterns of a width: swizzle `i0` and multipliers `m0` of values 0 to 3 of a
    /// group of 8 (at its first byte), `i1` and `m1` of values 4 to 7 (at byte `b1`),
    /// the mask of the width.
    #[derive(Clone, Copy)]
    pub struct Pat {
        /// Swizzle, values 0 to 3.
        pub i0: v128,
        /// Multipliers, values 0 to 3.
        pub m0: v128,
        /// Swizzle, values 4 to 7.
        pub i1: v128,
        /// Multipliers, values 4 to 7.
        pub m1: v128,
        /// The low `bw` bits of each lane.
        pub mask: v128,
        /// First byte of value 4.
        pub b1: usize,
    }

    const fn group(bw: usize, first: usize) -> ([u8; 16], [u32; 4], usize) {
        let base = (first * bw) >> 3;
        let mut idx = [0u8; 16];
        let mut mul = [0u32; 4];
        let mut k = 0;
        while k < 4 {
            let bit = (first + k) * bw;
            let o = (bit >> 3) - base;
            let mut j = 0;
            while j < 4 {
                idx[4 * k + j] = (o + j) as u8;
                j += 1;
            }
            mul[k] = 1 << (7 - (bit & 7));
            k += 1;
        }
        (idx, mul, base)
    }

    const fn pat(bw: usize) -> Pat {
        let (i0, m0, _) = group(bw, 0);
        let (i1, m1, b1) = group(bw, 4);
        let m = ((1u64 << bw) - 1) as u32;
        // SAFETY: a v128 is 16 bytes of plain data, as these arrays.
        unsafe {
            Pat {
                i0: core::mem::transmute::<[u8; 16], v128>(i0),
                m0: core::mem::transmute::<[u32; 4], v128>(m0),
                i1: core::mem::transmute::<[u8; 16], v128>(i1),
                m1: core::mem::transmute::<[u32; 4], v128>(m1),
                mask: core::mem::transmute::<[u32; 4], v128>([m, m, m, m]),
                b1,
            }
        }
    }

    /// The patterns of widths 1 to [`MAX_BW`] (entry 0: width 1's, unused).
    pub static PATS: [Pat; 26] = {
        let mut a = [pat(1); 26];
        let mut k = 2;
        while k <= 25 {
            a[k] = pat(k);
            k += 1;
        }
        a
    };

    /// The value lanes of the 4 values of a group of width `p` at window byte `off`
    /// (`off + 16 <= WINDOW`), unmasked high bits included.
    #[inline(always)]
    pub fn lanes(w: &[u8; WINDOW], off: usize, idx: v128, mul: v128) -> v128 {
        let src: &[u8; 16] = w[off & 127..(off & 127) + 16].try_into().unwrap();
        // SAFETY: `src` is 16 readable bytes; v128_load has no alignment need.
        let v = unsafe { v128_load(src.as_ptr() as *const v128) };
        u32x4_shr(i32x4_mul(i8x16_swizzle(v, idx), mul), 7)
    }

    /// 32 values of a full block of width `bw` (1 to [`MAX_BW`]).
    #[inline]
    pub fn unpack32(w: &[u8; WINDOW], bw: u32, out: &mut [u32; 32]) {
        let p = &PATS[bw as usize];
        let bw = bw as usize;
        for g in 0..4 {
            // Values 8g .. 8g+3 start at byte g * bw; 8g+4 .. 8g+7 at g * bw + b1
            // (`3 * 25 + 12 + 16 < WINDOW`).
            let a = g * bw;
            for (off, idx, mul, slot) in [(a, p.i0, p.m0, 8 * g), (a + p.b1, p.i1, p.m1, 8 * g + 4)]
            {
                let v = v128_and(lanes(w, off, idx, mul), p.mask);
                let dst: &mut [u32; 4] = (&mut out[slot..slot + 4]).try_into().unwrap();
                // SAFETY: `dst` is 16 writable bytes.
                unsafe { v128_store(dst.as_mut_ptr() as *mut v128, v) };
            }
        }
    }
}
