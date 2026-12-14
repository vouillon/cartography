//! D1, lossless subset. One tile is 256 intervals plus four overlapping
//! samples. The decoder uses caller-owned buffers, including on wasm32.
pub const N: usize = 260;
pub const SIZE: usize = N * N;
const LEVELS: [usize; 4] = [260, 130, 65, 33];
const LL: usize = 17;
const HEADER: usize = 20;
const ESC: u32 = 24;

#[cfg(any(target_arch = "wasm32", test))]
mod anchors;
mod encode;
#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
mod simd;
pub use encode::encode;
#[cfg(not(target_arch = "wasm32"))]
pub use encode::profile;
#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
use simd::reconstruct;
#[cfg(target_arch = "wasm32")]
mod wasm;

// Horizontal lifting before vertical, undone in reverse order. Reflect the
// last neighbour for odd and even lengths, including at the internal LL edges.
fn lift(a: &mut [i32], n: usize, stride: usize, inverse: bool) {
    let (lo, hi) = (n.div_ceil(2), n / 2);
    let mut tmp = [0; N];
    let (s, d) = tmp.split_at_mut(lo);
    if inverse {
        for i in 0..lo {
            s[i] = a[i * stride];
        }
        for i in 0..hi {
            d[i] = a[(i + lo) * stride];
        }
    } else {
        for i in 0..lo {
            s[i] = a[2 * i * stride];
        }
        for i in 0..hi {
            d[i] = a[(2 * i + 1) * stride];
        }
    }
    let predict = |s: &[i32], d: &mut [i32], sign: i32| {
        for i in 0..hi {
            d[i] += sign * ((s[i] + s[(i + 1).min(lo - 1)]) >> 1);
        }
    };
    let update = |s: &mut [i32], d: &[i32], sign: i32| {
        for i in 0..lo {
            s[i] += sign * ((d[i.saturating_sub(1)] + d[i.min(hi - 1)] + 2) >> 2);
        }
    };
    if inverse {
        update(s, d, -1);
        predict(s, d, 1);
        for i in 0..lo {
            a[2 * i * stride] = s[i];
        }
        for i in 0..hi {
            a[(2 * i + 1) * stride] = d[i];
        }
    } else {
        predict(s, d, -1);
        update(s, d, 1);
        for i in 0..n {
            a[i * stride] = tmp[i];
        }
    }
}

fn transform(a: &mut [i32], inverse: bool) {
    for level in 0..LEVELS.len() {
        let n = LEVELS[if inverse {
            LEVELS.len() - 1 - level
        } else {
            level
        }];
        let passes = if inverse {
            [(N, 1), (1, N)]
        } else {
            [(1, N), (N, 1)]
        };
        for (stride, pitch) in passes {
            for i in 0..n {
                lift(&mut a[i * pitch..], n, stride, inverse);
            }
        }
    }
}

#[derive(Clone, Copy)]
struct Rect {
    start: usize,
    w: usize,
    h: usize,
}
impl Rect {
    fn indices(self) -> impl Iterator<Item = usize> {
        (0..self.h).flat_map(move |y| {
            let i = self.start + y * N;
            i..i + self.w
        })
    }
    fn blocks(self) -> impl Iterator<Item = Rect> {
        (0..self.h).step_by(8).flat_map(move |y| {
            (0..self.w).step_by(8).map(move |x| Rect {
                start: self.start + y * N + x,
                w: (self.w - x).min(8),
                h: (self.h - y).min(8),
            })
        })
    }
}

fn details() -> impl Iterator<Item = (u16, Rect)> {
    LEVELS
        .into_iter()
        .rev()
        .flat_map(|n| {
            let (l, h) = (n.div_ceil(2), n / 2);
            [
                Rect {
                    start: l,
                    w: h,
                    h: l,
                },
                Rect {
                    start: l * N,
                    w: l,
                    h,
                },
                Rect {
                    start: l * N + l,
                    w: h,
                    h,
                },
            ]
        })
        .enumerate()
        .map(|(i, r)| (2 << i, r))
}

const LOW: Rect = Rect {
    start: 0,
    w: LL,
    h: LL,
};

// MED with missing neighbours zero (first row predicts west, first column north).
fn med(a: &[i32], i: usize) -> i32 {
    if i < N {
        return if i == 0 { 0 } else { a[i - 1] };
    }
    if i.is_multiple_of(N) {
        return a[i - N];
    }
    let (w, n, nw) = (a[i - 1], a[i - N], a[i - N - 1]);
    w + n - nw.clamp(w.min(n), w.max(n))
}

struct Reader<'a> {
    bytes: &'a [u8],
    bit: usize,
}
impl Reader<'_> {
    fn take(&mut self, n: u32) -> Option<u32> {
        if n == 0 {
            return Some(0);
        }
        let start = self.bit / 8;
        let shift = self.bit % 8;
        self.bit += n as usize;
        let end = self.bit.div_ceil(8);
        let mut word = 0u32;
        for &b in self.bytes.get(start..end)? {
            word = (word << 8) | b as u32;
        }
        Some((word >> ((end - start) * 8 - shift - n as usize)) & ((1 << n) - 1))
    }

    fn rice(&mut self, k: u32) -> Option<u32> {
        // Count leading zeros, including a possible 24-bit escape. The last
        // symbol needs no caller-provided guard bytes.
        let tail = self.bytes.get(self.bit / 8..)?;
        let word = match tail.first_chunk::<4>() {
            Some(bytes) => u32::from_be_bytes(*bytes),
            None => {
                let mut buf = [0; 4];
                buf[..tail.len()].copy_from_slice(tail);
                u32::from_be_bytes(buf)
            }
        };
        let aligned = word << (self.bit % 8);
        let q = aligned.leading_zeros();
        // Most codes fit in the same word used to count leading zeros.
        // Leave truncated tails, long remainders and escapes to take().
        let bits = q + 1 + k;
        if tail.len() >= 4 && q < ESC && bits <= 25 {
            self.bit += bits as usize;
            return Some((q << k) | ((aligned >> (32 - bits)) & ((1 << k) - 1)));
        }
        if q >= ESC {
            self.bit += ESC as usize;
            self.take(24)
        } else {
            self.bit += q as usize + 1;
            Some((q << k) | self.take(k)?)
        }
    }

    fn block(&mut self, a: &mut [i32], r: Rect) -> Option<()> {
        if self.take(1)? == 0 {
            return Some(());
        }
        let k = self.take(4)?;
        if k < 15 {
            for i in r.indices() {
                a[i] = unfold(self.rice(k)?);
            }
        } else {
            let (kr, kv) = (self.take(3)?, self.take(3)?);
            let mut j = 0;
            while j < r.w * r.h {
                j += self.rice(kr)? as usize;
                if j > r.w * r.h {
                    return None;
                }
                if j == r.w * r.h {
                    break;
                }
                a[r.start + j / r.w * N + j % r.w] = unfold(1 + self.rice(kv)?);
                j += 1;
            }
        }
        Some(())
    }
}
fn unfold(u: u32) -> i32 {
    ((u >> 1) as i32) ^ -((u & 1) as i32)
}

/// Reject inconsistent headers, malformed codes, nonzero padding and samples
/// outside the declared range. No output is usable on error.
pub fn decode(bytes: &[u8], a: &mut [i32; SIZE], out: &mut [u16; SIZE]) -> Option<()> {
    let h = bytes.get(..HEADER)?;
    let u16_at = |i: usize| u16::from_le_bytes([h[i], h[i + 1]]);
    let f32_at = |i: usize| f32::from_le_bytes(h[i..i + 4].try_into().unwrap());
    let (mask, max, bias) = (u16_at(6), u16_at(16), u16_at(18));
    if h[0] != 0xd1
        || u16_at(2) != 260
        || u16_at(4) != 260
        || mask >> 13 != 0
        || bias != max / 2
        || !f32_at(8).is_finite()
        || !(f32_at(12) > 0.0 && (f32_at(8) + max as f32 * f32_at(12)).is_finite())
    {
        return None;
    }
    if h[1] == 0x41 && mask == 0 && max == 0 && bytes.len() == HEADER {
        out.fill(0);
        return Some(());
    }
    if h[1] != 0x40 || max == 0 {
        return None;
    }
    a.fill(0);
    let mut b = Reader {
        bytes,
        bit: HEADER * 8,
    };
    if mask & 1 != 0 {
        let k = b.take(4)?;
        if k == 15 {
            return None;
        }
        for i in LOW.indices() {
            a[i] = med(a, i) + unfold(b.rice(k)?);
            // Bound MED accumulation and the inverse lifting intermediates
            // even for streams made entirely of 24-bit escapes.
            if a[i].abs() > 1 << 23 {
                return None;
            }
        }
    }
    for (bit, band) in details() {
        if mask & bit != 0 {
            for r in band.blocks() {
                b.block(a, r)?;
            }
        }
    }
    if b.bit.div_ceil(8) != bytes.len() || b.take((bytes.len() * 8 - b.bit) as u32)? != 0 {
        return None;
    }
    reconstruct(a, out, bias, max)
}

#[cfg(not(all(target_arch = "wasm32", target_feature = "simd128")))]
fn reconstruct(a: &mut [i32; SIZE], out: &mut [u16; SIZE], bias: u16, max: u16) -> Option<()> {
    transform(a, true);
    let (mut low, mut high) = (u16::MAX, 0);
    for (q, &v) in out.iter_mut().zip(a.iter()) {
        *q = u16::try_from(v + bias as i32).ok()?;
        low = low.min(*q);
        high = high.max(*q);
    }
    (low == 0 && high == max).then_some(())
}
