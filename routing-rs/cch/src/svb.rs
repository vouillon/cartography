//! 0-1-2-4 StreamVByte: `u32` values as a control stream of 2 bits per value
//! (value `i` at bits `2 (i % 4)` of byte `i / 4`: 0, 1, 2 or 4 data bytes),
//! then the data bytes, little-endian, in value order. A value of 0 costs
//! its 2 control bits only. The encoder writes the shortest code of each
//! value; the decoder accepts only that (one stream per list of values) and
//! zero padding bits in the last control byte.
//!
//! Used for the upward heads of the cell pack's skeletons and cells
//! ([`crate::cells`]), as deltas (most are 0: the next vertex): decoded once
//! at load, so the decoder is scalar (the query never reads the stream).

use crate::Error;
use alloc::vec::Vec;

/// Data bytes of each code.
const LEN: [usize; 4] = [0, 1, 2, 4];

/// The code of a value.
#[inline]
fn code(v: u32) -> u8 {
    match v {
        0 => 0,
        1..=0xFF => 1,
        0x100..=0xFFFF => 2,
        _ => 3,
    }
}

/// Bytes of the stream of `values`.
pub fn encoded_len(values: &[u32]) -> usize {
    values.len().div_ceil(4) + values.iter().map(|&v| LEN[code(v) as usize]).sum::<usize>()
}

/// Appends the stream of `values` to `out`.
pub fn encode(values: &[u32], out: &mut Vec<u8>) {
    let ctrl = out.len();
    out.resize(ctrl + values.len().div_ceil(4), 0);
    for (i, &v) in values.iter().enumerate() {
        let c = code(v);
        out[ctrl + i / 4] |= c << (2 * (i % 4));
        out.extend_from_slice(&v.to_le_bytes()[..LEN[c as usize]]);
    }
}

/// Decodes exactly `count` values, the whole of `bytes`, into `out`
/// (cleared first). Refuses a truncated or extended stream, non-zero
/// padding bits and a value not in its shortest code.
pub fn decode_into(bytes: &[u8], count: usize, out: &mut Vec<u32>) -> Result<(), Error> {
    let bad = || Error::BadSection("StreamVByte");
    let nc = count.div_ceil(4);
    if nc > bytes.len() {
        return Err(bad());
    }
    let (ctrl, data) = bytes.split_at(nc);
    if count % 4 != 0 && ctrl[nc - 1] >> (2 * (count % 4)) != 0 {
        return Err(bad());
    }
    out.clear();
    out.reserve(count);
    let mut at = 0usize;
    for i in 0..count {
        let c = (ctrl[i / 4] >> (2 * (i % 4))) & 3;
        let v = match c {
            0 => 0,
            1 => {
                let b = *data.get(at).ok_or_else(bad)?;
                at += 1;
                if b == 0 {
                    return Err(bad());
                }
                b as u32
            }
            2 => {
                let s = data.get(at..at + 2).ok_or_else(bad)?;
                at += 2;
                let v = u16::from_le_bytes([s[0], s[1]]) as u32;
                if v <= 0xFF {
                    return Err(bad());
                }
                v
            }
            _ => {
                let s = data.get(at..at + 4).ok_or_else(bad)?;
                at += 4;
                let v = u32::from_le_bytes([s[0], s[1], s[2], s[3]]);
                if v <= 0xFFFF {
                    return Err(bad());
                }
                v
            }
        };
        out.push(v);
    }
    if at != data.len() {
        return Err(bad());
    }
    Ok(())
}

/// [`decode_into`] a new vector.
pub fn decode(bytes: &[u8], count: usize) -> Result<Vec<u32>, Error> {
    let mut out = Vec::new();
    decode_into(bytes, count, &mut out)?;
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::vec;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 >> 12;
            self.0 ^= self.0 << 25;
            self.0 ^= self.0 >> 27;
            self.0.wrapping_mul(0x2545_F491_4F6C_DD1D)
        }
        fn below(&mut self, n: u64) -> u64 {
            self.next() % n
        }
    }

    fn values(rng: &mut Rng, n: usize) -> Vec<u32> {
        (0..n)
            .map(|_| match rng.below(5) {
                0 | 1 => 0,
                2 => rng.below(256) as u32,
                3 => rng.below(1 << 16) as u32,
                _ => rng.next() as u32,
            })
            .collect()
    }

    #[test]
    fn round_trip() {
        let mut rng = Rng(5);
        for n in (0..=70).chain([255, 256, 1000, 4097]) {
            let v = values(&mut rng, n);
            let mut s = vec![0xAA];
            encode(&v, &mut s);
            assert_eq!(s.len() - 1, encoded_len(&v));
            assert_eq!(decode(&s[1..], n).unwrap(), v, "{n} values");
        }
        let edge = [0, 1, 255, 256, 65535, 65536, u32::MAX];
        let mut s = Vec::new();
        encode(&edge, &mut s);
        assert_eq!(s.len(), 2 + 1 + 1 + 2 + 2 + 4 + 4);
        assert_eq!(decode(&s, edge.len()).unwrap(), edge);
    }

    /// Truncated, extended and mutated streams and wrong counts: an error
    /// or values whose re-encoding is the stream (canonical), never a panic.
    #[test]
    fn corrupt_streams() {
        let mut rng = Rng(9);
        for round in 0..5000 {
            let n = rng.below(200) as usize;
            let v = values(&mut rng, n);
            let mut s = Vec::new();
            encode(&v, &mut s);
            match round % 4 {
                0 => {
                    let cut = rng.below(s.len() as u64 + 1) as usize;
                    s.truncate(cut);
                }
                1 => s.push(rng.next() as u8),
                _ if !s.is_empty() => {
                    for _ in 0..1 + rng.below(3) {
                        let i = rng.below(s.len() as u64) as usize;
                        s[i] ^= 1 << rng.below(8);
                    }
                }
                _ => {}
            }
            let count = if round % 7 == 0 {
                rng.below(250) as usize
            } else {
                n
            };
            if let Ok(d) = decode(&s, count) {
                let mut again = Vec::new();
                encode(&d, &mut again);
                assert_eq!(again, s, "round {round}");
            }
        }
    }
}
