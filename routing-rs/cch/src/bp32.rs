//! BP32, the block bit-packing of map chunk format v3 (§4.3 of "Map Chunk
//! Format v3"), for the geometry chunks of the cell pack ([`crate::cells`]):
//! `u32` values in blocks of 32 (the last one 1 to 32), each a byte of bit
//! width `bw <= 32` then the values packed tightly in little-endian bit
//! order, the padding bits of the last byte zero.
//!
//! The decoder is the map decoder's own source ([`shared`]:
//! `tricodec-rs/src/bp32.rs`, compiled into this crate by path, so the two
//! crates stay independent and the code is not copied). Here: the encoder
//! (the writer, `cch cells`, and the tests), the zigzag map, the LEB128
//! deltas of edge ids, and random access by block ([`blocks`]: the byte
//! offset of each block, found by walking the block headers once, which
//! checks the whole stream's structure).
//!
//! The OCaml encoder (`osm/render/format/bp32.ml`) writes the same bytes for
//! the same values (the encoder is deterministic: each block at the width of
//! its largest value); the tests check both against the fixture
//! `test/routing/bp32_fixture.txt`, written by a third, bit-by-bit encoder
//! (`test/routing/test_bp32_fixture.ml` on the OCaml side).

use alloc::vec::Vec;

/// Why a stream is refused (the variants the shared decoder uses).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Error {
    /// A block header or payload is truncated, or a varint is.
    Varint,
    /// A width above 32 or non-zero padding bits.
    Container,
    /// The stream does not end after the values.
    Mismatch,
    /// The output is too small.
    Output,
}

/// The map decoder's BP32 (`tricodec-rs/src/bp32.rs`).
#[path = "../../../tricodec-rs/src/bp32.rs"]
pub mod shared;

pub use shared::{Reader, unzigzag32};

/// A signed value to unsigned: `0, -1, 1, -2, ...` to `0, 1, 2, 3, ...`.
#[inline]
pub fn zigzag32(v: i32) -> u32 {
    ((v as u32) << 1) ^ ((v >> 31) as u32)
}

/// Appends the BP32 stream of `values` to `out`: each block at the width of
/// its largest value.
pub fn encode(values: &[u32], out: &mut Vec<u8>) {
    for block in values.chunks(32) {
        let bw = block.iter().fold(0, |m, &v| m | v);
        let bw = 32 - bw.leading_zeros();
        out.push(bw as u8);
        let mut acc = 0u64;
        let mut bits = 0u32;
        for &v in block {
            acc |= (v as u64) << bits;
            bits += bw;
            while bits >= 8 {
                out.push(acc as u8);
                acc >>= 8;
                bits -= 8;
            }
        }
        if bits > 0 {
            out.push(acc as u8);
        }
    }
}

/// Decodes exactly `count` values, the whole of `bytes`.
pub fn decode(bytes: &[u8], count: usize) -> Result<Vec<u32>, Error> {
    // At least a header byte per 32 values: refuse a count the bytes cannot
    // hold before allocating for it.
    if count.div_ceil(32) > bytes.len() {
        return Err(Error::Varint);
    }
    let mut out = alloc::vec![0u32; count];
    shared::decode(bytes, count, &mut out)?;
    Ok(out)
}

/// The byte offset of each block of a stream of `count` values, the whole of
/// `bytes`; checks the stream as [`decode`] does (widths, lengths, padding
/// bits of the last block, exact end) without unpacking the full blocks.
pub fn blocks(bytes: &[u8], count: usize) -> Result<Vec<u32>, Error> {
    let nb = count.div_ceil(32);
    if nb > bytes.len() || bytes.len() > u32::MAX as usize {
        return Err(Error::Varint);
    }
    let mut out = Vec::with_capacity(nb);
    let mut at = 0usize;
    for b in 0..nb {
        out.push(at as u32);
        let bw = *bytes.get(at).ok_or(Error::Varint)? as usize;
        if bw > 32 {
            return Err(Error::Container);
        }
        let n = (count - 32 * b).min(32);
        let payload = (n * bw).div_ceil(8);
        at += 1;
        if payload > bytes.len() - at {
            return Err(Error::Varint);
        }
        let bits = n * bw;
        if bits & 7 != 0 && bytes[at + payload - 1] >> (bits & 7) != 0 {
            return Err(Error::Container);
        }
        at += payload;
    }
    if at != bytes.len() {
        return Err(Error::Mismatch);
    }
    Ok(out)
}

/// Sequential reading of a stream from any value, through its block
/// offsets ([`blocks`]): the block holding the value is unpacked, then the
/// next ones as needed.
pub struct Cursor<'a> {
    reader: Reader<'a>,
    buf: [u32; 32],
    /// Values of `buf` and the next one to return.
    len: usize,
    next: usize,
}

impl<'a> Cursor<'a> {
    /// A cursor at value `i` (`i <= count`) of the stream of `count` values
    /// in `bytes`, whose block offsets are `offsets`.
    pub fn at(bytes: &'a [u8], offsets: &[u32], count: usize, i: usize) -> Result<Self, Error> {
        if i > count {
            return Err(Error::Varint);
        }
        let b = i / 32;
        let mut c = Cursor {
            reader: Reader::new(&[], 0),
            buf: [0; 32],
            len: 0,
            next: 0,
        };
        if b < offsets.len() {
            let from = offsets[b] as usize;
            let rest = bytes.get(from..).ok_or(Error::Varint)?;
            c.reader = Reader::new(rest, count - 32 * b);
            c.fill()?;
            c.next = i % 32;
        } else if i != count {
            return Err(Error::Varint);
        }
        Ok(c)
    }

    fn fill(&mut self) -> Result<(), Error> {
        self.len = if self.reader.left() == 0 {
            0
        } else {
            self.reader.block(&mut self.buf)?
        };
        self.next = 0;
        Ok(())
    }

    /// The next value.
    #[inline]
    pub fn next_value(&mut self) -> Result<u32, Error> {
        if self.next >= self.len {
            self.fill()?;
            if self.len == 0 {
                return Err(Error::Mismatch);
            }
        }
        let v = self.buf[self.next];
        self.next += 1;
        Ok(v)
    }
}

/// Values `i..i + n` of a stream of `count` values whose block offsets are
/// `offsets` ([`blocks`], which checked the stream), each passed to `f` in
/// order: each read alone (a 64-bit load at its first byte, a shift and a
/// mask), without unpacking the blocks around it. An edge's points need a
/// few values of a block of 32: unpacking the whole block, and zeroing the
/// window and buffer of a [`Cursor`], cost several times more in wasm.
#[inline]
pub fn for_range(
    bytes: &[u8],
    offsets: &[u32],
    count: usize,
    i: usize,
    n: usize,
    mut f: impl FnMut(u32) -> Result<(), crate::Error>,
) -> Result<(), crate::Error> {
    let bad = || crate::Error::BadSection("BP32 range");
    if i.checked_add(n).is_none_or(|e| e > count) {
        return Err(bad());
    }
    let (mut j, end) = (i, i + n);
    while j < end {
        let b = j / 32;
        let at = *offsets.get(b).ok_or_else(bad)? as usize;
        let bw = *bytes.get(at).ok_or_else(bad)? as u32;
        let last = end.min(32 * (b + 1));
        if bw == 0 {
            for _ in j..last {
                f(0)?;
            }
        } else if bw > 32 {
            return Err(bad());
        } else {
            let payload = at + 1;
            let m = shared::mask(bw);
            for v in j..last {
                let bit = (v - 32 * b) * bw as usize;
                let byte = payload + (bit >> 3);
                let word = match bytes.get(byte..byte + 8) {
                    Some(s) => u64::from_le_bytes(s.try_into().unwrap()),
                    None => {
                        let mut w = [0u8; 8];
                        let s = bytes.get(byte..).ok_or_else(bad)?;
                        w[..s.len()].copy_from_slice(s);
                        u64::from_le_bytes(w)
                    }
                };
                f(((word >> (bit & 7)) & m) as u32)?;
            }
        }
        j = last;
    }
    Ok(())
}

/// Appends the zigzag LEB128 deltas of `values` (the first from 0) to `out`.
pub fn encode_deltas(values: &[u32], out: &mut Vec<u8>) {
    let mut prev = 0i64;
    for &v in values {
        let d = v as i64 - prev;
        prev = v as i64;
        let mut z = ((d << 1) ^ (d >> 63)) as u64;
        loop {
            let byte = (z & 0x7f) as u8;
            z >>= 7;
            if z == 0 {
                out.push(byte);
                break;
            }
            out.push(byte | 0x80);
        }
    }
}

/// Decodes [`encode_deltas`]: exactly `count` values, the whole of `bytes`,
/// each below `bound`.
pub fn decode_deltas(bytes: &[u8], count: usize, bound: u32) -> Result<Vec<u32>, Error> {
    if count > bytes.len() {
        return Err(Error::Varint);
    }
    let mut out = Vec::with_capacity(count);
    let (mut at, mut prev) = (0usize, 0i64);
    for _ in 0..count {
        let z = shared::uleb128(bytes, &mut at)?;
        let d = (z >> 1) as i64 ^ -((z & 1) as i64);
        let v = prev.wrapping_add(d);
        if !(0..bound as i64).contains(&v) {
            return Err(Error::Container);
        }
        out.push(v as u32);
        prev = v;
    }
    if at != bytes.len() {
        return Err(Error::Mismatch);
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::vec;

    /// xorshift64*.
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
            .map(|i| {
                let w = [0, 1, 3, 7, 12, 17, 25, 31, 32][(i / 32 + n) % 9];
                (rng.next() as u32) & ((1u64 << w) - 1) as u32
            })
            .collect()
    }

    #[test]
    fn round_trip_and_random_access() {
        let mut rng = Rng(7);
        for n in (0..=130).chain([255, 256, 257, 1000, 4097]) {
            let v = values(&mut rng, n);
            let mut s = Vec::new();
            encode(&v, &mut s);
            assert_eq!(decode(&s, n).unwrap(), v, "{n} values");
            let off = blocks(&s, n).unwrap();
            assert_eq!(off.len(), n.div_ceil(32));
            for _ in 0..20 {
                let i = rng.below(n as u64 + 1) as usize;
                let mut c = Cursor::at(&s, &off, n, i).unwrap();
                for x in &v[i..n.min(i + 70)] {
                    assert_eq!(c.next_value().unwrap(), *x, "{n} values from {i}");
                }
                if i + 70 >= n {
                    assert!(c.next_value().is_err());
                }
            }
            // Start index past `count` (including inside the final partial block) must error.
            assert!(Cursor::at(&s, &off, n, n + 1).is_err());
            assert!(Cursor::at(&s, &off, n, n + 31).is_err());
        }
    }

    /// [`for_range`] gives the decoded values over every range (i, n), the
    /// whole stream included, and refuses a range past the end.
    #[test]
    fn ranges() {
        let mut rng = Rng(13);
        for n in (0..=97).chain([256, 300]) {
            let v = values(&mut rng, n);
            let mut s = Vec::new();
            encode(&v, &mut s);
            let off = blocks(&s, n).unwrap();
            let step = if n > 100 { 7 } else { 1 };
            for i in (0..=n).step_by(step) {
                for m in (0..=n - i).step_by(step) {
                    let mut got = Vec::new();
                    for_range(&s, &off, n, i, m, |x| {
                        got.push(x);
                        Ok(())
                    })
                    .unwrap();
                    assert_eq!(got, v[i..i + m], "{n} values, {m} from {i}");
                }
                assert!(for_range(&s, &off, n, i, n - i + 1, |_| Ok(())).is_err());
            }
            assert!(for_range(&s, &off, n, usize::MAX, 2, |_| Ok(())).is_err());
        }
    }

    /// Truncated, extended and mutated streams, wrong counts: an error or
    /// some values, never a panic; the block walk refuses exactly what the
    /// decoder refuses; so does a range read of the values ([`for_range`]).
    #[test]
    fn corrupt_streams() {
        let mut rng = Rng(11);
        for round in 0..3000 {
            let n = rng.below(300) as usize;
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
                rng.below(400) as usize
            } else {
                n
            };
            let d = decode(&s, count);
            let b = blocks(&s, count);
            assert_eq!(d.is_ok(), b.is_ok(), "round {round}");
            if let Ok(off) = b {
                let i = rng.below(count as u64 + 1) as usize;
                let mut c = Cursor::at(&s, &off, count, i).unwrap();
                let all = d.unwrap();
                for x in &all[i..count] {
                    assert_eq!(c.next_value().unwrap(), *x);
                }
                let mut got = Vec::new();
                for_range(&s, &off, count, i, count - i, |x| {
                    got.push(x);
                    Ok(())
                })
                .unwrap();
                assert_eq!(got, all[i..count]);
            } else if count > 0 {
                // Offsets of a valid stream of the same count against these
                // bytes: errors or values, never a panic.
                let mut good = Vec::new();
                encode(&v[..n.min(count)], &mut good);
                if let Ok(off) = blocks(&good, n.min(count)) {
                    let _ = for_range(&s, &off, n.min(count), 0, n.min(count), |_| Ok(()));
                }
            }
        }
    }

    /// The shared fixture: the same bytes as the bit-by-bit encoder (and
    /// the OCaml codec, test/routing/test_bp32_fixture.ml).
    #[test]
    fn fixture() {
        let text = include_str!("../../../test/routing/bp32_fixture.txt");
        let mut cases = 0;
        for line in text
            .lines()
            .filter(|l| !l.starts_with('#') && !l.is_empty())
        {
            let (left, hex) = line
                .split_once(" : ")
                .unwrap_or((line.trim_end_matches(" :"), ""));
            let mut w = left.split(' ');
            let kind = w.next().unwrap();
            let n: usize = w.next().unwrap().parse().unwrap();
            let v: Vec<u32> = w.map(|x| x.parse().unwrap()).collect();
            assert_eq!(v.len(), n, "{line}");
            let bytes: Vec<u8> = (0..hex.len() / 2)
                .map(|i| u8::from_str_radix(&hex[2 * i..2 * i + 2], 16).unwrap())
                .collect();
            let mut s = Vec::new();
            match kind {
                "bp32" => {
                    encode(&v, &mut s);
                    assert_eq!(decode(&bytes, n).unwrap(), v, "{line}");
                    assert_eq!(blocks(&bytes, n).unwrap().len(), n.div_ceil(32));
                }
                "deltas" => {
                    encode_deltas(&v, &mut s);
                    assert_eq!(decode_deltas(&bytes, n, u32::MAX).ok(), {
                        // The bound excludes u32::MAX itself.
                        if v.contains(&u32::MAX) {
                            None
                        } else {
                            Some(v.clone())
                        }
                    });
                }
                _ => panic!("{line}"),
            }
            assert_eq!(s, bytes, "{line}");
            cases += 1;
        }
        assert!(cases > 50);
    }

    #[test]
    fn deltas() {
        let mut rng = Rng(3);
        for n in 0..200 {
            let v: Vec<u32> = (0..n).map(|_| rng.below(1 << 25) as u32).collect();
            let mut s = Vec::new();
            encode_deltas(&v, &mut s);
            assert_eq!(decode_deltas(&s, n, 1 << 25).unwrap(), v);
            if n > 0 {
                assert!(decode_deltas(&s, n, v.iter().max().copied().unwrap()).is_err());
                assert!(decode_deltas(&s[..s.len() - 1], n, 1 << 25).is_err());
                assert!(decode_deltas(&s, n - 1, 1 << 25).is_err());
            }
            let mut t = s.clone();
            t.push(0);
            assert!(decode_deltas(&t, n, 1 << 25).is_err());
        }
        assert_eq!(
            vec![zigzag32(0), zigzag32(-1), zigzag32(1), zigzag32(i32::MIN)],
            vec![0, 1, 2, u32::MAX]
        );
        for x in [0, 1, -1, 1234, -98765, i32::MAX, i32::MIN] {
            assert_eq!(unzigzag32(zigzag32(x)), x);
        }
    }
}
