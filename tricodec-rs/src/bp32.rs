//! BP32 blocks used by map chunk format v3.

use crate::Error;

/// Decodes exactly `count` unsigned values from a BP32 stream.
pub fn decode(bytes: &[u8], count: usize, out: &mut [u32]) -> Result<usize, Error> {
    if out.len() < count {
        return Err(Error::Output);
    }

    let mut at = 0usize;
    let mut dst = 0usize;
    while dst < count {
        let bw = *bytes.get(at).ok_or(Error::Varint)? as usize;
        at += 1;
        if bw > 32 {
            return Err(Error::Container);
        }
        let n = core::cmp::min(32, count - dst);
        let payload = (n * bw + 7) / 8;
        let end = at.checked_add(payload).ok_or(Error::Container)?;
        let data = bytes.get(at..end).ok_or(Error::Varint)?;
        if bw == 0 {
            for v in &mut out[dst..dst + n] {
                *v = 0;
            }
        } else {
            let mut bit = 0usize;
            for i in 0..n {
                let mut value = 0u32;
                for j in 0..bw {
                    if data[(bit + j) / 8] & (1 << ((bit + j) & 7)) != 0 {
                        value |= 1u32 << j;
                    }
                }
                out[dst + i] = value;
                bit += bw;
            }
            if bit & 7 != 0 {
                let last = data[data.len() - 1];
                let mask = !((1u8 << (bit & 7)) - 1);
                if last & mask != 0 {
                    return Err(Error::Container);
                }
            }
        }
        at = end;
        dst += n;
    }
    if at != bytes.len() {
        return Err(Error::Mismatch);
    }
    Ok(at)
}

/// Decodes a signed 32-bit zigzag value.
#[inline]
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

#[cfg(test)]
mod tests {
    use super::decode;
    use std::vec;
    use std::vec::Vec;

    fn encode(values: &[u32]) -> Vec<u8> {
        let mut out = Vec::new();
        for block in values.chunks(32) {
            let bw = block.iter().copied().max().map_or(0, |v| 32 - v.leading_zeros()) as usize;
            out.push(bw as u8);
            let mut bits = 0usize;
            let mut acc = 0u64;
            for &v in block {
                acc |= (v as u64) << bits;
                bits += bw;
                while bits >= 8 {
                    out.push(acc as u8);
                    acc >>= 8;
                    bits -= 8;
                }
            }
            if bits != 0 {
                out.push(acc as u8);
            }
        }
        out
    }

    #[test]
    fn round_trips_partial_blocks_and_widths() {
        let mut values = Vec::new();
        for i in 0..97 {
            values.push(match i % 5 {
                0 => 0,
                1 => 1,
                2 => 0x1234,
                3 => 0x8000_0000,
                _ => u32::MAX,
            });
        }
        let bytes = encode(&values);
        let mut out = vec![0; values.len()];
        decode(&bytes, values.len(), &mut out).unwrap();
        assert_eq!(out, values);
    }

    #[test]
    fn rejects_non_zero_padding_and_trailing_bytes() {
        let mut bytes = encode(&[1, 2, 3]);
        *bytes.last_mut().unwrap() |= 0x80;
        let mut out = [0; 3];
        assert!(decode(&bytes, 3, &mut out).is_err());
        let mut bytes = encode(&[1, 2, 3]);
        bytes.push(0);
        assert!(decode(&bytes, 3, &mut out).is_err());
    }
}
