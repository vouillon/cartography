use super::*;

struct Writer {
    bytes: Vec<u8>,
    bit: usize,
}
impl Writer {
    fn put(&mut self, n: u32, value: u32) {
        for i in (0..n).rev() {
            if self.bit.is_multiple_of(8) {
                self.bytes.push(0);
            }
            self.bytes[self.bit / 8] |= (((value >> i) & 1) as u8) << (7 - self.bit % 8);
            self.bit += 1;
        }
    }
    fn rice(&mut self, k: u32, u: u32) {
        let q = u >> k;
        if q >= ESC {
            assert!(u < 1 << 24);
            self.put(ESC, 0);
            self.put(24, u);
        } else {
            self.put(q + 1, 1);
            self.put(k, u);
        }
    }
    fn block<const W: usize>(&mut self, a: &[i32], r: Rect<W>) {
        let mut dense = [0; 64];
        let mut runs = [0; 64];
        let mut values = [0; 64];
        let mut nonzero = 0;
        let mut zeros = 0;
        for (j, i) in r.indices().enumerate() {
            let u = fold(a[i]);
            dense[j] = u;
            if u == 0 {
                zeros += 1;
            } else {
                runs[nonzero] = zeros;
                zeros = 0;
                values[nonzero] = u - 1;
                nonzero += 1;
            }
        }
        self.put(1, (nonzero != 0) as u32);
        if nonzero == 0 {
            return;
        }
        if zeros > 0 {
            runs[nonzero] = zeros;
        }
        let dense = &dense[..r.w * r.h];
        let runs = &runs[..nonzero + usize::from(zeros > 0)];
        let values = &values[..nonzero];
        // Costs separate: the best run parameter is independent of the value parameter.
        let (cost, k) = best(dense, 14);
        let (rc, kr) = best(runs, 7);
        let (vc, kv) = best(values, 7);
        if cost <= rc + vc + 6 {
            self.put(4, k);
            for &u in dense {
                self.rice(k, u);
            }
        } else {
            self.put(4, 15);
            self.put(3, kr);
            self.put(3, kv);
            for (i, &u) in runs.iter().enumerate() {
                self.rice(kr, u);
                if let Some(&v) = values.get(i) {
                    self.rice(kv, v);
                }
            }
        }
    }
}
fn fold(v: i32) -> u32 {
    ((v << 1) ^ (v >> 31)) as u32
}
fn best(values: &[u32], max: u32) -> (u32, u32) {
    (0..=max)
        .map(|k| {
            let bits = values
                .iter()
                .map(|u| {
                    let q = u >> k;
                    if q >= ESC { 48 } else { q + 1 + k }
                })
                .sum();
            (bits, k)
        })
        .min()
        .unwrap()
}

fn header(mode: u8, base: f32, step: f32, max: u16, field: u16) -> Writer {
    let mut h = vec![0xd1, mode];
    for v in [N as u16, N as u16, field] {
        h.extend(v.to_le_bytes());
    }
    h.extend(base.to_le_bytes());
    h.extend(step.to_le_bytes());
    h.extend(max.to_le_bytes());
    h.extend((max / 2).to_le_bytes());
    Writer {
        bit: HEADER * 8,
        bytes: h,
    }
}

/// Input must already be on the shared grid, with its minimum subtracted.
pub fn encode(q: &[u16; SIZE], base: f32, step: f32) -> Vec<u8> {
    assert_eq!(q.iter().min(), Some(&0));
    let max = *q.iter().max().unwrap();
    if max == 0 {
        return header(0x41, base, step, 0, 0).bytes;
    }
    let mut a: Vec<_> = q.iter().map(|&v| v as i32 - (max / 2) as i32).collect();
    transform::<N>(&mut a, false);
    let mask = band_mask::<N>(&a);
    let mut b = header(0x40, base, step, max, mask);
    b.bands::<N>(&a, mask);
    b.bytes
}

/// Mixed precision. q uses the finest grid and base is aligned to the
/// coarsest grid. Blocks are in row-major order, two bits each, low first.
pub fn encode_blocks(q: &[u16; SIZE], base: f32, step: f32, shifts: u32) -> Vec<u8> {
    let min = *q.iter().min().unwrap();
    let max = *q.iter().max().unwrap();
    let largest = blocks(shifts).map(|(_, s)| s).max().unwrap();
    assert!(min < 1 << largest && blocks(shifts).any(|(_, s)| s == 0));
    if min == max || shifts == 0 {
        return encode(q, base, step);
    }
    let mut b = header(MIXED, base, step, max, min);
    b.bytes.extend(shifts.to_le_bytes());
    b.bit += 32;
    let mut a = [0; BLOCK * BLOCK];
    for (start, shift) in blocks(shifts) {
        let bias = i32::from((max / 2) >> shift);
        for (src, dst) in q[start..].chunks(N).zip(a.as_chunks_mut::<BLOCK>().0) {
            for (&v, p) in src.iter().zip(dst) {
                assert_eq!(v & ((1 << shift) - 1), 0);
                *p = i32::from(v >> shift) - bias;
            }
        }
        if a.iter().all(|&v| v == a[0]) {
            b.put(1, 0);
            b.put(16, u32::from(q[start] >> shift));
        } else {
            b.put(1, 1);
            transform::<BLOCK>(&mut a, false);
            let mask = band_mask::<BLOCK>(&a);
            b.put(13, mask.into());
            b.bands::<BLOCK>(&a, mask);
        }
    }
    b.bytes
}

fn band_mask<const W: usize>(a: &[i32]) -> u16 {
    let mut mask = u16::from(low::<W>().indices().any(|i| a[i] != 0));
    for (bit, band) in details::<W>() {
        if band.indices().any(|i| a[i] != 0) {
            mask |= bit;
        }
    }
    mask
}

impl Writer {
    fn bands<const W: usize>(&mut self, a: &[i32], mask: u16) {
        if mask & 1 != 0 {
            let residuals: Vec<_> = low::<W>()
                .indices()
                .map(|i| fold(a[i] - med::<W>(a, i)))
                .collect();
            let (_, k) = best(&residuals, 14);
            self.put(4, k);
            for u in residuals {
                self.rice(k, u);
            }
        }
        for (bit, band) in details::<W>() {
            if mask & bit != 0 {
                for r in band.blocks() {
                    self.block(a, r);
                }
            }
        }
    }
}
