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
    fn block(&mut self, a: &[i32], r: Rect) {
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

/// Input must already be on the shared grid, with its minimum subtracted.
pub fn encode(q: &[u16; SIZE], base: f32, step: f32) -> Vec<u8> {
    assert_eq!(q.iter().min(), Some(&0));
    let max = *q.iter().max().unwrap();
    let bias = max / 2;
    let mut h = vec![0xd1, if max == 0 { 0x41 } else { 0x40 }];
    for v in [N as u16, N as u16, 0] {
        h.extend(v.to_le_bytes());
    }
    h.extend(base.to_le_bytes());
    h.extend(step.to_le_bytes());
    h.extend(max.to_le_bytes());
    h.extend(bias.to_le_bytes());
    if max == 0 {
        return h;
    }
    let mut a: Vec<_> = q.iter().map(|&v| v as i32 - bias as i32).collect();
    transform(&mut a, false);
    write_bands(h, &a)
}

fn write_bands(header: Vec<u8>, a: &[i32]) -> Vec<u8> {
    let mut b = Writer {
        bit: header.len() * 8,
        bytes: header,
    };
    let mut mask = 0u16;
    if LOW.indices().any(|i| a[i] != 0) {
        mask |= 1;
        let residuals: Vec<_> = LOW.indices().map(|i| fold(a[i] - med(a, i))).collect();
        let (_, k) = best(&residuals, 14);
        b.put(4, k);
        for u in residuals {
            b.rice(k, u);
        }
    }
    for (bit, band) in details() {
        if band.indices().any(|i| a[i] != 0) {
            mask |= bit;
            for r in band.blocks() {
                b.block(a, r);
            }
        }
    }
    b.bytes[6..8].copy_from_slice(&mask.to_le_bytes());
    b.bytes
}

/// Measure an experimental dead-zone profile without emitting a lossy pack.
/// Returns the encoded length (including the quantization table) and the
/// reconstructed grid, clamped to the original tile's height range.
#[cfg(not(target_arch = "wasm32"))]
pub fn profile(q: &[u16; SIZE], steps: [u8; 12], rim: usize) -> (usize, Vec<u16>) {
    // Limit both passes to the same subband interior. The outer coefficients
    // are still entropy-coded and counted in the measured payload.
    let interiors = || {
        details().zip(steps).filter_map(|((_, band), step)| {
            if step == 1 {
                return None;
            }
            assert!(step > 0 && rim <= band.w.min(band.h) / 2);
            Some((
                Rect {
                    start: band.start + rim * (N + 1),
                    w: band.w - 2 * rim,
                    h: band.h - 2 * rim,
                },
                i32::from(step),
            ))
        })
    };
    let max = *q.iter().max().unwrap() as i32;
    let bias = max / 2;
    let mut a: Vec<_> = q.iter().map(|&v| v as i32 - bias).collect();
    transform(&mut a, false);
    for (band, step) in interiors() {
        for i in band.indices() {
            a[i] /= step;
        }
    }
    let bytes = write_bands(vec![0; HEADER + steps.len()], &a).len();
    for (band, step) in interiors() {
        for i in band.indices() {
            a[i] = a[i] * step + a[i].signum() * ((step - 1) / 2);
        }
    }
    transform(&mut a, true);
    (
        bytes,
        a.into_iter()
            .map(|z| (z + bias).clamp(0, max) as u16)
            .collect(),
    )
}
