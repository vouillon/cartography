//! Native tile filter for build.py. Read one little-endian float32 raster
//! (metres), write one D1 blob. Quantize before rebasing to keep gutters exact.
use dem::{BLOCK, N, SIZE, decode, encode, encode_blocks};
use std::io::{self, Read, Write};

fn main() -> io::Result<()> {
    // Multiples of 1/64 m keep both base and step*q exact in f32
    // throughout the supported elevation range, even across different bases.
    let mut args = std::env::args().skip(1).peekable();
    let roundtrip = args.next_if(|s| s == "--roundtrip").is_some();
    let step = args
        .next()
        .map_or(Some(0.25), |v| v.parse::<f32>().ok())
        .filter(|s| (0.125..=4.0).contains(s) && (s * 64.).fract() == 0.)
        .ok_or_else(|| io::Error::other("expected 0.125..4 m in increments of 1/64 m"))?;
    let shifts = args
        .next()
        .map(|v| v.parse::<u32>())
        .transpose()
        .map_err(|_| io::Error::other("invalid block shifts"))?
        .unwrap_or(0);
    let shift = |i: usize| (shifts >> (2 * i)) & 3;
    let largest = (0..16).map(shift).max().unwrap();
    if !(0..16).any(|i| shift(i) == 0) || step * (1 << largest) as f32 > 4. || args.next().is_some()
    {
        return Err(io::Error::other("invalid block steps"));
    }
    let mut data = vec![0; SIZE * 4];
    io::stdin().read_exact(&mut data)?;
    let mut heights = Vec::with_capacity(SIZE);
    for (i, &b) in data.as_chunks::<4>().0.iter().enumerate() {
        let z = f32::from_le_bytes(b);
        if !z.is_finite() || z.abs() > 20000.0 {
            return Err(io::Error::other("missing or invalid elevation"));
        }
        let s = shift(i / N / BLOCK * 4 + i % N / BLOCK);
        let unit = f64::from(step) * f64::from(1u32 << s);
        heights.push(((f64::from(z) / unit).round() as i32) << s);
    }
    let base = (*heights.iter().min().unwrap() >> largest) << largest;
    let mut q = [0u16; SIZE];
    for (v, z) in q.iter_mut().zip(heights) {
        *v = u16::try_from(z - base).map_err(|_| io::Error::other("elevation span exceeds u16"))?;
    }
    let base = base as f32 * step;
    let blob = if shifts == 0 {
        encode(&q, base, step)
    } else {
        encode_blocks(&q, base, step, shifts)
    };
    let mut out = io::BufWriter::new(io::stdout().lock());
    out.write_all(&blob)?;
    if roundtrip {
        let mut decoded = [0; SIZE];
        decode(&blob, &mut [0; SIZE], &mut decoded)
            .ok_or_else(|| io::Error::other("invalid encoded tile"))?;
        if decoded != q {
            return Err(io::Error::other("round-trip mismatch"));
        }
        for v in decoded {
            out.write_all(&v.to_le_bytes())?;
        }
    }
    out.flush()
}
