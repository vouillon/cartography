//! Native tile filter for build.py. Read one little-endian float32 raster
//! (metres), write one D1 blob. Quantize before rebasing to keep gutters exact.
use dem::{SIZE, encode};
use std::io::{self, Read, Write};

fn main() -> io::Result<()> {
    // Multiples of 1/64 m keep both base and step*q exact in f32
    // throughout the supported elevation range, even across different bases.
    let step = std::env::args()
        .nth(1)
        .map_or(Some(0.25), |v| v.parse::<f32>().ok())
        .filter(|s| (0.125..=4.0).contains(s) && (s * 64.).fract() == 0.)
        .ok_or_else(|| io::Error::other("expected 0.125..4 m in increments of 1/64 m"))?;
    let mut data = vec![0; SIZE * 4];
    io::stdin().read_exact(&mut data)?;
    let mut heights = Vec::with_capacity(SIZE);
    for &b in data.as_chunks::<4>().0 {
        let z = f32::from_le_bytes(b);
        if !z.is_finite() || z.abs() > 20000.0 {
            return Err(io::Error::other("missing or invalid elevation"));
        }
        heights.push((f64::from(z) / f64::from(step)).round() as i32);
    }
    let base = *heights.iter().min().unwrap();
    let mut q = [0u16; SIZE];
    for (v, z) in q.iter_mut().zip(heights) {
        *v = u16::try_from(z - base).map_err(|_| io::Error::other("elevation span exceeds u16"))?;
    }
    io::stdout().write_all(&encode(&q, base as f32 * step, step))
}
