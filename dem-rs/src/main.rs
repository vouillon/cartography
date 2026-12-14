//! Native tile filter for build.py. Read one little-endian float32 raster
//! (metres), write one D1 blob. Quantize before rebasing to keep gutters exact.
use dem::{SIZE, encode};
use std::io::{self, Read, Write};

fn main() -> io::Result<()> {
    let mut data = vec![0; SIZE * 4];
    io::stdin().read_exact(&mut data)?;
    let mut heights = Vec::with_capacity(SIZE);
    for &b in data.as_chunks::<4>().0 {
        let z = f32::from_le_bytes(b);
        if !z.is_finite() || z.abs() > 20000.0 {
            return Err(io::Error::other("missing or invalid elevation"));
        }
        heights.push((z * 4.0).round() as i32);
    }
    let base = *heights.iter().min().unwrap();
    let mut q = [0u16; SIZE];
    for (v, z) in q.iter_mut().zip(heights) {
        *v = u16::try_from(z - base).map_err(|_| io::Error::other("elevation span exceeds u16"))?;
    }
    io::stdout().write_all(&encode(&q, base as f32 * 0.25, 0.25))
}
