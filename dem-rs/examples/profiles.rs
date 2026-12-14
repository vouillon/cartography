//! One D1 blob in, pairs of byte count and reconstructed u16 grid out.
use dem::{SIZE, decode, profile};
use std::io::{self, Read, Write};

fn main() -> io::Result<()> {
    let len = std::env::args().nth(1).unwrap().parse::<usize>().unwrap();
    let mut data = vec![0; len];
    io::stdin().read_exact(&mut data)?;
    let mut q = [0; SIZE];
    decode(&data, &mut [0; SIZE], &mut q).ok_or_else(|| io::Error::other("invalid tile"))?;
    let mut out = io::BufWriter::new(io::stdout().lock());
    for tail in [[1, 2, 2, 4], [2, 4, 4, 8]] {
        let mut steps = [1; 12];
        steps[8..].copy_from_slice(&tail);
        let (size, samples) = profile(&q, steps);
        out.write_all(&(size as u32).to_le_bytes())?;
        for v in samples {
            out.write_all(&v.to_le_bytes())?;
        }
    }
    out.flush()
}
