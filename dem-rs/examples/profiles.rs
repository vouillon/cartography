//! One D1 blob in, pairs of byte count and reconstructed u16 grid out.
use dem::{SIZE, decode, profile};
use std::io::{self, Read, Write};

fn main() -> io::Result<()> {
    let mut args = std::env::args().skip(1);
    let len = args.next().unwrap().parse::<usize>().unwrap();
    let mut data = vec![0; len];
    io::stdin().read_exact(&mut data)?;
    let mut q = [0; SIZE];
    decode(&data, &mut [0; SIZE], &mut q).ok_or_else(|| io::Error::other("invalid tile"))?;
    let mut out = io::BufWriter::new(io::stdout().lock());
    for name in args {
        let (size, samples) = if name == "lossless" || data[1] & 1 != 0 {
            (len, q.to_vec())
        } else {
            let (tail, rim) = match name.as_str() {
                "balanced" => ([1, 2, 2, 4], 0),
                "ultra" => ([2, 4, 4, 8], 0),
                "rim" => ([1, 2, 2, 4], 3),
                _ => return Err(io::Error::other("unknown profile")),
            };
            let mut steps = [1; 12];
            steps[8..].copy_from_slice(&tail);
            profile(&q, steps, rim)
        };
        out.write_all(&(size as u32).to_le_bytes())?;
        for v in samples {
            out.write_all(&v.to_le_bytes())?;
        }
    }
    out.flush()
}
