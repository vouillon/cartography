//! Native tile filter for build.py. Quantize before rebasing to keep gutters exact.
mod distance;
use dem::{BLOCK, N, SIZE, decode, encode, encode_blocks};
use std::io::{self, BufRead, Read, Write};

fn main() -> io::Result<()> {
    let mut args = std::env::args().skip(1).peekable();
    let mut input = io::stdin().lock();
    let mut out = io::BufWriter::new(io::stdout().lock());
    if args.next_if(|s| s == "--distance").is_some() {
        return distance::run(args, input, out);
    }
    if args.next_if(|s| s == "--decode").is_some() {
        if args.next().is_some() {
            return Err(io::Error::other("unexpected arguments after --decode"));
        }
        let mut blob = Vec::new();
        input.take(1 << 19).read_to_end(&mut blob)?;
        return decode_heights(&blob, &mut out);
    }
    if args.next_if(|s| s == "--decode-stream").is_some() {
        if args.next().is_some() {
            return Err(io::Error::other(
                "unexpected arguments after --decode-stream",
            ));
        }
        return decode_stream(&mut input, &mut out);
    }
    if args.next_if(|s| s == "--stream").is_some() {
        if args.next().is_some() {
            return Err(io::Error::other("unexpected arguments after --stream"));
        }
        return stream(&mut input, &mut out);
    }
    let roundtrip = args.next_if(|s| s == "--roundtrip").is_some();
    let step = args
        .next()
        .map_or(Some(0.25), |v| v.parse::<f32>().ok())
        .ok_or_else(|| io::Error::other("invalid step"))?;
    let shifts = args
        .next()
        .map(|v| v.parse::<u32>())
        .transpose()
        .map_err(|_| io::Error::other("invalid block shifts"))?
        .unwrap_or(0);
    if args.next().is_some() {
        return Err(io::Error::other("unexpected arguments"));
    }
    let mut data = vec![0; SIZE * 4];
    input.read_exact(&mut data)?;
    let blob = tile(&data, step, shifts, roundtrip)?;
    out.write_all(&blob)?;
    out.flush()
}

// Read a single D1 payload and return the decoded grid in metres for
// compositing lower-zoom overrides against the exact archived surface.
fn decode_heights(blob: &[u8], out: &mut impl Write) -> io::Result<()> {
    let mut q = [0; SIZE];
    decode(blob, &mut [0; SIZE], &mut q).ok_or_else(|| io::Error::other("invalid D1 tile"))?;
    let base = f32::from_le_bytes(blob[8..12].try_into().unwrap());
    let step = f32::from_le_bytes(blob[12..16].try_into().unwrap());
    for v in q {
        out.write_all(&(base + step * f32::from(v)).to_le_bytes())?;
    }
    out.flush()
}

// Each request is a little-endian u32 byte count and D1 bytes.
// Reply with 260² f32 heights in metres before reading again.
fn decode_stream(input: &mut impl BufRead, out: &mut impl Write) -> io::Result<()> {
    let mut blob = Vec::new();
    while !input.fill_buf()?.is_empty() {
        let mut header = [0; 4];
        input.read_exact(&mut header)?;
        let len = u32::from_le_bytes(header) as usize;
        if !(20..1 << 19).contains(&len) {
            return Err(io::Error::other("invalid D1 length"));
        }
        blob.resize(len, 0);
        input.read_exact(&mut blob)?;
        decode_heights(&blob, out)?;
    }
    Ok(())
}

// Each request is a little-endian (f32 step, u32 shifts) and 260² f32
// samples. Reply with a u32 byte count and D1 bytes before reading again.
fn stream(input: &mut impl BufRead, out: &mut impl Write) -> io::Result<()> {
    let mut data = vec![0; SIZE * 4];
    while !input.fill_buf()?.is_empty() {
        let mut header = [0; 8];
        input.read_exact(&mut header)?;
        let step = f32::from_le_bytes(header[..4].try_into().unwrap());
        let shifts = u32::from_le_bytes(header[4..].try_into().unwrap());
        input.read_exact(&mut data)?;
        let blob = tile(&data, step, shifts, false)?;
        out.write_all(&(blob.len() as u32).to_le_bytes())?;
        out.write_all(&blob)?;
        out.flush()?;
    }
    Ok(())
}

fn tile(data: &[u8], step: f32, shifts: u32, roundtrip: bool) -> io::Result<Vec<u8>> {
    // Multiples of 1/64 m keep both base and step*q exact in f32
    // throughout the supported elevation range, even across different bases.
    if !(0.125..=4.0).contains(&step) || (step * 64.).fract() != 0. {
        return Err(io::Error::other(
            "expected 0.125..4 m in increments of 1/64 m",
        ));
    }
    let shift = |i: usize| (shifts >> (2 * i)) & 3;
    let largest = (0..16).map(shift).max().unwrap();
    if !(0..16).any(|i| shift(i) == 0) || step * (1 << largest) as f32 > 4. {
        return Err(io::Error::other("invalid block steps"));
    }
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
    let mut blob = if shifts == 0 {
        encode(&q, base, step)
    } else {
        encode_blocks(&q, base, step, shifts)
    };
    if roundtrip {
        let mut decoded = [0; SIZE];
        decode(&blob, &mut [0; SIZE], &mut decoded)
            .ok_or_else(|| io::Error::other("invalid encoded tile"))?;
        if decoded != q {
            return Err(io::Error::other("round-trip mismatch"));
        }
        for v in decoded {
            blob.extend_from_slice(&v.to_le_bytes());
        }
    }
    Ok(blob)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decode_heights_preserves_base_and_step() {
        let data: Vec<_> = (0..SIZE)
            .flat_map(|i| (0.25 * (i % 317) as f32 - 51.5).to_le_bytes())
            .collect();
        let blob = tile(&data, 0.25, 0, false).unwrap();
        let mut out = Vec::new();
        decode_heights(&blob, &mut out).unwrap();
        assert_eq!(out, data);
        assert!(decode_heights(&blob[..19], &mut out).is_err());
    }

    #[test]
    fn decode_stream_decodes_multiple_tiles() {
        let data: Vec<_> = (0..SIZE)
            .flat_map(|i| (0.25 * (i % 317) as f32 - 51.5).to_le_bytes())
            .collect();
        let blob = tile(&data, 0.25, 0, false).unwrap();
        let mut input = Vec::new();
        for _ in 0..2 {
            input.extend((blob.len() as u32).to_le_bytes());
            input.extend(&blob);
        }
        let mut out = Vec::new();
        decode_stream(&mut input.as_slice(), &mut out).unwrap();
        assert_eq!(out.len(), data.len() * 2);
        assert_eq!(&out[..data.len()], data.as_slice());
        assert_eq!(&out[data.len()..], data.as_slice());
        assert!(decode_stream(&mut 19u32.to_le_bytes().as_slice(), &mut Vec::new()).is_err());
    }

    #[test]
    fn stream_switches_steps_and_transforms() {
        let mut input = Vec::new();
        let mut expected = Vec::new();
        for (step, shifts) in [(0.25f32, 0), (0.25, 0xe4e4e4e4u32), (1., 0)] {
            let data: Vec<_> = (0..SIZE)
                .flat_map(|i| ((i % 317) as f32 - 100.5).to_le_bytes())
                .collect();
            input.extend(step.to_le_bytes());
            input.extend(shifts.to_le_bytes());
            input.extend(&data);
            let blob = tile(&data, step, shifts, false).unwrap();
            expected.extend((blob.len() as u32).to_le_bytes());
            expected.extend(blob);
        }
        let mut output = Vec::new();
        stream(&mut input.as_slice(), &mut output).unwrap();
        assert_eq!(output, expected);
    }

    #[test]
    fn stream_rejects_truncated_headers_and_payloads() {
        let mut bytes = vec![0; 8 + SIZE * 4];
        bytes[..4].copy_from_slice(&0.25f32.to_le_bytes());
        for n in [1, 7, 8, bytes.len() - 1] {
            let mut out = Vec::new();
            let err = stream(&mut &bytes[..n], &mut out).unwrap_err();
            assert_eq!(err.kind(), io::ErrorKind::UnexpectedEof);
            assert!(out.is_empty());
        }
        bytes[4..8].fill(0xff);
        assert!(stream(&mut bytes.as_slice(), &mut Vec::new()).is_err());
    }
}
