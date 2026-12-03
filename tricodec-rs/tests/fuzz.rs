//! Malformed chunks: real chunks (the first ones of `liechtenstein-coded`
//! in `$TRICODEC_DATA_DIR`, default `../web/data`; random synthetic ones
//! when absent) with random bytes of the coded streams, the groups and the
//! feature offsets changed, truncated, or with another `file_len`. The
//! decoder must return an error or indices all within the chunk's points;
//! it must never panic (the test build has overflow checks on).

mod common;

use common::*;
use tricodec::container::{Container, DType};
use tricodec::Chunk;

/// Byte ranges of a chunk's sections, by name.
fn section_range(bytes: &[u8], name: &[u8], dtype: DType) -> Option<(usize, usize)> {
    let c = Container::parse(bytes, b"OSMCHUNK", 1).ok()?;
    let s = c.section(name, dtype).ok()?;
    let start = s.bytes.as_ptr() as usize - bytes.as_ptr() as usize;
    Some((start, start + s.bytes.len()))
}

fn real_chunks() -> Vec<Vec<u8>> {
    let dir = data_dir();
    let (Ok(map), Ok(data)) = (std::fs::read(dir.join("liechtenstein-coded.map")), std::fs::read(dir.join("liechtenstein-coded.chunks")))
    else {
        return Vec::new();
    };
    let c = Container::parse(&map, b"OSMMAP\0\0", 1).expect("manifest");
    let s = c.section(b"chunks", DType::F64).expect("chunks");
    let f = |i: usize| f64::from_le_bytes(s.bytes[8 * i..8 * i + 8].try_into().unwrap()) as usize;
    (0..s.count / 8)
        .map(|k| data[f(8 * k)..f(8 * k) + f(8 * k + 1)].to_vec())
        .filter(|b| Chunk::parse(b).map(|c| c.index_count() > 0).unwrap_or(false))
        .take(12)
        .collect()
}

#[test]
fn mutated_chunks() {
    let mut chunks = real_chunks();
    let real = !chunks.is_empty();
    if !real {
        let mut rng = Rng::new(3);
        chunks = (0..12).map(|_| random_chunk(&mut rng, false).0).collect();
    }
    let mut rng = Rng::new(7);
    let (mut errors, mut accepted, mut runs) = (0usize, 0usize, 0usize);
    for base in &chunks {
        let topo = section_range(base, b"tri_topology", DType::U8);
        let bits = section_range(base, b"tri_bits", DType::U8);
        let groups = section_range(base, b"groups", DType::I32);
        let feat = section_range(base, b"feat_point", DType::I32);
        for round in 0..400 {
            let mut b = base.clone();
            match round % 6 {
                0..=3 => {
                    let r = [topo, bits, groups, feat][round % 4];
                    if let Some((s, e)) = r {
                        if e > s {
                            for _ in 0..1 + rng.below(3) {
                                let i = s + rng.below(e - s);
                                b[i] = rng.next() as u8;
                            }
                        }
                    }
                }
                4 => b.truncate(rng.below(b.len())),
                _ => {
                    let l = rng.next() as u64 % (2 * b.len() as u64 + 1);
                    b[16..24].copy_from_slice(&l.to_le_bytes());
                }
            }
            runs += 1;
            match decode_u32s(&b) {
                Err(_) => errors += 1,
                Ok(v) => {
                    accepted += 1;
                    let np = Chunk::parse(&b).unwrap().points() as u32;
                    assert!(v.iter().all(|&x| x < np), "an index beyond the {np} points");
                }
            }
        }
    }
    println!(
        "fuzz on {} {} chunks: {runs} mutated, {errors} rejected, {accepted} accepted with indices within the points",
        chunks.len(),
        if real { "real (liechtenstein-coded)" } else { "synthetic" }
    );
}
