//! Split-stream Rice (`tricodec::rice`) against the bit-by-bit reference (tests/common):
//! streams of every k 0 to 32 (the encoder's choice, and every k given per block),
//! every length 0 to 100 and longer ones, escapes and extreme values; then mutated,
//! truncated, extended streams and wrong counts: the same values or the same rejection,
//! never a panic (the output exactly `n` long: nothing written past it).

mod common;

use common::*;
use tricodec::rice;

/// Values of random widths per block, with outliers (escapes) and extremes.
fn values(rng: &mut Rng, n: usize) -> Vec<u32> {
    let widths: Vec<u32> = (0..n.div_ceil(32)).map(|_| rng.below(33) as u32).collect();
    (0..n)
        .map(|i| {
            let w = widths[i / 32];
            match rng.below(50) {
                0 => u32::MAX,
                1 => rng.next() as u32,
                2 => 0,
                3 => 1 << rng.below(32),
                _ if w == 0 => 0,
                _ => (rng.next() as u32) & ((1u64 << w) - 1) as u32,
            }
        })
        .collect()
}

fn decode(s: &[u8], n: usize) -> Result<Vec<u32>, tricodec::Error> {
    let mut out = vec![0u32; n];
    let mut q = vec![0u8; n + 32];
    let mut escm = vec![0u32; n.div_ceil(32)];
    rice::decode(s, n, &mut out, &mut q, &mut escm)?;
    Ok(out)
}

#[test]
fn round_trips() {
    let mut rng = Rng::new(11);
    let mut cases = 0;
    let mut ks_seen = [0usize; 33];
    for n in (0..=100).chain([255, 256, 257, 1000, 4097]) {
        for _ in 0..40 {
            let v = values(&mut rng, n);
            // The encoder's k.
            let s = rice_encode(&v);
            assert_eq!(decode(&s, n), Ok(v.clone()), "{n} values");
            assert_eq!(rice_reference(&s, n), Ok(v.clone()));
            // Every k given.
            let ks: Vec<u32> = (0..n.div_ceil(32)).map(|_| rng.below(33) as u32).collect();
            for &k in &ks {
                ks_seen[k as usize] += 1;
            }
            let s = rice_encode_k(&v, &ks);
            assert_eq!(decode(&s, n), Ok(v.clone()), "{n} values, k {ks:?}");
            assert_eq!(rice_reference(&s, n), Ok(v));
            cases += 2;
        }
    }
    // Each k alone, on blocks of every kind.
    for k in 0..=32u32 {
        for n in [1, 31, 32, 33, 64, 65, 100] {
            let v = values(&mut rng, n);
            let s = rice_encode_k(&v, &vec![k; n.div_ceil(32)]);
            assert_eq!(decode(&s, n), Ok(v), "k {k}, {n} values");
            cases += 1;
        }
    }
    assert!(ks_seen.iter().all(|&c| c > 0));
    println!("rice: {cases} streams decoded, every k 0..=32");
}

#[test]
fn malformed_like_the_reference() {
    let mut rng = Rng::new(5);
    let (mut same_err, mut same_ok) = (0usize, 0usize);
    for round in 0..60_000 {
        let n = match rng.below(4) {
            0 => rng.below(5),
            1 => rng.below(101),
            2 => 31 + rng.below(3),
            _ => rng.below(700),
        };
        let v = values(&mut rng, n);
        let mut s = if rng.chance(1, 2) {
            rice_encode(&v)
        } else {
            let ks: Vec<u32> = (0..n.div_ceil(32)).map(|_| rng.below(33) as u32).collect();
            rice_encode_k(&v, &ks)
        };
        let len = s.len();
        match round % 9 {
            0 => s.truncate(rng.below(len.max(1))),
            1 if len > 0 => {
                let i = rng.below(len);
                s[i] = rng.next() as u8;
            }
            2 if len > 0 => {
                let i = rng.below(len);
                s[i] ^= 1 << rng.below(8);
            }
            3 => s.push(rng.next() as u8),
            4 => s.push(0),
            5 if len > 0 => {
                let i = rng.below(len);
                s.insert(i, rng.next() as u8);
            }
            6 if len > 0 => {
                s.remove(rng.below(len));
            }
            7 if len > 1 => {
                // Several bytes.
                for _ in 0..1 + rng.below(4) {
                    let i = rng.below(len);
                    s[i] = rng.next() as u8;
                }
            }
            _ => {}
        }
        let count = if round % 9 == 8 {
            (n + rng.below(5)).saturating_sub(2)
        } else {
            n
        };
        let a = decode(&s, count);
        let b = rice_reference(&s, count);
        match (&a, &b) {
            (Ok(x), Ok(y)) => {
                assert_eq!(x, y, "round {round}");
                same_ok += 1;
            }
            (Err(_), Err(())) => same_err += 1,
            _ => panic!(
                "round {round}: decoder {a:?}, reference {b:?}, stream {s:?}, {count} values"
            ),
        }
    }
    println!(
        "rice: mutated streams: {same_err} refused by both, {same_ok} accepted by both with the same values"
    );
}

#[test]
fn fixed_cases() {
    // One value 5 at k = 1.
    assert_eq!(decode(&[1, 4, 1, 1], 1), Ok(vec![5]));
    assert_eq!(decode(&[0], 0), Ok(vec![]));
    assert!(decode(&[], 0).is_err());
    assert!(decode(&[0, 0], 0).is_err());
    // Quotient 17.
    assert!(decode(&[3, 0, 0, 2, 0], 1).is_err());
    // q = 8 at k = 29: over 2^32; q = 7 fits.
    assert!(decode(&[2, 0, 1, 29, 0, 0, 0, 0], 1).is_err());
    assert_eq!(decode(&[1, 128, 29, 0, 0, 0, 0], 1), Ok(vec![7 << 29]));
    // An escape (q = 19 at k = 0), truncated, extended, non-zero padding.
    assert_eq!(decode(&[3, 0, 0, 1, 0, 194], 1), Ok(vec![19]));
    assert!(decode(&[3, 0, 0, 1, 0], 1).is_err());
    assert!(decode(&[3, 0, 0, 1, 0, 194, 0], 1).is_err());
    assert_eq!(decode(&[3, 0, 0, 1, 0, 65], 1), Ok(vec![17]));
    assert!(decode(&[3, 0, 0, 1, 0, 193], 1).is_err());
    // Escape at k = 28: 2^32, refused; at k = 27: 2^31.
    assert!(decode(&[3, 0, 0, 1, 28, 0, 0, 0, 0, 0], 1).is_err());
    assert_eq!(
        decode(&[3, 0, 0, 1, 27, 0, 0, 0, 0, 0], 1),
        Ok(vec![1 << 31])
    );
    // Scratch too small: an error, not a panic.
    let mut out = [0u32; 1];
    assert!(rice::decode(&[1, 4, 1, 1], 1, &mut out, &mut [0u8; 32], &mut [0u32; 1]).is_err());
    assert!(rice::decode(&[1, 4, 1, 1], 2, &mut out, &mut [0u8; 64], &mut [0u32; 1]).is_err());
}

/// The point streams of real maps (`$TRICODEC_V3_DIR`: `monaco`, `liechtenstein`,
/// `luxembourg`): each decoded as the reference decodes it, then mutated as above.
#[test]
fn real_streams() {
    let Some(dir) = std::env::var_os("TRICODEC_V3_DIR") else {
        println!("SKIP rice real streams: $TRICODEC_V3_DIR needed");
        return;
    };
    let mut rng = Rng::new(17);
    let (mut streams, mut values, mut mutated, mut accepted) = (0usize, 0usize, 0usize, 0usize);
    for name in ["monaco", "liechtenstein", "luxembourg"] {
        let Some((_, chunks)) = geometry_chunks(&std::path::PathBuf::from(&dir), name) else {
            continue;
        };
        for (_, b) in &chunks {
            let mut g = vec![0u32; tricodec::chunk_v3::groups_len(b.len())];
            let c = tricodec::chunk_v3::ChunkV3::parse(b, &mut g).unwrap();
            for s in [c.streams()[2], c.streams()[3]] {
                // The count: the one bits of the unary stream.
                let (mut at, mut u, mut shift) = (0usize, 0usize, 0);
                loop {
                    let x = s[at];
                    at += 1;
                    u |= ((x & 127) as usize) << shift;
                    shift += 7;
                    if x < 128 {
                        break;
                    }
                }
                let n: usize = s[at..at + u].iter().map(|x| x.count_ones() as usize).sum();
                let v = decode(s, n).expect("a real stream");
                assert_eq!(rice_reference(s, n), Ok(v.clone()));
                assert_eq!(rice_encode(&v), s, "the encoder's bytes");
                streams += 1;
                values += n;
                for round in 0..8 {
                    let mut m = s.to_vec();
                    let len = m.len();
                    match round % 4 {
                        0 => m.truncate(rng.below(len)),
                        1 => {
                            let i = rng.below(len);
                            m[i] ^= 1 << rng.below(8);
                        }
                        2 => {
                            let i = rng.below(len);
                            m[i] = rng.next() as u8;
                        }
                        _ => m.push(rng.next() as u8),
                    }
                    let (a, r) = (decode(&m, n), rice_reference(&m, n));
                    assert_eq!(a.is_ok(), r.is_ok(), "{name}: mutated stream");
                    if let (Ok(x), Ok(y)) = (&a, &r) {
                        assert_eq!(x, y);
                        accepted += 1;
                    }
                    mutated += 1;
                }
            }
        }
    }
    println!(
        "rice: {streams} real streams, {values} values: as the reference, and as Rice32.encode codes them; {mutated} mutated: same outcome ({accepted} accepted)"
    );
}

/// With `$TRICODEC_RICE_CASES` (a file name): writes streams and the reference's outcome
/// for `wasm-rice-cases.mjs` (the wasm builds against the reference). Per case,
/// little-endian u32: n, the byte length, then the bytes (padded with zeros to 4), the
/// outcome (1 decoded, 0 refused), then the n values if decoded. Synthetic streams (every
/// k, given or chosen, valid and mutated), then those of `$TRICODEC_V3_DIR`'s maps,
/// mutated.
#[test]
fn wasm_cases() {
    let Some(file) = std::env::var_os("TRICODEC_RICE_CASES") else {
        println!("SKIP rice cases for wasm: $TRICODEC_RICE_CASES needed");
        return;
    };
    let mut rng = Rng::new(23);
    let mut out: Vec<u8> = Vec::new();
    let (mut cases, mut ok) = (0usize, 0usize);
    let mut push = |s: &[u8], n: usize, out: &mut Vec<u8>| {
        let r = rice_reference(s, n);
        out.extend((n as u32).to_le_bytes());
        out.extend((s.len() as u32).to_le_bytes());
        out.extend(s);
        out.resize(out.len().next_multiple_of(4), 0);
        out.extend((r.is_ok() as u32).to_le_bytes());
        if let Ok(v) = &r {
            ok += 1;
            for x in v {
                out.extend(x.to_le_bytes());
            }
        }
        cases += 1;
    };
    let mutate = |rng: &mut Rng, s: &[u8]| -> Vec<u8> {
        let mut m = s.to_vec();
        let len = m.len();
        match rng.below(6) {
            0 => m.truncate(rng.below(len.max(1))),
            1 if len > 0 => {
                let i = rng.below(len);
                m[i] ^= 1 << rng.below(8);
            }
            2 if len > 0 => {
                let i = rng.below(len);
                m[i] = rng.next() as u8;
            }
            3 if len > 0 => {
                let i = rng.below(len);
                m.insert(i, rng.next() as u8);
            }
            4 if len > 0 => {
                m.remove(rng.below(len));
            }
            _ => m.push(rng.next() as u8),
        }
        m
    };
    for round in 0..30_000 {
        let n = match rng.below(4) {
            0 => rng.below(5),
            1 => rng.below(101),
            2 => 31 + rng.below(3),
            _ => rng.below(700),
        };
        let v = values(&mut rng, n);
        let s = if round % 2 == 0 {
            rice_encode(&v)
        } else {
            let ks: Vec<u32> = (0..n.div_ceil(32)).map(|_| rng.below(33) as u32).collect();
            rice_encode_k(&v, &ks)
        };
        if round % 3 == 0 {
            push(&s, n, &mut out);
        } else {
            let m = mutate(&mut rng, &s);
            push(&m, n, &mut out);
        }
    }
    if let Some(dir) = std::env::var_os("TRICODEC_V3_DIR") {
        for name in ["monaco", "liechtenstein", "luxembourg"] {
            let Some((_, chunks)) = geometry_chunks(&std::path::PathBuf::from(&dir), name) else {
                continue;
            };
            for (_, b) in chunks.iter().step_by(4) {
                let mut g = vec![0u32; tricodec::chunk_v3::groups_len(b.len())];
                let c = tricodec::chunk_v3::ChunkV3::parse(b, &mut g).unwrap();
                for s in [c.streams()[2], c.streams()[3]] {
                    let mut at = 0usize;
                    let u = tricodec::bp32::uleb128(s, &mut at).unwrap() as usize;
                    let n: usize = s[at..at + u].iter().map(|x| x.count_ones() as usize).sum();
                    push(s, n, &mut out);
                    for _ in 0..4 {
                        let m = mutate(&mut rng, s);
                        push(&m, n, &mut out);
                    }
                }
            }
        }
    }
    std::fs::write(&file, &out).unwrap();
    println!(
        "rice: {cases} cases for wasm ({ok} decoded by the reference), {} bytes",
        out.len()
    );
}
