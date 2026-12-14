//! BP32 (`tricodec::bp32`) against the bit-by-bit reference (tests/common): random
//! streams of every width 0 to 32, every length 0 to 200 and random longer ones
//! (partial last blocks), then mutated, truncated, extended streams and wrong counts:
//! the same values or the same rejection, never a panic.

mod common;

use common::*;
use tricodec::bp32;

fn values(rng: &mut Rng, n: usize, widths: &[u32]) -> Vec<u32> {
    (0..n)
        .map(|i| {
            let w = widths[i / 32 % widths.len()];
            if w == 0 {
                0
            } else {
                let v = (rng.next() as u32) & ((1u64 << w) - 1) as u32;
                // The block's width reached once in a while.
                if i % 5 == 0 { v | (1 << (w - 1)) } else { v }
            }
        })
        .collect()
}

#[test]
fn every_width_and_length() {
    let mut rng = Rng::new(1);
    let mut cases = 0;
    for w in 0..=32u32 {
        for n in (0..=200).chain([255, 256, 257, 1000, 4097]) {
            let v = values(&mut rng, n, &[w]);
            let s = bp32_encode(&v);
            let mut out = vec![u32::MAX; n + rng.below(40)];
            assert_eq!(
                bp32::decode(&s, n, &mut out),
                Ok(s.len()),
                "width {w}, {n} values"
            );
            assert_eq!(&out[..n], &v[..], "width {w}, {n} values");
            assert_eq!(bp32_reference(&s, n), Ok(v));
            cases += 1;
        }
    }
    // Mixed widths per block.
    for _ in 0..2000 {
        let n = rng.below(600);
        let widths: Vec<u32> = (0..1 + rng.below(8))
            .map(|_| rng.below(33) as u32)
            .collect();
        let v = values(&mut rng, n, &widths);
        let s = bp32_encode(&v);
        let mut out = vec![0; n];
        assert_eq!(bp32::decode(&s, n, &mut out), Ok(s.len()));
        assert_eq!(out, v);
        cases += 1;
    }
    println!("{cases} streams decoded as the reference does");
}

#[test]
fn malformed_streams_as_the_reference() {
    let mut rng = Rng::new(2);
    let (mut rejected, mut accepted) = (0, 0);
    for round in 0..40000 {
        let n = rng.below(300);
        let widths: Vec<u32> = (0..1 + rng.below(4))
            .map(|_| rng.below(33) as u32)
            .collect();
        let v = values(&mut rng, n, &widths);
        let mut s = bp32_encode(&v);
        let mut count = n;
        match round % 5 {
            0 if !s.is_empty() => s.truncate(rng.below(s.len())),
            1 if !s.is_empty() => {
                let i = rng.below(s.len());
                s[i] = rng.next() as u8;
            }
            2 => s.push(rng.next() as u8),
            3 => count = (n + rng.below(70)).saturating_sub(35),
            _ => {
                // A header byte above 32.
                if !s.is_empty() {
                    s[0] = 33 + (rng.below(223) as u8);
                }
            }
        }
        let mut out = vec![0; count + rng.below(40)];
        let mine = bp32::decode(&s, count, &mut out).map(|_| out[..count].to_vec());
        match (mine, bp32_reference(&s, count)) {
            (Ok(a), Ok(b)) => {
                assert_eq!(a, b);
                accepted += 1
            }
            (Err(_), Err(())) => rejected += 1,
            (a, b) => panic!("round {round}: {a:?} vs reference {b:?}"),
        }
    }
    println!("malformed streams: {rejected} rejected, {accepted} accepted, as the reference");
}

#[test]
fn output_too_small() {
    let s = bp32_encode(&[1, 2, 3]);
    let mut out = [0u32; 2];
    assert!(bp32::decode(&s, 3, &mut out).is_err());
}
