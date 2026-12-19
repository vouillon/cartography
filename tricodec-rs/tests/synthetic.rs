//! Hand-made streams for each form of the format, checked against triangles
//! computed by hand; random chunks against the recursive reference; every
//! error code; the export table.

mod common;

use common::*;
use tricodec::{Chunk, Error, decode::scratch_len};

/// One group of the given features `(npts, indices)`, decoded.
fn one_group(feats: &[(usize, usize)], topo: &[u8], bits: &[u8]) -> Result<Vec<u32>, Error> {
    let (gs, fp, np) = groups(&[feats.to_vec()]);
    decode_u32s(&chunk(np, &gs, &fp, topo, bits))
}

fn varints(v: &[u64]) -> Vec<u8> {
    let mut b = Vec::new();
    for &x in v {
        put_varint(&mut b, x);
    }
    b
}

#[test]
fn simple_quad_right_then_left() {
    // h = 4 * 4: the walk 0 1 2 3; root on (0, 3).
    // Masks 2, 0: root apex 1, (0, 1, 3); right child (1, 2, 3).
    assert_eq!(
        one_group(&[(4, 6)], &[16], &[0b0000_0010]).unwrap(),
        [0, 1, 3, 1, 2, 3]
    );
    // Masks 1, 0: root apex 2, (0, 2, 3); left child (0, 1, 2).
    assert_eq!(
        one_group(&[(4, 6)], &[16], &[0b0000_0001]).unwrap(),
        [0, 2, 3, 0, 1, 2]
    );
    // A feature of 6 points walking only its first 5 (m <= npts), after a
    // feature with no triangle (h = 0), so at base 2: a pentagon, masks 3, 0, 0:
    // root (0, 2, 4), left (0, 1, 2), right (2, 3, 4), plus 2.
    assert_eq!(
        one_group(&[(2, 0), (6, 9)], &[0, 20], &[0b0000_0011]).unwrap(),
        [2, 4, 6, 2, 3, 4, 4, 5, 6]
    );
}

#[test]
fn explicit() {
    // h = 2 T + 1, T = 2; points relative to the feature's first (300), one
    // of them a two-byte varint (200 = 0xC8 0x01).
    let topo = varints(&[5, 2, 0, 1, 200, 7, 3]);
    let out = one_group(&[(300, 0), (250, 6)], &[&[0u8][..], &topo].concat(), &[]).unwrap();
    assert_eq!(out, [302, 300, 301, 500, 307, 303]);
}

#[test]
fn general_components_runs_up_and_down() {
    // h = 4 * 2 + 2: two components of a feature of 10 points at base 7.
    // Component 1: runs (5, +3), (2, -2): walk 5 6 7 2 1; cursor 0 then 8,
    //   then 0. Masks 3, 0, 0: root (5, 7, 1), left (5, 6, 7), right (7, 2, 1).
    // Component 2: runs (9, -2), (0, +1): walk 9 8 0; cursor 0 then 7, then
    //   1. Mask 0: (9, 8, 0).
    let topo = varints(&[
        10,
        2,
        zigzag(5),
        zigzag(3),
        zigzag(2 - 8),
        zigzag(-2),
        2,
        zigzag(9),
        zigzag(-2),
        zigzag(0 - 7),
        zigzag(1),
    ]);
    let out = one_group(
        &[(7, 0), (10, 12)],
        &[&[0u8][..], &topo].concat(),
        &[0b0000_0011],
    )
    .unwrap();
    let expected: Vec<u32> = [5, 7, 1, 5, 6, 7, 7, 2, 1, 9, 8, 0]
        .iter()
        .map(|v| v + 7)
        .collect();
    assert_eq!(out, expected);
}

#[test]
fn masks_across_features_groups_and_bytes() {
    // Group 0: two quads (masks 2 0, 1 0); group 1: no triangles (no
    // stream); group 2: a quad (masks 2 0) and a pentagon (3 0 0). The
    // masks run on across features and groups: 2 0 1 0 | 2 0 3 0 | 0.
    let (gs, fp, np) = groups(&[vec![(4, 6), (4, 6)], vec![(5, 0)], vec![(4, 6), (5, 9)]]);
    let bits = [0b00_01_00_10, 0b00_11_00_10, 0b00];
    let out = decode_u32s(&chunk(np, &gs, &fp, &[16, 16, 16, 20], &bits)).unwrap();
    let mut expected = vec![0, 1, 3, 1, 2, 3, 4, 6, 7, 4, 5, 6];
    expected.extend([13, 14, 16, 14, 15, 16]);
    expected.extend([17, 19, 21, 17, 18, 19, 19, 20, 21]);
    assert_eq!(out, expected);
}

#[test]
fn h_two_is_no_component() {
    // h = 4 * 0 + 2: zero components, accepted by the OCaml decoder too.
    assert_eq!(
        one_group(&[(3, 0), (4, 6)], &[2, 16], &[0b10]).unwrap(),
        [3, 4, 6, 4, 5, 6]
    );
}

/// A fan of `m` points: all left (masks 1 ... 1 0) or all right (2 ... 2 0).
fn fan(m: usize, left: bool) {
    let mut bits = Bits::default();
    for t in 0..m - 2 {
        bits.put(if t == m - 3 {
            0
        } else if left {
            1
        } else {
            2
        });
    }
    let topo = varints(&[4 * m as u64]);
    let out = one_group(&[(m, 3 * (m - 2))], &topo, &bits.bytes).unwrap();
    let mut expected = Vec::new();
    for t in 0..(m - 2) as u32 {
        if left {
            // (0, m - 2 - t, m - 1 - t)
            expected.extend([0, m as u32 - 2 - t, m as u32 - 1 - t]);
        } else {
            // (t, t + 1, m - 1)
            expected.extend([t, t + 1, m as u32 - 1]);
        }
    }
    assert_eq!(out, expected);
}

#[test]
fn deep_fans() {
    for m in [3, 4, 5, 300, 12_345, 60_000] {
        fan(m, true);
        fan(m, false);
    }
}

#[test]
fn long_general_walk() {
    // One component of 20,000 points in runs of 7, alternately up and down,
    // with random masks; checked against the recursive reference.
    let mut rng = Rng::new(7);
    let npts = 50_000usize;
    let mut walk = Vec::new();
    let mut topo = varints(&[4 + 2]);
    let mut runs = Vec::new();
    for r in 0..20_000 / 7 + 1 {
        let up = r % 2 == 0;
        let s = 100 + 7 * r as i64 + if up { 0 } else { 6 };
        let k = 7.min(20_000 - walk.len()) as i64;
        if k == 0 {
            break;
        }
        for t in 0..k {
            walk.push((s + if up { t } else { -t }) as u32);
        }
        runs.push((s, if up { k } else { -k }));
    }
    put_varint(&mut topo, runs.len() as u64);
    let mut cursor = 0;
    for (s, l) in runs {
        put_varint(&mut topo, zigzag(s - cursor));
        put_varint(&mut topo, zigzag(l));
        cursor = s + l;
    }
    let masks = random_masks(&mut rng, walk.len() - 2, 0);
    let mut bits = Bits::default();
    masks.iter().for_each(|&m| bits.put(m));
    let expected = reference_tree(&walk, &masks).unwrap();
    assert_eq!(
        one_group(&[(npts, expected.len())], &topo, &bits.bytes).unwrap(),
        expected
    );
}

#[test]
fn random_chunks_against_reference() {
    let mut rng = Rng::new(42);
    let mut tris = 0;
    for k in 0..2000 {
        let wide = k % 50 == 0;
        let (c, expected) = random_chunk(&mut rng, wide);
        let chunk = Chunk::parse(&c).unwrap();
        assert_eq!(chunk.wide(), wide);
        assert_eq!(decode_u32s(&c).unwrap(), expected, "chunk {k}");
        tris += expected.len() / 3;
    }
    assert!(tris > 50_000);
}

#[test]
fn wide_chunk_is_u32() {
    let mut rng = Rng::new(3);
    let (c, expected) = loop {
        let (c, e) = random_chunk(&mut rng, true);
        if e.iter().any(|&v| v > 65_535) {
            break (c, e);
        }
    };
    let chunk = Chunk::parse(&c).unwrap();
    assert!(chunk.wide() && chunk.index_bytes() == 4);
    let n = chunk.index_count();
    let (mut w, mut s) = (vec![0; scratch_len(n)], vec![0; scratch_len(n)]);
    let mut o16 = vec![0u16; n];
    assert_eq!(
        chunk.decode_u16(&mut o16, &mut w, &mut s),
        Err(Error::Output)
    );
    let mut o32 = vec![0u32; n];
    assert_eq!(chunk.decode_u32(&mut o32, &mut w, &mut s), Ok(n));
    assert_eq!(o32, expected);
}

#[test]
fn errors() {
    let quad = |topo: &[u8], bits: &[u8]| one_group(&[(4, 6)], topo, bits);
    let (gs, fp, np) = groups(&[vec![(4, 6)]]);
    // No coded sections.
    let flat: Vec<i32> = gs.iter().flatten().copied().collect();
    let plain = container(
        b"OSMCHUNK",
        2,
        &[
            ("points", 6, 2 * np, vec![0; 8 * np]),
            ("groups", 5, 8, i32s(&flat)),
            ("feat_point", 5, 1, i32s(&fp)),
        ],
    );
    assert_eq!(decode_u32s(&plain), Err(Error::NoCoded));
    let good = chunk(np, &gs, &fp, &[16], &[2]);
    assert!(decode_u32s(&good).is_ok());
    // Container: magic, version, file_len, truncation.
    let mut bad = good.clone();
    bad[0] = b'X';
    assert_eq!(decode_u32s(&bad), Err(Error::Container));
    let mut bad = good.clone();
    bad[8] = 1; // version 1 (explicit indices, rings): refused
    assert_eq!(decode_u32s(&bad), Err(Error::Container));
    let mut bad = good.clone();
    bad[8] = 3;
    assert_eq!(decode_u32s(&bad), Err(Error::Container));
    let mut bad = good.clone();
    bad[16] ^= 64;
    assert_eq!(decode_u32s(&bad), Err(Error::Container));
    assert_eq!(decode_u32s(&good[..good.len() - 64]), Err(Error::Container));
    assert_eq!(decode_u32s(&good[..20]), Err(Error::Container));
    // Groups: index range not contiguous; feature out of its group.
    let mut g2 = gs.clone();
    g2[0][4] = 3;
    assert_eq!(
        decode_u32s(&chunk(np, &g2, &fp, &[16], &[2])),
        Err(Error::Groups)
    );
    assert_eq!(
        decode_u32s(&chunk(np, &gs, &[5], &[16], &[2])),
        Err(Error::Groups)
    );
    let mut g2 = gs.clone();
    g2[0][7] = i32::MAX;
    assert_eq!(
        decode_u32s(&chunk(np, &g2, &fp, &[16], &[2])),
        Err(Error::Groups)
    );
    // Varint: truncated, too long.
    assert_eq!(quad(&[0x90], &[2]), Err(Error::Varint));
    assert_eq!(
        quad(&[0x90, 0x80, 0x80, 0x80, 0x00], &[2]),
        Err(Error::Varint)
    );
    // Range: a walk longer than the feature, of 2 points, a run out of it.
    assert_eq!(quad(&[20], &[2]), Err(Error::Range));
    assert_eq!(quad(&[8], &[2]), Err(Error::Range));
    assert_eq!(
        quad(&varints(&[6, 1, zigzag(2), zigzag(3)]), &[2]),
        Err(Error::Range)
    );
    assert_eq!(
        quad(&varints(&[6, 1, zigzag(0), zigzag(0)]), &[2]),
        Err(Error::Range)
    );
    assert_eq!(quad(&varints(&[3, 0, 1, 4]), &[]), Err(Error::Range));
    // Tree: masks stepping past the end, or ending early.
    assert_eq!(quad(&[16], &[0b0000]), Err(Error::Tree));
    assert_eq!(quad(&[16], &[0b0101]), Err(Error::Tree));
    // Bits truncated.
    assert_eq!(quad(&[16], &[]), Err(Error::Bits));
    // Mismatch: bytes left in either stream; fewer indices than the group's.
    assert_eq!(quad(&[16, 0], &[2]), Err(Error::Mismatch));
    assert_eq!(quad(&[16], &[2, 0]), Err(Error::Mismatch));
    assert_eq!(one_group(&[(4, 9)], &[16], &[2]), Err(Error::Mismatch));
    // Output and scratch too small, misaligned output.
    let c = Chunk::parse(&good).unwrap();
    let (mut w, mut s) = (vec![0; 4], vec![0; 4]);
    assert_eq!(
        c.decode_u16(&mut [0; 5], &mut w, &mut s),
        Err(Error::Output)
    );
    assert_eq!(
        c.decode_u16(&mut [0; 6], &mut w[..3], &mut s),
        Err(Error::Scratch)
    );
    assert_eq!(
        c.decode_u16(&mut [0; 6], &mut w, &mut s[..2]),
        Err(Error::Scratch)
    );
    let mut buf = [0u32; 8];
    let bytes: &mut [u8] =
        unsafe { std::slice::from_raw_parts_mut(buf.as_mut_ptr() as *mut u8, 32) };
    assert_eq!(
        tricodec::decode(&good, &mut bytes[1..], &mut w, &mut s),
        Err(Error::Output)
    );
    assert_eq!(
        tricodec::decode(&good, &mut bytes[2..], &mut w, &mut s),
        Ok(6)
    );
    // Codes are distinct and negative.
    let all = [
        Error::NoCoded,
        Error::Container,
        Error::Groups,
        Error::Varint,
        Error::Range,
        Error::Tree,
        Error::Bits,
        Error::Mismatch,
        Error::Output,
        Error::Scratch,
        Error::Arg,
    ];
    let mut codes: Vec<i32> = all.iter().map(|e| e.code()).collect();
    assert!(codes.iter().all(|&c| c < 0));
    codes.sort();
    codes.dedup();
    assert_eq!(codes.len(), all.len());
}

/// The export table, natively (one test: the arenas are global).
#[test]
fn export_table() {
    use tricodec::ffi::*;
    assert_eq!(td_version(), ABI_VERSION);
    let mut rng = Rng::new(99);
    let (c, expected) = random_chunk(&mut rng, false);
    // Before any reservation.
    if td_input().is_null() {
        assert_eq!(td_decode(c.len() as u32), Error::Arg.code());
    }
    let c_info = tricodec::Chunk::parse(&c).unwrap();
    assert_eq!(
        td_reserve(
            c.len() as u32,
            c_info.points() as u32,
            expected.len() as u32,
            c_info.feature_count() as u32
        ),
        1
    );
    let input = td_input();
    let copy = |c: &[u8]| unsafe { std::ptr::copy_nonoverlapping(c.as_ptr(), td_input(), c.len()) };
    copy(&c);
    assert_eq!(td_decode(c.len() as u32), expected.len() as i32);
    assert_eq!(td_index_bytes(), 2);
    let out = unsafe { std::slice::from_raw_parts(td_indices() as *const u16, expected.len()) };
    assert!(out.iter().map(|&v| v as u32).eq(expected.iter().copied()));
    // A smaller reservation changes nothing.
    assert_eq!(td_reserve(10, 10, 10, 10), 1);
    assert_eq!(td_input(), input);
    // Longer than the input arena.
    assert_eq!(td_decode(c.len() as u32 + 1), Error::Arg.code());
    assert_eq!(td_index_bytes(), 0);
    // A chunk with more indices than reserved, then reserved.
    let (c2, e2) = loop {
        let (c2, e2) = random_chunk(&mut rng, true);
        if e2.len() > expected.len() && c2.len() > c.len() {
            break (c2, e2);
        }
    };
    let c2_info = tricodec::Chunk::parse(&c2).unwrap();
    assert_eq!(
        td_reserve(
            c2.len() as u32,
            c2_info.points() as u32,
            0,
            c2_info.feature_count() as u32
        ),
        1
    );
    copy(&c2);
    assert_eq!(td_decode(c2.len() as u32), Error::Output.code());
    assert_eq!(
        td_reserve(
            0,
            c2_info.points() as u32,
            e2.len() as u32,
            c2_info.feature_count() as u32
        ),
        1
    );
    copy(&c2);
    assert_eq!(td_decode(c2.len() as u32), e2.len() as i32);
    assert_eq!(td_index_bytes(), 4);
    let out = unsafe { std::slice::from_raw_parts(td_indices() as *const u32, e2.len()) };
    assert_eq!(out, &e2[..]);
    // The first chunk again, through the grown arenas.
    copy(&c);
    assert_eq!(td_decode(c.len() as u32), expected.len() as i32);
    assert_eq!(td_index_bytes(), 2);
}
