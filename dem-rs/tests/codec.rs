use dem::{N, SIZE, decode, encode};

fn check(tile: &[u16; SIZE]) -> Vec<u8> {
    let blob = encode(tile, -419.5, 0.25);
    let mut result = [17; SIZE];
    decode(&blob, &mut [0; SIZE], &mut result).unwrap();
    assert!(tile == &result);
    blob
}

#[test]
fn flat_and_sparse() {
    let mut tile = [0; SIZE];
    let blob = check(&tile);
    assert_eq!(blob.len(), 20);
    assert_eq!(&blob[..8], &[0xd1, 0x41, 4, 1, 4, 1, 0, 0]);
    assert_eq!(&blob[8..12], &(-419.5f32).to_le_bytes());
    for i in [0, N - 1, N * (N - 1), SIZE - 1, SIZE / 2 + 130] {
        tile[i] = u16::MAX;
    }
    assert!(check(&tile).len() < 2048);
}

#[test]
fn full_range() {
    let mut tile = [0; SIZE];
    let mut seed = 43_u32;
    for (i, q) in tile.iter_mut().enumerate() {
        *q = if (i % N + i / N).is_multiple_of(2) {
            0
        } else {
            65535
        };
    }
    check(&tile);
    for q in &mut tile[1..] {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        *q = (seed >> 16) as u16;
    }
    check(&tile);
}

#[test]
fn ramp_and_invalid_streams() {
    let mut tile = [0; SIZE];
    for (i, q) in tile.iter_mut().enumerate() {
        *q = (i % N + 3 * (i / N)) as u16;
    }
    let blob = check(&tile);
    let (size, reconstructed) = dem::profile(&tile, [1; 12]);
    assert_eq!(size, blob.len() + 12);
    assert_eq!(reconstructed, tile);
    let mut work = [0; SIZE];
    let mut out = [0; SIZE];
    for n in 0..blob.len() {
        assert!(decode(&blob[..n], &mut work, &mut out).is_none());
    }
    for (index, value) in [
        (0, 0),
        (1, 0x42),
        (2, 1),
        (7, 0x80),
        (15, 0xff),
        (18, 0),
        (20, 0xff),
    ] {
        let mut bad = blob.clone();
        bad[index] = value;
        assert!(decode(&bad, &mut work, &mut out).is_none());
    }
    let mut bad = blob;
    bad.push(0);
    assert!(decode(&bad, &mut work, &mut out).is_none());
}
