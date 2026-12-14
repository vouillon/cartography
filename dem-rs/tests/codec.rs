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

#[test]
fn mixed_blocks_roundtrip_and_validation() {
    // All four shifts, negative base, nonzero aligned minimum, one
    // constant block and both high and low extrema on block boundaries.
    let mut tile = [0; SIZE];
    for (i, q) in tile.iter_mut().enumerate() {
        let x = i % N;
        let y = i / N;
        let shift = x / 65;
        *q = if x >= 195 && y < 65 {
            80
        } else {
            (((x + 3 * y) % 900 + 8) << shift) as u16
        };
    }
    tile[64] = 3;
    tile[65 * N] = 65535;
    let blob = dem::encode_blocks(&tile, -420., 0.25, 0xe4e4e4e4);
    assert_eq!(blob[1], 0x44);
    assert_eq!(blob[6], 3);
    assert_eq!(&blob[20..24], &[0xe4; 4]);
    let mut work = [0; SIZE];
    let mut out = [0; SIZE];
    decode(&blob, &mut work, &mut out).unwrap();
    assert!(tile == out);
    for n in [19, 20, 23, 24, blob.len() / 2, blob.len() - 1] {
        assert!(decode(&blob[..n], &mut work, &mut out).is_none());
    }
    for (index, value) in [(6, 2), (6, 8), (16, 254)] {
        let mut bad = blob.clone();
        bad[index] = value;
        assert!(decode(&bad, &mut work, &mut out).is_none());
    }
    let mut bad = blob.clone();
    bad[20..24].fill(0xff);
    assert!(decode(&bad, &mut work, &mut out).is_none());
    let mut bad = blob;
    bad.push(0);
    assert!(decode(&bad, &mut work, &mut out).is_none());
}

#[test]
fn constant_blocks() {
    let mut tile = [0; SIZE];
    for (i, q) in tile.iter_mut().enumerate() {
        *q = 8 * ((i / N / 65) * 4 + i % N / 65) as u16;
    }
    let blob = dem::encode_blocks(&tile, -420., 0.25, 0xe4e4e4e4);
    assert_eq!(blob.len(), 24 + 16 * 17 / 8);
    let mut out = [0; SIZE];
    decode(&blob, &mut [0; SIZE], &mut out).unwrap();
    assert!(tile == out);
}

#[test]
fn vertical_steps_round_before_rebasing() {
    use std::{
        io::Write,
        process::{Command, Stdio},
    };
    for step in [0.25f32, 0.5, 0.59375, 0.75, 1., 1.203125] {
        let mut child = Command::new(env!("CARGO_BIN_EXE_dem"))
            .arg(step.to_string())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let data = [-20.5, -0.5, 0., 0.499, 0.5, 5.5, 7.6];
        let input: Vec<u8> = data
            .iter()
            .cycle()
            .take(SIZE)
            .flat_map(|z| (step * z).to_le_bytes())
            .collect();
        child.stdin.take().unwrap().write_all(&input).unwrap();
        let result = child.wait_with_output().unwrap();
        assert!(result.status.success());
        let blob = &result.stdout;
        assert_eq!(&blob[8..12], &(-21. * step).to_le_bytes());
        assert_eq!(&blob[12..16], &step.to_le_bytes());
        let mut out = [0; SIZE];
        decode(blob, &mut [0; SIZE], &mut out).unwrap();
        assert_eq!(&out[..7], &[0, 20, 21, 21, 22, 27, 29]);
    }
}
