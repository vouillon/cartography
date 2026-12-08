//! Map chunk format v3: synthetic chunks of the three layouts and multi-part
//! features; the differential test against the OCaml codec (every chunk of the
//! reference dumps `<name>.ref3.bin` of `test/render/dump_decoded.exe` in
//! `$TRICODEC_REFERENCE_DIR`, the maps in `$TRICODEC_V3_DIR`): points bit for bit and
//! indices, through the library and through the export table; malformed chunks (real
//! ones mutated when `$TRICODEC_V3_DIR` has `liechtenstein`, else synthetic): an error
//! or a valid decode, never a panic, through both.

mod common;

use common::{Rng, decode_v3, geometry_chunks, rice_encode};
use std::path::PathBuf;
use std::sync::Mutex;
use tricodec::chunk_v3::ChunkV3;
use tricodec::ffi::{td_decode, td_index_bytes, td_index_count, td_indices, td_input, td_point_count, td_points, td_reserve, td_version};

/// The export table has one set of arenas per process: one test at a time.
static FFI: Mutex<()> = Mutex::new(());

/// Decodes through the export table: points and indices.
fn ffi_decode(bytes: &[u8], points: usize, features: usize, indices: usize) -> Result<(Vec<f32>, Vec<u32>), i32> {
    assert_eq!(td_reserve(bytes.len() as u32, points as u32, indices as u32, features as u32), 1);
    unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), td_input(), bytes.len()) };
    let n = td_decode(bytes.len() as u32);
    if n < 0 {
        return Err(n);
    }
    assert_eq!(n as u32, td_index_count());
    let np = td_point_count() as usize;
    let pts = unsafe { std::slice::from_raw_parts(td_points(), 2 * np) }.to_vec();
    let idx = if td_index_bytes() == 4 {
        unsafe { std::slice::from_raw_parts(td_indices() as *const u32, n as usize) }.to_vec()
    } else {
        unsafe { std::slice::from_raw_parts(td_indices() as *const u16, n as usize) }.iter().map(|&x| x as u32).collect()
    };
    Ok((pts, idx))
}

fn bp32(values: &[u32]) -> Vec<u8> {
    let width = values.iter().copied().max().map_or(0, |v| 32 - v.leading_zeros()) as usize;
    let mut out = vec![width as u8];
    let mut bits = 0usize;
    let mut acc = 0u64;
    for &value in values {
        acc |= (value as u64) << bits;
        bits += width;
        while bits >= 8 {
            out.push(acc as u8);
            acc >>= 8;
            bits -= 8;
        }
    }
    if bits != 0 {
        out.push(acc as u8);
    }
    out
}

fn uleb(mut value: u64, out: &mut Vec<u8>) {
    while value >= 128 {
        out.push((value as u8 & 127) | 128);
        value >>= 7;
    }
    out.push(value as u8);
}

fn container(sections: Vec<(&str, u32, Vec<u8>, usize)>) -> Vec<u8> {
    let table_end = 32 + 48 * sections.len();
    let mut offsets = Vec::new();
    let mut end = table_end;
    for (_, _, bytes, size) in &sections {
        end = (end + 63) / 64 * 64;
        offsets.push(end);
        end += bytes.len().max(*size);
    }
    let mut out = vec![0u8; end];
    out[..8].copy_from_slice(b"OSMCHUNK");
    out[8..12].copy_from_slice(&3u32.to_le_bytes());
    out[12..16].copy_from_slice(&(sections.len() as u32).to_le_bytes());
    out[16..24].copy_from_slice(&(end as u64).to_le_bytes());
    for (i, ((name, dtype, bytes, size), offset)) in sections.iter().zip(offsets).enumerate() {
        let entry = 32 + 48 * i;
        out[entry..entry + name.len()].copy_from_slice(name.as_bytes());
        out[entry + 24..entry + 28].copy_from_slice(&dtype.to_le_bytes());
        out[entry + 32..entry + 40].copy_from_slice(&(offset as u64).to_le_bytes());
        out[entry + 40..entry + 48].copy_from_slice(&((bytes.len() / (*size).max(1)) as u64).to_le_bytes());
        out[offset..offset + bytes.len()].copy_from_slice(bytes);
    }
    out
}

fn chunk(layout: i32, lengths: &[u32], multi_parts: &[u8], deltas: &[u32]) -> Vec<u8> {
    chunk_named(layout, lengths, multi_parts, deltas, false)
}

/// A chunk of one group and one feature; `bp32_points`: its points as the first
/// format-3 maps had them (sections `pt_anchors` and `pt_deltas`, BP32).
fn chunk_named(layout: i32, lengths: &[u32], multi_parts: &[u8], deltas: &[u32], bp32_points: bool) -> Vec<u8> {
    let stored: i32 = lengths.iter().map(|&n| n as i32).sum();
    let point_count = match layout {
        0 => stored,
        1 => stored + lengths.len() as i32,
        2 => stored + 2 * lengths.len() as i32,
        _ => panic!("invalid test layout"),
    };
    let mut chunk = Vec::new();
    for value in [3f64, 0., 0., 0., 0., 1., 1., 0.1] {
        chunk.extend_from_slice(&value.to_bits().to_le_bytes());
    }
    let mut groups = Vec::new();
    for value in [1i32, 0, layout, 0, point_count, 0, 0, 0, 1] {
        groups.extend_from_slice(&value.to_le_bytes());
    }
    let mut ids = Vec::new();
    uleb(84, &mut ids);
    container(vec![
        ("chunk", 7, chunk, 8),
        ("groups", 5, groups, 4),
        ("part_lens", 1, bp32(lengths), 1),
        ("multi_parts", 1, multi_parts.to_vec(), 1),
        if bp32_points { ("pt_anchors", 1, bp32(&[0, 0]), 1) } else { ("pt_anchors_rice", 1, rice_encode(&[0, 0]), 1) },
        if bp32_points { ("pt_deltas", 1, bp32(deltas), 1) } else { ("pt_deltas_rice", 1, rice_encode(deltas), 1) },
        ("tri_topology", 1, vec![], 1),
        ("tri_bits", 1, vec![], 1),
        ("feat_info_rle", 1, vec![0x20], 1),
        ("feat_id_delta", 1, ids, 1),
    ])
}

#[test]
fn decodes_raw_points() {
    let bytes = chunk(0, &[3], &[], &[20, 0, 0, 20]);
    let c = ChunkV3::parse(&bytes).unwrap();
    let mut points = [0f32; 6];
    let mut feat = [0u32; 1];
    let mut lens = [0u32; 1];
    let mut extra = [0u32; 1];
    let mut values = [0u32; 6];
    assert_eq!(c.decode_points(&mut points, &mut feat, &mut lens, &mut extra, &mut values, &mut [0u8; 64], &mut [0u32; 2]), Ok(3));
    assert_eq!(points, [0., 0., 1., 0., 1., 1.]);
    assert_eq!(feat, [0]);
}

#[test]
fn decodes_open_and_closed_layouts() {
    let cases: &[(i32, &[u32], &[u32], &[f32])] = &[
        (1, &[2], &[20, 0], &[0., 0., 1., 0., f32::from_bits(0x7149_f2ca), f32::from_bits(0x7149_f2ca)]),
        (2, &[3], &[20, 0, 0, 20], &[0., 0., 1., 0., 1., 1., 0., 0., f32::from_bits(0x7149_f2ca), f32::from_bits(0x7149_f2ca)]),
    ];
    for &(layout, lengths, deltas, expected) in cases {
        let bytes = chunk(layout, lengths, &[], deltas);
        let c = ChunkV3::parse(&bytes).unwrap();
        let mut points = vec![0f32; expected.len()];
        let mut feat = [0u32; 1];
        let mut lens = [0u32; 1];
        let mut extra = [0u32; 1];
        let mut values = [0u32; 10];
        assert_eq!(c.decode_points(&mut points, &mut feat, &mut lens, &mut extra, &mut values, &mut [0u8; 64], &mut [0u32; 2]), Ok(expected.len() / 2));
        assert_eq!(points, expected);
    }
}

#[test]
fn decodes_sparse_multipart_feature() {
    let bytes = chunk(
        0,
        &[3, 3],
        &[0, 1],
        &[20, 0, 0, 20, 20, 0, 0, 20, 20, 0],
    );
    let c = ChunkV3::parse(&bytes).unwrap();
    let mut points = [0f32; 12];
    let mut feat = [0u32; 1];
    let mut lens = [0u32; 2];
    let mut extra = [0u32; 1];
    let mut values = [0u32; 12];
    assert_eq!(c.decode_points(&mut points, &mut feat, &mut lens, &mut extra, &mut values, &mut [0u8; 64], &mut [0u32; 2]), Ok(6));
    assert_eq!(extra, [1]);
    assert_eq!(lens, [3, 3]);
}

#[test]
fn decodes_v3_through_abi_v2() {
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let bytes = chunk(0, &[3], &[], &[20, 0, 0, 20]);
    assert_eq!(td_version(), 2);
    let _ = (td_index_bytes, td_index_count);
    assert_eq!(td_reserve(bytes.len() as u32, 3, 0, 1), 1);
    unsafe {
        std::ptr::copy_nonoverlapping(bytes.as_ptr(), td_input(), bytes.len());
    }
    assert_eq!(td_decode(bytes.len() as u32), 0);
    assert_eq!(td_point_count(), 3);
    let points = unsafe { std::slice::from_raw_parts(td_points(), 6) };
    assert_eq!(points, &[0., 0., 1., 0., 1., 1.]);
    assert!(!td_indices().is_null());
}

fn bits(v: &[f32]) -> Vec<u32> {
    v.iter().map(|x| x.to_bits()).collect()
}

#[test]
fn against_ocaml() {
    let (Some(refs), Some(maps)) = (std::env::var_os("TRICODEC_REFERENCE_DIR"), std::env::var_os("TRICODEC_V3_DIR")) else {
        println!("SKIP v3 differential: $TRICODEC_REFERENCE_DIR and $TRICODEC_V3_DIR needed");
        return;
    };
    let (refs, maps) = (PathBuf::from(refs), PathBuf::from(maps));
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let mut names = 0;
    for name in ["monaco", "liechtenstein", "luxembourg", "paris"] {
        let Ok(dump) = std::fs::read(refs.join(format!("{name}.ref3.bin"))) else { continue };
        let data = std::fs::read(maps.join(format!("{name}.chunks"))).expect("data file");
        let u32_at = |i: usize| u32::from_le_bytes(dump[4 * i..4 * i + 4].try_into().unwrap());
        let (mut i, mut chunks, mut points, mut indices) = (0usize, 0usize, 0usize, 0usize);
        while 4 * i < dump.len() {
            let (k, off, len, np, ni) = (u32_at(i), u32_at(i + 1) as usize, u32_at(i + 2) as usize, u32_at(i + 3) as usize, u32_at(i + 4) as usize);
            let ref_points: Vec<u32> = (0..2 * np).map(|j| u32_at(i + 5 + j)).collect();
            let ref_indices: Vec<u32> = (0..ni).map(|j| u32_at(i + 5 + 2 * np + j)).collect();
            i += 5 + 2 * np + ni;
            let bytes = &data[off..off + len];
            let (p, x) = decode_v3(bytes).unwrap_or_else(|e| panic!("{name}: chunk {k}: {e:?}"));
            assert!(bits(&p) == ref_points, "{name}: chunk {k}: points differ from the OCaml codec's");
            assert!(x == ref_indices, "{name}: chunk {k}: indices differ from the OCaml codec's");
            let c = ChunkV3::parse(bytes).unwrap();
            c.check_metadata().unwrap();
            let (p2, x2) = ffi_decode(bytes, c.points(), c.feature_count(), c.index_count()).unwrap();
            assert!(bits(&p2) == ref_points && x2 == ref_indices, "{name}: chunk {k}: the export table differs");
            chunks += 1;
            points += np;
            indices += ni;
        }
        println!("{name}: {chunks} chunks, {points} points, {indices} indices: bit for bit the OCaml codec's, library and export table");
        names += 1;
    }
    if names == 0 {
        println!("SKIP v3 differential: no <name>.ref3.bin");
    }
}

#[test]
fn mutated_chunks() {
    let real: Vec<Vec<u8>> = std::env::var_os("TRICODEC_V3_DIR")
        .and_then(|d| geometry_chunks(&PathBuf::from(d), "liechtenstein"))
        .map(|(_, c)| c.into_iter().map(|(_, b)| b).take(16).collect())
        .unwrap_or_default();
    let is_real = !real.is_empty();
    let chunks = if is_real {
        real
    } else {
        vec![
            chunk(0, &[3, 4, 5], &[0, 2], &[20, 0, 0, 20, 7, 9, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18]),
            chunk(1, &[2], &[], &[20, 0]),
            chunk(2, &[3], &[], &[20, 0, 0, 20]),
        ]
    };
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let mut rng = Rng::new(9);
    let (mut rejected, mut accepted) = (0usize, 0usize);
    for base in &chunks {
        let c = tricodec::container::Container::parse(base, b"OSMCHUNK", 3).unwrap();
        let section = |n: &[u8]| {
            let s = c.find(n).unwrap();
            let start = s.bytes.as_ptr() as usize - base.as_ptr() as usize;
            (start, start + s.bytes.len())
        };
        let ranges: Vec<(usize, usize)> =
            [&b"groups"[..], b"part_lens", b"multi_parts", b"pt_anchors_rice", b"pt_deltas_rice", b"tri_topology", b"tri_bits", b"chunk", b"feat_info_rle", b"feat_id_delta"]
                .iter()
                .map(|n| section(n))
                .collect();
        let (np, nf, ni) = {
            let p = ChunkV3::parse(base).unwrap();
            (p.points(), p.feature_count(), p.index_count())
        };
        for round in 0..600 {
            let mut b = base.clone();
            match round % 8 {
                0..=5 => {
                    let (s, e) = ranges[rng.below(ranges.len())];
                    if e > s {
                        for _ in 0..1 + rng.below(3) {
                            let i = s + rng.below(e - s);
                            b[i] = rng.next() as u8;
                        }
                    }
                }
                6 => b.truncate(rng.below(b.len())),
                _ => {
                    let i = rng.below(b.len());
                    b[i] ^= 1 << rng.below(8);
                }
            }
            let lib = decode_v3(&b);
            // The arenas of the original's sizes: a mutated chunk may need more (then an error).
            let ffi = ffi_decode(&b, np, nf, ni);
            match (&lib, &ffi) {
                (Ok((p, x)), Ok((p2, x2))) => {
                    assert!(bits(p) == bits(p2) && x == x2);
                    let n = (p.len() / 2) as u32;
                    assert!(x.iter().all(|&v| v < n), "an index beyond the points");
                    accepted += 1;
                }
                (Ok((p, _)), Err(_)) => {
                    // Only for want of room in the arenas.
                    let c = ChunkV3::parse(&b).unwrap();
                    assert!(c.points() > np || c.feature_count() > nf || c.index_count() > ni || p.len() / 2 > np);
                    rejected += 1;
                }
                (Err(_), Ok(_)) => panic!("the export table accepts what the library rejects"),
                (Err(_), Err(_)) => rejected += 1,
            }
        }
    }
    println!("fuzz v3 on {} {} chunks: {rejected} rejected, {accepted} accepted (indices within the points)", chunks.len(), if is_real { "real" } else { "synthetic" });
}

/// A chunk of the first format-3 maps (BP32 points) is refused, by the library and the
/// export table; real ones too when `$TRICODEC_OLD_V3_DIR` holds such a map
/// (`liechtenstein`, `monaco` or `luxembourg`).
#[test]
fn bp32_points_refused() {
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let mut chunks = vec![chunk_named(0, &[3], &[], &[20, 0, 0, 20], true)];
    let mut real = 0;
    if let Some(d) = std::env::var_os("TRICODEC_OLD_V3_DIR") {
        for name in ["monaco", "liechtenstein", "luxembourg"] {
            if let Some((_, c)) = geometry_chunks(&PathBuf::from(&d), name) {
                real += c.len();
                chunks.extend(c.into_iter().map(|(_, b)| b));
            }
        }
    }
    for b in &chunks {
        assert_eq!(ChunkV3::parse(b).err(), Some(tricodec::Error::Container));
        assert_eq!(ffi_decode(b, 1 << 16, 1 << 14, 1 << 18).err(), Some(tricodec::Error::Container.code()));
    }
    println!("chunks with BP32 points refused: 1 synthetic, {real} real");
}
