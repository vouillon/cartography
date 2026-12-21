//! Map chunk format v3: synthetic chunks of the three layouts and multi-part
//! features; the differential test against the OCaml codec (every chunk of the
//! reference dumps `<name>.ref3.bin` of `test/render/dump_decoded.exe` in
//! `$TRICODEC_REFERENCE_DIR`, the maps in `$TRICODEC_V3_DIR`): points bit for bit and
//! indices, from the whole chunk and from its geometry prefix alone, through the library
//! and through the export table; malformed chunks (real ones mutated when
//! `$TRICODEC_V3_DIR` has `liechtenstein`, else synthetic, and hostile counts, lengths
//! and varints): an error or a valid decode, never a panic, through both, and no
//! reservation for counts the bytes cannot hold; chunks of the earlier layouts
//! (`$TRICODEC_OLD_V3_DIR`) refused.

mod common;

use common::{Rng, bp32_encode, decode_v3, geometry_chunks, map_records, rice_encode};
use std::path::PathBuf;
use std::sync::Mutex;
use tricodec::Error;
use tricodec::chunk_v3::{ChunkV3, groups_len};
use tricodec::ffi::{
    td_decode, td_index_bytes, td_index_count, td_indices, td_input, td_point_count, td_points,
    td_reserve,
};

/// The export table has one set of arenas per process: one test at a time.
static FFI: Mutex<()> = Mutex::new(());

/// `td_reserve` refused the counts (no error code of `td_decode` is positive).
const RESERVE_REFUSED: i32 = 1;

/// Decodes through the export table: points and indices.
fn ffi_decode(
    bytes: &[u8],
    points: usize,
    features: usize,
    indices: usize,
) -> Result<(Vec<f32>, Vec<u32>), i32> {
    if td_reserve(
        bytes.len() as u32,
        points as u32,
        indices as u32,
        features as u32,
    ) != 1
    {
        return Err(RESERVE_REFUSED);
    }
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
        unsafe { std::slice::from_raw_parts(td_indices() as *const u16, n as usize) }
            .iter()
            .map(|&x| x as u32)
            .collect()
    };
    Ok((pts, idx))
}

/// The head's counts: points, features, indices.
fn counts(bytes: &[u8]) -> Result<(usize, usize, usize), Error> {
    let mut g = vec![0u32; groups_len(bytes.len())];
    let c = ChunkV3::parse(bytes, &mut g)?;
    Ok((c.points(), c.feature_count(), c.index_count()))
}

/// BP32 of at most 32 values: one block.
fn bp32(values: &[u32]) -> Vec<u8> {
    assert!(values.len() <= 32);
    let width = values
        .iter()
        .copied()
        .max()
        .map_or(0, |v| 32 - v.leading_zeros()) as usize;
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

/// A group as written: class, `bucket | layout << 4`, point, index and feature counts.
type G = (u64, u8, u64, u64, u64);

/// A chunk of the compact layout, field by field (unchecked): version, the header
/// (tier 3, origin 0, box (0, 0)-(1, 1), quantum 0.1), the group count and groups,
/// the six section lengths (`lengths`, else those of `sections`), the sections, then
/// `tail` as it is.
fn write(
    version: u32,
    ng: Option<u64>,
    groups: &[G],
    lengths: Option<[u64; 6]>,
    sections: &[Vec<u8>; 6],
    tail: &[u8],
) -> Vec<u8> {
    let mut out = b"OSMCHUNK".to_vec();
    out.extend_from_slice(&version.to_le_bytes());
    for value in [3f64, 0., 0., 0., 0., 1., 1., 0.1] {
        out.extend_from_slice(&value.to_bits().to_le_bytes());
    }
    uleb(ng.unwrap_or(groups.len() as u64), &mut out);
    for &(cls, lb, np, ni, nf) in groups {
        uleb(cls, &mut out);
        out.push(lb);
        uleb(np, &mut out);
        uleb(ni, &mut out);
        uleb(nf, &mut out);
    }
    for l in lengths.unwrap_or(sections.each_ref().map(|s| s.len() as u64)) {
        uleb(l, &mut out);
    }
    for s in sections {
        out.extend_from_slice(s);
    }
    out.extend_from_slice(tail);
    out
}

/// The tail of `n` features: one run of `feat_info_rle` per 32, ids 84.
fn tail(n: usize) -> Vec<u8> {
    let mut info = Vec::new();
    let mut left = n;
    while left > 0 {
        let m = left.min(32);
        info.push((m - 1) as u8);
        left -= m;
    }
    let mut out = Vec::new();
    uleb(info.len() as u64, &mut out);
    out.extend_from_slice(&info);
    for _ in 0..n {
        uleb(84, &mut out);
    }
    out
}

/// A chunk of one group (class 1) and one feature, its anchor (0, 0).
fn chunk(layout: u8, lengths: &[u32], multi_parts: &[u8], deltas: &[u32]) -> Vec<u8> {
    let stored: u64 = lengths.iter().map(|&n| n as u64).sum();
    let point_count = stored + layout as u64 * lengths.len() as u64;
    let sections = [
        bp32(lengths),
        multi_parts.to_vec(),
        rice_encode(&[0, 0]),
        rice_encode(deltas),
        vec![],
        vec![],
    ];
    write(
        4,
        None,
        &[(1, layout << 4, point_count, 0, 1)],
        None,
        &sections,
        &tail(1),
    )
}

/// A chunk of an earlier layout, in the shared container (version 3: format 3 with
/// Rice32 points, or `bp32_points` as the first format-3 maps had them; version 2).
fn container_chunk(version: u32, bp32_points: bool) -> Vec<u8> {
    let sections: Vec<(&str, u32, Vec<u8>, usize)> = vec![
        (
            "chunk",
            7,
            [3f64, 0., 0., 0., 0., 1., 1., 0.1]
                .iter()
                .flat_map(|v| v.to_bits().to_le_bytes())
                .collect(),
            8,
        ),
        (
            "groups",
            5,
            [1i32, 0, 0, 0, 3, 0, 0, 0, 1]
                .iter()
                .flat_map(|v| v.to_le_bytes())
                .collect(),
            4,
        ),
        ("part_lens", 1, bp32(&[3]), 1),
        ("multi_parts", 1, vec![], 1),
        if bp32_points {
            ("pt_anchors", 1, bp32(&[0, 0]), 1)
        } else {
            ("pt_anchors_rice", 1, rice_encode(&[0, 0]), 1)
        },
        if bp32_points {
            ("pt_deltas", 1, bp32(&[20, 0, 0, 20]), 1)
        } else {
            ("pt_deltas_rice", 1, rice_encode(&[20, 0, 0, 20]), 1)
        },
        ("tri_topology", 1, vec![], 1),
        ("tri_bits", 1, vec![], 1),
        ("feat_info_rle", 1, vec![0], 1),
        ("feat_id_delta", 1, vec![84], 1),
    ];
    let table_end = 32 + 48 * sections.len();
    let mut offsets = Vec::new();
    let mut end = table_end;
    for (_, _, bytes, _) in &sections {
        end = end.div_ceil(64) * 64;
        offsets.push(end);
        end += bytes.len();
    }
    let mut out = vec![0u8; end];
    out[..8].copy_from_slice(b"OSMCHUNK");
    out[8..12].copy_from_slice(&version.to_le_bytes());
    out[12..16].copy_from_slice(&(sections.len() as u32).to_le_bytes());
    out[16..24].copy_from_slice(&(end as u64).to_le_bytes());
    for (i, ((name, dtype, bytes, size), offset)) in sections.iter().zip(offsets).enumerate() {
        let entry = 32 + 48 * i;
        out[entry..entry + name.len()].copy_from_slice(name.as_bytes());
        out[entry + 24..entry + 28].copy_from_slice(&dtype.to_le_bytes());
        out[entry + 32..entry + 40].copy_from_slice(&(offset as u64).to_le_bytes());
        out[entry + 40..entry + 48].copy_from_slice(&((bytes.len() / size) as u64).to_le_bytes());
        out[offset..offset + bytes.len()].copy_from_slice(bytes);
    }
    out
}

#[test]
fn decodes_raw_points() {
    let bytes = chunk(0, &[3], &[], &[20, 0, 0, 20]);
    let mut g = [0u32; 9];
    let c = ChunkV3::parse(&bytes, &mut g).unwrap();
    assert_eq!(c.prefix_len(), bytes.len() - tail(1).len());
    c.check_metadata().unwrap();
    let mut points = [0f32; 6];
    let mut feat = [0u32; 1];
    let mut lens = [0u32; 1];
    let mut extra = [0u32; 1];
    let mut values = [0u32; 6];
    assert_eq!(
        c.decode_points(
            &mut points,
            &mut feat,
            &mut lens,
            &mut extra,
            &mut values,
            &mut [0u8; 64],
            &mut [0u32; 2]
        ),
        Ok(3)
    );
    assert_eq!(points, [0., 0., 1., 0., 1., 1.]);
    assert_eq!(feat, [0]);
}

#[test]
fn decodes_open_and_closed_layouts() {
    let cases: &[(u8, &[u32], &[u32], &[f32])] = &[
        (
            1,
            &[2],
            &[20, 0],
            &[
                0.,
                0.,
                1.,
                0.,
                f32::from_bits(0x7149_f2ca),
                f32::from_bits(0x7149_f2ca),
            ],
        ),
        (
            2,
            &[3],
            &[20, 0, 0, 20],
            &[
                0.,
                0.,
                1.,
                0.,
                1.,
                1.,
                0.,
                0.,
                f32::from_bits(0x7149_f2ca),
                f32::from_bits(0x7149_f2ca),
            ],
        ),
    ];
    for &(layout, lengths, deltas, expected) in cases {
        let bytes = chunk(layout, lengths, &[], deltas);
        let mut g = [0u32; 9];
        let c = ChunkV3::parse(&bytes, &mut g).unwrap();
        let mut points = vec![0f32; expected.len()];
        let mut feat = [0u32; 1];
        let mut lens = [0u32; 1];
        let mut extra = [0u32; 1];
        let mut values = [0u32; 10];
        assert_eq!(
            c.decode_points(
                &mut points,
                &mut feat,
                &mut lens,
                &mut extra,
                &mut values,
                &mut [0u8; 64],
                &mut [0u32; 2]
            ),
            Ok(expected.len() / 2)
        );
        assert_eq!(points, expected);
    }
}

#[test]
fn decodes_sparse_multipart_feature() {
    let bytes = chunk(0, &[3, 3], &[0, 1], &[20, 0, 0, 20, 20, 0, 0, 20, 20, 0]);
    let mut g = [0u32; 9];
    let c = ChunkV3::parse(&bytes, &mut g).unwrap();
    let mut points = [0f32; 12];
    let mut feat = [0u32; 1];
    let mut lens = [0u32; 2];
    let mut extra = [0u32; 1];
    let mut values = [0u32; 12];
    assert_eq!(
        c.decode_points(
            &mut points,
            &mut feat,
            &mut lens,
            &mut extra,
            &mut values,
            &mut [0u8; 64],
            &mut [0u32; 2]
        ),
        Ok(6)
    );
    assert_eq!(extra, [1]);
    assert_eq!(lens, [3, 3]);
}

#[test]
fn decodes_v3_through_abi_v5() {
    use tricodec::ffi::*;
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let bytes = chunk(0, &[3], &[], &[20, 0, 0, 20]);
    assert_eq!(td_version(), ABI_VERSION);
    let _ = (td_index_bytes, td_index_count);
    td_clear_masks();
    assert_eq!(td_reserve(bytes.len() as u32, 3, 0, 1), 1);
    unsafe {
        std::ptr::copy_nonoverlapping(bytes.as_ptr(), td_input(), bytes.len());
    }
    assert_eq!(td_decode(bytes.len() as u32), 0);
    assert_eq!(td_point_count(), 3);
    assert_eq!(td_group_count(), 1);
    let points = unsafe { std::slice::from_raw_parts(td_points(), 6) };
    assert_eq!(points, &[0., 0., 1., 0., 1., 1.]);
    let boxes = unsafe { std::slice::from_raw_parts(td_group_boxes(), 4) };
    assert_eq!(boxes, &[0., 0., 1., 1.]);
    assert!(!td_indices().is_null());

    // Closed 3-4-5 right triangle (cls=1, bucket=0, quantum=0.1): (0,0)->(3,0)->(3,4)->(0,0), break.
    // Deltas in 0.1m units: (+30, 0), (0, +40) -> zigzag(30)=60, zigzag(40)=80.
    let closed_full = chunk(2, &[3], &[], &[60, 0, 0, 80]);
    let mut g = vec![0u32; groups_len(closed_full.len())];
    let plen = ChunkV3::parse(&closed_full, &mut g).unwrap().prefix_len();
    let closed = &closed_full[..plen];
    td_clear_masks();
    td_set_dashed(1, 0);
    td_set_offset(1, 0);
    assert_eq!(td_reserve(closed.len() as u32, 5, 0, 1), 1);
    unsafe {
        std::ptr::copy_nonoverlapping(closed.as_ptr(), td_input(), closed.len());
    }
    // Wrong expected count -> Mismatch (-8)
    assert_eq!(
        td_decode_v3(closed.len() as u32, 4, 1),
        Error::Mismatch.code()
    );
    assert_eq!(td_decode_v3(closed.len() as u32, 5, 1), 0);
    assert_eq!(td_point_count(), 5);
    assert_eq!(td_group_count(), 1);
    let boxes = unsafe { std::slice::from_raw_parts(td_group_boxes(), 4) };
    assert_eq!(boxes, &[0., 0., 3., 4.]);
    assert_eq!(td_dist_count(), 5);
    let dists = unsafe { std::slice::from_raw_parts(td_distances(), 10) };
    assert_eq!(dists, &[0., 12., 3., 12., 7., 12., 12., 12., 0., 0.]);
    let shifts = unsafe { std::slice::from_raw_parts(td_group_dist_shifts(), 1) };
    assert_eq!(shifts, &[0]);
    assert_eq!(td_offset_point_count(), 6);
    assert_eq!(td_offset_slice_count(), 1);
    let off_pts = unsafe { std::slice::from_raw_parts(td_offset_points(), 12) };
    assert_eq!(off_pts, &[3., 4., 0., 0., 3., 0., 3., 4., 0., 0., 3., 0.]);
    let slices = unsafe { std::slice::from_raw_parts(td_offset_slices(), 4) };
    assert_eq!(slices, &[1, 1, 4, 0]);
    let ranges = unsafe { std::slice::from_raw_parts(td_group_offset_ranges(), 2) };
    assert_eq!(ranges, &[0, 1]);
    td_clear_masks();
}

fn bits(v: &[f32]) -> Vec<u32> {
    v.iter().map(|x| x.to_bits()).collect()
}

#[test]
fn against_ocaml() {
    let (Some(refs), Some(maps)) = (
        std::env::var_os("TRICODEC_REFERENCE_DIR"),
        std::env::var_os("TRICODEC_V3_DIR"),
    ) else {
        println!("SKIP v3 differential: $TRICODEC_REFERENCE_DIR and $TRICODEC_V3_DIR needed");
        return;
    };
    let (refs, maps) = (PathBuf::from(refs), PathBuf::from(maps));
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let mut names = 0;
    for name in ["monaco", "liechtenstein", "luxembourg", "paris"] {
        let Ok(dump) = std::fs::read(refs.join(format!("{name}.ref3.bin"))) else {
            continue;
        };
        let data = std::fs::read(maps.join(format!("{name}.chunks"))).expect("data file");
        let (_, records) = map_records(&maps, name).expect("manifest");
        let prefix_of = |off: usize| {
            records
                .iter()
                .find(|r| r.0 == off)
                .expect("a record at the offset")
                .2
        };
        let u32_at = |i: usize| u32::from_le_bytes(dump[4 * i..4 * i + 4].try_into().unwrap());
        let (mut i, mut chunks, mut points, mut indices) = (0usize, 0usize, 0usize, 0usize);
        while 4 * i < dump.len() {
            let (k, off, len, np, ni) = (
                u32_at(i),
                u32_at(i + 1) as usize,
                u32_at(i + 2) as usize,
                u32_at(i + 3) as usize,
                u32_at(i + 4) as usize,
            );
            let ref_points: Vec<u32> = (0..2 * np).map(|j| u32_at(i + 5 + j)).collect();
            let ref_indices: Vec<u32> = (0..ni).map(|j| u32_at(i + 5 + 2 * np + j)).collect();
            i += 5 + 2 * np + ni;
            let bytes = &data[off..off + len];
            let (p, x) = decode_v3(bytes).unwrap_or_else(|e| panic!("{name}: chunk {k}: {e:?}"));
            assert!(
                bits(&p) == ref_points,
                "{name}: chunk {k}: points differ from the OCaml codec's"
            );
            assert!(
                x == ref_indices,
                "{name}: chunk {k}: indices differ from the OCaml codec's"
            );
            let mut g = vec![0u32; groups_len(bytes.len())];
            let c = ChunkV3::parse(bytes, &mut g).unwrap();
            c.check_metadata().unwrap();
            // The geometry prefix the manifest records: what the chunk's tables give;
            // alone, the same points and indices (the browser fetches it alone).
            let prefix = &bytes[..prefix_of(off)];
            assert_eq!(
                c.prefix_len(),
                prefix.len(),
                "{name}: chunk {k}: geometry prefix"
            );
            let (p1, x1) =
                decode_v3(prefix).unwrap_or_else(|e| panic!("{name}: chunk {k}: prefix: {e:?}"));
            assert!(
                bits(&p1) == ref_points && x1 == ref_indices,
                "{name}: chunk {k}: the prefix alone differs"
            );
            let (p2, x2) =
                ffi_decode(bytes, c.points(), c.feature_count(), c.index_count()).unwrap();
            assert!(
                bits(&p2) == ref_points && x2 == ref_indices,
                "{name}: chunk {k}: the export table differs"
            );
            let (p3, x3) =
                ffi_decode(prefix, c.points(), c.feature_count(), c.index_count()).unwrap();
            assert!(
                bits(&p3) == ref_points && x3 == ref_indices,
                "{name}: chunk {k}: the export table differs on the prefix"
            );
            chunks += 1;
            points += np;
            indices += ni;
        }
        println!(
            "{name}: {chunks} chunks, {points} points, {indices} indices: bit for bit the OCaml codec's, library and export table, whole chunks and geometry prefixes"
        );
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
            chunk(
                0,
                &[3, 4, 5],
                &[0, 2],
                &[
                    20, 0, 0, 20, 7, 9, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17,
                    18,
                ],
            ),
            chunk(1, &[2], &[], &[20, 0]),
            chunk(2, &[3], &[], &[20, 0, 0, 20]),
        ]
    };
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let mut rng = Rng::new(9);
    let (mut rejected, mut accepted) = (0usize, 0usize);
    for base in &chunks {
        // Byte ranges: the header, the groups and section lengths, each section, the tail.
        let mut g = vec![0u32; groups_len(base.len())];
        let c = ChunkV3::parse(base, &mut g).unwrap();
        let range = |s: &[u8]| {
            let start = s.as_ptr() as usize - base.as_ptr() as usize;
            (start, start + s.len())
        };
        let streams = c.streams();
        let mut ranges: Vec<(usize, usize)> =
            vec![(0, 76), (76, range(streams[0]).0), range(c.tail())];
        ranges.extend(streams.iter().map(|s| range(s)));
        let (np, nf, ni) = (c.points(), c.feature_count(), c.index_count());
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
                (Ok((p, _)), Err(e)) => {
                    // Only for want of room in the arenas.
                    assert_ne!(
                        *e, RESERVE_REFUSED,
                        "a reservation of the original's counts refused for a chunk the library accepts"
                    );
                    let (cp, cf, ci) = counts(&b).unwrap();
                    assert!(cp > np || cf > nf || ci > ni || p.len() / 2 > np);
                    rejected += 1;
                }
                (Err(_), Ok(_)) => panic!("the export table accepts what the library rejects"),
                (Err(_), Err(_)) => rejected += 1,
            }
        }
    }
    println!(
        "fuzz v3 on {} {} chunks: {rejected} rejected, {accepted} accepted (indices within the points)",
        chunks.len(),
        if is_real { "real" } else { "synthetic" }
    );
}

/// Chunks of the earlier layouts (the shared container: version 3, with BP32 or Rice32
/// points; and a version 6) are refused by the library ([`Error::Container`]) and the
/// export table (version 3 goes to the v2 decoder, which refuses it); real ones too
/// when `$TRICODEC_OLD_V3_DIR` holds maps of format 3 built before the compact layout
/// (`monaco`, `liechtenstein`, `luxembourg`; each of its subdirectories as well).
#[test]
fn older_layouts_refused() {
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let mut chunks = vec![container_chunk(3, true), container_chunk(3, false)];
    let mut version6 = chunk(0, &[3], &[], &[20, 0, 0, 20]);
    version6[8] = 6;
    chunks.push(version6);
    let mut real = 0;
    if let Some(d) = std::env::var_os("TRICODEC_OLD_V3_DIR") {
        let d = PathBuf::from(d);
        let mut dirs = vec![d.clone()];
        if let Ok(entries) = std::fs::read_dir(&d) {
            dirs.extend(
                entries
                    .filter_map(|e| e.ok())
                    .map(|e| e.path())
                    .filter(|p| p.is_dir()),
            );
        }
        for dir in dirs {
            for name in ["monaco", "liechtenstein", "luxembourg"] {
                if let Some((3, c)) = geometry_chunks(&dir, name) {
                    real += c.len();
                    chunks.extend(c.into_iter().map(|(_, b)| b));
                }
            }
        }
    }
    for b in &chunks {
        let mut g = vec![0u32; groups_len(b.len())];
        assert_eq!(ChunkV3::parse(b, &mut g).err(), Some(Error::Container));
        assert_eq!(ffi_decode(b, 1, 1, 0).err(), Some(Error::Container.code()));
    }
    println!("chunks of the earlier layouts refused: 3 synthetic, {real} real");
}

/// Malformed geometry prefixes: hostile counts, group counts, section lengths and
/// varints, truncation at every byte. Refused by the library and the export table, and
/// counts no chunk of that size can hold refused by `td_reserve` too.
#[test]
fn hostile_prefixes() {
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let base = chunk(0, &[3], &[], &[20, 0, 0, 20]);
    let sections = [
        bp32(&[3]),
        vec![],
        rice_encode(&[0, 0]),
        rice_encode(&[20, 0, 0, 20]),
        vec![],
        vec![],
    ];
    let lens = sections.each_ref().map(|s| s.len() as u64);
    let one: G = (1, 0, 3, 0, 1);
    let t = tail(1);
    assert_eq!(write(4, None, &[one], None, &sections, &t), base);
    let big = (1u64 << 31) - 16;
    let mut long_tail = t.clone();
    long_tail.resize(30_000, 0);
    let cases: Vec<(&str, Vec<u8>)> = vec![
        (
            "features 10^6",
            write(4, None, &[(1, 0, 3, 0, 1_000_000)], None, &sections, &t),
        ),
        (
            "features 2^31 - 16",
            write(4, None, &[(1, 0, 3, 0, big)], None, &sections, &t),
        ),
        (
            "points 2^31 - 16",
            write(4, None, &[(1, 0, big, 0, 1)], None, &sections, &t),
        ),
        (
            "points and features 2^31 - 16",
            write(4, None, &[(1, 0, big, 0, big)], None, &sections, &t),
        ),
        (
            "indices 2^31 - 2",
            write(4, None, &[(1, 0, 3, (1 << 31) - 2, 1)], None, &sections, &t),
        ),
        (
            "indices 3 * 10^5",
            write(4, None, &[(1, 0, 3, 300_000, 1)], None, &sections, &t),
        ),
        (
            "a count of 2^31",
            write(4, None, &[(1, 0, 3, 0, 1 << 31)], None, &sections, &t),
        ),
        (
            "a count of 2^62",
            write(4, None, &[(1, 0, 3, 0, 1 << 62)], None, &sections, &t),
        ),
        (
            "class 256",
            write(4, None, &[(256, 0, 3, 0, 1)], None, &sections, &t),
        ),
        (
            "layout 3",
            write(4, None, &[(1, 0x30, 3, 0, 1)], None, &sections, &t),
        ),
        (
            "groups not sorted",
            write(4, None, &[one, (1, 0, 0, 0, 0)], None, &sections, &t),
        ),
        (
            "2^31 - 1 groups",
            write(4, Some((1 << 31) - 1), &[one], None, &sections, &t),
        ),
        (
            "4097 groups (with the bytes for them)",
            write(4, Some(4097), &[one], None, &sections, &long_tail),
        ),
        (
            "1000 groups in 60 bytes",
            write(4, Some(1000), &[one], None, &sections, &t),
        ),
        (
            "2 groups, 1 written",
            write(4, Some(2), &[one], None, &sections, &t),
        ),
        (
            "part_lens beyond the chunk",
            write(
                4,
                None,
                &[one],
                Some([1000, 0, lens[2], lens[3], 0, 0]),
                &sections,
                &t,
            ),
        ),
        (
            "tri_bits of 2^31 - 1 bytes",
            write(
                4,
                None,
                &[one],
                Some([lens[0], 0, lens[2], lens[3], 0, (1 << 31) - 1]),
                &sections,
                &t,
            ),
        ),
        (
            "pt_anchors_rice empty (the counts' bound)",
            write(
                4,
                None,
                &[one],
                Some([lens[0], 0, 0, lens[3], 0, 0]),
                &[
                    sections[0].clone(),
                    vec![],
                    vec![],
                    sections[3].clone(),
                    vec![],
                    vec![],
                ],
                &t,
            ),
        ),
        ("version 3", write(3, None, &[one], None, &sections, &t)),
        ("version 2", write(2, None, &[one], None, &sections, &t)),
    ];
    let mut overlong = base[..76 + 6].to_vec();
    overlong.extend_from_slice(&[
        0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x00,
    ]);
    let mut cases = cases;
    cases.push(("a section length of 11 bytes", overlong));
    let mut beyond64 = base[..76 + 3].to_vec();
    beyond64.extend_from_slice(&[0x83, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x7f]);
    cases.push(("a count of 10 bytes beyond 64 bits", beyond64));
    let mut magic = base.clone();
    magic[0] = b'X';
    cases.push(("bad magic", magic));
    let prefix = base.len() - t.len();
    for k in 0..prefix {
        cases.push(("truncated", base[..k].to_vec()));
    }
    for (name, b) in &cases {
        assert!(decode_v3(b).is_err(), "{name}: accepted by the library");
        assert!(
            ffi_decode(b, 3, 1, 0).is_err(),
            "{name}: accepted by the export table"
        );
    }
    // The heads' counts: the reservation is refused when the bytes cannot hold them
    // (the largest chunk reserved by the tests is far below 2^31 / 8 bytes).
    for (np, nf, ni) in [
        (big as usize, 1, 0),
        (3, big as usize, 0),
        (3, 1, (1 << 31) - 2),
    ] {
        let len = base.len();
        assert_eq!(
            ffi_decode(&base, np, nf, ni).err(),
            Some(RESERVE_REFUSED),
            "{np} points, {nf} features, {ni} indices for {len} bytes"
        );
    }
    // A groups scratch too small.
    let mut g = [0u32; 8];
    assert_eq!(ChunkV3::parse(&base, &mut g).err(), Some(Error::Scratch));
    // The tail: absent (the prefix alone), truncated, overlong: check_metadata refuses it.
    for (name, b) in [
        ("absent", &base[..prefix]),
        ("truncated", &base[..base.len() - 1]),
    ] {
        let mut g = [0u32; 9];
        let c = ChunkV3::parse(b, &mut g).unwrap();
        assert!(c.check_metadata().is_err(), "a tail {name} accepted");
    }
    let mut extra = base.clone();
    extra.push(0);
    let mut g = [0u32; 9];
    assert!(
        ChunkV3::parse(&extra, &mut g)
            .unwrap()
            .check_metadata()
            .is_err(),
        "a tail with an extra byte accepted"
    );
    println!(
        "hostile prefixes: {} refused by the library and the export table",
        cases.len()
    );
}

/// The densest valid chunks (every anchor and delta 0: a bit each; parts of the
/// shortest lengths: Closed 3 stored for 5 points, Open 2 for 3, Raw 3) pass the
/// counts' bounds, in the library and in `td_reserve`; the prefix alone decodes as the
/// whole chunk.
#[test]
fn densest_chunks_accepted() {
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    for (layout, len) in [(2u8, 3u32), (1, 2), (0, 3)] {
        let n = 5000usize;
        let lengths = vec![len; n];
        let deltas = vec![0u32; 2 * n * (len as usize - 1)];
        let sections = [
            bp32_encode(&lengths),
            vec![],
            rice_encode(&vec![0; 2 * n]),
            rice_encode(&deltas),
            vec![],
            vec![],
        ];
        let points = n as u64 * (len as u64 + layout as u64);
        let b = write(
            4,
            None,
            &[(0, layout << 4, points, 0, n as u64)],
            None,
            &sections,
            &tail(n),
        );
        let (p, x) = decode_v3(&b).unwrap_or_else(|e| panic!("layout {layout}: {e:?}"));
        assert_eq!(p.len() as u64, 2 * points);
        let (np, nf, ni) = counts(&b).unwrap();
        let (p2, x2) = ffi_decode(&b, np, nf, ni).unwrap();
        assert!(bits(&p) == bits(&p2) && x == x2);
        let mut g = [0u32; 9];
        let prefix = ChunkV3::parse(&b, &mut g).unwrap().prefix_len();
        let (p3, x3) = ffi_decode(&b[..prefix], np, nf, ni).unwrap();
        assert!(bits(&p) == bits(&p3) && x == x3);
        println!(
            "densest layout {layout}: {np} points from {} bytes ({} of pt_deltas_rice)",
            b.len(),
            sections[3].len()
        );
    }
}

#[test]
fn smoothed_roads_keep_source_indices_and_rebuild_stroke_data() {
    use tricodec::chunk_v3::BREAK;
    use tricodec::ffi::*;
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    // Two groups: a one-way loop and an unrelated, dashed line.
    let sections = [
        bp32(&[6, 2]),
        vec![],
        rice_encode(&[0, 0, 0, 0]),
        rice_encode(&[200, 40, 0, 360, 399, 0, 0, 359, 200, 39, 20, 0]),
        vec![],
        vec![],
    ];
    let bytes = write(
        4,
        None,
        &[(1, 0x14, 7, 0, 1), (2, 0x10, 3, 0, 1)],
        None,
        &sections,
        &[],
    );
    let len = bytes.len() as u32;
    td_clear_masks();
    td_set_smooth(2, 1);
    td_set_dashed(2, 0);
    td_set_offset(1, 4);
    assert_eq!(td_reserve(len, 10, 0, 2), 1);
    unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), td_input(), bytes.len()) };
    assert_eq!(td_decode_v3(len, 10, 2), 0);
    assert_eq!(td_point_count(), 10); // Different tier.
    let original = unsafe { std::slice::from_raw_parts(td_points(), 20) }.to_vec();

    td_set_smooth(3, 1);
    assert_eq!(td_decode_v3(len, 10, 2), 0);
    let groups = unsafe { std::slice::from_raw_parts(td_groups(), 18) };
    let count = groups[4] as usize;
    assert!(count > 7);
    assert_eq!(groups[3], 10);
    assert_eq!(&groups[12..14], &[7, 3]);
    assert_eq!(td_point_count() as usize, 10 + count);
    let points = unsafe { std::slice::from_raw_parts(td_points(), 2 * (10 + count)) };
    assert_eq!(original, &points[..20]);
    let road = &points[20..];
    assert_eq!(&road[road.len() - 4..], &[0., 0., BREAK, BREAK]);
    assert_eq!(td_dist_count() as usize, count + 3);
    let shifts = unsafe { std::slice::from_raw_parts(td_group_dist_shifts(), 2) };
    assert_eq!(shifts, &[-10, count as i32 - 7]);
    let dist = unsafe { std::slice::from_raw_parts(td_distances(), 2 * (count + 3)) };
    let mut length = 0f64;
    for i in 1..count - 1 {
        let j = 2 * i;
        length +=
            (road[j] as f64 - road[j - 2] as f64).hypot(road[j + 1] as f64 - road[j - 1] as f64);
        assert_eq!(dist[j], length as f32);
        assert_eq!(dist[j + 1], dist[1]);
    }
    assert_eq!(dist[1], length as f32);
    assert_eq!(&dist[2 * count..], &[0., 1., 1., 1., 0., 0.]);
    assert_eq!(td_offset_point_count() as usize, count + 1);
    let offset = unsafe { std::slice::from_raw_parts(td_offset_points(), 2 * (count + 1)) };
    assert_eq!(&offset[2..2 * count], &road[..2 * count - 2]);
    assert_eq!(&offset[..2], &road[2 * count - 6..2 * count - 4]);
    assert_eq!(&offset[2 * count..], &road[2..4]);
    td_clear_masks();
    assert_eq!(td_decode_v3(len, 10, 2), 0);
    assert_eq!(td_point_count(), 10);
}

#[test]
fn planner_line_matches_the_smoothed_route_layer() {
    use tricodec::ffi::*;
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    let bytes = chunk(1, &[3], &[], &[200, 0, 300, 120]);
    let len = (bytes.len() - tail(1).len()) as u32;
    td_clear_masks();
    td_set_smooth(3, 1);
    td_set_dashed(1, 0);
    assert_eq!(td_reserve(len, 4, 0, 1), 1);
    assert_eq!(td_smooth_line(1), Error::Arg.code());
    assert_eq!(td_smooth_line(u32::MAX), Error::Arg.code());
    let route = [0f32, 0., 10., 0., 25., 6.];
    unsafe { std::ptr::copy_nonoverlapping(route.as_ptr(), td_input().cast(), route.len()) };
    let n = td_smooth_line(3);
    assert!(n > 3);
    assert_eq!(td_point_count(), n as u32);
    assert_eq!(td_dist_count(), n as u32);
    let len_xy = 2 * n as usize;
    let xy = unsafe { std::slice::from_raw_parts(td_points(), len_xy) }.to_vec();
    let dist = unsafe { std::slice::from_raw_parts(td_distances(), len_xy) }.to_vec();
    assert_eq!(xy[..2], route[..2]);
    assert_eq!(xy[len_xy - 2..], route[4..]);
    // The next synchronous chunk upload reuses the planner's arenas.
    unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), td_input(), len as usize) };
    assert_eq!(td_decode_v3(len, 4, 1), 0);
    assert_eq!(td_point_count(), n as u32 + 5);
    assert_eq!(td_dist_count(), n as u32 + 1);
    assert_eq!(xy, unsafe {
        std::slice::from_raw_parts(td_points().add(8), len_xy)
    });
    assert_eq!(dist, unsafe {
        std::slice::from_raw_parts(td_distances(), len_xy)
    });
    td_clear_masks();
}

#[test]
fn shared_routes_follow_the_draw_ranges_of_their_ways() {
    use tricodec::ffi::*;
    let _lock = FFI.lock().unwrap_or_else(|e| e.into_inner());
    // An unmarked way, a bend shared by both routes, a hiking-only way
    // and a cycling-only way of a different (unsmoothed) class.
    let sections = [
        bp32(&[2, 3, 2, 2]),
        vec![],
        rice_encode(&[0; 8]),
        rice_encode(&[20, 0, 200, 0, 300, 120, 20, 0, 0, 20]),
        vec![],
        vec![],
    ];
    let mut bytes = write(
        5,
        None,
        &[(1, 0x10, 10, 0, 3), (2, 0x10, 3, 0, 1)],
        None,
        &sections,
        &[],
    );
    let len_at = bytes.len() - sections.iter().map(Vec::len).sum::<usize>();
    bytes.insert(len_at, 1);
    bytes.push(0b01_10_11_00);
    let len = bytes.len() as u32;
    td_clear_masks();
    for smooth in [false, true] {
        if smooth {
            td_set_smooth(3, 1);
        }
        assert_eq!(td_reserve(len, 13, 0, 4), 1);
        unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), td_input(), bytes.len()) };
        assert_eq!(td_decode_v3(len, 13, 4), 0);
        let groups = unsafe { std::slice::from_raw_parts(td_groups(), 18) };
        let (first, n) = (groups[3], groups[4]);
        if smooth {
            assert!(n > 10);
            assert_eq!(first, 13);
        } else {
            assert_eq!((first, n), (0, 10));
        }
        assert_eq!(
            unsafe { std::slice::from_raw_parts(td_source_ranges(), 4) },
            &[0, 10, 10, 3]
        );
        assert_eq!(td_route_count(), 3);
        let ranges = unsafe { std::slice::from_raw_parts(td_route_ranges(), 12) };
        assert_eq!(
            ranges,
            &[3, 0, first + 3, n - 6, 2, 0, first + n - 3, 3, 1, 1, 10, 3]
        );
        // Even a solid base road needs distances for hiking dashes.
        assert_eq!(td_dist_count(), n);
        assert_eq!(unsafe { *td_group_dist_shifts() }, -(first as i32));
        assert_eq!(td_point_count(), if smooth { 13 + n } else { 13 });
    }
    // A reference cannot point beyond the feature table or at a polygon.
    bytes[len_at] = 2;
    unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), td_input(), bytes.len()) };
    assert_eq!(td_decode_v3(len, 13, 4), Error::Groups.code());
    assert_eq!(td_route_count(), 0);
    bytes[len_at] = 1;
    bytes[78] = 0;
    let mut groups = vec![0; groups_len(bytes.len())];
    assert_eq!(
        ChunkV3::parse(&bytes, &mut groups).err(),
        Some(Error::Groups)
    );
    td_clear_masks();
}
