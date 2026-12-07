use tricodec::chunk_v3::ChunkV3;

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
        ("pt_anchors", 1, bp32(&[0, 0]), 1),
        ("pt_deltas", 1, bp32(deltas), 1),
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
    assert_eq!(c.decode_points(&mut points, &mut feat, &mut lens, &mut extra, &mut values), Ok(3));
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
        assert_eq!(c.decode_points(&mut points, &mut feat, &mut lens, &mut extra, &mut values), Ok(expected.len() / 2));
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
    assert_eq!(c.decode_points(&mut points, &mut feat, &mut lens, &mut extra, &mut values), Ok(6));
    assert_eq!(extra, [1]);
    assert_eq!(lens, [3, 3]);
}

#[test]
fn decodes_v3_through_abi_v2() {
    use tricodec::ffi::{td_decode, td_indices, td_input, td_point_count, td_points, td_reserve, td_version};

    let bytes = chunk(0, &[3], &[], &[20, 0, 0, 20]);
    assert_eq!(td_version(), 2);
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
