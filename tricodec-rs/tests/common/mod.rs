//! Shared by the tests: a chunk writer (the container layout of
//! `container.mli`), a stream writer (the format of `tri_codec.mli`), a
//! recursive reference decoder of one tree (independent of the crate's
//! iterative walk), random chunks, a deterministic PRNG, and the reference
//! dumps of `test/render/dump_decoded.ml`.

#![allow(dead_code)]

use std::path::{Path, PathBuf};

/// xorshift64*: deterministic, no crate.
pub struct Rng(u64);

impl Rng {
    pub fn new(seed: u64) -> Rng {
        Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1)
    }
    pub fn next(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x >> 12;
        x ^= x << 25;
        x ^= x >> 27;
        self.0 = x;
        x.wrapping_mul(0x2545_F491_4F6C_DD1D)
    }
    /// Uniform in `0 .. n` (`n > 0`).
    pub fn below(&mut self, n: usize) -> usize {
        (self.next() % n as u64) as usize
    }
    pub fn chance(&mut self, num: usize, den: usize) -> bool {
        self.below(den) < num
    }
}

/// A container: magic, version, sections `(name, dtype code, count, payload)`.
pub fn container(
    magic: &[u8; 8],
    version: u32,
    sections: &[(&str, u32, usize, Vec<u8>)],
) -> Vec<u8> {
    let align = |x: usize| x.div_ceil(64) * 64;
    let mut off = align(32 + 48 * sections.len());
    let mut offsets = Vec::new();
    for (_, _, _, p) in sections {
        offsets.push(off);
        off = align(off + p.len());
    }
    let len = off.max(32 + 48 * sections.len());
    let mut b = vec![0u8; len];
    b[..8].copy_from_slice(magic);
    b[8..12].copy_from_slice(&version.to_le_bytes());
    b[12..16].copy_from_slice(&(sections.len() as u32).to_le_bytes());
    b[16..24].copy_from_slice(&(len as u64).to_le_bytes());
    for (k, ((name, code, count, p), o)) in sections.iter().zip(&offsets).enumerate() {
        let e = 32 + 48 * k;
        b[e..e + name.len()].copy_from_slice(name.as_bytes());
        b[e + 24..e + 28].copy_from_slice(&code.to_le_bytes());
        b[e + 32..e + 40].copy_from_slice(&(*o as u64).to_le_bytes());
        b[e + 40..e + 48].copy_from_slice(&(*count as u64).to_le_bytes());
        b[*o..*o + p.len()].copy_from_slice(p);
    }
    b
}

pub fn i32s(v: &[i32]) -> Vec<u8> {
    v.iter().flat_map(|x| x.to_le_bytes()).collect()
}

/// A group: `cls, bucket, point_first, point_count, index_first,
/// index_count, feature_first, feature_count`.
pub type Group = [i32; 8];

/// A chunk with `points` points (all zero), its groups and features, and
/// the two coded streams.
pub fn chunk(
    points: usize,
    groups: &[Group],
    feat_point: &[i32],
    topo: &[u8],
    bits: &[u8],
) -> Vec<u8> {
    let flat: Vec<i32> = groups.iter().flatten().copied().collect();
    let nf = feat_point.len();
    // feat_info is not read by the decoder: zeros.
    let info = vec![0i32; nf];
    container(
        b"OSMCHUNK",
        2,
        &[
            ("chunk", 7, 8, vec![0u8; 64]),
            ("points", 6, 2 * points, vec![0u8; 8 * points]),
            ("groups", 5, flat.len(), i32s(&flat)),
            ("tri_topology", 1, topo.len(), topo.to_vec()),
            ("tri_bits", 1, bits.len(), bits.to_vec()),
            ("feat_point", 5, nf, i32s(feat_point)),
            ("feat_info", 5, info.len(), i32s(&info)),
            ("feat_id", 7, nf, vec![0u8; 8 * nf]),
        ],
    )
}

/// Groups for features of the given point counts and index counts, one
/// group per entry of `layout` (its features: `(npts, indices)`), with
/// contiguous ranges. Returns the groups, `feat_point` and the total
/// points.
pub fn groups(layout: &[Vec<(usize, usize)>]) -> (Vec<Group>, Vec<i32>, usize) {
    let (mut p, mut i, mut f) = (0usize, 0usize, 0usize);
    let mut gs = Vec::new();
    let mut fp = Vec::new();
    for (k, feats) in layout.iter().enumerate() {
        let (p0, i0, f0) = (p, i, f);
        for &(n, idx) in feats {
            fp.push(p as i32);
            p += n;
            i += idx;
            f += 1;
        }
        gs.push([
            k as i32,
            0,
            p0 as i32,
            (p - p0) as i32,
            i0 as i32,
            (i - i0) as i32,
            f0 as i32,
            (f - f0) as i32,
        ]);
    }
    (gs, fp, p)
}

pub fn put_varint(b: &mut Vec<u8>, mut v: u64) {
    while v >= 0x80 {
        b.push((v & 0x7F) as u8 | 0x80);
        v >>= 7;
    }
    b.push(v as u8);
}

pub fn zigzag(v: i64) -> u64 {
    if v >= 0 {
        2 * v as u64
    } else {
        (-2 * v - 1) as u64
    }
}

/// Masks, four to a byte from the low bits up.
#[derive(Default)]
pub struct Bits {
    pub bytes: Vec<u8>,
    pub count: usize,
}

impl Bits {
    pub fn put(&mut self, m: u8) {
        if self.count % 4 == 0 {
            self.bytes.push(0);
        }
        *self.bytes.last_mut().unwrap() |= m << (2 * (self.count % 4));
        self.count += 1;
    }
}

/// The triangles of a tree on a walk (positions `(i, j)`, apex `k`: points
/// `walk[i], walk[k], walk[j]`), in preorder, by recursion: the reference
/// the iterative decoder is checked against. `None` if the masks do not make
/// one tree from the first point of the walk to its last.
pub fn reference_tree(walk: &[u32], masks: &[u8]) -> Option<Vec<u32>> {
    fn node(
        i: usize,
        walk: &[u32],
        masks: &[u8],
        mp: &mut usize,
        out: &mut Vec<u32>,
    ) -> Option<usize> {
        let msk = *masks.get(*mp)?;
        *mp += 1;
        let slot = out.len();
        out.extend([0, 0, 0]);
        let k = if msk & 1 != 0 {
            node(i, walk, masks, mp, out)?
        } else {
            i + 1
        };
        let j = if msk & 2 != 0 {
            node(k, walk, masks, mp, out)?
        } else {
            k + 1
        };
        out[slot..slot + 3].copy_from_slice(&[*walk.get(i)?, *walk.get(k)?, *walk.get(j)?]);
        Some(j)
    }
    let mut out = Vec::new();
    let mut mp = 0;
    let j = node(0, walk, masks, &mut mp, &mut out)?;
    (j == walk.len() - 1 && mp == masks.len()).then_some(out)
}

/// The masks of a random binary tree of `n` nodes, in preorder. `shape`: 0
/// random splits, 1 all left (a fan), 2 all right, 3 mostly lopsided.
pub fn random_masks(rng: &mut Rng, n: usize, shape: usize) -> Vec<u8> {
    let mut masks = Vec::with_capacity(n);
    let mut todo = vec![n];
    while let Some(n) = todo.pop() {
        if n == 0 {
            continue;
        }
        let l = match shape {
            1 => n - 1,
            2 => 0,
            3 => {
                if rng.chance(1, 2) {
                    n - 1 - rng.below(n.min(3))
                } else {
                    rng.below(n.min(3))
                }
            }
            _ => rng.below(n),
        };
        let r = n - 1 - l;
        masks.push((l > 0) as u8 | (((r > 0) as u8) << 1));
        todo.push(r);
        todo.push(l);
    }
    masks
}

/// A feature being written: its topology bytes, masks, and the indices it
/// decodes to (relative to the chunk, given the feature's first point).
pub struct Feature {
    pub topo: Vec<u8>,
    pub masks: Vec<u8>,
    pub indices: Vec<u32>,
}

/// A random feature of `npts` points starting at point `base`.
pub fn random_feature(rng: &mut Rng, base: usize, npts: usize, max_tris: usize) -> Feature {
    let mut topo = Vec::new();
    let mut masks = Vec::new();
    let mut indices = Vec::new();
    let form = if npts < 3 || max_tris == 0 {
        0
    } else {
        rng.below(4)
    };
    match form {
        0 => put_varint(&mut topo, 0),
        1 => {
            // Explicit.
            let t = 1 + rng.below(max_tris.min(6));
            put_varint(&mut topo, 2 * t as u64 + 1);
            for _ in 0..3 * t {
                let v = rng.below(npts);
                put_varint(&mut topo, v as u64);
                indices.push((base + v) as u32);
            }
        }
        2 => {
            // Simple: the walk 0 .. m - 1.
            let m = 3 + rng.below((npts - 2).min(max_tris));
            put_varint(&mut topo, 4 * m as u64);
            let walk: Vec<u32> = (0..m).map(|t| (base + t) as u32).collect();
            let shape = rng.below(4);
            let ms = random_masks(rng, m - 2, shape);
            indices.extend(reference_tree(&walk, &ms).unwrap());
            masks.extend(ms);
        }
        _ => {
            // General: components of random runs, up and down.
            let ncomp = 1 + rng.below(3);
            put_varint(&mut topo, 4 * ncomp as u64 + 2);
            let mut cursor = 0i64;
            let mut budget = max_tris;
            for _ in 0..ncomp {
                let mut walk = Vec::new();
                let target = 3 + rng.below(budget.clamp(1, 40));
                let mut runs = Vec::new();
                while walk.len() < target {
                    let s = rng.below(npts) as i64;
                    let up = rng.chance(1, 2);
                    let room = if up { npts as i64 - s } else { s + 1 };
                    let k = 1 + rng.below(room.min((target - walk.len()) as i64) as usize) as i64;
                    let l = if up { k } else { -k };
                    for t in 0..k {
                        walk.push((base as i64 + s + if up { t } else { -t }) as u32);
                    }
                    runs.push((s, l));
                }
                put_varint(&mut topo, runs.len() as u64);
                for (s, l) in runs {
                    put_varint(&mut topo, zigzag(s - cursor));
                    put_varint(&mut topo, zigzag(l));
                    cursor = s + l;
                }
                let shape = rng.below(4);
                let ms = random_masks(rng, walk.len() - 2, shape);
                indices.extend(reference_tree(&walk, &ms).unwrap());
                masks.extend(ms);
                budget = budget.saturating_sub(walk.len() - 2);
            }
        }
    }
    Feature {
        topo,
        masks,
        indices,
    }
}

/// A random valid chunk and the indices it decodes to. `wide`: more than
/// 65,535 points.
pub fn random_chunk(rng: &mut Rng, wide: bool) -> (Vec<u8>, Vec<u32>) {
    let ngroups = 1 + rng.below(5);
    let mut groups = Vec::new();
    let mut fp = Vec::new();
    let mut topo = Vec::new();
    let mut bits = Bits::default();
    let mut expected = Vec::new();
    let (mut p, mut f) = (0usize, 0usize);
    for k in 0..ngroups {
        let (p0, i0, f0) = (p, expected.len(), f);
        let nfeat = rng.below(6);
        let mut gtopo = Vec::new();
        let mut gmasks = Vec::new();
        let mut gind = Vec::new();
        let coded = rng.chance(3, 4);
        for _ in 0..nfeat {
            let npts = if rng.chance(1, 8) {
                rng.below(3)
            } else {
                3 + rng.below(60)
            };
            fp.push(p as i32);
            let ft = random_feature(rng, p, npts, 30);
            gtopo.extend(ft.topo);
            gmasks.extend(ft.masks);
            gind.extend(ft.indices);
            p += npts;
            f += 1;
        }
        if wide && k == ngroups - 1 {
            // A last run of points past 65,535, in a last feature.
            fp.push(p as i32);
            let npts = 70_000 - p.min(60_000);
            let ft = random_feature(rng, p, npts, 30);
            gtopo.extend(ft.topo);
            gmasks.extend(ft.masks);
            gind.extend(ft.indices);
            p += npts;
            f += 1;
        }
        if coded && !gind.is_empty() {
            topo.extend(gtopo);
            for m in gmasks {
                bits.put(m);
            }
            expected.extend(gind);
        }
        groups.push([
            k as i32,
            0,
            p0 as i32,
            (p - p0) as i32,
            i0 as i32,
            (expected.len() - i0) as i32,
            f0 as i32,
            (f - f0) as i32,
        ]);
    }
    (chunk(p, &groups, &fp, &topo, &bits.bytes), expected)
}

/// One record of a reference dump: chunk index in the manifest, byte offset
/// in the data file, byte length, and the indices.
pub struct Reference {
    pub chunk: u32,
    pub offset: usize,
    pub length: usize,
    pub indices: Vec<u32>,
}

pub fn read_dump(path: &Path) -> Vec<Reference> {
    let b = std::fs::read(path).unwrap();
    let u32_at = |i: usize| u32::from_le_bytes(b[4 * i..4 * i + 4].try_into().unwrap());
    let mut i = 0;
    let mut out = Vec::new();
    while 4 * i < b.len() {
        let (chunk, offset, length, n) = (
            u32_at(i),
            u32_at(i + 1) as usize,
            u32_at(i + 2) as usize,
            u32_at(i + 3) as usize,
        );
        let indices = (0..n).map(|j| u32_at(i + 4 + j)).collect();
        out.push(Reference {
            chunk,
            offset,
            length,
            indices,
        });
        i += 4 + n;
    }
    out
}

/// The reference dumps (`<name>.ref.bin` in `$TRICODEC_REFERENCE_DIR`), by
/// name, sorted.
pub fn dumps() -> Vec<(String, PathBuf)> {
    let Some(dir) = std::env::var_os("TRICODEC_REFERENCE_DIR") else {
        return Vec::new();
    };
    let mut v: Vec<(String, PathBuf)> = std::fs::read_dir(&dir)
        .map(|rd| {
            rd.filter_map(|e| {
                let p = e.ok()?.path();
                let name = p
                    .file_name()?
                    .to_str()?
                    .strip_suffix(".ref.bin")?
                    .to_string();
                Some((name, p))
            })
            .collect()
        })
        .unwrap_or_default();
    v.sort();
    v
}

/// The directory of the maps' data files: `$TRICODEC_DATA_DIR`, default
/// `../web/data` from the crate.
pub fn data_dir() -> PathBuf {
    match std::env::var_os("TRICODEC_DATA_DIR") {
        Some(d) => PathBuf::from(d),
        None => Path::new(env!("CARGO_MANIFEST_DIR")).join("../web/data"),
    }
}

/// Decodes a chunk through the byte API, as `u32` values.
pub fn decode_u32s(chunk: &[u8]) -> Result<Vec<u32>, tricodec::Error> {
    let c = tricodec::Chunk::parse(chunk)?;
    let n = c.index_count();
    let mut out = vec![0u32; n.max(1)];
    let mut walk = vec![0u32; tricodec::decode::scratch_len(n)];
    let mut stack = vec![0u32; tricodec::decode::scratch_len(n)];
    // A u32 vector is aligned for either index size.
    let bytes: &mut [u8] =
        unsafe { std::slice::from_raw_parts_mut(out.as_mut_ptr() as *mut u8, 4 * out.len()) };
    let k = tricodec::decode(chunk, bytes, &mut walk, &mut stack)?;
    assert_eq!(k, n);
    if c.wide() {
        out.truncate(k);
        Ok(out)
    } else {
        Ok((0..k)
            .map(|i| u16::from_le_bytes([bytes[2 * i], bytes[2 * i + 1]]) as u32)
            .collect())
    }
}

/// Every chunk record `(offset, length, prefix)` of a map `NAME.map` in `dir`
/// (manifest of version 5, 6 or 7: the records in it and those of the pages of its
/// index file; `prefix`, the geometry prefix of version 7's records, else the length)
/// and its geometry chunk format (2, or meta slot 2 of a version 6 or 7 manifest).
/// `None` if the manifest is absent.
pub fn map_records(dir: &Path, name: &str) -> Option<(u32, Vec<(usize, usize, usize)>)> {
    use tricodec::container::{Container, DType};
    let map = std::fs::read(dir.join(format!("{name}.map"))).ok()?;
    let (c, version) = [7, 6, 5]
        .into_iter()
        .find_map(|v| {
            Container::parse(&map, b"OSMMAP\0\0", v)
                .ok()
                .map(|c| (c, v))
        })
        .expect("manifest of version 5, 6 or 7");
    let f64s = |b: &[u8]| -> Vec<f64> {
        b.chunks_exact(8)
            .map(|x| f64::from_le_bytes(x.try_into().unwrap()))
            .collect()
    };
    let meta = f64s(c.section(b"meta", DType::F64).expect("meta").bytes);
    let format = if version >= 6 { meta[2] as u32 } else { 2 };
    let w = if version == 7 { 9 } else { 8 };
    let records = |v: Vec<f64>| -> Vec<(usize, usize, usize)> {
        v.chunks_exact(w)
            .map(|r| {
                (
                    r[0] as usize,
                    r[1] as usize,
                    r[if w == 9 { 8 } else { 1 }] as usize,
                )
            })
            .collect()
    };
    let mut all = records(f64s(
        c.section(b"chunks", DType::F64).expect("chunks").bytes,
    ));
    let index = c
        .section(b"index_file", DType::U8)
        .expect("index_file")
        .bytes;
    if !index.is_empty() {
        let idx = std::fs::read(dir.join(std::str::from_utf8(index).unwrap())).expect("index file");
        for p in f64s(c.section(b"pages", DType::F64).expect("pages").bytes).chunks_exact(4) {
            let (off, len) = (p[0] as usize, p[1] as usize);
            let page = Container::parse(
                &idx[off..off + len],
                b"OSMMPAGE",
                if version == 7 { 2 } else { 1 },
            )
            .expect("page");
            all.extend(records(f64s(
                page.section(b"chunks", DType::F64)
                    .expect("page chunks")
                    .bytes,
            )));
        }
    }
    all.sort();
    Some((format, all))
}

/// Every chunk record `(offset, length)` of a map (see [`map_records`]).
pub fn map_chunks(dir: &Path, name: &str) -> Option<(u32, Vec<(usize, usize)>)> {
    let (format, records) = map_records(dir, name)?;
    Some((
        format,
        records.into_iter().map(|(o, l, _)| (o, l)).collect(),
    ))
}

/// The geometry chunks of a map (magic `OSMCHUNK`, label chunks left out).
pub fn geometry_chunks(dir: &Path, name: &str) -> Option<(u32, Vec<(usize, Vec<u8>)>)> {
    let (format, records) = map_chunks(dir, name)?;
    let data = std::fs::read(dir.join(format!("{name}.chunks"))).ok()?;
    Some((
        format,
        records
            .into_iter()
            .filter(|&(off, _)| &data[off..off + 8] == b"OSMCHUNK")
            .map(|(off, len)| (off, data[off..off + len].to_vec()))
            .collect(),
    ))
}

/// A v3 chunk decoded through the library API: its points and indices (as `u32`).
pub fn decode_v3(bytes: &[u8]) -> Result<(Vec<f32>, Vec<u32>), tricodec::Error> {
    let mut groups = vec![0u32; tricodec::chunk_v3::groups_len(bytes.len())];
    let c = tricodec::chunk_v3::ChunkV3::parse(bytes, &mut groups)?;
    let (np, nf, ni) = (c.points(), c.feature_count(), c.index_count());
    let mut points = vec![0f32; 2 * np];
    let mut feat = vec![0u32; nf];
    let mut lens = vec![0u32; np];
    let mut extra = vec![0u32; nf];
    let mut values = vec![0u32; 2 * np];
    let mut quot = vec![0u8; 2 * np + 32];
    let mut escm = vec![0u32; (2 * np).div_ceil(32)];
    c.decode_points(
        &mut points,
        &mut feat,
        &mut lens,
        &mut extra,
        &mut values,
        &mut quot,
        &mut escm,
    )?;
    let mut out = vec![0u32; ni.max(1)];
    let mut walk = vec![0u32; tricodec::decode::scratch_len(ni)];
    let mut stack = vec![0u32; tricodec::decode::scratch_len(ni)];
    // SAFETY: a u32 vector viewed as bytes (aligned for either index size).
    let bytes: &mut [u8] =
        unsafe { std::slice::from_raw_parts_mut(out.as_mut_ptr() as *mut u8, 4 * out.len()) };
    let n = c.decode_indices(&feat, bytes, &mut walk, &mut stack)?;
    let idx = if c.index_bytes() == 4 {
        out[..n].to_vec()
    } else {
        let b = unsafe { std::slice::from_raw_parts(out.as_ptr() as *const u8, 2 * n) };
        b.chunks_exact(2)
            .map(|x| u16::from_le_bytes([x[0], x[1]]) as u32)
            .collect()
    };
    Ok((points, idx))
}

/// BP32, the reference: one bit at a time (the first Rust decoder).
pub fn bp32_reference(bytes: &[u8], count: usize) -> Result<Vec<u32>, ()> {
    let mut out = Vec::with_capacity(count);
    let mut at = 0usize;
    while out.len() < count {
        let bw = *bytes.get(at).ok_or(())? as usize;
        at += 1;
        if bw > 32 {
            return Err(());
        }
        let n = (count - out.len()).min(32);
        let payload = (n * bw).div_ceil(8);
        let data = bytes.get(at..at + payload).ok_or(())?;
        let bit = |k: usize| (data[k / 8] >> (k % 8)) & 1;
        for i in 0..n {
            let mut v = 0u32;
            for j in 0..bw {
                v |= (bit(i * bw + j) as u32) << j;
            }
            out.push(v);
        }
        for k in n * bw..8 * payload {
            if bit(k) != 0 {
                return Err(());
            }
        }
        at += payload;
    }
    if at == bytes.len() { Ok(out) } else { Err(()) }
}

/// BP32 encoder (tests).
pub fn bp32_encode(values: &[u32]) -> Vec<u8> {
    let mut out = Vec::new();
    for block in values.chunks(32) {
        let bw = block.iter().fold(0, |a, &v| a | v);
        let bw = (32 - bw.leading_zeros()) as usize;
        out.push(bw as u8);
        let (mut acc, mut bits) = (0u64, 0usize);
        for &v in block {
            acc |= (v as u64) << bits;
            bits += bw;
            while bits >= 8 {
                out.push(acc as u8);
                acc >>= 8;
                bits -= 8;
            }
        }
        if bits != 0 {
            out.push(acc as u8);
        }
    }
    out
}

/// Bits, least significant first (tests).
pub struct LsbBits {
    pub out: Vec<u8>,
    n: usize,
}

impl LsbBits {
    pub fn new() -> LsbBits {
        LsbBits {
            out: Vec::new(),
            n: 0,
        }
    }
    /// The `n` low bits of `v` (`n <= 64`).
    pub fn put(&mut self, v: u64, n: u32) {
        for j in 0..n {
            if self.n % 8 == 0 {
                self.out.push(0);
            }
            if (v >> j) & 1 == 1 {
                *self.out.last_mut().unwrap() |= 1 << (self.n % 8);
            }
            self.n += 1;
        }
    }
}

fn bit_length(v: u64) -> u32 {
    64 - v.leading_zeros()
}

/// Split-stream Rice (`rice.rs`), the k of each block given (tests): uleb128 of the
/// unary stream's length, the unary stream, the blocks, the escapes.
pub fn rice_encode_k(values: &[u32], ks: &[u32]) -> Vec<u8> {
    let (mut unary, mut esc) = (LsbBits::new(), LsbBits::new());
    let mut blocks = Vec::new();
    for (b, block) in values.chunks(32).enumerate() {
        let k = ks[b];
        blocks.push(k as u8);
        let mut rem = LsbBits::new();
        for &v in block {
            let q = (v as u64) >> k;
            rem.put(v as u64 & ((1u64 << k) - 1), k);
            let c = q.min(16) as u32;
            unary.put(1u64 << c, c + 1);
            if q >= 16 {
                let e = q - 16;
                esc.put(bit_length(e) as u64, 6);
                esc.put(e, bit_length(e));
            }
        }
        blocks.extend(rem.out);
    }
    let mut out = Vec::new();
    let mut u = unary.out.len() as u64;
    while u >= 128 {
        out.push((u as u8 & 127) | 128);
        u >>= 7;
    }
    out.push(u as u8);
    out.extend(unary.out);
    out.extend(blocks);
    out.extend(esc.out);
    out
}

/// The cost in bits of a block at `k` (remainders padded to a byte, unary, escapes).
fn rice_cost(block: &[u32], k: u32) -> u64 {
    8 * (block.len() as u64 * k as u64).div_ceil(8)
        + block
            .iter()
            .map(|&v| {
                let q = (v as u64) >> k;
                q.min(16)
                    + 1
                    + if q >= 16 {
                        6 + bit_length(q - 16) as u64
                    } else {
                        0
                    }
            })
            .sum::<u64>()
}

/// Split-stream Rice with the encoder's choice of k (`Rice32.encode`): per block the k
/// in `0..=width` of fewest bits, the smallest such.
pub fn rice_encode(values: &[u32]) -> Vec<u8> {
    let ks: Vec<u32> = values
        .chunks(32)
        .map(|b| {
            let w = 32 - b.iter().fold(0, |a, &v| a | v).leading_zeros();
            (0..=w).min_by_key(|&k| (rice_cost(b, k), k)).unwrap()
        })
        .collect();
    rice_encode_k(values, &ks)
}

/// Split-stream Rice, the reference: one bit at a time, the checks of the format.
pub fn rice_reference(bytes: &[u8], count: usize) -> Result<Vec<u32>, ()> {
    let bit = |p: usize| (bytes[p / 8] >> (p % 8)) & 1;
    let mut at = 0usize;
    let (mut u, mut shift) = (0u64, 0u32);
    loop {
        let b = *bytes.get(at).ok_or(())?;
        at += 1;
        if shift >= 64 || (shift == 63 && b > 1) {
            return Err(());
        }
        u |= ((b & 127) as u64) << shift;
        if b < 128 {
            break;
        }
        shift += 7;
    }
    if u > (bytes.len() - at) as u64 {
        return Err(());
    }
    let (u0, u1) = (8 * at, 8 * (at + u as usize));
    let mut p = u0;
    let mut q = Vec::with_capacity(count);
    for _ in 0..count {
        let mut z = 0;
        while p < u1 && bit(p) == 0 {
            z += 1;
            p += 1;
        }
        if p >= u1 || z > 16 {
            return Err(());
        }
        p += 1;
        q.push(z as u64);
    }
    if p.div_ceil(8) * 8 != u1 || (p..u1).any(|b| bit(b) != 0) {
        return Err(());
    }
    let mut at = u1 / 8;
    let (mut out, mut ks) = (Vec::with_capacity(count), Vec::with_capacity(count));
    while out.len() < count {
        let m = (count - out.len()).min(32);
        let k = *bytes.get(at).ok_or(())? as usize;
        at += 1;
        if k > 32 {
            return Err(());
        }
        let payload = (m * k).div_ceil(8);
        if at + payload > bytes.len() {
            return Err(());
        }
        for i in 0..m {
            let mut r = 0u64;
            for t in 0..k {
                r |= (bit(8 * at + i * k + t) as u64) << t;
            }
            out.push(r);
            ks.push(k);
        }
        if (m * k..8 * payload).any(|t| bit(8 * at + t) != 0) {
            return Err(());
        }
        at += payload;
    }
    let mut e = 8 * at;
    let mut get = |n: usize| -> Result<u64, ()> {
        if e + n > 8 * bytes.len() {
            return Err(());
        }
        let mut v = 0u64;
        for t in 0..n {
            v |= (bit(e + t) as u64) << t;
        }
        e += n;
        Ok(v)
    };
    let mut res = Vec::with_capacity(count);
    for i in 0..count {
        let qi = if q[i] < 16 {
            q[i]
        } else {
            let l = get(6)?;
            if l > 32 {
                return Err(());
            }
            16 + get(l as usize)?
        };
        let k = ks[i];
        if qi >> (32 - k) != 0 {
            return Err(());
        }
        res.push(((qi << k) | out[i]) as u32);
    }
    if e.div_ceil(8) != bytes.len() || (e..8 * bytes.len()).any(|b| bit(b) != 0) {
        return Err(());
    }
    Ok(res)
}
