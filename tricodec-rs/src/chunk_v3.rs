//! Map chunk format v3 ("Map Chunk Format v3", §4): the checks of the geometry prefix
//! (header, groups, section lengths, and the counts against what the sections can
//! hold: [`ChunkV3::parse`]), the unpacking of the points into the GPU layout of v2
//! ([`ChunkV3::decode_points`]) and the triangles ([`ChunkV3::decode_indices`], the v2
//! decoder on the derived feature offsets). The OCaml codec
//! (`osm/render/format/map_chunk_v3.ml`) is the oracle: same points (bit for bit) and
//! indices, and the chunks it rejects are rejected here (the lazy metadata, the tail
//! after the geometry prefix, only by [`ChunkV3::check_metadata`]: not read on the
//! upload path).
//!
//! The chunk (§4.1, the compact layout of 2026-12-08): magic `OSMCHUNK`, version 4
//! (`u32`), the header (8 `f64`), the groups (uleb128 count, then per group: class
//! uleb128, `bucket | layout << 4` in a byte, point, index and feature counts uleb128;
//! the `*_first` fields are their running sums), the byte lengths of the six prefix
//! sections (uleb128), then `part_lens`, `multi_parts`, `pt_anchors_rice`,
//! `pt_deltas_rice`, `tri_topology` and `tri_bits` unpadded: the geometry prefix,
//! everything the decoding reads. The tail follows (the uleb128 length of
//! `feat_info_rle`, `feat_info_rle`, `feat_id_delta`); the decoding is given the prefix
//! alone or the whole chunk. Chunks of version 3 (format 3 in the shared container) or
//! 2 (format 2) are not chunks of this layout: [`crate::Error::Container`].
//!
//! The groups are expanded into a scratch array the caller provides, 9 `u32` per group
//! ([`groups_len`]: at most 4,096 groups, and 5 bytes of the chunk per group), the
//! records of the v2 decoder.
//!
//! Decoding, in passes over scratch arrays the caller provides:
//!
//! 1. `multi_parts` into extra parts per feature; `part_lens` (BP32); per group, the
//!    parts' lengths checked against the layout and their unpacked points summed to
//!    the group's `point_count`; the first GPU point of every feature derived.
//! 2. `pt_anchors_rice` and `pt_deltas_rice` (split-stream Rice, [`crate::rice`]) into
//!    one array of values, of exactly the counts the part lengths give.
//! 3. Per part: unzigzag, prefix sum (`i32`, wrapping) and scale
//!    (`(x as f64 * quantum) as f32`, the OCaml reference's rounding), written straight
//!    into the output with the closing vertex and the break of its layout. Every count
//!    having been checked, the loop has one bounds check per part, none per vertex.

use crate::bp32::{self, unzigzag32};
use crate::chunk::Chunk;
use crate::rice;
use crate::{CHUNK_MAGIC, Error, MAX_U16_POINTS};

const GROUP_INTS: usize = 9;

/// Version of the chunk header of this layout.
pub const VERSION: u32 = 4;

/// Bytes of magic, version and header.
pub const HEADER_LEN: usize = 76;

/// Groups of a chunk: at most 256 classes times 16 buckets (strictly increasing).
pub const MAX_GROUPS: usize = 4096;

/// The fewest bytes of a group (5 one-byte fields).
const MIN_GROUP_BYTES: usize = 5;

/// The groups scratch ([`ChunkV3::parse`]) a chunk of `len` bytes may need, in `u32`: 9
/// per group, at most [`MAX_GROUPS`] and `len / 5` groups.
pub fn groups_len(len: usize) -> usize {
    GROUP_INTS * core::cmp::min(MAX_GROUPS, len / MIN_GROUP_BYTES)
}

/// The `f32` of a break point (`1e30`, `Map_pack.break`).
pub const BREAK: f32 = 1e30;

/// A group, as expanded from the chunk.
#[derive(Clone, Copy, Debug, Default)]
pub struct Group {
    /// Class.
    pub cls: i64,
    /// Layering bucket.
    pub bucket: i64,
    /// 0 Raw, 1 Open, 2 Closed.
    pub layout: u32,
    /// First unpacked point.
    pub point_first: i64,
    /// Unpacked points.
    pub point_count: i64,
    /// First index.
    pub index_first: i64,
    /// Indices.
    pub index_count: i64,
    /// First feature.
    pub feature_first: i64,
    /// Features.
    pub feature_count: i64,
}

/// A v3 chunk, its geometry prefix checked (`'a`: its bytes; `'g`: its groups, expanded).
pub struct ChunkV3<'a, 'g> {
    groups: &'g [u32],
    part_lens: &'a [u8],
    multi_parts: &'a [u8],
    anchors: &'a [u8],
    deltas: &'a [u8],
    topology: &'a [u8],
    bits: &'a [u8],
    tail: &'a [u8],
    prefix: usize,
    points: usize,
    features: usize,
    indices: usize,
    groups_count: usize,
    quantum: f64,
}

fn f64_at(bytes: &[u8], index: usize) -> f64 {
    let at = 12 + index * 8;
    f64::from_bits(u64::from_le_bytes(bytes[at..at + 8].try_into().unwrap()))
}

/// A count or a length: uleb128, below 2^31.
fn count(bytes: &[u8], at: &mut usize) -> Result<i64, Error> {
    let v = bp32::uleb128(bytes, at)?;
    if v > i32::MAX as u64 {
        return Err(Error::Groups);
    }
    Ok(v as i64)
}

/// Unpacked points per part of `l` stored vertices, by layout.
#[inline(always)]
fn layout_extra(layout: u32) -> usize {
    layout as usize
}

#[inline(always)]
fn min_part(layout: u32) -> u32 {
    if layout == 1 { 2 } else { 3 }
}

impl<'a, 'g> ChunkV3<'a, 'g> {
    /// Checks the geometry prefix at the start of `bytes` (the prefix alone, or the
    /// whole chunk: the bytes after the prefix are its tail, not read here): magic and
    /// version 4, the header (finite origin and box, quantum finite and positive, tier
    /// an integer in 0..256), the groups (at most [`MAX_GROUPS`] and 5 bytes each;
    /// sorted by class and bucket, class below 256, layout 0 to 2, counts below 2^31,
    /// whole triangles; totals of points and features below 2^31, of indices below
    /// [`crate::chunk::MAX_INDICES`]), the section lengths (within `bytes`), and the
    /// counts against what the sections can hold (§4.7: features at most 4 per byte of
    /// `pt_anchors_rice`, points at most 2 per feature and 8 per byte of
    /// `pt_deltas_rice`, indices at most 12 per byte of `tri_bits` and 1 per byte of
    /// `tri_topology`), as `Map_chunk_v3.read_head`. The groups are expanded into
    /// `groups` ([`groups_len`]`(bytes.len())` suffice; [`Error::Scratch`] if too small).
    pub fn parse(bytes: &'a [u8], groups: &'g mut [u32]) -> Result<Self, Error> {
        if bytes.len() < 12 || &bytes[..8] != CHUNK_MAGIC {
            return Err(Error::Container);
        }
        if u32::from_le_bytes(bytes[8..12].try_into().unwrap()) != VERSION
            || bytes.len() < HEADER_LEN
        {
            return Err(Error::Container);
        }
        let quantum = f64_at(bytes, 7);
        if !quantum.is_finite() || quantum <= 0.0 {
            return Err(Error::Container);
        }
        let tier = f64_at(bytes, 0);
        if !(tier >= 0.0 && tier < 256.0 && tier == (tier as u32) as f64) {
            return Err(Error::Container);
        }
        for i in 1..7 {
            if !f64_at(bytes, i).is_finite() {
                return Err(Error::Container);
            }
        }
        let mut at = HEADER_LEN;
        let groups_count = count(bytes, &mut at)? as usize;
        if groups_count > MAX_GROUPS || groups_count > (bytes.len() - at) / MIN_GROUP_BYTES {
            return Err(Error::Groups);
        }
        if groups.len() < GROUP_INTS * groups_count {
            return Err(Error::Scratch);
        }
        let groups = &mut groups[..GROUP_INTS * groups_count];
        let (mut features, mut points, mut indices) = (0i64, 0i64, 0i64);
        let mut previous: Option<(i64, i64)> = None;
        for k in 0..groups_count {
            let cls = count(bytes, &mut at)?;
            let lb = *bytes.get(at).ok_or(Error::Varint)?;
            at += 1;
            let (bucket, layout) = ((lb & 15) as i64, (lb >> 4) as u32);
            let point_count = count(bytes, &mut at)?;
            let index_count = count(bytes, &mut at)?;
            let feature_count = count(bytes, &mut at)?;
            if layout > 2 || cls > 255 || index_count % 3 != 0 {
                return Err(Error::Groups);
            }
            if let Some(p) = previous {
                if p >= (cls, bucket) {
                    return Err(Error::Groups);
                }
            }
            let record = [
                cls,
                bucket,
                layout as i64,
                points,
                point_count,
                indices,
                index_count,
                features,
                feature_count,
            ];
            for (dst, v) in groups[GROUP_INTS * k..GROUP_INTS * (k + 1)]
                .iter_mut()
                .zip(record)
            {
                *dst = (v as u32).to_le();
            }
            // At most 4,096 counts below 2^31 each: no overflow in i64.
            points += point_count;
            indices += index_count;
            features += feature_count;
            previous = Some((cls, bucket));
        }
        if points > i32::MAX as i64
            || features > i32::MAX as i64
            || indices > crate::chunk::MAX_INDICES as i64
        {
            return Err(Error::Groups);
        }
        let mut lengths = [0usize; 6];
        for l in lengths.iter_mut() {
            *l = count(bytes, &mut at)? as usize;
        }
        let mut sections: [&'a [u8]; 6] = [&[]; 6];
        for (s, &l) in sections.iter_mut().zip(&lengths) {
            if l > bytes.len() - at {
                return Err(Error::Container);
            }
            *s = &bytes[at..at + l];
            at += l;
        }
        let [part_lens, multi_parts, anchors, deltas, topology, bits] = sections;
        // What the sections can hold: 2 values per feature in pt_anchors_rice, 2 per
        // stored vertex past the anchors in pt_deltas_rice, a bit each at least; at
        // most 2 unpacked points per stored vertex; a triangle is 2 bits of tri_bits or
        // 3 varints of tri_topology. (u64: the lengths are below 2^31.)
        let len = |s: &[u8]| s.len() as u64;
        let (np, nf, ni) = (points as u64, features as u64, indices as u64);
        if nf > 4 * len(anchors)
            || np > 2 * nf + 8 * len(deltas)
            || ni > 12 * len(bits) + len(topology)
        {
            return Err(Error::Groups);
        }
        let groups: &'g [u32] = groups;
        Ok(Self {
            groups,
            part_lens,
            multi_parts,
            anchors,
            deltas,
            topology,
            bits,
            tail: &bytes[at..],
            prefix: at,
            points: points as usize,
            features: features as usize,
            indices: indices as usize,
            groups_count,
            quantum,
        })
    }

    fn group_at(groups: &[u32], index: usize) -> Group {
        let g = &groups[index * GROUP_INTS..(index + 1) * GROUP_INTS];
        let v = |i: usize| u32::from_le(g[i]) as i32 as i64;
        Group {
            cls: v(0),
            bucket: v(1),
            layout: v(2) as u32,
            point_first: v(3),
            point_count: v(4),
            index_first: v(5),
            index_count: v(6),
            feature_first: v(7),
            feature_count: v(8),
        }
    }

    /// The length of the geometry prefix: what the decoding reads.
    pub fn prefix_len(&self) -> usize {
        self.prefix
    }

    /// The sections of the geometry prefix, in order: `part_lens`, `multi_parts`,
    /// `pt_anchors_rice`, `pt_deltas_rice`, `tri_topology`, `tri_bits`.
    pub fn streams(&self) -> [&'a [u8]; 6] {
        [
            self.part_lens,
            self.multi_parts,
            self.anchors,
            self.deltas,
            self.topology,
            self.bits,
        ]
    }

    /// The bytes after the geometry prefix (the tail, when the chunk was given whole).
    pub fn tail(&self) -> &'a [u8] {
        self.tail
    }
    /// Unpacked points (the groups' `point_count`).
    pub fn points(&self) -> usize {
        self.points
    }
    /// Features.
    pub fn feature_count(&self) -> usize {
        self.features
    }
    /// Indices (the groups' `index_count`).
    pub fn index_count(&self) -> usize {
        self.indices
    }
    /// Bytes per index: 2, or 4 above [`MAX_U16_POINTS`] points.
    pub fn index_bytes(&self) -> usize {
        if self.points > MAX_U16_POINTS { 4 } else { 2 }
    }
    /// Groups.
    pub fn group_count(&self) -> usize {
        self.groups_count
    }
    /// Group `index` (`< group_count()`).
    pub fn group(&self, index: usize) -> Group {
        Self::group_at(self.groups, index)
    }
    /// The quantum, metres.
    pub fn quantum(&self) -> f64 {
        self.quantum
    }

    /// The lazy metadata, the tail after the geometry prefix (when the chunk was given
    /// whole; not read by the decoding): the length of `feat_info_rle` (uleb128), its
    /// runs summing to the features, `feat_id_delta` one LEB128 value per feature, to
    /// the end of the chunk.
    pub fn check_metadata(&self) -> Result<(), Error> {
        let mut at = 0usize;
        let n = bp32::uleb128(self.tail, &mut at)?;
        if n > (self.tail.len() - at) as u64 {
            return Err(Error::Mismatch);
        }
        let (info, ids) = self.tail[at..].split_at(n as usize);
        let mut total = 0usize;
        for &byte in info {
            total += (byte & 31) as usize + 1;
            if total > self.features {
                return Err(Error::Mismatch);
            }
        }
        if total != self.features {
            return Err(Error::Mismatch);
        }
        let mut at = 0usize;
        for _ in 0..self.features {
            bp32::uleb128(ids, &mut at)?;
        }
        if at == ids.len() {
            Ok(())
        } else {
            Err(Error::Mismatch)
        }
    }

    /// Pass 1: the extra parts of every feature (`extra`), the part lengths
    /// (`part_lens`), checked against the groups; the first unpacked point of every
    /// feature (`feat_point`, little-endian `u32`). The number of parts and of stored
    /// vertices.
    fn topology_pass(
        &self,
        feat_point: &mut [u32],
        part_lens: &mut [u32],
        extra: &mut [u32],
    ) -> Result<(usize, usize), Error> {
        let nf = self.features;
        if feat_point.len() < nf || extra.len() < nf {
            return Err(Error::Scratch);
        }
        let extra = &mut extra[..nf];
        extra.fill(0);
        let mut at = 0usize;
        let mut previous = 0u64;
        let mut parts = nf as u64;
        let mut first = true;
        while at < self.multi_parts.len() {
            let delta = bp32::uleb128(self.multi_parts, &mut at)?;
            let more = bp32::uleb128(self.multi_parts, &mut at)?;
            if more == 0 || (!first && delta == 0) {
                return Err(Error::Groups);
            }
            let feature = previous.checked_add(delta).ok_or(Error::Groups)?;
            if feature >= nf as u64 {
                return Err(Error::Groups);
            }
            // Every part has at least 2 unpacked points.
            parts = parts.checked_add(more).ok_or(Error::Groups)?;
            if parts > self.points as u64 {
                return Err(Error::Groups);
            }
            extra[feature as usize] = more as u32;
            previous = feature;
            first = false;
        }
        let parts = parts as usize;
        if part_lens.len() < parts {
            return Err(Error::Scratch);
        }
        bp32::decode(self.part_lens, parts, part_lens)?;
        let mut part = 0usize;
        let mut point = 0u64;
        let mut stored = 0u64;
        for k in 0..self.groups_count {
            let g = self.group(k);
            let add = layout_extra(g.layout) as u64;
            let min = min_part(g.layout);
            let end = point + g.point_count as u64;
            let f0 = g.feature_first as usize;
            for f in f0..f0 + g.feature_count as usize {
                feat_point[f] = (point as u32).to_le();
                let n = 1 + extra[f] as usize;
                let lens = part_lens.get(part..part + n).ok_or(Error::Groups)?;
                for &l in lens {
                    if l < min {
                        return Err(Error::Range);
                    }
                    point += l as u64 + add;
                    stored += l as u64;
                }
                // Within the group's points: the sums stay below 2^31 * 34.
                if point > end {
                    return Err(Error::Groups);
                }
                part += n;
            }
            if point != end {
                return Err(Error::Groups);
            }
        }
        if part != parts {
            return Err(Error::Groups);
        }
        Ok((parts, stored as usize))
    }

    /// Unpacks the points into `out` (2 `f32` per point: [`Self::points`]), the first
    /// point of every feature into `feat_point` (little-endian), with scratch
    /// `part_lens` (one per part: the points suffice), `extra` (one per feature) and
    /// `values` (2 per stored vertex: twice the points suffice), `quot` (the quotient
    /// bytes of a stream: twice the points and 32 more suffice) and `escm` (a mask per
    /// 32 values of a stream: `ceil(2 * points / 32)`). The number of points.
    #[allow(clippy::too_many_arguments)]
    pub fn decode_points(
        &self,
        out: &mut [f32],
        feat_point: &mut [u32],
        part_lens: &mut [u32],
        extra: &mut [u32],
        values: &mut [u32],
        quot: &mut [u8],
        escm: &mut [u32],
    ) -> Result<usize, Error> {
        if out.len() < 2 * self.points {
            return Err(Error::Output);
        }
        let (_, stored) = self.topology_pass(feat_point, part_lens, extra)?;
        let nf = self.features;
        let na = 2 * nf;
        let nv = 2 * stored;
        if values.len() < nv {
            return Err(Error::Scratch);
        }
        rice::decode(self.anchors, na, &mut values[..na], quot, escm)?;
        rice::decode(self.deltas, nv - na, &mut values[na..nv], quot, escm)?;
        let (anchors, deltas) = values[..nv].split_at(na);
        let q = self.quantum;
        let scale = |v: i32| (v as f64 * q) as f32;
        let out = &mut out[..2 * self.points];
        let mut point = 0usize;
        let mut d = 0usize;
        let mut part = 0usize;
        for k in 0..self.groups_count {
            let g = self.group(k);
            let layout = g.layout;
            let (mut ax, mut ay) = (0i32, 0i32);
            let f0 = g.feature_first as usize;
            for f in f0..f0 + g.feature_count as usize {
                ax = ax.wrapping_add(unzigzag32(anchors[2 * f]));
                ay = ay.wrapping_add(unzigzag32(anchors[2 * f + 1]));
                let (mut x, mut y) = (ax, ay);
                for p in 0..=extra[f] as usize {
                    let l = part_lens[part + p] as usize;
                    // The part's vertices read as deltas: all but the anchor.
                    let nd = if p == 0 { l - 1 } else { l };
                    let src = &deltas[d..d + 2 * nd];
                    d += 2 * nd;
                    let total = l + layout_extra(layout);
                    let dst = &mut out[2 * point..2 * (point + total)];
                    point += total;
                    let (verts, tail) = dst.split_at_mut(2 * l);
                    let mut o = verts.chunks_exact_mut(2);
                    if p == 0 {
                        let first = o.next().unwrap();
                        first[0] = scale(x);
                        first[1] = scale(y);
                    }
                    for (v, s) in o.zip(src.chunks_exact(2)) {
                        x = x.wrapping_add(unzigzag32(s[0]));
                        y = y.wrapping_add(unzigzag32(s[1]));
                        v[0] = scale(x);
                        v[1] = scale(y);
                    }
                    match layout {
                        1 => {
                            tail[0] = BREAK;
                            tail[1] = BREAK;
                        }
                        2 => {
                            tail[0] = verts[0];
                            tail[1] = verts[1];
                            tail[2] = BREAK;
                            tail[3] = BREAK;
                        }
                        _ => {}
                    }
                }
                part += 1 + extra[f] as usize;
            }
        }
        debug_assert!(point == self.points && d == nv - na);
        Ok(point)
    }

    /// Decodes the triangles once [`Self::decode_points`] has derived `feat_point`
    /// (little-endian `u32`, one per feature), into `out` (`u16` or `u32`,
    /// [`Self::index_bytes`]; aligned on that size). The number of indices.
    pub fn decode_indices(
        &self,
        feat_point: &[u32],
        out: &mut [u8],
        walk: &mut [u32],
        stack: &mut [u32],
    ) -> Result<usize, Error> {
        if feat_point.len() < self.features {
            return Err(Error::Scratch);
        }
        let fp = &feat_point[..self.features];
        // SAFETY: the `u32` slice viewed as its bytes (alignment 1, same memory, same
        // lifetime); the values were stored little-endian.
        let fp = unsafe { core::slice::from_raw_parts(fp.as_ptr() as *const u8, 4 * fp.len()) };
        // SAFETY: likewise, the groups' records (little-endian `i32` values).
        let groups = unsafe {
            core::slice::from_raw_parts(self.groups.as_ptr() as *const u8, 4 * self.groups.len())
        };
        let chunk = Chunk::from_v3_parts(self.points, groups, fp, self.topology, self.bits)?;
        chunk.decode_bytes(out, walk, stack)
    }
}
