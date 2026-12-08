//! Map chunk format v3 ("Map Chunk Format v3", §4): the checks of the container, the
//! header and the groups ([`ChunkV3::parse`]), the unpacking of the points into the
//! GPU layout of v2 ([`ChunkV3::decode_points`]) and the triangles
//! ([`ChunkV3::decode_indices`], the v2 decoder on the derived feature offsets). The
//! OCaml codec (`osm/render/format/map_chunk_v3.ml`) is the oracle: same points (bit
//! for bit) and indices, and the chunks it rejects are rejected here (the lazy
//! metadata, `feat_info_rle` and `feat_id_delta`, only by [`ChunkV3::check_metadata`]:
//! not read on the upload path).
//!
//! Decoding, in passes over scratch arrays the caller provides:
//!
//! 1. `multi_parts` into extra parts per feature; `part_lens` (BP32); per group, the
//!    parts' lengths checked against the layout and their unpacked points summed to
//!    the group's `point_count`; the first GPU point of every feature derived.
//! 2. `pt_anchors_rice` and `pt_deltas_rice` (split-stream Rice, [`crate::rice`]) into
//!    one array of values, of exactly the counts the part lengths give. (A chunk of the
//!    first format-3 maps, whose `pt_anchors` and `pt_deltas` were BP32, has neither
//!    section: refused by [`ChunkV3::parse`].)
//! 3. Per part: unzigzag, prefix sum (`i32`, wrapping) and scale
//!    (`(x as f64 * quantum) as f32`, the OCaml reference's rounding), written straight
//!    into the output with the closing vertex and the break of its layout. Every count
//!    having been checked, the loop has one bounds check per part, none per vertex.

use crate::bp32::{self, unzigzag32};
use crate::rice;
use crate::chunk::Chunk;
use crate::container::{Container, DType};
use crate::{CHUNK_MAGIC, Error, MAX_U16_POINTS};

const GROUP_INTS: usize = 9;

/// The `f32` of a break point (`1e30`, `Map_pack.break`).
pub const BREAK: f32 = 1e30;

/// A group of the `groups` section.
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

/// A v3 chunk, its header and groups checked.
pub struct ChunkV3<'a> {
    groups: &'a [u8],
    part_lens: &'a [u8],
    multi_parts: &'a [u8],
    anchors: &'a [u8],
    deltas: &'a [u8],
    topology: &'a [u8],
    bits: &'a [u8],
    info: &'a [u8],
    ids: &'a [u8],
    points: usize,
    features: usize,
    indices: usize,
    groups_count: usize,
    quantum: f64,
}

fn i32_at(bytes: &[u8], index: usize) -> i64 {
    let at = index * 4;
    i32::from_le_bytes(bytes[at..at + 4].try_into().unwrap()) as i64
}

fn f64_at(bytes: &[u8], index: usize) -> f64 {
    let at = index * 8;
    f64::from_bits(u64::from_le_bytes(bytes[at..at + 8].try_into().unwrap()))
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

impl<'a> ChunkV3<'a> {
    /// Checks the container (magic, version 3, every section present with its type),
    /// the header (finite origin and box, quantum finite and positive, tier an
    /// integer in 0..256) and the groups (sorted by class and bucket, non-negative,
    /// class below 256 and bucket below 16, layout 0 to 2, contiguous ranges, whole
    /// triangles), as `Map_chunk_v3.read_head`.
    pub fn parse(bytes: &'a [u8]) -> Result<Self, Error> {
        let c = Container::parse(bytes, CHUNK_MAGIC, 3)?;
        let chunk = c.section(b"chunk", DType::F64)?;
        if chunk.count != 8 {
            return Err(Error::Container);
        }
        let quantum = f64_at(chunk.bytes, 7);
        if !quantum.is_finite() || quantum <= 0.0 {
            return Err(Error::Container);
        }
        let tier = f64_at(chunk.bytes, 0);
        if !(tier >= 0.0 && tier < 256.0 && tier == (tier as u32) as f64) {
            return Err(Error::Container);
        }
        for i in 1..7 {
            if !f64_at(chunk.bytes, i).is_finite() {
                return Err(Error::Container);
            }
        }
        let groups = c.section(b"groups", DType::I32)?;
        if groups.count % GROUP_INTS != 0 {
            return Err(Error::Container);
        }
        let part_lens = c.section(b"part_lens", DType::U8)?;
        let multi_parts = c.section(b"multi_parts", DType::U8)?;
        let anchors = c.section(b"pt_anchors_rice", DType::U8)?;
        let deltas = c.section(b"pt_deltas_rice", DType::U8)?;
        let topology = c.section(b"tri_topology", DType::U8)?;
        let bits = c.section(b"tri_bits", DType::U8)?;
        let info = c.section(b"feat_info_rle", DType::U8)?;
        let ids = c.section(b"feat_id_delta", DType::U8)?;
        let groups_count = groups.count / GROUP_INTS;
        let (mut features, mut points, mut indices) = (0i64, 0i64, 0i64);
        let mut previous: Option<Group> = None;
        for k in 0..groups_count {
            let g = Self::group_at(groups.bytes, k);
            if g.layout > 2
                || g.cls < 0
                || g.bucket < 0
                || g.cls > 255
                || g.bucket > 15
                || g.point_first < 0
                || g.point_count < 0
                || g.index_first < 0
                || g.index_count < 0
                || g.feature_first < 0
                || g.feature_count < 0
                || g.index_count % 3 != 0
            {
                return Err(Error::Groups);
            }
            if let Some(p) = previous {
                if (p.cls, p.bucket) >= (g.cls, g.bucket) {
                    return Err(Error::Groups);
                }
            }
            if g.point_first != points || g.index_first != indices || g.feature_first != features {
                return Err(Error::Groups);
            }
            // Sums of at most 2^28 i32 values: no overflow in i64.
            points += g.point_count;
            indices += g.index_count;
            features += g.feature_count;
            previous = Some(g);
        }
        if points > i32::MAX as i64 || features > i32::MAX as i64 || indices > crate::chunk::MAX_INDICES as i64 {
            return Err(Error::Groups);
        }
        Ok(Self {
            groups: groups.bytes,
            part_lens: part_lens.bytes,
            multi_parts: multi_parts.bytes,
            anchors: anchors.bytes,
            deltas: deltas.bytes,
            topology: topology.bytes,
            bits: bits.bytes,
            info: info.bytes,
            ids: ids.bytes,
            points: points as usize,
            features: features as usize,
            indices: indices as usize,
            groups_count,
            quantum,
        })
    }

    fn group_at(bytes: &[u8], index: usize) -> Group {
        let g = &bytes[index * GROUP_INTS * 4..(index + 1) * GROUP_INTS * 4];
        let v = |i| i32_at(g, i);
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

    /// The lazy metadata (not read by the decoding): `feat_info_rle` runs summing to
    /// the features, `feat_id_delta` one LEB128 value per feature, both ending
    /// exactly.
    pub fn check_metadata(&self) -> Result<(), Error> {
        let mut total = 0usize;
        for &byte in self.info {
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
            bp32::uleb128(self.ids, &mut at)?;
        }
        if at == self.ids.len() { Ok(()) } else { Err(Error::Mismatch) }
    }

    /// Pass 1: the extra parts of every feature (`extra`), the part lengths
    /// (`part_lens`), checked against the groups; the first unpacked point of every
    /// feature (`feat_point`, little-endian `u32`). The number of parts and of stored
    /// vertices.
    fn topology_pass(&self, feat_point: &mut [u32], part_lens: &mut [u32], extra: &mut [u32]) -> Result<(usize, usize), Error> {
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
    pub fn decode_indices(&self, feat_point: &[u32], out: &mut [u8], walk: &mut [u32], stack: &mut [u32]) -> Result<usize, Error> {
        if feat_point.len() < self.features {
            return Err(Error::Scratch);
        }
        let fp = &feat_point[..self.features];
        // SAFETY: the `u32` slice viewed as its bytes (alignment 1, same memory, same
        // lifetime); the values were stored little-endian.
        let fp = unsafe { core::slice::from_raw_parts(fp.as_ptr() as *const u8, 4 * fp.len()) };
        let chunk = Chunk::from_v3_parts(self.points, self.groups, fp, self.topology, self.bits)?;
        chunk.decode_bytes(out, walk, stack)
    }
}
