//! Parser and unpacker for map chunk format v3.

use crate::bp32::{self, unzigzag32};
use crate::chunk::Chunk;
use crate::container::{Container, DType};
use crate::{Error, CHUNK_MAGIC, MAX_U16_POINTS};

const GROUP_INTS: usize = 9;

#[derive(Clone, Copy, Debug, Default)]
pub struct Group {
    pub cls: i64,
    pub bucket: i64,
    pub layout: u32,
    pub point_first: i64,
    pub point_count: i64,
    pub index_first: i64,
    pub index_count: i64,
    pub feature_first: i64,
    pub feature_count: i64,
}

pub struct ChunkV3<'a> {
    groups: &'a [u8],
    part_lens: &'a [u8],
    multi_parts: &'a [u8],
    anchors: &'a [u8],
    deltas: &'a [u8],
    topology: &'a [u8],
    bits: &'a [u8],
    points: usize,
    features: usize,
    parts: usize,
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

fn validate_rle(bytes: &[u8], count: usize) -> Result<(), Error> {
    let mut total = 0usize;
    for &byte in bytes {
        if byte >> 5 > 7 {
            return Err(Error::Container);
        }
        total = total.checked_add((byte & 31) as usize + 1).ok_or(Error::Container)?;
        if total > count {
            return Err(Error::Mismatch);
        }
    }
    if total != count { Err(Error::Mismatch) } else { Ok(()) }
}

fn validate_ids(bytes: &[u8], count: usize) -> Result<(), Error> {
    let mut at = 0usize;
    for _ in 0..count {
        let _ = bp32::uleb128(bytes, &mut at)?;
    }
    if at == bytes.len() { Ok(()) } else { Err(Error::Mismatch) }
}

impl<'a> ChunkV3<'a> {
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
        for i in 1..7 {
            if !f64_at(chunk.bytes, i).is_finite() {
                return Err(Error::Container);
            }
        }
        let groups = c.section(b"groups", DType::I32)?;
        if groups.count % GROUP_INTS != 0 {
            return Err(Error::Container);
        }
        let topology = c.section(b"tri_topology", DType::U8)?;
        let bits = c.section(b"tri_bits", DType::U8)?;
        let part_lens = c.section(b"part_lens", DType::U8)?;
        let multi_parts = c.section(b"multi_parts", DType::U8)?;
        let anchors = c.section(b"pt_anchors", DType::U8)?;
        let deltas = c.section(b"pt_deltas", DType::U8)?;
        let info = c.section(b"feat_info_rle", DType::U8)?;
        let ids = c.section(b"feat_id_delta", DType::U8)?;
        let groups_count = groups.count / GROUP_INTS;
        let mut features = 0usize;
        let mut points = 0usize;
        let mut indices = 0usize;
        let mut parts = 0usize;
        let mut previous: Option<Group> = None;
        for k in 0..groups_count {
            let g = Self::group_at(groups.bytes, k);
            if g.layout > 2 || g.cls < 0 || g.bucket < 0 || g.point_first < 0 || g.point_count < 0
                || g.index_first < 0 || g.index_count < 0 || g.feature_first < 0 || g.feature_count < 0
            {
                return Err(Error::Groups);
            }
            if g.index_count % 3 != 0 {
                return Err(Error::Groups);
            }
            if let Some(p) = previous {
                if (p.cls, p.bucket) >= (g.cls, g.bucket) {
                    return Err(Error::Groups);
                }
            }
            if g.point_first != points as i64
                || g.index_first != indices as i64
                || g.feature_first != features as i64
            {
                return Err(Error::Groups);
            }
            points = points.checked_add(g.point_count as usize).ok_or(Error::Groups)?;
            indices = indices.checked_add(g.index_count as usize).ok_or(Error::Groups)?;
            features = features.checked_add(g.feature_count as usize).ok_or(Error::Groups)?;
            parts = parts.checked_add(g.feature_count as usize).ok_or(Error::Groups)?;
            previous = Some(g);
        }
        if points > (i32::MAX as usize) || indices > (1 << 30) - 1 {
            return Err(Error::Groups);
        }
        validate_rle(info.bytes, features)?;
        validate_ids(ids.bytes, features)?;
        Ok(Self {
            groups: groups.bytes,
            part_lens: part_lens.bytes,
            multi_parts: multi_parts.bytes,
            anchors: anchors.bytes,
            deltas: deltas.bytes,
            topology: topology.bytes,
            bits: bits.bytes,
            points,
            features,
            parts,
            indices,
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

    pub fn points(&self) -> usize { self.points }
    pub fn feature_count(&self) -> usize { self.features }
    pub fn index_count(&self) -> usize { self.indices }
    pub fn index_bytes(&self) -> usize { if self.points > MAX_U16_POINTS { 4 } else { 2 } }
    pub fn group_count(&self) -> usize { self.groups_count }
    pub fn group(&self, index: usize) -> Group { Self::group_at(self.groups, index) }

    /// Unpacks v3 points and derives the v2 feature-point table.
    pub fn decode_points(
        &self,
        out: &mut [f32],
        feature_points: &mut [u32],
        part_lens: &mut [u32],
        extra_parts: &mut [u32],
        values: &mut [u32],
    ) -> Result<usize, Error> {
        if out.len() < self.points * 2
            || feature_points.len() < self.features
            || extra_parts.len() < self.features
            || part_lens.len() < self.parts
            || values.len() < self.points * 2
        {
            return Err(Error::Output);
        }
        extra_parts[..self.features].fill(0);
        let mut at = 0usize;
        let mut previous = 0usize;
        let mut first_entry = true;
        while at < self.multi_parts.len() {
            let delta_feature = bp32::uleb128(self.multi_parts, &mut at)? as usize;
            let extra = bp32::uleb128(self.multi_parts, &mut at)?;
            if extra == 0 || (!first_entry && delta_feature == 0) {
                return Err(Error::Groups);
            }
            let feature = previous.checked_add(delta_feature).ok_or(Error::Groups)?;
            if feature >= self.features {
                return Err(Error::Groups);
            }
            extra_parts[feature] = extra as u32;
            previous = feature;
            first_entry = false;
        }
        let total_parts = self.parts + extra_parts[..self.features].iter().map(|&x| x as usize).sum::<usize>();
        if total_parts > part_lens.len() {
            return Err(Error::Groups);
        }
        bp32::decode(self.part_lens, total_parts, part_lens)?;
        let stored: usize = part_lens[..total_parts].iter().map(|&x| x as usize).sum();
        if stored < self.features {
            return Err(Error::Groups);
        }
        let anchor_count = self.features.checked_mul(2).ok_or(Error::Groups)?;
        bp32::decode(self.anchors, anchor_count, values)?;
        let mut delta_count = stored - self.features;
        delta_count = delta_count.checked_mul(2).ok_or(Error::Groups)?;
        bp32::decode(
            self.deltas,
            delta_count,
            &mut values[anchor_count..anchor_count + delta_count],
        )?;
        let mut anchor = 0usize;
        let mut delta = anchor_count;
        let mut part = 0usize;
        let mut point = 0usize;
        for k in 0..self.groups_count {
            let g = self.group(k);
            let mut cursor_x = 0i64;
            let mut cursor_y = 0i64;
            for f in 0..g.feature_count as usize {
                let feature = g.feature_first as usize + f;
                let ax = unzigzag32(values[anchor]) as i64;
                let ay = unzigzag32(values[anchor + 1]) as i64;
                anchor += 2;
                cursor_x += ax;
                cursor_y += ay;
                feature_points[feature] = point as u32;
                let nparts = 1 + extra_parts[feature] as usize;
                for p in 0..nparts {
                    let length = part_lens[part + p] as usize;
                    if length < if g.layout == 0 || g.layout == 2 { 3 } else { 2 } {
                        return Err(Error::Range);
                    }
                    for vertex in 0..length {
                        if vertex > 0 || p > 0 {
                            let dx = unzigzag32(values[delta]) as i64;
                            let dy = unzigzag32(values[delta + 1]) as i64;
                            delta += 2;
                            cursor_x += dx;
                            cursor_y += dy;
                        }
                        if point >= self.points {
                            return Err(Error::Range);
                        }
                        let x = cursor_x as f64 * self.quantum;
                        let y = cursor_y as f64 * self.quantum;
                        out[2 * point] = x as f32;
                        out[2 * point + 1] = y as f32;
                        point += 1;
                    }
                    if g.layout == 2 {
                        if point >= self.points { return Err(Error::Range); }
                        let start = point - length;
                        out[2 * point] = out[2 * start];
                        out[2 * point + 1] = out[2 * start + 1];
                        point += 1;
                    }
                    if g.layout != 0 {
                        if point >= self.points { return Err(Error::Range); }
                        out[2 * point] = f32::from_bits(0x7149_f2ca);
                        out[2 * point + 1] = out[2 * point];
                        point += 1;
                    }
                }
                part += nparts;
            }
        }
        if anchor != anchor_count || delta != anchor_count + delta_count || point != self.points {
            return Err(Error::Mismatch);
        }
        Ok(point)
    }

    /// Decodes v3 triangles after point metadata has been derived.
    pub fn decode_indices(
        &self,
        feature_points: &[u32],
        groups_scratch: &mut [u8],
        feature_scratch: &mut [u8],
        out: &mut [u8],
        walk: &mut [u32],
        stack: &mut [u32],
    ) -> Result<usize, Error> {
        if feature_points.len() < self.features
            || feature_scratch.len() < self.features * 4
            || groups_scratch.len() < self.groups_count * 8 * 4
        {
            return Err(Error::Scratch);
        }
        for k in 0..self.groups_count {
            let src = self.group(k);
            let dst = &mut groups_scratch[k * 32..(k + 1) * 32];
            for (i, value) in [
                src.cls, src.bucket, src.point_first, src.point_count, src.index_first,
                src.index_count, src.feature_first, src.feature_count,
            ].iter().enumerate()
            {
                dst[i * 4..i * 4 + 4].copy_from_slice(&(*value as i32).to_le_bytes());
            }
        }
        for (i, value) in feature_points[..self.features].iter().enumerate() {
            feature_scratch[i * 4..i * 4 + 4].copy_from_slice(&value.to_le_bytes());
        }
        let chunk = Chunk::from_parts(
            self.points,
            &groups_scratch[..self.groups_count * 32],
            &feature_scratch[..self.features * 4],
            self.topology,
            self.bits,
        )?;
        chunk.decode_bytes(out, walk, stack)
    }
}
