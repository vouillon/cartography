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
//! The chunk (§4.1, the compact layout of 2026-12-08): magic `OSMCHUNK`, version 4 or 5
//! (`u32`), the header (8 `f64`), the groups (uleb128 count, then per group: class
//! uleb128, `bucket | layout << 4` in a byte, point, index and feature counts uleb128;
//! the `*_first` fields are their running sums), the byte lengths of the six or seven prefix
//! sections (uleb128), then `part_lens`, `multi_parts`, `pt_anchors_rice`,
//! `pt_deltas_rice`, `tri_topology` and `tri_bits`, plus packed route membership
//! in version 5, unpadded: the geometry prefix,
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
/// Version with a seventh section: two route membership bits per feature.
pub const ROUTE_VERSION: u32 = 5;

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
    routes: &'a [u8],
    tail: &'a [u8],
    prefix: usize,
    points: usize,
    features: usize,
    indices: usize,
    groups_count: usize,
    tier: u32,
    origin_x: f64,
    origin_y: f64,
    quantum: f64,
}

/// Renderer-ready auxiliary buffers populated alongside unpacked points by
/// [`ChunkV3::decode_points_ex`].
pub struct PointsAux<'o> {
    /// Draw ranges [membership, group index, first point, point count].
    pub route_ranges: &'o mut [u32],
    /// Road class mask and output point counts per group (zero if unchanged).
    pub smoothing: Option<(&'o [u32; 8], &'o mut [u32; MAX_GROUPS])>,
    /// Per-group tight bounding boxes: `[min_x, min_y, max_x, max_y]` (4 `f32` per group).
    pub group_boxes: &'o mut [f32],
    /// Per-group shift into `distances` (`i32::MIN` when the group is not dashed).
    pub group_dist_shifts: &'o mut [i32],
    /// Per-group `(slice_first, slice_count)` into `offset_slices` (2 `u32` per group).
    pub group_offset_ranges: &'o mut [u32],
    /// Bitset of dashed `(cls << 4) | bucket` keys (4,096 bits).
    pub dashed_mask: &'o [u32; 128],
    /// Bitset of offset-stroke `(cls << 4) | bucket` keys (4,096 bits).
    pub offset_mask: &'o [u32; 128],
    /// Packed `(s, total_len)` pairs for dashed groups (2 `f32` per point).
    pub distances: &'o mut [f32],
    /// Packed `[P_prev, P_0..P_0, P_next]` points for closed offset rings (2 `f32` per point).
    pub offset_points: &'o mut [f32],
    /// Slice descriptors `[wrapped, first, count, orig_first]` (4 `u32` per slice).
    pub offset_slices: &'o mut [u32],
}

/// Counts of outputs written by [`ChunkV3::decode_points_ex`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct AuxCounts {
    /// Number of marked line draw ranges.
    pub route_count: usize,
    /// Unpacked points written to `out`.
    pub points: usize,
    /// Distance texels written to `distances`.
    pub dist_points: usize,
    /// Wrapped closed-ring points written to `offset_points`.
    pub offset_points: usize,
    /// Offset slice descriptors written to `offset_slices`.
    pub offset_slices: usize,
}

/// Exact `f64` square root in `no_std`: `std` natively, hardware `f64x2.sqrt`
/// on `wasm32+simd128`, Newton-Raphson fallback on scalar `wasm32`.
#[inline(always)]
pub(crate) fn sqrt_f64(x: f64) -> f64 {
    #[cfg(not(target_arch = "wasm32"))]
    {
        x.sqrt()
    }
    #[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
    {
        use core::arch::wasm32::{f64x2_extract_lane, f64x2_splat, f64x2_sqrt};
        f64x2_extract_lane::<0>(f64x2_sqrt(f64x2_splat(x)))
    }
    #[cfg(all(target_arch = "wasm32", not(target_feature = "simd128")))]
    {
        if x <= 0.0 || !x.is_finite() {
            return if x == 0.0 { 0.0 } else { f64::NAN };
        }
        let mut g = f64::from_bits((x.to_bits() >> 1) + (0x3ff0_0000_0000_0000 >> 1));
        for _ in 0..6 {
            g = 0.5 * (g + x / g);
        }
        g
    }
}

/// Interleaved (distance, total length) pairs for a single stroke without breaks.
pub(crate) fn arc_lengths(xy: &[f32], dst: &mut [f32]) {
    let mut length = 0.0;
    dst[0] = 0.0;
    for i in (2..xy.len()).step_by(2) {
        let dx = xy[i] as f64 - xy[i - 2] as f64;
        let dy = xy[i + 1] as f64 - xy[i - 1] as f64;
        length += sqrt_f64(dx * dx + dy * dy);
        dst[i] = length as f32;
    }
    for total in dst.iter_mut().skip(1).step_by(2) {
        *total = length as f32;
    }
}

#[inline(always)]
fn route_flags(routes: &[u8], f: usize) -> u32 {
    ((routes[f / 4] >> (2 * (f % 4))) & 3) as u32
}

#[inline(always)]
fn mask_has(mask: &[u32; 128], cls: i64, bucket: i64) -> bool {
    let key = ((cls as usize) << 4) | (bucket as usize);
    ((mask[key >> 5] >> (key & 31)) & 1) != 0
}

/// Unpacks `nd` delta vertices (`2 * nd` zigzagged `u32`s in `src`) into `dst`
/// (`2 * nd` `f32`s), updating running `(x, y)` and bounding box `(min_x..max_y)`.
/// On `wasm32+simd128`, processes 2 vertices per iteration with exact `f64x2` scaling
/// (`(v as f64 * q) as f32`, bit-for-bit identical to scalar) and branchless `f32x4` min/max.
#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
#[inline(always)]
fn unpack_deltas_bbox(
    src: &[u32],
    dst: &mut [f32],
    x: &mut i32,
    y: &mut i32,
    q: f64,
    min_x: &mut f32,
    min_y: &mut f32,
    max_x: &mut f32,
    max_y: &mut f32,
) {
    use core::arch::wasm32::*;
    let pairs = dst.len() / 4;
    if pairs > 0 {
        let zero = i32x4_splat(0);
        let one = u32x4_splat(1);
        let qv = f64x2_splat(q);
        let mut acc = i32x4(*x, *y, *x, *y);
        let mut vmin = f32x4(*min_x, *min_y, *min_x, *min_y);
        let mut vmax = f32x4(*max_x, *max_y, *max_x, *max_y);
        let sp = src.as_ptr();
        let dp = dst.as_mut_ptr();
        for i in 0..pairs {
            // SAFETY: `i < pairs` implies `4 * i + 4 <= dst.len() == src.len()`.
            unsafe {
                let z = v128_load(sp.add(4 * i) as *const v128);
                let d = v128_xor(u32x4_shr(z, 1), i32x4_neg(v128_and(z, one)));
                let d_shift = i32x4_shuffle::<4, 4, 0, 1>(d, zero);
                let p = i32x4_add(acc, i32x4_add(d, d_shift));
                acc = i32x4_shuffle::<2, 3, 2, 3>(p, p);
                let f_lo = f32x4_demote_f64x2_zero(f64x2_mul(f64x2_convert_low_i32x4(p), qv));
                let p_hi = i32x4_shuffle::<2, 3, 2, 3>(p, p);
                let f_hi = f32x4_demote_f64x2_zero(f64x2_mul(f64x2_convert_low_i32x4(p_hi), qv));
                let fv = i32x4_shuffle::<0, 1, 4, 5>(f_lo, f_hi);
                v128_store(dp.add(4 * i) as *mut v128, fv);
                vmin = f32x4_min(vmin, fv);
                vmax = f32x4_max(vmax, fv);
            }
        }
        *x = i32x4_extract_lane::<2>(acc);
        *y = i32x4_extract_lane::<3>(acc);
        let lx = f32x4_extract_lane::<0>(vmin);
        let ly = f32x4_extract_lane::<1>(vmin);
        let rx = f32x4_extract_lane::<2>(vmin);
        let ry = f32x4_extract_lane::<3>(vmin);
        *min_x = if lx < rx { lx } else { rx };
        *min_y = if ly < ry { ly } else { ry };
        let lx = f32x4_extract_lane::<0>(vmax);
        let ly = f32x4_extract_lane::<1>(vmax);
        let rx = f32x4_extract_lane::<2>(vmax);
        let ry = f32x4_extract_lane::<3>(vmax);
        *max_x = if lx > rx { lx } else { rx };
        *max_y = if ly > ry { ly } else { ry };
    }
    let tail = 4 * pairs;
    if tail < dst.len() {
        *x = x.wrapping_add(unzigzag32(src[tail]));
        *y = y.wrapping_add(unzigzag32(src[tail + 1]));
        let fx = (*x as f64 * q) as f32;
        let fy = (*y as f64 * q) as f32;
        dst[tail] = fx;
        dst[tail + 1] = fy;
        if fx < *min_x {
            *min_x = fx;
        }
        if fx > *max_x {
            *max_x = fx;
        }
        if fy < *min_y {
            *min_y = fy;
        }
        if fy > *max_y {
            *max_y = fy;
        }
    }
}

#[cfg(not(all(target_arch = "wasm32", target_feature = "simd128")))]
#[inline(always)]
fn unpack_deltas_bbox(
    src: &[u32],
    dst: &mut [f32],
    x: &mut i32,
    y: &mut i32,
    q: f64,
    min_x: &mut f32,
    min_y: &mut f32,
    max_x: &mut f32,
    max_y: &mut f32,
) {
    let mut lx = *x;
    let mut ly = *y;
    let mut x0 = *min_x;
    let mut y0 = *min_y;
    let mut x1 = *max_x;
    let mut y1 = *max_y;
    for (v, s) in dst.chunks_exact_mut(2).zip(src.chunks_exact(2)) {
        lx = lx.wrapping_add(unzigzag32(s[0]));
        ly = ly.wrapping_add(unzigzag32(s[1]));
        let fx = (lx as f64 * q) as f32;
        let fy = (ly as f64 * q) as f32;
        v[0] = fx;
        v[1] = fy;
        if fx < x0 {
            x0 = fx;
        }
        if fx > x1 {
            x1 = fx;
        }
        if fy < y0 {
            y0 = fy;
        }
        if fy > y1 {
            y1 = fy;
        }
    }
    *x = lx;
    *y = ly;
    *min_x = x0;
    *min_y = y0;
    *max_x = x1;
    *max_y = y1;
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
    /// version 4 or 5, the header (finite origin and box, quantum finite and positive, tier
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
        let version = u32::from_le_bytes(bytes[8..12].try_into().unwrap());
        if !matches!(version, VERSION | ROUTE_VERSION) || bytes.len() < HEADER_LEN {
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
        let origin_x = f64_at(bytes, 1);
        let origin_y = f64_at(bytes, 2);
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
        let route_len = if version == ROUTE_VERSION {
            let n = count(bytes, &mut at)? as usize;
            if n == 0 || n != (features as usize).div_ceil(4) {
                return Err(Error::Groups);
            }
            n
        } else {
            0
        };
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
        let routes = bytes[at..].get(..route_len).ok_or(Error::Container)?;
        at += route_len;
        if !routes.is_empty() {
            if (features % 4 != 0) && routes[route_len - 1] >> (2 * (features % 4)) != 0 {
                return Err(Error::Groups);
            }
            for k in 0..groups_count {
                let g = Self::group_at(groups, k);
                if (g.layout != 1 || g.index_count != 0)
                    && (g.feature_first..g.feature_first + g.feature_count)
                        .any(|f| route_flags(routes, f as usize) != 0)
                {
                    return Err(Error::Groups);
                }
            }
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
            routes,
            tail: &bytes[at..],
            prefix: at,
            points: points as usize,
            features: features as usize,
            indices: indices as usize,
            groups_count,
            tier: tier as u32,
            origin_x,
            origin_y,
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

    /// The six common sections of the geometry prefix, in order: `part_lens`, `multi_parts`,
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
    /// The tier of this chunk (`0..256`).
    pub fn tier(&self) -> u32 {
        self.tier
    }
    /// The chunk's X origin (Mercator metres in the map frame).
    pub fn origin_x(&self) -> f64 {
        self.origin_x
    }
    /// The chunk's Y origin (Mercator metres in the map frame).
    pub fn origin_y(&self) -> f64 {
        self.origin_y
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

    /// Unpacks the points into `out` as [`Self::decode_points`] and, in the same pass,
    /// populates renderer-ready auxiliary outputs in `aux`: per-group tight bounding
    /// boxes, dashed polyline arc lengths (`Dash.arc_lengths`), and wrapped closed
    /// offset rings (`[P_prev, P_0..P_0, P_next]`).
    #[allow(clippy::too_many_arguments)]
    pub fn decode_points_ex(
        &self,
        out: &mut [f32],
        feat_point: &mut [u32],
        part_lens: &mut [u32],
        extra: &mut [u32],
        values: &mut [u32],
        quot: &mut [u8],
        escm: &mut [u32],
        aux: &mut PointsAux<'_>,
    ) -> Result<AuxCounts, Error> {
        if out.len() < 2 * self.points {
            return Err(Error::Output);
        }
        if aux.group_boxes.len() < 4 * self.groups_count
            || aux.group_dist_shifts.len() < self.groups_count
            || aux.group_offset_ranges.len() < 2 * self.groups_count
            || aux.distances.len() < 2 * self.points
        {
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
        let mut appended = self.points;
        let mut point = 0usize;
        let mut d = 0usize;
        let mut part = 0usize;
        let mut dist_pos = 0usize;
        let mut off_pos = 0usize;
        let mut slice_count = 0usize;
        let mut route_count = 0usize;
        for k in 0..self.groups_count {
            let g = self.group(k);
            let layout = g.layout;
            let smooth = layout == 1
                && g.index_count == 0
                && aux.smoothing.as_ref().is_some_and(|(roads, _)| {
                    let cls = g.cls as usize;
                    roads[cls / 32] & (1 << (cls % 32)) != 0
                });
            let first = if smooth { appended } else { point };
            // One-way bit (Map_manifest.oneway): arrows on short subdivisions
            // use the same arc length texture as dashes.
            // The marked hiking layer is dashed even on solid roads.
            let has_routes = !self.routes.is_empty() && layout == 1;
            let hiking = has_routes
                && (g.feature_first..g.feature_first + g.feature_count)
                    .any(|f| route_flags(self.routes, f as usize) & 2 != 0);
            let needs_distances = g.point_count > 0
                && (hiking
                    || mask_has(aux.dashed_mask, g.cls, g.bucket)
                    || (smooth && g.bucket & 4 != 0));
            let is_offset = g.point_count > 3 && mask_has(aux.offset_mask, g.cls, g.bucket);
            if needs_distances {
                aux.group_dist_shifts[k] = (dist_pos as i32).wrapping_sub(first as i32);
            } else {
                aux.group_dist_shifts[k] = i32::MIN;
            }
            let slice_start = slice_count;
            let mut has_closed = false;
            let mut open_run: Option<(usize, usize)> = None;
            let mut min_x = f32::INFINITY;
            let mut min_y = f32::INFINITY;
            let mut max_x = f32::NEG_INFINITY;
            let mut max_y = f32::NEG_INFINITY;
            let (mut ax, mut ay) = (0i32, 0i32);
            let f0 = g.feature_first as usize;
            for f in f0..f0 + g.feature_count as usize {
                let start = if smooth { appended } else { point };
                ax = ax.wrapping_add(unzigzag32(anchors[2 * f]));
                ay = ay.wrapping_add(unzigzag32(anchors[2 * f + 1]));
                let (mut x, mut y) = (ax, ay);
                for p in 0..=extra[f] as usize {
                    let l = part_lens[part + p] as usize;
                    let nd = if p == 0 { l - 1 } else { l };
                    let src = &deltas[d..d + 2 * nd];
                    d += 2 * nd;
                    let total = l + layout_extra(layout);
                    let part_point_first = point;
                    let dst = &mut out[2 * point..2 * (point + total)];
                    point += total;
                    let (verts, tail) = dst.split_at_mut(2 * l);
                    let rest = if p == 0 {
                        let fx = scale(x);
                        let fy = scale(y);
                        verts[0] = fx;
                        verts[1] = fy;
                        if fx < min_x {
                            min_x = fx;
                        }
                        if fx > max_x {
                            max_x = fx;
                        }
                        if fy < min_y {
                            min_y = fy;
                        }
                        if fy > max_y {
                            max_y = fy;
                        }
                        &mut verts[2..]
                    } else {
                        &mut verts[..]
                    };
                    unpack_deltas_bbox(
                        src, rest, &mut x, &mut y, q, &mut min_x, &mut min_y, &mut max_x,
                        &mut max_y,
                    );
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
                    // Append road groups, leaving the source point numbering
                    // untouched for polygon indices. All derived stroke data
                    // below must refer to the same subdivided centre line.
                    let (part_point_first, l) = if smooth {
                        let (src, dst) = out.split_at_mut(2 * appended);
                        if (dst.len() / 2).saturating_sub(2) / crate::smooth::MAX_SEGMENTS < l - 1 {
                            return Err(Error::Output);
                        }
                        let n =
                            crate::smooth::line(&src[2 * part_point_first..2 * (point - 1)], dst);
                        dst[2 * n..2 * n + 2].fill(BREAK);
                        for xy in dst[..2 * n].chunks_exact(2) {
                            min_x = min_x.min(xy[0]);
                            min_y = min_y.min(xy[1]);
                            max_x = max_x.max(xy[0]);
                            max_y = max_y.max(xy[1]);
                        }
                        let start = appended;
                        appended += n + 1;
                        (start, n)
                    } else {
                        (part_point_first, l)
                    };
                    if needs_distances {
                        if aux.distances.len() / 2 < dist_pos + l + layout_extra(layout) {
                            return Err(Error::Output);
                        }
                        // Closed layouts already have the first vertex repeated.
                        let n = l + usize::from(layout == 2);
                        arc_lengths(
                            &out[2 * part_point_first..2 * (part_point_first + n)],
                            &mut aux.distances[2 * dist_pos..2 * (dist_pos + n)],
                        );
                        dist_pos += n;
                        if layout == 1 || layout == 2 {
                            aux.distances[2 * dist_pos] = 0.0;
                            aux.distances[2 * dist_pos + 1] = 0.0;
                            dist_pos += 1;
                        }
                    }
                    if is_offset {
                        let s0 = part_point_first;
                        let s1 = if layout == 2 { s0 + l } else { s0 + l - 1 };
                        let x0 = out[2 * s0];
                        let y0 = out[2 * s0 + 1];
                        let x1 = out[2 * s1];
                        let y1 = out[2 * s1 + 1];
                        let mut closed_pair = None;
                        if s1 - s0 >= 3 && x0 == x1 && y0 == y1 {
                            let mut prev = None;
                            let mut j = s1 - 1;
                            while j > s0 {
                                if out[2 * j] != x0 || out[2 * j + 1] != y0 {
                                    prev = Some(j);
                                    break;
                                }
                                j -= 1;
                            }
                            let mut next = None;
                            let mut j = s0 + 1;
                            while j < s1 {
                                if out[2 * j] != x0 || out[2 * j + 1] != y0 {
                                    next = Some(j);
                                    break;
                                }
                                j += 1;
                            }
                            if let (Some(pr), Some(nx)) = (prev, next) {
                                closed_pair = Some((pr, nx));
                            }
                        }
                        if let Some((prev, next)) = closed_pair {
                            if let Some((a0, a1)) = open_run.take() {
                                if 4 * (slice_count + 1) > aux.offset_slices.len() {
                                    return Err(Error::Output);
                                }
                                aux.offset_slices[4 * slice_count] = 0;
                                aux.offset_slices[4 * slice_count + 1] = a0 as u32;
                                aux.offset_slices[4 * slice_count + 2] = (a1 - a0 + 1) as u32;
                                aux.offset_slices[4 * slice_count + 3] = a0 as u32;
                                slice_count += 1;
                            }
                            let ring_len = s1 - s0 + 1;
                            if 2 * (off_pos + ring_len + 2) > aux.offset_points.len()
                                || 4 * (slice_count + 1) > aux.offset_slices.len()
                            {
                                return Err(Error::Output);
                            }
                            aux.offset_points[2 * off_pos] = out[2 * prev];
                            aux.offset_points[2 * off_pos + 1] = out[2 * prev + 1];
                            aux.offset_points[2 * (off_pos + 1)..2 * (off_pos + 1 + ring_len)]
                                .copy_from_slice(&out[2 * s0..2 * (s1 + 1)]);
                            aux.offset_points[2 * (off_pos + 1 + ring_len)] = out[2 * next];
                            aux.offset_points[2 * (off_pos + 1 + ring_len) + 1] = out[2 * next + 1];
                            aux.offset_slices[4 * slice_count] = 1;
                            aux.offset_slices[4 * slice_count + 1] = (off_pos + 1) as u32;
                            aux.offset_slices[4 * slice_count + 2] = ring_len as u32;
                            aux.offset_slices[4 * slice_count + 3] = s0 as u32;
                            off_pos += ring_len + 2;
                            slice_count += 1;
                            has_closed = true;
                        } else if s1 > s0 {
                            open_run = match open_run {
                                None => Some((s0, s1)),
                                Some((a0, _)) => Some((a0, s1)),
                            };
                        }
                    }
                }
                if has_routes {
                    let flags = route_flags(self.routes, f);
                    if flags != 0 {
                        let end = if smooth { appended } else { point };
                        let range = aux
                            .route_ranges
                            .get_mut(4 * route_count..4 * route_count + 4)
                            .ok_or(Error::Output)?;
                        range.copy_from_slice(&[
                            flags,
                            k as u32,
                            start as u32,
                            (end - start) as u32,
                        ]);
                        route_count += 1;
                    }
                }
                part += 1 + extra[f] as usize;
            }
            if let Some((_, counts)) = &mut aux.smoothing {
                counts[k] = if smooth { (appended - first) as u32 } else { 0 };
            }
            aux.group_boxes[4 * k] = min_x;
            aux.group_boxes[4 * k + 1] = min_y;
            aux.group_boxes[4 * k + 2] = max_x;
            aux.group_boxes[4 * k + 3] = max_y;
            if is_offset && has_closed {
                if let Some((a0, a1)) = open_run {
                    if 4 * (slice_count + 1) > aux.offset_slices.len() {
                        return Err(Error::Output);
                    }
                    aux.offset_slices[4 * slice_count] = 0;
                    aux.offset_slices[4 * slice_count + 1] = a0 as u32;
                    aux.offset_slices[4 * slice_count + 2] = (a1 - a0 + 1) as u32;
                    aux.offset_slices[4 * slice_count + 3] = a0 as u32;
                    slice_count += 1;
                }
                aux.group_offset_ranges[2 * k] = slice_start as u32;
                aux.group_offset_ranges[2 * k + 1] = (slice_count - slice_start) as u32;
            } else {
                aux.group_offset_ranges[2 * k] = 0;
                aux.group_offset_ranges[2 * k + 1] = 0;
            }
        }
        debug_assert!(point == self.points && d == nv - na);
        Ok(AuxCounts {
            route_count,
            points: appended,
            dist_points: dist_pos,
            offset_points: off_pos,
            offset_slices: slice_count,
        })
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
