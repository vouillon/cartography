//! The sections of a map chunk (`osm/render/format/map_chunk.mli`) the
//! decoder reads, and the checks it relies on.
//!
//! A chunk is a [`Container`] with magic `"OSMCHUNK"`, version 1. Sections
//! used here:
//!
//! ```text
//! name          type  elements
//! points        f32   2 per point (only their number is used)
//! groups        i32   10 per group: cls, bucket, point_first, point_count,
//!                     index_first, index_count, ring_first, ring_count,
//!                     feature_first, feature_count
//! feat_point    i32   1 per feature: its first point
//! tri_topology  u8    the walks of the features (varints)
//! tri_bits      u8    two bits per triangle
//! indices       u16/u32 (optional): only its length is checked
//! ring_first    i32   (optional, with ring_count): only their lengths
//! ```
//!
//! [`Chunk::parse`] makes the checks of `Map_chunk.check` about these
//! sections, so that a chunk the OCaml reader rejects is rejected here too:
//! groups sorted by `(cls, bucket)` and unique, non-negative classes, buckets
//! and counts, point, index, ring and feature ranges contiguous in group
//! order and covering their sections exactly, `index_count` a multiple of 3,
//! every feature's points within its group's. It does not look at the
//! points' values (rings touching break points), nor at `feat_info`,
//! `feat_id`, or the values of `indices` (the decoded indices are checked
//! against the number of points as they are written: they are within their
//! feature's points by construction). The decoder ([`crate::decode`]) also
//! makes every check `Tri_codec.decode_ints` makes.

use crate::container::{Container, DType, Section};
use crate::decode::{self, Index};
use crate::{CHUNK_MAGIC, CHUNK_VERSION, Error, MAX_U16_POINTS};

/// Values per group in the `groups` section.
pub const GROUP_INTS: usize = 10;

/// At most this many indices (`2^30 - 1`): the decoder's stack packs an
/// index position and two bits in a `u32`.
pub const MAX_INDICES: usize = (1 << 30) - 1;

/// A group of the `groups` section, as `i64` (sums of the `i32` fields
/// cannot overflow).
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Group {
    /// Class.
    pub cls: i64,
    /// Layering bucket.
    pub bucket: i64,
    /// First point.
    pub point_first: i64,
    /// Points.
    pub point_count: i64,
    /// First index.
    pub index_first: i64,
    /// Indices (3 per triangle).
    pub index_count: i64,
    /// First ring.
    pub ring_first: i64,
    /// Rings.
    pub ring_count: i64,
    /// First feature.
    pub feature_first: i64,
    /// Features.
    pub feature_count: i64,
}

/// The coded triangles of a chunk and what decoding them needs, checked.
#[derive(Clone, Copy, Debug)]
pub struct Chunk<'a> {
    points: usize,
    groups: &'a [u8],
    feat_point: &'a [u8],
    pub(crate) topology: &'a [u8],
    pub(crate) bits: &'a [u8],
    index_count: usize,
}

fn i32_at(b: &[u8], i: usize) -> i64 {
    let mut a = [0u8; 4];
    a.copy_from_slice(&b[4 * i..4 * i + 4]);
    i32::from_le_bytes(a) as i64
}

fn optional<'a>(c: &Container<'a>, name: &[u8], dtype: DType) -> Result<Option<Section<'a>>, Error> {
    match c.find(name) {
        None => Ok(None),
        Some(s) if s.dtype == dtype => Ok(Some(s)),
        Some(_) => Err(Error::Container),
    }
}

impl<'a> Chunk<'a> {
    /// Checks a chunk (the whole container) and finds its coded triangles.
    /// [`Error::NoCoded`] if it has none.
    pub fn parse(bytes: &'a [u8]) -> Result<Chunk<'a>, Error> {
        let c = Container::parse(bytes, CHUNK_MAGIC, CHUNK_VERSION)?;
        let (topology, bits) = match (c.find(b"tri_topology"), c.find(b"tri_bits")) {
            (None, None) => return Err(Error::NoCoded),
            (Some(t), Some(b)) if t.dtype == DType::U8 && b.dtype == DType::U8 => (t.bytes, b.bytes),
            _ => return Err(Error::Container),
        };
        let points = c.section(b"points", DType::F32)?;
        let groups = c.section(b"groups", DType::I32)?;
        let feat_point = c.section(b"feat_point", DType::I32)?;
        if points.count % 2 != 0 || groups.count % GROUP_INTS != 0 {
            return Err(Error::Container);
        }
        let indices = match c.find(b"indices") {
            None => None,
            Some(s) if s.dtype == DType::U16 || s.dtype == DType::U32 => Some(s),
            Some(_) => return Err(Error::Container),
        };
        let ring_first = optional(&c, b"ring_first", DType::I32)?;
        let ring_count = optional(&c, b"ring_count", DType::I32)?;
        let nr = ring_first.map_or(0, |s| s.count);
        if ring_count.map_or(0, |s| s.count) != nr {
            return Err(Error::Container);
        }
        let mut chunk = Chunk {
            points: points.count / 2,
            groups: groups.bytes,
            feat_point: feat_point.bytes,
            topology,
            bits,
            index_count: 0,
        };
        chunk.check(indices, nr as i64)?;
        Ok(chunk)
    }

    /// Checks the groups and the features (`Map_chunk.check`'s rules, see the
    /// module doc); sets `index_count`.
    fn check(&mut self, indices: Option<Section<'a>>, nr: i64) -> Result<(), Error> {
        let np = self.points as i64;
        let nf = self.feature_count() as i64;
        let total: i64 = (0..self.group_count()).map(|k| self.group(k).index_count.max(0)).sum();
        if let Some(s) = indices {
            if s.count % 3 != 0 || (s.dtype == DType::U16 && self.points > MAX_U16_POINTS) {
                return Err(Error::Container);
            }
        }
        // The groups' index ranges are into the indices section when there is
        // one, else into the decoded buffer.
        let ni = indices.map_or(total, |s| s.count as i64);
        let (mut p, mut i, mut r, mut f) = (0i64, 0i64, 0i64, 0i64);
        for k in 0..self.group_count() {
            let g = self.group(k);
            if k > 0 {
                let h = self.group(k - 1);
                if (h.cls, h.bucket) >= (g.cls, g.bucket) {
                    return Err(Error::Groups);
                }
            }
            if g.cls < 0 || g.bucket < 0 {
                return Err(Error::Groups);
            }
            if g.point_first != p || g.index_first != i || g.ring_first != r || g.feature_first != f {
                return Err(Error::Groups);
            }
            if g.point_count < 0 || g.index_count < 0 || g.ring_count < 0 || g.feature_count < 0 {
                return Err(Error::Groups);
            }
            p += g.point_count;
            i += g.index_count;
            r += g.ring_count;
            f += g.feature_count;
            if p > np || i > ni || r > nr || f > nf || g.index_count % 3 != 0 {
                return Err(Error::Groups);
            }
            let gend = g.point_first + g.point_count;
            for j in g.feature_first..f {
                let a = self.feat_point(j as usize);
                let b = if j + 1 < f { self.feat_point(j as usize + 1) } else { gend };
                if a < g.point_first || b < a || b > gend {
                    return Err(Error::Groups);
                }
            }
        }
        if p != np || i != ni || r != nr || f != nf {
            return Err(Error::Groups);
        }
        if total > MAX_INDICES as i64 {
            return Err(Error::Groups);
        }
        self.index_count = total as usize;
        Ok(())
    }

    /// Number of points.
    pub fn points(&self) -> usize {
        self.points
    }

    /// Number of groups.
    pub fn group_count(&self) -> usize {
        self.groups.len() / (4 * GROUP_INTS)
    }

    /// Group `k` (`k < group_count()`).
    pub fn group(&self, k: usize) -> Group {
        let g = &self.groups[4 * GROUP_INTS * k..4 * GROUP_INTS * (k + 1)];
        let v = |j| i32_at(g, j);
        Group {
            cls: v(0),
            bucket: v(1),
            point_first: v(2),
            point_count: v(3),
            index_first: v(4),
            index_count: v(5),
            ring_first: v(6),
            ring_count: v(7),
            feature_first: v(8),
            feature_count: v(9),
        }
    }

    /// Number of features.
    pub fn feature_count(&self) -> usize {
        self.feat_point.len() / 4
    }

    /// The first point of feature `f` (`f < feature_count()`).
    pub fn feat_point(&self, f: usize) -> i64 {
        i32_at(self.feat_point, f)
    }

    /// Number of indices the coded triangles decode to: the sum of the
    /// groups' `index_count` (3 per triangle).
    pub fn index_count(&self) -> usize {
        self.index_count
    }

    /// Whether the indices are `u32` (more than [`MAX_U16_POINTS`] points)
    /// rather than `u16`.
    pub fn wide(&self) -> bool {
        self.points > MAX_U16_POINTS
    }

    /// Bytes per index: 2 or 4.
    pub fn index_bytes(&self) -> usize {
        if self.wide() { 4 } else { 2 }
    }

    /// Decodes into `u16` indices ([`Error::Output`] if the chunk's are
    /// `u32`). See [`crate::decode()`].
    pub fn decode_u16(&self, out: &mut [u16], walk: &mut [u32], stack: &mut [u32]) -> Result<usize, Error> {
        if self.wide() {
            return Err(Error::Output);
        }
        self.run(out, walk, stack)
    }

    /// Decodes into `u32` indices (for any chunk). See [`crate::decode()`].
    pub fn decode_u32(&self, out: &mut [u32], walk: &mut [u32], stack: &mut [u32]) -> Result<usize, Error> {
        self.run(out, walk, stack)
    }

    /// Decodes into a byte buffer, as `u16` or `u32` ([`Chunk::index_bytes`]),
    /// little-endian. See [`crate::decode()`].
    pub fn decode_bytes(&self, out: &mut [u8], walk: &mut [u32], stack: &mut [u32]) -> Result<usize, Error> {
        let size = self.index_bytes();
        if out.as_ptr() as usize % size != 0 {
            return Err(Error::Output);
        }
        let n = out.len() / size;
        let ptr = out.as_mut_ptr();
        if self.wide() {
            // SAFETY: `ptr` is aligned for `u32` (checked above) and the
            // `n` elements are within `out`, borrowed mutably for the call;
            // any bit pattern is a valid `u32`.
            let o = unsafe { core::slice::from_raw_parts_mut(ptr as *mut u32, n) };
            self.run(o, walk, stack)
        } else {
            // SAFETY: as above, for `u16`.
            let o = unsafe { core::slice::from_raw_parts_mut(ptr as *mut u16, n) };
            self.run(o, walk, stack)
        }
    }

    fn run<T: Index>(&self, out: &mut [T], walk: &mut [u32], stack: &mut [u32]) -> Result<usize, Error> {
        if out.len() < self.index_count {
            return Err(Error::Output);
        }
        decode::run(self, &mut out[..self.index_count], walk, stack)
    }
}
