//! The routing pack in cells (format version 2, PLAN.md M8): the CCH cut
//! along its separator tree into independent cell chunks and the separator
//! skeleton T above them, each loadable on its own from a byte range.
//!
//! # The cut
//!
//! A *cell* is a contiguous rank range made of whole sibling subtrees of the
//! separator tree ([`crate::SeparatorTree`]); *T* is every rank in no cell
//! (the separators above the cells). Since ranks are post-order:
//!
//! - no CCH arc (and no original edge) joins two different cells;
//! - every arc leaving a cell goes up into T, to the cell's *boundary*
//!   vertices (separator vertices of its ancestors), all ranked above the
//!   whole cell;
//! - the arcs of T only join T vertices.
//!
//! An original edge belongs to the cell of one of its ends, or to T when
//! both ends are in T. The writer is `cch cells` (`cch_build::cells`), from a
//! version-1 pack ([`crate::pack`]), which stays the oracle.
//!
//! # Files
//!
//! Two files: the manifest `NAME.rcells` (small, fetched whole) and the
//! chunks `NAME.rchunks` (T, then the cells, each a byte range given by the
//! manifest). Every file and chunk is a [`crate::flat`] container.
//!
//! **Manifest** (magic `OSMRCMAN`, version 2), `M` cells:
//!
//! | name           | type | count      | content |
//! | :------------- | :--- | :--------- | :------ |
//! | `frame`        | f64  | 8          | the map frame, as in version 1 |
//! | `profiles`     | u8   | bytes      | profile names, each followed by `\n` |
//! | `sizes`        | u32  | 16         | see [`SIZE_RANKS`] and the following constants |
//! | `cell_rank`    | u32  | 2 M        | first and one-past-last rank of each cell |
//! | `chunk_offset` | f64  | M + 2 (+ K) | byte offsets in the chunks file: T, cell 0, ..., (defaults of each of the K metrics, hybrid packs), end |
//! | `chunk_hash`   | u32  | 2 (M + 1 (+ K)) | [`hash64`] of each chunk, low word first |
//! | `cell_bbox`    | f32  | 4 M        | extent of each cell's snappable segments (min x, min y, max x, max y; empty: +inf, +inf, -inf, -inf) |
//! | `cell_mask`    | u32  | M          | union of the snapping masks of its segments |
//! | `cell_stats`   | u32  | 4 M        | nodes, boundary vertices, arcs, edges |
//!
//! **Skeleton T** (magic `OSMRSKEL`, version 2), `nT` vertices, `aT` arcs:
//!
//! | name             | type | count  | content |
//! | :--------------- | :--- | :----- | :------ |
//! | `rank`           | u32  | nT     | global rank of each T vertex, increasing (T-local ids follow) |
//! | `up_first_out`   | u32  | nT + 1 | upward CSR of T (heads are T-local, increasing, above the tail) |
//! | `up_head`        | u32  | aT     | |
//! | `boundary_first` | u32  | M + 1  | per cell, its boundary vertices: |
//! | `boundary`       | u32  | ...    | T-local ids, increasing |
//! | edge sections    |      |        | the edges joining two T vertices (below) |
//!
//! **Defaults of metric k** (magic `OSMRDFLT`, version 2), optional (the
//! *hybrid* mode; chunk `M + 1 + k`, fetched only when that mode is used
//! with that metric): one section `ext`, u32, 4 aT: for each T arc, the best
//! weight up and down through the cells' lower triangles (default weights,
//! every cell) and the rank of the middle vertex of each (`0xFFFFFFFF` for
//! none).
//!
//! **Cell** (magic `OSMRCELL`, version 2), `k` vertices, `B` boundary
//! vertices, `a` arcs. Local vertex handles: `0..k` are the cell's ranks
//! from its first one, `k + i` is its boundary vertex `i`.
//!
//! | name           | type | count | content |
//! | :------------- | :--- | :---- | :------ |
//! | `head`         | u32  | 4     | cell id, first rank, `k`, `B` |
//! | `up_first_out` | u32  | k + 1 | upward CSR of the cell's vertices |
//! | `up_head`      | u32  | a     | local handles, increasing (boundary ones last) |
//! | edge sections  |      |       | the edges with an end in the cell |
//!
//! **Edge sections** (T and cells), `E` edges, `P` shape points, `S`
//! segments; ends are local handles (T-local for T):
//!
//! | name          | type | count  | content |
//! | :------------ | :--- | :----- | :------ |
//! | `e_end`       | u32  | 2 E    | source and target (first and last shape point) |
//! | `e_arc`       | u32  | E      | the local arc joining them, `0xFFFFFFFF` for a loop |
//! | `e_flags`     | u8   | E      | bit 0: the source is the lower end of the arc; bit 1: a forward arc exists (the edge is open forward to some profile); bit 2: a backward one |
//! | `e_len`       | u32  | E      | length, decimetres |
//! | `e_w:<prof>`  | u32  | 2 E    | per profile: travel time forward, backward (`0xFFFFFFFF`: closed) |
//! | `e_mask`      | u32  | E      | metrics that may snap to it (bit k: metric k; as version 1 derives it) |
//! | `e_id`        | u32  | E      | the edge's id in the version-1 pack |
//! | `e_point`     | u32  | E      | the index of its first shape point in the version-1 pack |
//! | `shape_first` | u32  | E + 1  | offsets of the edges' points |
//! | `shape_xy`    | f32  | 2 P    | shapes, frame coordinates |
//! | `snap_seg`    | u32  | S      | snappable segments (index of their first point), Hilbert order |
//!
//! Metrics are the profiles, then the length metric (`e_len` where an arc
//! exists in that direction), as in version 1.

use crate::flat::Container;
use crate::{Error, INF, INVALID, check_first_out};
use alloc::borrow::Cow;
use alloc::vec::Vec;

/// Manifest magic.
pub const MANIFEST_MAGIC: &[u8; 8] = b"OSMRCMAN";
/// Skeleton magic.
pub const SKELETON_MAGIC: &[u8; 8] = b"OSMRSKEL";
/// Defaults magic.
pub const DEFAULTS_MAGIC: &[u8; 8] = b"OSMRDFLT";
/// Cell magic.
pub const CELL_MAGIC: &[u8; 8] = b"OSMRCELL";
/// Format version of the three.
pub const VERSION: u32 = 2;

/// `sizes[SIZE_RANKS]`: graph vertices (= ranks).
pub const SIZE_RANKS: usize = 0;
/// Number of cells.
pub const SIZE_CELLS: usize = 1;
/// T vertices.
pub const SIZE_T_NODES: usize = 2;
/// T arcs.
pub const SIZE_T_ARCS: usize = 3;
/// Edges of the whole pack.
pub const SIZE_EDGES: usize = 4;
/// Shape points of the whole pack.
pub const SIZE_POINTS: usize = 5;
/// Snappable segments of the whole pack.
pub const SIZE_SEGMENTS: usize = 6;
/// Metrics (profiles + 1).
pub const SIZE_METRICS: usize = 7;
/// 1 when the pack has the hybrid defaults (one chunk per metric).
pub const SIZE_HYBRID: usize = 8;
/// Most points of one edge.
pub const SIZE_MAX_EDGE_POINTS: usize = 9;
/// Length of `sizes`.
pub const SIZES: usize = 16;

/// Edge flag: the source is the lower end of the edge's arc.
pub const E_SOURCE_LOW: u8 = 1;
/// Edge flag: open forward to some profile.
pub const E_FWD: u8 = 2;
/// Edge flag: open backward to some profile.
pub const E_BWD: u8 = 4;

/// 64-bit content hash of a chunk: each 8-byte little-endian word (the
/// last one zero-padded) is mixed in by `h = rotl(h ^ w, 29) * K`, `K =
/// 0x9E3779B97F4A7C15`, from `h = len`; then the splitmix64 finaliser.
pub fn hash64(bytes: &[u8]) -> u64 {
    const K: u64 = 0x9E37_79B9_7F4A_7C15;
    let mut h = bytes.len() as u64;
    let (words, tail) = bytes.as_chunks::<8>();
    for w in words {
        h = (h ^ u64::from_le_bytes(*w)).rotate_left(29).wrapping_mul(K);
    }
    if !tail.is_empty() {
        let mut last = [0u8; 8];
        last[..tail.len()].copy_from_slice(tail);
        h = (h ^ u64::from_le_bytes(last)).rotate_left(29).wrapping_mul(K);
    }
    h ^= h >> 30;
    h = h.wrapping_mul(0xBF58_476D_1CE4_E5B9);
    h ^= h >> 27;
    h = h.wrapping_mul(0x94D0_49BB_1331_11EB);
    h ^ (h >> 31)
}

/// The manifest.
#[derive(Debug)]
pub struct Manifest<'a> {
    /// Frame (8 values).
    pub frame: Cow<'a, [f64]>,
    /// Profile names.
    pub profiles: Vec<&'a str>,
    /// See the `SIZE_*` constants.
    pub sizes: Cow<'a, [u32]>,
    /// Per cell: first and one-past-last rank.
    pub cell_rank: Cow<'a, [u32]>,
    /// Chunk byte offsets (T, cells, end).
    pub chunk_offset: Cow<'a, [f64]>,
    /// Chunk hashes, two words each.
    pub chunk_hash: Cow<'a, [u32]>,
    /// Per cell bounding box of its segments.
    pub cell_bbox: Cow<'a, [f32]>,
    /// Per cell snapping mask.
    pub cell_mask: Cow<'a, [u32]>,
    /// Per cell: nodes, boundary, arcs, edges.
    pub cell_stats: Cow<'a, [u32]>,
}

fn profile_names<'a>(c: &Container<'a>) -> Result<Vec<&'a str>, Error> {
    let names = core::str::from_utf8(c.u8s("profiles", None)?).map_err(|_| Error::BadSection("profiles"))?;
    let profiles: Vec<&str> = match names.strip_suffix('\n') {
        Some(body) => body.split('\n').collect(),
        None if names.is_empty() => Vec::new(),
        None => return Err(Error::BadSection("profiles")),
    };
    if profiles.len() > crate::pack::MAX_PROFILES || profiles.iter().any(|p| p.is_empty() || p.len() > 18) {
        return Err(Error::BadSection("profiles"));
    }
    Ok(profiles)
}

impl<'a> Manifest<'a> {
    /// Reads and checks a manifest.
    pub fn from_bytes(bytes: &'a [u8]) -> Result<Self, Error> {
        let c = Container::parse(bytes, MANIFEST_MAGIC, VERSION)?;
        let frame = c.f64s("frame", None)?;
        if frame.len() < 7 {
            return Err(Error::BadSection("frame"));
        }
        let profiles = profile_names(&c)?;
        let sizes = c.u32s("sizes", Some(SIZES))?;
        let m = sizes[SIZE_CELLS] as usize;
        if sizes[SIZE_METRICS] as usize != profiles.len() + 1 || m >= (1 << 24) {
            return Err(Error::BadSection("sizes"));
        }
        let chunks = m + 1 + if sizes[SIZE_HYBRID] == 1 { profiles.len() + 1 } else { 0 };
        let mf = Manifest {
            frame,
            profiles,
            cell_rank: c.u32s("cell_rank", Some(2 * m))?,
            chunk_offset: c.f64s("chunk_offset", Some(chunks + 1))?,
            chunk_hash: c.u32s("chunk_hash", Some(2 * chunks))?,
            cell_bbox: c.f32s("cell_bbox", Some(4 * m))?,
            cell_mask: c.u32s("cell_mask", Some(m))?,
            cell_stats: c.u32s("cell_stats", Some(4 * m))?,
            sizes,
        };
        let n = mf.sizes[SIZE_RANKS];
        let mut prev = 0u32;
        for i in 0..m {
            let (b, e) = (mf.cell_rank[2 * i], mf.cell_rank[2 * i + 1]);
            if b < prev || b >= e || e > n {
                return Err(Error::Invalid("cell ranks"));
            }
            prev = e;
        }
        let o = &mf.chunk_offset;
        if o.iter().any(|&x| !(x >= 0.0 && x <= 9.0e15 && x.fract() == 0.0)) || o.windows(2).any(|w| w[0] > w[1]) || o[0] != 0.0 {
            return Err(Error::Invalid("chunk offsets"));
        }
        Ok(mf)
    }

    /// Number of cells.
    pub fn cells(&self) -> usize {
        self.cell_rank.len() / 2
    }

    /// Number of chunks: T, cells, defaults.
    pub fn chunks(&self) -> usize {
        self.chunk_offset.len() - 1
    }

    /// Chunk of the defaults of metric `k`, if the pack has them.
    pub fn defaults_part(&self, k: usize) -> Option<usize> {
        let p = self.cells() + 1 + k;
        (self.sizes[SIZE_HYBRID] == 1 && p < self.chunks()).then_some(p)
    }

    /// Byte range of chunk `part` (0: T, `c + 1`: cell `c`, then defaults).
    pub fn range(&self, part: usize) -> (u64, u64) {
        (self.chunk_offset[part] as u64, self.chunk_offset[part + 1] as u64)
    }

    /// Hash of chunk `part`.
    pub fn hash(&self, part: usize) -> u64 {
        self.chunk_hash[2 * part] as u64 | (self.chunk_hash[2 * part + 1] as u64) << 32
    }

    /// The cell holding rank `r`, if any (binary search).
    pub fn cell_of_rank(&self, r: u32) -> Option<usize> {
        let m = self.cells();
        // First cell whose end is above r.
        let (mut lo, mut hi) = (0usize, m);
        while lo < hi {
            let mid = (lo + hi) / 2;
            if self.cell_rank[2 * mid + 1] <= r {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        (lo < m && self.cell_rank[2 * lo] <= r).then_some(lo)
    }
}

/// The edges of a part (T or a cell).
#[derive(Debug)]
pub struct Edges<'a> {
    /// Source and target, local handles.
    pub end: Cow<'a, [u32]>,
    /// Local arc.
    pub arc: Cow<'a, [u32]>,
    /// `E_*` flags.
    pub flags: &'a [u8],
    /// Length, dm.
    pub len: Cow<'a, [u32]>,
    /// Per profile: forward, backward times.
    pub w: Vec<Cow<'a, [u32]>>,
    /// Snapping masks.
    pub mask: Cow<'a, [u32]>,
    /// Version-1 edge ids.
    pub id: Cow<'a, [u32]>,
    /// Version-1 first point of each edge.
    pub point: Cow<'a, [u32]>,
    /// Shape offsets.
    pub shape_first: Cow<'a, [u32]>,
    /// Shapes.
    pub shape_xy: Cow<'a, [f32]>,
    /// Snappable segments.
    pub snap_seg: Cow<'a, [u32]>,
}

impl<'a> Edges<'a> {
    fn parse(c: &Container<'a>, profiles: &[&str], handles: usize, arcs: usize) -> Result<Self, Error> {
        let arc = c.u32s("e_arc", None)?;
        let ne = arc.len();
        let mut w = Vec::with_capacity(profiles.len());
        let mut name = alloc::string::String::new();
        for p in profiles {
            name.clear();
            name.push_str("e_w:");
            name.push_str(p);
            let s = c.get(&name).ok_or(Error::MissingSection("e_w:<profile>"))?;
            if s.dtype != crate::flat::DType::U32 || s.count != 2 * ne {
                return Err(Error::BadSection("e_w:<profile>"));
            }
            w.push(crate::flat::u32_view(s.bytes));
        }
        let e = Edges {
            end: c.u32s("e_end", Some(2 * ne))?,
            flags: c.u8s("e_flags", Some(ne))?,
            len: c.u32s("e_len", Some(ne))?,
            w,
            mask: c.u32s("e_mask", Some(ne))?,
            id: c.u32s("e_id", Some(ne))?,
            point: c.u32s("e_point", Some(ne))?,
            shape_first: c.u32s("shape_first", Some(ne + 1))?,
            shape_xy: c.f32s("shape_xy", None)?,
            snap_seg: c.u32s("snap_seg", None)?,
            arc,
        };
        if e.end.iter().any(|&h| h as usize >= handles) {
            return Err(Error::Invalid("edge end"));
        }
        if e.arc.iter().any(|&a| a != INVALID && a as usize >= arcs) {
            return Err(Error::Invalid("edge arc"));
        }
        if !e.shape_xy.len().is_multiple_of(2) {
            return Err(Error::BadSection("shape_xy"));
        }
        let np = e.shape_xy.len() / 2;
        check_first_out(&e.shape_first, ne, np, "shape_first")?;
        if e.shape_first.windows(2).any(|w| w[1] - w[0] < 2) {
            return Err(Error::Invalid("edge with fewer than 2 points"));
        }
        if e.shape_xy.iter().any(|v| !v.is_finite()) {
            return Err(Error::Invalid("shape coordinate not finite"));
        }
        Ok(e)
    }

    /// Number of edges.
    pub fn count(&self) -> usize {
        self.arc.len()
    }

    /// Weight of edge `e` forward (`fwd`) or backward for metric `k`
    /// (profiles, then length).
    #[inline]
    pub fn weight(&self, k: usize, e: usize, fwd: bool) -> u32 {
        if k < self.w.len() {
            self.w[k][2 * e + if fwd { 0 } else { 1 }]
        } else if self.flags[e] & if fwd { E_FWD } else { E_BWD } != 0 {
            self.len[e]
        } else {
            INF
        }
    }

    /// Point range of edge `e`.
    #[inline]
    pub fn points(&self, e: u32) -> core::ops::Range<u32> {
        self.shape_first[e as usize]..self.shape_first[e as usize + 1]
    }

    /// Point `i`.
    #[inline]
    pub fn point_xy(&self, i: u32) -> (f64, f64) {
        (self.shape_xy[2 * i as usize] as f64, self.shape_xy[2 * i as usize + 1] as f64)
    }

    /// Edge of each snappable segment (checks them).
    pub fn segment_edges(&self) -> Result<Vec<u32>, Error> {
        let ne = self.count();
        let mut out = Vec::with_capacity(self.snap_seg.len());
        for &s in self.snap_seg.iter() {
            let e = self.shape_first.partition_point(|&f| f <= s);
            if e == 0 || e > ne || s + 1 >= self.shape_first[e] {
                return Err(Error::Invalid("snap_seg: not a segment of an edge"));
            }
            out.push((e - 1) as u32);
        }
        Ok(out)
    }
}

/// Checks an upward CSR over `nodes` vertices whose heads are handles below
/// `handles`, strictly increasing and above their tail.
fn check_up(first_out: &[u32], head: &[u32], nodes: usize, handles: usize) -> Result<(), Error> {
    check_first_out(first_out, nodes, head.len(), "up_first_out")?;
    for x in 0..nodes {
        let hs = &head[first_out[x] as usize..first_out[x + 1] as usize];
        if hs.first().is_some_and(|&h| h as usize <= x) || hs.last().is_some_and(|&h| h as usize >= handles) || hs.windows(2).any(|w| w[0] >= w[1]) {
            return Err(Error::Invalid("upward heads"));
        }
    }
    Ok(())
}

/// The skeleton T.
#[derive(Debug)]
pub struct Skeleton<'a> {
    /// Global rank of each vertex.
    pub rank: Cow<'a, [u32]>,
    /// Upward CSR.
    pub up_first_out: Cow<'a, [u32]>,
    /// Upward heads (T-local).
    pub up_head: Cow<'a, [u32]>,
    /// Per cell boundary offsets.
    pub boundary_first: Cow<'a, [u32]>,
    /// Boundary vertices (T-local).
    pub boundary: Cow<'a, [u32]>,
    /// Edges between T vertices.
    pub edges: Edges<'a>,
}

impl<'a> Skeleton<'a> {
    /// Reads and checks a skeleton against its manifest.
    pub fn from_bytes(bytes: &'a [u8], mf: &Manifest) -> Result<Self, Error> {
        let c = Container::parse(bytes, SKELETON_MAGIC, VERSION)?;
        let nt = mf.sizes[SIZE_T_NODES] as usize;
        let at = mf.sizes[SIZE_T_ARCS] as usize;
        let m = mf.cells();
        let rank = c.u32s("rank", Some(nt))?;
        let up_first_out = c.u32s("up_first_out", Some(nt + 1))?;
        let up_head = c.u32s("up_head", Some(at))?;
        check_up(&up_first_out, &up_head, nt, nt)?;
        let n = mf.sizes[SIZE_RANKS];
        if rank.windows(2).any(|w| w[0] >= w[1]) || rank.last().is_some_and(|&r| r >= n) {
            return Err(Error::Invalid("T ranks"));
        }
        if rank.iter().any(|&r| mf.cell_of_rank(r).is_some()) || rank.len() + (0..m).map(|i| (mf.cell_rank[2 * i + 1] - mf.cell_rank[2 * i]) as usize).sum::<usize>() != n as usize {
            return Err(Error::Invalid("T and cells do not partition the ranks"));
        }
        let boundary_first = c.u32s("boundary_first", Some(m + 1))?;
        let boundary = c.u32s("boundary", None)?;
        check_first_out(&boundary_first, m, boundary.len(), "boundary_first")?;
        for i in 0..m {
            let b = &boundary[boundary_first[i] as usize..boundary_first[i + 1] as usize];
            if b.windows(2).any(|w| w[0] >= w[1]) || b.last().is_some_and(|&v| v as usize >= nt) {
                return Err(Error::Invalid("boundary"));
            }
            // Boundary vertices rank above the whole cell.
            if b.first().is_some_and(|&v| rank[v as usize] < mf.cell_rank[2 * i + 1]) {
                return Err(Error::Invalid("boundary below its cell"));
            }
        }
        let edges = Edges::parse(&c, &mf.profiles, nt, at)?;
        Ok(Skeleton { rank, up_first_out, up_head, boundary_first, boundary, edges })
    }

    /// Number of vertices.
    pub fn node_count(&self) -> usize {
        self.rank.len()
    }

    /// Boundary of cell `c`.
    pub fn boundary_of(&self, c: usize) -> &[u32] {
        &self.boundary[self.boundary_first[c] as usize..self.boundary_first[c + 1] as usize]
    }

    /// T-local id of global rank `r`, if a T vertex.
    pub fn local_of_rank(&self, r: u32) -> Option<u32> {
        self.rank.binary_search(&r).ok().map(|i| i as u32)
    }
}

/// The defaults of one metric: 4 values per T arc.
pub fn defaults_from_bytes<'a>(bytes: &'a [u8], mf: &Manifest) -> Result<Cow<'a, [u32]>, Error> {
    let c = Container::parse(bytes, DEFAULTS_MAGIC, VERSION)?;
    c.u32s("ext", Some(4 * mf.sizes[SIZE_T_ARCS] as usize))
}

/// A cell chunk.
#[derive(Debug)]
pub struct Cell<'a> {
    /// Cell id.
    pub id: u32,
    /// First rank.
    pub rank_begin: u32,
    /// Vertices.
    pub k: u32,
    /// Boundary vertices.
    pub b: u32,
    /// Upward CSR of the cell's vertices.
    pub up_first_out: Cow<'a, [u32]>,
    /// Heads, local handles.
    pub up_head: Cow<'a, [u32]>,
    /// Edges with an end in the cell.
    pub edges: Edges<'a>,
}

impl<'a> Cell<'a> {
    /// Reads and checks cell chunk `id` against its manifest and skeleton.
    pub fn from_bytes(bytes: &'a [u8], id: usize, mf: &Manifest, t: &Skeleton) -> Result<Self, Error> {
        let c = Container::parse(bytes, CELL_MAGIC, VERSION)?;
        let head = c.u32s("head", Some(4))?;
        let (b, e) = (mf.cell_rank[2 * id], mf.cell_rank[2 * id + 1]);
        let nb = t.boundary_of(id).len();
        if head[0] as usize != id || head[1] != b || head[2] != e - b || head[3] as usize != nb {
            return Err(Error::Invalid("cell header"));
        }
        let k = (e - b) as usize;
        let up_first_out = c.u32s("up_first_out", Some(k + 1))?;
        let up_head = c.u32s("up_head", None)?;
        check_up(&up_first_out, &up_head, k, k + nb)?;
        let edges = Edges::parse(&c, &mf.profiles, k + nb, up_head.len())?;
        // Every edge has an end in the cell.
        for i in 0..edges.count() {
            if edges.end[2 * i] as usize >= k && edges.end[2 * i + 1] as usize >= k {
                return Err(Error::Invalid("cell edge outside the cell"));
            }
        }
        Ok(Cell { id: id as u32, rank_begin: b, k: k as u32, b: nb as u32, up_first_out, up_head, edges })
    }
}
