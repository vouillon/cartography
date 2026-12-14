//! The routing pack in cells (the cell pack format 5, PLAN.md M8, M10): for
//! each profile group, its CCH cut along its separator tree into independent
//! cell chunks and the separator skeleton T above them; the edge geometry
//! in chunks of its own, shared by the groups. Each chunk is loadable on its
//! own from a byte range.
//!
//! # The cut (per group)
//!
//! A *cell* is a contiguous rank range made of whole sibling subtrees of the
//! separator tree ([`crate::SeparatorTree`]) of the group's topology; *T* is
//! every rank in no cell (the separators above the cells). Since ranks are
//! post-order:
//!
//! - no CCH arc (and no original edge) joins two different cells;
//! - every arc leaving a cell goes up into T, to the cell's *boundary*
//!   vertices (separator vertices of its ancestors), all ranked above the
//!   whole cell;
//! - the arcs of T only join T vertices.
//!
//! The *parts* of a group are its T and its cells. An edge of a group (one
//! with an arc open to some profile of the group) belongs to the part of
//! one of its ends: the cell of an end in a cell, else T.
//!
//! # Geometry
//!
//! The *key* of an edge is its part in each group it belongs to (none for
//! the others); a *geometry chunk* (shape, snapping segments, length, id of
//! the edges of one key) is needed by exactly one part of each group of its
//! key, and a part needs exactly the geometry chunks whose key names it: a
//! client routing with one group never fetches another group's structure,
//! nor the geometry of edges outside its group. A geometry chunk is stored
//! once (format 5), next to the first part needing it (see the layout
//! below), and named by every group of its key: a client of a later group
//! fetches it there (a separate range request when it is not next to that
//! group's part), and one that already has it from another group skips it.
//! The exceptions are the T of a later group, which has copies of its own of
//! the geometry chunks it shares, so that it stays one byte range, and the
//! chunks under 16 kB, copied next to each part needing them (a request
//! each would cost more than their bytes).
//! (Format 4 had a copy per group, next to each part needing it: 2.9 GB of
//! copies for 1.9 GB of geometry in France.)
//!
//! The edges of a part are the edges of its geometry chunks, in the order of
//! the manifest's list (`part_geom`), each chunk's edges in its order: the
//! part's routing chunk has their routing data in that order, so no edge
//! reference is stored. A part is loaded after its geometry chunks.
//!
//! The writer is `cch cells` (`cch_build::cells`), from a monolithic pack
//! ([`crate::pack`]), which stays the oracle.
//!
//! # Files
//!
//! Two files: the manifest `NAME.rcells` (small, fetched whole) and the
//! chunks `NAME.rchunks` (each chunk a byte range given by the manifest).
//! Every file and chunk is a [`crate::flat`] container, version 5.
//!
//! **Layout of the chunks file**: per group, its T's geometry chunks not
//! stored yet (all of them for a later group's T, and the small ones:
//! copies), its T, its metrics' defaults; then per cell (in order) its
//! geometry chunks not stored yet and its cell chunk. What a client fetches together (a part and its
//! geometry; neighbouring cells, consecutive in the separator tree's order)
//! is contiguous, and can be fetched in one range request.
//!
//! **Manifest** (magic `OSMRCMAN`), `G` groups, `M` cells (all groups), `P`
//! parts (`G + M`), `Q` geometry chunks, `C` chunks, `X` cell boxes:
//!
//! | name              | type | count | content |
//! | :---------------- | :--- | :---- | :------ |
//! | `frame`           | f64  | 8     | the map frame, as in the monolithic pack |
//! | `profiles`        | u8   | bytes | profile names, each followed by `\n` |
//! | `sizes`           | u32  | 16    | see [`SIZE_EDGES`] and the following constants |
//! | `metric_group`    | u32  | K     | the group of each metric (profiles, then length) |
//! | `group`           | u32  | 6 G   | per group: ranks, T vertices, T arcs, first cell, cells, first part |
//! | `cell_rank`       | u32  | 2 M   | per cell (groups in order): first and one-past-last rank in its group |
//! | `cell_bbox`       | f32  | 4 M   | extent of each cell's snappable segments (min x, min y, max x, max y; empty: +inf, +inf, -inf, -inf) |
//! | `cell_box_first`  | u32  | M + 1 | offsets in `cell_boxes` (boxes) |
//! | `cell_boxes`      | f32  | 4 X   | per cell, boxes covering its snappable segments (a k-d split of them; none for a cell without any), as `cell_bbox` |
//! | `cell_mask`       | u32  | M     | the metrics of its group that may snap in it |
//! | `cell_stats`      | u32  | 4 M   | vertices, boundary vertices, arcs, edges |
//! | `part_chunk`      | u32  | P     | the routing chunk of each part: per group, T then its cells |
//! | `part_geom_first` | u32  | P + 1 | offsets in `part_geom` |
//! | `part_geom`       | u32  | ...   | the geometry chunks of each part (geometry ids, increasing) |
//! | `geom_chunk`      | u32  | Q G   | the chunk of geometry chunk `q` for group `g` (`q G + g`; `0xFFFFFFFF` where `g` does not need it): the same chunk for every group needing it, but the copies (a later group's T, chunks under 16 kB) |
//! | `geom_edges`      | u32  | Q     | its number of edges |
//! | `defaults_chunk`  | u32  | K     | the chunk of each metric's defaults (hybrid packs; `0xFFFFFFFF`: none) |
//! | `chunk_offset`    | f64  | C + 1 | byte offsets in the chunks file |
//! | `chunk_hash`      | u32  | 2 C   | [`hash64`] of each chunk, low word first |
//!
//! **Skeleton T** (magic `OSMRSKEL`) of group `g`, `nT` vertices, `aT` arcs,
//! `E` edges:
//!
//! | name             | type | count  | content |
//! | :--------------- | :--- | :----- | :------ |
//! | `head`           | u32  | 2      | group, `E` |
//! | `rank`           | u32  | nT     | rank of each T vertex, increasing (T-local ids follow) |
//! | `up_first_out`   | u32  | nT + 1 | upward CSR of T (heads are T-local, increasing, above the tail) |
//! | `up_head`        | u32  | aT     | |
//! | `boundary_first` | u32  | Mg + 1 | per cell of the group, its boundary vertices: |
//! | `boundary`       | u32  | ...    | T-local ids, increasing |
//! | edge sections    |      |        | routing data of its edges (below) |
//!
//! **Defaults of metric k** (magic `OSMRDFLT`), optional (the *hybrid*
//! mode; fetched only when that mode is used with that metric): for each
//! direction of each T arc of the metric's group, up then down, the best
//! weight through the cells' lower triangles (default weights, every cell)
//! and the rank of the middle vertex, if any (only the arcs joining two
//! boundary vertices of a cell have one):
//!
//! | name  | type | count       | content |
//! | :---- | :--- | :---------- | :------ |
//! | `set` | u32  | ⌈2 aT / 32⌉ | bit `2 a + d` (word `/ 32`, bit `% 32`): direction `d` of arc `a` has a default |
//! | `w`   | u32  | S           | the weight of each direction set, in order |
//! | `mid` | u32  | S           | its middle vertex's rank |
//!
//! **Cell** (magic `OSMRCELL`), `k` vertices, `B` boundary vertices, `a`
//! arcs, `E` edges. Local vertex handles: `0..k` are the cell's ranks from
//! its first one, `k + i` is its boundary vertex `i`.
//!
//! | name           | type | count | content |
//! | :------------- | :--- | :---- | :------ |
//! | `head`         | u32  | 6     | group, cell (in the group), first rank, `k`, `B`, `E` |
//! | `up_first_out` | u32  | k + 1 | upward CSR of the cell's vertices |
//! | `up_head`      | u32  | a     | local handles, increasing (boundary ones last) |
//! | edge sections  |      |       | routing data of its edges (below) |
//!
//! **Edge sections** (T and cells; ends are local handles, T-local for T):
//!
//! | name          | type | count  | content |
//! | :------------ | :--- | :----- | :------ |
//! | `e_end`       | u32  | 2 E    | source and target (first and last shape point) |
//! | `e_arc`       | u32  | E      | the local arc joining them, `0xFFFFFFFF` for a loop |
//! | `e_flags`     | u8   | E      | bit 0: the source is the lower end of the arc; bit 1: open forward to some profile of the group; bit 2: backward |
//! | `e_w:<prof>`  | u32  | 2 E    | per profile of the group: travel time forward, backward (`0xFFFFFFFF`: closed) |
//!
//! **Geometry** (magic `OSMRGEOM`), `E` edges, `P` shape points, `S`
//! segments:
//!
//! | name          | type | count  | content |
//! | :------------ | :--- | :----- | :------ |
//! | `head`        | u32  | 2      | geometry id, `E` |
//! | `e_len`       | u32  | E      | length, decimetres |
//! | `e_mask`      | u32  | E      | metrics that may snap to it (bit k: metric k; as the monolithic pack derives it) |
//! | `e_id`        | u32  | E      | the edge's id in the monolithic pack |
//! | `e_point`     | u32  | E      | the index of its first shape point in the monolithic pack |
//! | `shape_first` | u32  | E + 1  | offsets of the edges' points |
//! | `shape_xy`    | f32  | 2 P    | shapes, frame coordinates |
//! | `snap_seg`    | u32  | S      | snappable segments (index of their first point), Hilbert order |
//!
//! Metrics are the profiles, then the length metric (`e_len` where an arc
//! exists in that direction, on the arcs of its group), as in the
//! monolithic pack.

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
/// Geometry magic.
pub const GEOM_MAGIC: &[u8; 8] = b"OSMRGEOM";
/// Format version of the five.
pub const VERSION: u32 = 5;

/// `sizes[SIZE_EDGES]`: edges of the whole pack.
pub const SIZE_EDGES: usize = 0;
/// Shape points of the whole pack.
pub const SIZE_POINTS: usize = 1;
/// Snappable segments of the whole pack.
pub const SIZE_SEGMENTS: usize = 2;
/// Metrics (profiles + 1).
pub const SIZE_METRICS: usize = 3;
/// 1 when the pack has the hybrid defaults (one chunk per metric).
pub const SIZE_HYBRID: usize = 4;
/// Most points of one edge.
pub const SIZE_MAX_EDGE_POINTS: usize = 5;
/// Groups.
pub const SIZE_GROUPS: usize = 6;
/// Cells, all groups.
pub const SIZE_CELLS: usize = 7;
/// Geometry chunks.
pub const SIZE_GEOMS: usize = 8;
/// Chunks.
pub const SIZE_CHUNKS: usize = 9;
/// Length of `sizes`.
pub const SIZES: usize = 16;

/// `group[6 g + GROUP_RANKS]`: vertices of the group's topology.
pub const GROUP_RANKS: usize = 0;
/// T vertices.
pub const GROUP_T_NODES: usize = 1;
/// T arcs.
pub const GROUP_T_ARCS: usize = 2;
/// First cell (index in the per-cell arrays).
pub const GROUP_FIRST_CELL: usize = 3;
/// Number of cells.
pub const GROUP_CELLS: usize = 4;
/// First part (its T; then its cells).
pub const GROUP_FIRST_PART: usize = 5;

/// Edge flag: the source is the lower end of the edge's arc.
pub const E_SOURCE_LOW: u8 = 1;
/// Edge flag: open forward to some profile of the group.
pub const E_FWD: u8 = 2;
/// Edge flag: open backward to some profile of the group.
pub const E_BWD: u8 = 4;

/// What a chunk holds.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Chunk {
    /// A part (T or a cell): its routing data.
    Part(u32),
    /// A geometry chunk.
    Geom(u32),
    /// The defaults of a metric.
    Defaults(u32),
}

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
        h = (h ^ u64::from_le_bytes(last))
            .rotate_left(29)
            .wrapping_mul(K);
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
    /// Group of each metric.
    pub metric_group: Cow<'a, [u32]>,
    /// Per group, see the `GROUP_*` constants.
    pub group: Cow<'a, [u32]>,
    /// Per cell: first and one-past-last rank.
    pub cell_rank: Cow<'a, [u32]>,
    /// Per cell bounding box of its segments.
    pub cell_bbox: Cow<'a, [f32]>,
    /// Per cell snapping mask.
    pub cell_mask: Cow<'a, [u32]>,
    /// Offsets of each cell's boxes.
    pub cell_box_first: Cow<'a, [u32]>,
    /// Boxes of the cells' segments.
    pub cell_boxes: Cow<'a, [f32]>,
    /// Per cell: nodes, boundary, arcs, edges.
    pub cell_stats: Cow<'a, [u32]>,
    /// Routing chunk of each part.
    pub part_chunk: Cow<'a, [u32]>,
    /// Offsets in `part_geom`.
    pub part_geom_first: Cow<'a, [u32]>,
    /// Geometry chunks of each part.
    pub part_geom: Cow<'a, [u32]>,
    /// Chunk of each geometry chunk for each group (`q G + g`; the same
    /// chunk for every group needing it).
    pub geom_chunk: Cow<'a, [u32]>,
    /// Edges of each geometry chunk.
    pub geom_edges: Cow<'a, [u32]>,
    /// Defaults chunk of each metric.
    pub defaults_chunk: Cow<'a, [u32]>,
    /// Chunk byte offsets.
    pub chunk_offset: Cow<'a, [f64]>,
    /// Chunk hashes, two words each.
    pub chunk_hash: Cow<'a, [u32]>,
    /// What each chunk holds. Derived.
    pub chunk_kind: Vec<Chunk>,
    /// Group of each part. Derived.
    pub part_group: Vec<u32>,
    /// Edges of each part. Derived.
    pub part_edges: Vec<u32>,
    /// Per geometry chunk `q` and group `g` (`q * G + g`): the part of `g`
    /// needing it, or `0xFFFFFFFF`. Derived.
    pub geom_part: Vec<u32>,
}

fn profile_names<'a>(c: &Container<'a>) -> Result<Vec<&'a str>, Error> {
    let names = core::str::from_utf8(c.u8s("profiles", None)?)
        .map_err(|_| Error::BadSection("profiles"))?;
    let profiles: Vec<&str> = match names.strip_suffix('\n') {
        Some(body) => body.split('\n').collect(),
        None if names.is_empty() => Vec::new(),
        None => return Err(Error::BadSection("profiles")),
    };
    if profiles.len() > crate::pack::MAX_PROFILES
        || profiles.iter().any(|p| p.is_empty() || p.len() > 18)
    {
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
        let metrics = profiles.len() + 1;
        let (ng, m, nq, nc) = (
            sizes[SIZE_GROUPS] as usize,
            sizes[SIZE_CELLS] as usize,
            sizes[SIZE_GEOMS] as usize,
            sizes[SIZE_CHUNKS] as usize,
        );
        if sizes[SIZE_METRICS] as usize != metrics
            || m >= (1 << 24)
            || nq >= (1 << 24)
            || ng > metrics
            || nc >= (1 << 26)
        {
            return Err(Error::BadSection("sizes"));
        }
        let np = ng + m;
        let metric_group = c.u32s("metric_group", Some(metrics))?;
        if metric_group.iter().any(|&g| g as usize >= ng)
            || (0..ng as u32).any(|g| !metric_group[..metrics - 1].contains(&g))
        {
            return Err(Error::Invalid("metric groups"));
        }
        let group = c.u32s("group", Some(6 * ng))?;
        let part_geom_first = c.u32s("part_geom_first", Some(np + 1))?;
        let part_geom = c.u32s("part_geom", None)?;
        check_first_out(&part_geom_first, np, part_geom.len(), "part_geom_first")?;
        let mut mf = Manifest {
            frame,
            profiles,
            metric_group,
            cell_rank: c.u32s("cell_rank", Some(2 * m))?,
            cell_bbox: c.f32s("cell_bbox", Some(4 * m))?,
            cell_mask: c.u32s("cell_mask", Some(m))?,
            cell_box_first: c.u32s("cell_box_first", Some(m + 1))?,
            cell_boxes: c.f32s("cell_boxes", None)?,
            cell_stats: c.u32s("cell_stats", Some(4 * m))?,
            part_chunk: c.u32s("part_chunk", Some(np))?,
            part_geom_first,
            part_geom,
            geom_chunk: c.u32s("geom_chunk", Some(nq * ng))?,
            geom_edges: c.u32s("geom_edges", Some(nq))?,
            defaults_chunk: c.u32s("defaults_chunk", Some(metrics))?,
            chunk_offset: c.f64s("chunk_offset", Some(nc + 1))?,
            chunk_hash: c.u32s("chunk_hash", Some(2 * nc))?,
            chunk_kind: Vec::new(),
            part_group: Vec::new(),
            part_edges: Vec::new(),
            geom_part: Vec::new(),
            group,
            sizes,
        };
        // Groups: consecutive cells and parts.
        let (mut cell, mut part) = (0u32, 0u32);
        for g in 0..ng {
            let gr = &mf.group[6 * g..6 * g + 6];
            if gr[GROUP_FIRST_CELL] != cell
                || gr[GROUP_FIRST_PART] != part
                || gr[GROUP_T_NODES] > gr[GROUP_RANKS]
            {
                return Err(Error::Invalid("groups"));
            }
            cell += gr[GROUP_CELLS];
            part += 1 + gr[GROUP_CELLS];
            mf.part_group
                .extend(core::iter::repeat_n(g as u32, 1 + gr[GROUP_CELLS] as usize));
            let n = gr[GROUP_RANKS];
            let mut prev = 0u32;
            for i in
                gr[GROUP_FIRST_CELL] as usize..(gr[GROUP_FIRST_CELL] + gr[GROUP_CELLS]) as usize
            {
                let (b, e) = (mf.cell_rank[2 * i], mf.cell_rank[2 * i + 1]);
                if b < prev || b >= e || e > n {
                    return Err(Error::Invalid("cell ranks"));
                }
                prev = e;
            }
        }
        if cell as usize != m || part as usize != np {
            return Err(Error::Invalid("groups"));
        }
        // Chunks: each named once.
        let mut kind: Vec<Option<Chunk>> = alloc::vec![None; nc];
        let mut name = |ch: u32, k: Chunk| -> Result<(), Error> {
            match kind.get_mut(ch as usize) {
                Some(slot @ None) => {
                    *slot = Some(k);
                    Ok(())
                }
                _ => Err(Error::Invalid("chunk table")),
            }
        };
        for (p, &ch) in mf.part_chunk.iter().enumerate() {
            name(ch, Chunk::Part(p as u32))?;
        }
        // Format 5: a geometry chunk is stored once, named by every group
        // needing it (the same chunk; never another chunk's).
        for (i, &ch) in mf.geom_chunk.iter().enumerate() {
            if ch != INVALID {
                let q = (i / ng) as u32;
                if i % ng > 0 && mf.geom_chunk[i - i % ng..i].contains(&ch) {
                    continue;
                }
                name(ch, Chunk::Geom(q))?;
            }
        }
        for (k, &ch) in mf.defaults_chunk.iter().enumerate() {
            if ch != INVALID {
                name(ch, Chunk::Defaults(k as u32))?;
            }
        }
        mf.chunk_kind = kind
            .into_iter()
            .collect::<Option<Vec<Chunk>>>()
            .ok_or(Error::Invalid("chunk table"))?;
        let hybrid = mf.sizes[SIZE_HYBRID] == 1;
        if mf
            .defaults_chunk
            .iter()
            .any(|&ch| (ch != INVALID) != hybrid)
        {
            return Err(Error::Invalid("defaults"));
        }
        // Part geometry: increasing ids, each geometry in at most one part
        // of each group.
        let mut seen = alloc::vec![INVALID; nq * ng];
        for p in 0..np {
            let gs = mf.geoms_of(p);
            if gs.windows(2).any(|w| w[0] >= w[1]) || gs.last().is_some_and(|&q| q as usize >= nq) {
                return Err(Error::Invalid("part geometry"));
            }
            let g = mf.part_group[p] as usize;
            let mut edges = 0u64;
            for &q in gs {
                let s = &mut seen[q as usize * ng + g];
                if *s != INVALID {
                    return Err(Error::Invalid("part geometry"));
                }
                *s = p as u32;
                edges += mf.geom_edges[q as usize] as u64;
            }
            if edges >= INVALID as u64 / 2 {
                return Err(Error::Invalid("part geometry"));
            }
            mf.part_edges.push(edges as u32);
        }
        // A copy for each group needing a geometry chunk, and only those.
        if seen
            .iter()
            .zip(mf.geom_chunk.iter())
            .any(|(&p, &ch)| (p == INVALID) != (ch == INVALID))
            || (0..nq).any(|q| seen[q * ng..(q + 1) * ng].iter().all(|&p| p == INVALID))
        {
            return Err(Error::Invalid("geometry copies"));
        }
        mf.geom_part = seen;
        if !mf.cell_boxes.len().is_multiple_of(4) {
            return Err(Error::BadSection("cell_boxes"));
        }
        check_first_out(
            &mf.cell_box_first,
            m,
            mf.cell_boxes.len() / 4,
            "cell_box_first",
        )?;
        if mf
            .cell_boxes
            .as_chunks::<4>()
            .0
            .iter()
            .any(|b| !(b.iter().all(|v| v.is_finite()) && b[0] <= b[2] && b[1] <= b[3]))
        {
            return Err(Error::Invalid("cell boxes"));
        }
        let o = &mf.chunk_offset;
        if o.iter()
            .any(|&x| !(x >= 0.0 && x <= 9.0e15 && x.fract() == 0.0))
            || o.windows(2).any(|w| w[0] > w[1])
            || o[0] != 0.0
        {
            return Err(Error::Invalid("chunk offsets"));
        }
        Ok(mf)
    }

    /// Number of metrics.
    pub fn metrics(&self) -> usize {
        self.profiles.len() + 1
    }

    /// Number of groups.
    pub fn groups(&self) -> usize {
        self.sizes[SIZE_GROUPS] as usize
    }

    /// Number of cells (all groups).
    pub fn cells(&self) -> usize {
        self.cell_rank.len() / 2
    }

    /// Number of parts (all groups).
    pub fn parts(&self) -> usize {
        self.part_chunk.len()
    }

    /// Number of chunks.
    pub fn chunks(&self) -> usize {
        self.chunk_offset.len() - 1
    }

    /// Value `i` (`GROUP_*`) of group `g`.
    pub fn group_info(&self, g: usize, i: usize) -> u32 {
        self.group[6 * g + i]
    }

    /// The T part of group `g`.
    pub fn t_part(&self, g: usize) -> usize {
        self.group_info(g, GROUP_FIRST_PART) as usize
    }

    /// The part of cell `c` (index over all groups).
    pub fn cell_part(&self, c: usize) -> usize {
        let g = self.cell_group(c);
        self.t_part(g) + 1 + c - self.group_info(g, GROUP_FIRST_CELL) as usize
    }

    /// The group of cell `c`.
    pub fn cell_group(&self, c: usize) -> usize {
        (0..self.groups())
            .rfind(|&g| self.group_info(g, GROUP_FIRST_CELL) as usize <= c)
            .unwrap_or(0)
    }

    /// The cell of part `p`, if not a T.
    pub fn part_cell(&self, p: usize) -> Option<usize> {
        let g = self.part_group[p] as usize;
        let t = self.t_part(g);
        (p > t).then(|| self.group_info(g, GROUP_FIRST_CELL) as usize + p - t - 1)
    }

    /// The geometry chunks of part `p`.
    pub fn geoms_of(&self, p: usize) -> &[u32] {
        &self.part_geom[self.part_geom_first[p] as usize..self.part_geom_first[p + 1] as usize]
    }

    /// The chunk of geometry chunk `q` for group `g`, if `g`
    /// needs it.
    pub fn geom_chunk_of(&self, q: usize, g: usize) -> Option<usize> {
        let c = self.geom_chunk[q * self.groups() + g];
        (c != INVALID).then_some(c as usize)
    }

    /// The boxes of cell `c`'s segments (4 values each).
    pub fn boxes_of(&self, c: usize) -> &[f32] {
        &self.cell_boxes
            [4 * self.cell_box_first[c] as usize..4 * self.cell_box_first[c + 1] as usize]
    }

    /// The part of group `g` needing geometry chunk `q`, if any.
    pub fn geom_part_of(&self, q: usize, g: usize) -> Option<usize> {
        let p = self.geom_part[q * self.groups() + g];
        (p != INVALID).then_some(p as usize)
    }

    /// Chunk of the defaults of metric `k`, if the pack has them.
    pub fn defaults_of(&self, k: usize) -> Option<usize> {
        self.defaults_chunk
            .get(k)
            .copied()
            .filter(|&c| c != INVALID)
            .map(|c| c as usize)
    }

    /// Byte range of a chunk.
    pub fn range(&self, chunk: usize) -> (u64, u64) {
        (
            self.chunk_offset[chunk] as u64,
            self.chunk_offset[chunk + 1] as u64,
        )
    }

    /// Hash of a chunk.
    pub fn hash(&self, chunk: usize) -> u64 {
        self.chunk_hash[2 * chunk] as u64 | (self.chunk_hash[2 * chunk + 1] as u64) << 32
    }

    /// The cell of group `g` holding rank `r`, if any (binary search):
    /// its index over all groups.
    pub fn cell_of_rank(&self, g: usize, r: u32) -> Option<usize> {
        let first = self.group_info(g, GROUP_FIRST_CELL) as usize;
        let m = self.group_info(g, GROUP_CELLS) as usize;
        let cr = &self.cell_rank[2 * first..2 * (first + m)];
        // First cell whose end is above r.
        let (mut lo, mut hi) = (0usize, m);
        while lo < hi {
            let mid = (lo + hi) / 2;
            if cr[2 * mid + 1] <= r {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        (lo < m && cr[2 * lo] <= r).then_some(first + lo)
    }

    /// The profiles of group `g` (metric indices), in order.
    pub fn group_profiles(&self, g: usize) -> impl Iterator<Item = usize> + '_ {
        (0..self.profiles.len()).filter(move |&k| self.metric_group[k] as usize == g)
    }
}

/// The routing data of a part's edges.
#[derive(Debug)]
pub struct Edges<'a> {
    /// Source and target, local handles.
    pub end: Cow<'a, [u32]>,
    /// Local arc.
    pub arc: Cow<'a, [u32]>,
    /// `E_*` flags.
    pub flags: &'a [u8],
    /// Per profile of the group: forward, backward times.
    pub w: Vec<Cow<'a, [u32]>>,
}

impl<'a> Edges<'a> {
    fn parse(
        c: &Container<'a>,
        mf: &Manifest,
        g: usize,
        ne: usize,
        handles: usize,
        arcs: usize,
    ) -> Result<Self, Error> {
        let arc = c.u32s("e_arc", Some(ne))?;
        let mut w = Vec::new();
        let mut name = alloc::string::String::new();
        for k in mf.group_profiles(g) {
            name.clear();
            name.push_str("e_w:");
            name.push_str(mf.profiles[k]);
            let s = c.get(&name).ok_or(Error::MissingSection("e_w:<profile>"))?;
            if s.dtype != crate::flat::DType::U32 || s.count != 2 * ne {
                return Err(Error::BadSection("e_w:<profile>"));
            }
            w.push(crate::flat::u32_view(s.bytes));
        }
        let e = Edges {
            end: c.u32s("e_end", Some(2 * ne))?,
            flags: c.u8s("e_flags", Some(ne))?,
            w,
            arc,
        };
        if e.end.iter().any(|&h| h as usize >= handles) {
            return Err(Error::Invalid("edge end"));
        }
        if e.arc.iter().any(|&a| a != INVALID && a as usize >= arcs) {
            return Err(Error::Invalid("edge arc"));
        }
        Ok(e)
    }

    /// Number of edges.
    pub fn count(&self) -> usize {
        self.arc.len()
    }

    /// Weight of edge `e` forward (`fwd`) or backward for metric slot `s`
    /// of the group (its profiles in order, then the length metric: the
    /// edge's length `len` where it is open).
    #[inline]
    pub fn weight(&self, s: usize, e: usize, fwd: bool, len: u32) -> u32 {
        if s < self.w.len() {
            self.w[s][2 * e + if fwd { 0 } else { 1 }]
        } else if self.flags[e] & if fwd { E_FWD } else { E_BWD } != 0 {
            len
        } else {
            INF
        }
    }
}

/// A geometry chunk.
#[derive(Debug)]
pub struct Geom<'a> {
    /// Geometry id.
    pub id: u32,
    /// Length, dm.
    pub len: Cow<'a, [u32]>,
    /// Snapping masks.
    pub mask: Cow<'a, [u32]>,
    /// Monolithic edge ids.
    pub edge_id: Cow<'a, [u32]>,
    /// Monolithic first point of each edge.
    pub point: Cow<'a, [u32]>,
    /// Shape offsets.
    pub shape_first: Cow<'a, [u32]>,
    /// Shapes.
    pub shape_xy: Cow<'a, [f32]>,
    /// Snappable segments.
    pub snap_seg: Cow<'a, [u32]>,
}

impl<'a> Geom<'a> {
    /// Reads and checks geometry chunk `id`.
    pub fn from_bytes(bytes: &'a [u8], id: usize, mf: &Manifest) -> Result<Self, Error> {
        let c = Container::parse(bytes, GEOM_MAGIC, VERSION)?;
        let head = c.u32s("head", Some(2))?;
        let ne = mf.geom_edges[id] as usize;
        if head[0] as usize != id || head[1] as usize != ne {
            return Err(Error::Invalid("geometry header"));
        }
        let g = Geom {
            id: id as u32,
            len: c.u32s("e_len", Some(ne))?,
            mask: c.u32s("e_mask", Some(ne))?,
            edge_id: c.u32s("e_id", Some(ne))?,
            point: c.u32s("e_point", Some(ne))?,
            shape_first: c.u32s("shape_first", Some(ne + 1))?,
            shape_xy: c.f32s("shape_xy", None)?,
            snap_seg: c.u32s("snap_seg", None)?,
        };
        if !g.shape_xy.len().is_multiple_of(2) {
            return Err(Error::BadSection("shape_xy"));
        }
        let np = g.shape_xy.len() / 2;
        check_first_out(&g.shape_first, ne, np, "shape_first")?;
        if g.shape_first.windows(2).any(|w| w[1] - w[0] < 2) {
            return Err(Error::Invalid("edge with fewer than 2 points"));
        }
        if g.shape_xy.iter().any(|v| !v.is_finite()) {
            return Err(Error::Invalid("shape coordinate not finite"));
        }
        if g.point.iter().any(|&p| p >= INVALID / 2) || np >= (INVALID / 2) as usize {
            return Err(Error::Invalid("points"));
        }
        Ok(g)
    }

    /// Number of edges.
    pub fn count(&self) -> usize {
        self.len.len()
    }

    /// Point range of edge `e`.
    #[inline]
    pub fn points(&self, e: u32) -> core::ops::Range<u32> {
        self.shape_first[e as usize]..self.shape_first[e as usize + 1]
    }

    /// Point `i`.
    #[inline]
    pub fn point_xy(&self, i: u32) -> (f64, f64) {
        (
            self.shape_xy[2 * i as usize] as f64,
            self.shape_xy[2 * i as usize + 1] as f64,
        )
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
        if hs.first().is_some_and(|&h| h as usize <= x)
            || hs.last().is_some_and(|&h| h as usize >= handles)
            || hs.windows(2).any(|w| w[0] >= w[1])
        {
            return Err(Error::Invalid("upward heads"));
        }
    }
    Ok(())
}

/// The skeleton T of a group.
#[derive(Debug)]
pub struct Skeleton<'a> {
    /// Its group.
    pub group: u32,
    /// Rank of each vertex.
    pub rank: Cow<'a, [u32]>,
    /// Upward CSR.
    pub up_first_out: Cow<'a, [u32]>,
    /// Upward heads (T-local).
    pub up_head: Cow<'a, [u32]>,
    /// Per cell (of the group) boundary offsets.
    pub boundary_first: Cow<'a, [u32]>,
    /// Boundary vertices (T-local).
    pub boundary: Cow<'a, [u32]>,
    /// Edges between T vertices.
    pub edges: Edges<'a>,
}

impl<'a> Skeleton<'a> {
    /// Reads and checks the skeleton of group `g` against its manifest.
    pub fn from_bytes(bytes: &'a [u8], g: usize, mf: &Manifest) -> Result<Self, Error> {
        let c = Container::parse(bytes, SKELETON_MAGIC, VERSION)?;
        let head = c.u32s("head", Some(2))?;
        let ne = mf.part_edges[mf.t_part(g)] as usize;
        if head[0] as usize != g || head[1] as usize != ne {
            return Err(Error::Invalid("skeleton header"));
        }
        let nt = mf.group_info(g, GROUP_T_NODES) as usize;
        let at = mf.group_info(g, GROUP_T_ARCS) as usize;
        let m = mf.group_info(g, GROUP_CELLS) as usize;
        let first = mf.group_info(g, GROUP_FIRST_CELL) as usize;
        let rank = c.u32s("rank", Some(nt))?;
        let up_first_out = c.u32s("up_first_out", Some(nt + 1))?;
        let up_head = c.u32s("up_head", Some(at))?;
        check_up(&up_first_out, &up_head, nt, nt)?;
        let n = mf.group_info(g, GROUP_RANKS);
        if rank.windows(2).any(|w| w[0] >= w[1]) || rank.last().is_some_and(|&r| r >= n) {
            return Err(Error::Invalid("T ranks"));
        }
        let cells: usize = (first..first + m)
            .map(|i| (mf.cell_rank[2 * i + 1] - mf.cell_rank[2 * i]) as usize)
            .sum();
        if rank.iter().any(|&r| mf.cell_of_rank(g, r).is_some()) || rank.len() + cells != n as usize
        {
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
            if b.first()
                .is_some_and(|&v| rank[v as usize] < mf.cell_rank[2 * (first + i) + 1])
            {
                return Err(Error::Invalid("boundary below its cell"));
            }
        }
        let edges = Edges::parse(&c, mf, g, ne, nt, at)?;
        Ok(Skeleton {
            group: g as u32,
            rank,
            up_first_out,
            up_head,
            boundary_first,
            boundary,
            edges,
        })
    }

    /// Number of vertices.
    pub fn node_count(&self) -> usize {
        self.rank.len()
    }

    /// Boundary of cell `c` (index in the group).
    pub fn boundary_of(&self, c: usize) -> &[u32] {
        &self.boundary[self.boundary_first[c] as usize..self.boundary_first[c + 1] as usize]
    }

    /// T-local id of rank `r`, if a T vertex.
    pub fn local_of_rank(&self, r: u32) -> Option<u32> {
        self.rank.binary_search(&r).ok().map(|i| i as u32)
    }
}

/// The defaults of metric `k`, expanded: 4 values per T arc of its group
/// (weight up, down; middle vertex up, down: `0xFFFFFFFF` for none).
pub fn defaults_from_bytes(bytes: &[u8], k: usize, mf: &Manifest) -> Result<Vec<u32>, Error> {
    let c = Container::parse(bytes, DEFAULTS_MAGIC, VERSION)?;
    let g = mf.metric_group[k] as usize;
    let at = mf.group_info(g, GROUP_T_ARCS) as usize;
    let set = c.u32s("set", Some((2 * at).div_ceil(32)))?;
    let n: usize = set.iter().map(|w| w.count_ones() as usize).sum();
    let (w, mid) = (c.u32s("w", Some(n))?, c.u32s("mid", Some(n))?);
    if (2 * at) % 32 != 0 && set.last().is_some_and(|&x| x >> ((2 * at) % 32) != 0) {
        return Err(Error::Invalid("defaults: bits past the arcs"));
    }
    if mid.iter().any(|&m| m == INVALID) {
        return Err(Error::Invalid("defaults: no middle vertex"));
    }
    let mut ext = [INF, INF, INVALID, INVALID].repeat(at);
    let mut j = 0;
    for i in 0..2 * at {
        if set[i / 32] >> (i % 32) & 1 != 0 {
            let (a, d) = (i / 2, i % 2);
            ext[4 * a + d] = w[j];
            ext[4 * a + 2 + d] = mid[j];
            j += 1;
        }
    }
    Ok(ext)
}

/// A cell chunk.
#[derive(Debug)]
pub struct Cell<'a> {
    /// Cell id (over all groups).
    pub id: u32,
    /// Its group.
    pub group: u32,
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
    /// Reads and checks cell chunk `id` (over all groups) against its
    /// manifest and its group's skeleton.
    pub fn from_bytes(
        bytes: &'a [u8],
        id: usize,
        mf: &Manifest,
        t: &Skeleton,
    ) -> Result<Self, Error> {
        let c = Container::parse(bytes, CELL_MAGIC, VERSION)?;
        let head = c.u32s("head", Some(6))?;
        let g = mf.cell_group(id);
        let local = id - mf.group_info(g, GROUP_FIRST_CELL) as usize;
        let (b, e) = (mf.cell_rank[2 * id], mf.cell_rank[2 * id + 1]);
        let nb = t.boundary_of(local).len();
        let ne = mf.part_edges[mf.cell_part(id)] as usize;
        if t.group as usize != g
            || head[0] as usize != g
            || head[1] as usize != local
            || head[2] != b
            || head[3] != e - b
            || head[4] as usize != nb
            || head[5] as usize != ne
        {
            return Err(Error::Invalid("cell header"));
        }
        let k = (e - b) as usize;
        let up_first_out = c.u32s("up_first_out", Some(k + 1))?;
        let up_head = c.u32s("up_head", None)?;
        check_up(&up_first_out, &up_head, k, k + nb)?;
        let edges = Edges::parse(&c, mf, g, ne, k + nb, up_head.len())?;
        // Every edge has an end in the cell.
        for i in 0..edges.count() {
            if edges.end[2 * i] as usize >= k && edges.end[2 * i + 1] as usize >= k {
                return Err(Error::Invalid("cell edge outside the cell"));
            }
        }
        Ok(Cell {
            id: id as u32,
            group: g as u32,
            rank_begin: b,
            k: k as u32,
            b: nb as u32,
            up_first_out,
            up_head,
            edges,
        })
    }
}
