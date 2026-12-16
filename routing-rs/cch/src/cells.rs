//! The routing pack in cells (the cell pack format 6, PLAN.md M8, M10): for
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
//! the others); a *geometry chunk* (shape, length, id and snapping mask of
//! the edges of one key, in Hilbert order of their midpoints) is needed by exactly one part of each group of its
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
//! Every file and chunk is a [`crate::flat`] container: the manifest and the
//! geometry chunks version 6, the other chunks version 5 (their layout has
//! not changed since format 5). The manifest's `sizes` give the versions of
//! the chunks it names ([`SIZE_GEOM_VERSION`], [`SIZE_PART_VERSION`],
//! [`SIZE_MANIFEST_REVISION`]): a reader refuses a later format from the
//! manifest, before fetching any chunk. Format 5 (float32 shapes, a segment
//! index per geometry chunk) is refused: rebuild with `cch cells`.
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
//! | `sizes`           | u32  | 16    | see [`SIZE_EDGES`] and the following constants (13 to 15: 0) |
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
//! Skeletons, defaults and cells are version 6 since format 6's phase 2
//! (the manifest's `sizes` 11; version 5 held the same arrays as `u32`s,
//! with the edges' ends): their arrays are compressed, BP32 (as the
//! geometry's, below) or StreamVByte ([`crate::svb`]), the counts in the
//! table being of values. The runtime decodes them at load, except the
//! edge weights, kept compressed.
//!
//! **Upward CSR** (T and cells), `n` vertices, `a` arcs: `up_degree`, BP32
//! of each vertex's number of upward arcs (`n` values); `up_head`, 0-1-2-4
//! StreamVByte of `head - prev - 1` per arc, `prev` being the arc's tail
//! for its first arc, then the previous head (heads increase, above the
//! tail; `a` values).
//!
//! **Skeleton T** (magic `OSMRSKEL`) of group `g`, `nT` vertices, `aT` arcs,
//! `E` edges:
//!
//! | name             | type | count  | content |
//! | :--------------- | :--- | :----- | :------ |
//! | `head`           | u32  | 2      | group, `E` |
//! | `rank`           | BP32 | nT     | rank of each T vertex, increasing (T-local ids follow), as gaps (`r - prev - 1`, the first from −1) |
//! | `up_degree`, `up_head` | | nT, aT | upward CSR of T (above; heads are T-local) |
//! | `boundary_count` | BP32 | Mg     | per cell of the group, its number of boundary vertices |
//! | `boundary`       | BP32 | ...    | its boundary vertices, T-local ids, increasing, as gaps per cell |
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
//! | `w`   | BP32 | S           | the weight of each direction set, in order |
//! | `mid` | BP32 | S           | its middle vertex's rank `m` as `rank(tail) - 1 - m` (it ranks below the arc's tail) |
//!
//! Decoding them needs the group's skeleton (the ranks of the arcs' tails).
//!
//! **Cell** (magic `OSMRCELL`), `k` vertices, `B` boundary vertices, `a`
//! arcs, `E` edges. Local vertex handles: `0..k` are the cell's ranks from
//! its first one, `k + i` is its boundary vertex `i`.
//!
//! | name           | type | count | content |
//! | :------------- | :--- | :---- | :------ |
//! | `head`         | u32  | 6     | group, cell (in the group), first rank, `k`, `B`, `E` |
//! | `up_degree`, `up_head` | | k, a | upward CSR of the cell's vertices (above; heads are local handles, boundary ones last) |
//! | edge sections  |      |       | routing data of its edges (below) |
//!
//! **Edge sections** (T and cells). An edge's source and target (first and
//! last shape point, local handles, T-local for T) are its arc's ends, the
//! lower one first when bit 0 of its flags is set; a loop's are its vertex.
//!
//! | name          | type | count  | content |
//! | :------------ | :--- | :----- | :------ |
//! | `e_arc`       | BP32 | E      | the local arc joining its ends, plus 1 (0 for a loop) |
//! | `e_loop`      | BP32 | loops  | the vertex of each loop, in order |
//! | `e_flags`     | BP32 | E      | bit 0: the source is the lower end of the arc; bit 1: open forward to some profile of the group; bit 2: backward |
//! | `e_w:<prof>`  | BP32 | 2 E    | per profile of the group: travel time forward, backward, plus 1 (0: closed) |
//!
//! **Geometry** (magic `OSMRGEOM`, version 6), `E` edges (in Hilbert order
//! of the centres of their extents: the snapping tree of a chunk, built by
//! the runtime on the first snap that reaches it, has a leaf per 16 edges in
//! this order; every segment of every edge can be snapped to), `P` shape
//! points. Coordinates are integers on the grid of 0.1 frame unit (the
//! frame coordinate of `n` is the float32 nearest to `n / 10`, the
//! monolithic pack's value bit for bit), from the origin `(min x, min y)` of
//! the chunk's box. BP32 is the block bit-packing of the map chunks
//! ([`crate::bp32`]); zigzag maps signed values to unsigned.
//!
//! | name           | type | count  | content |
//! | :------------- | :--- | :----- | :------ |
//! | `head`         | u32  | 8      | geometry id, `E`, `P`, the grid in thousandths of a frame unit (100), the box of the points on the grid (min x, min y, max x, max y, as i32) |
//! | `e_mask`       | u8   | W E    | metrics that may snap to each edge (bit k: metric k; as the monolithic pack derives it), `W` = ⌈metrics / 8⌉ bytes each, little-endian |
//! | `e_len`        | u8   | bytes  | BP32 of the lengths (decimetres) |
//! | `e_id`         | u8   | bytes  | the edges' ids in the monolithic pack: zigzag LEB128 deltas, the first from 0 |
//! | `shape_counts` | u8   | bytes  | BP32 of each edge's points minus 2 |
//! | `pt_anchors`   | u8   | bytes  | BP32 of the zigzag deltas of each edge's first point (x, y) from the previous edge's (the first from the origin) |
//! | `pt_deltas`    | u8   | bytes  | BP32 of the zigzag deltas (x, y) of each other point from the previous one, edge after edge: 2 (P − E) values |
//!
//! The runtime decodes the lengths, ids, shape offsets and first points at
//! load (21 bytes per edge) and walks the block headers of `pt_deltas` (the
//! byte offset of each block of 32 values: an edge's points are decoded
//! from its block); the points are decoded per edge when a snap or a route
//! needs them.
//!
//! Metrics are the profiles, then the length metric (`e_len` where an arc
//! exists in that direction, on the arcs of its group), as in the
//! monolithic pack.

use crate::bp32;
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
/// Format version of the cells, skeletons and defaults: 6, their compact
/// sections (format 6, phase 2: StreamVByte heads, BP32 degrees, ranks,
/// boundaries and arcs, edge ends from their arcs, compact weights); 5
/// before (`u32` arrays).
pub const VERSION: u32 = 6;
/// Format version of the manifest (format 6).
pub const MANIFEST_VERSION: u32 = 6;
/// Format version of the geometry chunks (format 6: BP32 shapes on the 0.1
/// grid, edges in Hilbert order).
pub const GEOM_VERSION: u32 = 6;
/// The manifest's revision within its version ([`SIZE_MANIFEST_REVISION`]).
pub const MANIFEST_REVISION: u32 = 1;
/// The grid of the geometry chunks' coordinates, in thousandths of a frame
/// unit (0.1).
pub const QUANTUM_MM: u32 = 100;
/// Length of a geometry chunk's `head`.
pub const GEOM_HEAD: usize = 8;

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
/// The version of the geometry chunks ([`GEOM_VERSION`]); a reader refuses
/// a manifest naming another (a later format) before fetching any chunk.
pub const SIZE_GEOM_VERSION: usize = 10;
/// The version of the cell, skeleton and defaults chunks ([`VERSION`]).
pub const SIZE_PART_VERSION: usize = 11;
/// The manifest's revision ([`MANIFEST_REVISION`]).
pub const SIZE_MANIFEST_REVISION: usize = 12;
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
        let c = Container::parse(bytes, MANIFEST_MAGIC, MANIFEST_VERSION)?;
        let frame = c.f64s("frame", None)?;
        if frame.len() < 7 {
            return Err(Error::BadSection("frame"));
        }
        let profiles = profile_names(&c)?;
        let sizes = c.u32s("sizes", Some(SIZES))?;
        let named = [
            sizes[SIZE_GEOM_VERSION],
            sizes[SIZE_PART_VERSION],
            sizes[SIZE_MANIFEST_REVISION],
        ];
        let known = [GEOM_VERSION, VERSION, MANIFEST_REVISION];
        if named != known {
            return Err(Error::Invalid(if named < known {
                "the manifest names older chunk versions (cells, skeletons and defaults of \
                 format 5 before its phase 2): cut the pack again with cch cells"
            } else {
                "the manifest names chunk versions this reader does not know (a later format)"
            }));
        }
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
    pub flags: Vec<u8>,
    /// Per profile of the group: forward, backward times (`w + 1`, 0 for
    /// closed: [`INF`]).
    pub w: Vec<Packed<'a>>,
}

/// A BP32 stream ([`crate::bp32`]) and the offsets of its blocks (4 bytes
/// per 32 values): read whole, in order, or one value at a time.
#[derive(Debug)]
pub struct Packed<'a> {
    bytes: Cow<'a, [u8]>,
    blocks: Vec<u32>,
    count: usize,
}

impl<'a> Packed<'a> {
    /// Checks a stream of `count` values (its block structure).
    pub fn new(bytes: &'a [u8], count: usize, what: &'static str) -> Result<Self, Error> {
        let blocks = bp32::blocks(bytes, count).map_err(|_| Error::BadSection(what))?;
        Ok(Packed {
            bytes: Cow::Borrowed(bytes),
            blocks,
            count,
        })
    }

    /// The same stream, its bytes copied if borrowed.
    pub fn into_owned(self) -> Packed<'static> {
        Packed {
            bytes: Cow::Owned(self.bytes.into_owned()),
            blocks: self.blocks,
            count: self.count,
        }
    }

    /// Number of values.
    pub fn len(&self) -> usize {
        self.count
    }

    /// Whether it has no value.
    pub fn is_empty(&self) -> bool {
        self.count == 0
    }

    /// Value `i` (`None` past the end).
    #[inline]
    pub fn get(&self, i: usize) -> Option<u32> {
        let mut v = None;
        bp32::for_range(&self.bytes, &self.blocks, self.count, i, 1, |x| {
            v = Some(x);
            Ok(())
        })
        .ok()?;
        v
    }

    /// Every value, into `out` (cleared first).
    pub fn decode_into(&self, out: &mut Vec<u32>) -> Result<(), Error> {
        out.clear();
        out.resize(self.count, 0);
        bp32::shared::decode(&self.bytes, self.count, out)
            .map(|_| ())
            .map_err(|_| Error::BadSection("BP32"))
    }

    /// Bytes held: the stream (if owned) and its block offsets.
    pub fn heap_bytes(&self) -> usize {
        let own = match &self.bytes {
            Cow::Owned(b) => b.len(),
            Cow::Borrowed(_) => 0,
        };
        own + 4 * self.blocks.len()
    }
}

impl<'a> Edges<'a> {
    /// The edge sections of a part whose upward CSR (over `handles` local
    /// handles) is `first_out`, `head`: each edge's arc, its ends from the
    /// arc (lower end first unless flagged) or, for a loop, from `e_loop`.
    fn parse(
        c: &Container<'a>,
        mf: &Manifest,
        g: usize,
        ne: usize,
        handles: usize,
        first_out: &[u32],
        head: &[u32],
    ) -> Result<Self, Error> {
        let mut arc =
            bp32::decode(c.u8s("e_arc", None)?, ne).map_err(|_| Error::BadSection("e_arc"))?;
        let flags: Vec<u8> = bp32::decode(c.u8s("e_flags", None)?, ne)
            .map_err(|_| Error::BadSection("e_flags"))?
            .into_iter()
            .map(|f| u8::try_from(f).map_err(|_| Error::Invalid("e_flags")))
            .collect::<Result<_, _>>()?;
        let mut loops = 0usize;
        for a in &mut arc {
            *a = a.wrapping_sub(1);
            if *a == INVALID {
                loops += 1;
            } else if *a as usize >= head.len() {
                return Err(Error::Invalid("edge arc"));
            }
        }
        let lv =
            bp32::decode(c.u8s("e_loop", None)?, loops).map_err(|_| Error::BadSection("e_loop"))?;
        let mut end = Vec::with_capacity(2 * ne);
        let mut j = 0;
        for (i, &a) in arc.iter().enumerate() {
            if a == INVALID {
                let v = lv[j];
                j += 1;
                end.extend_from_slice(&[v, v]);
                continue;
            }
            let tail = (first_out.partition_point(|&o| o <= a) - 1) as u32;
            let hi = head[a as usize];
            if flags[i] & E_SOURCE_LOW != 0 {
                end.extend_from_slice(&[tail, hi]);
            } else {
                end.extend_from_slice(&[hi, tail]);
            }
        }
        let mut w = Vec::new();
        let mut name = alloc::string::String::new();
        for k in mf.group_profiles(g) {
            name.clear();
            name.push_str("e_w:");
            name.push_str(mf.profiles[k]);
            let s = c.get(&name).ok_or(Error::MissingSection("e_w:<profile>"))?;
            if s.dtype != crate::flat::DType::U8 {
                return Err(Error::BadSection("e_w:<profile>"));
            }
            w.push(Packed::new(s.bytes, 2 * ne, "e_w:<profile>")?);
        }
        let e = Edges {
            end: Cow::Owned(end),
            flags,
            w,
            arc: Cow::Owned(arc),
        };
        if e.end.iter().any(|&h| h as usize >= handles) {
            return Err(Error::Invalid("edge end"));
        }
        Ok(e)
    }

    /// Number of edges.
    pub fn count(&self) -> usize {
        self.arc.len()
    }

    /// The same edges, owning their arrays (the chunk's bytes can go).
    pub fn into_owned(self) -> Edges<'static> {
        Edges {
            end: Cow::Owned(self.end.into_owned()),
            arc: Cow::Owned(self.arc.into_owned()),
            flags: self.flags,
            w: self.w.into_iter().map(Packed::into_owned).collect(),
        }
    }

    /// Bytes held by the arrays it owns.
    pub fn heap_bytes(&self) -> usize {
        let own = |c: &Cow<[u32]>| match c {
            Cow::Owned(v) => 4 * v.len(),
            Cow::Borrowed(_) => 0,
        };
        own(&self.end)
            + own(&self.arc)
            + self.flags.len()
            + self.w.iter().map(Packed::heap_bytes).sum::<usize>()
    }

    /// Weight of edge `e` forward (`fwd`) or backward for metric slot `s`
    /// of the group (its profiles in order, then the length metric: the
    /// edge's length `len` where it is open).
    #[inline]
    pub fn weight(&self, s: usize, e: usize, fwd: bool, len: u32) -> u32 {
        if s < self.w.len() {
            // Checked at load: a value past the end cannot be (closed).
            self.w[s]
                .get(2 * e + if fwd { 0 } else { 1 })
                .map_or(INF, |v| v.wrapping_sub(1))
        } else if self.flags[e] & if fwd { E_FWD } else { E_BWD } != 0 {
            len
        } else {
            INF
        }
    }
}

/// A geometry chunk (format 6): the edges' lengths, ids and shape offsets
/// and the first point of each edge decoded at load (21 bytes per edge);
/// the other points stay BP32 deltas, decoded per edge
/// ([`Geom::edges_xy`]) from the offset of their block (4 bytes per 32
/// values).
#[derive(Debug)]
pub struct Geom<'a> {
    /// Geometry id.
    pub id: u32,
    /// Extent of its points on the grid (min x, min y, max x, max y, units
    /// of 0.1): the origin of `anchor`.
    pub grid_box: [i32; 4],
    /// Length, dm.
    pub len: Vec<u32>,
    /// Snapping masks, `mask_bytes` bytes per edge (little-endian;
    /// [`mask_bytes`]).
    mask: &'a [u8],
    mask_bytes: usize,
    /// Monolithic edge ids.
    pub edge_id: Vec<u32>,
    /// Shape offsets.
    pub shape_first: Vec<u32>,
    /// First point of each edge, grid units from the origin.
    anchor: Vec<[u32; 2]>,
    /// The other points: per edge, the zigzag deltas `dx, dy` of each point
    /// from the previous one (BP32), and the byte offset of each block.
    deltas: &'a [u8],
    blocks: Vec<u32>,
}

/// A frame coordinate of the grid: `n` tenths.
#[inline]
pub fn grid_f32(n: i64) -> f32 {
    (n as f64 / 10.0) as f32
}

/// The grid value of a frame coordinate on the grid ([`grid_f32`] gives it
/// back bit for bit); `None` for a value off the grid, and for -0 (it
/// would come back as 0).
pub fn grid_of(v: f32) -> Option<i32> {
    if !v.is_finite() || v.abs() > 1.0e8 {
        return None;
    }
    let n = (v as f64 * 10.0).round() as i64;
    // f32 rounding moves a value by up to half an ulp: the nearest tenth is
    // one of a few.
    (n - 3..=n + 3)
        .find(|&m| grid_f32(m).to_bits() == v.to_bits())
        .map(|m| m as i32)
}

impl<'a> Geom<'a> {
    /// Reads and checks geometry chunk `id`: the sections' sizes and
    /// structure, the edge ids, the shape offsets and the first points (in
    /// the chunk's box); the other points are checked when decoded.
    pub fn from_bytes(bytes: &'a [u8], id: usize, mf: &Manifest) -> Result<Self, Error> {
        let c = Container::parse(bytes, GEOM_MAGIC, GEOM_VERSION)?;
        let head = c.u32s("head", Some(GEOM_HEAD))?;
        let ne = mf.geom_edges[id] as usize;
        let np = head[2] as usize;
        let grid_box = [
            head[4] as i32,
            head[5] as i32,
            head[6] as i32,
            head[7] as i32,
        ];
        if head[0] as usize != id
            || head[1] as usize != ne
            || head[3] != QUANTUM_MM
            || np < 2 * ne
            || np >= (INVALID / 2) as usize
            || (ne > 0 && (grid_box[0] > grid_box[2] || grid_box[1] > grid_box[3]))
        {
            return Err(Error::Invalid("geometry header"));
        }
        let bp = |name: &'static str| move |_| Error::BadSection(name);
        let mask_bytes = mask_bytes(mf.sizes[SIZE_METRICS] as usize);
        let mask = c.u8s("e_mask", Some(ne * mask_bytes))?;
        let len = bp32::decode(c.u8s("e_len", None)?, ne).map_err(bp("e_len"))?;
        let edge_id = bp32::decode_deltas(c.u8s("e_id", None)?, ne, mf.sizes[SIZE_EDGES])
            .map_err(bp("e_id"))?;
        let counts = bp32::decode(c.u8s("shape_counts", None)?, ne).map_err(bp("shape_counts"))?;
        let mut shape_first = Vec::with_capacity(ne + 1);
        let mut at = 0u64;
        shape_first.push(0);
        for &n in &counts {
            at += n as u64 + 2;
            if at > np as u64 {
                return Err(Error::BadSection("shape_counts"));
            }
            shape_first.push(at as u32);
        }
        drop(counts);
        if at != np as u64 {
            return Err(Error::BadSection("shape_counts"));
        }
        let raw = bp32::decode(c.u8s("pt_anchors", None)?, 2 * ne).map_err(bp("pt_anchors"))?;
        let (w, h) = (
            grid_box[2] as i64 - grid_box[0] as i64,
            grid_box[3] as i64 - grid_box[1] as i64,
        );
        let (mut x, mut y) = (0i64, 0i64);
        let mut anchor = Vec::with_capacity(ne);
        for d in raw.as_chunks::<2>().0 {
            x += bp32::unzigzag32(d[0]) as i64;
            y += bp32::unzigzag32(d[1]) as i64;
            if !(0..=w).contains(&x) || !(0..=h).contains(&y) {
                return Err(Error::Invalid("geometry point outside its chunk's box"));
            }
            anchor.push([x as u32, y as u32]);
        }
        let deltas = c.u8s("pt_deltas", None)?;
        let blocks = bp32::blocks(deltas, 2 * (np - ne)).map_err(bp("pt_deltas"))?;
        Ok(Geom {
            id: id as u32,
            grid_box,
            len,
            mask,
            mask_bytes,
            edge_id,
            shape_first,
            anchor,
            deltas,
            blocks,
        })
    }

    /// Number of edges.
    pub fn count(&self) -> usize {
        self.len.len()
    }

    /// Bytes held besides the chunk's.
    pub fn heap_bytes(&self) -> usize {
        4 * (self.len.capacity()
            + self.edge_id.capacity()
            + self.shape_first.capacity()
            + 2 * self.anchor.capacity()
            + self.blocks.capacity())
    }

    /// Number of points of edge `e`.
    #[inline]
    pub fn point_count(&self, e: u32) -> u32 {
        self.shape_first[e as usize + 1] - self.shape_first[e as usize]
    }

    /// The metrics that may snap to edge `e`.
    #[inline]
    pub fn edge_mask(&self, e: u32) -> u32 {
        let b = &self.mask[e as usize * self.mask_bytes..][..self.mask_bytes];
        b.iter().rev().fold(0, |m, &x| m << 8 | x as u32)
    }

    /// The extent of the points, frame coordinates (each point's
    /// coordinates are within it).
    pub fn bbox(&self) -> [f32; 4] {
        if self.count() == 0 {
            return crate::snap::EMPTY;
        }
        self.grid_box.map(|v| grid_f32(v as i64))
    }

    /// Appends the points of edges `e0..e1` (in order, each edge's in
    /// order, frame coordinates) to `out`. Fails on a corrupt stream or a
    /// point outside the chunk's box.
    pub fn edges_xy(&self, e0: u32, e1: u32, out: &mut Vec<[f32; 2]>) -> Result<(), Error> {
        if e0 >= e1 {
            return Ok(());
        }
        let ne = self.count();
        if e1 as usize > ne {
            return Err(Error::Invalid("no such edge"));
        }
        let total = 2 * (*self.shape_first.last().unwrap_or(&0) as usize - ne);
        let inner = |e: u32| 2 * (self.shape_first[e as usize] as usize - e as usize);
        let (first, last) = (inner(e0), inner(e1));
        let [ox, oy] = [self.grid_box[0] as i64, self.grid_box[1] as i64];
        let (w, h) = (self.grid_box[2] as i64 - ox, self.grid_box[3] as i64 - oy);
        out.reserve((self.shape_first[e1 as usize] - self.shape_first[e0 as usize]) as usize);
        // Every edge has at least two points: one delta (two values) or
        // more after its anchor. More than a block's worth of values (the
        // edges of a snapping leaf) go through a cursor unpacking whole
        // blocks, edge by edge; fewer (a path edge of a polyline) are read
        // alone (bp32::for_range), each delta added as it comes (a closure
        // that made the leaves' loop slower in wasm).
        let n = last - first;
        if n > 32 {
            let bad = |_| Error::BadSection("pt_deltas");
            let mut cur = bp32::Cursor::at(self.deltas, &self.blocks, total, first).map_err(bad)?;
            for e in e0..e1 {
                let [ax, ay] = self.anchor[e as usize];
                let (mut x, mut y) = (ax as i64, ay as i64);
                out.push([grid_f32(ox + x), grid_f32(oy + y)]);
                for _ in 1..self.point_count(e) {
                    x += bp32::unzigzag32(cur.next_value().map_err(bad)?) as i64;
                    y += bp32::unzigzag32(cur.next_value().map_err(bad)?) as i64;
                    if !(0..=w).contains(&x) || !(0..=h).contains(&y) {
                        return Err(Error::Invalid("geometry point outside its chunk's box"));
                    }
                    out.push([grid_f32(ox + x), grid_f32(oy + y)]);
                }
            }
            return Ok(());
        }
        let anchor = |e: u32, out: &mut Vec<[f32; 2]>| {
            let [ax, ay] = self.anchor[e as usize];
            out.push([grid_f32(ox + ax as i64), grid_f32(oy + ay as i64)]);
            (ax as i64, ay as i64, self.point_count(e) - 1)
        };
        let mut e = e0;
        let (mut x, mut y, mut left) = anchor(e, out);
        let mut dx: Option<i64> = None;
        let f = |v: u32| {
            let d = bp32::unzigzag32(v) as i64;
            let Some(ddx) = dx.take() else {
                dx = Some(d);
                return Ok(());
            };
            x += ddx;
            y += d;
            if !(0..=w).contains(&x) || !(0..=h).contains(&y) {
                return Err(Error::Invalid("geometry point outside its chunk's box"));
            }
            out.push([grid_f32(ox + x), grid_f32(oy + y)]);
            left -= 1;
            if left == 0 {
                e += 1;
                if e < e1 {
                    (x, y, left) = anchor(e, out);
                }
            }
            Ok(())
        };
        bp32::for_range(self.deltas, &self.blocks, total, first, n, f).map_err(|e| match e {
            Error::BadSection(_) => Error::BadSection("pt_deltas"),
            e => e,
        })
    }
}

/// Bytes of an edge's snapping mask for `metrics` metrics (1 up to 8).
pub fn mask_bytes(metrics: usize) -> usize {
    metrics.div_ceil(8).max(1)
}

/// The upward CSR of `k` vertices from its sections (format 6 of the
/// parts): `up_degree`, the BP32 of each vertex's number of upward arcs, and
/// `up_head`, the 0-1-2-4 StreamVByte ([`crate::svb`]) of the deltas of its
/// heads, each `h - prev - 1` from the previous head (from the vertex itself
/// for the first): heads strictly increasing above their tail by
/// construction, checked below `handles`.
fn read_up(c: &Container, k: usize, handles: usize) -> Result<(Vec<u32>, Vec<u32>), Error> {
    let deg =
        bp32::decode(c.u8s("up_degree", None)?, k).map_err(|_| Error::BadSection("up_degree"))?;
    let mut first = Vec::with_capacity(k + 1);
    first.push(0u32);
    let mut a = 0u64;
    for d in deg {
        a += d as u64;
        if a >= (INVALID / 2) as u64 {
            return Err(Error::Invalid("upward degrees"));
        }
        first.push(a as u32);
    }
    let mut head = crate::svb::decode(c.u8s("up_head", None)?, a as usize)?;
    for x in 0..k {
        let mut prev = x as u64;
        for h in &mut head[first[x] as usize..first[x + 1] as usize] {
            prev += 1 + *h as u64;
            if prev >= handles as u64 {
                return Err(Error::Invalid("upward heads"));
            }
            *h = prev as u32;
        }
    }
    Ok((first, head))
}

/// The upward deltas of a CSR (writer side of [`read_up`]): the degrees and
/// the head deltas.
pub fn up_deltas(first_out: &[u32], head: &[u32]) -> (Vec<u32>, Vec<u32>) {
    let k = first_out.len() - 1;
    let mut deg = Vec::with_capacity(k);
    let mut d = Vec::with_capacity(head.len());
    for x in 0..k {
        let mut prev = x as u32;
        for &h in &head[first_out[x] as usize..first_out[x + 1] as usize] {
            d.push(h - prev - 1);
            prev = h;
        }
        deg.push(first_out[x + 1] - first_out[x]);
    }
    (deg, d)
}

/// Gaps of an increasing list (`v - prev - 1`, from `prev = -1`): the
/// writer side of [`from_gaps`].
pub fn gaps(v: &[u32]) -> Vec<u32> {
    let mut prev = -1i64;
    v.iter()
        .map(|&x| {
            let g = (x as i64 - prev - 1) as u32;
            prev = x as i64;
            g
        })
        .collect()
}

/// An increasing list below `bound` from the BP32 of its gaps ([`gaps`]).
fn from_gaps(
    bytes: &[u8],
    count: usize,
    bound: u32,
    what: &'static str,
) -> Result<Vec<u32>, Error> {
    let mut v = bp32::decode(bytes, count).map_err(|_| Error::BadSection(what))?;
    let mut prev = -1i64;
    for x in &mut v {
        prev += 1 + *x as i64;
        if prev >= bound as i64 {
            return Err(Error::Invalid(what));
        }
        *x = prev as u32;
    }
    Ok(v)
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
        let n = mf.group_info(g, GROUP_RANKS);
        let rank = from_gaps(c.u8s("rank", None)?, nt, n, "rank")?;
        let (up_first_out, up_head) = read_up(&c, nt, nt)?;
        if up_head.len() != at {
            return Err(Error::BadSection("up_head"));
        }
        let cells: usize = (first..first + m)
            .map(|i| (mf.cell_rank[2 * i + 1] - mf.cell_rank[2 * i]) as usize)
            .sum();
        if rank.iter().any(|&r| mf.cell_of_rank(g, r).is_some()) || rank.len() + cells != n as usize
        {
            return Err(Error::Invalid("T and cells do not partition the ranks"));
        }
        let counts = bp32::decode(c.u8s("boundary_count", None)?, m)
            .map_err(|_| Error::BadSection("boundary_count"))?;
        let mut boundary_first = Vec::with_capacity(m + 1);
        boundary_first.push(0u32);
        let mut nb = 0u64;
        for &x in &counts {
            nb += x as u64;
            if nb > nt as u64 * m as u64 || nb >= (INVALID / 2) as u64 {
                return Err(Error::Invalid("boundary"));
            }
            boundary_first.push(nb as u32);
        }
        let mut boundary = bp32::decode(c.u8s("boundary", None)?, nb as usize)
            .map_err(|_| Error::BadSection("boundary"))?;
        for i in 0..m {
            let b = &mut boundary[boundary_first[i] as usize..boundary_first[i + 1] as usize];
            let mut prev = -1i64;
            for v in b.iter_mut() {
                prev += 1 + *v as i64;
                if prev >= nt as i64 {
                    return Err(Error::Invalid("boundary"));
                }
                *v = prev as u32;
            }
            // Boundary vertices rank above the whole cell.
            if b.first()
                .is_some_and(|&v| rank[v as usize] < mf.cell_rank[2 * (first + i) + 1])
            {
                return Err(Error::Invalid("boundary below its cell"));
            }
        }
        let edges = Edges::parse(&c, mf, g, ne, nt, &up_first_out, &up_head)?;
        Ok(Skeleton {
            group: g as u32,
            rank: Cow::Owned(rank),
            up_first_out: Cow::Owned(up_first_out),
            up_head: Cow::Owned(up_head),
            boundary_first: Cow::Owned(boundary_first),
            boundary: Cow::Owned(boundary),
            edges,
        })
    }

    /// Number of vertices.
    pub fn node_count(&self) -> usize {
        self.rank.len()
    }

    /// The same skeleton, owning its arrays (the chunk's bytes can go).
    pub fn into_owned(self) -> Skeleton<'static> {
        Skeleton {
            group: self.group,
            rank: Cow::Owned(self.rank.into_owned()),
            up_first_out: Cow::Owned(self.up_first_out.into_owned()),
            up_head: Cow::Owned(self.up_head.into_owned()),
            boundary_first: Cow::Owned(self.boundary_first.into_owned()),
            boundary: Cow::Owned(self.boundary.into_owned()),
            edges: self.edges.into_owned(),
        }
    }

    /// Bytes of its arrays.
    pub fn heap_bytes(&self) -> usize {
        4 * (self.rank.len()
            + self.up_first_out.len()
            + self.up_head.len()
            + self.boundary_first.len()
            + self.boundary.len())
            + self.edges.heap_bytes()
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
/// (weight up, down; middle vertex up, down: `0xFFFFFFFF` for none), from
/// the chunk (format 6): `set`, a bit per arc direction (arc `a` up at bit
/// `2a`, down `2a + 1`); `w`, the BP32 weights of the directions set;
/// `mid`, the BP32 of `rank(tail) - 1 - mid` per direction set (the middle
/// vertex ranks below the arc's tail, a T vertex of the group's skeleton
/// `t`).
pub fn defaults_from_bytes(
    bytes: &[u8],
    k: usize,
    mf: &Manifest,
    t: &Skeleton,
) -> Result<Vec<u32>, Error> {
    let c = Container::parse(bytes, DEFAULTS_MAGIC, VERSION)?;
    let g = mf.metric_group[k] as usize;
    let at = mf.group_info(g, GROUP_T_ARCS) as usize;
    if t.group as usize != g || t.up_head.len() != at {
        return Err(Error::Invalid("defaults of another skeleton"));
    }
    let set = c.u32s("set", Some((2 * at).div_ceil(32)))?;
    let n: usize = set.iter().map(|w| w.count_ones() as usize).sum();
    if (2 * at) % 32 != 0 && set.last().is_some_and(|&x| x >> ((2 * at) % 32) != 0) {
        return Err(Error::Invalid("defaults: bits past the arcs"));
    }
    let w = bp32::decode(c.u8s("w", None)?, n).map_err(|_| Error::BadSection("w"))?;
    let mid = bp32::decode(c.u8s("mid", None)?, n).map_err(|_| Error::BadSection("mid"))?;
    if w.contains(&INF) {
        return Err(Error::Invalid("defaults: weight"));
    }
    let mut ext = [INF, INF, INVALID, INVALID].repeat(at);
    let mut j = 0;
    for u in 0..t.node_count() {
        let ru = t.rank[u];
        for a in t.up_first_out[u] as usize..t.up_first_out[u + 1] as usize {
            for d in 0..2 {
                let i = 2 * a + d;
                if set[i / 32] >> (i % 32) & 1 != 0 {
                    if mid[j] >= ru {
                        return Err(Error::Invalid("defaults: middle vertex"));
                    }
                    ext[4 * a + d] = w[j];
                    ext[4 * a + 2 + d] = ru - 1 - mid[j];
                    j += 1;
                }
            }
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
        let (up_first_out, up_head) = read_up(&c, k, k + nb)?;
        let edges = Edges::parse(&c, mf, g, ne, k + nb, &up_first_out, &up_head)?;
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
            up_first_out: Cow::Owned(up_first_out),
            up_head: Cow::Owned(up_head),
            edges,
        })
    }

    /// The same cell, owning its arrays (the chunk's bytes can go).
    pub fn into_owned(self) -> Cell<'static> {
        Cell {
            id: self.id,
            group: self.group,
            rank_begin: self.rank_begin,
            k: self.k,
            b: self.b,
            up_first_out: Cow::Owned(self.up_first_out.into_owned()),
            up_head: Cow::Owned(self.up_head.into_owned()),
            edges: self.edges.into_owned(),
        }
    }

    /// Bytes of its arrays.
    pub fn heap_bytes(&self) -> usize {
        4 * (self.up_first_out.len() + self.up_head.len()) + self.edges.heap_bytes()
    }
}
