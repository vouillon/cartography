//! The routing pack in cells (format 9, M8/M10 phase 3): per profile group,
//! its CCH cut along its separator tree into self-contained cell chunks
//! (`OSMRCELL`) and path-wise precomputed separator pieces (`OSMRSEPP` +
//! per-metric `OSMRSEPM`), with edge geometry in shared chunks (`OSMRGEOM`),
//! a small root manifest (`NAME.rcells`) and optional spatial index pages
//! (`NAME.rcellsidx`, `OSMRCPAG`), all content-hashed with `SHA-256/128`.
//!
//! # The cut (per group)
//!
//! - **Cells** (`0..M_g`): contiguous rank ranges made of whole sibling
//!   subtrees of the separator tree ([`crate::SeparatorTree`]).
//! - **Separator pieces** (`0..S_g`): the non-cell nodes of the separator tree
//!   above the cells, partitioned into a tree of pieces. An *internal* piece
//!   is one separator node owning exact contiguous ranks `[own_begin, end)`;
//!   a *leaf* piece coalesces a small subtree of separator nodes above cells
//!   and owns all non-cell ranks in `[begin, end)`. Every upward arc of a
//!   vertex in piece `p` goes to `p` itself or to a strict ancestor piece of
//!   `p`, and `max_rank(p) < min_rank(parent(p))` strictly.
//! - **Dense ancestor-local IDs**: for any piece `p` with ancestor chain
//!   `p = p_0, p_1, ..., p_d` (up to the group's root), the chain's vertices
//!   form a dense ID space `0..total` in ascending rank order (`anc_first[j]`
//!   is the start of `p_j`'s `k_j` vertices, derived purely from
//!   `piece_nodes` in the root manifest). `OSMRSEPP`'s `up_head` and
//!   `OSMRCELL`'s `boundary` both use this dense ID space, keeping
//!   0-1-2-4 StreamVByte heads ~0.3 B/arc and requiring zero global-rank
//!   lookups during queries or unpacking.
//!
//! # Turn restrictions (format 9)
//!
//! The topology of a group that obeys turn restrictions has copies of vertices
//! ([`crate::copies`]). A copy comes just before its vertex in the order and
//! in the same node of the separator tree, so all the arcs of an edge stay in
//! the part that owns the edge. Those of a direction that are not simply its
//! arc from vertex to vertex are listed there ([`Moved`]): three sections,
//! absent from the parts without any.
//!
//! # Paging & Content Hashing
//!
//! - When `pages > 0`, per-cell metadata (`cell_rank`, `cell_bbox`,
//!   `cell_boxes`, `cell_mask`, `cell_stats`, cell/geometry chunk ranges and
//!   hashes) lives in self-contained `OSMRCPAG` pages inside `NAME.rcellsidx`.
//!   When `pages == 0` (small extracts), those sections are stored inline in
//!   `NAME.rcells`.
//! - Every chunk and index page is content-hashed with [`crate::sha256::sha256_128`]
//!   (first 16 bytes of SHA-256), matching map manifests (v8) and browser
//!   Web Crypto (`crypto.subtle.digest('SHA-256', ...)`).
//!
//! # Names
//!
//! The chunks and the pages are in the files of the manifest's own name, unless
//! it has a section `data_file` (`u8`), the name of the file of chunks, next to
//! it (`DATA.rchunks`; the pages: `DATA.rcellsidx`; see [`is_data_name`]).
//! Without turn restrictions, its version is then [`NAMED_VERSION`] instead of
//! [`VERSION_7`]; with them it is [`VERSION`] in both cases. Nothing else
//! changes.

use crate::bp32;
use crate::customize::{EDGE, How, NO_HOW, Pair};
use crate::flat::Container;
use crate::sha256::sha256_128;
use crate::{Error, INF, INVALID, check_first_out};
use alloc::borrow::Cow;
use alloc::collections::BTreeMap;
use alloc::string::String;
use alloc::vec;
use alloc::vec::Vec;

/// Manifest magic (`NAME.rcells`).
pub const MANIFEST_MAGIC: &[u8; 8] = b"OSMRCMAN";
/// Manifest index page magic (`NAME.rcellsidx`).
pub const PAGE_MAGIC: &[u8; 8] = b"OSMRCPAG";
/// Separator piece topology + edges magic.
pub const PIECE_MAGIC: &[u8; 8] = b"OSMRSEPP";
/// Separator piece precomputed metric weights + unpack mids magic.
pub const PIECE_METRIC_MAGIC: &[u8; 8] = b"OSMRSEPM";
/// Cell magic.
pub const CELL_MAGIC: &[u8; 8] = b"OSMRCELL";
/// Geometry chunk magic.
pub const GEOM_MAGIC: &[u8; 8] = b"OSMRGEOM";
/// Pre-unpacked piece transit DAG magic.
pub const TRANSIT_MAGIC: &[u8; 8] = b"OSMRTRAN";
/// Format version with Layer 1 shortcut summaries/prefetch and Layer 2 transit chunks (`OSMRTRAN`).
pub const VERSION: u32 = 10;
/// Format version with turn restrictions (format 9, without Layer 1/2 transit).
pub const VERSION_9: u32 = 9;
/// Version of a manifest without turn restrictions that names its data
/// (`data_file`): a reader from before refuses it, rather than look for the
/// chunks where they are not. No page or chunk has it.
pub const NAMED_VERSION: u32 = 8;
/// The version without turn restrictions or `data_file` or transit.
pub const VERSION_7: u32 = 7;
/// Length of a `SHA-256/128` content hash in bytes.
pub const HASH_BYTES: usize = 16;
/// The grid of geometry chunk coordinates, in thousandths of a frame unit (0.1).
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
/// Most points of one edge.
pub const SIZE_MAX_EDGE_POINTS: usize = 4;
/// Profile groups.
pub const SIZE_GROUPS: usize = 5;
/// Separator pieces across all groups.
pub const SIZE_PIECES: usize = 6;
/// Cells across all groups.
pub const SIZE_CELLS: usize = 7;
/// Geometry chunks across all groups.
pub const SIZE_GEOMS: usize = 8;
/// Total chunks in `NAME.rchunks`.
pub const SIZE_CHUNKS: usize = 9;
/// Chunks listed directly in `NAME.rcells` (pieces, piece metrics, piece geoms,
/// plus all cell/geom chunks when unpaged).
pub const SIZE_ROOT_CHUNKS: usize = 10;
/// Manifest pages in `NAME.rcellsidx` (0 when cells are inline in `NAME.rcells`).
pub const SIZE_PAGES: usize = 11;
/// Low 32 bits of `NAME.rcellsidx` byte length (0 when unpaged).
pub const SIZE_INDEX_BYTES_LO: usize = 12;
/// High 32 bits of `NAME.rcellsidx` byte length.
pub const SIZE_INDEX_BYTES_HI: usize = 13;
/// Low 32 bits of `NAME.rchunks` byte length.
pub const SIZE_CHUNKS_BYTES_LO: usize = 14;
/// High 32 bits of `NAME.rchunks` byte length.
pub const SIZE_CHUNKS_BYTES_HI: usize = 15;
/// Length of `sizes`.
pub const SIZES: usize = 16;

/// `group[8 * g + GROUP_RANKS]`: vertices of group `g`'s topology.
pub const GROUP_RANKS: usize = 0;
/// First separator piece index of group `g`.
pub const GROUP_FIRST_PIECE: usize = 1;
/// Number of separator pieces of group `g`.
pub const GROUP_PIECES: usize = 2;
/// First cell index of group `g`.
pub const GROUP_FIRST_CELL: usize = 3;
/// Number of cells of group `g`.
pub const GROUP_CELLS: usize = 4;
/// First manifest page index of group `g`.
pub const GROUP_FIRST_PAGE: usize = 5;
/// Number of manifest pages of group `g` (0 when inline).
pub const GROUP_PAGES: usize = 6;
/// Number of metrics belonging to group `g`.
pub const GROUP_METRICS: usize = 7;
/// Number of `u32` fields per group entry.
pub const GROUP_FIELDS: usize = 8;

/// Piece flag: coalesced leaf piece owning non-cell ranks in `[begin, end)`.
/// When unset, the piece is a single internal separator node owning exact
/// contiguous ranks `[own_begin, end)`.
pub const PIECE_LEAF: u8 = 1;

/// Edge flag: the source is the lower end of the edge's arc.
pub const E_SOURCE_LOW: u8 = 1;
/// Edge flag: open forward to some profile of the group.
pub const E_FWD: u8 = 2;
/// Edge flag: open backward to some profile of the group.
pub const E_BWD: u8 = 4;

/// Chunk kind tag in chunk tables (`chunk_kind`).
pub const CHUNK_GEOM: u8 = 0;
/// Chunk kind tag: separator piece topology (`OSMRSEPP`).
pub const CHUNK_PIECE: u8 = 1;
/// Chunk kind tag: separator piece precomputed metric (`OSMRSEPM`).
pub const CHUNK_PIECE_METRIC: u8 = 2;
/// Chunk kind tag: cell (`OSMRCELL`).
pub const CHUNK_CELL: u8 = 3;
/// Chunk kind tag: pre-unpacked piece transit DAG (`OSMRTRAN`).
pub const CHUNK_TRANSIT: u8 = 4;

/// A page or a chunk, of format 7, 9, or 10 (manifests: [`parse_manifest`]).
fn parse_container<'a>(bytes: &'a [u8], magic: &[u8; 8]) -> Result<Container<'a>, Error> {
    match Container::parse(bytes, magic, VERSION) {
        Err(Error::BadVersion(v @ (VERSION_7 | VERSION_9))) => Container::parse(bytes, magic, v),
        c => c,
    }
}

/// What a chunk in `NAME.rchunks` holds.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Chunk {
    /// A geometry chunk `q`.
    Geom(u32),
    /// A separator piece `p` (`OSMRSEPP`).
    Piece(u32),
    /// Precomputed weights + unpack mids of separator piece `p` for metric `k` (`OSMRSEPM`).
    PieceMetric(u32, u32),
    /// A cell `c` (`OSMRCELL`).
    Cell(u32),
    /// Pre-unpacked transit DAG of cell `c` for metric `k` (`OSMRTRAN`).
    Transit(u32, u32),
}

/// Metadata for a single chunk in `NAME.rchunks`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct ChunkMeta {
    /// What the chunk holds.
    pub kind: Chunk,
    /// Byte offset in `NAME.rchunks`.
    pub offset: u64,
    /// Byte length in `NAME.rchunks`.
    pub length: u32,
    /// `SHA-256/128` digest of the chunk's bytes.
    pub hash: [u8; HASH_BYTES],
    /// For `Chunk::Geom(q)`: number of edges in geometry chunk `q` (0 otherwise).
    pub geom_edges: u32,
}

/// Metadata for one separator piece in the root manifest.
#[derive(Clone, Debug)]
pub struct PieceInfo {
    /// Owning profile group.
    pub group: u32,
    /// Parent piece index (global), or [`INVALID`] for the group's root piece.
    pub parent: u32,
    /// Subtree rank start.
    pub begin: u32,
    /// Own rank start (for internal pieces, exact own range is `own_begin..end`).
    pub own_begin: u32,
    /// Subtree rank end (exclusive).
    pub end: u32,
    /// [`PIECE_LEAF`] flag.
    pub flags: u8,
    /// Number of owned vertices (`k_p`).
    pub nodes: u32,
    /// Number of upward arcs (`a_p`).
    pub arcs: u32,
    /// Number of owned original edges (`E_p`).
    pub edges: u32,
    /// Bounding box of owned snappable edges (`snap::EMPTY` if none).
    pub bbox: [f32; 4],
    /// Metric snapping bitmask of owned edges.
    pub mask: u32,
    /// Global chunk id of `OSMRSEPP`.
    pub chunk: u32,
    /// Global chunk id of `OSMRSEPM` for each metric slot of `group`.
    pub metric_chunks: Vec<u32>,
    /// Global geometry chunk ids (`0..Q`) of this piece.
    pub geoms: Vec<u32>,
    /// Global chunk id holding each geometry in `geoms` (for this piece's group).
    pub geom_chunks: Vec<u32>,
}

/// Metadata for one cell (populated from inline manifest sections or a loaded `OSMRCPAG` page).
#[derive(Clone, Debug)]
pub struct CellInfo {
    /// First rank.
    pub rank_begin: u32,
    /// One-past-last rank.
    pub rank_end: u32,
    /// Parent separator piece (global index), or [`INVALID`] if the group has no pieces.
    pub parent_piece: u32,
    /// Bounding box of snappable segments (`snap::EMPTY` if none).
    pub bbox: [f32; 4],
    /// k-d boxes covering snappable segments (4 floats each).
    pub boxes: Vec<[f32; 4]>,
    /// Metric snapping bitmask.
    pub mask: u32,
    /// Vertices, boundary vertices, arcs, edges.
    pub stats: [u32; 4],
    /// Global chunk id of `OSMRCELL`.
    pub chunk: u32,
    /// Global geometry chunk ids (`0..Q`). When `tgeom_count > 0`, the first
    /// `tgeom_count` entries are this cell's transit geometry chunks (sorted),
    /// followed by its local-only geometry chunks (sorted).
    pub geoms: Vec<u32>,
    /// Global chunk id holding each geometry in `geoms` (for this cell's group).
    pub geom_chunks: Vec<u32>,
    /// Number of leading entries in `geoms`/`geom_chunks` used by `OSMRTRAN`.
    pub tgeom_count: u32,
    /// Total edges across `geoms[..tgeom_count]` (computed on install).
    pub transit_edges: u32,
    /// Global chunk id of `OSMRTRAN` for each metric slot of this cell's group
    /// (`INVALID` if none; empty when format < 10 or cell has no transit).
    pub transit_chunks: Vec<u32>,
}

/// Directory entry for one `OSMRCPAG` page in `NAME.rcellsidx`.
#[derive(Clone, Copy, Debug)]
pub struct PageDir {
    /// Owning group.
    pub group: u32,
    /// First global cell index in this page.
    pub first_cell: u32,
    /// Number of cells in this page.
    pub cell_count: u32,
    /// First rank covered by this page's cells.
    pub rank_begin: u32,
    /// One-past-last rank covered by this page's cells.
    pub rank_end: u32,
    /// Bounding box of all cells in this page.
    pub bbox: [f32; 4],
    /// Union of snapping masks of all cells in this page.
    pub mask: u32,
    /// Byte offset in `NAME.rcellsidx`.
    pub offset: u64,
    /// Byte length in `NAME.rcellsidx`.
    pub length: u32,
    /// `SHA-256/128` digest of the page's bytes.
    pub hash: [u8; HASH_BYTES],
}

/// 64-bit fast non-cryptographic hash, kept for deterministic polyline digests
/// in CLI tools and tests (`cch route`, `cch cell-route`). Chunk and page
/// integrity uses [`crate::sha256::sha256_128`].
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

/// The routing cell-pack manifest (format 7 to 9), supporting on-demand loading of
/// `OSMRCPAG` pages into `cells` and `chunks`.
#[derive(Clone, Debug)]
pub struct Manifest {
    /// Frame (8 values).
    pub frame: Vec<f64>,
    /// Profile names.
    pub profiles: Vec<String>,
    /// See `SIZE_*` constants.
    pub sizes: [u32; SIZES],
    /// Group of each metric (profiles, then length if the pack has it).
    pub metric_group: Vec<u32>,
    /// The metric whose weights are the travel times of each metric (optional
    /// section `time_metric`; without it, itself).
    pub time_metric: Vec<usize>,
    /// Slot of each metric within its group (`0..GROUP_METRICS`).
    pub metric_slot: Vec<u32>,
    /// Per group, `GROUP_FIELDS` values (`GROUP_*`).
    pub group: Vec<u32>,
    /// Separator pieces across all groups.
    pub pieces: Vec<PieceInfo>,
    /// Page directory (empty when unpaged / inline).
    pub pages: Vec<PageDir>,
    /// Whether each page in `pages` has been loaded.
    pub page_loaded: Vec<bool>,
    /// Loaded cell metadata across all groups (sparse: only inline cells or
    /// cells from loaded `OSMRCPAG` pages are stored).
    pub cells: BTreeMap<u32, CellInfo>,
    /// Loaded chunk metadata (sparse: root chunks plus chunks from loaded pages).
    pub chunks: BTreeMap<u32, ChunkMeta>,
    /// Known edge count of each geometry chunk `q` (sparse: populated as root
    /// or page chunk tables referencing `q` are loaded).
    pub geom_edges: BTreeMap<u32, u32>,
    /// Per geometry chunk `q` and group `g` (`q * G + g`): the part (`0..S`
    /// piece, `S..S+M` cell) needing it (sparse).
    pub geom_part: BTreeMap<u64, u32>,
    /// Ancestor chains of pieces: `anc_first[p]..anc_first[p+1]`
    /// lists `[p, parent(p), ..., root]` for piece `p`.
    pub anc_first: Vec<u32>,
    /// Flattened ancestor piece ids.
    pub anc_pieces: Vec<u32>,
    /// Cumulative vertex offsets along each piece's ancestor chain (stored per
    /// piece as `anc_voff` of length `anc_pieces.len() + S`).
    pub anc_voff: Vec<u32>,
    /// Root piece indices per group (`group_root_first[g]..group_root_first[g+1]`),
    /// sorted by `PieceInfo::begin`.
    group_root_first: Vec<u32>,
    group_roots: Vec<u32>,
    /// Direct child piece indices per piece (`piece_child_first[p]..piece_child_first[p+1]`),
    /// sorted by `PieceInfo::begin`.
    piece_child_first: Vec<u32>,
    piece_children: Vec<u32>,
    /// Start index in `page_boxes` for each page (length `pages.len() + 1`).
    pub page_box_first: Vec<u32>,
    /// Tight k-d cover boxes for each manifest page (at most 4 per page).
    pub page_boxes: Vec<[f32; 4]>,
    /// Optional strictly increasing cut points `[B_1, B_2, ...]` splitting
    /// `NAME.rchunks` at chunk boundaries into `NAME.rchunks`,
    /// `NAME.001.rchunks`, ... (empty when unsplit).
    pub chunk_parts: Vec<u64>,
    /// Name of the file of chunks (`DATA.rchunks`), when the manifest gives it.
    pub data_file: Option<String>,
}

/// Extension of the file of chunks.
pub const DATA_EXT: &str = ".rchunks";

/// Whether `s` can name the file of chunks: next to the manifest whatever it
/// says, and put in a URL as it is (`Parts.is_name` of the OCaml reader).
pub fn is_data_name(s: &str) -> bool {
    s.len() > DATA_EXT.len()
        && s.len() <= 255
        && s.ends_with(DATA_EXT)
        && !s.starts_with('.')
        && !s
            .bytes()
            .any(|b| b <= b' ' || b == 0x7f || b"/\\?#%:".contains(&b))
}

/// The manifest's container, and the name of its data if it gives one.
pub fn parse_manifest(bytes: &[u8]) -> Result<(Container<'_>, Option<&str>), Error> {
    let parse = |version| Container::parse(bytes, MANIFEST_MAGIC, version);
    let (c, version) = match parse(VERSION) {
        Err(Error::BadVersion(v @ (VERSION_7 | NAMED_VERSION | VERSION_9))) => (parse(v)?, v),
        c => (c?, VERSION),
    };
    match (version, c.get("data_file").is_some()) {
        // A reader from before would not see it, and read other files.
        (VERSION_7, true) => return Err(Error::Invalid("data_file in an older version")),
        (VERSION_7 | VERSION_9 | VERSION, false) => return Ok((c, None)),
        _ => {}
    }
    let name = core::str::from_utf8(c.u8s("data_file", None)?)
        .ok()
        .filter(|s| is_data_name(s))
        .ok_or(Error::BadSection("data_file"))?;
    Ok((c, Some(name)))
}

/// Returns `(part_index, part_base_offset)` for virtual byte `offset`.
pub fn part_of(parts: &[u64], offset: u64) -> (usize, u64) {
    let p = parts.partition_point(|&b| b <= offset);
    let base = if p == 0 { 0 } else { parts[p - 1] };
    (p, base)
}

/// Virtual end offset (exclusive) of part `p`.
pub fn part_end(parts: &[u64], total: u64, p: usize) -> u64 {
    if p < parts.len() { parts[p] } else { total }
}

/// Returns the filename for part `p` of `base` (`p == 0` returns `base`;
/// `p >= 1` inserts `.%03d` before the extension).
pub fn part_path(base: &str, p: usize) -> String {
    if p == 0 {
        return String::from(base);
    }
    let slash = base.rfind('/').map_or(0, |i| i + 1);
    let tag = alloc::format!(".{p:03}");
    if let Some(dot) = base.rfind('.')
        && dot > slash
    {
        let mut s = String::with_capacity(base.len() + tag.len());
        s.push_str(&base[..dot]);
        s.push_str(&tag);
        s.push_str(&base[dot..]);
        s
    } else {
        let mut s = String::with_capacity(base.len() + tag.len());
        s.push_str(base);
        s.push_str(&tag);
        s
    }
}

fn profile_names(c: &Container<'_>) -> Result<Vec<String>, Error> {
    let names = core::str::from_utf8(c.u8s("profiles", None)?)
        .map_err(|_| Error::BadSection("profiles"))?;
    let profiles: Vec<String> = match names.strip_suffix('\n') {
        Some(body) => body.split('\n').map(String::from).collect(),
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

fn check_box(b: &[f32; 4]) -> bool {
    (b[0] == f32::INFINITY
        && b[1] == f32::INFINITY
        && b[2] == f32::NEG_INFINITY
        && b[3] == f32::NEG_INFINITY)
        || (b.iter().all(|v| v.is_finite()) && b[0] <= b[2] && b[1] <= b[3])
}

/// Parses a chunk table from `c` (`chunk_id`, `chunk_kind`, `chunk_arg0`,
/// `chunk_arg1`, `chunk_offset`, `chunk_len`, `chunk_hash`) and returns
/// `(chunk_id, ChunkMeta)` entries.
fn parse_chunk_table(
    c: &Container<'_>,
    total_chunks: usize,
    total_geoms: usize,
    total_pieces: usize,
    total_cells: usize,
    total_metrics: usize,
    chunks_bytes: u64,
    chunk_parts: &[u64],
) -> Result<Vec<(u32, ChunkMeta)>, Error> {
    let ids = c.u32s("chunk_id", None)?;
    let n = ids.len();
    let kinds = c.u8s("chunk_kind", Some(n))?;
    let arg0 = c.u32s("chunk_arg0", Some(n))?;
    let arg1 = c.u32s("chunk_arg1", Some(n))?;
    let offsets = c.f64s("chunk_offset", Some(n))?;
    let lens = c.u32s("chunk_len", Some(n))?;
    let hashes = c.u8s("chunk_hash", Some(HASH_BYTES * n))?;
    let mut out = Vec::with_capacity(n);
    for i in 0..n {
        let id = ids[i];
        if id as usize >= total_chunks {
            return Err(Error::Invalid("chunk id out of range"));
        }
        let off_f = offsets[i];
        if !(off_f >= 0.0 && off_f <= 9.0e15 && off_f.fract() == 0.0) {
            return Err(Error::Invalid("chunk offset"));
        }
        let off = off_f as u64;
        let len = lens[i];
        let Some(end) = off.checked_add(len as u64) else {
            return Err(Error::Invalid("chunk range overflow"));
        };
        if end > chunks_bytes {
            return Err(Error::Invalid("chunk range past chunks file"));
        }
        if !chunk_parts.is_empty() && len > 0 {
            let (p, _) = part_of(chunk_parts, off);
            if end > part_end(chunk_parts, chunks_bytes, p) {
                return Err(Error::Invalid("chunk crosses chunk_parts boundary"));
            }
        }
        let (kind, geom_edges) = match kinds[i] {
            CHUNK_GEOM => {
                if arg0[i] as usize >= total_geoms {
                    return Err(Error::Invalid("geom chunk id"));
                }
                (Chunk::Geom(arg0[i]), arg1[i])
            }
            CHUNK_PIECE => {
                if arg0[i] as usize >= total_pieces {
                    return Err(Error::Invalid("piece chunk id"));
                }
                (Chunk::Piece(arg0[i]), 0)
            }
            CHUNK_PIECE_METRIC => {
                if arg0[i] as usize >= total_pieces || arg1[i] as usize >= total_metrics {
                    return Err(Error::Invalid("piece metric chunk id"));
                }
                (Chunk::PieceMetric(arg0[i], arg1[i]), 0)
            }
            CHUNK_CELL => {
                if arg0[i] as usize >= total_cells {
                    return Err(Error::Invalid("cell chunk id"));
                }
                (Chunk::Cell(arg0[i]), 0)
            }
            CHUNK_TRANSIT => {
                if arg0[i] as usize >= total_cells || arg1[i] as usize >= total_metrics {
                    return Err(Error::Invalid("transit chunk id"));
                }
                (Chunk::Transit(arg0[i], arg1[i]), 0)
            }
            _ => return Err(Error::Invalid("unknown chunk kind")),
        };
        let mut hash = [0u8; HASH_BYTES];
        hash.copy_from_slice(&hashes[HASH_BYTES * i..HASH_BYTES * (i + 1)]);
        out.push((
            id,
            ChunkMeta {
                kind,
                offset: off,
                length: len,
                hash,
                geom_edges,
            },
        ));
    }
    Ok(out)
}

/// Parses cell sections (`cell_rank`, `cell_parent_piece`, `cell_bbox`,
/// `cell_box_first`, `cell_boxes`, `cell_mask`, `cell_stats`, `cell_chunk`,
/// `cell_geom_first`, `cell_geom`, `cell_geom_chunk`) for `m` cells belonging
/// to group `g` (or all groups when `group_filter` is `None`).
fn parse_cells_sections(
    c: &Container<'_>,
    m: usize,
    total_pieces: usize,
    total_geoms: usize,
    total_chunks: usize,
) -> Result<Vec<CellInfo>, Error> {
    let ranks = c.u32s("cell_rank", Some(2 * m))?;
    let parent_piece = c.u32s("cell_parent_piece", Some(m))?;
    let bbox = c.f32s("cell_bbox", Some(4 * m))?;
    let box_first = c.u32s("cell_box_first", Some(m + 1))?;
    let boxes = c.f32s("cell_boxes", None)?;
    if !boxes.len().is_multiple_of(4) {
        return Err(Error::BadSection("cell_boxes"));
    }
    check_first_out(&box_first, m, boxes.len() / 4, "cell_box_first")?;
    let mask = c.u32s("cell_mask", Some(m))?;
    let stats = c.u32s("cell_stats", Some(4 * m))?;
    let cell_chunk = c.u32s("cell_chunk", Some(m))?;
    let geom_first = c.u32s("cell_geom_first", Some(m + 1))?;
    let geoms = c.u32s("cell_geom", None)?;
    let geom_chunks = c.u32s("cell_geom_chunk", Some(geoms.len()))?;
    check_first_out(&geom_first, m, geoms.len(), "cell_geom_first")?;
    let has_transit = c.get("cell_transit_first").is_some()
        || c.get("cell_transit_chunk").is_some()
        || c.get("cell_tgeom_count").is_some();
    let transit_secs = if has_transit {
        let tf = c.u32s("cell_transit_first", Some(m + 1))?;
        let tc = c.u32s("cell_transit_chunk", None)?;
        check_first_out(&tf, m, tc.len(), "cell_transit_first")?;
        let tgc = c.u32s("cell_tgeom_count", Some(m))?;
        Some((tf, tc, tgc))
    } else {
        None
    };
    let mut out = Vec::with_capacity(m);
    for i in 0..m {
        let pp = parent_piece[i];
        if pp != INVALID && pp as usize >= total_pieces {
            return Err(Error::Invalid("cell parent piece"));
        }
        let bb = [
            bbox[4 * i],
            bbox[4 * i + 1],
            bbox[4 * i + 2],
            bbox[4 * i + 3],
        ];
        if !check_box(&bb) {
            return Err(Error::Invalid("cell bbox"));
        }
        let (b0, b1) = (box_first[i] as usize, box_first[i + 1] as usize);
        let mut cb = Vec::with_capacity(b1 - b0);
        for b in b0..b1 {
            let x = [
                boxes[4 * b],
                boxes[4 * b + 1],
                boxes[4 * b + 2],
                boxes[4 * b + 3],
            ];
            if !(x.iter().all(|v| v.is_finite()) && x[0] <= x[2] && x[1] <= x[3]) {
                return Err(Error::Invalid("cell boxes"));
            }
            cb.push(x);
        }
        let ch = cell_chunk[i];
        if ch as usize >= total_chunks {
            return Err(Error::Invalid("cell chunk"));
        }
        let (g0, g1) = (geom_first[i] as usize, geom_first[i + 1] as usize);
        let gs = &geoms[g0..g1];
        let gcs = &geom_chunks[g0..g1];
        let (tgeom_count, transit_chunks) = if let Some((tf, tc, tgc)) = &transit_secs {
            let cnt = tgc[i] as usize;
            if cnt > gs.len() {
                return Err(Error::Invalid("cell tgeom_count"));
            }
            let (t0, t1) = (tf[i] as usize, tf[i + 1] as usize);
            let tcs = &tc[t0..t1];
            if tcs
                .iter()
                .any(|&x| x != INVALID && x as usize >= total_chunks)
            {
                return Err(Error::Invalid("cell transit chunk"));
            }
            (cnt as u32, tcs.to_vec())
        } else {
            (0, Vec::new())
        };
        let tc = tgeom_count as usize;
        let (g_tr, g_loc) = (&gs[..tc], &gs[tc..]);
        let disjoint = |a: &[u32], b: &[u32]| {
            let (mut i, mut j) = (0, 0);
            while i < a.len() && j < b.len() {
                if a[i] == b[j] {
                    return false;
                } else if a[i] < b[j] {
                    i += 1;
                } else {
                    j += 1;
                }
            }
            true
        };
        if g_tr.windows(2).any(|w| w[0] >= w[1])
            || g_loc.windows(2).any(|w| w[0] >= w[1])
            || !disjoint(g_tr, g_loc)
            || gs.iter().any(|&q| q as usize >= total_geoms)
            || gcs.iter().any(|&gc| gc as usize >= total_chunks)
        {
            return Err(Error::Invalid("cell geometry"));
        }
        out.push(CellInfo {
            rank_begin: ranks[2 * i],
            rank_end: ranks[2 * i + 1],
            parent_piece: pp,
            bbox: bb,
            boxes: cb,
            mask: mask[i],
            stats: [
                stats[4 * i],
                stats[4 * i + 1],
                stats[4 * i + 2],
                stats[4 * i + 3],
            ],
            chunk: ch,
            geoms: gs.to_vec(),
            geom_chunks: gcs.to_vec(),
            tgeom_count,
            transit_edges: 0,
            transit_chunks,
        });
    }
    Ok(out)
}

impl Manifest {
    /// Reads and checks a root manifest of format 7, 8 or 9 (`NAME.rcells`).
    pub fn from_bytes(bytes: &[u8]) -> Result<Self, Error> {
        let (c, data_file) = parse_manifest(bytes)?;
        let data_file = data_file.map(String::from);
        let frame = c.f64s("frame", None)?;
        if frame.len() < 7 {
            return Err(Error::BadSection("frame"));
        }
        let profiles = profile_names(&c)?;
        let sizes_s = c.u32s("sizes", Some(SIZES))?;
        let mut sizes = [0u32; SIZES];
        sizes.copy_from_slice(&sizes_s);
        let metrics = sizes[SIZE_METRICS] as usize;
        let ng = sizes[SIZE_GROUPS] as usize;
        let ns = sizes[SIZE_PIECES] as usize;
        let nm = sizes[SIZE_CELLS] as usize;
        let nq = sizes[SIZE_GEOMS] as usize;
        let nc = sizes[SIZE_CHUNKS] as usize;
        let nrc = sizes[SIZE_ROOT_CHUNKS] as usize;
        let npg = sizes[SIZE_PAGES] as usize;
        if !(profiles.len()..=profiles.len() + 1).contains(&metrics)
            || ng > metrics
            || ns >= (1 << 22)
            || nm >= (1 << 24)
            || nq >= (1 << 24)
            || nc >= (1 << 26)
            || nrc > nc
            || npg >= (1 << 20)
        {
            return Err(Error::BadSection("sizes"));
        }
        let index_bytes =
            (sizes[SIZE_INDEX_BYTES_LO] as u64) | ((sizes[SIZE_INDEX_BYTES_HI] as u64) << 32);
        let chunks_bytes =
            (sizes[SIZE_CHUNKS_BYTES_LO] as u64) | ((sizes[SIZE_CHUNKS_BYTES_HI] as u64) << 32);
        let metric_group = c.u32s("metric_group", Some(metrics))?.into_owned();
        if metric_group.iter().any(|&g| g as usize >= ng)
            || (0..ng as u32).any(|g| !metric_group[..profiles.len()].contains(&g))
        {
            return Err(Error::Invalid("metric groups"));
        }
        let groups: Vec<usize> = metric_group.iter().map(|&g| g as usize).collect();
        let time_metric = crate::pack::time_metrics(&c, &groups)?;
        let mut g_counts = vec![0u32; ng];
        let mut metric_slot = Vec::with_capacity(metrics);
        for &g in &metric_group {
            metric_slot.push(g_counts[g as usize]);
            g_counts[g as usize] += 1;
        }
        let group = c.u32s("group", Some(GROUP_FIELDS * ng))?.into_owned();
        let (mut piece_cur, mut cell_cur, mut page_cur) = (0u32, 0u32, 0u32);
        for g in 0..ng {
            let gr = &group[GROUP_FIELDS * g..GROUP_FIELDS * (g + 1)];
            if gr[GROUP_FIRST_PIECE] != piece_cur
                || gr[GROUP_FIRST_CELL] != cell_cur
                || gr[GROUP_FIRST_PAGE] != page_cur
                || gr[GROUP_METRICS] != g_counts[g]
            {
                return Err(Error::Invalid("groups"));
            }
            piece_cur = piece_cur
                .checked_add(gr[GROUP_PIECES])
                .ok_or(Error::Invalid("groups"))?;
            cell_cur = cell_cur
                .checked_add(gr[GROUP_CELLS])
                .ok_or(Error::Invalid("groups"))?;
            page_cur = page_cur
                .checked_add(gr[GROUP_PAGES])
                .ok_or(Error::Invalid("groups"))?;
        }
        if piece_cur as usize != ns || cell_cur as usize != nm || page_cur as usize != npg {
            return Err(Error::Invalid("groups"));
        }

        // Pieces.
        let p_parent = c.u32s("piece_parent", Some(ns))?;
        let p_range = c.u32s("piece_range", Some(3 * ns))?;
        let p_flags = c.u8s("piece_flags", Some(ns))?;
        let p_nodes = c.u32s("piece_nodes", Some(ns))?;
        let p_arcs = c.u32s("piece_arcs", Some(ns))?;
        let p_edges = c.u32s("piece_edges", Some(ns))?;
        let p_bbox = c.f32s("piece_bbox", Some(4 * ns))?;
        let p_mask = c.u32s("piece_mask", Some(ns))?;
        let p_chunk = c.u32s("piece_chunk", Some(ns))?;
        let pm_first = c.u32s("piece_metric_first", Some(ns + 1))?;
        let pm_chunk = c.u32s("piece_metric_chunk", None)?;
        check_first_out(&pm_first, ns, pm_chunk.len(), "piece_metric_first")?;
        let pg_first = c.u32s("piece_geom_first", Some(ns + 1))?;
        let p_geom = c.u32s("piece_geom", None)?;
        let p_geom_chunk = c.u32s("piece_geom_chunk", Some(p_geom.len()))?;
        check_first_out(&pg_first, ns, p_geom.len(), "piece_geom_first")?;

        let mut pieces = Vec::with_capacity(ns);
        for g in 0..ng {
            let gr = &group[GROUP_FIELDS * g..GROUP_FIELDS * (g + 1)];
            let (p0, np, n_ranks, n_metrics) = (
                gr[GROUP_FIRST_PIECE] as usize,
                gr[GROUP_PIECES] as usize,
                gr[GROUP_RANKS],
                gr[GROUP_METRICS] as usize,
            );
            let mut last_root_end = 0u32;
            for p in p0..p0 + np {
                let par = p_parent[p];
                let (b, ob, e) = (p_range[3 * p], p_range[3 * p + 1], p_range[3 * p + 2]);
                if b > ob || ob > e || e > n_ranks {
                    return Err(Error::Invalid("piece rank range"));
                }
                if par == INVALID {
                    if b < last_root_end {
                        return Err(Error::Invalid("piece root order"));
                    }
                    last_root_end = e;
                } else if (par as usize) < p0 || (par as usize) >= p {
                    return Err(Error::Invalid("piece parent order"));
                } else {
                    let (pb, pob, pe) = (
                        p_range[3 * par as usize],
                        p_range[3 * par as usize + 1],
                        p_range[3 * par as usize + 2],
                    );
                    if b < pb || e > pob || e > pe || p_flags[par as usize] & PIECE_LEAF != 0 {
                        return Err(Error::Invalid("piece nesting"));
                    }
                }
                let bb = [
                    p_bbox[4 * p],
                    p_bbox[4 * p + 1],
                    p_bbox[4 * p + 2],
                    p_bbox[4 * p + 3],
                ];
                if !check_box(&bb) {
                    return Err(Error::Invalid("piece bbox"));
                }
                let ch = p_chunk[p];
                if ch as usize >= nc {
                    return Err(Error::Invalid("piece chunk"));
                }
                let (m0, m1) = (pm_first[p] as usize, pm_first[p + 1] as usize);
                if m1 - m0 != n_metrics {
                    return Err(Error::Invalid("piece metric count"));
                }
                let mcs = &pm_chunk[m0..m1];
                if mcs.iter().any(|&mc| mc as usize >= nc) {
                    return Err(Error::Invalid("piece metric chunk"));
                }
                let (g0, g1) = (pg_first[p] as usize, pg_first[p + 1] as usize);
                let gs = &p_geom[g0..g1];
                let gcs = &p_geom_chunk[g0..g1];
                if gs.windows(2).any(|w| w[0] >= w[1])
                    || gs.last().is_some_and(|&q| q as usize >= nq)
                    || gcs.iter().any(|&gc| gc as usize >= nc)
                {
                    return Err(Error::Invalid("piece geometry"));
                }
                pieces.push(PieceInfo {
                    group: g as u32,
                    parent: par,
                    begin: b,
                    own_begin: ob,
                    end: e,
                    flags: p_flags[p],
                    nodes: p_nodes[p],
                    arcs: p_arcs[p],
                    edges: p_edges[p],
                    bbox: bb,
                    mask: p_mask[p],
                    chunk: ch,
                    metric_chunks: mcs.to_vec(),
                    geoms: gs.to_vec(),
                    geom_chunks: gcs.to_vec(),
                });
            }
        }

        // Precompute piece ancestor chains and cumulative vertex offsets.
        let mut anc_first = Vec::with_capacity(ns + 1);
        let mut anc_pieces = Vec::new();
        let mut anc_voff = Vec::new();
        for p in 0..ns {
            anc_first.push(anc_pieces.len() as u32);
            let mut cur = p as u32;
            let mut off = 0u32;
            while cur != INVALID {
                anc_pieces.push(cur);
                anc_voff.push(off);
                off = off
                    .checked_add(pieces[cur as usize].nodes)
                    .ok_or(Error::Invalid("ancestor vertex overflow"))?;
                cur = pieces[cur as usize].parent;
            }
            anc_voff.push(off);
        }
        anc_first.push(anc_pieces.len() as u32);

        // Optional multi-part cut points.
        let chunk_parts = match c.f64s("chunk_parts", None) {
            Ok(pf) => {
                if pf.is_empty() {
                    return Err(Error::BadSection("chunk_parts"));
                }
                let mut parts = Vec::with_capacity(pf.len());
                let mut prev = 0u64;
                for &v in pf.iter() {
                    if !(v > 0.0 && v <= 9.0e15 && v.fract() == 0.0) {
                        return Err(Error::Invalid("chunk_parts offset"));
                    }
                    let b = v as u64;
                    if b <= prev || b >= chunks_bytes {
                        return Err(Error::Invalid("chunk_parts order"));
                    }
                    parts.push(b);
                    prev = b;
                }
                parts
            }
            Err(Error::MissingSection(_)) => Vec::new(),
            Err(e) => return Err(e),
        };

        // Root chunk table.
        let root_entries =
            parse_chunk_table(&c, nc, nq, ns, nm, metrics, chunks_bytes, &chunk_parts)?;
        if root_entries.len() != nrc {
            return Err(Error::BadSection("chunk_id"));
        }
        let mut chunks = BTreeMap::new();
        let mut geom_edges = BTreeMap::new();
        for (id, meta) in root_entries {
            if chunks.contains_key(&id) {
                return Err(Error::Invalid("duplicate root chunk"));
            }
            if let Chunk::Geom(q) = meta.kind {
                if let Some(&prev) = geom_edges.get(&q)
                    && prev != meta.geom_edges
                {
                    return Err(Error::Invalid("inconsistent geom_edges"));
                }
                geom_edges.insert(q, meta.geom_edges);
            }
            chunks.insert(id, meta);
        }

        // Verify piece chunk references exist in root chunks and register geom_part.
        let mut geom_part = BTreeMap::new();
        for (p, pi) in pieces.iter().enumerate() {
            match chunks.get(&pi.chunk) {
                Some(m) if m.kind == Chunk::Piece(p as u32) => {}
                _ => return Err(Error::Invalid("piece chunk mismatch")),
            }
            let g = pi.group as usize;
            let mut m_idx = 0usize;
            for k in 0..metrics {
                if metric_group[k] as usize == g {
                    let mc = pi.metric_chunks[m_idx];
                    match chunks.get(&mc) {
                        Some(m) if m.kind == Chunk::PieceMetric(p as u32, k as u32) => {}
                        _ => return Err(Error::Invalid("piece metric chunk mismatch")),
                    }
                    m_idx += 1;
                }
            }
            let mut edges_sum = 0u64;
            for (&q, &gc) in pi.geoms.iter().zip(&pi.geom_chunks) {
                match chunks.get(&gc) {
                    Some(m) if m.kind == Chunk::Geom(q) => {
                        edges_sum += m.geom_edges as u64;
                    }
                    _ => return Err(Error::Invalid("piece geom chunk mismatch")),
                }
                let key = (q as u64) * (ng as u64) + (g as u64);
                if geom_part.insert(key, p as u32).is_some() {
                    return Err(Error::Invalid("geometry assigned twice in group"));
                }
            }
            if edges_sum != pi.edges as u64 {
                return Err(Error::Invalid("piece edge count mismatch"));
            }
        }

        // Page directory.
        let mut pages = Vec::with_capacity(npg);
        let mut page_box_first = Vec::with_capacity(npg + 1);
        let mut page_boxes = Vec::new();
        page_box_first.push(0u32);
        if npg > 0 {
            let pg_group = c.u32s("page_group", Some(npg))?;
            let pg_cells = c.u32s("page_cells", Some(2 * npg))?;
            let pg_rank = c.u32s("page_rank", Some(2 * npg))?;
            let pg_bbox = c.f32s("page_bbox", Some(4 * npg))?;
            let pg_mask = c.u32s("page_mask", Some(npg))?;
            let pg_off = c.f64s("page_offset", Some(npg))?;
            let pg_len = c.u32s("page_len", Some(npg))?;
            let pg_hash = c.u8s("page_hash", Some(HASH_BYTES * npg))?;
            let opt_pbf = match c.u32s("page_box_first", Some(npg + 1)) {
                Ok(v) => Some(v),
                Err(Error::MissingSection(_)) => None,
                Err(e) => return Err(e),
            };
            let opt_pbs = if let Some(ref pbf) = opt_pbf {
                let nb = *pbf.last().unwrap_or(&0) as usize;
                check_first_out(pbf, npg, nb, "page_box_first")?;
                let n4 = nb.checked_mul(4).ok_or(Error::Invalid("page_boxes"))?;
                Some(c.f32s("page_boxes", Some(n4))?)
            } else {
                None
            };
            for g in 0..ng {
                let gr = &group[GROUP_FIELDS * g..GROUP_FIELDS * (g + 1)];
                let (p0, np, c0, nc_g, n_ranks) = (
                    gr[GROUP_FIRST_PAGE] as usize,
                    gr[GROUP_PAGES] as usize,
                    gr[GROUP_FIRST_CELL],
                    gr[GROUP_CELLS],
                    gr[GROUP_RANKS],
                );
                let c_end = c0
                    .checked_add(nc_g)
                    .ok_or(Error::Invalid("page cell range"))?;
                let mut cur_cell = c0;
                let mut prev_rank = 0u32;
                for i in p0..p0 + np {
                    if pg_group[i] as usize != g {
                        return Err(Error::Invalid("page group"));
                    }
                    let (fc, cc) = (pg_cells[2 * i], pg_cells[2 * i + 1]);
                    if fc != cur_cell || cc == 0 || fc.checked_add(cc).is_none_or(|e| e > c_end) {
                        return Err(Error::Invalid("page cell range"));
                    }
                    cur_cell += cc;
                    let (rb, re) = (pg_rank[2 * i], pg_rank[2 * i + 1]);
                    if rb < prev_rank || rb >= re || re > n_ranks {
                        return Err(Error::Invalid("page rank range"));
                    }
                    prev_rank = re;
                    let bb = [
                        pg_bbox[4 * i],
                        pg_bbox[4 * i + 1],
                        pg_bbox[4 * i + 2],
                        pg_bbox[4 * i + 3],
                    ];
                    if !check_box(&bb) {
                        return Err(Error::Invalid("page bbox"));
                    }
                    let off_f = pg_off[i];
                    if !(off_f >= 0.0 && off_f <= 9.0e15 && off_f.fract() == 0.0) {
                        return Err(Error::Invalid("page offset"));
                    }
                    let off = off_f as u64;
                    let len = pg_len[i];
                    if off.checked_add(len as u64).is_none_or(|e| e > index_bytes) {
                        return Err(Error::Invalid("page past index file"));
                    }
                    let mut hash = [0u8; HASH_BYTES];
                    hash.copy_from_slice(&pg_hash[HASH_BYTES * i..HASH_BYTES * (i + 1)]);
                    if let (Some(pbf), Some(pbs)) = (&opt_pbf, &opt_pbs) {
                        let (b0, b1) = (pbf[i] as usize, pbf[i + 1] as usize);
                        for b in b0..b1 {
                            let bx = [pbs[4 * b], pbs[4 * b + 1], pbs[4 * b + 2], pbs[4 * b + 3]];
                            if !check_box(&bx) {
                                return Err(Error::Invalid("page box"));
                            }
                            page_boxes.push(bx);
                        }
                    } else if bb[0] <= bb[2] {
                        page_boxes.push(bb);
                    }
                    page_box_first.push(page_boxes.len() as u32);
                    pages.push(PageDir {
                        group: g as u32,
                        first_cell: fc,
                        cell_count: cc,
                        rank_begin: rb,
                        rank_end: re,
                        bbox: bb,
                        mask: pg_mask[i],
                        offset: off,
                        length: len,
                        hash,
                    });
                }
                if np > 0 && cur_cell != c0 + nc_g {
                    return Err(Error::Invalid("pages do not cover cells"));
                }
            }
        }

        // Build per-group root index and per-piece child index for O(depth) owner_of_rank.
        let mut group_root_counts = vec![0u32; ng];
        let mut piece_child_counts = vec![0u32; ns];
        for pi in &pieces {
            if pi.parent == INVALID {
                group_root_counts[pi.group as usize] += 1;
            } else {
                piece_child_counts[pi.parent as usize] += 1;
            }
        }
        let mut group_root_first = Vec::with_capacity(ng + 1);
        let mut acc = 0u32;
        group_root_first.push(0);
        for &cnt in &group_root_counts {
            acc += cnt;
            group_root_first.push(acc);
        }
        let mut group_roots = vec![0u32; acc as usize];
        let mut rcur = group_root_first[..ng].to_vec();

        let mut piece_child_first = Vec::with_capacity(ns + 1);
        let mut cacc = 0u32;
        piece_child_first.push(0);
        for &cnt in &piece_child_counts {
            cacc += cnt;
            piece_child_first.push(cacc);
        }
        let mut piece_children = vec![0u32; cacc as usize];
        let mut ccur = piece_child_first[..ns].to_vec();

        for (p, pi) in pieces.iter().enumerate() {
            if pi.parent == INVALID {
                let g = pi.group as usize;
                group_roots[rcur[g] as usize] = p as u32;
                rcur[g] += 1;
            } else {
                let par = pi.parent as usize;
                piece_children[ccur[par] as usize] = p as u32;
                ccur[par] += 1;
            }
        }
        for g in 0..ng {
            let lo = group_root_first[g] as usize;
            let hi = group_root_first[g + 1] as usize;
            group_roots[lo..hi].sort_unstable_by_key(|&p| (pieces[p as usize].begin, p));
        }
        for p in 0..ns {
            let lo = piece_child_first[p] as usize;
            let hi = piece_child_first[p + 1] as usize;
            let children = &mut piece_children[lo..hi];
            children.sort_unstable_by_key(|&c| {
                let ci = &pieces[c as usize];
                (ci.begin, ci.end, c)
            });
            for w in children.windows(2) {
                if pieces[w[0] as usize].end > pieces[w[1] as usize].begin {
                    return Err(Error::Invalid("piece sibling overlap"));
                }
            }
        }

        let mut mf = Manifest {
            frame: frame.into_owned(),
            profiles,
            sizes,
            metric_group,
            time_metric,
            metric_slot,
            group,
            pieces,
            pages,
            page_loaded: vec![false; npg],
            cells: BTreeMap::new(),
            chunks,
            geom_edges,
            geom_part,
            anc_first,
            anc_pieces,
            anc_voff,
            group_root_first,
            group_roots,
            piece_child_first,
            piece_children,
            page_box_first,
            page_boxes,
            chunk_parts,
            data_file,
        };

        // Unpaged (inline cells directly in OSMRCMAN).
        if npg == 0 && nm > 0 {
            let inline_cells = parse_cells_sections(&c, nm, ns, nq, nc)?;
            mf.install_cells_slice(0, inline_cells, None)?;
        }

        Ok(mf)
    }

    /// The files of the pack whose manifest is `PREFIX.rcells`, without their
    /// extension.
    pub fn data_prefix(&self, prefix: &str) -> String {
        match &self.data_file {
            None => String::from(prefix),
            Some(name) => {
                let dir = prefix.rfind('/').map_or(0, |i| i + 1);
                let mut s = String::from(&prefix[..dir]);
                s.push_str(&name[..name.len() - DATA_EXT.len()]);
                s
            }
        }
    }

    /// Tight cover boxes for manifest page `pg`.
    #[inline]
    pub fn page_boxes(&self, pg: usize) -> &[[f32; 4]] {
        let b0 = self.page_box_first[pg] as usize;
        let b1 = self.page_box_first[pg + 1] as usize;
        &self.page_boxes[b0..b1]
    }

    fn install_cells_slice(
        &mut self,
        first_cell: usize,
        cells: Vec<CellInfo>,
        group_check: Option<usize>,
    ) -> Result<(), Error> {
        let ng = self.groups();
        let ns = self.pieces.len();
        for (offset, mut ci) in cells.into_iter().enumerate() {
            let c_id = first_cell + offset;
            let g = self.cell_group(c_id);
            if let Some(expected_g) = group_check
                && g != expected_g
            {
                return Err(Error::Invalid("cell group mismatch"));
            }
            let n_ranks = self.group_info(g, GROUP_RANKS);
            if ci.rank_begin >= ci.rank_end || ci.rank_end > n_ranks {
                return Err(Error::Invalid("cell rank range"));
            }
            if offset > 0
                && let Some(prev) = self.cells.get(&((c_id - 1) as u32))
                && self.cell_group(c_id - 1) == g
                && ci.rank_begin < prev.rank_end
            {
                return Err(Error::Invalid("cell ranks not increasing"));
            }
            if ci.parent_piece != INVALID {
                let pi = &self.pieces[ci.parent_piece as usize];
                if pi.group as usize != g || ci.rank_begin < pi.begin || ci.rank_end > pi.end {
                    return Err(Error::Invalid("cell parent piece mismatch"));
                }
                if pi.flags & PIECE_LEAF == 0 && ci.rank_end > pi.own_begin {
                    return Err(Error::Invalid("cell overlaps internal piece"));
                }
            } else if ci.stats[1] != 0 {
                return Err(Error::Invalid("cell without parent piece has boundary"));
            }
            match self.chunks.get(&ci.chunk) {
                Some(m) if m.kind == Chunk::Cell(c_id as u32) => {}
                _ => return Err(Error::Invalid("cell chunk mismatch")),
            }
            if !ci.transit_chunks.is_empty() {
                let gm = self.group_info(g, GROUP_METRICS) as usize;
                if ci.transit_chunks.len() != gm {
                    return Err(Error::Invalid("cell transit count"));
                }
                let mut m_idx = 0usize;
                for k in 0..self.metrics() {
                    if self.metric_group[k] as usize == g {
                        let tc = ci.transit_chunks[m_idx];
                        if tc != INVALID {
                            match self.chunks.get(&tc) {
                                Some(m) if m.kind == Chunk::Transit(c_id as u32, k as u32) => {}
                                _ => return Err(Error::Invalid("cell transit chunk mismatch")),
                            }
                        }
                        m_idx += 1;
                    }
                }
            }
            let mut edges_sum = 0u64;
            let mut t_edges_sum = 0u64;
            let expected = (ns + c_id) as u32;
            let tgc = ci.tgeom_count as usize;
            for (gi, (&q, &gc)) in ci.geoms.iter().zip(&ci.geom_chunks).enumerate() {
                match self.chunks.get(&gc) {
                    Some(m) if m.kind == Chunk::Geom(q) => {
                        edges_sum += m.geom_edges as u64;
                        if gi < tgc {
                            t_edges_sum += m.geom_edges as u64;
                        }
                    }
                    _ => return Err(Error::Invalid("cell geom chunk mismatch")),
                }
                let key = (q as u64) * (ng as u64) + (g as u64);
                if let Some(&prev) = self.geom_part.get(&key)
                    && prev != expected
                {
                    return Err(Error::Invalid("geometry assigned to two parts in group"));
                }
            }
            if edges_sum != ci.stats[3] as u64 {
                return Err(Error::Invalid("cell edge count mismatch"));
            }
            ci.transit_edges =
                u32::try_from(t_edges_sum).map_err(|_| Error::Invalid("cell transit edges"))?;
            for &q in &ci.geoms {
                let key = (q as u64) * (ng as u64) + (g as u64);
                self.geom_part.insert(key, expected);
            }
            self.cells.insert(c_id as u32, ci);
        }
        Ok(())
    }

    /// Loads manifest index page `page` (`OSMRCPAG`). When
    /// `verify_hash` is true, verifies `sha256_128(bytes) == pages[page].hash`.
    pub fn load_page(&mut self, page: usize, bytes: &[u8], verify_hash: bool) -> Result<(), Error> {
        let Some(&pd) = self.pages.get(page) else {
            return Err(Error::Invalid("no such page"));
        };
        if bytes.len() != pd.length as usize {
            return Err(Error::Invalid("page length mismatch"));
        }
        if verify_hash && sha256_128(bytes) != pd.hash {
            return Err(Error::Invalid("page hash mismatch"));
        }
        if self.page_loaded[page] {
            return Ok(());
        }
        let c = parse_container(bytes, PAGE_MAGIC)?;
        let head = c.u32s("head", Some(4))?;
        if head[0] as usize != page
            || head[1] != pd.group
            || head[2] != pd.first_cell
            || head[3] != pd.cell_count
        {
            return Err(Error::Invalid("page header mismatch"));
        }
        let entries = parse_chunk_table(
            &c,
            self.chunk_count(),
            self.geom_count(),
            self.pieces.len(),
            self.cell_count(),
            self.metrics(),
            self.chunks_bytes(),
            &self.chunk_parts,
        )?;
        let cells = parse_cells_sections(
            &c,
            pd.cell_count as usize,
            self.pieces.len(),
            self.geom_count(),
            self.chunk_count(),
        )?;
        // Validate page cell ranks match page directory bounds.
        if let (Some(first), Some(last)) = (cells.first(), cells.last())
            && (first.rank_begin != pd.rank_begin || last.rank_end != pd.rank_end)
        {
            return Err(Error::Invalid("page rank bounds mismatch"));
        }
        // Validate chunk table entries against already-loaded entries and within this page.
        let mut seen_chunks = BTreeMap::new();
        let mut seen_geoms = BTreeMap::new();
        for &(id, meta) in &entries {
            if let Some(&prev) = seen_chunks.get(&id).or_else(|| self.chunks.get(&id))
                && (prev.kind != meta.kind
                    || prev.offset != meta.offset
                    || prev.length != meta.length
                    || prev.hash != meta.hash
                    || prev.geom_edges != meta.geom_edges)
            {
                return Err(Error::Invalid("conflicting chunk metadata across pages"));
            }
            seen_chunks.insert(id, meta);
            if let Chunk::Geom(q) = meta.kind {
                if let Some(&prev) = seen_geoms.get(&q).or_else(|| self.geom_edges.get(&q))
                    && prev != meta.geom_edges
                {
                    return Err(Error::Invalid("conflicting geom_edges across pages"));
                }
                seen_geoms.insert(q, meta.geom_edges);
            }
        }
        // Commit chunks (transactional: validate cells before marking page loaded).
        let mut added_chunks = Vec::new();
        let mut added_geoms = Vec::new();
        for (id, meta) in entries {
            if !self.chunks.contains_key(&id) {
                self.chunks.insert(id, meta);
                added_chunks.push(id);
            }
            if let Chunk::Geom(q) = meta.kind
                && !self.geom_edges.contains_key(&q)
            {
                self.geom_edges.insert(q, meta.geom_edges);
                added_geoms.push(q);
            }
        }
        if let Err(e) =
            self.install_cells_slice(pd.first_cell as usize, cells, Some(pd.group as usize))
        {
            for id in added_chunks {
                self.chunks.remove(&id);
            }
            for q in added_geoms {
                self.geom_edges.remove(&q);
            }
            let ng = self.groups() as u64;
            let g = pd.group as u64;
            for i in pd.first_cell..(pd.first_cell + pd.cell_count) {
                if let Some(ci) = self.cells.remove(&i) {
                    for &q in &ci.geoms {
                        self.geom_part.remove(&((q as u64) * ng + g));
                    }
                }
            }
            return Err(e);
        }
        self.page_loaded[page] = true;
        Ok(())
    }

    /// Number of metrics.
    pub fn metrics(&self) -> usize {
        self.metric_group.len()
    }

    /// Number of groups.
    pub fn groups(&self) -> usize {
        self.sizes[SIZE_GROUPS] as usize
    }

    /// Total separator pieces across all groups.
    pub fn piece_count(&self) -> usize {
        self.pieces.len()
    }

    /// Total cells across all groups.
    pub fn cell_count(&self) -> usize {
        self.sizes[SIZE_CELLS] as usize
    }

    /// Total geometry chunks across all groups.
    pub fn geom_count(&self) -> usize {
        self.sizes[SIZE_GEOMS] as usize
    }

    /// Total parts (`pieces + cells`).
    pub fn part_count(&self) -> usize {
        self.pieces.len() + self.cell_count()
    }

    /// Total chunks in `NAME.rchunks`.
    pub fn chunk_count(&self) -> usize {
        self.sizes[SIZE_CHUNKS] as usize
    }

    /// Loaded metadata of cell `c` (if inline or its page is loaded).
    #[inline]
    pub fn cell(&self, c: usize) -> Option<&CellInfo> {
        self.cells.get(&(c as u32))
    }

    /// Total byte length of `NAME.rchunks`.
    pub fn chunks_bytes(&self) -> u64 {
        (self.sizes[SIZE_CHUNKS_BYTES_LO] as u64)
            | ((self.sizes[SIZE_CHUNKS_BYTES_HI] as u64) << 32)
    }

    /// Total byte length of `NAME.rcellsidx` (0 when unpaged).
    pub fn index_bytes(&self) -> u64 {
        (self.sizes[SIZE_INDEX_BYTES_LO] as u64) | ((self.sizes[SIZE_INDEX_BYTES_HI] as u64) << 32)
    }

    /// Group table field `i` (`GROUP_*`) of group `g`.
    #[inline]
    pub fn group_info(&self, g: usize, i: usize) -> u32 {
        self.group[GROUP_FIELDS * g + i]
    }

    /// Part index of piece `p`.
    #[inline]
    pub fn piece_part(&self, p: usize) -> usize {
        p
    }

    /// Part index of cell `c`.
    #[inline]
    pub fn cell_part(&self, c: usize) -> usize {
        self.pieces.len() + c
    }

    /// Group of cell `c`.
    pub fn cell_group(&self, c: usize) -> usize {
        (0..self.groups())
            .rfind(|&g| self.group_info(g, GROUP_FIRST_CELL) as usize <= c)
            .unwrap_or(0)
    }

    /// Group of part `part` (piece or cell).
    pub fn part_group(&self, part: usize) -> usize {
        if part < self.pieces.len() {
            self.pieces[part].group as usize
        } else {
            self.cell_group(part - self.pieces.len())
        }
    }

    /// Ancestor chain `[p, parent(p), ..., root]` of piece `p`.
    #[inline]
    pub fn piece_ancestors(&self, p: usize) -> &[u32] {
        &self.anc_pieces[self.anc_first[p] as usize..self.anc_first[p + 1] as usize]
    }

    /// Cumulative vertex offsets along piece `p`'s ancestor chain (length
    /// `piece_ancestors(p).len() + 1`, last element is total ancestor vertices).
    #[inline]
    pub fn piece_anc_voff(&self, p: usize) -> &[u32] {
        let a0 = self.anc_first[p] as usize + p;
        let a1 = self.anc_first[p + 1] as usize + p + 1;
        &self.anc_voff[a0..a1]
    }

    /// Total vertex count in piece `p`'s ancestor chain (`p` through root).
    #[inline]
    pub fn piece_anc_total(&self, p: usize) -> u32 {
        *self.piece_anc_voff(p).last().unwrap_or(&0)
    }

    /// Resolves an ancestor-local vertex id `h` in piece `p`'s ancestor chain
    /// to `(piece_id, local_idx)`.
    #[inline]
    pub fn resolve_anc(&self, p: usize, h: u32) -> (u32, u32) {
        let voff = self.piece_anc_voff(p);
        let ancs = self.piece_ancestors(p);
        // Fast path: own vertex (j == 0).
        if h < voff[1] {
            return (ancs[0], h);
        }
        // Small linear scan (chain depth typically 4..10).
        let mut j = 1usize;
        while j + 1 < ancs.len() && h >= voff[j + 1] {
            j += 1;
        }
        (ancs[j], h - voff[j])
    }

    /// Maps `(anc_piece, local_idx)` to its ancestor-local id in piece `p`'s
    /// ancestor chain (`None` if `anc_piece` is not an ancestor of `p`).
    #[inline]
    pub fn to_anc_id(&self, p: usize, anc_piece: u32, local_idx: u32) -> Option<u32> {
        let ancs = self.piece_ancestors(p);
        let voff = self.piece_anc_voff(p);
        for (j, &ap) in ancs.iter().enumerate() {
            if ap == anc_piece {
                return Some(voff[j] + local_idx);
            }
        }
        None
    }

    /// Chunk metadata of chunk `ch` (if known).
    #[inline]
    pub fn chunk(&self, ch: usize) -> Option<ChunkMeta> {
        self.chunks.get(&(ch as u32)).copied()
    }

    /// Byte range `(start, end)` of chunk `ch`.
    pub fn range(&self, ch: usize) -> Option<(u64, u64)> {
        self.chunk(ch)
            .map(|m| (m.offset, m.offset + m.length as u64))
    }

    /// `SHA-256/128` hash of chunk `ch`.
    pub fn hash(&self, ch: usize) -> Option<[u8; HASH_BYTES]> {
        self.chunk(ch).map(|m| m.hash)
    }

    /// Profiles (metric indices `0..profiles.len()`) belonging to group `g`.
    pub fn group_profiles(&self, g: usize) -> impl Iterator<Item = usize> + '_ {
        (0..self.profiles.len()).filter(move |&k| self.metric_group[k] as usize == g)
    }

    /// All metrics (profiles + length if in `g`) belonging to group `g`.
    pub fn group_metrics(&self, g: usize) -> impl Iterator<Item = usize> + '_ {
        (0..self.metrics()).filter(move |&k| self.metric_group[k] as usize == g)
    }

    /// The manifest page covering rank `r` in group `g`, if paged (`None` if
    /// unpaged or no page's cell range covers `r`).
    pub fn page_of_rank(&self, g: usize, r: u32) -> Option<usize> {
        let p0 = self.group_info(g, GROUP_FIRST_PAGE) as usize;
        let np = self.group_info(g, GROUP_PAGES) as usize;
        if np == 0 {
            return None;
        }
        let slice = &self.pages[p0..p0 + np];
        let (mut lo, mut hi) = (0usize, np);
        while lo < hi {
            let mid = (lo + hi) / 2;
            if slice[mid].rank_end <= r {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        (lo < np && slice[lo].rank_begin <= r).then_some(p0 + lo)
    }

    /// The cell of group `g` holding rank `r` among loaded cells inside
    /// `[c0..c1)`.
    fn cell_of_rank_in(&self, c0: usize, c1: usize, r: u32) -> Option<usize> {
        let (mut lo, mut hi) = (c0, c1);
        while lo < hi {
            let mid = (lo + hi) / 2;
            let ci = self.cell(mid)?;
            if ci.rank_end <= r {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        if lo < c1
            && let Some(ci) = self.cell(lo)
            && ci.rank_begin <= r
            && r < ci.rank_end
        {
            return Some(lo);
        }
        None
    }

    /// Owner of global rank `r` in group `g`: either a separator piece, a cell,
    /// or an unloaded manifest page that must be loaded to resolve `r`.
    pub fn owner_of_rank(&self, g: usize, r: u32) -> Result<RankOwner, Error> {
        let find_in = |list: &[u32]| -> Option<usize> {
            let idx = list.partition_point(|&c| self.pieces[c as usize].begin <= r);
            let c = *list.get(idx.checked_sub(1)?)? as usize;
            (r < self.pieces[c].end).then_some(c)
        };
        let roots = &self.group_roots
            [self.group_root_first[g] as usize..self.group_root_first[g + 1] as usize];
        let mut deepest = find_in(roots);
        if let Some(mut p) = deepest {
            loop {
                if r >= self.pieces[p].own_begin {
                    return Ok(RankOwner::Piece(p));
                }
                let ch = &self.piece_children
                    [self.piece_child_first[p] as usize..self.piece_child_first[p + 1] as usize];
                match find_in(ch) {
                    Some(c) => {
                        p = c;
                        deepest = Some(c);
                    }
                    None => break,
                }
            }
        }
        // `r` is either in a cell or in a leaf piece (above cells).
        let (c0, c1) = if let Some(pg) = self.page_of_rank(g, r) {
            if !self.page_loaded[pg] {
                return Ok(RankOwner::NeedPage(pg));
            }
            let pd = self.pages[pg];
            (
                pd.first_cell as usize,
                (pd.first_cell + pd.cell_count) as usize,
            )
        } else if self.group_info(g, GROUP_PAGES) == 0 {
            let fc = self.group_info(g, GROUP_FIRST_CELL) as usize;
            (fc, fc + self.group_info(g, GROUP_CELLS) as usize)
        } else {
            // Paged, and `r` falls between page rank ranges -> must be a leaf piece.
            return deepest
                .map(RankOwner::Piece)
                .ok_or(Error::Invalid("rank has no owner"));
        };
        if let Some(c) = self.cell_of_rank_in(c0, c1, r) {
            return Ok(RankOwner::Cell(c));
        }
        deepest
            .map(RankOwner::Piece)
            .ok_or(Error::Invalid("rank has no owner"))
    }

    /// The part of group `g` needing geometry chunk `q`, if known.
    #[inline]
    pub fn geom_part_of(&self, q: usize, g: usize) -> Option<usize> {
        let key = (q as u64) * (self.groups() as u64) + (g as u64);
        self.geom_part.get(&key).map(|&p| p as usize)
    }

    /// Geometry chunks (`(geom_id, chunk_id)`) of piece `p`.
    pub fn piece_geoms(&self, p: usize) -> (&[u32], &[u32]) {
        let pi = &self.pieces[p];
        (&pi.geoms, &pi.geom_chunks)
    }

    /// Returns the `OSMRCPAG` page index containing global cell `c`, if paged.
    pub fn page_of_cell(&self, c: usize) -> Option<usize> {
        let g = self.cell_group(c);
        let p0 = self.group_info(g, GROUP_FIRST_PAGE) as usize;
        let np = self.group_info(g, GROUP_PAGES) as usize;
        if np == 0 {
            return None;
        }
        let c32 = c as u32;
        let pages = &self.pages[p0..p0 + np];
        let idx = pages.partition_point(|pd| pd.first_cell <= c32);
        let i = idx.checked_sub(1)?;
        let pd = pages[i];
        (c32 < pd.first_cell + pd.cell_count).then_some(p0 + i)
    }

    /// Transit geometry chunks (`(geom_id, chunk_id)`) of cell `c` (if its page is loaded).
    pub fn cell_tgeoms(&self, c: usize) -> Option<(&[u32], &[u32])> {
        self.cell(c).map(|ci| {
            let n = ci.tgeom_count as usize;
            (&ci.geoms[..n], &ci.geom_chunks[..n])
        })
    }

    /// Geometry chunks (`(geom_id, chunk_id)`) of cell `c` (if its page is loaded).
    pub fn cell_geoms(&self, c: usize) -> Option<(&[u32], &[u32])> {
        self.cell(c).map(|ci| (&ci.geoms[..], &ci.geom_chunks[..]))
    }
}

/// Resolution of a global rank `r` via [`Manifest::owner_of_rank`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RankOwner {
    /// Owned by separator piece `p`.
    Piece(usize),
    /// Owned by cell `c`.
    Cell(usize),
    /// Manifest page `pg` must be loaded to resolve `r`.
    NeedPage(usize),
}

// ---- Packed BP32 stream (shared by Edges and PieceMetric) ----

/// A BP32 stream ([`crate::bp32`]) and the offsets of its blocks (4 bytes
/// per 32 values): read whole, in order, or one value at a time.
#[derive(Clone, Debug)]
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

// ---- Edges (shared by Piece and Cell) ----

/// The arcs of a part's edges that turn restrictions moved to copies of vertices:
/// per direction listed, all its arcs. Sections of the part, all absent when
/// there are none:
///
/// ```text
/// m_dir    u32 count, BP32: the directions, gaps of the ascending 2 i + r
///          (edge i of the part; r = 1: against its shape)
/// m_count  BP32: arcs of each, less one
/// m_ends   u32 count of the arcs, BP32: per arc, its tail then its head, the
///          zigzag differences from those of the direction in `Edges::end`
/// ```
#[derive(Clone, Debug, Default)]
pub struct Moved {
    /// The directions, ascending.
    pub dir: Vec<u32>,
    /// First arc of each, and the number of arcs.
    pub first: Vec<u32>,
    /// Tail and head of each arc, local handles.
    pub ends: Vec<[u32; 2]>,
    /// Local arc of each, or [`INVALID`] from a vertex to itself.
    pub arc: Vec<u32>,
}

impl Moved {
    fn parse(
        c: &Container<'_>,
        edges: &Edges<'_>,
        handles: usize,
        first_out: &[u32],
        head: &[u32],
    ) -> Result<Self, Error> {
        const BAD: Error = Error::BadSection("moved arcs");
        let names = ["m_dir", "m_count", "m_ends"];
        let there = names.iter().filter(|n| c.get(n).is_some()).count();
        if there == 0 {
            return Ok(Self::default());
        }
        if there < names.len() {
            return Err(BAD);
        }
        let counted = |name| -> Result<(&[u8], usize), Error> {
            let b = c.u8s(name, None)?;
            // The count, for the two streams whose length nothing else gives.
            let (n, b) = b.split_first_chunk::<4>().ok_or(BAD)?;
            Ok((b, u32::from_le_bytes(*n) as usize))
        };
        let (dirs, n) = counted("m_dir")?;
        let (ends, m) = counted("m_ends")?;
        if n == 0 || n > 2 * edges.count() || m < n || m > (INVALID / 2) as usize {
            return Err(BAD);
        }
        let dir = from_gaps(dirs, n, 0, 2 * edges.count() as u32, "moved arcs")?;
        let mut first = Vec::with_capacity(n + 1);
        first.push(0u32);
        let mut total = 0u64;
        for x in bp32::decode(c.u8s("m_count", None)?, n).map_err(|_| BAD)? {
            total += u64::from(x) + 1;
            if total > m as u64 {
                return Err(BAD);
            }
            first.push(total as u32);
        }
        if total != m as u64 {
            return Err(BAD);
        }
        let codes = bp32::decode(ends, 2 * m).map_err(|_| BAD)?;
        let mut ends = Vec::with_capacity(m);
        let mut arc = Vec::with_capacity(m);
        for (i, &d) in dir.iter().enumerate() {
            let (e, r) = ((d / 2) as usize, (d % 2) as usize);
            let base = [edges.end[2 * e + r], edges.end[2 * e + 1 - r]];
            let is_loop = edges.arc[e] == INVALID;
            let up = (edges.flags[e] & E_SOURCE_LOW != 0) == (r == 0);
            for j in first[i] as usize..first[i + 1] as usize {
                let end = |s: usize| {
                    let z = codes[2 * j + s];
                    base[s].wrapping_add((z >> 1) ^ (z & 1).wrapping_neg())
                };
                let (x, y) = (end(0), end(1));
                if x.max(y) as usize >= handles {
                    return Err(BAD);
                }
                ends.push([x, y]);
                if x == y && is_loop {
                    arc.push(INVALID);
                    continue;
                }
                // An edge between two vertices keeps its way up or down.
                if x == y || (!is_loop && (x < y) != up) {
                    return Err(BAD);
                }
                let (lo, hi) = (x.min(y) as usize, x.max(y));
                if lo + 1 >= first_out.len() {
                    return Err(BAD);
                }
                let arcs = first_out[lo] as usize..first_out[lo + 1] as usize;
                let a = head[arcs.clone()].binary_search(&hi).map_err(|_| BAD)?;
                arc.push((arcs.start + a) as u32);
            }
        }
        Ok(Moved {
            dir,
            first,
            ends,
            arc,
        })
    }

    /// The arcs of direction `d` (`2 i + r`), if listed.
    #[inline]
    pub fn arcs(&self, d: u32) -> Option<core::ops::Range<usize>> {
        let i = self.dir.binary_search(&d).ok()?;
        Some(self.first[i] as usize..self.first[i + 1] as usize)
    }

    fn heap_bytes(&self) -> usize {
        4 * (self.dir.len() + self.first.len() + 2 * self.ends.len() + self.arc.len())
    }
}

/// The routing data of a part's original edges.
#[derive(Debug)]
pub struct Edges<'a> {
    /// Source and target, local handles (of an edge whose open directions are
    /// all listed in `moved`, the ends of its first arc there).
    pub end: Cow<'a, [u32]>,
    /// Local arc (or [`INVALID`] for a loop).
    pub arc: Cow<'a, [u32]>,
    /// `E_*` flags.
    pub flags: Vec<u8>,
    /// Per profile of the group: forward, backward times (`w + 1`, 0 for closed).
    pub w: Vec<Packed<'a>>,
    /// The arcs that are not simply those of `arc`.
    pub moved: Moved,
}

impl<'a> Edges<'a> {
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
        let mut name = String::new();
        for k in mf.group_profiles(g) {
            name.clear();
            name.push_str("e_w:");
            name.push_str(&mf.profiles[k]);
            let s = c.get(&name).ok_or(Error::MissingSection("e_w:<profile>"))?;
            if s.dtype != crate::flat::DType::U8 {
                return Err(Error::BadSection("e_w:<profile>"));
            }
            w.push(Packed::new(s.bytes, 2 * ne, "e_w:<profile>")?);
        }
        let mut e = Edges {
            end: Cow::Owned(end),
            flags,
            w,
            arc: Cow::Owned(arc),
            moved: Moved::default(),
        };
        if e.end.iter().any(|&h| h as usize >= handles) {
            return Err(Error::Invalid("edge end"));
        }
        e.moved = Moved::parse(c, &e, handles, first_out, head)?;
        Ok(e)
    }

    /// Number of edges.
    pub fn count(&self) -> usize {
        self.arc.len()
    }

    /// Owning copy.
    pub fn into_owned(self) -> Edges<'static> {
        Edges {
            end: Cow::Owned(self.end.into_owned()),
            arc: Cow::Owned(self.arc.into_owned()),
            flags: self.flags,
            w: self.w.into_iter().map(Packed::into_owned).collect(),
            moved: self.moved,
        }
    }

    /// The tail and head of each arc of an edge, along its shape or not.
    #[inline]
    pub fn arc_ends(&self, e: u32, along: bool) -> impl Iterator<Item = [u32; 2]> + '_ {
        let d = 2 * e + u32::from(!along);
        let (listed, plain) = match self.moved.arcs(d) {
            Some(r) => (&self.moved.ends[r], None),
            None => {
                let (s, t) = (self.end[2 * e as usize], self.end[2 * e as usize + 1]);
                (&[][..], Some(if along { [s, t] } else { [t, s] }))
            }
        };
        listed.iter().copied().chain(plain)
    }

    /// Whether the arc of edge `e` from `lo` to the higher `hi` (`up`), or back,
    /// goes along its shape; of a loop between two copies that does both, the way
    /// with the least weight in slot `s` (length: `len`), then along.
    #[inline]
    pub fn goes_along(&self, e: u32, [lo, hi]: [u32; 2], up: bool, s: usize, len: u32) -> bool {
        let i = e as usize;
        if self.arc[i] != INVALID {
            return (self.flags[i] & E_SOURCE_LOW != 0) == up;
        }
        let ends = if up { [lo, hi] } else { [hi, lo] };
        let cost = |along| {
            let there = self.arc_ends(e, along).any(|x| x == ends);
            (!there, self.weight(s, i, along, len))
        };
        cost(true) <= cost(false)
    }

    /// Bytes held by owned arrays.
    pub fn heap_bytes(&self) -> usize {
        let own = |c: &Cow<[u32]>| match c {
            Cow::Owned(v) => 4 * v.len(),
            Cow::Borrowed(_) => 0,
        };
        own(&self.end)
            + own(&self.arc)
            + self.flags.len()
            + self.w.iter().map(Packed::heap_bytes).sum::<usize>()
            + self.moved.heap_bytes()
    }

    /// Weight of edge `e` forward (`fwd`) or backward for metric slot `s`.
    #[inline]
    pub fn weight(&self, s: usize, e: usize, fwd: bool, len: u32) -> u32 {
        if s < self.w.len() {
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

// ---- Geometry chunk (`OSMRGEOM`) ----

/// A geometry chunk: BP32 shapes on the 0.1 grid, edges in Hilbert
/// order.
#[derive(Debug)]
pub struct Geom<'a> {
    /// Geometry id.
    pub id: u32,
    /// Extent of its points on the grid (min x, min y, max x, max y, units of 0.1).
    pub grid_box: [i32; 4],
    /// Length, dm.
    pub len: Vec<u32>,
    mask: &'a [u8],
    mask_bytes: usize,
    /// Monolithic edge ids.
    pub edge_id: Vec<u32>,
    /// Shape offsets.
    pub shape_first: Vec<u32>,
    anchor: Vec<[u32; 2]>,
    deltas: &'a [u8],
    blocks: Vec<u32>,
}

/// A frame coordinate of the grid: `n` tenths.
#[inline]
pub fn grid_f32(n: i64) -> f32 {
    (n as f64 / 10.0) as f32
}

/// The grid value of a frame coordinate on the grid ([`grid_f32`] gives it back
/// bit for bit); `None` if off the grid or `-0.0`.
pub fn grid_of(v: f32) -> Option<i32> {
    if !v.is_finite() || v.abs() > 1.0e8 {
        return None;
    }
    let n = (v as f64 * 10.0).round() as i64;
    (n - 3..=n + 3)
        .find(|&m| grid_f32(m).to_bits() == v.to_bits())
        .map(|m| m as i32)
}

/// Bytes of an edge's snapping mask for `metrics` metrics (1 up to 8).
pub fn mask_bytes(metrics: usize) -> usize {
    metrics.div_ceil(8).max(1)
}

impl<'a> Geom<'a> {
    /// Reads and checks geometry chunk `id`.
    pub fn from_bytes(bytes: &'a [u8], id: usize, mf: &Manifest) -> Result<Self, Error> {
        let c = parse_container(bytes, GEOM_MAGIC)?;
        let head = c.u32s("head", Some(GEOM_HEAD))?;
        if id >= mf.geom_count() {
            return Err(Error::Invalid("no such geom"));
        }
        let ne_u32 = *mf
            .geom_edges
            .get(&(id as u32))
            .ok_or(Error::Invalid("geometry metadata not loaded"))?;
        let ne = ne_u32 as usize;
        let np = head[2] as usize;
        let grid_box = [
            head[4] as i32,
            head[5] as i32,
            head[6] as i32,
            head[7] as i32,
        ];
        let two_ne = ne.checked_mul(2).ok_or(Error::Invalid("geometry header"))?;
        if head[0] as usize != id
            || head[1] as usize != ne
            || head[3] != QUANTUM_MM
            || np < two_ne
            || np >= (INVALID / 2) as usize
            || (ne > 0 && (grid_box[0] > grid_box[2] || grid_box[1] > grid_box[3]))
        {
            return Err(Error::Invalid("geometry header"));
        }
        let bp = |name: &'static str| move |_| Error::BadSection(name);
        let mask_bytes = mask_bytes(mf.sizes[SIZE_METRICS] as usize);
        let mask_len = ne
            .checked_mul(mask_bytes)
            .ok_or(Error::Invalid("geometry header"))?;
        let mask = c.u8s("e_mask", Some(mask_len))?;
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

    /// Heap bytes besides the raw chunk buffer.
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

    /// Metrics that may snap to edge `e`.
    #[inline]
    pub fn edge_mask(&self, e: u32) -> u32 {
        let b = &self.mask[e as usize * self.mask_bytes..][..self.mask_bytes];
        b.iter().rev().fold(0, |m, &x| m << 8 | x as u32)
    }

    /// Bounding box of the points in frame coordinates.
    pub fn bbox(&self) -> [f32; 4] {
        if self.count() == 0 {
            return crate::snap::EMPTY;
        }
        self.grid_box.map(|v| grid_f32(v as i64))
    }

    /// Appends the points of edges `e0..e1` (frame coordinates) to `out`.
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

// ---- CSR / gap helpers ----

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

/// Upward degrees and 0-1-2-4 StreamVByte head deltas (writer side of [`read_up`]).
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

/// Gaps of an increasing list (`v - prev - 1`, from `prev = base - 1`).
pub fn gaps_from(v: &[u32], base: u32) -> Vec<u32> {
    let mut prev = base as i64 - 1;
    v.iter()
        .map(|&x| {
            let g = (x as i64 - prev - 1) as u32;
            prev = x as i64;
            g
        })
        .collect()
}

/// Gaps of an increasing list from 0.
pub fn gaps(v: &[u32]) -> Vec<u32> {
    gaps_from(v, 0)
}

fn from_gaps(
    bytes: &[u8],
    count: usize,
    base: u32,
    bound: u32,
    what: &'static str,
) -> Result<Vec<u32>, Error> {
    let mut v = bp32::decode(bytes, count).map_err(|_| Error::BadSection(what))?;
    let mut prev = base as i64 - 1;
    for x in &mut v {
        prev += 1 + *x as i64;
        if prev < base as i64 || prev >= bound as i64 {
            return Err(Error::Invalid(what));
        }
        *x = prev as u32;
    }
    Ok(v)
}

// ---- Separator piece (`OSMRSEPP`) ----

/// A separator piece: its owned ranks, upward CSR (heads in dense
/// ancestor-local IDs), and its owned original edges.
#[derive(Debug)]
pub struct Piece<'a> {
    /// Global piece id.
    pub id: u32,
    /// Owning group.
    pub group: u32,
    /// Global rank of each owned vertex (ascending).
    pub rank: Vec<u32>,
    /// Upward CSR offsets (`k + 1`).
    pub up_first_out: Vec<u32>,
    /// Upward heads in `id`'s ancestor-local ID space (`0..piece_anc_total(id)`).
    pub up_head: Vec<u32>,
    /// Original edges owned by this piece.
    pub edges: Edges<'a>,
}

impl<'a> Piece<'a> {
    /// Reads and checks separator piece `id`.
    pub fn from_bytes(bytes: &'a [u8], id: usize, mf: &Manifest) -> Result<Self, Error> {
        let c = parse_container(bytes, PIECE_MAGIC)?;
        let head = c.u32s("head", Some(4))?;
        let pi = mf.pieces.get(id).ok_or(Error::Invalid("no such piece"))?;
        if head[0] != pi.group
            || head[1] as usize != id
            || head[2] != pi.nodes
            || head[3] != pi.edges
        {
            return Err(Error::Invalid("piece header"));
        }
        let k = pi.nodes as usize;
        let ne = pi.edges as usize;
        let handles = mf.piece_anc_total(id) as usize;
        let rank_base = if pi.flags & PIECE_LEAF == 0 {
            pi.own_begin
        } else {
            pi.begin
        };
        let rank = from_gaps(c.u8s("rank", None)?, k, rank_base, pi.end, "rank")?;
        let (up_first_out, up_head) = read_up(&c, k, handles)?;
        if up_head.len() != pi.arcs as usize {
            return Err(Error::BadSection("up_head"));
        }
        let edges = Edges::parse(
            &c,
            mf,
            pi.group as usize,
            ne,
            handles,
            &up_first_out,
            &up_head,
        )?;
        Ok(Piece {
            id: id as u32,
            group: pi.group,
            rank,
            up_first_out,
            up_head,
            edges,
        })
    }

    /// Owning copy (chunk bytes can be dropped).
    pub fn into_owned(self) -> Piece<'static> {
        Piece {
            id: self.id,
            group: self.group,
            rank: self.rank,
            up_first_out: self.up_first_out,
            up_head: self.up_head,
            edges: self.edges.into_owned(),
        }
    }

    /// Heap bytes of owned arrays.
    pub fn heap_bytes(&self) -> usize {
        4 * (self.rank.len() + self.up_first_out.len() + self.up_head.len())
            + self.edges.heap_bytes()
    }

    /// Local vertex index of global rank `r`, if owned by this piece.
    #[inline]
    pub fn local_of_rank(&self, r: u32) -> Option<u32> {
        self.rank.binary_search(&r).ok().map(|i| i as u32)
    }
}

// ---- Precomputed separator piece metric (`OSMRSEPM`) ----

/// Precomputed final weights and lazy BP32 unpack mids for one separator piece
/// and one metric (`OSMRSEPM`).
///
/// Encoding of `how` per arc direction:
/// - `0` -> [`NO_HOW`] (direction is `INF`)
/// - `2 * e + 1` -> `EDGE | e` (piece-local original edge `e`)
/// - `2 * (tail_rank - 1 - mid_rank) + 2` -> middle vertex global rank `mid_rank`
#[derive(Clone, Debug)]
pub struct PieceMetric {
    /// Final `[up, down]` weights per upward arc (`[INF, INF]` if absent).
    pub w: Vec<Pair>,
    /// Compressed `how` for upward direction (decoded lazily on unpack).
    how_up: Packed<'static>,
    /// Compressed `how` for downward direction (decoded lazily on unpack).
    how_down: Packed<'static>,
    /// Optional exact shortcut length in decimetres (Layer 1; `None` for format < 10 or length metric).
    /// `len_down_arc`/`len_down_val` store only arcs where `len_down != len_up`.
    len_up: Option<Packed<'static>>,
    len_down_arc: Vec<u32>,
    len_down_val: Vec<u32>,
    /// Optional exact shortcut travel time in deciseconds (`time.wrapping_add(1)`; `None` when `time_metric[k] == k` or format < 10).
    /// `time_down_arc`/`time_down_val` store only arcs where `time_down != time_up`.
    time_up: Option<Packed<'static>>,
    time_down_arc: Vec<u32>,
    time_down_val: Vec<u32>,
    /// Optional lazy-packed per-arc prefetch set index (`a` entries, `0` = empty,
    /// `1..=n_sets` = index into `need_first`/`need_items`; `None` for legacy CSR).
    need_set: Option<Packed<'static>>,
    /// Optional 1-wave prefetch CSR: either per unique non-empty set (`n_sets + 1`
    /// when `need_set.is_some()`) or legacy per directed arc (`2 * a + 1`).
    /// Each item in `need_items` is `2 * dp` (piece `dp`) or `2 * pg + 1` (manifest page `pg`).
    need_first: Vec<u32>,
    need_items: Vec<u32>,
    /// Optional sorted mapping from directed arc `2 * arc + dir` entering a cell to `(cell_id, root_node)` in `OSMRTRAN`.
    tref_arc: Vec<u32>,
    tref_cell: Vec<u32>,
    tref_root: Vec<u32>,
}

/// Encodes a [`How`] value for `OSMRSEPM` given the arc's tail global rank.
#[inline]
pub fn encode_piece_how(h: How, tail_rank: u32) -> u32 {
    if h == NO_HOW {
        0
    } else if h & EDGE != 0 {
        2 * (h & !EDGE) + 1
    } else {
        debug_assert!(h < tail_rank);
        2 * (tail_rank - 1 - h) + 2
    }
}

/// Decodes sparse downward summary overrides (`[count: u32][arc_bytes: u32][bp gaps][bp vals]`).
fn decode_sparse_down(
    raw: &[u8],
    n_arcs: usize,
    name: &'static str,
) -> Result<(Vec<u32>, Vec<u32>), Error> {
    if raw.len() < 8 {
        return Err(Error::BadSection(name));
    }
    let count = u32::from_le_bytes(raw[0..4].try_into().unwrap()) as usize;
    let arc_len = u32::from_le_bytes(raw[4..8].try_into().unwrap()) as usize;
    if count > n_arcs || 8usize.checked_add(arc_len).is_none_or(|e| e > raw.len()) {
        return Err(Error::BadSection(name));
    }
    let arcs = from_gaps(&raw[8..8 + arc_len], count, 0, n_arcs as u32, name)?;
    let vals = bp32::decode(&raw[8 + arc_len..], count).map_err(|_| Error::BadSection(name))?;
    Ok((arcs, vals))
}

impl PieceMetric {
    /// Reads and checks `OSMRSEPM` for piece `piece_id` and metric `metric`.
    pub fn from_bytes(
        bytes: &[u8],
        piece_id: usize,
        metric: usize,
        mf: &Manifest,
    ) -> Result<Self, Error> {
        let c = parse_container(bytes, PIECE_METRIC_MAGIC)?;
        let head = c.u32s("head", Some(3))?;
        let pi = mf
            .pieces
            .get(piece_id)
            .ok_or(Error::Invalid("no such piece"))?;
        if head[0] as usize != piece_id || head[1] as usize != metric || head[2] != pi.arcs {
            return Err(Error::Invalid("piece metric header"));
        }
        let a = pi.arcs as usize;
        let wu = bp32::decode(c.u8s("w_up", None)?, a).map_err(|_| Error::BadSection("w_up"))?;
        let wd =
            bp32::decode(c.u8s("w_down", None)?, a).map_err(|_| Error::BadSection("w_down"))?;
        let mut w = Vec::with_capacity(a);
        for i in 0..a {
            w.push([wu[i].wrapping_sub(1), wd[i].wrapping_sub(1)]);
        }
        let how_up = Packed::new(c.u8s("how_up", None)?, a, "how_up")?.into_owned();
        let how_down = Packed::new(c.u8s("how_down", None)?, a, "how_down")?.into_owned();

        let (len_up, len_down_arc, len_down_val) =
            if c.get("len_up").is_some() || c.get("len_down").is_some() {
                let lu = Packed::new(c.u8s("len_up", None)?, a, "len_up")?.into_owned();
                let (da, dv) = decode_sparse_down(c.u8s("len_down", None)?, a, "len_down")?;
                (Some(lu), da, dv)
            } else {
                (None, Vec::new(), Vec::new())
            };
        let (time_up, time_down_arc, time_down_val) =
            if c.get("time_up").is_some() || c.get("time_down").is_some() {
                let tu = Packed::new(c.u8s("time_up", None)?, a, "time_up")?.into_owned();
                let (da, dv) = decode_sparse_down(c.u8s("time_down", None)?, a, "time_down")?;
                (Some(tu), da, dv)
            } else {
                (None, Vec::new(), Vec::new())
            };

        let mut need_set = None;
        let mut need_first = Vec::new();
        let mut need_items = Vec::new();
        let mut tref_arc = Vec::new();
        let mut tref_cell = Vec::new();
        let mut tref_root = Vec::new();
        let ns = mf.pieces.len() as u32;
        let npg = mf.pages.len() as u32;
        let g = pi.group as usize;
        let g_c0 = mf.group_info(g, GROUP_FIRST_CELL);
        let g_nc = mf.group_info(g, GROUP_CELLS);
        if c.get("ext_head").is_some() {
            let eh = c.u32s("ext_head", None)?;
            let (n_sets, n_need, n_tref) = match eh.len() {
                2 => (None, eh[0] as usize, eh[1] as usize),
                3 => (Some(eh[0] as usize), eh[1] as usize, eh[2] as usize),
                _ => return Err(Error::BadSection("ext_head")),
            };
            match n_sets {
                Some(ns_cnt) => {
                    if ns_cnt > 0 || n_need > 0 || c.get("need_set").is_some() {
                        if ns_cnt == 0 && n_need > 0 {
                            return Err(Error::BadSection("need_items"));
                        }
                        need_set =
                            Some(Packed::new(c.u8s("need_set", None)?, a, "need_set")?.into_owned());
                        let deg = bp32::decode(c.u8s("need_deg", None)?, ns_cnt)
                            .map_err(|_| Error::BadSection("need_deg"))?;
                        need_first.reserve(ns_cnt + 1);
                        let mut acc = 0u32;
                        need_first.push(0);
                        for &d in &deg {
                            acc = acc.checked_add(d).ok_or(Error::BadSection("need_deg"))?;
                            need_first.push(acc);
                        }
                        if acc as usize != n_need {
                            return Err(Error::BadSection("need_items"));
                        }
                        need_items = bp32::decode(c.u8s("need_items", None)?, n_need)
                            .map_err(|_| Error::BadSection("need_items"))?;
                        for &x in &need_items {
                            let id = x >> 1;
                            if x & 1 == 0 {
                                if id >= ns || mf.pieces[id as usize].group as usize != g {
                                    return Err(Error::Invalid("need_items piece out of range"));
                                }
                            } else if id >= npg || mf.pages[id as usize].group as usize != g {
                                return Err(Error::Invalid("need_items page out of range"));
                            }
                        }
                    }
                }
                None => {
                    if n_need > 0 || c.get("need_deg").is_some() {
                        let da = pi
                            .arcs
                            .checked_mul(2)
                            .ok_or(Error::BadSection("need_deg"))?
                            as usize;
                        let deg = bp32::decode(c.u8s("need_deg", None)?, da)
                            .map_err(|_| Error::BadSection("need_deg"))?;
                        need_first.reserve(da + 1);
                        let mut acc = 0u32;
                        need_first.push(0);
                        for &d in &deg {
                            acc = acc.checked_add(d).ok_or(Error::BadSection("need_deg"))?;
                            need_first.push(acc);
                        }
                        if acc as usize != n_need {
                            return Err(Error::BadSection("need_items"));
                        }
                        need_items = bp32::decode(c.u8s("need_items", None)?, n_need)
                            .map_err(|_| Error::BadSection("need_items"))?;
                        for &x in &need_items {
                            let id = x >> 1;
                            if x & 1 == 0 {
                                if id >= ns || mf.pieces[id as usize].group as usize != g {
                                    return Err(Error::Invalid("need_items piece out of range"));
                                }
                            } else if id >= npg || mf.pages[id as usize].group as usize != g {
                                return Err(Error::Invalid("need_items page out of range"));
                            }
                        }
                    }
                }
            }
            if n_tref > 0 {
                let da = pi
                    .arcs
                    .checked_mul(2)
                    .ok_or(Error::BadSection("tref_arc"))?;
                tref_arc = from_gaps(c.u8s("tref_arc", None)?, n_tref, 0, da, "tref_arc")?;
                let tref_local = bp32::decode(c.u8s("tref_cell", None)?, n_tref)
                    .map_err(|_| Error::BadSection("tref_cell"))?;
                tref_root = bp32::decode(c.u8s("tref_root", None)?, n_tref)
                    .map_err(|_| Error::BadSection("tref_root"))?;
                tref_cell.reserve(n_tref);
                for &lc in &tref_local {
                    if lc >= g_nc {
                        return Err(Error::Invalid("tref_cell out of range"));
                    }
                    tref_cell.push(g_c0 + lc);
                }
            }
        }

        Ok(PieceMetric {
            w,
            how_up,
            how_down,
            len_up,
            len_down_arc,
            len_down_val,
            time_up,
            time_down_arc,
            time_down_val,
            need_set,
            need_first,
            need_items,
            tref_arc,
            tref_cell,
            tref_root,
        })
    }

    /// Decodes `how` for arc `arc` (`up = true` for upward, `false` for
    /// downward), given the arc's tail global rank and piece edge count.
    #[inline]
    pub fn how(
        &self,
        arc: usize,
        up: bool,
        tail_rank: u32,
        piece_edges: u32,
    ) -> Result<How, Error> {
        let code = if up {
            self.how_up.get(arc)
        } else {
            self.how_down.get(arc)
        }
        .ok_or(Error::Invalid("piece how index"))?;
        if code == 0 {
            return Ok(NO_HOW);
        }
        if code & 1 != 0 {
            let e = code >> 1;
            if e >= piece_edges {
                return Err(Error::Invalid("piece how edge"));
            }
            return Ok(EDGE | e);
        }
        let delta = (code >> 1) - 1;
        if delta >= tail_rank {
            return Err(Error::Invalid("piece how mid rank"));
        }
        Ok(tail_rank - 1 - delta)
    }

    /// Whether exact shortcut `(length_dm, time_ds)` summaries are available on this piece.
    #[inline]
    pub fn has_summary(&self, is_length_metric: bool, same_time_metric: bool) -> bool {
        (is_length_metric || self.len_up.is_some()) && (same_time_metric || self.time_up.is_some())
    }

    /// Exact shortcut length in decimetres for `(arc, up)`, if summaries are present.
    #[inline]
    pub fn shortcut_len(&self, arc: usize, up: bool, is_length_metric: bool) -> Option<u32> {
        if is_length_metric {
            let w = self.w.get(arc)?[if up { 0 } else { 1 }];
            return Some(if w == INF { 0 } else { w });
        }
        let lu = self.len_up.as_ref()?;
        if !up && let Ok(i) = self.len_down_arc.binary_search(&(arc as u32)) {
            return Some(self.len_down_val[i]);
        }
        lu.get(arc)
    }

    /// Exact shortcut travel time in deciseconds for `(arc, up)`, if summaries are present.
    #[inline]
    pub fn shortcut_time(&self, arc: usize, up: bool, same_time_metric: bool) -> Option<u32> {
        if same_time_metric {
            return Some(self.w.get(arc)?[if up { 0 } else { 1 }]);
        }
        let tu = self.time_up.as_ref()?;
        let v = if !up && let Ok(i) = self.time_down_arc.binary_search(&(arc as u32)) {
            self.time_down_val[i]
        } else {
            tu.get(arc)?
        };
        Some(v.wrapping_sub(1))
    }

    /// Encoded descendant needs for `(arc, up)` (`2 * dp` = piece, `2 * pg + 1` = manifest page).
    #[inline]
    pub fn needed_for(&self, arc: usize, up: bool) -> &[u32] {
        if self.need_first.is_empty() {
            return &[];
        }
        if let Some(ref ns) = self.need_set {
            let Some(sid) = ns.get(arc) else {
                return &[];
            };
            let sid = sid as usize;
            if sid == 0 || sid >= self.need_first.len() {
                return &[];
            }
            let b = self.need_first[sid - 1] as usize;
            let e = self.need_first[sid] as usize;
            return &self.need_items[b..e];
        }
        let idx = 2 * arc + if up { 0 } else { 1 };
        let b = self.need_first[idx] as usize;
        let e = self.need_first[idx + 1] as usize;
        &self.need_items[b..e]
    }

    /// If `(arc, up)` enters a cell via Layer 2 transit, returns `(cell_id, root_node)`.
    #[inline]
    pub fn transit_ref(&self, arc: usize, up: bool) -> Option<(u32, u32)> {
        if self.tref_arc.is_empty() {
            return None;
        }
        let key = (2 * arc + if up { 0 } else { 1 }) as u32;
        let idx = self.tref_arc.binary_search(&key).ok()?;
        Some((self.tref_cell[idx], self.tref_root[idx]))
    }

    /// Heap bytes held.
    pub fn heap_bytes(&self) -> usize {
        8 * self.w.len()
            + self.how_up.heap_bytes()
            + self.how_down.heap_bytes()
            + self.len_up.as_ref().map_or(0, Packed::heap_bytes)
            + 4 * (self.len_down_arc.len() + self.len_down_val.len())
            + self.time_up.as_ref().map_or(0, Packed::heap_bytes)
            + 4 * (self.time_down_arc.len() + self.time_down_val.len())
            + self.need_set.as_ref().map_or(0, Packed::heap_bytes)
            + 4 * (self.need_first.len()
                + self.need_items.len()
                + self.tref_arc.len()
                + self.tref_cell.len()
                + self.tref_root.len())
    }
}

// ---- Pre-unpacked cell transit DAG (`OSMRTRAN`) ----

/// Pre-unpacked binary-tree transit DAG for cell `cell_id` and metric `metric` (`OSMRTRAN`).
///
/// Nodes `0..n_leaves` are directed transit original edges referencing the
/// cell's leading `tgeom_count` transit geometry chunks; nodes
/// `n_leaves..n_leaves + n_nodes` are internal shortcut expansions whose two
/// children are strictly smaller node indices (acyclic by construction).
#[derive(Clone, Debug)]
pub struct Transit {
    /// Global cell id.
    pub cell_id: u32,
    /// Global metric id.
    pub metric: u32,
    /// Per leaf: `2 * tgeom_edge_idx + (along as u32)`.
    pub leaf_edge: Vec<u32>,
    /// Per leaf: edge weight in `metric`.
    pub leaf_w: Vec<u32>,
    /// Per leaf: edge weight in `time_metric[metric]` (`None` when `time_metric[metric] == metric`).
    pub leaf_time: Option<Vec<u32>>,
    /// Per leaf: global rank of the destination vertex (for `alternatives` local-optimality tests).
    pub leaf_head: Vec<u32>,
    /// Per internal node `i` (id `n_leaves + i`): left child `< n_leaves + i`.
    pub node_left: Vec<u32>,
    /// Per internal node `i` (id `n_leaves + i`): right child `< n_leaves + i`.
    pub node_right: Vec<u32>,
}

impl Transit {
    /// Reads and validates `OSMRTRAN` for `(cell_id, metric)` (the cell's page must be loaded).
    pub fn from_bytes(
        bytes: &[u8],
        cell_id: usize,
        metric: usize,
        mf: &Manifest,
    ) -> Result<Self, Error> {
        let c = parse_container(bytes, TRANSIT_MAGIC)?;
        let head = c.u32s("head", Some(4))?;
        let ci = mf
            .cell(cell_id)
            .ok_or(Error::Invalid("cell page not loaded"))?;
        let g = mf.cell_group(cell_id);
        if head[0] as usize != cell_id
            || head[1] as usize != metric
            || metric >= mf.metrics()
            || mf.metric_group[metric] as usize != g
        {
            return Err(Error::Invalid("transit header"));
        }
        let n_leaves = head[2] as usize;
        let n_nodes = head[3] as usize;
        let total = n_leaves
            .checked_add(n_nodes)
            .ok_or(Error::Invalid("transit node count"))?;
        if total >= INVALID as usize {
            return Err(Error::Invalid("transit node count"));
        }
        let leaf_edge = bp32::decode(c.u8s("leaf_edge", None)?, n_leaves)
            .map_err(|_| Error::BadSection("leaf_edge"))?;
        let max_edge_code = (ci.transit_edges as u64) * 2;
        if leaf_edge.iter().any(|&v| (v as u64) >= max_edge_code) {
            return Err(Error::Invalid("transit leaf edge out of range"));
        }
        let mut leaf_w = bp32::decode(c.u8s("leaf_w", None)?, n_leaves)
            .map_err(|_| Error::BadSection("leaf_w"))?;
        for w in &mut leaf_w {
            *w = w.wrapping_sub(1);
        }
        let same_time = mf.time_metric[metric] == metric;
        let leaf_time = if same_time {
            None
        } else {
            let mut lt = bp32::decode(c.u8s("leaf_time", None)?, n_leaves)
                .map_err(|_| Error::BadSection("leaf_time"))?;
            for w in &mut lt {
                *w = w.wrapping_sub(1);
            }
            Some(lt)
        };
        let n_ranks = mf.group_info(g, GROUP_RANKS);
        let head_zz = bp32::decode(c.u8s("leaf_head", None)?, n_leaves)
            .map_err(|_| Error::BadSection("leaf_head"))?;
        let mut leaf_head = Vec::with_capacity(n_leaves);
        let base = ci.rank_begin as i64;
        for &z in &head_zz {
            let r = base + i64::from(bp32::unzigzag32(z));
            if r < 0 || r >= i64::from(n_ranks) {
                return Err(Error::Invalid("transit leaf head rank out of range"));
            }
            leaf_head.push(r as u32);
        }
        let left_d = bp32::decode(c.u8s("node_left", None)?, n_nodes)
            .map_err(|_| Error::BadSection("node_left"))?;
        let right_d = bp32::decode(c.u8s("node_right", None)?, n_nodes)
            .map_err(|_| Error::BadSection("node_right"))?;
        let mut node_left = Vec::with_capacity(n_nodes);
        let mut node_right = Vec::with_capacity(n_nodes);
        for i in 0..n_nodes {
            let cur = (n_leaves + i) as u32;
            let dl = left_d[i];
            let dr = right_d[i];
            if dl >= cur || dr >= cur {
                return Err(Error::Invalid("transit node child out of range"));
            }
            node_left.push(cur - 1 - dl);
            node_right.push(cur - 1 - dr);
        }
        Ok(Transit {
            cell_id: cell_id as u32,
            metric: metric as u32,
            leaf_edge,
            leaf_w,
            leaf_time,
            leaf_head,
            node_left,
            node_right,
        })
    }

    /// Total nodes (`n_leaves + n_nodes`).
    #[inline]
    pub fn node_count(&self) -> usize {
        self.leaf_edge.len() + self.node_left.len()
    }

    /// Heap bytes held.
    pub fn heap_bytes(&self) -> usize {
        4 * (self.leaf_edge.len()
            + self.leaf_w.len()
            + self.leaf_time.as_ref().map_or(0, Vec::len)
            + self.leaf_head.len()
            + self.node_left.len()
            + self.node_right.len())
    }
}

// ---- Cell (`OSMRCELL`) ----

/// A self-contained cell chunk (`OSMRCELL`).
#[derive(Debug)]
pub struct Cell<'a> {
    /// Global cell id.
    pub id: u32,
    /// Owning group.
    pub group: u32,
    /// First rank.
    pub rank_begin: u32,
    /// Owned vertices.
    pub k: u32,
    /// Boundary vertices.
    pub b: u32,
    /// Boundary vertices in `parent_piece`'s dense ancestor-local ID space (ascending).
    pub boundary: Vec<u32>,
    /// Upward CSR of the cell's vertices.
    pub up_first_out: Vec<u32>,
    /// Heads, local handles (`0..k` own, `k..k+b` boundary).
    pub up_head: Vec<u32>,
    /// Edges with an end in the cell.
    pub edges: Edges<'a>,
}

impl<'a> Cell<'a> {
    /// Reads and checks cell chunk `id` against its manifest (cell's page must
    /// be loaded).
    pub fn from_bytes(bytes: &'a [u8], id: usize, mf: &Manifest) -> Result<Self, Error> {
        let c = parse_container(bytes, CELL_MAGIC)?;
        let head = c.u32s("head", Some(6))?;
        let ci = mf.cell(id).ok_or(Error::Invalid("cell page not loaded"))?;
        let g = mf.cell_group(id);
        let local = id - mf.group_info(g, GROUP_FIRST_CELL) as usize;
        let k = (ci.rank_end - ci.rank_begin) as usize;
        let nb = ci.stats[1] as usize;
        let ne = ci.stats[3] as usize;
        if head[0] as usize != g
            || head[1] as usize != local
            || head[2] != ci.rank_begin
            || head[3] as usize != k
            || head[4] as usize != nb
            || head[5] as usize != ne
        {
            return Err(Error::Invalid("cell header"));
        }
        let anc_bound = if ci.parent_piece == INVALID {
            0
        } else {
            mf.piece_anc_total(ci.parent_piece as usize)
        };
        let boundary = from_gaps(c.u8s("boundary", None)?, nb, 0, anc_bound, "boundary")?;
        let (up_first_out, up_head) = read_up(&c, k, k + nb)?;
        if up_head.len() != ci.stats[2] as usize {
            return Err(Error::BadSection("up_head"));
        }
        let edges = Edges::parse(&c, mf, g, ne, k + nb, &up_first_out, &up_head)?;
        for i in 0..edges.count() {
            if edges.end[2 * i] as usize >= k && edges.end[2 * i + 1] as usize >= k {
                return Err(Error::Invalid("cell edge outside the cell"));
            }
        }
        let own = |x: &[u32; 2]| (x[0].min(x[1]) as usize) < k;
        if !edges.moved.ends.iter().all(own) {
            return Err(Error::Invalid("cell edge outside the cell"));
        }
        Ok(Cell {
            id: id as u32,
            group: g as u32,
            rank_begin: ci.rank_begin,
            k: k as u32,
            b: nb as u32,
            boundary,
            up_first_out,
            up_head,
            edges,
        })
    }

    /// Owning copy (chunk bytes can be dropped).
    pub fn into_owned(self) -> Cell<'static> {
        Cell {
            id: self.id,
            group: self.group,
            rank_begin: self.rank_begin,
            k: self.k,
            b: self.b,
            boundary: self.boundary,
            up_first_out: self.up_first_out,
            up_head: self.up_head,
            edges: self.edges.into_owned(),
        }
    }

    /// Heap bytes of owned arrays.
    pub fn heap_bytes(&self) -> usize {
        4 * (self.boundary.len() + self.up_first_out.len() + self.up_head.len())
            + self.edges.heap_bytes()
    }
}
