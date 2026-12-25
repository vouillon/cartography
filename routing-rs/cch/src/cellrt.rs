//! Routing on a cell pack ([`crate::cells`], format 8 or 7): on-demand manifest index
//! pages (`OSMRCPAG`), path-wise precomputed separator pieces (`OSMRSEPP` +
//! per-metric `OSMRSEPM`), self-contained cells (`OSMRCELL`), and shared edge
//! geometry chunks (`OSMRGEOM`).
//!
//! # On-demand loading & unified exact mode
//!
//! - Every separator piece carries its precomputed final weights and lazy BP32
//!   unpack mids in `OSMRSEPM` (0 ms T customisation, exact full-graph
//!   distances from the first query).
//! - Cells are self-contained (boundary vertices are stored in `OSMRCELL` in
//!   the parent piece's dense ancestor-local ID space) and customised lazily
//!   on demand when touched as an endpoint or corridor cell.
//! - Both [`CellRouter::snap`] and [`CellRouter::route`] report any missing
//!   manifest pages (`NEED_PAGE`) and chunks (`NEED_CHUNK`, in load order) via
//!   [`CellRouter::needed`], so callers run one uniform fetch-and-retry loop.

use crate::alt::{self, Arc, Label, Limits, Search, Source};
use crate::cells::{
    Cell, Chunk, E_SOURCE_LOW, Edges, GROUP_CELLS, GROUP_FIRST_CELL, GROUP_FIRST_PAGE,
    GROUP_FIRST_PIECE, GROUP_METRICS, GROUP_PAGES, GROUP_PIECES, Geom, Manifest, Piece,
    PieceMetric, RankOwner,
};
use crate::customize::{EDGE, How, NO_HOW, Pair, Up, is_mid, relax};
use crate::route::{Kind, Route, RouteError, part};
use crate::sha256::sha256_128;
use crate::snap::{
    EMPTY, FANOUT, Snap, SnapTree, better, box_d2, grow, may_hold, point_segment, tie,
};
use crate::{Error, INF, INVALID};
use alloc::boxed::Box;
use alloc::vec;
use alloc::vec::Vec;

/// A parsed value borrowing from a buffer it owns. The value is declared
/// first, so it is dropped before the buffer.
pub(crate) struct Owned<T> {
    value: T,
    _buf: Option<Box<[u64]>>,
}

impl<T> Owned<T> {
    /// Parses bytes that outlive the program (mapped file in native tools).
    pub(crate) fn borrowed(
        bytes: &'static [u8],
        parse: impl FnOnce(&'static [u8]) -> Result<T, Error>,
    ) -> Result<Self, Error> {
        Ok(Owned {
            value: parse(bytes)?,
            _buf: None,
        })
    }

    /// Parses `len` bytes of `buf` with `parse`.
    pub(crate) fn new(
        buf: Box<[u64]>,
        len: usize,
        parse: impl FnOnce(&'static [u8]) -> Result<T, Error>,
    ) -> Result<Self, Error> {
        if len > buf.len() * 8 {
            return Err(Error::Truncated);
        }
        // SAFETY: `buf` is owned by this struct, never mutated or reallocated
        // while `value` exists, and dropped after `value`. The `'static`
        // lifetime never escapes `Owned`.
        let bytes: &'static [u8] =
            unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
        Ok(Owned {
            value: parse(bytes)?,
            _buf: Some(buf),
        })
    }
}

impl<T> core::ops::Deref for Owned<T> {
    type Target = T;
    fn deref(&self) -> &T {
        &self.value
    }
}

impl<T> core::ops::DerefMut for Owned<T> {
    fn deref_mut(&mut self) -> &mut T {
        &mut self.value
    }
}

/// Kind tag in [`CellRouter::needed_flat`]: load manifest page from `NAME.rcellsidx`.
pub const NEED_PAGE: u32 = 0;
/// Kind tag in [`CellRouter::needed_flat`]: load chunk from `NAME.rchunks`.
pub const NEED_CHUNK: u32 = 1;

/// An unloaded page or chunk needed to complete a snap or route.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Need {
    /// Manifest index page `pg` in `NAME.rcellsidx`.
    Page(u32),
    /// Chunk `ch` in `NAME.rchunks`.
    Chunk(u32),
}

/// A vertex: `(part, local id)` where `part < ns` is a piece and `part >= ns`
/// is cell `part - ns`.
pub type Handle = (u32, u32);

const NO_HANDLE: Handle = (INVALID, INVALID);
const NO_PRED: (u32, u32) = (INVALID, INVALID);

/// Reusable scratch buffers for cell customisation (avoids keeping per-cell
/// downward indices, `node_arc`, and corridor-cell `w` arrays in RAM).
#[derive(Default)]
struct CustScratch {
    down_first: Vec<u32>,
    down_next: Vec<u32>,
    down_tail: Vec<u32>,
    down_arc: Vec<u32>,
    node_arc: Vec<u32>,
    w_tmp: Vec<Pair>,
    ws: Vec<u32>,
}

impl CustScratch {
    fn heap_bytes(&self) -> usize {
        4 * (self.down_first.capacity()
            + self.down_next.capacity()
            + self.down_tail.capacity()
            + self.down_arc.capacity()
            + self.node_arc.capacity()
            + self.ws.capacity())
            + 8 * self.w_tmp.capacity()
    }
}

/// A loaded separator piece (`OSMRSEPP`).
struct PiecePart {
    p: Piece<'static>,
    /// Geometry chunks and their edge offsets.
    geom: Vec<u32>,
    geom_first: Vec<u32>,
    /// Global id and length of each owned edge.
    edge_id: Vec<u32>,
    edge_len: Vec<u32>,
    /// Query scratch (length `p.rank.len()`).
    fwd: Vec<u32>,
    bwd: Vec<u32>,
    fwd_pred: Vec<(u32, u32)>,
    bwd_pred: Vec<(u32, u32)>,
    bytes: usize,
}

/// A loaded cell (`OSMRCELL`).
struct CellPart {
    c: Cell<'static>,
    parent_piece: u32,
    geom: Vec<u32>,
    geom_first: Vec<u32>,
    edge_id: Vec<u32>,
    edge_len: Vec<u32>,
    /// Per metric slot of the cell's group: customised weights (kept only for
    /// endpoint / explicitly customised cells) and unpack ways.
    w: Vec<Vec<Pair>>,
    how: Vec<Vec<[How; 2]>>,
    has_w: Vec<bool>,
    has_how: Vec<bool>,
    /// Query scratch (allocated lazily only when the cell is a query endpoint).
    fwd: Vec<u32>,
    bwd: Vec<u32>,
    fwd_pred: Vec<(u32, u32)>,
    bwd_pred: Vec<(u32, u32)>,
    bytes: usize,
}

/// A loaded geometry chunk and its lazy snapping tree.
struct GeomPart {
    g: Owned<Geom<'static>>,
    bbox: [f32; 4],
    mask: u32,
    tree: Option<SnapTree>,
    bytes: usize,
}

impl PiecePart {
    #[inline]
    fn arc_tail(&self, a: u32) -> u32 {
        (self.p.up_first_out.partition_point(|&o| o <= a) - 1) as u32
    }

    #[inline]
    fn find_arc(&self, lo: u32, hi: u32) -> Option<u32> {
        let start = self.p.up_first_out[lo as usize] as usize;
        let end = self.p.up_first_out[lo as usize + 1] as usize;
        self.p.up_head[start..end]
            .binary_search(&hi)
            .ok()
            .map(|i| (start + i) as u32)
    }

    #[inline]
    fn geom_of(&self, e: u32) -> (usize, u32) {
        let i = self.geom_first.partition_point(|&f| f <= e) - 1;
        (i, e - self.geom_first[i])
    }
}

impl CellPart {
    #[inline]
    fn arc_tail(&self, a: u32) -> u32 {
        (self.c.up_first_out.partition_point(|&o| o <= a) - 1) as u32
    }

    #[inline]
    fn find_arc(&self, lo: u32, hi: u32) -> Option<u32> {
        let start = self.c.up_first_out[lo as usize] as usize;
        let end = self.c.up_first_out[lo as usize + 1] as usize;
        self.c.up_head[start..end]
            .binary_search(&hi)
            .ok()
            .map(|i| (start + i) as u32)
    }

    #[inline]
    fn geom_of(&self, e: u32) -> (usize, u32) {
        let i = self.geom_first.partition_point(|&f| f <= e) - 1;
        (i, e - self.geom_first[i])
    }

    #[inline]
    fn ensure_query_scratch(&mut self) {
        let k = self.c.k as usize;
        if self.fwd.len() != k {
            self.fwd.resize(k, INF);
            self.bwd.resize(k, INF);
            self.fwd_pred.resize(k, NO_PRED);
            self.bwd_pred.resize(k, NO_PRED);
        }
    }

    #[inline]
    fn heap_bytes(&self) -> usize {
        self.bytes
            + 8 * self.w.iter().map(Vec::len).sum::<usize>()
            + 8 * self.how.iter().map(Vec::len).sum::<usize>()
            + 4 * (self.fwd.capacity() + self.bwd.capacity())
            + 8 * (self.fwd_pred.capacity() + self.bwd_pred.capacity())
    }
}

/// Builds the snapping tree of a geometry chunk.
fn build_tree(g: &Geom, bbox: &[f32; 4], pts: &mut Vec<[f32; 2]>) -> Result<SnapTree, Error> {
    let ne = g.count();
    let nl = ne.div_ceil(FANOUT);
    let (mut boxes, mut masks) = (Vec::with_capacity(nl), Vec::with_capacity(nl));
    for j in 0..nl {
        let (e0, e1) = (j * FANOUT, ((j + 1) * FANOUT).min(ne));
        pts.clear();
        g.edges_xy(e0 as u32, e1 as u32, pts)?;
        let b = pts.iter().fold(EMPTY, |b, p| grow(b, p[0], p[1]));
        if b[0] < bbox[0] || b[1] < bbox[1] || b[2] > bbox[2] || b[3] > bbox[3] {
            return Err(Error::Invalid("a point outside its geometry chunk's box"));
        }
        boxes.push(b);
        masks.push((e0..e1).fold(0, |m, e| m | g.edge_mask(e as u32)));
    }
    Ok(SnapTree::from_leaves(boxes, masks))
}

#[allow(clippy::too_many_arguments)]
fn snap_leaf(
    g: &Geom,
    leaf: usize,
    mask: u32,
    px: f64,
    py: f64,
    max_d2: f64,
    pts: &mut Vec<[f32; 2]>,
    best: &mut Option<Snap>,
) -> Result<(), Error> {
    let (e0, e1) = (leaf * FANOUT, ((leaf + 1) * FANOUT).min(g.count()));
    pts.clear();
    g.edges_xy(e0 as u32, e1 as u32, pts)?;
    let mut at = 0usize;
    for e in e0 as u32..e1 as u32 {
        let n = g.point_count(e) as usize;
        let ps = &pts[at..at + n];
        at += n;
        if g.edge_mask(e) & mask == 0 {
            continue;
        }
        let id = g.edge_id[e as usize];
        for k in 0..n - 1 {
            let ([ax, ay], [bx, by]) = (ps[k], ps[k + 1]);
            let (d2, t, x, y) = point_segment(px, py, ax as f64, ay as f64, bx as f64, by as f64);
            let key = tie(id, k as u32);
            if d2 <= max_d2 && better(d2, key, best) {
                *best = Some(Snap {
                    seg: k as u32,
                    tie: key,
                    edge: e,
                    t,
                    x,
                    y,
                    d2,
                });
            }
        }
    }
    Ok(())
}

/// Builds the downward index (for own vertices `0..k` only) into reusable scratch.
fn build_down_index(first_out: &[u32], head: &[u32], scratch: &mut CustScratch) {
    let k = first_out.len() - 1;
    scratch.down_first.clear();
    scratch.down_first.resize(k + 1, 0);
    for &y in head {
        if (y as usize) < k {
            scratch.down_first[y as usize + 1] += 1;
        }
    }
    for i in 0..k {
        scratch.down_first[i + 1] += scratch.down_first[i];
    }
    let m_down = scratch.down_first[k] as usize;
    scratch.down_next.clear();
    scratch
        .down_next
        .extend_from_slice(&scratch.down_first[..k]);
    scratch.down_tail.resize(m_down, 0);
    scratch.down_arc.resize(m_down, 0);
    for z in 0..k {
        for a in first_out[z] as usize..first_out[z + 1] as usize {
            let y = head[a] as usize;
            if y < k {
                let s = scratch.down_next[y] as usize;
                scratch.down_next[y] += 1;
                scratch.down_tail[s] = z as u32;
                scratch.down_arc[s] = a as u32;
            }
        }
    }
}

fn check_edge_arcs(e: &Edges, first_out: &[u32], head: &[u32]) -> Result<(), Error> {
    for i in 0..e.count() {
        let a = e.arc[i];
        let (s, t) = (e.end[2 * i], e.end[2 * i + 1]);
        if a == INVALID {
            if s != t {
                return Err(Error::Invalid("edge without arc"));
            }
            continue;
        }
        let tail = (first_out.partition_point(|&o| o <= a) - 1) as u32;
        let (lo, hi) = if e.flags[i] & E_SOURCE_LOW != 0 {
            (s, t)
        } else {
            (t, s)
        };
        if tail != lo || head[a as usize] != hi {
            return Err(Error::Invalid("edge arc does not join its ends"));
        }
    }
    Ok(())
}

/// One arc to unpack: in `part`, own arc `arc` from own vertex `lo` to local
/// handle `hi`, traversed upwards (`lo -> hi`) or downwards.
#[derive(Clone, Copy, Debug)]
struct Step {
    part: u32,
    arc: u32,
    lo: u32,
    hi: u32,
    up: bool,
}

/// An edge of an unpacked path: part (`0..ns` piece, `ns..` cell), local edge,
/// along its shape.
#[derive(Clone, Copy, Debug, Default)]
struct PathEdge {
    part: u32,
    edge: u32,
    along: bool,
    /// The vertex where it arrives, local to `part`.
    to: u32,
}

/// A snapped endpoint in a cell pack.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct CEndpoint {
    /// Query point.
    pub qx: f64,
    /// See `qx`.
    pub qy: f64,
    /// Metric.
    pub metric: u32,
    /// Part of the edge (`0..ns` piece, `ns..` cell).
    pub part: u32,
    /// Local edge index within `part`.
    pub edge: u32,
    /// Geometry chunk of the edge.
    pub geom: u32,
    /// Snap (edge and segment local to the geometry chunk; `tie` is global).
    pub snap: Snap,
    /// Fraction of the edge from its source.
    pub frac: f64,
}

/// Result of a snap.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SnapResult {
    /// Snapped.
    Found,
    /// No open road within the distance in the whole pack.
    None,
    /// Unloaded page(s) or chunk(s) are needed; inspect [`CellRouter::needed`].
    Need,
}

/// Why an operation on a cell pack failed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CellError {
    /// As for the monolithic router.
    Route(RouteError),
    /// Unloaded page(s) or chunk(s) are needed; inspect [`CellRouter::needed`].
    Need,
}

/// The routing state over a cell pack.
pub struct CellRouter {
    mf: Manifest,
    pieces: Vec<Option<PiecePart>>,
    /// Per piece `p`, per metric slot `0..GROUP_METRICS`: precomputed metric.
    piece_metrics: Vec<Vec<Option<PieceMetric>>>,
    cells: Vec<Option<CellPart>>,
    geoms: Vec<Option<GeomPart>>,
    metrics: usize,
    group: Vec<usize>,
    /// Metric slot within its group (`0..GROUP_METRICS`).
    slot: Vec<usize>,
    /// Profile weight slot (`0..group_profiles.count`, or `group_profiles.count` for length).
    weight_slot: Vec<usize>,
    /// Cells customised by the last [`CellRouter::customize`] or [`CellRouter::route`].
    pub last_customized_cells: u32,
    /// Snapped endpoints.
    pub endpoints: [Option<CEndpoint>; 2],
    last: (Handle, Handle),
    meet: Handle,
    dist: u32,
    stack: Vec<Step>,
    top: Vec<Step>,
    /// The vertices or copies where the last route could leave the origin's edge, along
    /// its shape and against it, and reach the target's.
    ends: [[Vec<Handle>; 2]; 2],
    path: Vec<PathEdge>,
    polyline: Vec<f32>,
    snap_cand: Vec<(f64, u32)>,
    /// Unloaded pages, cells and pieces (0, 1, 2) whose boxes contain the point.
    snap_around: Vec<(u8, u32)>,
    pts: Vec<[f32; 2]>,
    cust: CustScratch,
    /// Tree nodes visited by the last query.
    pub visited: u32,
    /// Snapping trees built so far.
    pub trees_built: u32,
    /// Needed items from the last `Need` result, interleaved `[kind, id, ...]`.
    needed_flat: Vec<u32>,
    /// The search for alternatives, and the metric of the last one.
    search: Search<Handle, PathEdge>,
    searched: usize,
}

impl CellRouter {
    /// Opens a root manifest (`NAME.rcells`).
    pub fn new(buf: Box<[u64]>, len: usize) -> Result<Self, Error> {
        if len > buf.len() * 8 {
            return Err(Error::Truncated);
        }
        // SAFETY: `len <= 8 * buf.len()`. `Manifest::from_bytes` copies out
        // every array it keeps; `buf` is dropped on return.
        let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
        Self::from_bytes(bytes)
    }

    /// Opens a root manifest directly from a byte slice.
    pub fn from_bytes(bytes: &[u8]) -> Result<Self, Error> {
        let mf = Manifest::from_bytes(bytes)?;
        let metrics = mf.metrics();
        let ng = mf.groups();
        let ns = mf.piece_count();
        let nm = mf.cell_count();
        let nq = mf.geom_edges.len();
        let group: Vec<usize> = mf.metric_group.iter().map(|&g| g as usize).collect();
        let slot: Vec<usize> = mf.metric_slot.iter().map(|&s| s as usize).collect();
        let group_profile_count: Vec<usize> =
            (0..ng).map(|g| mf.group_profiles(g).count()).collect();
        let weight_slot: Vec<usize> = (0..metrics)
            .map(|k| {
                let g = group[k];
                if k >= mf.profiles.len() {
                    group_profile_count[g]
                } else {
                    mf.group_profiles(g).position(|j| j == k).unwrap_or(0)
                }
            })
            .collect();
        let piece_metrics = (0..ns)
            .map(|p| {
                let g = mf.pieces[p].group as usize;
                let gm = mf.group_info(g, GROUP_METRICS) as usize;
                (0..gm).map(|_| None).collect()
            })
            .collect();
        Ok(CellRouter {
            pieces: (0..ns).map(|_| None).collect(),
            piece_metrics,
            cells: (0..nm).map(|_| None).collect(),
            geoms: (0..nq).map(|_| None).collect(),
            metrics,
            group,
            slot,
            weight_slot,
            last_customized_cells: 0,
            endpoints: [None, None],
            last: (NO_HANDLE, NO_HANDLE),
            meet: NO_HANDLE,
            dist: INF,
            stack: Vec::new(),
            top: Vec::new(),
            ends: Default::default(),
            path: Vec::new(),
            polyline: Vec::new(),
            snap_cand: Vec::new(),
            snap_around: Vec::new(),
            pts: Vec::new(),
            cust: CustScratch::default(),
            visited: 0,
            trees_built: 0,
            needed_flat: Vec::new(),
            search: Search::default(),
            searched: 0,
            mf,
        })
    }

    /// The manifest.
    pub fn manifest(&self) -> &Manifest {
        &self.mf
    }

    /// Number of metrics.
    pub fn metric_count(&self) -> usize {
        self.metrics
    }

    /// Group of metric `k`.
    pub fn group_of(&self, k: usize) -> usize {
        self.group[k]
    }

    /// Loads manifest index page `page` (`OSMRCPAG` from `NAME.rcellsidx`).
    /// Pass `verified = true` when the caller already verified `SHA-256/128`.
    pub fn load_page(&mut self, page: usize, bytes: &[u8], verified: bool) -> Result<(), Error> {
        self.mf.load_page(page, bytes, !verified)
    }

    /// Whether manifest index page `page` is loaded.
    pub fn page_loaded(&self, page: usize) -> bool {
        self.mf.page_loaded.get(page).copied().unwrap_or(false)
    }

    /// Number of loaded manifest pages.
    pub fn loaded_pages(&self) -> usize {
        self.mf.page_loaded.iter().filter(|&&b| b).count()
    }

    /// Whether chunk `ch` is currently loaded.
    pub fn is_loaded(&self, ch: usize) -> bool {
        let Some(meta) = self.mf.chunk(ch) else {
            return false;
        };
        match meta.kind {
            Chunk::Geom(q) => self.geoms[q as usize].is_some(),
            Chunk::Piece(p) => self.pieces[p as usize].is_some(),
            Chunk::PieceMetric(p, k) => {
                self.piece_metrics[p as usize][self.slot[k as usize]].is_some()
            }
            Chunk::Cell(c) => self.cells[c as usize].is_some(),
        }
    }

    /// Whether part `part` (`0..ns` piece, `ns..` cell) is loaded.
    pub fn part_loaded(&self, part: usize) -> bool {
        let ns = self.pieces.len();
        if part < ns {
            self.pieces[part].is_some()
        } else {
            self.cells.get(part - ns).is_some_and(Option::is_some)
        }
    }

    /// Number of loaded cells.
    pub fn loaded_cells(&self) -> usize {
        self.cells.iter().flatten().count()
    }

    /// Number of loaded separator pieces.
    pub fn loaded_pieces(&self) -> usize {
        self.pieces.iter().flatten().count()
    }

    /// Bytes held by loaded chunks and working buffers (estimate).
    pub fn bytes(&self) -> usize {
        let pieces: usize = self.pieces.iter().flatten().map(|p| p.bytes).sum();
        let pms: usize = self
            .piece_metrics
            .iter()
            .flat_map(|v| v.iter())
            .flatten()
            .map(PieceMetric::heap_bytes)
            .sum();
        let cells: usize = self.cells.iter().flatten().map(CellPart::heap_bytes).sum();
        let geoms: usize = self.geoms.iter().flatten().map(|g| g.bytes).sum();
        pieces
            + pms
            + cells
            + geoms
            + self.cust.heap_bytes()
            + 4 * self.needed_flat.capacity()
            + 20 * (self.stack.capacity() + self.top.capacity())
            + 16 * self.path.capacity()
            + 4 * self.polyline.capacity()
            + 16 * self.snap_cand.capacity()
            + 8 * self.snap_around.capacity()
            + 8 * self.pts.capacity()
    }

    /// Drops built snapping trees (benchmarks).
    pub fn drop_snap_trees(&mut self) {
        for gp in self.geoms.iter_mut().flatten() {
            if let Some(t) = gp.tree.take() {
                gp.bytes -= t.bytes();
            }
        }
    }

    fn drop_endpoints(&mut self, part: u32) {
        for e in self.endpoints.iter_mut() {
            if e.is_some_and(|ep| ep.part == part) {
                *e = None;
            }
        }
    }

    /// Loads chunk `ch` from `len` bytes of `buf`. When `verified` is false,
    /// verifies `sha256_128(bytes) == manifest.hash(ch)`.
    pub fn load(
        &mut self,
        ch: usize,
        buf: Box<[u64]>,
        len: usize,
        verified: bool,
    ) -> Result<(), Error> {
        let Some(meta) = self.mf.chunk(ch) else {
            return Err(Error::Invalid("no such chunk"));
        };
        if meta.length as usize != len {
            return Err(Error::Invalid("chunk length differs from the manifest"));
        }
        if len > buf.len() * 8 {
            return Err(Error::Truncated);
        }
        // SAFETY: `len <= 8 * buf.len()`.
        let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
        if !verified && sha256_128(bytes) != meta.hash {
            return Err(Error::Invalid("chunk hash differs from the manifest"));
        }
        match meta.kind {
            Chunk::Geom(q) => {
                let q = q as usize;
                if self.geoms[q].is_some() {
                    return Ok(());
                }
                let mf = &self.mf;
                let g = Owned::new(buf, len, |b| Geom::from_bytes(b, q, mf))?;
                let bbox = g.bbox();
                let mask = (0..g.count() as u32).fold(0, |m, e| m | g.edge_mask(e));
                let b_est = len + g.heap_bytes();
                self.geoms[q] = Some(GeomPart {
                    g,
                    bbox,
                    mask,
                    tree: None,
                    bytes: b_est,
                });
                Ok(())
            }
            Chunk::PieceMetric(p, k) => {
                let p = p as usize;
                let k = k as usize;
                let pm = PieceMetric::from_bytes(bytes, p, k, &self.mf)?;
                self.reset();
                self.piece_metrics[p][self.slot[k]] = Some(pm);
                Ok(())
            }
            Chunk::Piece(p) => {
                let p = p as usize;
                let geoms: Vec<u32> = self.mf.pieces[p].geoms.clone();
                if geoms.iter().any(|&q| self.geoms[q as usize].is_none()) {
                    return Err(Error::Invalid("load the part's geometry first"));
                }
                let piece = Piece::from_bytes(bytes, p, &self.mf)?.into_owned();
                check_edge_arcs(&piece.edges, &piece.up_first_out, &piece.up_head)?;
                self.reset();
                let mut geom_first = vec![0u32];
                let (mut edge_id, mut edge_len) = (Vec::new(), Vec::new());
                for &q in &geoms {
                    let gp = &self.geoms[q as usize].as_ref().expect("geometry").g;
                    edge_id.extend_from_slice(&gp.edge_id);
                    edge_len.extend_from_slice(&gp.len);
                    geom_first.push(edge_id.len() as u32);
                }
                let n = piece.rank.len();
                let b_est = piece.heap_bytes() + 24 * n + 8 * edge_id.len();
                self.pieces[p] = Some(PiecePart {
                    p: piece,
                    geom: geoms,
                    geom_first,
                    edge_id,
                    edge_len,
                    fwd: vec![INF; n],
                    bwd: vec![INF; n],
                    fwd_pred: vec![NO_PRED; n],
                    bwd_pred: vec![NO_PRED; n],
                    bytes: b_est,
                });
                self.drop_endpoints(p as u32);
                Ok(())
            }
            Chunk::Cell(c) => {
                let c = c as usize;
                let ci = self.mf.cells[c]
                    .as_ref()
                    .ok_or(Error::Invalid("cell page not loaded"))?;
                let geoms: Vec<u32> = ci.geoms.clone();
                let parent_piece = ci.parent_piece;
                if geoms.iter().any(|&q| self.geoms[q as usize].is_none()) {
                    return Err(Error::Invalid("load the part's geometry first"));
                }
                let cell = Cell::from_bytes(bytes, c, &self.mf)?.into_owned();
                check_edge_arcs(&cell.edges, &cell.up_first_out, &cell.up_head)?;
                self.reset();
                let mut geom_first = vec![0u32];
                let (mut edge_id, mut edge_len) = (Vec::new(), Vec::new());
                for &q in &geoms {
                    let gp = &self.geoms[q as usize].as_ref().expect("geometry").g;
                    edge_id.extend_from_slice(&gp.edge_id);
                    edge_len.extend_from_slice(&gp.len);
                    geom_first.push(edge_id.len() as u32);
                }
                let g = cell.group as usize;
                let gm = self.mf.group_info(g, GROUP_METRICS) as usize;
                let b_est = cell.heap_bytes() + 8 * edge_id.len();
                self.cells[c] = Some(CellPart {
                    c: cell,
                    parent_piece,
                    geom: geoms,
                    geom_first,
                    edge_id,
                    edge_len,
                    w: vec![Vec::new(); gm],
                    how: vec![Vec::new(); gm],
                    has_w: vec![false; gm],
                    has_how: vec![false; gm],
                    fwd: Vec::new(),
                    bwd: Vec::new(),
                    fwd_pred: Vec::new(),
                    bwd_pred: Vec::new(),
                    bytes: b_est,
                });
                self.drop_endpoints((self.pieces.len() + c) as u32);
                Ok(())
            }
        }
    }

    /// Unloads chunk `ch`. Unloading a geometry chunk unloads any parts using it.
    pub fn unload(&mut self, ch: usize) -> Result<(), Error> {
        let Some(meta) = self.mf.chunk(ch) else {
            return Err(Error::Invalid("no such chunk"));
        };
        self.reset();
        self.search.clear();
        let ns = self.pieces.len();
        match meta.kind {
            Chunk::Piece(p) => {
                self.pieces[p as usize] = None;
                self.drop_endpoints(p);
            }
            Chunk::PieceMetric(p, k) => {
                self.piece_metrics[p as usize][self.slot[k as usize]] = None;
            }
            Chunk::Cell(c) => {
                self.cells[c as usize] = None;
                self.drop_endpoints((ns + c as usize) as u32);
            }
            Chunk::Geom(q) => {
                for g in 0..self.mf.groups() {
                    if let Some(part) = self.mf.geom_part_of(q as usize, g) {
                        if part < ns {
                            self.pieces[part] = None;
                        } else {
                            self.cells[part - ns] = None;
                        }
                        self.drop_endpoints(part as u32);
                    }
                }
                self.geoms[q as usize] = None;
            }
        }
        Ok(())
    }

    /// The polyline buffer (`x, y`; the last route's points first).
    pub fn polyline(&self) -> &[f32] {
        &self.polyline
    }

    /// Polyline capacity in points.
    pub fn polyline_capacity(&self) -> usize {
        self.polyline.len() / 2
    }

    // ---- Needed items ----

    fn clear_needed(&mut self) {
        self.needed_flat.clear();
    }

    fn push_need(&mut self, kind: u32, id: u32) {
        push_need_flat(&mut self.needed_flat, kind, id);
    }

    fn need_piece(&mut self, p: usize, metric: Option<usize>) {
        let pi = &self.mf.pieces[p];
        for (&q, &gc) in pi.geoms.iter().zip(&pi.geom_chunks) {
            if self.geoms[q as usize].is_none() {
                push_need_flat(&mut self.needed_flat, NEED_CHUNK, gc);
            }
        }
        if self.pieces[p].is_none() {
            push_need_flat(&mut self.needed_flat, NEED_CHUNK, pi.chunk);
        }
        if let Some(k) = metric {
            let sl = self.slot[k];
            if self.piece_metrics[p][sl].is_none() {
                push_need_flat(&mut self.needed_flat, NEED_CHUNK, pi.metric_chunks[sl]);
            }
        }
    }

    fn need_cell(&mut self, c: usize) {
        let Some(ci) = self.mf.cells[c].as_ref() else {
            return;
        };
        for (&q, &gc) in ci.geoms.iter().zip(&ci.geom_chunks) {
            if self.geoms[q as usize].is_none() {
                push_need_flat(&mut self.needed_flat, NEED_CHUNK, gc);
            }
        }
        if self.cells[c].is_none() {
            push_need_flat(&mut self.needed_flat, NEED_CHUNK, ci.chunk);
        }
    }

    fn need_ancestor_chain(&mut self, start_piece: u32, k: usize) {
        let a0 = self.mf.anc_first[start_piece as usize] as usize;
        let a1 = self.mf.anc_first[start_piece as usize + 1] as usize;
        // Root-first order matches .rchunks layout for range coalescing.
        for i in (a0..a1).rev() {
            let ap = self.mf.anc_pieces[i] as usize;
            self.need_piece(ap, Some(k));
        }
    }

    /// Interleaved `[kind, id, ...]` needed items (`NEED_PAGE` or `NEED_CHUNK`).
    pub fn needed_flat(&self) -> &[u32] {
        &self.needed_flat
    }

    /// Typed needed items from the last `SnapResult::Need` or `CellError::Need`.
    pub fn needed(&self) -> Vec<Need> {
        self.needed_flat
            .chunks_exact(2)
            .map(|p| {
                if p[0] == NEED_PAGE {
                    Need::Page(p[1])
                } else {
                    Need::Chunk(p[1])
                }
            })
            .collect()
    }

    /// Chunks (in load order) needed to load piece `p` (optionally with metric `k`).
    pub fn missing_piece(&self, p: usize, metric: Option<usize>) -> Vec<u32> {
        let mut out = Vec::new();
        let pi = &self.mf.pieces[p];
        for (&q, &gc) in pi.geoms.iter().zip(&pi.geom_chunks) {
            if self.geoms[q as usize].is_none() && !out.contains(&gc) {
                out.push(gc);
            }
        }
        if self.pieces[p].is_none() && !out.contains(&pi.chunk) {
            out.push(pi.chunk);
        }
        if let Some(k) = metric {
            let sl = self.slot[k];
            let mc = pi.metric_chunks[sl];
            if self.piece_metrics[p][sl].is_none() && !out.contains(&mc) {
                out.push(mc);
            }
        }
        out
    }

    /// Chunks (in load order) needed to load cell `c` (its page must be loaded).
    pub fn missing_cell(&self, c: usize) -> Vec<u32> {
        let mut out = Vec::new();
        let Some(ci) = self.mf.cells[c].as_ref() else {
            return out;
        };
        for (&q, &gc) in ci.geoms.iter().zip(&ci.geom_chunks) {
            if self.geoms[q as usize].is_none() && !out.contains(&gc) {
                out.push(gc);
            }
        }
        if self.cells[c].is_none() && !out.contains(&ci.chunk) {
            out.push(ci.chunk);
        }
        out
    }

    // ---- Customisation ----

    /// Customises metric `k` on all currently loaded cells of its group that
    /// have not been customised yet. Separator pieces are precomputed (`0` ms).
    pub fn customize(&mut self, k: usize) -> Result<(), CellError> {
        if k >= self.metrics {
            return Err(CellError::Route(RouteError::BadMetric));
        }
        let g = self.group[k];
        let sl = self.slot[k];
        let wsl = self.weight_slot[k];
        let c0 = self.mf.group_info(g, GROUP_FIRST_CELL) as usize;
        let nm = self.mf.group_info(g, GROUP_CELLS) as usize;
        let mut count = 0u32;
        for c in c0..c0 + nm {
            if let Some(cp) = &mut self.cells[c] {
                cp.ensure_query_scratch();
                if !cp.has_w[sl] {
                    customize_cell(cp, sl, wsl, &mut self.cust, true)
                        .map_err(|_| CellError::Route(RouteError::Inconsistent))?;
                    count += 1;
                }
            }
        }
        self.last_customized_cells = count;
        self.reset();
        Ok(())
    }

    /// Forgets the customisation of metric `k` on cell `c` (benchmarks).
    pub fn forget_cell(&mut self, c: usize, k: usize) {
        if let Some(Some(cp)) = self.cells.get_mut(c)
            && k < self.metrics
        {
            let sl = self.slot[k];
            if sl < cp.has_w.len() {
                cp.has_w[sl] = false;
                cp.has_how[sl] = false;
            }
        }
    }

    // ---- Queries ----

    #[inline]
    fn piece(&self, p: usize) -> &PiecePart {
        self.pieces[p].as_ref().expect("loaded piece")
    }

    #[inline]
    fn cell(&self, c: usize) -> &CellPart {
        self.cells[c].as_ref().expect("loaded cell")
    }

    #[inline]
    fn rank_of(&self, h: Handle) -> u32 {
        let ns = self.pieces.len() as u32;
        if h.0 < ns {
            self.piece(h.0 as usize).p.rank[h.1 as usize]
        } else {
            self.cell((h.0 - ns) as usize).c.rank_begin + h.1
        }
    }

    /// Resolves local handle `x` of part `part` to `(owner_part, own_local)`.
    #[inline]
    fn resolve(&self, part: u32, x: u32) -> Handle {
        let ns = self.pieces.len() as u32;
        if part < ns {
            self.mf.resolve_anc(part as usize, x)
        } else {
            let cp = self.cell((part - ns) as usize);
            if x < cp.c.k {
                (part, x)
            } else {
                let ah = cp.c.boundary[(x - cp.c.k) as usize];
                self.mf.resolve_anc(cp.parent_piece as usize, ah)
            }
        }
    }

    #[inline]
    fn parent(&self, h: Handle) -> Handle {
        let ns = self.pieces.len() as u32;
        let x = h.1 as usize;
        let par = if h.0 < ns {
            let p = &self.piece(h.0 as usize).p;
            if p.up_first_out[x] < p.up_first_out[x + 1] {
                p.up_head[p.up_first_out[x] as usize]
            } else {
                INVALID
            }
        } else {
            let c = &self.cell((h.0 - ns) as usize).c;
            if c.up_first_out[x] < c.up_first_out[x + 1] {
                c.up_head[c.up_first_out[x] as usize]
            } else {
                INVALID
            }
        };
        if par == INVALID {
            NO_HANDLE
        } else {
            self.resolve(h.0, par)
        }
    }

    #[inline]
    fn ensure_cell_query_scratch(&mut self, part: u32) {
        let ns = self.pieces.len() as u32;
        if part >= ns
            && let Some(cp) = &mut self.cells[(part - ns) as usize]
        {
            cp.ensure_query_scratch();
        }
    }

    #[inline]
    fn dist_of(&self, h: Handle, d: usize) -> u32 {
        let ns = self.pieces.len() as u32;
        if h.0 < ns {
            let pp = self.piece(h.0 as usize);
            if d == 0 {
                pp.fwd[h.1 as usize]
            } else {
                pp.bwd[h.1 as usize]
            }
        } else {
            let cp = self.cell((h.0 - ns) as usize);
            if d == 0 {
                cp.fwd[h.1 as usize]
            } else {
                cp.bwd[h.1 as usize]
            }
        }
    }

    #[inline]
    fn set_zero(&mut self, h: Handle, d: usize) {
        let ns = self.pieces.len() as u32;
        if h.0 < ns {
            let pp = self.pieces[h.0 as usize].as_mut().expect("loaded piece");
            if d == 0 {
                pp.fwd[h.1 as usize] = 0;
            } else {
                pp.bwd[h.1 as usize] = 0;
            }
        } else {
            let cp = self.cells[(h.0 - ns) as usize]
                .as_mut()
                .expect("loaded cell");
            if d == 0 {
                cp.fwd[h.1 as usize] = 0;
            } else {
                cp.bwd[h.1 as usize] = 0;
            }
        }
    }

    fn reset(&mut self) {
        let (a, b) = self.last;
        let ns = self.pieces.len() as u32;
        for start in [a, b] {
            let mut x = start;
            while x != NO_HANDLE {
                let next = self.parent(x);
                if x.0 < ns {
                    let pp = self.pieces[x.0 as usize].as_mut().expect("loaded piece");
                    let i = x.1 as usize;
                    pp.fwd[i] = INF;
                    pp.bwd[i] = INF;
                    pp.fwd_pred[i] = NO_PRED;
                    pp.bwd_pred[i] = NO_PRED;
                } else {
                    let cp = self.cells[(x.0 - ns) as usize]
                        .as_mut()
                        .expect("loaded cell");
                    let i = x.1 as usize;
                    cp.fwd[i] = INF;
                    cp.bwd[i] = INF;
                    cp.fwd_pred[i] = NO_PRED;
                    cp.bwd_pred[i] = NO_PRED;
                }
                x = next;
            }
        }
        self.last = (NO_HANDLE, NO_HANDLE);
        self.meet = NO_HANDLE;
        self.dist = INF;
    }

    /// Relaxes upward arcs of `x` for direction `d` (0 forward, 1 backward).
    fn relax(&mut self, k: usize, x: Handle, d: usize, best: u32) {
        let dx = self.dist_of(x, d);
        if dx >= best {
            return;
        }
        let ns = self.pieces.len() as u32;
        let sl = self.slot[k];
        if x.0 < ns {
            let p = x.0 as usize;
            let (a0, a1, k_p) = {
                let pp = self.piece(p);
                (
                    pp.p.up_first_out[x.1 as usize] as usize,
                    pp.p.up_first_out[x.1 as usize + 1] as usize,
                    pp.p.rank.len() as u32,
                )
            };
            let w: &[Pair] = &self.piece_metrics[p][sl].as_ref().expect("piece metric").w;
            for a in a0..a1 {
                let nd = dx.saturating_add(w[a][d]);
                if nd == INF {
                    continue;
                }
                let yh = self.piece(p).p.up_head[a];
                if yh < k_p {
                    let dst = self.pieces[p].as_mut().expect("loaded piece");
                    let (dist, pred) = if d == 0 {
                        (&mut dst.fwd, &mut dst.fwd_pred)
                    } else {
                        (&mut dst.bwd, &mut dst.bwd_pred)
                    };
                    if nd < dist[yh as usize] {
                        dist[yh as usize] = nd;
                        pred[yh as usize] = (x.0, a as u32);
                    }
                } else {
                    let (yp, yl) = self.mf.resolve_anc(p, yh);
                    let dst = self.pieces[yp as usize].as_mut().expect("ancestor piece");
                    let (dist, pred) = if d == 0 {
                        (&mut dst.fwd, &mut dst.fwd_pred)
                    } else {
                        (&mut dst.bwd, &mut dst.bwd_pred)
                    };
                    if nd < dist[yl as usize] {
                        dist[yl as usize] = nd;
                        pred[yl as usize] = (x.0, a as u32);
                    }
                }
            }
        } else {
            let c = (x.0 - ns) as usize;
            let (a0, a1, k_c, pp_id) = {
                let cp = self.cell(c);
                (
                    cp.c.up_first_out[x.1 as usize] as usize,
                    cp.c.up_first_out[x.1 as usize + 1] as usize,
                    cp.c.k,
                    cp.parent_piece as usize,
                )
            };
            for a in a0..a1 {
                let (wt, yh) = {
                    let cp = self.cell(c);
                    (cp.w[sl][a][d], cp.c.up_head[a])
                };
                let nd = dx.saturating_add(wt);
                if nd == INF {
                    continue;
                }
                if yh < k_c {
                    let dst = self.cells[c].as_mut().expect("loaded cell");
                    let (dist, pred) = if d == 0 {
                        (&mut dst.fwd, &mut dst.fwd_pred)
                    } else {
                        (&mut dst.bwd, &mut dst.bwd_pred)
                    };
                    if nd < dist[yh as usize] {
                        dist[yh as usize] = nd;
                        pred[yh as usize] = (x.0, a as u32);
                    }
                } else {
                    let ah = self.cell(c).c.boundary[(yh - k_c) as usize];
                    let (yp, yl) = self.mf.resolve_anc(pp_id, ah);
                    let dst = self.pieces[yp as usize].as_mut().expect("ancestor piece");
                    let (dist, pred) = if d == 0 {
                        (&mut dst.fwd, &mut dst.fwd_pred)
                    } else {
                        (&mut dst.bwd, &mut dst.bwd_pred)
                    };
                    if nd < dist[yl as usize] {
                        dist[yl as usize] = nd;
                        pred[yl as usize] = (x.0, a as u32);
                    }
                }
            }
        }
    }

    /// Customises loaded cell `c` for metric `k` if it was not, keeping its weights.
    fn customize_for_queries(&mut self, c: usize, k: usize) -> Result<(), CellError> {
        let (sl, wsl) = (self.slot[k], self.weight_slot[k]);
        let cp = self.cells[c].as_mut().expect("loaded cell");
        cp.ensure_query_scratch();
        if !cp.has_w[sl] {
            customize_cell(cp, sl, wsl, &mut self.cust, true)
                .map_err(|_| CellError::Route(RouteError::Inconsistent))?;
            self.last_customized_cells += 1;
        }
        Ok(())
    }

    /// The scratch of a vertex in direction `d`: its distance and the arc it comes by.
    fn scratch(&mut self, h: Handle, d: usize) -> (&mut u32, &mut (u32, u32)) {
        let (i, ns) = (h.1 as usize, self.pieces.len() as u32);
        let (fwd, bwd, fwd_pred, bwd_pred) = if h.0 < ns {
            let p = self.pieces[h.0 as usize].as_mut().expect("loaded piece");
            (&mut p.fwd, &mut p.bwd, &mut p.fwd_pred, &mut p.bwd_pred)
        } else {
            let c = &mut self.cells[(h.0 - ns) as usize];
            let c = c.as_mut().expect("loaded cell");
            (&mut c.fwd, &mut c.bwd, &mut c.fwd_pred, &mut c.bwd_pred)
        };
        if d == 0 {
            (&mut fwd[i], &mut fwd_pred[i])
        } else {
            (&mut bwd[i], &mut bwd_pred[i])
        }
    }

    /// The arcs that go up from a vertex, and the weights of those of its part.
    fn up_arcs(&self, k: usize, x: Handle) -> (core::ops::Range<usize>, &[u32], &[Pair]) {
        let (i, ns, sl) = (x.1 as usize, self.pieces.len() as u32, self.slot[k]);
        let (first, head, w): (&[u32], &[u32], &[Pair]) = if x.0 < ns {
            let p = &self.piece(x.0 as usize).p;
            let w = &self.piece_metrics[x.0 as usize][sl];
            (
                &p.up_first_out,
                &p.up_head,
                &w.as_ref().expect("piece metric").w,
            )
        } else {
            let cp = self.cell((x.0 - ns) as usize);
            (&cp.c.up_first_out, &cp.c.up_head, &cp.w[sl])
        };
        (first[i] as usize..first[i + 1] as usize, head, w)
    }

    /// As `Query::labels`; the parts of the search space are loaded and customised.
    fn labels(
        &mut self,
        k: usize,
        sources: &[Source<Handle>],
        d: usize,
        limit: u32,
        out: &mut Vec<Label<Handle>>,
    ) {
        self.reset();
        for s in sources {
            self.ensure_cell_query_scratch(s.v.0);
            let known = out.len();
            let mut v = s.v;
            while v != NO_HANDLE {
                let rank = self.rank_of(v);
                let same = |l: &Label<Handle>| l.rank;
                if out[..known].binary_search_by_key(&rank, same).is_ok() {
                    break;
                }
                out.push(Label {
                    rank,
                    v,
                    dist: INF,
                    next: INVALID,
                    arc: Arc::default(),
                });
                v = self.parent(v);
            }
            alt::merge(out, known);
        }
        for s in sources {
            let i = alt::at_rank(out, self.rank_of(s.v));
            let dist = self.scratch(s.v, d).0;
            if s.cost < *dist {
                *dist = s.cost;
                out[i].arc.arc = s.way;
            }
        }
        for l in out.iter() {
            self.relax(k, l.v, d, limit.saturating_add(1));
        }
        for l in out.iter().rev() {
            let (arcs, head, w) = self.up_arcs(k, l.v);
            let old = self.dist_of(l.v, d);
            let (mut best, mut by) = (old, INVALID);
            for a in arcs {
                let y = self.resolve(l.v.0, head[a]);
                let c = self.dist_of(y, d).saturating_add(w[a][1 - d]);
                if c < best && c <= limit {
                    (best, by) = (c, a as u32);
                }
            }
            if by != INVALID {
                let (dist, pred) = self.scratch(l.v, d);
                (*dist, *pred) = (best, (l.v.0, by));
            }
        }
        for i in 0..out.len() {
            let v = out[i].v;
            let (dist, pred) = self.scratch(v, d);
            let (dist, (part, arc)) = (*dist, *pred);
            if dist > limit {
                continue;
            }
            out[i].dist = dist;
            if arc != INVALID {
                // Up to `v`, or down to it.
                let (lo, hi) = self.arc_ends(part, arc);
                let (lo, hi) = ((part, lo), self.resolve(part, hi));
                let next = if v == hi { lo } else { hi };
                out[i].next = alt::at_rank(out, self.rank_of(next)) as u32;
                let up = (v == hi) == (d == 0);
                out[i].arc = Arc { part, arc, up };
            }
        }
        for l in out.iter() {
            let (dist, pred) = self.scratch(l.v, d);
            (*dist, *pred) = (INF, NO_PRED);
        }
    }

    /// Shortest-path distance between two vertices of loaded parts (with
    /// ancestor piece chains & metrics loaded and endpoint cells customised).
    pub fn distance(&mut self, k: usize, s: Handle, t: Handle) -> u32 {
        self.reset();
        self.ensure_cell_query_scratch(s.0);
        self.ensure_cell_query_scratch(t.0);
        self.visited = 0;
        self.last = (s, t);
        self.set_zero(s, 0);
        self.set_zero(t, 1);
        let (mut x, mut y) = (s, t);
        let mut best = INF;
        let mut meet = NO_HANDLE;
        while x != NO_HANDLE || y != NO_HANDLE {
            self.visited += 1;
            let rx = if x == NO_HANDLE {
                u32::MAX
            } else {
                self.rank_of(x)
            };
            let ry = if y == NO_HANDLE {
                u32::MAX
            } else {
                self.rank_of(y)
            };
            if x == y {
                let d = self.dist_of(x, 0).saturating_add(self.dist_of(x, 1));
                if d < best {
                    best = d;
                    meet = x;
                }
                self.relax(k, x, 0, best);
                self.relax(k, x, 1, best);
                x = self.parent(x);
                y = x;
            } else if rx < ry {
                self.relax(k, x, 0, best);
                x = self.parent(x);
            } else {
                self.relax(k, y, 1, best);
                y = self.parent(y);
            }
        }
        self.meet = meet;
        self.dist = best;
        best
    }

    /// Unpacks the last query's path into `self.path`; returns its length, or
    /// `CellError::Need` with all needed pages/chunks in [`CellRouter::needed`].
    fn unpack(&mut self, k: usize) -> Result<usize, CellError> {
        if self.meet == NO_HANDLE || self.dist == INF {
            return Err(CellError::Route(RouteError::Inconsistent));
        }
        let inconsistent = CellError::Route(RouteError::Inconsistent);
        let ns = self.pieces.len() as u32;

        let mut top = core::mem::take(&mut self.top);
        top.clear();
        for d in 0..2 {
            let start = if d == 0 { self.last.0 } else { self.last.1 };
            let first = top.len();
            let mut v = self.meet;
            while v != start {
                let (part, arc) = if v.0 < ns {
                    let pp = self.piece(v.0 as usize);
                    if d == 0 {
                        pp.fwd_pred[v.1 as usize]
                    } else {
                        pp.bwd_pred[v.1 as usize]
                    }
                } else {
                    let cp = self.cell((v.0 - ns) as usize);
                    if d == 0 {
                        cp.fwd_pred[v.1 as usize]
                    } else {
                        cp.bwd_pred[v.1 as usize]
                    }
                };
                if part == INVALID || arc == INVALID {
                    self.top = top;
                    return Err(inconsistent);
                }
                let (lo, hi) = self.arc_ends(part, arc);
                top.push(Step {
                    part,
                    arc,
                    lo,
                    hi,
                    up: d == 0,
                });
                v = (part, lo);
            }
            if d == 0 {
                top[first..].reverse();
            }
        }
        self.top = top;
        self.expand_top(k, 0)?;
        Ok(self.path.len())
    }

    /// The ends of arc `arc` of a loaded part, local to it: the lower, the higher.
    fn arc_ends(&self, part: u32, arc: u32) -> (u32, u32) {
        let ns = self.pieces.len() as u32;
        if part < ns {
            let pp = self.piece(part as usize);
            (pp.arc_tail(arc), pp.p.up_head[arc as usize])
        } else {
            let cp = self.cell((part - ns) as usize);
            (cp.arc_tail(arc), cp.c.up_head[arc as usize])
        }
    }

    /// Unpacks the arcs of `self.top`, which follow one another, into `self.path`;
    /// returns how many edges come before arc `middle`, or `CellError::Need` as
    /// [`CellRouter::unpack`].
    #[inline(never)]
    fn expand_top(&mut self, k: usize, middle: usize) -> Result<usize, CellError> {
        let inconsistent = CellError::Route(RouteError::Inconsistent);
        let g = self.group[k];
        let sl = self.slot[k];
        let wsl = self.weight_slot[k];
        let ns = self.pieces.len() as u32;
        let top = core::mem::take(&mut self.top);
        let mut stack = core::mem::take(&mut self.stack);
        let mut result = Ok(());
        self.clear_needed();
        self.path.clear();

        let mut before = 0;
        'top: for (i, &step0) in top.iter().enumerate() {
            if i == middle {
                before = self.path.len();
            }
            stack.clear();
            stack.push(step0);
            while let Some(st) = stack.pop() {
                if st.part >= ns {
                    // Cell step: always unpacks strictly within this cell.
                    let c = (st.part - ns) as usize;
                    if !self.cell(c).has_how[sl] {
                        let cp = self.cells[c].as_mut().expect("loaded cell");
                        if customize_cell(cp, sl, wsl, &mut self.cust, false).is_err() {
                            result = Err(inconsistent);
                            break 'top;
                        }
                        self.last_customized_cells += 1;
                    }
                    let cp = self.cell(c);
                    let h = cp.how[sl][st.arc as usize][if st.up { 0 } else { 1 }];
                    if h == NO_HOW {
                        result = Err(inconsistent);
                        break 'top;
                    }
                    if !is_mid(h) {
                        let e = h & !EDGE;
                        let along = cp.c.edges.goes_along(
                            e,
                            [st.lo, st.hi],
                            st.up,
                            wsl,
                            cp.edge_len[e as usize],
                        );
                        self.path.push(PathEdge {
                            part: st.part,
                            edge: e,
                            along,
                            to: if st.up { st.hi } else { st.lo },
                        });
                        continue;
                    }
                    let z = h;
                    let (Some(z_lo), Some(z_hi)) = (cp.find_arc(z, st.lo), cp.find_arc(z, st.hi))
                    else {
                        result = Err(inconsistent);
                        break 'top;
                    };
                    push_triangle(&mut stack, st.part, z, st.lo, st.hi, z_lo, z_hi, st.up);
                    continue;
                }

                // Separator piece step.
                let p = st.part as usize;
                let (h, along) = {
                    let pp = self.piece(p);
                    let pm = self.piece_metrics[p][sl].as_ref().expect("piece metric");
                    let tail_rank = pp.p.rank[st.lo as usize];
                    let Ok(h) =
                        pm.how(st.arc as usize, st.up, tail_rank, pp.p.edges.count() as u32)
                    else {
                        result = Err(inconsistent);
                        break 'top;
                    };
                    let along = h != NO_HOW && !is_mid(h) && {
                        let e = h & !EDGE;
                        let len = pp.edge_len[e as usize];
                        pp.p.edges.goes_along(e, [st.lo, st.hi], st.up, wsl, len)
                    };
                    (h, along)
                };
                if h == NO_HOW {
                    result = Err(inconsistent);
                    break 'top;
                }
                if !is_mid(h) {
                    let e = h & !EDGE;
                    self.path.push(PathEdge {
                        part: st.part,
                        edge: e,
                        along,
                        to: if st.up { st.hi } else { st.lo },
                    });
                    continue;
                }

                // `h` is a global middle-vertex rank strictly below `tail_rank`.
                let mid_rank = h;
                if let Some(z) = self.piece(p).p.local_of_rank(mid_rank) {
                    let pp = self.piece(p);
                    let (Some(z_lo), Some(z_hi)) = (pp.find_arc(z, st.lo), pp.find_arc(z, st.hi))
                    else {
                        result = Err(inconsistent);
                        break 'top;
                    };
                    push_triangle(&mut stack, st.part, z, st.lo, st.hi, z_lo, z_hi, st.up);
                    continue;
                }

                let owner = match self.mf.owner_of_rank(g, mid_rank) {
                    Ok(o) => o,
                    Err(_) => {
                        result = Err(inconsistent);
                        break 'top;
                    }
                };
                match owner {
                    RankOwner::NeedPage(pg) => {
                        self.push_need(NEED_PAGE, pg as u32);
                        continue;
                    }
                    RankOwner::Piece(zp) => {
                        if self.pieces[zp].is_none() || self.piece_metrics[zp][sl].is_none() {
                            self.need_piece(zp, Some(k));
                            continue;
                        }
                        let (hi_p, hi_l) = self.mf.resolve_anc(p, st.hi);
                        let (Some(z_lo_h), Some(z_hi_h)) = (
                            self.mf.to_anc_id(zp, p as u32, st.lo),
                            self.mf.to_anc_id(zp, hi_p, hi_l),
                        ) else {
                            result = Err(inconsistent);
                            break 'top;
                        };
                        let zpp = self.piece(zp);
                        let Some(z) = zpp.p.local_of_rank(mid_rank) else {
                            result = Err(inconsistent);
                            break 'top;
                        };
                        let (Some(z_lo), Some(z_hi)) =
                            (zpp.find_arc(z, z_lo_h), zpp.find_arc(z, z_hi_h))
                        else {
                            result = Err(inconsistent);
                            break 'top;
                        };
                        push_triangle(&mut stack, zp as u32, z, z_lo_h, z_hi_h, z_lo, z_hi, st.up);
                    }
                    RankOwner::Cell(zc) => {
                        if self.cells[zc].is_none() {
                            self.need_cell(zc);
                            continue;
                        }
                        if !self.cell(zc).has_how[sl] {
                            let cp = self.cells[zc].as_mut().expect("loaded cell");
                            if customize_cell(cp, sl, wsl, &mut self.cust, false).is_err() {
                                result = Err(inconsistent);
                                break 'top;
                            }
                            self.last_customized_cells += 1;
                        }
                        let cp = self.cell(zc);
                        let pp_id = cp.parent_piece as usize;
                        let (hi_p, hi_l) = self.mf.resolve_anc(p, st.hi);
                        let (Some(lo_anc), Some(hi_anc)) = (
                            self.mf.to_anc_id(pp_id, p as u32, st.lo),
                            self.mf.to_anc_id(pp_id, hi_p, hi_l),
                        ) else {
                            result = Err(inconsistent);
                            break 'top;
                        };
                        let (Ok(bl), Ok(bh)) = (
                            cp.c.boundary.binary_search(&lo_anc),
                            cp.c.boundary.binary_search(&hi_anc),
                        ) else {
                            result = Err(inconsistent);
                            break 'top;
                        };
                        let z = mid_rank - cp.c.rank_begin;
                        let (z_lo_h, z_hi_h) = (cp.c.k + bl as u32, cp.c.k + bh as u32);
                        let (Some(z_lo), Some(z_hi)) =
                            (cp.find_arc(z, z_lo_h), cp.find_arc(z, z_hi_h))
                        else {
                            result = Err(inconsistent);
                            break 'top;
                        };
                        push_triangle(
                            &mut stack,
                            ns + zc as u32,
                            z,
                            z_lo_h,
                            z_hi_h,
                            z_lo,
                            z_hi,
                            st.up,
                        );
                    }
                }
            }
        }

        self.stack = stack;
        let top_len = top.len();
        self.top = top;
        if result.is_ok() && !self.needed_flat.is_empty() {
            return Err(CellError::Need);
        }
        if top_len <= middle {
            before = self.path.len();
        }
        result.map(|_| before)
    }

    // ---- Snapping and routing ----

    fn geom(&self, q: u32) -> &Geom<'static> {
        &self.geoms[q as usize].as_ref().expect("loaded geometry").g
    }

    fn edge_geom(&self, part: u32, e: u32) -> (&Geom<'static>, u32) {
        let ns = self.pieces.len() as u32;
        if part < ns {
            let pp = self.piece(part as usize);
            let (i, local) = pp.geom_of(e);
            (self.geom(pp.geom[i]), local)
        } else {
            let cp = self.cell((part - ns) as usize);
            let (i, local) = cp.geom_of(e);
            (self.geom(cp.geom[i]), local)
        }
    }

    fn fraction(ps: &[[f32; 2]], seg: u32, t: f64) -> f64 {
        let (mut before, mut at, mut total) = (0.0, 0.0, 0.0);
        for k in 0..ps.len() as u32 - 1 {
            let (ax, ay) = (ps[k as usize][0] as f64, ps[k as usize][1] as f64);
            let (bx, by) = (ps[k as usize + 1][0] as f64, ps[k as usize + 1][1] as f64);
            let l = ((bx - ax) * (bx - ax) + (by - ay) * (by - ay)).sqrt();
            if k < seg {
                before += l;
            } else if k == seg {
                at = before + t * l;
            }
            total += l;
        }
        if total > 0.0 {
            (at / total).clamp(0.0, 1.0)
        } else {
            0.0
        }
    }

    /// Snaps `(x, y)` for metric `k` into `slot`. When an unloaded page, cell,
    /// or piece may hold a nearer road, populates [`CellRouter::needed`] and
    /// returns [`SnapResult::Need`]: everything whose boxes contain the point (no
    /// road can rule those out, so asking for them together costs no extra byte), or
    /// else the nearest one.
    pub fn snap(
        &mut self,
        slot: usize,
        k: usize,
        x: f64,
        y: f64,
        max_dist: f64,
    ) -> Result<SnapResult, CellError> {
        if slot > 1 {
            return Err(CellError::Route(RouteError::NoSnap));
        }
        if k >= self.metrics {
            return Err(CellError::Route(RouteError::BadMetric));
        }
        self.clear_needed();
        self.endpoints[slot] = None;
        self.search.clear();
        if !(x.is_finite() && y.is_finite()) {
            return Ok(SnapResult::None);
        }
        let g = self.group[k];
        let max_d2 = if max_dist.is_finite() {
            max_dist * max_dist
        } else {
            f64::INFINITY
        };
        let mut best: Option<Snap> = None;
        let mut best_geom = INVALID;
        let mut cand = core::mem::take(&mut self.snap_cand);
        cand.clear();
        for q in 0..self.geoms.len() {
            let Some(part) = self.mf.geom_part_of(q, g) else {
                continue;
            };
            if !self.part_loaded(part) {
                continue;
            }
            if let Some(gp) = &self.geoms[q]
                && gp.mask & (1 << k) != 0
            {
                cand.push((box_d2(&gp.bbox, x, y), q as u32));
            }
        }
        cand.sort_unstable_by(|a, b| a.0.total_cmp(&b.0).then(a.1.cmp(&b.1)));
        for &(bd2, q) in &cand {
            if !may_hold(bd2, best.map_or(max_d2, |b| b.d2.min(max_d2))) {
                break;
            }
            let gp = self.geoms[q as usize].as_mut().expect("loaded geometry");
            let pts = &mut self.pts;
            let inconsistent = |_| CellError::Route(RouteError::Inconsistent);
            if gp.tree.is_none() {
                let tree = build_tree(&gp.g, &gp.bbox, pts).map_err(inconsistent)?;
                gp.bytes += tree.bytes();
                gp.tree = Some(tree);
                self.trees_built += 1;
            }
            let tree = gp.tree.as_mut().expect("built");
            let geom: &Geom = &gp.g;
            let before = best.map(|s| (s.d2.to_bits(), s.tie));
            best = tree
                .search(k, x, y, max_d2, best, |leaf, best| {
                    snap_leaf(geom, leaf, 1 << k, x, y, max_d2, pts, best)
                })
                .map_err(inconsistent)?;
            if best.map(|s| (s.d2.to_bits(), s.tie)) != before {
                best_geom = q;
            }
        }
        self.snap_cand = cand;

        // Check unloaded pages, cells, and separator pieces that could hold a nearer road.
        // Break equal-distance ties Page (0) < Cell (1) < Piece (2) so local cells
        // tighten `bound` before wide separator piece bboxes are fetched.
        let bound = best.map_or(max_d2, |b| b.d2.min(max_d2));
        let near = |d2: f64| d2 <= bound * (1.0 + 1e-9) + 1e-12;
        let bit = 1u32 << k;
        let mut need: Option<(f64, u8, u32)> = None;
        let mut around = core::mem::take(&mut self.snap_around);
        around.clear();
        let mut consider = |d2: f64, prio: u8, id: u32| {
            if d2 == 0.0 {
                around.push((prio, id));
            } else if near(d2)
                && need.is_none_or(|(nd, np, nid)| {
                    d2 < nd || (d2 == nd && (prio < np || (prio == np && id < nid)))
                })
            {
                need = Some((d2, prio, id));
            }
        };

        // 1. Unloaded manifest pages of group `g`.
        let pg0 = self.mf.group_info(g, GROUP_FIRST_PAGE) as usize;
        let npg = self.mf.group_info(g, GROUP_PAGES) as usize;
        for pg in pg0..pg0 + npg {
            if self.mf.page_loaded[pg] {
                continue;
            }
            let pd = &self.mf.pages[pg];
            if pd.mask & bit == 0 || pd.bbox[0] > pd.bbox[2] {
                continue;
            }
            if !near(box_d2(&pd.bbox, x, y)) {
                continue;
            }
            let d2 = self
                .mf
                .page_boxes(pg)
                .iter()
                .map(|b| box_d2(b, x, y))
                .fold(f64::INFINITY, f64::min);
            consider(d2, 0, pg as u32);
        }

        // 2. Unloaded cells whose metadata is loaded (loaded pages or inline).
        let c0 = self.mf.group_info(g, GROUP_FIRST_CELL) as usize;
        let nm = self.mf.group_info(g, GROUP_CELLS) as usize;
        for c in c0..c0 + nm {
            if self.cells[c].is_some() {
                continue;
            }
            let Some(ci) = self.mf.cells[c].as_ref() else {
                continue;
            };
            if ci.mask & bit == 0 || ci.bbox[0] > ci.bbox[2] {
                continue;
            }
            if !near(box_d2(&ci.bbox, x, y)) {
                continue;
            }
            let d2 = ci
                .boxes
                .iter()
                .map(|b| box_d2(b, x, y))
                .fold(f64::INFINITY, f64::min);
            consider(d2, 1, c as u32);
        }

        // 3. Unloaded separator pieces of group `g` with snappable edges.
        let p0 = self.mf.group_info(g, GROUP_FIRST_PIECE) as usize;
        let np = self.mf.group_info(g, GROUP_PIECES) as usize;
        for p in p0..p0 + np {
            if self.pieces[p].is_some() {
                continue;
            }
            let pi = &self.mf.pieces[p];
            if pi.mask & bit == 0 || pi.bbox[0] > pi.bbox[2] {
                continue;
            }
            consider(box_d2(&pi.bbox, x, y), 2, p as u32);
        }

        if around.is_empty() {
            around.extend(need.map(|(_, prio, id)| (prio, id)));
        }
        let missing = !around.is_empty();
        for &(prio, id) in &around {
            match prio {
                0 => self.push_need(NEED_PAGE, id),
                1 => self.need_cell(id as usize),
                _ => self.need_piece(id as usize, None),
            }
        }
        self.snap_around = around;
        if missing {
            return Ok(SnapResult::Need);
        }

        let Some(snap) = best else {
            return Ok(SnapResult::None);
        };
        let part = self
            .mf
            .geom_part_of(best_geom as usize, g)
            .expect("geometry of the group");
        let ns = self.pieces.len();
        let edge = if part < ns {
            let pp = self.piece(part);
            let i = pp.geom.binary_search(&best_geom).expect("geom of piece");
            pp.geom_first[i] + snap.edge
        } else {
            let cp = self.cell(part - ns);
            let i = cp.geom.binary_search(&best_geom).expect("geom of cell");
            cp.geom_first[i] + snap.edge
        };
        let mut pts = core::mem::take(&mut self.pts);
        pts.clear();
        let r = self
            .geom(best_geom)
            .edges_xy(snap.edge, snap.edge + 1, &mut pts);
        let frac = Self::fraction(&pts, snap.seg, snap.t);
        self.pts = pts;
        r.map_err(|_| CellError::Route(RouteError::Inconsistent))?;
        self.endpoints[slot] = Some(CEndpoint {
            qx: x,
            qy: y,
            metric: k as u32,
            part: part as u32,
            edge,
            geom: best_geom,
            snap,
            frac,
        });
        Ok(SnapResult::Found)
    }

    #[inline]
    fn rank_of_opt(&self, h: Handle) -> Option<u32> {
        let ns = self.pieces.len() as u32;
        if h.0 < ns {
            self.pieces
                .get(h.0 as usize)
                .and_then(Option::as_ref)
                .and_then(|pp| pp.p.rank.get(h.1 as usize).copied())
        } else {
            self.cells
                .get((h.0 - ns) as usize)
                .and_then(Option::as_ref)
                .map(|cp| cp.c.rank_begin + h.1)
        }
    }

    /// The global edge id, segment index in its edge, and end ranks of a snapped endpoint
    /// (`INVALID` for a boundary endpoint whose ancestor piece is not yet loaded).
    pub fn endpoint_ids(&self, e: &CEndpoint) -> (u32, u32, u32, u32) {
        let ns = self.pieces.len() as u32;
        let i = e.edge as usize;
        let (edge_id, u_local, v_local) = if e.part < ns {
            let pp = self.piece(e.part as usize);
            (
                pp.edge_id[i],
                pp.p.edges.end[2 * i],
                pp.p.edges.end[2 * i + 1],
            )
        } else {
            let cp = self.cell((e.part - ns) as usize);
            (
                cp.edge_id[i],
                cp.c.edges.end[2 * i],
                cp.c.edges.end[2 * i + 1],
            )
        };
        let (s, t) = (self.resolve(e.part, u_local), self.resolve(e.part, v_local));
        (
            edge_id,
            e.snap.seg,
            self.rank_of_opt(s).unwrap_or(INVALID),
            self.rank_of_opt(t).unwrap_or(INVALID),
        )
    }

    /// Routes from slot 0 to slot 1 with metric `k`. Automatically requests
    /// missing root-path pieces/metrics and corridor pages/pieces/cells via
    /// [`CellError::Need`] + [`CellRouter::needed`], and lazily customises
    /// touched cells.
    pub fn route(&mut self, k: usize, with_path: bool) -> Result<Route, CellError> {
        let (mut route, ways) = self.find(k, with_path)?;
        if with_path && route.kind != Kind::None {
            self.trace(k, ways, &mut route)?;
        }
        Ok(route)
    }

    /// The route, unpacked into `self.path` if `with_path`, and by which ends of the
    /// edges of its ends it goes (or, if direct, in which direction).
    #[inline(never)] // Once in the module: called from two places, as those below.
    fn find(&mut self, k: usize, with_path: bool) -> Result<(Route, [usize; 2]), CellError> {
        if k >= self.metrics {
            return Err(CellError::Route(RouteError::BadMetric));
        }
        let (Some(s), Some(t)) = (self.endpoints[0], self.endpoints[1]) else {
            return Err(CellError::Route(RouteError::NoSnap));
        };
        let g = self.group[k];
        for e in [&s, &t] {
            if !self.part_loaded(e.part as usize) || self.mf.part_group(e.part as usize) != g {
                return Err(CellError::Route(RouteError::NoSnap));
            }
        }
        let ns = self.pieces.len() as u32;
        let wsl = self.weight_slot[k];
        self.last_customized_cells = 0;

        // 1. Ensure both endpoints' root-path separator pieces + metrics are loaded.
        self.clear_needed();
        for e in [&s, &t] {
            let start_piece = if e.part < ns {
                Some(e.part)
            } else {
                let pp = self.cell((e.part - ns) as usize).parent_piece;
                (pp != INVALID).then_some(pp)
            };
            if let Some(rp) = start_piece {
                self.need_ancestor_chain(rp, k);
            }
        }
        if !self.needed_flat.is_empty() {
            return Err(CellError::Need);
        }

        // 2. Lazily customise endpoint cells if needed (keeping `w` for queries).
        for e in [&s, &t] {
            if e.part >= ns {
                self.customize_for_queries((e.part - ns) as usize, k)?;
            }
        }

        // 3. The weights of the endpoints' edges.
        let weights = |e: &CEndpoint| {
            let weight = |along| self.edge_weight(wsl, e.part, e.edge, along);
            (weight(true), weight(false))
        };
        let (sf, sb) = weights(&s);
        let (tf, tb) = weights(&t);

        let same = s.part == t.part && s.edge == t.edge;
        let mut best = (u64::from(INF), 0usize, 0usize);
        let mut route = Route::default();
        if same {
            let c = if t.frac >= s.frac {
                part(sf, t.frac - s.frac)
            } else {
                INF
            };
            let c2 = if t.frac <= s.frac {
                part(sb, s.frac - t.frac)
            } else {
                INF
            };
            if c != INF && u64::from(c) < best.0 {
                best = (u64::from(c), 0, 0);
            }
            if c2 != INF && u64::from(c2) < best.0 {
                best = (u64::from(c2), 1, 0);
            }
            if best.0 < u64::from(INF) {
                route.kind = Kind::Direct;
            }
        }
        // The vertices or copies where the arcs of the origin's edge end, along
        // its shape or not, and those where the arcs of the target's begin.
        let exits = [(true, part(sf, 1.0 - s.frac)), (false, part(sb, s.frac))];
        let entries = [(true, part(tf, t.frac)), (false, part(tb, 1.0 - t.frac))];
        let mut ends = std::mem::take(&mut self.ends);
        let sides = [(&s, 1, exits), (&t, 0, entries)];
        for (all, (e, side, ways)) in ends.iter_mut().zip(sides) {
            for (all, (along, c)) in all.iter_mut().zip(ways) {
                all.clear();
                if c == INF {
                    continue;
                }
                for x in self.edges(e.part).0.arc_ends(e.edge, along) {
                    let h = self.resolve(e.part, x[side]);
                    if !all.contains(&h) {
                        all.push(h);
                    }
                }
            }
        }
        let mut last = (NO_HANDLE, NO_HANDLE);
        let mut chosen = last;
        for (i, ((_, cx), xs)) in exits.iter().zip(&ends[0]).enumerate() {
            for (j, ((_, cy), ys)) in entries.iter().zip(&ends[1]).enumerate() {
                for &x in xs {
                    for &y in ys {
                        let d = self.distance(k, x, y);
                        route.queries += 1;
                        route.visited += self.visited;
                        last = (x, y);
                        if d == INF {
                            continue;
                        }
                        let c = u64::from(*cx) + u64::from(d) + u64::from(*cy);
                        if c < best.0 {
                            best = (c, i, j);
                            chosen = last;
                            route.kind = Kind::Graph;
                        }
                    }
                }
            }
        }
        self.ends = ends;
        if best.0 >= u64::from(INF) {
            let kind = Kind::None;
            return Ok((Route { kind, ..route }, [0; 2]));
        }
        route.cost = best.0 as u32;
        if with_path && route.kind == Kind::Graph {
            let (x, y) = chosen;
            if last != chosen {
                self.distance(k, x, y);
                route.queries += 1;
                route.visited += self.visited;
            }
            route.arcs = self.unpack(k)? as u32;
        }
        Ok((route, [best.1, best.2]))
    }

    /// Measures the route of `self.path`, found between the two ends by `ways` (see
    /// [`CellRouter::find`]): writes its polyline, and into `route` its length, its time and
    /// the number of points.
    #[inline(never)]
    fn trace(&mut self, k: usize, ways: [usize; 2], route: &mut Route) -> Result<(), CellError> {
        let (Some(s), Some(t)) = (self.endpoints[0], self.endpoints[1]) else {
            return Err(CellError::Route(RouteError::NoSnap));
        };
        let mut buf = core::mem::take(&mut self.polyline);
        let mut pts = core::mem::take(&mut self.pts);
        let mut out = Poly {
            buf: &mut buf,
            n: 0,
        };
        let r = self.write_polyline(
            &mut out,
            &mut pts,
            &s,
            &t,
            route.kind,
            ways[0],
            ways[1],
            route.arcs as usize,
        );
        route.points = out.n as u32;
        self.polyline = buf;
        self.pts = pts;
        route.length_dm = r?.min(u64::from(INF - 1)) as u32;
        let time_metric = self.mf.time_metric[k];
        route.time = if time_metric == k {
            route.cost
        } else {
            let time = self.time(
                self.weight_slot[time_metric],
                &s,
                &t,
                route.kind,
                ways[0],
                ways[1],
                route.arcs as usize,
            );
            time.min(u64::from(INF - 1)) as u32
        };
        Ok(())
    }

    /// Looks for at most `max` alternatives ([`crate::alt`]) to the route from slot 0 to slot 1
    /// with metric `k`; returns how many were found. [`CellRouter::alternative`]
    /// gives them, until the next snap or [`CellRouter::unload`]. May ask for data, as
    /// [`CellRouter::route`] does.
    pub fn alternatives(&mut self, k: usize, max: usize) -> Result<usize, CellError> {
        self.alternatives_within(k, max, &alt::LIMITS)
    }

    /// [`CellRouter::alternatives`] with other limits (tests).
    pub fn alternatives_within(
        &mut self,
        k: usize,
        max: usize,
        limits: &Limits,
    ) -> Result<usize, CellError> {
        self.search.clear();
        self.searched = k;
        let (route, ways) = self.find(k, true)?;
        let customized = self.last_customized_cells;
        let (Some(s), Some(t)) = (self.endpoints[0], self.endpoints[1]) else {
            return Err(CellError::Route(RouteError::NoSnap));
        };
        if route.kind != Kind::Graph {
            return Ok(0);
        }
        let mut search = core::mem::take(&mut self.search);
        let main = &mut search.kept[0];
        (main.cost, main.ways) = (route.cost, ways.map(|w| w as u32));
        main.edges.clone_from(&self.path);
        // As in `find`.
        for (end, e) in [s, t].into_iter().enumerate() {
            let sources = &mut search.sources[end];
            sources.clear();
            for way in 0..2 {
                let x = if way == end { 1.0 - e.frac } else { e.frac };
                let along = way == 0;
                let cost = part(
                    self.edge_weight(self.weight_slot[k], e.part, e.edge, along),
                    x,
                );
                if cost == INF {
                    continue;
                }
                let way = way as u32;
                for ends in self.edges(e.part).0.arc_ends(e.edge, along) {
                    let v = self.resolve(e.part, ends[1 - end]);
                    if !sources.iter().any(|s| (s.v, s.way) == (v, way)) {
                        sources.push(Source { v, cost, way });
                    }
                }
            }
        }
        let r = search.run(&mut Net { r: self, k }, max, limits);
        self.last_customized_cells += customized;
        if r.is_err() {
            search.clear();
        }
        self.search = search;
        r.map(|()| self.search.count)
    }

    /// Measures alternative `i` of the last [`CellRouter::alternatives`] and writes its
    /// polyline, as [`CellRouter::route`] does. [`Kind::None`] if there is no such one.
    pub fn alternative(&mut self, i: usize) -> Result<Route, CellError> {
        let Some(p) = self.search.found().get(i) else {
            return Ok(Route::default());
        };
        let mut route = Route {
            cost: p.cost,
            arcs: p.edges.len() as u32,
            kind: Kind::Graph,
            ..Route::default()
        };
        self.path.clone_from(&p.edges);
        let ways = p.ways.map(|w| w as usize);
        self.trace(self.searched, ways, &mut route)?;
        Ok(route)
    }

    /// Per alternative found, the cost of what it shares with the route; and
    /// what became of the candidates (tests, tools).
    pub fn alternative_stats(&self) -> (&[u32], alt::Stats) {
        (&self.search.shared, self.search.stats)
    }

    /// The edges of a loaded part, and their lengths.
    fn edges(&self, part: u32) -> (&Edges<'static>, &[u32]) {
        let ns = self.pieces.len() as u32;
        if part < ns {
            let pp = self.piece(part as usize);
            (&pp.p.edges, &pp.edge_len)
        } else {
            let cp = self.cell((part - ns) as usize);
            (&cp.c.edges, &cp.edge_len)
        }
    }

    /// Weight of an edge, forward or backward, for a weight slot of its group.
    fn edge_weight(&self, slot: usize, part: u32, edge: u32, fwd: bool) -> u32 {
        let (edges, len) = self.edges(part);
        edges.weight(slot, edge as usize, fwd, len[edge as usize])
    }

    /// The weights of the route for a weight slot: its parts are loaded, and
    /// have those of every profile of the group.
    #[allow(clippy::too_many_arguments)]
    fn time(
        &self,
        slot: usize,
        s: &CEndpoint,
        t: &CEndpoint,
        kind: Kind,
        exit: usize,
        entry: usize,
        arcs: usize,
    ) -> u64 {
        let along = |e: &CEndpoint, fwd: bool, x: f64| {
            u64::from(part(self.edge_weight(slot, e.part, e.edge, fwd), x))
        };
        if kind == Kind::Direct {
            return along(s, exit == 0, (t.frac - s.frac).abs());
        }
        let start = along(s, exit == 0, if exit == 0 { 1.0 - s.frac } else { s.frac });
        let end = along(
            t,
            entry == 0,
            if entry == 0 { t.frac } else { 1.0 - t.frac },
        );
        self.path[..arcs].iter().fold(start + end, |sum, pe| {
            sum + u64::from(self.edge_weight(slot, pe.part, pe.edge, pe.along))
        })
    }

    #[allow(clippy::too_many_arguments)]
    fn write_polyline(
        &self,
        out: &mut Poly,
        pts: &mut Vec<[f32; 2]>,
        s: &CEndpoint,
        t: &CEndpoint,
        kind: Kind,
        exit: usize,
        entry: usize,
        arcs: usize,
    ) -> Result<u64, CellError> {
        let inconsistent = |_| CellError::Route(RouteError::Inconsistent);
        let (gs, gt) = (self.geom(s.geom), self.geom(t.geom));
        let (es, et) = (s.snap.edge, t.snap.edge);
        let len = |g: &Geom, i: u32, x: f64| u64::from(part(g.len[i as usize], x));
        let mut length;
        out.push(s.snap.x, s.snap.y)?;
        pts.clear();
        gs.edges_xy(es, es + 1, pts).map_err(inconsistent)?;
        if kind == Kind::Direct {
            length = len(gs, es, (t.frac - s.frac).abs());
            if exit == 0 {
                for p in s.snap.seg + 1..=t.snap.seg {
                    out.point(pts, p)?;
                }
            } else {
                let mut p = s.snap.seg;
                while p > t.snap.seg {
                    out.point(pts, p)?;
                    p -= 1;
                }
            }
            out.push(t.snap.x, t.snap.y)?;
            return Ok(length);
        }
        if exit == 0 {
            length = len(gs, es, 1.0 - s.frac);
            for p in s.snap.seg + 1..pts.len() as u32 {
                out.point(pts, p)?;
            }
        } else {
            length = len(gs, es, s.frac);
            let mut p = s.snap.seg + 1;
            while p > 0 {
                p -= 1;
                out.point(pts, p)?;
            }
        }
        for pe in &self.path[..arcs] {
            let (g, e) = self.edge_geom(pe.part, pe.edge);
            length += u64::from(g.len[e as usize]);
            pts.clear();
            g.edges_xy(e, e + 1, pts).map_err(inconsistent)?;
            let n = pts.len() as u32;
            if pe.along {
                for p in 1..n {
                    out.point(pts, p)?;
                }
            } else {
                let mut p = n - 1;
                while p > 0 {
                    p -= 1;
                    out.point(pts, p)?;
                }
            }
        }
        pts.clear();
        gt.edges_xy(et, et + 1, pts).map_err(inconsistent)?;
        if entry == 0 {
            length += len(gt, et, t.frac);
            for p in 1..=t.snap.seg {
                out.point(pts, p)?;
            }
        } else {
            length += len(gt, et, 1.0 - t.frac);
            let mut p = pts.len() as u32 - 1;
            while p > t.snap.seg + 1 {
                p -= 1;
                out.point(pts, p)?;
            }
        }
        out.push(t.snap.x, t.snap.y)?;
        Ok(length)
    }

    /// Global edge ids and directions of the last unpacked path.
    pub fn path_edges(&self, n: usize) -> impl Iterator<Item = (u32, bool)> + '_ {
        let ns = self.pieces.len() as u32;
        self.path[..n].iter().map(move |pe| {
            let id = if pe.part < ns {
                self.piece(pe.part as usize).edge_id[pe.edge as usize]
            } else {
                self.cell((pe.part - ns) as usize).edge_id[pe.edge as usize]
            };
            (id, pe.along)
        })
    }

    /// Parts of the edges of the last unpacked path (diagnostics).
    pub fn path_parts(&self, n: usize) -> impl Iterator<Item = u32> + '_ {
        self.path[..n].iter().map(|pe| pe.part)
    }

    /// The vertex handle of global rank `r` in group `g`, if its owning part is loaded (tests).
    pub fn handle_of_rank(&self, g: usize, r: u32) -> Option<Handle> {
        let ns = self.pieces.len() as u32;
        match self.mf.owner_of_rank(g, r).ok()? {
            RankOwner::Piece(p) => self.pieces[p]
                .as_ref()
                .and_then(|pp| pp.p.local_of_rank(r))
                .map(|l| (p as u32, l)),
            RankOwner::Cell(c) => self.cells[c]
                .as_ref()
                .map(|cp| (ns + c as u32, r - cp.c.rank_begin)),
            RankOwner::NeedPage(_) => None,
        }
    }

    /// Unpacks the last distance query into global edge ids (tests).
    pub fn last_path(&mut self, k: usize) -> Result<Vec<(u32, bool)>, CellError> {
        let n = self.unpack(k)?;
        Ok(self.path_edges(n).collect())
    }
}

/// What the search for alternatives needs of a [`CellRouter`] with metric `k`.
struct Net<'r> {
    r: &'r mut CellRouter,
    k: usize,
}

impl alt::Net for Net<'_> {
    type V = Handle;
    type E = PathEdge;
    type Error = CellError;

    fn labels(
        &mut self,
        end: usize,
        sources: &[Source<Handle>],
        limit: u32,
        out: &mut Vec<Label<Handle>>,
    ) -> Result<(), CellError> {
        self.r.labels(self.k, sources, end, limit, out);
        Ok(())
    }

    fn expand(
        &mut self,
        arcs: &[Arc],
        middle: usize,
        out: &mut Vec<PathEdge>,
    ) -> Result<usize, CellError> {
        let r = &mut *self.r;
        let mut top = core::mem::take(&mut r.top);
        top.clear();
        top.extend(arcs.iter().map(|&Arc { part, arc, up }| {
            let (lo, hi) = r.arc_ends(part, arc);
            Step {
                part,
                arc,
                lo,
                hi,
                up,
            }
        }));
        r.top = top;
        let before = r.expand_top(self.k, middle)?;
        out.clone_from(&r.path);
        Ok(before)
    }

    fn road(&self, e: PathEdge) -> (u32, u32) {
        let r = &self.r;
        let ns = r.pieces.len() as u32;
        let id = if e.part < ns {
            r.piece(e.part as usize).edge_id[e.edge as usize]
        } else {
            r.cell((e.part - ns) as usize).edge_id[e.edge as usize]
        };
        let slot = r.weight_slot[self.k];
        (id, r.edge_weight(slot, e.part, e.edge, e.along))
    }

    fn head(&self, e: PathEdge) -> Handle {
        self.r.resolve(e.part, e.to)
    }

    fn distance(
        &mut self,
        from: &[Source<Handle>],
        to: &[Source<Handle>],
    ) -> Result<u32, CellError> {
        // The search spaces of the ends are there; that of a vertex along the way may not be.
        let r = &mut *self.r;
        let ns = r.pieces.len() as u32;
        r.clear_needed();
        for x in from.iter().chain(to) {
            let piece = match x.v.0.checked_sub(ns) {
                None => x.v.0,
                Some(c) => r.cell(c as usize).parent_piece,
            };
            if piece != INVALID {
                r.need_ancestor_chain(piece, self.k);
            }
        }
        if !r.needed_flat.is_empty() {
            return Err(CellError::Need);
        }
        for x in from.iter().chain(to) {
            if let Some(c) = x.v.0.checked_sub(ns) {
                r.customize_for_queries(c as usize, self.k)?;
            }
        }
        let mut best = INF;
        for x in from {
            for y in to {
                let d = r.distance(self.k, x.v, y.v);
                best = best.min(d.saturating_add(x.cost).saturating_add(y.cost));
            }
        }
        Ok(best)
    }
}

#[inline]
fn push_need_flat(needed: &mut Vec<u32>, kind: u32, id: u32) {
    for pair in needed.chunks_exact(2) {
        if pair[0] == kind && pair[1] == id {
            return;
        }
    }
    needed.push(kind);
    needed.push(id);
}

#[allow(clippy::too_many_arguments)]
#[inline]
fn push_triangle(
    stack: &mut Vec<Step>,
    part: u32,
    z: u32,
    lo: u32,
    hi: u32,
    z_lo: u32,
    z_hi: u32,
    up: bool,
) {
    if up {
        // lo -> z -> hi: push in reverse travel order.
        stack.push(Step {
            part,
            arc: z_hi,
            lo: z,
            hi,
            up: true,
        });
        stack.push(Step {
            part,
            arc: z_lo,
            lo: z,
            hi: lo,
            up: false,
        });
    } else {
        // hi -> z -> lo: push in reverse travel order.
        stack.push(Step {
            part,
            arc: z_lo,
            lo: z,
            hi: lo,
            up: true,
        });
        stack.push(Step {
            part,
            arc: z_hi,
            lo: z,
            hi,
            up: false,
        });
    }
}

impl From<RouteError> for CellError {
    fn from(e: RouteError) -> Self {
        CellError::Route(e)
    }
}

/// The polyline buffer's least size, in points.
pub const POLY_MIN: usize = 16384;

struct Poly<'b> {
    buf: &'b mut Vec<f32>,
    n: usize,
}

impl Poly<'_> {
    #[inline]
    fn push(&mut self, x: f64, y: f64) -> Result<(), CellError> {
        if 2 * self.n + 2 > self.buf.len() {
            let len = (2 * self.buf.len()).max(2 * POLY_MIN);
            self.buf.resize(len, 0.0);
        }
        self.buf[2 * self.n] = x as f32;
        self.buf[2 * self.n + 1] = y as f32;
        self.n += 1;
        Ok(())
    }

    #[inline]
    fn point(&mut self, pts: &[[f32; 2]], p: u32) -> Result<(), CellError> {
        let [x, y] = pts[p as usize];
        self.push(x as f64, y as f64)
    }
}

fn init_from_edges(
    e: &Edges,
    s: usize,
    id: &[u32],
    len: &[u32],
    ws: &mut Vec<u32>,
    w: &mut [Pair],
    how: &mut [[How; 2]],
) -> Result<(), Error> {
    ws.clear();
    if s < e.w.len() {
        e.w[s].decode_into(ws)?;
    }
    // The directions listed, in the order of the edges.
    let mut listed = 0;
    let moved = &e.moved;
    for i in 0..e.count() {
        let a = e.arc[i];
        let some = moved.dir.get(listed).is_some_and(|d| d / 2 == i as u32);
        if a == INVALID && !some {
            continue;
        }
        let low = e.flags[i] & E_SOURCE_LOW != 0;
        for fwd in [true, false] {
            let wt = if s < e.w.len() {
                ws[2 * i + if fwd { 0 } else { 1 }].wrapping_sub(1)
            } else {
                e.weight(s, i, fwd, len[i])
            };
            let mut put = |a: u32, d: usize| {
                if a == INVALID {
                    return;
                }
                let cur = w[a as usize][d];
                if wt < cur
                    || (wt == cur && wt != INF && id[i] < id[(how[a as usize][d] & !EDGE) as usize])
                {
                    w[a as usize][d] = wt;
                    how[a as usize][d] = EDGE | i as u32;
                }
            };
            if some && moved.dir.get(listed) == Some(&(2 * i as u32 + u32::from(!fwd))) {
                for j in moved.first[listed] as usize..moved.first[listed + 1] as usize {
                    let [x, y] = moved.ends[j];
                    put(moved.arc[j], usize::from(x > y));
                }
                listed += 1;
            } else {
                put(a, if fwd == low { 0 } else { 1 });
            }
        }
    }
    Ok(())
}

/// Customises a self-contained cell for metric slot `sl` (weight slot `wsl`).
/// When `keep_w` is false (corridor cell loaded solely for unpacking), `w` is
/// computed in `scratch.w_tmp` and discarded afterward, saving 8 B/arc.
#[inline(never)]
fn customize_cell(
    cp: &mut CellPart,
    sl: usize,
    wsl: usize,
    scratch: &mut CustScratch,
    keep_w: bool,
) -> Result<(), Error> {
    let n_arcs = cp.c.up_head.len();
    let k = cp.c.k;
    let nb = cp.c.b as usize;
    build_down_index(&cp.c.up_first_out, &cp.c.up_head, scratch);
    scratch.node_arc.resize(k as usize + nb, INVALID);

    if cp.how[sl].len() != n_arcs {
        cp.how[sl] = vec![[NO_HOW; 2]; n_arcs];
    } else {
        cp.how[sl].fill([NO_HOW; 2]);
    }

    let r = if keep_w {
        if cp.w[sl].len() != n_arcs {
            cp.w[sl] = vec![[INF; 2]; n_arcs];
        } else {
            cp.w[sl].fill([INF; 2]);
        }
        let (mut w, mut how) = (
            core::mem::take(&mut cp.w[sl]),
            core::mem::take(&mut cp.how[sl]),
        );
        let res = init_from_edges(
            &cp.c.edges,
            wsl,
            &cp.edge_id,
            &cp.edge_len,
            &mut scratch.ws,
            &mut w,
            &mut how,
        )
        .and_then(|()| {
            let up = Up {
                first_out: &cp.c.up_first_out,
                head: &cp.c.up_head,
                head_extra: &[],
                own_arcs: n_arcs,
                down_first_out: &scratch.down_first,
                down_tail: &scratch.down_tail,
                down_arc: &scratch.down_arc,
            };
            relax::<false>(&up, 0..k, 0, &mut w, &mut how, &mut scratch.node_arc, |z| z)
        });
        cp.w[sl] = w;
        cp.how[sl] = how;
        res
    } else {
        scratch.w_tmp.resize(n_arcs, [INF; 2]);
        scratch.w_tmp.fill([INF; 2]);
        let mut how = core::mem::take(&mut cp.how[sl]);
        let res = init_from_edges(
            &cp.c.edges,
            wsl,
            &cp.edge_id,
            &cp.edge_len,
            &mut scratch.ws,
            &mut scratch.w_tmp,
            &mut how,
        )
        .and_then(|()| {
            let up = Up {
                first_out: &cp.c.up_first_out,
                head: &cp.c.up_head,
                head_extra: &[],
                own_arcs: n_arcs,
                down_first_out: &scratch.down_first,
                down_tail: &scratch.down_tail,
                down_arc: &scratch.down_arc,
            };
            relax::<false>(
                &up,
                0..k,
                0,
                &mut scratch.w_tmp,
                &mut how,
                &mut scratch.node_arc,
                |z| z,
            )
        });
        cp.how[sl] = how;
        res
    };
    r?;
    cp.has_how[sl] = true;
    if keep_w {
        cp.has_w[sl] = true;
    }
    Ok(())
}
