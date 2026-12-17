//! Routing on a cell pack ([`crate::cells`]): per profile group, its
//! skeleton T and any set of its loaded cells, with decomposed customisation,
//! queries that touch only loaded parts, and path unpacking that reports the
//! cell it needs; the geometry in chunks shared by the groups.
//!
//! # Chunks, parts and handles
//!
//! The router loads and unloads *chunks* (numbered as in the manifest):
//! geometry chunks, parts (a group's T or one of its cells) and defaults. A
//! part needs its geometry chunks loaded first, a cell its group's T, the
//! defaults of a metric its group's T. Unloading a T unloads its group's
//! cells and defaults; unloading a geometry chunk unloads the parts using it.
//! A metric uses only the parts of its group: a client routing with one
//! group never loads another's.
//!
//! A vertex is named by a handle `(part, local)`: a T-local id, or a cell
//! vertex `0..k`. A cell's arcs that go up to its boundary vertex `i` have
//! the local head `k + i`; the query follows them into T (`boundary[i]`). A
//! part's edges are the edges of its geometry chunks, in order; their global
//! ids and lengths are copied at load.
//!
//! # Customisation, decomposed
//!
//! 1. A cell is customised alone: its arcs from its own edges, then its
//!    lower triangles in rank order, including those whose two upper
//!    vertices are boundary vertices: those give the cell's *contribution*
//!    to the T arc joining them (one extra local arc per such pair, derived
//!    at load). The cell's arcs are final: their lower triangles all lie in
//!    the cell.
//! 2. T: its arcs from its own edges, then (hybrid mode) the default
//!    contributions of all cells (`ext`), then the contributions of the
//!    loaded cells, then its own lower triangles in rank order; after the
//!    first time, only the vertices whose arcs may change
//!    ([`CellRouter::incremental`]).
//!
//! Ties are broken as in the monolithic customisation (original edge with
//! the lowest id, then the middle vertex of lowest rank), so with every cell
//! of a group loaded the weights, and the unpacked paths, are those of the
//! monolithic pack's topology of that group. In strict mode (no defaults) an
//! unloaded cell contributes nothing: the result is the customisation of the
//! group's graph without the edges incident to the vertices of unloaded
//! cells, exactly (those edges are the only source of the cell's arcs and
//! contributions).
//!
//! # Memory
//!
//! Loading a chunk allocates its derived arrays (down index, contribution
//! arcs, query scratch, snapping tree); the first customisation of a metric
//! on a part allocates its weights (16 bytes per arc). The path, polyline and
//! unpacking buffers grow with the routes (doubling), not with the loaded
//! chunks: a route may allocate, and may move the polyline.

use crate::cells::{
    Cell, Chunk, E_SOURCE_LOW, Edges, Geom, Manifest, Skeleton, defaults_from_bytes, hash64,
};
use crate::customize::{EDGE, How, NO_HOW, Pair, Up, is_mid, relax};
use crate::route::{Kind, Route, RouteError, part};
use crate::snap::{
    EMPTY, FANOUT, Snap, SnapTree, better, box_d2, grow, may_hold, point_segment, tie,
};
use crate::{Error, INF, INVALID};
use alloc::boxed::Box;
use alloc::vec;
use alloc::vec::Vec;

/// A parsed value borrowing from a buffer it owns. The value is declared
/// first, so it is dropped before the buffer. Crate-private: the value's
/// `'static` borrows must never be handed out (accessors re-borrow them for
/// the lifetime of `&self`).
pub(crate) struct Owned<T> {
    value: T,
    /// None for bytes that live for the whole program ([`Owned::borrowed`]).
    _buf: Option<Box<[u64]>>,
}

impl<T> Owned<T> {
    /// Parses bytes that outlive the program (a file mapped and never unmapped,
    /// in the native tools): no copy.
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
        // SAFETY: the bytes are the heap allocation of `buf`, which is never
        // mutated, reallocated or freed while `value` exists: both live in
        // this struct, `buf` is private and dropped after `value`. Moving
        // the struct moves the box pointer, not the heap bytes. The
        // `'static` lifetime never escapes: `value` is only reachable
        // through `&self`/`&mut self` borrows of this struct.
        let bytes: &'static [u8] =
            unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
        Ok(Owned {
            value: parse(bytes)?,
            _buf: Some(buf),
        })
    }
}

impl<T: 'static> Owned<T> {
    /// Parses `len` bytes of `buf` into a value that owns all it holds
    /// (`T: 'static` cannot borrow the bytes, which the caller drops).
    pub(crate) fn decoded(
        buf: &[u64],
        len: usize,
        parse: impl FnOnce(&[u8]) -> Result<T, Error>,
    ) -> Result<Self, Error> {
        if len > buf.len() * 8 {
            return Err(Error::Truncated);
        }
        // SAFETY: the bytes of `buf`, borrowed for this call; `T: 'static`
        // cannot keep them.
        let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
        Ok(Owned {
            value: parse(bytes)?,
            _buf: None,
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

/// A vertex: `(part, local id)`.
pub type Handle = (u32, u32);

/// Derived topology of a loaded part.
struct Topo {
    /// Own vertices.
    k: u32,
    /// Arc offsets over `k + nb` local vertices (own, then boundary).
    first: Vec<u32>,
    /// Number of own arcs (`first[k]`).
    own_arcs: usize,
    /// Heads of the contribution arcs (boundary pairs), local handles.
    contrib_head: Vec<u32>,
    /// T arc of each contribution arc.
    contrib_tarc: Vec<u32>,
    down_first: Vec<u32>,
    down_tail: Vec<u32>,
    down_arc: Vec<u32>,
    /// Elimination-tree parent of each own vertex (local handle), or INVALID.
    parent: Vec<u32>,
}

/// A loaded part: T or a cell.
struct Part {
    t: Option<Owned<Skeleton<'static>>>,
    c: Option<Owned<Cell<'static>>>,
    /// The T part of its group (itself for a T).
    tpart: u32,
    /// Its cell index in its group (cells only).
    cell: u32,
    /// Its geometry chunks, and the offsets of their edges.
    geom: Vec<u32>,
    geom_first: Vec<u32>,
    /// Global id and length of each edge.
    edge_id: Vec<u32>,
    edge_len: Vec<u32>,
    topo: Topo,
    /// Per metric: weights and ways, allocated at the first customisation.
    w: Vec<Vec<Pair>>,
    how: Vec<Vec<[How; 2]>>,
    customized: Vec<bool>,
    node_arc: Vec<u32>,
    fwd: Vec<u32>,
    bwd: Vec<u32>,
    fwd_pred: Vec<u32>,
    bwd_pred: Vec<u32>,
    bytes: usize,
    /// T only: the state of the incremental customisation.
    inc: Option<Box<TInc>>,
}

/// A loaded geometry chunk and its snapping tree, built by the first snap
/// that reaches the chunk (never for a chunk only used to unpack routes).
struct GeomPart {
    g: Owned<Geom<'static>>,
    /// Extent of its points, union of its edges' snapping masks.
    bbox: [f32; 4],
    mask: u32,
    /// The tree, once built.
    tree: Option<SnapTree>,
    bytes: usize,
}

/// The incremental customisation of T ([`CellRouter::customize`]): per
/// metric, the arcs' values before their lower triangles (*base*: T's
/// edges, the defaults, the loaded cells' contributions) as of the last
/// customisation; scratch for the new base and the dirty vertices.
#[derive(Default)]
struct TInc {
    base_w: Vec<Vec<Pair>>,
    base_how: Vec<Vec<[How; 2]>>,
    new_w: Vec<Pair>,
    new_how: Vec<[How; 2]>,
    dirty: Vec<bool>,
    old: Vec<(Pair, [How; 2])>,
    /// Per arc: its weight decreased (the decrease-only path).
    lowered: Vec<bool>,
    /// Per vertex: it may change (the decrease-only path).
    cand: Vec<bool>,
    /// The arcs that decreased, per vertex (`low_at`: its range in `low`).
    low: Vec<u32>,
    low_at: Vec<(u32, u32)>,
    /// Work units of the full pass on the vertices below each vertex.
    full_work: Vec<u64>,
}

/// The order of the values of an arc direction: by weight, then an original
/// edge (or none) before a middle vertex, then the lowest middle vertex. A
/// customised value is the least of its base and its triangles' candidates.
#[inline]
fn key(w: u32, h: How) -> (u32, bool, How) {
    (w, is_mid(h), h)
}

impl Part {
    fn edges(&self) -> &Edges<'static> {
        match (&self.t, &self.c) {
            (Some(t), _) => &t.edges,
            (_, Some(c)) => &c.edges,
            _ => unreachable!("a part is T or a cell"),
        }
    }
    fn up_head(&self) -> &[u32] {
        match (&self.t, &self.c) {
            (Some(t), _) => &t.up_head,
            (_, Some(c)) => &c.up_head,
            _ => unreachable!("a part is T or a cell"),
        }
    }
    fn is_t(&self) -> bool {
        self.t.is_some()
    }
    #[inline]
    fn arcs(&self, x: u32) -> core::ops::Range<usize> {
        self.topo.first[x as usize] as usize..self.topo.first[x as usize + 1] as usize
    }
    /// Tail of own arc `a` (binary search).
    fn arc_tail(&self, a: u32) -> u32 {
        (self.topo.first[..=self.topo.k as usize].partition_point(|&o| o <= a) - 1) as u32
    }
    /// The own arc from `lo` (own vertex) to local handle `hi`.
    fn find_arc(&self, lo: u32, hi: u32) -> Option<u32> {
        let r = self.arcs(lo);
        let start = r.start;
        self.up_head()[r]
            .binary_search(&hi)
            .ok()
            .map(|i| (start + i) as u32)
    }
    /// The geometry chunk of edge `e` (index in `geom`) and its local edge.
    fn geom_of(&self, e: u32) -> (usize, u32) {
        let i = self.geom_first.partition_point(|&f| f <= e) - 1;
        (i, e - self.geom_first[i])
    }
}

/// The snapping tree of a geometry chunk: a leaf per [`FANOUT`] edges, in
/// the chunk's order (Hilbert order of the edges' midpoints), its box the
/// extent of their points, its mask the union of their masks. Checks that
/// the points lie in the chunk's box (`bbox`).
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

/// Tests the segments of the edges of leaf `leaf` of a geometry chunk's
/// tree open to metric bit `mask` against `best` (ties: [`tie`] of the
/// monolithic edge id and the segment's index in its edge).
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

/// Builds the derived topology of a part. `boundary` maps boundary handles
/// to T-local ids (empty for T); `t` is the skeleton (for cells).
fn build_topo(
    first_out: &[u32],
    head: &[u32],
    nb: usize,
    boundary: &[u32],
    t: Option<&Skeleton>,
) -> Result<Topo, Error> {
    let k = first_out.len() - 1;
    let own_arcs = head.len();
    // Contribution arcs: pairs of boundary heads of each own vertex.
    let mut pairs: Vec<(u32, u32)> = Vec::new();
    if t.is_some() {
        for x in 0..k {
            let hs = &head[first_out[x] as usize..first_out[x + 1] as usize];
            let from = hs.partition_point(|&h| (h as usize) < k);
            let bs = &hs[from..];
            for i in 0..bs.len() {
                for j in i + 1..bs.len() {
                    pairs.push((bs[i] - k as u32, bs[j] - k as u32));
                }
            }
        }
        pairs.sort_unstable();
        pairs.dedup();
    }
    let mut first = Vec::with_capacity(k + nb + 1);
    first.extend_from_slice(first_out);
    let mut contrib_head = Vec::with_capacity(pairs.len());
    let mut contrib_tarc = Vec::with_capacity(pairs.len());
    let mut p = 0;
    for i in 0..nb as u32 {
        while p < pairs.len() && pairs[p].0 == i {
            let j = pairs[p].1;
            let t = t.expect("pairs only for cells");
            let (u, v) = (boundary[i as usize], boundary[j as usize]);
            let r = t.up_first_out[u as usize] as usize..t.up_first_out[u as usize + 1] as usize;
            let start = r.start;
            let ta = t.up_head[r]
                .binary_search(&v)
                .map_err(|_| Error::Invalid("boundary pair without a T arc (not chordal)"))?;
            contrib_head.push(k as u32 + j);
            contrib_tarc.push((start + ta) as u32);
            p += 1;
        }
        first.push((own_arcs + contrib_head.len()) as u32);
    }
    let n = k + nb;
    // Downward index of the own arcs (tails ascending per head).
    let mut down_first = vec![0u32; n + 1];
    for &y in head {
        down_first[y as usize + 1] += 1;
    }
    for i in 0..n {
        down_first[i + 1] += down_first[i];
    }
    let mut next: Vec<u32> = down_first[..n].to_vec();
    let mut down_tail = vec![0u32; own_arcs];
    let mut down_arc = vec![0u32; own_arcs];
    for z in 0..k {
        for a in first_out[z] as usize..first_out[z + 1] as usize {
            let y = head[a] as usize;
            let s = next[y] as usize;
            next[y] += 1;
            down_tail[s] = z as u32;
            down_arc[s] = a as u32;
        }
    }
    let parent = (0..k)
        .map(|x| {
            if first_out[x] < first_out[x + 1] {
                head[first_out[x] as usize]
            } else {
                INVALID
            }
        })
        .collect();
    Ok(Topo {
        k: k as u32,
        first,
        own_arcs,
        contrib_head,
        contrib_tarc,
        down_first,
        down_tail,
        down_arc,
        parent,
    })
}

/// Checks that each edge's arc joins its ends, lower end first as flagged.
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

/// One arc to unpack: in `part`, own arc `arc` from local `lo` to local
/// handle `hi`, traversed upwards (`lo → hi`) or downwards.
#[derive(Clone, Copy, Debug)]
struct Step {
    part: u32,
    arc: u32,
    lo: u32,
    hi: u32,
    up: bool,
}

/// An edge of a path: part, local edge, along its shape.
#[derive(Clone, Copy, Debug, Default)]
struct PathEdge {
    part: u32,
    edge: u32,
    along: bool,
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
    /// Part of the edge (in the metric's group).
    pub part: u32,
    /// The edge, local to the part.
    pub edge: u32,
    /// Geometry chunk of the edge.
    pub geom: u32,
    /// Snap (edge and segment local to the geometry chunk; `tie` is the
    /// global segment id).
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
    /// The nearest road may be in this unloaded cell (index over all
    /// groups).
    NeedCell(u32),
}

/// Why an operation on a cell pack failed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CellError {
    /// As for the monolithic router.
    Route(RouteError),
    /// The skeleton of the metric's group is not loaded.
    NoSkeleton,
    /// Unpacking needs this unloaded cell (hybrid mode), the first of
    /// [`CellRouter::needed_cells`].
    NeedCell(u32),
}

/// The routing state over a cell pack.
pub struct CellRouter {
    mf: Owned<Manifest<'static>>,
    parts: Vec<Option<Part>>,
    geoms: Vec<Option<GeomPart>>,
    /// Per metric: its defaults (hybrid mode), if loaded (expanded).
    defaults: Vec<Option<Vec<u32>>>,
    metrics: usize,
    /// Per metric: its group, and its slot in its group's edge weights.
    group: Vec<usize>,
    slot: Vec<usize>,
    hybrid: bool,
    /// Cells customised by the last [`CellRouter::customize`].
    pub last_customized_cells: u32,
    /// T vertices whose arcs the last customisation of T recomputed (all of
    /// them for a full one).
    pub last_t_vertices: u32,
    /// How the last customisation of T went: 0 in full, 1 decrease only
    /// (cells or defaults added), 2 recomputing the vertices that may change,
    /// 3 one of these switched to the full pass part way.
    pub last_t_mode: u8,
    /// The incremental customisation of T switches to the full pass at the
    /// vertex it reached, in the upper half of the full pass's work, when
    /// its work exceeds this many thousandths of the full pass's on the
    /// vertices below (default 1000: it did not save anything so far; 0: as
    /// soon as it did any work there, the tests' setting to exercise the
    /// switch).
    pub resume_permille: u32,
    /// Customise T incrementally (default; off: always in full, the oracle
    /// of the tests and the "before" of the benchmarks).
    pub incremental: bool,
    /// Endpoints.
    pub endpoints: [Option<CEndpoint>; 2],
    last: (Handle, Handle),
    meet: Handle,
    dist: u32,
    walk_cell: [u32; 2],
    stack: Vec<Step>,
    top: Vec<Step>,
    path: Vec<PathEdge>,
    polyline: Vec<f32>,
    /// Scratch of [`CellRouter::snap`]: the geometry chunks to search.
    snap_cand: Vec<(f64, u32)>,
    /// Scratch: the points of the edges being snapped to or written.
    pts: Vec<[f32; 2]>,
    /// Tree nodes visited by the last query.
    pub visited: u32,
    /// Snapping trees built so far (one per geometry chunk a snap reached).
    pub trees_built: u32,
    /// The cells the last route's unpacking needs (allocated at open: one
    /// per cell, never grown), and a mark per cell.
    needed: Vec<u32>,
    need_mark: Vec<bool>,
}

const NO_HANDLE: Handle = (INVALID, INVALID);
const TAG: u32 = 1 << 31;

impl CellRouter {
    /// Opens a manifest (in an 8-aligned buffer of `len` bytes).
    pub fn new(buf: Box<[u64]>, len: usize) -> Result<Self, Error> {
        let mf = Owned::new(buf, len, Manifest::from_bytes)?;
        let metrics = mf.metrics();
        let group: Vec<usize> = mf.metric_group.iter().map(|&g| g as usize).collect();
        let slot = (0..metrics)
            .map(|k| {
                if k + 1 == metrics {
                    mf.group_profiles(group[k]).count()
                } else {
                    mf.group_profiles(group[k])
                        .position(|j| j == k)
                        .unwrap_or(0)
                }
            })
            .collect();
        let r = CellRouter {
            parts: (0..mf.parts()).map(|_| None).collect(),
            geoms: (0..mf.geom_edges.len()).map(|_| None).collect(),
            needed: Vec::with_capacity(mf.cells()),
            need_mark: vec![false; mf.cells()],
            defaults: (0..metrics).map(|_| None).collect(),
            metrics,
            group,
            slot,
            hybrid: false,
            last_customized_cells: 0,
            last_t_vertices: 0,
            last_t_mode: 0,
            resume_permille: 1000,
            incremental: true,
            endpoints: [None, None],
            last: (NO_HANDLE, NO_HANDLE),
            meet: NO_HANDLE,
            dist: INF,
            walk_cell: [INVALID; 2],
            stack: Vec::new(),
            top: Vec::new(),
            path: Vec::new(),
            polyline: Vec::new(),
            snap_cand: Vec::new(),
            pts: Vec::new(),
            visited: 0,
            trees_built: 0,
            mf,
        };
        Ok(r)
    }

    /// The manifest.
    pub fn manifest(&self) -> &Manifest<'_> {
        &self.mf
    }

    /// Number of metrics.
    pub fn metric_count(&self) -> usize {
        self.metrics
    }

    /// The group of metric `k`.
    pub fn group_of(&self, k: usize) -> usize {
        self.group[k]
    }

    /// Whether chunk `c` is loaded.
    pub fn is_loaded(&self, c: usize) -> bool {
        match self.mf.chunk_kind.get(c) {
            Some(Chunk::Part(p)) => self.parts[*p as usize].is_some(),
            Some(Chunk::Geom(q)) => self.geoms[*q as usize].is_some(),
            Some(Chunk::Defaults(k)) => self.defaults[*k as usize].is_some(),
            None => false,
        }
    }

    /// Whether part `p` is loaded.
    pub fn part_loaded(&self, p: usize) -> bool {
        self.parts.get(p).is_some_and(|x| x.is_some())
    }

    /// Whether the skeleton of group `g` is loaded.
    pub fn skeleton_loaded(&self, g: usize) -> bool {
        self.part_loaded(self.mf.t_part(g))
    }

    /// The chunks part `p` needs that are not loaded, in loading order (its
    /// group's T and its geometry when a cell; its geometry; itself): the
    /// geometry chunks (stored once, shared by the groups).
    pub fn missing(&self, p: usize) -> Vec<u32> {
        let mut out = Vec::new();
        let grp = self.mf.part_group[p] as usize;
        let t = self.mf.t_part(grp);
        for q in if t != p && !self.part_loaded(t) {
            [t, p]
        } else {
            [p, p]
        } {
            for &g in self.mf.geoms_of(q) {
                let c = self
                    .mf
                    .geom_chunk_of(g as usize, grp)
                    .expect("a copy for the group") as u32;
                if self.geoms[g as usize].is_none() && !out.contains(&c) {
                    out.push(c);
                }
            }
            let c = self.mf.part_chunk[q];
            if !self.part_loaded(q) && !out.contains(&c) {
                out.push(c);
            }
        }
        out
    }

    /// Number of loaded cells (all groups).
    pub fn loaded_cells(&self) -> usize {
        self.parts.iter().flatten().filter(|p| !p.is_t()).count()
    }

    /// Bytes held by loaded chunks (buffers and derived arrays, estimate).
    pub fn bytes(&self) -> usize {
        let inc = |p: &Part| {
            p.inc.as_ref().map_or(0, |i| {
                16 * (i.base_w.iter().map(Vec::len).sum::<usize>() + i.new_w.len())
                    + i.dirty.len()
                    + 24 * i.old.len()
                    + i.lowered.len()
                    + i.cand.len()
                    + 4 * i.low.capacity()
                    + 8 * i.low_at.len()
                    + 8 * i.full_work.len()
            })
        };
        let parts: usize = self
            .parts
            .iter()
            .flatten()
            .map(|p| p.bytes + inc(p) + p.w.iter().map(|w| 16 * w.len()).sum::<usize>())
            .sum::<usize>()
            + self.geoms.iter().flatten().map(|g| g.bytes).sum::<usize>()
            + self
                .defaults
                .iter()
                .flatten()
                .map(|d| 4 * d.len())
                .sum::<usize>();
        parts
            + 5 * self.needed.capacity()
            + 20 * (self.stack.capacity() + self.top.capacity())
            + 12 * self.path.capacity()
            + 4 * self.polyline.capacity()
            + 16 * self.snap_cand.capacity()
            + 8 * self.pts.capacity()
    }

    /// Drops the snapping trees built so far (benchmarks: the next snaps
    /// build them again).
    pub fn drop_snap_trees(&mut self) {
        for gp in self.geoms.iter_mut().flatten() {
            if let Some(t) = gp.tree.take() {
                gp.bytes -= t.bytes();
            }
        }
    }

    /// Selects the hybrid mode (default contributions of unloaded cells),
    /// when the pack has them; the strict mode otherwise.
    pub fn set_hybrid(&mut self, on: bool) -> Result<(), Error> {
        if on && self.mf.sizes[crate::cells::SIZE_HYBRID] != 1 {
            return Err(Error::MissingSection("ext"));
        }
        if self.hybrid != on {
            self.hybrid = on;
            self.reset();
            for g in 0..self.mf.groups() {
                self.invalidate_t(g);
            }
        }
        Ok(())
    }

    /// Whether the hybrid mode is on.
    pub fn hybrid(&self) -> bool {
        self.hybrid
    }

    /// Forgets the customisation of T of group `g` and the last query. The
    /// query scratch must have been cleared ([`CellRouter::reset`]) while
    /// the parts it touched were still loaded.
    fn invalidate_t(&mut self, g: usize) {
        if let Some(t) = &mut self.parts[self.mf.t_part(g)] {
            t.customized.iter_mut().for_each(|c| *c = false);
        }
        self.last = (NO_HANDLE, NO_HANDLE);
        self.meet = NO_HANDLE;
    }

    /// Forgets the endpoints on part `p` (on every part of its group for a
    /// T): its data changes. Endpoints elsewhere stay valid (their part is
    /// unchanged, and a snap succeeds only when no unloaded cell may hold a
    /// nearer road).
    fn drop_endpoints(&mut self, p: usize) {
        let g = self.mf.part_group[p];
        let is_t = self.mf.t_part(g as usize) == p;
        for e in self.endpoints.iter_mut() {
            if e.is_some_and(|e| {
                e.part as usize == p || (is_t && self.mf.part_group[e.part as usize] == g)
            }) {
                *e = None;
            }
        }
    }

    fn skel(&self, tp: u32) -> &Skeleton<'static> {
        self.parts[tp as usize]
            .as_ref()
            .and_then(|p| p.t.as_deref())
            .expect("skeleton loaded")
    }

    /// Unloads part `p` (a T: its whole group). The query scratch is clear.
    fn unload_part(&mut self, p: usize) {
        let g = self.mf.part_group[p] as usize;
        let t = self.mf.t_part(g);
        self.drop_endpoints(p);
        if p == t {
            for q in t..=t + self.mf.group_info(g, crate::cells::GROUP_CELLS) as usize {
                self.parts[q] = None;
            }
            for k in 0..self.metrics {
                if self.group[k] == g {
                    self.defaults[k] = None;
                }
            }
        } else {
            self.parts[p] = None;
        }
        self.invalidate_t(g);
    }

    /// Loads chunk `ch` from `len` bytes of `buf`, checking its hash and
    /// structure. Replaces a loaded part (a T: its whole group); a loaded
    /// geometry chunk is kept. A part needs its geometry chunks, a cell or
    /// defaults their group's T.
    pub fn load(&mut self, ch: usize, buf: Box<[u64]>, len: usize) -> Result<(), Error> {
        let Some(&kind) = self.mf.chunk_kind.get(ch) else {
            return Err(Error::Invalid("no such chunk"));
        };
        let (b, e) = self.mf.range(ch);
        if e - b != len as u64 {
            return Err(Error::Invalid("chunk length differs from the manifest"));
        }
        if len > buf.len() * 8 {
            return Err(Error::Truncated);
        }
        // SAFETY: `len <= 8 * buf.len()` bytes of a live allocation.
        let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
        if hash64(bytes) != self.mf.hash(ch) {
            return Err(Error::Invalid("chunk hash differs from the manifest"));
        }
        let metrics = self.metrics;
        match kind {
            Chunk::Geom(q) => {
                let q = q as usize;
                if self.geoms[q].is_some() {
                    return Ok(());
                }
                let mf: &Manifest = &self.mf;
                let g = Owned::new(buf, len, |b| Geom::from_bytes(b, q, mf))?;
                // The box from the header (the points are checked against
                // it when decoded).
                let bbox = g.bbox();
                let mask = (0..g.count() as u32).fold(0, |m, e| m | g.edge_mask(e));
                let bytes = len + g.heap_bytes();
                self.geoms[q] = Some(GeomPart {
                    g,
                    bbox,
                    mask,
                    tree: None,
                    bytes,
                });
                return Ok(());
            }
            Chunk::Defaults(k) => {
                let k = k as usize;
                let g = self.group[k];
                if !self.skeleton_loaded(g) {
                    return Err(Error::Invalid("load the skeleton first"));
                }
                self.reset();
                let t = self.parts[self.mf.t_part(g)]
                    .as_ref()
                    .and_then(|x| x.t.as_deref())
                    .ok_or(Error::Invalid("load the skeleton first"))?;
                let d = defaults_from_bytes(bytes, k, &self.mf, t)?;
                self.defaults[k] = Some(d);
                self.invalidate_t(g);
                return Ok(());
            }
            Chunk::Part(_) => {}
        }
        let Chunk::Part(p) = kind else { unreachable!() };
        let p = p as usize;
        let g = self.mf.part_group[p] as usize;
        let tp = self.mf.t_part(g);
        let geom: Vec<u32> = self.mf.geoms_of(p).to_vec();
        if geom.iter().any(|&q| self.geoms[q as usize].is_none()) {
            return Err(Error::Invalid("load the part's geometry first"));
        }
        if p != tp && !self.part_loaded(tp) {
            return Err(Error::Invalid("load the skeleton first"));
        }
        self.reset();
        if self.part_loaded(p) {
            self.unload_part(p);
        }
        let mut geom_first = vec![0u32];
        let (mut edge_id, mut edge_len) = (Vec::new(), Vec::new());
        for &q in &geom {
            let gp = &self.geoms[q as usize].as_ref().expect("geometry").g;
            edge_id.extend_from_slice(&gp.edge_id);
            edge_len.extend_from_slice(&gp.len);
            geom_first.push(edge_id.len() as u32);
        }
        let mf: &Manifest = &self.mf;
        let part = if p == tp {
            // Every array decoded or copied out of the chunk, which goes.
            let t = Owned::decoded(&buf, len, |b| {
                Skeleton::from_bytes(b, g, mf).map(Skeleton::into_owned)
            })?;
            check_edge_arcs(&t.edges, &t.up_first_out, &t.up_head)?;
            let topo = build_topo(&t.up_first_out, &t.up_head, 0, &[], None)?;
            let n = t.node_count();
            // The chunk, the arrays decoded from it (format 6: ranks, CSR,
            // boundaries, edge ends and arcs), the derived ones.
            Part {
                bytes: t.heap_bytes() + 24 * n + 12 * t.up_head.len() + 8 * edge_id.len(),
                topo,
                w: vec![Vec::new(); metrics],
                how: vec![Vec::new(); metrics],
                customized: vec![false; metrics],
                node_arc: vec![INVALID; n],
                fwd: vec![INF; n],
                bwd: vec![INF; n],
                fwd_pred: vec![INVALID; n],
                bwd_pred: vec![INVALID; n],
                t: Some(t),
                c: None,
                tpart: tp as u32,
                cell: INVALID,
                geom,
                geom_first,
                edge_id,
                edge_len,
                inc: Some(Box::new(TInc {
                    base_w: vec![Vec::new(); metrics],
                    base_how: vec![Vec::new(); metrics],
                    ..Default::default()
                })),
            }
        } else {
            let t = self.parts[tp]
                .as_ref()
                .and_then(|x| x.t.as_deref())
                .expect("skeleton");
            let cell = mf.part_cell(p).expect("a cell part");
            let local = cell - mf.group_info(g, crate::cells::GROUP_FIRST_CELL) as usize;
            let c = Owned::decoded(&buf, len, |b| {
                Cell::from_bytes(b, cell, mf, t).map(Cell::into_owned)
            })?;
            check_edge_arcs(&c.edges, &c.up_first_out, &c.up_head)?;
            let boundary = t.boundary_of(local);
            let topo = build_topo(&c.up_first_out, &c.up_head, c.b as usize, boundary, Some(t))?;
            let (k, nb) = (c.k as usize, c.b as usize);
            Part {
                bytes: c.heap_bytes()
                    + 24 * k
                    + 4 * nb
                    + 12 * c.up_head.len()
                    + 8 * topo.contrib_head.len()
                    + 8 * edge_id.len(),
                topo,
                w: vec![Vec::new(); metrics],
                how: vec![Vec::new(); metrics],
                customized: vec![false; metrics],
                node_arc: vec![INVALID; k + nb],
                fwd: vec![INF; k],
                bwd: vec![INF; k],
                fwd_pred: vec![INVALID; k],
                bwd_pred: vec![INVALID; k],
                t: None,
                c: Some(c),
                tpart: tp as u32,
                cell: local as u32,
                geom,
                geom_first,
                edge_id,
                edge_len,
                inc: None,
            }
        };
        self.parts[p] = Some(part);
        self.drop_endpoints(p);
        self.invalidate_t(g);
        Ok(())
    }

    /// Unloads chunk `ch`: a T unloads its group, a geometry chunk the parts
    /// using it.
    pub fn unload(&mut self, ch: usize) -> Result<(), Error> {
        let Some(&kind) = self.mf.chunk_kind.get(ch) else {
            return Err(Error::Invalid("no such chunk"));
        };
        self.reset();
        match kind {
            Chunk::Part(p) => {
                if self.part_loaded(p as usize) {
                    self.unload_part(p as usize);
                }
            }
            Chunk::Geom(q) => {
                for g in 0..self.mf.groups() {
                    if let Some(p) = self.mf.geom_part_of(q as usize, g)
                        && self.part_loaded(p)
                    {
                        self.unload_part(p);
                    }
                }
                self.geoms[q as usize] = None;
            }
            Chunk::Defaults(k) => {
                self.defaults[k as usize] = None;
                self.invalidate_t(self.group[k as usize]);
            }
        }
        Ok(())
    }

    /// The polyline buffer (`x, y`; the last route's points first). It grows
    /// (and moves) only in [`CellRouter::route`], when a route does not fit:
    /// to twice its size, at least [`POLY_MIN`] points.
    pub fn polyline(&self) -> &[f32] {
        &self.polyline
    }

    /// Polyline capacity in points.
    pub fn polyline_capacity(&self) -> usize {
        self.polyline.len() / 2
    }

    // ---- Customisation ----

    /// The parts of group `g`: its T, then its cells.
    fn group_parts(&self, g: usize) -> core::ops::Range<usize> {
        let t = self.mf.t_part(g);
        t..t + 1 + self.mf.group_info(g, crate::cells::GROUP_CELLS) as usize
    }

    /// Customises metric `k` on every loaded cell of its group that needs
    /// it, then T.
    pub fn customize(&mut self, k: usize) -> Result<(), CellError> {
        self.customize_cells(k)?;
        self.customize_skeleton(k)
    }

    /// The first step of [`CellRouter::customize`]: the loaded cells that
    /// need it (their count in `last_customized_cells`).
    pub fn customize_cells(&mut self, k: usize) -> Result<(), CellError> {
        if k >= self.metrics {
            return Err(CellError::Route(RouteError::BadMetric));
        }
        let g = self.group[k];
        if !self.skeleton_loaded(g) {
            return Err(CellError::NoSkeleton);
        }
        let slot = self.slot[k];
        let r = self.group_parts(g);
        let mut count = 0;
        for p in r.start + 1..r.end {
            if let Some(part) = &mut self.parts[p]
                && !part.customized[k]
            {
                customize_cell(part, k, slot)
                    .map_err(|_| CellError::Route(RouteError::Inconsistent))?;
                count += 1;
            }
        }
        self.last_customized_cells = count;
        if count > 0
            && let Some(t) = &mut self.parts[r.start]
        {
            t.customized[k] = false;
        }
        Ok(())
    }

    /// The second step of [`CellRouter::customize`]: T, if needed.
    pub fn customize_skeleton(&mut self, k: usize) -> Result<(), CellError> {
        if k >= self.metrics {
            return Err(CellError::Route(RouteError::BadMetric));
        }
        let tp = self.mf.t_part(self.group[k]);
        if !self.part_loaded(tp) {
            return Err(CellError::NoSkeleton);
        }
        if !self.parts[tp].as_ref().is_some_and(|t| t.customized[k]) {
            self.customize_t(k)
                .map_err(|_| CellError::Route(RouteError::Inconsistent))?;
        }
        // Routes and unpacking state refer to the old weights.
        self.reset();
        Ok(())
    }

    /// Forgets the customisation of metric `k` on part `p` (benchmarks:
    /// the next [`CellRouter::customize`] redoes it, and its group's T).
    pub fn forget(&mut self, p: usize, k: usize) {
        if let Some(Some(part)) = self.parts.get_mut(p)
            && k < part.customized.len()
        {
            part.customized[k] = false;
            let tp = part.tpart as usize;
            if let Some(t) = &mut self.parts[tp] {
                t.customized[k] = false;
            }
        }
    }

    /// Whether metric `k` is customised for the loaded parts of its group.
    pub fn is_customized(&self, k: usize) -> bool {
        k < self.metrics
            && self.parts[self.group_parts(self.group[k])]
                .iter()
                .flatten()
                .all(|p| p.customized[k])
    }

    /// Customises T for metric `k`: its new base (edges, defaults, the
    /// loaded cells' contributions), then its lower triangles. In full the
    /// first time (or with `incremental` off); otherwise only the vertices
    /// whose arcs may change, in ascending rank: when every base value only
    /// decreased (cells or defaults added), each relaxes only the triangles
    /// with an arc whose weight decreased; otherwise each vertex with an arc
    /// whose base changed, or in a lower triangle of a recomputed arc whose
    /// weight changed, is recomputed. Either switches to the full pass from
    /// the vertex it reached once its work exceeds a share of the full
    /// pass's below that vertex ([`CellRouter::resume_permille`]), so it
    /// costs at most about a full pass. The result is the full
    /// customisation's, bit for bit: an arc's value is the least of its
    /// base and its triangles' candidates (ties: an original edge, then the
    /// lowest middle vertex), whatever their order.
    fn customize_t(&mut self, k: usize) -> Result<(), Error> {
        let incremental = self.incremental;
        let slot = self.slot[k];
        let r = self.group_parts(self.group[k]);
        let (tpart, cells) = self.parts[r].split_first_mut().expect("parts");
        let tp = tpart.as_mut().expect("skeleton");
        let a = tp.topo.own_arcs;
        if tp.w[k].len() != a {
            tp.w[k] = vec![[INF; 2]; a];
            tp.how[k] = vec![[NO_HOW; 2]; a];
        }
        let t: &Skeleton = tp.t.as_deref().expect("skeleton");
        let n = t.node_count();
        let inc = tp.inc.as_mut().expect("T state");
        if inc.new_w.len() != a {
            inc.new_w = vec![[INF; 2]; a];
            inc.new_how = vec![[NO_HOW; 2]; a];
            inc.dirty = vec![false; n];
            inc.lowered = vec![false; a];
            inc.cand = vec![false; n];
            inc.low = Vec::with_capacity(a);
            inc.low_at = vec![(0, 0); n];
            let max_deg = (0..n)
                .map(|x| (tp.topo.first[x + 1] - tp.topo.first[x]) as usize)
                .max()
                .unwrap_or(0);
            inc.old = vec![([INF; 2], [NO_HOW; 2]); max_deg];
        }
        // The new base.
        let (nw, nh) = (&mut inc.new_w, &mut inc.new_how);
        nw.fill([INF; 2]);
        nh.fill([NO_HOW; 2]);
        init_from_edges(&t.edges, slot, &tp.edge_id, &tp.edge_len, nw, nh)?;
        let offer = |w: &mut u32, h: &mut How, cand: u32, m: How| {
            if cand < *w || (cand == *w && cand != INF && is_mid(*h) && *h > m) {
                *w = cand;
                *h = m;
            }
        };
        if self.hybrid
            && let Some(ext) = &self.defaults[k]
        {
            for i in 0..a {
                let e = &ext[4 * i..4 * i + 4];
                if e[2] != INVALID {
                    offer(&mut nw[i][0], &mut nh[i][0], e[0], e[2]);
                }
                if e[3] != INVALID {
                    offer(&mut nw[i][1], &mut nh[i][1], e[1], e[3]);
                }
            }
        }
        for cp in cells.iter().flatten() {
            let c = cp.c.as_deref().expect("cell");
            let (cw, ch) = (&cp.w[k], &cp.how[k]);
            let base = cp.topo.own_arcs;
            for (i, &ta) in cp.topo.contrib_tarc.iter().enumerate() {
                let (pw, ph) = (cw[base + i], ch[base + i]);
                for d in 0..2 {
                    if ph[d] != NO_HOW {
                        offer(
                            &mut nw[ta as usize][d],
                            &mut nh[ta as usize][d],
                            pw[d],
                            c.rank_begin + ph[d],
                        );
                    }
                }
            }
        }
        let rank = &t.rank;
        let up = Up {
            first_out: &tp.topo.first,
            head: &t.up_head,
            head_extra: &[],
            own_arcs: a,
            down_first_out: &tp.topo.down_first,
            down_tail: &tp.topo.down_tail,
            down_arc: &tp.topo.down_arc,
        };
        let (w, how) = (&mut tp.w[k], &mut tp.how[k]);
        if !incremental || inc.base_w[k].len() != a {
            inc.base_w[k].clone_from(&inc.new_w);
            inc.base_how[k].clone_from(&inc.new_how);
            w.copy_from_slice(&inc.new_w);
            how.copy_from_slice(&inc.new_how);
            relax::<true>(&up, 0..n as u32, 0, w, how, &mut tp.node_arc, |z| {
                rank[z as usize]
            })?;
            self.last_t_vertices = n as u32;
            self.last_t_mode = 0;
            tp.customized[k] = true;
            return Ok(());
        }
        // Work units of the full pass per vertex: its arcs (the scratch),
        // its downward entries and its lower triangles; prefix sums.
        if inc.full_work.len() != n + 1 {
            let (first, df, da) = (&tp.topo.first, &tp.topo.down_first, &tp.topo.down_arc);
            let dt = &tp.topo.down_tail;
            inc.full_work = Vec::with_capacity(n + 1);
            let mut acc = 0u64;
            inc.full_work.push(0);
            for x in 0..n {
                acc += u64::from(first[x + 1] - first[x]) + u64::from(df[x + 1] - df[x]);
                for e in df[x] as usize..df[x + 1] as usize {
                    acc += u64::from(first[dt[e] as usize + 1] - da[e] - 1);
                }
                inc.full_work.push(acc);
            }
        }
        let fw = &inc.full_work;
        // The switch to the full pass (resumed at the vertex reached), a
        // safety net: in the upper half of the full pass's work, once the
        // work done exceeds `resume_permille` per mille of the full pass's on
        // the vertices below (the incremental pass did not save anything so
        // far: the rest goes faster in full). Deterministic; the total is
        // then at most the full pass's plus one vertex's. Below, both
        // incremental paths do at most the full pass's work per vertex (its
        // triangles, a subset of them, plus a scan of its arcs).
        let permille = u64::from(self.resume_permille);
        let half = fw[n] / 2;
        let resume = |work: u64, x: usize| {
            fw[x] >= half && work.saturating_mul(1000) > permille.saturating_mul(fw[x])
        };
        let (bw, bh) = (&mut inc.base_w[k], &mut inc.base_how[k]);
        let dirty = &mut inc.dirty;
        dirty.fill(false);
        let head = &t.up_head;
        let first = &tp.topo.first;
        let mut count = 0u32;
        let mut work = 0u64;
        let mut resumed = None;
        // Decrease only (cells or defaults added): the new values are the
        // least of the old ones and of the candidates that decreased. In
        // ascending rank, each vertex x that may change (a *candidate*)
        // relaxes only the lower triangles (z; x, y) where (z, x) or (z, y)
        // decreased in weight (a decrease of the way alone changes no
        // candidate): at that point the arcs of every z < x are final. Per
        // vertex the work is at most the full pass's.
        let decrease_only = (0..a).all(|i| {
            (0..2).all(|d| key(inc.new_w[i][d], inc.new_how[i][d]) <= key(bw[i][d], bh[i][d]))
        });
        if decrease_only {
            let (lowered, cand, low, low_at) = (
                &mut inc.lowered,
                &mut inc.cand,
                &mut inc.low,
                &mut inc.low_at,
            );
            lowered.fill(false);
            cand.fill(false);
            low.clear();
            // `dirty`: the vertex has an arc whose weight decreased.
            let offer = |w: &mut u32, h: &mut How, cand: u32, m: How| -> bool {
                if key(cand, m) < key(*w, *h) {
                    let lower = cand < *w;
                    *w = cand;
                    *h = m;
                    lower
                } else {
                    false
                }
            };
            for x in 0..n {
                for i in first[x] as usize..first[x + 1] as usize {
                    for d in 0..2 {
                        let (nw, nh) = (inc.new_w[i][d], inc.new_how[i][d]);
                        if (nw, nh) != (bw[i][d], bh[i][d]) {
                            bw[i][d] = nw;
                            bh[i][d] = nh;
                            if offer(&mut w[i][d], &mut how[i][d], nw, nh) {
                                lowered[i] = true;
                                dirty[x] = true;
                            }
                        }
                    }
                }
            }
            let (df, dt, da) = (&tp.topo.down_first, &tp.topo.down_tail, &tp.topo.down_arc);
            let node_arc = &mut tp.node_arc;
            for x in 0..n {
                if !(cand[x] || dirty[x]) {
                    continue;
                }
                if resume(work, x) {
                    resumed = Some(x);
                    break;
                }
                let (xb, xe) = (first[x] as usize, first[x + 1] as usize);
                if cand[x] {
                    count += 1;
                    let (db, de) = (df[x] as usize, df[x + 1] as usize);
                    work += (de - db) as u64;
                    let mut filled = false;
                    for e in db..de {
                        let z = dt[e] as usize;
                        if !dirty[z] {
                            continue;
                        }
                        let zx = da[e] as usize;
                        let z_end = first[z + 1] as usize;
                        let (ls, le) = low_at[z];
                        let list = &low[ls as usize..le as usize];
                        let from = if lowered[zx] {
                            0
                        } else {
                            list.partition_point(|&i| i as usize <= zx)
                        };
                        if from == list.len() && !lowered[zx] {
                            continue;
                        }
                        if !filled {
                            for i in xb..xe {
                                node_arc[head[i] as usize] = i as u32;
                            }
                            filled = true;
                            work += (xe - xb) as u64;
                        }
                        let m = rank[z];
                        let [up_zx, down_zx] = w[zx];
                        let all = lowered[zx];
                        let mut tri =
                            |i: usize, w: &mut [Pair], how: &mut [[How; 2]]| -> Result<(), Error> {
                                let xy = node_arc[head[i] as usize];
                                if xy == INVALID {
                                    return Err(Error::Invalid(
                                        "upper triangle not closed: not a chordal completion",
                                    ));
                                }
                                let xy = xy as usize;
                                let [up_zy, down_zy] = w[i];
                                let lu = offer(
                                    &mut w[xy][0],
                                    &mut how[xy][0],
                                    down_zx.saturating_add(up_zy),
                                    m,
                                );
                                let ld = offer(
                                    &mut w[xy][1],
                                    &mut how[xy][1],
                                    down_zy.saturating_add(up_zx),
                                    m,
                                );
                                if lu || ld {
                                    lowered[xy] = true;
                                    dirty[x] = true;
                                }
                                Ok(())
                            };
                        let r = if all {
                            work += (z_end - zx - 1) as u64;
                            (zx + 1..z_end).try_for_each(|i| tri(i, w, how))
                        } else {
                            work += (list.len() - from) as u64 + 1;
                            list[from..]
                                .iter()
                                .try_for_each(|&i| tri(i as usize, w, how))
                        };
                        if let Err(e) = r {
                            node_arc.fill(INVALID);
                            return Err(e);
                        }
                    }
                    if filled {
                        for i in xb..xe {
                            node_arc[head[i] as usize] = INVALID;
                        }
                    }
                }
                if dirty[x] {
                    // The arcs of x that decreased, and the vertices above that
                    // may change: the tail head[i] of the arc (head[i],
                    // head[j]) of a triangle (x; head[i], head[j]), i < j,
                    // where (x, head[i]) or (x, head[j]) decreased.
                    let ls = low.len() as u32;
                    let mut last = xb;
                    for i in xb..xe {
                        if lowered[i] {
                            low.push(i as u32);
                            last = i;
                        }
                    }
                    low_at[x] = (ls, low.len() as u32);
                    for i in xb..xe.saturating_sub(1) {
                        if i < last || lowered[i] {
                            cand[head[i] as usize] = true;
                        }
                    }
                    work += (xe - xb) as u64;
                }
            }
            self.last_t_mode = 1;
        } else {
            // Recomputing the vertices that may change: those with an arc
            // whose base changed, and, in ascending rank, those with an arc
            // in a lower triangle of a recomputed vertex whose arc changed in
            // weight (an arc (x, y) changing marks the arc joining y to each
            // other upward neighbour of x); a change of the way alone changes
            // no candidate. Per vertex the work is the full pass's.
            for x in 0..n {
                for i in first[x] as usize..first[x + 1] as usize {
                    if bw[i] != inc.new_w[i] || bh[i] != inc.new_how[i] {
                        bw[i] = inc.new_w[i];
                        bh[i] = inc.new_how[i];
                        dirty[x] = true;
                    }
                }
            }
            for x in 0..n {
                if !dirty[x] {
                    continue;
                }
                if resume(work, x) {
                    resumed = Some(x);
                    break;
                }
                count += 1;
                let (b, e) = (first[x] as usize, first[x + 1] as usize);
                for i in b..e {
                    inc.old[i - b] = (w[i], how[i]);
                    w[i] = bw[i];
                    how[i] = bh[i];
                }
                relax::<true>(
                    &up,
                    x as u32..x as u32 + 1,
                    0,
                    w,
                    how,
                    &mut tp.node_arc,
                    |z| rank[z as usize],
                )?;
                work += fw[x + 1] - fw[x] + (e - b) as u64;
                for i in b..e {
                    if w[i] != inc.old[i - b].0 {
                        let y = head[i] as usize;
                        for &y2 in &head[b..i] {
                            dirty[y2 as usize] = true;
                        }
                        if i + 1 < e {
                            dirty[y] = true;
                        }
                    }
                }
            }
            self.last_t_mode = 2;
        }
        if let Some(z) = resumed {
            // The full pass from z: the arcs of the vertices below are final.
            let from = first[z] as usize;
            w[from..].copy_from_slice(&bw[from..]);
            how[from..].copy_from_slice(&bh[from..]);
            relax::<true>(&up, z as u32..n as u32, 0, w, how, &mut tp.node_arc, |z| {
                rank[z as usize]
            })?;
            count += (n - z) as u32;
            self.last_t_mode = 3;
        }
        self.last_t_vertices = count;
        tp.customized[k] = true;
        Ok(())
    }

    /// The weights and ways of T's arcs for metric `k`, if its group's T is
    /// loaded and customised (tests: incremental against full).
    pub fn skeleton_metric(&self, k: usize) -> Option<(&[Pair], &[[How; 2]])> {
        let tp = self
            .parts
            .get(self.mf.t_part(*self.group.get(k)?))?
            .as_ref()?;
        (tp.customized.get(k) == Some(&true)).then(|| (&tp.w[k][..], &tp.how[k][..]))
    }

    // ---- Queries ----

    fn part(&self, p: u32) -> &Part {
        self.parts[p as usize].as_ref().expect("loaded part")
    }

    fn rank_of(&self, h: Handle) -> u32 {
        let p = self.part(h.0);
        match (&p.t, &p.c) {
            (Some(t), _) => t.rank[h.1 as usize],
            (_, Some(c)) => c.rank_begin + h.1,
            _ => unreachable!("a part is T or a cell"),
        }
    }

    /// The vertex of local handle `x` of part `p` (boundary handles go to T).
    fn resolve(&self, p: u32, x: u32) -> Handle {
        let part = self.part(p);
        if part.is_t() || x < part.topo.k {
            return (p, x);
        }
        (
            part.tpart,
            self.skel(part.tpart).boundary_of(part.cell as usize)[(x - part.topo.k) as usize],
        )
    }

    fn parent(&self, h: Handle) -> Handle {
        let par = self.part(h.0).topo.parent[h.1 as usize];
        if par == INVALID {
            NO_HANDLE
        } else {
            self.resolve(h.0, par)
        }
    }

    fn scratch(&mut self, h: Handle) -> (&mut u32, &mut u32, &mut u32, &mut u32) {
        let p = self.parts[h.0 as usize].as_mut().expect("loaded part");
        let i = h.1 as usize;
        // Four distinct vectors.
        let (f, b, fp, bp) = (
            &mut p.fwd[i],
            &mut p.bwd[i],
            &mut p.fwd_pred[i],
            &mut p.bwd_pred[i],
        );
        (f, b, fp, bp)
    }

    fn reset(&mut self) {
        let (a, b) = self.last;
        for start in [a, b] {
            let mut x = start;
            while x != NO_HANDLE {
                let (f, bw, fp, bp) = self.scratch(x);
                *f = INF;
                *bw = INF;
                *fp = INVALID;
                *bp = INVALID;
                x = self.parent(x);
            }
        }
        self.last = (NO_HANDLE, NO_HANDLE);
        self.meet = NO_HANDLE;
        self.dist = INF;
    }

    /// Relaxes the arcs of `x` for direction `d` (0 forward, 1 backward).
    fn relax(&mut self, k: usize, x: Handle, d: usize, best: u32) {
        let dx = {
            let p = self.part(x.0);
            if d == 0 {
                p.fwd[x.1 as usize]
            } else {
                p.bwd[x.1 as usize]
            }
        };
        if dx >= best {
            return;
        }
        let walk = self.walk_cell[d];
        let tpi = self.part(x.0).tpart as usize;
        // Every slice is taken once, before the loop: the stores into the
        // distance arrays would otherwise make the compiler reload the
        // vectors' pointers at each arc.
        if tpi == x.0 as usize {
            let tp = self.parts[tpi].as_mut().expect("skeleton");
            let head: &[u32] = &tp.t.as_deref().expect("skeleton").up_head;
            let w: &[Pair] = &tp.w[k];
            let arcs =
                tp.topo.first[x.1 as usize] as usize..tp.topo.first[x.1 as usize + 1] as usize;
            let (dist, pred) = if d == 0 {
                (&mut tp.fwd[..], &mut tp.fwd_pred[..])
            } else {
                (&mut tp.bwd[..], &mut tp.bwd_pred[..])
            };
            for a in arcs {
                let y = head[a] as usize;
                let nd = dx.saturating_add(w[a][d]);
                if nd < dist[y] {
                    dist[y] = nd;
                    pred[y] = a as u32;
                }
            }
        } else {
            let [Some(tp), Some(cp)] = self
                .parts
                .get_disjoint_mut([tpi, x.0 as usize])
                .expect("two parts")
            else {
                unreachable!("loaded parts")
            };
            let head: &[u32] = &cp.c.as_deref().expect("cell").up_head;
            let w: &[Pair] = &cp.w[k];
            let boundary =
                tp.t.as_deref()
                    .expect("skeleton")
                    .boundary_of(cp.cell as usize);
            let kk = cp.topo.k;
            let tag = if walk == x.0 { TAG } else { INVALID };
            let arcs =
                cp.topo.first[x.1 as usize] as usize..cp.topo.first[x.1 as usize + 1] as usize;
            let (dist, pred) = if d == 0 {
                (&mut cp.fwd[..], &mut cp.fwd_pred[..])
            } else {
                (&mut cp.bwd[..], &mut cp.bwd_pred[..])
            };
            let (tdist, tpred) = if d == 0 {
                (&mut tp.fwd[..], &mut tp.fwd_pred[..])
            } else {
                (&mut tp.bwd[..], &mut tp.bwd_pred[..])
            };
            for a in arcs {
                let y = head[a];
                let nd = dx.saturating_add(w[a][d]);
                if y < kk {
                    if nd < dist[y as usize] {
                        dist[y as usize] = nd;
                        pred[y as usize] = a as u32;
                    }
                } else {
                    // Into T: only from the cell of this walk.
                    debug_assert_eq!(tag, TAG);
                    let yt = boundary[(y - kk) as usize] as usize;
                    if nd < tdist[yt] {
                        tdist[yt] = nd;
                        tpred[yt] = TAG | a as u32;
                    }
                }
            }
        }
    }

    fn dist_of(&self, h: Handle, d: usize) -> u32 {
        let p = self.part(h.0);
        if d == 0 {
            p.fwd[h.1 as usize]
        } else {
            p.bwd[h.1 as usize]
        }
    }

    /// Shortest-path distance between two vertices of loaded parts of the
    /// group of metric `k` (customised), [`INF`] if none in the loaded parts
    /// (strict) or in the group's graph (hybrid).
    pub fn distance(&mut self, k: usize, s: Handle, t: Handle) -> u32 {
        self.reset();
        self.visited = 0;
        self.last = (s, t);
        let walk = |r: &Self, h: Handle| if r.part(h.0).is_t() { INVALID } else { h.0 };
        self.walk_cell = [walk(self, s), walk(self, t)];
        *self.scratch(s).0 = 0;
        *self.scratch(t).1 = 0;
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

    /// Unpacks the last query's path into `self.path`; returns its length.
    fn unpack(&mut self, k: usize) -> Result<usize, CellError> {
        if self.meet == NO_HANDLE || self.dist == INF {
            return Err(CellError::Route(RouteError::Inconsistent));
        }
        let inconsistent = CellError::Route(RouteError::Inconsistent);
        // The stacks and the path grow as needed (doubling): they were sized
        // to every loaded vertex and edge before.
        fn push(v: &mut Vec<Step>, s: Step) -> Result<(), CellError> {
            v.push(s);
            Ok(())
        }
        let g = self.group[k];
        let tpart = self.mf.t_part(g) as u32;
        let first_cell = self.mf.group_info(g, crate::cells::GROUP_FIRST_CELL) as usize;
        let mut top = core::mem::take(&mut self.top);
        top.clear();
        for d in 0..2 {
            let start = if d == 0 { self.last.0 } else { self.last.1 };
            let first = top.len();
            let mut v = self.meet;
            while v != start {
                let p = self.part(v.0);
                let pred = if d == 0 {
                    p.fwd_pred[v.1 as usize]
                } else {
                    p.bwd_pred[v.1 as usize]
                };
                if pred == INVALID {
                    self.top = top;
                    return Err(inconsistent);
                }
                let (part, arc) = if pred & TAG != 0 {
                    (self.walk_cell[d], pred & !TAG)
                } else {
                    (v.0, pred)
                };
                if part == INVALID {
                    self.top = top;
                    return Err(inconsistent);
                }
                let pp = self.part(part);
                let lo = pp.arc_tail(arc);
                let hi = pp.up_head()[arc as usize];
                push(
                    &mut top,
                    Step {
                        part,
                        arc,
                        lo,
                        hi,
                        up: d == 0,
                    },
                )?;
                v = (part, lo);
            }
            if d == 0 {
                top[first..].reverse();
            }
        }
        let mut stack = core::mem::take(&mut self.stack);
        let mut result = Ok(());
        self.needed.clear();
        self.path.clear();
        'top: for i in 0..top.len() {
            stack.clear();
            if let Err(e) = push(&mut stack, top[i]) {
                result = Err(e);
                break;
            }
            while let Some(st) = stack.pop() {
                let p = self.part(st.part);
                let h = p.how[k][st.arc as usize][if st.up { 0 } else { 1 }];
                if h == NO_HOW {
                    result = Err(inconsistent);
                    break 'top;
                }
                if !is_mid(h) {
                    let e = h & !EDGE;
                    let src = p.edges().end[2 * e as usize];
                    // Travelling lo → hi when up: along the shape when the
                    // source is the lower end.
                    let along = (src == st.lo) == st.up;
                    self.path.push(PathEdge {
                        part: st.part,
                        edge: e,
                        along,
                    });
                    continue;
                }
                // The middle vertex, its part, and the two arcs from it.
                let (zp, z, lo, hi) = if st.part != tpart {
                    (st.part, h, st.lo, st.hi)
                } else {
                    match self.mf.cell_of_rank(g, h) {
                        Some(c) => {
                            let cp = self.mf.cell_part(c) as u32;
                            if !self.part_loaded(cp as usize) {
                                // Noted, and the rest unpacked: every cell
                                // the path needs is named at once (the cells'
                                // arcs unpack within them).
                                if !self.need_mark[c] {
                                    self.need_mark[c] = true;
                                    self.needed.push(c as u32);
                                }
                                continue;
                            }
                            let ccell = self.part(cp).c.as_deref().expect("cell");
                            let b = self.skel(tpart).boundary_of(c - first_cell);
                            let (Ok(bl), Ok(bh)) =
                                (b.binary_search(&st.lo), b.binary_search(&st.hi))
                            else {
                                result = Err(inconsistent);
                                break 'top;
                            };
                            (
                                cp,
                                h - ccell.rank_begin,
                                ccell.k + bl as u32,
                                ccell.k + bh as u32,
                            )
                        }
                        None => match self.skel(tpart).local_of_rank(h) {
                            Some(z) => (tpart, z, st.lo, st.hi),
                            None => {
                                result = Err(inconsistent);
                                break 'top;
                            }
                        },
                    }
                };
                let zpart = self.part(zp);
                let (Some(z_lo), Some(z_hi)) = (zpart.find_arc(z, lo), zpart.find_arc(z, hi))
                else {
                    result = Err(inconsistent);
                    break 'top;
                };
                let s1 = Step {
                    part: zp,
                    arc: z_hi,
                    lo: z,
                    hi,
                    up: true,
                };
                let s2 = Step {
                    part: zp,
                    arc: z_lo,
                    lo: z,
                    hi: lo,
                    up: false,
                };
                let s3 = Step {
                    part: zp,
                    arc: z_lo,
                    lo: z,
                    hi: lo,
                    up: true,
                };
                let s4 = Step {
                    part: zp,
                    arc: z_hi,
                    lo: z,
                    hi,
                    up: false,
                };
                let r = if st.up {
                    // lo → z → hi: push in reverse travel order.
                    push(&mut stack, s1).and_then(|_| push(&mut stack, s2))
                } else {
                    // hi → z → lo
                    push(&mut stack, s3).and_then(|_| push(&mut stack, s4))
                };
                if let Err(e) = r {
                    result = Err(e);
                    break 'top;
                }
            }
        }
        self.stack = stack;
        self.top = top;
        for &c in &self.needed {
            self.need_mark[c as usize] = false;
        }
        if result.is_ok()
            && let Some(&c) = self.needed.first()
        {
            return Err(CellError::NeedCell(c));
        }
        result.map(|_| self.path.len())
    }

    /// The cells the last route's unpacking needs, after
    /// [`CellError::NeedCell`] (the first is the one it names), in the
    /// order met.
    pub fn needed_cells(&self) -> &[u32] {
        &self.needed
    }

    // ---- Snapping and routing ----

    fn geom(&self, q: u32) -> &Geom<'static> {
        &self.geoms[q as usize].as_ref().expect("loaded geometry").g
    }

    /// The geometry of edge `e` of part `p`: its chunk and local edge.
    fn edge_geom(&self, p: u32, e: u32) -> (&Geom<'static>, u32) {
        let part = self.part(p);
        let (i, local) = part.geom_of(e);
        (self.geom(part.geom[i]), local)
    }

    /// Fraction of an edge (its points `ps`) at `t` on its segment `seg`,
    /// as the monolithic router computes it.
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

    /// Snaps `(x, y)` for metric `k` into `slot`, on the loaded parts of its
    /// group. When an unloaded cell of the group may hold a nearer road,
    /// returns [`SnapResult::NeedCell`] (the nearest such cell) and leaves
    /// the slot empty.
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
        let g = self.group[k];
        if !self.skeleton_loaded(g) {
            return Err(CellError::NoSkeleton);
        }
        self.endpoints[slot] = None;
        if !(x.is_finite() && y.is_finite()) {
            return Ok(SnapResult::None);
        }
        let max_d2 = if max_dist.is_finite() {
            max_dist * max_dist
        } else {
            f64::INFINITY
        };
        let mut best: Option<Snap> = None;
        let mut best_geom = INVALID;
        // The loaded chunks of the group with a road open to the metric,
        // nearest first; a chunk's tree is built when the search reaches it.
        let mut cand = core::mem::take(&mut self.snap_cand);
        cand.clear();
        for q in 0..self.geoms.len() {
            let Some(p) = self.mf.geom_part_of(q, g) else {
                continue;
            };
            if self.parts[p].is_none() {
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
            let g: &Geom = &gp.g;
            let before = best.map(|s| (s.d2.to_bits(), s.tie));
            best = tree
                .search(k, x, y, max_d2, best, |leaf, best| {
                    snap_leaf(g, leaf, 1 << k, x, y, max_d2, pts, best)
                })
                .map_err(inconsistent)?;
            if best.map(|s| (s.d2.to_bits(), s.tie)) != before {
                best_geom = q;
            }
        }
        self.snap_cand = cand;
        // An unloaded cell whose box is as near may hold a nearer segment.
        let bound = best.map_or(max_d2, |b| b.d2.min(max_d2));
        let mut need: Option<(f64, u32)> = None;
        let first = self.mf.group_info(g, crate::cells::GROUP_FIRST_CELL) as usize;
        for c in first..first + self.mf.group_info(g, crate::cells::GROUP_CELLS) as usize {
            if self.part_loaded(self.mf.cell_part(c)) || self.mf.cell_mask[c] & (1 << k) == 0 {
                continue;
            }
            // The nearest of the boxes of its segments (none: no segment).
            let box_d2 = |b: &[f32]| {
                let dx = (b[0] as f64 - x).max(0.0).max(x - b[2] as f64);
                let dy = (b[1] as f64 - y).max(0.0).max(y - b[3] as f64);
                dx * dx + dy * dy
            };
            let near = |d2: f64| d2 <= bound * (1.0 + 1e-9) + 1e-12;
            let b = &self.mf.cell_bbox[4 * c..4 * c + 4];
            if b[0] > b[2] || !near(box_d2(b)) {
                continue;
            }
            let d2 = self
                .mf
                .boxes_of(c)
                .chunks_exact(4)
                .map(box_d2)
                .fold(f64::INFINITY, f64::min);
            if near(d2) && need.is_none_or(|(nd, _)| d2 < nd) {
                need = Some((d2, c as u32));
            }
        }
        if let Some((_, c)) = need {
            return Ok(SnapResult::NeedCell(c));
        }
        let Some(snap) = best else {
            return Ok(SnapResult::None);
        };
        let p = self
            .mf
            .geom_part_of(best_geom as usize, g)
            .expect("geometry of the group");
        let part = self.part(p as u32);
        let i = part
            .geom
            .binary_search(&best_geom)
            .expect("geometry of the part");
        let edge = part.geom_first[i] + snap.edge;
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
            part: p as u32,
            edge,
            geom: best_geom,
            snap,
            frac,
        });
        Ok(SnapResult::Found)
    }

    /// The global edge id, the segment's index in its edge and the end ranks
    /// of a snapped endpoint.
    pub fn endpoint_ids(&self, e: &CEndpoint) -> (u32, u32, u32, u32) {
        let part = self.part(e.part);
        let edges = part.edges();
        let i = e.edge as usize;
        let (s, t) = (
            self.resolve(e.part, edges.end[2 * i]),
            self.resolve(e.part, edges.end[2 * i + 1]),
        );
        (
            part.edge_id[i],
            e.snap.seg,
            self.rank_of(s),
            self.rank_of(t),
        )
    }

    /// Routes from slot 0 to slot 1 with metric `k` (as
    /// [`crate::route::Router::route`]).
    pub fn route(&mut self, k: usize, with_path: bool) -> Result<Route, CellError> {
        if k >= self.metrics {
            return Err(CellError::Route(RouteError::BadMetric));
        }
        if !self.skeleton_loaded(self.group[k]) || !self.is_customized(k) {
            return Err(CellError::Route(RouteError::NotCustomized));
        }
        let (Some(s), Some(t)) = (self.endpoints[0], self.endpoints[1]) else {
            return Err(CellError::Route(RouteError::NoSnap));
        };
        // Endpoints refer to loaded parts of the metric's group (snapped
        // since the last load).
        let g = self.group[k] as u32;
        for e in [&s, &t] {
            if !self.part_loaded(e.part as usize) || self.mf.part_group[e.part as usize] != g {
                return Err(CellError::Route(RouteError::NoSnap));
            }
        }
        let sl = self.slot[k];
        let (es, et) = (s.edge as usize, t.edge as usize);
        let (pps, ppt) = (self.part(s.part), self.part(t.part));
        let (ps, pt) = (pps.edges(), ppt.edges());
        let (sf, sb) = (
            ps.weight(sl, es, true, pps.edge_len[es]),
            ps.weight(sl, es, false, pps.edge_len[es]),
        );
        let (tf, tb) = (
            pt.weight(sl, et, true, ppt.edge_len[et]),
            pt.weight(sl, et, false, ppt.edge_len[et]),
        );
        let (su, sv) = (
            self.resolve(s.part, ps.end[2 * es]),
            self.resolve(s.part, ps.end[2 * es + 1]),
        );
        let (tu, tv) = (
            self.resolve(t.part, pt.end[2 * et]),
            self.resolve(t.part, pt.end[2 * et + 1]),
        );
        let same = s.part == t.part && es == et;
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
        let exits = [(sv, part(sf, 1.0 - s.frac)), (su, part(sb, s.frac))];
        let entries = [(tu, part(tf, t.frac)), (tv, part(tb, 1.0 - t.frac))];
        let mut last = (NO_HANDLE, NO_HANDLE);
        for (i, &(x, cx)) in exits.iter().enumerate() {
            if cx == INF {
                continue;
            }
            for (j, &(y, cy)) in entries.iter().enumerate() {
                if cy == INF {
                    continue;
                }
                let d = self.distance(k, x, y);
                route.queries += 1;
                route.visited += self.visited;
                last = (x, y);
                if d == INF {
                    continue;
                }
                let c = u64::from(cx) + u64::from(d) + u64::from(cy);
                if c < best.0 {
                    best = (c, i, j);
                    route.kind = Kind::Graph;
                }
            }
        }
        if best.0 >= u64::from(INF) {
            return Ok(Route {
                kind: Kind::None,
                ..route
            });
        }
        route.cost = best.0 as u32;
        if !with_path {
            return Ok(route);
        }
        if route.kind == Kind::Graph {
            let (x, _) = exits[best.1];
            let (y, _) = entries[best.2];
            if last != (x, y) {
                self.distance(k, x, y);
                route.queries += 1;
                route.visited += self.visited;
            }
            route.arcs = self.unpack(k)? as u32;
        }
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
            best.1,
            best.2,
            route.arcs as usize,
        );
        route.points = out.n as u32;
        self.polyline = buf;
        self.pts = pts;
        route.length_dm = r?.min(u64::from(INF - 1)) as u32;
        Ok(route)
    }

    /// Writes the polyline of a route and returns its length (dm): the
    /// points of the edges on the route only (each decoded into `pts`).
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

    /// The edges of the last unpacked path: (global edge id, along its shape).
    pub fn path_edges(&self, n: usize) -> impl Iterator<Item = (u32, bool)> + '_ {
        self.path[..n]
            .iter()
            .map(|pe| (self.part(pe.part).edge_id[pe.edge as usize], pe.along))
    }

    /// The parts of the edges of the last unpacked path (diagnostics).
    pub fn path_parts(&self, n: usize) -> impl Iterator<Item = u32> + '_ {
        self.path[..n].iter().map(|pe| pe.part)
    }

    /// The rank of every own vertex of part `p` in its group (tests).
    pub fn ranks_of_part(&self, p: usize) -> Vec<u32> {
        let part = self.part(p as u32);
        (0..part.topo.k)
            .map(|x| self.rank_of((p as u32, x)))
            .collect()
    }

    /// The vertex handle of rank `r` of group `g`, if its part is loaded
    /// (tests).
    pub fn handle_of_rank(&self, g: usize, r: u32) -> Option<Handle> {
        let tp = self.mf.t_part(g);
        match self.mf.cell_of_rank(g, r) {
            Some(c) => {
                let p = self.mf.cell_part(c);
                self.part_loaded(p)
                    .then(|| (p as u32, r - self.mf.cell_rank[2 * c]))
            }
            None => self.parts[tp]
                .as_ref()
                .and_then(|_| self.skel(tp as u32).local_of_rank(r))
                .map(|l| (tp as u32, l)),
        }
    }

    /// The weights `[up, down]` of the arc between ranks `x < y` of the
    /// group of metric `k`, if its part is loaded and customised (tests).
    pub fn arc_weight_by_rank(&self, k: usize, x: u32, y: u32) -> Option<Pair> {
        let g = self.group[k];
        let (p, lx) = self.handle_of_rank(g, x)?;
        let part = self.part(p);
        let ly = if part.is_t() {
            self.skel(p).local_of_rank(y)?
        } else {
            let c = part.c.as_deref()?;
            if y < c.rank_begin + c.k {
                y - c.rank_begin
            } else {
                let ty = self.skel(part.tpart).local_of_rank(y)?;
                c.k + self
                    .skel(part.tpart)
                    .boundary_of(part.cell as usize)
                    .binary_search(&ty)
                    .ok()? as u32
            }
        };
        let a = part.find_arc(lx, ly)?;
        part.w.get(k).and_then(|w| w.get(a as usize)).copied()
    }

    /// Unpacks the last distance query into global edge ids (tests).
    pub fn last_path(&mut self, k: usize) -> Result<Vec<(u32, bool)>, CellError> {
        let n = self.unpack(k)?;
        Ok(self.path_edges(n).collect())
    }
}

impl From<RouteError> for CellError {
    fn from(e: RouteError) -> Self {
        CellError::Route(e)
    }
}

/// The polyline buffer's least size, in points (once a route was written).
pub const POLY_MIN: usize = 16384;

/// The polyline being written, growing its buffer (to twice its size, at
/// least [`POLY_MIN`] points) when it is full.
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

/// Sets the arcs of a part from its edges for metric slot `s` (the best
/// edge per arc and direction, lowest global id on ties, as the monolithic
/// customisation).
fn init_from_edges(
    e: &Edges,
    s: usize,
    id: &[u32],
    len: &[u32],
    w: &mut [Pair],
    how: &mut [[How; 2]],
) -> Result<(), Error> {
    // The profile's weights decoded once (`w + 1`, 0 closed), for the
    // length metric the lengths where open.
    let mut ws = Vec::new();
    if s < e.w.len() {
        e.w[s].decode_into(&mut ws)?;
    }
    for i in 0..e.count() {
        let a = e.arc[i];
        if a == INVALID {
            continue;
        }
        let low = e.flags[i] & E_SOURCE_LOW != 0;
        for fwd in [true, false] {
            let wt = if s < e.w.len() {
                ws[2 * i + if fwd { 0 } else { 1 }].wrapping_sub(1)
            } else {
                e.weight(s, i, fwd, len[i])
            };
            // Forward along the edge runs up the arc when the source is low.
            let d = if fwd == low { 0 } else { 1 };
            let cur = w[a as usize][d];
            if wt < cur
                || (wt == cur && wt != INF && id[i] < id[(how[a as usize][d] & !EDGE) as usize])
            {
                w[a as usize][d] = wt;
                how[a as usize][d] = EDGE | i as u32;
            }
        }
    }
    Ok(())
}

/// Customises a cell alone for metric `k` (slot `s` of its group): its arcs
/// and contributions.
fn customize_cell(p: &mut Part, k: usize, s: usize) -> Result<(), Error> {
    let n_arcs = p.topo.own_arcs + p.topo.contrib_head.len();
    if p.w[k].len() != n_arcs {
        p.w[k] = vec![[INF; 2]; n_arcs];
        p.how[k] = vec![[NO_HOW; 2]; n_arcs];
    }
    let c = p.c.as_deref().expect("cell");
    let (mut w, mut how) = (core::mem::take(&mut p.w[k]), core::mem::take(&mut p.how[k]));
    w.fill([INF; 2]);
    how.fill([NO_HOW; 2]);
    if let Err(e) = init_from_edges(&c.edges, s, &p.edge_id, &p.edge_len, &mut w, &mut how) {
        p.w[k] = w;
        p.how[k] = how;
        return Err(e);
    }
    let nodes = p.topo.first.len() as u32 - 1;
    let up = Up {
        first_out: &p.topo.first,
        head: &c.up_head,
        head_extra: &p.topo.contrib_head,
        own_arcs: p.topo.own_arcs,
        down_first_out: &p.topo.down_first,
        down_tail: &p.topo.down_tail,
        down_arc: &p.topo.down_arc,
    };
    let r = relax::<false>(&up, 0..nodes, 0, &mut w, &mut how, &mut p.node_arc, |z| z);
    p.w[k] = w;
    p.how[k] = how;
    r?;
    p.customized[k] = true;
    Ok(())
}
