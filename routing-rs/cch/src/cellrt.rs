//! Routing on a cell pack ([`crate::cells`]): the skeleton T and any set of
//! loaded cells, with decomposed customisation, queries that touch only
//! loaded parts, and path unpacking that reports the cell it needs.
//!
//! # Parts and handles
//!
//! Part 0 is T, part `c + 1` is cell `c`. A vertex is named by a handle
//! `(part, local)`: a T-local id, or a cell vertex `0..k`. A cell's arcs
//! that go up to its boundary vertex `i` have the local head `k + i`; the
//! query follows them into T (`boundary[i]`).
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
//!    contributions of all cells (`ext:<metric>`), then the contributions of
//!    the loaded cells, then its own lower triangles in rank order.
//!
//! Ties are broken as in the monolithic customisation (original edge with
//! the lowest id, then the middle vertex of lowest rank), so with every cell
//! loaded the weights, and the unpacked paths, are those of the monolithic
//! CCH. In strict mode (no defaults) an unloaded cell contributes nothing:
//! the result is the customisation of the graph without the edges incident
//! to the vertices of unloaded cells, exactly (those edges are the only
//! source of the cell's arcs and contributions).
//!
//! Customising metric `k` after loading a cell recomputes only that cell
//! (the others keep their arcs, which depend on nothing outside them) and T.
//!
//! # Memory
//!
//! Loading a part allocates its derived arrays (down index, contribution
//! arcs, query scratch, snapping tree) and grows the path, polyline and
//! unpacking buffers to cover every loaded part; the first customisation of
//! a metric on a part allocates its weights (16 bytes per arc). Snapping and
//! routing allocate nothing.

use crate::cells::{Cell, E_SOURCE_LOW, Edges, Manifest, Skeleton, defaults_from_bytes, hash64};
use crate::customize::{EDGE, How, NO_HOW, Pair, Up, is_mid, relax};
use crate::route::{Kind, Route, RouteError, part};
use crate::snap::{Segments, Snap, SnapTree};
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
    _buf: Box<[u64]>,
}

impl<T> Owned<T> {
    /// Parses `len` bytes of `buf` with `parse`.
    pub(crate) fn new(buf: Box<[u64]>, len: usize, parse: impl FnOnce(&'static [u8]) -> Result<T, Error>) -> Result<Self, Error> {
        if len > buf.len() * 8 {
            return Err(Error::Truncated);
        }
        // SAFETY: the bytes are the heap allocation of `buf`, which is never
        // mutated, reallocated or freed while `value` exists: both live in
        // this struct, `buf` is private and dropped after `value`. Moving
        // the struct moves the box pointer, not the heap bytes. The
        // `'static` lifetime never escapes: `value` is only reachable
        // through `&self`/`&mut self` borrows of this struct.
        let bytes: &'static [u8] = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
        Ok(Owned { value: parse(bytes)?, _buf: buf })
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
    tree: SnapTree,
    seg_edge: Vec<u32>,
    bytes: usize,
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
        self.up_head()[r].binary_search(&hi).ok().map(|i| (start + i) as u32)
    }
}

/// The part's segments as the snapping tree sees them.
struct PartSegs<'p> {
    e: &'p Edges<'static>,
    seg_edge: &'p [u32],
}

impl Segments for PartSegs<'_> {
    fn count(&self) -> usize {
        self.e.snap_seg.len()
    }
    fn first_point(&self, i: usize) -> u32 {
        self.e.snap_seg[i]
    }
    fn xy(&self, p: u32) -> (f64, f64) {
        self.e.point_xy(p)
    }
    fn edge(&self, i: usize) -> u32 {
        self.seg_edge[i]
    }
    fn mask(&self, i: usize) -> u32 {
        self.e.mask[self.seg_edge[i] as usize]
    }
    fn tie(&self, i: usize) -> u32 {
        let e = self.seg_edge[i] as usize;
        self.e.point[e] + (self.e.snap_seg[i] - self.e.shape_first[e])
    }
}

/// Builds the derived topology of a part. `boundary` maps boundary handles
/// to T-local ids (empty for T); `t` is the skeleton (for cells).
fn build_topo(first_out: &[u32], head: &[u32], nb: usize, boundary: &[u32], t: Option<&Skeleton>) -> Result<Topo, Error> {
    let k = first_out.len() - 1;
    let own_arcs = head.len();
    // Contribution arcs: pairs of boundary heads of each own vertex.
    let mut pairs: Vec<(u32, u32)> = Vec::new();
    if let Some(t) = t {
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
        let _ = t;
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
            let ta = t.up_head[r].binary_search(&v).map_err(|_| Error::Invalid("boundary pair without a T arc (not chordal)"))?;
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
    let parent = (0..k).map(|x| if first_out[x] < first_out[x + 1] { head[first_out[x] as usize] } else { INVALID }).collect();
    Ok(Topo { k: k as u32, first, own_arcs, contrib_head, contrib_tarc, down_first, down_tail, down_arc, parent })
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
        let (lo, hi) = if e.flags[i] & E_SOURCE_LOW != 0 { (s, t) } else { (t, s) };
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
    /// Part of the edge.
    pub part: u32,
    /// Snap (edge and segment local to the part; `tie` is the global segment id).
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
    /// The nearest road may be in this unloaded cell.
    NeedCell(u32),
}

/// Why an operation on a cell pack failed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CellError {
    /// As for the monolithic router.
    Route(RouteError),
    /// The skeleton is not loaded.
    NoSkeleton,
    /// Unpacking needs this unloaded cell (hybrid mode).
    NeedCell(u32),
}

/// The routing state over a cell pack.
pub struct CellRouter {
    mf: Owned<Manifest<'static>>,
    parts: Vec<Option<Part>>,
    /// Per metric: its defaults (hybrid mode), if loaded.
    defaults: Vec<Option<Owned<alloc::borrow::Cow<'static, [u32]>>>>,
    metrics: usize,
    hybrid: bool,
    /// Cells customised by the last [`CellRouter::customize`].
    pub last_customized_cells: u32,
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
    /// Tree nodes visited by the last query.
    pub visited: u32,
}

const NO_HANDLE: Handle = (INVALID, INVALID);
const TAG: u32 = 1 << 31;

impl CellRouter {
    /// Opens a manifest (in an 8-aligned buffer of `len` bytes).
    pub fn new(buf: Box<[u64]>, len: usize) -> Result<Self, Error> {
        let mf = Owned::new(buf, len, Manifest::from_bytes)?;
        let m = mf.cells();
        let metrics = mf.profiles.len() + 1;
        let mut r = CellRouter {
            parts: (0..m + 1).map(|_| None).collect(),
            defaults: (0..metrics).map(|_| None).collect(),
            metrics,
            hybrid: false,
            last_customized_cells: 0,
            endpoints: [None, None],
            last: (NO_HANDLE, NO_HANDLE),
            meet: NO_HANDLE,
            dist: INF,
            walk_cell: [INVALID; 2],
            stack: Vec::new(),
            top: Vec::new(),
            path: Vec::new(),
            polyline: Vec::new(),
            visited: 0,
            mf,
        };
        r.resize_buffers();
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

    /// Whether part `p` is loaded (parts after the cells: the defaults of
    /// each metric).
    pub fn is_loaded(&self, p: usize) -> bool {
        match self.parts.get(p) {
            Some(x) => x.is_some(),
            None => self.defaults.get(p - self.parts.len()).is_some_and(|d| d.is_some()),
        }
    }

    /// Number of loaded cells.
    pub fn loaded_cells(&self) -> usize {
        self.parts[1..].iter().filter(|p| p.is_some()).count()
    }

    /// Bytes held by loaded parts (buffers and derived arrays, estimate).
    pub fn bytes(&self) -> usize {
        let parts: usize = self.parts.iter().flatten().map(|p| p.bytes + p.w.iter().map(|w| 16 * w.len()).sum::<usize>()).sum::<usize>()
            + self.defaults.iter().flatten().map(|d| 4 * d.len()).sum::<usize>();
        parts + 16 * (self.stack.capacity() + self.top.capacity()) + 12 * self.path.capacity() + 4 * self.polyline.capacity()
    }

    /// Selects the hybrid mode (default contributions of unloaded cells),
    /// when the skeleton has them; the strict mode otherwise.
    pub fn set_hybrid(&mut self, on: bool) -> Result<(), Error> {
        if on && self.mf.sizes[crate::cells::SIZE_HYBRID] != 1 {
            return Err(Error::MissingSection("ext:<metric>"));
        }
        if self.hybrid != on {
            self.hybrid = on;
            self.reset();
            self.invalidate_t();
        }
        Ok(())
    }

    /// Whether the hybrid mode is on.
    pub fn hybrid(&self) -> bool {
        self.hybrid
    }

    /// Forgets T's customisation and the endpoints. The query scratch must
    /// have been cleared ([`CellRouter::reset`]) while the parts it touched
    /// were still loaded.
    fn invalidate_t(&mut self) {
        if let Some(t) = &mut self.parts[0] {
            t.customized.iter_mut().for_each(|c| *c = false);
        }
        self.last = (NO_HANDLE, NO_HANDLE);
        self.meet = NO_HANDLE;
    }

    /// Forgets the endpoints on part `p` (all of them for T): its data
    /// changes. Endpoints elsewhere stay valid (their part is unchanged, and
    /// a snap succeeds only when no unloaded cell may hold a nearer road).
    fn drop_endpoints(&mut self, p: usize) {
        for e in self.endpoints.iter_mut() {
            if e.is_some_and(|e| p == 0 || e.part as usize == p) {
                *e = None;
            }
        }
    }

    fn t(&self) -> &Skeleton<'static> {
        self.parts[0].as_ref().and_then(|p| p.t.as_deref()).expect("skeleton loaded")
    }

    /// Loads part `p` (0: the skeleton, `c + 1`: cell `c`) from `len` bytes of
    /// `buf`, checking its hash and structure. Replaces a loaded one.
    /// Cells need the skeleton.
    pub fn load(&mut self, p: usize, buf: Box<[u64]>, len: usize) -> Result<(), Error> {
        let m = self.mf.cells();
        if p >= self.mf.chunks() {
            return Err(Error::Invalid("no such part"));
        }
        let (b, e) = self.mf.range(p);
        if e - b != len as u64 {
            return Err(Error::Invalid("chunk length differs from the manifest"));
        }
        if len > buf.len() * 8 {
            return Err(Error::Truncated);
        }
        // SAFETY: `len <= 8 * buf.len()` bytes of a live allocation.
        let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
        if hash64(bytes) != self.mf.hash(p) {
            return Err(Error::Invalid("chunk hash differs from the manifest"));
        }
        let metrics = self.metrics;
        self.reset();
        if p > m {
            if self.parts[0].is_none() {
                return Err(Error::Invalid("load the skeleton first"));
            }
            let mf: &Manifest = &self.mf;
            let d = Owned::new(buf, len, |b| defaults_from_bytes(b, mf))?;
            self.defaults[p - m - 1] = Some(d);
            self.invalidate_t();
            return Ok(());
        }
        let part = if p == 0 {
            self.defaults.iter_mut().for_each(|d| *d = None);
            self.parts.iter_mut().for_each(|x| *x = None);
            let mf: &Manifest = &self.mf;
            let t = Owned::new(buf, len, |b| Skeleton::from_bytes(b, mf))?;
            check_edge_arcs(&t.edges, &t.up_first_out, &t.up_head)?;
            let topo = build_topo(&t.up_first_out, &t.up_head, 0, &[], None)?;
            let n = t.node_count();
            let seg_edge = t.edges.segment_edges()?;
            let tree = SnapTree::new(&PartSegs { e: &t.edges, seg_edge: &seg_edge });
            Part {
                topo,
                w: vec![Vec::new(); metrics],
                how: vec![Vec::new(); metrics],
                customized: vec![false; metrics],
                node_arc: vec![INVALID; n],
                fwd: vec![INF; n],
                bwd: vec![INF; n],
                fwd_pred: vec![INVALID; n],
                bwd_pred: vec![INVALID; n],
                bytes: len + 24 * n + 12 * t.up_head.len() + tree.bytes() + 4 * seg_edge.len(),
                tree,
                seg_edge,
                t: Some(t),
                c: None,
            }
        } else {
            if self.parts[0].is_none() {
                return Err(Error::Invalid("load the skeleton first"));
            }
            let mf: &Manifest = &self.mf;
            let t = self.parts[0].as_ref().and_then(|x| x.t.as_deref()).expect("skeleton");
            let c = Owned::new(buf, len, |b| Cell::from_bytes(b, p - 1, mf, t))?;
            check_edge_arcs(&c.edges, &c.up_first_out, &c.up_head)?;
            let boundary = t.boundary_of(p - 1);
            let topo = build_topo(&c.up_first_out, &c.up_head, c.b as usize, boundary, Some(t))?;
            let (k, nb) = (c.k as usize, c.b as usize);
            let seg_edge = c.edges.segment_edges()?;
            let tree = SnapTree::new(&PartSegs { e: &c.edges, seg_edge: &seg_edge });
            Part {
                w: vec![Vec::new(); metrics],
                how: vec![Vec::new(); metrics],
                customized: vec![false; metrics],
                node_arc: vec![INVALID; k + nb],
                fwd: vec![INF; k],
                bwd: vec![INF; k],
                fwd_pred: vec![INVALID; k],
                bwd_pred: vec![INVALID; k],
                bytes: len + 24 * k + 4 * nb + 12 * c.up_head.len() + 8 * topo.contrib_head.len() + tree.bytes() + 4 * seg_edge.len(),
                topo,
                tree,
                seg_edge,
                t: None,
                c: Some(c),
            }
        };
        self.parts[p] = Some(part);
        self.drop_endpoints(p);
        self.invalidate_t();
        self.resize_buffers();
        Ok(())
    }

    /// Unloads part `p` (the skeleton unloads everything).
    pub fn unload(&mut self, p: usize) -> Result<(), Error> {
        if p >= self.mf.chunks() {
            return Err(Error::Invalid("no such part"));
        }
        self.reset();
        if p >= self.parts.len() {
            self.defaults[p - self.parts.len()] = None;
            self.invalidate_t();
            return Ok(());
        }
        if p == 0 {
            self.parts.iter_mut().for_each(|x| *x = None);
            self.defaults.iter_mut().for_each(|d| *d = None);
        } else {
            self.parts[p] = None;
        }
        self.drop_endpoints(p);
        self.invalidate_t();
        Ok(())
    }

    /// Grows the path, polyline and unpacking buffers to cover the loaded
    /// parts (never shrinks them).
    fn resize_buffers(&mut self) {
        let (mut nodes, mut edges, mut points) = (0usize, 0usize, 0usize);
        for p in self.parts.iter().flatten() {
            nodes += p.fwd.len();
            edges += p.edges().count();
            points += p.edges().shape_xy.len() / 2;
        }
        let max_points = self.mf.sizes[crate::cells::SIZE_MAX_EDGE_POINTS] as usize;
        let grow = |v: &mut Vec<Step>, cap: usize| {
            if v.capacity() < cap {
                v.reserve_exact(cap - v.len());
            }
        };
        grow(&mut self.stack, nodes + 2);
        grow(&mut self.top, 2 * nodes + 2);
        if self.path.len() < edges + 1 {
            self.path.resize(edges + 1, PathEdge::default());
        }
        let poly = 2 * (points + 2 * max_points + 4);
        if self.polyline.len() < poly {
            self.polyline.resize(poly, 0.0);
        }
    }

    /// The polyline buffer (`x, y`). Its address changes only when a part
    /// is loaded.
    pub fn polyline(&self) -> &[f32] {
        &self.polyline
    }

    /// Polyline capacity in points.
    pub fn polyline_capacity(&self) -> usize {
        self.polyline.len() / 2
    }

    // ---- Customisation ----

    /// Customises metric `k` on every loaded cell that needs it, then T.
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
        if self.parts[0].is_none() {
            return Err(CellError::NoSkeleton);
        }
        let mut count = 0;
        for p in 1..self.parts.len() {
            if let Some(part) = &mut self.parts[p]
                && !part.customized[k]
            {
                customize_cell(part, k).map_err(|_| CellError::Route(RouteError::Inconsistent))?;
                count += 1;
            }
        }
        self.last_customized_cells = count;
        if count > 0
            && let Some(t) = &mut self.parts[0]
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
        if self.parts[0].is_none() {
            return Err(CellError::NoSkeleton);
        }
        if !self.parts[0].as_ref().is_some_and(|t| t.customized[k]) {
            self.customize_t(k).map_err(|_| CellError::Route(RouteError::Inconsistent))?;
        }
        // Routes and unpacking state refer to the old weights.
        self.reset();
        Ok(())
    }

    /// Forgets the customisation of metric `k` on part `p` (benchmarks:
    /// the next [`CellRouter::customize`] redoes it, and T).
    pub fn forget(&mut self, p: usize, k: usize) {
        if let Some(Some(part)) = self.parts.get_mut(p)
            && k < part.customized.len()
        {
            part.customized[k] = false;
        }
        if let Some(t) = &mut self.parts[0]
            && k < t.customized.len()
        {
            t.customized[k] = false;
        }
    }

    /// Whether metric `k` is customised for the loaded parts.
    pub fn is_customized(&self, k: usize) -> bool {
        k < self.metrics && self.parts.iter().flatten().all(|p| p.customized[k])
    }

    fn customize_t(&mut self, k: usize) -> Result<(), Error> {
        let (tpart, cells) = self.parts.split_first_mut().expect("parts");
        let tp = tpart.as_mut().expect("skeleton");
        let a = tp.topo.own_arcs;
        if tp.w[k].len() != a {
            tp.w[k] = vec![[INF; 2]; a];
            tp.how[k] = vec![[NO_HOW; 2]; a];
        }
        let (w, how) = (&mut tp.w[k], &mut tp.how[k]);
        w.fill([INF; 2]);
        how.fill([NO_HOW; 2]);
        let t: &Skeleton = tp.t.as_deref().expect("skeleton");
        init_from_edges(&t.edges, k, w, how);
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
                    offer(&mut w[i][0], &mut how[i][0], e[0], e[2]);
                }
                if e[3] != INVALID {
                    offer(&mut w[i][1], &mut how[i][1], e[1], e[3]);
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
                        offer(&mut w[ta as usize][d], &mut how[ta as usize][d], pw[d], c.rank_begin + ph[d]);
                    }
                }
            }
        }
        let n = t.node_count() as u32;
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
        relax::<true>(&up, 0..n, 0, &mut tp.w[k], &mut tp.how[k], &mut tp.node_arc, |z| rank[z as usize])?;
        tp.customized[k] = true;
        Ok(())
    }

    // ---- Queries ----

    fn part(&self, p: u32) -> &Part {
        self.parts[p as usize].as_ref().expect("loaded part")
    }

    fn rank_of(&self, h: Handle) -> u32 {
        if h.0 == 0 { self.t().rank[h.1 as usize] } else { self.part(h.0).c.as_ref().expect("cell").rank_begin + h.1 }
    }

    /// The vertex of local handle `x` of part `p` (boundary handles go to T).
    fn resolve(&self, p: u32, x: u32) -> Handle {
        if p == 0 {
            return (0, x);
        }
        let k = self.part(p).topo.k;
        if x < k { (p, x) } else { (0, self.t().boundary_of(p as usize - 1)[(x - k) as usize]) }
    }

    fn parent(&self, h: Handle) -> Handle {
        let par = self.part(h.0).topo.parent[h.1 as usize];
        if par == INVALID { NO_HANDLE } else { self.resolve(h.0, par) }
    }

    fn scratch(&mut self, h: Handle) -> (&mut u32, &mut u32, &mut u32, &mut u32) {
        let p = self.parts[h.0 as usize].as_mut().expect("loaded part");
        let i = h.1 as usize;
        // Four distinct vectors.
        let (f, b, fp, bp) = (&mut p.fwd[i], &mut p.bwd[i], &mut p.fwd_pred[i], &mut p.bwd_pred[i]);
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
            if d == 0 { p.fwd[x.1 as usize] } else { p.bwd[x.1 as usize] }
        };
        if dx >= best {
            return;
        }
        let walk = self.walk_cell[d];
        let parts = &mut self.parts;
        let (tpart, cells) = parts.split_first_mut().expect("parts");
        // Every slice is taken once, before the loop: the stores into the
        // distance arrays would otherwise make the compiler reload the
        // vectors' pointers at each arc.
        if x.0 == 0 {
            let tp = tpart.as_mut().expect("skeleton");
            let head: &[u32] = &tp.t.as_deref().expect("skeleton").up_head;
            let w: &[Pair] = &tp.w[k];
            let arcs = tp.topo.first[x.1 as usize] as usize..tp.topo.first[x.1 as usize + 1] as usize;
            let (dist, pred) = if d == 0 { (&mut tp.fwd[..], &mut tp.fwd_pred[..]) } else { (&mut tp.bwd[..], &mut tp.bwd_pred[..]) };
            for a in arcs {
                let y = head[a] as usize;
                let nd = dx.saturating_add(w[a][d]);
                if nd < dist[y] {
                    dist[y] = nd;
                    pred[y] = a as u32;
                }
            }
        } else {
            let tp = tpart.as_mut().expect("skeleton");
            let cp = cells[x.0 as usize - 1].as_mut().expect("cell");
            let head: &[u32] = &cp.c.as_deref().expect("cell").up_head;
            let w: &[Pair] = &cp.w[k];
            let boundary = tp.t.as_deref().expect("skeleton").boundary_of(x.0 as usize - 1);
            let kk = cp.topo.k;
            let tag = if walk == x.0 { TAG } else { INVALID };
            let arcs = cp.topo.first[x.1 as usize] as usize..cp.topo.first[x.1 as usize + 1] as usize;
            let (dist, pred) = if d == 0 { (&mut cp.fwd[..], &mut cp.fwd_pred[..]) } else { (&mut cp.bwd[..], &mut cp.bwd_pred[..]) };
            let (tdist, tpred) = if d == 0 { (&mut tp.fwd[..], &mut tp.fwd_pred[..]) } else { (&mut tp.bwd[..], &mut tp.bwd_pred[..]) };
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
        if d == 0 { p.fwd[h.1 as usize] } else { p.bwd[h.1 as usize] }
    }

    /// Shortest-path distance between two vertices of loaded parts under
    /// metric `k` (customised), [`INF`] if none in the loaded parts (strict)
    /// or in the whole graph (hybrid).
    pub fn distance(&mut self, k: usize, s: Handle, t: Handle) -> u32 {
        self.reset();
        self.visited = 0;
        self.last = (s, t);
        self.walk_cell = [if s.0 == 0 { INVALID } else { s.0 }, if t.0 == 0 { INVALID } else { t.0 }];
        *self.scratch(s).0 = 0;
        *self.scratch(t).1 = 0;
        let (mut x, mut y) = (s, t);
        let mut best = INF;
        let mut meet = NO_HANDLE;
        while x != NO_HANDLE || y != NO_HANDLE {
            self.visited += 1;
            let rx = if x == NO_HANDLE { u32::MAX } else { self.rank_of(x) };
            let ry = if y == NO_HANDLE { u32::MAX } else { self.rank_of(y) };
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
        let overflow = CellError::Route(RouteError::Overflow);
        fn push(v: &mut Vec<Step>, s: Step) -> Result<(), CellError> {
            if v.len() == v.capacity() {
                return Err(CellError::Route(RouteError::Overflow));
            }
            v.push(s);
            Ok(())
        }
        let mut top = core::mem::take(&mut self.top);
        top.clear();
        for d in 0..2 {
            let start = if d == 0 { self.last.0 } else { self.last.1 };
            let first = top.len();
            let mut v = self.meet;
            while v != start {
                let p = self.part(v.0);
                let pred = if d == 0 { p.fwd_pred[v.1 as usize] } else { p.bwd_pred[v.1 as usize] };
                if pred == INVALID {
                    self.top = top;
                    return Err(inconsistent);
                }
                let (part, arc) = if pred & TAG != 0 { (self.walk_cell[d], pred & !TAG) } else { (v.0, pred) };
                if part == INVALID {
                    self.top = top;
                    return Err(inconsistent);
                }
                let pp = self.part(part);
                let lo = pp.arc_tail(arc);
                let hi = pp.up_head()[arc as usize];
                push(&mut top, Step { part, arc, lo, hi, up: d == 0 })?;
                v = (part, lo);
            }
            if d == 0 {
                top[first..].reverse();
            }
        }
        let mut n = 0usize;
        let mut stack = core::mem::take(&mut self.stack);
        let mut result = Ok(());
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
                    if n == self.path.len() {
                        result = Err(overflow);
                        break 'top;
                    }
                    self.path[n] = PathEdge { part: st.part, edge: e, along };
                    n += 1;
                    continue;
                }
                // The middle vertex, its part, and the two arcs from it.
                let (zp, z, lo, hi) = if st.part != 0 {
                    (st.part, h, st.lo, st.hi)
                } else {
                    match self.mf.cell_of_rank(h) {
                        Some(c) => {
                            let cp = c as u32 + 1;
                            if !self.is_loaded(cp as usize) {
                                result = Err(CellError::NeedCell(c as u32));
                                break 'top;
                            }
                            let ccell = self.part(cp).c.as_deref().expect("cell");
                            let b = self.t().boundary_of(c);
                            let (Ok(bl), Ok(bh)) = (b.binary_search(&st.lo), b.binary_search(&st.hi)) else {
                                result = Err(inconsistent);
                                break 'top;
                            };
                            (cp, h - ccell.rank_begin, ccell.k + bl as u32, ccell.k + bh as u32)
                        }
                        None => match self.t().local_of_rank(h) {
                            Some(z) => (0, z, st.lo, st.hi),
                            None => {
                                result = Err(inconsistent);
                                break 'top;
                            }
                        },
                    }
                };
                let zpart = self.part(zp);
                let (Some(z_lo), Some(z_hi)) = (zpart.find_arc(z, lo), zpart.find_arc(z, hi)) else {
                    result = Err(inconsistent);
                    break 'top;
                };
                let s1 = Step { part: zp, arc: z_hi, lo: z, hi, up: true };
                let s2 = Step { part: zp, arc: z_lo, lo: z, hi: lo, up: false };
                let s3 = Step { part: zp, arc: z_lo, lo: z, hi: lo, up: true };
                let s4 = Step { part: zp, arc: z_hi, lo: z, hi, up: false };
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
        result.map(|_| n)
    }

    // ---- Snapping and routing ----

    fn fraction(e: &Edges, edge: u32, seg: u32, t: f64) -> f64 {
        let (mut before, mut at, mut total) = (0.0, 0.0, 0.0);
        let r = e.points(edge);
        for k in r.start..r.end - 1 {
            let (ax, ay) = e.point_xy(k);
            let (bx, by) = e.point_xy(k + 1);
            let l = ((bx - ax) * (bx - ax) + (by - ay) * (by - ay)).sqrt();
            if k < seg {
                before += l;
            } else if k == seg {
                at = before + t * l;
            }
            total += l;
        }
        if total > 0.0 { (at / total).clamp(0.0, 1.0) } else { 0.0 }
    }

    /// Snaps `(x, y)` for metric `k` into `slot`. When an unloaded cell may
    /// hold a nearer road, returns [`SnapResult::NeedCell`] (the nearest such
    /// cell) and leaves the slot empty.
    pub fn snap(&mut self, slot: usize, k: usize, x: f64, y: f64, max_dist: f64) -> Result<SnapResult, CellError> {
        if slot > 1 {
            return Err(CellError::Route(RouteError::NoSnap));
        }
        if k >= self.metrics {
            return Err(CellError::Route(RouteError::BadMetric));
        }
        if self.parts[0].is_none() {
            return Err(CellError::NoSkeleton);
        }
        self.endpoints[slot] = None;
        if !(x.is_finite() && y.is_finite()) {
            return Ok(SnapResult::None);
        }
        let max_d2 = if max_dist.is_finite() { max_dist * max_dist } else { f64::INFINITY };
        let mut best: Option<Snap> = None;
        let mut best_part = INVALID;
        for p in 0..self.parts.len() {
            let Some(part) = &mut self.parts[p] else { continue };
            let segs = PartSegs {
                e: match (&part.t, &part.c) {
                    (Some(t), _) => &t.edges,
                    (_, Some(c)) => &c.edges,
                    _ => unreachable!(),
                },
                seg_edge: &part.seg_edge,
            };
            let before = best.map(|s| (s.d2.to_bits(), s.tie));
            best = part.tree.nearest_from(&segs, k, x, y, max_d2, best);
            if best.map(|s| (s.d2.to_bits(), s.tie)) != before {
                best_part = p as u32;
            }
        }
        // An unloaded cell whose box is as near may hold a nearer segment.
        let bound = best.map_or(max_d2, |b| b.d2.min(max_d2));
        let mut need: Option<(f64, u32)> = None;
        for c in 0..self.mf.cells() {
            if self.is_loaded(c + 1) || self.mf.cell_mask[c] & (1 << k) == 0 {
                continue;
            }
            let b = &self.mf.cell_bbox[4 * c..4 * c + 4];
            if b[0] > b[2] {
                continue;
            }
            let dx = (b[0] as f64 - x).max(0.0).max(x - b[2] as f64);
            let dy = (b[1] as f64 - y).max(0.0).max(y - b[3] as f64);
            let d2 = dx * dx + dy * dy;
            if d2 <= bound * (1.0 + 1e-9) + 1e-12 && need.is_none_or(|(nd, _)| d2 < nd) {
                need = Some((d2, c as u32));
            }
        }
        if let Some((_, c)) = need {
            return Ok(SnapResult::NeedCell(c));
        }
        let Some(snap) = best else { return Ok(SnapResult::None) };
        let e = self.part(best_part).edges();
        let frac = Self::fraction(e, snap.edge, snap.seg, snap.t);
        self.endpoints[slot] = Some(CEndpoint { qx: x, qy: y, metric: k as u32, part: best_part, snap, frac });
        Ok(SnapResult::Found)
    }

    /// The global edge id, segment id and end ranks of a snapped endpoint.
    pub fn endpoint_ids(&self, e: &CEndpoint) -> (u32, u32, u32, u32) {
        let edges = self.part(e.part).edges();
        let i = e.snap.edge as usize;
        let (s, t) = (self.resolve(e.part, edges.end[2 * i]), self.resolve(e.part, edges.end[2 * i + 1]));
        (edges.id[i], e.snap.tie, self.rank_of(s), self.rank_of(t))
    }

    /// Routes from slot 0 to slot 1 with metric `k` (as
    /// [`crate::route::Router::route`]).
    pub fn route(&mut self, k: usize, with_path: bool) -> Result<Route, CellError> {
        if k >= self.metrics {
            return Err(CellError::Route(RouteError::BadMetric));
        }
        if !self.is_customized(k) || self.parts[0].is_none() {
            return Err(CellError::Route(RouteError::NotCustomized));
        }
        let (Some(s), Some(t)) = (self.endpoints[0], self.endpoints[1]) else {
            return Err(CellError::Route(RouteError::NoSnap));
        };
        // Endpoints refer to loaded parts (snapped since the last load).
        if !self.is_loaded(s.part as usize) || !self.is_loaded(t.part as usize) {
            return Err(CellError::Route(RouteError::NoSnap));
        }
        let (es, et) = (s.snap.edge as usize, t.snap.edge as usize);
        let (ps, pt) = (self.part(s.part).edges(), self.part(t.part).edges());
        let (sf, sb) = (ps.weight(k, es, true), ps.weight(k, es, false));
        let (tf, tb) = (pt.weight(k, et, true), pt.weight(k, et, false));
        let (su, sv) = (self.resolve(s.part, ps.end[2 * es]), self.resolve(s.part, ps.end[2 * es + 1]));
        let (tu, tv) = (self.resolve(t.part, pt.end[2 * et]), self.resolve(t.part, pt.end[2 * et + 1]));
        let same = s.part == t.part && es == et;
        let mut best = (u64::from(INF), 0usize, 0usize);
        let mut route = Route::default();
        if same {
            let c = if t.frac >= s.frac { part(sf, t.frac - s.frac) } else { INF };
            let c2 = if t.frac <= s.frac { part(sb, s.frac - t.frac) } else { INF };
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
            return Ok(Route { kind: Kind::None, ..route });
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
        let mut out = Poly { buf: &mut buf, n: 0 };
        let r = self.write_polyline(&mut out, &s, &t, route.kind, best.1, best.2, route.arcs as usize);
        route.points = out.n as u32;
        self.polyline = buf;
        route.length_dm = r?.min(u64::from(INF - 1)) as u32;
        Ok(route)
    }

    /// Writes the polyline of a route and returns its length (dm).
    #[allow(clippy::too_many_arguments)]
    fn write_polyline(&self, out: &mut Poly, s: &CEndpoint, t: &CEndpoint, kind: Kind, exit: usize, entry: usize, arcs: usize) -> Result<u64, CellError> {
        let ps = self.part(s.part).edges();
        let pt = self.part(t.part).edges();
        let (es, et) = (s.snap.edge as usize, t.snap.edge as usize);
        let len = |e: &Edges, i: usize, x: f64| u64::from(part(e.len[i], x));
        let mut length;
        out.push(s.snap.x, s.snap.y)?;
        if kind == Kind::Direct {
            length = len(ps, es, (t.frac - s.frac).abs());
            if exit == 0 {
                for p in s.snap.seg + 1..=t.snap.seg {
                    out.point(ps, p)?;
                }
            } else {
                let mut p = s.snap.seg;
                while p > t.snap.seg {
                    out.point(ps, p)?;
                    p -= 1;
                }
            }
            out.push(t.snap.x, t.snap.y)?;
            return Ok(length);
        }
        let rs = ps.points(es as u32);
        if exit == 0 {
            length = len(ps, es, 1.0 - s.frac);
            for p in s.snap.seg + 1..rs.end {
                out.point(ps, p)?;
            }
        } else {
            length = len(ps, es, s.frac);
            let mut p = s.snap.seg + 1;
            while p > rs.start {
                p -= 1;
                out.point(ps, p)?;
            }
        }
        for pe in &self.path[..arcs] {
            let e = self.part(pe.part).edges();
            length += u64::from(e.len[pe.edge as usize]);
            let r = e.points(pe.edge);
            if pe.along {
                for p in r.start + 1..r.end {
                    out.point(e, p)?;
                }
            } else {
                let mut p = r.end - 1;
                while p > r.start {
                    p -= 1;
                    out.point(e, p)?;
                }
            }
        }
        let rt = pt.points(et as u32);
        if entry == 0 {
            length += len(pt, et, t.frac);
            for p in rt.start + 1..=t.snap.seg {
                out.point(pt, p)?;
            }
        } else {
            length += len(pt, et, 1.0 - t.frac);
            let mut p = rt.end - 1;
            while p > t.snap.seg + 1 {
                p -= 1;
                out.point(pt, p)?;
            }
        }
        out.push(t.snap.x, t.snap.y)?;
        Ok(length)
    }

    /// The edges of the last unpacked path: (global edge id, along its shape).
    pub fn path_edges(&self, n: usize) -> impl Iterator<Item = (u32, bool)> + '_ {
        self.path[..n].iter().map(|pe| (self.part(pe.part).edges().id[pe.edge as usize], pe.along))
    }

    /// The global rank of every vertex of part `p` (tests).
    pub fn ranks_of_part(&self, p: usize) -> Vec<u32> {
        let part = self.part(p as u32);
        (0..part.topo.k).map(|x| self.rank_of((p as u32, x))).collect()
    }

    /// The vertex handle of a global rank, if its part is loaded (tests).
    pub fn handle_of_rank(&self, r: u32) -> Option<Handle> {
        match self.mf.cell_of_rank(r) {
            Some(c) => self.is_loaded(c + 1).then(|| (c as u32 + 1, r - self.mf.cell_rank[2 * c])),
            None => self.parts[0].as_ref().and_then(|_| self.t().local_of_rank(r)).map(|l| (0, l)),
        }
    }

    /// The weights `[up, down]` of the arc between ranks `x < y` for metric
    /// `k`, if its part is loaded and customised (tests).
    pub fn arc_weight_by_rank(&self, k: usize, x: u32, y: u32) -> Option<Pair> {
        let (p, lx) = self.handle_of_rank(x)?;
        let part = self.part(p);
        let ly = if p == 0 {
            self.t().local_of_rank(y)?
        } else {
            let c = part.c.as_deref()?;
            if y < c.rank_begin + c.k {
                y - c.rank_begin
            } else {
                let ty = self.t().local_of_rank(y)?;
                c.k + self.t().boundary_of(p as usize - 1).binary_search(&ty).ok()? as u32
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

/// The polyline being written, bounded by its buffer.
struct Poly<'b> {
    buf: &'b mut [f32],
    n: usize,
}

impl Poly<'_> {
    #[inline]
    fn push(&mut self, x: f64, y: f64) -> Result<(), CellError> {
        if 2 * self.n + 2 > self.buf.len() {
            return Err(CellError::Route(RouteError::Overflow));
        }
        self.buf[2 * self.n] = x as f32;
        self.buf[2 * self.n + 1] = y as f32;
        self.n += 1;
        Ok(())
    }

    #[inline]
    fn point(&mut self, e: &Edges, p: u32) -> Result<(), CellError> {
        let (x, y) = e.point_xy(p);
        self.push(x, y)
    }
}

/// Sets the arcs of a part from its edges for metric `k`.
fn init_from_edges(e: &Edges, k: usize, w: &mut [Pair], how: &mut [[How; 2]]) {
    for i in 0..e.count() {
        let a = e.arc[i];
        if a == INVALID {
            continue;
        }
        let low = e.flags[i] & E_SOURCE_LOW != 0;
        for fwd in [true, false] {
            let wt = e.weight(k, i, fwd);
            // Forward along the edge runs up the arc when the source is low.
            let d = if fwd == low { 0 } else { 1 };
            if wt < w[a as usize][d] {
                w[a as usize][d] = wt;
                how[a as usize][d] = EDGE | i as u32;
            }
        }
    }
}

/// Customises a cell alone for metric `k` (its arcs and contributions).
fn customize_cell(p: &mut Part, k: usize) -> Result<(), Error> {
    let n_arcs = p.topo.own_arcs + p.topo.contrib_head.len();
    if p.w[k].len() != n_arcs {
        p.w[k] = vec![[INF; 2]; n_arcs];
        p.how[k] = vec![[NO_HOW; 2]; n_arcs];
    }
    let c = p.c.as_deref().expect("cell");
    let (mut w, mut how) = (core::mem::take(&mut p.w[k]), core::mem::take(&mut p.how[k]));
    w.fill([INF; 2]);
    how.fill([NO_HOW; 2]);
    init_from_edges(&c.edges, k, &mut w, &mut how);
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
