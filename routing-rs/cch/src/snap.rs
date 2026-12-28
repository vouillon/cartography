//! Snapping: the nearest segment of a road open to a metric.
//!
//! A packed R-tree over the pack's snappable segments, built at load time
//! ([`SnapTree::new`]) from `snap_seg`, whose Hilbert order (written by the
//! build side) makes consecutive segments close: level-0 node `j` bounds
//! segments `j * B .. (j + 1) * B` of `snap_seg`, node `j` of level `l + 1`
//! bounds nodes `j * B ..` of level `l`, up to a single root. Each node also
//! has the union of the metric masks of its segments' edges, so a search
//! for a metric skips subtrees with no open road.
//!
//! Why here and not in the file: the tree is derived data (20 bytes per
//! node, about 1.3 bytes per segment), cheap to build (one pass over the
//! segments), and building it in Rust keeps the file format to the segment
//! order alone, which any writer (OCaml, the Rust tests) produces easily. `spatial/rtree`'s file is a table index whose leaves are table
//! rows read through the engine: not a layout the client can use.
//!
//! The leaves need not be segments: [`SnapTree::from_leaves`] builds the
//! upper levels over any leaf boxes, and [`SnapTree::search`] hands each
//! leaf it reaches to the caller. The cell pack's geometry chunks
//! ([`crate::cellrt`]) have a leaf per 16 edges (in the chunk's Hilbert
//! order of edge midpoints), the leaf testing the segments of its edges.
//!
//! Search: depth-first branch and bound, children visited by increasing box
//! distance, on a stack reserved at construction (no allocation per query).
//! Distances are planar in the frame (Web Mercator metres: conformal, so the
//! nearest segment is the nearest on the ground at this scale). Ties are
//! broken by `(edge id, segment in the edge)` (smallest first; [`tie`]): a
//! click exactly on a junction is equidistant from all its edges, and the
//! result must not depend on the traversal, nor on the pack (the monolithic
//! pack and the cell pack number edges alike). [`nearest_brute`] is the
//! oracle and uses the same arithmetic.

use crate::pack::Pack;
use alloc::vec;
use alloc::vec::Vec;

/// Snappable segments, as the tree sees them: the monolithic pack, or one
/// part of a cell pack ([`crate::cellrt`]).
pub trait Segments {
    /// Number of segments.
    fn count(&self) -> usize;
    /// Segment `i`: index of its first point (the second is the next one).
    fn first_point(&self, i: usize) -> u64;
    /// Point `p`.
    fn xy(&self, p: u64) -> (f64, f64);
    /// Its edge.
    fn edge(&self, i: usize) -> u32;
    /// Metrics that may snap to its edge (bit set).
    fn mask(&self, i: usize) -> u32;
    /// The key ties are broken with (smallest first): [`tie`] of its edge's
    /// id in the pack and its index in the edge.
    fn tie(&self, i: usize) -> u64;
}

impl Segments for Pack<'_> {
    fn count(&self) -> usize {
        self.snap_seg.len()
    }
    fn first_point(&self, i: usize) -> u64 {
        self.snap_seg.get(i)
    }
    fn xy(&self, p: u64) -> (f64, f64) {
        self.point(p)
    }
    fn edge(&self, i: usize) -> u32 {
        self.seg_edge[i]
    }
    fn mask(&self, i: usize) -> u32 {
        self.edge_mask[self.seg_edge[i] as usize]
    }
    fn tie(&self, i: usize) -> u64 {
        let e = self.seg_edge[i];
        tie(
            e,
            (self.snap_seg.get(i) - self.shape_first.get(e as usize)) as u32,
        )
    }
}

/// The tie-breaking key of segment `seg` (its index in the edge) of edge
/// `edge` (its id in the pack): in the monolithic pack, the order of the
/// segments' first points in `shape_xy`.
#[inline]
pub fn tie(edge: u32, seg: u32) -> u64 {
    (edge as u64) << 32 | seg as u64
}

/// Fanout of the tree.
pub const FANOUT: usize = 16;

/// The snapping tree of a pack.
#[derive(Clone, Debug)]
pub struct SnapTree {
    /// Node boxes `min_x, min_y, max_x, max_y`, all levels, bottom-up.
    boxes: Vec<[f32; 4]>,
    /// Node masks, same indexing.
    masks: Vec<u32>,
    /// Start of each level in `boxes`, plus the end.
    level_start: Vec<usize>,
    /// Depth-first stack: `(level, node, squared box distance)`.
    stack: Vec<(u32, u32, f64)>,
}

/// A snapped position.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Snap {
    /// Segment: the index of its first point in `shape_xy` (monolithic
    /// pack), its index in its edge (cell pack).
    pub seg: u64,
    /// The segment's tie-breaking key ([`tie`]).
    pub tie: u64,
    /// Its edge (in the pack; in its geometry chunk for a cell pack).
    pub edge: u32,
    /// Position on the segment, 0 at its first point, 1 at the next.
    pub t: f64,
    /// The nearest point of the segment.
    pub x: f64,
    /// See `x`.
    pub y: f64,
    /// Squared distance from the query point.
    pub d2: f64,
}

/// Squared distance from `(px, py)` to the segment `a b`, and the position
/// of the nearest point (0 at `a`, 1 at `b`). A degenerate segment is its
/// first point.
#[inline]
pub fn point_segment(px: f64, py: f64, ax: f64, ay: f64, bx: f64, by: f64) -> (f64, f64, f64, f64) {
    let (dx, dy) = (bx - ax, by - ay);
    let l2 = dx * dx + dy * dy;
    let mut t = if l2 > 0.0 {
        ((px - ax) * dx + (py - ay) * dy) / l2
    } else {
        0.0
    };
    t = t.clamp(0.0, 1.0);
    let (qx, qy) = (ax + t * dx, ay + t * dy);
    let (ex, ey) = (px - qx, py - qy);
    (ex * ex + ey * ey, t, qx, qy)
}

/// Squared distance from a point to a box (0 inside).
#[inline]
pub(crate) fn box_d2(b: &[f32; 4], px: f64, py: f64) -> f64 {
    let dx = (b[0] as f64 - px).max(0.0).max(px - b[2] as f64);
    let dy = (b[1] as f64 - py).max(0.0).max(py - b[3] as f64);
    dx * dx + dy * dy
}

/// Whether a box at squared distance `bd2` may hold a segment at most as far
/// as `best` (a margin covers the rounding of the segment distances).
#[inline]
pub(crate) fn may_hold(bd2: f64, best: f64) -> bool {
    bd2 <= best * (1.0 + 1e-9) + 1e-12
}

/// `a` before `b`: by distance, then tie key.
#[inline]
pub fn better(d2: f64, tie: u64, best: &Option<Snap>) -> bool {
    match best {
        None => true,
        Some(b) => d2 < b.d2 || (d2 == b.d2 && tie < b.tie),
    }
}

fn consider<S: Segments + ?Sized>(
    segs: &S,
    i: usize,
    mask: u32,
    px: f64,
    py: f64,
    max_d2: f64,
    best: &mut Option<Snap>,
) {
    if segs.mask(i) & mask == 0 {
        return;
    }
    let s = segs.first_point(i);
    let (ax, ay) = segs.xy(s);
    let (bx, by) = segs.xy(s + 1);
    let (d2, t, x, y) = point_segment(px, py, ax, ay, bx, by);
    let tie = segs.tie(i);
    if d2 <= max_d2 && better(d2, tie, best) {
        *best = Some(Snap {
            seg: s,
            tie,
            edge: segs.edge(i),
            t,
            x,
            y,
            d2,
        });
    }
}

/// The nearest segment by exhaustive search: the oracle of [`SnapTree::nearest`].
pub fn nearest_brute<S: Segments + ?Sized>(
    segs: &S,
    metric: usize,
    px: f64,
    py: f64,
    max_d2: f64,
) -> Option<Snap> {
    if metric >= 32 {
        return None;
    }
    let mut best = None;
    for i in 0..segs.count() {
        consider(segs, i, 1 << metric, px, py, max_d2, &mut best);
    }
    best
}

impl SnapTree {
    /// Builds the tree of a set of segments (allocates; the only allocation
    /// of snapping).
    pub fn new<S: Segments + ?Sized>(segs: &S) -> Self {
        let s = segs.count();
        let mut boxes = Vec::with_capacity(s.div_ceil(FANOUT));
        let mut masks = Vec::with_capacity(s.div_ceil(FANOUT));
        for j in 0..s.div_ceil(FANOUT) {
            let mut b = EMPTY;
            let mut m = 0;
            for i in j * FANOUT..((j + 1) * FANOUT).min(s) {
                let p = segs.first_point(i);
                for q in [p, p + 1] {
                    let (x, y) = segs.xy(q);
                    b = grow(b, x as f32, y as f32);
                }
                m |= segs.mask(i);
            }
            boxes.push(b);
            masks.push(m);
        }
        Self::from_leaves(boxes, masks)
    }

    /// The tree over leaves of these boxes and masks (level 0, in order):
    /// the upper levels, [`FANOUT`] children each.
    pub fn from_leaves(mut boxes: Vec<[f32; 4]>, mut masks: Vec<u32>) -> Self {
        let mut level_start = vec![0, boxes.len()];
        while level_start[level_start.len() - 1] - level_start[level_start.len() - 2] > 1 {
            let (lo, hi) = (
                level_start[level_start.len() - 2],
                level_start[level_start.len() - 1],
            );
            for j in 0..(hi - lo).div_ceil(FANOUT) {
                let mut b = EMPTY;
                let mut m = 0;
                for c in lo + j * FANOUT..(lo + (j + 1) * FANOUT).min(hi) {
                    let cb = boxes[c];
                    b = [
                        b[0].min(cb[0]),
                        b[1].min(cb[1]),
                        b[2].max(cb[2]),
                        b[3].max(cb[3]),
                    ];
                    m |= masks[c];
                }
                boxes.push(b);
                masks.push(m);
            }
            level_start.push(boxes.len());
        }
        let levels = level_start.len() - 1;
        SnapTree {
            boxes,
            masks,
            level_start,
            stack: Vec::with_capacity(levels * FANOUT + 1),
        }
    }

    /// Number of levels (0 for an empty tree).
    pub fn levels(&self) -> usize {
        if self.boxes.is_empty() {
            0
        } else {
            self.level_start.len() - 1
        }
    }

    /// Bytes held.
    pub fn bytes(&self) -> usize {
        self.boxes.len() * 20 + self.stack.capacity() * 16
    }

    /// The nearest segment to `(px, py)` of an edge open to metric `metric`
    /// (bit `metric` of its mask), within squared distance `max_d2`, ties to
    /// the smallest key. Allocates nothing.
    pub fn nearest<S: Segments + ?Sized>(
        &mut self,
        segs: &S,
        metric: usize,
        px: f64,
        py: f64,
        max_d2: f64,
    ) -> Option<Snap> {
        self.nearest_from(segs, metric, px, py, max_d2, None)
    }

    /// Same as [`SnapTree::nearest`], starting from a candidate found
    /// elsewhere (another part): returns the better of it and this tree's.
    pub fn nearest_from<S: Segments + ?Sized>(
        &mut self,
        segs: &S,
        metric: usize,
        px: f64,
        py: f64,
        max_d2: f64,
        start: Option<Snap>,
    ) -> Option<Snap> {
        let s = segs.count();
        let mask = 1u32.checked_shl(metric as u32).unwrap_or(0);
        let r: Result<_, core::convert::Infallible> =
            self.search(metric, px, py, max_d2, start, |node, best| {
                for i in node * FANOUT..((node + 1) * FANOUT).min(s) {
                    consider(segs, i, mask, px, py, max_d2, best);
                }
                Ok(())
            });
        match r {
            Ok(b) => b,
        }
    }

    /// The branch and bound of [`SnapTree::nearest_from`] over any leaves:
    /// `leaf(j, best)` tests the items of leaf `j` (level 0, in the order of
    /// [`SnapTree::from_leaves`]) against `best`, each item within `max_d2`
    /// of an edge open to `metric`, and updates it (by [`better`]); a leaf
    /// is visited only when its box may hold an item at most as far as the
    /// best so far. An error of `leaf` stops the search.
    pub fn search<E>(
        &mut self,
        metric: usize,
        px: f64,
        py: f64,
        max_d2: f64,
        start: Option<Snap>,
        mut leaf: impl FnMut(usize, &mut Option<Snap>) -> Result<(), E>,
    ) -> Result<Option<Snap>, E> {
        let levels = self.levels();
        if levels == 0 || metric >= 32 || !(px.is_finite() && py.is_finite()) {
            return Ok(start);
        }
        let mask = 1u32 << metric;
        let mut best: Option<Snap> = start;
        let bound = |best: &Option<Snap>| best.map_or(max_d2, |b| b.d2.min(max_d2));
        self.stack.clear();
        let root = self.level_start[levels - 1];
        if self.masks[root] & mask != 0 {
            self.stack
                .push(((levels - 1) as u32, 0, box_d2(&self.boxes[root], px, py)));
        }
        while let Some((level, node, bd2)) = self.stack.pop() {
            if !may_hold(bd2, bound(&best)) {
                continue;
            }
            let (level, node) = (level as usize, node as usize);
            if level == 0 {
                leaf(node, &mut best)?;
                continue;
            }
            // Children, nearest last on the stack (popped first).
            let (lo, hi) = (self.level_start[level - 1], self.level_start[level]);
            let first = self.stack.len();
            for c in node * FANOUT..((node + 1) * FANOUT).min(hi - lo) {
                if self.masks[lo + c] & mask == 0 {
                    continue;
                }
                let d = box_d2(&self.boxes[lo + c], px, py);
                if !may_hold(d, bound(&best)) {
                    continue;
                }
                // Insertion by decreasing distance (at most FANOUT entries);
                // the capacity covers FANOUT per level.
                let mut k = self.stack.len();
                if k == self.stack.capacity() {
                    // Cannot happen (levels * FANOUT + 1 entries); never grow.
                    break;
                }
                self.stack.push(((level - 1) as u32, c as u32, d));
                while k > first && self.stack[k - 1].2 < d {
                    self.stack.swap(k - 1, k);
                    k -= 1;
                }
            }
        }
        Ok(best)
    }
}

/// The empty box.
pub const EMPTY: [f32; 4] = [
    f32::INFINITY,
    f32::INFINITY,
    f32::NEG_INFINITY,
    f32::NEG_INFINITY,
];

/// Box `b` grown to hold `(x, y)`.
#[inline]
pub fn grow(b: [f32; 4], x: f32, y: f32) -> [f32; 4] {
    [b[0].min(x), b[1].min(y), b[2].max(x), b[3].max(y)]
}
