//! Basic customisation: from a metric on the original edges to weights on
//! the CCH arcs that respect every lower triangle.
//!
//! For an arc `(x, y)` with `x < y` (ranks), `up` is the weight of going
//! `x → y` and `down` the weight of going `y → x`. A lower triangle of
//! `(x, y)` is a node `z < x` with arcs `(z, x)` and `(z, y)`; it offers
//!
//! ```text
//! up(x, y)   ≤ down(z, x) + up(z, y)     x → z → y
//! down(x, y) ≤ down(z, y) + up(z, x)     y → z → x
//! ```
//!
//! Nodes are processed in ascending rank. When `x` is processed, the arcs
//! of every `z < x` are final, so relaxing the arcs `(x, ·)` over all lower
//! triangles makes them final too. The lower triangles of all arcs of `x`
//! are found without any search: for each downward entry `(z, x)` (arc id
//! `a`), the arcs `(z, y)` with `y > x` are exactly the arcs of `z` after
//! `a`, and the arc `(x, y)` is looked up in a per-node scratch array filled
//! with the arcs of `x`. Cost: O(arcs + triangles) per customisation.
//!
//! Layout: the two weights of an arc are stored together (`[up, down]`, one
//! 8-byte load per arc of `z`), and how each was obtained in a parallel
//! array written only on improvement ([`How`]): the winning original edge,
//! or the middle node of the winning triangle. Ties keep the original edge
//! (lowest edge id among parallel ones), then the lowest middle node, so
//! results are deterministic and do not depend on the order in which
//! independent parts are customised ([`relax`] is shared by the monolithic
//! metric, the parallel native customisation and the cells of
//! [`crate::cells`]).
//!
//! Additions saturate at [`INF`] (branch-free `saturating_add`).

use crate::topology::{Cch, DIR_DOWN, DIR_UP};
use crate::{Error, INF, INVALID};
use alloc::vec;
use alloc::vec::Vec;

/// Weights of an arc: `[up, down]`.
pub type Pair = [u32; 2];

/// How an arc direction got its weight: [`NO_HOW`] (no path), `EDGE | e`
/// for original edge `e`, otherwise the rank (or local index) of the middle
/// node of a triangle.
pub type How = u32;
/// Tag of an original edge in a [`How`].
pub const EDGE: u32 = 1 << 31;
/// No way: the weight is [`INF`].
pub const NO_HOW: u32 = INVALID;

/// Whether a [`How`] is a triangle's middle node.
#[inline]
pub fn is_mid(h: How) -> bool {
    h & EDGE == 0
}

/// Customised weights for one metric over one topology.
///
/// Allocated once per topology ([`Metric::new`]) and refilled by every
/// [`Metric::customize`]; nothing is allocated during customisation.
/// Memory: 16 bytes per arc plus 4 per node.
#[derive(Clone, Debug)]
pub struct Metric {
    /// `[up, down]` weights of each arc.
    pub w: Vec<Pair>,
    /// How each weight was obtained.
    pub how: Vec<[How; 2]>,
    /// Scratch: arc id of `(x, y)` indexed by `y`, all [`INVALID`] between uses.
    node_arc: Vec<u32>,
}

/// The upward graph seen by [`relax`]: arc offsets per node, heads, and the
/// downward index. Arcs `>= own_arcs` (the boundary pairs of a cell) take
/// their heads from `head_extra`.
#[derive(Clone, Copy)]
pub struct Up<'a> {
    /// Arc offsets, one per node plus one.
    pub first_out: &'a [u32],
    /// Heads of arcs `0..own_arcs`.
    pub head: &'a [u32],
    /// Heads of arcs `own_arcs..`.
    pub head_extra: &'a [u32],
    /// Number of arcs with heads in `head`.
    pub own_arcs: usize,
    /// Downward index offsets, one per node plus one.
    pub down_first_out: &'a [u32],
    /// Lower endpoint of each downward entry.
    pub down_tail: &'a [u32],
    /// Arc id of each downward entry.
    pub down_arc: &'a [u32],
}

impl<'a> Up<'a> {
    /// The view of a whole CCH.
    pub fn of(cch: &'a Cch) -> Self {
        Up {
            first_out: &cch.up_first_out,
            head: &cch.up_head,
            head_extra: &[],
            own_arcs: cch.up_head.len(),
            down_first_out: &cch.down_first_out,
            down_tail: &cch.down_tail,
            down_arc: &cch.down_arc,
        }
    }

    #[inline]
    fn head_of(&self, a: usize) -> u32 {
        if a < self.own_arcs {
            self.head[a]
        } else {
            self.head_extra[a - self.own_arcs]
        }
    }
}

/// Relaxes the lower triangles of the arcs of every node of `xs`, in
/// ascending order. `w` and `how` hold arcs `arc_base..arc_base + w.len()`
/// (every arc read or written must be among them); `node_arc` is scratch
/// indexed by node, all [`INVALID`] (and left so). `mid(z)` is the [`How`]
/// recorded for middle node `z`; with `TIE`, an equal weight obtained
/// through a middle node of lower `mid` replaces a middle node (needed when
/// candidates do not arrive in ascending order, as when cell contributions
/// were merged in first).
///
/// Fails if an upper triangle is not closed (not a chordal completion).
#[allow(clippy::too_many_arguments)]
pub fn relax<const TIE: bool>(
    g: &Up,
    xs: core::ops::Range<u32>,
    arc_base: usize,
    w: &mut [Pair],
    how: &mut [[How; 2]],
    node_arc: &mut [u32],
    mid: impl Fn(u32) -> How,
) -> Result<(), Error> {
    relax_mapped::<TIE>(g, xs, arc_base, w, how, node_arc, mid, |y| Some(y as usize))
}

/// Like [`relax`], mapping each upward head rank `y` through `slot(y)` into a
/// compact `node_arc` scratch buffer (so parallel subtree customization uses
/// subtree-local + ancestor scratch instead of `O(N)` per thread).
#[allow(clippy::too_many_arguments)]
pub fn relax_mapped<const TIE: bool>(
    g: &Up,
    xs: core::ops::Range<u32>,
    arc_base: usize,
    w: &mut [Pair],
    how: &mut [[How; 2]],
    node_arc: &mut [u32],
    mid: impl Fn(u32) -> How,
    slot: impl Fn(u32) -> Option<usize>,
) -> Result<(), Error> {
    let mut result = Ok(());
    'nodes: for x in xs {
        let (xb, xe) = (
            g.first_out[x as usize] as usize,
            g.first_out[x as usize + 1] as usize,
        );
        for a in xb..xe {
            let Some(sl) = slot(g.head_of(a)) else {
                result = Err(Error::Invalid(
                    "upper triangle not closed: not a chordal completion",
                ));
                break 'nodes;
            };
            node_arc[sl] = a as u32;
        }
        let (db, de) = (
            g.down_first_out[x as usize] as usize,
            g.down_first_out[x as usize + 1] as usize,
        );
        for k in db..de {
            let z = g.down_tail[k];
            let zx = g.down_arc[k] as usize;
            let z_end = g.first_out[z as usize + 1] as usize;
            let m = mid(z);
            // Arcs of z are final (z < x) and not written below.
            let [up_zx, down_zx] = w[zx - arc_base];
            let heads = &g.head[zx + 1..z_end];
            // The arcs (x, y) come after all arcs of z (x > z, and boundary
            // pairs come after every own arc): split there.
            let (wz, wx) = w[zx + 1 - arc_base..].split_at_mut(z_end - zx - 1);
            let off = z_end;
            for (i, &y) in heads.iter().enumerate() {
                let xy = slot(y).map_or(INVALID, |sl| node_arc[sl]);
                if xy == INVALID {
                    result = Err(Error::Invalid(
                        "upper triangle not closed: not a chordal completion",
                    ));
                    break 'nodes;
                }
                let [up_zy, down_zy] = wz[i];
                let cu = down_zx.saturating_add(up_zy);
                let cd = down_zy.saturating_add(up_zx);
                let r = &mut wx[xy as usize - off];
                let h = &mut how[xy as usize - arc_base];
                if cu < r[0] || (TIE && cu == r[0] && is_mid(h[0]) && h[0] > m) {
                    r[0] = cu;
                    h[0] = m;
                }
                if cd < r[1] || (TIE && cd == r[1] && is_mid(h[1]) && h[1] > m) {
                    r[1] = cd;
                    h[1] = m;
                }
            }
        }
        for a in xb..xe {
            if let Some(sl) = slot(g.head_of(a)) {
                node_arc[sl] = INVALID;
            }
        }
    }
    if result.is_err() {
        node_arc.fill(INVALID);
    }
    result
}

impl Metric {
    /// Allocates the arrays for `cch`. The weights are all [`INF`] until
    /// [`Metric::customize`] runs.
    pub fn new(cch: &Cch) -> Self {
        let a = cch.arc_count();
        Metric {
            w: vec![[INF; 2]; a],
            how: vec![[NO_HOW; 2]; a],
            node_arc: vec![INVALID; cch.node_count()],
        }
    }

    /// No arrays yet: [`Router::new_lazy`](crate::route::Router::new_lazy)
    /// allocates a metric at its first customisation.
    pub fn empty() -> Self {
        Metric {
            w: Vec::new(),
            how: Vec::new(),
            node_arc: Vec::new(),
        }
    }

    /// Whether the arrays are allocated (always, but for [`Metric::empty`]).
    pub fn allocated(&self) -> bool {
        !self.node_arc.is_empty() || !self.w.is_empty()
    }

    /// Weight of arc `a` going up (`x → y`) or down.
    #[inline]
    pub fn weight(&self, a: usize, up: bool) -> u32 {
        self.w[a][if up { 0 } else { 1 }]
    }

    /// Sets the weights of the original edges (the best one per arc and
    /// direction, lowest edge id on ties); everything else [`INF`].
    pub fn init(&mut self, cch: &Cch, weights: &[u32]) -> Result<(), Error> {
        let a = cch.arc_count();
        if weights.len() != cch.edge_count() {
            return Err(Error::Invalid("metric length differs from edge count"));
        }
        if self.w.len() != a || self.node_arc.len() != cch.node_count() {
            return Err(Error::Invalid("metric allocated for another topology"));
        }
        self.w.fill([INF; 2]);
        self.how.fill([NO_HOW; 2]);
        for (e, (&arc, &dir)) in cch.edge_arc.iter().zip(cch.edge_dir.iter()).enumerate() {
            let wt = weights[e];
            let d = match dir {
                DIR_UP => 0,
                DIR_DOWN => 1,
                _ => continue,
            };
            let arc = arc as usize;
            if wt < self.w[arc][d] {
                self.w[arc][d] = wt;
                self.how[arc][d] = EDGE | e as u32;
            }
        }
        Ok(())
    }

    /// Customises for `weights`, one per original edge ([`INF`] = absent).
    ///
    /// Fails if the sizes do not match `cch` or if an upper triangle is not
    /// closed (the topology is not a chordal completion: a corrupt file).
    /// On failure the weights are unspecified but the object stays usable.
    pub fn customize(&mut self, cch: &Cch, weights: &[u32]) -> Result<(), Error> {
        self.init(cch, weights)?;
        let n = cch.node_count() as u32;
        relax::<false>(
            &Up::of(cch),
            0..n,
            0,
            &mut self.w,
            &mut self.how,
            &mut self.node_arc,
            |z| z,
        )
    }

    /// The parts of the metric, for customisations driven from outside
    /// (the parallel native one): weights, ways, and the node scratch.
    pub fn parts_mut(&mut self) -> (&mut [Pair], &mut [[How; 2]], &mut [u32]) {
        (&mut self.w, &mut self.how, &mut self.node_arc)
    }
}
