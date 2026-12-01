//! Elimination-tree query and path unpacking.
//!
//! Every upward neighbour of a rank is one of its elimination-tree
//! ancestors, so the upward search space of `s` is exactly the tree path
//! from `s` to its root. The query walks the two tree paths of `s` and `t`
//! in increasing rank order, relaxing the upward arcs of each node met
//! (forward with `up` weights from `s`, backward with `down` weights from
//! `t`), and takes the best `fwd + bwd` over the nodes common to both paths.
//! No priority queue. A node whose tentative distance already reaches the
//! best meeting distance is not relaxed (pruning), which is exact since
//! weights are non-negative.
//!
//! Scratch arrays are allocated once per topology and reset along the two
//! tree paths at the start of the next query, so a query touches only its
//! search space.

use crate::customize::Metric;
use crate::topology::Cch;
use crate::{INF, INVALID};
use alloc::vec;
use alloc::vec::Vec;

/// Reusable query state for one topology.
#[derive(Clone, Debug)]
pub struct Query {
    fwd: Vec<u32>,
    bwd: Vec<u32>,
    fwd_pred: Vec<u32>,
    bwd_pred: Vec<u32>,
    /// Ranks of the last query's endpoints (INVALID if none).
    last_s: u32,
    last_t: u32,
    meet: u32,
    dist: u32,
    stack: Vec<Step>,
    top: Vec<Step>,
    /// Number of tree-path nodes visited by the last query.
    pub visited: u32,
}

/// One arc to traverse while unpacking: `lo < hi` are its endpoint ranks,
/// `up` says whether it is traversed `lo → hi`.
#[derive(Clone, Copy, Debug)]
struct Step {
    arc: u32,
    lo: u32,
    hi: u32,
    up: bool,
}

/// Why a path could not be unpacked.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum UnpackError {
    /// No query ran, or the last one found no path.
    NoPath,
    /// The metric does not belong to this topology.
    Inconsistent,
}

impl Query {
    /// Allocates the scratch arrays for `cch`.
    pub fn new(cch: &Cch) -> Self {
        let n = cch.node_count();
        Query {
            fwd: vec![INF; n],
            bwd: vec![INF; n],
            fwd_pred: vec![INVALID; n],
            bwd_pred: vec![INVALID; n],
            last_s: INVALID,
            last_t: INVALID,
            meet: INVALID,
            dist: INF,
            stack: Vec::new(),
            top: Vec::new(),
            visited: 0,
        }
    }

    fn reset(&mut self, cch: &Cch) {
        for start in [self.last_s, self.last_t] {
            let mut x = start;
            while x != INVALID && (x as usize) < self.fwd.len() {
                let i = x as usize;
                self.fwd[i] = INF;
                self.bwd[i] = INF;
                self.fwd_pred[i] = INVALID;
                self.bwd_pred[i] = INVALID;
                x = cch.parent[i];
            }
        }
        self.last_s = INVALID;
        self.last_t = INVALID;
        self.meet = INVALID;
        self.dist = INF;
    }

    /// Shortest-path distance from original node `s` to original node `t`
    /// under `metric`, or [`INF`] if `t` is unreachable (or an id is out of
    /// range). The path can then be unpacked with [`Query::path`].
    pub fn distance(&mut self, cch: &Cch, metric: &Metric, s: u32, t: u32) -> u32 {
        self.reset(cch);
        self.visited = 0;
        let n = cch.node_count();
        if s as usize >= n || t as usize >= n || self.fwd.len() != n || metric.up.len() != cch.arc_count() {
            return INF;
        }
        let (rs, rt) = (cch.rank[s as usize], cch.rank[t as usize]);
        self.last_s = rs;
        self.last_t = rt;
        self.fwd[rs as usize] = 0;
        self.bwd[rt as usize] = 0;
        let (mut x, mut y) = (rs, rt);
        let mut best = INF;
        let mut meet = INVALID;
        // INVALID is u32::MAX, so a finished path compares as "above".
        while x != INVALID || y != INVALID {
            self.visited += 1;
            if x == y {
                let d = self.fwd[x as usize].saturating_add(self.bwd[x as usize]);
                if d < best {
                    best = d;
                    meet = x;
                }
                relax(cch, &metric.up, &mut self.fwd, &mut self.fwd_pred, x, best);
                relax(cch, &metric.down, &mut self.bwd, &mut self.bwd_pred, x, best);
                x = cch.parent[x as usize];
                y = x;
            } else if x < y {
                relax(cch, &metric.up, &mut self.fwd, &mut self.fwd_pred, x, best);
                x = cch.parent[x as usize];
            } else {
                relax(cch, &metric.down, &mut self.bwd, &mut self.bwd_pred, y, best);
                y = cch.parent[y as usize];
            }
        }
        self.meet = meet;
        self.dist = best;
        best
    }

    /// Unpacks the path of the last [`Query::distance`] into the original
    /// edge ids (`edges`, in travel order) and original node ids (`nodes`,
    /// `edges.len() + 1` entries from `s` to `t`). Both are cleared first.
    pub fn path(&mut self, cch: &Cch, metric: &Metric, edges: &mut Vec<u32>, nodes: &mut Vec<u32>) -> Result<(), UnpackError> {
        edges.clear();
        nodes.clear();
        if self.meet == INVALID || self.dist == INF {
            return Err(UnpackError::NoPath);
        }
        // Top-level arcs: forward half (collected backwards from the meeting
        // node, then reversed), then backward half.
        self.top.clear();
        let mut v = self.meet;
        while v != self.last_s {
            let arc = self.fwd_pred[v as usize];
            if arc == INVALID {
                return Err(UnpackError::Inconsistent);
            }
            let lo = cch.arc_tail(arc);
            self.top.push(Step { arc, lo, hi: v, up: true });
            v = lo;
        }
        self.top.reverse();
        let mut v = self.meet;
        while v != self.last_t {
            let arc = self.bwd_pred[v as usize];
            if arc == INVALID {
                return Err(UnpackError::Inconsistent);
            }
            let lo = cch.arc_tail(arc);
            self.top.push(Step { arc, lo, hi: v, up: false });
            v = lo;
        }
        nodes.push(cch.order[self.last_s as usize]);
        for i in 0..self.top.len() {
            self.stack.clear();
            self.stack.push(self.top[i]);
            while let Some(st) = self.stack.pop() {
                let a = st.arc as usize;
                let (mid, edge) = if st.up { (metric.up_mid[a], metric.up_edge[a]) } else { (metric.down_mid[a], metric.down_edge[a]) };
                if mid == INVALID {
                    if edge == INVALID {
                        return Err(UnpackError::Inconsistent);
                    }
                    edges.push(edge);
                    nodes.push(cch.order[if st.up { st.hi } else { st.lo } as usize]);
                    continue;
                }
                // The middle node is strictly below both endpoints, so the
                // recursion (here an explicit stack) terminates.
                let (Some(z_lo), Some(z_hi)) = (cch.find_arc(mid, st.lo), cch.find_arc(mid, st.hi)) else {
                    return Err(UnpackError::Inconsistent);
                };
                let to_lo_down = Step { arc: z_lo, lo: mid, hi: st.lo, up: false }; // lo → mid
                let from_lo_up = Step { arc: z_lo, lo: mid, hi: st.lo, up: true }; // mid → lo
                let to_hi_down = Step { arc: z_hi, lo: mid, hi: st.hi, up: false }; // hi → mid
                let from_hi_up = Step { arc: z_hi, lo: mid, hi: st.hi, up: true }; // mid → hi
                if st.up {
                    // lo → mid → hi: push in reverse travel order.
                    self.stack.push(from_hi_up);
                    self.stack.push(to_lo_down);
                } else {
                    // hi → mid → lo
                    self.stack.push(from_lo_up);
                    self.stack.push(to_hi_down);
                }
            }
        }
        Ok(())
    }
}

/// Relaxes the upward arcs of `x` with `weights` unless `x` is pruned.
#[inline]
fn relax(cch: &Cch, weights: &[u32], dist: &mut [u32], pred: &mut [u32], x: u32, best: u32) {
    let dx = dist[x as usize];
    if dx >= best {
        return;
    }
    for arc in cch.up_arcs(x) {
        let y = cch.up_head[arc] as usize;
        let d = dx.saturating_add(weights[arc]);
        if d < dist[y] {
            dist[y] = d;
            pred[y] = arc as u32;
        }
    }
}
