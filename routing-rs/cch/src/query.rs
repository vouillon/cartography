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
//! search space. The unpacking stacks are reserved to their bounds in
//! [`Query::new`] and never grow: [`Query::distance`] and
//! [`Query::path_into`] allocate nothing (the runtime's memory rule, see
//! [`crate::ffi`]).

use crate::alt::{Arc, Label, Source, at_rank, merge};
use crate::customize::{EDGE, Metric, NO_HOW, Pair, is_mid};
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
    /// The caller's buffer (or a stack, which cannot happen on a valid
    /// topology) is too small for the path.
    Overflow,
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
            // Bounds: `top` holds at most the two tree paths (2n arcs); the
            // unpacking stack at most one pending arc per rank below the
            // arc being expanded, plus one (see `unpack`).
            stack: Vec::with_capacity(n + 2),
            top: Vec::with_capacity(2 * n + 2),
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
    /// range, or not in the topology). The path can then be unpacked with [`Query::path`].
    pub fn distance(&mut self, cch: &Cch, metric: &Metric, s: u32, t: u32) -> u32 {
        self.reset(cch);
        self.visited = 0;
        let n = cch.node_count();
        let (Some(rs), Some(rt)) = (cch.rank_of(s), cch.rank_of(t)) else {
            return INF;
        };
        if self.fwd.len() != n || metric.w.len() != cch.arc_count() {
            return INF;
        }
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
                relax(
                    cch,
                    &metric.w,
                    0,
                    &mut self.fwd,
                    &mut self.fwd_pred,
                    x,
                    best,
                );
                relax(
                    cch,
                    &metric.w,
                    1,
                    &mut self.bwd,
                    &mut self.bwd_pred,
                    x,
                    best,
                );
                x = cch.parent[x as usize];
                y = x;
            } else if x < y {
                relax(
                    cch,
                    &metric.w,
                    0,
                    &mut self.fwd,
                    &mut self.fwd_pred,
                    x,
                    best,
                );
                x = cch.parent[x as usize];
            } else {
                relax(
                    cch,
                    &metric.w,
                    1,
                    &mut self.bwd,
                    &mut self.bwd_pred,
                    y,
                    best,
                );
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
    pub fn path(
        &mut self,
        cch: &Cch,
        metric: &Metric,
        edges: &mut Vec<u32>,
        nodes: &mut Vec<u32>,
    ) -> Result<(), UnpackError> {
        edges.clear();
        nodes.clear();
        nodes.push(match self.last_s {
            INVALID => INVALID,
            s => cch.order[s as usize],
        });
        let r = self.unpack(cch, metric, |e, v| {
            edges.push(e);
            nodes.push(v);
            true
        });
        if r.is_err() {
            nodes.clear();
        }
        r
    }

    /// Unpacks the path of the last [`Query::distance`] into `edges` (in
    /// travel order) without allocating; returns the number of edges, or
    /// [`UnpackError::Overflow`] if `edges` is too short.
    pub fn path_into(
        &mut self,
        cch: &Cch,
        metric: &Metric,
        edges: &mut [u32],
    ) -> Result<usize, UnpackError> {
        let mut k = 0;
        self.unpack(cch, metric, |e, _| {
            if k == edges.len() {
                return false;
            }
            edges[k] = e;
            k += 1;
            true
        })?;
        Ok(k)
    }

    /// The distances from (`d = 0`) or to (1) the nearest of `sources` (nodes with a
    /// first cost each) of all their ancestors in the elimination tree, exact up to
    /// `limit`, by rank ([`crate::alt`]). Forgets the last query.
    pub(crate) fn labels(
        &mut self,
        cch: &Cch,
        metric: &Metric,
        sources: &[Source<u32>],
        d: usize,
        limit: u32,
        out: &mut Vec<Label<u32>>,
    ) {
        self.reset(cch);
        let label = |rank: u32| Label {
            rank,
            v: cch.order[rank as usize],
            dist: INF,
            next: INVALID,
            arc: Arc::default(),
        };
        // Up from each source until where another one passed.
        for s in sources {
            let known = out.len();
            let mut x = cch.rank_of(s.v).unwrap_or(INVALID);
            while x != INVALID
                && out[..known]
                    .binary_search_by_key(&x, |l: &Label<u32>| l.rank)
                    .is_err()
            {
                out.push(label(x));
                x = cch.parent[x as usize];
            }
            merge(out, known);
        }
        // The arc to a source is its way.
        let (dist, pred) = (&mut self.fwd, &mut self.fwd_pred);
        for s in sources {
            if let Some(x) = cch.rank_of(s.v)
                && s.cost < dist[x as usize]
            {
                dist[x as usize] = s.cost;
                let i = at_rank(out, x);
                out[i].arc.arc = s.way;
            }
        }
        let w = &metric.w;
        for l in out.iter() {
            relax(cch, w, d, dist, pred, l.rank, limit.saturating_add(1));
        }
        for l in out.iter().rev() {
            let x = l.rank as usize;
            for a in cch.up_arcs(l.rank) {
                let c = dist[cch.up_head[a] as usize].saturating_add(w[a][1 - d]);
                if c < dist[x] && c <= limit {
                    dist[x] = c;
                    pred[x] = a as u32;
                }
            }
        }
        for i in 0..out.len() {
            let x = out[i].rank;
            let (c, a) = (dist[x as usize], pred[x as usize]);
            if c > limit {
                continue;
            }
            out[i].dist = c;
            if a != INVALID {
                // Up to `x`, or down to it.
                let (lo, hi) = (cch.arc_tail(a), cch.up_head[a as usize]);
                out[i].next = at_rank(out, if x == hi { lo } else { hi }) as u32;
                out[i].arc = Arc {
                    part: 0,
                    arc: a,
                    up: (x == hi) == (d == 0),
                };
            }
        }
        for l in out.iter() {
            dist[l.rank as usize] = INF;
            pred[l.rank as usize] = INVALID;
        }
    }

    /// Unpacks arcs that follow one another at the end of `out` ([`crate::alt`]).
    pub(crate) fn expand(
        &mut self,
        cch: &Cch,
        metric: &Metric,
        arcs: &[Arc],
        out: &mut Vec<u32>,
    ) -> Result<(), UnpackError> {
        for a in arcs {
            self.top.clear();
            self.top.push(Step {
                arc: a.arc,
                lo: cch.arc_tail(a.arc),
                hi: cch.up_head[a.arc as usize],
                up: a.up,
            });
            self.expand_top(cch, metric, &mut |e, _| {
                out.push(e);
                true
            })?;
        }
        Ok(())
    }

    /// Calls `emit(edge, head node)` for each original edge of the path, in
    /// travel order; `emit` returns false to stop with an overflow.
    fn unpack(
        &mut self,
        cch: &Cch,
        metric: &Metric,
        mut emit: impl FnMut(u32, u32) -> bool,
    ) -> Result<(), UnpackError> {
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
            push(
                &mut self.top,
                Step {
                    arc,
                    lo,
                    hi: v,
                    up: true,
                },
            )?;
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
            push(
                &mut self.top,
                Step {
                    arc,
                    lo,
                    hi: v,
                    up: false,
                },
            )?;
            v = lo;
        }
        self.expand_top(cch, metric, &mut emit)
    }

    /// Unpacks the arcs of `top`, in order.
    fn expand_top(
        &mut self,
        cch: &Cch,
        metric: &Metric,
        emit: &mut impl FnMut(u32, u32) -> bool,
    ) -> Result<(), UnpackError> {
        for i in 0..self.top.len() {
            self.stack.clear();
            push(&mut self.stack, self.top[i])?;
            while let Some(st) = self.stack.pop() {
                let a = st.arc as usize;
                let h = metric.how[a][if st.up { 0 } else { 1 }];
                if h == NO_HOW {
                    return Err(UnpackError::Inconsistent);
                }
                if !is_mid(h) {
                    if !emit(
                        h & !EDGE,
                        cch.order[if st.up { st.hi } else { st.lo } as usize],
                    ) {
                        return Err(UnpackError::Overflow);
                    }
                    continue;
                }
                let mid = h;
                // The middle node is strictly below both endpoints, so the
                // recursion (here an explicit stack) terminates, and the stack
                // holds at most one pending arc per rank below the top one.
                let (Some(z_lo), Some(z_hi)) = (cch.find_arc(mid, st.lo), cch.find_arc(mid, st.hi))
                else {
                    return Err(UnpackError::Inconsistent);
                };
                let to_lo_down = Step {
                    arc: z_lo,
                    lo: mid,
                    hi: st.lo,
                    up: false,
                }; // lo → mid
                let from_lo_up = Step {
                    arc: z_lo,
                    lo: mid,
                    hi: st.lo,
                    up: true,
                }; // mid → lo
                let to_hi_down = Step {
                    arc: z_hi,
                    lo: mid,
                    hi: st.hi,
                    up: false,
                }; // hi → mid
                let from_hi_up = Step {
                    arc: z_hi,
                    lo: mid,
                    hi: st.hi,
                    up: true,
                }; // mid → hi
                if st.up {
                    // lo → mid → hi: push in reverse travel order.
                    push(&mut self.stack, from_hi_up)?;
                    push(&mut self.stack, to_lo_down)?;
                } else {
                    // hi → mid → lo
                    push(&mut self.stack, from_lo_up)?;
                    push(&mut self.stack, to_hi_down)?;
                }
            }
        }
        Ok(())
    }
}

/// Pushes without growing.
fn push(v: &mut Vec<Step>, s: Step) -> Result<(), UnpackError> {
    if v.len() == v.capacity() {
        return Err(UnpackError::Overflow);
    }
    v.push(s);
    Ok(())
}

/// Relaxes the upward arcs of `x` with `weights` unless `x` is pruned.
#[inline]
fn relax(
    cch: &Cch,
    weights: &[Pair],
    d: usize,
    dist: &mut [u32],
    pred: &mut [u32],
    x: u32,
    best: u32,
) {
    let dx = dist[x as usize];
    if dx >= best {
        return;
    }
    for arc in cch.up_arcs(x) {
        let y = cch.up_head[arc] as usize;
        let nd = dx.saturating_add(weights[arc][d]);
        if nd < dist[y] {
            dist[y] = nd;
            pred[y] = arc as u32;
        }
    }
}
