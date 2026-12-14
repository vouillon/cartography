//! Balanced node separators by incremental max-flow (FlowCutter, Hamann and
//! Strasser), with the inertial order of InertialFlowCutter (Gottesbüren et
//! al.) choosing the terminals.
//!
//! For one direction, the nodes are sorted by their projection on it. The
//! source set starts with the first nodes, the sink set with the last ones.
//! A maximum flow with unit *node* capacities is computed (vertex-disjoint
//! paths; terminals are uncapacitated), so its minimum cut is directly a
//! node separator (no edge cut to cover). Then, repeatedly:
//!
//! 1. the smaller side `A` (the nodes reachable from its terminals in the
//!    residual network, made terminals themselves) gives a cut: separator
//!    `X = N(A) \ A`, `|X| = flow`, and the rest;
//! 2. a node of `X` is added to that side's terminals ("pierced"): one that
//!    opens no augmenting path if there is one, the earliest in the inertial
//!    order otherwise; the flow is augmented if needed and the side grows.
//!
//! The cuts get larger and more balanced. The one with the least expansion
//! `|X| / min(|A|, |B|)` among those whose smaller side holds at least
//! `min_balance` of the non-separator nodes wins; the search stops when no
//! later cut can beat it.
//!
//! Residual network: node `v` is split into `v_in → v_out` (capacity 1 for
//! non-terminals), every undirected edge `{u, v}` gives `u_out → v_in` and
//! `v_out → u_in` (unbounded). A flow is a set of vertex-disjoint paths, kept
//! as `flow_in[v]` / `flow_out[v]` (the neighbours before and after `v` on
//! its path) for non-terminal nodes. The sink side is handled as the source
//! side of the reversed flow: swapping `flow_in` and `flow_out` reverses
//! every path, so one search routine serves both sides.

const NONE: u32 = u32::MAX;
const FREE: u8 = 0;

/// A local undirected graph: CSR, sorted, symmetric, no loops.
pub struct LocalGraph<'a> {
    /// Offsets, length n + 1.
    pub first_out: &'a [u32],
    /// Neighbours.
    pub head: &'a [u32],
}

impl LocalGraph<'_> {
    fn n(&self) -> usize {
        self.first_out.len() - 1
    }
    #[inline]
    fn nb(&self, v: u32) -> &[u32] {
        &self.head[self.first_out[v as usize] as usize..self.first_out[v as usize + 1] as usize]
    }
}

/// A cut: separator and the two sides, as local ids.
#[derive(Clone, Debug, Default)]
pub struct Cut {
    /// Separator nodes, ascending.
    pub sep: Vec<u32>,
    /// One side, ascending.
    pub a: Vec<u32>,
    /// The other side, ascending.
    pub b: Vec<u32>,
}

/// Per-side state, in that side's own orientation (its terminals are the
/// sources).
struct Side {
    term: u8,
    reach_in: Vec<bool>,
    reach_out: Vec<bool>,
    frontier: Vec<u32>,
    /// Reached (out-state) free nodes not yet made terminals.
    pending: Vec<u32>,
    /// Nodes whose out-state is reachable (terminals included).
    count: usize,
    dirty: bool,
    /// Projection key: smaller is closer to this side's end.
    key_flip: bool,
}

impl Side {
    fn new(term: u8, n: usize, key_flip: bool) -> Self {
        Side {
            term,
            reach_in: vec![false; n],
            reach_out: vec![false; n],
            frontier: Vec::new(),
            pending: Vec::new(),
            count: 0,
            dirty: false,
            key_flip,
        }
    }
}

/// Scratch for one direction.
pub struct FlowCutter<'g> {
    g: &'g LocalGraph<'g>,
    n: usize,
    side: Vec<u8>,
    join: Vec<u32>,
    flow_in: Vec<u32>,
    flow_out: Vec<u32>,
    flow: u32,
    /// The side currently in the source role, and the other.
    act: Side,
    oth: Side,
    // Search scratch: per state stamps and predecessors (state = 2 v + out).
    stamp: Vec<u32>,
    pred: Vec<u32>,
    cur_stamp: u32,
    queue: Vec<u32>,
    visited: Vec<u32>,
    pos: Vec<u32>,
    /// Statistics: searches, states visited, full recomputations.
    pub stats: [u64; 4],
}

/// Best cut found by a run.
#[derive(Clone, Copy, Debug)]
struct Best {
    flow: u32,
    small: u32,
    term: u8,
    time: u32,
}

/// The score of a cut: expansion, compared exactly; ties to the better balance.
fn better(flow: u32, small: u32, b: &Option<Best>) -> bool {
    match b {
        None => true,
        Some(b) => {
            let l = flow as u64 * b.small as u64;
            let r = b.flow as u64 * small as u64;
            l < r || (l == r && small > b.small)
        }
    }
}

impl<'g> FlowCutter<'g> {
    /// Scratch for `g`.
    pub fn new(g: &'g LocalGraph<'g>) -> Self {
        let n = g.n();
        FlowCutter {
            g,
            n,
            side: vec![FREE; n],
            join: vec![0; n],
            flow_in: vec![NONE; n],
            flow_out: vec![NONE; n],
            flow: 0,
            act: Side::new(1, n, false),
            oth: Side::new(2, n, true),
            stamp: vec![0; 2 * n],
            pred: vec![NONE; 2 * n],
            cur_stamp: 0,
            queue: Vec::new(),
            visited: Vec::new(),
            pos: vec![0; n],
            stats: [0; 4],
        }
    }

    fn reset(&mut self) {
        self.side.fill(FREE);
        self.join.fill(0);
        self.flow_in.fill(NONE);
        self.flow_out.fill(NONE);
        self.flow = 0;
        for s in [&mut self.act, &mut self.oth] {
            s.reach_in.fill(false);
            s.reach_out.fill(false);
            s.frontier.clear();
            s.pending.clear();
            s.count = 0;
            s.dirty = false;
        }
        if self.act.term != 1 {
            self.swap_roles();
        }
    }

    /// Reverses the flow and exchanges the roles of the two sides.
    fn swap_roles(&mut self) {
        std::mem::swap(&mut self.act, &mut self.oth);
        std::mem::swap(&mut self.flow_in, &mut self.flow_out);
    }

    fn key(&self, side: &Side, v: u32) -> u32 {
        if side.key_flip {
            (self.n as u32 - 1) - self.pos[v as usize]
        } else {
            self.pos[v as usize]
        }
    }

    /// Search in the residual network (active side as source)
    /// from the out-states of `starts`, skipping states already known
    /// reachable. Returns the state of the other side's terminal reached, if
    /// any; the states visited are in `self.visited`.
    fn search(&mut self, starts: &[u32]) -> Option<u32> {
        self.cur_stamp = self.cur_stamp.wrapping_add(1);
        if self.cur_stamp == 0 {
            self.stamp.fill(0);
            self.cur_stamp = 1;
        }
        let st = self.cur_stamp;
        self.queue.clear();
        self.visited.clear();
        for &s in starts {
            let o = 2 * s + 1;
            if self.stamp[o as usize] != st {
                self.stamp[o as usize] = st;
                self.pred[o as usize] = NONE;
                self.queue.push(o);
            }
        }
        self.stats[0] += 1;
        // Depth first: any augmenting path will do (the reachable set at
        // maximum flow does not depend on which paths were used), and a deep
        // search reaches the other side sooner than a breadth-first one.
        while let Some(s) = self.queue.pop() {
            self.stats[1] += 1;
            self.visited.push(s);
            let v = (s / 2) as usize;
            if s & 1 == 1 {
                // out-state: to the in-state of every neighbour.
                let (b, e) = (
                    self.g.first_out[v] as usize,
                    self.g.first_out[v + 1] as usize,
                );
                for i in b..e {
                    let w = self.g.head[i];
                    if let Some(t) = self.visit(2 * w, s, st) {
                        return Some(t);
                    }
                }
                // Reverse node arc when v carries flow.
                if self.side[v] == FREE && self.flow_in[v] != NONE {
                    if let Some(t) = self.visit(2 * v as u32, s, st) {
                        return Some(t);
                    }
                }
            } else {
                // in-state of a free node: through it if it is free of flow,
                // else back along the edge that brings its flow.
                let f = self.flow_in[v];
                let t = if f == NONE {
                    2 * v as u32 + 1
                } else {
                    2 * f + 1
                };
                if let Some(t) = self.visit(t, s, st) {
                    return Some(t);
                }
            }
        }
        None
    }

    #[inline]
    fn visit(&mut self, t: u32, from: u32, st: u32) -> Option<u32> {
        let ti = t as usize;
        let w = ti / 2;
        let side = self.side[w];
        if side == self.oth.term {
            self.stamp[ti] = st;
            self.pred[ti] = from;
            return Some(t);
        }
        if side != FREE || self.stamp[ti] == st {
            return None;
        }
        let known = if t & 1 == 1 {
            self.act.reach_out[w]
        } else {
            self.act.reach_in[w]
        };
        if known {
            return None;
        }
        self.stamp[ti] = st;
        self.pred[ti] = from;
        self.queue.push(t);
        None
    }

    /// Augments along the path ending at sink in-state `t`.
    fn augment(&mut self, t: u32) {
        // Collect the path (from the sink back), then apply forward.
        let mut path = std::mem::take(&mut self.queue);
        path.clear();
        let mut s = t;
        while s != NONE {
            path.push(s);
            s = self.pred[s as usize];
        }
        path.reverse();
        for w in path.windows(2) {
            let (a, b) = (w[0], w[1]);
            let (u, v) = (a / 2, b / 2);
            match (a & 1, b & 1) {
                (1, 0) if u != v => {
                    // edge u -> v forward
                    if self.side[u as usize] == FREE {
                        self.flow_out[u as usize] = v;
                    }
                    if self.side[v as usize] == FREE {
                        self.flow_in[v as usize] = u;
                    }
                }
                (1, 0) => {
                    // reverse node arc: v loses its path
                    self.flow_in[v as usize] = NONE;
                    self.flow_out[v as usize] = NONE;
                }
                _ => {} // node forward, or edge reverse
            }
        }
        self.flow += 1;
        self.queue = path;
    }

    /// Commits the states of the last (failed) search as reachable.
    fn commit(&mut self) {
        for i in 0..self.visited.len() {
            let s = self.visited[i];
            let v = (s / 2) as usize;
            if s & 1 == 1 {
                if !self.act.reach_out[v] {
                    self.act.reach_out[v] = true;
                    self.act.count += 1;
                    if self.side[v] == FREE {
                        self.act.pending.push(v as u32);
                    }
                }
                self.act.reach_in[v] = true;
            } else {
                self.act.reach_in[v] = true;
            }
        }
        for i in 0..self.visited.len() {
            let s = self.visited[i];
            if s & 1 == 0 && !self.act.reach_out[(s / 2) as usize] {
                self.act.frontier.push(s / 2);
            }
        }
    }

    /// Makes the reachable set of the active side its terminals.
    fn assimilate(&mut self, time: u32) {
        let term = self.act.term;
        for i in 0..self.act.pending.len() {
            let v = self.act.pending[i] as usize;
            if self.side[v] == FREE && self.act.reach_out[v] {
                self.side[v] = term;
                self.join[v] = time;
            }
        }
        self.act.pending.clear();
    }

    /// Maximum flow from the active terminals, then their reachable set.
    fn saturate_from_all(&mut self) {
        self.stats[2] += 1;
        let term = self.act.term;
        let starts: Vec<u32> = (0..self.n as u32)
            .filter(|&v| {
                self.side[v as usize] == term
                    && self.g.nb(v).iter().any(|&w| self.side[w as usize] != term)
            })
            .collect();
        self.act.reach_in.fill(false);
        self.act.reach_out.fill(false);
        self.act.frontier.clear();
        self.act.pending.clear();
        self.act.count = 0;
        for v in 0..self.n {
            if self.side[v] == term {
                self.act.reach_in[v] = true;
                self.act.reach_out[v] = true;
                self.act.count += 1;
            }
        }
        // The search starts from the terminals' out-states even though they
        // are marked (marks only stop the search at targets).
        while let Some(t) = self.search(&starts) {
            self.augment(t);
            self.oth.dirty = true;
        }
        self.commit();
        self.act.dirty = false;
    }

    /// Recomputes the other side's reachable set (after the flow changed).
    fn refresh_other(&mut self) {
        if self.oth.dirty {
            self.swap_roles();
            self.saturate_from_all();
            self.swap_roles();
        }
    }

    fn refresh_active(&mut self) {
        if self.act.dirty {
            self.saturate_from_all();
        }
    }

    /// A node to pierce on the active side: a frontier node not adjacent to
    /// the other terminals; non-augmenting first, then by inertial key.
    fn pick(&mut self) -> Option<u32> {
        self.refresh_other();
        let oterm = self.oth.term;
        let mut pick: Option<(bool, u32, u32)> = None;
        let mut fr = std::mem::take(&mut self.act.frontier);
        fr.retain(|&v| self.side[v as usize] == FREE && !self.act.reach_out[v as usize]);
        fr.sort_unstable();
        fr.dedup();
        for &v in &fr {
            if self.g.nb(v).iter().any(|&w| self.side[w as usize] == oterm) {
                continue;
            }
            let aug = self.oth.reach_in[v as usize];
            let c = (aug, self.key(&self.act, v), v);
            if pick.is_none_or(|p| c < p) {
                pick = Some(c);
            }
        }
        self.act.frontier = fr;
        pick.map(|p| p.2)
    }

    /// Runs one direction. `order` is the inertial order (local ids).
    /// Returns the best cut satisfying the balance, if any.
    pub fn run(&mut self, order: &[u32], init: usize, min_balance: f64) -> Option<Cut> {
        let n = self.n;
        if n < 3 {
            return None;
        }
        self.reset();
        for (i, &v) in order.iter().enumerate() {
            self.pos[v as usize] = i as u32;
        }
        let k = init.clamp(1, n / 3);
        for &v in &order[..k] {
            self.side[v as usize] = 1;
        }
        // Sinks: the last k, minus those adjacent to a source (an edge
        // between terminals would carry unbounded flow).
        for &v in &order[n - k..] {
            if self.g.nb(v).iter().all(|&w| self.side[w as usize] != 1) {
                self.side[v as usize] = 2;
            }
        }
        if !(0..n).any(|v| self.side[v] == 2) {
            return None;
        }
        self.act.dirty = true;
        self.oth.dirty = true;
        let mut best: Option<Best> = None;
        let mut time = 0u32;
        loop {
            time += 1;
            self.refresh_active();
            self.refresh_other();
            // Grow the side whose reachable set is smaller.
            if self.oth.count < self.act.count {
                self.swap_roles();
            }
            self.assimilate(time);
            let flow = self.flow as usize;
            let a = self.act.count;
            debug_assert!(a + flow <= n);
            let b = n - a - flow;
            let small = a.min(b) as u32;
            if small as f64 >= min_balance * (n - flow) as f64 && better(flow as u32, small, &best)
            {
                best = Some(Best {
                    flow: flow as u32,
                    small,
                    term: self.act.term,
                    time,
                });
            }
            // No later cut can do better than flow / ((n - flow) / 2).
            if let Some(bb) = best
                && (flow as u64) * 2 * (bb.small as u64) >= (bb.flow as u64) * ((n - flow) as u64)
            {
                break;
            }
            // Pierce the smaller side, else the other one.
            let x = match self.pick() {
                Some(x) => x,
                None => {
                    self.swap_roles();
                    self.refresh_active();
                    self.assimilate(time);
                    match self.pick() {
                        Some(x) => x,
                        None => break,
                    }
                }
            };
            self.stats[3] += 1;
            self.side[x as usize] = self.act.term;
            self.join[x as usize] = time + 1;
            if !self.act.reach_out[x as usize] {
                self.act.count += 1;
            }
            self.act.reach_in[x as usize] = true;
            self.act.reach_out[x as usize] = true;
            loop {
                match self.search(&[x]) {
                    Some(t) => {
                        self.augment(t);
                        self.oth.dirty = true;
                    }
                    None => {
                        self.commit();
                        break;
                    }
                }
            }
        }
        let bb = best?;
        // Rebuild: the side is the terminals of `bb.term` joined by `bb.time`.
        let in_a = |v: usize| self.side[v] == bb.term && self.join[v] <= bb.time;
        let mut cut = Cut::default();
        let mut mark = vec![0u8; n];
        for v in 0..n {
            if in_a(v) {
                mark[v] = 1;
            }
        }
        for v in 0..n {
            if mark[v] == 1 {
                for &w in self.g.nb(v as u32) {
                    if mark[w as usize] == 0 {
                        mark[w as usize] = 2;
                    }
                }
            }
        }
        for (v, &m) in mark.iter().enumerate() {
            match m {
                1 => cut.a.push(v as u32),
                2 => cut.sep.push(v as u32),
                _ => cut.b.push(v as u32),
            }
        }
        debug_assert_eq!(
            cut.sep.len(),
            bb.flow as usize,
            "separator size is not the flow"
        );
        Some(cut)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn grid(w: u32, h: u32) -> (Vec<u32>, Vec<u32>) {
        let mut lists = vec![Vec::new(); (w * h) as usize];
        for y in 0..h {
            for x in 0..w {
                let i = y * w + x;
                if x + 1 < w {
                    lists[i as usize].push(i + 1);
                    lists[(i + 1) as usize].push(i);
                }
                if y + 1 < h {
                    lists[i as usize].push(i + w);
                    lists[(i + w) as usize].push(i);
                }
            }
        }
        let mut first_out = vec![0];
        let mut head = Vec::new();
        for l in &mut lists {
            l.sort();
            head.extend_from_slice(l);
            first_out.push(head.len() as u32);
        }
        (first_out, head)
    }

    #[test]
    fn grid_cut_is_a_column() {
        let (w, h) = (40u32, 25u32);
        let (f, hd) = grid(w, h);
        let g = LocalGraph {
            first_out: &f,
            head: &hd,
        };
        // Order by x then y.
        let mut order: Vec<u32> = (0..w * h).collect();
        order.sort_by_key(|&i| (i % w, i / w));
        for init in [1, 10, 100] {
            let mut fc = FlowCutter::new(&g);
            let c = fc.run(&order, init, 0.2).expect("a cut");
            eprintln!(
                "init {init}: sep {} sides {} {} stats {:?}",
                c.sep.len(),
                c.a.len(),
                c.b.len(),
                fc.stats
            );
            assert_eq!(c.sep.len(), h as usize, "init {init}");
            assert!(c.a.len().min(c.b.len()) >= (w * h) as usize * 2 / 5);
            // Separates.
            let mut side = vec![0u8; (w * h) as usize];
            for &v in &c.a {
                side[v as usize] = 1;
            }
            for &v in &c.b {
                side[v as usize] = 2;
            }
            for v in 0..w * h {
                for &u in g.nb(v) {
                    assert!(!(side[v as usize] == 1 && side[u as usize] == 2));
                }
            }
        }
    }
}
