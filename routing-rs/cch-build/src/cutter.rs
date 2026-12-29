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

/// Refresh `oth` reachability lazily every `OTH_REFRESH_STRIDE` augmentations
/// (or on `time == 1` / when `act` catches up to `oth.count`), eliminating
/// O(flow * n) redundant full-graph re-traversals of the large side while
/// preserving cut quality.
const OTH_REFRESH_STRIDE: u32 = 8;

// Packed 1-byte per-node state: fits all hot search & reachability flags in L3
// (~13.5 MB for France vs ~200+ MB across separate side/reach/stamp arrays).
// Bit 0 distinguishes free nodes from terminals; bit 1 encodes `HAS_FLOW` on
// free nodes (`flow_in[v] != NONE`, invariant under `swap_roles`) and terminal
// id on terminals (`TERM1` vs `TERM2`). Terminals always have all upper bits 0
// during search, so `fw == oth_term` is an exact single-byte compare.
const IS_TERM: u8 = 0b0000_0001;
const HAS_FLOW: u8 = 0b0000_0010;
const TERM1: u8 = 0b0000_0001;
const TERM2: u8 = 0b0000_0011;
const R1_IN: u8 = 0b0000_0100;
const R1_OUT: u8 = 0b0000_1000;
const R2_IN: u8 = 0b0001_0000;
const R2_OUT: u8 = 0b0010_0000;
const VIS_IN: u8 = 0b0100_0000;
const VIS_OUT: u8 = 0b1000_0000;
const VIS_MASK: u8 = VIS_IN | VIS_OUT;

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
        let i = v as usize;
        unsafe {
            let b = *self.first_out.get_unchecked(i) as usize;
            let e = *self.first_out.get_unchecked(i + 1) as usize;
            self.head.get_unchecked(b..e)
        }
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
    ri_bit: u8,
    ro_bit: u8,
    /// Terminal nodes that still have (or recently had) a non-terminal neighbour.
    boundary: Vec<u32>,
    /// Free nodes whose `ri_bit` or `ro_bit` is currently set (each at most once).
    /// After `assimilate`, every remaining entry is a frontier node (`ri` set, `ro` clear).
    reached: Vec<u32>,
    /// Number of terminals belonging to this side.
    term_count: usize,
    /// Nodes whose out-state is reachable (terminals included).
    count: usize,
    dirty: bool,
    boundary_dirty: bool,
    /// Projection key: smaller is closer to this side's end.
    key_flip: bool,
}

impl Side {
    fn new(term: u8, ri_bit: u8, ro_bit: u8, key_flip: bool) -> Self {
        Side {
            term,
            ri_bit,
            ro_bit,
            boundary: Vec::new(),
            reached: Vec::new(),
            term_count: 0,
            count: 0,
            dirty: false,
            boundary_dirty: false,
            key_flip,
        }
    }
}

/// Reusable allocations for [`FlowCutter`] across subgraphs of varying sizes.
pub struct FlowCutterScratch {
    flags: Vec<u8>,
    join: Vec<u32>,
    flow_in: Vec<u32>,
    flow_out: Vec<u32>,
    act: Side,
    oth: Side,
    dfs_stack: Vec<(u32, u32)>,
    queue: Vec<u32>,
    visited: Vec<u32>,
    pos: Vec<u32>,
}

impl Default for FlowCutterScratch {
    fn default() -> Self {
        FlowCutterScratch {
            flags: Vec::new(),
            join: Vec::new(),
            flow_in: Vec::new(),
            flow_out: Vec::new(),
            act: Side::new(TERM1, R1_IN, R1_OUT, false),
            oth: Side::new(TERM2, R2_IN, R2_OUT, true),
            dfs_stack: Vec::new(),
            queue: Vec::new(),
            visited: Vec::new(),
            pos: Vec::new(),
        }
    }
}

/// Scratch for one direction.
pub struct FlowCutter<'g> {
    g: &'g LocalGraph<'g>,
    n: usize,
    flags: Vec<u8>,
    join: Vec<u32>,
    flow_in: Vec<u32>,
    flow_out: Vec<u32>,
    flow: u32,
    /// The side currently in the source role, and the other.
    act: Side,
    oth: Side,
    // Search scratch: explicit DFS path stack (state, next_edge_idx) and visited states.
    dfs_stack: Vec<(u32, u32)>,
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
        Self::with_scratch(g, FlowCutterScratch::default())
    }

    /// Reuses allocations from `scratch` for `g`.
    pub fn with_scratch(g: &'g LocalGraph<'g>, mut s: FlowCutterScratch) -> Self {
        let n = g.n();
        // Release oversized top-level slabs (>512K nodes) once a worker finishes
        // a large cut so peak RSS stays bounded on 8–64 core machines, while
        // avoiding mmap/munmap churn on all mid/small subgraphs.
        if s.flags.capacity() > 524_288 && n < s.flags.capacity() / 2 {
            s = FlowCutterScratch::default();
        }
        s.flags.resize(n, 0);
        s.join.resize(n, 0);
        s.flow_in.resize(n, NONE);
        s.flow_out.resize(n, NONE);
        s.pos.resize(n, 0);
        FlowCutter {
            g,
            n,
            flags: s.flags,
            join: s.join,
            flow_in: s.flow_in,
            flow_out: s.flow_out,
            flow: 0,
            act: s.act,
            oth: s.oth,
            dfs_stack: s.dfs_stack,
            queue: s.queue,
            visited: s.visited,
            pos: s.pos,
            stats: [0; 4],
        }
    }

    /// Extracts the backing allocations for reuse on another subgraph.
    pub fn into_scratch(self) -> FlowCutterScratch {
        FlowCutterScratch {
            flags: self.flags,
            join: self.join,
            flow_in: self.flow_in,
            flow_out: self.flow_out,
            act: self.act,
            oth: self.oth,
            dfs_stack: self.dfs_stack,
            queue: self.queue,
            visited: self.visited,
            pos: self.pos,
        }
    }

    fn reset(&mut self) {
        self.flags.fill(0);
        #[cfg(debug_assertions)]
        {
            self.join.fill(u32::MAX);
            self.flow_in.fill(NONE);
            self.flow_out.fill(NONE);
        }
        self.flow = 0;
        for s in [&mut self.act, &mut self.oth] {
            s.boundary.clear();
            s.reached.clear();
            s.term_count = 0;
            s.count = 0;
            s.dirty = false;
            s.boundary_dirty = false;
        }
        if self.act.term != TERM1 {
            self.swap_roles();
        }
    }

    /// Reverses the flow and exchanges the roles of the two sides.
    fn swap_roles(&mut self) {
        std::mem::swap(&mut self.act, &mut self.oth);
        std::mem::swap(&mut self.flow_in, &mut self.flow_out);
    }

    #[inline(always)]
    fn key(&self, side: &Side, v: u32) -> u32 {
        let p = unsafe { *self.pos.get_unchecked(v as usize) };
        if side.key_flip {
            (self.n as u32 - 1) - p
        } else {
            p
        }
    }

    /// Clears `VIS_IN | VIS_OUT` bits set during DFS.
    #[inline]
    fn clear_vis(&mut self) {
        let flags = self.flags.as_mut_ptr();
        for &s in &self.visited {
            unsafe {
                *flags.add((s >> 1) as usize) &= !VIS_MASK;
            }
        }
    }

    /// Augments along the current `dfs_stack` ending at `sink_t` and marks all
    /// intermediate free vertices dead (`VIS_IN | VIS_OUT`) for the rest of the
    /// current multi-path DFS pass.
    #[inline]
    fn augment_stack(&mut self, sink_t: u32) {
        let flags = self.flags.as_mut_ptr();
        let flow_in = self.flow_in.as_mut_ptr();
        let flow_out = self.flow_out.as_mut_ptr();
        let len = self.dfs_stack.len();
        let mut prev = unsafe { self.dfs_stack.get_unchecked(0).0 };
        for idx in 1..=len {
            let cur = if idx < len {
                unsafe { self.dfs_stack.get_unchecked(idx).0 }
            } else {
                sink_t
            };
            let u = prev >> 1;
            let v = cur >> 1;
            if (prev & 1) == 1 {
                if (cur & 1) == 1 || u != v {
                    // Forward edge u_out -> v_in (and when cur & 1 == 1, straight
                    // through flow-free v_in -> v_out).
                    if (unsafe { *flags.add(u as usize) } & IS_TERM) == 0 {
                        unsafe { *flow_out.add(u as usize) = v };
                    }
                    let fv = unsafe { *flags.add(v as usize) };
                    if (fv & IS_TERM) == 0 {
                        unsafe {
                            *flow_in.add(v as usize) = u;
                            *flags.add(v as usize) = fv | HAS_FLOW;
                        }
                    }
                } else {
                    // Reverse node arc v_out -> v_in: v loses its flow path.
                    unsafe {
                        *flags.add(v as usize) &= !HAS_FLOW;
                        #[cfg(debug_assertions)]
                        {
                            *flow_in.add(v as usize) = NONE;
                            *flow_out.add(v as usize) = NONE;
                        }
                    }
                }
            }
            prev = cur;
        }
        self.flow += 1;
        self.oth.dirty = true;
        for idx in 1..len {
            let v = (unsafe { self.dfs_stack.get_unchecked(idx).0 } >> 1) as usize;
            unsafe {
                *flags.add(v) |= VIS_MASK;
            }
        }
    }

    /// Commits the states of the last (failed) search as reachable.
    fn commit(&mut self) {
        let ri = self.act.ri_bit;
        let ro = self.act.ro_bit;
        let rmask = ri | ro;
        let flags = self.flags.as_mut_ptr();
        for i in 0..self.visited.len() {
            let s = unsafe { *self.visited.get_unchecked(i) };
            let v = (s >> 1) as usize;
            let f = unsafe { *flags.add(v) };
            if (f & IS_TERM) != 0 {
                continue;
            }
            if s & 1 == 1 {
                if (f & ro) == 0 {
                    if (f & ri) == 0 {
                        self.act.reached.push(v as u32);
                    }
                    unsafe {
                        *flags.add(v) = f | rmask;
                    }
                    self.act.count += 1;
                } else if (f & ri) == 0 {
                    unsafe {
                        *flags.add(v) = f | ri;
                    }
                }
            } else if (f & ri) == 0 {
                if (f & ro) == 0 {
                    self.act.reached.push(v as u32);
                }
                unsafe {
                    *flags.add(v) = f | ri;
                }
            }
        }
    }

    /// Makes the reachable (`ro`) set of the active side its terminals,
    /// compacting `act.reached` in place to hold only the remaining frontier.
    fn assimilate(&mut self, time: u32) {
        let term = self.act.term;
        let ro = self.act.ro_bit;
        let mut keep = 0usize;
        let mut added = false;
        let len = self.act.reached.len();
        for i in 0..len {
            let v = unsafe { *self.act.reached.get_unchecked(i) };
            let vi = v as usize;
            let f = unsafe { *self.flags.get_unchecked(vi) };
            if (f & IS_TERM) != 0 {
                continue;
            }
            if (f & ro) != 0 {
                unsafe {
                    *self.flags.get_unchecked_mut(vi) = term;
                    *self.join.get_unchecked_mut(vi) = time;
                }
                self.act.term_count += 1;
                self.act.boundary.push(v);
                added = true;
            } else {
                unsafe { *self.act.reached.get_unchecked_mut(keep) = v };
                keep += 1;
            }
        }
        self.act.reached.truncate(keep);
        if added {
            self.act.boundary_dirty = true;
        }
    }

    /// Clears the active side's reachability bits in O(|reached|) and prunes
    /// interior nodes from `act.boundary` if new terminals were added.
    fn clear_active_reach_and_prune_boundary(&mut self) {
        let clear = !(self.act.ri_bit | self.act.ro_bit);
        let flags = self.flags.as_mut_ptr();
        for &v in &self.act.reached {
            unsafe {
                *flags.add(v as usize) &= clear;
            }
        }
        self.act.reached.clear();
        self.act.count = self.act.term_count;
        if self.act.boundary_dirty {
            let term = self.act.term;
            let g = self.g;
            let flags_ref = &self.flags;
            self.act.boundary.retain(|&v| {
                g.nb(v)
                    .iter()
                    .any(|&w| unsafe { *flags_ref.get_unchecked(w as usize) } != term)
            });
            self.act.boundary_dirty = false;
        }
    }

    /// Multi-path residual DFS from `starts` (skipping states already marked
    /// reachable for `act`), augmenting all vertex-disjoint paths found in each
    /// O(n + m) pass without resetting `VIS`, then committing the final failed
    /// pass directly.
    ///
    /// At low-degree branch points (`deg <= 8` with `>= 2` unvisited neighbours),
    /// chooses the neighbour closest to the sink along the inertial projection
    /// (`pos[w] ^ flip_mask`) so augmenting paths stay short and parallel rather
    /// than snaking across the 2D graph.
    fn saturate_from(&mut self, starts: &[u32]) {
        let oth_term = self.oth.term;
        let in_reject = IS_TERM | self.act.ri_bit | VIS_IN;
        let out_reject = IS_TERM | self.act.ro_bit | VIS_OUT;
        let fast_out_reject = out_reject | HAS_FLOW;
        let rev_mask = in_reject | HAS_FLOW;
        let flip_mask = if self.act.key_flip { u32::MAX } else { 0 };
        let first_out = self.g.first_out.as_ptr();
        let head = self.g.head.as_ptr();
        let pos = self.pos.as_ptr();
        let single_start = starts.len() == 1;
        loop {
            self.visited.clear();
            self.stats[0] += 1;
            let mut augmented = 0u32;
            let mut states_visited = 0u64;
            for &start_v in starts {
                let start_b = unsafe { *first_out.add(start_v as usize) };
                self.dfs_stack.clear();
                self.dfs_stack.push(((start_v << 1) | 1, start_b));
                while let Some(&(s, mut edge_i)) = self.dfs_stack.last() {
                    if (s & 1) == 0 {
                        // Passive in-state breadcrumb for augment_stack.
                        self.dfs_stack.pop();
                        continue;
                    }
                    let v = (s >> 1) as usize;
                    let b = unsafe { *first_out.add(v) };
                    let e = unsafe { *first_out.add(v + 1) };
                    let flags = self.flags.as_mut_ptr();
                    let flow_in = self.flow_in.as_ptr();
                    let mut pushed = false;
                    let mut sink_t: Option<u32> = None;
                    if edge_i < e && (e - b) <= 8 {
                        // Guided selection on low-degree vertices: scan only from
                        // `edge_i..e` (skipping already-exhausted prefix), check for
                        // an immediate sink, else pick the unvisited neighbour closest
                        // to the sink side. When only 1 candidate remains, advance
                        // `edge_i = e` immediately to avoid re-scanning on backtrack.
                        let mut best_w = 0u32;
                        let mut best_fw = 0u8;
                        let mut best_i = e;
                        let mut best_key = 0u32;
                        let mut first_unvis = e;
                        let mut cands = 0u32;
                        for i in edge_i..e {
                            let w = unsafe { *head.add(i as usize) };
                            let fw = unsafe { *flags.add(w as usize) };
                            if (fw & in_reject) == 0 {
                                if cands == 0 {
                                    best_w = w;
                                    best_fw = fw;
                                    best_i = i;
                                    first_unvis = i;
                                    cands = 1;
                                } else {
                                    if cands == 1 {
                                        best_key = unsafe { *pos.add(best_w as usize) } ^ flip_mask;
                                    }
                                    let k = unsafe { *pos.add(w as usize) } ^ flip_mask;
                                    if k > best_key {
                                        best_key = k;
                                        best_w = w;
                                        best_fw = fw;
                                        best_i = i;
                                    }
                                    cands += 1;
                                }
                            } else if fw == oth_term {
                                sink_t = Some(w << 1);
                                break;
                            }
                        }
                        if sink_t.is_none() {
                            if cands > 0 {
                                let next_edge_i = if cands == 1 {
                                    e
                                } else if best_i == first_unvis {
                                    first_unvis + 1
                                } else {
                                    first_unvis
                                };
                                unsafe {
                                    self.dfs_stack.last_mut().unwrap_unchecked().1 = next_edge_i;
                                }
                                let w = best_w;
                                let wi = w as usize;
                                let fw = best_fw;
                                states_visited += 1;
                                debug_assert_eq!(
                                    (fw & HAS_FLOW) != 0,
                                    unsafe { *flow_in.add(wi) } != NONE
                                );
                                if (fw & fast_out_reject) == 0 {
                                    unsafe { *flags.add(wi) = fw | VIS_IN | VIS_OUT };
                                    let wo = (w << 1) | 1;
                                    self.visited.push(wo);
                                    self.dfs_stack.push((wo, unsafe { *first_out.add(wi) }));
                                    continue;
                                }
                                unsafe { *flags.add(wi) = fw | VIS_IN };
                                self.visited.push(w << 1);
                                if (fw & HAS_FLOW) == 0 {
                                    if cands > 1 {
                                        pushed = true;
                                    } else {
                                        edge_i = e;
                                    }
                                } else {
                                    let f = unsafe { *flow_in.add(wi) };
                                    let fi = f as usize;
                                    let ff = unsafe { *flags.add(fi) };
                                    if (ff & out_reject) == 0 {
                                        unsafe { *flags.add(fi) = ff | VIS_OUT };
                                        let uo = (f << 1) | 1;
                                        self.visited.push(uo);
                                        self.dfs_stack.push((w << 1, u32::MAX));
                                        self.dfs_stack.push((uo, unsafe { *first_out.add(fi) }));
                                        pushed = true;
                                    } else if ff == oth_term {
                                        self.dfs_stack.push((w << 1, u32::MAX));
                                        sink_t = Some((f << 1) | 1);
                                    } else if cands > 1 {
                                        pushed = true;
                                    } else {
                                        edge_i = e;
                                    }
                                }
                            } else {
                                edge_i = e;
                            }
                        }
                    } else {
                        while edge_i < e {
                            let w = unsafe { *head.add(edge_i as usize) };
                            edge_i += 1;
                            let wi = w as usize;
                            let fw = unsafe { *flags.add(wi) };
                            if (fw & in_reject) == 0 {
                                states_visited += 1;
                                debug_assert_eq!(
                                    (fw & HAS_FLOW) != 0,
                                    unsafe { *flow_in.add(wi) } != NONE
                                );
                                if (fw & fast_out_reject) == 0 {
                                    unsafe { *flags.add(wi) = fw | VIS_IN | VIS_OUT };
                                    let wo = (w << 1) | 1;
                                    self.visited.push(wo);
                                    unsafe {
                                        self.dfs_stack.last_mut().unwrap_unchecked().1 = edge_i;
                                    }
                                    self.dfs_stack.push((wo, unsafe { *first_out.add(wi) }));
                                    pushed = true;
                                    break;
                                }
                                unsafe { *flags.add(wi) = fw | VIS_IN };
                                self.visited.push(w << 1);
                                if (fw & HAS_FLOW) != 0 {
                                    let f = unsafe { *flow_in.add(wi) };
                                    let fi = f as usize;
                                    let ff = unsafe { *flags.add(fi) };
                                    if (ff & out_reject) == 0 {
                                        unsafe { *flags.add(fi) = ff | VIS_OUT };
                                        let uo = (f << 1) | 1;
                                        self.visited.push(uo);
                                        unsafe {
                                            self.dfs_stack.last_mut().unwrap_unchecked().1 = edge_i;
                                        }
                                        self.dfs_stack.push((w << 1, u32::MAX));
                                        self.dfs_stack.push((uo, unsafe { *first_out.add(fi) }));
                                        pushed = true;
                                        break;
                                    } else if ff == oth_term {
                                        unsafe {
                                            self.dfs_stack.last_mut().unwrap_unchecked().1 = edge_i;
                                        }
                                        self.dfs_stack.push((w << 1, u32::MAX));
                                        sink_t = Some((f << 1) | 1);
                                        break;
                                    }
                                }
                            } else if fw == oth_term {
                                unsafe {
                                    self.dfs_stack.last_mut().unwrap_unchecked().1 = edge_i;
                                }
                                sink_t = Some(w << 1);
                                break;
                            }
                        }
                    }
                    if let Some(t) = sink_t {
                        self.augment_stack(t);
                        augmented += 1;
                        if single_start {
                            break;
                        }
                        self.dfs_stack.truncate(1);
                        continue;
                    }
                    if pushed {
                        continue;
                    }
                    // All outgoing edges tried; try reverse node arc v_out -> v_in once.
                    if edge_i == e {
                        unsafe { self.dfs_stack.last_mut().unwrap_unchecked().1 = u32::MAX };
                        let fv = unsafe { *flags.add(v) };
                        if (fv & rev_mask) == HAS_FLOW {
                            let f = unsafe { *flow_in.add(v) };
                            debug_assert_ne!(f, NONE);
                            states_visited += 1;
                            unsafe { *flags.add(v) = fv | VIS_IN };
                            self.visited.push((v as u32) << 1);
                            let fi = f as usize;
                            let ff = unsafe { *flags.add(fi) };
                            if (ff & out_reject) == 0 {
                                unsafe { *flags.add(fi) = ff | VIS_OUT };
                                let uo = (f << 1) | 1;
                                self.visited.push(uo);
                                self.dfs_stack.push(((v as u32) << 1, u32::MAX));
                                self.dfs_stack.push((uo, unsafe { *first_out.add(fi) }));
                                continue;
                            } else if ff == oth_term {
                                self.dfs_stack.push(((v as u32) << 1, u32::MAX));
                                self.augment_stack((f << 1) | 1);
                                augmented += 1;
                                if single_start {
                                    break;
                                }
                                self.dfs_stack.truncate(1);
                                continue;
                            }
                        }
                    }
                    self.dfs_stack.pop();
                }
            }
            self.stats[1] += states_visited;
            self.clear_vis();
            if augmented == 0 {
                self.commit();
                return;
            }
            if single_start && self.try_extend_reachability_from(starts[0]) {
                return;
            }
        }
    }

    /// Maximum flow from all active terminals, then commits their reachable set.
    fn saturate_from_all(&mut self) {
        self.stats[2] += 1;
        self.clear_active_reach_and_prune_boundary();
        self.act.boundary.sort_unstable();
        self.act.boundary.dedup();
        let starts = std::mem::take(&mut self.act.boundary);
        self.saturate_from(&starts);
        self.act.boundary = starts;
        self.act.dirty = false;
    }

    /// Traverses the active side's residual network from `self.queue` when the
    /// flow is already maximum (no augmenting path exists): zero `visited`,
    /// zero `VIS` cleanup, direct `in -> out` stepping.
    fn traverse_reach_max_flow(&mut self) {
        let ri = self.act.ri_bit;
        let ro = self.act.ro_bit;
        let oth_term = self.oth.term;
        let in_mask = IS_TERM | ri;
        let out_mask = IS_TERM | ro;
        let rev_mask = in_mask | HAS_FLOW;
        let flags = self.flags.as_mut_ptr();
        let first_out = self.g.first_out.as_ptr();
        let head = self.g.head.as_ptr();
        let flow_in = self.flow_in.as_ptr();
        let mut states = 0u64;
        while let Some(v) = self.queue.pop() {
            states += 1;
            let vi = v as usize;
            let b = unsafe { *first_out.add(vi) } as usize;
            let e = unsafe { *first_out.add(vi + 1) } as usize;
            for i in b..e {
                let w = unsafe { *head.add(i) };
                let wi = w as usize;
                let fw = unsafe { *flags.add(wi) };
                debug_assert_ne!(fw, oth_term);
                if (fw & in_mask) == 0 {
                    states += 1;
                    debug_assert_eq!((fw & HAS_FLOW) != 0, unsafe { *flow_in.add(wi) } != NONE);
                    if (fw & HAS_FLOW) == 0 {
                        if (fw & ro) == 0 {
                            self.act.reached.push(w);
                            unsafe {
                                *flags.add(wi) = fw | ri | ro;
                            }
                            self.act.count += 1;
                            self.queue.push(w);
                        } else {
                            unsafe {
                                *flags.add(wi) = fw | ri;
                            }
                        }
                    } else {
                        let f = unsafe { *flow_in.add(wi) };
                        if (fw & ro) == 0 {
                            self.act.reached.push(w);
                        }
                        unsafe {
                            *flags.add(wi) = fw | ri;
                        }
                        let fi = f as usize;
                        let ff = unsafe { *flags.add(fi) };
                        debug_assert_ne!(ff, oth_term);
                        if (ff & out_mask) == 0 {
                            if (ff & ri) == 0 {
                                self.act.reached.push(f);
                            }
                            unsafe {
                                *flags.add(fi) = ff | ro;
                            }
                            self.act.count += 1;
                            self.queue.push(f);
                        }
                    }
                }
            }
            // Reverse node arc when v is free, carries flow, and v_in not yet reached.
            let fv = unsafe { *flags.add(vi) };
            if (fv & rev_mask) == HAS_FLOW {
                let f = unsafe { *flow_in.add(vi) };
                debug_assert_ne!(f, NONE);
                states += 1;
                unsafe {
                    *flags.add(vi) = fv | ri;
                }
                let fi = f as usize;
                let ff = unsafe { *flags.add(fi) };
                debug_assert_ne!(ff, oth_term);
                if (ff & out_mask) == 0 {
                    if (ff & ri) == 0 {
                        self.act.reached.push(f);
                    }
                    unsafe {
                        *flags.add(fi) = ff | ro;
                    }
                    self.act.count += 1;
                    self.queue.push(f);
                }
            }
        }
        self.stats[1] += states;
    }

    /// Attempts to extend the active side's reachable set from `x` assuming no
    /// augmenting path exists (fast zero-VIS, zero-pos pass). If an `oth`
    /// terminal is encountered, rolls back all reachability modifications cleanly
    /// and returns `false` so the caller can run `saturate_from(&[x])`.
    fn try_extend_reachability_from(&mut self, x: u32) -> bool {
        let ri = self.act.ri_bit;
        let ro = self.act.ro_bit;
        let oth_term = self.oth.term;
        let in_mask = IS_TERM | ri;
        let out_mask = IS_TERM | ro;
        let rev_mask = in_mask | HAS_FLOW;
        let flags = self.flags.as_mut_ptr();
        let first_out = self.g.first_out.as_ptr();
        let head = self.g.head.as_ptr();
        let flow_in = self.flow_in.as_ptr();
        let saved_reached_len = self.act.reached.len();
        let saved_count = self.act.count;
        self.queue.clear();
        self.queue.push(x);
        self.visited.clear(); // tracks pre-existing frontier vertices whose `ro` was set
        let mut states = 0u64;
        let mut hit_sink = false;
        'outer: while let Some(v) = self.queue.pop() {
            states += 1;
            let vi = v as usize;
            let b = unsafe { *first_out.add(vi) } as usize;
            let e = unsafe { *first_out.add(vi + 1) } as usize;
            for i in b..e {
                let w = unsafe { *head.add(i) };
                let wi = w as usize;
                let fw = unsafe { *flags.add(wi) };
                if (fw & in_mask) == 0 {
                    states += 1;
                    debug_assert_eq!((fw & HAS_FLOW) != 0, unsafe { *flow_in.add(wi) } != NONE);
                    if (fw & HAS_FLOW) == 0 {
                        if (fw & ro) == 0 {
                            self.act.reached.push(w);
                            unsafe {
                                *flags.add(wi) = fw | ri | ro;
                            }
                            self.act.count += 1;
                            self.queue.push(w);
                        } else {
                            unsafe {
                                *flags.add(wi) = fw | ri;
                            }
                        }
                    } else {
                        let f = unsafe { *flow_in.add(wi) };
                        if (fw & ro) == 0 {
                            self.act.reached.push(w);
                        }
                        unsafe {
                            *flags.add(wi) = fw | ri;
                        }
                        let fi = f as usize;
                        let ff = unsafe { *flags.add(fi) };
                        if (ff & out_mask) == 0 {
                            if (ff & ri) == 0 {
                                self.act.reached.push(f);
                            } else {
                                self.visited.push(f);
                            }
                            unsafe {
                                *flags.add(fi) = ff | ro;
                            }
                            self.act.count += 1;
                            self.queue.push(f);
                        } else if ff == oth_term {
                            hit_sink = true;
                            break 'outer;
                        }
                    }
                } else if fw == oth_term {
                    hit_sink = true;
                    break 'outer;
                }
            }
            let fv = unsafe { *flags.add(vi) };
            if (fv & rev_mask) == HAS_FLOW {
                let f = unsafe { *flow_in.add(vi) };
                debug_assert_ne!(f, NONE);
                states += 1;
                unsafe {
                    *flags.add(vi) = fv | ri;
                }
                let fi = f as usize;
                let ff = unsafe { *flags.add(fi) };
                if (ff & out_mask) == 0 {
                    if (ff & ri) == 0 {
                        self.act.reached.push(f);
                    } else {
                        self.visited.push(f);
                    }
                    unsafe {
                        *flags.add(fi) = ff | ro;
                    }
                    self.act.count += 1;
                    self.queue.push(f);
                } else if ff == oth_term {
                    hit_sink = true;
                    break 'outer;
                }
            }
        }
        self.stats[0] += 1;
        self.stats[1] += states;
        if hit_sink {
            let clear_both = !(ri | ro);
            let clear_ro = !ro;
            for i in saved_reached_len..self.act.reached.len() {
                let u = unsafe { *self.act.reached.get_unchecked(i) } as usize;
                unsafe {
                    *flags.add(u) &= clear_both;
                }
            }
            for &u in &self.visited {
                unsafe {
                    *flags.add(u as usize) &= clear_ro;
                }
            }
            self.act.reached.truncate(saved_reached_len);
            self.act.count = saved_count;
            false
        } else {
            true
        }
    }

    /// Incrementally extends the active side's reachable set from a newly pierced
    /// non-augmenting terminal `x` (where `oth.reach_in[x] == false`, so no
    /// augmenting path can exist).
    fn extend_reachability_from(&mut self, x: u32) {
        self.stats[0] += 1;
        self.queue.clear();
        self.queue.push(x);
        self.traverse_reach_max_flow();
    }

    /// Recomputes the active side's reachable set when the flow is already
    /// maximum (no augmenting path exists).
    fn recompute_reachability_max_flow(&mut self) {
        self.stats[2] += 1;
        self.stats[0] += 1;
        self.clear_active_reach_and_prune_boundary();
        self.queue.clear();
        self.queue.extend_from_slice(&self.act.boundary);
        self.traverse_reach_max_flow();
        self.act.dirty = false;
    }

    /// Recomputes the other side's reachable set (after the flow changed).
    fn refresh_other(&mut self) {
        if self.oth.dirty {
            self.swap_roles();
            if self.oth.dirty {
                self.saturate_from_all();
            } else {
                self.recompute_reachability_max_flow();
            }
            self.swap_roles();
        }
    }

    fn refresh_active(&mut self) {
        if self.act.dirty {
            if self.oth.dirty {
                self.saturate_from_all();
            } else {
                self.recompute_reachability_max_flow();
            }
        }
    }

    /// A node to pierce on the active side: a frontier node not adjacent to
    /// the other terminals; non-augmenting first, then by inertial key.
    /// Returns `(node, may_augment)`.
    ///
    /// Precondition: `assimilate` has just run on `act`, so `act.reached`
    /// contains exactly the unique frontier nodes (`FREE`, `ri` set, `ro` clear).
    fn pick(&mut self) -> Option<(u32, bool)> {
        let oterm = self.oth.term;
        let ori = self.oth.ri_bit;
        let ari = self.act.ri_bit;
        let check = IS_TERM | ari | self.act.ro_bit;
        let mut pick: Option<(bool, u32, u32)> = None;
        for i in 0..self.act.reached.len() {
            let v = unsafe { *self.act.reached.get_unchecked(i) };
            let fv = unsafe { *self.flags.get_unchecked(v as usize) };
            debug_assert_eq!(fv & check, ari);
            if self
                .g
                .nb(v)
                .iter()
                .any(|&w| unsafe { *self.flags.get_unchecked(w as usize) } == oterm)
            {
                continue;
            }
            let aug = (fv & ori) != 0;
            let c = (aug, self.key(&self.act, v), v);
            if pick.is_none_or(|p| c < p) {
                pick = Some(c);
            }
        }
        // Return `(node, aug_hint)` where `aug_hint` is exact when `!oth.dirty`
        // and a stale hint when `oth.dirty`.
        pick.map(|p| (p.2, p.0))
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
            unsafe { *self.pos.get_unchecked_mut(v as usize) = i as u32 };
        }
        let k = init.clamp(1, n / 3);
        for &v in &order[..k] {
            unsafe {
                *self.flags.get_unchecked_mut(v as usize) = TERM1;
                *self.join.get_unchecked_mut(v as usize) = 0;
            }
        }
        self.act.term_count = k;
        // Sinks: the last k, minus those adjacent to a source (an edge
        // between terminals would carry unbounded flow).
        let mut oth_k = 0usize;
        for &v in &order[n - k..] {
            if self
                .g
                .nb(v)
                .iter()
                .all(|&w| unsafe { *self.flags.get_unchecked(w as usize) } != TERM1)
            {
                unsafe {
                    *self.flags.get_unchecked_mut(v as usize) = TERM2;
                    *self.join.get_unchecked_mut(v as usize) = 0;
                }
                oth_k += 1;
            }
        }
        if oth_k == 0 {
            return None;
        }
        self.oth.term_count = oth_k;
        for &v in &order[..k] {
            if self
                .g
                .nb(v)
                .iter()
                .any(|&w| unsafe { *self.flags.get_unchecked(w as usize) } != TERM1)
            {
                self.act.boundary.push(v);
            }
        }
        for &v in &order[n - k..] {
            if unsafe { *self.flags.get_unchecked(v as usize) } == TERM2
                && self
                    .g
                    .nb(v)
                    .iter()
                    .any(|&w| unsafe { *self.flags.get_unchecked(w as usize) } != TERM2)
            {
                self.oth.boundary.push(v);
            }
        }
        self.act.dirty = true;
        self.oth.dirty = true;
        let stride = if n >= 4096 { OTH_REFRESH_STRIDE } else { 1 };
        let mut aug_since_refresh = 0u32;
        let mut best: Option<Best> = None;
        let mut time = 0u32;
        loop {
            time += 1;
            self.refresh_active();
            let oth_max = n - self.act.count - self.flow as usize;
            let would_overshoot =
                best.is_none() && (oth_max as f64) < min_balance * (n - self.flow as usize) as f64;
            if self.oth.dirty
                && (time == 1
                    || self.act.count >= self.oth.count
                    || would_overshoot
                    || aug_since_refresh >= stride)
            {
                self.refresh_other();
                aug_since_refresh = 0;
            }
            // Grow the side whose reachable set is smaller.
            if self.oth.count < self.act.count {
                if self.oth.dirty {
                    self.refresh_other();
                    aug_since_refresh = 0;
                }
                if self.oth.count < self.act.count {
                    self.swap_roles();
                }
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
                && (flow as u64) * 2 * (bb.small as u64) > (bb.flow as u64) * ((n - flow) as u64)
            {
                break;
            }
            // Pierce the smaller side, else the other one.
            let (x, may_aug) = match self.pick() {
                Some(p) => p,
                None => {
                    self.swap_roles();
                    self.refresh_active();
                    self.assimilate(time);
                    match self.pick() {
                        Some(p) => p,
                        None => break,
                    }
                }
            };
            self.stats[3] += 1;
            let xi = x as usize;
            let fx = unsafe { *self.flags.get_unchecked(xi) };
            unsafe {
                *self.flags.get_unchecked_mut(xi) = self.act.term;
                *self.join.get_unchecked_mut(xi) = time + 1;
            }
            self.act.term_count += 1;
            self.act.boundary.push(x);
            self.act.boundary_dirty = true;
            if (fx & self.act.ro_bit) == 0 {
                self.act.count += 1;
            }
            if !may_aug {
                if !self.oth.dirty {
                    self.extend_reachability_from(x);
                } else if !self.try_extend_reachability_from(x) {
                    let flow_before = self.flow;
                    self.saturate_from(&[x]);
                    if self.flow > flow_before {
                        aug_since_refresh += self.flow - flow_before;
                    }
                }
            } else {
                let flow_before = self.flow;
                self.saturate_from(&[x]);
                if self.flow > flow_before {
                    aug_since_refresh += self.flow - flow_before;
                }
            }
        }
        let bb = best?;
        // Rebuild: the side is the terminals of `bb.term` joined by `bb.time`.
        // Reuse VIS_IN (side A) and VIS_OUT (sep) bits in `flags` (both 0 after search).
        let mut cut = Cut::default();
        for v in 0..n {
            let f = unsafe { *self.flags.get_unchecked(v) };
            if f == bb.term && unsafe { *self.join.get_unchecked(v) } <= bb.time {
                unsafe { *self.flags.get_unchecked_mut(v) = f | VIS_IN };
            }
        }
        for v in 0..n {
            if (unsafe { *self.flags.get_unchecked(v) } & VIS_IN) != 0 {
                for &w in self.g.nb(v as u32) {
                    let wi = w as usize;
                    let fw = unsafe { *self.flags.get_unchecked(wi) };
                    if (fw & VIS_MASK) == 0 {
                        unsafe { *self.flags.get_unchecked_mut(wi) = fw | VIS_OUT };
                    }
                }
            }
        }
        for v in 0..n {
            let m = unsafe { *self.flags.get_unchecked(v) } & VIS_MASK;
            match m {
                VIS_IN => cut.a.push(v as u32),
                VIS_OUT => cut.sep.push(v as u32),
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

    /// Computes an exact minimum vertex separator between disjoint,
    /// non-adjacent terminal sets `sources` and `sinks` (all other vertices
    /// have unit capacity). Returns the minimum cut `(a, sep, b)` where
    /// `sources ⊆ a`, `sinks ⊆ b`, and `|sep|` equals the max vertex-disjoint
    /// path flow. `ext_a` and `ext_b` are exterior vertex counts attached to
    /// `sources` and `sinks`, used only to choose between the source-side and
    /// sink-side minimum cuts of equal size for better global balance.
    pub fn min_node_cut(
        &mut self,
        sources: &[u32],
        sinks: &[u32],
        ext_a: usize,
        ext_b: usize,
    ) -> Option<Cut> {
        let n = self.n;
        if sources.is_empty() || sinks.is_empty() {
            return None;
        }
        self.reset();
        self.pos.fill(0);
        let mut src_count = 0usize;
        for &v in sources {
            let vi = v as usize;
            if vi >= n {
                return None;
            }
            if (self.flags[vi] & IS_TERM) == 0 {
                self.flags[vi] = TERM1;
                src_count += 1;
            }
        }
        let mut snk_count = 0usize;
        for &v in sinks {
            let vi = v as usize;
            if vi >= n {
                return None;
            }
            let f = self.flags[vi];
            if f == TERM1 {
                return None;
            }
            if f == TERM2 {
                continue;
            }
            for &w in self.g.nb(v) {
                if self.flags[w as usize] == TERM1 {
                    return None;
                }
            }
            self.flags[vi] = TERM2;
            snk_count += 1;
        }
        self.act.term_count = src_count;
        self.oth.term_count = snk_count;
        // Guide `saturate_from` straight across the graph toward `sinks` by
        // setting `pos[v] = u32::MAX - dist_to_sinks(v)` (strictly larger closer
        // to sinks; 0 if unreachable). Preserves the exact minimum cut by
        // Picard-Queyranne while avoiding unguided DFS snaking along the strip.
        self.queue.clear();
        for v in 0..n as u32 {
            let f = self.flags[v as usize];
            if f == TERM1
                && self
                    .g
                    .nb(v)
                    .iter()
                    .any(|&w| self.flags[w as usize] != TERM1)
            {
                self.act.boundary.push(v);
            } else if f == TERM2
                && self
                    .g
                    .nb(v)
                    .iter()
                    .any(|&w| self.flags[w as usize] != TERM2)
            {
                self.oth.boundary.push(v);
                self.pos[v as usize] = u32::MAX;
                self.queue.push(v);
            }
        }
        let mut qi = 0;
        while qi < self.queue.len() {
            let u = self.queue[qi];
            qi += 1;
            let next_p = self.pos[u as usize].saturating_sub(1);
            if next_p == 0 {
                continue;
            }
            for &w in self.g.nb(u) {
                let wi = w as usize;
                if self.pos[wi] == 0 && (self.flags[wi] & IS_TERM) == 0 {
                    self.pos[wi] = next_p;
                    self.queue.push(w);
                }
            }
        }
        self.act.dirty = true;
        self.oth.dirty = true;
        self.refresh_active();
        self.refresh_other();
        let flow = self.flow as usize;
        // Source-side min cut has |A| = ext_a + act.count, |B| = ext_b + (n - act.count - flow).
        // Sink-side min cut has |B| = ext_b + oth.count, |A| = ext_a + (n - oth.count - flow).
        let src_a = ext_a + self.act.count;
        let src_b = ext_b + (n - self.act.count - flow);
        let snk_b = ext_b + self.oth.count;
        let snk_a = ext_a + (n - self.oth.count - flow);
        let use_sink = snk_a.min(snk_b) > src_a.min(src_b);
        if use_sink {
            self.swap_roles();
        }
        let chosen_term = self.act.term;
        self.assimilate(1);

        let mut cut = Cut::default();
        for v in 0..n {
            let f = self.flags[v];
            if f == chosen_term {
                self.flags[v] = f | VIS_IN;
            }
        }
        for v in 0..n {
            if (self.flags[v] & VIS_IN) != 0 {
                for &w in self.g.nb(v as u32) {
                    let wi = w as usize;
                    let fw = self.flags[wi];
                    if (fw & VIS_MASK) == 0 {
                        self.flags[wi] = fw | VIS_OUT;
                    }
                }
            }
        }
        for v in 0..n {
            let m = self.flags[v] & VIS_MASK;
            match m {
                VIS_IN => {
                    if use_sink {
                        cut.b.push(v as u32);
                    } else {
                        cut.a.push(v as u32);
                    }
                }
                VIS_OUT => cut.sep.push(v as u32),
                _ => {
                    if use_sink {
                        cut.a.push(v as u32);
                    } else {
                        cut.b.push(v as u32);
                    }
                }
            }
        }
        debug_assert_eq!(
            cut.sep.len(),
            flow,
            "min_node_cut separator size is not the flow"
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

    #[test]
    fn min_node_cut_finds_exact_bottleneck() {
        let (w, h) = (30u32, 12u32);
        let (f, hd) = grid(w, h);
        let g = LocalGraph {
            first_out: &f,
            head: &hd,
        };
        let sources: Vec<u32> = (0..h).map(|y| y * w).collect();
        let sinks: Vec<u32> = (0..h).map(|y| y * w + (w - 1)).collect();
        let mut fc = FlowCutter::new(&g);
        let c = fc.min_node_cut(&sources, &sinks, 0, 0).expect("cut");
        assert_eq!(c.sep.len(), h as usize);
        let mut side = vec![0u8; (w * h) as usize];
        for &v in &c.a {
            side[v as usize] = 1;
        }
        for &v in &c.b {
            side[v as usize] = 2;
        }
        for &s in &sources {
            assert_eq!(side[s as usize], 1);
        }
        for &t in &sinks {
            assert_eq!(side[t as usize], 2);
        }
        for v in 0..w * h {
            for &u in g.nb(v) {
                assert!(!(side[v as usize] == 1 && side[u as usize] == 2));
            }
        }
        // Check that ext_a >> ext_b picks the sink-side cut (putting more vertices in A -> wait,
        // more interior vertices in B to balance ext_a > ext_b).
        let c_bal = fc.min_node_cut(&sources, &sinks, 10_000, 0).expect("cut");
        assert_eq!(c_bal.sep.len(), h as usize);
        assert!(c_bal.b.len() > c_bal.a.len());
    }
}
