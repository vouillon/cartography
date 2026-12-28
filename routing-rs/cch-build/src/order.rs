//! Nested-dissection order.
//!
//! 1. **Reduction** ([`crate::reduce`], `reduce`): trees hanging off the
//!    graph are peeled, chains of degree-2 nodes become single edges; only
//!    the core is dissected.
//! 2. **Dissection** of the core. A part of the graph is split as follows:
//!    - a part of at most `leaf_size` nodes is a *leaf cell*, ordered by a
//!      greedy minimum-degree elimination inside the cell;
//!    - a disconnected part is split into its connected components (no
//!      separator needed); small components are packed together into leaf
//!      cells (a disconnected cell is harmless);
//!    - a connected part is cut by a node separator, the best over
//!      `directions` inertial directions (projections on lines at angles
//!      `k π / directions`):
//!      - [`Cutter::FlowCutter`]: incremental max-flow from the two ends of
//!        the inertial order, keeping the cut of least expansion with a
//!        balance floor ([`crate::cutter`]);
//!      - [`Cutter::Inertial`]: the first and last `source_fraction` of the
//!        order as sources and sinks, a unit-capacity minimum edge cut,
//!        turned into a node separator by a minimum vertex cover
//!        ([`crate::flow`]); the smallest separator wins.
//!
//!    The two sides minus the separator are dissected recursively, in
//!    parallel threads for large parts (`threads`).
//! 3. **Splicing**: removed nodes go to the lowest ranks of the tree node
//!    that owns what they hang from: peeled trees (in peel order: no fill)
//!    first, then chains (nested bisection of each chain, so that its
//!    elimination tree is logarithmic). A chain goes to the deeper of the
//!    owners of its two ends (one is an ancestor of the other, since the
//!    chain is a core edge). Trees that are whole components become leaf
//!    cells under the root.
//!
//! Ranks are given in post-order: the children of a tree node first, then
//! its own nodes (spliced nodes, then separator or cell). Separators
//! therefore get the highest ranks of their part, and every tree node covers
//! a contiguous rank range (see [`cch::SeparatorTree`]).
//!
//! Deterministic for any number of threads: ties are broken by node id,
//! there is no hashing and no randomness, and parallel results are stitched
//! in child order.

use crate::cutter::{FlowCutter, FlowCutterScratch, LocalGraph};
use crate::flow::{self, FREE, FlowGraph, SINK, SOURCE};
use crate::reduce::{Reduced, bisection_order};
use crate::undirected::SymGraph;
use cch::{INVALID, SeparatorTree};
use std::borrow::Cow;
use std::cmp::Ordering;
use std::collections::BinaryHeap;
use std::sync::atomic::{AtomicUsize, Ordering as AtomicOrdering};
use std::sync::{Arc, Condvar, Mutex};

/// How a connected part is cut.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Cutter {
    /// Inertial flow (edge cut, then vertex cover), one flow per direction.
    Inertial,
    /// Incremental flow from the ends of the inertial order (node cuts).
    FlowCutter,
}

/// Parameters of the dissection.
#[derive(Clone, Debug)]
pub struct OrderConfig {
    /// Parts of at most this many nodes become leaf cells (1..=64).
    pub leaf_size: usize,
    /// [`Cutter::Inertial`]: fraction of a part used as each of the source
    /// and sink sets.
    pub source_fraction: f64,
    /// The cut algorithm.
    pub cutter: Cutter,
    /// Number of inertial directions (1..=16).
    pub directions: usize,
    /// Peel trees and contract chains first.
    pub reduce: bool,
    /// [`Cutter::FlowCutter`]: least share of the non-separator nodes on the
    /// smaller side.
    pub min_balance: f64,
    /// [`Cutter::FlowCutter`]: initial share of each terminal set.
    pub init_fraction: f64,
    /// Threads (0: the machine's available parallelism).
    pub threads: usize,
    /// Two-level nested dissection target leaf region size (0: monolithic).
    /// When positive and the graph exceeds this size, upper separator levels
    /// are computed by coarsening + fine boundary-strip refinement and each
    /// region of at most `region_size` nodes is dissected independently.
    pub region_size: usize,
}

impl Default for OrderConfig {
    fn default() -> Self {
        OrderConfig {
            leaf_size: 32,
            source_fraction: 0.25,
            cutter: Cutter::FlowCutter,
            directions: 4,
            reduce: true,
            min_balance: 0.2,
            init_fraction: 0.15,
            threads: 0,
            region_size: 4_000_000,
        }
    }
}

impl OrderConfig {
    /// The M7 order: inertial flow on the whole graph, four directions, one
    /// thread.
    pub fn legacy() -> Self {
        OrderConfig {
            cutter: Cutter::Inertial,
            reduce: false,
            threads: 1,
            region_size: 0,
            ..OrderConfig::default()
        }
    }

    /// The options that shape the order (all but the threads), as text: a
    /// partition made with others is not reused ([`crate::partition`]).
    pub fn key(&self) -> String {
        format!(
            "leaf {} fraction {} cutter {:?} dirs {} reduce {} balance {} init {} region {}",
            self.leaf_size,
            self.source_fraction,
            self.cutter,
            self.directions,
            self.reduce,
            self.min_balance,
            self.init_fraction,
            self.region_size
        )
    }
}

/// An order and the dissection tree that produced it.
#[derive(Clone, Debug)]
pub struct NestedDissection {
    /// Rank → node id.
    pub order: Vec<u32>,
    /// The separator tree, in rank space.
    pub tree: SeparatorTree<'static>,
}

/// A part: a connected or disconnected piece of the core graph.
struct Part {
    /// Core ids of its nodes, ascending.
    ids: Vec<u32>,
    /// Local CSR (local ids = positions in `ids`).
    first_out: Vec<u32>,
    head: Vec<u32>,
}

impl Part {
    fn n(&self) -> usize {
        self.ids.len()
    }

    /// The sub-part induced by the local ids `keep` (ascending).
    fn sub(&self, keep: &[u32], scratch: &mut Vec<u32>) -> Part {
        scratch.clear();
        scratch.resize(self.n(), INVALID);
        for (i, &v) in keep.iter().enumerate() {
            scratch[v as usize] = i as u32;
        }
        let mut first_out = Vec::with_capacity(keep.len() + 1);
        first_out.push(0);
        let mut head = Vec::new();
        for &v in keep {
            let (b, e) = (
                self.first_out[v as usize] as usize,
                self.first_out[v as usize + 1] as usize,
            );
            for &w in &self.head[b..e] {
                let l = scratch[w as usize];
                if l != INVALID {
                    head.push(l);
                }
            }
            first_out.push(head.len() as u32);
        }
        // Local ids are increasing with core ids, so lists stay sorted.
        Part {
            ids: keep.iter().map(|&v| self.ids[v as usize]).collect(),
            first_out,
            head,
        }
    }
}

/// A dissection tree in pre-order: `parent` (relative), own nodes (core ids,
/// in rank order).
#[derive(Default)]
struct Tree {
    parent: Vec<u32>,
    own: Vec<Vec<u32>>,
}

impl Tree {
    /// Appends `t` as a child subtree of node `p`.
    fn graft(&mut self, p: u32, t: Tree) {
        let off = self.parent.len() as u32;
        for (i, (q, own)) in t.parent.into_iter().zip(t.own).enumerate() {
            self.parent.push(if i == 0 { p } else { q + off });
            self.own.push(own);
        }
    }
}

struct Ctx<'a> {
    cfg: &'a OrderConfig,
    xy: &'a [(f64, f64)],
}

/// Computes a nested-dissection order of `g` using node coordinates (1e-7
/// degrees) for the inertial projections.
pub fn nested_dissection(
    g: &SymGraph,
    lon: &[i32],
    lat: &[i32],
    cfg: &OrderConfig,
) -> NestedDissection {
    let n = g.node_count();
    assert!(lon.len() == n && lat.len() == n);
    let mut cfg = cfg.clone();
    cfg.leaf_size = cfg.leaf_size.clamp(1, 64);
    cfg.source_fraction = cfg.source_fraction.clamp(0.01, 0.5);
    cfg.directions = cfg.directions.clamp(1, 16);
    cfg.min_balance = cfg.min_balance.clamp(0.0, 0.5);
    if cfg.threads == 0 {
        cfg.threads = std::thread::available_parallelism().map_or(1, |p| p.get());
    }
    if cfg.region_size > 0 && n > cfg.region_size {
        return crate::two_level::nested_dissection_two_level(g, lon, lat, &cfg);
    }
    let red = if cfg.reduce {
        Reduced::new_with_threads(g, cfg.threads)
    } else {
        Reduced::identity(g)
    };
    // Equirectangular projection around the mean latitude.
    let mean_lat = if n == 0 {
        0.0
    } else {
        lat.iter().map(|&l| l as f64).sum::<f64>() / n as f64
    };
    let k = (mean_lat * 1e-7).to_radians().cos().max(1e-6);
    let xy: Vec<(f64, f64)> = red
        .core_nodes
        .iter()
        .map(|&u| (lon[u as usize] as f64 * k, lat[u as usize] as f64))
        .collect();
    let ctx = Ctx { cfg: &cfg, xy: &xy };
    let nc = red.core_count();
    let core_tree = if nc == 0 {
        Tree::default()
    } else {
        let part = Part {
            ids: (0..nc as u32).collect(),
            first_out: red.first_out.clone(),
            head: red.head.clone(),
        };
        dissect(&ctx, part, cfg.threads)
    };
    assemble(g, &red, core_tree, &cfg)
}

/// Per-worker reusable scratch allocations (zero mmap/munmap churn across subgraphs).
#[derive(Default)]
struct WorkerScratch {
    fc: FlowCutterScratch,
    pairs: Vec<(u64, u32)>,
    proj: Vec<f64>,
    radix: Vec<u64>,
    tmp: Vec<u64>,
    order: Vec<u32>,
    sub: Vec<u32>,
}

/// Dissects a part: sequentially for 1 thread or small inputs, otherwise on a
/// shared priority work pool (largest parts first) so imbalanced splits and
/// parallel FlowCutter directions keep all worker threads saturated.
fn dissect(ctx: &Ctx, part: Part, threads: usize) -> Tree {
    const PARALLEL_MIN: usize = 2_000;
    const PARALLEL_CUT_MIN: usize = 8_000;
    if threads <= 1 || part.n() < PARALLEL_MIN {
        let mut ws = WorkerScratch::default();
        return dissect_seq(ctx, part, &mut ws);
    }

    enum ParNode {
        Pending,
        Subtree(Tree),
        Branch { own: Vec<u32>, children: Vec<usize> },
    }

    struct CutJob {
        part: Arc<Part>,
        node_id: usize,
        remaining: AtomicUsize,
        results: Mutex<Vec<Option<crate::cutter::Cut>>>,
    }

    enum Task {
        Dissect {
            node_id: usize,
            part: Part,
        },
        DissectBatch(Vec<(usize, Part)>),
        CutDir {
            job: Arc<CutJob>,
            dir: usize,
        },
        BuildSub {
            node_id: usize,
            parent: Arc<Part>,
            subset: Vec<u32>,
        },
    }

    struct WorkItem {
        priority: usize,
        seq: u64,
        task: Task,
    }
    impl PartialEq for WorkItem {
        fn eq(&self, other: &Self) -> bool {
            self.priority == other.priority && self.seq == other.seq
        }
    }
    impl Eq for WorkItem {}
    impl PartialOrd for WorkItem {
        fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
            Some(self.cmp(other))
        }
    }
    impl Ord for WorkItem {
        fn cmp(&self, other: &Self) -> Ordering {
            self.priority
                .cmp(&other.priority)
                .then_with(|| other.seq.cmp(&self.seq))
        }
    }

    struct PoolState {
        heap: BinaryHeap<WorkItem>,
        active: usize,
        next_seq: u64,
        panicked: bool,
    }

    struct Pool {
        state: Mutex<PoolState>,
        cvar: Condvar,
        nodes: Mutex<Vec<ParNode>>,
    }

    impl Pool {
        fn push_children(&self, node_id: usize, own: Vec<u32>, children: Vec<Part>) {
            let child_ids: Vec<usize> = {
                let mut nodes = self.nodes.lock().unwrap();
                let base = nodes.len();
                nodes.resize_with(base + children.len(), || ParNode::Pending);
                let ids: Vec<usize> = (base..base + children.len()).collect();
                nodes[node_id] = ParNode::Branch {
                    own,
                    children: ids.clone(),
                };
                ids
            };
            if children.is_empty() {
                return;
            }
            // Push large children individually (largest-first priority) and
            // batch small children (< PARALLEL_MIN) to avoid lock contention on
            // thousands of tiny disconnected leaf components.
            let mut items: Vec<(usize, Task)> = Vec::new();
            let mut batch: Vec<(usize, Part)> = Vec::new();
            let mut batch_nodes = 0usize;
            for (part, cid) in children.into_iter().zip(child_ids) {
                let n = part.n();
                if n >= PARALLEL_MIN {
                    items.push((n, Task::Dissect { node_id: cid, part }));
                } else {
                    batch_nodes += n;
                    batch.push((cid, part));
                    if batch_nodes >= PARALLEL_MIN || batch.len() >= 64 {
                        items.push((batch_nodes, Task::DissectBatch(std::mem::take(&mut batch))));
                        batch_nodes = 0;
                    }
                }
            }
            if !batch.is_empty() {
                items.push((batch_nodes, Task::DissectBatch(batch)));
            }
            let count = items.len();
            let mut st = self.state.lock().unwrap();
            for (priority, task) in items {
                let seq = st.next_seq;
                st.next_seq += 1;
                st.heap.push(WorkItem {
                    priority,
                    seq,
                    task,
                });
            }
            st.active += count;
            if count == 1 {
                self.cvar.notify_one();
            } else {
                self.cvar.notify_all();
            }
        }
    }

    fn push_single_part(pool: &Pool, node_id: usize, part: Part) {
        let n = part.n();
        let mut st = pool.state.lock().unwrap();
        let seq = st.next_seq;
        st.next_seq += 1;
        st.heap.push(WorkItem {
            priority: n,
            seq,
            task: Task::Dissect { node_id, part },
        });
        st.active += 1;
        pool.cvar.notify_one();
    }

    fn finish_cut_arc(
        pool: &Pool,
        p: &Arc<Part>,
        node_id: usize,
        sep: Vec<u32>,
        a: Vec<u32>,
        b: Vec<u32>,
        ws: &mut WorkerScratch,
    ) {
        const PARALLEL_SUB_MIN: usize = 65_536;
        if p.n() >= PARALLEL_SUB_MIN && !a.is_empty() && !b.is_empty() {
            let own = sep.into_iter().map(|i| p.ids[i as usize]).collect();
            let (id_a, id_b) = {
                let mut nodes = pool.nodes.lock().unwrap();
                let base = nodes.len();
                nodes.resize_with(base + 2, || ParNode::Pending);
                nodes[node_id] = ParNode::Branch {
                    own,
                    children: vec![base, base + 1],
                };
                (base, base + 1)
            };
            // Offload building `b`'s subgraph to another worker while building `a` here,
            // so upper-tree cuts overlap both subgraph extractions and start dissecting
            // each half as soon as its own CSR is ready.
            {
                let mut st = pool.state.lock().unwrap();
                let seq = st.next_seq;
                st.next_seq += 1;
                st.heap.push(WorkItem {
                    priority: b.len(),
                    seq,
                    task: Task::BuildSub {
                        node_id: id_b,
                        parent: Arc::clone(p),
                        subset: b,
                    },
                });
                st.active += 1;
                pool.cvar.notify_one();
            }
            let part_a = p.sub(&a, &mut ws.sub);
            if ws.sub.capacity() > 524_288 {
                ws.sub = Vec::new();
            }
            push_single_part(pool, id_a, part_a);
        } else {
            finish_cut(pool, p, node_id, sep, a, b, ws);
        }
    }

    fn finish_cut(
        pool: &Pool,
        p: &Part,
        node_id: usize,
        sep: Vec<u32>,
        a: Vec<u32>,
        b: Vec<u32>,
        ws: &mut WorkerScratch,
    ) {
        let children: Vec<Part> = [a, b]
            .into_iter()
            .filter(|s| !s.is_empty())
            .map(|s| p.sub(&s, &mut ws.sub))
            .collect();
        let own = sep.into_iter().map(|i| p.ids[i as usize]).collect();
        pool.push_children(node_id, own, children);
    }

    fn run_cut_dir(ctx: &Ctx, pool: &Pool, job: Arc<CutJob>, dir: usize, ws: &mut WorkerScratch) {
        let cfg = ctx.cfg;
        let k = cfg.directions;
        let g = LocalGraph {
            first_out: &job.part.first_out,
            head: &job.part.head,
        };
        let init = ((job.part.n() as f64 * cfg.init_fraction) as usize).max(1);
        inertial_order_into(ctx, &job.part, dir, k, ws);
        let mut fc = FlowCutter::with_scratch(&g, std::mem::take(&mut ws.fc));
        let res = fc.run(&ws.order, init, cfg.min_balance);
        ws.fc = fc.into_scratch();
        if ws.proj.capacity() > 524_288 {
            ws.proj = Vec::new();
            ws.radix = Vec::new();
            ws.tmp = Vec::new();
            ws.order = Vec::new();
        }
        if ws.sub.capacity() > 524_288 {
            ws.sub = Vec::new();
        }
        {
            job.results.lock().unwrap()[dir] = res;
        }
        if job.remaining.fetch_sub(1, AtomicOrdering::AcqRel) == 1 {
            let results = std::mem::take(&mut *job.results.lock().unwrap());
            let (sep, a, b) = match pick_best_cut(results) {
                Some(c) => (c.sep, c.a, c.b),
                None => inertial_flow_cut(ctx, &job.part),
            };
            finish_cut_arc(pool, &job.part, job.node_id, sep, a, b, ws);
        }
    }

    let pool = Pool {
        state: Mutex::new(PoolState {
            heap: BinaryHeap::from([WorkItem {
                priority: part.n(),
                seq: 0,
                task: Task::Dissect { node_id: 0, part },
            }]),
            active: 1,
            next_seq: 1,
            panicked: false,
        }),
        cvar: Condvar::new(),
        nodes: Mutex::new(vec![ParNode::Pending]),
    };

    struct PanicGuard<'a> {
        pool: &'a Pool,
        armed: bool,
    }

    impl Drop for PanicGuard<'_> {
        fn drop(&mut self) {
            if self.armed {
                let mut st = self.pool.state.lock().unwrap_or_else(|e| e.into_inner());
                st.panicked = true;
                st.active = 0;
                self.pool.cvar.notify_all();
            }
        }
    }

    std::thread::scope(|s| {
        for _ in 0..threads {
            s.spawn(|| {
                let mut ws = WorkerScratch::default();
                loop {
                    let item = {
                        let mut st = pool.state.lock().unwrap_or_else(|e| e.into_inner());
                        loop {
                            if st.panicked {
                                break None;
                            }
                            if let Some(it) = st.heap.pop() {
                                break Some(it);
                            }
                            if st.active == 0 {
                                break None;
                            }
                            st = pool.cvar.wait(st).unwrap_or_else(|e| e.into_inner());
                        }
                    };
                    let Some(item) = item else { break };
                    let mut guard = PanicGuard {
                        pool: &pool,
                        armed: true,
                    };
                    match item.task {
                        Task::Dissect { node_id, part } => {
                            let n = part.n();
                            if n < PARALLEL_MIN {
                                let sub = dissect_seq(ctx, part, &mut ws);
                                pool.nodes.lock().unwrap()[node_id] = ParNode::Subtree(sub);
                            } else {
                                let comps = components(&part.first_out, &part.head);
                                if comps.len() > 1 {
                                    let children = split_components(
                                        &part,
                                        comps,
                                        ctx.cfg.leaf_size,
                                        &mut ws.sub,
                                    );
                                    pool.push_children(node_id, Vec::new(), children);
                                } else if ctx.cfg.cutter == Cutter::FlowCutter
                                    && ctx.cfg.directions > 1
                                    && n >= PARALLEL_CUT_MIN
                                {
                                    let k = ctx.cfg.directions;
                                    let job = Arc::new(CutJob {
                                        part: Arc::new(part),
                                        node_id,
                                        remaining: AtomicUsize::new(k),
                                        results: Mutex::new(vec![None; k]),
                                    });
                                    {
                                        let mut st = pool.state.lock().unwrap();
                                        for d in 1..k {
                                            let seq = st.next_seq;
                                            st.next_seq += 1;
                                            st.heap.push(WorkItem {
                                                priority: n,
                                                seq,
                                                task: Task::CutDir {
                                                    job: Arc::clone(&job),
                                                    dir: d,
                                                },
                                            });
                                        }
                                        st.active += k - 1;
                                        pool.cvar.notify_all();
                                    }
                                    run_cut_dir(ctx, &pool, job, 0, &mut ws);
                                } else {
                                    let (sep, a, b) = cut_seq(ctx, &part, &mut ws);
                                    finish_cut(&pool, &part, node_id, sep, a, b, &mut ws);
                                }
                            }
                        }
                        Task::DissectBatch(batch) => {
                            let mut done: Vec<(usize, Tree)> = Vec::with_capacity(batch.len());
                            for (node_id, part) in batch {
                                done.push((node_id, dissect_seq(ctx, part, &mut ws)));
                            }
                            let mut nodes = pool.nodes.lock().unwrap();
                            for (node_id, sub) in done {
                                nodes[node_id] = ParNode::Subtree(sub);
                            }
                        }
                        Task::CutDir { job, dir } => {
                            run_cut_dir(ctx, &pool, job, dir, &mut ws);
                        }
                        Task::BuildSub {
                            node_id,
                            parent,
                            subset,
                        } => {
                            let part = parent.sub(&subset, &mut ws.sub);
                            if ws.sub.capacity() > 524_288 {
                                ws.sub = Vec::new();
                            }
                            push_single_part(&pool, node_id, part);
                        }
                    }
                    guard.armed = false;
                    let mut st = pool.state.lock().unwrap_or_else(|e| e.into_inner());
                    st.active = st.active.saturating_sub(1);
                    if st.active == 0 || st.panicked {
                        pool.cvar.notify_all();
                    }
                }
            });
        }
    });

    let mut nodes = pool.nodes.into_inner().unwrap();
    let mut out = Tree::default();
    let mut stack: Vec<(usize, u32)> = vec![(0, INVALID)];
    while let Some((id, parent)) = stack.pop() {
        match std::mem::replace(&mut nodes[id], ParNode::Pending) {
            ParNode::Subtree(t) => {
                if parent == INVALID {
                    out = t;
                } else {
                    out.graft(parent, t);
                }
            }
            ParNode::Branch { own, children } => {
                let my_id = out.parent.len() as u32;
                out.parent.push(parent);
                out.own.push(own);
                for cid in children.into_iter().rev() {
                    stack.push((cid, my_id));
                }
            }
            ParNode::Pending => unreachable!("unfinished dissection node"),
        }
    }
    out
}

/// Packs connected components into child parts (small components grouped into leaf cells).
fn split_components(
    p: &Part,
    comps: Vec<Vec<u32>>,
    leaf: usize,
    scratch: &mut Vec<u32>,
) -> Vec<Part> {
    let mut groups: Vec<Vec<u32>> = Vec::new();
    let mut pack: Vec<u32> = Vec::new();
    for c in comps {
        if c.len() > leaf {
            groups.push(c);
        } else {
            if pack.len() + c.len() > leaf {
                groups.push(std::mem::take(&mut pack));
            }
            pack.extend(c);
        }
    }
    if !pack.is_empty() {
        groups.push(pack);
    }
    groups
        .into_iter()
        .map(|mut g| {
            g.sort_unstable();
            p.sub(&g, scratch)
        })
        .collect()
}

/// Picks the best FlowCutter cut across directions: least expansion, then
/// better balance, then direction order.
fn pick_best_cut(results: Vec<Option<crate::cutter::Cut>>) -> Option<crate::cutter::Cut> {
    let mut best: Option<crate::cutter::Cut> = None;
    for c in results.into_iter().flatten() {
        let score =
            |c: &crate::cutter::Cut| (c.sep.len() as u64, c.a.len().min(c.b.len()).max(1) as u64);
        let take = match &best {
            None => true,
            Some(b) => {
                let (fc, sc) = score(&c);
                let (fb, sb) = score(b);
                fc * sb < fb * sc || (fc * sb == fb * sc && sc > sb)
            }
        };
        if take {
            best = Some(c);
        }
    }
    best
}

fn dissect_seq(ctx: &Ctx, part: Part, ws: &mut WorkerScratch) -> Tree {
    let mut t = Tree::default();
    let mut stack: Vec<(Part, u32)> = vec![(part, INVALID)];
    while let Some((p, parent)) = stack.pop() {
        let id = t.parent.len() as u32;
        let (own, children) = split_seq(ctx, &p, ws);
        t.parent.push(parent);
        t.own.push(own);
        // Reverse, so that the first child is numbered first (pre-order).
        for c in children.into_iter().rev() {
            stack.push((c, id));
        }
    }
    t
}

/// Splits a part sequentially using reusable scratch.
fn split_seq(ctx: &Ctx, p: &Part, ws: &mut WorkerScratch) -> (Vec<u32>, Vec<Part>) {
    let n = p.n();
    let leaf = ctx.cfg.leaf_size;
    if n <= leaf {
        let own = min_degree_order(&p.first_out, &p.head)
            .into_iter()
            .map(|i| p.ids[i as usize])
            .collect();
        return (own, Vec::new());
    }
    let comps = components(&p.first_out, &p.head);
    if comps.len() > 1 {
        return (Vec::new(), split_components(p, comps, leaf, &mut ws.sub));
    }
    let (sep, a, b) = cut_seq(ctx, p, ws);
    let children: Vec<Part> = [a, b]
        .into_iter()
        .filter(|s| !s.is_empty())
        .map(|s| p.sub(&s, &mut ws.sub))
        .collect();
    (
        sep.into_iter().map(|i| p.ids[i as usize]).collect(),
        children,
    )
}

/// Order-preserving bijection from `f64::total_cmp` to `u64` ordering.
#[inline(always)]
fn f64_order_key(x: f64) -> u64 {
    let b = x.to_bits();
    let mask = ((b as i64) >> 63) as u64 | (1u64 << 63);
    b ^ mask
}

/// The inertial order of a part for direction `d` of `k`, reusing `ws` scratch buffers.
fn inertial_order_into(ctx: &Ctx, p: &Part, d: usize, k: usize, ws: &mut WorkerScratch) {
    let a = std::f64::consts::PI * d as f64 / k as f64;
    let (dx, dy) = (a.cos(), a.sin());
    let n = p.n();
    if ws.proj.capacity() > 524_288 && n < ws.proj.capacity() / 2 {
        ws.proj = Vec::new();
        ws.radix = Vec::new();
        ws.tmp = Vec::new();
        ws.order = Vec::new();
    }
    let out = &mut ws.order;
    out.clear();
    out.reserve(n);
    if n < 1024 {
        let pairs = &mut ws.pairs;
        pairs.clear();
        pairs.reserve(n);
        for (i, &u) in p.ids.iter().enumerate() {
            let (ux, uy) = unsafe { *ctx.xy.get_unchecked(u as usize) };
            pairs.push((f64_order_key(dx * ux + dy * uy), i as u32));
        }
        pairs.sort_unstable();
        out.extend(pairs.iter().map(|&(_, i)| i));
        return;
    }

    let proj = &mut ws.proj;
    proj.clear();
    proj.reserve(n);
    let mut min_p = f64::INFINITY;
    let mut max_p = f64::NEG_INFINITY;
    let mut all_finite = true;
    for &u in &p.ids {
        let (ux, uy) = unsafe { *ctx.xy.get_unchecked(u as usize) };
        let v = dx * ux + dy * uy;
        all_finite &= v.is_finite();
        if v < min_p {
            min_p = v;
        }
        if v > max_p {
            max_p = v;
        }
        proj.push(v);
    }

    const MAX_Q: f64 = 4_194_303.0; // 2^22 - 1
    let span = max_p - min_p;
    let scale = MAX_Q / span;
    if all_finite && min_p < max_p && scale.is_finite() && scale > 0.0 {
        // 2-pass 11-bit LSD radix sort over uniformly quantized 22-bit projections
        // packed with node index into 8-byte `u64` entries. Monotonicity of IEEE-754
        // `(v - min_p) * scale` guarantees `q(a) < q(b) => a < b`; any colliding run
        // (`q` equal, length > 1) is fixed up with exact `total_cmp` + index tie-break.
        let radix = &mut ws.radix;
        radix.clear();
        radix.reserve(n);
        let mut cnt0 = [0u32; 2048];
        let mut cnt1 = [0u32; 2048];
        for (i, &v) in proj.iter().enumerate() {
            let q = ((v - min_p) * scale).clamp(0.0, MAX_Q) as u32;
            cnt0[(q & 0x7ff) as usize] += 1;
            cnt1[((q >> 11) & 0x7ff) as usize] += 1;
            radix.push(((q as u64) << 32) | (i as u64));
        }
        let tmp = &mut ws.tmp;
        tmp.resize(n, 0);
        let mut sum = 0u32;
        for c in &mut cnt0 {
            let v = *c;
            *c = sum;
            sum += v;
        }
        for &entry in radix.iter() {
            let b = ((entry >> 32) & 0x7ff) as usize;
            let pos = cnt0[b] as usize;
            cnt0[b] = (pos + 1) as u32;
            unsafe { *tmp.get_unchecked_mut(pos) = entry };
        }
        let mut sum = 0u32;
        for c in &mut cnt1 {
            let v = *c;
            *c = sum;
            sum += v;
        }
        for &entry in tmp.iter() {
            let b = ((entry >> 43) & 0x7ff) as usize;
            let pos = cnt1[b] as usize;
            cnt1[b] = (pos + 1) as u32;
            unsafe { *radix.get_unchecked_mut(pos) = entry };
        }
        let mut i = 0usize;
        while i < n {
            let e0 = unsafe { *radix.get_unchecked(i) };
            let q = e0 >> 32;
            out.push(e0 as u32);
            let mut j = i + 1;
            while j < n {
                let ej = unsafe { *radix.get_unchecked(j) };
                if (ej >> 32) != q {
                    break;
                }
                out.push(ej as u32);
                j += 1;
            }
            let run_len = j - i;
            if run_len == 2 {
                let a = unsafe { *out.get_unchecked(i) };
                let b = unsafe { *out.get_unchecked(i + 1) };
                let pa = unsafe { *proj.get_unchecked(a as usize) };
                let pb = unsafe { *proj.get_unchecked(b as usize) };
                // Both LSD passes are stable and initial indices are ascending, so a < b.
                if pa.total_cmp(&pb) == Ordering::Greater {
                    unsafe {
                        *out.get_unchecked_mut(i) = b;
                        *out.get_unchecked_mut(i + 1) = a;
                    }
                }
            } else if run_len > 2 {
                out[i..j].sort_unstable_by(|&a, &b| {
                    let pa = unsafe { *proj.get_unchecked(a as usize) };
                    let pb = unsafe { *proj.get_unchecked(b as usize) };
                    pa.total_cmp(&pb).then_with(|| a.cmp(&b))
                });
            }
            i = j;
        }
    } else if all_finite && min_p.to_bits() == max_p.to_bits() {
        out.extend(0..n as u32);
    } else {
        out.extend(0..n as u32);
        out.sort_unstable_by(|&a, &b| {
            let pa = unsafe { *proj.get_unchecked(a as usize) };
            let pb = unsafe { *proj.get_unchecked(b as usize) };
            pa.total_cmp(&pb).then_with(|| a.cmp(&b))
        });
    }
}

/// Best separator of a connected part sequentially, reusing `ws`.
fn cut_seq(ctx: &Ctx, p: &Part, ws: &mut WorkerScratch) -> (Vec<u32>, Vec<u32>, Vec<u32>) {
    let cfg = ctx.cfg;
    let k = cfg.directions;
    if cfg.cutter == Cutter::FlowCutter {
        let g = LocalGraph {
            first_out: &p.first_out,
            head: &p.head,
        };
        let init = ((p.n() as f64 * cfg.init_fraction) as usize).max(1);
        let mut fc = FlowCutter::with_scratch(&g, std::mem::take(&mut ws.fc));
        let mut results: Vec<Option<crate::cutter::Cut>> = Vec::with_capacity(k);
        for d in 0..k {
            inertial_order_into(ctx, p, d, k, ws);
            results.push(fc.run(&ws.order, init, cfg.min_balance));
        }
        ws.fc = fc.into_scratch();
        if let Some(c) = pick_best_cut(results) {
            return (c.sep, c.a, c.b);
        }
        // No balanced cut in any direction (tiny or dense part): fall back.
    }
    inertial_flow_cut(ctx, p)
}

/// Inertial flow: best separator over the directions (edge cut + cover).
fn inertial_flow_cut(ctx: &Ctx, p: &Part) -> (Vec<u32>, Vec<u32>, Vec<u32>) {
    let n = p.n();
    let mut fg = FlowGraph {
        first_out: p.first_out.clone(),
        head: p.head.clone(),
        twin: Vec::new(),
    };
    fg.compute_twins();
    let k = ((n as f64 * ctx.cfg.source_fraction) as usize).clamp(1, n / 2);
    // The M7 directions: east, north, north-east, south-east (for 4).
    let dirs: Vec<(f64, f64)> = if ctx.cfg.directions == 4 {
        const S: f64 = std::f64::consts::FRAC_1_SQRT_2;
        vec![(1.0, 0.0), (0.0, 1.0), (S, S), (S, -S)]
    } else {
        (0..ctx.cfg.directions)
            .map(|d| {
                let a = std::f64::consts::PI * d as f64 / ctx.cfg.directions as f64;
                (a.cos(), a.sin())
            })
            .collect()
    };
    type Candidate = ((usize, usize), Vec<u32>, Vec<u32>, Vec<u32>);
    let mut best: Option<Candidate> = None;
    let mut idx: Vec<u32> = (0..n as u32).collect();
    let mut proj = vec![0f64; n];
    let mut role = vec![FREE; n];
    for (dx, dy) in dirs {
        for (i, &u) in p.ids.iter().enumerate() {
            let (ux, uy) = ctx.xy[u as usize];
            proj[i] = dx * ux + dy * uy;
        }
        for (i, v) in idx.iter_mut().enumerate() {
            *v = i as u32;
        }
        idx.sort_unstable_by(|&a, &b| {
            proj[a as usize]
                .total_cmp(&proj[b as usize])
                .then(a.cmp(&b))
        });
        role.fill(FREE);
        for &i in &idx[..k] {
            role[i as usize] = SOURCE;
        }
        for &i in &idx[n - k..] {
            role[i as usize] = SINK;
        }
        let cut = flow::min_cut(&fg, &role);
        let cover = flow::cut_cover(&fg, &cut.source_side);
        let (mut sep, mut a, mut b) = (Vec::new(), Vec::new(), Vec::new());
        for (i, &covered) in cover.iter().enumerate() {
            if covered {
                sep.push(i as u32);
            } else if cut.source_side[i] {
                a.push(i as u32);
            } else {
                b.push(i as u32);
            }
        }
        // Smaller separator first, then larger smaller side.
        let score = (sep.len(), n - a.len().min(b.len()));
        if best.as_ref().is_none_or(|(s, ..)| score < *s) {
            best = Some((score, sep, a, b));
        }
    }
    let (_, sep, a, b) = best.expect("at least one direction");
    (sep, a, b)
}

/// Connected components of a local graph, each sorted, in order of their
/// smallest node.
fn components(first_out: &[u32], head: &[u32]) -> Vec<Vec<u32>> {
    let n = first_out.len() - 1;
    let mut seen = vec![false; n];
    let mut comps = Vec::new();
    for s in 0..n {
        if seen[s] {
            continue;
        }
        seen[s] = true;
        let mut comp = vec![s as u32];
        let mut qi = 0;
        while qi < comp.len() {
            let u = comp[qi] as usize;
            qi += 1;
            for &v in &head[first_out[u] as usize..first_out[u + 1] as usize] {
                if !seen[v as usize] {
                    seen[v as usize] = true;
                    comp.push(v);
                }
            }
        }
        comp.sort_unstable();
        comps.push(comp);
    }
    comps
}

/// Greedy minimum-degree elimination order of a graph of at most 64 nodes,
/// simulating fill with bit masks. Ties go to the lowest local id.
fn min_degree_order(first_out: &[u32], head: &[u32]) -> Vec<u32> {
    let n = first_out.len() - 1;
    debug_assert!(n <= 64);
    let mut adj = vec![0u64; n];
    for (u, bits) in adj.iter_mut().enumerate() {
        for &v in &head[first_out[u] as usize..first_out[u + 1] as usize] {
            *bits |= 1u64 << v;
        }
    }
    let mut alive: u64 = if n == 64 { u64::MAX } else { (1u64 << n) - 1 };
    let mut out = Vec::with_capacity(n);
    while alive != 0 {
        let mut best = u32::MAX;
        let mut pick = 0;
        let mut rest = alive;
        while rest != 0 {
            let i = rest.trailing_zeros() as usize;
            rest &= rest - 1;
            let d = (adj[i] & alive).count_ones();
            if d < best {
                best = d;
                pick = i;
            }
        }
        let bit = 1u64 << pick;
        let nb = adj[pick] & alive & !bit;
        let mut rest = nb;
        while rest != 0 {
            let j = rest.trailing_zeros() as usize;
            rest &= rest - 1;
            adj[j] |= nb & !(1u64 << j);
        }
        alive &= !bit;
        out.push(pick as u32);
    }
    out
}

/// Splices the removed nodes into the core tree and assigns ranks.
fn assemble(g: &SymGraph, red: &Reduced, core: Tree, cfg: &OrderConfig) -> NestedDissection {
    let n = g.node_count();
    // Tree components: peeled nodes whose tree hangs from nothing, grouped by
    // component (the component root is its last peeled node).
    let mut comp_of = vec![INVALID; n];
    let mut tree_comps: Vec<Vec<u32>> = Vec::new();
    for &u in red.peeled.iter().rev() {
        if red.root[u as usize] == INVALID {
            // Its neighbours peeled earlier hang from it: same component. The
            // last peeled node of a component has no remaining neighbour.
            let c = g
                .neighbors(u)
                .iter()
                .map(|&w| comp_of[w as usize])
                .find(|&c| c != INVALID)
                .unwrap_or(INVALID);
            let c = if c == INVALID {
                tree_comps.push(Vec::new());
                (tree_comps.len() - 1) as u32
            } else {
                c
            };
            comp_of[u as usize] = c;
        }
    }
    for &u in &red.peeled {
        let c = comp_of[u as usize];
        if c != INVALID {
            tree_comps[c as usize].push(u); // peel order
        }
    }
    // The final tree: the core tree, under a new empty root if tree
    // components must be added beside it.
    let mut t = Tree::default();
    let core_root_offset;
    if tree_comps.is_empty() {
        core_root_offset = 0;
        t = core;
    } else {
        t.parent.push(INVALID);
        t.own.push(Vec::new());
        core_root_offset = 1;
        if !core.parent.is_empty() {
            t.graft(0, core);
        }
    }
    let k_core = t.parent.len();
    // Own nodes of the core tree are core ids: to original ids.
    for own in t.own.iter_mut() {
        for v in own.iter_mut() {
            *v = red.core_nodes[*v as usize];
        }
    }
    // Owners and depths.
    let mut depth = vec![0u32; k_core];
    for i in 1..k_core {
        depth[i] = depth[t.parent[i] as usize] + 1;
    }
    let mut owner = vec![INVALID; n];
    for (i, own) in t.own.iter().enumerate() {
        for &u in own {
            owner[u as usize] = i as u32;
        }
    }
    let _ = core_root_offset;
    // Chains: to the deeper owner of their ends.
    let mut extra_chain: Vec<Vec<u32>> = vec![Vec::new(); k_core];
    for ch in &red.chains {
        let (oa, ob) = (owner[ch.a as usize], owner[ch.b as usize]);
        let o = if depth[oa as usize] >= depth[ob as usize] {
            oa
        } else {
            ob
        };
        let start = extra_chain[o as usize].len();
        bisection_order(&ch.nodes, &mut extra_chain[o as usize]);
        for &c in &extra_chain[o as usize][start..] {
            owner[c as usize] = o;
        }
    }
    // Hanging trees: to the owner of their root, in peel order.
    let mut extra_tree: Vec<Vec<u32>> = vec![Vec::new(); k_core];
    for &u in &red.peeled {
        let r = red.root[u as usize];
        if r != INVALID {
            extra_tree[owner[r as usize] as usize].push(u);
        }
    }
    for i in 0..k_core {
        if !extra_tree[i].is_empty() || !extra_chain[i].is_empty() {
            let mut own = std::mem::take(&mut extra_tree[i]);
            own.append(&mut extra_chain[i]);
            own.append(&mut t.own[i]);
            t.own[i] = own;
        }
    }
    // Tree components: leaf cells under the root, small ones packed.
    let leaf = cfg.leaf_size;
    let mut pack: Vec<u32> = Vec::new();
    let mut leaves: Vec<Vec<u32>> = Vec::new();
    for c in tree_comps {
        if c.len() > leaf {
            leaves.push(c);
        } else {
            if pack.len() + c.len() > leaf {
                leaves.push(std::mem::take(&mut pack));
            }
            pack.extend(c);
        }
    }
    if !pack.is_empty() {
        leaves.push(pack);
    }
    for l in leaves {
        t.parent.push(0);
        t.own.push(l);
    }
    // Ranks in post-order.
    let k = t.parent.len();
    let mut children: Vec<Vec<u32>> = vec![Vec::new(); k];
    for i in 1..k {
        children[t.parent[i] as usize].push(i as u32);
    }
    let (mut begin, mut own_begin, mut end) = (vec![0u32; k], vec![0u32; k], vec![0u32; k]);
    let mut order: Vec<u32> = Vec::with_capacity(n);
    if k > 0 {
        // (node, next child index)
        let mut stack: Vec<(u32, usize)> = vec![(0, 0)];
        begin[0] = 0;
        while let Some(&mut (v, ref mut next)) = stack.last_mut() {
            let v = v as usize;
            if *next < children[v].len() {
                let c = children[v][*next];
                *next += 1;
                begin[c as usize] = order.len() as u32;
                stack.push((c, 0));
            } else {
                own_begin[v] = order.len() as u32;
                order.extend_from_slice(&t.own[v]);
                end[v] = order.len() as u32;
                stack.pop();
            }
        }
    }
    assert_eq!(order.len(), n, "every node is ordered once");
    NestedDissection {
        order,
        tree: SeparatorTree {
            parent: Cow::Owned(t.parent),
            begin: Cow::Owned(begin),
            own_begin: Cow::Owned(own_begin),
            end: Cow::Owned(end),
        },
    }
}
