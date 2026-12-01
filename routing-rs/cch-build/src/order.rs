//! Nested-dissection order by inertial flow.
//!
//! A part of the graph is split as follows:
//!
//! 1. A part of at most `leaf_size` nodes is a *leaf cell*, ordered by a
//!    greedy minimum-degree elimination inside the cell.
//! 2. A disconnected part is split into its connected components (no
//!    separator needed). Small components are packed together into leaf
//!    cells; a disconnected cell is harmless.
//! 3. A connected part is cut by *inertial flow*: for each of four
//!    directions (east, north, north-east, south-east), project the nodes on
//!    the direction, take the first and last `source_fraction` of them as
//!    source and sink sets, and compute a minimum edge cut with unit
//!    capacities ([`crate::flow::min_cut`]). The edge cut is turned into a
//!    node separator by a minimum vertex cover of the cut edges
//!    ([`crate::flow::cut_cover`]). The smallest separator wins (ties:
//!    better balance, then direction order). The two sides minus the
//!    separator are dissected recursively.
//!
//! Ranks are given in post-order: the children of a tree node first, then
//! its own nodes (separator or cell). Separators therefore get the highest
//! ranks of their part, and every tree node covers a contiguous rank range
//! (see [`cch::SeparatorTree`]).
//!
//! Deterministic: ties are always broken by node id, there is no hashing
//! and no randomness. The recursion is driven by an explicit task stack.

use crate::flow::{self, FlowGraph, FREE, SINK, SOURCE};
use crate::undirected::SymGraph;
use cch::{INVALID, SeparatorTree};
use std::borrow::Cow;

/// Parameters of the dissection.
#[derive(Clone, Debug)]
pub struct OrderConfig {
    /// Parts of at most this many nodes become leaf cells (1..=64).
    pub leaf_size: usize,
    /// Fraction of a part used as each of the source and sink sets.
    pub source_fraction: f64,
}

impl Default for OrderConfig {
    fn default() -> Self {
        OrderConfig { leaf_size: 32, source_fraction: 0.25 }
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

enum Task {
    /// Dissect these nodes as a child of tree node `parent`.
    Dissect { nodes: Vec<u32>, parent: u32 },
    /// Append the own nodes of tree node `id` and close its range.
    Finish { id: u32, own: Vec<u32> },
}

struct Dissector<'g> {
    g: &'g SymGraph,
    x: Vec<f64>,
    y: Vec<f64>,
    cfg: OrderConfig,
    /// Global → local index scratch, `INVALID` outside the current part.
    local: Vec<u32>,
    order: Vec<u32>,
    parent: Vec<u32>,
    begin: Vec<u32>,
    own_begin: Vec<u32>,
    end: Vec<u32>,
}

/// Computes a nested-dissection order of `g` using node coordinates (1e-7
/// degrees) for the inertial projections.
pub fn nested_dissection(g: &SymGraph, lon: &[i32], lat: &[i32], cfg: &OrderConfig) -> NestedDissection {
    let n = g.node_count();
    assert!(lon.len() == n && lat.len() == n);
    let mut cfg = cfg.clone();
    cfg.leaf_size = cfg.leaf_size.clamp(1, 64);
    cfg.source_fraction = cfg.source_fraction.clamp(0.01, 0.5);
    // Equirectangular projection around the mean latitude.
    let mean_lat = if n == 0 { 0.0 } else { lat.iter().map(|&l| l as f64).sum::<f64>() / n as f64 };
    let k = (mean_lat * 1e-7).to_radians().cos();
    let mut d = Dissector {
        g,
        x: lon.iter().map(|&l| l as f64 * k).collect(),
        y: lat.iter().map(|&l| l as f64).collect(),
        cfg,
        local: vec![INVALID; n],
        order: Vec::with_capacity(n),
        parent: Vec::new(),
        begin: Vec::new(),
        own_begin: Vec::new(),
        end: Vec::new(),
    };
    if n > 0 {
        d.run((0..n as u32).collect());
    }
    debug_assert_eq!(d.order.len(), n);
    NestedDissection {
        order: d.order,
        tree: SeparatorTree {
            parent: Cow::Owned(d.parent),
            begin: Cow::Owned(d.begin),
            own_begin: Cow::Owned(d.own_begin),
            end: Cow::Owned(d.end),
        },
    }
}

impl Dissector<'_> {
    fn run(&mut self, all: Vec<u32>) {
        let mut stack = vec![Task::Dissect { nodes: all, parent: INVALID }];
        while let Some(task) = stack.pop() {
            match task {
                Task::Finish { id, own } => {
                    self.own_begin[id as usize] = self.order.len() as u32;
                    self.order.extend_from_slice(&own);
                    self.end[id as usize] = self.order.len() as u32;
                }
                Task::Dissect { nodes, parent } => {
                    let id = self.parent.len() as u32;
                    let start = self.order.len() as u32;
                    self.parent.push(parent);
                    self.begin.push(start);
                    self.own_begin.push(start);
                    self.end.push(start);
                    let (own, children) = self.split(nodes);
                    stack.push(Task::Finish { id, own });
                    // Reverse, so that the first child is processed first.
                    for c in children.into_iter().rev() {
                        stack.push(Task::Dissect { nodes: c, parent: id });
                    }
                }
            }
        }
    }

    /// Builds the local graph of `nodes` (local ids = positions in `nodes`).
    fn local_graph(&mut self, nodes: &[u32]) -> FlowGraph {
        for (i, &u) in nodes.iter().enumerate() {
            self.local[u as usize] = i as u32;
        }
        let mut fg = FlowGraph { first_out: Vec::with_capacity(nodes.len() + 1), ..Default::default() };
        fg.first_out.push(0);
        for &u in nodes {
            let start = fg.head.len();
            fg.head.extend(self.g.neighbors(u).iter().map(|&v| self.local[v as usize]).filter(|&l| l != INVALID));
            fg.head[start..].sort_unstable();
            fg.first_out.push(fg.head.len() as u32);
        }
        for &u in nodes {
            self.local[u as usize] = INVALID;
        }
        fg.compute_twins();
        fg
    }

    /// Splits a part: returns its own nodes (in rank order) and its
    /// children parts.
    fn split(&mut self, nodes: Vec<u32>) -> (Vec<u32>, Vec<Vec<u32>>) {
        let leaf = self.cfg.leaf_size;
        if nodes.len() <= leaf {
            let fg = self.local_graph(&nodes);
            let own = min_degree_order(&fg).into_iter().map(|i| nodes[i as usize]).collect();
            return (own, Vec::new());
        }
        let fg = self.local_graph(&nodes);
        let comps = components(&fg);
        if comps.len() > 1 {
            // Pack small components into leaf cells, keep large ones apart.
            let mut children: Vec<Vec<u32>> = Vec::new();
            let mut pack: Vec<u32> = Vec::new();
            for c in comps {
                if c.len() > leaf {
                    children.push(c.into_iter().map(|i| nodes[i as usize]).collect());
                } else {
                    if pack.len() + c.len() > leaf {
                        children.push(std::mem::take(&mut pack));
                    }
                    pack.extend(c.into_iter().map(|i| nodes[i as usize]));
                }
            }
            if !pack.is_empty() {
                children.push(pack);
            }
            return (Vec::new(), children);
        }
        let (sep, a, b) = self.inertial_flow_cut(&nodes, &fg);
        let to_global = |v: Vec<u32>| -> Vec<u32> { v.into_iter().map(|i| nodes[i as usize]).collect() };
        let children: Vec<Vec<u32>> = [a, b].into_iter().filter(|p| !p.is_empty()).map(to_global).collect();
        (to_global(sep), children)
    }

    /// Best separator over the four directions, as local ids:
    /// (separator, side A, side B).
    fn inertial_flow_cut(&self, nodes: &[u32], fg: &FlowGraph) -> (Vec<u32>, Vec<u32>, Vec<u32>) {
        let n = nodes.len();
        let k = ((n as f64 * self.cfg.source_fraction) as usize).clamp(1, n / 2);
        const S: f64 = std::f64::consts::FRAC_1_SQRT_2;
        let dirs = [(1.0, 0.0), (0.0, 1.0), (S, S), (S, -S)];
        // (score, separator, side A, side B)
        type Candidate = ((usize, usize), Vec<u32>, Vec<u32>, Vec<u32>);
        let mut best: Option<Candidate> = None;
        let mut idx: Vec<u32> = (0..n as u32).collect();
        let mut proj = vec![0f64; n];
        let mut role = vec![FREE; n];
        for (dx, dy) in dirs {
            for (i, &u) in nodes.iter().enumerate() {
                proj[i] = dx * self.x[u as usize] + dy * self.y[u as usize];
            }
            for (i, v) in idx.iter_mut().enumerate() {
                *v = i as u32;
            }
            idx.sort_unstable_by(|&p, &q| {
                proj[p as usize].total_cmp(&proj[q as usize]).then(nodes[p as usize].cmp(&nodes[q as usize]))
            });
            role.fill(FREE);
            for &i in &idx[..k] {
                role[i as usize] = SOURCE;
            }
            for &i in &idx[n - k..] {
                role[i as usize] = SINK;
            }
            let cut = flow::min_cut(fg, &role);
            let cover = flow::cut_cover(fg, &cut.source_side);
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
        let (_, sep, a, b) = best.expect("four directions tried");
        (sep, a, b)
    }
}

/// Connected components of a local graph, each sorted, in order of their
/// smallest node.
fn components(fg: &FlowGraph) -> Vec<Vec<u32>> {
    let n = fg.node_count();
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
            for &v in &fg.head[fg.first_out[u] as usize..fg.first_out[u + 1] as usize] {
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
fn min_degree_order(fg: &FlowGraph) -> Vec<u32> {
    let n = fg.node_count();
    debug_assert!(n <= 64);
    let mut adj = vec![0u64; n];
    for (u, bits) in adj.iter_mut().enumerate() {
        for &v in &fg.head[fg.first_out[u] as usize..fg.first_out[u + 1] as usize] {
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
