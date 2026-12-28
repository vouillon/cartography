//! The order of a graph from the partition of the previous build
//! ([`crate::partition`]), so that two successive builds differ only where
//! the roads changed.
//!
//! The vertices of both graphs keep their tree node and their position; the
//! rest is fitted into the old tree:
//!
//! 1. **Components.** Where the old tree splits a part without a separator
//!    (it had several components) and the new edges join them, the smaller
//!    ones are taken out and placed with the new vertices. Otherwise each
//!    footpath linking an islet of the old map to the rest would add a
//!    vertex to the root's separator, which every search crosses.
//! 2. **New vertices** are placed a connected set at a time: in one leaf
//!    when the tree nodes of all its neighbours are on one path from the
//!    root, otherwise growing from its neighbours, one round at a time.
//!    They come just before their first neighbour in the order.
//! 3. **Covers.** An edge may only join a tree node to one above or below
//!    it. One end of each other edge is raised to the lowest node above
//!    both, which is always allowed; the ends are a small vertex cover of
//!    these edges.
//! 4. **Lowering.** A vertex of a separator that has grown, and that no
//!    longer has neighbours on two sides, goes down to its neighbours.
//! 5. **Repair.** The subtrees whose separator is larger than when it was
//!    computed, beyond [`Limits`], are dissected afresh, each on its own.
//!
//! The same graph gives the same order back. The dissection of the whole
//! graph above [`OrderConfig::region_size`] needs nothing particular: its
//! result is a tree as any other, all is linear in the graph here, and a
//! subtree above that size is dissected again in two levels.
//!
//! Deterministic for any number of threads: sequential but for the
//! dissections, which are.

use crate::order::{NestedDissection, OrderConfig, nested_dissection};
use crate::partition::{GroupPartition, tree_cells};
use crate::undirected::SymGraph;
use cch::{INVALID, SeparatorTree};
use std::borrow::Cow;
use std::cmp::Reverse;
use std::collections::{BTreeMap, BinaryHeap};

/// How much a part may degrade before it is dissected again: a separator of
/// `b` vertices when computed, up to `b (1 + ratio) + slack` vertices. Set
/// on Luxembourg from January 2025 to December 2026 (bench/m10-france.md,
/// "Routing: reusing the partition").
#[derive(Clone, Copy, Debug)]
pub struct Limits {
    /// Of a separator.
    pub separator_ratio: f64,
    /// See `separator_ratio`.
    pub separator_slack: f64,
    /// Of the vertices of a leaf.
    pub leaf_ratio: f64,
    /// See `leaf_ratio`.
    pub leaf_slack: f64,
}

impl Default for Limits {
    fn default() -> Self {
        Limits {
            separator_ratio: 0.05,
            separator_slack: 2.0,
            leaf_ratio: 0.25,
            leaf_slack: 16.0,
        }
    }
}

/// What was reused.
#[derive(Clone, Debug, Default)]
pub struct Stats {
    /// Vertices of both graphs.
    pub kept: usize,
    /// Vertices of the new graph only...
    pub new: usize,
    /// ... and of the old one only.
    pub gone: usize,
    /// Vertices of components now joined to a larger one, placed again.
    pub joined: usize,
    /// Edges between unrelated tree nodes.
    pub crossing: usize,
    /// Vertices raised to cover them...
    pub raised: usize,
    /// ... of which new ones.
    pub raised_new: usize,
    /// Vertices of separators lowered.
    pub lowered: usize,
    /// Vertices of each subtree dissected again.
    pub redone: Vec<usize>,
}

/// The order of the new graph.
pub struct Reused {
    /// The order and its tree.
    pub nd: NestedDissection,
    /// Per tree node, the size of its separator when it was last computed.
    pub base: Vec<u32>,
    /// The old cells, in the new ranks, those of the subtrees dissected
    /// again above the cells left out.
    pub cells: Vec<(u32, u32)>,
    /// Figures.
    pub stats: Stats,
}

/// Queries on a separator tree (its nodes are in pre-order).
struct Nav<'t> {
    tree: &'t SeparatorTree<'t>,
    /// One past the last node of each subtree.
    last: Vec<u32>,
    depth: Vec<u32>,
}

impl Nav<'_> {
    fn new<'t>(tree: &'t SeparatorTree<'t>) -> Nav<'t> {
        let mut last: Vec<u32> = (1..=tree.len() as u32).collect();
        for i in (1..tree.len()).rev() {
            let p = tree.parent[i] as usize;
            last[p] = last[p].max(last[i]);
        }
        Nav {
            tree,
            last,
            depth: tree.depths(),
        }
    }

    fn len(&self) -> usize {
        self.last.len()
    }

    fn leaf(&self, i: u32) -> bool {
        self.last[i as usize] == i + 1
    }

    /// Whether `a` is `b` or above it.
    fn above(&self, a: u32, b: u32) -> bool {
        a <= b && b < self.last[a as usize]
    }

    fn related(&self, a: u32, b: u32) -> bool {
        self.above(a, b) || self.above(b, a)
    }

    /// The lowest node above both.
    fn meet(&self, mut a: u32, b: u32) -> u32 {
        while !self.above(a, b) {
            a = self.tree.parent[a as usize];
        }
        a
    }
}

/// Per tree node, the size of its separator: the vertices it owns that have
/// a neighbour below it (the others hang from the separator); of a leaf, all
/// its vertices.
pub fn separator_sizes(g: &SymGraph, nd: &NestedDissection) -> Vec<u32> {
    let mut node = vec![INVALID; g.node_count()];
    let owner = nd.tree.owner_of_ranks(nd.order.len());
    for (r, &u) in nd.order.iter().enumerate() {
        node[u as usize] = owner[r];
    }
    sizes(g, &Nav::new(&nd.tree), &node)
}

fn sizes(g: &SymGraph, nav: &Nav, node: &[u32]) -> Vec<u32> {
    let mut out = vec![0u32; nav.len()];
    for (u, &i) in node.iter().enumerate() {
        let below = |&w: &u32| node[w as usize] != i && nav.above(i, node[w as usize]);
        if nav.leaf(i) || g.neighbors(u as u32).iter().any(below) {
            out[i as usize] += 1;
        }
    }
    out
}

/// A vertex not placed yet; [`PLACING`]: in the set being placed.
const FREE: u32 = INVALID;
const PLACING: u32 = INVALID - 1;

/// Position of a vertex among those of its tree node: the old rank of the
/// first old vertex after it, then a number that puts the new vertices
/// before that one, the last placed first.
type Key = (u32, u32);
const OLD: u32 = u32::MAX;

/// The new graph being fitted into the old tree.
struct Fit<'a> {
    g: &'a SymGraph,
    prev: &'a GroupPartition,
    nav: Nav<'a>,
    /// Vertex → old rank, [`INVALID`] for a new one.
    old: Vec<u32>,
    /// Vertex → tree node.
    node: Vec<u32>,
    key: Vec<Key>,
}

/// Orders `g` (`ids`: the OSM node id of each vertex, distinct) as `prev`
/// did where it still can. An error when most vertices are unknown to
/// `prev`: it is then the partition of something else.
pub fn reuse(
    g: &SymGraph,
    ids: &[u64],
    lon: &[i32],
    lat: &[i32],
    prev: &GroupPartition,
    cfg: &OrderConfig,
    limits: &Limits,
) -> Result<Reused, String> {
    let n = g.node_count();
    if n == 0 || prev.nodes.is_empty() {
        let nd = nested_dissection(g, lon, lat, cfg);
        return Ok(Reused {
            base: separator_sizes(g, &nd),
            nd,
            cells: Vec::new(),
            stats: Stats {
                new: n,
                gone: prev.nodes.len(),
                ..Stats::default()
            },
        });
    }
    let old = match_ids(ids, &prev.nodes, crate::resolve_threads(cfg.threads));
    let kept = old.iter().filter(|&&r| r != INVALID).count();
    let mut stats = Stats {
        kept,
        new: n - kept,
        gone: prev.nodes.len() - kept,
        ..Stats::default()
    };
    if kept * 2 < n {
        return Err(format!(
            "the previous partition knows {kept} of the {n} vertices: it is not the one of an \
             earlier version of this map"
        ));
    }
    let node: Vec<u32> = {
        let owner = prev.tree.owner_of_ranks(prev.nodes.len());
        old.iter()
            .map(|&r| {
                if r == INVALID {
                    FREE
                } else {
                    owner[r as usize]
                }
            })
            .collect()
    };
    let mut fit = Fit {
        g,
        prev,
        nav: Nav::new(&prev.tree),
        node,
        key: old.iter().map(|&r| (r, OLD)).collect(),
        old,
    };
    stats.joined = fit.free_joined_components(cfg.min_balance, cfg.leaf_size);
    fit.place();
    fit.raise(&mut stats);
    let mut size = sizes(g, &fit.nav, &fit.node);
    // Each round may let others go down; few do.
    for _ in 0..4 {
        let lowered = fit.lower(&size);
        if lowered == 0 {
            break;
        }
        stats.lowered += lowered;
        size = sizes(g, &fit.nav, &fit.node);
    }
    let redo: Vec<bool> = (0..fit.nav.len())
        .map(|i| {
            let leaf = fit.nav.leaf(i as u32);
            let (ratio, slack) = if leaf {
                (limits.leaf_ratio, limits.leaf_slack)
            } else {
                (limits.separator_ratio, limits.separator_slack)
            };
            // On disconnected graphs, a root/component-split separator has
            // base 0. Use a sublinear floor in its subtree size so a few
            // bridged island pairs do not trigger a full re-dissection.
            let eff_base = if !leaf && prev.base[i] == 0 {
                let sub_n = (prev.tree.end[i] - prev.tree.begin[i]) as f64;
                sub_n.powf(0.25)
            } else {
                prev.base[i] as f64
            };
            size[i] as f64 > eff_base * (1.0 + ratio) + slack
        })
        .collect();
    Ok(fit.assemble(lon, lat, cfg, &redo, stats))
}

/// For each id, its index in `prev` or [`INVALID`].
fn match_ids(ids: &[u64], prev: &[u64], threads: usize) -> Vec<u32> {
    let make_sorted = |v: &[u64]| {
        let mut s: Vec<(u64, u32)> = v.iter().enumerate().map(|(i, &x)| (x, i as u32)).collect();
        s.sort_unstable();
        s
    };
    let (prev_s, ids_s) = if threads > 1 && ids.len().max(prev.len()) >= 16_384 {
        std::thread::scope(|sc| {
            let h = sc.spawn(|| make_sorted(prev));
            let ids_s = make_sorted(ids);
            (h.join().unwrap(), ids_s)
        })
    } else {
        (make_sorted(prev), make_sorted(ids))
    };
    let mut out = vec![INVALID; ids.len()];
    let mut j = 0;
    for (id, u) in ids_s {
        while j < prev_s.len() && prev_s[j].0 < id {
            j += 1;
        }
        if j < prev_s.len() && prev_s[j].0 == id {
            out[u as usize] = prev_s[j].1;
        }
    }
    out
}

impl Fit<'_> {
    /// Step 1: frees the smaller of the components that are joined. A
    /// component of at least `balance` of the whole stays (unless the whole
    /// joined component fits in one leaf): one vertex raised is then a
    /// separator worth having.
    fn free_joined_components(&mut self, balance: f64, leaf_size: usize) -> usize {
        let nav = &self.nav;
        let tree = &self.prev.tree;
        let mut vertex = vec![INVALID; self.prev.nodes.len()];
        for (u, &r) in self.old.iter().enumerate() {
            if r != INVALID {
                vertex[r as usize] = u as u32;
            }
        }
        let mut seen = vec![INVALID; self.node.len()];
        let mut side = vec![INVALID; nav.len()];
        let mut part: Vec<u32> = Vec::new();
        let mut freed = 0;
        for top in 0..nav.len() as u32 {
            if nav.leaf(top) || self.prev.base[top as usize] != 0 {
                continue;
            }
            // The child of `top` above each node below it.
            for i in top + 1..nav.last[top as usize] {
                let p = tree.parent[i as usize];
                side[i as usize] = if p == top { i } else { side[p as usize] };
            }
            let below = |j: u32| j != top && nav.above(top, j);
            for r in tree.begin[top as usize]..tree.own_begin[top as usize] {
                let s = vertex[r as usize];
                if s == INVALID || self.node[s as usize] == FREE || seen[s as usize] == top {
                    continue;
                }
                // What the new graph connects to `s` below `top`, and how
                // many old vertices of it are on each side.
                part.clear();
                part.push(s);
                seen[s as usize] = top;
                let mut count: BTreeMap<u32, usize> = BTreeMap::new();
                let mut next = 0;
                while next < part.len() {
                    let u = part[next];
                    next += 1;
                    if self.node[u as usize] != FREE {
                        *count
                            .entry(side[self.node[u as usize] as usize])
                            .or_default() += 1;
                    }
                    for &w in self.g.neighbors(u) {
                        let j = self.node[w as usize];
                        if seen[w as usize] != top && (j == FREE || below(j)) {
                            seen[w as usize] = top;
                            part.push(w);
                        }
                    }
                }
                if count.len() < 2 {
                    continue;
                }
                let total: usize = count.values().sum();
                let largest = *count
                    .iter()
                    .max_by_key(|&(&i, &c)| (c, Reverse(i)))
                    .unwrap()
                    .0;
                for &u in &part {
                    let j = self.node[u as usize];
                    if j == FREE || side[j as usize] == largest {
                        continue;
                    }
                    if total <= leaf_size
                        || (count[&side[j as usize]] as f64) < balance * total as f64
                    {
                        self.node[u as usize] = FREE;
                        freed += 1;
                    }
                }
            }
        }
        freed
    }

    /// Step 2: a tree node for each free vertex.
    fn place(&mut self) {
        let known = self.node.clone();
        let mut set: Vec<u32> = Vec::new();
        let mut placed: Vec<(u32, u32, u32)> = Vec::new();
        for s in 0..self.node.len() as u32 {
            if self.node[s as usize] != FREE {
                continue;
            }
            // The free vertices connected to `s`, the deepest tree node
            // around them, and whether all are on its path to the root.
            set.clear();
            set.push(s);
            self.node[s as usize] = PLACING;
            let (mut deepest, mut near, mut path) = (0u32, s, true);
            let mut next = 0;
            while next < set.len() {
                let u = set[next];
                next += 1;
                for &w in self.g.neighbors(u) {
                    match self.node[w as usize] {
                        PLACING => {}
                        FREE => {
                            self.node[w as usize] = PLACING;
                            set.push(w);
                        }
                        i if !self.nav.related(deepest, i) => path = false,
                        i if i > deepest => (deepest, near) = (i, u),
                        _ => {}
                    }
                }
            }
            let leaf = path.then(|| self.leaf_below(&known, near, deepest));
            // From the placed neighbours inwards, or from anywhere without.
            let nav = &self.nav;
            let is_placed = |node: &[u32], w: u32| node[w as usize] < PLACING;
            let mut round: Vec<u32> = set
                .iter()
                .copied()
                .filter(|&u| {
                    let mut ws = self.g.neighbors(u).iter();
                    ws.any(|&w| is_placed(&self.node, w))
                })
                .collect();
            if round.is_empty() {
                round.push(s);
            }
            let mut number = OLD;
            while !round.is_empty() {
                number -= 1;
                placed.clear();
                for &u in &round {
                    let around = || {
                        let ws = self.g.neighbors(u).iter();
                        ws.filter(|&&w| is_placed(&self.node, w))
                            .map(|&w| (self.node[w as usize], self.key[w as usize].0))
                    };
                    let i = leaf.unwrap_or_else(|| {
                        let up = |i: u32| (nav.depth[i as usize], Reverse(i));
                        let deepest = around().map(|x| x.0).max_by_key(|&i| up(i));
                        self.leaf_below(&known, u, deepest.expect("a placed neighbour"))
                    });
                    let before = around().filter(|x| x.0 == i).map(|x| x.1).min();
                    placed.push((u, i, before.unwrap_or(0)));
                }
                for &(u, i, before) in &placed {
                    self.node[u as usize] = i;
                    self.key[u as usize] = (before, number);
                }
                let mut ahead = Vec::new();
                for &u in &round {
                    for &w in self.g.neighbors(u) {
                        if self.node[w as usize] == PLACING {
                            ahead.push(w);
                        }
                    }
                }
                ahead.sort_unstable();
                ahead.dedup();
                round = ahead;
            }
        }
    }

    /// The leaf of the vertex nearest to `u` among those below `i`:
    /// vertices are numbered along a Hilbert curve.
    fn leaf_below(&self, known: &[u32], u: u32, i: u32) -> u32 {
        if self.nav.leaf(i) {
            return i;
        }
        let u = u as usize;
        for d in 1..=1000 {
            for x in [u.checked_sub(d), Some(u + d)].into_iter().flatten() {
                if let Some(&j) = known.get(x)
                    && j != FREE
                    && self.nav.leaf(j)
                    && self.nav.above(i, j)
                {
                    return j;
                }
            }
        }
        // The first one.
        (i..).find(|&j| self.nav.leaf(j)).unwrap()
    }

    /// Step 3: raises one end of each edge between unrelated tree nodes.
    /// Raising a vertex keeps its other edges valid: a node above or below
    /// its old one is above or below any node on the path to the root.
    fn raise(&mut self, stats: &mut Stats) {
        let mut edges: Vec<(u32, u32, u32)> = Vec::new();
        for u in 0..self.node.len() as u32 {
            for &w in self.g.neighbors(u) {
                let (a, b) = (self.node[u as usize], self.node[w as usize]);
                if u < w && !self.nav.related(a, b) {
                    edges.push((u, w, self.nav.meet(a, b)));
                }
            }
        }
        stats.crossing = edges.len();
        // Rather new vertices, then those of few neighbours.
        let cost = |u: u32| {
            let known = self.old[u as usize] != INVALID;
            (known, self.g.neighbors(u).len(), u)
        };
        for (u, i) in cover(&edges, cost) {
            self.node[u as usize] = i;
            // First of its node: the lower in the separator, the fewer
            // searches cross it.
            self.key[u as usize] = (0, 0);
            stats.raised += 1;
            stats.raised_new += (self.old[u as usize] == INVALID) as usize;
        }
    }

    /// Step 4: moves the vertices of grown separators whose neighbours are
    /// all on one path of the tree to the deepest of them. Returns how many.
    fn lower(&mut self, size: &[u32]) -> usize {
        let mut lowered = 0;
        for u in 0..self.node.len() {
            let i = self.node[u];
            if self.nav.leaf(i) || size[i as usize] <= self.prev.base[i as usize] {
                continue;
            }
            let (mut to, mut before, mut path) = (i, u32::MAX, true);
            for &w in self.g.neighbors(u as u32) {
                let j = self.node[w as usize];
                if !self.nav.related(to, j) {
                    path = false;
                    break;
                }
                if j > to {
                    (to, before) = (j, u32::MAX);
                }
                if j == to {
                    before = before.min(self.key[w as usize].0);
                }
            }
            if path && to != i {
                self.node[u] = to;
                self.key[u] = (before, 0);
                lowered += 1;
            }
        }
        lowered
    }

    /// The order and the tree, the subtrees of `redo` dissected again and
    /// the empty ones left out.
    fn assemble(
        self,
        lon: &[i32],
        lat: &[i32],
        cfg: &OrderConfig,
        redo: &[bool],
        mut stats: Stats,
    ) -> Reused {
        let Fit {
            g,
            prev,
            nav,
            old,
            node,
            key,
        } = self;
        drop(old);
        let tree = &prev.tree;
        let (n, k) = (node.len(), nav.len());
        let old_cell = tree_cells(tree, &prev.cells);
        // Per node, the topmost subtree to redo it is in.
        let mut within = vec![INVALID; k];
        for i in 0..k {
            if i > 0 {
                within[i] = within[tree.parent[i] as usize];
            }
            if within[i] == INVALID && redo[i] {
                within[i] = i as u32;
            }
        }
        // Flat CSR of vertices per target node (avoids millions of tiny Vecs).
        let mut own_len = vec![0u32; k];
        for &i in &node {
            let top = within[i as usize];
            own_len[if top == INVALID { i } else { top } as usize] += 1;
        }
        let mut count: Vec<usize> = own_len.iter().map(|&c| c as usize).collect();
        for i in (1..k).rev() {
            count[tree.parent[i] as usize] += count[i];
        }
        // A non-leaf separator whose children are all empty becomes a leaf;
        // if it exceeds `leaf_size`, dissect it rather than keeping an oversized
        // leaf with stale separator base.
        for i in 0..k {
            if within[i] == INVALID
                && !nav.leaf(i as u32)
                && count[i] > 0
                && count[i] == own_len[i] as usize
                && count[i] > cfg.leaf_size
            {
                within[i] = i as u32;
            }
        }
        let mut own_off = Vec::with_capacity(k + 1);
        let mut sum = 0u32;
        for &c in &own_len {
            own_off.push(sum);
            sum += c;
        }
        own_off.push(sum);
        let mut cursor = own_off[..k].to_vec();
        let mut own_verts = vec![0u32; n];
        for (u, &i) in node.iter().enumerate() {
            let top = within[i as usize];
            let dst = if top == INVALID { i } else { top } as usize;
            let p = cursor[dst] as usize;
            cursor[dst] += 1;
            own_verts[p] = u as u32;
        }
        drop((cursor, node));
        let mut order: Vec<u32> = Vec::with_capacity(n);
        let (mut parent, mut begin) = (Vec::new(), Vec::new());
        let (mut own_begin, mut end) = (Vec::new(), Vec::new());
        let mut base: Vec<u32> = Vec::new();
        let mut cells: Vec<(u32, u32, u32)> = Vec::new();
        let mut local = vec![INVALID; n];
        // The open nodes, from the root: (old node, new node). A node is
        // closed, its own vertices ordered, after its last child.
        let mut open: Vec<(usize, u32)> = Vec::new();
        let mut i = 0;
        loop {
            while let Some(&(o, me)) = open.last() {
                if i < nav.last[o] as usize {
                    break;
                }
                open.pop();
                own_begin[me as usize] = order.len() as u32;
                let slice = &mut own_verts[own_off[o] as usize..own_off[o + 1] as usize];
                slice.sort_unstable_by_key(|&u| (key[u as usize], u));
                order.extend_from_slice(slice);
                end[me as usize] = order.len() as u32;
            }
            if i == k {
                break;
            }
            if count[i] == 0 {
                i = nav.last[i] as usize;
                continue;
            }
            let at = order.len() as u32;
            let above = open.last().map_or(INVALID, |x| x.1);
            // The old cell whose topmost subtrees include this one.
            let c = old_cell[i];
            if c != INVALID && (i == 0 || old_cell[tree.parent[i] as usize] != c) {
                let e = at + count[i] as u32;
                match cells.last_mut() {
                    Some(l) if l.2 == c => l.1 = e,
                    _ => cells.push((at, e, c)),
                }
            }
            let me = parent.len() as u32;
            if within[i] == i as u32 {
                let vs = &own_verts[own_off[i] as usize..own_off[i + 1] as usize];
                stats.redone.push(vs.len());
                let sub = induced(g, vs, &mut local);
                let pick = |a: &[i32]| -> Vec<i32> { vs.iter().map(|&u| a[u as usize]).collect() };
                let nd = nested_dissection(&sub, &pick(lon), &pick(lat), cfg);
                base.extend(separator_sizes(&sub, &nd));
                parent.push(above);
                parent.extend(nd.tree.parent.iter().skip(1).map(|p| p + me));
                begin.extend(nd.tree.begin.iter().map(|r| r + at));
                own_begin.extend(nd.tree.own_begin.iter().map(|r| r + at));
                end.extend(nd.tree.end.iter().map(|r| r + at));
                order.extend(nd.order.iter().map(|&u| vs[u as usize]));
                i = nav.last[i] as usize;
            } else {
                let is_now_leaf = count[i] == own_len[i] as usize;
                parent.push(above);
                begin.push(at);
                own_begin.push(0);
                end.push(0);
                base.push(if !nav.leaf(i as u32) && is_now_leaf {
                    own_len[i]
                } else {
                    prev.base[i]
                });
                open.push((i, me));
                i += 1;
            }
        }
        assert_eq!(order.len(), n, "every vertex is ordered once");
        let tree = SeparatorTree {
            parent: Cow::Owned(parent),
            begin: Cow::Owned(begin),
            own_begin: Cow::Owned(own_begin),
            end: Cow::Owned(end),
        };
        Reused {
            nd: NestedDissection { order, tree },
            base,
            cells: cells.into_iter().map(|(b, e, _)| (b, e)).collect(),
            stats,
        }
    }
}

/// The subgraph on `vs` (ascending); `local`: scratch, all [`INVALID`].
fn induced(g: &SymGraph, vs: &[u32], local: &mut [u32]) -> SymGraph {
    for (i, &u) in vs.iter().enumerate() {
        local[u as usize] = i as u32;
    }
    let mut first_out = Vec::with_capacity(vs.len() + 1);
    first_out.push(0u32);
    let mut adj = Vec::new();
    for &u in vs {
        let inside = |&w: &u32| Some(local[w as usize]).filter(|&w| w != INVALID);
        adj.extend(g.neighbors(u).iter().filter_map(inside));
        first_out.push(adj.len() as u32);
    }
    for &u in vs {
        local[u as usize] = INVALID;
    }
    SymGraph { first_out, adj }
}

/// A small vertex cover of `edges` (`(u, w, i)`: `i` the tree node where
/// they meet): the neighbour of a vertex with one edge left, which some
/// smallest cover contains, else the vertex with the most edges left; ties
/// to the least `cost`. With each vertex, the topmost tree node of the edges
/// it covers (they are all above it).
fn cover<C: Ord + Copy>(edges: &[(u32, u32, u32)], cost: impl Fn(u32) -> C) -> Vec<(u32, u32)> {
    let mut ends: Vec<u32> = edges.iter().flat_map(|e| [e.0, e.1]).collect();
    ends.sort_unstable();
    ends.dedup();
    let mut adj: Vec<Vec<(usize, u32)>> = vec![Vec::new(); ends.len()];
    for &(u, w, i) in edges {
        let [a, b] = [u, w].map(|x| ends.binary_search(&x).unwrap());
        adj[a].push((b, i));
        adj[b].push((a, i));
    }
    let costs: Vec<C> = ends.iter().map(|&u| cost(u)).collect();
    let mut left: Vec<usize> = adj.iter().map(Vec::len).collect();
    let mut taken = vec![false; ends.len()];
    let mut single: Vec<usize> = (0..ends.len()).rev().filter(|&a| left[a] == 1).collect();
    // By edges left when pushed: they only decrease.
    let mut most: BinaryHeap<(usize, Reverse<C>, usize)> = (0..ends.len())
        .map(|a| (left[a], Reverse(costs[a]), a))
        .collect();
    let mut out = Vec::new();
    loop {
        let mut pick = None;
        while let Some(a) = single.pop() {
            if left[a] == 1 {
                let b = adj[a].iter().find(|x| !taken[x.0]).unwrap().0;
                pick = Some(if left[b] == 1 && costs[a] < costs[b] {
                    a
                } else {
                    b
                });
                break;
            }
        }
        while pick.is_none() {
            match most.pop() {
                None | Some((0, ..)) => return out,
                Some((l, c, a)) if l != left[a] => most.push((left[a], c, a)),
                Some((_, _, a)) => pick = Some(a),
            }
        }
        let a = pick.unwrap();
        taken[a] = true;
        left[a] = 0;
        let mut top = INVALID;
        for &(b, i) in &adj[a] {
            if !taken[b] {
                top = top.min(i);
                left[b] -= 1;
                if left[b] == 1 {
                    single.push(b);
                }
            }
        }
        out.push((ends[a], top));
    }
}
