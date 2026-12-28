//! Graph reduction before nested dissection: trees hanging off the graph
//! (degree ≤ 1 nodes, peeled repeatedly) and chains of degree-2 nodes are
//! taken out, the rest (the *core*: nodes of degree ≥ 3 after peeling, plus
//! one anchor per cycle component) is dissected, and the removed nodes are
//! spliced back at the lowest ranks of the separator-tree node that owns
//! what they hang from (see [`crate::order`]).
//!
//! A chain `a - c1 - ... - ck - b` (`a`, `b` core nodes, possibly equal)
//! becomes the core edge `a - b`: eliminating its interior first creates
//! exactly that fill edge, so the dissection sees the right graph. Peeled
//! nodes are eliminated in peel order, each with at most one upward
//! neighbour (no fill at all).

use crate::undirected::SymGraph;
use cch::INVALID;

/// A chain of degree-2 nodes between two core nodes.
#[derive(Clone, Debug)]
pub struct Chain {
    /// Original id of one end (a core node).
    pub a: u32,
    /// Original id of the other end (may equal `a`: a loop).
    pub b: u32,
    /// Interior nodes (original ids), in path order from `a` to `b`.
    pub nodes: Vec<u32>,
}

/// The reduced graph and what was taken out.
#[derive(Clone, Debug)]
pub struct Reduced {
    /// Original node → core id, [`INVALID`] for removed nodes.
    pub core_of: Vec<u32>,
    /// Core id → original node.
    pub core_nodes: Vec<u32>,
    /// Core graph (CSR over core ids, sorted, no duplicates, no loops).
    pub first_out: Vec<u32>,
    /// See `first_out`.
    pub head: Vec<u32>,
    /// Chains.
    pub chains: Vec<Chain>,
    /// Chain of each original node, [`INVALID`] if not a chain interior node.
    pub chain_of: Vec<u32>,
    /// Peeled nodes in peel order.
    pub peeled: Vec<u32>,
    /// Per peeled node (original id): the core or chain node its tree hangs
    /// from, or [`INVALID`] for trees that are whole components.
    pub root: Vec<u32>,
}

impl Reduced {
    /// The identity reduction: every node is a core node.
    pub fn identity(g: &SymGraph) -> Self {
        let n = g.node_count();
        Reduced {
            core_of: (0..n as u32).collect(),
            core_nodes: (0..n as u32).collect(),
            first_out: g.first_out.clone(),
            head: g.adj.clone(),
            chains: Vec::new(),
            chain_of: vec![INVALID; n],
            peeled: Vec::new(),
            root: vec![INVALID; n],
        }
    }

    /// Peels trees and contracts chains.
    pub fn new(g: &SymGraph) -> Self {
        Self::new_with_threads(g, 1)
    }

    /// Peels trees and contracts chains, using `threads` for parallel CSR
    /// sorting/deduplication on large core graphs (bit-identical to `new`).
    pub fn new_with_threads(g: &SymGraph, threads: usize) -> Self {
        let n = g.node_count();
        let mut deg: Vec<u32> = (0..n).map(|u| g.neighbors(u as u32).len() as u32).collect();
        let mut gone = vec![false; n];
        let mut attach = vec![INVALID; n];
        let mut peeled = Vec::new();
        // Peel in id order, then as degrees drop (deterministic).
        let mut stack: Vec<u32> = (0..n as u32)
            .rev()
            .filter(|&u| deg[u as usize] <= 1)
            .collect();
        while let Some(u) = stack.pop() {
            if gone[u as usize] {
                continue;
            }
            gone[u as usize] = true;
            peeled.push(u);
            for &v in g.neighbors(u) {
                if !gone[v as usize] {
                    attach[u as usize] = v;
                    deg[v as usize] -= 1;
                    if deg[v as usize] == 1 {
                        stack.push(v);
                    }
                }
            }
        }
        // Roots of the hanging trees, in reverse peel order (a node's attach
        // is peeled later, or is a core node).
        let mut root = vec![INVALID; n];
        for &u in peeled.iter().rev() {
            let a = attach[u as usize];
            root[u as usize] = if a == INVALID {
                INVALID
            } else if !gone[a as usize] {
                a
            } else {
                root[a as usize]
            };
        }
        // Core: degree ≥ 3 are core nodes; degree-2 nodes form chains.
        let mut core_of = vec![INVALID; n];
        let mut core_nodes = Vec::new();
        for u in 0..n {
            if !gone[u] && deg[u] >= 3 {
                core_of[u] = core_nodes.len() as u32;
                core_nodes.push(u as u32);
            }
        }
        let live = |v: u32| !gone[v as usize];
        let mut chain_of = vec![INVALID; n];
        let mut chains: Vec<Chain> = Vec::new();
        // Walks from core node `a` through its live neighbour `first` (a
        // degree-2 node) to the next core node.
        let walk = |a: u32, first: u32, core_of: &Vec<u32>| -> (Vec<u32>, u32) {
            let mut nodes = vec![first];
            let (mut prev, mut cur) = (a, first);
            loop {
                let next = *g
                    .neighbors(cur)
                    .iter()
                    .find(|&&w| live(w) && w != prev)
                    .unwrap_or(&prev);
                // A 2-cycle a - cur - a cannot happen (no parallel edges), so
                // `next` differs from `prev` unless cur's two live neighbours
                // are both... impossible in a simple graph with deg 2.
                if core_of[next as usize] != INVALID {
                    return (nodes, next);
                }
                nodes.push(next);
                prev = cur;
                cur = next;
            }
        };
        for ci in 0..core_nodes.len() {
            let a = core_nodes[ci];
            for &w in g.neighbors(a) {
                if live(w) && core_of[w as usize] == INVALID && chain_of[w as usize] == INVALID {
                    let (nodes, b) = walk(a, w, &core_of);
                    let id = chains.len() as u32;
                    for &c in &nodes {
                        chain_of[c as usize] = id;
                    }
                    chains.push(Chain { a, b, nodes });
                }
            }
        }
        // Cycle components: degree-2 nodes not reached from a core node. The
        // smallest id becomes a core node, the rest a loop chain through it.
        for u in 0..n as u32 {
            if live(u) && core_of[u as usize] == INVALID && chain_of[u as usize] == INVALID {
                core_of[u as usize] = core_nodes.len() as u32;
                core_nodes.push(u);
                let first = *g
                    .neighbors(u)
                    .iter()
                    .find(|&&w| live(w))
                    .expect("cycle node has live neighbours");
                let (nodes, b) = walk(u, first, &core_of);
                debug_assert_eq!(b, u);
                let id = chains.len() as u32;
                for &c in &nodes {
                    chain_of[c as usize] = id;
                }
                chains.push(Chain { a: u, b, nodes });
            }
        }
        // Core graph: flat 2-pass CSR (no per-node Vec heap allocations), with
        // per-row sort/dedup parallelised across `threads` on large graphs.
        let nc = core_nodes.len();
        let mut raw_off: Vec<u32> = vec![0u32; nc + 1];
        for (c, &u) in core_nodes.iter().enumerate() {
            let mut d = 0u32;
            for &v in g.neighbors(u) {
                if core_of[v as usize] != INVALID {
                    d += 1;
                }
            }
            raw_off[c + 1] = d;
        }
        for ch in &chains {
            if ch.a != ch.b {
                let (ca, cb) = (
                    core_of[ch.a as usize] as usize,
                    core_of[ch.b as usize] as usize,
                );
                raw_off[ca + 1] += 1;
                raw_off[cb + 1] += 1;
            }
        }
        for c in 0..nc {
            raw_off[c + 1] += raw_off[c];
        }
        let total_raw = raw_off[nc] as usize;
        let mut raw_head: Vec<u32> = vec![0u32; total_raw];
        let mut cursor: Vec<u32> = raw_off[..nc].to_vec();
        for (c, &u) in core_nodes.iter().enumerate() {
            let mut pos = cursor[c] as usize;
            for &v in g.neighbors(u) {
                let cv = core_of[v as usize];
                if cv != INVALID {
                    raw_head[pos] = cv;
                    pos += 1;
                }
            }
            cursor[c] = pos as u32;
        }
        for ch in &chains {
            if ch.a != ch.b {
                let (ca, cb) = (core_of[ch.a as usize], core_of[ch.b as usize]);
                let pa = cursor[ca as usize] as usize;
                raw_head[pa] = cb;
                cursor[ca as usize] = (pa + 1) as u32;
                let pb = cursor[cb as usize] as usize;
                raw_head[pb] = ca;
                cursor[cb as usize] = (pb + 1) as u32;
            }
        }
        drop(cursor);

        // Sort + dedup each row slice in place and record its deduped length.
        let mut dedup_len: Vec<u32> = vec![0u32; nc];
        let dedup_row = |slice: &mut [u32]| -> u32 {
            let len = slice.len();
            if len <= 1 {
                return len as u32;
            }
            if len == 2 {
                if slice[0] > slice[1] {
                    slice.swap(0, 1);
                }
                return if slice[0] == slice[1] { 1 } else { 2 };
            }
            slice.sort_unstable();
            let mut w = 1usize;
            for r in 1..len {
                if slice[r] != slice[w - 1] {
                    slice[w] = slice[r];
                    w += 1;
                }
            }
            w as u32
        };
        let nthreads = crate::resolve_threads(threads).min(64);
        if nthreads > 1 && nc >= 32_768 {
            let chunk_nodes = (nc + nthreads - 1) / nthreads;
            let raw_off_ref: &[u32] = &raw_off;
            std::thread::scope(|s| {
                let mut head_rem: &mut [u32] = &mut raw_head;
                let mut len_rem: &mut [u32] = &mut dedup_len;
                let mut start_node = 0usize;
                while start_node < nc {
                    let end_node = (start_node + chunk_nodes).min(nc);
                    let edge_start = raw_off_ref[start_node] as usize;
                    let edge_end = raw_off_ref[end_node] as usize;
                    let (head_part, head_next) = head_rem.split_at_mut(edge_end - edge_start);
                    let (len_part, len_next) = len_rem.split_at_mut(end_node - start_node);
                    head_rem = head_next;
                    len_rem = len_next;
                    let off_slice = &raw_off_ref[start_node..=end_node];
                    s.spawn(move || {
                        for i in 0..(end_node - start_node) {
                            let lo = off_slice[i] as usize - edge_start;
                            let hi = off_slice[i + 1] as usize - edge_start;
                            len_part[i] = dedup_row(&mut head_part[lo..hi]);
                        }
                    });
                    start_node = end_node;
                }
            });
        } else {
            for c in 0..nc {
                let lo = raw_off[c] as usize;
                let hi = raw_off[c + 1] as usize;
                dedup_len[c] = dedup_row(&mut raw_head[lo..hi]);
            }
        }
        let mut first_out = Vec::with_capacity(nc + 1);
        first_out.push(0u32);
        let mut acc = 0u32;
        for &l in &dedup_len {
            acc += l;
            first_out.push(acc);
        }
        let total_dedup = acc as usize;
        let head = if total_dedup == total_raw {
            raw_head
        } else {
            let mut head = Vec::with_capacity(total_dedup);
            for c in 0..nc {
                let lo = raw_off[c] as usize;
                let len = dedup_len[c] as usize;
                head.extend_from_slice(&raw_head[lo..lo + len]);
            }
            head
        };
        Reduced {
            core_of,
            core_nodes,
            first_out,
            head,
            chains,
            chain_of,
            peeled,
            root,
        }
    }

    /// Number of core nodes.
    pub fn core_count(&self) -> usize {
        self.core_nodes.len()
    }
}

/// Appends the interior of a chain in nested-bisection order (middle last,
/// recursively), so that its elimination-tree height is logarithmic.
pub fn bisection_order(nodes: &[u32], out: &mut Vec<u32>) {
    // Explicit stack of (range, emitted?) to avoid recursion on long chains.
    let mut stack: Vec<(usize, usize, bool)> = vec![(0, nodes.len(), false)];
    while let Some((b, e, expanded)) = stack.pop() {
        if b >= e {
            continue;
        }
        let m = b + (e - b) / 2;
        if expanded {
            out.push(nodes[m]);
        } else {
            stack.push((b, e, true));
            stack.push((m + 1, e, false));
            stack.push((b, m, false));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bisection_is_a_permutation_middle_last() {
        for k in 0..40u32 {
            let nodes: Vec<u32> = (0..k).collect();
            let mut out = Vec::new();
            bisection_order(&nodes, &mut out);
            let mut s = out.clone();
            s.sort();
            assert_eq!(s, nodes);
            if k > 0 {
                assert_eq!(*out.last().unwrap(), k / 2);
            }
        }
    }
}
