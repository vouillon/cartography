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
        // Core graph: direct edges between core nodes, and chain edges.
        let nc = core_nodes.len();
        let mut lists: Vec<Vec<u32>> = vec![Vec::new(); nc];
        for (c, &u) in core_nodes.iter().enumerate() {
            for &v in g.neighbors(u) {
                let cv = core_of[v as usize];
                if cv != INVALID {
                    lists[c].push(cv);
                }
            }
        }
        for ch in &chains {
            if ch.a != ch.b {
                let (ca, cb) = (core_of[ch.a as usize], core_of[ch.b as usize]);
                lists[ca as usize].push(cb);
                lists[cb as usize].push(ca);
            }
        }
        let mut first_out = Vec::with_capacity(nc + 1);
        first_out.push(0u32);
        let mut head = Vec::new();
        for l in &mut lists {
            l.sort_unstable();
            l.dedup();
            head.extend_from_slice(l);
            first_out.push(head.len() as u32);
        }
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
