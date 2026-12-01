//! The undirected simple graph underlying a directed graph: what the
//! ordering and the contraction work on (CCH topology ignores directions,
//! weights, parallel edges and self-loops).

use cch::Graph;

/// Symmetric CSR: for each node, its distinct neighbours (no self), sorted.
#[derive(Clone, Debug)]
pub struct SymGraph {
    /// Offsets, length n + 1.
    pub first_out: Vec<u32>,
    /// Neighbours.
    pub adj: Vec<u32>,
}

impl SymGraph {
    /// Symmetrises `g`, dropping self-loops and duplicates.
    pub fn from_graph(g: &Graph) -> Self {
        let n = g.node_count();
        let mut deg = vec![0u32; n + 1];
        for u in 0..n as u32 {
            for e in g.out_edges(u) {
                let v = g.head[e];
                if u != v {
                    deg[u as usize + 1] += 1;
                    deg[v as usize + 1] += 1;
                }
            }
        }
        for i in 0..n {
            deg[i + 1] += deg[i];
        }
        let mut next = deg[..n].to_vec();
        let mut adj = vec![0u32; deg[n] as usize];
        for u in 0..n as u32 {
            for e in g.out_edges(u) {
                let v = g.head[e];
                if u != v {
                    adj[next[u as usize] as usize] = v;
                    next[u as usize] += 1;
                    adj[next[v as usize] as usize] = u;
                    next[v as usize] += 1;
                }
            }
        }
        // Sort and deduplicate each list, compacting in place.
        let mut first_out = vec![0u32; n + 1];
        let mut w = 0usize;
        for u in 0..n {
            let (b, e) = (deg[u] as usize, deg[u + 1] as usize);
            adj[b..e].sort_unstable();
            let start = w;
            for i in b..e {
                if w == start || adj[w - 1] != adj[i] {
                    adj[w] = adj[i];
                    w += 1;
                }
            }
            first_out[u + 1] = w as u32;
        }
        adj.truncate(w);
        SymGraph { first_out, adj }
    }

    /// Number of nodes.
    pub fn node_count(&self) -> usize {
        self.first_out.len() - 1
    }

    /// Neighbours of `u`, sorted.
    pub fn neighbors(&self, u: u32) -> &[u32] {
        &self.adj[self.first_out[u as usize] as usize..self.first_out[u as usize + 1] as usize]
    }
}
