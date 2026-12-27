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
        let mut total = 0u64;
        for i in 0..n {
            total += u64::from(deg[i + 1]);
            assert!(
                total < u64::from(u32::MAX),
                "SymGraph: too many undirected edge stubs ({total}) for u32 offsets"
            );
            deg[i + 1] = total as u32;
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

    /// Builds the symmetric graph of the arcs where `keep[e]` is true, directly
    /// from `g` without materializing an intermediate directed subgraph.
    /// Returns `(sym, vertex, lon, lat)` where `vertex[i]` is the global vertex
    /// id of local node `i` (ascending).
    pub fn from_graph_filtered(g: &Graph, keep: &[bool]) -> (Self, Vec<u32>, Vec<i32>, Vec<i32>) {
        assert_eq!(keep.len(), g.edge_count());
        let (sym, vertex) = Self::of_arcs(g, |a| keep[a]);
        let lon: Vec<i32> = vertex.iter().map(|&u| g.lon[u as usize]).collect();
        let lat: Vec<i32> = vertex.iter().map(|&u| g.lat[u as usize]).collect();
        (sym, vertex, lon, lat)
    }

    /// [`SymGraph::from_graph_filtered`] for the arcs `keep` says, without the
    /// coordinates.
    pub fn of_arcs(g: &Graph, keep: impl Fn(usize) -> bool) -> (Self, Vec<u32>) {
        let gn = g.node_count();
        let mut used = vec![false; gn];
        for u in 0..gn as u32 {
            for e in g.out_edges(u) {
                if keep(e) {
                    used[u as usize] = true;
                    used[g.head[e] as usize] = true;
                }
            }
        }
        let vertex: Vec<u32> = (0..gn as u32).filter(|&u| used[u as usize]).collect();
        let n = vertex.len();
        drop(used);
        let mut local = vec![cch::INVALID; gn];
        for (i, &u) in vertex.iter().enumerate() {
            local[u as usize] = i as u32;
        }
        let mut deg = vec![0u32; n + 1];
        for (lu, &u) in vertex.iter().enumerate() {
            for e in g.out_edges(u) {
                if keep(e) {
                    let v = g.head[e];
                    if u != v {
                        let lv = local[v as usize] as usize;
                        deg[lu + 1] += 1;
                        deg[lv + 1] += 1;
                    }
                }
            }
        }
        let mut total = 0u64;
        for i in 0..n {
            total += u64::from(deg[i + 1]);
            assert!(
                total < u64::from(u32::MAX),
                "SymGraph: too many undirected edge stubs ({total}) for u32 offsets"
            );
            deg[i + 1] = total as u32;
        }
        let mut next = deg[..n].to_vec();
        let mut adj = vec![0u32; deg[n] as usize];
        for (lu, &u) in vertex.iter().enumerate() {
            let lu32 = lu as u32;
            for e in g.out_edges(u) {
                if keep(e) {
                    let v = g.head[e];
                    if u != v {
                        let lv = local[v as usize];
                        adj[next[lu] as usize] = lv;
                        next[lu] += 1;
                        adj[next[lv as usize] as usize] = lu32;
                        next[lv as usize] += 1;
                    }
                }
            }
        }
        drop(next);
        drop(local);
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
        adj.shrink_to_fit();
        drop(deg);
        (SymGraph { first_out, adj }, vertex)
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
