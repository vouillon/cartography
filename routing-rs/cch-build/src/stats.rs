//! Statistics of a CCH topology.

use cch::{Cch, INVALID};
use std::fmt;

/// Size and search-space figures of a CCH.
#[derive(Clone, Debug, Default)]
pub struct CchStats {
    /// Nodes.
    pub nodes: usize,
    /// Original directed edges.
    pub edges: usize,
    /// Upward arcs of the chordal completion.
    pub arcs: usize,
    /// Triangles (work of one basic customisation).
    pub triangles: u64,
    /// Separator tree nodes.
    pub tree_nodes: usize,
    /// Leaf cells.
    pub leaves: usize,
    /// Separator of the topmost tree node that has one (following the
    /// largest component when the top splits into components).
    pub top_separator: usize,
    /// Elimination-tree height (nodes on the longest root path).
    pub etree_height: usize,
    /// Maximum search space (nodes on a root path).
    pub max_search_nodes: usize,
    /// Average search space in nodes.
    pub avg_search_nodes: f64,
    /// Maximum search space in arcs (arcs relaxed by one half-query).
    pub max_search_arcs: u64,
    /// Average search space in arcs.
    pub avg_search_arcs: f64,
}

/// Computes [`CchStats`].
pub fn cch_stats(cch: &Cch) -> CchStats {
    let n = cch.node_count();
    let depth = cch.etree_depths();
    let mut arcs_above = vec![0u64; n];
    for x in (0..n).rev() {
        let p = cch.parent[x];
        arcs_above[x] = cch.up_arcs(x as u32).len() as u64
            + if p == INVALID {
                0
            } else {
                arcs_above[p as usize]
            };
    }
    let t = &cch.tree;
    let mut largest_child = vec![INVALID; t.len()];
    for i in 1..t.len() {
        let p = t.parent[i] as usize;
        let size = |j: usize| t.end[j] - t.begin[j];
        if largest_child[p] == INVALID || size(i) > size(largest_child[p] as usize) {
            largest_child[p] = i as u32;
        }
    }
    let mut top_separator = 0;
    let mut i = 0usize;
    while i < t.len() {
        let own = (t.end[i] - t.own_begin[i]) as usize;
        if own > 0 || largest_child[i] == INVALID {
            top_separator = own;
            break;
        }
        i = largest_child[i] as usize;
    }
    let nn = n.max(1) as f64;
    CchStats {
        nodes: n,
        edges: cch.edge_count(),
        arcs: cch.arc_count(),
        triangles: cch.triangle_count(),
        tree_nodes: t.len(),
        leaves: largest_child.iter().filter(|&&c| c == INVALID).count(),
        top_separator,
        etree_height: depth.iter().map(|&d| d as usize + 1).max().unwrap_or(0),
        max_search_nodes: depth.iter().map(|&d| d as usize + 1).max().unwrap_or(0),
        avg_search_nodes: depth.iter().map(|&d| d as f64 + 1.0).sum::<f64>() / nn,
        max_search_arcs: arcs_above.iter().copied().max().unwrap_or(0),
        avg_search_arcs: arcs_above.iter().map(|&a| a as f64).sum::<f64>() / nn,
    }
}

impl fmt::Display for CchStats {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "nodes                 {}", self.nodes)?;
        writeln!(f, "original edges        {}", self.edges)?;
        writeln!(
            f,
            "cch arcs              {} ({:.2} per node)",
            self.arcs,
            self.arcs as f64 / self.nodes.max(1) as f64
        )?;
        writeln!(f, "triangles             {}", self.triangles)?;
        writeln!(
            f,
            "separator tree nodes  {} ({} leaf cells)",
            self.tree_nodes, self.leaves
        )?;
        writeln!(f, "top separator         {}", self.top_separator)?;
        writeln!(f, "elimination tree h.   {}", self.etree_height)?;
        writeln!(
            f,
            "search space nodes    max {} avg {:.1}",
            self.max_search_nodes, self.avg_search_nodes
        )?;
        write!(
            f,
            "search space arcs     max {} avg {:.1}",
            self.max_search_arcs, self.avg_search_arcs
        )
    }
}
