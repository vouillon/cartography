//! Unit-capacity max-flow / min-cut (Dinic) between two node sets of an
//! undirected graph, and the conversion of the edge cut into a node
//! separator (minimum vertex cover of the cut edges, by König's theorem).
//!
//! Each undirected edge `{u, v}` has capacity 1 in each direction. It is
//! stored as two arcs `u → v` and `v → u` that are each other's twin; the
//! flow on an arc is -1, 0 or 1 and the flow on the twin is its opposite,
//! so the residual capacity of an arc is `1 - flow` (0, 1 or 2).
//!
//! Everything is iterative: the augmenting DFS keeps an explicit stack, so
//! long paths in large graphs cannot overflow the call stack.

/// Node role in a cut problem.
pub const FREE: u8 = 0;
/// Node belongs to the source set.
pub const SOURCE: u8 = 1;
/// Node belongs to the sink set.
pub const SINK: u8 = 2;

const NONE: u32 = u32::MAX;

/// A local undirected graph in CSR form with twin arcs, over `0..n`.
#[derive(Clone, Debug, Default)]
pub struct FlowGraph {
    /// Offsets, length n + 1.
    pub first_out: Vec<u32>,
    /// Arc heads.
    pub head: Vec<u32>,
    /// Twin arc of each arc.
    pub twin: Vec<u32>,
}

impl FlowGraph {
    /// Number of nodes.
    pub fn node_count(&self) -> usize {
        self.first_out.len() - 1
    }

    fn arcs(&self, u: u32) -> std::ops::Range<usize> {
        self.first_out[u as usize] as usize..self.first_out[u as usize + 1] as usize
    }

    /// Fills `twin` for a symmetric graph whose adjacency lists are sorted.
    pub fn compute_twins(&mut self) {
        self.twin.clear();
        self.twin.resize(self.head.len(), NONE);
        for u in 0..self.node_count() as u32 {
            for a in self.arcs(u) {
                let v = self.head[a];
                let r = self.arcs(v);
                let i = self.head[r.clone()]
                    .binary_search(&u)
                    .expect("graph is not symmetric");
                self.twin[a] = (r.start + i) as u32;
            }
        }
    }
}

/// Result of [`min_cut`].
#[derive(Clone, Debug)]
pub struct Cut {
    /// Max-flow value = number of cut edges.
    pub flow: u32,
    /// Source side: nodes reachable from the sources in the residual graph.
    pub source_side: Vec<bool>,
}

/// Dinic's algorithm from all `SOURCE` nodes to all `SINK` nodes.
pub fn min_cut(g: &FlowGraph, role: &[u8]) -> Cut {
    let n = g.node_count();
    let mut flow = vec![0i8; g.head.len()];
    let mut level = vec![NONE; n];
    let mut cur = vec![0u32; n];
    let mut queue: Vec<u32> = Vec::with_capacity(n);
    let mut path: Vec<u32> = Vec::new(); // arcs of the current DFS path
    let mut total = 0u32;
    let sources: Vec<u32> = (0..n as u32)
        .filter(|&u| role[u as usize] == SOURCE)
        .collect();
    let residual = |flow: &[i8], a: usize| 1 - flow[a] as i32;

    loop {
        // BFS levels from the sources, stopping below the first sink level.
        level.fill(NONE);
        queue.clear();
        for &s in &sources {
            level[s as usize] = 0;
            queue.push(s);
        }
        let mut sink_level = NONE;
        let mut qi = 0;
        while qi < queue.len() {
            let u = queue[qi];
            qi += 1;
            let lu = level[u as usize];
            if role[u as usize] == SINK {
                sink_level = sink_level.min(lu);
                continue;
            }
            if lu >= sink_level {
                continue;
            }
            for a in g.arcs(u) {
                let v = g.head[a] as usize;
                if level[v] == NONE && residual(&flow, a) > 0 {
                    level[v] = lu + 1;
                    queue.push(v as u32);
                }
            }
        }
        if sink_level == NONE {
            break;
        }
        // Blocking flow by iterative DFS with current-arc pointers.
        cur.copy_from_slice(&g.first_out[..n]);
        for &s in &sources {
            let mut u = s;
            path.clear();
            loop {
                if role[u as usize] == SINK {
                    for &a in &path {
                        flow[a as usize] += 1;
                        flow[g.twin[a as usize] as usize] -= 1;
                    }
                    total += 1;
                    path.clear();
                    u = s;
                    continue;
                }
                let end = g.first_out[u as usize + 1];
                let mut advanced = false;
                while cur[u as usize] < end {
                    let a = cur[u as usize] as usize;
                    let v = g.head[a];
                    if level[v as usize] == level[u as usize] + 1 && residual(&flow, a) > 0 {
                        path.push(a as u32);
                        u = v;
                        advanced = true;
                        break;
                    }
                    cur[u as usize] += 1;
                }
                if !advanced {
                    // Dead end: no augmenting path through `u` in this phase.
                    level[u as usize] = NONE;
                    match path.pop() {
                        None => break,
                        Some(a) => {
                            u = g.head[g.twin[a as usize] as usize];
                            cur[u as usize] += 1;
                        }
                    }
                }
            }
        }
    }

    // Residual reachability from the sources gives a minimum cut.
    let mut source_side = vec![false; n];
    queue.clear();
    for &s in &sources {
        source_side[s as usize] = true;
        queue.push(s);
    }
    let mut qi = 0;
    while qi < queue.len() {
        let u = queue[qi];
        qi += 1;
        for a in g.arcs(u) {
            let v = g.head[a] as usize;
            if !source_side[v] && residual(&flow, a) > 0 {
                source_side[v] = true;
                queue.push(v as u32);
            }
        }
    }
    debug_assert!((0..n).all(|u| !(source_side[u] && role[u] == SINK)));
    Cut {
        flow: total,
        source_side,
    }
}

/// Minimum set of nodes covering every cut edge (an edge between the source
/// side and the rest). Removing it disconnects the two sides. Computed as a
/// minimum vertex cover of the bipartite graph of cut edges (maximum
/// matching by augmenting paths, then König's construction). Returns a
/// boolean per node.
pub fn cut_cover(g: &FlowGraph, source_side: &[bool]) -> Vec<bool> {
    let n = g.node_count();
    // Bipartite graph: left = source-side endpoints, right = other endpoints.
    let mut idx = vec![NONE; n];
    let mut left: Vec<u32> = Vec::new();
    let mut right: Vec<u32> = Vec::new();
    let mut edges: Vec<(u32, u32)> = Vec::new();
    for u in 0..n as u32 {
        if !source_side[u as usize] {
            continue;
        }
        for a in g.arcs(u) {
            let v = g.head[a];
            if source_side[v as usize] {
                continue;
            }
            if idx[u as usize] == NONE {
                idx[u as usize] = left.len() as u32;
                left.push(u);
            }
            if idx[v as usize] == NONE {
                idx[v as usize] = right.len() as u32;
                right.push(v);
            }
            edges.push((idx[u as usize], idx[v as usize]));
        }
    }
    let (nl, nr) = (left.len(), right.len());
    let mut first = vec![0u32; nl + 1];
    for &(l, _) in &edges {
        first[l as usize + 1] += 1;
    }
    for i in 0..nl {
        first[i + 1] += first[i];
    }
    // Edges were pushed grouped by increasing left index already.
    let adj: Vec<u32> = edges.iter().map(|&(_, r)| r).collect();
    let mut match_l = vec![NONE; nl];
    let mut match_r = vec![NONE; nr];
    let mut seen = vec![NONE; nr]; // stamp: left root of the current search
    let mut stack: Vec<(u32, u32)> = Vec::new(); // (left node, next edge index)
    let mut chosen: Vec<u32> = Vec::new(); // right node chosen at each frame
    for root in 0..nl as u32 {
        stack.clear();
        chosen.clear();
        stack.push((root, first[root as usize]));
        while let Some(&mut (l, ref mut next)) = stack.last_mut() {
            if *next == first[l as usize + 1] {
                stack.pop();
                chosen.pop();
                continue;
            }
            let r = adj[*next as usize];
            *next += 1;
            if seen[r as usize] == root {
                continue;
            }
            seen[r as usize] = root;
            chosen.push(r);
            let m = match_r[r as usize];
            if m == NONE {
                // Augment along the stack.
                for (&(l, _), &r) in stack.iter().zip(&chosen) {
                    match_l[l as usize] = r;
                    match_r[r as usize] = l;
                }
                break;
            }
            // Frames and chosen right nodes stay aligned: the right node
            // chosen at a frame leads to the next frame.
            stack.push((m, first[m as usize]));
        }
    }
    // König: Z = vertices reachable from unmatched left vertices by
    // alternating paths. Cover = (left \ Z) ∪ (right ∩ Z).
    let mut z_l = vec![false; nl];
    let mut z_r = vec![false; nr];
    let mut queue: Vec<u32> = (0..nl as u32)
        .filter(|&l| match_l[l as usize] == NONE)
        .collect();
    for &l in &queue {
        z_l[l as usize] = true;
    }
    while let Some(l) = queue.pop() {
        for &r in &adj[first[l as usize] as usize..first[l as usize + 1] as usize] {
            if !z_r[r as usize] {
                z_r[r as usize] = true;
                let m = match_r[r as usize];
                if m != NONE && !z_l[m as usize] {
                    z_l[m as usize] = true;
                    queue.push(m);
                }
            }
        }
    }
    let mut cover = vec![false; n];
    for l in 0..nl {
        if !z_l[l] {
            cover[left[l] as usize] = true;
        }
    }
    for r in 0..nr {
        if z_r[r] {
            cover[right[r] as usize] = true;
        }
    }
    cover
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sym(n: usize, edges: &[(u32, u32)]) -> FlowGraph {
        let mut lists = vec![Vec::new(); n];
        for &(u, v) in edges {
            lists[u as usize].push(v);
            lists[v as usize].push(u);
        }
        let mut g = FlowGraph {
            first_out: vec![0],
            ..Default::default()
        };
        for l in &mut lists {
            l.sort();
            l.dedup();
            g.head.extend_from_slice(l);
            g.first_out.push(g.head.len() as u32);
        }
        g.compute_twins();
        g
    }

    #[test]
    fn two_triangles_joined_by_a_bridge() {
        // 0-1-2 triangle, 3-4-5 triangle, bridge 2-3.
        let g = sym(6, &[(0, 1), (1, 2), (0, 2), (2, 3), (3, 4), (4, 5), (3, 5)]);
        let role = [SOURCE, FREE, FREE, FREE, FREE, SINK];
        let cut = min_cut(&g, &role);
        assert_eq!(cut.flow, 1);
        let cover = cut_cover(&g, &cut.source_side);
        assert_eq!(cover.iter().filter(|&&c| c).count(), 1);
        assert!(cover[2] || cover[3]);
    }

    #[test]
    fn grid_cut_and_cover() {
        // 4x4 grid, sources = left column, sinks = right column: flow 4.
        let w = 4u32;
        let mut e = Vec::new();
        for y in 0..w {
            for x in 0..w {
                let i = y * w + x;
                if x + 1 < w {
                    e.push((i, i + 1));
                }
                if y + 1 < w {
                    e.push((i, i + w));
                }
            }
        }
        let g = sym(16, &e);
        let role: Vec<u8> = (0..16)
            .map(|i| {
                if i % 4 == 0 {
                    SOURCE
                } else if i % 4 == 3 {
                    SINK
                } else {
                    FREE
                }
            })
            .collect();
        let cut = min_cut(&g, &role);
        assert_eq!(cut.flow, 4);
        let cover = cut_cover(&g, &cut.source_side);
        assert_eq!(cover.iter().filter(|&&c| c).count(), 4);
    }

    #[test]
    fn star_cut_covered_by_centre() {
        // Centre 0 on the source side with leaves 1..=5 each linked to sink 6:
        // cut edges may all touch the centre; the cover is never larger
        // than the number of cut edges and separates the sides.
        let mut e: Vec<(u32, u32)> = (1..=5).map(|i| (0, i)).collect();
        e.extend((1..=5).map(|i| (i, 6)));
        let g = sym(7, &e);
        let mut role = vec![FREE; 7];
        role[0] = SOURCE;
        role[6] = SINK;
        let cut = min_cut(&g, &role);
        assert_eq!(cut.flow, 5);
        let cover = cut_cover(&g, &cut.source_side);
        assert!(cover.iter().filter(|&&c| c).count() <= 5);
        for u in 0..7u32 {
            for a in g.arcs(u) {
                let v = g.head[a] as usize;
                if cut.source_side[u as usize] != cut.source_side[v] {
                    assert!(cover[u as usize] || cover[v]);
                }
            }
        }
    }
}
