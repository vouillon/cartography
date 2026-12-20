//! Contraction: chordal completion of the undirected graph along an order.
//!
//! Eliminating node `x` makes its upward neighbourhood `N⁺(x)` a clique.
//! Instead of inserting that clique, it is enough to merge `N⁺(x) \ {p}`
//! into `N⁺(p)` where `p = min N⁺(x)` is `x`'s elimination-tree parent: the
//! rest of the clique appears when `p` and its ancestors are eliminated in
//! turn. So, in increasing rank order,
//!
//! ```text
//! N⁺(x) = original upward neighbours of x  ∪  ⋃ over children c of x of N⁺(c) \ {x}
//! ```
//!
//! and each finished list is appended to the flat upward CSR. Each arc is
//! read once more when its tail's parent is processed, so the cost is
//! O(arcs · log(degree)) for sorting, with a per-node stamp array for
//! deduplication and no per-node allocation.

use crate::order::NestedDissection;
use crate::undirected::SymGraph;
use cch::topology::{DIR_DOWN, DIR_NONE, DIR_UP};
use cch::{Cch, Graph, INVALID, SeparatorTree};
use std::borrow::Cow;

/// Builds the CCH topology of `graph` for the order and tree in `nd`.
/// `sym` must be `SymGraph::from_graph(graph)`.
pub fn contract(graph: &Graph, sym: &SymGraph, nd: &NestedDissection) -> Cch<'static> {
    contract_with_order(graph, sym, &nd.order, nd.tree.clone())
}

/// Same as [`contract`] with an explicit order (rank → node) and tree.
pub fn contract_with_order(
    graph: &Graph,
    sym: &SymGraph,
    order: &[u32],
    tree: SeparatorTree<'static>,
) -> Cch<'static> {
    contract_owned(graph, None, None, sym.clone(), order.to_vec(), tree)
}

/// Low-memory contraction: consumes `sym` and `order`, drops `sym` and
/// elimination scratch before allocating the downward index and edge map, and
/// maps `graph`'s edges directly into the global id space when `keep` / `vertex`
/// describe a profile-group subgraph (zero intermediate `Graph` or `expand`
/// copies).
pub fn contract_owned(
    graph: &Graph,
    keep: Option<&[bool]>,
    vertex: Option<&[u32]>,
    sym: SymGraph,
    mut order: Vec<u32>,
    tree: SeparatorTree<'static>,
) -> Cch<'static> {
    let gn = graph.node_count();
    let n = order.len();
    assert_eq!(sym.node_count(), n);
    if let Some(v) = vertex {
        assert_eq!(v.len(), n);
    } else {
        assert_eq!(gn, n);
    }
    let mut local_rank = vec![INVALID; n];
    for (x, &u) in order.iter().enumerate() {
        assert!(local_rank[u as usize] == INVALID, "order is not a permutation");
        local_rank[u as usize] = x as u32;
    }

    // Chordal completion.
    let mut up_first_out = Vec::with_capacity(n + 1);
    up_first_out.push(0u32);
    let mut up_head: Vec<u32> = Vec::with_capacity(sym.adj.len());
    let mut parent = vec![INVALID; n];
    let mut first_child = vec![INVALID; n];
    let mut next_sibling = vec![INVALID; n];
    let mut stamp = vec![INVALID; n];
    let mut buf: Vec<u32> = Vec::new();
    for x in 0..n as u32 {
        buf.clear();
        for &v in sym.neighbors(order[x as usize]) {
            let y = local_rank[v as usize];
            if y > x && stamp[y as usize] != x {
                stamp[y as usize] = x;
                buf.push(y);
            }
        }
        let mut c = first_child[x as usize];
        while c != INVALID {
            let (b, e) = (
                up_first_out[c as usize] as usize,
                up_first_out[c as usize + 1] as usize,
            );
            for y in up_head[b..e].iter().copied() {
                if y != x && stamp[y as usize] != x {
                    stamp[y as usize] = x;
                    buf.push(y);
                }
            }
            c = next_sibling[c as usize];
        }
        buf.sort_unstable();
        up_head.extend_from_slice(&buf);
        assert!(
            up_head.len() < INVALID as usize,
            "too many arcs for u32 ids"
        );
        up_first_out.push(up_head.len() as u32);
        if let Some(&p) = buf.first() {
            parent[x as usize] = p;
            next_sibling[x as usize] = first_child[p as usize];
            first_child[p as usize] = x;
        }
    }
    // Release symmetric graph and elimination scratch before allocating the
    // downward transpose and original-edge map (cuts Planet peak RAM ~50%).
    drop(sym);
    drop(first_child);
    drop(next_sibling);
    drop(stamp);
    drop(buf);
    up_head.shrink_to_fit();
    let rank = match vertex {
        None => local_rank,
        Some(vmap) => {
            drop(local_rank);
            for u in &mut order {
                *u = vmap[*u as usize];
            }
            let mut global_rank = vec![INVALID; gn];
            for (x, &u) in order.iter().enumerate() {
                global_rank[u as usize] = x as u32;
            }
            global_rank
        }
    };
    crate::trim();
    let a = up_head.len();

    // Downward index (transpose), tails ascending per head.
    let mut down_first_out = vec![0u32; n + 1];
    for &y in &up_head {
        down_first_out[y as usize + 1] += 1;
    }
    for i in 0..n {
        down_first_out[i + 1] += down_first_out[i];
    }
    let mut next: Vec<u32> = down_first_out[..n].to_vec();
    let mut down_tail = vec![0u32; a];
    let mut down_arc = vec![0u32; a];
    for z in 0..n {
        let arcs = up_first_out[z] as usize..up_first_out[z + 1] as usize;
        for (arc, &y) in arcs.clone().zip(&up_head[arcs]) {
            let y = y as usize;
            let k = next[y] as usize;
            next[y] += 1;
            down_tail[k] = z as u32;
            down_arc[k] = arc as u32;
        }
    }
    drop(next);

    // Original edge → arc and direction.
    let m = graph.edge_count();
    let mut edge_arc = vec![INVALID; m];
    let mut edge_dir = vec![DIR_NONE; m];
    for u in 0..gn as u32 {
        let ru = rank[u as usize];
        if ru == INVALID {
            continue;
        }
        for e in graph.out_edges(u) {
            if let Some(k) = keep
                && !k[e]
            {
                continue;
            }
            let rv = rank[graph.head[e] as usize];
            if ru == rv {
                continue;
            }
            let (lo, hi) = (ru.min(rv), ru.max(rv));
            let r = up_first_out[lo as usize] as usize..up_first_out[lo as usize + 1] as usize;
            let i = up_head[r.clone()]
                .binary_search(&hi)
                .expect("original edge missing from the chordal graph");
            edge_arc[e] = (r.start + i) as u32;
            edge_dir[e] = if ru < rv { DIR_UP } else { DIR_DOWN };
        }
    }

    let cch = Cch {
        order: Cow::Owned(order),
        rank: Cow::Owned(rank),
        up_first_out: Cow::Owned(up_first_out),
        up_head: Cow::Owned(up_head),
        parent: Cow::Owned(parent),
        down_first_out: Cow::Owned(down_first_out),
        down_tail: Cow::Owned(down_tail),
        down_arc: Cow::Owned(down_arc),
        edge_arc: Cow::Owned(edge_arc),
        edge_dir: Cow::Owned(edge_dir),
        tree,
    };
    debug_assert_eq!(cch.validate(), Ok(()));
    cch
}
