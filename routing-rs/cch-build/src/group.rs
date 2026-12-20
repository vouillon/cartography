//! Topologies of profile groups (PLAN.md M8): the CCH of the subgraph made
//! of the arcs open to some profile of a group, with its ranks given only to
//! the vertices of those arcs, and vertex and arc ids kept those of the
//! whole graph ([`cch::topology`]).

use crate::{BuildTimes, OrderConfig, build};
use cch::topology::DIR_NONE;
use cch::{Cch, Graph, INF, INVALID};
use std::borrow::Cow;

/// Arcs open to some of the named attributes (weight not [`INF`]).
pub fn open_arcs(g: &Graph, names: &[&str]) -> Result<Vec<bool>, String> {
    let mut keep = vec![false; g.edge_count()];
    for name in names {
        let w = g
            .attr(name)
            .ok_or_else(|| format!("no edge attribute {name}"))?;
        for (k, &x) in keep.iter_mut().zip(w.iter()) {
            *k |= x != INF;
        }
    }
    Ok(keep)
}

/// The subgraph of the arcs `keep`, on the vertices of those arcs: the
/// graph (vertex and arc ids renumbered in increasing order of the whole
/// graph's, every attribute kept), and for each of its vertices and arcs
/// the id in the whole graph.
pub fn subgraph(g: &Graph, keep: &[bool]) -> (Graph<'static>, Vec<u32>, Vec<u32>) {
    let (mut sub, vertex, arc) = subgraph_topology(g, keep);
    for (name, a) in &g.attrs {
        sub.set_attr(name, arc.iter().map(|&x| a[x as usize]).collect())
            .expect("attribute");
    }
    (sub, vertex, arc)
}

/// [`subgraph`] without the attributes: all a topology needs (at the scale
/// of a country the attributes are as large as the rest of the subgraph).
pub fn subgraph_topology(g: &Graph, keep: &[bool]) -> (Graph<'static>, Vec<u32>, Vec<u32>) {
    let n = g.node_count();
    let tails = g.tails();
    let mut used = vec![false; n];
    for (a, _) in keep.iter().enumerate().filter(|(_, k)| **k) {
        used[tails[a] as usize] = true;
        used[g.head[a] as usize] = true;
    }
    let vertex: Vec<u32> = (0..n as u32).filter(|&u| used[u as usize]).collect();
    let mut local = vec![INVALID; n];
    for (i, &u) in vertex.iter().enumerate() {
        local[u as usize] = i as u32;
    }
    let arc: Vec<u32> = (0..g.edge_count() as u32)
        .filter(|&a| keep[a as usize])
        .collect();
    // Arcs are grouped by tail in increasing order in the whole graph, and
    // local vertex ids increase with global ones: the stable sort of
    // `from_edges` keeps the arcs in this order (local arc i = arc[i]).
    let edges: Vec<(u32, u32)> = arc
        .iter()
        .map(|&a| {
            (
                local[tails[a as usize] as usize],
                local[g.head[a as usize] as usize],
            )
        })
        .collect();
    let lon = vertex.iter().map(|&u| g.lon[u as usize]).collect();
    let lat = vertex.iter().map(|&u| g.lat[u as usize]).collect();
    drop((tails, used, local));
    let (sub, ids) = Graph::from_edges(vertex.len(), &edges, lon, lat).expect("subgraph");
    debug_assert!(ids.iter().enumerate().all(|(i, &id)| id as usize == i));
    (sub, vertex, arc)
}

/// A topology of the subgraph (`vertex`, `arc`: its ids in the whole graph)
/// expressed in the whole graph's ids: `n` vertices, `m` arcs. Consumes the
/// subgraph's topology, whose arrays are moved, not copied.
pub fn expand(sub: Cch<'static>, vertex: &[u32], arc: &[u32], n: usize, m: usize) -> Cch<'static> {
    let order: Vec<u32> = sub.order.iter().map(|&u| vertex[u as usize]).collect();
    let mut rank = vec![INVALID; n];
    for (x, &u) in order.iter().enumerate() {
        rank[u as usize] = x as u32;
    }
    let mut edge_arc = vec![INVALID; m];
    let mut edge_dir = vec![DIR_NONE; m];
    for (i, &a) in arc.iter().enumerate() {
        edge_arc[a as usize] = sub.edge_arc[i];
        edge_dir[a as usize] = sub.edge_dir[i];
    }
    let cch = Cch {
        order: Cow::Owned(order),
        rank: Cow::Owned(rank),
        up_first_out: sub.up_first_out,
        up_head: sub.up_head,
        parent: sub.parent,
        down_first_out: sub.down_first_out,
        down_tail: sub.down_tail,
        down_arc: sub.down_arc,
        edge_arc: Cow::Owned(edge_arc),
        edge_dir: Cow::Owned(edge_dir),
        tree: sub.tree,
    };
    debug_assert_eq!(cch.validate(), Ok(()));
    cch
}

/// Builds the topology of the arcs open to some profile of `names` (all
/// arcs when `names` is empty), in the whole graph's ids.
pub fn build_group(
    g: &Graph,
    names: &[&str],
    cfg: &OrderConfig,
) -> Result<(Cch<'static>, BuildTimes), String> {
    if names.is_empty() {
        return Ok(build(g, cfg));
    }
    let keep = open_arcs(g, names)?;
    if keep.iter().all(|&k| k) {
        drop(keep);
        return Ok(build(g, cfg));
    }
    let t0 = std::time::Instant::now();
    let (sym, vertex, lon, lat) = crate::SymGraph::from_graph_filtered(g, &keep);
    crate::memtrace("sym");
    let t1 = std::time::Instant::now();
    let nd = crate::nested_dissection(&sym, &lon, &lat, cfg);
    drop(lon);
    drop(lat);
    crate::memtrace("order");
    crate::trim();
    crate::memtrace("order trimmed");
    let t2 = std::time::Instant::now();
    let cch = crate::contract::contract_owned_with_threads(
        g,
        Some(&keep),
        Some(&vertex),
        sym,
        nd.order,
        nd.tree,
        cfg.threads,
    );
    crate::memtrace("contract");
    let t3 = std::time::Instant::now();
    Ok((
        cch,
        BuildTimes {
            symmetrize: t1 - t0,
            order: t2 - t1,
            contract: t3 - t2,
        },
    ))
}
