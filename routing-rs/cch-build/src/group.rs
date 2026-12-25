//! Topologies of profile groups (PLAN.md M8): the CCH of the subgraph made
//! of the arcs open to some profile of a group, with its ranks given only to
//! the vertices of those arcs, and vertex and arc ids kept those of the
//! whole graph ([`cch::topology`]).

use crate::partition::GroupPartition;
use crate::reuse::{Limits, Stats, reuse, separator_sizes};
use crate::{BuildTimes, NestedDissection, OrderConfig, SymGraph, nested_dissection};
use cch::topology::DIR_NONE;
use cch::{Cch, Graph, INF, INVALID};
use std::borrow::Cow;
use std::time::Instant;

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
    let fresh = |sym: &SymGraph, lon: &[i32], lat: &[i32], _: Option<&[u32]>| {
        Ok((nested_dissection(sym, lon, lat, cfg), ()))
    };
    build_group_with(g, names, cfg, fresh).map(|(cch, times, ())| (cch, times))
}

/// [`build_group`] and the partition it leaves for the next build: `nodes`
/// is the OSM node id of each vertex of `g`, `previous` the partition of the
/// group in the previous build, if it can be used ([`crate::reuse`]). With
/// it, also says what was reused.
pub fn build_group_reusing(
    g: &Graph,
    names: &[&str],
    cfg: &OrderConfig,
    nodes: &[u64],
    previous: Option<&GroupPartition>,
) -> Result<(Cch<'static>, BuildTimes, GroupPartition, Option<Stats>), String> {
    let order = |sym: &SymGraph, lon: &[i32], lat: &[i32], vertex: Option<&[u32]>| {
        let ids: std::borrow::Cow<'_, [u64]> = match vertex {
            None => std::borrow::Cow::Borrowed(nodes),
            Some(v) => std::borrow::Cow::Owned(v.iter().map(|&u| nodes[u as usize]).collect()),
        };
        let (nd, base, cells, cut_options, stats) = match previous {
            Some(prev) => {
                let r = reuse(sym, &ids, lon, lat, prev, cfg, &Limits::default())?;
                let cut = prev.cut_options.clone();
                (r.nd, r.base, r.cells, cut, Some(r.stats))
            }
            None => {
                let nd = nested_dissection(sym, lon, lat, cfg);
                let base = separator_sizes(sym, &nd);
                (nd, base, Vec::new(), String::new(), None)
            }
        };
        let partition = GroupPartition {
            profiles: names.join(","),
            order_options: cfg.key(),
            nodes: nd.order.iter().map(|&u| ids[u as usize]).collect(),
            tree: nd.tree.clone(),
            base,
            cut_options,
            cells,
        };
        Ok((nd, (partition, stats)))
    };
    build_group_with(g, names, cfg, order).map(|(cch, times, (p, s))| (cch, times, p, s))
}

/// Like [`build_group_reusing`], taking ownership of `nodes` and `previous`
/// and delivering the resulting partition to `on_partition` before
/// contraction begins so all partition memory is freed ahead of contraction.
pub fn build_group_reusing_with<T>(
    g: &Graph,
    names: &[&str],
    cfg: &OrderConfig,
    nodes: Vec<u64>,
    previous: Option<GroupPartition>,
    on_partition: impl FnOnce(GroupPartition, Option<Stats>) -> T,
) -> Result<(Cch<'static>, BuildTimes, T), String> {
    let order = |sym: &SymGraph, lon: &[i32], lat: &[i32], vertex: Option<&[u32]>| {
        let ids: Vec<u64> = match vertex {
            None => nodes,
            Some(v) => {
                let filtered: Vec<u64> = v.iter().map(|&u| nodes[u as usize]).collect();
                drop(nodes);
                filtered
            }
        };
        let (nd, base, cells, cut_options, stats) = match previous {
            Some(mut prev) => {
                let r = reuse(sym, &ids, lon, lat, &prev, cfg, &Limits::default())?;
                let cut = std::mem::take(&mut prev.cut_options);
                drop(prev);
                (r.nd, r.base, r.cells, cut, Some(r.stats))
            }
            None => {
                let nd = nested_dissection(sym, lon, lat, cfg);
                let base = separator_sizes(sym, &nd);
                (nd, base, Vec::new(), String::new(), None)
            }
        };
        let partition = GroupPartition {
            profiles: names.join(","),
            order_options: cfg.key(),
            nodes: nd.order.iter().map(|&u| ids[u as usize]).collect(),
            tree: nd.tree.clone(),
            base,
            cut_options,
            cells,
        };
        drop(ids);
        let ret = on_partition(partition, stats);
        Ok((nd, ret))
    };
    build_group_with(g, names, cfg, order)
}

/// Builds a topology with the order `order` gives for its undirected graph,
/// the coordinates and the ids (`None`: all) of its vertices.
fn build_group_with<T>(
    g: &Graph,
    names: &[&str],
    cfg: &OrderConfig,
    order: impl FnOnce(
        &SymGraph,
        &[i32],
        &[i32],
        Option<&[u32]>,
    ) -> Result<(NestedDissection, T), String>,
) -> Result<(Cch<'static>, BuildTimes, T), String> {
    let mut keep = if names.is_empty() {
        None
    } else {
        Some(open_arcs(g, names)?)
    };
    if keep.as_ref().is_some_and(|k| k.iter().all(|&k| k)) {
        keep = None;
    }
    let t0 = Instant::now();
    let (sym, vertex, lon, lat) = match &keep {
        None => (SymGraph::from_graph(g), None, Vec::new(), Vec::new()),
        Some(keep) => {
            let (sym, vertex, lon, lat) = SymGraph::from_graph_filtered(g, keep);
            (sym, Some(vertex), lon, lat)
        }
    };
    crate::memtrace("sym");
    let t1 = Instant::now();
    let (nd, rest) = match &vertex {
        None => order(&sym, &g.lon, &g.lat, None)?,
        Some(v) => order(&sym, &lon, &lat, Some(v))?,
    };
    drop((lon, lat));
    crate::memtrace("order");
    // The ordering's temporary parts and cutters are freed by now, in pieces
    // scattered over the heap: give the pages back before the contraction
    // allocates its own arrays.
    crate::trim();
    crate::memtrace("order trimmed");
    let t2 = Instant::now();
    let cch = crate::contract::contract_owned_with_threads(
        g,
        keep.as_deref(),
        vertex.as_deref(),
        sym,
        nd.order,
        nd.tree,
        cfg.threads,
    );
    crate::memtrace("contract");
    let times = BuildTimes {
        symmetrize: t1 - t0,
        order: t2 - t1,
        contract: t2.elapsed(),
    };
    Ok((cch, times, rest))
}
