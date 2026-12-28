//! Topologies of profile groups (PLAN.md M8): the CCH of the subgraph made
//! of the arcs open to some profile of a group, with its ranks given only to
//! the vertices of those arcs, and vertex and arc ids kept those of the
//! whole graph ([`cch::topology`]); with turn restrictions, those of the graph
//! where vertices have copies ([`crate::turns`]).

use crate::partition::GroupPartition;
use crate::reuse::{Limits, Stats, reuse, separator_sizes};
use crate::turns::{Restriction, Turned};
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
    build_group_with(g, names, cfg, None, fresh).map(|(cch, times, ())| (cch, times))
}

/// Turn restrictions, for the arcs `2 e + r` of `arc_edge`.
#[derive(Clone, Copy)]
pub struct Turns<'t> {
    /// See [`cch::pack::Pack::arc_edge`].
    pub arc_edge: &'t [u32],
    /// The restrictions, for the only profile of the group.
    pub restrictions: &'t [Restriction],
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
    let nodes = Some((nodes.to_vec(), previous.cloned()));
    let b = build_group_restricted(g, names, cfg, nodes, None, |p, s| (p, s))?;
    let (partition, reused) = b.partition.expect("nodes given");
    Ok((b.cch, b.times, partition, reused))
}

/// What [`build_group_restricted`] makes.
pub struct Built<T = ()> {
    /// The topology: of the graph with copies if there are some.
    pub cch: Cch<'static>,
    /// How long it took.
    pub times: BuildTimes,
    /// What `on_partition` made of the partition, given the nodes.
    pub partition: Option<T>,
    /// The copies of vertices, given restrictions.
    pub turned: Option<Turned>,
}

/// Builds the topology of a group that obeys turn restrictions (of its only
/// profile). `nodes`: the ids of the vertices, to make a partition,
/// and the previous one (see [`build_group_reusing`]). Both are freed, and the
/// partition given to `on_partition` with what was reused, before the
/// contraction begins. The partition has no copies: it does not depend on the
/// restrictions.
///
/// The vertices are ordered without the restrictions, then the copies of each
/// take its place, just before it: so they only change the topology near them,
/// and the ancestors of a vertex and of its copies are the same.
pub fn build_group_restricted<T>(
    g: &Graph,
    names: &[&str],
    cfg: &OrderConfig,
    nodes: Option<(Vec<u64>, Option<GroupPartition>)>,
    turns: Option<Turns>,
    on_partition: impl FnOnce(GroupPartition, Option<Stats>) -> T,
) -> Result<Built<T>, String> {
    // Compute the compact `Turned` spec upfront (validating restrictions fast),
    // but build the expanded `Copies::graph` lazily AFTER ordering + trim so
    // ordering and `Copies` never overlap in RAM.
    let turned = match turns {
        None => None,
        Some(t) => {
            let &[profile] = names else {
                return Err("turn restrictions for a group of several profiles".into());
            };
            let w = g.attr(profile);
            let w = w.ok_or_else(|| format!("no edge attribute {profile}"))?;
            let limit = crate::turns::EVASION_LIMIT;
            let threads = crate::resolve_threads(cfg.threads);
            let of = crate::turns::copies(g, t.arc_edge, w, t.restrictions, limit, threads)?;
            crate::memtrace("copies");
            Some((of, t.arc_edge, w))
        }
    };
    let lazy_net = turned.as_ref().map(|(of, arc_edge, w)| (of, *arc_edge, *w));
    let Some((nodes, previous)) = nodes else {
        let fresh = |sym: &SymGraph, lon: &[i32], lat: &[i32], _: Option<&[u32]>| {
            Ok((nested_dissection(sym, lon, lat, cfg), ()))
        };
        let (cch, times, ()) = build_group_with(g, names, cfg, lazy_net, fresh)?;
        return Ok(Built {
            cch,
            times,
            partition: None,
            turned: turned.map(|t| t.0),
        });
    };
    let order = |sym: &SymGraph, lon: &[i32], lat: &[i32], vertex: Option<&[u32]>| {
        let ids: Vec<u64> = match vertex {
            None => nodes,
            Some(v) => {
                let ids = v.iter().map(|&u| nodes[u as usize]).collect();
                drop(nodes);
                ids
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
        Ok((nd, on_partition(partition, stats)))
    };
    let (cch, times, partition) = build_group_with(g, names, cfg, lazy_net, order)?;
    Ok(Built {
        cch,
        times,
        partition: Some(partition),
        turned: turned.map(|t| t.0),
    })
}

/// The order of a graph where the copies of a vertex come just before it, from
/// that of the graph without them. `vertex`: the ids of the vertices of the
/// order; `copies`: the vertex of each copy, the first being number `n`;
/// `local`: from a vertex or copy to its number in the result.
fn with_copies(
    nd: NestedDissection,
    vertex: Option<&[u32]>,
    copies: &[u32],
    n: usize,
    local: &[u32],
) -> NestedDissection {
    let mut has_copy = vec![0u64; n.div_ceil(64)];
    let mut by_vertex: Vec<(u32, u32)> = copies
        .iter()
        .zip(n as u32..)
        .map(|(&v, x)| {
            has_copy[(v as usize) >> 6] |= 1u64 << (v & 63);
            (v, x)
        })
        .collect();
    by_vertex.sort_unstable();
    let mut order = Vec::with_capacity(nd.order.len() + copies.len());
    // Rank of a vertex → that of its first copy.
    let mut start = Vec::with_capacity(nd.order.len() + 1);
    for &u in &nd.order {
        start.push(order.len() as u32);
        let v = vertex.map_or(u, |vertex| vertex[u as usize]);
        if (has_copy[(v as usize) >> 6] >> (v & 63)) & 1 != 0 {
            let first = by_vertex.partition_point(|x| x.0 < v);
            let copies = by_vertex[first..].iter().take_while(|x| x.0 == v);
            order.extend(copies.map(|x| local[x.1 as usize]));
        }
        order.push(local[v as usize]);
    }
    start.push(order.len() as u32);
    let move_ = |ranks: &[u32]| {
        ranks
            .iter()
            .map(|&r| start[r as usize])
            .collect::<Vec<u32>>()
    };
    let tree = cch::SeparatorTree {
        begin: Cow::Owned(move_(&nd.tree.begin)),
        own_begin: Cow::Owned(move_(&nd.tree.own_begin)),
        end: Cow::Owned(move_(&nd.tree.end)),
        parent: nd.tree.parent,
    };
    NestedDissection { order, tree }
}

/// Builds a topology with the order `order` gives for its undirected graph,
/// the coordinates and the ids (`None`: all) of its vertices; that of `turned`,
/// the group's `Turned` spec, if given.
fn build_group_with<T>(
    g: &Graph,
    names: &[&str],
    cfg: &OrderConfig,
    turned: Option<(&crate::turns::Turned, &[u32], &[u32])>,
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
    // Only collapse `keep` to `None` when `turned.is_none()` (or there are no
    // isolated vertices): `SymGraph::of_arcs(net, |_| true)` omits degree-0
    // vertices whereas `SymGraph::from_graph(g)` keeps them.
    if turned.is_none() && keep.as_ref().is_some_and(|k| k.iter().all(|&k| k)) {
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
    let contract = crate::contract::contract_owned_with_threads;
    let cch = match turned {
        None => {
            let (order, tree) = (nd.order, nd.tree);
            let vertex = vertex.as_deref();
            contract(g, keep.as_deref(), vertex, sym, order, tree, cfg.threads)
        }
        Some((of, arc_edge, w)) => {
            drop((sym, keep));
            let net = of.graph(g, arc_edge, w).map_err(|e| e.to_string())?.graph;
            let copies = &*of.copy_of;
            let (sym, used) = SymGraph::of_arcs(&net, |_| true);
            if used.len() != nd.order.len() + copies.len() {
                return Err("a vertex without a road left".into());
            }
            let mut local = vec![INVALID; net.node_count()];
            for (i, &v) in used.iter().enumerate() {
                local[v as usize] = i as u32;
            }
            let nd = with_copies(nd, vertex.as_deref(), copies, g.node_count(), &local);
            drop((local, vertex));
            contract(&net, None, Some(&used), sym, nd.order, nd.tree, cfg.threads)
        }
    };
    crate::memtrace("contract");
    let times = BuildTimes {
        symmetrize: t1 - t0,
        order: t2 - t1,
        contract: t2.elapsed(),
    };
    Ok((cch, times, rest))
}
