//! The routing pack: everything the client routes with, in one file.
//!
//! Written by `osmq routing-pack` (OCaml, `osm/render/format/route_pack.mli`
//! documents the format) or by [`Parts::to_bytes`] (tests). A [`crate::flat`]
//! container with magic `OSMROUTE`, version 3 (the routing pack format 3,
//! PLAN.md M8: one topology per profile group):
//!
//! | name          | type | count       | content                                   |
//! | :------------ | :--- | :---------- | :---------------------------------------- |
//! | `frame`       | f64  | 8           | origin x, y, extent, units per metre, 0: the map pack's frame |
//! | `profiles`    | u8   | bytes       | profile names, each followed by `\n`      |
//! | `graph`       | u8   | bytes       | an `OSMGRAPH` file ([`crate::graph`]) with `edge:length_dm` and `edge:<profile>` |
//! | `groups`      | u32  | metrics     | the group of each metric (profiles, then the length metric): groups are `0..G`, each with a profile |
//! | `cch:<g>`     | u8   | bytes       | for each group `g`, an `OSMCCH` file ([`crate::topology`]): the topology of the arcs open to some profile of the group, on their vertices, in the graph's ids |
//! | `arc_edge`    | u32  | m           | `2 e + r`: edge of each arc, `r = 1` when the arc runs against the shape |
//! | `shape_first` | u32  | E + 1       | offsets of each edge's points in `shape_xy` |
//! | `shape_xy`    | f32  | 2 P         | edge shapes, frame coordinates (Mercator metres from the origin) |
//! | `snap_seg`    | u32  | S           | snappable segments (index of their first point), in Hilbert order |
//!
//! Metric `k` routes on the topology of its group. The length metric is the
//! arcs' length on the arcs of its group (open to some profile of the
//! group); the profiles' arcs are their open arcs, all in their group.
//! Vertex, arc and edge ids are those of the graph for every group, so
//! snapping, the edge ids it reports and the shapes are shared.
//!
//! Loading ([`Pack::from_bytes`]) checks everything the runtime later
//! indexes with, so that no query can index out of bounds: the nested files
//! are validated by their own readers, each topology against its group's
//! arcs, the arc → edge map, the shape offsets and the segments here.

use crate::flat::{Container, Writer};
use crate::graph::Graph;
use crate::topology::Cch;
use crate::{Error, INF, INVALID};
use alloc::borrow::Cow;
use alloc::vec;
use alloc::vec::Vec;

/// File magic.
pub const MAGIC: &[u8; 8] = b"OSMROUTE";
/// File format version.
pub const VERSION: u32 = 3;
/// Name of the length attribute of the graph (decimetres).
pub const LENGTH: &str = "length_dm";
/// At most this many profiles (metric masks are `u32` bit sets, one bit is
/// the length metric).
pub const MAX_PROFILES: usize = 31;

/// A loaded routing pack, borrowing from the file bytes where alignment
/// allows (always, for a buffer aligned on 8 bytes).
#[derive(Debug)]
pub struct Pack<'a> {
    /// The `frame` section.
    pub frame: Cow<'a, [f64]>,
    /// Profile names.
    pub profiles: Vec<&'a str>,
    /// The road graph (arcs).
    pub graph: Graph<'a>,
    /// Group of each metric.
    pub metric_group: Vec<usize>,
    /// The CCH topology of each group.
    pub cchs: Vec<Cch<'a>>,
    /// The length metric's weights: the arcs' length on the arcs of its
    /// group, [`INF`] elsewhere. Derived.
    pub length_weights: Vec<u32>,
    /// Arc → `2 e + r`.
    pub arc_edge: Cow<'a, [u32]>,
    /// Edge → first point; length E + 1.
    pub shape_first: Cow<'a, [u32]>,
    /// Points, `x, y` interleaved.
    pub shape_xy: Cow<'a, [f32]>,
    /// Snappable segments, by first point.
    pub snap_seg: Cow<'a, [u32]>,
    /// For metric `k` (profiles, then the length metric), the index of its
    /// weights in `graph.attrs`.
    pub metric_attr: Vec<usize>,
    /// Per edge: the arc along its shape and the arc against it
    /// ([`INVALID`] when absent). Derived.
    pub edge_arcs: Vec<[u32; 2]>,
    /// Per edge: source and target vertex (first and last shape point).
    /// Derived from its arcs.
    pub edge_ends: Vec<[u32; 2]>,
    /// Per edge: length in decimetres (the `length_dm` of its arcs).
    pub edge_length: Vec<u32>,
    /// Per edge: bit `k` set when metric `k` may snap to it: the edge has an
    /// open arc for `k`, and both its ends are in the largest strongly
    /// connected component of the arcs open for `k`. So any two positions
    /// snapped for `k` are joined by a route (no snapping to a fragment cut
    /// by the extract's boundary, or to a road closed off by barriers).
    pub edge_mask: Vec<u32>,
    /// Per snappable segment (in `snap_seg` order): its edge.
    pub seg_edge: Vec<u32>,
}

impl<'a> Pack<'a> {
    /// Number of edges.
    pub fn edge_count(&self) -> usize {
        self.shape_first.len() - 1
    }

    /// Number of metrics: the profiles, then the length metric.
    pub fn metric_count(&self) -> usize {
        self.profiles.len() + 1
    }

    /// Weights of metric `k` (one per arc).
    pub fn weights(&self, k: usize) -> &[u32] {
        if k == self.profiles.len() {
            &self.length_weights
        } else {
            &self.graph.attrs[self.metric_attr[k]].1
        }
    }

    /// The topology metric `k` routes on.
    pub fn cch(&self, k: usize) -> &Cch<'a> {
        &self.cchs[self.metric_group[k]]
    }

    /// Number of groups.
    pub fn group_count(&self) -> usize {
        self.cchs.len()
    }

    /// The metrics of group `g`, in order.
    pub fn group_metrics(&self, g: usize) -> impl Iterator<Item = usize> + '_ {
        (0..self.metric_count()).filter(move |&k| self.metric_group[k] == g)
    }

    /// Point `i` of `shape_xy`, in `f64`.
    #[inline]
    pub fn point(&self, i: u32) -> (f64, f64) {
        let i = i as usize;
        (self.shape_xy[2 * i] as f64, self.shape_xy[2 * i + 1] as f64)
    }

    /// Point range of edge `e`.
    #[inline]
    pub fn points(&self, e: u32) -> core::ops::Range<u32> {
        self.shape_first[e as usize]..self.shape_first[e as usize + 1]
    }

    /// Whether every array of the file is used in place (borrowed from the
    /// bytes, not copied): true for a buffer aligned on 8 bytes on a
    /// little-endian target.
    pub fn zero_copy(&self) -> bool {
        #[allow(clippy::ptr_arg)] // the point is which variant the Cow is
        fn b<T: Clone>(c: &Cow<'_, [T]>) -> bool {
            matches!(c, Cow::Borrowed(_))
        }
        let g = &self.graph;
        let topo = |c: &Cch| {
            let t = &c.tree;
            [
                &c.order,
                &c.rank,
                &c.up_first_out,
                &c.up_head,
                &c.parent,
                &c.down_first_out,
                &c.down_tail,
                &c.down_arc,
                &c.edge_arc,
            ]
            .iter()
            .all(|a| b(a))
                && b(&c.edge_dir)
                && [&t.parent, &t.begin, &t.own_begin, &t.end]
                    .iter()
                    .all(|a| b(a))
        };
        self.cchs.iter().all(topo)
            && b(&self.frame)
            && b(&self.arc_edge)
            && b(&self.shape_first)
            && b(&self.shape_xy)
            && b(&self.snap_seg)
            && b(&g.first_out)
            && b(&g.head)
            && b(&g.lon)
            && b(&g.lat)
            && g.attrs.iter().all(|(_, a)| b(a))
    }

    /// Reads and validates a pack.
    pub fn from_bytes(bytes: &'a [u8]) -> Result<Self, Error> {
        Self::from_bytes_impl(bytes, true)
    }

    /// Reads and validates a pack for cell cutting (`cch cells`), skipping
    /// the `seg_edge` lookup table (which `cells` validates via bitsets and
    /// never queries, saving ~8-10 GB RAM and ~20-30 min on Planet).
    pub fn from_bytes_for_cells(bytes: &'a [u8]) -> Result<Self, Error> {
        Self::from_bytes_impl(bytes, false)
    }

    fn from_bytes_impl(bytes: &'a [u8], build_seg_edge: bool) -> Result<Self, Error> {
        let c = Container::parse(bytes, MAGIC, VERSION)?;
        let frame = c.f64s("frame", None)?;
        if frame.len() < 7 {
            return Err(Error::BadSection("frame"));
        }
        let names = core::str::from_utf8(c.u8s("profiles", None)?)
            .map_err(|_| Error::BadSection("profiles"))?;
        let profiles: Vec<&'a str> = match names.strip_suffix('\n') {
            Some(body) => body.split('\n').collect(),
            None if names.is_empty() => Vec::new(),
            None => return Err(Error::BadSection("profiles")),
        };
        if profiles.len() > MAX_PROFILES || profiles.iter().any(|p| p.is_empty()) {
            return Err(Error::BadSection("profiles"));
        }
        let graph = Graph::from_bytes(c.u8s("graph", None)?)?;
        let m = graph.edge_count();
        let mut metric_attr = Vec::with_capacity(profiles.len() + 1);
        for name in profiles.iter().copied().chain(core::iter::once(LENGTH)) {
            let k = graph
                .attrs
                .iter()
                .position(|(n, _)| n == name)
                .ok_or(Error::MissingSection("edge:<profile>"))?;
            metric_attr.push(k);
        }
        // Groups and their topologies.
        let metric_group: Vec<usize> = c
            .u32s("groups", Some(profiles.len() + 1))?
            .iter()
            .map(|&g| g as usize)
            .collect();
        let ng = metric_group[..profiles.len()]
            .iter()
            .max()
            .map_or(0, |&g| g + 1);
        if (0..ng).any(|g| !metric_group[..profiles.len()].contains(&g))
            || metric_group[profiles.len()] >= ng.max(1)
        {
            return Err(Error::Invalid("groups: each group needs a profile"));
        }
        let tails = graph.tails();
        let mut cchs = Vec::with_capacity(ng);
        let mut name = alloc::string::String::new();
        let mut length_weights = Vec::new();
        for g in 0..ng {
            name.clear();
            name.push_str("cch:");
            name.push_str(itoa(g, &mut [0u8; 20]));
            let sec = c.get(&name).ok_or(Error::MissingSection("cch:<group>"))?;
            if sec.dtype != crate::flat::DType::U8 {
                return Err(Error::BadSection("cch:<group>"));
            }
            let cch = Cch::from_bytes(sec.bytes)?;
            if graph.node_count() != cch.graph_node_count() || m != cch.edge_count() {
                return Err(Error::Invalid("graph and cch sizes differ"));
            }
            // The arcs of the group: open to one of its profiles.
            let ws: Vec<&[u32]> = (0..profiles.len())
                .filter(|&k| metric_group[k] == g)
                .map(|k| &*graph.attrs[metric_attr[k]].1)
                .collect();
            let open = |a: usize| ws.iter().any(|w| w[a] != INF);
            for a in 0..m {
                let (u, v) = (tails[a], graph.head[a]);
                let ok = if !open(a) {
                    cch.edge_dir[a] == crate::topology::DIR_NONE
                } else if u == v {
                    cch.rank_of(u).is_some()
                } else {
                    match (cch.rank_of(u), cch.rank_of(v), cch.edge_dir[a]) {
                        (Some(ru), Some(rv), d) if d != crate::topology::DIR_NONE => {
                            let (lo, hi) = (ru.min(rv), ru.max(rv));
                            let arc = cch.edge_arc[a];
                            let a_lo = cch.up_first_out[lo as usize];
                            let a_hi = cch.up_first_out[lo as usize + 1];
                            d == if ru < rv {
                                crate::topology::DIR_UP
                            } else {
                                crate::topology::DIR_DOWN
                            } && arc >= a_lo
                                && arc < a_hi
                                && cch.up_head[arc as usize] == hi
                        }
                        _ => false,
                    }
                };
                if !ok {
                    return Err(Error::Invalid("a topology does not match its group's arcs"));
                }
            }
            if metric_group[profiles.len()] == g {
                let len = &graph.attrs[metric_attr[profiles.len()]].1;
                length_weights = (0..m).map(|a| if open(a) { len[a] } else { INF }).collect();
            }
            cchs.push(cch);
        }
        let arc_edge = c.u32s("arc_edge", Some(m))?;
        let shape_first = c.u32s("shape_first", None)?;
        let shape_xy = c.f32s("shape_xy", None)?;
        let snap_seg = c.u32s("snap_seg", None)?;
        if shape_first.is_empty() || !shape_xy.len().is_multiple_of(2) {
            return Err(Error::BadSection("shape_first"));
        }
        let ne = shape_first.len() - 1;
        let np = shape_xy.len() / 2;
        crate::check_first_out(&shape_first, ne, np, "shape_first")?;
        if ne >= (INVALID / 2) as usize || np >= INVALID as usize {
            return Err(Error::Invalid("too many edges or points"));
        }
        if shape_first.windows(2).any(|w| w[1] - w[0] < 2) {
            return Err(Error::Invalid("edge with fewer than 2 points"));
        }
        if shape_xy.iter().any(|v| !v.is_finite()) {
            return Err(Error::Invalid("shape coordinate not finite"));
        }
        // Arcs of each edge; ends from the arcs, which must agree.
        let mut edge_arcs = vec![[INVALID; 2]; ne];
        let mut edge_ends = vec![[INVALID; 2]; ne];
        let mut edge_length = vec![0u32; ne];
        let length = &*graph.attrs[metric_attr[profiles.len()]].1;
        for (a, &ae) in arc_edge.iter().enumerate() {
            let (e, r) = ((ae / 2) as usize, (ae % 2) as usize);
            if e >= ne {
                return Err(Error::Invalid("arc_edge: no such edge"));
            }
            if edge_arcs[e][r] != INVALID {
                return Err(Error::Invalid(
                    "arc_edge: two arcs in one direction of an edge",
                ));
            }
            edge_arcs[e][r] = a as u32;
            let (u, v) = (tails[a], graph.head[a]);
            let ends = if r == 0 { [u, v] } else { [v, u] };
            if edge_ends[e][0] == INVALID {
                edge_ends[e] = ends;
                edge_length[e] = length[a];
            } else if edge_ends[e] != ends || edge_length[e] != length[a] {
                return Err(Error::Invalid("arc_edge: the arcs of an edge disagree"));
            }
        }
        drop(tails);
        if edge_ends.iter().any(|e| e[0] == INVALID) {
            return Err(Error::Invalid("edge without arc"));
        }
        let mut edge_mask = vec![0u32; ne];
        for k in 0..metric_attr.len() {
            let w: &[u32] = if k == profiles.len() {
                &length_weights
            } else {
                &graph.attrs[metric_attr[k]].1
            };
            let main = largest_scc(&graph.first_out, &graph.head, |a| w[a] != INF);
            for (e, arcs) in edge_arcs.iter().enumerate() {
                let [u, v] = edge_ends[e];
                if arcs.iter().any(|&a| a != INVALID && w[a as usize] != INF)
                    && main[u as usize]
                    && main[v as usize]
                {
                    edge_mask[e] |= 1 << k;
                }
            }
        }
        // Segments: the first point of a segment and the next one belong to
        // the same edge.
        let seg_edge = if build_seg_edge {
            let mut seg_edge = Vec::with_capacity(snap_seg.len());
            for &s in snap_seg.iter() {
                let e = shape_first.partition_point(|&f| f <= s);
                if e == 0 || e > ne || s + 1 >= shape_first[e] {
                    return Err(Error::Invalid("snap_seg: not a segment of an edge"));
                }
                seg_edge.push((e - 1) as u32);
            }
            seg_edge
        } else {
            // O(P + S) bitset validation without 2.5B random binary searches.
            let mut is_end = vec![0u64; np.div_ceil(64)];
            for &end in &shape_first[1..] {
                let last = (end - 1) as usize;
                is_end[last / 64] |= 1u64 << (last % 64);
            }
            for &s in snap_seg.iter() {
                let su = s as usize;
                if su + 1 >= np || (is_end[su / 64] & (1u64 << (su % 64))) != 0 {
                    return Err(Error::Invalid("snap_seg: not a segment of an edge"));
                }
            }
            Vec::new()
        };
        Ok(Pack {
            frame,
            profiles,
            graph,
            metric_group,
            cchs,
            length_weights,
            arc_edge,
            shape_first,
            shape_xy,
            snap_seg,
            metric_attr,
            edge_arcs,
            edge_ends,
            edge_length,
            edge_mask,
            seg_edge,
        })
    }
}

/// Decimal digits of `x` (section names without `format!`).
fn itoa(mut x: usize, buf: &mut [u8; 20]) -> &str {
    let mut i = buf.len();
    loop {
        i -= 1;
        buf[i] = b'0' + (x % 10) as u8;
        x /= 10;
        if x == 0 {
            break;
        }
    }
    core::str::from_utf8(&buf[i..]).expect("digits")
}

/// Membership of the largest strongly connected component (ties: the one
/// found first) of the graph restricted to the arcs `open(arc)`. Tarjan's
/// algorithm, iterative.
pub fn largest_scc(first_out: &[u32], head: &[u32], open: impl Fn(usize) -> bool) -> Vec<bool> {
    let n = first_out.len().saturating_sub(1);
    const NEW: u32 = u32::MAX;
    let (mut index, mut low) = (vec![NEW; n], vec![0u32; n]);
    let mut on_stack = vec![false; n];
    let mut comp = vec![0u32; n];
    let (mut stack, mut call): (Vec<u32>, Vec<(u32, u32)>) = (Vec::new(), Vec::new());
    let (mut counter, mut sizes) = (0u32, Vec::<u32>::new());
    for root in 0..n {
        if index[root] != NEW {
            continue;
        }
        macro_rules! visit {
            ($w:expr) => {{
                let w: usize = $w;
                index[w] = counter;
                low[w] = counter;
                counter += 1;
                stack.push(w as u32);
                on_stack[w] = true;
                call.push((w as u32, first_out[w]));
            }};
        }
        visit!(root);
        while let Some(&(v, mut next)) = call.last() {
            let v = v as usize;
            let mut child = None;
            while next < first_out[v + 1] {
                let a = next as usize;
                next += 1;
                if !open(a) {
                    continue;
                }
                let w = head[a] as usize;
                if index[w] == NEW {
                    child = Some(w);
                    break;
                } else if on_stack[w] {
                    low[v] = low[v].min(index[w]);
                }
            }
            let top = call.len() - 1;
            call[top].1 = next;
            if let Some(w) = child {
                visit!(w);
                continue;
            }
            call.pop();
            if let Some(&(p, _)) = call.last() {
                low[p as usize] = low[p as usize].min(low[v]);
            }
            if low[v] == index[v] {
                let c = sizes.len() as u32;
                let mut size = 0;
                while let Some(w) = stack.pop() {
                    on_stack[w as usize] = false;
                    comp[w as usize] = c;
                    size += 1;
                    if w as usize == v {
                        break;
                    }
                }
                sizes.push(size);
            }
        }
    }
    let mut big = 0;
    for (c, &s) in sizes.iter().enumerate() {
        if s > sizes[big] {
            big = c;
        }
    }
    comp.iter()
        .map(|&c| c as usize == big && !sizes.is_empty())
        .collect()
}

/// The parts of a pack, to write one (tests and tools; the production
/// writer is OCaml).
pub struct Parts<'p> {
    /// The `frame` section (8 values).
    pub frame: [f64; 8],
    /// Profile names.
    pub profiles: &'p [&'p str],
    /// The OSMGRAPH file.
    pub graph: &'p [u8],
    /// Group of each metric.
    pub groups: &'p [u32],
    /// The OSMCCH file of each group.
    pub cchs: &'p [&'p [u8]],
    /// See [`Pack::arc_edge`].
    pub arc_edge: &'p [u32],
    /// See [`Pack::shape_first`].
    pub shape_first: &'p [u32],
    /// See [`Pack::shape_xy`].
    pub shape_xy: &'p [f32],
    /// See [`Pack::snap_seg`].
    pub snap_seg: &'p [u32],
}

impl Parts<'_> {
    /// Serialises the pack.
    pub fn to_bytes(&self) -> Vec<u8> {
        let mut names = Vec::new();
        for p in self.profiles {
            names.extend_from_slice(p.as_bytes());
            names.push(b'\n');
        }
        let mut w = Writer::new(MAGIC, VERSION);
        w.f64s("frame", &self.frame)
            .u8s("profiles", &names)
            .u8s("graph", self.graph)
            .u32s("groups", self.groups);
        for (g, c) in self.cchs.iter().enumerate() {
            w.u8s(&alloc::format!("cch:{g}"), c);
        }
        w.u32s("arc_edge", self.arc_edge)
            .u32s("shape_first", self.shape_first)
            .f32s("shape_xy", self.shape_xy)
            .u32s("snap_seg", self.snap_seg);
        w.finish()
    }
}
