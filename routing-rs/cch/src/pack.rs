//! The routing pack: everything the client routes with, in one file.
//!
//! Written by `osmq routing-pack` (OCaml, `osm/render/format/route_pack.mli`
//! documents the format) or by [`Parts::to_bytes`] (tests). A [`crate::flat`]
//! container with magic `OSMROUTE`, version 1:
//!
//! | name          | type | count       | content                                   |
//! | :------------ | :--- | :---------- | :---------------------------------------- |
//! | `frame`       | f64  | 8           | origin x, y, extent, units per metre, 0: the map pack's frame |
//! | `profiles`    | u8   | bytes       | profile names, each followed by `\n`      |
//! | `graph`       | u8   | bytes       | an `OSMGRAPH` file ([`crate::graph`]) with `edge:length_dm` and `edge:<profile>` |
//! | `cch`         | u8   | bytes       | an `OSMCCH` file ([`crate::topology`]) of that graph |
//! | `arc_edge`    | u32  | m           | `2 e + r`: edge of each arc, `r = 1` when the arc runs against the shape |
//! | `shape_first` | u32  | E + 1       | offsets of each edge's points in `shape_xy` |
//! | `shape_xy`    | f32  | 2 P         | edge shapes, frame coordinates (Mercator metres from the origin) |
//! | `snap_seg`    | u32  | S           | snappable segments (index of their first point), in Hilbert order |
//!
//! Loading ([`Pack::from_bytes`]) checks everything the runtime later
//! indexes with, so that no query can index out of bounds: the nested files
//! are validated by their own readers, the arc → edge map, the shape
//! offsets and the segments here.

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
pub const VERSION: u32 = 1;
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
    /// Its CCH topology.
    pub cch: Cch<'a>,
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
        &self.graph.attrs[self.metric_attr[k]].1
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
        let (g, c, t) = (&self.graph, &self.cch, &self.cch.tree);
        b(&self.frame)
            && b(&self.arc_edge)
            && b(&self.shape_first)
            && b(&self.shape_xy)
            && b(&self.snap_seg)
            && b(&g.first_out)
            && b(&g.head)
            && b(&g.lon)
            && b(&g.lat)
            && g.attrs.iter().all(|(_, a)| b(a))
            && [&c.order, &c.rank, &c.up_first_out, &c.up_head, &c.parent, &c.down_first_out, &c.down_tail, &c.down_arc, &c.edge_arc]
                .iter()
                .all(|a| b(a))
            && b(&c.edge_dir)
            && [&t.parent, &t.begin, &t.own_begin, &t.end].iter().all(|a| b(a))
    }

    /// Reads and validates a pack.
    pub fn from_bytes(bytes: &'a [u8]) -> Result<Self, Error> {
        let c = Container::parse(bytes, MAGIC, VERSION)?;
        let frame = c.f64s("frame", None)?;
        if frame.len() < 7 {
            return Err(Error::BadSection("frame"));
        }
        let names = core::str::from_utf8(c.u8s("profiles", None)?).map_err(|_| Error::BadSection("profiles"))?;
        let profiles: Vec<&'a str> = match names.strip_suffix('\n') {
            Some(body) => body.split('\n').collect(),
            None if names.is_empty() => Vec::new(),
            None => return Err(Error::BadSection("profiles")),
        };
        if profiles.len() > MAX_PROFILES || profiles.iter().any(|p| p.is_empty()) {
            return Err(Error::BadSection("profiles"));
        }
        let graph = Graph::from_bytes(c.u8s("graph", None)?)?;
        let cch = Cch::from_bytes(c.u8s("cch", None)?)?;
        if graph.node_count() != cch.node_count() || graph.edge_count() != cch.edge_count() {
            return Err(Error::Invalid("graph and cch sizes differ"));
        }
        let m = graph.edge_count();
        let mut metric_attr = Vec::with_capacity(profiles.len() + 1);
        for name in profiles.iter().copied().chain(core::iter::once(LENGTH)) {
            let k = graph.attrs.iter().position(|(n, _)| n == name).ok_or(Error::MissingSection("edge:<profile>"))?;
            metric_attr.push(k);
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
        let tails = graph.tails();
        let mut edge_arcs = vec![[INVALID; 2]; ne];
        let mut edge_ends = vec![[INVALID; 2]; ne];
        let mut edge_length = vec![0u32; ne];
        let length = &graph.attrs[metric_attr[profiles.len()]].1;
        for (a, &ae) in arc_edge.iter().enumerate() {
            let (e, r) = ((ae / 2) as usize, (ae % 2) as usize);
            if e >= ne {
                return Err(Error::Invalid("arc_edge: no such edge"));
            }
            if edge_arcs[e][r] != INVALID {
                return Err(Error::Invalid("arc_edge: two arcs in one direction of an edge"));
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
        if edge_ends.iter().any(|e| e[0] == INVALID) {
            return Err(Error::Invalid("edge without arc"));
        }
        let mut edge_mask = vec![0u32; ne];
        for (k, &attr) in metric_attr.iter().enumerate() {
            let w = &graph.attrs[attr].1;
            let main = largest_scc(&graph.first_out, &graph.head, |a| w[a] != INF);
            for (e, arcs) in edge_arcs.iter().enumerate() {
                let [u, v] = edge_ends[e];
                if arcs.iter().any(|&a| a != INVALID && w[a as usize] != INF) && main[u as usize] && main[v as usize] {
                    edge_mask[e] |= 1 << k;
                }
            }
        }
        // Segments: the first point of a segment and the next one belong to
        // the same edge.
        let mut seg_edge = Vec::with_capacity(snap_seg.len());
        for &s in snap_seg.iter() {
            let e = shape_first.partition_point(|&f| f <= s);
            if e == 0 || e > ne || s + 1 >= shape_first[e] {
                return Err(Error::Invalid("snap_seg: not a segment of an edge"));
            }
            seg_edge.push((e - 1) as u32);
        }
        Ok(Pack {
            frame,
            profiles,
            graph,
            cch,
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
    comp.iter().map(|&c| c as usize == big && !sizes.is_empty()).collect()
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
    /// The OSMCCH file.
    pub cch: &'p [u8],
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
            .u8s("cch", self.cch)
            .u32s("arc_edge", self.arc_edge)
            .u32s("shape_first", self.shape_first)
            .f32s("shape_xy", self.shape_xy)
            .u32s("snap_seg", self.snap_seg);
        w.finish()
    }
}
