//! The routing pack: everything the client routes with, in one file.
//!
//! Written by `osmq routing-pack` (OCaml, `osm/render/format/route_pack.mli`
//! documents the format) or by [`Parts::to_bytes`] (tests). A [`crate::flat`]
//! container with magic `OSMROUTE`, version 5 (one topology per profile group,
//! PLAN.md M8, turn restrictions, `u64` shape/segment indices, and `i32` 0.1 m
//! grid coordinates):
//!
//! | name          | type | count       | content                                   |
//! | :------------ | :--- | :---------- | :---------------------------------------- |
//! | `frame`       | f64  | 8           | origin x, y, extent, units per metre, 0: the map pack's frame |
//! | `profiles`    | u8   | bytes       | profile names, each followed by `\n`      |
//! | `graph`       | u8   | bytes       | an `OSMGRAPH` file ([`crate::graph`]) with `edge:length_dm` and `edge:<profile>` |
//! | `groups`      | u32  | metrics     | the group of each metric (profiles, then the length metric if the pack has it): groups are `0..G`, each with a profile |
//! | `time_metric` | u32  | metrics     | optional: the metric, of the same group, whose weights are the travel times of each metric; without it, each is its own |
//! | `cch:<g>`     | u8   | bytes       | for each group `g`, an `OSMCCH` file ([`crate::topology`]): the topology of the arcs open to some profile of the group, on their vertices, in the graph's ids |
//! | `copy_of:<g>` | u32  | copies      | optional: the copies of vertices that make the group obey the turn restrictions ([`crate::copies`]): the vertex of each |
//! | `copy_arcs:<g>` | u32 | 3 x arcs   | with `copy_of:<g>`: `2 e + r, tail, head` of the arcs of the edges whose ends are not just the road graph's |
//! | `restrictions` | u32 | any        | optional: the turn restrictions of the car, from which the copies were made (`cch_build::turns`): not used to route |
//! | `arc_edge`    | u32  | m           | `2 e + r`: edge of each arc, `r = 1` when the arc runs against the shape |
//! | `shape_first` | u64  | E + 1       | offsets of each edge's points in `shape_xy` (`u32` in v3/v4) |
//! | `shape_xy`    | i32  | 2 P         | edge shapes, exact 0.1 m integer grid coordinates (`f32` metres in v3/v4) |
//! | `snap_seg`    | u64  | S           | snappable segments (index of their first point), in Hilbert order (`u32` in v3/v4) |
//!
//! Metric `k` routes on the topology of its group. The length metric, only
//! of use for the shortest routes, is the arcs' length on the arcs of its group (open to some profile of the
//! group); the profiles' arcs are their open arcs, all in their group.
//! Edge ids are those of the graph for every group, so
//! snapping, the edge ids it reports and the shapes are shared. So are the
//! vertex and arc ids, except in a group with copies of vertices: its
//! topology is that of [`Copies::graph`], and [`Pack::weights`] has one weight
//! per arc of that graph.
//!
//! Versions 3 (no copies) and 4 (`u32`/`f32` shape/segment sections) are still
//! read zero-copy.
//!
//! Loading ([`Pack::from_bytes`]) checks everything the runtime later
//! indexes with, so that no query can index out of bounds: the nested files
//! are validated by their own readers, each topology against its group's
//! arcs, the arc → edge map, the shape offsets and the segments here.

use crate::copies::Copies;
use crate::flat::{Container, Writer};
use crate::graph::Graph;
use crate::topology::Cch;
use crate::{Error, INF, INVALID};
use alloc::borrow::Cow;
use alloc::vec;
use alloc::vec::Vec;

/// File magic.
pub const MAGIC: &[u8; 8] = b"OSMROUTE";
/// File format version (`u64` shape/segment indices, `i32` 0.1 m grid coords).
pub const VERSION: u32 = 5;
/// Format 4 (`u32` indices, `f32` coords, turn restrictions), also read.
pub const VERSION_4: u32 = 4;
/// Format 3 (`u32` indices, `f32` coords, without copies of vertices), also read.
pub const VERSION_3: u32 = 3;
/// Name of the length attribute of the graph (decimetres).
pub const LENGTH: &str = "length_dm";
/// At most this many profiles (metric masks are `u32` bit sets, one bit is
/// the length metric).
pub const MAX_PROFILES: usize = 31;

/// Zero-copy point/segment index array (`u32` in v3/v4, `u64` in v5).
#[derive(Debug)]
pub enum ShapeIndex<'a> {
    /// Legacy v3/v4 `u32` indices.
    U32(Cow<'a, [u32]>),
    /// Format v5 `u64` indices (lifts the `2^32 - 2` point limit).
    U64(Cow<'a, [u64]>),
}

impl ShapeIndex<'_> {
    /// Number of elements.
    #[inline]
    pub fn len(&self) -> usize {
        match self {
            ShapeIndex::U32(a) => a.len(),
            ShapeIndex::U64(a) => a.len(),
        }
    }

    /// Whether empty.
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Element `i` widened to `u64`.
    #[inline]
    pub fn get(&self, i: usize) -> u64 {
        match self {
            ShapeIndex::U32(a) => a[i] as u64,
            ShapeIndex::U64(a) => a[i],
        }
    }

    /// Whether backed by a borrowed slice (zero-copy).
    #[inline]
    pub fn is_borrowed(&self) -> bool {
        match self {
            ShapeIndex::U32(a) => matches!(a, Cow::Borrowed(_)),
            ShapeIndex::U64(a) => matches!(a, Cow::Borrowed(_)),
        }
    }

    /// Index of the first element strictly greater than `target`.
    #[inline]
    pub fn partition_point_gt(&self, target: u64) -> usize {
        match self {
            ShapeIndex::U32(a) => {
                if target >= u32::MAX as u64 {
                    a.len()
                } else {
                    let t = target as u32;
                    a.partition_point(|&f| f <= t)
                }
            }
            ShapeIndex::U64(a) => a.partition_point(|&f| f <= target),
        }
    }
}

/// Zero-copy interleaved `(x, y)` shape coordinates (`f32` metres in v3/v4,
/// `i32` exact 0.1 m grid units in v5).
#[derive(Debug)]
pub enum ShapeCoords<'a> {
    /// Legacy v3/v4 `f32` frame metres.
    F32(Cow<'a, [f32]>),
    /// Format v5 `i32` 0.1 m integer grid coordinates.
    I32(Cow<'a, [i32]>),
}

impl ShapeCoords<'_> {
    /// Number of scalar coordinates (`2 * point_count`).
    #[inline]
    pub fn len(&self) -> usize {
        match self {
            ShapeCoords::F32(a) => a.len(),
            ShapeCoords::I32(a) => a.len(),
        }
    }

    /// Whether empty.
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Whether backed by a borrowed slice (zero-copy).
    #[inline]
    pub fn is_borrowed(&self) -> bool {
        match self {
            ShapeCoords::F32(a) => matches!(a, Cow::Borrowed(_)),
            ShapeCoords::I32(a) => matches!(a, Cow::Borrowed(_)),
        }
    }
}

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
    /// The metric whose weights are the travel times of each metric.
    pub time_metric: Vec<usize>,
    /// The CCH topology of each group.
    pub cchs: Vec<Cch<'a>>,
    /// Per group, its graph where vertices have copies, for one that obeys
    /// turn restrictions.
    pub copies: Vec<Option<Copies<'a>>>,
    /// The `restrictions` section, unread; empty without it.
    pub restrictions: Cow<'a, [u32]>,
    /// The weights of the metrics that are not the graph's attributes: the
    /// length metric's (the arcs' length on the arcs of its group, [`INF`]
    /// elsewhere), and those of a group with copies; empty for the others.
    derived: Vec<Vec<u32>>,
    /// Arc → `2 e + r`.
    pub arc_edge: Cow<'a, [u32]>,
    /// Edge → first point; length E + 1.
    pub shape_first: ShapeIndex<'a>,
    /// Points, `x, y` interleaved.
    pub shape_xy: ShapeCoords<'a>,
    /// Snappable segments, by first point.
    pub snap_seg: ShapeIndex<'a>,
    /// For profile `k`, the index of its weights in `graph.attrs`.
    pub profile_attr: Vec<usize>,
    /// Per edge: the arc along its shape and the arc against it
    /// ([`INVALID`] when absent). Derived.
    pub edge_arcs: Vec<[u32; 2]>,
    /// Per edge: source and target vertex (first and last shape point).
    /// Derived from its arcs.
    pub edge_ends: Vec<[u32; 2]>,
    /// Per edge: length in decimetres (the `length_dm` of its arcs).
    pub edge_length: Vec<u32>,
    /// Per edge: bit `k` set when metric `k` may snap to it: the edge has an
    /// open arc for `k` with both its ends in the largest strongly
    /// connected component of the arcs open for `k`. So any two positions
    /// snapped for `k` are joined by a route (no snapping to a fragment cut
    /// by the extract's boundary, or to a road closed off by barriers or by
    /// turn restrictions).
    pub edge_mask: Vec<u32>,
    /// Per snappable segment (in `snap_seg` order): its edge.
    pub seg_edge: Vec<u32>,
}

impl<'a> Pack<'a> {
    /// Number of edges.
    pub fn edge_count(&self) -> usize {
        self.shape_first.len() - 1
    }

    /// Number of metrics: the profiles, then the length metric if any.
    pub fn metric_count(&self) -> usize {
        self.metric_group.len()
    }

    /// Weights of metric `k`: one per arc of [`Pack::group_graph`].
    pub fn weights(&self, k: usize) -> &[u32] {
        if k == self.profiles.len() || self.copies[self.metric_group[k]].is_some() {
            &self.derived[k]
        } else {
            &self.graph.attrs[self.profile_attr[k]].1
        }
    }

    /// The graph the topology of group `g` is that of: the road graph, or
    /// the one with copies of its vertices.
    pub fn group_graph(&self, g: usize) -> &Graph<'a> {
        match &self.copies[g] {
            Some(c) => &c.graph,
            None => &self.graph,
        }
    }

    /// `2 e + r` of arc `a` of the graph of group `g`.
    #[inline]
    pub fn edge_of_arc(&self, g: usize, a: u32) -> u32 {
        match &self.copies[g] {
            Some(c) => self.arc_edge[c.base_arc[a as usize] as usize],
            None => self.arc_edge[a as usize],
        }
    }

    /// The arcs of the graph of group `g` along the shape of edge `e`
    /// (`r = 0`) or against it (1): at most one without copies.
    #[inline]
    pub fn arcs(&self, g: usize, e: u32, r: usize) -> &[u32] {
        match &self.copies[g] {
            Some(c) => c.arcs(e, r),
            None => match &self.edge_arcs[e as usize][r] {
                &INVALID => &[],
                a => core::slice::from_ref(a),
            },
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

    /// Number of shape points.
    #[inline]
    pub fn point_count(&self) -> usize {
        self.shape_xy.len() / 2
    }

    /// Point `i` of `shape_xy`, in `f64` (matching [`crate::cells::grid_f32`]
    /// for v5 so monolithic and cell-pack geometry agree bit for bit).
    #[inline]
    pub fn point(&self, i: u64) -> (f64, f64) {
        let i = i as usize;
        match &self.shape_xy {
            ShapeCoords::F32(xy) => (xy[2 * i] as f64, xy[2 * i + 1] as f64),
            ShapeCoords::I32(xy) => (
                crate::cells::grid_f32(xy[2 * i] as i64) as f64,
                crate::cells::grid_f32(xy[2 * i + 1] as i64) as f64,
            ),
        }
    }

    /// Exact `0.1 m` integer grid coordinates of point `i`: direct for v5
    /// (`i32` without float round-trip), or via [`crate::cells::grid_of`] for
    /// legacy v3/v4 (`f32`).
    #[inline]
    pub fn point_grid(&self, i: u64) -> Option<(i32, i32)> {
        let i = i as usize;
        match &self.shape_xy {
            ShapeCoords::I32(xy) => Some((xy[2 * i], xy[2 * i + 1])),
            ShapeCoords::F32(xy) => Some((
                crate::cells::grid_of(xy[2 * i])?,
                crate::cells::grid_of(xy[2 * i + 1])?,
            )),
        }
    }

    /// Point range of edge `e`.
    #[inline]
    pub fn points(&self, e: u32) -> core::ops::Range<u64> {
        self.shape_first.get(e as usize)..self.shape_first.get(e as usize + 1)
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
        let copies = |c: &Copies| b(&c.copy_of) && b(&c.moved);
        self.cchs.iter().all(topo)
            && self.copies.iter().flatten().all(copies)
            && b(&self.frame)
            && b(&self.arc_edge)
            && self.shape_first.is_borrowed()
            && self.shape_xy.is_borrowed()
            && self.snap_seg.is_borrowed()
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
        let (version, c) = match Container::parse(bytes, MAGIC, VERSION) {
            Ok(c) => (VERSION, c),
            Err(Error::BadVersion(v @ (VERSION_3 | VERSION_4))) => {
                (v, Container::parse(bytes, MAGIC, v)?)
            }
            Err(e) => return Err(e),
        };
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
        let attr = |name: &str| {
            let k = graph.attrs.iter().position(|(n, _)| n == name);
            k.ok_or(Error::MissingSection("edge:<profile>"))
        };
        let profile_attr = profiles
            .iter()
            .map(|name| attr(name))
            .collect::<Result<Vec<usize>, Error>>()?;
        let length = &*graph.attrs[attr(LENGTH)?].1;
        // Groups and their topologies.
        let metric_group: Vec<usize> = c
            .u32s("groups", None)?
            .iter()
            .map(|&g| g as usize)
            .collect();
        let has_length = metric_group.len() == profiles.len() + 1;
        if !has_length && metric_group.len() != profiles.len() {
            return Err(Error::BadSection("groups"));
        }
        if metric_group[..profiles.len()]
            .iter()
            .any(|&g| g >= profiles.len())
        {
            return Err(Error::Invalid("groups: each group needs a profile"));
        }
        let ng = metric_group[..profiles.len()]
            .iter()
            .max()
            .map_or(0, |&g| g + 1);
        if (0..ng).any(|g| !metric_group[..profiles.len()].contains(&g))
            || (has_length && (ng == 0 || metric_group[profiles.len()] >= ng))
        {
            return Err(Error::Invalid("groups: each group needs a profile"));
        }
        let arc_edge = c.u32s("arc_edge", Some(m))?;
        let (shape_first, shape_xy, snap_seg) = if version < VERSION {
            let sf = c.u32s("shape_first", None)?;
            let xy = c.f32s("shape_xy", None)?;
            let ss = c.u32s("snap_seg", None)?;
            if xy.iter().any(|v| !v.is_finite()) {
                return Err(Error::Invalid("shape coordinate not finite"));
            }
            (
                ShapeIndex::U32(sf),
                ShapeCoords::F32(xy),
                ShapeIndex::U32(ss),
            )
        } else {
            (
                ShapeIndex::U64(c.u64s("shape_first", None)?),
                ShapeCoords::I32(c.i32s("shape_xy", None)?),
                ShapeIndex::U64(c.u64s("snap_seg", None)?),
            )
        };
        if shape_first.is_empty() || !shape_xy.len().is_multiple_of(2) {
            return Err(Error::BadSection("shape_first"));
        }
        let ne = shape_first.len() - 1;
        let np = shape_xy.len() / 2;
        if ne >= (INVALID / 2) as usize {
            return Err(Error::Invalid("too many edges"));
        }
        if shape_first.get(0) != 0 || shape_first.get(ne) != np as u64 {
            return Err(Error::BadSection("shape_first"));
        }
        for e in 0..ne {
            let a = shape_first.get(e);
            let b = shape_first.get(e + 1);
            match b.checked_sub(a) {
                Some(len) if len >= 2 => {}
                Some(_) => return Err(Error::Invalid("edge with fewer than 2 points")),
                None => return Err(Error::BadSection("shape_first")),
            }
        }
        // Arcs of each edge; ends from the arcs, which must agree.
        let tails = graph.tails();
        let mut edge_arcs = vec![[INVALID; 2]; ne];
        let mut edge_ends = vec![[INVALID; 2]; ne];
        let mut edge_length = vec![0u32; ne];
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
        // Groups: the graph with copies if there are some, and the topology.
        let time_metric = time_metrics(&c, &metric_group)?;
        let mut cchs = Vec::with_capacity(ng);
        let mut copies = Vec::with_capacity(ng);
        let mut derived = vec![Vec::new(); metric_group.len()];
        for g in 0..ng {
            let name = |prefix: &str| {
                let mut s = alloc::string::String::from(prefix);
                s.push_str(itoa(g, &mut [0u8; 20]));
                s
            };
            // The arcs of the group: open to one of its profiles.
            let ws: Vec<&[u32]> = (0..profiles.len())
                .filter(|&k| metric_group[k] == g)
                .map(|k| &*graph.attrs[profile_attr[k]].1)
                .collect();
            let open = |a: usize| ws.iter().any(|w| w[a] != INF);
            let u32s = |prefix: &str| match c.get(&name(prefix)) {
                None => Ok(None),
                Some(s) if s.dtype != crate::flat::DType::U32 => Err(Error::BadSection("copy_of")),
                Some(s) => Ok(Some(crate::flat::u32_view(s.bytes))),
            };
            let turned = match (u32s("copy_of:")?, u32s("copy_arcs:")?) {
                (None, None) => None,
                (Some(of), Some(arcs)) => Some(Copies::new(&graph, &arc_edge, ne, open, of, arcs)?),
                _ => return Err(Error::MissingSection("copy_arcs:<group>")),
            };
            let sec = c
                .get(&name("cch:"))
                .ok_or(Error::MissingSection("cch:<group>"))?;
            if sec.dtype != crate::flat::DType::U8 {
                return Err(Error::BadSection("cch:<group>"));
            }
            let cch = Cch::from_bytes(sec.bytes)?;
            match &turned {
                None => check_topology(&graph, &cch, open)?,
                // Its arcs are those of the group.
                Some(t) => check_topology(&t.graph, &cch, |_| true)?,
            }
            for k in (0..metric_group.len()).filter(|&k| metric_group[k] == g) {
                let w = if k < profiles.len() {
                    &*graph.attrs[profile_attr[k]].1
                } else {
                    length
                };
                if let Some(t) = &turned {
                    derived[k] = t.weights(w);
                } else if k == profiles.len() {
                    derived[k] = (0..m).map(|a| if open(a) { w[a] } else { INF }).collect();
                }
            }
            cchs.push(cch);
            copies.push(turned);
        }
        let mut edge_mask = vec![0u32; ne];
        // Cache `largest_scc` per (group, open-arc signature) so profiles in the
        // same group with identical open arcs (e.g. bicycle / bicycle_safe) reuse
        // the SCC result instead of re-running Tarjan over 500M+ vertices.
        let mut scc_cache: Vec<(usize, usize, Vec<bool>)> = Vec::new();
        for k in 0..metric_group.len() {
            let g = metric_group[k];
            let turned = copies[g].as_ref();
            let w_for = |idx: usize| -> &[u32] {
                match profile_attr.get(idx) {
                    Some(&attr) if copies[metric_group[idx]].is_none() => &graph.attrs[attr].1,
                    _ => &derived[idx],
                }
            };
            let w = w_for(k);
            let net = turned.map_or(&graph, |t| &t.graph);
            let cached_idx = scc_cache.iter().position(|&(cg, ck, _)| {
                cg == g && {
                    let prev_w = w_for(ck);
                    prev_w.len() == w.len()
                        && prev_w
                            .iter()
                            .zip(w.iter())
                            .all(|(&a, &b)| (a != INF) == (b != INF))
                }
            });
            let main: &[bool] = match cached_idx {
                Some(idx) => &scc_cache[idx].2,
                None => {
                    let m = largest_scc(&net.first_out, &net.head, |a| w[a] != INF);
                    scc_cache.push((g, k, m));
                    &scc_cache.last().unwrap().2
                }
            };
            match turned {
                None => {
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
                Some(t) => {
                    for u in 0..net.node_count() as u32 {
                        for a in net.out_edges(u) {
                            if w[a] != INF && main[u as usize] && main[net.head[a] as usize] {
                                let d = arc_edge[t.base_arc[a] as usize];
                                edge_mask[(d / 2) as usize] |= 1 << k;
                            }
                        }
                    }
                }
            }
        }
        drop(scc_cache);
        let restrictions = match c.u32s("restrictions", None) {
            Err(Error::MissingSection(_)) => Cow::Borrowed(&[][..]),
            r => r?,
        };
        // Segments: the first point of a segment and the next one belong to
        // the same edge.
        let seg_edge = if build_seg_edge {
            let mut seg_edge = Vec::with_capacity(snap_seg.len());
            for i in 0..snap_seg.len() {
                let s = snap_seg.get(i);
                let e = shape_first.partition_point_gt(s);
                if e == 0 || e > ne || s + 1 >= shape_first.get(e) {
                    return Err(Error::Invalid("snap_seg: not a segment of an edge"));
                }
                seg_edge.push((e - 1) as u32);
            }
            seg_edge
        } else {
            // O(P + S) bitset validation without 2.5B random binary searches.
            let mut is_end = vec![0u64; np.div_ceil(64)];
            for e in 1..=ne {
                let last = (shape_first.get(e) - 1) as usize;
                is_end[last / 64] |= 1u64 << (last % 64);
            }
            for i in 0..snap_seg.len() {
                let s = snap_seg.get(i);
                if s >= np as u64 {
                    return Err(Error::Invalid("snap_seg: not a segment of an edge"));
                }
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
            time_metric,
            cchs,
            copies,
            restrictions,
            derived,
            arc_edge,
            shape_first,
            shape_xy,
            snap_seg,
            profile_attr,
            edge_arcs,
            edge_ends,
            edge_length,
            edge_mask,
            seg_edge,
        })
    }
}

/// Checks that `cch` is a topology of the arcs `open` of `graph`.
fn check_topology(graph: &Graph, cch: &Cch, open: impl Fn(usize) -> bool) -> Result<(), Error> {
    use crate::topology::{DIR_DOWN, DIR_NONE, DIR_UP};
    if graph.node_count() != cch.graph_node_count() || graph.edge_count() != cch.edge_count() {
        return Err(Error::Invalid("graph and cch sizes differ"));
    }
    for u in 0..graph.node_count() as u32 {
        for a in graph.out_edges(u) {
            let v = graph.head[a];
            let ok = if !open(a) {
                cch.edge_dir[a] == DIR_NONE
            } else if u == v {
                cch.rank_of(u).is_some() && cch.edge_dir[a] == DIR_NONE
            } else {
                match (cch.rank_of(u), cch.rank_of(v), cch.edge_dir[a]) {
                    (Some(ru), Some(rv), d) if d != DIR_NONE => {
                        let (lo, hi) = (ru.min(rv), ru.max(rv));
                        let arc = cch.edge_arc[a];
                        let out = &cch.up_first_out[lo as usize..];
                        d == if ru < rv { DIR_UP } else { DIR_DOWN }
                            && (out[0]..out[1]).contains(&arc)
                            && cch.up_head[arc as usize] == hi
                    }
                    _ => false,
                }
            };
            if !ok {
                return Err(Error::Invalid("a topology does not match its group's arcs"));
            }
        }
    }
    Ok(())
}

/// The optional section `time_metric` of a pack, monolithic or in cells, for
/// metrics of these groups.
pub(crate) fn time_metrics(c: &Container, groups: &[usize]) -> Result<Vec<usize>, Error> {
    let time = match c.u32s("time_metric", Some(groups.len())) {
        Err(Error::MissingSection(_)) => return Ok((0..groups.len()).collect()),
        r => r?,
    };
    let time: Vec<usize> = time.iter().map(|&k| k as usize).collect();
    if time
        .iter()
        .zip(groups)
        .any(|(&t, g)| groups.get(t) != Some(g))
    {
        return Err(Error::Invalid("time_metric: of another group"));
    }
    Ok(time)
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
    const ON_STACK: u32 = 1u32 << 31;
    const IDX_MASK: u32 = !ON_STACK;
    // Pack `on_stack` into bit 31 of `index` (saving a separate `n`-byte Vec).
    let (mut index, mut low) = (vec![NEW; n], vec![0u32; n]);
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
                index[w] = counter | ON_STACK;
                low[w] = counter;
                counter += 1;
                stack.push(w as u32);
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
                let iw = index[w];
                if iw == NEW {
                    child = Some(w);
                    break;
                } else if iw & ON_STACK != 0 {
                    low[v] = low[v].min(iw & IDX_MASK);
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
            if low[v] == (index[v] & IDX_MASK) {
                let c = sizes.len() as u32;
                let mut size = 0;
                while let Some(w) = stack.pop() {
                    index[w as usize] &= IDX_MASK;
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
    drop((index, low, stack, call));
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
    /// See [`Pack::time_metric`]; the section is left out if empty.
    pub time_metric: &'p [u32],
    /// The OSMCCH file of each group.
    pub cchs: &'p [&'p [u8]],
    /// The `copy_of` and `copy_arcs` sections of each group that has them
    /// ([`Copies::copy_of`], [`Copies::moved`]); may be shorter than `cchs`.
    pub copies: &'p [Option<(&'p [u32], &'p [u32])>],
    /// See [`Pack::restrictions`]; the section is left out if empty.
    pub restrictions: &'p [u32],
    /// See [`Pack::arc_edge`].
    pub arc_edge: &'p [u32],
    /// See [`Pack::shape_first`].
    pub shape_first: &'p [u64],
    /// See [`Pack::shape_xy`] (`i32` 0.1 m grid units).
    pub shape_xy: &'p [i32],
    /// See [`Pack::snap_seg`].
    pub snap_seg: &'p [u64],
}

impl Parts<'_> {
    /// Serialises the pack in format [`VERSION`] (v5).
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
        if !self.time_metric.is_empty() {
            w.u32s("time_metric", self.time_metric);
        }
        for (g, c) in self.cchs.iter().enumerate() {
            w.u8s(&alloc::format!("cch:{g}"), c);
            if let Some(Some((of, arcs))) = self.copies.get(g) {
                w.u32s(&alloc::format!("copy_of:{g}"), of)
                    .u32s(&alloc::format!("copy_arcs:{g}"), arcs);
            }
        }
        if !self.restrictions.is_empty() {
            w.u32s("restrictions", self.restrictions);
        }
        w.u32s("arc_edge", self.arc_edge)
            .u64s("shape_first", self.shape_first)
            .i32s("shape_xy", self.shape_xy)
            .u64s("snap_seg", self.snap_seg);
        w.finish()
    }
}
