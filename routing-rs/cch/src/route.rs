//! Routing between snapped positions: what the client calls.
//!
//! A [`Router`] owns everything a query needs, allocated once in
//! [`Router::new`]: one customised [`Metric`] per metric of the pack (the
//! profiles, then the length metric) over the topology of its group, the
//! query scratch of each group, the snapping tree, the path and polyline
//! buffers. [`Router::customize`], [`Router::snap`]
//! and [`Router::route`] allocate nothing.
//!
//! # Mid-edge endpoints
//!
//! A snapped position lies on an edge `e` (source vertex `u`, target `v`, as
//! its shape) at fraction `f` of its length from `u`. Leaving it costs
//! `part(w_fwd, 1 - f)` to `v` along the forward arc and `part(w_bwd, f)` to
//! `u` along the backward arc, `part(w, x) = floor(w x + 1/2)` (∞ stays ∞).
//! Reaching a target at fraction `g` of edge `e'` costs `part(w'_fwd, g)` from
//! its source and `part(w'_bwd, 1 - g)` from its target. When both are on
//! the same edge, going straight along it costs `part(w_fwd, g - f)` (if
//! `g >= f`) or `part(w_bwd, f - g)` (if `g <= f`).
//!
//! The route is the cheapest of: the direct one (same edge), then for each
//! exit (via `v`, then via `u`) and each entry (from `u'`, then `v'`), exit +
//! CCH distance + entry; the first candidate of least cost wins. In a group
//! that obeys turn restrictions ([`crate::copies`]) an edge can have several
//! arcs in one direction: each end an arc of the origin's edge arrives at is an
//! exit, each one an arc of the destination's leaves from an entry. The distance
//! in decimetres adds the same parts of `length_dm` (with the same fractions)
//! to the lengths of the arcs of the unpacked path, and so does its travel
//! time with the weights of the pack's [`Pack::time_metric`]. This is exactly a
//! shortest path on the graph with two virtual vertices joined to the ends of
//! their edges (the oracle in the tests), which allows a U-turn at a vertex
//! next to an endpoint but not in the middle of an edge.

use crate::alt::{self, Arc, Label, Limits, Search, Source};
use crate::customize::Metric;
use crate::pack::Pack;
use crate::query::{Query, UnpackError};
use crate::snap::{Snap, SnapTree};
use crate::{Cch, Error, INF, INVALID};
use alloc::vec;
use alloc::vec::Vec;

/// `floor(w x + 1/2)` with `x` clamped to `[0, 1]`; [`INF`] stays [`INF`].
#[inline]
pub fn part(w: u32, x: f64) -> u32 {
    if w == INF {
        return INF;
    }
    (w as f64 * x.clamp(0.0, 1.0) + 0.5) as u32
}

/// A snapped endpoint.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Endpoint {
    /// The query point.
    pub qx: f64,
    /// See `qx`.
    pub qy: f64,
    /// The metric it was snapped for.
    pub metric: u32,
    /// Where it was snapped.
    pub snap: Snap,
    /// Fraction of the edge's length from its source vertex.
    pub frac: f64,
}

/// What a route used to get there.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Kind {
    /// No route.
    #[default]
    None,
    /// Along the edge of both endpoints.
    Direct,
    /// Through the graph.
    Graph,
}

/// The result of [`Router::route`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Route {
    /// Cost in the metric's unit (deciseconds for travel times).
    pub cost: u32,
    /// Length in decimetres.
    pub length_dm: u32,
    /// Travel time, deciseconds: the same path in the metric's
    /// [`Pack::time_metric`]. The cost if that is the metric itself.
    pub time: u32,
    /// Polyline points written.
    pub points: u32,
    /// Arcs of the graph path (0 for a direct route).
    pub arcs: u32,
    /// How.
    pub kind: Kind,
    /// CCH queries run (distances plus the re-run to unpack).
    pub queries: u32,
    /// Elimination-tree nodes visited, over those queries.
    pub visited: u32,
}

/// Why a call failed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RouteError {
    /// Metric index out of range.
    BadMetric,
    /// The metric was not customised.
    NotCustomized,
    /// A snap slot is empty.
    NoSnap,
    /// A result buffer is too small (cannot happen for a shortest path on a
    /// valid pack).
    Overflow,
    /// The customised metric is inconsistent with the topology (corrupt).
    Inconsistent,
}

impl From<UnpackError> for RouteError {
    fn from(e: UnpackError) -> Self {
        match e {
            UnpackError::Overflow => RouteError::Overflow,
            _ => RouteError::Inconsistent,
        }
    }
}

/// The routing state over one pack.
pub struct Router<'a> {
    /// The pack.
    pub pack: Pack<'a>,
    tree: SnapTree,
    /// Per metric, over the topology of its group.
    metrics: Vec<Metric>,
    /// The weights each metric was customised with (the partial costs of
    /// mid-edge endpoints use them).
    weights: Vec<Vec<u32>>,
    customized: Vec<bool>,
    /// Per group.
    query: Vec<Query>,
    path: Vec<u32>,
    polyline: Vec<f32>,
    /// The two snap slots: origin and destination.
    pub endpoints: [Option<Endpoint>; 2],
    /// The search for alternatives, and the metric of the last one.
    search: Search<u32, u32>,
    searched: usize,
}

impl<'a> Router<'a> {
    /// Allocates everything for `pack`. Metrics start uncustomised.
    pub fn new(pack: Pack<'a>) -> Self {
        let tree = SnapTree::new(&pack);
        let metrics = (0..pack.metric_count())
            .map(|k| Metric::new(pack.cch(k)))
            .collect();
        let query = pack.cchs.iter().map(Query::new).collect();
        let poly_cap = max_points(&pack);
        Router {
            customized: vec![false; pack.metric_count()],
            weights: (0..pack.metric_count())
                .map(|k| vec![INF; pack.weights(k).len()])
                .collect(),
            path: vec![0; max_arcs(&pack) + 1],
            polyline: vec![0.0; 2 * poly_cap],
            tree,
            metrics,
            query,
            pack,
            endpoints: [None, None],
            search: Search::default(),
            searched: 0,
        }
    }

    /// [`Router::new`] without the per-metric arrays (the customised weights
    /// and the edge weights, about 16 bytes per arc of its topology and 4 per
    /// edge, for every metric): each metric gets them at its first
    /// customisation. For the native tools (`rt_open_static`), which customise
    /// only the metrics they use: France's four metrics took gigabytes before
    /// any was used. The browser's runtime keeps [`Router::new`], so that only
    /// `rt_open` grows its memory.
    pub fn new_lazy(pack: Pack<'a>) -> Self {
        let tree = SnapTree::new(&pack);
        let metrics = (0..pack.metric_count()).map(|_| Metric::empty()).collect();
        let query = pack.cchs.iter().map(Query::new).collect();
        let poly_cap = max_points(&pack);
        Router {
            customized: vec![false; pack.metric_count()],
            weights: vec![Vec::new(); pack.metric_count()],
            path: Vec::new(),
            polyline: vec![0.0; 2 * poly_cap],
            tree,
            metrics,
            query,
            pack,
            endpoints: [None, None],
            search: Search::default(),
            searched: 0,
        }
    }

    /// Allocates metric `k`'s arrays (and `path` scratch) if [`Router::new_lazy`] left them out.
    fn allocate(&mut self, k: usize) {
        if !self.metrics[k].allocated() {
            self.metrics[k] = Metric::new(self.pack.cch(k));
        }
        let arcs = self.pack.weights(k).len();
        if self.weights[k].len() != arcs {
            self.weights[k] = vec![INF; arcs];
        }
        if self.path.is_empty() {
            self.path.resize(max_arcs(&self.pack) + 1, 0);
        }
    }

    /// Capacity of the polyline buffer, in points.
    pub fn polyline_capacity(&self) -> usize {
        self.polyline.len() / 2
    }

    /// The polyline buffer (`x, y` interleaved; the last route's points
    /// first). Its address never changes.
    pub fn polyline(&self) -> &[f32] {
        &self.polyline
    }

    /// The arcs of the last route unpacked, or of the last alternative, of [`Route::arcs`] arcs (tests).
    pub fn path(&self, arcs: u32) -> &[u32] {
        &self.path[..arcs as usize]
    }

    /// Bytes allocated by the router beyond the pack's own arrays (estimate).
    pub fn bytes(&self) -> usize {
        (0..self.metrics.len())
            .map(|k| {
                (if self.metrics[k].allocated() {
                    16 * self.pack.cch(k).arc_count()
                } else {
                    0
                }) + 4 * self.weights[k].len()
            })
            .sum::<usize>()
            + self
                .pack
                .cchs
                .iter()
                .map(|c| 16 * c.node_count() + 24 * (c.node_count() + 2))
                .sum::<usize>()
            + self.tree.bytes()
            + 4 * (self.path.len() + self.polyline.len())
    }

    /// Whether metric `k` is customised.
    pub fn is_customized(&self, k: usize) -> bool {
        self.customized.get(k).copied().unwrap_or(false)
    }

    /// Customises metric `k` with the pack's weights.
    pub fn customize(&mut self, k: usize) -> Result<(), Error> {
        if k >= self.metrics.len() {
            return Err(Error::Invalid("metric index"));
        }
        self.customized[k] = false;
        self.search.clear();
        self.allocate(k);
        let w = self.pack.weights(k);
        self.metrics[k].customize(self.pack.cch(k), w)?;
        self.weights[k].copy_from_slice(w);
        self.customized[k] = true;
        Ok(())
    }

    /// Customises metric slot `k` with caller weights (one per arc of the
    /// pack's graph). The
    /// snapping masks stay those of the pack's metric `k`, and so does the
    /// topology: arcs outside its group are not used (their weight is taken
    /// as [`INF`]).
    pub fn customize_with(&mut self, k: usize, weights: &[u32]) -> Result<(), Error> {
        if k >= self.metrics.len() {
            return Err(Error::Invalid("metric index"));
        }
        self.customized[k] = false;
        self.search.clear();
        self.allocate(k);
        let cch = self.pack.cch(k);
        if let Some(c) = &self.pack.copies[self.pack.metric_group[k]] {
            if weights.len() != self.pack.graph.edge_count() {
                return Err(Error::Invalid("weights: not one per arc"));
            }
            for (d, &a) in self.weights[k].iter_mut().zip(&c.base_arc) {
                *d = weights[a as usize];
            }
            self.metrics[k].customize(cch, &self.weights[k])?;
            self.customized[k] = true;
            return Ok(());
        }
        self.metrics[k].customize(cch, weights)?;
        for (a, (d, &w)) in self.weights[k].iter_mut().zip(weights).enumerate() {
            *d = if cch.edge_arc[a] == INVALID
                && cch.edge_dir[a] == crate::topology::DIR_NONE
                && !self_loop_in(cch, &self.pack, a)
            {
                INF
            } else {
                w
            };
        }
        self.customized[k] = true;
        Ok(())
    }

    /// Fraction of edge `e`'s length (along its shape) at `t` on segment `seg`.
    pub fn fraction(&self, e: u32, seg: u64, t: f64) -> f64 {
        let (mut before, mut at, mut total) = (0.0, 0.0, 0.0);
        let r = self.pack.points(e);
        for k in r.start..r.end - 1 {
            let (ax, ay) = self.pack.point(k);
            let (bx, by) = self.pack.point(k + 1);
            let l = ((bx - ax) * (bx - ax) + (by - ay) * (by - ay)).sqrt();
            if k < seg {
                before += l;
            } else if k == seg {
                at = before + t * l;
            }
            total += l;
        }
        if total > 0.0 {
            (at / total).clamp(0.0, 1.0)
        } else {
            0.0
        }
    }

    /// Snaps `(x, y)` (frame coordinates) for metric `k` into `slot` (0 or
    /// 1), within `max_dist` (frame units); the slot is emptied when no open
    /// road is that close. Returns whether a road was found.
    pub fn snap(
        &mut self,
        slot: usize,
        k: usize,
        x: f64,
        y: f64,
        max_dist: f64,
    ) -> Result<bool, RouteError> {
        if slot > 1 {
            return Err(RouteError::NoSnap);
        }
        if k >= self.metrics.len() {
            return Err(RouteError::BadMetric);
        }
        self.endpoints[slot] = None;
        self.search.clear();
        if !(x.is_finite() && y.is_finite()) || max_dist.is_nan() || max_dist < 0.0 {
            return Ok(false);
        }
        let max_d2 = if max_dist.is_finite() {
            max_dist * max_dist
        } else {
            f64::INFINITY
        };
        let Some(snap) = self.tree.nearest(&self.pack, k, x, y, max_d2) else {
            return Ok(false);
        };
        let frac = self.fraction(snap.edge, snap.seg, snap.t);
        self.endpoints[slot] = Some(Endpoint {
            qx: x,
            qy: y,
            metric: k as u32,
            snap,
            frac,
        });
        Ok(true)
    }

    /// Routes from slot 0 to slot 1 with metric `k` and, if `path`, unpacks
    /// the path, measures it (length and travel time) and writes the polyline
    /// (otherwise only `cost`,
    /// `kind`, `queries` and `visited` are set). `Ok` with [`Kind::None`] when
    /// there is no route.
    pub fn route(&mut self, k: usize, path: bool) -> Result<Route, RouteError> {
        let (mut route, ways) = self.find(k, path)?;
        if path && route.kind != Kind::None {
            let arcs = &self.path[..route.arcs as usize];
            let ends = &self.endpoints;
            trace(
                &self.pack,
                k,
                ends,
                ways,
                arcs,
                &mut route,
                &mut self.polyline,
            )?;
        }
        Ok(route)
    }

    /// The route, unpacked if `path`, and by which ends of the edges of its ends
    /// it goes (or, if direct, in which direction).
    #[inline(never)]
    fn find(&mut self, k: usize, path: bool) -> Result<(Route, [usize; 2]), RouteError> {
        if k >= self.metrics.len() {
            return Err(RouteError::BadMetric);
        }
        if !self.customized[k] {
            return Err(RouteError::NotCustomized);
        }
        let (Some(s), Some(t)) = (self.endpoints[0], self.endpoints[1]) else {
            return Err(RouteError::NoSnap);
        };
        let pack = &self.pack;
        let w = &self.weights[k];
        let (es, et) = (s.snap.edge as usize, t.snap.edge as usize);
        let g = pack.metric_group[k];
        let net = pack.group_graph(g);
        // The arcs of an edge in one direction, and their weight.
        let arcs = |e: usize, r: usize| pack.arcs(g, e as u32, r);
        let weight = |e: usize, r: usize| arcs(e, r).first().map_or(INF, |&a| w[a as usize]);
        // Candidates: (cost, exit or direction, entry).
        let mut best = (u64::from(INF), (0usize, INVALID), (0usize, INVALID));
        let mut route = Route::default();
        if es == et {
            let c = if t.frac >= s.frac {
                part(weight(es, 0), t.frac - s.frac)
            } else {
                INF
            };
            let c2 = if t.frac <= s.frac {
                part(weight(es, 1), s.frac - t.frac)
            } else {
                INF
            };
            // Direction 0: along the shape, 1: against it.
            if c != INF && u64::from(c) < best.0 {
                best = (u64::from(c), (0, INVALID), best.2);
            }
            if c2 != INF && u64::from(c2) < best.0 {
                best = (u64::from(c2), (1, INVALID), best.2);
            }
            if best.0 < u64::from(INF) {
                route.kind = Kind::Direct;
            }
        }
        // Forwards to the target then backwards to the source; from the source
        // then from the target.
        let head = |a: u32| net.head[a as usize];
        let tail = |a: u32| net.first_out.partition_point(|&f| f <= a) as u32 - 1;
        let exit_cost = [
            part(weight(es, 0), 1.0 - s.frac),
            part(weight(es, 1), s.frac),
        ];
        let entry_cost = [
            part(weight(et, 0), t.frac),
            part(weight(et, 1), 1.0 - t.frac),
        ];
        let (cch, metric) = (pack.cch(k), &self.metrics[k]);
        let query = &mut self.query[g];
        let mut last = (INVALID, INVALID);
        for (i, &cx) in exit_cost.iter().enumerate().filter(|c| *c.1 != INF) {
            for x in distinct(arcs(es, i), head).iter() {
                for (j, &cy) in entry_cost.iter().enumerate().filter(|c| *c.1 != INF) {
                    for y in distinct(arcs(et, j), tail).iter() {
                        let d = query.distance(cch, metric, x, y);
                        route.queries += 1;
                        route.visited += query.visited;
                        last = (x, y);
                        if d == INF {
                            continue;
                        }
                        let c = u64::from(cx) + u64::from(d) + u64::from(cy);
                        if c < best.0 {
                            best = (c, (i, x), (j, y));
                            route.kind = Kind::Graph;
                        }
                    }
                }
            }
        }
        if best.0 >= u64::from(INF) {
            let kind = Kind::None;
            return Ok((Route { kind, ..route }, [0; 2]));
        }
        route.cost = best.0 as u32;
        let ((exit, x), (entry, y)) = (best.1, best.2);
        if path && route.kind == Kind::Graph {
            if last != (x, y) {
                query.distance(cch, metric, x, y);
                route.queries += 1;
                route.visited += query.visited;
            }
            if self.path.is_empty() {
                self.path.resize(max_arcs(&self.pack) + 1, 0);
            }
            route.arcs = self.query[g].path_into(cch, metric, &mut self.path)? as u32;
        }
        Ok((route, [exit, entry]))
    }
    /// Looks for at most `max` alternatives ([`crate::alt`]) to the route from slot 0 to slot 1
    /// with metric `k`; returns how many were found. [`Router::alternative`]
    /// gives them, until the next snap or customisation. Keeps its buffers, which it
    /// allocates as it needs them.
    pub fn alternatives(&mut self, k: usize, max: usize) -> Result<usize, RouteError> {
        self.alternatives_within(k, max, &alt::LIMITS)
    }

    /// [`Router::alternatives`] with other limits (tests).
    pub fn alternatives_within(
        &mut self,
        k: usize,
        max: usize,
        limits: &Limits,
    ) -> Result<usize, RouteError> {
        self.search.clear();
        self.searched = k;
        let (route, ways) = self.find(k, true)?;
        let (Some(s), Some(t)) = (self.endpoints[0], self.endpoints[1]) else {
            return Err(RouteError::NoSnap);
        };
        if route.kind != Kind::Graph {
            return Ok(0);
        }
        let main = &mut self.search.kept[0];
        (main.cost, main.ways) = (route.cost, ways.map(|w| w as u32));
        main.edges.clear();
        main.edges
            .extend_from_slice(&self.path[..route.arcs as usize]);
        let (pack, w) = (&self.pack, &self.weights[k]);
        let g = pack.metric_group[k];
        let net = pack.group_graph(g);
        let tail = |a: u32| net.first_out.partition_point(|&f| f <= a) as u32 - 1;
        // As in `find`.
        for (end, e) in [s, t].into_iter().enumerate() {
            let sources = &mut self.search.sources[end];
            sources.clear();
            for way in 0..2 {
                let x = if way == end { 1.0 - e.frac } else { e.frac };
                for &a in pack.arcs(g, e.snap.edge, way) {
                    let v = if end == 0 {
                        net.head[a as usize]
                    } else {
                        tail(a)
                    };
                    let (cost, way) = (part(w[a as usize], x), way as u32);
                    if cost != INF && !sources.iter().any(|s| (s.v, s.way) == (v, way)) {
                        sources.push(Source { v, cost, way });
                    }
                }
            }
        }
        let mut net = Net {
            pack,
            g,
            cch: pack.cch(k),
            metric: &self.metrics[k],
            w,
            query: &mut self.query[g],
        };
        self.search.run(&mut net, max, limits)?;
        Ok(self.search.count)
    }

    /// Measures alternative `i` of the last [`Router::alternatives`] and writes its
    /// polyline, as [`Router::route`] does. [`Kind::None`] if there is no such one.
    pub fn alternative(&mut self, i: usize) -> Result<Route, RouteError> {
        let Some(p) = self.search.found().get(i) else {
            return Ok(Route::default());
        };
        let arcs = p.edges.len();
        let path = self.path.get_mut(..arcs).ok_or(RouteError::Overflow)?;
        path.copy_from_slice(&p.edges);
        let mut route = Route {
            cost: p.cost,
            arcs: arcs as u32,
            kind: Kind::Graph,
            ..Route::default()
        };
        let (k, ways) = (self.searched, p.ways.map(|w| w as usize));
        let ends = &self.endpoints;
        trace(
            &self.pack,
            k,
            ends,
            ways,
            path,
            &mut route,
            &mut self.polyline,
        )?;
        Ok(route)
    }

    /// Per alternative found, the cost of what it shares with the route; and
    /// what became of the candidates (tests, tools).
    pub fn alternative_stats(&self) -> (&[u32], alt::Stats) {
        (&self.search.shared, self.search.stats)
    }
}

/// What the search for alternatives needs of a [`Router`].
struct Net<'r, 'a> {
    pack: &'r Pack<'a>,
    g: usize,
    cch: &'r Cch<'a>,
    metric: &'r Metric,
    w: &'r [u32],
    query: &'r mut Query,
}

impl alt::Net for Net<'_, '_> {
    type V = u32;
    type E = u32;
    type Error = RouteError;

    fn labels(
        &mut self,
        end: usize,
        sources: &[Source<u32>],
        limit: u32,
        out: &mut Vec<Label<u32>>,
    ) -> Result<(), RouteError> {
        let query = &mut *self.query;
        query.labels(self.cch, self.metric, sources, end, limit, out);
        Ok(())
    }

    fn expand(
        &mut self,
        arcs: &[Arc],
        middle: usize,
        out: &mut Vec<u32>,
    ) -> Result<usize, RouteError> {
        let (first, then) = arcs.split_at(middle);
        self.query.expand(self.cch, self.metric, first, out)?;
        let middle = out.len();
        self.query.expand(self.cch, self.metric, then, out)?;
        Ok(middle)
    }

    fn road(&self, a: u32) -> (u32, u32) {
        (self.pack.edge_of_arc(self.g, a) / 2, self.w[a as usize])
    }

    fn head(&self, a: u32) -> u32 {
        self.pack.group_graph(self.g).head[a as usize]
    }

    fn distance(&mut self, from: &[Source<u32>], to: &[Source<u32>]) -> Result<u32, RouteError> {
        let mut best = INF;
        for x in from {
            for y in to {
                let d = self.query.distance(self.cch, self.metric, x.v, y.v);
                best = best.min(d.saturating_add(x.cost).saturating_add(y.cost));
            }
        }
        Ok(best)
    }
}

/// Measures a route of metric `k` found between the two ends, by `ways` (see
/// [`Router::find`]) and the arcs of `path`: writes its polyline, and into `route` its
/// length, its time and the number of points.
#[inline(never)]
fn trace(
    pack: &Pack,
    k: usize,
    ends: &[Option<Endpoint>; 2],
    [exit, entry]: [usize; 2],
    path: &[u32],
    route: &mut Route,
    polyline: &mut [f32],
) -> Result<(), RouteError> {
    let (Some(s), Some(t)) = (ends[0], ends[1]) else {
        return Err(RouteError::NoSnap);
    };
    let (es, et) = (s.snap.edge as usize, t.snap.edge as usize);
    let g = pack.metric_group[k];
    let arcs = |e: usize, r: usize| pack.arcs(g, e as u32, r);
    let len = |e: usize, x: f64| u64::from(part(pack.edge_length[e], x));
    // The time is only summed if it is not the cost.
    let tw: &[u32] = match pack.time_metric[k] {
        t if t == k => &[],
        t => pack.weights(t),
    };
    let time_of = |a: u32, x: f64| match tw.get(a as usize) {
        Some(&w) => part(w, x),
        None => 0,
    };
    let part_time = |e: usize, r: usize, x: f64| arcs(e, r).first().map_or(0, |&a| time_of(a, x));
    let mut length: u64;
    let mut time: u64 = 0;
    let mut time_inf = false;
    let mut add_time = |v: u32| {
        if v == INF {
            time_inf = true;
        } else {
            time += u64::from(v);
        }
    };
    let mut out = Poly {
        buf: polyline,
        n: 0,
    };
    match route.kind {
        Kind::Direct => {
            let forward = exit == 0;
            length = len(es, (t.frac - s.frac).abs());
            add_time(part_time(es, exit, (t.frac - s.frac).abs()));
            out.push(s.snap.x, s.snap.y)?;
            if forward {
                for p in s.snap.seg + 1..=t.snap.seg {
                    out.point(pack, p)?;
                }
            } else {
                let mut p = s.snap.seg;
                while p > t.snap.seg {
                    out.point(pack, p)?;
                    p -= 1;
                }
            }
            out.push(t.snap.x, t.snap.y)?;
        }
        _ => {
            // Start: from the snapped point to the exit vertex.
            out.push(s.snap.x, s.snap.y)?;
            let rs = pack.points(es as u32);
            if exit == 0 {
                length = len(es, 1.0 - s.frac);
                add_time(part_time(es, 0, 1.0 - s.frac));
                for p in s.snap.seg + 1..rs.end {
                    out.point(pack, p)?;
                }
            } else {
                length = len(es, s.frac);
                add_time(part_time(es, 1, s.frac));
                let mut p = s.snap.seg + 1;
                while p > rs.start {
                    p -= 1;
                    out.point(pack, p)?;
                }
            }
            // The arcs, each from its second point (the first is the
            // previous end).
            for &a in path {
                let ae = pack.edge_of_arc(g, a);
                let e = ae / 2;
                length += u64::from(pack.edge_length[e as usize]);
                add_time(time_of(a, 1.0));
                let r = pack.points(e);
                if ae.is_multiple_of(2) {
                    for p in r.start + 1..r.end {
                        out.point(pack, p)?;
                    }
                } else {
                    let mut p = r.end - 1;
                    while p > r.start {
                        p -= 1;
                        out.point(pack, p)?;
                    }
                }
            }
            // End: from the entry vertex to the snapped point.
            let rt = pack.points(et as u32);
            if entry == 0 {
                length += len(et, t.frac);
                add_time(part_time(et, 0, t.frac));
                for p in rt.start + 1..=t.snap.seg {
                    out.point(pack, p)?;
                }
            } else {
                length += len(et, 1.0 - t.frac);
                add_time(part_time(et, 1, 1.0 - t.frac));
                let mut p = rt.end - 1;
                while p > t.snap.seg + 1 {
                    p -= 1;
                    out.point(pack, p)?;
                }
            }
            out.push(t.snap.x, t.snap.y)?;
        }
    }
    route.points = out.n as u32;
    route.length_dm = length.min(u64::from(INF - 1)) as u32;
    route.time = if tw.is_empty() {
        route.cost
    } else if time_inf {
        INF
    } else {
        time.min(u64::from(INF - 1)) as u32
    };
    Ok(())
}

/// The most arcs of the graph of a group: no path has more.
fn max_arcs(pack: &Pack) -> usize {
    let arcs = (0..pack.group_count()).map(|g| pack.group_graph(g).edge_count());
    arcs.max().unwrap_or(0)
}

/// The most points of a route: a path passes each vertex once, so each edge
/// once, but for the edges with several arcs in one direction, each of which
/// it can use; and the two edges of the ends.
fn max_points(pack: &Pack) -> usize {
    let of_edge = |e: u32| {
        let r = pack.points(e);
        (r.end - r.start) as usize
    };
    let longest = (0..pack.edge_count() as u32)
        .map(of_edge)
        .max()
        .unwrap_or(0);
    let moved = pack.copies.iter().map(|c| {
        let c = c.as_ref().map_or(&[][..], |c| c.moved.as_chunks::<3>().0);
        c.iter()
            .fold(0usize, |acc, x| acc.saturating_add(of_edge(x[0] / 2)))
    });
    pack.point_count()
        .saturating_add(moved.max().unwrap_or(0))
        .saturating_add(longest.saturating_mul(2))
        .saturating_add(4)
}

/// Stack-backed deduplicated endpoints of `arcs` under `of`, avoiding heap
/// allocation during routing queries while evaluating `of` once per arc.
struct Distinct {
    buf: [u32; 16],
    len: usize,
    extra: Vec<u32>,
}

impl Distinct {
    fn contains(&self, x: u32) -> bool {
        self.buf[..self.len].contains(&x) || self.extra.contains(&x)
    }

    fn push(&mut self, x: u32) {
        if self.len < self.buf.len() {
            self.buf[self.len] = x;
            self.len += 1;
        } else {
            self.extra.push(x);
        }
    }

    fn iter(&self) -> impl Iterator<Item = u32> + '_ {
        self.buf[..self.len]
            .iter()
            .chain(self.extra.iter())
            .copied()
    }
}

/// The ends `of` some arcs, each once (evaluating `of` once per arc).
fn distinct(arcs: &[u32], of: impl Fn(u32) -> u32 + Copy) -> Distinct {
    let mut out = Distinct {
        buf: [0; 16],
        len: 0,
        extra: Vec::new(),
    };
    for &a in arcs {
        let x = of(a);
        if !out.contains(x) {
            out.push(x);
        }
    }
    out
}

/// Whether arc `a` is a self-loop at a vertex of the topology (in it, but
/// mapped to no arc).
fn self_loop_in(cch: &crate::topology::Cch, pack: &Pack, a: usize) -> bool {
    let v = pack.graph.head[a];
    pack.graph.first_out[v as usize] as usize <= a
        && a < pack.graph.first_out[v as usize + 1] as usize
        && cch.rank_of(v).is_some()
}

/// The polyline being written, bounded by its buffer.
struct Poly<'b> {
    buf: &'b mut [f32],
    n: usize,
}

impl Poly<'_> {
    #[inline]
    fn push(&mut self, x: f64, y: f64) -> Result<(), RouteError> {
        if 2 * self.n + 2 > self.buf.len() {
            return Err(RouteError::Overflow);
        }
        self.buf[2 * self.n] = x as f32;
        self.buf[2 * self.n + 1] = y as f32;
        self.n += 1;
        Ok(())
    }

    #[inline]
    fn point(&mut self, pack: &Pack, p: u64) -> Result<(), RouteError> {
        let (x, y) = pack.point(p);
        self.push(x, y)
    }
}
