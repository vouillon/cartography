//! Oracles of the runtime's snapping and routing: exhaustive nearest
//! segment, and Dijkstra on the graph with two virtual vertices joined to the
//! ends of the snapped edges (the definition in [`cch::route`]).

use crate::dijkstra::Dijkstra;
use cch::INF;
use cch::pack::Pack;
use cch::route::part;
use cch::snap::{Snap, nearest_brute};

/// Fraction of edge `e`'s length at position `t` of segment `seg`, summed
/// segment by segment from the source (written independently of the
/// runtime's, with the same arithmetic, so the results are equal bit for bit).
pub fn fraction(pack: &Pack, e: u32, seg: u64, t: f64) -> f64 {
    let r = pack.points(e);
    let lens: Vec<f64> = (r.start..r.end - 1)
        .map(|k| {
            let (ax, ay) = pack.point(k);
            let (bx, by) = pack.point(k + 1);
            ((bx - ax) * (bx - ax) + (by - ay) * (by - ay)).sqrt()
        })
        .collect();
    let total: f64 = lens.iter().fold(0.0, |a, l| a + l);
    let before: f64 = lens[..(seg - r.start) as usize]
        .iter()
        .fold(0.0, |a, l| a + l);
    let at = before + t * lens[(seg - r.start) as usize];
    if total > 0.0 {
        (at / total).clamp(0.0, 1.0)
    } else {
        0.0
    }
}

/// A snapped position and its fraction.
pub fn snap(pack: &Pack, metric: usize, x: f64, y: f64, max_dist: f64) -> Option<(Snap, f64)> {
    let max_d2 = if max_dist.is_finite() {
        max_dist * max_dist
    } else {
        f64::INFINITY
    };
    nearest_brute(pack, metric, x, y, max_d2).map(|s| (s, fraction(pack, s.edge, s.seg, s.t)))
}

/// Dijkstra over the graph of a group of a pack.
pub struct RouteOracle {
    dij: Dijkstra,
}

impl RouteOracle {
    /// State for a pack.
    pub fn new(pack: &Pack) -> Self {
        RouteOracle {
            dij: Dijkstra::new(
                (0..pack.group_count())
                    .map(|g| pack.group_graph(g).node_count())
                    .max()
                    .unwrap_or(0),
            ),
        }
    }

    /// The least cost from `s` to `t` (edge, fraction) with weights `w`, one per
    /// arc of the graph of group `g`, or `None` when there is no route.
    pub fn cost(
        &mut self,
        pack: &Pack,
        g: usize,
        w: &[u32],
        s: (u32, f64),
        t: (u32, f64),
    ) -> Option<u64> {
        let net = pack.group_graph(g);
        let tails = |a: u32| net.first_out.partition_point(|&f| f <= a) as u32 - 1;
        let open = |e: u32, r: usize| {
            let arcs = pack.arcs(g, e, r).iter().copied();
            arcs.filter(|&a| w[a as usize] != INF)
        };
        let mut best = u64::MAX;
        for (r, along) in [t.1 - s.1, s.1 - t.1].into_iter().enumerate() {
            for a in open(s.0, r).filter(|_| s.0 == t.0 && along >= 0.0) {
                best = best.min(part(w[a as usize], along) as u64);
            }
        }
        let (mut sources, mut targets) = (Vec::new(), Vec::new());
        for r in 0..2 {
            let left = if r == 0 { 1.0 - s.1 } else { s.1 };
            sources.extend(
                open(s.0, r).map(|a| (net.head[a as usize], part(w[a as usize], left) as u64)),
            );
            let done = if r == 0 { t.1 } else { 1.0 - t.1 };
            targets.extend(open(t.0, r).map(|a| (tails(a), part(w[a as usize], done) as u64)));
        }
        let ends: Vec<u32> = targets.iter().map(|x| x.0).collect();
        self.dij.run_multi(net, w, &sources, &ends);
        for (v, end) in targets {
            if let Some(d) = self.dij.raw(v) {
                best = best.min(d + end);
            }
        }
        if best >= INF as u64 { None } else { Some(best) }
    }
}
