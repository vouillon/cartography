//! Oracles of the runtime's snapping and routing: exhaustive nearest
//! segment, and Dijkstra on the graph with two virtual vertices joined to the
//! ends of the snapped edges (the definition in [`cch::route`]).

use crate::dijkstra::Dijkstra;
use cch::pack::Pack;
use cch::route::part;
use cch::snap::{Snap, nearest_brute};
use cch::{INF, INVALID};

/// Fraction of edge `e`'s length at position `t` of segment `seg`, summed
/// segment by segment from the source (written independently of the
/// runtime's, with the same arithmetic, so the results are equal bit for bit).
pub fn fraction(pack: &Pack, e: u32, seg: u32, t: f64) -> f64 {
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

/// Dijkstra over a pack's graph.
pub struct RouteOracle {
    dij: Dijkstra,
}

impl RouteOracle {
    /// State for a pack.
    pub fn new(pack: &Pack) -> Self {
        RouteOracle {
            dij: Dijkstra::new(pack.graph.node_count()),
        }
    }

    /// The least cost from `s` to `t` (edge, fraction) with weights `w`, or
    /// `None` when there is no route.
    pub fn cost(&mut self, pack: &Pack, w: &[u32], s: (u32, f64), t: (u32, f64)) -> Option<u64> {
        let weight = |a: u32| if a == INVALID { INF } else { w[a as usize] };
        let ([sf, sb], [su, sv]) = (pack.edge_arcs[s.0 as usize], pack.edge_ends[s.0 as usize]);
        let ([tf, tb], [tu, tv]) = (pack.edge_arcs[t.0 as usize], pack.edge_ends[t.0 as usize]);
        let mut best = u64::MAX;
        if s.0 == t.0 {
            if t.1 >= s.1 && weight(sf) != INF {
                best = best.min(part(weight(sf), t.1 - s.1) as u64);
            }
            if t.1 <= s.1 && weight(sb) != INF {
                best = best.min(part(weight(sb), s.1 - t.1) as u64);
            }
        }
        let mut sources = Vec::new();
        if weight(sf) != INF {
            sources.push((sv, part(weight(sf), 1.0 - s.1) as u64));
        }
        if weight(sb) != INF {
            sources.push((su, part(weight(sb), s.1) as u64));
        }
        self.dij.run_multi(&pack.graph, w, &sources, &[tu, tv]);
        if weight(tf) != INF
            && let Some(d) = self.dij.raw(tu)
        {
            best = best.min(d + part(weight(tf), t.1) as u64);
        }
        if weight(tb) != INF
            && let Some(d) = self.dij.raw(tv)
        {
            best = best.min(d + part(weight(tb), 1.0 - t.1) as u64);
        }
        if best >= INF as u64 { None } else { Some(best) }
    }
}
