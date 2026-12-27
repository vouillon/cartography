//! Synthetic routing packs for the tests: random road networks with shapes,
//! oneway and closed directions per profile, parallel edges, loops and
//! zero-length segments, built into a pack the way `osmq routing-pack` does
//! (graph, CCH, arc → edge map, shapes, segments).

use crate::OrderConfig;
use crate::group::{Turns, build_group_restricted};
use crate::rng::Rng;
use crate::turns::{Restriction, Turned, write_restrictions};
use cch::pack::{LENGTH, Parts};
use cch::{Graph, INF};

/// Profiles of the synthetic packs. The costs of the last one are the times of
/// the second one and more.
pub const PROFILES: [&str; 4] = ["car", "bicycle", "foot", "safe"];

/// See [`cch::pack::Pack::time_metric`], for the profiles and the length.
pub const TIME_METRIC: [u32; 5] = [0, 1, 2, 1, 4];

/// The default groups of the metrics (car, bicycle, foot, safe, length): car
/// alone, the others together.
pub const GROUPS: [u32; 5] = [0, 1, 1, 1, 1];

/// The groups of the tests: by seed, the default two, a single one without the
/// length metric, or three (the length metric with foot).
pub fn groups_of_seed(seed: u64) -> &'static [u32] {
    [&GROUPS[..], &[0, 0, 0, 0], &[0, 1, 2, 1, 2]][seed as usize % 3]
}

/// A generated pack and what it was made of.
pub struct Synth {
    /// The pack file.
    pub bytes: Vec<u8>,
    /// Extent of the points: min x, min y, max x, max y.
    pub extent: [f64; 4],
    /// The turn restrictions of the car (`2 e + r` of the pack).
    pub restrictions: Vec<Restriction>,
    /// What the topology of the car was made with, given restrictions.
    pub turned: Turned,
}

fn len_dm(xs: &[(i32, i32)]) -> u32 {
    let l: f64 = xs
        .windows(2)
        .map(|w| {
            let (dx, dy) = (
                (w[1].0 as i64 - w[0].0 as i64) as f64,
                (w[1].1 as i64 - w[0].1 as i64) as f64,
            );
            (dx * dx + dy * dy).sqrt()
        })
        .sum();
    (l + 0.5) as u32
}

/// A random pack of about `n` vertices in a square of `size` metres.
/// Coordinates are frame metres; the graph's lon/lat are the same values
/// rounded (they only steer the CCH order). `shuffle_segments` writes the
/// segments in random order instead of edge order (results must not depend
/// on it).
pub fn pack(rng: &mut Rng, n: u32, size: f64, shuffle_segments: bool) -> Synth {
    pack_grouped(rng, n, size, shuffle_segments, &GROUPS)
}

/// [`pack`] with the groups of the metrics (the length metric is optional).
pub fn pack_grouped(
    rng: &mut Rng,
    n: u32,
    size: f64,
    shuffle_segments: bool,
    groups: &[u32],
) -> Synth {
    pack_restricted(rng, n, size, shuffle_segments, groups, 0)
}

/// Random restrictions: `no_` and `only_`, via a vertex or up to three edges,
/// U-turns too.
fn random_restrictions(
    rng: &mut Rng,
    g: &Graph,
    arc_edge: &[u32],
    count: usize,
) -> Vec<Restriction> {
    let car = g.attr(PROFILES[0]).expect("car");
    let open: Vec<u32> = (0..g.edge_count() as u32)
        .filter(|&a| car[a as usize] != INF)
        .collect();
    let mut all = Vec::new();
    while all.len() < count && !open.is_empty() {
        let mut path = vec![open[rng.below_u32(open.len() as u32) as usize]];
        let length = 2 + [0, 0, 0, 1, 1, 2, 3][rng.below_u32(7) as usize];
        while path.len() < length {
            let v = g.head[path[path.len() - 1] as usize];
            let out: Vec<u32> = g
                .out_edges(v)
                .map(|a| a as u32)
                .filter(|&a| car[a as usize] != INF)
                .collect();
            if out.is_empty() {
                break;
            }
            path.push(out[rng.below_u32(out.len() as u32) as usize]);
        }
        // An arc without a way on is drawn again; all may be such.
        if path.len() < 2 && rng.below_u32(1000) > 0 {
            continue;
        }
        if path.len() < 2 {
            break;
        }
        all.push(Restriction {
            only: rng.below_u32(3) == 0,
            edges: path.iter().map(|&a| arc_edge[a as usize]).collect(),
        });
    }
    all
}

/// [`pack_grouped`] with `restrictions` turn restrictions for the car, which must
/// then be alone in its group.
pub fn pack_restricted(
    rng: &mut Rng,
    n: u32,
    size: f64,
    shuffle_segments: bool,
    groups: &[u32],
    restrictions: usize,
) -> Synth {
    // Exact 0.1 m integer grid coordinates (as osmq routing-pack writes them in
    // OSMROUTE v5), before the lengths are measured.
    let grid = |v: f64| (v * 10.0).round() as i32;
    let pts: Vec<(i32, i32)> = (0..n)
        .map(|_| {
            (
                grid(rng.below_u32(1 << 20) as f64 / (1 << 20) as f64 * size),
                grid(rng.below_u32(1 << 20) as f64 / (1 << 20) as f64 * size),
            )
        })
        .collect();
    // Undirected edges: to a few near vertices (in a random sample), a few
    // long ones, parallel edges and loops.
    let mut pairs: Vec<(u32, u32)> = Vec::new();
    for u in 0..n {
        let mut near: Vec<(f64, u32)> = (0..12)
            .map(|_| rng.below_u32(n))
            .filter(|&v| v != u)
            .map(|v| {
                let (dx, dy) = (
                    pts[u as usize].0 as f64 - pts[v as usize].0 as f64,
                    pts[u as usize].1 as f64 - pts[v as usize].1 as f64,
                );
                (dx * dx + dy * dy, v)
            })
            .collect();
        near.sort_by(|a, b| a.0.total_cmp(&b.0));
        for &(_, v) in near.iter().take(1 + rng.below_u32(3) as usize) {
            pairs.push((u, v));
        }
        if rng.below_u32(10) == 0 {
            pairs.push((u, u)); // a loop
        }
    }
    for _ in 0..n / 20 + 1 {
        let (u, v) = (rng.below_u32(n), rng.below_u32(n));
        pairs.push((u, v));
        if rng.below_u32(2) == 0 {
            pairs.push((u, v)); // parallel
        }
    }
    // Shapes and arcs.
    let mut shape_first = vec![0u64];
    let mut shape: Vec<(i32, i32)> = Vec::new();
    let mut arcs: Vec<(u32, u32)> = Vec::new();
    let mut arc_edge: Vec<u32> = Vec::new();
    let mut weights: Vec<Vec<u32>> = vec![Vec::new(); PROFILES.len()];
    let mut length: Vec<u32> = Vec::new();
    for &(u, v) in &pairs {
        let (a, b) = (pts[u as usize], pts[v as usize]);
        let mut s = vec![a];
        let inner = if u == v {
            2 + rng.below_u32(3)
        } else {
            rng.below_u32(4)
        };
        for i in 1..=inner {
            let f = i as f64 / (inner + 1) as f64;
            let j = |r: &mut Rng| (r.below_u32(2001) as f64 - 1000.0) / 1000.0 * (size / 200.0);
            let p = (
                grid((a.0 as f64 + (b.0 as f64 - a.0 as f64) * f) / 10.0 + j(rng)),
                grid((a.1 as f64 + (b.1 as f64 - a.1 as f64) * f) / 10.0 + j(rng)),
            );
            s.push(p);
            if rng.below_u32(8) == 0 {
                s.push(p); // a zero-length segment
            }
        }
        s.push(b);
        let l = len_dm(&s);
        // Per profile and direction: open (time proportional to length, with
        // a per-profile speed and some noise) or closed.
        let mut w = [[INF; 2]; 4];
        for (p, wp) in w.iter_mut().take(3).enumerate() {
            let oneway = rng.below_u32(4) == 0;
            let closed = rng.below_u32(10) < [3, 1, 1][p];
            if closed {
                continue;
            }
            let speed = [14, 5, 1][p] + rng.below_u32(3);
            let t = (l / speed).max(rng.below_u32(2)); // zero weights happen
            wp[0] = t;
            if !oneway {
                wp[1] = t + rng.below_u32(3);
            }
            if oneway && rng.below_u32(2) == 0 {
                wp.swap(0, 1);
            }
        }
        for d in 0..2 {
            if w[1][d] != INF {
                w[3][d] = w[1][d] + rng.below_u32(2 * w[1][d] + 2);
            }
        }
        let open = |d: usize| w.iter().any(|wp| wp[d] != INF);
        if !open(0) && !open(1) {
            continue;
        }
        let e = (shape_first.len() - 1) as u32;
        for (d, (t, h)) in [(u, v), (v, u)].into_iter().enumerate() {
            if open(d) {
                arcs.push((t, h));
                arc_edge.push(2 * e + d as u32);
                for p in 0..PROFILES.len() {
                    weights[p].push(w[p][d]);
                }
                length.push(l);
            }
        }
        shape.extend_from_slice(&s);
        shape_first.push(shape.len() as u64);
    }
    let lon: Vec<i32> = pts.iter().map(|p| p.0 / 10).collect();
    let lat: Vec<i32> = pts.iter().map(|p| p.1 / 10).collect();
    let (mut g, ids) = Graph::from_edges(n as usize, &arcs, lon, lat).expect("graph");
    let permute = |a: &[u32]| {
        let mut out = vec![0u32; a.len()];
        for (i, &id) in ids.iter().enumerate() {
            out[id as usize] = a[i];
        }
        out
    };
    g.set_attr(LENGTH, permute(&length)).unwrap();
    for (p, name) in PROFILES.iter().enumerate() {
        g.set_attr(name, permute(&weights[p])).unwrap();
    }
    let arc_edge = permute(&arc_edge);
    let restrictions = random_restrictions(rng, &g, &arc_edge, restrictions);
    let mut turned = Turned::default();
    let ng = groups.iter().max().map_or(0, |&x| x + 1) as usize;
    let cchs: Vec<Vec<u8>> = (0..ng as u32)
        .map(|gr| {
            let names: Vec<&str> = (0..PROFILES.len())
                .filter(|&k| groups[k] == gr)
                .map(|k| PROFILES[k])
                .collect();
            let turns = (names == PROFILES[..1] && !restrictions.is_empty()).then_some(Turns {
                arc_edge: &arc_edge,
                restrictions: &restrictions,
            });
            let cfg = OrderConfig::default();
            let built =
                build_group_restricted(&g, &names, &cfg, None, turns, |_, _| ()).expect("group");
            if let Some(t) = built.turned {
                turned = t;
            }
            built.cch.to_bytes()
        })
        .collect();
    let cch_refs: Vec<&[u8]> = cchs.iter().map(|c| &c[..]).collect();
    let mut segs: Vec<u64> = Vec::new();
    for e in 0..shape_first.len() - 1 {
        segs.extend(shape_first[e]..shape_first[e + 1] - 1);
    }
    if shuffle_segments {
        for i in (1..segs.len()).rev() {
            segs.swap(i, rng.below_u32(i as u32 + 1) as usize);
        }
    }
    let xy: Vec<i32> = shape.iter().flat_map(|p| [p.0, p.1]).collect();
    let bytes = Parts {
        frame: [0.0, 0.0, 0.0, 0.0, size, size, 1.0, 0.0],
        profiles: &PROFILES,
        graph: &g.to_bytes(),
        groups,
        time_metric: &TIME_METRIC[..groups.len()],
        cchs: &cch_refs,
        copies: &[(!restrictions.is_empty()).then_some((&*turned.copy_of, &*turned.moved))],
        restrictions: &write_restrictions(&restrictions),
        arc_edge: &arc_edge,
        shape_first: &shape_first,
        shape_xy: &xy,
        snap_seg: &segs,
    }
    .to_bytes();
    Synth {
        bytes,
        extent: [0.0, 0.0, size, size],
        restrictions,
        turned,
    }
}
