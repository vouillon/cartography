//! Random test graphs: grids with deletions, random geometric graphs, and
//! arbitrary random graphs, with one-way edges, parallel edges, self-loops
//! and disjoint unions. Deterministic for a given [`Rng`] seed.

use crate::rng::Rng;
use cch::{Graph, INF};

/// A directed edge list with coordinates, before conversion to CSR.
#[derive(Clone, Debug, Default)]
pub struct EdgeList {
    /// Number of nodes.
    pub n: u32,
    /// Directed edges `(tail, head)`.
    pub edges: Vec<(u32, u32)>,
    /// Longitudes, 1e-7 degrees.
    pub lon: Vec<i32>,
    /// Latitudes, 1e-7 degrees.
    pub lat: Vec<i32>,
}

impl EdgeList {
    /// Converts to a CSR graph.
    pub fn into_graph(self) -> Graph<'static> {
        Graph::from_edges(self.n as usize, &self.edges, self.lon, self.lat)
            .expect("generated graph is valid")
            .0
    }

    fn connect(&mut self, rng: &mut Rng, u: u32, v: u32, oneway_prob: f64) {
        if rng.chance(oneway_prob) {
            if rng.chance(0.5) {
                self.edges.push((u, v))
            } else {
                self.edges.push((v, u))
            }
        } else {
            self.edges.push((u, v));
            self.edges.push((v, u));
        }
    }

    /// `w × h` grid; each grid link is kept with probability `keep`, and is
    /// one-way (random direction) with probability `oneway_prob`.
    pub fn grid(rng: &mut Rng, w: u32, h: u32, keep: f64, oneway_prob: f64) -> Self {
        let mut g = EdgeList {
            n: w * h,
            ..Default::default()
        };
        for y in 0..h {
            for x in 0..w {
                g.lon.push(x as i32 * 1000 + rng.below_u32(100) as i32);
                g.lat.push(y as i32 * 1000 + rng.below_u32(100) as i32);
            }
        }
        for y in 0..h {
            for x in 0..w {
                let i = y * w + x;
                if x + 1 < w && rng.chance(keep) {
                    g.connect(rng, i, i + 1, oneway_prob);
                }
                if y + 1 < h && rng.chance(keep) {
                    g.connect(rng, i, i + w, oneway_prob);
                }
            }
        }
        g
    }

    /// `n` random points, each linked to its `k` nearest neighbours
    /// (quadratic, for test sizes only). Planar-ish, like road networks.
    pub fn geometric(rng: &mut Rng, n: u32, k: usize, oneway_prob: f64) -> Self {
        let mut g = EdgeList {
            n,
            ..Default::default()
        };
        for _ in 0..n {
            g.lon.push(rng.below_u32(1_000_000) as i32);
            g.lat.push(rng.below_u32(1_000_000) as i32);
        }
        let mut cand: Vec<(i64, u32)> = Vec::with_capacity(n as usize);
        for u in 0..n {
            cand.clear();
            for v in 0..n {
                if v != u {
                    let dx = (g.lon[u as usize] - g.lon[v as usize]) as i64;
                    let dy = (g.lat[u as usize] - g.lat[v as usize]) as i64;
                    cand.push((dx * dx + dy * dy, v));
                }
            }
            let k = k.min(cand.len());
            if k > 0 {
                cand.select_nth_unstable(k - 1);
                cand[..k].sort_unstable();
                for &(_, v) in &cand[..k] {
                    if u < v {
                        g.connect(rng, u, v, oneway_prob);
                    } else {
                        // Link from the other side too; duplicates are fine (parallel edges).
                        g.connect(rng, v, u, oneway_prob);
                    }
                }
            }
        }
        g
    }

    /// `m` uniformly random directed edges over `n` nodes (dense, not
    /// planar: stresses separators and fill-in). May contain loops.
    pub fn random(rng: &mut Rng, n: u32, m: usize) -> Self {
        let mut g = EdgeList {
            n,
            ..Default::default()
        };
        for _ in 0..n {
            g.lon.push(rng.below_u32(1_000_000) as i32);
            g.lat.push(rng.below_u32(1_000_000) as i32);
        }
        if n > 0 {
            for _ in 0..m {
                g.edges.push((rng.below_u32(n), rng.below_u32(n)));
            }
        }
        g
    }

    /// Adds `parallel` copies of random existing edges and `loops`
    /// self-loops.
    pub fn add_noise(&mut self, rng: &mut Rng, parallel: usize, loops: usize) {
        for _ in 0..parallel {
            if !self.edges.is_empty() {
                let e = self.edges[rng.below(self.edges.len() as u64) as usize];
                self.edges.push(e);
            }
        }
        for _ in 0..loops {
            if self.n > 0 {
                let u = rng.below_u32(self.n);
                self.edges.push((u, u));
            }
        }
    }

    /// Disjoint union; coordinates are kept as they are (parts overlap in
    /// space, which the dissection must handle by splitting components).
    pub fn union(parts: Vec<EdgeList>) -> Self {
        let mut g = EdgeList::default();
        for p in parts {
            let off = g.n;
            g.edges
                .extend(p.edges.iter().map(|&(u, v)| (u + off, v + off)));
            g.lon.extend(p.lon);
            g.lat.extend(p.lat);
            g.n += p.n;
        }
        g
    }
}

/// A random metric for `m` edges: weights in `1..=max`, 0 with probability
/// `zero_prob`, [`INF`] (absent) with probability `inf_prob`.
pub fn random_metric(rng: &mut Rng, m: usize, max: u32, zero_prob: f64, inf_prob: f64) -> Vec<u32> {
    (0..m)
        .map(|_| {
            if rng.chance(inf_prob) {
                INF
            } else if rng.chance(zero_prob) {
                0
            } else {
                1 + rng.below_u32(max)
            }
        })
        .collect()
}
