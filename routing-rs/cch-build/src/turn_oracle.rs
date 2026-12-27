//! The oracle of the turn restrictions: Dijkstra on the directed edges of the road
//! graph, each label holding the restrictions in progress. Written apart
//! from [`crate::turns`]: it knows nothing of sequences forbidden, states or
//! copies.

use crate::turns::Restriction;
use cch::pack::Pack;
use cch::route::part;
use cch::{INF, INVALID};
use std::cmp::Reverse;
use std::collections::{BinaryHeap, HashMap, HashSet};

/// Which U-turns are allowed. In any case one is where there is no other way
/// on, unless a restriction forbids it.
#[derive(Clone, Copy)]
pub enum UTurns<'u> {
    /// All but after these directed edges.
    Except(&'u HashSet<u32>),
    /// None.
    DeadEnds,
}

/// The restrictions followed so far: which, and how many of their edges.
type Followed = Vec<(u32, u32)>;

/// See the module.
pub struct TurnOracle<'p> {
    pack: &'p Pack<'p>,
    /// Weight of each directed edge.
    w: Vec<u32>,
    tail: Vec<u32>,
    head: Vec<u32>,
    out: Vec<Vec<u32>>,
    restrictions: &'p [Restriction],
    /// Directed edge → the restrictions that start with it.
    starting: HashMap<u32, Vec<u32>>,
    u_turns: UTurns<'p>,
}

impl<'p> TurnOracle<'p> {
    /// For the profile `name` of the pack.
    pub fn new(
        pack: &'p Pack<'p>,
        name: &str,
        restrictions: &'p [Restriction],
        u_turns: UTurns<'p>,
    ) -> Self {
        let weights = pack.graph.attr(name).expect("profile");
        let directed = 2 * pack.edge_count();
        let mut w = vec![INF; directed];
        let (mut tail, mut head) = (vec![0; directed], vec![0; directed]);
        let mut out = vec![Vec::new(); pack.graph.node_count()];
        for d in 0..directed {
            let [u, v] = pack.edge_ends[d / 2];
            (tail[d], head[d]) = if d % 2 == 0 { (u, v) } else { (v, u) };
            let a = pack.edge_arcs[d / 2][d % 2];
            if a != INVALID {
                w[d] = weights[a as usize];
            }
            if w[d] != INF {
                out[tail[d] as usize].push(d as u32);
            }
        }
        let mut starting: HashMap<u32, Vec<u32>> = HashMap::new();
        for (i, r) in restrictions.iter().enumerate() {
            starting.entry(r.edges[0]).or_default().push(i as u32);
        }
        TurnOracle {
            pack,
            w,
            tail,
            head,
            out,
            restrictions,
            starting,
            u_turns,
        }
    }

    /// Whether the restrictions followed so far allow `d` next.
    fn obeys(&self, followed: &Followed, d: u32) -> bool {
        // Only the last edge counts, once all the others are followed.
        let last = |&(r, k): &(u32, u32)| {
            let r = &self.restrictions[r as usize];
            (k as usize == r.edges.len() - 1).then_some((r, k as usize))
        };
        followed.iter().filter_map(last).all(|(r, k)| {
            // Several "only" after the same edges leave the choice.
            let too = |(o, _): (&Restriction, usize)| {
                o.only && o.edges[..k] == r.edges[..k] && o.edges[k] == d
            };
            if r.only {
                followed.iter().filter_map(last).any(|x| x.1 == k && too(x))
            } else {
                r.edges[k] != d
            }
        })
    }

    /// The edges allowed after `d`.
    fn allowed(&self, d: u32, followed: &Followed) -> Vec<u32> {
        let out = &self.out[self.head[d as usize] as usize];
        let mut next: Vec<u32> = out
            .iter()
            .copied()
            .filter(|&x| self.obeys(followed, x))
            .collect();
        let forbidden = match self.u_turns {
            UTurns::Except(after) => after.contains(&d),
            UTurns::DeadEnds => true,
        };
        if forbidden && next.iter().any(|&x| x != d ^ 1) {
            next.retain(|&x| x != d ^ 1);
        }
        next
    }

    fn follow(&self, followed: &Followed, d: u32) -> Followed {
        let mut next: Followed = followed
            .iter()
            .filter(|&&(r, k)| {
                let edges = &self.restrictions[r as usize].edges;
                (k as usize) < edges.len() - 1 && edges[k as usize] == d
            })
            .map(|&(r, k)| (r, k + 1))
            .collect();
        next.extend(self.starting.get(&d).into_iter().flatten().map(|&r| (r, 1)));
        next.sort_unstable();
        next
    }

    /// Whether a path of directed edges is allowed: what [`TurnOracle::cost`]
    /// can return.
    pub fn is_allowed(&self, path: &[u32]) -> bool {
        let mut followed = Followed::new();
        path.iter().enumerate().all(|(i, &d)| {
            let ok = self.w[d as usize] != INF
                && (i == 0 || self.allowed(path[i - 1], &followed).contains(&d));
            followed = self.follow(&followed, d);
            ok
        })
    }

    /// The least cost from `s` to `t` (edge, fraction), as
    /// [`crate::oracle::RouteOracle::cost`].
    pub fn cost(&self, s: (u32, f64), t: (u32, f64)) -> Option<u64> {
        let mut ids: HashMap<(u32, Followed), usize> = HashMap::new();
        let mut labels: Vec<((u32, Followed), u64)> = Vec::new();
        let mut heap = BinaryHeap::new();
        let mut best = u64::from(INF);
        let to_target = |d: u32| {
            u64::from(part(
                self.w[d as usize],
                if d.is_multiple_of(2) { t.1 } else { 1.0 - t.1 },
            ))
        };
        let mut reach =
            |heap: &mut BinaryHeap<_>, labels: &mut Vec<_>, d: u32, followed, x: u64| {
                let label = (d, followed);
                let i = *ids.entry(label.clone()).or_insert_with(|| {
                    labels.push((label, u64::MAX));
                    labels.len() - 1
                });
                if x < labels[i].1 {
                    labels[i].1 = x;
                    heap.push(Reverse((x, i)));
                }
            };
        for r in 0..2 {
            let d = 2 * s.0 + r;
            let w = self.w[d as usize];
            if w == INF {
                continue;
            }
            let along = if r == 0 { t.1 - s.1 } else { s.1 - t.1 };
            if s.0 == t.0 && along >= 0.0 {
                best = best.min(u64::from(part(w, along)));
            }
            let left = if r == 0 { 1.0 - s.1 } else { s.1 };
            let followed = self.follow(&Followed::new(), d);
            reach(
                &mut heap,
                &mut labels,
                d,
                followed,
                u64::from(part(w, left)),
            );
        }
        while let Some(Reverse((x, i))) = heap.pop() {
            if x > labels[i].1 {
                continue;
            }
            if x >= best {
                break;
            }
            let (d, followed) = labels[i].0.clone();
            for next in self.allowed(d, &followed) {
                if next / 2 == t.0 {
                    best = best.min(x + to_target(next));
                }
                let y = x + u64::from(self.w[next as usize]);
                reach(
                    &mut heap,
                    &mut labels,
                    next,
                    self.follow(&followed, next),
                    y,
                );
            }
        }
        (best < u64::from(INF)).then_some(best)
    }

    /// The directed edges that leave the end of `d`.
    pub fn after(&self, d: u32) -> &[u32] {
        &self.out[self.head[d as usize] as usize]
    }

    /// The directed edges the vehicle can use.
    pub fn open(&self) -> Vec<u32> {
        (0..self.w.len() as u32)
            .filter(|&d| self.w[d as usize] != INF)
            .collect()
    }

    /// The vertices of the road graph a path of directed edges passes: checks that its
    /// edges follow.
    pub fn is_path(&self, path: &[u32]) -> bool {
        path.windows(2)
            .all(|p| self.head[p[0] as usize] == self.tail[p[1] as usize])
    }

    /// The pack.
    pub fn pack(&self) -> &Pack<'p> {
        self.pack
    }
}
