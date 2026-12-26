//! The alternatives of a route (`cch::alt`), each checked apart from the search that
//! found it: a path of the graph, allowed by the turn restrictions, whose cost adds up,
//! within the limits, and without a detour by Dijkstra. On synthetic networks and
//! on the packs of `$OSM_NG_ROUTING_DATA` (skipped, visibly, when absent). That the
//! cells give the same ones is in `cells.rs`.

use cch_build::cch::alt::{LIMITS, MAX};
use cch_build::cch::pack::Pack;
use cch_build::cch::route::{Endpoint, Kind, Route, Router, part};
use cch_build::cch::{Graph, INF};
use cch_build::dijkstra::Dijkstra;
use cch_build::oracle::RouteOracle;
use cch_build::rng::Rng;
use cch_build::synth;
use cch_build::turn_oracle::{TurnOracle, UTurns};
use cch_build::turns::{self, EVASION_LIMIT, Restriction};
use std::collections::HashSet;
use std::path::Path;

/// A position on an edge.
type Place = (u32, f64);

fn place(router: &mut Router, places: [Place; 2]) {
    for (slot, (edge, frac)) in places.into_iter().enumerate() {
        let mut e = Endpoint::default();
        let r = router.pack.points(edge);
        (e.frac, e.snap.edge) = (frac, edge);
        // The middle of the edge, for the polyline only.
        e.snap.seg = r.start + (r.end - r.start) / 2 - 1;
        router.endpoints[slot] = Some(e);
    }
}

/// The checks of the routes of a metric.
struct Checker<'p> {
    pack: &'p Pack<'p>,
    k: usize,
    g: usize,
    net: &'p Graph<'p>,
    w: &'p [u32],
    turns: Option<&'p TurnOracle<'p>>,
    dijkstra: Dijkstra,
    /// Stretches of each path checked, at most.
    stretches: usize,
}

/// A path with its first and last edges, as directed edges `2 e + r`.
struct Whole {
    /// Where the first edge is left.
    start: u32,
    /// The arcs between both.
    arcs: Vec<u32>,
    first: u32,
    last: u32,
}

impl<'p> Checker<'p> {
    fn new(
        pack: &'p Pack<'p>,
        k: usize,
        turns: Option<&'p TurnOracle<'p>>,
        stretches: usize,
    ) -> Self {
        let g = pack.metric_group[k];
        let net = pack.group_graph(g);
        Checker {
            pack,
            k,
            g,
            net,
            w: pack.weights(k),
            turns,
            dijkstra: Dijkstra::new(net.node_count()),
            stretches,
        }
    }

    fn tail(&self, a: u32) -> u32 {
        self.net.first_out.partition_point(|&f| f <= a) as u32 - 1
    }

    fn head(&self, a: u32) -> u32 {
        self.net.head[a as usize]
    }

    /// The vertices where the route can leave the edge of its origin (`end` 0) or reach that
    /// of its destination, with the cost and the directed edge.
    fn ends(&self, (e, frac): Place, end: usize) -> Vec<(u32, u64, u32)> {
        let mut out = Vec::new();
        for r in 0..2 {
            for &a in self.pack.arcs(self.g, e, r) {
                let x = if r == end { 1.0 - frac } else { frac };
                let cost = part(self.w[a as usize], x);
                if cost != INF {
                    let v = if end == 0 { self.head(a) } else { self.tail(a) };
                    out.push((v, u64::from(cost), 2 * e + r as u32));
                }
            }
        }
        out
    }

    /// The path of `arcs` with its ends: checks that it is one and that its cost adds up.
    fn whole(&self, [s, t]: [Place; 2], r: &Route, arcs: &[u32]) -> Whole {
        for p in arcs.windows(2) {
            assert_eq!(self.head(p[0]), self.tail(p[1]), "a gap in the path");
        }
        let inside: u64 = arcs.iter().map(|&a| u64::from(self.w[a as usize])).sum();
        assert!(inside < u64::from(INF), "a closed arc");
        for (v, a, first) in self.ends(s, 0) {
            for (x, b, last) in self.ends(t, 1) {
                let follows = match arcs {
                    [] => v == x,
                    _ => v == self.tail(arcs[0]) && x == self.head(arcs[arcs.len() - 1]),
                };
                if follows && a + inside + b == u64::from(r.cost) {
                    let arcs = arcs.to_vec();
                    let start = v;
                    return Whole {
                        start,
                        arcs,
                        first,
                        last,
                    };
                }
            }
        }
        panic!(
            "the cost {} does not add up: {inside} between the ends",
            r.cost
        );
    }

    /// The cost of a path: at its start, per arc, at its end.
    fn costs(&self, [s, t]: [Place; 2], p: &Whole) -> Vec<u64> {
        let end = |place, end, d| {
            let ends = self.ends(place, end);
            ends.iter().find(|x| x.2 == d).expect("end").1
        };
        let inside = p.arcs.iter().map(|&a| u64::from(self.w[a as usize]));
        let start = std::iter::once(end(s, 0, p.first));
        start
            .chain(inside)
            .chain(std::iter::once(end(t, 1, p.last)))
            .collect()
    }

    fn road(&self, a: u32) -> u32 {
        self.pack.edge_of_arc(self.g, a) / 2
    }

    /// The cost of what `p` shares with `other`.
    fn shared(&self, places: [Place; 2], p: &Whole, other: &Whole) -> u64 {
        let costs = self.costs(places, p);
        let roads: HashSet<u32> = other.arcs.iter().map(|&a| self.road(a)).collect();
        let n = costs.len();
        let mut sum = 0;
        for (i, c) in costs.into_iter().enumerate() {
            let same = if i == 0 {
                p.first == other.first
            } else if i == n - 1 {
                p.last == other.last
            } else {
                roads.contains(&self.road(p.arcs[i - 1]))
            };
            sum += if same { c } else { 0 };
        }
        sum
    }

    /// Whether the longest stretches of `p` that cost at most `most` are shortest
    /// paths; one in some when there are many.
    fn no_detour(&mut self, places: [Place; 2], p: &Whole, most: u64) {
        let costs = self.costs(places, p);
        // Point i is before piece i: 0 is the origin, the last the destination.
        let points = costs.len() + 1;
        let step = points.div_ceil(self.stretches).max(1);
        for i in (0..points).step_by(step) {
            let (mut j, mut cost) = (i, 0);
            while j < costs.len() && cost + costs[j] <= most {
                cost += costs[j];
                j += 1;
            }
            if j == i {
                continue;
            }
            let vertex = |i: usize| match i {
                1 => p.start,
                i => self.head(p.arcs[i - 2]),
            };
            let pairs = |ends: Vec<(u32, u64, u32)>| ends.into_iter().map(|e| (e.0, e.1)).collect();
            let from: Vec<(u32, u64)> = match i {
                0 => pairs(self.ends(places[0], 0)),
                i => vec![(vertex(i), 0)],
            };
            let to: Vec<(u32, u64)> = if j == costs.len() {
                pairs(self.ends(places[1], 1))
            } else {
                vec![(vertex(j), 0)]
            };
            let ends: Vec<u32> = to.iter().map(|x| x.0).collect();
            self.dijkstra.run_multi(self.net, self.w, &from, &ends);
            let least = to
                .iter()
                .filter_map(|&(v, c)| Some(self.dijkstra.raw(v)? + c));
            assert_eq!(least.min(), Some(cost), "a detour from point {i} to {j}");
        }
    }

    /// Checks the alternatives of `router` between two places.
    fn check(&mut self, name: &str, router: &mut Router, places: [Place; 2], tally: &mut Tally) {
        place(router, places);
        let k = self.k;
        let route = router.route(k, true).unwrap();
        let (points, arcs) = (route.points, route.arcs);
        let line = router.polyline()[..2 * points as usize].to_vec();
        let path = router.path(arcs).to_vec();
        let n = router.alternatives(k, MAX).unwrap();
        // The polyline of the route is still there, and the route the same.
        assert_eq!(router.polyline()[..line.len()], line);
        tally.routes += 1;
        if route.kind != Kind::Graph {
            assert_eq!(n, 0, "{name}: an alternative to {:?}", route.kind);
            return;
        }
        let best =
            RouteOracle::new(self.pack).cost(self.pack, self.g, self.w, places[0], places[1]);
        assert_eq!(best, Some(u64::from(route.cost)));
        let share = |x: f64| (f64::from(route.cost) * x) as u64;
        let mut kept = vec![self.whole(places, &route, &path)];
        tally.found[n] += 1;
        for i in 0..n {
            let r = router.alternative(i).unwrap();
            let arcs = router.path(r.arcs).to_vec();
            let p = self.whole(places, &r, &arcs);
            assert!(u64::from(r.cost) <= u64::from(route.cost) + share(LIMITS.stretch));
            for (j, other) in kept.iter().enumerate() {
                let shared = self.shared(places, &p, other);
                assert!(
                    shared <= share(LIMITS.shared),
                    "{name}: {shared} of {} shared with {j}",
                    route.cost
                );
                if j == 0 {
                    let rest = |c: u32| (u64::from(c) - shared) as f64;
                    assert!(rest(r.cost) <= rest(route.cost) * (1.0 + LIMITS.detour));
                    assert_eq!(router.alternative_stats().0[i] as u64, shared);
                }
            }
            self.no_detour(places, &p, share(LIMITS.local));
            // No vertex twice.
            let vertices: HashSet<u32> = p.arcs.iter().map(|&a| self.head(a)).collect();
            assert_eq!(vertices.len(), p.arcs.len(), "{name}: twice at a vertex");
            if let Some(turns) = self.turns {
                let directed = p.arcs.iter().map(|&a| self.pack.edge_of_arc(self.g, a));
                let mut all = vec![p.first];
                all.extend(directed);
                all.push(p.last);
                assert!(
                    turns.is_path(&all) && turns.is_allowed(&all),
                    "{name}: {all:?}"
                );
            }
            self.measure(places, &p, &r);
            kept.push(p);
        }
        assert_eq!(router.alternative(n).unwrap().kind, Kind::None);
        assert_eq!(router.route(k, true).unwrap(), route);
        assert_eq!(router.path(arcs), path);
    }

    /// The length and the time of a path.
    fn measure(&self, [s, t]: [Place; 2], p: &Whole, r: &Route) {
        let sum = |of: &dyn Fn(u32) -> u32| {
            let at = |d: u32, (_, frac): Place, end: u32| {
                let x = if d % 2 == end { 1.0 - frac } else { frac };
                u64::from(part(of(d), x))
            };
            let inside = p.arcs.iter().map(|&a| self.pack.edge_of_arc(self.g, a));
            at(p.first, s, 0) + inside.map(|d| u64::from(of(d))).sum::<u64>() + at(p.last, t, 1)
        };
        let length = sum(&|d| self.pack.edge_length[d as usize / 2]);
        assert_eq!(u64::from(r.length_dm), length);
        let w = self.pack.weights(self.pack.time_metric[self.k]);
        let time = sum(&|d| w[self.pack.arcs(self.g, d / 2, d as usize % 2)[0] as usize]);
        assert_eq!(u64::from(r.time), time);
    }
}

#[derive(Default, Debug)]
struct Tally {
    routes: usize,
    /// Routes with 0, 1 and 2 alternatives.
    found: [usize; MAX + 1],
}

/// `count` routes for each metric, between edges of the pack open to it.
fn check_pack(
    name: &str,
    bytes: &[u8],
    restrictions: &[Restriction],
    u_turns: &HashSet<u32>,
    count: usize,
    stretches: usize,
    seed: u64,
) -> Tally {
    let pack = Pack::from_bytes(bytes).unwrap();
    let mut router = Router::new(Pack::from_bytes(bytes).unwrap());
    let car = TurnOracle::new(&pack, "car", restrictions, UTurns::Except(u_turns));
    let (mut rng, mut tally) = (Rng::new(seed), Tally::default());
    for k in 0..pack.metric_count() {
        router.customize(k).unwrap();
        let turns = (k == 0).then_some(&car);
        let mut checker = Checker::new(&pack, k, turns, stretches);
        let open: Vec<u32> = (0..pack.edge_count() as u32)
            .filter(|&e| pack.edge_mask[e as usize] & (1 << k) != 0)
            .collect();
        for _ in 0..if open.is_empty() { 0 } else { count } {
            let places = [0; 2].map(|_| {
                let e = open[rng.below_u32(open.len() as u32) as usize];
                (e, f64::from(rng.below_u32(1001)) / 1000.0)
            });
            checker.check(name, &mut router, places, &mut tally);
        }
    }
    tally
}

#[test]
fn synthetic_alternatives() {
    let mut total = Tally::default();
    for seed in 0..60u64 {
        let mut rng = Rng::new(7000 + seed);
        let n = [20, 60, 200, 600][seed as usize % 4];
        // With and without turn restrictions.
        let count = if seed % 3 == 0 { 0 } else { n as usize / 3 };
        let s = synth::pack_restricted(&mut rng, n, 1000.0, seed % 2 == 1, &synth::GROUPS, count);
        let u_turns = s.turned.u_turns.iter().copied().collect();
        let t = check_pack(
            &format!("seed {seed}"),
            &s.bytes,
            &s.restrictions,
            &u_turns,
            40,
            usize::MAX,
            seed,
        );
        total.routes += t.routes;
        for (a, b) in total.found.iter_mut().zip(t.found) {
            *a += b;
        }
    }
    println!("synthetic: {total:?}");
    assert!(total.found[1] > 200 && total.found[2] > 200, "{total:?}");
}

#[test]
fn real_alternatives() {
    for name in ["monaco", "liechtenstein", "luxembourg", "paris"] {
        let bytes = std::env::var_os("OSM_NG_ROUTING_DATA")
            .and_then(|dir| std::fs::read(Path::new(&dir).join(format!("{name}.routing"))).ok());
        let Some(bytes) = bytes else {
            println!("SKIPPED {name}: no {name}.routing in $OSM_NG_ROUTING_DATA");
            continue;
        };
        let pack = Pack::from_bytes(&bytes).unwrap();
        let restrictions = turns::read_restrictions(&pack.restrictions).unwrap();
        let w = pack.graph.attr("car").unwrap();
        let turned = turns::copies(
            &pack.graph,
            &pack.arc_edge,
            w,
            &restrictions,
            EVASION_LIMIT,
            4,
        )
        .expect("copies");
        let u_turns = turned.u_turns.iter().copied().collect();
        // Dijkstra over the whole region, several times for each route.
        let (count, stretches) = if pack.edge_count() > 50_000 {
            (60, 8)
        } else {
            (200, 20)
        };
        let t = check_pack(name, &bytes, &restrictions, &u_turns, count, stretches, 5);
        println!("{name}: {t:?}");
        assert!(t.found[1] + t.found[2] > t.routes / 4, "{name}: {t:?}");
    }
}
