//! Turn restrictions: the routes of a pack against Dijkstra on directed edges
//! that follows the restrictions ([`TurnOracle`]), on synthetic networks and on
//! the packs of `$OSM_NG_ROUTING_DATA` (skipped, visibly, when absent).

use cch_build::cch::flat::{Container, Writer};
use cch_build::cch::pack::{MAGIC, Pack};
use cch_build::cch::route::{Endpoint, Kind, Router, part};
use cch_build::cch::{Graph, INF};
use cch_build::rng::Rng;
use cch_build::synth;
use cch_build::turn_oracle::{TurnOracle, UTurns};
use cch_build::turns::{self, EVASION_LIMIT, Restriction, Turned};
use std::borrow::Cow;
use std::collections::HashSet;
use std::path::Path;

/// A position on an edge.
type Place = (u32, f64);

/// The cost of the car's route and its directed edges, the first and the last
/// included: which way these two were taken is not told, so all the paths that cost
/// that much.
fn route(router: &mut Router, s: Place, t: Place) -> Option<(u64, Vec<Vec<u32>>)> {
    for (slot, (edge, frac)) in [s, t].into_iter().enumerate() {
        let mut e = Endpoint::default();
        let r = router.pack.points(edge);
        (e.frac, e.snap.edge) = (frac, edge);
        // The middle of the edge, for the polyline only.
        e.snap.seg = r.start + (r.end - r.start) / 2 - 1;
        router.endpoints[slot] = Some(e);
    }
    let r = router.route(0, true).expect("route");
    let pack = &router.pack;
    let w = pack.weights(0);
    let weight = |d: u32| {
        let a = pack.arcs(0, d / 2, d as usize % 2);
        a.first().map_or(u32::MAX, |&a| w[a as usize])
    };
    if r.kind == Kind::None {
        return None;
    }
    if r.kind == Kind::Direct {
        let d = 2 * s.0 + u32::from(t.1 < s.1);
        return Some((u64::from(r.cost), vec![vec![d]]));
    }
    let middle: Vec<u32> = router
        .path(r.arcs)
        .iter()
        .map(|&a| pack.edge_of_arc(0, a))
        .collect();
    let mut paths = Vec::new();
    let inside: u64 = middle.iter().map(|&d| u64::from(weight(d))).sum();
    let tail = |d: u32| pack.edge_ends[d as usize / 2][d as usize % 2];
    let head = |d: u32| tail(d ^ 1);
    for first in [2 * s.0, 2 * s.0 + 1] {
        for last in [2 * t.0, 2 * t.0 + 1] {
            let left = if first % 2 == 0 { 1.0 - s.1 } else { s.1 };
            let done = if last % 2 == 0 { t.1 } else { 1.0 - t.1 };
            let (a, b) = (part(weight(first), left), part(weight(last), done));
            if a == u32::MAX || b == u32::MAX {
                continue;
            }
            let path = [&[first], &middle[..], &[last]].concat();
            let follows = path.windows(2).all(|p| head(p[0]) == tail(p[1]));
            if follows && inside + u64::from(a) + u64::from(b) == u64::from(r.cost) {
                paths.push(path);
            }
        }
    }
    assert!(!paths.is_empty(), "{s:?} to {t:?} does not add up");
    Some((u64::from(r.cost), paths))
}

#[derive(Default, Debug)]
struct Tally {
    routes: usize,
    none: usize,
    /// Routes that break a restriction without them.
    breaking: usize,
    /// Routes dearer than without the forbidden U-turns.
    dearer: usize,
    /// Routes cheaper than with no U-turn but at dead ends.
    with_u_turn: usize,
}

/// Compares `count` routes with the oracle, half of them near a restriction.
#[allow(clippy::too_many_arguments)]
fn check(
    name: &str,
    pack: &Pack,
    router: &mut Router,
    restrictions: &[Restriction],
    u_turns: &HashSet<u32>,
    count: usize,
    rng: &mut Rng,
    tally: &mut Tally,
) {
    let exact = TurnOracle::new(pack, "car", restrictions, UTurns::Except(u_turns));
    let dead_ends = TurnOracle::new(pack, "car", restrictions, UTurns::DeadEnds);
    let nothing = HashSet::new();
    let any = TurnOracle::new(pack, "car", restrictions, UTurns::Except(&nothing));
    let free = TurnOracle::new(pack, "car", &[], UTurns::Except(&nothing));
    let open = exact.open();
    let real = pack.edge_count() > 10_000;
    if open.is_empty() {
        return;
    }
    for i in 0..count {
        let pick = |rng: &mut Rng| open[rng.below_u32(open.len() as u32) as usize];
        let (mut s, mut t) = (pick(rng), pick(rng));
        if i % 2 == 0 && !restrictions.is_empty() {
            // Next to a restriction: from one of its edges, or one before, to one of its
            // edges or one after, or far.
            let r = &restrictions[rng.below_u32(restrictions.len() as u32) as usize];
            let edges = &r.edges;
            s = edges[rng.below_u32(edges.len() as u32 - 1) as usize];
            let after = exact.after(edges[edges.len() - 2]);
            match rng.below_u32(4) {
                0 => t = edges[edges.len() - 1],
                1 => t = after[rng.below_u32(after.len() as u32) as usize],
                2 => (s, t) = (pick(rng), edges[edges.len() - 1]),
                _ => (),
            }
        }
        // A real pack only snaps to roads joined both ways.
        if real
            && [s, t]
                .iter()
                .any(|d| pack.edge_mask[*d as usize / 2] & 1 == 0)
        {
            continue;
        }
        let place = |d: u32, rng: &mut Rng| (d / 2, f64::from(rng.below_u32(1001)) / 1000.0);
        let (s, t) = (place(s, rng), place(t, rng));
        let expected = exact.cost(s, t);
        let found = route(router, s, t);
        assert_eq!(
            found.as_ref().map(|f| f.0),
            expected,
            "{name}: from {s:?} to {t:?}: {found:?}"
        );
        let strict = dead_ends.cost(s, t);
        let Some((cost, paths)) = found else {
            assert_eq!(strict, None);
            tally.none += 1;
            continue;
        };
        assert!(
            paths.iter().any(|p| exact.is_allowed(p)),
            "{name}: {s:?} to {t:?}: {paths:?}"
        );
        assert!(strict.is_none_or(|x| cost <= x));
        tally.routes += 1;
        tally.with_u_turn += usize::from(strict != Some(cost));
        tally.dearer += usize::from(any.cost(s, t) != Some(cost));
        tally.breaking += usize::from(free.cost(s, t) != Some(cost));
    }
}

/// Both groups of the synthetic packs where the car is alone.
const GROUPS: [&[u32]; 2] = [&synth::GROUPS, &[0, 1, 2, 1, 0]];

/// The section `name` of a pack changed by `change` (`false`: left out).
fn altered(bytes: &[u8], name: &str, change: impl Fn(&mut Vec<u32>) -> bool) -> Vec<u8> {
    let version = u32::from_le_bytes(bytes[8..12].try_into().unwrap());
    let c = Container::parse(bytes, MAGIC, version).unwrap();
    let mut w = Writer::new(MAGIC, version);
    for s in c.sections() {
        if s.name != name {
            w.raw(s.name, s.dtype, s.count, s.bytes);
            continue;
        }
        let words = s.bytes.as_chunks::<4>().0.iter();
        let mut words: Vec<u32> = words.map(|&b| u32::from_le_bytes(b)).collect();
        if change(&mut words) {
            w.u32s(name, &words);
        }
    }
    w.finish()
}

/// The copies of the pack of the restrictions in it.
fn copies_again(pack: &Pack, restrictions: &[Restriction], threads: usize) -> Turned {
    let w = pack.graph.attr("car").unwrap();
    turns::copies(
        &pack.graph,
        &pack.arc_edge,
        w,
        restrictions,
        EVASION_LIMIT,
        threads,
    )
    .expect("copies")
}

#[test]
fn synthetic_routes_equal_the_oracle() {
    let mut tally = Tally::default();
    for seed in 0..300u64 {
        let mut rng = Rng::new(1000 + seed);
        let n = 8 + rng.below_u32(60);
        let count = 1 + rng.below_u32(n) as usize;
        let groups = GROUPS[seed as usize % 2];
        let s = synth::pack_restricted(&mut rng, n, 1000.0, false, groups, count);
        let pack = Pack::from_bytes(&s.bytes).unwrap();
        let mut router = Router::new(Pack::from_bytes(&s.bytes).unwrap());
        router.customize(0).unwrap();
        let u_turns: HashSet<u32> = s.turned.u_turns.iter().copied().collect();
        check(
            &format!("seed {seed}"),
            &pack,
            &mut router,
            &s.restrictions,
            &u_turns,
            60,
            &mut rng,
            &mut tally,
        );
    }
    println!("synthetic: {tally:?}");
    // The networks do test something.
    assert!(tally.routes > 10_000 && tally.none > 0);
    assert!(tally.breaking > tally.routes / 20 && tally.dearer > 50);
}

#[test]
fn the_same_with_any_number_of_threads() {
    for seed in 0..40u64 {
        let mut rng = Rng::new(3000 + seed);
        let s = synth::pack_restricted(&mut rng, 120, 1000.0, false, &synth::GROUPS, 60);
        let pack = Pack::from_bytes(&s.bytes).unwrap();
        let restrictions = turns::read_restrictions(&pack.restrictions).unwrap();
        assert_eq!(restrictions, s.restrictions);
        for threads in [1, 2, 4] {
            assert_eq!(copies_again(&pack, &restrictions, threads), s.turned);
        }
        // The other group is that of the same pack without restrictions.
        let mut rng = Rng::new(3000 + seed);
        let free = synth::pack_restricted(&mut rng, 120, 1000.0, false, &synth::GROUPS, 0);
        let c = |b| {
            Container::parse(b, MAGIC, cch_build::cch::pack::VERSION)
                .unwrap()
                .get("cch:1")
                .unwrap()
                .bytes
                .to_vec()
        };
        assert_eq!(c(&s.bytes), c(&free.bytes));
    }
}

/// A road network by its edges `(u, v, time along, time against)` ([`INF`]: closed),
/// with the costs of paths from the start of an edge to the end of another.
fn small(edges: &[(u32, u32, u32, u32)], restrictions: &[(bool, &[u32])], limit: u32) -> Small {
    let n = edges.iter().map(|e| e.0.max(e.1)).max().unwrap() + 1;
    let mut arcs = Vec::new();
    for (e, &(u, v, along, against)) in edges.iter().enumerate() {
        for (r, u, v, w) in [(0, u, v, along), (1, v, u, against)] {
            if w != INF {
                arcs.push((u, 2 * e as u32 + r, v, w));
            }
        }
    }
    arcs.sort_unstable();
    let first_out = (0..=n).map(|u| arcs.iter().filter(|a| a.0 < u).count() as u32);
    let g = Graph {
        first_out: Cow::Owned(first_out.collect()),
        head: Cow::Owned(arcs.iter().map(|a| a.2).collect()),
        lon: Cow::Owned(vec![0; n as usize]),
        lat: Cow::Owned(vec![0; n as usize]),
        attrs: Vec::new(),
    };
    let arc_edge: Vec<u32> = arcs.iter().map(|a| a.1).collect();
    let w: Vec<u32> = arcs.iter().map(|a| a.3).collect();
    let restrictions: Vec<Restriction> = restrictions
        .iter()
        .map(|&(only, edges)| Restriction {
            only,
            edges: edges.to_vec(),
        })
        .collect();
    let turned = turns::copies(&g, &arc_edge, &w, &restrictions, limit, 1).expect("copies");
    Small {
        g,
        arc_edge,
        w,
        turned,
    }
}

struct Small {
    g: Graph<'static>,
    arc_edge: Vec<u32>,
    w: Vec<u32>,
    turned: Turned,
}

impl Small {
    /// The cheapest path from directed edge `s` (whose cost does not count) to `t`.
    fn cost(&self, s: u32, t: u32) -> Option<u32> {
        let copies = self.turned.graph(&self.g, &self.arc_edge, &self.w).unwrap();
        let (g, w) = (&copies.graph, copies.weights(&self.w));
        let mut dist = vec![INF; g.edge_count()];
        for &a in copies.arcs(s / 2, s as usize % 2) {
            dist[a as usize] = 0;
        }
        // Until nothing changes, arc after arc.
        loop {
            let before = dist.clone();
            for a in 0..g.edge_count() {
                if dist[a] == INF {
                    continue;
                }
                for b in g.out_edges(g.head[a]) {
                    dist[b] = dist[b].min(dist[a] + w[b]);
                }
            }
            if dist == before {
                break;
            }
        }
        let to = copies.arcs(t / 2, t as usize % 2).iter();
        to.map(|&a| dist[a as usize]).min().filter(|&d| d != INF)
    }
}

/// A crossing: edges 0 to 3 from its middle (vertex 0) to the vertices 1 to 4, two ways,
/// each going on to a dead end, vertices 5 to 8 (edges 4 to 7).
fn crossing(more: &[(u32, u32, u32, u32)]) -> Vec<(u32, u32, u32, u32)> {
    let arms = (1..5).map(|v| (0, v, 100, 100));
    let ends = (1..5).map(|v| (v, v + 4, 500, 500));
    arms.chain(ends).chain(more.iter().copied()).collect()
}

/// Arriving by arm `i`, leaving by arm `i`.
const IN: [u32; 4] = [1, 3, 5, 7];
const OUT: [u32; 4] = [0, 2, 4, 6];

#[test]
fn a_turn_forbidden_and_its_evasions() {
    let no_turn: (bool, &[u32]) = (false, &[IN[0], OUT[1]]);
    let g = small(&crossing(&[]), &[no_turn], EVASION_LIMIT);
    // By the nearest dead end and back, not turning round in the road.
    assert_eq!(g.cost(IN[0], OUT[1]), Some(100 + 500 + 500 + 100 + 100));
    assert_eq!(g.cost(IN[0], OUT[2]), Some(100));
    assert_eq!(g.cost(IN[2], OUT[1]), Some(100));
    // Turning round is only forbidden to evade: from another arm, one may still.
    assert_eq!(g.cost(IN[2], OUT[2]), Some(100));
    // Beyond the limit, nothing is searched.
    let g = small(&crossing(&[]), &[no_turn], 0);
    assert_eq!(g.cost(IN[0], OUT[1]), Some(300));
    // Without a restriction, no copy.
    let g = small(&crossing(&[]), &[], EVASION_LIMIT);
    assert_eq!(g.turned, Turned::default());
    assert_eq!(g.cost(IN[0], OUT[1]), Some(100));
}

#[test]
fn only_one_way_on() {
    let g = small(&crossing(&[]), &[(true, &[IN[0], OUT[2]])], EVASION_LIMIT);
    assert_eq!(g.cost(IN[0], OUT[2]), Some(100));
    // To the left and to the right, and back: by the end of the road ahead.
    for arm in [0, 1, 3] {
        assert_eq!(g.cost(IN[0], OUT[arm]), Some(1300), "arm {arm}");
    }
    // Two after the same edges leave the choice, and forbid the rest.
    let both: [(bool, &[u32]); 2] = [(true, &[IN[0], OUT[2]]), (true, &[IN[0], OUT[1]])];
    let g = small(&crossing(&[]), &both, EVASION_LIMIT);
    for arm in [1, 2] {
        assert_eq!(g.cost(IN[0], OUT[arm]), Some(100), "arm {arm}");
    }
    for arm in [0, 3] {
        assert_eq!(g.cost(IN[0], OUT[arm]), Some(1300), "arm {arm}");
    }
    // One of them also forbidden: only the other is left.
    let less = [both[0], both[1], (false, &[IN[0], OUT[1]][..])];
    let g = small(&crossing(&[]), &less, EVASION_LIMIT);
    assert_eq!(g.cost(IN[0], OUT[2]), Some(100));
    assert_eq!(g.cost(IN[0], OUT[1]), Some(1300));
}

#[test]
fn by_a_way_between() {
    // Two parallel roads 0-1-2 and 3-4-5 joined by 1-4 (edge 4): no turning round
    // through the link from 0-1 to 4-3.
    let edges = [
        (0, 1, 100, 100),
        (1, 2, 100, 100),
        (3, 4, 100, 100),
        (4, 5, 100, 100),
        (1, 4, 10, 10),
    ];
    let g = small(&edges, &[(false, &[0, 8, 5])], EVASION_LIMIT);
    // By the end of the road on the other side.
    assert_eq!(g.cost(0, 5), Some(10 + 100 + 100 + 100));
    assert_eq!(g.cost(0, 6), Some(110));
    // From the middle of the link, or into it from the other side, nothing forbids it.
    assert_eq!(g.cost(8, 5), Some(100));
    assert_eq!(g.cost(3, 5), Some(110));
}

#[test]
fn an_evasion_before_the_way_between() {
    // As above, but 1-2 goes on far: a car could drive on, turn round there and enter
    // the link from the other side, for 2 x 100 more.
    let edges = [
        (0, 1, 100, 100),
        (1, 2, 100, 100),
        (3, 4, 100, 100),
        (4, 5, 4000, 4000),
        (1, 4, 10, 10),
        (2, 6, 4000, 4000),
        (2, 7, 4000, 4000),
    ];
    let g = small(&edges, &[(false, &[0, 8, 5])], EVASION_LIMIT);
    assert!(g.turned.u_turns.contains(&2), "{:?}", g.turned.u_turns);
    let cost = g.cost(0, 5).unwrap();
    assert!(cost >= 8000, "{cost}");
}

#[test]
fn loops_parallel_edges_and_one_ways() {
    // A loop at the crossing (edge 8), and a second road to arm 1 (edge 9), one way.
    let more = [(0, 0, 300, 300), (0, 2, 150, INF)];
    let g = small(
        &crossing(&more),
        &[(false, &[IN[0], OUT[1]])],
        EVASION_LIMIT,
    );
    // Round the loop is no U-turn, nor is the other road.
    assert_eq!(g.cost(IN[0], OUT[1]), Some(400));
    assert_eq!(g.cost(IN[0], 18), Some(150));
    // Not into the loop, one way round, then.
    let g = small(
        &crossing(&more),
        &[(false, &[IN[0], OUT[1]]), (false, &[IN[0], 16])],
        EVASION_LIMIT,
    );
    // The shortest way into it is out by the second road and back by the first.
    assert_eq!(g.cost(IN[0], 16), Some(150 + 100 + 300));
    assert_eq!(g.cost(IN[0], 17), Some(300));
    // From one arm to another by the loop alone: a loop inside a sequence.
    let g = small(
        &crossing(&more),
        &[(false, &[IN[0], 16, OUT[1]]), (false, &[IN[0], 17, OUT[1]])],
        EVASION_LIMIT,
    );
    assert_eq!(g.cost(IN[0], OUT[1]), Some(100));
    assert_eq!(g.cost(IN[0], 16), Some(300));
}

#[test]
fn a_dead_end_lets_out_unless_forbidden() {
    // An arm whose only way on is forbidden becomes a dead end.
    let edges = [(0, 1, 100, 100), (1, 2, 100, 100), (2, 3, 100, 100)];
    let g = small(&edges, &[(false, &[0, 2])], EVASION_LIMIT);
    assert_eq!(g.cost(0, 1), Some(100));
    assert_eq!(g.cost(0, 2), None);
    let g = small(&edges, &[(false, &[0, 2]), (false, &[0, 1])], EVASION_LIMIT);
    assert_eq!(g.cost(0, 1), None);
}

#[test]
fn damaged_copies_are_refused() {
    let mut rng = Rng::new(77);
    let s = synth::pack_restricted(&mut rng, 80, 1000.0, false, &synth::GROUPS, 30);
    let n = 80;
    assert!(!s.turned.copy_of.is_empty());
    let refused = |bytes: &[u8]| Pack::from_bytes(bytes).err().map(|e| format!("{e:?}"));
    assert_eq!(refused(&s.bytes), None);
    let bad = |name: &str, what: &str, change: &dyn Fn(&mut Vec<u32>) -> bool| {
        let e = refused(&altered(&s.bytes, name, change));
        assert!(e.is_some(), "{name}: {what}");
    };
    for name in ["copy_of:0", "copy_arcs:0"] {
        bad(name, "left out", &|_| false);
        bad(name, "one less", &|w| w.pop().is_some());
        bad(name, "one more", &|w| {
            w.push(0);
            true
        });
    }
    bad("copy_of:0", "no such vertex", &|w| {
        w[0] = n;
        true
    });
    bad("copy_of:0", "another vertex", &|w| {
        w[0] = (w[0] + 1) % n;
        true
    });
    bad("copy_arcs:0", "an arc less", &|w| {
        w.truncate(w.len() - 3);
        true
    });
    bad("copy_arcs:0", "a vertex past the end", &|w| {
        w[1] = u32::MAX;
        true
    });
    bad("copy_arcs:0", "a direction past the end", &|w| {
        let i = w.len() - 3;
        w[i] = u32::MAX - 1;
        true
    });
    // Any bit of any word: an error, or a pack that still routes.
    for _ in 0..3000 {
        let name = ["copy_of:0", "copy_arcs:0"][rng.below_u32(2) as usize];
        let (at, bit) = (rng.next_u64(), rng.below_u32(32));
        let bytes = altered(&s.bytes, name, |w| {
            let i = at as usize % w.len();
            w[i] ^= 1 << bit;
            true
        });
        if let Ok(pack) = Pack::from_bytes(&bytes) {
            let mut router = Router::new(pack);
            router.customize(0).unwrap();
            for _ in 0..5 {
                let e = |rng: &mut Rng| rng.below_u32(router.pack.edge_count() as u32);
                let (a, b) = (e(&mut rng), e(&mut rng));
                route(&mut router, (a, 0.5), (b, 0.5));
            }
        }
    }
}

/// Formats 3 and 4 (`u32`/`f32`/`u32` shapes/segments) route identically to v5.
#[test]
fn format_3_routes_as_before() {
    use cch_build::cch::cells::grid_f32;
    use cch_build::cch::flat::Writer;
    use cch_build::cch::pack::{VERSION, VERSION_3, VERSION_4};

    let s = synth::pack(&mut Rng::new(5), 60, 1000.0, false);
    assert_eq!(s.bytes[8..12], VERSION.to_le_bytes());
    let c = Container::parse(&s.bytes, MAGIC, VERSION).unwrap();
    let repack = |ver: u32| {
        let mut w = Writer::new(MAGIC, ver);
        for sec in c.sections() {
            match sec.name {
                "shape_first" => {
                    let v: Vec<u32> = c
                        .u64s("shape_first", None)
                        .unwrap()
                        .iter()
                        .map(|&x| x as u32)
                        .collect();
                    w.u32s("shape_first", &v);
                }
                "shape_xy" => {
                    let v: Vec<f32> = c
                        .i32s("shape_xy", None)
                        .unwrap()
                        .iter()
                        .map(|&x| grid_f32(x as i64))
                        .collect();
                    w.f32s("shape_xy", &v);
                }
                "snap_seg" => {
                    let v: Vec<u32> = c
                        .u64s("snap_seg", None)
                        .unwrap()
                        .iter()
                        .map(|&x| x as u32)
                        .collect();
                    w.u32s("snap_seg", &v);
                }
                _ => {
                    w.raw(sec.name, sec.dtype, sec.count, sec.bytes);
                }
            }
        }
        w.finish()
    };
    let old3 = repack(VERSION_3);
    let old4 = repack(VERSION_4);
    let mut routers = [&s.bytes, &old4, &old3].map(|b| Router::new(Pack::from_bytes(b).unwrap()));
    let open = routers[0].pack.edge_count() as u32;
    let mut rng = Rng::new(6);
    for r in &mut routers {
        r.customize(0).unwrap();
    }
    for _ in 0..200 {
        let (a, b) = (rng.below_u32(open), rng.below_u32(open));
        let [v5, v4, v3] = &mut routers;
        let r5 = route(v5, (a, 0.3), (b, 0.6));
        assert_eq!(r5, route(v4, (a, 0.3), (b, 0.6)));
        assert_eq!(r5, route(v3, (a, 0.3), (b, 0.6)));
    }
}

#[test]
fn real_routes_equal_the_oracle() {
    for name in ["monaco", "liechtenstein", "luxembourg", "paris"] {
        let bytes = std::env::var_os("OSM_NG_ROUTING_DATA")
            .and_then(|dir| std::fs::read(Path::new(&dir).join(format!("{name}.routing"))).ok());
        let Some(bytes) = bytes else {
            println!("SKIPPED {name}: no {name}.routing in $OSM_NG_ROUTING_DATA");
            continue;
        };
        let pack = Pack::from_bytes(&bytes).unwrap();
        let restrictions = turns::read_restrictions(&pack.restrictions).unwrap();
        let turned = copies_again(&pack, &restrictions, 4);
        let copies = pack.copies[0].as_ref();
        assert_eq!(turned.copy_of, copies.map_or(&[][..], |c| &c.copy_of));
        assert_eq!(turned.moved, copies.map_or(&[][..], |c| &c.moved));
        let u_turns: HashSet<u32> = turned.u_turns.iter().copied().collect();
        // The oracle is Dijkstra over the whole region.
        let pairs = if pack.edge_count() > 50_000 {
            400
        } else {
            2000
        };
        let work: Vec<Tally> = std::thread::scope(|s| {
            let jobs: Vec<_> = (0..4)
                .map(|i| {
                    let (bytes, pack, restrictions, u_turns) =
                        (&bytes, &pack, &restrictions, &u_turns);
                    s.spawn(move || {
                        let mut router = Router::new(Pack::from_bytes(bytes).unwrap());
                        router.customize(0).unwrap();
                        let (mut rng, mut tally) = (Rng::new(9000 + i), Tally::default());
                        check(
                            name,
                            pack,
                            &mut router,
                            restrictions,
                            u_turns,
                            pairs / 4,
                            &mut rng,
                            &mut tally,
                        );
                        tally
                    })
                })
                .collect();
            jobs.into_iter().map(|j| j.join().unwrap()).collect()
        });
        let sum = |f: fn(&Tally) -> usize| work.iter().map(f).sum::<usize>();
        println!(
            "{name}: {} restrictions, {:?}; {} routes = the oracle, {} without a route; \
             {} would break a restriction, {} be cheaper turning round, {} turn round \
             elsewhere than at a dead end",
            restrictions.len(),
            turned.stats,
            sum(|t| t.routes),
            sum(|t| t.none),
            sum(|t| t.breaking),
            sum(|t| t.dearer),
            sum(|t| t.with_u_turn),
        );
    }
}
