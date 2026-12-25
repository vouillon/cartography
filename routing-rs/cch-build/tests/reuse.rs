//! Orders made from the partition of the previous build
//! ([`cch_build::reuse`]), on synthetic graphs edited at random.

mod common;

use cch_build::cch::{Cch, Graph, Metric};
use cch_build::cells::choose_cells_keeping;
use cch_build::generate::{EdgeList, random_metric};
use cch_build::group::build_group_reusing;
use cch_build::partition::{GroupPartition, Partition};
use cch_build::reuse::Stats;
use cch_build::rng::Rng;
use cch_build::{OrderConfig, build};
use common::*;

/// A graph whose vertices have ids that edits keep.
#[derive(Clone)]
struct Map {
    list: EdgeList,
    ids: Vec<u64>,
    next_id: u64,
}

impl Map {
    fn new(list: EdgeList) -> Map {
        let ids = (0..list.n as u64).map(|i| 1000 + 7 * i).collect();
        Map {
            next_id: 1000 + 7 * list.n as u64,
            list,
            ids,
        }
    }

    fn graph(&self) -> Graph<'static> {
        self.list.clone().into_graph()
    }

    fn vertex(&mut self, lon: i32, lat: i32) -> u32 {
        self.list.n += 1;
        self.list.lon.push(lon);
        self.list.lat.push(lat);
        self.ids.push(self.next_id);
        self.next_id += 1;
        self.list.n - 1
    }

    fn link(&mut self, u: u32, v: u32) {
        self.list.edges.extend([(u, v), (v, u)]);
    }

    fn at(&self, u: u32) -> (i32, i32) {
        (self.list.lon[u as usize], self.list.lat[u as usize])
    }

    /// Removes the vertices `drop` and renumbers the others, in a random
    /// order if `shuffle` (a build numbers its vertices anew).
    fn renumber(&mut self, rng: &mut Rng, drop: &[bool], shuffle: bool) {
        let mut left: Vec<u32> = (0..self.list.n).filter(|&u| !drop[u as usize]).collect();
        if shuffle {
            for i in (1..left.len()).rev() {
                left.swap(i, rng.below_u32(i as u32 + 1) as usize);
            }
        }
        let mut to = vec![u32::MAX; self.list.n as usize];
        for (i, &u) in left.iter().enumerate() {
            to[u as usize] = i as u32;
        }
        let pick = |a: &[i32]| left.iter().map(|&u| a[u as usize]).collect();
        self.list.lon = pick(&self.list.lon);
        self.list.lat = pick(&self.list.lat);
        self.ids = left.iter().map(|&u| self.ids[u as usize]).collect();
        self.list.n = left.len() as u32;
        self.list.edges.retain_mut(|e| {
            *e = (to[e.0 as usize], to[e.1 as usize]);
            e.0 != u32::MAX && e.1 != u32::MAX
        });
    }

    /// `k` random edits: deleted edges and vertices, vertices inserted in an
    /// edge, moved ones, dead ends, shortcuts, new blocks and islands.
    fn edit(&mut self, rng: &mut Rng, k: u32) {
        for _ in 0..k {
            let n = self.list.n;
            if n < 2 {
                self.vertex(rng.below_u32(1000) as i32, 0);
                continue;
            }
            let (u, v) = (rng.below_u32(n), rng.below_u32(n));
            let (x, y) = self.at(u);
            match rng.below_u32(9) {
                0 if !self.list.edges.is_empty() => {
                    let e = rng.below(self.list.edges.len() as u64) as usize;
                    self.list.edges.swap_remove(e);
                }
                1 => {
                    let drop: Vec<bool> = (0..n).map(|w| w == u).collect();
                    self.renumber(rng, &drop, false);
                }
                2 | 3 if !self.list.edges.is_empty() => {
                    let e = rng.below(self.list.edges.len() as u64) as usize;
                    let (a, b) = self.list.edges.swap_remove(e);
                    self.list.edges.retain(|&f| f != (b, a));
                    let ((ax, ay), (bx, by)) = (self.at(a), self.at(b));
                    let w = self.vertex((ax + bx) / 2, (ay + by) / 2);
                    self.link(a, w);
                    self.link(w, b);
                }
                4 => {
                    self.list.lon[u as usize] += rng.below_u32(4000) as i32 - 2000;
                    self.list.lat[u as usize] += rng.below_u32(4000) as i32 - 2000;
                }
                5 => {
                    let mut last = u;
                    for i in 1..2 + rng.below_u32(4) as i32 {
                        let w = self.vertex(x + 10 * i, y + 10 * i);
                        self.link(last, w);
                        last = w;
                    }
                }
                6 => self.link(u, v),
                7 => {
                    // A block of new streets, linked at up to two places.
                    let first = self.list.n;
                    for i in 0..40 {
                        self.vertex(x + 100 * (i % 8), y + 100 * (i / 8));
                    }
                    for i in 0..40 {
                        if i % 8 < 7 {
                            self.link(first + i, first + i + 1);
                        }
                        if i < 32 {
                            self.link(first + i, first + i + 8);
                        }
                    }
                    for w in [u, v].into_iter().take(rng.below_u32(3) as usize) {
                        self.link(w, first + rng.below_u32(40));
                    }
                }
                _ => {
                    let w = self.vertex(x + 5, y - 5);
                    if rng.chance(0.5) {
                        self.link(w, u);
                    }
                    if rng.chance(0.5) {
                        self.link(w, v);
                    }
                }
            }
        }
        self.renumber(rng, &vec![false; self.list.n as usize], true);
    }
}

fn first(map: &Map, cfg: &OrderConfig) -> (Cch<'static>, GroupPartition) {
    let (cch, _, p, s) = build_group_reusing(&map.graph(), &[], cfg, &map.ids, None).unwrap();
    assert!(s.is_none());
    (cch, reread(p))
}

fn next(
    map: &Map,
    cfg: &OrderConfig,
    prev: &GroupPartition,
) -> (Cch<'static>, GroupPartition, Stats) {
    let (cch, _, p, s) = build_group_reusing(&map.graph(), &[], cfg, &map.ids, Some(prev)).unwrap();
    (cch, reread(p), s.unwrap())
}

/// Through the file, which checks it.
fn reread(p: GroupPartition) -> GroupPartition {
    let file = Partition { groups: vec![p] };
    let back = Partition::from_bytes(&file.to_bytes()).unwrap();
    assert_eq!(back, file);
    back.groups.into_iter().next().unwrap()
}

fn configs() -> [OrderConfig; 3] {
    let cfg = |leaf_size, region_size, threads| OrderConfig {
        leaf_size,
        region_size,
        threads,
        ..OrderConfig::default()
    };
    // The last one in two levels, down to the subtrees ordered again.
    [cfg(32, 0, 1), cfg(4, 0, 1), cfg(8, 150, 1)]
}

/// Two towns apart (two components), and islets.
fn towns(rng: &mut Rng) -> Map {
    let (w, h) = (6 + rng.below_u32(12), 6 + rng.below_u32(12));
    let mut a = EdgeList::grid(rng, w, h, 0.9, 0.1);
    for (dx, w, h) in [(40_000, 12, 9), (80_000, 2, 3), (90_000, 3, 1)] {
        let b = EdgeList::grid(rng, w, h, 1.0, 0.0);
        let n = a.n;
        a.n += b.n;
        a.edges.extend(b.edges.iter().map(|e| (e.0 + n, e.1 + n)));
        a.lon.extend(b.lon.iter().map(|x| x + dx));
        a.lat.extend(b.lat);
    }
    Map::new(a)
}

#[test]
fn unedited_graphs_give_the_same_topology() {
    for seed in 0..30 {
        let mut rng = Rng::new(seed);
        let map = towns(&mut rng);
        for cfg in configs() {
            let (fresh, _) = build(&map.graph(), &cfg);
            let (a, p) = first(&map, &cfg);
            assert_eq!(a, fresh, "the partition is only written");
            let (b, q, s) = next(&map, &cfg, &p);
            assert_eq!(b, a);
            assert_eq!(q, p);
            assert_eq!((s.new, s.gone, s.raised, s.redone.len()), (0, 0, 0, 0));
        }
    }
}

#[test]
fn edited_graphs_have_right_distances() {
    let mut total = [0usize; 5];
    for seed in 0..60u64 {
        let mut rng = Rng::new(100 + seed);
        let cfg = &configs()[seed as usize % 3];
        let mut map = towns(&mut rng);
        let (_, mut p) = first(&map, cfg);
        for step in 0..8 {
            let edits = 1 + rng.below_u32(12);
            map.edit(&mut rng, edits);
            let g = map.graph();
            let (cch, q, s) = next(&map, cfg, &p);
            cch.validate().unwrap();
            check_tree_invariants(&cch);
            let threads = OrderConfig {
                threads: 4,
                ..cfg.clone()
            };
            let (cch4, q4, _) = next(&map, &threads, &p);
            assert!(cch4 == cch && q4 == q, "seed {seed} step {step}: threads");
            // Nothing is left to do: the next build without edits is the same.
            let (again, q2, _) = next(&map, cfg, &q);
            assert!(again == cch && q2 == q, "seed {seed} step {step}: again");
            let mut metric = Metric::new(&cch);
            let m = g.edge_count();
            for w in [
                random_metric(&mut rng, m, 1000, 0.1, 0.05),
                random_metric(&mut rng, m, 3, 0.3, 0.0),
            ] {
                let pairs = Pairs::Random(60, seed * 10 + step);
                check_metric(&g, &cch, &mut metric, &w, &pairs);
            }
            for (t, x) in total.iter_mut().zip([
                s.joined,
                s.raised_new,
                s.raised - s.raised_new,
                s.lowered,
                s.redone.len(),
            ]) {
                *t += x;
            }
            p = q;
        }
    }
    println!("joined, raised new, raised old, lowered, redone: {total:?}");
    assert!(total.iter().all(|&t| t > 20), "{total:?}");
}

#[test]
fn from_and_to_nothing() {
    let cfg = OrderConfig::default();
    let mut rng = Rng::new(1);
    let none = Map::new(EdgeList::default());
    let map = towns(&mut rng);
    let (cch, p) = first(&none, &cfg);
    assert_eq!(cch.node_count(), 0);
    let (cch, q, s) = next(&map, &cfg, &p);
    assert_eq!(cch, first(&map, &cfg).0);
    assert_eq!(s.new, map.ids.len());
    let (cch, p, s) = next(&none, &cfg, &q);
    assert_eq!((cch.node_count(), s.gone), (0, map.ids.len()));
    assert!(p.tree.is_empty());
}

#[test]
fn the_partition_of_another_map_is_refused() {
    let cfg = OrderConfig::default();
    let mut rng = Rng::new(2);
    let map = towns(&mut rng);
    let (_, p) = first(&map, &cfg);
    let mut other = towns(&mut rng);
    for id in &mut other.ids {
        *id += 1_000_000;
    }
    let e = build_group_reusing(&other.graph(), &[], &cfg, &other.ids, Some(&p)).unwrap_err();
    assert!(e.contains("knows 0 of the"), "{e}");
}

/// Few edits at each of many steps, until a third of the vertices are new:
/// the search space stays near that of a fresh order (without repairs,
/// 1.47 times it at the end).
#[test]
fn the_order_does_not_age() {
    let space = |c: &Cch| cch_build::stats::cch_stats(c).avg_search_arcs;
    let cfg = OrderConfig::default();
    let mut rng = Rng::new(3);
    let mut map = Map::new(EdgeList::grid(&mut rng, 60, 60, 0.85, 0.0));
    let (_, mut p) = first(&map, &cfg);
    let mut ratios = Vec::new();
    for _ in 0..60 {
        for _ in 0..20 {
            // Local edits only: a shortcut across the map is no road.
            let (u, dx) = (rng.below_u32(map.list.n), rng.below_u32(900) as i32);
            let (x, y) = map.at(u);
            let near = (0..map.list.n)
                .filter(|&v| v != u)
                .min_by_key(|&v| {
                    let (a, b) = map.at(v);
                    ((a - x - dx) as i64).pow(2) + ((b - y - 700) as i64).pow(2)
                })
                .unwrap();
            let w = map.vertex(x + dx / 2, y + 350);
            map.link(u, w);
            map.link(w, near);
            let gone = rng.below(map.list.edges.len() as u64) as usize;
            map.list.edges.swap_remove(gone);
        }
        let (cch, q, _) = next(&map, &cfg, &p);
        p = q;
        ratios.push(space(&cch) / space(&build(&map.graph(), &cfg).0));
    }
    let last = ratios[40..].iter().sum::<f64>() / 20.0;
    println!("search space over a fresh one: {ratios:.3?}");
    assert!(last < 1.2, "{last}");
}

#[test]
fn cells_are_kept_until_clearly_out_of_size() {
    let mut rng = Rng::new(4);
    let mut map = Map::new(EdgeList::grid(&mut rng, 40, 40, 0.95, 0.0));
    let cfg = OrderConfig {
        leaf_size: 8,
        ..OrderConfig::default()
    };
    let size = |b: u32, e: u32, s: f64| (e - b) as f64 <= 200.0 * s;
    let (cch, mut p) = first(&map, &cfg);
    p.cells = choose_cells_keeping(&cch.tree, &[], size);
    assert!(p.cells.len() > 5);
    let again = choose_cells_keeping(&cch.tree, &p.cells, size);
    assert_eq!(again, p.cells);
    // Cells a little over the limit, or that would fit two by two, stay.
    for limit in [170.0, 400.0] {
        let size = |b: u32, e: u32, s: f64| (e - b) as f64 <= limit * s;
        assert_ne!(choose_cells_keeping(&cch.tree, &[], size), p.cells);
        assert_eq!(choose_cells_keeping(&cch.tree, &p.cells, size), p.cells);
    }
    let mut same = 0;
    for _ in 0..40 {
        map.edit(&mut rng, 3);
        let (cch, q, _) = next(&map, &cfg, &p);
        let cells = choose_cells_keeping(&cch.tree, &q.cells, size);
        for &(b, e) in &cells {
            let leaf =
                (0..cch.tree.len()).any(|i| cch.tree.own_begin[i] == b && cch.tree.end[i] == e);
            assert!(e - b <= 250 || leaf, "{b}..{e}");
        }
        same += q.cells.iter().filter(|c| cells.contains(c)).count();
        p = q;
        p.cells = cells;
        // Checks that each cell is made of whole subtrees.
        p = reread(p);
    }
    assert!(same > 200, "{same}");
}

/// Joining several small disconnected island pairs across a large graph must
/// not trigger a full root re-dissection, and remains idempotent on rebuild.
#[test]
fn bridging_small_islands_does_not_redo_root() {
    let mut rng = Rng::new(77);
    let mut a = EdgeList::grid(&mut rng, 30, 30, 0.9, 0.0);
    let mut island_roots = Vec::new();
    for k in 0..8 {
        let b = EdgeList::grid(&mut rng, 4, 4, 1.0, 0.0);
        let base = a.n;
        island_roots.push(base);
        a.n += b.n;
        a.edges
            .extend(b.edges.iter().map(|e| (e.0 + base, e.1 + base)));
        let dx = 50_000 + k * 20_000;
        a.lon.extend(b.lon.iter().map(|x| x + dx));
        a.lat.extend(b.lat);
    }
    let mut map = Map::new(a);
    let cfg = OrderConfig {
        leaf_size: 32,
        ..OrderConfig::default()
    };
    let (_, p) = first(&map, &cfg);
    // Bridge four pairs of equal-sized small islands.
    for pair in island_roots.chunks_exact(2) {
        map.link(pair[0], pair[1]);
    }
    let (cch, q, s) = next(&map, &cfg, &p);
    cch.validate().unwrap();
    check_tree_invariants(&cch);
    let max_redone = s.redone.iter().copied().max().unwrap_or(0);
    assert!(
        max_redone < map.ids.len() / 2,
        "root unexpectedly redone: {max_redone} of {} vertices",
        map.ids.len()
    );
    let (again, q2, _) = next(&map, &cfg, &q);
    assert!(again == cch && q2 == q);
}
