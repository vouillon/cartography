//! The cell pack (PLAN.md M8) against the monolithic CCH and Dijkstra.
//!
//! - The cut: no arc joins two cells; every arc leaving a cell goes up to
//!   one of its boundary vertices in T.
//! - All cells loaded: every arc weight, distance and unpacked path equals
//!   the monolithic CCH's, for every metric.
//! - Strict mode, a subset of cells loaded: distances between vertices of
//!   loaded parts equal Dijkstra on the graph without the edges incident to
//!   a vertex of an unloaded cell, paths are paths of that graph, unpacking
//!   never needs a cell; loading the rest converges to the full answer;
//!   unloading goes back; customising after one more load recomputes only
//!   that cell (and T).
//! - Hybrid mode: distances equal the full graph's; unpacking either gives
//!   the monolithic path or names an unloaded cell, and loading the cells it
//!   names converges to the monolithic path.

use cch_build::cch::cellrt::{CellError, CellRouter, Handle};
use cch_build::cch::pack::Pack;
use cch_build::cch::{INF, INVALID, Metric, Query};
use cch_build::cells::{choose_cells, split};
use cch_build::dijkstra::Dijkstra;
use cch_build::rng::Rng;
use cch_build::synth;
use std::io::Write;
use std::path::PathBuf;

fn boxed(bytes: &[u8]) -> (Box<[u64]>, usize) {
    let mut b = vec![0u64; bytes.len().div_ceil(8)].into_boxed_slice();
    for (i, c) in bytes.chunks(8).enumerate() {
        let mut w = [0u8; 8];
        w[..c.len()].copy_from_slice(c);
        b[i] = u64::from_le_bytes(w);
    }
    (b, bytes.len())
}

struct Split {
    manifest: Vec<u8>,
    chunks: Vec<u8>,
}

impl Split {
    fn router(&self) -> CellRouter {
        let (b, l) = boxed(&self.manifest);
        CellRouter::new(b, l).expect("manifest")
    }
    fn load(&self, r: &mut CellRouter, p: usize) {
        let (b, e) = r.manifest().range(p);
        let (buf, l) = boxed(&self.chunks[b as usize..e as usize]);
        r.load(p, buf, l).expect("chunk loads");
    }
}

/// Monolithic path of the last query as (pack edge, along its shape).
fn mono_path(pack: &Pack, q: &mut Query, metric: &Metric) -> Vec<(u32, bool)> {
    let (mut edges, mut nodes) = (Vec::new(), Vec::new());
    q.path(&pack.cch, metric, &mut edges, &mut nodes).expect("monolithic path");
    edges.iter().map(|&a| (pack.arc_edge[a as usize] / 2, pack.arc_edge[a as usize] % 2 == 0)).collect()
}

/// Checks the cut against the monolithic topology.
fn check_cut(pack: &Pack, max: u32) {
    let cch = &pack.cch;
    let cells = choose_cells(&cch.tree, max);
    let n = cch.node_count();
    let mut cell_of = vec![INVALID; n];
    for (c, &(b, e)) in cells.iter().enumerate() {
        assert!(b < e);
        for r in b..e {
            assert_eq!(cell_of[r as usize], INVALID, "cells overlap");
            cell_of[r as usize] = c as u32;
        }
    }
    for x in 0..n as u32 {
        for a in cch.up_arcs(x) {
            let y = cch.up_head[a];
            let (cx, cy) = (cell_of[x as usize], cell_of[y as usize]);
            if cx != INVALID {
                assert!(cy == cx || cy == INVALID, "arc {x}->{y} joins cells {cx} and {cy}");
                if cy == INVALID {
                    assert!(y >= cells[cx as usize].1, "boundary vertex below its cell");
                }
            } else {
                assert_eq!(cy, INVALID, "an arc of T goes down into a cell");
            }
        }
    }
}

/// All cells loaded: arcs, distances and paths equal the monolithic ones.
fn check_all_loaded(name: &str, pack: &Pack, s: &Split, pairs: usize, seed: u64) {
    let mut r = s.router();
    let m = r.manifest().cells();
    for p in 0..=m {
        s.load(&mut r, p);
    }
    let n = pack.cch.node_count() as u32;
    let mut q = Query::new(&pack.cch);
    let mut metric = Metric::new(&pack.cch);
    let mut rng = Rng::new(seed);
    for k in 0..pack.metric_count() {
        metric.customize(&pack.cch, pack.weights(k)).unwrap();
        r.customize(k).unwrap();
        assert_eq!(r.last_customized_cells as usize, m);
        // Every arc, both weights.
        for a in 0..pack.cch.arc_count() {
            let x = pack.cch.arc_tail(a as u32);
            let y = pack.cch.up_head[a];
            assert_eq!(r.arc_weight_by_rank(k, x, y), Some(metric.w[a]), "{name}: metric {k}: arc {x} -> {y}");
        }
        for _ in 0..pairs {
            if n == 0 {
                break;
            }
            let (su, tu) = (rng.below_u32(n), rng.below_u32(n));
            let (rs, rt) = (pack.cch.rank[su as usize], pack.cch.rank[tu as usize]);
            let d = q.distance(&pack.cch, &metric, su, tu);
            let (hs, ht) = (r.handle_of_rank(rs).unwrap(), r.handle_of_rank(rt).unwrap());
            let dc = r.distance(k, hs, ht);
            assert_eq!(dc, d, "{name}: metric {k}: distance {su} -> {tu}");
            if d != INF && su != tu {
                let mp = mono_path(pack, &mut q, &metric);
                let cp = r.last_path(k).expect("cell path");
                assert_eq!(cp, mp, "{name}: metric {k}: path {su} -> {tu}");
            }
        }
    }
}

/// The strict-mode oracle: Dijkstra on the graph without the arcs incident
/// to vertices of unloaded cells.
fn strict_weights(pack: &Pack, k: usize, unloaded_rank: &[bool]) -> Vec<u32> {
    let g = &pack.graph;
    let tails = g.tails();
    let w = pack.weights(k);
    (0..g.edge_count())
        .map(|a| {
            let (u, v) = (tails[a], g.head[a]);
            if unloaded_rank[pack.cch.rank[u as usize] as usize] || unloaded_rank[pack.cch.rank[v as usize] as usize] { INF } else { w[a] }
        })
        .collect()
}

fn check_path_in(pack: &Pack, w: &[u32], path: &[(u32, bool)], s: u32, t: u32, d: u32) {
    let mut at = s;
    let mut total = 0u64;
    for &(e, along) in path {
        let [u, v] = pack.edge_ends[e as usize];
        let (from, to) = if along { (u, v) } else { (v, u) };
        assert_eq!(from, at, "path is not connected");
        let arc = pack.edge_arcs[e as usize][if along { 0 } else { 1 }];
        assert_ne!(arc, INVALID, "path uses a missing direction");
        assert_ne!(w[arc as usize], INF, "path uses a removed or closed arc");
        total += w[arc as usize] as u64;
        at = to;
    }
    assert_eq!(at, t, "path does not end at the target");
    assert_eq!(total, d as u64, "path weight");
}

fn check_subsets(name: &str, pack: &Pack, s: &Split, rounds: usize, pairs: usize, seed: u64) {
    let mut rng = Rng::new(seed);
    let n = pack.cch.node_count();
    if n == 0 {
        return;
    }
    let mut dij = Dijkstra::new(n);
    for round in 0..rounds {
        let mut r = s.router();
        let m = r.manifest().cells();
        s.load(&mut r, 0);
        let loaded: Vec<bool> = (0..m).map(|_| rng.below_u32(3) != 0).collect();
        for c in 0..m {
            if loaded[c] {
                s.load(&mut r, c + 1);
            }
        }
        let mut unloaded_rank = vec![false; n];
        for c in 0..m {
            if !loaded[c] {
                let (b, e) = (r.manifest().cell_rank[2 * c], r.manifest().cell_rank[2 * c + 1]);
                for x in b..e {
                    unloaded_rank[x as usize] = true;
                }
            }
        }
        let avail: Vec<u32> = (0..n as u32).filter(|&u| !unloaded_rank[pack.cch.rank[u as usize] as usize]).collect();
        if avail.is_empty() {
            continue;
        }
        let k = round % pack.metric_count();
        r.customize(k).unwrap();
        let w = strict_weights(pack, k, &unloaded_rank);
        let handle = |r: &CellRouter, u: u32| -> Handle { r.handle_of_rank(pack.cch.rank[u as usize]).unwrap() };
        for _ in 0..pairs {
            let (su, tu) = (avail[rng.below_u32(avail.len() as u32) as usize], avail[rng.below_u32(avail.len() as u32) as usize]);
            let expected = dij.run(&pack.graph, &w, su, Some(tu));
            let d = r.distance(k, handle(&r, su), handle(&r, tu));
            assert_eq!(d, expected, "{name} round {round}: strict distance {su} -> {tu}");
            if d != INF && su != tu {
                match r.last_path(k) {
                    Ok(p) => check_path_in(pack, &w, &p, su, tu, d),
                    Err(e) => panic!("{name}: strict unpacking failed: {e:?}"),
                }
            }
        }
        // Load the rest: one more cell recomputes only it; then everything
        // equals the full graph.
        let rest: Vec<usize> = (0..m).filter(|&c| !loaded[c]).collect();
        if let Some(&c) = rest.first() {
            s.load(&mut r, c + 1);
            r.customize(k).unwrap();
            assert_eq!(r.last_customized_cells, 1, "{name}: re-customisation after one load");
            // Unload it again: back to the strict answer.
            r.unload(c + 1).unwrap();
            r.customize(k).unwrap();
            assert_eq!(r.last_customized_cells, 0);
            for _ in 0..pairs / 4 {
                let (su, tu) = (avail[rng.below_u32(avail.len() as u32) as usize], avail[rng.below_u32(avail.len() as u32) as usize]);
                let expected = dij.run(&pack.graph, &w, su, Some(tu));
                assert_eq!(r.distance(k, handle(&r, su), handle(&r, tu)), expected, "{name}: after unload");
            }
        }
        for &c in &rest {
            s.load(&mut r, c + 1);
        }
        r.customize(k).unwrap();
        let full = pack.weights(k);
        for _ in 0..pairs {
            let (su, tu) = (rng.below_u32(n as u32), rng.below_u32(n as u32));
            let expected = dij.run(&pack.graph, full, su, Some(tu));
            assert_eq!(r.distance(k, handle(&r, su), handle(&r, tu)), expected, "{name}: converged");
        }
    }
}

fn check_hybrid(name: &str, pack: &Pack, s: &Split, rounds: usize, pairs: usize, seed: u64) {
    let mut rng = Rng::new(seed);
    let n = pack.cch.node_count();
    if n == 0 {
        return;
    }
    let mut q = Query::new(&pack.cch);
    let mut metric = Metric::new(&pack.cch);
    let mut needed = 0;
    for round in 0..rounds {
        let k = round % pack.metric_count();
        metric.customize(&pack.cch, pack.weights(k)).unwrap();
        let mut r = s.router();
        r.set_hybrid(true).unwrap();
        let m = r.manifest().cells();
        s.load(&mut r, 0);
        let dp = r.manifest().defaults_part(k).unwrap();
        s.load(&mut r, dp);
        for c in 0..m {
            if rng.below_u32(4) == 0 {
                s.load(&mut r, c + 1);
            }
        }
        r.customize(k).unwrap();
        for _ in 0..pairs {
            let (su, tu) = (rng.below_u32(n as u32), rng.below_u32(n as u32));
            let (rs, rt) = (pack.cch.rank[su as usize], pack.cch.rank[tu as usize]);
            let (Some(_), Some(_)) = (r.handle_of_rank(rs), r.handle_of_rank(rt)) else { continue };
            let d = q.distance(&pack.cch, &metric, su, tu);
            loop {
                let (hs, ht) = (r.handle_of_rank(rs).unwrap(), r.handle_of_rank(rt).unwrap());
                assert_eq!(r.distance(k, hs, ht), d, "{name}: hybrid distance {su} -> {tu}");
                if d == INF || su == tu {
                    break;
                }
                match r.last_path(k) {
                    Ok(p) => {
                        assert_eq!(p, mono_path(pack, &mut q, &metric), "{name}: hybrid path");
                        break;
                    }
                    Err(CellError::NeedCell(c)) => {
                        assert!(!r.is_loaded(c as usize + 1));
                        needed += 1;
                        s.load(&mut r, c as usize + 1);
                        r.customize(k).unwrap();
                        assert_eq!(r.last_customized_cells, 1);
                    }
                    Err(e) => panic!("{name}: hybrid unpacking: {e:?}"),
                }
            }
        }
    }
    let _ = writeln!(std::io::stderr(), "{name}: hybrid: {needed} lazy cell loads");
}

fn run_all(name: &str, bytes: &[u8], maxes: &[u32], pairs: usize) {
    let pack = Pack::from_bytes(bytes).expect("pack");
    for &max in maxes {
        check_cut(&pack, max);
        let cp = split(&pack, max, true);
        let s = Split { manifest: cp.manifest, chunks: cp.chunks };
        let label = format!("{name} max {max} ({} cells, T {} vertices)", cp.stats.cells, cp.stats.t_nodes);
        check_all_loaded(&label, &pack, &s, pairs, 11);
        check_subsets(&label, &pack, &s, 4, pairs / 2, 12);
        check_hybrid(&label, &pack, &s, 4, pairs / 2, 13);
    }
}

#[test]
fn synthetic_cells() {
    for seed in 0..12u64 {
        let mut rng = Rng::new(seed + 500);
        let n = [3, 10, 40, 200, 800, 1500][seed as usize % 6];
        let s = synth::pack(&mut rng, n, 1000.0, seed % 2 == 1);
        run_all(&format!("synthetic {seed}"), &s.bytes, &[1, 7, 50, 300, u32::MAX], 150);
    }
}

/// The routing pack NAME.routing of web/data, else of the directory
/// $OSM_NG_ROUTING_DATA (a heavy pack kept out of web/data).
fn real_pack(name: &str) -> Option<Vec<u8>> {
    let file = format!("{name}.routing");
    let web = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../web/data").join(&file);
    std::fs::read(web).ok().or_else(|| std::fs::read(PathBuf::from(std::env::var_os("OSM_NG_ROUTING_DATA")?).join(&file)).ok())
}

#[test]
fn real_cells() {
    // Luxembourg (when a luxembourg.routing is found) is a Luxembourg-scale
    // run: through the memory-capped wrapper.
    for name in ["monaco", "liechtenstein", "luxembourg"] {
        let Some(bytes) = real_pack(name) else {
            let _ = writeln!(std::io::stderr(), "SKIPPED {name}: no {name}.routing in web/data or $OSM_NG_ROUTING_DATA");
            continue;
        };
        let maxes: &[u32] = if name == "luxembourg" { &[10_000] } else { &[500, 4000] };
        run_all(name, &bytes, maxes, 300);
    }
}

/// Through the export table, as the browser calls it: starting from the
/// skeleton alone, snapping and routing load the cells they ask for
/// (`NEEDS_CELL`), and every result equals the monolithic runtime's.
fn ffi_lazy(name: &str, bytes: &[u8], max: u32, queries: usize, hybrid: bool, seed: u64) -> (usize, usize) {
    use cch_build::cch::ffi::*;
    use cch_build::runtime::Runtime;
    let pack = Pack::from_bytes(bytes).unwrap();
    let cp = split(&pack, max, true);
    let mf = cch_build::cch::cells::Manifest::from_bytes(&cp.manifest).unwrap();
    let mut mono = Runtime::open(bytes).unwrap();
    let mut cells = Runtime::open_cells(&cp.manifest).unwrap();
    let chunk = |p: usize| {
        let (b, e) = mf.range(p);
        &cp.chunks[b as usize..e as usize]
    };
    assert_eq!(cells.load(0, chunk(0)), OK);
    if !hybrid {
        // Strict mode: load everything up front.
        for c in 0..mf.cells() {
            assert_eq!(cells.load(c as u32 + 1, chunk(c + 1)), OK);
        }
    } else {
        assert_eq!(cells.hybrid(true), OK);
        for k in 0..pack.metric_count() {
            let p = mf.defaults_part(k).unwrap();
            assert_eq!(cells.load(p as u32, chunk(p)), OK);
        }
    }
    let metrics = pack.metric_count() as u32;
    for k in 0..metrics {
        assert_eq!(mono.customize(k), OK);
        assert_eq!(cells.customize(k), OK);
    }
    let mut ext = [f64::INFINITY, f64::INFINITY, f64::NEG_INFINITY, f64::NEG_INFINITY];
    for p in pack.shape_xy.as_chunks::<2>().0 {
        ext = [ext[0].min(p[0] as f64), ext[1].min(p[1] as f64), ext[2].max(p[0] as f64), ext[3].max(p[1] as f64)];
    }
    let mut rng = Rng::new(seed);
    let mut loads = 0;
    let mut routes = 0;
    let pt = |rng: &mut Rng| {
        let u = |r: &mut Rng| r.below_u32(1 << 20) as f64 / (1 << 20) as f64;
        (ext[0] + u(rng) * (ext[2] - ext[0]), ext[1] + u(rng) * (ext[3] - ext[1]))
    };
    for q in 0..queries {
        let k = (q % metrics as usize) as u32;
        let (a, b) = (pt(&mut rng), pt(&mut rng));
        let s0 = mono.snap(0, k, a.0, a.1, f64::INFINITY);
        let s1 = mono.snap(1, k, b.0, b.1, f64::INFINITY);
        let r = if s0 == OK && s1 == OK { mono.route(k) } else { ERR_NO_SNAP };
        let expect = mono.out().to_vec();
        let expect_poly = if r == OK { mono.polyline().to_vec() } else { Vec::new() };
        // The cell runtime, loading what it asks for.
        let mut fetch = |cells: &mut Runtime, k: u32| {
            let c = cells.out()[OUT_NEED_CELL] as usize;
            assert_eq!(cells.load(c as u32 + 1, chunk(c + 1)), OK);
            assert_eq!(cells.customize(k), OK);
            assert_eq!(cells.out()[OUT_CUSTOM_CELLS], 1.0);
            loads += 1;
        };
        // Parts loaded for another metric are customised for this one now
        // (a no-op when nothing changed).
        assert_eq!(cells.customize(k), OK);
        let (mut c0, mut c1, mut cr);
        loop {
            c0 = cells.snap(0, k, a.0, a.1, f64::INFINITY);
            if c0 == NEEDS_CELL {
                fetch(&mut cells, k);
                continue;
            }
            c1 = cells.snap(1, k, b.0, b.1, f64::INFINITY);
            if c1 == NEEDS_CELL {
                fetch(&mut cells, k);
                continue;
            }
            cr = if c0 == OK && c1 == OK { cells.route(k) } else { ERR_NO_SNAP };
            if cr == NEEDS_CELL {
                assert!(hybrid, "{name}: strict mode needed a cell");
                fetch(&mut cells, k);
                continue;
            }
            break;
        }
        assert_eq!((c0, c1, cr), (s0, s1, r), "{name}: statuses, query {q}");
        let got = cells.out().to_vec();
        for slot in 0..2 {
            for f in [SNAP_FOUND, SNAP_EDGE, SNAP_SEG, SNAP_T, SNAP_X, SNAP_Y, SNAP_DIST, SNAP_FRAC] {
                let i = OUT_SNAP + SNAP_LEN * slot + f;
                assert_eq!(got[i], expect[i], "{name}: query {q} snap {slot} field {f}");
            }
        }
        if r == OK {
            routes += 1;
            for f in [OUT_COST, OUT_LENGTH_DM, OUT_POINTS, OUT_PATH_ARCS, OUT_KIND] {
                assert_eq!(got[f], expect[f], "{name}: query {q} metric {k} field {f}");
            }
            assert_eq!(cells.polyline(), &expect_poly[..], "{name}: query {q} polyline");
        }
    }
    (loads, routes)
}

#[test]
fn ffi_routes_equal_monolithic() {
    for seed in 0..6u64 {
        let mut rng = Rng::new(seed + 900);
        let s = synth::pack(&mut rng, [40, 300, 1200][seed as usize % 3], 1000.0, seed % 2 == 0);
        for (max, hybrid) in [(30, true), (200, true), (200, false)] {
            ffi_lazy(&format!("synthetic {seed}"), &s.bytes, max, 300, hybrid, seed);
        }
    }
    for name in ["monaco", "liechtenstein", "luxembourg"] {
        let Some(bytes) = real_pack(name) else { continue };
        let max = if name == "luxembourg" { 10_000 } else { 1000 };
        for hybrid in [true, false] {
            let (loads, routes) = ffi_lazy(name, &bytes, max, 1000, hybrid, 3);
            let _ = writeln!(std::io::stderr(), "{name} max {max} hybrid {hybrid}: {routes} routes = monolithic, {loads} lazy loads");
        }
    }
}
