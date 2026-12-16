//! The cell pack (PLAN.md M8, format 4) against the monolithic pack's
//! topologies and Dijkstra, per profile group.
//!
//! - The cut: no arc joins two cells; every arc leaving a cell goes up to
//!   one of its boundary vertices in T.
//! - All cells loaded: every arc weight, distance and unpacked path equals
//!   the monolithic pack's (its group's topology), for every metric.
//! - Strict mode, a subset of a group's cells loaded: distances between
//!   vertices of loaded parts equal Dijkstra on the group's graph without
//!   the edges incident to a vertex of an unloaded cell, paths are paths of
//!   that graph, unpacking never needs a cell; loading the rest converges to
//!   the full answer; unloading goes back; customising after one more load
//!   recomputes only that cell (and T).
//! - Hybrid mode: distances equal the full graph's; unpacking either gives
//!   the monolithic path or names an unloaded cell, and loading the cells it
//!   names converges to the monolithic path.
//! - A metric only ever needs chunks of its group and their geometry.

use cch_build::cch::cellrt::{CellError, CellRouter, Handle};
use cch_build::cch::cells::{Chunk, GROUP_CELLS, GROUP_T_NODES};
use cch_build::cch::pack::Pack;
use cch_build::cch::{Cch, INF, INVALID, Metric, Query};
use cch_build::cells::{CutOptions, choose_cells, split, split_with};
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
    chunks: Chunks,
}

/// The chunks file: in memory, or on disk (read chunk by chunk).
enum Chunks {
    Mem(Vec<u8>),
    File(std::fs::File),
}

impl From<Vec<u8>> for Chunks {
    fn from(v: Vec<u8>) -> Self {
        Chunks::Mem(v)
    }
}

impl Split {
    fn router(&self) -> CellRouter {
        let (b, l) = boxed(&self.manifest);
        CellRouter::new(b, l).expect("manifest")
    }
    /// Loads chunk `ch`.
    fn load(&self, r: &mut CellRouter, ch: usize) {
        let (b, e) = r.manifest().range(ch);
        let (buf, l) = match &self.chunks {
            Chunks::Mem(v) => boxed(&v[b as usize..e as usize]),
            Chunks::File(f) => {
                use std::os::unix::fs::FileExt;
                let mut v = vec![0u8; (e - b) as usize];
                f.read_exact_at(&mut v, b).expect("chunk read");
                boxed(&v)
            }
        };
        r.load(ch, buf, l).expect("chunk loads");
    }
    /// Loads part `p` and what it needs; checks that it is all of its
    /// group or geometry.
    fn load_part(&self, r: &mut CellRouter, p: usize) {
        let g = r.manifest().part_group[p];
        for ch in r.missing(p) {
            match r.manifest().chunk_kind[ch as usize] {
                Chunk::Part(q) => assert_eq!(
                    r.manifest().part_group[q as usize],
                    g,
                    "a chunk of another group"
                ),
                Chunk::Geom(q) => assert!(
                    r.manifest().geom_part_of(q as usize, g as usize).is_some(),
                    "geometry of another group"
                ),
                Chunk::Defaults(_) => panic!("defaults to load a part"),
            }
            self.load(r, ch as usize);
        }
        assert!(r.part_loaded(p));
    }
    /// The parts of group `g`: T, then its cells.
    fn parts(r: &CellRouter, g: usize) -> (usize, Vec<usize>) {
        let t = r.manifest().t_part(g);
        (
            t,
            (t + 1..t + 1 + r.manifest().group_info(g, GROUP_CELLS) as usize).collect(),
        )
    }
}

/// Monolithic path of the last query as (pack edge, along its shape).
fn mono_path(pack: &Pack, cch: &Cch, q: &mut Query, metric: &Metric) -> Vec<(u32, bool)> {
    let (mut edges, mut nodes) = (Vec::new(), Vec::new());
    q.path(cch, metric, &mut edges, &mut nodes)
        .expect("monolithic path");
    edges
        .iter()
        .map(|&a| {
            (
                pack.arc_edge[a as usize] / 2,
                pack.arc_edge[a as usize] % 2 == 0,
            )
        })
        .collect()
}

/// The vertices of a topology (those with a rank).
fn members(cch: &Cch) -> Vec<u32> {
    cch.order.to_vec()
}

/// Checks the cut against a topology.
fn check_cut(cch: &Cch, max: u32) {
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
                assert!(
                    cy == cx || cy == INVALID,
                    "arc {x}->{y} joins cells {cx} and {cy}"
                );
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
    let mut rng = Rng::new(seed);
    for k in 0..pack.metric_count() {
        let g = r.group_of(k);
        let cch = pack.cch(k);
        let (t, cells) = Split::parts(&r, g);
        s.load_part(&mut r, t);
        for &p in &cells {
            s.load_part(&mut r, p);
        }
        let mut q = Query::new(cch);
        let mut metric = Metric::new(cch);
        metric.customize(cch, pack.weights(k)).unwrap();
        r.customize(k).unwrap();
        // Every arc, both weights.
        for a in 0..cch.arc_count() {
            let x = cch.arc_tail(a as u32);
            let y = cch.up_head[a];
            assert_eq!(
                r.arc_weight_by_rank(k, x, y),
                Some(metric.w[a]),
                "{name}: metric {k}: arc {x} -> {y}"
            );
        }
        let vs = members(cch);
        for _ in 0..pairs {
            if vs.is_empty() {
                break;
            }
            let (su, tu) = (
                vs[rng.below_u32(vs.len() as u32) as usize],
                vs[rng.below_u32(vs.len() as u32) as usize],
            );
            let (rs, rt) = (cch.rank[su as usize], cch.rank[tu as usize]);
            let d = q.distance(cch, &metric, su, tu);
            let (hs, ht) = (
                r.handle_of_rank(g, rs).unwrap(),
                r.handle_of_rank(g, rt).unwrap(),
            );
            let dc = r.distance(k, hs, ht);
            assert_eq!(dc, d, "{name}: metric {k}: distance {su} -> {tu}");
            if d != INF && su != tu {
                let mp = mono_path(pack, cch, &mut q, &metric);
                let cp = r.last_path(k).expect("cell path");
                assert_eq!(cp, mp, "{name}: metric {k}: path {su} -> {tu}");
            }
        }
    }
}

/// The strict-mode oracle: Dijkstra on the group's graph without the arcs
/// incident to vertices of unloaded cells.
fn strict_weights(pack: &Pack, k: usize, unloaded_rank: &[bool]) -> Vec<u32> {
    let g = &pack.graph;
    let cch = pack.cch(k);
    let tails = g.tails();
    let w = pack.weights(k);
    let out = |u: u32| cch.rank_of(u).is_none_or(|r| unloaded_rank[r as usize]);
    (0..g.edge_count())
        .map(|a| {
            if out(tails[a]) || out(g.head[a]) {
                INF
            } else {
                w[a]
            }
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
    let nv = pack.graph.node_count();
    let mut dij = Dijkstra::new(nv);
    for round in 0..rounds {
        let k = round % pack.metric_count();
        let cch = pack.cch(k);
        let n = cch.node_count();
        if n == 0 {
            continue;
        }
        let mut r = s.router();
        let g = r.group_of(k);
        let (t, cells) = Split::parts(&r, g);
        s.load_part(&mut r, t);
        let loaded: Vec<bool> = cells.iter().map(|_| rng.below_u32(3) != 0).collect();
        for (i, &p) in cells.iter().enumerate() {
            if loaded[i] {
                s.load_part(&mut r, p);
            }
        }
        let mut unloaded_rank = vec![false; n];
        for (i, &p) in cells.iter().enumerate() {
            if !loaded[i] {
                let c = r.manifest().part_cell(p).unwrap();
                let (b, e) = (
                    r.manifest().cell_rank[2 * c],
                    r.manifest().cell_rank[2 * c + 1],
                );
                for x in b..e {
                    unloaded_rank[x as usize] = true;
                }
            }
        }
        let avail: Vec<u32> = members(cch)
            .into_iter()
            .filter(|&u| !unloaded_rank[cch.rank[u as usize] as usize])
            .collect();
        if avail.is_empty() {
            continue;
        }
        r.customize(k).unwrap();
        let w = strict_weights(pack, k, &unloaded_rank);
        let handle = |r: &CellRouter, u: u32| -> Handle {
            r.handle_of_rank(g, cch.rank[u as usize]).unwrap()
        };
        for _ in 0..pairs {
            let (su, tu) = (
                avail[rng.below_u32(avail.len() as u32) as usize],
                avail[rng.below_u32(avail.len() as u32) as usize],
            );
            let expected = dij.run(&pack.graph, &w, su, Some(tu));
            let d = r.distance(k, handle(&r, su), handle(&r, tu));
            assert_eq!(
                d, expected,
                "{name} round {round}: strict distance {su} -> {tu}"
            );
            if d != INF && su != tu {
                match r.last_path(k) {
                    Ok(p) => check_path_in(pack, &w, &p, su, tu, d),
                    Err(e) => panic!("{name}: strict unpacking failed: {e:?}"),
                }
            }
        }
        // Load the rest: one more cell recomputes only it; then everything
        // equals the full graph.
        let rest: Vec<usize> = cells
            .iter()
            .enumerate()
            .filter(|&(i, _)| !loaded[i])
            .map(|(_, &p)| p)
            .collect();
        if let Some(&p) = rest.first() {
            s.load_part(&mut r, p);
            r.customize(k).unwrap();
            assert_eq!(
                r.last_customized_cells, 1,
                "{name}: re-customisation after one load"
            );
            // Unload it again: back to the strict answer.
            r.unload(r.manifest().part_chunk[p] as usize).unwrap();
            r.customize(k).unwrap();
            assert_eq!(r.last_customized_cells, 0);
            for _ in 0..pairs / 4 {
                let (su, tu) = (
                    avail[rng.below_u32(avail.len() as u32) as usize],
                    avail[rng.below_u32(avail.len() as u32) as usize],
                );
                let expected = dij.run(&pack.graph, &w, su, Some(tu));
                assert_eq!(
                    r.distance(k, handle(&r, su), handle(&r, tu)),
                    expected,
                    "{name}: after unload"
                );
            }
        }
        for &p in &rest {
            s.load_part(&mut r, p);
        }
        r.customize(k).unwrap();
        let full = pack.weights(k);
        let vs = members(cch);
        for _ in 0..pairs {
            let (su, tu) = (
                vs[rng.below_u32(vs.len() as u32) as usize],
                vs[rng.below_u32(vs.len() as u32) as usize],
            );
            let expected = dij.run(&pack.graph, full, su, Some(tu));
            assert_eq!(
                r.distance(k, handle(&r, su), handle(&r, tu)),
                expected,
                "{name}: converged"
            );
        }
    }
}

fn check_hybrid(name: &str, pack: &Pack, s: &Split, rounds: usize, pairs: usize, seed: u64) {
    let mut rng = Rng::new(seed);
    let mut needed = 0;
    for round in 0..rounds {
        let k = round % pack.metric_count();
        let cch = pack.cch(k);
        let vs = members(cch);
        if vs.is_empty() {
            continue;
        }
        let mut q = Query::new(cch);
        let mut metric = Metric::new(cch);
        metric.customize(cch, pack.weights(k)).unwrap();
        let mut r = s.router();
        r.set_hybrid(true).unwrap();
        let g = r.group_of(k);
        let (t, cells) = Split::parts(&r, g);
        s.load_part(&mut r, t);
        let dp = r.manifest().defaults_of(k).unwrap();
        s.load(&mut r, dp);
        for &p in &cells {
            if rng.below_u32(4) == 0 {
                s.load_part(&mut r, p);
            }
        }
        r.customize(k).unwrap();
        for _ in 0..pairs {
            let (su, tu) = (
                vs[rng.below_u32(vs.len() as u32) as usize],
                vs[rng.below_u32(vs.len() as u32) as usize],
            );
            let (rs, rt) = (cch.rank[su as usize], cch.rank[tu as usize]);
            let (Some(_), Some(_)) = (r.handle_of_rank(g, rs), r.handle_of_rank(g, rt)) else {
                continue;
            };
            let d = q.distance(cch, &metric, su, tu);
            loop {
                let (hs, ht) = (
                    r.handle_of_rank(g, rs).unwrap(),
                    r.handle_of_rank(g, rt).unwrap(),
                );
                assert_eq!(
                    r.distance(k, hs, ht),
                    d,
                    "{name}: hybrid distance {su} -> {tu}"
                );
                if d == INF || su == tu {
                    break;
                }
                match r.last_path(k) {
                    Ok(p) => {
                        assert_eq!(
                            p,
                            mono_path(pack, cch, &mut q, &metric),
                            "{name}: hybrid path"
                        );
                        break;
                    }
                    Err(CellError::NeedCell(c)) => {
                        // Every cell the path needs, named at once.
                        let all = r.needed_cells().to_vec();
                        assert_eq!(all.first(), Some(&c));
                        for &c in &all {
                            let p = r.manifest().cell_part(c as usize);
                            assert!(!r.part_loaded(p));
                            assert_eq!(r.manifest().cell_group(c as usize), g);
                            needed += 1;
                            s.load_part(&mut r, p);
                        }
                        r.customize(k).unwrap();
                        assert_eq!(r.last_customized_cells as usize, all.len());
                        // Loading them is enough: the next unpacking succeeds.
                        let (hs, ht) = (
                            r.handle_of_rank(g, rs).unwrap(),
                            r.handle_of_rank(g, rt).unwrap(),
                        );
                        assert_eq!(r.distance(k, hs, ht), d);
                        assert_eq!(
                            r.last_path(k).ok(),
                            Some(mono_path(pack, cch, &mut q, &metric)),
                            "{name}: hybrid path after loading the cells named"
                        );
                        break;
                    }
                    Err(e) => panic!("{name}: hybrid unpacking: {e:?}"),
                }
            }
        }
    }
    let _ = writeln!(
        std::io::stderr(),
        "{name}: hybrid: {needed} lazy cell loads"
    );
}

fn run_all(name: &str, bytes: &[u8], maxes: &[u32], pairs: usize) {
    let pack = Pack::from_bytes(bytes).expect("pack");
    // Cuts by vertices, then by bytes (per group: as many as the group's
    // bytes over 8 and over 40).
    let mut opts: Vec<(String, CutOptions)> = maxes
        .iter()
        .map(|&max| {
            for cch in &pack.cchs {
                check_cut(cch, max);
            }
            (
                format!("max {max}"),
                CutOptions {
                    max_vertices: max,
                    max_bytes: u64::MAX,
                    cells: 0,
                    ..Default::default()
                },
            )
        })
        .collect();
    for cells in [8, 40] {
        opts.push((
            format!("bytes / {cells}"),
            CutOptions {
                max_bytes: 0,
                cells,
                ..Default::default()
            },
        ));
    }
    for (what, opt) in opts {
        let cp = split_with(&pack, &opt);
        let s = Split {
            manifest: cp.manifest,
            chunks: cp.chunks.into(),
        };
        let cells: Vec<String> = cp
            .stats
            .groups
            .iter()
            .map(|g| {
                format!(
                    "{}: {} cells, T {}",
                    g.metrics.join(","),
                    g.cells,
                    g.t_nodes
                )
            })
            .collect();
        let label = format!("{name} {what} ({})", cells.join("; "));
        check_all_loaded(&label, &pack, &s, pairs, 11);
        check_subsets(&label, &pack, &s, 2 * pack.metric_count(), pairs / 2, 12);
        check_hybrid(&label, &pack, &s, 2 * pack.metric_count(), pairs / 2, 13);
    }
}

#[test]
fn synthetic_cells() {
    for seed in 0..12u64 {
        let mut rng = Rng::new(seed + 500);
        let n = [3, 10, 40, 200, 800, 1500][seed as usize % 6];
        let groups = synth::groups_of_seed(seed);
        let s = synth::pack_grouped(&mut rng, n, 1000.0, seed % 2 == 1, &groups);
        run_all(
            &format!("synthetic {seed} groups {groups:?}"),
            &s.bytes,
            &[1, 7, 50, 300, u32::MAX],
            150,
        );
    }
}

/// The routing pack NAME.routing of web/data, else of the directory
/// $OSM_NG_ROUTING_DATA (a heavy pack kept out of web/data).
fn real_pack(name: &str) -> Option<Vec<u8>> {
    let file = format!("{name}.routing");
    let web = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../web/data")
        .join(&file);
    std::fs::read(web).ok().or_else(|| {
        std::fs::read(PathBuf::from(std::env::var_os("OSM_NG_ROUTING_DATA")?).join(&file)).ok()
    })
}

#[test]
fn real_cells() {
    // Luxembourg (when a luxembourg.routing is found) is a Luxembourg-scale
    // run: through the memory-capped wrapper.
    for name in ["monaco", "liechtenstein", "luxembourg"] {
        let Some(bytes) = real_pack(name) else {
            let _ = writeln!(
                std::io::stderr(),
                "SKIPPED {name}: no {name}.routing in web/data or $OSM_NG_ROUTING_DATA"
            );
            continue;
        };
        let maxes: &[u32] = if name == "luxembourg" {
            &[10_000]
        } else {
            &[500, 4000]
        };
        run_all(name, &bytes, maxes, 300);
    }
}

/// Through the export table, as the browser calls it: starting from the
/// skeletons alone (and the defaults: hybrid) or from everything (strict),
/// snapping and routing load the cells they ask for (`NEEDS_CELL`) with
/// their geometry; the metric changes at every query (a profile switch
/// mid-session); every result equals the monolithic runtime's. Returns the
/// lazy loads and the routes.
fn ffi_lazy(
    name: &str,
    bytes: &[u8],
    max: u32,
    queries: usize,
    hybrid: bool,
    seed: u64,
) -> (usize, usize) {
    let pack = Pack::from_bytes(bytes).unwrap();
    let cp = split(&pack, max, true);
    ffi_lazy_with(
        name,
        bytes,
        &cp.manifest,
        &cp.chunks,
        queries,
        hybrid,
        seed,
        false,
    )
}

/// [`ffi_lazy`] on a given cell pack (`manifest`, `chunks`) of the
/// monolithic pack `bytes`. With `near`, half the query points are near a
/// road (within 2 frame units of a random segment) and every other query
/// has a snapping radius of 30 frame units (some find nothing).
#[allow(clippy::too_many_arguments)]
fn ffi_lazy_with(
    name: &str,
    bytes: &[u8],
    manifest: &[u8],
    chunks: &[u8],
    queries: usize,
    hybrid: bool,
    seed: u64,
    near: bool,
) -> (usize, usize) {
    use cch_build::cch::ffi::*;
    use cch_build::runtime::Runtime;
    let pack = Pack::from_bytes(bytes).unwrap();
    let mf = cch_build::cch::cells::Manifest::from_bytes(manifest).unwrap();
    let mut mono = Runtime::open(bytes).unwrap();
    let mut cells = Runtime::open_cells(manifest).unwrap();
    let chunk = |c: usize| {
        let (b, e) = mf.range(c);
        &chunks[b as usize..e as usize]
    };
    let mut loaded = vec![false; mf.chunks()];
    // Loads part `p` and the geometry it needs.
    let load_part = |cells: &mut Runtime, loaded: &mut Vec<bool>, p: usize| {
        for &q in mf.geoms_of(p) {
            let c = mf
                .geom_chunk_of(q as usize, mf.part_group[p] as usize)
                .unwrap();
            if !loaded[c] {
                assert_eq!(cells.load(c as u32, chunk(c)), OK);
                loaded[c] = true;
            }
        }
        let c = mf.part_chunk[p] as usize;
        assert!(!loaded[c]);
        // A geometry chunk loaded through another group's copy is not
        // fetched again.
        assert_eq!(cells.load(c as u32, chunk(c)), OK);
        loaded[c] = true;
    };
    if !hybrid {
        // Strict mode: load everything up front.
        for p in 0..mf.parts() {
            load_part(&mut cells, &mut loaded, p);
        }
    } else {
        assert_eq!(cells.hybrid(true), OK);
        for g in 0..mf.groups() {
            load_part(&mut cells, &mut loaded, mf.t_part(g));
        }
        for k in 0..pack.metric_count() {
            let c = mf.defaults_of(k).unwrap();
            assert_eq!(cells.load(c as u32, chunk(c)), OK);
        }
    }
    let metrics = pack.metric_count() as u32;
    for k in 0..metrics {
        assert_eq!(mono.customize(k), OK);
        assert_eq!(cells.customize(k), OK);
    }
    let mut ext = [
        f64::INFINITY,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NEG_INFINITY,
    ];
    for p in pack.shape_xy.as_chunks::<2>().0 {
        ext = [
            ext[0].min(p[0] as f64),
            ext[1].min(p[1] as f64),
            ext[2].max(p[0] as f64),
            ext[3].max(p[1] as f64),
        ];
    }
    let mut rng = Rng::new(seed);
    let mut loads = 0;
    let mut routes = 0;
    let mut snapped = 0;
    let pt = |rng: &mut Rng| {
        let u = |r: &mut Rng| r.below_u32(1 << 20) as f64 / (1 << 20) as f64;
        if near && rng.below_u32(2) == 0 {
            let s = pack.snap_seg[rng.below_u32(pack.snap_seg.len() as u32) as usize];
            let ((ax, ay), (bx, by)) = (pack.point(s), pack.point(s + 1));
            let t = u(rng);
            return (
                ax + t * (bx - ax) + 4.0 * u(rng) - 2.0,
                ay + t * (by - ay) + 4.0 * u(rng) - 2.0,
            );
        }
        (
            ext[0] + u(rng) * (ext[2] - ext[0]),
            ext[1] + u(rng) * (ext[3] - ext[1]),
        )
    };
    for q in 0..queries {
        let k = (q % metrics as usize) as u32;
        let (a, b) = (pt(&mut rng), pt(&mut rng));
        let radius = if near && q % 2 == 1 {
            30.0
        } else {
            f64::INFINITY
        };
        let s0 = mono.snap(0, k, a.0, a.1, radius);
        let s1 = mono.snap(1, k, b.0, b.1, radius);
        let r = if s0 == OK && s1 == OK {
            mono.route(k)
        } else {
            ERR_NO_SNAP
        };
        let expect = mono.out().to_vec();
        let expect_poly = if r == OK {
            mono.polyline().to_vec()
        } else {
            Vec::new()
        };
        // The cell runtime, loading what it asks for: a cell of the
        // metric's group.
        // A route names every cell it needs (a snap one).
        let mut fetch = |cells: &mut Runtime, loaded: &mut Vec<bool>, k: u32| {
            let c = cells.out()[OUT_NEED_CELL] as usize;
            let mut all = cells.needed();
            if all.is_empty() {
                all.push(c as u32);
            }
            assert_eq!(all[0] as usize, c);
            for &c in &all {
                assert_eq!(
                    mf.cell_group(c as usize),
                    mf.metric_group[k as usize] as usize,
                    "{name}: a cell of another group"
                );
                load_part(cells, loaded, mf.cell_part(c as usize));
            }
            assert_eq!(cells.customize(k), OK);
            assert_eq!(cells.out()[OUT_CUSTOM_CELLS], all.len() as f64);
            loads += all.len();
        };
        // Parts loaded for another metric are customised for this one now
        // (a no-op when nothing changed).
        assert_eq!(cells.customize(k), OK);
        let (mut c0, mut c1, mut cr);
        loop {
            c0 = cells.snap(0, k, a.0, a.1, radius);
            if c0 == NEEDS_CELL {
                fetch(&mut cells, &mut loaded, k);
                continue;
            }
            c1 = cells.snap(1, k, b.0, b.1, radius);
            if c1 == NEEDS_CELL {
                fetch(&mut cells, &mut loaded, k);
                continue;
            }
            cr = if c0 == OK && c1 == OK {
                cells.route(k)
            } else {
                ERR_NO_SNAP
            };
            if cr == NEEDS_CELL {
                assert!(hybrid, "{name}: strict mode needed a cell");
                fetch(&mut cells, &mut loaded, k);
                continue;
            }
            break;
        }
        assert_eq!((c0, c1, cr), (s0, s1, r), "{name}: statuses, query {q}");
        let got = cells.out().to_vec();
        snapped += (c0 == OK) as usize + (c1 == OK) as usize;
        for slot in 0..2 {
            for f in [
                SNAP_FOUND, SNAP_EDGE, SNAP_SEG, SNAP_T, SNAP_X, SNAP_Y, SNAP_DIST, SNAP_FRAC,
            ] {
                let i = OUT_SNAP + SNAP_LEN * slot + f;
                assert_eq!(got[i], expect[i], "{name}: query {q} snap {slot} field {f}");
            }
        }
        if r == OK {
            routes += 1;
            for f in [OUT_COST, OUT_LENGTH_DM, OUT_POINTS, OUT_PATH_ARCS, OUT_KIND] {
                assert_eq!(got[f], expect[f], "{name}: query {q} metric {k} field {f}");
            }
            assert_eq!(
                cells.polyline(),
                &expect_poly[..],
                "{name}: query {q} polyline"
            );
        }
    }
    if near {
        let _ = writeln!(
            std::io::stderr(),
            "{name} hybrid {hybrid}: {queries} queries ({} per metric), {snapped} snaps found, {routes} routes, every field equal; {loads} lazy loads",
            queries / metrics as usize
        );
    }
    (loads, routes)
}

/// Cell packs on disk against their monolithic packs, as the browser uses
/// them (`ffi_lazy_with`, hybrid, near-road points and short radii half the
/// time): `$OSM_NG_CELLS_CHECK` names `DIR:NAME,NAME...`, each
/// `DIR/NAME.routing` with the cell pack `DIR/NAME.rcells`, `.rchunks`
/// (`cch cells`); `$OSM_NG_CELLS_QUERIES` queries per metric (default
/// 10,000). Every snap and route field and every polyline equal. Heavy on
/// Île-de-France: through the memory-capped wrapper, alone.
///
/// ```text
/// OSM_NG_CELLS_CHECK=DIR:monaco,luxembourg cargo test --release -p cch-build \
///   --test cells cell_packs_on_disk -- --ignored --nocapture
/// ```
#[test]
#[ignore]
fn cell_packs_on_disk_equal_monolithic() {
    let spec = std::env::var("OSM_NG_CELLS_CHECK").expect("OSM_NG_CELLS_CHECK=DIR:NAME,...");
    let (dir, names) = spec.split_once(':').expect("DIR:NAME,...");
    let per_metric: usize = std::env::var("OSM_NG_CELLS_QUERIES")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(10_000);
    for name in names.split(',') {
        let f = |ext: &str| std::fs::read(format!("{dir}/{name}.{ext}")).unwrap();
        let (bytes, manifest, chunks) = (f("routing"), f("rcells"), f("rchunks"));
        let metrics = Pack::from_bytes(&bytes).unwrap().metric_count();
        ffi_lazy_with(
            name,
            &bytes,
            &manifest,
            &chunks,
            per_metric * metrics,
            true,
            17,
            true,
        );
    }
}

#[test]
fn ffi_routes_equal_monolithic() {
    for seed in 0..6u64 {
        let mut rng = Rng::new(seed + 900);
        let s = synth::pack_grouped(
            &mut rng,
            [40, 300, 1200][seed as usize % 3],
            1000.0,
            seed % 2 == 0,
            &synth::groups_of_seed(seed),
        );
        for (max, hybrid) in [(30, true), (200, true), (200, false)] {
            ffi_lazy(
                &format!("synthetic {seed}"),
                &s.bytes,
                max,
                300,
                hybrid,
                seed,
            );
        }
    }
    for name in ["monaco", "liechtenstein", "luxembourg"] {
        let Some(bytes) = real_pack(name) else {
            continue;
        };
        let max = if name == "luxembourg" { 10_000 } else { 1000 };
        for hybrid in [true, false] {
            let (loads, routes) = ffi_lazy(name, &bytes, max, 1000, hybrid, 3);
            let _ = writeln!(
                std::io::stderr(),
                "{name} max {max} hybrid {hybrid}: {routes} routes = monolithic, {loads} lazy loads"
            );
        }
    }
}

/// The incremental customisation of T equals the full one, bit for bit
/// (weights and ways), over random sequences of loads, unloads, mode and
/// defaults changes, with the metrics customised in turn, and the switch to
/// the full pass part way at random thresholds (0: as soon as any work was
/// done; never).
fn check_incremental(
    name: &str,
    pack: &Pack,
    s: &Split,
    steps: usize,
    seed: u64,
) -> (u64, u64, [u64; 4]) {
    let mut rng = Rng::new(seed);
    let mut r = s.router();
    let metrics = pack.metric_count();
    for g in 0..r.manifest().groups() {
        let t = r.manifest().t_part(g);
        s.load_part(&mut r, t);
    }
    let (mut partial, mut total) = (0u64, 0u64);
    let mut modes = [0u64; 4];
    for step in 0..steps {
        r.resume_permille = [0, 50, 300, 600, 1000, u32::MAX, u32::MAX][rng.below_u32(7) as usize];
        let k = rng.below_u32(metrics as u32) as usize;
        let g = r.group_of(k);
        let (t, cells) = Split::parts(&r, g);
        match rng.below_u32(6) {
            0..=2 if !cells.is_empty() => {
                let p = cells[rng.below_u32(cells.len() as u32) as usize];
                if r.part_loaded(p) && rng.below_u32(3) == 0 {
                    r.unload(r.manifest().part_chunk[p] as usize).unwrap();
                } else if !r.part_loaded(p) {
                    s.load_part(&mut r, p);
                }
            }
            3 => {
                let on = !r.hybrid();
                r.set_hybrid(on).unwrap();
            }
            4 => {
                let c = r.manifest().defaults_of(k).unwrap();
                if r.is_loaded(c) {
                    r.unload(c).unwrap()
                } else {
                    s.load(&mut r, c)
                }
            }
            _ => {}
        }
        r.customize(k).unwrap();
        let n = r.manifest().group_info(g, GROUP_T_NODES) as u64;
        if r.last_t_vertices as u64 != n {
            partial += 1;
        }
        total += 1;
        modes[r.last_t_mode as usize] += 1;
        let (w, h) = r
            .skeleton_metric(k)
            .map(|(w, h)| (w.to_vec(), h.to_vec()))
            .unwrap();
        r.incremental = false;
        r.forget(t, k);
        r.customize(k).unwrap();
        let (fw, fh) = r.skeleton_metric(k).unwrap();
        assert!(
            w == fw && h == fh,
            "{name}: step {step}: metric {k}: incremental T differs from full"
        );
        r.incremental = true;
    }
    (partial, total, modes)
}

#[test]
fn incremental_skeleton_equals_full() {
    let mut partial = 0;
    let mut modes = [0u64; 4];
    for seed in 0..10u64 {
        let mut rng = Rng::new(seed + 700);
        let n = [40, 200, 800, 1500, 3000][seed as usize % 5];
        let sy = synth::pack_grouped(&mut rng, n, 1000.0, false, &synth::groups_of_seed(seed));
        let pack = Pack::from_bytes(&sy.bytes).unwrap();
        for max in [7, 50, 300] {
            let cp = split(&pack, max, true);
            let s = Split {
                manifest: cp.manifest,
                chunks: cp.chunks.into(),
            };
            let (p, _, md) =
                check_incremental(&format!("synthetic {seed} max {max}"), &pack, &s, 60, seed);
            partial += p;
            (0..4).for_each(|i| modes[i] += md[i]);
        }
    }
    assert!(
        partial > 100 && modes[1] > 100 && modes[2] > 30 && modes[3] > 100,
        "the incremental paths were hardly exercised: {partial} {modes:?}"
    );
    let _ = writeln!(
        std::io::stderr(),
        "synthetic: customisations of T in full, decrease-only, recomputing, switched to full part way: {modes:?}"
    );
    for name in ["monaco", "liechtenstein", "luxembourg"] {
        let Some(bytes) = real_pack(name) else {
            continue;
        };
        let pack = Pack::from_bytes(&bytes).unwrap();
        let max = if name == "luxembourg" { 10_000 } else { 1000 };
        let cp = split(&pack, max, true);
        let s = Split {
            manifest: cp.manifest,
            chunks: cp.chunks.into(),
        };
        let (p, t, md) = check_incremental(
            name,
            &pack,
            &s,
            if name == "luxembourg" { 40 } else { 80 },
            5,
        );
        let _ = writeln!(
            std::io::stderr(),
            "{name}: {p} of {t} customisations of T touched fewer than all vertices; full/decrease-only/recomputing/switched {md:?}; all equal to full"
        );
    }
}

/// The geometry chunks: one per set of parts needing it, stored once (the
/// same chunk for every group), next to the first part needing it; a part
/// and the geometry it stores are one byte range; formats 3 to 5 are
/// refused, and so is a manifest naming chunk versions of a later format.
#[test]
fn layout_and_version() {
    use cch_build::cch::cells::{GROUP_CELLS, Manifest};
    for seed in 0..4u64 {
        let mut rng = Rng::new(seed + 1300);
        let sy = synth::pack_grouped(&mut rng, 800, 1000.0, false, &synth::groups_of_seed(seed));
        let pack = Pack::from_bytes(&sy.bytes).unwrap();
        let cp = split_with(
            &pack,
            &CutOptions {
                max_bytes: 0,
                cells: 20,
                ..Default::default()
            },
        );
        let mf = Manifest::from_bytes(&cp.manifest).unwrap();
        let bytes = |c: usize| {
            let (b, e) = mf.range(c);
            &cp.chunks[b as usize..e as usize]
        };
        // Format 5: each geometry chunk stored once, the same chunk for every
        // group needing it, but the copies (the same bytes) of a later
        // group's T and of small chunks.
        for q in 0..mf.geom_edges.len() {
            let copies: Vec<usize> = (0..mf.groups())
                .filter_map(|g| mf.geom_chunk_of(q, g))
                .collect();
            assert!(!copies.is_empty());
            assert!(
                copies.iter().all(|&c| bytes(c) == bytes(copies[0])),
                "copies differ"
            );
            for g in 0..mf.groups() {
                if let Some(c) = mf.geom_chunk_of(q, g) {
                    let p = mf.geom_part[q * mf.groups() + g] as usize;
                    let small = bytes(c).len() < cch_build::cells::SHARE_MIN;
                    assert!(
                        c == copies[0] || p == mf.t_part(g) || small,
                        "geometry chunk {q} copied for a cell"
                    );
                }
            }
        }
        let mut stored = vec![false; mf.geom_edges.len()];
        for g in 0..mf.groups() {
            let t = mf.t_part(g);
            for p in t..=t + mf.group_info(g, GROUP_CELLS) as usize {
                // Its geometry chunks not stored by an earlier part, then
                // itself: consecutive chunks.
                let mut cs: Vec<usize> = Vec::new();
                for &q in mf.geoms_of(p) {
                    let c = mf.geom_chunk_of(q as usize, g).unwrap();
                    if !stored[q as usize] || p == t || bytes(c).len() < cch_build::cells::SHARE_MIN
                    {
                        stored[q as usize] = true;
                        cs.push(mf.geom_chunk_of(q as usize, g).unwrap());
                    } else {
                        assert!(
                            mf.geom_chunk_of(q as usize, g).unwrap() < mf.part_chunk[p] as usize,
                            "part {p}: shared geometry after it"
                        );
                    }
                }
                cs.push(mf.part_chunk[p] as usize);
                assert!(
                    cs.windows(2).all(|w| w[1] == w[0] + 1),
                    "part {p}: not contiguous: {cs:?}"
                );
            }
        }
        // Versions 3 to 5: refused.
        for v in [3u32, 4, 5] {
            let mut old = cp.manifest.clone();
            old[8..12].copy_from_slice(&v.to_le_bytes());
            assert!(
                matches!(Manifest::from_bytes(&old), Err(cch_build::cch::Error::BadVersion(x)) if x == v)
            );
        }
        // A later geometry, cell or manifest revision named in `sizes`:
        // refused from the manifest.
        use cch_build::cch::cells::{SIZE_GEOM_VERSION, SIZE_MANIFEST_REVISION, SIZE_PART_VERSION};
        let at = cp
            .manifest
            .windows(8)
            .position(|w| w == b"sizes\0\0\0")
            .unwrap();
        let off = u64::from_le_bytes(cp.manifest[at + 32..at + 40].try_into().unwrap()) as usize;
        for slot in [SIZE_GEOM_VERSION, SIZE_PART_VERSION, SIZE_MANIFEST_REVISION] {
            let mut later = cp.manifest.clone();
            later[off + 4 * slot] += 1;
            assert!(
                Manifest::from_bytes(&later).is_err(),
                "sizes[{slot}] + 1 accepted"
            );
        }
        // Parts of version 5 (format 6 before its phase 2): refused, with a
        // message saying to cut the pack again.
        let mut older = cp.manifest.clone();
        older[off + 4 * SIZE_PART_VERSION] -= 1;
        match Manifest::from_bytes(&older) {
            Err(cch_build::cch::Error::Invalid(m)) => assert!(m.contains("cch cells"), "{m}"),
            r => panic!("parts of version 5: {:?}", r.map(|_| ())),
        }
    }
}

/// Geometry chunks (format 6) truncated, extended or with bits flipped:
/// read and decoded (every edge's points) with an error or some values,
/// never a panic or an access out of bounds; the intact chunks decode to the
/// monolithic pack's points, bit for bit.
#[test]
fn corrupt_geometry_chunks() {
    use cch_build::cch::cells::{Chunk, Geom, Manifest};
    for seed in 0..3u64 {
        let mut rng = Rng::new(seed + 1700);
        let sy = synth::pack_grouped(&mut rng, 600, 1000.0, false, &synth::groups_of_seed(seed));
        let pack = Pack::from_bytes(&sy.bytes).unwrap();
        let cp = split(&pack, 100, true);
        let mf = Manifest::from_bytes(&cp.manifest).unwrap();
        let mut pts = Vec::new();
        let decode = |b: &[u8], q: usize, pts: &mut Vec<[f32; 2]>| -> Result<(), ()> {
            let (buf, len) = boxed(b);
            let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
            let g = Geom::from_bytes(bytes, q, &mf).map_err(|_| ())?;
            pts.clear();
            for e in 0..g.count() as u32 {
                let _ = g.edge_mask(e);
                g.edges_xy(e, e + 1, pts).map_err(|_| ())?;
            }
            Ok(())
        };
        let (mut cases, mut refused) = (0, 0);
        for ch in 0..mf.chunks() {
            let Chunk::Geom(q) = mf.chunk_kind[ch] else {
                continue;
            };
            let q = q as usize;
            let (b, e) = mf.range(ch);
            let good = &cp.chunks[b as usize..e as usize];
            // Intact: the monolithic pack's points, bit for bit.
            let (buf, len) = boxed(good);
            let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
            let g = Geom::from_bytes(bytes, q, &mf).unwrap();
            pts.clear();
            g.edges_xy(0, g.count() as u32, &mut pts).unwrap();
            let mut at = 0;
            for (i, &id) in g.edge_id.iter().enumerate() {
                for p in pack.points(id) {
                    let (x, y) = pack.point(p);
                    assert_eq!(pts[at], [x as f32, y as f32], "chunk {q} edge {i}");
                    at += 1;
                }
            }
            assert_eq!(at, pts.len());
            for round in 0..200 {
                let mut bad = good.to_vec();
                match round % 5 {
                    0 => bad.truncate(rng.below_u32(bad.len() as u32) as usize),
                    1 => bad.push(rng.below_u32(256) as u8),
                    _ => {
                        // Past the header and section table, mostly: the
                        // payloads.
                        for _ in 0..1 + rng.below_u32(3) {
                            let i = rng.below_u32(bad.len() as u32) as usize;
                            bad[i] ^= 1 << rng.below_u32(8);
                        }
                    }
                }
                cases += 1;
                refused += decode(&bad, q, &mut pts).is_err() as usize;
            }
        }
        assert!(
            cases > 1000 && refused > cases / 4,
            "{refused} of {cases} refused"
        );
    }
}

/// Frame coordinates past 2^20 metres (France's extent), where a float32
/// step exceeds 0.1 and several tenths round to the same float: the grid
/// value found gives back the float bit for bit, and a synthetic pack
/// 3,000 km wide decodes bit for bit and routes as its monolithic pack.
#[test]
fn coordinates_past_2_20_metres() {
    use cch_build::cch::cells::{Geom, Manifest, grid_f32, grid_of};
    let mut rng = Rng::new(1800);
    for _ in 0..200_000 {
        let n = rng.below_u32(1 << 30) as i64 - (1 << 29);
        let n = if rng.below_u32(2) == 0 { n } else { n / 64 };
        let v = grid_f32(n);
        let m = grid_of(v).unwrap_or_else(|| panic!("{n}: {v} off the grid"));
        assert_eq!(grid_f32(m as i64).to_bits(), v.to_bits(), "{n}");
    }
    assert_eq!(grid_of(-0.0), None);
    assert_eq!(grid_of(0.05), None);
    for seed in 0..2u64 {
        let mut rng = Rng::new(seed + 1810);
        let sy = synth::pack_grouped(&mut rng, 400, 3.0e6, false, &synth::groups_of_seed(seed));
        let pack = Pack::from_bytes(&sy.bytes).unwrap();
        let cp = split(&pack, 60, true);
        let mf = Manifest::from_bytes(&cp.manifest).unwrap();
        let mut pts = Vec::new();
        for ch in 0..mf.chunks() {
            let Chunk::Geom(q) = mf.chunk_kind[ch] else {
                continue;
            };
            let (b, e) = mf.range(ch);
            let (buf, len) = boxed(&cp.chunks[b as usize..e as usize]);
            let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
            let g = Geom::from_bytes(bytes, q as usize, &mf).unwrap();
            pts.clear();
            g.edges_xy(0, g.count() as u32, &mut pts).unwrap();
            let want: Vec<[f32; 2]> = g
                .edge_id
                .iter()
                .flat_map(|&id| pack.points(id))
                .map(|p| {
                    let (x, y) = pack.point(p);
                    [x as f32, y as f32]
                })
                .collect();
            assert_eq!(pts, want, "chunk {q}");
        }
        run_all(
            &format!("synthetic 3000 km {seed}"),
            &sy.bytes,
            &[30, u32::MAX],
            100,
        );
    }
}

/// The Île-de-France cell pack on disk (`$OSM_NG_ROUTING_DATA/idf.rcells`
/// and `.rchunks`, as `cch cells` wrote them) against its monolithic pack
/// (`idf.routing`), route by route: strict mode on random subsets of cells
/// (Dijkstra without the unloaded cells), hybrid mode (the monolithic
/// distance and path, loading the cells unpacking names), then everything
/// loaded. Heavy (1.6 GB resident with the default sizes): through the memory-capped wrapper, alone:
///
/// `OSM_NG_ROUTING_DATA=DIR capped 4G cargo test --release -p cch-build
/// --test cells idf -- --ignored --test-threads=1`
#[test]
#[ignore]
fn idf_cells_route_by_route() {
    let dir = PathBuf::from(
        std::env::var_os("OSM_NG_ROUTING_DATA")
            .expect("$OSM_NG_ROUTING_DATA: the directory of idf.routing, idf.rcells, idf.rchunks"),
    );
    let name = std::env::var("IDF_NAME").unwrap_or_else(|_| "idf".into());
    let bytes = std::fs::read(dir.join(format!("{name}.routing"))).expect("the monolithic pack");
    let pack = Pack::from_bytes(&bytes).unwrap();
    let s = Split {
        manifest: std::fs::read(dir.join(format!("{name}.rcells"))).expect("the manifest"),
        chunks: Chunks::File(
            std::fs::File::open(dir.join(format!("{name}.rchunks"))).expect("the chunks"),
        ),
    };
    let num = |v: &str, d: usize| {
        std::env::var(v)
            .ok()
            .and_then(|x| x.parse().ok())
            .unwrap_or(d)
    };
    let (rounds, pairs) = (num("IDF_ROUNDS", 8), num("IDF_PAIRS", 20));
    let t0 = std::time::Instant::now();
    check_subsets(&name, &pack, &s, rounds, pairs, 7001);
    let _ = writeln!(
        std::io::stderr(),
        "{name}: strict, {rounds} rounds of {pairs} pairs (random subsets): ok, {:.0} s",
        t0.elapsed().as_secs_f64()
    );
    let t0 = std::time::Instant::now();
    check_hybrid(&name, &pack, &s, rounds, pairs, 7002);
    let _ = writeln!(
        std::io::stderr(),
        "{name}: hybrid, {rounds} rounds of {pairs} pairs: ok, {:.0} s",
        t0.elapsed().as_secs_f64()
    );
    let t0 = std::time::Instant::now();
    check_all_loaded(&name, &pack, &s, pairs, 7003);
    let _ = writeln!(
        std::io::stderr(),
        "{name}: all loaded, every arc and {pairs} pairs per metric: ok, {:.0} s",
        t0.elapsed().as_secs_f64()
    );
}

/// Skeleton, cell and defaults chunks (format 6 of the parts) truncated,
/// extended or with bits flipped, each loaded in place of the intact one in
/// a runtime holding everything else (hybrid, then strict): the load is
/// refused or accepted, then every metric customised and queries snapped
/// and routed, with errors or results, never a panic or an access out of
/// bounds.
#[test]
fn corrupt_part_chunks() {
    use cch_build::cch::cells::Manifest;
    use cch_build::cch::ffi::OK;
    use cch_build::runtime::Runtime;
    for seed in 0..2u64 {
        let mut rng = Rng::new(seed + 1900);
        let sy = synth::pack_grouped(&mut rng, 400, 1000.0, false, &synth::groups_of_seed(seed));
        let pack = Pack::from_bytes(&sy.bytes).unwrap();
        let cp = split(&pack, 80, true);
        let mf = Manifest::from_bytes(&cp.manifest).unwrap();
        let chunk = |c: usize| {
            let (b, e) = mf.range(c);
            &cp.chunks[b as usize..e as usize]
        };
        let metrics = pack.metric_count() as u32;
        // The runtime checks each chunk's hash against the manifest's: the
        // manifest given to it names the hash of the corrupt chunk, so that
        // the chunk reaches the decoders.
        let at = cp
            .manifest
            .windows(10)
            .position(|w| w == b"chunk_hash")
            .unwrap();
        let hashes = u64::from_le_bytes(cp.manifest[at + 32..at + 40].try_into().unwrap()) as usize;
        let (mut cases, mut refused) = (0usize, 0usize);
        for ch in 0..mf.chunks() {
            if matches!(mf.chunk_kind[ch], Chunk::Geom(_)) {
                continue;
            }
            for round in 0..60 {
                let mut bad = chunk(ch).to_vec();
                match round % 4 {
                    0 => bad.truncate(rng.below_u32(bad.len() as u32) as usize),
                    1 => bad.push(rng.below_u32(256) as u8),
                    _ => {
                        for _ in 0..1 + rng.below_u32(3) {
                            let i = rng.below_u32(bad.len() as u32) as usize;
                            bad[i] ^= 1 << rng.below_u32(8);
                        }
                    }
                }
                let hybrid = round % 2 == 0;
                let mut manifest = cp.manifest.clone();
                let h = cch_build::cch::cells::hash64(&bad);
                manifest[hashes + 8 * ch..hashes + 8 * ch + 4]
                    .copy_from_slice(&(h as u32).to_le_bytes());
                manifest[hashes + 8 * ch + 4..hashes + 8 * ch + 8]
                    .copy_from_slice(&((h >> 32) as u32).to_le_bytes());
                let mut rt = Runtime::open_cells(&manifest).unwrap();
                assert_eq!(rt.hybrid(hybrid), OK);
                // Geometry first, then T, defaults and cells in chunk order
                // (T before its cells and defaults).
                for c in 0..mf.chunks() {
                    if matches!(mf.chunk_kind[c], Chunk::Geom(_)) {
                        let _ = rt.load(c as u32, chunk(c));
                    }
                }
                let mut order: Vec<usize> = (0..mf.chunks())
                    .filter(|&c| !matches!(mf.chunk_kind[c], Chunk::Geom(_)))
                    .collect();
                order.sort_by_key(|&c| match mf.chunk_kind[c] {
                    Chunk::Part(p) if mf.part_cell(p as usize).is_none() => 0,
                    Chunk::Defaults(_) => 1,
                    _ => 2,
                });
                for c in order {
                    if !hybrid && matches!(mf.chunk_kind[c], Chunk::Defaults(_)) {
                        continue;
                    }
                    let st = rt.load(c as u32, if c == ch { &bad[..] } else { chunk(c) });
                    if c == ch {
                        cases += 1;
                        refused += (st != OK) as usize;
                    }
                }
                for k in 0..metrics {
                    let _ = rt.customize(k);
                    for _ in 0..4 {
                        let p = |r: &mut Rng| r.below_u32(1000) as f64;
                        let (x0, y0, x1, y1) = (p(&mut rng), p(&mut rng), p(&mut rng), p(&mut rng));
                        if rt.snap(0, k, x0, y0, f64::INFINITY) == OK
                            && rt.snap(1, k, x1, y1, f64::INFINITY) == OK
                        {
                            let _ = rt.route(k);
                        }
                    }
                }
            }
        }
        assert!(
            cases > 300 && refused > cases / 4 && refused < cases,
            "{refused} of {cases} refused"
        );
    }
}
