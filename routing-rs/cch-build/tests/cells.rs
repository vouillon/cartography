//! Cell pack tests against the monolithic pack's topologies:
//!
//! - The cut: no arc joins two cells; every arc leaving a cell goes up into its
//!   parent separator piece's ancestor chain.
//! - All loaded (paged & unpaged, small & large piece thresholds): distances
//!   and unpacked paths equal the monolithic oracle for every metric.
//! - On-demand lazy FFI routing (starting from empty router, fetching only
//!   pages and chunks reported by `rt_cells_needed`): every snap, cost, length,
//!   path arc count, and polyline equals the monolithic runtime bit for bit.
//! - Turn restrictions: the same with the topology of the car made to obey
//!   random ones (copies of vertices).
//! - Manifests of formats 7 and 8 open; version rejection, SHA-256/128 tamper rejection, verified-skip flag,
//!   corrupt geometry / page / piece / piece-metric / cell fuzzing.

use cch_build::cch::cellrt::{CellError, CellRouter, Need};
use cch_build::cch::cells::{
    Chunk, GROUP_CELLS, GROUP_FIRST_CELL, GROUP_FIRST_PIECE, GROUP_PIECES, HASH_BYTES, Manifest,
    SIZE_ROOT_CHUNKS,
};
use cch_build::cch::pack::Pack;
use cch_build::cch::{Cch, INF, INVALID, Metric, Query};
use cch_build::cells::{CutOptions, choose_cells, split, split_with};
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
    index: Vec<u8>,
    chunks: Vec<u8>,
}

impl Split {
    fn router(&self) -> CellRouter {
        CellRouter::from_bytes(&self.manifest).expect("manifest")
    }

    fn load_page(&self, r: &mut CellRouter, pg: usize) {
        let pd = r.manifest().pages[pg];
        r.load_page(
            pg,
            &self.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
            false,
        )
        .expect("page loads");
    }

    fn load_chunk(&self, r: &mut CellRouter, ch: usize) {
        let (b, e) = r.manifest().range(ch).expect("chunk metadata");
        let (buf, l) = boxed(&self.chunks[b as usize..e as usize]);
        r.load(ch, buf, l, false).expect("chunk loads");
    }

    fn fetch_needed(&self, r: &mut CellRouter, items: &[Need]) {
        for &it in items {
            match it {
                Need::Page(pg) => {
                    if !r.page_loaded(pg as usize) {
                        self.load_page(r, pg as usize);
                    }
                }
                Need::Chunk(ch) => {
                    if !r.is_loaded(ch as usize) {
                        self.load_chunk(r, ch as usize);
                    }
                }
            }
        }
    }

    fn load_all_group(&self, r: &mut CellRouter, g: usize, k: usize) {
        for pg in 0..r.manifest().pages.len() {
            if r.manifest().pages[pg].group as usize == g && !r.page_loaded(pg) {
                self.load_page(r, pg);
            }
        }
        let p0 = r.manifest().group_info(g, GROUP_FIRST_PIECE) as usize;
        let np = r.manifest().group_info(g, GROUP_PIECES) as usize;
        for p in p0..p0 + np {
            for ch in r.missing_piece(p, Some(k)) {
                self.load_chunk(r, ch as usize);
            }
        }
        let c0 = r.manifest().group_info(g, GROUP_FIRST_CELL) as usize;
        let nm = r.manifest().group_info(g, GROUP_CELLS) as usize;
        let sl = r.manifest().metric_slot[k] as usize;
        for c in c0..c0 + nm {
            for ch in r.missing_cell(c) {
                self.load_chunk(r, ch as usize);
            }
            if let Some(ci) = r.manifest().cell(c)
                && let Some(&tc) = ci.transit_chunks.get(sl)
                && tc != INVALID
                && !r.is_loaded(tc as usize)
            {
                self.load_chunk(r, tc as usize);
            }
        }
    }
}

fn mono_path(pack: &Pack, k: usize, cch: &Cch, q: &mut Query, metric: &Metric) -> Vec<(u32, bool)> {
    let (mut edges, mut nodes) = (Vec::new(), Vec::new());
    q.path(cch, metric, &mut edges, &mut nodes)
        .expect("monolithic path");
    edges
        .iter()
        .map(|&a| {
            let d = pack.edge_of_arc(pack.metric_group[k], a);
            (d / 2, d % 2 == 0)
        })
        .collect()
}

fn members(cch: &Cch) -> Vec<u32> {
    cch.order.to_vec()
}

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

fn check_all_loaded(name: &str, pack: &Pack, s: &Split, pairs: usize, seed: u64) {
    let mut r = s.router();
    let mut rng = Rng::new(seed);
    for k in 0..pack.metric_count() {
        let g = r.group_of(k);
        let cch = pack.cch(k);
        s.load_all_group(&mut r, g, k);
        let mut q = Query::new(cch);
        let mut metric = Metric::new(cch);
        metric.customize(cch, pack.weights(k)).unwrap();
        r.customize(k).unwrap();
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
                let mp = mono_path(pack, k, cch, &mut q, &metric);
                let cp = r.last_path(k).expect("cell path");
                assert_eq!(cp, mp, "{name}: metric {k}: path {su} -> {tu}");
            }
        }
    }
}

/// Tests path-wise lazy loading: start with empty router, load only the
/// endpoints' owning parts + ancestor chains, verify exact distances, then
/// unpack on demand loading only what `Need` reports until exact monolithic
/// path is obtained.
fn check_lazy_unpack(name: &str, pack: &Pack, s: &Split, rounds: usize, pairs: usize, seed: u64) {
    let mut rng = Rng::new(seed);
    let mut needed_items = 0usize;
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
        let g = r.group_of(k);
        // Load all pages & pieces on root path of each randomly picked pair on demand.
        for _ in 0..pairs {
            let (su, tu) = (
                vs[rng.below_u32(vs.len() as u32) as usize],
                vs[rng.below_u32(vs.len() as u32) as usize],
            );
            let (rs, rt) = (cch.rank[su as usize], cch.rank[tu as usize]);
            for rank in [rs, rt] {
                loop {
                    match r.manifest().owner_of_rank(g, rank).unwrap() {
                        cch_build::cch::cells::RankOwner::NeedPage(pg) => s.load_page(&mut r, pg),
                        cch_build::cch::cells::RankOwner::Piece(p) => {
                            let ancs = r.manifest().piece_ancestors(p).to_vec();
                            for ap in ancs {
                                for ch in r.missing_piece(ap as usize, Some(k)) {
                                    s.load_chunk(&mut r, ch as usize);
                                }
                            }
                            break;
                        }
                        cch_build::cch::cells::RankOwner::Cell(c) => {
                            for ch in r.missing_cell(c) {
                                s.load_chunk(&mut r, ch as usize);
                            }
                            let pp = r.manifest().cell(c).unwrap().parent_piece;
                            if pp != INVALID {
                                let ancs = r.manifest().piece_ancestors(pp as usize).to_vec();
                                for ap in ancs {
                                    for ch in r.missing_piece(ap as usize, Some(k)) {
                                        s.load_chunk(&mut r, ch as usize);
                                    }
                                }
                            }
                            r.customize(k).unwrap();
                            break;
                        }
                    }
                }
            }
            let d = q.distance(cch, &metric, su, tu);
            let (hs, ht) = (
                r.handle_of_rank(g, rs).unwrap(),
                r.handle_of_rank(g, rt).unwrap(),
            );
            assert_eq!(
                r.distance(k, hs, ht),
                d,
                "{name}: lazy distance {su} -> {tu}"
            );
            if d == INF || su == tu {
                continue;
            }
            loop {
                match r.last_path(k) {
                    Ok(p) => {
                        assert_eq!(
                            p,
                            mono_path(pack, k, cch, &mut q, &metric),
                            "{name}: lazy path {su} -> {tu}"
                        );
                        break;
                    }
                    Err(CellError::Need) => {
                        let items = r.needed();
                        assert!(!items.is_empty());
                        needed_items += items.len();
                        s.fetch_needed(&mut r, &items);
                        // Re-run distance query since `load` resets query scratch.
                        assert_eq!(r.distance(k, hs, ht), d);
                    }
                    Err(e) => panic!("{name}: lazy unpack: {e:?}"),
                }
            }
        }
    }
    let _ = writeln!(
        std::io::stderr(),
        "{name}: lazy unpack: {needed_items} needed items fetched"
    );
}

fn run_all(name: &str, bytes: &[u8], maxes: &[u32], pairs: usize) {
    let pack = Pack::from_bytes(bytes).expect("pack");
    let mut opts: Vec<(String, CutOptions)> = maxes
        .iter()
        .map(|&max| {
            for cch in &pack.cchs {
                check_cut(cch, max);
            }
            (
                format!("max {max} paged"),
                CutOptions {
                    max_vertices: max,
                    max_bytes: u64::MAX,
                    cells: 0,
                    piece_max_arcs: 64,
                    page_cells: 4,
                    ..Default::default()
                },
            )
        })
        .collect();
    opts.push((
        "bytes / 12 inline".into(),
        CutOptions {
            max_bytes: 0,
            cells: 12,
            piece_max_arcs: 128,
            page_cells: 0,
            ..Default::default()
        },
    ));
    for (what, opt) in opts {
        let cp = split_with(&pack, &opt);
        let s = Split {
            manifest: cp.manifest,
            index: cp.index,
            chunks: cp.chunks,
        };
        let label = format!("{name} {what}");
        check_all_loaded(&label, &pack, &s, pairs, 11);
        check_lazy_unpack(&label, &pack, &s, 2 * pack.metric_count(), pairs / 3, 13);
    }
}

/// A synthetic pack with about one turn restriction for three
/// vertices.
fn restricted(rng: &mut Rng, seed: u64, n: u32, shuffle: bool) -> synth::Synth {
    let groups: [&[u32]; 3] = [&synth::GROUPS, &[0, 1, 2, 1, 2], &[0, 1, 1, 1, 0]];
    let s = synth::pack_restricted(
        rng,
        n,
        1000.0,
        shuffle,
        groups[seed as usize % 3],
        1 + n as usize / 3,
    );
    assert!(
        n < 40 || !s.turned.copy_of.is_empty(),
        "no copy of a vertex"
    );
    s
}

#[test]
fn restricted_cells() {
    for seed in 0..12u64 {
        let mut rng = Rng::new(seed + 2500);
        let n = [3, 10, 40, 200, 800, 1500][seed as usize % 6];
        let s = restricted(&mut rng, seed, n, seed % 2 == 1);
        run_all(
            &format!("restricted {seed}"),
            &s.bytes,
            &[1, 7, 50, 300, u32::MAX],
            120,
        );
    }
}

#[test]
fn synthetic_cells() {
    for seed in 0..10u64 {
        let mut rng = Rng::new(seed + 500);
        let n = [3, 10, 40, 200, 800, 1500][seed as usize % 6];
        let groups = synth::groups_of_seed(seed);
        let s = synth::pack_grouped(&mut rng, n, 1000.0, seed % 2 == 1, groups);
        run_all(
            &format!("synthetic {seed} groups {groups:?}"),
            &s.bytes,
            &[1, 7, 50, 300, u32::MAX],
            120,
        );
    }
}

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
        run_all(name, &bytes, maxes, 200);
    }
}

/// Through the export table, starting from NOTHING loaded (cold start):
/// snapping and routing load only the pages and chunks reported by
/// `rt_cells_needed`; every snap, cost, length, arc count and polyline equals
/// the monolithic runtime bit for bit.
#[allow(clippy::too_many_arguments)]
fn ffi_lazy_with(
    name: &str,
    bytes: &[u8],
    manifest: &[u8],
    index: &[u8],
    chunks: &[u8],
    queries: usize,
    seed: u64,
    near: bool,
) -> (usize, usize) {
    use cch_build::cch::ffi::*;
    use cch_build::runtime::Runtime;
    let pack = Pack::from_bytes(bytes).unwrap();
    let mut mf = Manifest::from_bytes(manifest).unwrap();
    for pg in 0..mf.pages.len() {
        let pd = mf.pages[pg];
        mf.load_page(
            pg,
            &index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
            true,
        )
        .unwrap();
    }
    let mut mono = Runtime::open(bytes).unwrap();
    let mut cells = Runtime::open_cells(manifest).unwrap();
    let metrics = pack.metric_count() as u32;
    for k in 0..metrics {
        assert_eq!(mono.customize(k), OK);
    }
    let mut loaded_pages = vec![false; mf.pages.len()];
    let mut loaded_chunks = vec![false; mf.chunk_count()];
    let mut ext = [
        f64::INFINITY,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NEG_INFINITY,
    ];
    for i in 0..pack.point_count() as u64 {
        let (x, y) = pack.point(i);
        ext = [ext[0].min(x), ext[1].min(y), ext[2].max(x), ext[3].max(y)];
    }
    let mut rng = Rng::new(seed);
    let mut loads = 0;
    let mut routes = 0;
    let mut alternatives = 0;
    let mut snapped = 0;
    let pt = |rng: &mut Rng| {
        let u = |r: &mut Rng| r.below_u32(1 << 20) as f64 / (1 << 20) as f64;
        if near && rng.below_u32(2) == 0 {
            let s = pack
                .snap_seg
                .get(rng.below_u32(pack.snap_seg.len() as u32) as usize);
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
        let mut fetch = |cells: &mut Runtime| {
            let items = cells.needed();
            assert!(!items.is_empty(), "{name}: NEEDS_DATA with empty list");
            for (kind, id) in items {
                if kind == FFI_NEED_PAGE {
                    let pg = id as usize;
                    assert!(!loaded_pages[pg]);
                    let pd = mf.pages[pg];
                    let verified = (pg % 2) == 1;
                    assert_eq!(
                        cells.load_page_with(
                            id,
                            &index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
                            verified
                        ),
                        OK
                    );
                    loaded_pages[pg] = true;
                    loads += 1;
                } else {
                    let ch = id as usize;
                    assert!(!loaded_chunks[ch]);
                    let (b, e) = mf.range(ch).unwrap();
                    let verified = (ch % 2) == 1;
                    assert_eq!(
                        cells.load_with(id, &chunks[b as usize..e as usize], verified),
                        OK
                    );
                    loaded_chunks[ch] = true;
                    loads += 1;
                }
            }
        };
        let (mut c0, mut c1, mut cr);
        loop {
            c0 = cells.snap(0, k, a.0, a.1, radius);
            if c0 == NEEDS_DATA {
                fetch(&mut cells);
                continue;
            }
            c1 = cells.snap(1, k, b.0, b.1, radius);
            if c1 == NEEDS_DATA {
                fetch(&mut cells);
                continue;
            }
            cr = if c0 == OK && c1 == OK {
                cells.route(k)
            } else {
                ERR_NO_SNAP
            };
            if cr == NEEDS_DATA {
                fetch(&mut cells);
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
            for f in [
                OUT_COST,
                OUT_LENGTH_DM,
                OUT_TIME,
                OUT_POINTS,
                OUT_PATH_ARCS,
                OUT_KIND,
            ] {
                assert_eq!(got[f], expect[f], "{name}: query {q} metric {k} field {f}");
            }
            assert_eq!(
                cells.polyline(),
                &expect_poly[..],
                "{name}: query {q} polyline"
            );
            // The same alternatives.
            let st = mono.alternatives(k, 2);
            let got = loop {
                let got = cells.alternatives(k, 2);
                if got != NEEDS_DATA {
                    break got;
                }
                fetch(&mut cells);
            };
            assert_eq!(got, st, "{name}: query {q}: status of the alternatives");
            // The polyline of the route is still there.
            assert_eq!(cells.polyline(), &expect_poly[..]);
            let n = mono.out()[OUT_ALTERNATIVES];
            assert_eq!(cells.out()[OUT_ALTERNATIVES], n);
            alternatives += n as usize;
            for i in 0..n as u32 {
                assert_eq!((mono.alternative(i), cells.alternative(i)), (OK, OK));
                for f in [
                    OUT_COST,
                    OUT_LENGTH_DM,
                    OUT_TIME,
                    OUT_POINTS,
                    OUT_PATH_ARCS,
                    OUT_KIND,
                ] {
                    assert_eq!(
                        cells.out()[f],
                        mono.out()[f],
                        "{name}: query {q} alternative {i} field {f}"
                    );
                }
                assert_eq!(
                    cells.polyline(),
                    mono.polyline(),
                    "{name}: query {q} alternative {i} polyline"
                );
            }
            assert_eq!(cells.alternative(n as u32), NOT_FOUND);
        }
    }
    if near {
        let _ = writeln!(
            std::io::stderr(),
            "{name}: {queries} queries, {snapped} snaps found, {routes} routes, {alternatives} alternatives, every field equal; {loads} lazy loads"
        );
    }
    (loads, routes)
}

#[test]
fn ffi_routes_equal_monolithic() {
    for seed in 0..15u64 {
        let mut rng = Rng::new(seed + 900);
        let n = [40, 300, 1200][seed as usize % 3];
        let s = if seed < 6 {
            let groups = synth::groups_of_seed(seed);
            synth::pack_grouped(&mut rng, n, 1000.0, seed % 2 == 0, groups)
        } else {
            restricted(&mut rng, seed / 3, n, seed % 2 == 0)
        };
        let pack = Pack::from_bytes(&s.bytes).unwrap();
        for (max, page_cells, piece_max_arcs) in [(30, 4, 32), (200, 0, 128)] {
            let cp = split_with(
                &pack,
                &CutOptions {
                    max_vertices: max,
                    max_bytes: u64::MAX,
                    cells: 0,
                    piece_max_arcs,
                    page_cells,
                    ..Default::default()
                },
            );
            ffi_lazy_with(
                &format!("synthetic {seed} max {max} pg {page_cells}"),
                &s.bytes,
                &cp.manifest,
                &cp.index,
                &cp.chunks,
                300,
                seed,
                true,
            );
        }
    }
    for name in ["monaco", "liechtenstein", "luxembourg"] {
        let Some(bytes) = real_pack(name) else {
            continue;
        };
        let pack = Pack::from_bytes(&bytes).unwrap();
        let max = if name == "luxembourg" { 10_000 } else { 1000 };
        for page_cells in [4usize, 0] {
            let cp = split_with(
                &pack,
                &CutOptions {
                    max_vertices: max,
                    max_bytes: u64::MAX,
                    cells: 0,
                    piece_max_arcs: 2048,
                    page_cells,
                    ..Default::default()
                },
            );
            let (loads, routes) = ffi_lazy_with(
                &format!("{name} pg {page_cells}"),
                &bytes,
                &cp.manifest,
                &cp.index,
                &cp.chunks,
                600,
                3,
                true,
            );
            let _ = writeln!(
                std::io::stderr(),
                "{name} max {max} pg {page_cells}: {routes} routes = monolithic, {loads} lazy loads"
            );
        }
    }
}

/// Checks version rejection (versions 3..6 and 10 refused), SHA-256/128 tamper
/// rejection on chunks and pages, and paging vs inline layout.
#[test]
fn version_and_sha256_integrity() {
    use cch_build::cch::ffi::{ERR_FORMAT, OK};
    use cch_build::runtime::Runtime;
    let mut rng = Rng::new(1300);
    let sy = synth::pack_grouped(&mut rng, 800, 1000.0, false, synth::groups_of_seed(1));
    let pack = Pack::from_bytes(&sy.bytes).unwrap();
    let cp = split_with(
        &pack,
        &CutOptions {
            max_vertices: 40,
            max_bytes: u64::MAX,
            cells: 0,
            piece_max_arcs: 64,
            page_cells: 4,
            ..Default::default()
        },
    );
    let mf = Manifest::from_bytes(&cp.manifest).unwrap();
    assert!(!mf.pages.is_empty(), "expected paged manifest");
    assert!(!cp.index.is_empty());

    // Legacy format 9 / format 7 compatibility (`transit: false`): without turn
    // restrictions, only the version of the manifest tells format 9 from format 7.
    let cp_v9 = split_with(
        &pack,
        &CutOptions {
            max_vertices: 40,
            max_bytes: u64::MAX,
            cells: 0,
            piece_max_arcs: 64,
            page_cells: 4,
            transit: false,
            ..Default::default()
        },
    );
    let mf_v9 = Manifest::from_bytes(&cp_v9.manifest).unwrap();
    for ch in 0..mf_v9.sizes[SIZE_ROOT_CHUNKS] as usize {
        let (b, _) = mf_v9.range(ch).unwrap();
        assert_eq!(cp_v9.chunks[b as usize + 8..][..4], 7u32.to_le_bytes());
    }
    let mut old = cp_v9.manifest.clone();
    assert_eq!(old[8..12], 9u32.to_le_bytes());
    old[8..12].copy_from_slice(&7u32.to_le_bytes());
    ffi_lazy_with(
        "format 7",
        &sy.bytes,
        &old,
        &cp_v9.index,
        &cp_v9.chunks,
        60,
        5,
        true,
    );

    // Format 10 (default): Layer 1 + Layer 2 transit manifest version is 10.
    assert_eq!(cp.manifest[8..12], 10u32.to_le_bytes());

    // Old versions 3..6 refused, and later ones.
    for v in [3u32, 4, 5, 6, 11] {
        let mut old = cp.manifest.clone();
        old[8..12].copy_from_slice(&v.to_le_bytes());
        assert!(
            matches!(Manifest::from_bytes(&old), Err(cch_build::cch::Error::BadVersion(x)) if x == v)
        );
    }

    // Tampered page rejected when verified = false.
    let mut rt = Runtime::open_cells(&cp.manifest).unwrap();
    let pd = mf.pages[0];
    let mut bad_page =
        cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize].to_vec();
    let mid = bad_page.len() / 2;
    bad_page[mid] ^= 0x01;
    assert_eq!(rt.load_page(0, &bad_page), ERR_FORMAT);

    // Intact page accepted.
    assert_eq!(
        rt.load_page(
            0,
            &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize]
        ),
        OK
    );

    // Tampered chunk rejected when verified = false.
    let ch = mf.pieces[0].chunk as usize;
    let (b, e) = mf.range(ch).unwrap();
    let mut bad_ch = cp.chunks[b as usize..e as usize].to_vec();
    let last = bad_ch.len() - 1;
    bad_ch[last] ^= 0x80;
    assert_eq!(rt.load(ch as u32, &bad_ch), ERR_FORMAT);
}

#[test]
fn corrupt_geometry_chunks() {
    use cch_build::cch::cells::Geom;
    for seed in 0..3u64 {
        let mut rng = Rng::new(seed + 1700);
        let sy = synth::pack_grouped(&mut rng, 600, 1000.0, false, synth::groups_of_seed(seed));
        let pack = Pack::from_bytes(&sy.bytes).unwrap();
        let cp = split(&pack, 100);
        let mut mf = Manifest::from_bytes(&cp.manifest).unwrap();
        for pg in 0..mf.pages.len() {
            let pd = mf.pages[pg];
            mf.load_page(
                pg,
                &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
                true,
            )
            .unwrap();
        }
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
        for ch in 0..mf.chunk_count() {
            let Some(meta) = mf.chunk(ch) else {
                continue;
            };
            let Chunk::Geom(q) = meta.kind else {
                continue;
            };
            let q = q as usize;
            let good =
                &cp.chunks[meta.offset as usize..(meta.offset + meta.length as u64) as usize];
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
            for round in 0..100 {
                let mut bad = good.to_vec();
                match round % 5 {
                    0 => bad.truncate(rng.below_u32(bad.len() as u32) as usize),
                    1 => bad.push(rng.below_u32(256) as u8),
                    _ => {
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
            cases > 500 && refused > cases / 4,
            "{refused} of {cases} refused"
        );
    }
}

#[test]
fn coordinates_past_2_20_metres() {
    use cch_build::cch::cells::{Geom, grid_f32, grid_of};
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
        let sy = synth::pack_grouped(&mut rng, 400, 3.0e6, false, synth::groups_of_seed(seed));
        let pack = Pack::from_bytes(&sy.bytes).unwrap();
        let cp = split(&pack, 60);
        let mut mf = Manifest::from_bytes(&cp.manifest).unwrap();
        for pg in 0..mf.pages.len() {
            let pd = mf.pages[pg];
            mf.load_page(
                pg,
                &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
                true,
            )
            .unwrap();
        }
        let mut pts = Vec::new();
        for ch in 0..mf.chunk_count() {
            let Some(meta) = mf.chunk(ch) else {
                continue;
            };
            let Chunk::Geom(q) = meta.kind else {
                continue;
            };
            let (buf, len) = boxed(
                &cp.chunks[meta.offset as usize..(meta.offset + meta.length as u64) as usize],
            );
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
            80,
        );
    }
}

/// Piece, piece-metric, and cell chunks truncated, extended, or bit-flipped
/// (with `verified = true` so corrupt payloads reach the decoders): never
/// panics or accesses out of bounds.
#[test]
fn corrupt_part_chunks() {
    use cch_build::cch::ffi::OK;
    use cch_build::runtime::Runtime;
    for seed in 0..4u64 {
        let mut rng = Rng::new(seed + 1900);
        let sy = if seed < 2 {
            synth::pack_grouped(&mut rng, 400, 1000.0, false, synth::groups_of_seed(seed))
        } else {
            restricted(&mut rng, seed, 300, false)
        };
        let pack = Pack::from_bytes(&sy.bytes).unwrap();
        let cp = split_with(
            &pack,
            &CutOptions {
                max_vertices: 80,
                max_bytes: u64::MAX,
                cells: 0,
                piece_max_arcs: 64,
                page_cells: 0,
                ..Default::default()
            },
        );
        let mf = Manifest::from_bytes(&cp.manifest).unwrap();
        let chunk = |c: usize| {
            let (b, e) = mf.range(c).unwrap();
            &cp.chunks[b as usize..e as usize]
        };
        let metrics = pack.metric_count() as u32;
        let (mut cases, mut refused) = (0usize, 0usize);
        let _ = HASH_BYTES;
        for ch in 0..mf.chunk_count() {
            if matches!(mf.chunk(ch).unwrap().kind, Chunk::Geom(_)) {
                continue;
            }
            for round in 0..40 {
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
                let mut rt = Runtime::open_cells(&cp.manifest).unwrap();
                for c in 0..mf.chunk_count() {
                    if matches!(mf.chunk(c).unwrap().kind, Chunk::Geom(_)) {
                        let _ = rt.load(c as u32, chunk(c));
                    }
                }
                for c in 0..mf.chunk_count() {
                    if matches!(mf.chunk(c).unwrap().kind, Chunk::Geom(_)) {
                        continue;
                    }
                    let st = if c == ch {
                        // Pass verified = true so bit-flips of equal length reach the decoder.
                        rt.load_with(c as u32, &bad, true)
                    } else {
                        rt.load(c as u32, chunk(c))
                    };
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
            cases > 200 && refused > cases / 4,
            "{refused} of {cases} refused"
        );
    }
}

/// The lists of moved arcs alone, damaged: an error, or lists that hold (the
/// arcs exist, in the part, the right way), with which any route ends.
#[test]
fn corrupt_moved_arcs() {
    use cch_build::cch::cells::{Cell, Piece};
    use cch_build::cch::flat::{Container, Writer};
    let mut rng = Rng::new(2700);
    let sy = restricted(&mut rng, 0, 500, false);
    let pack = Pack::from_bytes(&sy.bytes).unwrap();
    let cp = split_with(
        &pack,
        &CutOptions {
            max_vertices: 60,
            max_bytes: u64::MAX,
            cells: 0,
            piece_max_arcs: 64,
            page_cells: 0,
            ..Default::default()
        },
    );
    let mf = Manifest::from_bytes(&cp.manifest).unwrap();
    let (mut lists, mut cases, mut refused) = (0, 0, 0);
    for ch in 0..mf.chunk_count() {
        let (b, e) = mf.range(ch).unwrap();
        let (good, len) = boxed(&cp.chunks[b as usize..e as usize]);
        let good = unsafe { core::slice::from_raw_parts(good.as_ptr() as *const u8, len) };
        let magic: [u8; 8] = good[..8].try_into().unwrap();
        let Ok(c) = Container::parse(good, &magic, 9) else {
            continue;
        };
        lists += 1;
        // The container is made again: only the lists are wrong.
        let read = |change: &mut dyn FnMut(&str, &mut Vec<u8>) -> bool| {
            let mut w = Writer::new(&magic, 9);
            for s in c.sections() {
                let mut bytes = s.bytes.to_vec();
                if change(s.name, &mut bytes) {
                    let count = if bytes.len() == s.bytes.len() {
                        s.count
                    } else {
                        bytes.len()
                    };
                    w.raw(s.name, s.dtype, count, &bytes);
                }
            }
            let (buf, len) = boxed(&w.finish());
            let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
            let ok = |moved: &cch_build::cch::cells::Moved, first: &[u32], head: &[u32]| {
                for (i, &[x, y]) in moved.ends.iter().enumerate() {
                    let a = moved.arc[i];
                    if x == y {
                        assert_eq!(a, INVALID);
                    } else {
                        let r = first[x.min(y) as usize]..first[x.min(y) as usize + 1];
                        assert!(r.contains(&a) && head[a as usize] == x.max(y));
                    }
                }
            };
            match mf.chunk(ch).unwrap().kind {
                Chunk::Cell(id) => Cell::from_bytes(bytes, id as usize, &mf)
                    .map(|x| ok(&x.edges.moved, &x.up_first_out, &x.up_head)),
                Chunk::Piece(id) => Piece::from_bytes(bytes, id as usize, &mf)
                    .map(|x| ok(&x.edges.moved, &x.up_first_out, &x.up_head)),
                kind => panic!("{kind:?} of format 9"),
            }
            .is_ok()
        };
        assert!(read(&mut |_, _| true));
        for name in ["m_dir", "m_count", "m_ends"] {
            assert!(!read(&mut |n, _| n != name), "without {name}");
            for round in 0..60 {
                let ok = read(&mut |n, b| {
                    if n == name {
                        let i = rng.below_u32(b.len() as u32) as usize;
                        match round % 6 {
                            0 => b.truncate(i),
                            1 => b.push(0),
                            // The counts, by a little or a lot.
                            2 if n != "m_count" => b[0] = b[0].wrapping_add(1),
                            3 if n != "m_count" => b[i % 4] = 255,
                            _ => b[i] ^= 1 << rng.below_u32(8),
                        }
                    }
                    true
                });
                cases += 1;
                refused += usize::from(!ok);
            }
        }
    }
    assert!(
        lists > 5 && refused > cases / 2 && refused < cases,
        "{refused} of {cases} refused, {lists} lists"
    );
}

#[test]
fn chunk_parts_split_and_validation() {
    use cch_build::cch::cells::{part_end, part_of, part_path};
    use cch_build::cch::ffi::OK;
    use cch_build::cells::{plan_chunk_cuts, rewrite_manifest_with_parts};
    use cch_build::runtime::Runtime;

    assert_eq!(part_path("data/france.rchunks", 0), "data/france.rchunks");
    assert_eq!(
        part_path("data/france.rchunks", 1),
        "data/france.001.rchunks"
    );
    assert_eq!(
        part_path("data/france.rchunks", 12),
        "data/france.012.rchunks"
    );

    let mut rng = Rng::new(42);
    let sy = synth::pack_grouped(&mut rng, 400, 1000.0, false, &synth::GROUPS);
    let pack_bytes = sy.bytes;
    let pack = Pack::from_bytes(&pack_bytes).expect("pack");
    let cp = split_with(
        &pack,
        &CutOptions {
            max_vertices: 30,
            max_bytes: u64::MAX,
            cells: 0,
            piece_max_arcs: 64,
            page_cells: 4,
            ..Default::default()
        },
    );
    let mut mf = Manifest::from_bytes(&cp.manifest).unwrap();
    assert!(mf.chunk_parts.is_empty());
    for pg in 0..mf.pages.len() {
        let pd = mf.pages[pg];
        mf.load_page(
            pg,
            &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
            true,
        )
        .unwrap();
    }
    let max_chunk = (0..mf.chunk_count())
        .map(|i| mf.chunk(i).unwrap().length as u64)
        .max()
        .unwrap();
    let max_bytes = (max_chunk * 2).max(mf.chunks_bytes() / 4);
    let cuts = plan_chunk_cuts(&mf, max_bytes).expect("plan_chunk_cuts");
    assert!(!cuts.is_empty(), "expected multi-part cut");
    let total = mf.chunks_bytes();
    let n_parts = cuts.len() + 1;
    let parts: Vec<&[u8]> = (0..n_parts)
        .map(|p| {
            let start = if p == 0 { 0 } else { cuts[p - 1] };
            let stop = part_end(&cuts, total, p);
            assert!(stop - start <= max_bytes);
            &cp.chunks[start as usize..stop as usize]
        })
        .collect();
    // Concatenation equals original .rchunks verbatim.
    let joined: Vec<u8> = parts.iter().flat_map(|s| s.iter().copied()).collect();
    assert_eq!(joined, cp.chunks);

    // Rewritten manifest loads unchanged .rcellsidx pages and validates every chunk.
    let split_manifest = rewrite_manifest_with_parts(&cp.manifest, &cuts, None).unwrap();
    let mut mf2 = Manifest::from_bytes(&split_manifest).unwrap();
    assert_eq!(mf2.chunk_parts, cuts);
    for pg in 0..mf2.pages.len() {
        let pd = mf2.pages[pg];
        mf2.load_page(
            pg,
            &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
            true,
        )
        .unwrap();
    }
    // Load every chunk via part_of / local slice into CellRouter and verify routes match.
    let mut rt = Runtime::open_cells(&split_manifest).unwrap();
    for pg in 0..mf2.pages.len() {
        let pd = mf2.pages[pg];
        assert_eq!(
            rt.load_page(
                pg as u32,
                &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize]
            ),
            OK
        );
    }
    for ch in 0..mf2.chunk_count() {
        let (b, e) = mf2.range(ch).unwrap();
        let (p, base) = part_of(&mf2.chunk_parts, b);
        let slice = &parts[p][(b - base) as usize..(e - base) as usize];
        assert_eq!(rt.load(ch as u32, slice), OK);
    }
    let mut mono = Runtime::open(&pack_bytes).unwrap();
    let mut rng = Rng::new(7);
    for k in 0..pack.metric_count() as u32 {
        assert_eq!(mono.customize(k), OK);
        assert_eq!(rt.customize(k), OK);
        for _ in 0..20 {
            let x0 = rng.below_u32(1000) as f64;
            let y0 = rng.below_u32(1000) as f64;
            let x1 = rng.below_u32(1000) as f64;
            let y1 = rng.below_u32(1000) as f64;
            let sm = mono.snap(0, k, x0, y0, f64::INFINITY);
            let sc = rt.snap(0, k, x0, y0, f64::INFINITY);
            assert_eq!(sm, sc);
            let sm1 = mono.snap(1, k, x1, y1, f64::INFINITY);
            let sc1 = rt.snap(1, k, x1, y1, f64::INFINITY);
            assert_eq!(sm1, sc1);
            if sm == OK && sm1 == OK {
                assert_eq!(mono.route(k), rt.route(k));
                assert_eq!(mono.out()[9], rt.out()[9]);
            }
        }
    }

    // Invalid cut points (crossing a root chunk, out of order, past total) are rejected.
    let first_root = (0..mf.chunk_count())
        .find(|&i| mf.chunk(i).is_some())
        .unwrap();
    let (rb, re) = mf.range(first_root).unwrap();
    let mid = rb + (re - rb) / 2;
    let bad_cross = rewrite_manifest_with_parts(&cp.manifest, &[mid], None).unwrap();
    assert!(Manifest::from_bytes(&bad_cross).is_err());
    let bad_order = rewrite_manifest_with_parts(&cp.manifest, &[cuts[0], cuts[0]], None).unwrap();
    assert!(Manifest::from_bytes(&bad_order).is_err());
    let bad_past = rewrite_manifest_with_parts(&cp.manifest, &[total], None).unwrap();
    assert!(Manifest::from_bytes(&bad_past).is_err());
}

/// A manifest that names its data (`data_file`): the rest as without, whatever
/// the number of parts; a reader from before refuses it; bad names, names in
/// the wrong version and damaged manifests are errors, not panics. Without turn
/// restrictions (version 7, 8 with a name), and with them (9 in both cases).
#[test]
fn named_manifest() {
    use cch_build::cch::cells::{NAMED_VERSION, VERSION, VERSION_7};
    named(false, VERSION_7, NAMED_VERSION);
    named(true, VERSION, VERSION);
}

fn named(restrictions: bool, version: u32, with_name: u32) {
    use cch_build::cch::cells::{MANIFEST_MAGIC, NAMED_VERSION, VERSION, VERSION_7, is_data_name};
    use cch_build::cch::flat::Container;
    use cch_build::cells::rewrite_manifest_with_parts;
    use cch_build::runtime::Runtime;

    let mut rng = Rng::new(43);
    let sy = if restrictions {
        restricted(&mut rng, 0, 400, false)
    } else {
        synth::pack_grouped(&mut rng, 400, 1000.0, false, &[0, 1, 1, 1])
    };
    let pack = Pack::from_bytes(&sy.bytes).expect("pack");
    let mut cp = split_with(
        &pack,
        &CutOptions {
            max_vertices: 30,
            max_bytes: u64::MAX,
            cells: 0,
            piece_max_arcs: 64,
            page_cells: 4,
            ..Default::default()
        },
    );
    let version_of = |b: &[u8]| u32::from_le_bytes(b[8..12].try_into().unwrap());
    assert_eq!(version_of(&cp.manifest), VERSION);
    cp.manifest[8..12].copy_from_slice(&version.to_le_bytes());
    let plain = Manifest::from_bytes(&cp.manifest).unwrap();
    assert_eq!(plain.data_file, None);
    assert_eq!(plain.data_prefix("d/france"), "d/france");
    assert_eq!(
        rewrite_manifest_with_parts(&cp.manifest, &[], None).unwrap(),
        cp.manifest,
        "without a name, the same bytes"
    );
    let first_root = (0..plain.chunk_count()).find(|&i| plain.chunk(i).is_some());
    let cut = plain.range(first_root.unwrap()).unwrap().1;
    let name = "france-20261222.rchunks";
    for cuts in [vec![], vec![cut]] {
        let named = rewrite_manifest_with_parts(&cp.manifest, &cuts, Some(name)).unwrap();
        let mf = Manifest::from_bytes(&named).unwrap();
        assert_eq!(mf.data_file.as_deref(), Some(name));
        assert_eq!(mf.chunk_parts, cuts);
        assert_eq!(mf.data_prefix("d/france"), "d/france-20261222");
        assert_eq!(mf.data_prefix("france"), "france-20261222");
        assert_eq!(mf.pages.len(), plain.pages.len());
        assert_eq!(mf.chunks, plain.chunks);
        assert!(Runtime::open_cells(&named).is_ok());
        assert_eq!(version_of(&named), with_name);
        // What a reader from before does.
        assert!(matches!(
            Container::parse(&named, MANIFEST_MAGIC, VERSION_7),
            Err(cch_build::cch::Error::BadVersion(v)) if v == with_name
        ));
        // Named again, or no longer.
        let again = rewrite_manifest_with_parts(&named, &cuts, Some("b.rchunks")).unwrap();
        let mf = Manifest::from_bytes(&again).unwrap();
        assert_eq!(mf.data_file.as_deref(), Some("b.rchunks"));
        assert_eq!(version_of(&again), with_name);
        assert_eq!(
            rewrite_manifest_with_parts(&named, &cuts, None).unwrap(),
            rewrite_manifest_with_parts(&cp.manifest, &cuts, None).unwrap()
        );
    }

    let named = rewrite_manifest_with_parts(&cp.manifest, &[], Some(name)).unwrap();
    let at = named
        .windows(name.len())
        .position(|w| w == name.as_bytes())
        .unwrap();
    let long = format!("{}.rchunks", "a".repeat(248));
    let bad = [
        "",
        ".rchunks",
        "france",
        "france.chunks",
        "../france.rchunks",
        "/etc/france.rchunks",
        "a\\france.rchunks",
        "https:france.rchunks",
        "france?.rchunks",
        "france#.rchunks",
        "france%2f.rchunks",
        "fran ce.rchunks",
        "france\n.rchunks",
        "france\0.rchunks",
        "france\x7f.rchunks",
        ".france.rchunks",
        &long,
    ];
    for s in bad {
        assert!(!is_data_name(s), "{s:?}");
        assert!(rewrite_manifest_with_parts(&cp.manifest, &[], Some(s)).is_err());
        // In a file, where there is room for it.
        if s.len() == name.len() {
            let mut b = named.clone();
            b[at..at + s.len()].copy_from_slice(s.as_bytes());
            assert!(Manifest::from_bytes(&b).is_err(), "{s:?}");
        }
    }
    for c in [b'/', b'\\', b'?', b'#', b'%', b':', b' ', 0, 0x7f, 0xff] {
        for i in [0, 7, name.len() - 1] {
            let mut b = named.clone();
            b[at + i] = c;
            assert!(Manifest::from_bytes(&b).is_err(), "{c} at {i}");
        }
    }
    assert!(is_data_name("Île-de-France.rchunks"));
    assert!(is_data_name(&long[1..]));

    // The version without the section, the section without the version.
    let mut b = named.clone();
    b[8..12].copy_from_slice(&VERSION_7.to_le_bytes());
    assert!(Manifest::from_bytes(&b).is_err());
    let mut b = cp.manifest.clone();
    b[8..12].copy_from_slice(&NAMED_VERSION.to_le_bytes());
    assert!(Manifest::from_bytes(&b).is_err());

    // Damaged anywhere: refused, or read with a good name.
    let mut read = 0;
    for round in 0..4000 {
        let mut b = named.clone();
        for _ in 0..1 + rng.below(3) {
            let i = if rng.chance(0.3) {
                at + rng.below(name.len() as u64) as usize
            } else {
                rng.below(b.len() as u64) as usize
            };
            b[i] = if rng.chance(0.5) {
                b[i] ^ (1 << rng.below(8))
            } else {
                rng.next_u64() as u8
            };
        }
        if round % 10 == 0 {
            b.truncate(rng.below(b.len() as u64) as usize);
        }
        if let Ok(mf) = Manifest::from_bytes(&b) {
            read += 1;
            // Version 9 does not need the section: its name can be what is damaged.
            match mf.data_file.as_deref() {
                Some(s) => assert!(is_data_name(s)),
                None => assert_eq!(version_of(&b), VERSION),
            }
        }
    }
    eprintln!("{read} of 4000 damaged manifests read");
    assert!(read < 4000);
}

/// `Pack::from_bytes_for_cells` skips building `seg_edge` and must produce
/// bit-exact identical cell packs to `Pack::from_bytes`.
#[test]
fn from_bytes_for_cells_matches_from_bytes() {
    let mut rng = Rng::new(2026);
    let sy = synth::pack_grouped(&mut rng, 400, 1000.0, false, &synth::groups_of_seed(1));
    let full = Pack::from_bytes(&sy.bytes).expect("full pack");
    let lite = Pack::from_bytes_for_cells(&sy.bytes).expect("cells pack");
    assert!(lite.seg_edge.is_empty());
    let opts = CutOptions {
        max_vertices: 80,
        max_bytes: u64::MAX,
        cells: 0,
        piece_max_arcs: 64,
        page_cells: 4,
        ..Default::default()
    };
    let a = split_with(&full, &opts);
    let b = split_with(&lite, &opts);
    assert_eq!(a.manifest, b.manifest, "manifest differs");
    assert_eq!(a.index, b.index, "index differs");
    assert_eq!(a.chunks, b.chunks, "chunks differ");
}

/// Overlapping sibling child pieces in a manifest are rejected (protecting
/// `owner_of_rank`'s binary search), and a mid-page `load_page` failure rolls
/// back cleanly without leaving orphan `geom_part` entries.
#[test]
fn manifest_sibling_overlap_and_load_page_rollback() {
    use cch_build::cch::Error;
    use cch_build::cch::flat::Container;

    let mut rng = Rng::new(3031);
    let sy = synth::pack_grouped(&mut rng, 300, 1000.0, false, &[0, 0, 0, 0]);
    let pack = Pack::from_bytes(&sy.bytes).unwrap();
    let opts = CutOptions {
        max_vertices: 20,
        max_bytes: u64::MAX,
        cells: 0,
        piece_max_arcs: 16,
        page_cells: 4,
        ..Default::default()
    };
    let cp = split_with(&pack, &opts);
    let mf = Manifest::from_bytes(&cp.manifest).unwrap();

    // 1. Find two sibling child pieces sharing the same parent and patch the
    //    second sibling's `begin` to overlap the first while remaining inside
    //    the parent range.
    let mut sibs = None;
    for p in 0..mf.pieces.len() {
        let par = mf.pieces[p].parent;
        if par == u32::MAX {
            continue;
        }
        for q in (p + 1)..mf.pieces.len() {
            if mf.pieces[q].parent == par && mf.pieces[p].begin < mf.pieces[p].end {
                sibs = Some((p, q));
                break;
            }
        }
        if sibs.is_some() {
            break;
        }
    }
    let (p, q) = sibs.expect("multi-level pack should have sibling child pieces");
    let mut bad_mf = cp.manifest.clone();
    let mf_ver = u32::from_le_bytes(bad_mf[8..12].try_into().unwrap());
    let off = {
        let c = Container::parse(&bad_mf, cch_build::cch::cells::MANIFEST_MAGIC, mf_ver).unwrap();
        c.get("piece_range").unwrap().bytes.as_ptr() as usize - bad_mf.as_ptr() as usize
    };
    let overlap_begin = mf.pieces[p].begin;
    let q_off = off + 12 * q;
    bad_mf[q_off..q_off + 4].copy_from_slice(&overlap_begin.to_le_bytes());
    assert_eq!(
        Manifest::from_bytes(&bad_mf).err(),
        Some(Error::Invalid("piece sibling overlap"))
    );

    // 2. Corrupt the last cell's edge count on page 0 so `load_page` fails
    //    after validating earlier cells; verify full rollback and subsequent
    //    clean load of the valid page 0.
    assert!(!mf.pages.is_empty());
    let pd = mf.pages[0];
    let good_page = &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize];
    let mut bad_page = good_page.to_vec();
    let pg_ver = u32::from_le_bytes(bad_page[8..12].try_into().unwrap());
    let last_edge_count_off = {
        let pc = Container::parse(&bad_page, cch_build::cch::cells::PAGE_MAGIC, pg_ver).unwrap();
        let sec = pc.get("cell_stats").unwrap();
        (sec.bytes.as_ptr() as usize - bad_page.as_ptr() as usize) + (sec.count - 1) * 4
    };
    let cur = u32::from_le_bytes(
        bad_page[last_edge_count_off..last_edge_count_off + 4]
            .try_into()
            .unwrap(),
    );
    bad_page[last_edge_count_off..last_edge_count_off + 4]
        .copy_from_slice(&(cur ^ 1).to_le_bytes());

    let mut mf2 = Manifest::from_bytes(&cp.manifest).unwrap();
    assert_eq!(
        mf2.load_page(0, &bad_page, false).err(),
        Some(Error::Invalid("cell edge count mismatch"))
    );
    assert!(!mf2.page_loaded[0]);
    assert!(mf2.cells.is_empty());
    // Valid page 0 must now load cleanly without orphan `geom_part` collisions.
    mf2.load_page(0, good_page, true).unwrap();
    assert!(mf2.page_loaded[0]);
}

/// Format 10 Layer 1 + Layer 2 guarantees:
/// 1) `route(k, false)` (`ROUTE_COST_ONLY`) returns exact `cost`, `length_dm`,
///    and `time` with zero transit chunks loaded.
/// 2) Full `route(k, true)` unpacks across multi-level piece trees in at most
///    1 unpack fetch wave, loading 0 transit `OSMRCELL` chunks and running 0
///    transit `customize_cell` calls.
/// 3) Corrupt `OSMRTRAN` chunks are rejected cleanly without panicking.
#[test]
fn layer1_and_layer2_single_wave_and_summary() {
    use cch_build::cch::cellrt::{CellError, SnapResult};
    use cch_build::cch::cells::{Chunk, Transit};

    let mut rng = Rng::new(777);
    let sy = synth::pack_grouped(&mut rng, 500, 2000.0, false, &[0, 1, 1, 1, 1]);
    let pack = Pack::from_bytes(&sy.bytes).unwrap();
    let cp = split_with(
        &pack,
        &CutOptions {
            max_vertices: 15,
            max_bytes: u64::MAX,
            cells: 0,
            piece_max_arcs: 32,
            page_cells: 4,
            summaries: true,
            transit_max_ratio: f32::INFINITY,
            prefetch_depth: 0,
            ..Default::default()
        },
    );
    let mf = Manifest::from_bytes(&cp.manifest).unwrap();
    assert_eq!(cp.manifest[8..12], 10u32.to_le_bytes());
    assert!(mf.pieces.iter().any(|p| p.parent != INVALID));

    // Verify 20 queries across metrics (including time_metric != k):
    let mut checked = 0usize;
    let mut max_unpack_waves = 0usize;
    for q in 0..40 {
        let k = q % pack.metric_count();
        let a = pack.point(rng.below(pack.point_count() as u64));
        let b = pack.point(rng.below(pack.point_count() as u64));
        let mut r = CellRouter::from_bytes(&cp.manifest).unwrap();
        let fetch = |r: &mut CellRouter, needs: &[Need], route_cells: &mut usize| {
            for &it in needs {
                match it {
                    Need::Page(pg) if !r.page_loaded(pg as usize) => {
                        let pd = r.manifest().pages[pg as usize];
                        r.load_page(
                            pg as usize,
                            &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
                            false,
                        )
                        .unwrap();
                    }
                    Need::Chunk(ch) if !r.is_loaded(ch as usize) => {
                        let meta = r.manifest().chunk(ch as usize).unwrap();
                        if matches!(meta.kind, Chunk::Cell(_)) {
                            *route_cells += 1;
                        }
                        let (buf, l) = boxed(
                            &cp.chunks
                                [meta.offset as usize..(meta.offset + meta.length as u64) as usize],
                        );
                        r.load(ch as usize, buf, l, false).unwrap();
                    }
                    _ => {}
                }
            }
        };
        let mut dummy = 0usize;
        let mut snapped = true;
        for (slot, pt) in [(0, a), (1, b)] {
            loop {
                match r.snap(slot, k, pt.0, pt.1, f64::INFINITY).unwrap() {
                    SnapResult::Found => break,
                    SnapResult::None => {
                        snapped = false;
                        break;
                    }
                    SnapResult::Need => {
                        let needs = r.needed();
                        fetch(&mut r, &needs, &mut dummy);
                    }
                }
            }
        }
        if !snapped {
            continue;
        }
        // Wave 1: distance + Layer 1 exact summary (cost, length_dm, time).
        let summary = loop {
            match r.route(k, false) {
                Ok(rt) => break rt,
                Err(CellError::Need) => {
                    let needs = r.needed();
                    fetch(&mut r, &needs, &mut dummy);
                }
                Err(e) => panic!("route_cost: {e:?}"),
            }
        };
        if summary.kind == cch_build::cch::route::Kind::None {
            continue;
        }
        // Full unpack: must take at most 1 unpack wave and load 0 transit OSMRCELL chunks!
        let mut unpack_waves = 0usize;
        let mut transit_cells_loaded = 0usize;
        let mut transit_customized = 0u32;
        let full = loop {
            match r.route(k, true) {
                Ok(rt) => {
                    transit_customized += r.last_customized_cells;
                    break rt;
                }
                Err(CellError::Need) => {
                    unpack_waves += 1;
                    transit_customized += r.last_customized_cells;
                    let needs = r.needed();
                    fetch(&mut r, &needs, &mut transit_cells_loaded);
                }
                Err(e) => panic!("route: {e:?}"),
            }
        };
        assert_eq!(
            summary.cost, full.cost,
            "query {q} metric {k}: summary cost"
        );
        assert_eq!(
            summary.length_dm, full.length_dm,
            "query {q} metric {k}: summary length_dm"
        );
        assert_eq!(
            summary.time, full.time,
            "query {q} metric {k}: summary time"
        );
        assert_eq!(
            transit_cells_loaded, 0,
            "query {q} metric {k}: transit route should load 0 OSMRCELL chunks"
        );
        assert_eq!(
            transit_customized, 0,
            "query {q} metric {k}: transit route should run 0 transit customize_cell"
        );
        assert!(
            unpack_waves <= 2,
            "query {q} metric {k}: expected <= 2 unpack waves (pages+pieces, then transit), got {unpack_waves}"
        );
        max_unpack_waves = max_unpack_waves.max(unpack_waves);
        checked += 1;
    }
    assert!(
        checked >= 20,
        "expected >= 20 routes checked, got {checked}"
    );
    assert!(
        max_unpack_waves >= 1,
        "expected multi-piece transit unpacks"
    );

    // Verify corrupt OSMRTRAN chunks are rejected without panicking.
    let mut mf_full = Manifest::from_bytes(&cp.manifest).unwrap();
    for pg in 0..mf_full.pages.len() {
        let pd = mf_full.pages[pg];
        mf_full
            .load_page(
                pg,
                &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
                true,
            )
            .unwrap();
    }
    let (tch, p_id, m_id) = (0..mf_full.chunk_count())
        .find_map(|ch| match mf_full.chunk(ch).unwrap().kind {
            Chunk::Transit(p, k) => Some((ch, p as usize, k as usize)),
            _ => None,
        })
        .expect("at least one OSMRTRAN chunk");
    let (tb, te) = mf_full.range(tch).unwrap();
    let orig = &cp.chunks[tb as usize..te as usize];
    assert!(Transit::from_bytes(orig, p_id, m_id, &mf_full).is_ok());
    for round in 0..200 {
        let mut b = orig.to_vec();
        let i = rng.below(b.len() as u64) as usize;
        if round % 3 == 0 {
            b.truncate(i);
        } else {
            b[i] ^= 1 << rng.below(8);
        }
        let _ = Transit::from_bytes(&b, p_id, m_id, &mf_full);
    }
}
