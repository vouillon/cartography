//! The routing runtime through its export table (`cch::ffi`), against the
//! oracles: snapping equals the exhaustive nearest segment, routes between
//! mid-edge positions equal Dijkstra on the graph with virtual endpoints,
//! polylines start and end at the snapped points, follow the shapes and
//! measure the route's length; no call after `rt_open` allocates, but
//! `rt_alternatives` to grow its buffers. On
//! synthetic packs and on the packs of `web/data/` built by
//! `osmq routing-pack` (skipped, visibly, when absent).

use cch_build::cch::ffi::*;
use cch_build::cch::pack::Pack;
use cch_build::oracle::{self, RouteOracle};
use cch_build::rng::Rng;
use cch_build::runtime::Runtime;
use cch_build::synth;
use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;
use std::collections::HashSet;
use std::io::Write;
use std::path::PathBuf;

// ---- Allocation counting (per thread: tests run in parallel) ----

struct Counting;

thread_local! {
    static ALLOCS: Cell<u64> = const { Cell::new(0) };
}

unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, l: Layout) -> *mut u8 {
        let _ = ALLOCS.try_with(|c| c.set(c.get() + 1));
        unsafe { System.alloc(l) }
    }
    unsafe fn dealloc(&self, p: *mut u8, l: Layout) {
        unsafe { System.dealloc(p, l) }
    }
    unsafe fn realloc(&self, p: *mut u8, l: Layout, n: usize) -> *mut u8 {
        let _ = ALLOCS.try_with(|c| c.set(c.get() + 1));
        unsafe { System.realloc(p, l, n) }
    }
}

#[global_allocator]
static GLOBAL: Counting = Counting;

fn allocs() -> u64 {
    ALLOCS.with(|c| c.get())
}

/// Runs `f`, adding its allocations to `count`.
fn counted<T>(count: &mut u64, f: impl FnOnce() -> T) -> T {
    let a = allocs();
    let r = f();
    *count += allocs() - a;
    r
}

// ---- Checks ----

/// How to measure a polyline on the ground, in decimetres.
enum Ground {
    /// Frame units are metres.
    Plane,
    /// Web Mercator metres from an origin `y`: scale by `cos(latitude)`, and
    /// to the haversine sphere of `routing/edges` lengths.
    Mercator { origin_y: f64 },
}

fn ground_dm(ground: &Ground, p: &[f32]) -> f64 {
    let mut l = 0.0;
    for w in p.as_chunks::<2>().0.windows(2) {
        let (ax, ay, bx, by) = (
            w[0][0] as f64,
            w[0][1] as f64,
            w[1][0] as f64,
            w[1][1] as f64,
        );
        let d = ((bx - ax).powi(2) + (by - ay).powi(2)).sqrt();
        l += match ground {
            Ground::Plane => d,
            Ground::Mercator { origin_y } => {
                let r = 6_378_137.0;
                let lat = 2.0 * (((ay + by) / 2.0 + origin_y) / r).exp().atan()
                    - std::f64::consts::FRAC_PI_2;
                d * lat.cos() * 6_371_008.8 / r
            }
        };
    }
    l * 10.0
}

#[derive(Default, Debug)]
struct Tally {
    queries: usize,
    snapped: usize,
    routes: usize,
    direct: usize,
    same_edge: usize,
    no_route: usize,
    other_times: usize,
    max_len_err: f64,
    allocs: u64,
}

/// A query point: uniform in the extent, or near a random segment.
fn query_point(rng: &mut Rng, pack: &Pack, extent: [f64; 4]) -> (f64, f64) {
    let u = |r: &mut Rng| r.below_u32(1 << 24) as f64 / (1 << 24) as f64;
    if rng.below_u32(5) < 3 {
        let (x, y) = (u(rng), u(rng));
        (
            extent[0] + x * (extent[2] - extent[0]),
            extent[1] + y * (extent[3] - extent[1]),
        )
    } else {
        let s = pack
            .snap_seg
            .get(rng.below_u32(pack.snap_seg.len() as u32) as usize);
        on_segment(rng, pack, s)
    }
}

fn on_segment(rng: &mut Rng, pack: &Pack, s: u64) -> (f64, f64) {
    let t = rng.below_u32(1001) as f64 / 1000.0;
    let (ax, ay) = pack.point(s);
    let (bx, by) = pack.point(s + 1);
    let off = |r: &mut Rng| (r.below_u32(2001) as f64 - 1000.0) / 1000.0;
    (ax + t * (bx - ax) + off(rng), ay + t * (by - ay) + off(rng))
}

fn check_snap(
    rt: &mut Runtime,
    pack: &Pack,
    slot: u32,
    k: u32,
    (x, y): (f64, f64),
    max: f64,
    t: &mut Tally,
) -> Option<(u32, f64)> {
    let st = counted(&mut t.allocs, || rt.snap(slot, k, x, y, max));
    let expected = oracle::snap(pack, k as usize, x, y, max);
    let o = rt.out();
    let rec = &o[OUT_SNAP + SNAP_LEN * slot as usize..][..SNAP_LEN];
    match expected {
        None => {
            assert_eq!(
                st, NOT_FOUND,
                "snap ({x}, {y}) metric {k}: found, expected none"
            );
            assert_eq!(rec[SNAP_FOUND], 0.0);
            None
        }
        Some((s, frac)) => {
            assert_eq!(st, OK, "snap ({x}, {y}) metric {k}");
            assert_eq!(rec[SNAP_FOUND], 1.0);
            assert_eq!(
                rec[SNAP_SEG],
                (s.seg - pack.shape_first.get(s.edge as usize)) as f64,
                "snap ({x}, {y}) metric {k}: segment in its edge"
            );
            assert_eq!(rec[SNAP_EDGE], s.edge as f64);
            assert_eq!((rec[SNAP_T], rec[SNAP_X], rec[SNAP_Y]), (s.t, s.x, s.y));
            assert_eq!(rec[SNAP_DIST], s.d2.sqrt());
            assert_eq!(rec[SNAP_FRAC], frac, "fraction");
            assert_eq!(
                (rec[SNAP_QX], rec[SNAP_QY], rec[SNAP_METRIC]),
                (x, y, k as f64)
            );
            let [u, v] = pack.edge_ends[s.edge as usize];
            assert_eq!((rec[SNAP_U], rec[SNAP_V]), (u as f64, v as f64));
            t.snapped += 1;
            Some((s.edge, frac))
        }
    }
}

/// How the runtime receives the pack.
#[derive(Clone, Copy)]
enum Open {
    /// Copied into an `rt_alloc` buffer (`rt_open`, the browser's way).
    Copy,
    /// Used in place (`rt_open_static`, as `cch route` does over a mapped
    /// file): here a leaked 8-aligned copy, standing for the mapping. Each
    /// metric's arrays are allocated at its first customisation.
    InPlace,
}

/// `bytes` in a leaked buffer aligned to 8 bytes, as a mapped file is.
fn leak_aligned(bytes: &[u8]) -> &'static [u8] {
    let words: &'static mut [u64] =
        Box::leak(vec![0u64; bytes.len().div_ceil(8)].into_boxed_slice());
    // SAFETY: the words are initialised and hold at least `bytes.len()` bytes.
    let b = unsafe { std::slice::from_raw_parts_mut(words.as_mut_ptr() as *mut u8, bytes.len()) };
    b.copy_from_slice(bytes);
    b
}

/// Random queries for every metric: snaps, routes and polylines against the
/// oracles. `same_edge`: share of destinations put on the origin's edge.
fn check_pack(
    name: &str,
    bytes: &[u8],
    extent: [f64; 4],
    ground: Ground,
    queries: usize,
    seed: u64,
    open: Open,
) -> Tally {
    let pack = Pack::from_bytes(bytes).expect("pack");
    let mut rt = match open {
        Open::Copy => Runtime::open(bytes).expect("rt_open"),
        Open::InPlace => Runtime::open_static(leak_aligned(bytes)).expect("rt_open_static"),
    };
    let mut ro = RouteOracle::new(&pack);
    let mut rng = Rng::new(seed);
    let mut t = Tally::default();
    let shape_points: HashSet<(u32, u32)> = (0..pack.point_count() as u64)
        .map(|i| {
            let (x, y) = pack.point(i);
            ((x as f32).to_bits(), (y as f32).to_bits())
        })
        .collect();
    let (out_ptr, poly_ptr) = (rt.out().as_ptr(), rt.polyline_ptr());
    let metrics = pack.metric_count() as u32;
    assert_eq!(rt.out()[OUT_PROFILES], pack.profiles.len() as f64);
    // rt_alloc buffers are 8-aligned: every section is used in place.
    assert_eq!(
        rt.out()[OUT_ZERO_COPY],
        1.0,
        "{name}: rt_open copied a section"
    );
    for k in 0..metrics {
        assert_eq!(rt.route(k), ERR_NOT_CUSTOMIZED);
        match open {
            Open::Copy => assert_eq!(counted(&mut t.allocs, || rt.customize(k)), OK),
            // rt_open_static allocates a metric's arrays at its first
            // customisation (Router::new_lazy), and never after.
            Open::InPlace => {
                let mut first = 0;
                assert_eq!(counted(&mut first, || rt.customize(k)), OK);
                assert_eq!(counted(&mut t.allocs, || rt.customize(k)), OK);
            }
        }
    }
    let length_metric = pack.profiles.len() as u32; // if the pack has it
    for q in 0..queries * metrics as usize {
        let k = (q % metrics as usize) as u32;
        t.queries += 1;
        let p0 = query_point(&mut rng, &pack, extent);
        // Mostly unlimited; sometimes a radius that may find nothing.
        let max = if rng.below_u32(8) == 0 {
            (rng.below_u32(50) + 1) as f64
        } else {
            f64::INFINITY
        };
        let Some(s) = check_snap(&mut rt, &pack, 0, k, p0, max, &mut t) else {
            continue;
        };
        let p1 = if rng.below_u32(4) == 0 {
            let r = pack.points(s.0);
            t.same_edge += 1;
            let seg = r.start + rng.below_u32((r.end - r.start - 1) as u32) as u64;
            on_segment(&mut rng, &pack, seg)
        } else {
            query_point(&mut rng, &pack, extent)
        };
        let Some(e) = check_snap(&mut rt, &pack, 1, k, p1, f64::INFINITY, &mut t) else {
            continue;
        };
        let st = counted(&mut t.allocs, || rt.route(k));
        let expected = {
            let k = k as usize;
            ro.cost(&pack, pack.metric_group[k], pack.weights(k), s, e)
        };
        let o = rt.out().to_vec();
        match expected {
            None => {
                assert_eq!(
                    st, NOT_FOUND,
                    "{name}: route metric {k} {p0:?} -> {p1:?}: expected none, got {}",
                    o[OUT_COST]
                );
                assert_eq!(o[OUT_KIND], 0.0);
                t.no_route += 1;
                continue;
            }
            Some(c) => {
                assert_eq!(
                    st, OK,
                    "{name}: route metric {k} {p0:?} -> {p1:?}: expected {c}"
                );
                assert_eq!(
                    o[OUT_COST], c as f64,
                    "{name}: route metric {k} {p0:?} -> {p1:?}: cost"
                );
            }
        }
        t.routes += 1;
        if o[OUT_KIND] == 1.0 {
            t.direct += 1;
            assert_eq!(s.0, e.0);
        }
        if k == length_metric {
            assert_eq!(
                o[OUT_COST], o[OUT_LENGTH_DM],
                "length metric: cost is the length"
            );
        }
        if pack.time_metric[k as usize] == k as usize {
            assert_eq!(o[OUT_TIME], o[OUT_COST], "{name}: time of metric {k}");
        } else {
            t.other_times += 1;
            assert!(o[OUT_TIME] <= o[OUT_COST], "{name}: more than the cost");
        }
        // Polyline: from the snapped origin to the snapped destination, through
        // shape points, as long as the route.
        let p = rt.polyline();
        let n = p.len() / 2;
        assert_eq!(n as f64, o[OUT_POINTS]);
        assert!(n >= 2);
        let s0 = &o[OUT_SNAP..][..SNAP_LEN];
        let s1 = &o[OUT_SNAP + SNAP_LEN..][..SNAP_LEN];
        assert_eq!((p[0], p[1]), (s0[SNAP_X] as f32, s0[SNAP_Y] as f32));
        assert_eq!(
            (p[2 * n - 2], p[2 * n - 1]),
            (s1[SNAP_X] as f32, s1[SNAP_Y] as f32)
        );
        for i in 1..n - 1 {
            assert!(
                shape_points.contains(&(p[2 * i].to_bits(), p[2 * i + 1].to_bits())),
                "polyline point {i} is not a shape point"
            );
        }
        let measured = ground_dm(&ground, p);
        let len = o[OUT_LENGTH_DM];
        let rounding = 0.5 * (o[OUT_PATH_ARCS] + 3.0) + 1e-6 * len;
        let tolerance = match ground {
            Ground::Plane => rounding,
            Ground::Mercator { .. } => rounding + 3e-3 * len,
        };
        let err = (measured - len).abs();
        if len > 1000.0 {
            t.max_len_err = t.max_len_err.max(err / len);
        }
        assert!(
            err <= tolerance,
            "{name}: polyline {measured:.1} dm, route {len} dm (metric {k}, {} arcs)",
            o[OUT_PATH_ARCS]
        );
        // The cost alone (no unpacking) agrees.
        let (cost, kind) = (o[OUT_COST], o[OUT_KIND]);
        let st2 = counted(&mut t.allocs, || rt.route_cost(k));
        assert_eq!(
            (
                st2,
                rt.out()[OUT_COST],
                rt.out()[OUT_KIND],
                rt.out()[OUT_POINTS]
            ),
            (OK, cost, kind, 0.0)
        );
    }
    assert_eq!(t.allocs, 0, "{name}: calls after rt_open allocated");
    assert_eq!((rt.out().as_ptr(), rt.polyline_ptr()), (out_ptr, poly_ptr));
    t
}

#[test]
fn synthetic_packs() {
    let mut total = Tally::default();
    for seed in 0..24u64 {
        let mut rng = Rng::new(seed);
        let n = [2, 3, 10, 40, 200, 800][seed as usize % 6];
        let groups = synth::groups_of_seed(seed);
        let s = synth::pack_grouped(&mut rng, n, 1000.0, seed % 2 == 1, groups);
        // One pack in three opened in place: the same answers as copied.
        let open = if seed % 3 == 0 {
            Open::InPlace
        } else {
            Open::Copy
        };
        let t = check_pack(
            &format!("synthetic {seed}"),
            &s.bytes,
            s.extent,
            Ground::Plane,
            150,
            seed + 100,
            open,
        );
        total.queries += t.queries;
        total.routes += t.routes;
        total.direct += t.direct;
        total.same_edge += t.same_edge;
        total.no_route += t.no_route;
        total.other_times += t.other_times;
        total.max_len_err = total.max_len_err.max(t.max_len_err);
    }
    let _ = writeln!(std::io::stderr(), "synthetic packs: {total:?}");
    assert!(
        total.direct > 50 && total.routes > 2000 && total.other_times > 1000,
        "coverage: {total:?}"
    );
    // Snapping keeps to the largest strongly connected component of each metric.
    assert_eq!(
        total.no_route, 0,
        "a route between two snapped points is missing"
    );
}

fn real(name: &str, queries: usize) {
    // web/data, else $OSM_NG_ROUTING_DATA (a heavy pack kept out of web/data).
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../web/data")
        .join(format!("{name}.routing"));
    let bytes = std::fs::read(&path).or_else(|e| {
        std::env::var_os("OSM_NG_ROUTING_DATA").map_or(Err(e), |d| {
            std::fs::read(PathBuf::from(d).join(format!("{name}.routing")))
        })
    });
    let Ok(bytes) = bytes else {
        let _ = writeln!(
            std::io::stderr(),
            "SKIPPED {name}: {} not found; build it with osmq routing-pack DB --map web/data/{name}.pack --out web/data/{name}.routing",
            path.display()
        );
        return;
    };
    let pack = Pack::from_bytes(&bytes).expect("pack");
    let mut extent = [
        f64::INFINITY,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NEG_INFINITY,
    ];
    for i in 0..pack.point_count() as u64 {
        let (x, y) = pack.point(i);
        extent = [
            extent[0].min(x),
            extent[1].min(y),
            extent[2].max(x),
            extent[3].max(y),
        ];
    }
    let origin_y = pack.frame[1];
    drop(pack);
    let queries = std::env::var("OSM_NG_ROUTE_QUERIES")
        .ok()
        .and_then(|q| q.parse().ok())
        .unwrap_or(queries);
    let t = check_pack(
        name,
        &bytes,
        extent,
        Ground::Mercator { origin_y },
        queries,
        7,
        Open::Copy,
    );
    let _ = writeln!(std::io::stderr(), "{name}: {t:?}");
    assert!(t.routes > queries);
    assert_eq!(
        t.no_route, 0,
        "{name}: a route between two snapped points is missing"
    );
}

#[test]
fn monaco() {
    real("monaco", 1500);
}

#[test]
fn liechtenstein() {
    real("liechtenstein", 1000);
}

/// A Luxembourg-scale run (when a luxembourg.routing is found): run it under
/// the memory cap, single-threaded.
#[test]
fn luxembourg() {
    real("luxembourg", 1000);
}

/// Île-de-France (an idf.routing in $OSM_NG_ROUTING_DATA): heavy, run on
/// demand (`--ignored`), under a 4 GB cap.
#[test]
#[ignore]
fn idf() {
    real("idf", 1000);
}

/// The travel time of a route is the sum of the weights of the time metric over
/// the arcs of its path and the parts of its first and last edges.
#[test]
fn times_are_sums_over_the_path() {
    use cch_build::cch::route::{Kind, Router, part};
    let (mut graph, mut direct) = (0, 0);
    for seed in 0..12u64 {
        let mut rng = Rng::new(seed + 300);
        let n = [10, 60, 400][seed as usize % 3];
        let groups = synth::groups_of_seed(seed);
        let s = synth::pack_grouped(&mut rng, n, 1000.0, false, groups);
        let pack = Pack::from_bytes(&s.bytes).unwrap();
        let k = 3; // its times are those of the bicycle
        let (cost, time) = (pack.weights(k), pack.weights(1));
        let mut r = Router::new(Pack::from_bytes(&s.bytes).unwrap());
        r.customize(k).unwrap();
        for q in 0..300 {
            let a = query_point(&mut rng, &pack, s.extent);
            let snapped = r.snap(0, k, a.0, a.1, f64::INFINITY).unwrap();
            let b = if snapped && q % 4 == 0 {
                let e = pack.points(r.endpoints[0].unwrap().snap.edge);
                on_segment(&mut rng, &pack, e.start)
            } else {
                query_point(&mut rng, &pack, s.extent)
            };
            if !snapped || !r.snap(1, k, b.0, b.1, f64::INFINITY).unwrap() {
                continue;
            }
            let got = r.route(k, true).unwrap();
            let [s, t] = r.endpoints.map(Option::unwrap);
            let (es, et) = (s.snap.edge as usize, t.snap.edge as usize);
            let weight = |w: &[u32], a: u32, x: f64| match a {
                cch_build::cch::INVALID => u64::from(cch_build::cch::INF),
                a => u64::from(part(w[a as usize], x)),
            };
            // Every way to leave and to arrive along the path, as (cost, time).
            let mut ways = Vec::new();
            if got.kind == Kind::Direct {
                direct += 1;
                let x = t.frac - s.frac;
                for (a, ok) in [(0, x >= 0.0), (1, x <= 0.0)] {
                    if ok {
                        let a = pack.edge_arcs[es][a];
                        ways.push((weight(cost, a, x.abs()), weight(time, a, x.abs())));
                    }
                }
            } else {
                graph += 1;
                let path = r.path(got.arcs);
                let tails = pack.graph.tails();
                let sum = |w: &[u32]| path.iter().map(|&a| u64::from(w[a as usize])).sum::<u64>();
                for (out, x) in [(0, 1.0 - s.frac), (1, s.frac)] {
                    for (enter, y) in [(0, t.frac), (1, 1.0 - t.frac)] {
                        let from = pack.edge_ends[es][1 - out];
                        let to = pack.edge_ends[et][enter];
                        let joined = match (path.first(), path.last()) {
                            (Some(&f), Some(&l)) => {
                                tails[f as usize] == from && pack.graph.head[l as usize] == to
                            }
                            _ => from == to,
                        };
                        if joined {
                            let (a, b) = (pack.edge_arcs[es][out], pack.edge_arcs[et][enter]);
                            let of = |w: &[u32]| weight(w, a, x) + sum(w) + weight(w, b, y);
                            ways.push((of(cost), of(time)));
                        }
                    }
                }
            }
            ways.retain(|w| w.0 == u64::from(got.cost));
            assert!(
                ways.iter().any(|w| w.1 == u64::from(got.time)),
                "seed {seed}: {got:?}, expected one of {ways:?}"
            );
            assert!(ways.len() == 1 || got.arcs < 2);
        }
    }
    assert!(graph > 1000 && direct > 100, "{graph} {direct}");
}

/// A pack of before the section `time_metric`: the time is the cost.
#[test]
fn time_without_its_section() {
    let mut rng = Rng::new(77);
    let s = synth::pack(&mut rng, 100, 1000.0, false);
    let at = s.bytes.windows(12).position(|w| w == b"time_metric\0");
    let mut old = s.bytes.clone();
    old[at.unwrap()] = b'x';
    let pack = Pack::from_bytes(&old).unwrap();
    assert_eq!(pack.time_metric, [0, 1, 2, 3, 4]);
    let cells = cch_build::cells::split(&pack, 50);
    let mf = cch_build::cch::cells::Manifest::from_bytes(&cells.manifest).unwrap();
    assert_eq!(mf.time_metric, [0, 1, 2, 3, 4]);
    let mut rt = Runtime::open(&old).unwrap();
    assert_eq!(rt.customize(3), OK);
    assert_eq!(rt.snap(0, 3, 0.0, 0.0, f64::INFINITY), OK);
    assert_eq!(rt.snap(1, 3, 900.0, 900.0, f64::INFINITY), OK);
    assert_eq!(rt.route(3), OK);
    assert!(rt.out()[OUT_COST] > 0.0);
    assert_eq!(rt.out()[OUT_TIME], rt.out()[OUT_COST]);
    // A time metric of another group is refused.
    let c = |g: &[u8]| Pack::from_bytes(g).is_ok();
    let mut bad = s.bytes.clone();
    let packed = cch_build::cch::flat::Container::parse(
        &s.bytes,
        cch_build::cch::pack::MAGIC,
        cch_build::cch::pack::VERSION,
    )
    .unwrap();
    let sec = packed.get("time_metric").unwrap().bytes.as_ptr() as usize;
    bad[sec - s.bytes.as_ptr() as usize] = 1;
    assert!(c(&s.bytes) && !c(&bad));
}

#[test]
fn errors_are_codes() {
    let mut rng = Rng::new(5);
    let s = synth::pack(&mut rng, 30, 100.0, false);
    // Not a pack, truncated, corrupted: null and ERR_FORMAT, no panic.
    for bad in [
        &b"nonsense"[..],
        &s.bytes[..s.bytes.len() - 1],
        &s.bytes[..100],
    ] {
        assert_eq!(Runtime::open(bad).err(), Some(ERR_FORMAT));
    }
    let pack = Pack::from_bytes(&s.bytes).unwrap();
    let corrupt = |section: &str, value: u32| {
        let mut b = s.bytes.clone();
        let c = cch_build::cch::flat::Container::parse(
            &s.bytes,
            cch_build::cch::pack::MAGIC,
            cch_build::cch::pack::VERSION,
        )
        .unwrap();
        let sec = c.get(section).unwrap();
        let off = sec.bytes.as_ptr() as usize - s.bytes.as_ptr() as usize;
        b[off..off + 4].copy_from_slice(&value.to_le_bytes());
        b
    };
    let points = pack.point_count() as u32;
    for (sec, v) in [
        ("arc_edge", 2 * pack.edge_count() as u32),
        ("snap_seg", points - 1),
        ("shape_first", 5),
    ] {
        assert_eq!(
            Runtime::open(&corrupt(sec, v)).err(),
            Some(ERR_FORMAT),
            "corrupt {sec}"
        );
    }
    assert!(Runtime::open(&s.bytes).is_ok());
    // Null handles and bad arguments.
    let null = std::ptr::null_mut();
    unsafe {
        assert_eq!(rt_customize(null, 0), ERR_ARG);
        assert_eq!(rt_snap(null, 0, 0, 0.0, 0.0, 1.0), ERR_ARG);
        assert_eq!(rt_route(null, 0, 0), ERR_ARG);
        assert!(rt_out(null).is_null() && rt_polyline(null).is_null());
        rt_close(null);
        assert!(rt_open(null.cast(), 10).is_null());
        assert_eq!(rt_error(), ERR_ARG);
    }
    let mut rt = Runtime::open(&s.bytes).unwrap();
    let m = pack.metric_count() as u32;
    assert_eq!(rt.customize(m), ERR_METRIC);
    assert_eq!(rt.snap(2, 0, 1.0, 1.0, 1e9), ERR_ARG);
    assert_eq!(rt.snap(0, m, 1.0, 1.0, 1e9), ERR_METRIC);
    assert_eq!(rt.route(0), ERR_NOT_CUSTOMIZED);
    assert_eq!(rt.customize(0), OK);
    assert_eq!(rt.route(0), ERR_NO_SNAP);
    assert_eq!(rt.route(m), ERR_METRIC);
    assert_eq!(rt.customize_weights(0, &[1, 2, 3]), ERR_ARG);
    assert_eq!(rt.snap(0, 0, f64::NAN, 0.0, f64::INFINITY), NOT_FOUND);
    assert_eq!(rt.snap(0, 0, 0.0, f64::INFINITY, f64::INFINITY), NOT_FOUND);
    assert_eq!(rt.snap(0, 0, 1.0, 1.0, -10.0), NOT_FOUND);
    assert_eq!(rt.snap(0, 0, 1.0, 1.0, f64::NAN), NOT_FOUND);
    assert_eq!(rt.snap(0, 0, 1.0, 1.0, f64::NEG_INFINITY), NOT_FOUND);
    assert_eq!(rt.snap(0, 0, 1e7, 1e7, 1.0), NOT_FOUND);
    assert_eq!(rt.out()[OUT_STATUS] as i32, NOT_FOUND);
    assert_eq!(rt.out()[OUT_SNAP + SNAP_FOUND], 0.0);
    // ERR_METRIC in rt_snap must not overwrite an existing valid snap in `out`.
    let p = query_point(&mut rng, &pack, s.extent);
    assert_eq!(rt.snap(0, 0, p.0, p.1, f64::INFINITY), OK);
    assert_eq!(rt.out()[OUT_SNAP + SNAP_FOUND], 1.0);
    assert_eq!(rt.snap(0, m, p.0, p.1, f64::INFINITY), ERR_METRIC);
    assert_eq!(rt.out()[OUT_SNAP + SNAP_FOUND], 1.0);
    // Turn-restricted group returns ERR_ARG on wrong weight count.
    let sr = synth::pack_restricted(&mut rng, 120, 500.0, false, &[0, 1, 1, 1, 1], 10);
    let mut rtr = Runtime::open(&sr.bytes).unwrap();
    assert_eq!(rtr.customize_weights(0, &[1, 2, 3]), ERR_ARG);
}

#[test]
fn custom_weights_and_reuse() {
    // A custom metric in a slot routes like Dijkstra with those weights, and
    // customising again with the pack's weights restores the routes.
    let mut rng = Rng::new(9);
    let s = synth::pack(&mut rng, 300, 1000.0, true);
    let pack = Pack::from_bytes(&s.bytes).unwrap();
    let mut rt = Runtime::open(&s.bytes).unwrap();
    let mut ro = RouteOracle::new(&pack);
    let w: Vec<u32> = pack
        .weights(1)
        .iter()
        .map(|&x| {
            if x == cch_build::cch::INF {
                x
            } else {
                x * 3 + 1
            }
        })
        .collect();
    assert_eq!(rt.customize_weights(1, &w), OK);
    let mut agree = 0;
    for _ in 0..300 {
        let a = query_point(&mut rng, &pack, s.extent);
        let b = query_point(&mut rng, &pack, s.extent);
        if rt.snap(0, 1, a.0, a.1, f64::INFINITY) != OK
            || rt.snap(1, 1, b.0, b.1, f64::INFINITY) != OK
        {
            continue;
        }
        let o = rt.out();
        let sa = (o[OUT_SNAP + SNAP_EDGE] as u32, o[OUT_SNAP + SNAP_FRAC]);
        let sb = (
            o[OUT_SNAP + SNAP_LEN + SNAP_EDGE] as u32,
            o[OUT_SNAP + SNAP_LEN + SNAP_FRAC],
        );
        let st = rt.route(1);
        match ro.cost(&pack, pack.metric_group[1], &w, sa, sb) {
            Some(c) => {
                assert_eq!((st, rt.out()[OUT_COST]), (OK, c as f64));
                agree += 1;
            }
            None => assert_eq!(st, NOT_FOUND),
        }
        assert_eq!(rt.customize(1), OK);
        let st = rt.route(1);
        match ro.cost(&pack, pack.metric_group[1], pack.weights(1), sa, sb) {
            Some(c) => assert_eq!((st, rt.out()[OUT_COST]), (OK, c as f64)),
            None => assert_eq!(st, NOT_FOUND),
        }
        assert_eq!(rt.customize_weights(1, &w), OK);
    }
    assert!(agree > 100);
}

#[test]
fn largest_scc_is_a_largest_component() {
    use cch_build::cch::pack::largest_scc;
    for seed in 0..200u64 {
        let mut rng = Rng::new(seed);
        let n = 1 + rng.below_u32(30) as usize;
        let m = rng.below_u32(3 * n as u32 + 1) as usize;
        let edges: Vec<(u32, u32)> = (0..m)
            .map(|_| (rng.below_u32(n as u32), rng.below_u32(n as u32)))
            .collect();
        let open: Vec<bool> = (0..m).map(|_| rng.below_u32(5) != 0).collect();
        let (g, ids) =
            cch_build::cch::Graph::from_edges(n, &edges, vec![0; n], vec![0; n]).unwrap();
        let mut open_arc = vec![false; m];
        for (i, &id) in ids.iter().enumerate() {
            open_arc[id as usize] = open[i];
        }
        // Reachability by search from every node.
        let reach: Vec<Vec<bool>> = (0..n)
            .map(|s| {
                let mut seen = vec![false; n];
                let mut todo = vec![s];
                seen[s] = true;
                while let Some(u) = todo.pop() {
                    for a in g.out_edges(u as u32) {
                        let v = g.head[a] as usize;
                        if open_arc[a] && !seen[v] {
                            seen[v] = true;
                            todo.push(v);
                        }
                    }
                }
                seen
            })
            .collect();
        let scc_size = |u: usize| (0..n).filter(|&v| reach[u][v] && reach[v][u]).count();
        let largest = (0..n).map(scc_size).max().unwrap();
        let main = largest_scc(&g.first_out, &g.head, |a| open_arc[a]);
        let members: Vec<usize> = (0..n).filter(|&u| main[u]).collect();
        assert_eq!(members.len(), largest, "seed {seed}: size");
        let u = members[0];
        for &v in &members {
            assert!(
                reach[u][v] && reach[v][u],
                "seed {seed}: not strongly connected"
            );
        }
        assert_eq!(scc_size(u), largest, "seed {seed}: not maximal");
    }
}

#[test]
fn alternatives_allocate_only_to_grow() {
    let mut rng = Rng::new(50);
    let s = synth::pack(&mut rng, 600, 1000.0, true);
    let pack = Pack::from_bytes(&s.bytes).unwrap();
    let mut rt = Runtime::open(&s.bytes).unwrap();
    let metrics = pack.metric_count() as u32;
    for k in 0..metrics {
        assert_eq!(rt.customize(k), OK);
    }
    let queries: Vec<_> = (0..400)
        .map(|q| {
            (
                q % metrics,
                query_point(&mut rng, &pack, s.extent),
                query_point(&mut rng, &pack, s.extent),
            )
        })
        .collect();
    let mut allocs = [0u64; 2];
    for allocs in &mut allocs {
        let mut found = 0;
        for &(k, a, b) in &queries {
            if rt.snap(0, k, a.0, a.1, f64::INFINITY) == OK
                && rt.snap(1, k, b.0, b.1, f64::INFINITY) == OK
                && counted(allocs, || rt.alternatives(k, 2)) == OK
            {
                found += 1;
                assert_eq!(counted(allocs, || rt.alternative(0)), OK);
            }
        }
        assert!(found > 10, "{found}");
    }
    assert!(allocs[0] > 0, "the buffers grow the first time");
    assert_eq!(allocs[1], 0, "alternatives allocated the second time");
}

#[test]
fn cell_pack_snap_and_route_allocate_only_to_grow() {
    // Loads and the first customisation allocate; a snap allocates only to
    // build the snapping tree of a geometry chunk it reaches for the first
    // time, a route or its alternatives only to grow their buffers: the same queries again
    // allocate nothing.
    for seed in 0..4u64 {
        let mut rng = Rng::new(seed + 40);
        let s = synth::pack(&mut rng, 600, 1000.0, true);
        let pack = Pack::from_bytes(&s.bytes).unwrap();
        let cp = cch_build::cells::split(&pack, 100);
        let mf = cch_build::cch::cells::Manifest::from_bytes(&cp.manifest).unwrap();
        let mut rt = Runtime::open_cells(&cp.manifest).unwrap();
        for pg in 0..mf.pages.len() {
            let pd = mf.pages[pg];
            assert_eq!(
                rt.load_page(
                    pg as u32,
                    &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize]
                ),
                OK
            );
        }
        let mut mf_all = mf.clone();
        for pg in 0..mf_all.pages.len() {
            let pd = mf_all.pages[pg];
            mf_all
                .load_page(
                    pg,
                    &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
                    true,
                )
                .unwrap();
        }
        // In file order: each chunk after what it needs.
        for ch in 0..mf_all.chunk_count() {
            let (b, e) = mf_all.range(ch).unwrap();
            assert_eq!(rt.load(ch as u32, &cp.chunks[b as usize..e as usize]), OK);
        }
        let metrics = pack.metric_count() as u32;
        for k in 0..metrics {
            assert_eq!(rt.customize(k), OK);
        }
        let queries: Vec<_> = (0..400)
            .map(|q| {
                (
                    q % metrics,
                    query_point(&mut rng, &pack, s.extent),
                    query_point(&mut rng, &pack, s.extent),
                )
            })
            .collect();
        let mut first = 0u64;
        for pass in 0..2 {
            let mut allocs = 0u64;
            let (mut routes, mut found) = (0, 0);
            for &(k, a, b) in &queries {
                let (s0, s1) = counted(&mut allocs, || {
                    (
                        rt.snap(0, k, a.0, a.1, f64::INFINITY),
                        rt.snap(1, k, b.0, b.1, f64::INFINITY),
                    )
                });
                if s0 == OK && s1 == OK && counted(&mut allocs, || rt.route(k)) == OK {
                    routes += 1;
                    counted(&mut allocs, || rt.route_cost(k));
                    if counted(&mut allocs, || rt.alternatives(k, 2)) == OK {
                        found += 1;
                        assert_eq!(counted(&mut allocs, || rt.alternative(0)), OK);
                    }
                }
            }
            assert!(routes > 100 && found > 10, "{found} of {routes}");
            if pass == 0 {
                first = allocs;
            } else {
                assert_eq!(
                    allocs, 0,
                    "snaps and routes on a cell pack allocated the second time ({first} the first)"
                );
            }
        }
        assert!(first > 0, "the trees and buffers are built on demand");

        // Every other cell missing: snaps and routes that answer NEEDS_DATA do
        // not allocate either, the second time.
        use cch_build::cch::cells::Chunk;
        let cp = cch_build::cells::split(&pack, 25);
        let mut mf = cch_build::cch::cells::Manifest::from_bytes(&cp.manifest).unwrap();
        let mut rt = Runtime::open_cells(&cp.manifest).unwrap();
        for pg in 0..mf.pages.len() {
            let pd = mf.pages[pg];
            let slice = &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize];
            mf.load_page(pg, slice, true).unwrap();
            assert_eq!(rt.load_page(pg as u32, slice), OK);
        }
        for ch in 0..mf.chunk_count() {
            let meta = mf.chunk(ch).unwrap();
            match meta.kind {
                Chunk::Cell(c) if c % 2 == 1 => continue,
                Chunk::Transit(_, k) if k % 2 == 1 => continue,
                _ => {}
            }
            let (b, e) = (meta.offset, meta.offset + meta.length as u64);
            assert_eq!(rt.load(ch as u32, &cp.chunks[b as usize..e as usize]), OK);
        }
        for k in 0..metrics {
            assert_eq!(rt.customize(k), OK);
        }
        let queries: Vec<_> = (0..400)
            .map(|q| {
                (
                    q % metrics,
                    query_point(&mut rng, &pack, s.extent),
                    query_point(&mut rng, &pack, s.extent),
                )
            })
            .collect();
        for pass in 0..2 {
            let (mut allocs, mut routes, mut needs) = (0u64, 0, 0);
            for (q, &(k, a, b)) in queries.iter().enumerate() {
                let mut ok = true;
                for (slot, pt) in [(0, a), (1, b)] {
                    loop {
                        match counted(&mut allocs, || rt.snap(slot, k, pt.0, pt.1, f64::INFINITY)) {
                            NEEDS_DATA => {
                                for (kind, id) in rt.needed() {
                                    assert_eq!(kind, FFI_NEED_CHUNK);
                                    let (b, e) = mf.range(id as usize).unwrap();
                                    assert_eq!(rt.load(id, &cp.chunks[b as usize..e as usize]), OK);
                                }
                                for m in 0..metrics {
                                    assert_eq!(rt.customize(m), OK);
                                }
                            }
                            st => {
                                ok &= st == OK;
                                break;
                            }
                        }
                    }
                }
                if ok {
                    match counted(&mut allocs, || rt.route(k)) {
                        OK => {
                            routes += 1;
                            // Without the cells it asks for, half of the time.
                            counted(&mut allocs, || rt.alternatives(k, 2));
                        }
                        NEEDS_DATA => {
                            needs += 1;
                            assert!(rt.out()[OUT_NEED_COUNT] >= 1.0);
                        }
                        _ => {}
                    }
                }
                if q % 2 == 1 {
                    for c in (1..mf.cell_count()).step_by(2) {
                        let ch = mf.cell(c).unwrap().chunk;
                        rt.unload(ch);
                    }
                    for ch in 0..mf.chunk_count() {
                        if let Chunk::Transit(_, k) = mf.chunk(ch).unwrap().kind
                            && k % 2 == 1
                        {
                            rt.unload(ch as u32);
                        }
                    }
                }
            }
            assert!(
                routes > 20 && needs > 10,
                "lazy cells: {routes} routes, {needs} needing data"
            );
            if pass == 1 {
                assert_eq!(
                    allocs, 0,
                    "lazy snaps and routes on a cell pack allocated the second time"
                );
            }
        }
    }
}

/// Format v5 (`u64` `shape_first`/`snap_seg`, `i32` 0.1 m `shape_xy`),
/// backwards-compatible zero-copy reading of legacy v3/v4 (`u32`/`f32`/`u32`),
/// and exact 0.1 m grid coordinate transfer at 18,000 km from origin (far beyond
/// `f32`'s 2.0 m ULP).
#[test]
fn osmroute_v5_and_legacy_compat() {
    use cch_build::cch::cells::grid_f32;
    use cch_build::cch::flat::{Container, Writer};
    use cch_build::cch::pack::{MAGIC, ShapeCoords, ShapeIndex, VERSION, VERSION_3, VERSION_4};

    let mut rng = Rng::new(42);
    let s = synth::pack(&mut rng, 40, 1000.0, false);
    let pack = Pack::from_bytes(&s.bytes).expect("v5 pack");
    assert!(pack.zero_copy());
    assert!(matches!(pack.shape_first, ShapeIndex::U64(_)));
    assert!(matches!(pack.shape_xy, ShapeCoords::I32(_)));
    assert!(matches!(pack.snap_seg, ShapeIndex::U64(_)));

    // Repack as legacy v3 and v4 (`u32`/`f32`/`u32`) and verify zero-copy read
    // + identical points/snaps + NaN rejection on v4.
    let c = Container::parse(&s.bytes, MAGIC, VERSION).unwrap();
    let make_legacy = |ver: u32, inject_nan: bool| {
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
                    let mut v: Vec<f32> = c
                        .i32s("shape_xy", None)
                        .unwrap()
                        .iter()
                        .map(|&x| grid_f32(x as i64))
                        .collect();
                    if inject_nan {
                        v[0] = f32::NAN;
                    }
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
                "time_metric" | "restrictions" if ver == VERSION_3 => {}
                name if ver == VERSION_3
                    && (name.starts_with("copy_of:") || name.starts_with("copy_arcs:")) => {}
                _ => {
                    w.raw(sec.name, sec.dtype, sec.count, sec.bytes);
                }
            }
        }
        w.finish()
    };

    for ver in [VERSION_3, VERSION_4] {
        let raw = make_legacy(ver, false);
        let aligned = leak_aligned(&raw);
        let leg = Pack::from_bytes(aligned).unwrap_or_else(|e| panic!("v{ver}: {e}"));
        assert!(leg.zero_copy(), "v{ver} should be zero-copy");
        assert!(matches!(leg.shape_first, ShapeIndex::U32(_)));
        assert!(matches!(leg.shape_xy, ShapeCoords::F32(_)));
        assert_eq!(leg.point_count(), pack.point_count());
        assert_eq!(leg.snap_seg.len(), pack.snap_seg.len());
        for i in 0..pack.point_count() as u64 {
            assert_eq!(leg.point(i), pack.point(i), "v{ver} point {i}");
        }
        let leg_cells = Pack::from_bytes_for_cells(aligned).expect("from_bytes_for_cells");
        assert_eq!(leg_cells.point_count(), pack.point_count());
    }
    assert_eq!(
        Runtime::open(&make_legacy(VERSION_4, true)).err(),
        Some(ERR_FORMAT),
        "legacy v4 NaN shape_xy must be refused"
    );

    // Far-origin 0.1 m exactness in v5: shift all shape_xy coordinates by +18,000 km
    // (180_000_000 grid units, where f32 ULP is 2.0 m) and verify point_grid is exact!
    let shift: i32 = 180_000_000;
    let mut w = Writer::new(MAGIC, VERSION);
    for sec in c.sections() {
        if sec.name == "shape_xy" {
            let shifted: Vec<i32> = c
                .i32s("shape_xy", None)
                .unwrap()
                .iter()
                .map(|&v| v + shift)
                .collect();
            w.i32s("shape_xy", &shifted);
        } else {
            w.raw(sec.name, sec.dtype, sec.count, sec.bytes);
        }
    }
    let far_bytes = w.finish();
    let far = Pack::from_bytes(&far_bytes).expect("far-origin v5 pack");
    for i in 0..pack.point_count() as u64 {
        let (x0, y0) = pack.point_grid(i).unwrap();
        let (x1, y1) = far.point_grid(i).unwrap();
        assert_eq!(
            (x1, y1),
            (x0 + shift, y0 + shift),
            "far-origin grid point {i}"
        );
    }
    // Cell cutting (`cch cells`) succeeds on the 18,000 km v5 pack without `grid_of` failure!
    let cp = cch_build::cells::split(&far, 20);
    assert!(!cp.manifest.is_empty());
}
