//! `cch`: build a CCH from a graph file, and check it against Dijkstra.
//!
//! ```text
//! cch build GRAPH OUT.cch [--legacy 1] [--leaf N] [--cutter if|fc] [--dirs K]
//!           [--reduce 0|1] [--balance B] [--init F] [--threads T] [--fraction F]
//!     order (FlowCutter on the reduced graph by default; --legacy 1: the M7
//!     inertial flow) + contract, write the topology, print stats
//! cch custom GRAPH CCH [--metric NAME]... [--runs R] [--threads T]
//!     customisation timings (T > 1: parallel over separator subtrees)
//! cch filter GRAPH PROFILE OUT.graph
//!     the subgraph of the edges open to a profile (per-profile topologies)
//! cch cells PACK.routing OUT [--max N] [--hybrid 0|1]
//!     the pack in cells (OUT.rcells, OUT.rchunks), cells of at most N vertices
//! cch cell-curve PACK.routing --max N1,N2,...
//!     figures of the cut for several cell sizes (bytes, gzip, boundaries)
//! cch bench-cells OUT [--runs R] [--queries N]
//!     the cell runtime: loads, customisation (all, one cell + T, T), routes, memory
//! cch check GRAPH CCH [--metric NAME]... [--pairs N] [--seed S] [--runs R]
//!     customise for each metric (default: every edge attribute), run N
//!     random queries with unpacking, compare with Dijkstra, print timings
//! cch stats CCH
//! cch route PACK QUERIES [--polyline 1]
//!     the reference of the browser tests: for each line `metric x0 y0 x1 y1
//!     max_dist` of QUERIES (frame coordinates, f64 as printed by
//!     JavaScript), snaps both points and routes through the runtime's
//!     export table (the code of the wasm module, natively); prints one line
//!     per query (see `cmd_route`), and the polyline after it if asked
//! cch bench-pack PACK [--queries N] [--runs R] [--seed S]
//!     timings of the runtime on a routing pack: open, customisation per
//!     metric, snap, route (queries, unpacking, polyline)
//! ```

use cch_build::cch::{Cch, Graph, INF, Metric, Query};
use cch_build::dijkstra::Dijkstra;
use cch_build::rng::Rng;
use cch_build::stats::cch_stats;
use cch_build::{Cutter, OrderConfig, build};
use std::borrow::Cow;
use std::process::exit;
use std::time::{Duration, Instant};

fn die(msg: &str) -> ! {
    eprintln!("cch: {msg}");
    exit(2)
}

fn usage() -> ! {
    die("usage: cch build GRAPH OUT.cch [--legacy 1] [--leaf N] [--cutter if|fc] [--dirs K] [--reduce 0|1] [--balance B] [--init F] [--threads T]\n       cch custom GRAPH CCH [--metric NAME]... [--runs R] [--threads T]\n       cch filter GRAPH PROFILE OUT.graph\n       cch cells PACK OUT [--max N] [--hybrid 0|1]\n       cch cell-curve PACK --max N1,N2\n       cch bench-cells OUT [--runs R] [--queries N]\n       cch check GRAPH CCH [--metric NAME]... [--pairs N] [--seed S] [--runs R]\n       cch stats CCH\n       cch route PACK QUERIES [--polyline 1]\n       cch bench-pack PACK [--queries N] [--runs R] [--seed S]")
}

fn read(path: &str) -> Vec<u8> {
    std::fs::read(path).unwrap_or_else(|e| die(&format!("{path}: {e}")))
}

fn ms(d: Duration) -> String {
    format!("{:.2} ms", d.as_secs_f64() * 1e3)
}

/// Options after the positional arguments: `--name value` pairs.
fn opts(args: &[String]) -> Vec<(String, String)> {
    if !args.len().is_multiple_of(2) {
        usage();
    }
    args.chunks(2)
        .map(|c| match c[0].strip_prefix("--") {
            Some(k) => (k.to_string(), c[1].clone()),
            None => usage(),
        })
        .collect()
}

fn num<T: std::str::FromStr>(o: &[(String, String)], k: &str, default: T) -> T {
    o.iter().rev().find(|(n, _)| n == k).map_or(default, |(_, v)| v.parse().unwrap_or_else(|_| die(&format!("bad --{k}"))))
}

fn load_graph<'a>(bytes: &'a [u8], path: &str) -> Graph<'a> {
    Graph::from_bytes(bytes).unwrap_or_else(|e| die(&format!("{path}: {e}")))
}

fn load_cch<'a>(bytes: &'a [u8], path: &str) -> Cch<'a> {
    Cch::from_bytes(bytes).unwrap_or_else(|e| die(&format!("{path}: {e}")))
}

/// The order options: `--legacy 1` (the M7 order), `--leaf N`, `--fraction F`,
/// `--cutter if|fc`, `--dirs K`, `--reduce 0|1`, `--balance B`, `--init F`,
/// `--threads T`.
fn order_config(o: &[(String, String)]) -> OrderConfig {
    let base = if num(o, "legacy", 0u32) == 1 { OrderConfig::legacy() } else { OrderConfig::default() };
    OrderConfig {
        leaf_size: num(o, "leaf", base.leaf_size),
        source_fraction: num(o, "fraction", base.source_fraction),
        cutter: match o.iter().rev().find(|(k, _)| k == "cutter").map(|(_, v)| v.as_str()) {
            None => base.cutter,
            Some("if") => Cutter::Inertial,
            Some("fc") => Cutter::FlowCutter,
            Some(_) => die("bad --cutter (if or fc)"),
        },
        directions: num(o, "dirs", base.directions),
        reduce: num(o, "reduce", base.reduce as u32) == 1,
        min_balance: num(o, "balance", base.min_balance),
        init_fraction: num(o, "init", base.init_fraction),
        threads: num(o, "threads", base.threads),
    }
}

fn cmd_build(graph_path: &str, out: &str, o: &[(String, String)]) {
    let cfg = order_config(o);
    let bytes = read(graph_path);
    let g = load_graph(&bytes, graph_path);
    println!("graph {graph_path}: {} nodes, {} edges", g.node_count(), g.edge_count());
    println!("config: {cfg:?}");
    let (cch, t) = build(&g, &cfg);
    println!("time symmetrise       {}", ms(t.symmetrize));
    println!("time order            {}", ms(t.order));
    println!("time contract         {}", ms(t.contract));
    println!("{}", cch_stats(&cch));
    let out_bytes = cch.to_bytes();
    std::fs::write(out, &out_bytes).unwrap_or_else(|e| die(&format!("{out}: {e}")));
    println!("wrote {out}: {} bytes", out_bytes.len());
}

/// Customisation timings only: `--metric NAME` (default: every attribute),
/// `--runs R`, `--threads T` (1: the sequential runtime code).
fn cmd_custom(graph_path: &str, cch_path: &str, o: &[(String, String)]) {
    let runs: usize = num(o, "runs", 9).max(1);
    let threads: usize = num(o, "threads", 1);
    let gbytes = read(graph_path);
    let cbytes = read(cch_path);
    let g = load_graph(&gbytes, graph_path);
    let cch = load_cch(&cbytes, cch_path);
    let given: Vec<String> = o.iter().filter(|(k, _)| k == "metric").map(|(_, v)| v.clone()).collect();
    let names: Vec<String> = if given.is_empty() { g.attrs.iter().map(|(n, _)| n.clone()).collect() } else { given };
    let mut metric = Metric::new(&cch);
    let mut reference = Metric::new(&cch);
    println!("load average before: {}", loadavg());
    for name in &names {
        let w = g.attr(name).unwrap_or_else(|| die(&format!("no edge attribute {name}")));
        let mut times = Vec::new();
        for _ in 0..runs {
            let t = Instant::now();
            cch_build::parallel::customize(&cch, &mut metric, w, threads).unwrap_or_else(|e| die(&format!("customisation: {e}")));
            times.push(t.elapsed());
        }
        times.sort();
        reference.customize(&cch, w).unwrap();
        let same = reference.w == metric.w && reference.how == metric.how;
        println!("metric {name:<10} customise min {} median {} ({runs} runs, {threads} threads), equal to sequential: {same}", ms(times[0]), ms(times[runs / 2]));
        if !same {
            die("parallel customisation differs");
        }
    }
    println!("load average after: {}", loadavg());
}

/// The subgraph of the edges open to one profile (same nodes, all
/// attributes): the input of a per-profile topology.
fn cmd_filter(graph_path: &str, profile: &str, out: &str) {
    let bytes = read(graph_path);
    let g = load_graph(&bytes, graph_path);
    let w = g.attr(profile).unwrap_or_else(|| die(&format!("no edge attribute {profile}")));
    let tails = g.tails();
    let keep: Vec<usize> = (0..g.edge_count()).filter(|&e| w[e] != INF).collect();
    let edges: Vec<(u32, u32)> = keep.iter().map(|&e| (tails[e], g.head[e])).collect();
    let (mut f, ids) = Graph::from_edges(g.node_count(), &edges, g.lon.to_vec(), g.lat.to_vec()).unwrap();
    for (name, a) in &g.attrs {
        let mut v = vec![0u32; keep.len()];
        for (i, &e) in keep.iter().enumerate() {
            v[ids[i] as usize] = a[e];
        }
        f.set_attr(name, v).unwrap();
    }
    let b = f.to_bytes();
    std::fs::write(out, &b).unwrap_or_else(|e| die(&format!("{out}: {e}")));
    let used = {
        let mut u = vec![false; g.node_count()];
        for &(a, b) in &edges {
            u[a as usize] = true;
            u[b as usize] = true;
        }
        u.iter().filter(|&&x| x).count()
    };
    println!("wrote {out}: {} of {} edges open to {profile}, {used} nodes with an edge", keep.len(), g.edge_count());
}

/// Cuts a version-1 routing pack into cells: writes OUT.rcells (manifest)
/// and OUT.rchunks; `--max N` (cell size, vertices), `--hybrid 0|1`.
fn cmd_cells(pack_path: &str, out: &str, o: &[(String, String)]) {
    let max: u32 = num(o, "max", 20_000);
    let hybrid = num(o, "hybrid", 1u32) == 1;
    let bytes = read(pack_path);
    let pack = cch_build::cch::pack::Pack::from_bytes(&bytes).unwrap_or_else(|e| die(&format!("{pack_path}: {e}")));
    let t = Instant::now();
    let cp = cch_build::cells::split(&pack, max, hybrid);
    let dt = t.elapsed();
    let (m, c) = (format!("{out}.rcells"), format!("{out}.rchunks"));
    std::fs::write(&m, &cp.manifest).unwrap_or_else(|e| die(&format!("{m}: {e}")));
    std::fs::write(&c, &cp.chunks).unwrap_or_else(|e| die(&format!("{c}: {e}")));
    println!("cut in {}; wrote {m} ({} bytes) and {c} ({} bytes)", ms(dt), cp.manifest.len(), cp.chunks.len());
    print_cell_stats(&cp.stats, pack.cch.node_count());
}

fn gzip_len(b: &[u8]) -> usize {
    use std::io::Write;
    let mut child = std::process::Command::new("gzip")
        .arg("-6")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .spawn()
        .unwrap_or_else(|e| die(&format!("gzip: {e}")));
    let mut stdin = child.stdin.take().unwrap();
    let data = b.to_vec();
    let w = std::thread::spawn(move || stdin.write_all(&data));
    let out = child.wait_with_output().unwrap();
    w.join().unwrap().unwrap();
    out.stdout.len()
}

fn print_cell_stats(s: &cch_build::cells::CellStats, n: usize) {
    let mut v: Vec<[usize; 5]> = s.per_cell.clone();
    let med = |v: &mut Vec<[usize; 5]>, i: usize| -> (usize, usize, usize) {
        v.sort_by_key(|x| x[i]);
        if v.is_empty() { (0, 0, 0) } else { (v[0][i], v[v.len() / 2][i], v[v.len() - 1][i]) }
    };
    let (n0, n1, n2) = med(&mut v, 0);
    let (b0, b1, b2) = med(&mut v, 1);
    let (y0, y1, y2) = med(&mut v, 3);
    let (p0, p1, p2) = med(&mut v, 4);
    let total: usize = v.iter().map(|x| x[3]).sum();
    println!("cells {}; T {} vertices ({:.2}% of {n}), {} arcs, {} bytes; hybrid defaults {} bytes (all metrics)", s.cells, s.t_nodes, 100.0 * s.t_nodes as f64 / n.max(1) as f64, s.t_arcs, s.t_bytes, s.ext_bytes);
    println!("cell vertices min/median/max {n0}/{n1}/{n2}; boundary {b0}/{b1}/{b2} (total {}); boundary pairs {p0}/{p1}/{p2}", v.iter().map(|x| x[1]).sum::<usize>());
    println!("cell bytes min/median/max {y0}/{y1}/{y2}, total {total}; manifest {} bytes", s.manifest_bytes);
}

/// The cut-size curve: for each `--max` (comma-separated), the figures of
/// the cut and gzip sizes (T, median and largest cell, all).
fn cmd_cell_curve(pack_path: &str, o: &[(String, String)]) {
    let maxes: Vec<u32> = o.iter().filter(|(k, _)| k == "max").flat_map(|(_, v)| v.split(',').map(|x| x.parse().unwrap_or_else(|_| die("bad --max"))).collect::<Vec<u32>>()).collect();
    let bytes = read(pack_path);
    let pack = cch_build::cch::pack::Pack::from_bytes(&bytes).unwrap_or_else(|e| die(&format!("{pack_path}: {e}")));
    println!("pack {pack_path}: {} bytes, gzip {}", bytes.len(), gzip_len(&bytes));
    for max in maxes {
        let cp = cch_build::cells::split(&pack, max, true);
        let mf = cch_build::cch::cells::Manifest::from_bytes(&cp.manifest).unwrap();
        let chunk = |p: usize| {
            let (b, e) = mf.range(p);
            &cp.chunks[b as usize..e as usize]
        };
        let mut sizes: Vec<(usize, usize)> = (1..=mf.cells()).map(|p| (chunk(p).len(), p)).collect();
        sizes.sort();
        let (med, big) = (sizes[sizes.len() / 2].1, sizes[sizes.len() - 1].1);
        println!("\n--max {max}");
        print_cell_stats(&cp.stats, pack.cch.node_count());
        println!(
            "gzip: T {} -> {}, median cell {} -> {}, largest cell {} -> {}, all chunks {} -> {}",
            chunk(0).len(), gzip_len(chunk(0)), chunk(med).len(), gzip_len(chunk(med)), chunk(big).len(), gzip_len(chunk(big)), cp.chunks.len(), gzip_len(&cp.chunks)
        );
    }
}

fn vm_hwm_kb() -> u64 {
    std::fs::read_to_string("/proc/self/status")
        .ok()
        .and_then(|s| s.lines().find(|l| l.starts_with("VmHWM")).and_then(|l| l.split_whitespace().nth(1)?.parse().ok()))
        .unwrap_or(0)
}

/// Timings and memory of the cell runtime (direct API, single thread):
/// load, customisation (all, one cell + T, T only), routes; memory with all
/// cells and with 3.
fn cmd_bench_cells(prefix: &str, o: &[(String, String)]) {
    use cch_build::cch::cellrt::{CellRouter, SnapResult};
    let runs: usize = num(o, "runs", 5).max(1);
    let queries: usize = num(o, "queries", 2000);
    let manifest = read(&format!("{prefix}.rcells"));
    let chunks = read(&format!("{prefix}.rchunks"));
    let boxed = |b: &[u8]| -> (Box<[u64]>, usize) {
        let mut v = vec![0u64; b.len().div_ceil(8)];
        for (i, c) in b.chunks(8).enumerate() {
            let mut w = [0u8; 8];
            w[..c.len()].copy_from_slice(c);
            v[i] = u64::from_le_bytes(w);
        }
        (v.into_boxed_slice(), b.len())
    };
    println!("load average before: {}; peak RSS so far {} KB", loadavg(), vm_hwm_kb());
    let open = || {
        let (b, l) = boxed(&manifest);
        CellRouter::new(b, l).unwrap_or_else(|e| die(&format!("manifest: {e}")))
    };
    let load = |r: &mut CellRouter, p: usize| {
        let (b, e) = r.manifest().range(p);
        let (buf, l) = boxed(&chunks[b as usize..e as usize]);
        r.load(p, buf, l).unwrap_or_else(|e| die(&format!("chunk {p}: {e}")));
    };
    if num(o, "three", 0u32) == 1 {
        // Only the skeleton and the three largest cells (peak RSS of this case).
        let mut r = open();
        load(&mut r, 0);
        let m = r.manifest().cells();
        let mut by: Vec<usize> = (0..m).collect();
        by.sort_by_key(|&c| std::cmp::Reverse(r.manifest().cell_stats[4 * c + 2]));
        for &c in by.iter().take(3) {
            load(&mut r, c + 1);
        }
        r.customize(0).unwrap();
        println!("T + 3 largest cells, metric 0 customised: runtime {:.1} MB; peak RSS {} KB (chunks file {} MB held by the tool)", r.bytes() as f64 / 1e6, vm_hwm_kb(), chunks.len() / 1_000_000);
        return;
    }
    let mut r = open();
    let m = r.manifest().cells();
    let metrics = r.metric_count();
    let names: Vec<String> = r.manifest().profiles.iter().map(|s| s.to_string()).chain(std::iter::once("length_dm".into())).collect();
    let t0 = Instant::now();
    load(&mut r, 0);
    let t_load = t0.elapsed();
    let t0 = Instant::now();
    for c in 0..m {
        load(&mut r, c + 1);
    }
    let all_load = t0.elapsed();
    println!("{m} cells; load T {}, all cells {} (copy, hash, checks, derived arrays, snapping trees)", ms(t_load), ms(all_load));
    // The largest cell, for the one-cell timing.
    let big = (0..m).max_by_key(|&c| r.manifest().cell_stats[4 * c + 2]).unwrap_or(0);
    let mut ext = [f64::INFINITY, f64::INFINITY, f64::NEG_INFINITY, f64::NEG_INFINITY];
    for c in 0..m {
        let b = &r.manifest().cell_bbox[4 * c..4 * c + 4];
        if b[0] <= b[2] {
            ext = [ext[0].min(b[0] as f64), ext[1].min(b[1] as f64), ext[2].max(b[2] as f64), ext[3].max(b[3] as f64)];
        }
    }
    let min = |v: &mut Vec<Duration>| {
        v.sort();
        v[0]
    };
    for k in 0..metrics {
        let first = Instant::now();
        r.customize(k).unwrap();
        let first = first.elapsed();
        let (mut full, mut one, mut tonly) = (Vec::new(), Vec::new(), Vec::new());
        for _ in 0..runs {
            for p in 0..=m {
                r.forget(p, k);
            }
            let t = Instant::now();
            r.customize(k).unwrap();
            full.push(t.elapsed());
            r.forget(big + 1, k);
            let t = Instant::now();
            r.customize(k).unwrap();
            one.push(t.elapsed());
            r.forget(0, k);
            let t = Instant::now();
            r.customize(k).unwrap();
            tonly.push(t.elapsed());
        }
        // Routes: random points in the cells' extent.
        let mut rng = Rng::new(7);
        let pts: Vec<(f64, f64)> = (0..2 * queries).map(|_| (ext[0] + rng.unit() * (ext[2] - ext[0]), ext[1] + rng.unit() * (ext[3] - ext[1]))).collect();
        let mut best = Duration::MAX;
        let mut found = 0;
        for _ in 0..runs {
            found = 0;
            let t = Instant::now();
            for i in 0..queries {
                let (a, b) = (pts[2 * i], pts[2 * i + 1]);
                if r.snap(0, k, a.0, a.1, f64::INFINITY) == Ok(SnapResult::Found)
                    && r.snap(1, k, b.0, b.1, f64::INFINITY) == Ok(SnapResult::Found)
                    && r.route(k, true).is_ok_and(|x| x.kind != cch_build::cch::route::Kind::None)
                {
                    found += 1;
                }
            }
            best = best.min(t.elapsed());
        }
        println!(
            "metric {:<9} customise: first {} (allocates), all cells + T {}, largest cell ({} arcs) + T {}, T only {}; snap+snap+route {:.1} µs ({found} routes of {queries})",
            names[k], ms(first), ms(min(&mut full)), r.manifest().cell_stats[4 * big + 2], ms(min(&mut one)), ms(min(&mut tonly)), best.as_secs_f64() * 1e6 / queries as f64
        );
    }
    println!("runtime bytes with all cells and every metric customised: {:.1} MB; peak RSS {} KB", r.bytes() as f64 / 1e6, vm_hwm_kb());
    drop(r);
    // Three cells (the three largest), one metric.
    let mut r = open();
    load(&mut r, 0);
    let mut by: Vec<usize> = (0..m).collect();
    by.sort_by_key(|&c| std::cmp::Reverse(r.manifest().cell_stats[4 * c + 2]));
    for &c in by.iter().take(3) {
        load(&mut r, c + 1);
    }
    r.customize(0).unwrap();
    println!("runtime bytes with T + 3 largest cells, metric 0 customised: {:.1} MB", r.bytes() as f64 / 1e6);
    println!("load average after: {}", loadavg());
}

fn cmd_stats(path: &str) {
    let bytes = read(path);
    let cch = load_cch(&bytes, path);
    println!("{}", cch_stats(&cch));
}

fn cmd_check(graph_path: &str, cch_path: &str, o: &[(String, String)]) {
    let pairs: usize = num(o, "pairs", 10_000);
    let seed: u64 = num(o, "seed", 1);
    let runs: usize = num(o, "runs", 5).max(1);
    let gbytes = read(graph_path);
    let cbytes = read(cch_path);
    let t0 = Instant::now();
    let g = load_graph(&gbytes, graph_path);
    let t1 = Instant::now();
    let cch = load_cch(&cbytes, cch_path);
    let t2 = Instant::now();
    let zero_copy = matches!(cch.up_head, Cow::Borrowed(_));
    println!(
        "load graph {} (validated), cch {} (validated, zero-copy: {})",
        ms(t1 - t0),
        ms(t2 - t1),
        if zero_copy { "yes" } else { "no" }
    );
    if g.node_count() != cch.node_count() || g.edge_count() != cch.edge_count() {
        die("graph and cch sizes differ");
    }
    let names: Vec<String> = {
        let given: Vec<String> = o.iter().filter(|(k, _)| k == "metric").map(|(_, v)| v.clone()).collect();
        if given.is_empty() { g.attrs.iter().map(|(n, _)| n.clone()).collect() } else { given }
    };
    if names.is_empty() {
        die("the graph has no edge attribute to use as a metric");
    }
    let n = g.node_count() as u32;
    if n == 0 {
        die("empty graph");
    }
    let tails = g.tails();
    let mut metric = Metric::new(&cch);
    let mut query = Query::new(&cch);
    let mut dij = Dijkstra::new(n as usize);
    let mut failures = 0usize;
    for name in &names {
        let w = g.attr(name).unwrap_or_else(|| die(&format!("no edge attribute {name}")));
        println!("\nmetric {name}");
        let mut times = Vec::new();
        for _ in 0..runs {
            let t = Instant::now();
            metric.customize(&cch, w).unwrap_or_else(|e| die(&format!("customisation: {e}")));
            times.push(t.elapsed());
        }
        times.sort();
        println!("  customise            min {} median {} ({} runs)", ms(times[0]), ms(times[runs / 2]), runs);

        let mut rng = Rng::new(seed);
        let st: Vec<(u32, u32)> = (0..pairs).map(|_| (rng.below_u32(n), rng.below_u32(n))).collect();

        // Distances only.
        let t = Instant::now();
        let mut sum = 0u64;
        let mut visited = 0u64;
        for &(s, t) in &st {
            sum = sum.wrapping_add(query.distance(&cch, &metric, s, t) as u64);
            visited += query.visited as u64;
        }
        let dt = t.elapsed();
        std::hint::black_box(sum);
        println!(
            "  query (distance)     {:.2} µs/query, {:.0} queries/s, {:.1} tree nodes visited on average",
            dt.as_secs_f64() * 1e6 / pairs as f64,
            pairs as f64 / dt.as_secs_f64(),
            visited as f64 / pairs as f64
        );

        // Distances and unpacked paths.
        let mut cch_dist = Vec::with_capacity(pairs);
        let mut paths: Vec<Vec<u32>> = Vec::with_capacity(pairs);
        let (mut edges, mut nodes) = (Vec::new(), Vec::new());
        let t = Instant::now();
        let mut path_edges = 0usize;
        for &(s, t) in &st {
            let d = query.distance(&cch, &metric, s, t);
            cch_dist.push(d);
            if d != INF {
                query.path(&cch, &metric, &mut edges, &mut nodes).unwrap_or_else(|e| die(&format!("unpack: {e:?}")));
                path_edges += edges.len();
            }
            paths.push(edges.clone());
        }
        let dt = t.elapsed();
        println!(
            "  query + unpack       {:.2} µs/query (incl. copying paths), {:.1} edges per path",
            dt.as_secs_f64() * 1e6 / pairs as f64,
            path_edges as f64 / pairs.max(1) as f64
        );

        // Dijkstra.
        let t = Instant::now();
        let mut dij_dist = Vec::with_capacity(pairs);
        let mut settled = 0usize;
        for &(s, t) in &st {
            dij_dist.push(dij.run(&g, w, s, Some(t)));
            settled += dij.settled;
        }
        let dt = t.elapsed();
        println!(
            "  dijkstra             {:.2} µs/query, {:.0} nodes settled on average",
            dt.as_secs_f64() * 1e6 / pairs as f64,
            settled as f64 / pairs as f64
        );

        // Compare.
        let mut wrong_dist = 0usize;
        let mut bad_path = 0usize;
        let mut reachable = 0usize;
        for (i, &(s, t)) in st.iter().enumerate() {
            if cch_dist[i] != dij_dist[i] {
                wrong_dist += 1;
                if wrong_dist <= 5 {
                    eprintln!("  MISMATCH {s} -> {t}: cch {} dijkstra {}", cch_dist[i], dij_dist[i]);
                }
                continue;
            }
            if cch_dist[i] == INF {
                continue;
            }
            reachable += 1;
            let p = &paths[i];
            let mut ok = p.first().map_or(s == t, |&e| tails[e as usize] == s)
                && p.last().map_or(s == t, |&e| g.head[e as usize] == t);
            ok &= p.windows(2).all(|x| g.head[x[0] as usize] == tails[x[1] as usize]);
            ok &= p.iter().map(|&e| w[e as usize] as u64).sum::<u64>() == cch_dist[i] as u64;
            if !ok {
                bad_path += 1;
            }
        }
        println!(
            "  agreement            {} pairs, {} reachable, {} distance mismatches, {} invalid paths",
            pairs, reachable, wrong_dist, bad_path
        );
        failures += wrong_dist + bad_path;
    }
    if failures > 0 {
        die(&format!("{failures} failures"));
    }
}

/// One output line per query:
/// `snap0 snap1 route cost length_dm points arcs kind edge0 seg0 edge1 seg1 x0 y0 x1 y1`
/// (statuses as in `cch::ffi`; route fields 0 unless both snaps were found;
/// the snapped points last, shortest round-trip `f64`), then with
/// `--polyline 1` a line `P x y x y ...` (the polyline's `f32` values).
fn cmd_route(pack_path: &str, queries: &str, o: &[(String, String)]) {
    use cch_build::cch::ffi::*;
    let polyline = num(o, "polyline", 0u32) == 1;
    let bytes = read(pack_path);
    let mut rt = cch_build::runtime::Runtime::open(&bytes).unwrap_or_else(|e| die(&format!("{pack_path}: rt_open error {e}")));
    let metrics = rt.out()[OUT_PROFILES] as u32 + 1;
    for k in 0..metrics {
        if rt.customize(k) != OK {
            die("customisation failed");
        }
    }
    let text = std::fs::read_to_string(queries).unwrap_or_else(|e| die(&format!("{queries}: {e}")));
    let mut out = String::new();
    for (i, line) in text.lines().enumerate() {
        if line.trim().is_empty() {
            continue;
        }
        let f: Vec<f64> = line.split_whitespace().map(|w| w.parse().unwrap_or_else(|_| die(&format!("{queries}:{}: bad number {w}", i + 1)))).collect();
        if f.len() != 6 {
            die(&format!("{queries}:{}: expected metric x0 y0 x1 y1 max_dist", i + 1));
        }
        let k = f[0] as u32;
        let s0 = rt.snap(0, k, f[1], f[2], f[5]);
        let s1 = rt.snap(1, k, f[3], f[4], f[5]);
        let r = if s0 == OK && s1 == OK { rt.route(k) } else { ERR_NO_SNAP };
        let o = rt.out();
        let g = |i: usize| if r == OK { o[i] } else { 0.0 };
        let sn = |slot: usize, i: usize| o[OUT_SNAP + SNAP_LEN * slot + i];
        out.push_str(&format!(
            "{s0} {s1} {r} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?}\n",
            g(OUT_COST), g(OUT_LENGTH_DM), g(OUT_POINTS), g(OUT_PATH_ARCS), g(OUT_KIND),
            sn(0, SNAP_EDGE), sn(0, SNAP_SEG), sn(1, SNAP_EDGE), sn(1, SNAP_SEG),
            sn(0, SNAP_X), sn(0, SNAP_Y), sn(1, SNAP_X), sn(1, SNAP_Y)
        ));
        if polyline {
            out.push('P');
            if r == OK {
                for v in rt.polyline() {
                    out.push_str(&format!(" {v:?}"));
                }
            }
            out.push('\n');
        }
    }
    print!("{out}");
}

fn loadavg() -> String {
    std::fs::read_to_string("/proc/loadavg").map_or_else(|_| "?".into(), |l| l.split_whitespace().take(3).collect::<Vec<_>>().join(" "))
}

/// Timings of the runtime through its export table. Every figure is the
/// minimum over `runs` passes (the machine may be loaded: the load average is
/// printed with them), each pass timing `queries` operations as one block.
fn cmd_bench_pack(pack_path: &str, o: &[(String, String)]) {
    use cch_build::cch::ffi::*;
    let queries: usize = num(o, "queries", 10_000);
    let runs: usize = num(o, "runs", 5).max(1);
    let seed: u64 = num(o, "seed", 1);
    let bytes = read(pack_path);
    println!("load average before: {}", loadavg());
    let mut opens = Vec::new();
    for _ in 0..runs {
        let t = Instant::now();
        let rt = cch_build::runtime::Runtime::open(&bytes).unwrap_or_else(|e| die(&format!("rt_open error {e}")));
        opens.push(t.elapsed());
        drop(rt);
    }
    opens.sort();
    let mut rt = cch_build::runtime::Runtime::open(&bytes).unwrap();
    let pack = cch_build::cch::pack::Pack::from_bytes(&bytes).unwrap();
    println!(
        "pack {pack_path}: {} bytes, {} nodes, {} arcs, {} edges, {} segments; runtime allocates {:.1} MB at open; zero-copy {}",
        bytes.len(), rt.out()[OUT_NODES], rt.out()[OUT_ARCS], rt.out()[OUT_EDGES], rt.out()[OUT_SEGMENTS], rt.out()[OUT_BYTES] / 1e6,
        rt.out()[OUT_ZERO_COPY] == 1.0
    );
    println!("open (copy, parse, validate, components, snapping tree, allocations): min {} median {}", ms(opens[0]), ms(opens[runs / 2]));
    let mut ext = [f64::INFINITY, f64::INFINITY, f64::NEG_INFINITY, f64::NEG_INFINITY];
    for p in pack.shape_xy.as_chunks::<2>().0 {
        ext = [ext[0].min(p[0] as f64), ext[1].min(p[1] as f64), ext[2].max(p[0] as f64), ext[3].max(p[1] as f64)];
    }
    let metrics = pack.metric_count() as u32;
    let names: Vec<&str> = pack.profiles.iter().copied().chain(std::iter::once("length_dm")).collect();
    let min = |v: &mut Vec<Duration>| {
        v.sort();
        v[0]
    };
    for k in 0..metrics {
        // Snapping restricted to the largest strongly connected component.
        let w = pack.weights(k as usize);
        let open = (0..pack.edge_count())
            .filter(|&e| pack.edge_arcs[e].iter().any(|&a| a != cch_build::cch::INVALID && w[a as usize] != INF))
            .count();
        let snappable = pack.edge_mask.iter().filter(|&&m| m & (1 << k) != 0).count();
        let mut t = Vec::new();
        for _ in 0..runs {
            let t0 = Instant::now();
            if rt.customize(k) != OK {
                die("customisation failed");
            }
            t.push(t0.elapsed());
        }
        let custom = min(&mut t);
        let mut rng = Rng::new(seed);
        let pts: Vec<(f64, f64)> = (0..2 * queries)
            .map(|_| (ext[0] + rng.unit() * (ext[2] - ext[0]), ext[1] + rng.unit() * (ext[3] - ext[1])))
            .collect();
        // Each pass snaps both points of every query, then does the step measured.
        let mut pass = |step: &mut dyn FnMut(&mut cch_build::runtime::Runtime)| {
            let mut v = Vec::new();
            for _ in 0..runs {
                let t0 = Instant::now();
                for i in 0..queries {
                    let (a, b) = (pts[2 * i], pts[2 * i + 1]);
                    if rt.snap(0, k, a.0, a.1, f64::INFINITY) == OK && rt.snap(1, k, b.0, b.1, f64::INFINITY) == OK {
                        step(&mut rt);
                    }
                }
                v.push(t0.elapsed());
            }
            min(&mut v)
        };
        let snaps = pass(&mut |_| ());
        let costs = pass(&mut |rt| {
            rt.route_cost(k);
        });
        let routes = pass(&mut |rt| {
            rt.route(k);
        });
        let (mut found, mut q, mut points) = (0usize, 0.0, 0.0);
        for i in 0..queries {
            let (a, b) = (pts[2 * i], pts[2 * i + 1]);
            if rt.snap(0, k, a.0, a.1, f64::INFINITY) == OK && rt.snap(1, k, b.0, b.1, f64::INFINITY) == OK && rt.route(k) == OK {
                found += 1;
                q += rt.out()[OUT_QUERIES];
                points += rt.out()[OUT_POINTS];
            }
        }
        let per = |d: Duration| d.as_secs_f64() * 1e6 / queries as f64;
        println!(
            "metric {:<9} {snappable} of {open} open edges snappable ({} outside the largest component); customise {}; snap {:.2} µs; \
             query {:.2} µs ({:.1} CCH queries); unpack + polyline {:.2} µs ({:.0} points); route {:.2} µs; {found} routes of {queries}",
            names[k as usize], open - snappable, ms(custom), per(snaps) / 2.0, per(costs) - per(snaps), q / found.max(1) as f64,
            per(routes) - per(costs), points / found.max(1) as f64, per(routes) - per(snaps)
        );
    }
    println!("load average after: {} (minimum of {runs} passes each)", loadavg());
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    match args.first().map(String::as_str) {
        Some("build") if args.len() >= 3 => cmd_build(&args[1], &args[2], &opts(&args[3..])),
        Some("check") if args.len() >= 3 => cmd_check(&args[1], &args[2], &opts(&args[3..])),
        Some("stats") if args.len() == 2 => cmd_stats(&args[1]),
        Some("filter") if args.len() == 4 => cmd_filter(&args[1], &args[2], &args[3]),
        Some("cells") if args.len() >= 3 => cmd_cells(&args[1], &args[2], &opts(&args[3..])),
        Some("cell-curve") if args.len() >= 2 => cmd_cell_curve(&args[1], &opts(&args[2..])),
        Some("bench-cells") if args.len() >= 2 => cmd_bench_cells(&args[1], &opts(&args[2..])),
        Some("custom") if args.len() >= 3 => cmd_custom(&args[1], &args[2], &opts(&args[3..])),
        Some("route") if args.len() >= 3 => cmd_route(&args[1], &args[2], &opts(&args[3..])),
        Some("bench-pack") if args.len() >= 2 => cmd_bench_pack(&args[1], &opts(&args[2..])),
        _ => usage(),
    }
}
