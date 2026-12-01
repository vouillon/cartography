//! `cch`: build a CCH from a graph file, and check it against Dijkstra.
//!
//! ```text
//! cch build GRAPH OUT.cch [--leaf N] [--fraction F]
//!     order (inertial flow) + contract, write the topology, print stats
//! cch check GRAPH CCH [--metric NAME]... [--pairs N] [--seed S] [--runs R]
//!     customise for each metric (default: every edge attribute), run N
//!     random queries with unpacking, compare with Dijkstra, print timings
//! cch stats CCH
//! ```

use cch_build::cch::{Cch, Graph, INF, Metric, Query};
use cch_build::dijkstra::Dijkstra;
use cch_build::rng::Rng;
use cch_build::stats::cch_stats;
use cch_build::{OrderConfig, build};
use std::borrow::Cow;
use std::process::exit;
use std::time::{Duration, Instant};

fn die(msg: &str) -> ! {
    eprintln!("cch: {msg}");
    exit(2)
}

fn usage() -> ! {
    die("usage: cch build GRAPH OUT.cch [--leaf N] [--fraction F]\n       cch check GRAPH CCH [--metric NAME]... [--pairs N] [--seed S] [--runs R]\n       cch stats CCH")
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

fn cmd_build(graph_path: &str, out: &str, o: &[(String, String)]) {
    let cfg = OrderConfig {
        leaf_size: num(o, "leaf", OrderConfig::default().leaf_size),
        source_fraction: num(o, "fraction", OrderConfig::default().source_fraction),
    };
    let bytes = read(graph_path);
    let g = load_graph(&bytes, graph_path);
    println!("graph {graph_path}: {} nodes, {} edges", g.node_count(), g.edge_count());
    println!("config: leaf size {}, source fraction {}", cfg.leaf_size, cfg.source_fraction);
    let (cch, t) = build(&g, &cfg);
    println!("time symmetrise       {}", ms(t.symmetrize));
    println!("time order            {}", ms(t.order));
    println!("time contract         {}", ms(t.contract));
    println!("{}", cch_stats(&cch));
    let out_bytes = cch.to_bytes();
    std::fs::write(out, &out_bytes).unwrap_or_else(|e| die(&format!("{out}: {e}")));
    println!("wrote {out}: {} bytes", out_bytes.len());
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

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    match args.first().map(String::as_str) {
        Some("build") if args.len() >= 3 => cmd_build(&args[1], &args[2], &opts(&args[3..])),
        Some("check") if args.len() >= 3 => cmd_check(&args[1], &args[2], &opts(&args[3..])),
        Some("stats") if args.len() == 2 => cmd_stats(&args[1]),
        _ => usage(),
    }
}
