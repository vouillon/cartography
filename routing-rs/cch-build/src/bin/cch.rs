//! `cch`: build a CCH from a graph file, and check it against Dijkstra.
//!
//! ```text
//! cch build GRAPH OUT.cch [--open P1,P2] [--legacy 1] [--leaf N] [--cutter if|fc] [--dirs K]
//!           [--reduce 0|1] [--balance B] [--init F] [--threads T] [--fraction F]
//!           [--nodes IDS --partition-out P [--previous F]]
//!           [--arc-edge F --restrictions F --copies-out C]
//!     order (FlowCutter on the reduced graph by default; --legacy 1: the M7
//!     inertial flow) + contract, write the topology, print stats; with
//!     --open, the topology of the arcs open to one of those profiles (a
//!     profile group), on the vertices of those arcs only; with
//!     --partition-out, also the partition of the group (`cch_build::partition`),
//!     named by the OSM node ids of the vertices of GRAPH (IDS: 64-bit
//!     little-endian integers); with --previous, ordered as the partition file
//!     F of the previous build did where the graph still allows it
//!     (`cch_build::reuse`), afresh if F has no such group or was made with
//!     other options (it says so); with --restrictions, the turn restrictions
//!     of the only profile of --open (`cch_build::turns`: directed edges
//!     `2 e + r`, --arc-edge giving that of each arc of GRAPH), the topology
//!     obeys them, and the copies of vertices it needs are written to
//!     C.copy_of and C.copy_arcs: the sections of the pack, `u32`s
//! cch custom GRAPH CCH [--metric NAME]... [--runs R] [--threads T]
//!     customisation timings (T > 1: parallel over separator subtrees)
//! cch filter GRAPH P1,P2 OUT.graph
//!     the subgraph of the arcs open to some of these profiles, on their vertices
//! cch regroup OLD.routing OUT.routing [--groups SPEC] [--threads T] ...
//!     a routing pack (format 1, 3 or 4) rewritten in format 4 with one topology
//!     per profile group: SPEC is `;`-separated groups of `,`-separated
//!     profiles, `length` naming the group of the length metric, left out
//!     without it (default: the car, then the other profiles together)
//! cch cells PACK.routing OUT [--max N] [--max-bytes B] [--cells N] [--boxes N] [--hybrid 0|1]
//!         [--share-min B] [--estimate format5|phase1] [--est-* X]
//!         [--partition P]... [--partition-out F] [--remove-partitions 0|1]
//!     the pack in cells (OUT.rcells, OUT.rchunks), cells of at most N vertices;
//!     --partition: what `cch build --partition-out` wrote for each group, with
//!     the cells of the previous build to keep; --partition-out: all of them in
//!     one file with the cells, for the --previous of the next build;
//!     --remove-partitions 1: remove the --partition input files on exit
//! cch cell-split PREFIX OUT [--max-mb 480] [--max-bytes B]
//! cch cell-split PREFIX DIR --name NAME [--max-mb 480] [--max-bytes B]
//!     splits PREFIX.rchunks at chunk boundaries into OUT.rchunks, OUT.001.rchunks, ...
//!     of at most --max-mb MiB, recording `chunk_parts` in OUT.rcells without rewriting
//!     OUT.rcellsidx; with --name, writes DIR/NAME.* and has the manifest name its data
//!     (even in one part), so that it can be published under another name
//!     (web/deploy_map.py)
//! cch cell-curve PACK.routing --max-bytes B1,B2,... [--max N]
//!     figures of the cut for several cell sizes (bytes, gzip, boundaries)
//! cch bench-cells OUT [--runs R] [--queries N] [--reps R] [--cells N] [--permille P] [--only-t 1]
//!     the cell runtime: loads, customisation (all, one cell + T, T), routes, memory
//! cch check GRAPH CCH [--metric NAME]... [--pairs N] [--seed S] [--runs R]
//!     customise for each metric (default: every edge attribute), run N
//!     random queries with unpacking, compare with Dijkstra, print timings
//! cch stats CCH
//! cch route PACK QUERIES [--polyline 0|1|2] [--fields all] [--alternatives N]
//!     the reference of the browser tests: for each line `metric x0 y0 x1 y1
//!     max_dist` of QUERIES (frame coordinates, f64 as printed by
//!     JavaScript), snaps both points and routes through the runtime's
//!     export table (the code of the wasm module, natively); prints one line
//!     per query (see `cmd_route`), and the polyline after it if asked; then at
//!     most N alternatives (see `alternative_lines`)
//! cch cell-route PREFIX QUERIES [--polyline 0|1|2] [--fields all] [--alternatives N] [--hybrid 0|1] [--budget MB]
//!     the same through the cell runtime on a cell pack, loading what it
//!     asks for (the oracle check of a cell pack against its monolithic pack)
//! cch queries PACK [--per-metric N] [--metrics K1,K2] [--seed S]
//!     random query lines for the two above
//! cch bench-pack PACK [--queries N] [--runs R] [--seed S]
//!     timings of the runtime on a routing pack: open, customisation per
//!     metric, snap, route (queries, unpacking, polyline)
//! ```

use cch_build::cch::{Cch, Graph, INF, INVALID, Metric, Query};
use cch_build::dijkstra::Dijkstra;
use cch_build::partition::Partition;
use cch_build::rng::Rng;
use cch_build::stats::cch_stats;
use cch_build::{Cutter, OrderConfig};
use std::borrow::Cow;
use std::process::exit;
use std::time::{Duration, Instant};

fn die(msg: &str) -> ! {
    eprintln!("cch: {msg}");
    exit(2)
}

fn usage() -> ! {
    die(
        "usage: cch build GRAPH OUT.cch [--open P1,P2] [--legacy 1] [--leaf N] [--cutter if|fc] [--dirs K] [--reduce 0|1] [--balance B] [--init F] [--threads T] [--region-size N] [--nodes IDS --partition-out P [--previous F]] [--arc-edge F --restrictions F --copies-out C]\n       cch custom GRAPH CCH [--metric NAME]... [--runs R] [--threads T]\n       cch filter GRAPH P1,P2 OUT.graph\n       cch regroup OLD.routing OUT.routing [--groups SPEC] [--threads T]\n       cch cells PACK OUT [--max N] [--max-bytes B] [--cells N] [--boxes N] [--hybrid 0|1] [--share-min B] [--estimate format5|phase1] [--est-* X] [--partition P]... [--partition-out F] [--remove-partitions 0|1]\n       cch cell-split PREFIX OUT|DIR [--name NAME] [--max-mb 480] [--max-bytes B]\n       cch cell-curve PACK --max-bytes B1,B2 [--max N] [--boxes N]\n       cch cell-fetch PREFIX [--gap B] [--short LON0,LAT0,LON1,LAT1] [--long ...] [--modes M1,M2] [--profiles P1,P2]\n       cch bench-cells OUT [--runs R] [--queries N] [--reps R] [--cells N] [--permille P] [--only-t 1]\n       cch perfect GRAPH CCH --metric NAME... [--pairs N] [--runs R]\n       cch check GRAPH CCH [--metric NAME]... [--pairs N] [--seed S] [--runs R]\n       cch stats CCH\n       cch route PACK QUERIES [--polyline 0|1|2] [--fields all] [--alternatives N]\n       cch cell-route PREFIX QUERIES [--polyline 0|1|2] [--fields all] [--alternatives N] [--hybrid 0|1] [--budget MB]\n       cch queries PACK [--per-metric N] [--metrics K1,K2] [--seed S]\n       cch bench-pack PACK [--queries N] [--runs R] [--seed S]",
    )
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

/// The last value given to an option.
fn text<'o>(o: &'o [(String, String)], k: &str) -> Option<&'o str> {
    o.iter()
        .rev()
        .find(|(n, _)| n == k)
        .map(|(_, v)| v.as_str())
}

fn num<T: std::str::FromStr>(o: &[(String, String)], k: &str, default: T) -> T {
    o.iter()
        .rev()
        .find(|(n, _)| n == k)
        .map_or(default, |(_, v)| {
            v.parse().unwrap_or_else(|_| die(&format!("bad --{k}")))
        })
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
fn flag01(o: &[(String, String)], k: &str, default: bool) -> bool {
    match text(o, k) {
        None => default,
        Some("0") => false,
        Some("1") => true,
        Some(v) => die(&format!("bad --{k} {v:?} (expected 0 or 1)")),
    }
}

fn order_config(o: &[(String, String)]) -> OrderConfig {
    let base = if flag01(o, "legacy", false) {
        OrderConfig::legacy()
    } else {
        OrderConfig::default()
    };
    OrderConfig {
        leaf_size: num(o, "leaf", base.leaf_size),
        source_fraction: num(o, "fraction", base.source_fraction),
        cutter: match o
            .iter()
            .rev()
            .find(|(k, _)| k == "cutter")
            .map(|(_, v)| v.as_str())
        {
            None => base.cutter,
            Some("if") => Cutter::Inertial,
            Some("fc") => Cutter::FlowCutter,
            Some(_) => die("bad --cutter (if or fc)"),
        },
        directions: num(o, "dirs", base.directions),
        reduce: flag01(o, "reduce", base.reduce),
        min_balance: num(o, "balance", base.min_balance),
        init_fraction: num(o, "init", base.init_fraction),
        threads: num(o, "threads", base.threads),
        region_size: num(o, "region-size", base.region_size),
    }
}

/// A large input file, mapped rather than read.
fn map(path: &str) -> cch_build::Mapped {
    cch_build::Mapped::open(path).unwrap_or_else(|e| die(&format!("{path}: {e}")))
}

fn read_partition(path: &str) -> Partition {
    let bytes = map(path);
    Partition::from_bytes(&bytes).unwrap_or_else(|e| die(&format!("{path}: {e}")))
}

/// The OSM node ids of the `n` vertices of a graph (`cch build --nodes`).
fn read_nodes(path: &str, n: usize) -> Vec<u64> {
    let bytes = map(path);
    if bytes.len() != 8 * n {
        die(&format!(
            "{path}: {} bytes, not the 64-bit ids of the {n} vertices of the graph",
            bytes.len()
        ));
    }
    let ids: Vec<u64> = bytes
        .chunks_exact(8)
        .map(|b| u64::from_le_bytes(b.try_into().unwrap()))
        .collect();
    let mut sorted = ids.clone();
    if sorted.len() >= 131_072 {
        let mid = sorted.len() / 2;
        let (a, b) = sorted.split_at_mut(mid);
        std::thread::scope(|sc| {
            let h = sc.spawn(|| a.sort_unstable());
            b.sort_unstable();
            h.join().unwrap();
        });
        if a.windows(2).any(|w| w[0] == w[1]) || b.windows(2).any(|w| w[0] == w[1]) {
            die(&format!("{path}: a node id twice"));
        }
        let (mut i, mut j) = (0, 0);
        while i < a.len() && j < b.len() {
            match a[i].cmp(&b[j]) {
                std::cmp::Ordering::Less => i += 1,
                std::cmp::Ordering::Greater => j += 1,
                std::cmp::Ordering::Equal => die(&format!("{path}: a node id twice")),
            }
        }
    } else {
        sorted.sort_unstable();
        if sorted.windows(2).any(|w| w[0] == w[1]) {
            die(&format!("{path}: a node id twice"));
        }
    }
    ids
}

/// Writes the partition of a topology and says what it reuses of `previous`.
fn build_with_partition(
    g: &Graph,
    open: &[&str],
    cfg: &OrderConfig,
    o: &[(String, String)],
    turns: Option<cch_build::group::Turns>,
    out: &str,
) -> cch_build::group::Built {
    let nodes_path = text(o, "nodes").unwrap_or_else(|| die("--partition-out needs --nodes"));
    let nodes = read_nodes(nodes_path, g.node_count());
    let prev_path = text(o, "previous").map(str::to_string);
    let name = open.join(",");
    let group = prev_path.as_deref().and_then(|f| {
        let mut p = read_partition(f);
        fn set(s: &str) -> Vec<&str> {
            let mut v: Vec<&str> = s.split(',').collect();
            v.sort_unstable();
            v
        }
        let target = set(&name);
        let Some(pos) = p.groups.iter().position(|g| set(&g.profiles) == target) else {
            let has: Vec<&str> = p.groups.iter().map(|g| g.profiles.as_str()).collect();
            println!(
                "partition: ordered afresh: {f} has no group {name}, only {}",
                has.join("; ")
            );
            return None;
        };
        let group = p.groups.swap_remove(pos);
        drop(p);
        if group.order_options != cfg.key() {
            println!(
                "partition: ordered afresh: {f} was made with other options ({}; now {})",
                group.order_options,
                cfg.key()
            );
            return None;
        }
        Some(group)
    });
    cch_build::group::build_group_restricted(
        g,
        open,
        cfg,
        Some((nodes, group)),
        turns,
        |partition, stats| {
            if let Some(s) = stats {
                let most = s.redone.iter().max().unwrap_or(&0);
                println!(
                    "partition: {} vertices kept, {} new, {} gone; {} of joined components placed again; {} edges across the tree, {} vertices raised ({} new), {} lowered; {} subtrees ordered again ({} vertices, the largest {most})",
                    s.kept,
                    s.new,
                    s.gone,
                    s.joined,
                    s.crossing,
                    s.raised,
                    s.raised_new,
                    s.lowered,
                    s.redone.len(),
                    s.redone.iter().sum::<usize>()
                );
            }
            let groups = vec![partition];
            std::fs::write(out, Partition { groups }.to_bytes())
                .unwrap_or_else(|e| die(&format!("{out}: {e}")));
        },
    )
    .unwrap_or_else(|e| {
        die(&match &prev_path {
            Some(f) => format!("{f}: {e}"),
            None => e,
        })
    })
}

/// Writes `u32`s, little-endian, streamed without allocating a full byte copy.
fn write_u32s(path: &str, values: &[u32]) {
    use std::io::Write;
    let res = std::fs::File::create(path).and_then(|f| {
        let mut w = std::io::BufWriter::with_capacity(64 * 1024, f);
        for chunk in values.chunks(16 * 1024) {
            let mut buf = [0u8; 64 * 1024];
            for (i, &x) in chunk.iter().enumerate() {
                buf[4 * i..4 * i + 4].copy_from_slice(&x.to_le_bytes());
            }
            w.write_all(&buf[..4 * chunk.len()])?;
        }
        w.flush()
    });
    res.unwrap_or_else(|e| die(&format!("{path}: {e}")));
}

fn cmd_build(graph_path: &str, out: &str, o: &[(String, String)]) {
    let cfg = order_config(o);
    let bytes = map(graph_path);
    let g = load_graph(&bytes, graph_path);
    cch_build::memtrace("loaded");
    println!(
        "graph {graph_path}: {} nodes, {} edges",
        g.node_count(),
        g.edge_count()
    );
    println!("config: {cfg:?}");
    let open: Vec<&str> = o
        .iter()
        .rev()
        .find(|(k, _)| k == "open")
        .map_or_else(Vec::new, |(_, v)| v.split(',').collect());
    let restrictions = text(o, "restrictions").map(|f| {
        let need =
            |k: &str| text(o, k).unwrap_or_else(|| die(&format!("--restrictions needs --{k}")));
        let r_bytes = map(f);
        if r_bytes.len() % 4 != 0 {
            die(&format!("{f}: truncated restrictions file"));
        }
        let r = cch_build::turns::read_restrictions(&cch_build::cch::flat::u32_view(&r_bytes));
        let arc_edge = map(need("arc-edge"));
        if arc_edge.len() != 4 * g.edge_count() {
            die(&format!("{}: not one edge per arc", need("arc-edge")));
        }
        let r = r.unwrap_or_else(|e| die(&format!("{f}: {e}")));
        (r, arc_edge, need("copies-out"))
    });
    let arc_edge = restrictions.as_ref().map_or(Cow::Borrowed(&[][..]), |r| {
        cch_build::cch::flat::u32_view(&r.1)
    });
    let turns = restrictions.as_ref().map(|r| cch_build::group::Turns {
        arc_edge: &arc_edge,
        restrictions: &r.0,
    });
    let built = match text(o, "partition-out") {
        Some(p) => build_with_partition(&g, &open, &cfg, o, turns, p),
        None if text(o, "previous").is_some() => die("--previous needs --partition-out"),
        None => cch_build::group::build_group_restricted(&g, &open, &cfg, None, turns, |_, _| ())
            .unwrap_or_else(|e| die(&e)),
    };
    let (cch, t) = (built.cch, built.times);
    cch_build::memtrace("grouped");
    if !open.is_empty() {
        let arcs = cch
            .edge_dir
            .iter()
            .filter(|&&d| d != cch_build::cch::topology::DIR_NONE)
            .count();
        println!(
            "group {}: {} of {} vertices, {arcs} of {} arcs (self-loops not counted)",
            open.join(","),
            cch.node_count(),
            g.node_count(),
            g.edge_count()
        );
    }
    println!("time symmetrise       {}", ms(t.symmetrize));
    println!("time order            {}", ms(t.order));
    println!("time contract         {}", ms(t.contract));
    println!("{}", cch_stats(&cch));
    // Streamed: no copy of the topology in memory.
    let len = std::fs::File::create(out)
        .and_then(|f| {
            let mut w = std::io::BufWriter::new(f);
            let len = cch_build::flatio::write_cch(&mut w, &cch)?;
            std::io::Write::flush(&mut w)?;
            Ok(len)
        })
        .unwrap_or_else(|e| die(&format!("{out}: {e}")));
    cch_build::memtrace("written");
    println!("wrote {out}: {len} bytes");
    if let (Some(turned), Some((r, _, copies))) = (built.turned, &restrictions) {
        drop(cch);
        let (w, s) = (g.attr(open[0]).expect("built"), turned.stats);
        write_u32s(&format!("{copies}.copy_of"), &turned.copy_of);
        write_u32s(&format!("{copies}.copy_arcs"), &turned.moved);
        let net = turned.graph(&g, &arc_edge, w).expect("built");
        println!(
            "turn restrictions: {} sequences of edges, {} turns forbidden, and {} U-turns that evade them; {} copies of vertices, {} arcs for {}; {} roads closed off by them, where no route starts or ends",
            r.len(),
            s.forbidden,
            s.u_turns,
            s.copies,
            s.arcs,
            s.replaced,
            cch_build::turns::closed_off(&g, &arc_edge, w, &net)
        );
    }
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
    let given: Vec<String> = o
        .iter()
        .filter(|(k, _)| k == "metric")
        .map(|(_, v)| v.clone())
        .collect();
    let names: Vec<String> = if given.is_empty() {
        g.attrs.iter().map(|(n, _)| n.clone()).collect()
    } else {
        given
    };
    let mut metric = Metric::new(&cch);
    let mut reference = Metric::new(&cch);
    println!("load average before: {}", loadavg());
    for name in &names {
        let w = g
            .attr(name)
            .unwrap_or_else(|| die(&format!("no edge attribute {name}")));
        let mut times = Vec::new();
        for _ in 0..runs {
            let t = Instant::now();
            cch_build::parallel::customize(&cch, &mut metric, w, threads)
                .unwrap_or_else(|e| die(&format!("customisation: {e}")));
            times.push(t.elapsed());
        }
        times.sort();
        reference.customize(&cch, w).unwrap();
        let same = reference.w == metric.w && reference.how == metric.how;
        println!(
            "metric {name:<10} customise min {} median {} ({runs} runs, {threads} threads), equal to sequential: {same}",
            ms(times[0]),
            ms(times[runs / 2])
        );
        if !same {
            die("parallel customisation differs");
        }
    }
    println!("load average after: {}", loadavg());
}

/// The subgraph of the arcs open to some profile of a group (comma
/// separated), on the vertices of those arcs, all attributes kept.
fn cmd_filter(graph_path: &str, profiles: &str, out: &str) {
    let bytes = read(graph_path);
    let g = load_graph(&bytes, graph_path);
    let names: Vec<&str> = profiles.split(',').collect();
    let keep = cch_build::group::open_arcs(&g, &names).unwrap_or_else(|e| die(&e));
    let (f, vertex, arc) = cch_build::group::subgraph(&g, &keep);
    let b = f.to_bytes();
    std::fs::write(out, &b).unwrap_or_else(|e| die(&format!("{out}: {e}")));
    println!(
        "wrote {out}: {} of {} arcs open to {profiles}, {} of {} vertices",
        arc.len(),
        g.edge_count(),
        vertex.len(),
        g.node_count()
    );
}

/// The options of the cut: `--max N`, `--max-bytes B`, `--cells N`,
/// `--piece-arcs N`, `--page-cells N`, `--boxes N`, `--share-min B`,
/// `--estimate format5|phase1`, `--est-* X`.
fn cut_options(o: &[(String, String)]) -> cch_build::cells::CutOptions {
    use cch_build::cells::Estimate;
    let d = cch_build::cells::CutOptions::default();
    let e = match o.iter().rev().find(|(k, _)| k == "estimate") {
        None => d.estimate,
        Some((_, v)) if v == "format5" => Estimate::FORMAT5,
        Some((_, v)) if v == "phase1" => Estimate::PHASE1,
        Some(_) => die("bad --estimate (format5, phase1)"),
    };
    cch_build::cells::CutOptions {
        max_vertices: num(o, "max", d.max_vertices),
        max_bytes: num(o, "max-bytes", d.max_bytes),
        cells: num(o, "cells", d.cells),
        piece_max_arcs: num(o, "piece-arcs", d.piece_max_arcs),
        page_cells: num(o, "page-cells", d.page_cells),
        boxes: num(o, "boxes", d.boxes),
        share_min: num(o, "share-min", d.share_min),
        transit: !o.iter().any(|(k, _)| k == "no-transit"),
        summaries: o.iter().any(|(k, _)| k == "summaries"),
        transit_max_ratio: num(o, "transit-max-ratio", d.transit_max_ratio),
        prefetch_depth: num(o, "prefetch-depth", d.prefetch_depth),
        estimate: Estimate {
            vertex: num(o, "est-vertex", e.vertex),
            arc: num(o, "est-arc", e.arc),
            edge: num(o, "est-edge", e.edge),
            profile: num(o, "est-profile", e.profile),
            geom_edge: num(o, "est-geom-edge", e.geom_edge),
            geom_point: num(o, "est-geom-point", e.geom_point),
            geom_seg: num(o, "est-geom-seg", e.geom_seg),
        },
    }
}

/// Reads the index file of the pack `{prefix}.rcells` (empty when unpaged).
fn read_index(prefix: &str, mf: &cch_build::cch::cells::Manifest) -> Vec<u8> {
    if mf.pages.is_empty() {
        Vec::new()
    } else {
        read(&format!("{}.rcellsidx", mf.data_prefix(prefix)))
    }
}

/// The ranks of a topology with copies of vertices ([`cch::copies`]) against those
/// without, which partitions have: a copy comes just before its vertex.
enum Lift {
    /// Group has no copies: identity mapping (0 bytes).
    Identity { n: u32 },
    /// Group has copies: `before[r]` = vertices before rank `r`; `at[k]` = rank of
    /// vertex `k` (and total count at the end).
    Mapped { before: Vec<u32>, at: Vec<u32> },
}

impl Lift {
    fn new(pack: &cch_build::cch::pack::Pack, g: usize) -> Lift {
        let copies = pack.copies[g].as_ref().map_or(0, |c| c.copy_of.len());
        if copies == 0 {
            return Lift::Identity {
                n: pack.cchs[g].node_count() as u32,
            };
        }
        let base = pack.group_graph(g).node_count() - copies;
        let (mut before, mut at) = (vec![0], Vec::new());
        for (r, &x) in pack.cchs[g].order.iter().enumerate() {
            if (x as usize) < base {
                at.push(r as u32);
            }
            before.push(at.len() as u32);
        }
        at.push(before.len() as u32 - 1);
        Lift::Mapped { before, at }
    }

    fn base_len(&self) -> usize {
        match self {
            Lift::Identity { n } => *n as usize,
            Lift::Mapped { at, .. } => at.len() - 1,
        }
    }

    fn before(&self, r: u32) -> u32 {
        match self {
            Lift::Identity { .. } => r,
            Lift::Mapped { before, .. } => before[r as usize],
        }
    }

    /// The range with copies of a range without.
    fn up(&self, (b, e): (u32, u32)) -> (u32, u32) {
        match self {
            Lift::Identity { .. } => (b, e),
            Lift::Mapped { at, .. } => {
                let start = |r: u32| r.checked_sub(1).map_or(0, |r| at[r as usize] + 1);
                (start(b), start(e))
            }
        }
    }

    fn down(&self, (b, e): (u32, u32)) -> (u32, u32) {
        (self.before(b), self.before(e))
    }
}

fn index_slice<'a>(index: &'a [u8], pg: usize, offset: u64, length: u32) -> &'a [u8] {
    let b = offset as usize;
    let e = (offset + length as u64) as usize;
    if e > index.len() || b > e {
        die(&format!(
            "index page {pg}: range {b}..{e} exceeds .rcellsidx length {}",
            index.len()
        ));
    }
    &index[b..e]
}

fn try_read_partition(path: &str) -> Result<Partition, String> {
    let bytes = cch_build::Mapped::open(path).map_err(|e| format!("{path}: {e}"))?;
    Partition::from_bytes(&bytes).map_err(|e| format!("{path}: {e}"))
}

/// Takes the matching group out of `groups` without cloning it, matching the
/// exact-then-subset rule of [`Partition::group`].
fn take_group(
    groups: &mut Vec<cch_build::partition::GroupPartition>,
    profiles: &str,
) -> Option<cch_build::partition::GroupPartition> {
    fn set(s: &str) -> Vec<&str> {
        let mut v: Vec<&str> = s.split(',').collect();
        v.sort_unstable();
        v
    }
    let wanted = set(profiles);
    let pos = groups
        .iter()
        .position(|g| set(&g.profiles) == wanted)
        .or_else(|| {
            groups
                .iter()
                .position(|g| set(&g.profiles).iter().all(|p| wanted.contains(p)))
        });
    pos.map(|i| groups.swap_remove(i))
}

/// Loads and validates the `--partition` files against each topology of `pack`,
/// returning `(partition, group_names)` in `pack` order without cloning groups.
fn try_group_partitions(
    pack: &cch_build::cch::pack::Pack,
    part_paths: &[&str],
) -> Result<(Partition, Vec<String>), String> {
    let mut given_groups = Vec::new();
    for f in part_paths {
        given_groups.extend(try_read_partition(f)?.groups);
    }
    let mut groups = Vec::with_capacity(pack.cchs.len());
    let mut group_names = Vec::with_capacity(pack.cchs.len());
    for (g, cch) in pack.cchs.iter().enumerate() {
        let of_group = |k: &usize| pack.metric_group[*k] == g;
        let names: Vec<&str> = (0..pack.profiles.len())
            .filter(of_group)
            .map(|k| pack.profiles[k])
            .collect();
        let name = names.join(",");
        let p = take_group(&mut given_groups, &name)
            .ok_or_else(|| format!("no --partition for the group {name}"))?;
        let lift = Lift::new(pack, g);
        let same = |of: &[u32], with: &[u32]| {
            let with = with.iter().map(|&r| lift.before(r));
            of.iter().copied().eq(with)
        };
        let (t, c) = (&p.tree, &cch.tree);
        if p.nodes.len() != lift.base_len()
            || t.parent != c.parent
            || !same(&t.begin, &c.begin)
            || !same(&t.own_begin, &c.own_begin)
            || !same(&t.end, &c.end)
        {
            return Err(format!(
                "the --partition of the group {name} is not the one of the pack's topology"
            ));
        }
        groups.push(p);
        group_names.push(name);
    }
    Ok((Partition { groups }, group_names))
}

/// Cuts a routing pack into cells (format 9): writes OUT.rcells (manifest),
/// optional OUT.rcellsidx (when paged), and OUT.rchunks; see [`cut_options`].
fn cmd_cells(pack_path: &str, out: &str, o: &[(String, String)]) {
    let remove_partitions = flag01(o, "remove-partitions", false);
    let part_paths: Vec<&str> = o
        .iter()
        .filter(|(k, _)| k == "partition")
        .map(|(_, v)| v.as_str())
        .collect();
    let res = cmd_cells_inner(pack_path, out, o, &part_paths);
    if remove_partitions {
        for p in &part_paths {
            let _ = std::fs::remove_file(p);
        }
    }
    if let Err(msg) = res {
        die(&msg);
    }
}

fn cmd_cells_inner(
    pack_path: &str,
    out: &str,
    o: &[(String, String)],
    part_paths: &[&str],
) -> Result<(), String> {
    let bytes = cch_build::Mapped::open(pack_path).map_err(|e| format!("{pack_path}: {e}"))?;
    let pack = cch_build::cch::pack::Pack::from_bytes_for_cells(&bytes)
        .map_err(|e| format!("{pack_path}: {e}"))?;
    cch_build::memtrace("pack");
    let t = Instant::now();
    let opt = cut_options(o);
    let partition_out = text(o, "partition-out");
    if partition_out.is_none() && !part_paths.is_empty() {
        return Err("--partition needs --partition-out".into());
    }
    // Validate input partitions against `pack` upfront, extract only the small
    // list of previous cells to keep, and release the loaded partitions + lifts
    // before `split_into_keeping` so they do not add to peak cut RSS.
    let (kept, group_names): (Vec<Vec<(u32, u32)>>, Vec<String>) = if partition_out.is_some() {
        let (partition, names) = try_group_partitions(&pack, part_paths)?;
        let kept = partition
            .groups
            .iter()
            .enumerate()
            .map(|(g, grp)| {
                if !grp.cells.is_empty() && grp.cut_options != opt.key() {
                    println!(
                        "partition: cells of {} cut afresh: the previous ones were cut with other options ({}; now {})",
                        grp.profiles,
                        grp.cut_options,
                        opt.key()
                    );
                    return Vec::new();
                }
                let lift = Lift::new(&pack, g);
                grp.cells.iter().map(|&c| lift.up(c)).collect()
            })
            .collect();
        drop(partition);
        cch_build::trim();
        (kept, names)
    } else {
        (Vec::new(), Vec::new())
    };
    let (m, idx, c) = (
        format!("{out}.rcells"),
        format!("{out}.rcellsidx"),
        format!("{out}.rchunks"),
    );
    let (manifest, index, stats) = std::fs::File::create(&c)
        .and_then(|f| {
            let mut w = std::io::BufWriter::new(f);
            let r = cch_build::cells::split_into_keeping(&pack, &opt, &kept, &mut w)?;
            std::io::Write::flush(&mut w)?;
            Ok(r)
        })
        .map_err(|e| format!("{c}: {e}"))?;
    cch_build::memtrace("split");
    let dt = t.elapsed();
    std::fs::write(&m, &manifest).map_err(|e| format!("{m}: {e}"))?;
    if !index.is_empty() {
        std::fs::write(&idx, &index).map_err(|e| format!("{idx}: {e}"))?;
    } else {
        let _ = std::fs::remove_file(&idx);
    }
    let chunks = std::fs::metadata(&c).map(|x| x.len()).unwrap_or(0);
    if index.is_empty() {
        println!(
            "cut in {}; wrote {m} ({} bytes) and {c} ({chunks} bytes)",
            ms(dt),
            manifest.len()
        );
    } else {
        println!(
            "cut in {}; wrote {m} ({} bytes), {idx} ({} bytes) and {c} ({chunks} bytes)",
            ms(dt),
            manifest.len(),
            index.len()
        );
    }
    print_cell_stats(&stats);
    if let Some(f) = partition_out {
        // Project cell rank ranges back to copy-free space while `pack` is
        // mapped, then release `manifest`, `index`, `pack`, and `bytes` before
        // reloading and serializing the output partition file.
        let down_cells: Vec<Vec<(u32, u32)>> = stats
            .groups
            .iter()
            .enumerate()
            .map(|(g, s)| {
                let lift = Lift::new(&pack, g);
                s.cell_ranks.iter().map(|&c| lift.down(c)).collect()
            })
            .collect();
        drop(manifest);
        drop(index);
        drop(pack);
        drop(bytes);
        cch_build::trim();
        let mut given_groups = Vec::new();
        for p in part_paths {
            given_groups.extend(try_read_partition(p)?.groups);
        }
        let mut groups = Vec::with_capacity(group_names.len());
        for (((name, s), kept_g), cells) in group_names
            .iter()
            .zip(&stats.groups)
            .zip(&kept)
            .zip(down_cells)
        {
            let mut g = take_group(&mut given_groups, name)
                .ok_or_else(|| format!("no --partition for the group {name}"))?;
            let same = s
                .cell_ranks
                .iter()
                .filter(|r| kept_g.binary_search(r).is_ok())
                .count();
            if !kept_g.is_empty() {
                println!(
                    "partition: {}: {same} of {} cells kept from the previous build ({} there)",
                    g.profiles,
                    s.cells,
                    kept_g.len()
                );
            }
            g.cut_options = opt.key();
            g.cells = cells;
            groups.push(g);
        }
        drop(given_groups);
        let p = Partition { groups };
        let bytes = p.to_bytes();
        std::fs::write(f, &bytes).map_err(|e| format!("{f}: {e}"))?;
        println!("wrote {f}: {} bytes", bytes.len());
    }
    Ok(())
}

/// Parses a profile group spec: groups separated by `;`, profiles by `,`;
/// `length` names the group of the length metric (which the pack does not have
/// without it). Returns the group of each metric (profiles in pack order, then
/// length).
fn parse_groups(spec: &str, profiles: &[&str]) -> Vec<u32> {
    let mut groups = vec![u32::MAX; profiles.len() + 1];
    let parts: Vec<&str> = spec.split(';').filter(|g| !g.is_empty()).collect();
    for (g, names) in parts.iter().enumerate() {
        for name in names.split(',') {
            let k = if name == "length" {
                profiles.len()
            } else {
                profiles
                    .iter()
                    .position(|p| *p == name)
                    .unwrap_or_else(|| die(&format!("--groups: no profile {name}")))
            };
            if groups[k] != u32::MAX {
                die(&format!("--groups: {name} twice"));
            }
            groups[k] = g as u32;
        }
    }
    if groups[profiles.len()] == u32::MAX {
        groups.pop();
    }
    if let Some(k) = groups[..profiles.len()].iter().position(|&g| g == u32::MAX) {
        die(&format!("--groups: profile {} in no group", profiles[k]));
    }
    if (0..parts.len() as u32).any(|g| !groups[..profiles.len()].contains(&g)) {
        die("--groups: a group without a profile");
    }
    groups
}

/// Rewrites a routing pack of format 1, 3, 4 or 5 into format 5 with the profile
/// groups `--groups SPEC` (default: car, then the other profiles, without the
/// length metric), one topology built per group (`--threads T` and the other build options).
fn cmd_regroup(old: &str, out: &str, o: &[(String, String)]) {
    use cch_build::cch::flat::Container;
    use cch_build::cch::pack::{MAGIC, Parts, VERSION};
    let bytes = map(old);
    let (old_version, c) = [VERSION, 4, 3, 1]
        .into_iter()
        .find_map(|v| Container::parse(&bytes, MAGIC, v).ok().map(|c| (v, c)))
        .unwrap_or_else(|| {
            let e = Container::parse(&bytes, MAGIC, VERSION).unwrap_err();
            die(&format!("{old}: {e}"))
        });
    let frame = c
        .f64s("frame", Some(8))
        .unwrap_or_else(|e| die(&format!("{old}: {e}")));
    let names = std::str::from_utf8(
        c.u8s("profiles", None)
            .unwrap_or_else(|e| die(&format!("{old}: {e}"))),
    )
    .unwrap_or_else(|e| die(&format!("{old}: profiles UTF-8: {e}")))
    .to_string();
    let profiles: Vec<&str> = names
        .strip_suffix('\n')
        .map_or_else(Vec::new, |b| b.split('\n').collect());
    let graph_bytes = c
        .u8s("graph", None)
        .unwrap_or_else(|e| die(&format!("{old}: {e}")));
    let g = load_graph(graph_bytes, old);
    let spec = match o.iter().rev().find(|(k, _)| k == "groups") {
        Some((_, v)) => v.clone(),
        None => {
            let others: Vec<&str> = profiles.iter().copied().filter(|&p| p != "car").collect();
            if profiles.contains(&"car") && !others.is_empty() {
                format!("car;{}", others.join(","))
            } else {
                profiles.join(",")
            }
        }
    };
    let groups = parse_groups(&spec, &profiles);
    let old_time = match c.u32s("time_metric", None) {
        Ok(t) => t.to_vec(),
        Err(_) => Vec::new(),
    };
    let time_metric: Vec<u32> = (0..groups.len())
        .map(|k| match old_time.get(k) {
            Some(&t)
                if k < profiles.len()
                    && (t as usize) < groups.len()
                    && groups[t as usize] == groups[k] =>
            {
                t
            }
            _ => k as u32,
        })
        .collect();
    let cfg = order_config(o);
    let ng = groups[..profiles.len()]
        .iter()
        .max()
        .map_or(0, |&g| g as usize + 1);
    let arc_edge = c.u32s("arc_edge", None).unwrap();
    let words = c.u32s("restrictions", None).unwrap_or_default();
    let restrictions =
        cch_build::turns::read_restrictions(&words).unwrap_or_else(|e| die(&format!("{old}: {e}")));
    let (mut cchs, mut copies) = (Vec::new(), Vec::new());
    for gi in 0..ng {
        let names: Vec<&str> = (0..profiles.len())
            .filter(|&k| groups[k] == gi as u32)
            .map(|k| profiles[k])
            .collect();
        let t = Instant::now();
        // As osmq routing-pack: only a group of the car alone obeys them.
        let turns =
            (names == ["car"] && !restrictions.is_empty()).then_some(cch_build::group::Turns {
                arc_edge: &arc_edge,
                restrictions: &restrictions,
            });
        let open: &[&str] = if ng == 1 && turns.is_none() {
            &[]
        } else {
            &names
        };
        let built =
            cch_build::group::build_group_restricted(&g, open, &cfg, None, turns, |_, _| ())
                .unwrap_or_else(|e| die(&e));
        let cch = built.cch;
        copies.push(built.turned);
        let b = cch.to_bytes();
        println!(
            "group {gi} ({}): {} vertices, {} arcs, topology {} bytes, built in {}",
            names.join(","),
            cch.node_count(),
            cch.arc_count(),
            b.len(),
            ms(t.elapsed())
        );
        cchs.push(b);
    }
    let cch_refs: Vec<&[u8]> = cchs.iter().map(|b| b.as_slice()).collect();
    let mut fr = [0.0; 8];
    fr.copy_from_slice(&frame);
    let copies: Vec<Option<(&[u32], &[u32])>> = copies
        .iter()
        .map(|t| t.as_ref().map(|t| (&t.copy_of[..], &t.moved[..])))
        .collect();
    let (shape_first, shape_xy, snap_seg): (Vec<u64>, Vec<i32>, Vec<u64>) = if old_version < VERSION
    {
        let sf = c.u32s("shape_first", None).unwrap();
        let xy = c.f32s("shape_xy", None).unwrap();
        let ss = c.u32s("snap_seg", None).unwrap();
        (
            sf.iter().map(|&x| x as u64).collect(),
            xy.iter()
                .map(|&v| {
                    cch_build::cch::cells::grid_of(v)
                        .unwrap_or_else(|| (v as f64 * 10.0).round() as i32)
                })
                .collect(),
            ss.iter().map(|&x| x as u64).collect(),
        )
    } else {
        (
            c.u64s("shape_first", None).unwrap().into_owned(),
            c.i32s("shape_xy", None).unwrap().into_owned(),
            c.u64s("snap_seg", None).unwrap().into_owned(),
        )
    };
    let kept_restrictions: &[u32] = if copies.iter().any(Option::is_some) {
        &words
    } else {
        &[]
    };
    let parts = Parts {
        frame: fr,
        profiles: &profiles,
        graph: graph_bytes,
        groups: &groups,
        time_metric: &time_metric,
        cchs: &cch_refs,
        copies: &copies,
        restrictions: kept_restrictions,
        arc_edge: &arc_edge,
        shape_first: &shape_first,
        shape_xy: &shape_xy,
        snap_seg: &snap_seg,
    };
    let b = parts.to_bytes();
    cch_build::cch::pack::Pack::from_bytes(&b)
        .unwrap_or_else(|e| die(&format!("the new pack does not load: {e}")));
    std::fs::write(out, &b).unwrap_or_else(|e| die(&format!("{out}: {e}")));
    println!("wrote {out}: {} bytes, groups {spec}", b.len());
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

fn print_cell_stats(s: &cch_build::cells::CellStats) {
    for (g, gs) in s.groups.iter().enumerate() {
        let mut v: Vec<[usize; 5]> = gs.per_cell.clone();
        let med = |v: &mut Vec<[usize; 5]>, i: usize| -> (usize, usize, usize) {
            v.sort_by_key(|x| x[i]);
            if v.is_empty() {
                (0, 0, 0)
            } else {
                (v[0][i], v[v.len() / 2][i], v[v.len() - 1][i])
            }
        };
        let (n0, n1, n2) = med(&mut v, 0);
        let (b0, b1, b2) = med(&mut v, 1);
        let (y0, y1, y2) = med(&mut v, 3);
        let (q0, q1, q2) = med(&mut v, 4);
        let total: usize = v.iter().map(|x| x[3]).sum();
        let n = gs.nodes;
        println!(
            "group {g} ({}): {n} vertices, {} cells ({} pages), {} pieces; T {} vertices ({:.2}%), {} arcs, pieces {} bytes (+ geom {} bytes, metrics {} bytes); {} cell boxes",
            gs.metrics.join(","),
            gs.cells,
            gs.pages,
            gs.pieces,
            gs.t_nodes,
            100.0 * gs.t_nodes as f64 / n.max(1) as f64,
            gs.t_arcs,
            gs.piece_bytes,
            gs.piece_geom_bytes,
            gs.piece_metric_bytes,
            gs.boxes
        );
        println!(
            "  cell vertices min/median/max {n0}/{n1}/{n2}; boundary {b0}/{b1}/{b2} (total {})",
            v.iter().map(|x| x[1]).sum::<usize>()
        );
        println!(
            "  cell bytes min/median/max {y0}/{y1}/{y2}, total {total}; with its geometry chunks {q0}/{q1}/{q2}"
        );
    }
    println!(
        "geometry: {} chunks, {} bytes (copies: {} bytes; shared: {} bytes); manifest {} bytes, index {} bytes",
        s.geoms,
        s.geom_bytes,
        s.geom_copy_bytes,
        s.geom_shared_bytes,
        s.manifest_bytes,
        s.index_bytes
    );
}

/// The cut-size curve: for each `--max-bytes` (comma-separated), figures and gzip sizes.
fn cmd_cell_curve(pack_path: &str, o: &[(String, String)]) {
    let maxes: Vec<u64> = o
        .iter()
        .filter(|(k, _)| k == "max-bytes")
        .flat_map(|(_, v)| {
            v.split(',')
                .map(|x| x.parse().unwrap_or_else(|_| die("bad --max-bytes")))
                .collect::<Vec<u64>>()
        })
        .collect();
    let bytes = read(pack_path);
    let pack = cch_build::cch::pack::Pack::from_bytes(&bytes)
        .unwrap_or_else(|e| die(&format!("{pack_path}: {e}")));
    println!(
        "pack {pack_path}: {} bytes, gzip {}",
        bytes.len(),
        gzip_len(&bytes)
    );
    for max in maxes {
        let cp = cch_build::cells::split_with(
            &pack,
            &cch_build::cells::CutOptions {
                max_bytes: max,
                ..cut_options(o)
            },
        );
        let mut mf = cch_build::cch::cells::Manifest::from_bytes(&cp.manifest).unwrap();
        for pg in 0..mf.pages.len() {
            let pd = mf.pages[pg];
            mf.load_page(
                pg,
                &cp.index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
                true,
            )
            .unwrap();
        }
        let cell_bytes = |c: usize| -> Vec<u8> {
            let ci = mf.cell(c).unwrap();
            let mut v = Vec::new();
            for &gc in &ci.geom_chunks {
                let (b, e) = mf.range(gc as usize).unwrap();
                v.extend_from_slice(&cp.chunks[b as usize..e as usize]);
            }
            let (b, e) = mf.range(ci.chunk as usize).unwrap();
            v.extend_from_slice(&cp.chunks[b as usize..e as usize]);
            v
        };
        println!("\n--max-bytes {max}");
        print_cell_stats(&cp.stats);
        for g in 0..mf.groups() {
            let c0 = mf.group_info(g, cch_build::cch::cells::GROUP_FIRST_CELL) as usize;
            let nm = mf.group_info(g, cch_build::cch::cells::GROUP_CELLS) as usize;
            let mut sizes: Vec<(usize, usize)> =
                (c0..c0 + nm).map(|c| (cell_bytes(c).len(), c)).collect();
            sizes.sort();
            if sizes.is_empty() {
                continue;
            }
            let (med, big) = (
                cell_bytes(sizes[sizes.len() / 2].1),
                cell_bytes(sizes[sizes.len() - 1].1),
            );
            println!(
                "gzip group {g} (with geometry): median cell {} -> {}, largest cell {} -> {}",
                med.len(),
                gzip_len(&med),
                big.len(),
                gzip_len(&big)
            );
        }
        println!(
            "gzip all chunks {} -> {}",
            cp.chunks.len(),
            gzip_len(&cp.chunks)
        );
    }
}

fn vm_hwm_kb() -> u64 {
    std::fs::read_to_string("/proc/self/status")
        .ok()
        .and_then(|s| {
            s.lines()
                .find(|l| l.starts_with("VmHWM"))
                .and_then(|l| l.split_whitespace().nth(1)?.parse().ok())
        })
        .unwrap_or(0)
}

/// Timings and memory of the cell runtime (direct API, single thread).
fn cmd_bench_cells(prefix: &str, o: &[(String, String)]) {
    use cch_build::cch::cellrt::{CellRouter, SnapResult};
    use cch_build::cch::cells::{GROUP_CELLS, GROUP_FIRST_CELL, GROUP_FIRST_PIECE, GROUP_PIECES};
    let runs: usize = num(o, "runs", 5).max(1);
    let queries: usize = num(o, "queries", 2000);
    let manifest = read(&format!("{prefix}.rcells"));
    let boxed = |b: &[u8]| -> (Box<[u64]>, usize) {
        let mut v = vec![0u64; b.len().div_ceil(8)];
        for (i, c) in b.chunks(8).enumerate() {
            let mut w = [0u8; 8];
            w[..c.len()].copy_from_slice(c);
            v[i] = u64::from_le_bytes(w);
        }
        (v.into_boxed_slice(), b.len())
    };
    println!(
        "load average before: {}; peak RSS so far {} KB",
        loadavg(),
        vm_hwm_kb()
    );
    let open = || {
        CellRouter::from_bytes(&manifest).unwrap_or_else(|e| {
            die(&format!(
                "manifest: {e} (an older cell pack: rebuild it with cch cells)"
            ))
        })
    };
    let mut r = open();
    let chunks = ChunkParts::open(prefix, r.manifest());
    let index = read_index(prefix, r.manifest());
    let load_chunk = |r: &mut CellRouter, ch: u32| {
        if !r.is_loaded(ch as usize) {
            let (b, e) = r.manifest().range(ch as usize).unwrap();
            let (buf, l) = boxed(chunks.slice(b, e));
            r.load(ch as usize, buf, l, false)
                .unwrap_or_else(|e| die(&format!("chunk {ch}: {e}")));
        }
    };
    for pg in 0..r.manifest().pages.len() {
        let pd = r.manifest().pages[pg];
        r.load_page(pg, index_slice(&index, pg, pd.offset, pd.length), false)
            .unwrap();
    }
    let metrics = r.metric_count();
    let names: Vec<String> = r
        .manifest()
        .profiles
        .iter()
        .map(|s| s.to_string())
        .chain(std::iter::once("length_dm".into()))
        .collect();
    for g in 0..r.manifest().groups() {
        let t0 = Instant::now();
        let p0 = r.manifest().group_info(g, GROUP_FIRST_PIECE) as usize;
        let np = r.manifest().group_info(g, GROUP_PIECES) as usize;
        for p in p0..p0 + np {
            for k in 0..metrics {
                if r.group_of(k) != g {
                    continue;
                }
                for ch in r.missing_piece(p, Some(k)) {
                    load_chunk(&mut r, ch);
                }
            }
        }
        let pieces_load = t0.elapsed();
        let t0 = Instant::now();
        let c0 = r.manifest().group_info(g, GROUP_FIRST_CELL) as usize;
        let nm = r.manifest().group_info(g, GROUP_CELLS) as usize;
        for c in c0..c0 + nm {
            for ch in r.missing_cell(c) {
                load_chunk(&mut r, ch);
            }
        }
        let all_load = t0.elapsed();
        println!(
            "group {g}: {np} pieces, {nm} cells; load pieces {}, all cells {}",
            ms(pieces_load),
            ms(all_load)
        );
    }
    let min = |v: &mut Vec<Duration>| {
        v.sort();
        v[0]
    };
    for k in 0..metrics {
        let g = r.group_of(k);
        let c0 = r.manifest().group_info(g, GROUP_FIRST_CELL) as usize;
        let nm = r.manifest().group_info(g, GROUP_CELLS) as usize;
        let mut ext = [
            f64::INFINITY,
            f64::INFINITY,
            f64::NEG_INFINITY,
            f64::NEG_INFINITY,
        ];
        let mut big = c0;
        let mut big_arcs = 0u32;
        for c in c0..c0 + nm {
            let ci = r.manifest().cell(c).unwrap();
            if ci.stats[2] > big_arcs {
                big_arcs = ci.stats[2];
                big = c;
            }
            if ci.bbox[0] <= ci.bbox[2] {
                ext = [
                    ext[0].min(ci.bbox[0] as f64),
                    ext[1].min(ci.bbox[1] as f64),
                    ext[2].max(ci.bbox[2] as f64),
                    ext[3].max(ci.bbox[3] as f64),
                ];
            }
        }
        let first = Instant::now();
        r.customize(k).unwrap();
        let first = first.elapsed();
        let (mut full, mut one) = (Vec::new(), Vec::new());
        for _ in 0..runs {
            for c in c0..c0 + nm {
                r.forget_cell(c, k);
            }
            let t = Instant::now();
            r.customize(k).unwrap();
            full.push(t.elapsed());
            if nm > 0 {
                r.forget_cell(big, k);
                let t = Instant::now();
                r.customize(k).unwrap();
                one.push(t.elapsed());
            }
        }
        let mut rng = Rng::new(7);
        let pts: Vec<(f64, f64)> = (0..2 * queries)
            .map(|_| {
                (
                    ext[0] + rng.unit() * (ext[2] - ext[0]),
                    ext[1] + rng.unit() * (ext[3] - ext[1]),
                )
            })
            .collect();
        let mut best = Duration::MAX;
        let mut found = 0;
        for _ in 0..runs {
            found = 0;
            let t = Instant::now();
            for i in 0..queries {
                let (a, b) = (pts[2 * i], pts[2 * i + 1]);
                if r.snap(0, k, a.0, a.1, f64::INFINITY) == Ok(SnapResult::Found)
                    && r.snap(1, k, b.0, b.1, f64::INFINITY) == Ok(SnapResult::Found)
                    && r.route(k, true)
                        .is_ok_and(|x| x.kind != cch_build::cch::route::Kind::None)
                {
                    found += 1;
                }
            }
            best = best.min(t.elapsed());
        }
        let mut best_snaps = Duration::MAX;
        for _ in 0..runs {
            let t = Instant::now();
            for i in 0..queries {
                let (a, b) = (pts[2 * i], pts[2 * i + 1]);
                let _ = r.snap(0, k, a.0, a.1, f64::INFINITY);
                let _ = r.snap(1, k, b.0, b.1, f64::INFINITY);
            }
            best_snaps = best_snaps.min(t.elapsed());
        }
        println!(
            "metric {:<9} customise: first {} (allocates), all cells {}, largest cell ({big_arcs} arcs) {}; snap+snap+route {:.1} µs ({found} routes of {queries}), of which snap+snap {:.1} µs",
            names[k],
            ms(first),
            ms(min(&mut full)),
            if one.is_empty() {
                "0.0 ms".into()
            } else {
                ms(min(&mut one))
            },
            best.as_secs_f64() * 1e6 / queries as f64,
            best_snaps.as_secs_f64() * 1e6 / queries as f64
        );
    }
    println!(
        "runtime bytes with all pieces, cells and metrics loaded: {:.1} MB; peak RSS {} KB",
        r.bytes() as f64 / 1e6,
        vm_hwm_kb()
    );
    println!("load average after: {}", loadavg());
}

fn cmd_stats(path: &str) {
    let bytes = read(path);
    let cch = load_cch(&bytes, path);
    println!("{}", cch_stats(&cch));
}

/// Perfect customisation (Dibbelt, Strasser, Wagner: every arc set to the
/// distance between its ends), top-down over the intermediate and upper
/// triangles, from the basic weights `w`.
fn perfect_pass(cch: &Cch, w: &mut [[u32; 2]]) {
    let n = cch.node_count();
    for x in (0..n as u32).rev() {
        let arcs = cch.up_arcs(x);
        let (b, e) = (arcs.start, arcs.end);
        for i in b..e {
            let yi = cch.up_head[i];
            let r = cch.up_arcs(yi);
            let start = r.start;
            let hs = &cch.up_head[r];
            for j in i + 1..e {
                let yj = cch.up_head[j];
                // The arc between yi < yj, final already (both above x).
                let a = start + hs.binary_search(&yj).expect("chordal");
                let [up_ij, down_ij] = w[a];
                let ([xi_up, xi_down], [xj_up, xj_down]) = (w[i], w[j]);
                // x -> yi via yj, x -> yj via yi; and back.
                let ni_up = xi_up.min(xj_up.saturating_add(down_ij));
                let nj_up = xj_up.min(xi_up.saturating_add(up_ij));
                let ni_down = xi_down.min(up_ij.saturating_add(xj_down));
                let nj_down = xj_down.min(down_ij.saturating_add(xi_down));
                w[i] = [ni_up, ni_down];
                w[j] = [nj_up, nj_down];
            }
        }
    }
}

/// Bidirectional upward Dijkstra on the arc directions `keep` (`d` 0: up
/// weights from the source, 1: down weights from the target); returns the
/// distance, vertices settled and arcs relaxed.
struct UpDijkstra {
    dist: [Vec<u32>; 2],
    touched: Vec<u32>,
    heap: [std::collections::BinaryHeap<std::cmp::Reverse<(u32, u32)>>; 2],
}

impl UpDijkstra {
    fn new(n: usize) -> Self {
        UpDijkstra {
            dist: [vec![INF; n], vec![INF; n]],
            touched: Vec::new(),
            heap: Default::default(),
        }
    }
    fn run(
        &mut self,
        cch: &Cch,
        w: &[[u32; 2]],
        keep: &[[bool; 2]],
        s: u32,
        t: u32,
    ) -> (u32, usize, usize) {
        use std::cmp::Reverse;
        for &v in &self.touched {
            self.dist[0][v as usize] = INF;
            self.dist[1][v as usize] = INF;
        }
        self.touched.clear();
        self.heap[0].clear();
        self.heap[1].clear();
        let (rs, rt) = (cch.rank[s as usize], cch.rank[t as usize]);
        self.dist[0][rs as usize] = 0;
        self.dist[1][rt as usize] = 0;
        self.touched.extend([rs, rt]);
        self.heap[0].push(Reverse((0, rs)));
        self.heap[1].push(Reverse((0, rt)));
        let (mut best, mut settled, mut relaxed) = (INF, 0usize, 0usize);
        loop {
            let tops = [
                self.heap[0].peek().map_or(INF, |r| r.0.0),
                self.heap[1].peek().map_or(INF, |r| r.0.0),
            ];
            let d = if tops[0] <= tops[1] { 0 } else { 1 };
            if tops[d] >= best {
                break;
            }
            let Reverse((dx, x)) = self.heap[d].pop().unwrap();
            if dx > self.dist[d][x as usize] {
                continue;
            }
            settled += 1;
            let other = self.dist[1 - d][x as usize];
            if other != INF {
                best = best.min(dx.saturating_add(other));
            }
            for a in cch.up_arcs(x) {
                if !keep[a][d] {
                    continue;
                }
                relaxed += 1;
                let y = cch.up_head[a] as usize;
                let nd = dx.saturating_add(w[a][d]);
                if nd < self.dist[d][y] {
                    if self.dist[0][y] == INF && self.dist[1][y] == INF {
                        self.touched.push(y as u32);
                    }
                    self.dist[d][y] = nd;
                    self.heap[d].push(Reverse((nd, y as u32)));
                }
            }
        }
        (best, settled, relaxed)
    }
}

/// Metric-dependent pruning (perfect customisation): per metric, arc
/// directions kept, the perfect pass's time against the basic one's, query
/// search spaces and times with and without pruning (elimination-tree query
/// over the kept arcs; bidirectional upward Dijkstra over the kept arcs),
/// every distance checked against Dijkstra. `--metric NAME`..., `--pairs N`,
/// `--runs R`.
fn cmd_perfect(graph_path: &str, cch_path: &str, o: &[(String, String)]) {
    let pairs: usize = num(o, "pairs", 1000);
    let runs: usize = num(o, "runs", 3).max(1);
    let gbytes = read(graph_path);
    let cbytes = read(cch_path);
    let g = load_graph(&gbytes, graph_path);
    let cch = load_cch(&cbytes, cch_path);
    if g.node_count() != cch.graph_node_count() || g.edge_count() != cch.edge_count() {
        die("graph and cch sizes differ");
    }
    println!("load average before: {}", loadavg());
    let members: Vec<u32> = (0..g.node_count() as u32)
        .filter(|&u| cch.rank_of(u).is_some())
        .collect();
    let mut names: Vec<String> = o
        .iter()
        .filter(|(k, _)| k == "metric")
        .map(|(_, v)| v.clone())
        .collect();
    if names.is_empty() {
        names = g.attrs.iter().map(|(n, _)| n.to_string()).collect();
    }
    let n = cch.node_count();
    let m = cch.arc_count();
    println!("topology {cch_path}: {n} vertices, {m} arcs");
    let mut metric = Metric::new(&cch);
    let mut query = Query::new(&cch);
    let mut dij = Dijkstra::new(g.node_count());
    let mut up = UpDijkstra::new(n);
    let mut failures = 0usize;
    for name in &names {
        let full = g
            .attr(name)
            .unwrap_or_else(|| die(&format!("no edge attribute {name}")));
        let w: Vec<u32> = full
            .iter()
            .zip(cch.edge_arc.iter())
            .map(|(&x, &a)| if a == INF { INF } else { x })
            .collect();
        let mut tb = Vec::new();
        for _ in 0..runs {
            let t = Instant::now();
            metric.customize(&cch, &w).unwrap();
            tb.push(t.elapsed());
        }
        let basic = metric.w.clone();
        let mut tp = Vec::new();
        let mut perf = basic.clone();
        for _ in 0..runs {
            perf.copy_from_slice(&basic);
            let t = Instant::now();
            perfect_pass(&cch, &mut perf);
            tp.push(t.elapsed());
        }
        tb.sort();
        tp.sort();
        let keep: Vec<[bool; 2]> = (0..m)
            .map(|a| [0, 1].map(|d| basic[a][d] != INF && perf[a][d] == basic[a][d]))
            .collect();
        let finite: [usize; 2] = [0, 1].map(|d| basic.iter().filter(|x| x[d] != INF).count());
        let kept: [usize; 2] = [0, 1].map(|d| keep.iter().filter(|k| k[d]).count());
        let none = keep.iter().filter(|k| !k[0] && !k[1]).count();
        println!("\nmetric {name}");
        println!(
            "  arcs kept: up {} of {m} ({:.1}%; {} finite), down {} of {m} ({:.1}%; {} finite); arcs with no direction kept {} ({:.1}%)",
            kept[0],
            100.0 * kept[0] as f64 / m as f64,
            finite[0],
            kept[1],
            100.0 * kept[1] as f64 / m as f64,
            finite[1],
            none,
            100.0 * none as f64 / m as f64
        );
        println!(
            "  customise: basic {} (min of {runs}), perfect pass {} ({:.2}x the basic one)",
            ms(tb[0]),
            ms(tp[0]),
            tp[0].as_secs_f64() / tb[0].as_secs_f64()
        );
        let mut rng = Rng::new(1);
        let k = members.len() as u32;
        let st: Vec<(u32, u32)> = (0..pairs)
            .map(|_| {
                (
                    members[rng.below_u32(k) as usize],
                    members[rng.below_u32(k) as usize],
                )
            })
            .collect();
        // Reference distances.
        let refd: Vec<u32> = st
            .iter()
            .map(|&(s, t)| dij.run(&g, &w, s, Some(t)))
            .collect();
        // Elimination-tree search space arcs (all, kept).
        let (mut et_all, mut et_kept) = (0usize, 0usize);
        for &(s, t) in &st {
            for (v, d) in [(s, 0), (t, 1)] {
                let mut x = cch.rank[v as usize];
                loop {
                    for a in cch.up_arcs(x) {
                        et_all += 1;
                        et_kept += keep[a][d] as usize;
                    }
                    let p = cch.parent[x as usize];
                    if p == INVALID {
                        break;
                    }
                    x = p;
                }
            }
        }
        let time = |f: &mut dyn FnMut() -> (u64, usize, usize)| {
            let mut best = Duration::MAX;
            let mut out = (0, 0, 0);
            for _ in 0..runs {
                let t = Instant::now();
                out = f();
                best = best.min(t.elapsed());
            }
            (best.as_secs_f64() * 1e6 / pairs as f64, out)
        };
        let mut pruned = metric.w.clone();
        for a in 0..m {
            for d in 0..2 {
                if !keep[a][d] {
                    pruned[a][d] = INF;
                }
            }
        }
        // ET query, basic and pruned weights.
        let mut bad = 0usize;
        let (et_us, _) = time(&mut || {
            let mut sum = 0u64;
            for &(s, t) in &st {
                sum = sum.wrapping_add(query.distance(&cch, &metric, s, t) as u64);
            }
            (sum, 0, 0)
        });
        metric.w.copy_from_slice(&pruned);
        let (etp_us, _) = time(&mut || {
            let mut sum = 0u64;
            for &(s, t) in &st {
                sum = sum.wrapping_add(query.distance(&cch, &metric, s, t) as u64);
            }
            (sum, 0, 0)
        });
        for (i, &(s, t)) in st.iter().enumerate() {
            if query.distance(&cch, &metric, s, t) != refd[i] {
                bad += 1;
            }
        }
        metric.w.copy_from_slice(&basic);
        let all = vec![[true, true]; m];
        let finite_keep: Vec<[bool; 2]> = (0..m)
            .map(|a| [basic[a][0] != INF, basic[a][1] != INF])
            .collect();
        let _ = &all;
        let (ud_us, (_, ud_settled, ud_relaxed)) = time(&mut || {
            let (mut se, mut re) = (0, 0);
            for &(s, t) in &st {
                let (_, a, b) = up.run(&cch, &basic, &finite_keep, s, t);
                se += a;
                re += b;
            }
            (0, se, re)
        });
        let (udp_us, (_, udp_settled, udp_relaxed)) = time(&mut || {
            let (mut se, mut re) = (0, 0);
            for &(s, t) in &st {
                let (_, a, b) = up.run(&cch, &perf, &keep, s, t);
                se += a;
                re += b;
            }
            (0, se, re)
        });
        let mut bad_ud = 0usize;
        for (i, &(s, t)) in st.iter().enumerate() {
            if up.run(&cch, &perf, &keep, s, t).0 != refd[i] {
                bad_ud += 1;
            }
            if up.run(&cch, &basic, &finite_keep, s, t).0 != refd[i] {
                bad_ud += 1;
            }
        }
        let p = pairs as f64;
        println!(
            "  ET query: {:.1} µs basic, {:.1} µs pruned (INF in dropped directions); search space arcs {:.0} all, {:.0} kept ({:.1}%)",
            et_us,
            etp_us,
            et_all as f64 / p,
            et_kept as f64 / p,
            100.0 * et_kept as f64 / et_all.max(1) as f64
        );
        println!(
            "  upward bidirectional Dijkstra: unpruned {:.1} µs, {:.0} settled, {:.0} arcs relaxed; pruned {:.1} µs, {:.0} settled, {:.0} arcs relaxed",
            ud_us,
            ud_settled as f64 / p,
            ud_relaxed as f64 / p,
            udp_us,
            udp_settled as f64 / p,
            udp_relaxed as f64 / p
        );
        println!(
            "  check: {pairs} pairs against Dijkstra: ET pruned {bad} mismatches, upward Dijkstra (both) {bad_ud} mismatches"
        );
        failures += bad + bad_ud;
    }
    println!("load average after: {}", loadavg());
    if failures > 0 {
        die(&format!("{failures} failures"));
    }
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
    if g.node_count() != cch.graph_node_count() || g.edge_count() != cch.edge_count() {
        die("graph and cch sizes differ");
    }
    // The topology of a group covers only some arcs and vertices: queries
    // between its vertices, Dijkstra on its arcs.
    let members: Vec<u32> = (0..g.node_count() as u32)
        .filter(|&u| cch.rank_of(u).is_some())
        .collect();
    let names: Vec<String> = {
        let given: Vec<String> = o
            .iter()
            .filter(|(k, _)| k == "metric")
            .map(|(_, v)| v.clone())
            .collect();
        if given.is_empty() {
            g.attrs.iter().map(|(n, _)| n.clone()).collect()
        } else {
            given
        }
    };
    if names.is_empty() {
        die("the graph has no edge attribute to use as a metric");
    }
    let n = members.len() as u32;
    if n == 0 {
        die("empty graph");
    }
    let tails = g.tails();
    let mut metric = Metric::new(&cch);
    let mut query = Query::new(&cch);
    let mut dij = Dijkstra::new(g.node_count());
    let mut failures = 0usize;
    for name in &names {
        let full = g
            .attr(name)
            .unwrap_or_else(|| die(&format!("no edge attribute {name}")));
        let masked: Vec<u32> = full
            .iter()
            .zip(cch.edge_arc.iter())
            .map(|(&w, &a)| if a == INF { INF } else { w })
            .collect();
        let w: &[u32] = &masked;
        println!("\nmetric {name}");
        let mut times = Vec::new();
        for _ in 0..runs {
            let t = Instant::now();
            metric
                .customize(&cch, w)
                .unwrap_or_else(|e| die(&format!("customisation: {e}")));
            times.push(t.elapsed());
        }
        times.sort();
        println!(
            "  customise            min {} median {} ({} runs)",
            ms(times[0]),
            ms(times[runs / 2]),
            runs
        );

        let mut rng = Rng::new(seed);
        let st: Vec<(u32, u32)> = (0..pairs)
            .map(|_| {
                (
                    members[rng.below_u32(n) as usize],
                    members[rng.below_u32(n) as usize],
                )
            })
            .collect();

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
                query
                    .path(&cch, &metric, &mut edges, &mut nodes)
                    .unwrap_or_else(|e| die(&format!("unpack: {e:?}")));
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
                    eprintln!(
                        "  MISMATCH {s} -> {t}: cch {} dijkstra {}",
                        cch_dist[i], dij_dist[i]
                    );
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
            ok &= p
                .windows(2)
                .all(|x| g.head[x[0] as usize] == tails[x[1] as usize]);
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

/// Sizes of candidate encodings of a cell pack's routing chunks (Phase 2 of
/// format 6: measured before coding): per section of the skeletons, cells
/// and defaults, the current bytes and those of 0-1-2-4 StreamVByte heads,
/// BP32 degrees and arcs, `u16` weights with an overflow table and BP32
/// weights; with `--pack PACK.routing`, the arcs that perfect customisation
/// prunes for every metric of their group (both directions).
fn cmd_part_sizes(prefix: &str, o: &[(String, String)]) {
    use cch_build::cch::bp32;
    use cch_build::cch::cells::{
        Cell, GROUP_CELLS, GROUP_FIRST_CELL, GROUP_FIRST_PIECE, GROUP_PIECES, Manifest, Piece,
    };
    let manifest = read(&format!("{prefix}.rcells"));
    let mut mf = Manifest::from_bytes(&manifest).unwrap_or_else(|e| die(&format!("{e}")));
    let chunks = ChunkParts::open(prefix, &mf);
    let index = read_index(prefix, &mf);
    for pg in 0..mf.pages.len() {
        let pd = mf.pages[pg];
        mf.load_page(pg, index_slice(&index, pg, pd.offset, pd.length), true)
            .unwrap();
    }
    let chunk = |c: usize| {
        let (b, e) = mf.range(c).unwrap();
        chunks.slice(b, e)
    };
    let bp = |v: &[u32]| {
        let mut s = Vec::new();
        bp32::encode(v, &mut s);
        s.len()
    };
    let svb = |v: &[u32]| -> usize {
        v.len().div_ceil(4)
            + v.iter()
                .map(|&x| match x {
                    0 => 0,
                    1..=255 => 1,
                    256..=65535 => 2,
                    _ => 4,
                })
                .sum::<usize>()
    };
    let deltas = |first: &[u32], head: &[u32]| -> (Vec<u32>, Vec<u32>) {
        let (mut d, mut deg) = (Vec::with_capacity(head.len()), Vec::new());
        for x in 0..first.len() - 1 {
            let mut prev = x as u32;
            for &h in &head[first[x] as usize..first[x + 1] as usize] {
                d.push(h - prev - 1);
                prev = h;
            }
            deg.push(first[x + 1] - first[x]);
        }
        (d, deg)
    };
    #[derive(Default)]
    struct Acc {
        arcs: usize,
        verts: usize,
        edges: usize,
        head4: usize,
        head_svb: usize,
        head_bp: usize,
        delta1: usize,
        first4: usize,
        deg_bp: usize,
        end_arc: usize,
        arc_bp: usize,
        loops: usize,
        w4: usize,
        w16: usize,
        w_ovf: usize,
        w_inf: usize,
        w_bp: usize,
        w_bp_split: usize,
        flags: usize,
    }
    let edges_acc = |a: &mut Acc, e: &cch_build::cch::cells::Edges| {
        let n = e.count();
        a.edges += n;
        a.end_arc += 12 * n;
        a.flags += n;
        let arcs: Vec<u32> = e.arc.iter().map(|&x| x.wrapping_add(1)).collect();
        a.arc_bp += bp(&arcs);
        a.loops += e.arc.iter().filter(|&&x| x == INVALID).count();
        for pw in &e.w {
            let mut w = Vec::new();
            pw.decode_into(&mut w).unwrap();
            for x in &mut w {
                *x = x.wrapping_sub(1);
            }
            a.w4 += 4 * w.len();
            a.w16 += 2 * w.len();
            a.w_ovf += w.iter().filter(|&&x| x != INF && x >= 0xFFFE).count();
            a.w_inf += w.iter().filter(|&&x| x == INF).count();
            let p: Vec<u32> = w.iter().map(|&x| x.wrapping_add(1)).collect();
            a.w_bp += bp(&p);
            let f: Vec<u32> = p.iter().step_by(2).copied().collect();
            let b: Vec<u32> = p.iter().skip(1).step_by(2).copied().collect();
            a.w_bp_split += bp(&f) + bp(&b);
        }
    };
    let print = |what: &str, a: &Acc| {
        let mb = |x: usize| x as f64 / 1e6;
        println!(
            "{what}: {} vertices, {} arcs, {} edges",
            a.verts, a.arcs, a.edges
        );
        println!(
            "  up_head {:.3} MB -> SVB {:.3} MB ({:.2} B/arc; delta 0: {:.1}%), BP32 {:.3} MB; up_first_out {:.3} MB -> BP32 degrees {:.3} MB",
            mb(a.head4),
            mb(a.head_svb),
            a.head_svb as f64 / a.arcs.max(1) as f64,
            100.0 * a.delta1 as f64 / a.arcs.max(1) as f64,
            mb(a.head_bp),
            mb(a.first4),
            mb(a.deg_bp)
        );
        println!(
            "  e_end + e_arc {:.3} MB -> BP32 arcs {:.3} MB ({} loops); e_flags {:.3} MB",
            mb(a.end_arc),
            mb(a.arc_bp),
            a.loops,
            mb(a.flags)
        );
        println!(
            "  e_w {:.3} MB -> u16 {:.3} MB + {} overflows ({:.4}%), BP32 {:.3} MB, BP32 fwd/bwd apart {:.3} MB; {:.1}% closed",
            mb(a.w4),
            mb(a.w16),
            a.w_ovf,
            100.0 * a.w_ovf as f64 / (a.w4 / 4).max(1) as f64,
            mb(a.w_bp),
            mb(a.w_bp_split),
            100.0 * a.w_inf as f64 / (a.w4 / 4).max(1) as f64
        );
    };
    for g in 0..mf.groups() {
        let mut a = Acc::default();
        let mut pbytes = 0usize;
        let mut pmbytes = 0usize;
        let p0 = mf.group_info(g, GROUP_FIRST_PIECE) as usize;
        let np = mf.group_info(g, GROUP_PIECES) as usize;
        for p in p0..p0 + np {
            let pb = chunk(mf.pieces[p].chunk as usize);
            pbytes += pb.len();
            for &mc in &mf.pieces[p].metric_chunks {
                pmbytes += chunk(mc as usize).len();
            }
            let piece = Piece::from_bytes(pb, p, &mf).unwrap();
            let (d, deg) = deltas(&piece.up_first_out, &piece.up_head);
            a.verts += piece.rank.len();
            a.arcs += piece.up_head.len();
            a.head4 += 4 * piece.up_head.len();
            a.head_svb += svb(&d);
            a.head_bp += bp(&d);
            a.delta1 += d.iter().filter(|&&x| x == 0).count();
            a.first4 += 4 * piece.up_first_out.len();
            a.deg_bp += bp(&deg);
            edges_acc(&mut a, &piece.edges);
        }
        print(
            &format!("group {g} {np} pieces ({pbytes} bytes, metrics {pmbytes} bytes)"),
            &a,
        );
        let mut a = Acc::default();
        let first = mf.group_info(g, GROUP_FIRST_CELL) as usize;
        let nm = mf.group_info(g, GROUP_CELLS) as usize;
        for c in first..first + nm {
            let cb = chunk(mf.cell(c).unwrap().chunk as usize);
            let cell = Cell::from_bytes(cb, c, &mf).unwrap();
            let (d, deg) = deltas(&cell.up_first_out, &cell.up_head);
            a.verts += cell.k as usize;
            a.arcs += cell.up_head.len();
            a.head4 += 4 * cell.up_head.len();
            a.head_svb += svb(&d);
            a.head_bp += bp(&d);
            a.delta1 += d.iter().filter(|&&x| x == 0).count();
            a.first4 += 4 * cell.up_first_out.len();
            a.deg_bp += bp(&deg);
            edges_acc(&mut a, &cell.edges);
        }
        print(&format!("group {g} {nm} cells"), &a);
    }
    // Pruning by perfect customisation, for the record.
    if let Some((_, pack_path)) = o.iter().rev().find(|(k, _)| k == "pack") {
        let bytes = map(pack_path);
        let pack = cch_build::cch::pack::Pack::from_bytes(&bytes)
            .unwrap_or_else(|e| die(&format!("{pack_path}: {e}")));
        for (g, cch) in pack.cchs.iter().enumerate() {
            let m = cch.arc_count();
            let mut needed = vec![0u8; m];
            let mut per = Vec::new();
            for k in (0..pack.metric_count()).filter(|&k| pack.metric_group[k] == g) {
                let mut metric = Metric::new(cch);
                metric.customize(cch, pack.weights(k)).unwrap();
                let basic = metric.w;
                drop(metric.how);
                let mut perf = basic.clone();
                perfect_pass(cch, &mut perf);
                let mut kept = 0usize;
                for a in 0..m {
                    for d in 0..2 {
                        if basic[a][d] != INF && perf[a][d] == basic[a][d] {
                            needed[a] |= 1 << d;
                            kept += 1;
                        }
                    }
                }
                let any = (0..m)
                    .filter(|&a| (0..2).any(|d| basic[a][d] != INF && perf[a][d] == basic[a][d]))
                    .count();
                per.push(format!(
                    "metric {k}: {:.1}% of the arcs needed ({:.1}% of the directions)",
                    100.0 * any as f64 / m as f64,
                    50.0 * kept as f64 / m as f64
                ));
            }
            let kept = needed.iter().filter(|&&x| x != 0).count();
            println!(
                "pruning, group {g}: {m} arcs, {kept} needed by some metric of the group ({:.1}%; {:.1}% prunable); {}",
                100.0 * kept as f64 / m as f64,
                100.0 - 100.0 * kept as f64 / m as f64,
                per.join("; ")
            );
        }
    }
}

/// The output of one query of `cch route` and `cch cell-route` (see
/// [`cmd_route`]).
fn route_line(
    out: &mut String,
    o: &[f64],
    poly: &[f32],
    (s0, s1, r): (i32, i32, i32),
    all_fields: bool,
    polyline: u32,
) {
    use cch_build::cch::ffi::*;
    use std::fmt::Write;
    let g = |i: usize| if r == OK { o[i] } else { 0.0 };
    let sn = |slot: usize, i: usize| o[OUT_SNAP + SNAP_LEN * slot + i];
    let _ = write!(
        out,
        "{s0} {s1} {r} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?} {:?}",
        g(OUT_COST),
        g(OUT_LENGTH_DM),
        g(OUT_POINTS),
        g(OUT_PATH_ARCS),
        g(OUT_KIND),
        sn(0, SNAP_EDGE),
        sn(0, SNAP_SEG),
        sn(1, SNAP_EDGE),
        sn(1, SNAP_SEG),
        sn(0, SNAP_X),
        sn(0, SNAP_Y),
        sn(1, SNAP_X),
        sn(1, SNAP_Y)
    );
    if all_fields {
        for slot in 0..2 {
            let _ = write!(
                out,
                " {:?} {:?} {:?} {:?}",
                sn(slot, SNAP_FOUND),
                sn(slot, SNAP_T),
                sn(slot, SNAP_DIST),
                sn(slot, SNAP_FRAC)
            );
        }
        let _ = write!(out, " {:?}", g(OUT_TIME));
    }
    out.push('\n');
    polyline_line(out, if r == OK { poly } else { &[] }, polyline);
}

/// The alternatives to the route of a query whose [`rt_alternatives`] gave
/// `status`: a line `A status count`, then for each a line
/// `a cost length_dm points arcs time`, with its polyline as that of the route.
///
/// [`rt_alternatives`]: cch_build::cch::ffi::rt_alternatives
fn alternative_lines(
    out: &mut String,
    rt: &mut cch_build::runtime::Runtime,
    status: i32,
    polyline: u32,
) {
    use cch_build::cch::ffi::*;
    use std::fmt::Write;
    let count = if status == OK {
        rt.out()[OUT_ALTERNATIVES] as u32
    } else {
        0
    };
    let _ = writeln!(out, "A {status} {count}");
    for i in 0..count {
        if rt.alternative(i) != OK {
            die(&format!("alternative {i}: status {}", rt.out()[OUT_STATUS]));
        }
        let o = rt.out();
        let _ = writeln!(
            out,
            "a {:?} {:?} {:?} {:?} {:?}",
            o[OUT_COST], o[OUT_LENGTH_DM], o[OUT_POINTS], o[OUT_PATH_ARCS], o[OUT_TIME]
        );
        polyline_line(out, rt.polyline(), polyline);
    }
}

/// The polyline of a route, as `--polyline` asks.
fn polyline_line(out: &mut String, poly: &[f32], polyline: u32) {
    use std::fmt::Write;
    match polyline {
        1 => {
            out.push('P');
            for v in poly {
                let _ = write!(out, " {v:?}");
            }
            out.push('\n');
        }
        2 => {
            let bytes: Vec<u8> = poly.iter().flat_map(|v| v.to_le_bytes()).collect();
            let _ = writeln!(
                out,
                "H {:016x} {}",
                cch_build::cch::cells::hash64(&bytes),
                poly.len() / 2
            );
        }
        _ => {}
    }
}

/// The queries of a file of `cch route` (`metric x0 y0 x1 y1 max_dist`
/// per line).
fn parse_queries(path: &str) -> Vec<(u32, [f64; 5])> {
    let text = std::fs::read_to_string(path).unwrap_or_else(|e| die(&format!("{path}: {e}")));
    let mut qs = Vec::new();
    for (i, line) in text.lines().enumerate() {
        if line.trim().is_empty() {
            continue;
        }
        let words: Vec<&str> = line.split_whitespace().collect();
        if words.len() != 6 {
            die(&format!(
                "{path}:{}: expected metric x0 y0 x1 y1 max_dist",
                i + 1
            ));
        }
        let metric: u32 = words[0]
            .parse()
            .unwrap_or_else(|_| die(&format!("{path}:{}: bad metric {}", i + 1, words[0])));
        let f: Vec<f64> = words[1..]
            .iter()
            .map(|w| {
                w.parse()
                    .unwrap_or_else(|_| die(&format!("{path}:{}: bad number {w}", i + 1)))
            })
            .collect();
        qs.push((metric, [f[0], f[1], f[2], f[3], f[4]]));
    }
    qs
}

/// One output line per query:
/// `snap0 snap1 route cost length_dm points arcs kind edge0 seg0 edge1 seg1 x0 y0 x1 y1`
/// (statuses as in `cch::ffi`; route fields 0 unless both snaps were found;
/// the snapped points last, shortest round-trip `f64`); with `--fields all`,
/// then per slot `found t dist frac` (every snap field the cell runtime
/// must give back) and the travel time. Then with `--polyline 1` a line `P x y x y ...` (the
/// polyline's `f32` values), with `--polyline 2` a line `H hash points` (the
/// [`hash64`](cch_build::cch::cells::hash64) of the polyline's `f32` bytes:
/// long routes of a country).
fn open_runtime(bytes: &[u8], pack_path: &str) -> cch_build::runtime::Runtime {
    cch_build::runtime::Runtime::open(bytes)
        .unwrap_or_else(|code| open_error(bytes, pack_path, code))
}

fn open_error(bytes: &[u8], pack_path: &str, code: i32) -> ! {
    match cch_build::cch::pack::Pack::from_bytes(bytes) {
        Err(cch_build::cch::Error::BadVersion(v)) => die(&format!(
            "{pack_path}: routing pack format {v}, this tool reads format {}: rebuild it (osmq routing-pack, or cch regroup OLD NEW)",
            cch_build::cch::pack::VERSION
        )),
        Err(e) => die(&format!("{pack_path}: {e}")),
        Ok(_) => die(&format!("{pack_path}: rt_open error {code}")),
    }
}

fn cmd_route(pack_path: &str, queries: &str, o: &[(String, String)]) {
    use cch_build::cch::ffi::*;
    let polyline = num(o, "polyline", 0u32);
    let all_fields = o.iter().any(|(k, v)| k == "fields" && v == "all");
    let alternatives = num(o, "alternatives", 0u32);
    // The pack is read where it is mapped (kept until the end): the runtime's
    // copy of France's pack (5 GB) did not fit with its router under 8 GB.
    let mapped: &'static cch_build::Mapped = Box::leak(Box::new(map(pack_path)));
    let bytes: &'static [u8] = mapped;
    let mut rt = cch_build::runtime::Runtime::open_static(bytes)
        .unwrap_or_else(|code| open_error(bytes, pack_path, code));
    let metrics = rt.out()[OUT_PROFILES] as u32 + 1;
    let qs = parse_queries(queries);
    // Only the metrics of the queries are customised (a country's pack holds
    // several, each as large as its topology).
    let used: std::collections::BTreeSet<u32> = qs.iter().map(|q| q.0).collect();
    for k in (0..metrics).filter(|k| used.contains(k)) {
        if rt.customize(k) != OK {
            die("customisation failed");
        }
    }
    let mut out = String::new();
    for (k, f) in qs {
        let s0 = rt.snap(0, k, f[0], f[1], f[4]);
        let s1 = rt.snap(1, k, f[2], f[3], f[4]);
        let r = if s0 == OK && s1 == OK {
            rt.route(k)
        } else {
            ERR_NO_SNAP
        };
        route_line(
            &mut out,
            rt.out(),
            rt.polyline(),
            (s0, s1, r),
            all_fields,
            polyline,
        );
        if alternatives > 0 {
            let status = if r == OK {
                rt.alternatives(k, alternatives)
            } else {
                r
            };
            alternative_lines(&mut out, &mut rt, status, polyline);
        }
    }
    print!("{out}");
}

/// The cell runtime's side of `cch route` (the same output, same options),
/// as the browser routes in hybrid mode (`--hybrid 0`: strict, every cell
/// loaded up front): the skeletons and defaults of the queries' metrics,
/// then the cells that snaps and routes ask for (`NEEDS_CELL`), from the
/// cell pack PREFIX.rcells, .rchunks (mapped). When the runtime holds more
/// than `--budget` MB (default 2000), it is opened again with only the
/// skeletons and defaults (a country's random queries would load it all).
/// Prints its counts on stderr.
struct ChunkParts {
    maps: Vec<cch_build::Mapped>,
    cuts: Vec<u64>,
}

impl ChunkParts {
    fn open(prefix: &str, mf: &cch_build::cch::cells::Manifest) -> Self {
        let base = format!("{}.rchunks", mf.data_prefix(prefix));
        let n_parts = mf.chunk_parts.len() + 1;
        let maps = (0..n_parts)
            .map(|p| map(&cch_build::cch::cells::part_path(&base, p)))
            .collect();
        ChunkParts {
            maps,
            cuts: mf.chunk_parts.clone(),
        }
    }

    fn slice(&self, b: u64, e: u64) -> &[u8] {
        let (p, base) = cch_build::cch::cells::part_of(&self.cuts, b);
        if p >= self.maps.len() || e < b || b < base {
            die(&format!("chunk range {b}..{e} invalid for part {p}"));
        }
        let lo = (b - base) as usize;
        let hi = (e - base) as usize;
        if hi > self.maps[p].len() {
            die(&format!(
                "chunk range {b}..{e} exceeds part {p} length {} (truncated .rchunks)",
                self.maps[p].len()
            ));
        }
        &self.maps[p][lo..hi]
    }

    fn total_len(&self) -> u64 {
        self.maps.iter().map(|m| m.len() as u64).sum()
    }

    fn as_slices(&self) -> Vec<&[u8]> {
        self.maps.iter().map(|m| &m[..]).collect()
    }
}

fn cmd_cell_split(prefix: &str, out: &str, o: &[(String, String)]) {
    use cch_build::cch::cells::{Manifest, is_data_name, part_end, part_path};
    use std::io::{Read, Write};

    let max_bytes: u64 = if o.iter().any(|(k, _)| k == "max-bytes") {
        num(o, "max-bytes", 0u64)
    } else {
        num(o, "max-mb", 480u64)
            .checked_mul(1024 * 1024)
            .unwrap_or_else(|| die("--max-mb overflow"))
    };
    if max_bytes == 0 {
        die("max part size must be positive");
    }
    let data = text(o, "name").map(|name| format!("{name}.rchunks"));
    let out = &match text(o, "name") {
        None => out.to_string(),
        Some(name) => {
            if !data.as_deref().is_some_and(is_data_name) {
                die(&format!("--name {name:?}: not the name of a file"));
            }
            if !std::path::Path::new(out).is_dir() {
                die(&format!("{out}: not a directory (with --name)"));
            }
            format!("{}/{name}", out.trim_end_matches('/'))
        }
    };
    let src_man = format!("{prefix}.rcells");
    let dst_man = format!("{out}.rcells");
    let manifest_bytes = read(&src_man);
    let mut mf =
        Manifest::from_bytes(&manifest_bytes).unwrap_or_else(|e| die(&format!("{src_man}: {e}")));
    let src_chunks = format!("{}.rchunks", mf.data_prefix(prefix));
    let dst_chunks = format!("{out}.rchunks");
    if std::path::Path::new(&src_man) == std::path::Path::new(&dst_man)
        || std::path::Path::new(&src_chunks) == std::path::Path::new(&dst_chunks)
    {
        die("OUT must differ from PREFIX");
    }
    if !mf.chunk_parts.is_empty() {
        die(&format!(
            "{src_man} is already split; split from the unsplit .rchunks"
        ));
    }
    let index_bytes = read_index(prefix, &mf);
    for pg in 0..mf.pages.len() {
        let pd = mf.pages[pg];
        mf.load_page(
            pg,
            index_slice(&index_bytes, pg, pd.offset, pd.length),
            true,
        )
        .unwrap_or_else(|e| die(&format!("page {pg}: {e}")));
    }
    let total = mf.chunks_bytes();
    let meta =
        std::fs::metadata(&src_chunks).unwrap_or_else(|e| die(&format!("{src_chunks}: {e}")));
    if meta.len() != total {
        die(&format!(
            "{src_chunks}: {} bytes on disk, manifest says {total}",
            meta.len()
        ));
    }
    let cuts = cch_build::cells::plan_chunk_cuts(&mf, max_bytes).unwrap_or_else(|e| die(&e));
    let new_manifest =
        cch_build::cells::rewrite_manifest_with_parts(&manifest_bytes, &cuts, data.as_deref())
            .unwrap_or_else(|e| die(&format!("rewrite manifest: {e}")));
    // Verify the rewritten manifest parses cleanly with all index pages.
    let mut check_mf = Manifest::from_bytes(&new_manifest)
        .unwrap_or_else(|e| die(&format!("verification failed: {e}")));
    for pg in 0..check_mf.pages.len() {
        let pd = check_mf.pages[pg];
        check_mf
            .load_page(
                pg,
                index_slice(&index_bytes, pg, pd.offset, pd.length),
                true,
            )
            .unwrap_or_else(|e| die(&format!("verification page {pg}: {e}")));
    }

    let n_parts = cuts.len() + 1;
    let mut src =
        std::fs::File::open(&src_chunks).unwrap_or_else(|e| die(&format!("{src_chunks}: {e}")));
    let mut buf = vec![0u8; 1 << 20];
    let mut max_part = 0u64;
    for p in 0..n_parts {
        let start = if p == 0 { 0 } else { cuts[p - 1] };
        let stop = part_end(&cuts, total, p);
        let len = stop - start;
        max_part = max_part.max(len);
        let path = part_path(&dst_chunks, p);
        let mut dst = std::fs::File::create(&path).unwrap_or_else(|e| die(&format!("{path}: {e}")));
        let mut rem = len;
        while rem > 0 {
            let want = (buf.len() as u64).min(rem) as usize;
            src.read_exact(&mut buf[..want])
                .unwrap_or_else(|e| die(&format!("{src_chunks}: {e}")));
            dst.write_all(&buf[..want])
                .unwrap_or_else(|e| die(&format!("{path}: {e}")));
            rem -= want as u64;
        }
    }
    if !index_bytes.is_empty() {
        let dst_idx = format!("{out}.rcellsidx");
        std::fs::write(&dst_idx, &index_bytes).unwrap_or_else(|e| die(&format!("{dst_idx}: {e}")));
    }
    std::fs::write(&dst_man, &new_manifest).unwrap_or_else(|e| die(&format!("{dst_man}: {e}")));
    println!(
        "wrote {dst_man} ({} bytes) and {n_parts} part(s) of {dst_chunks} (total {:.2} MiB, max part {:.2} MiB){}",
        new_manifest.len(),
        total as f64 / 1048576.0,
        max_part as f64 / 1048576.0,
        if index_bytes.is_empty() {
            ""
        } else {
            "; copied .rcellsidx unchanged"
        }
    );
}

fn cmd_cell_route(prefix: &str, queries: &str, o: &[(String, String)]) {
    use cch_build::cch::cells::Manifest;
    use cch_build::cch::ffi::*;
    use cch_build::runtime::Runtime;
    let polyline = num(o, "polyline", 0u32);
    let all_fields = o.iter().any(|(k, v)| k == "fields" && v == "all");
    let alternatives = num(o, "alternatives", 0u32);
    let budget = num(o, "budget", 2000.0f64) * 1e6;
    let manifest = read(&format!("{prefix}.rcells"));
    let mut mf = Manifest::from_bytes(&manifest).unwrap_or_else(|e| {
        die(&format!(
            "{prefix}.rcells: {e} (an older cell pack: rebuild it with cch cells)"
        ))
    });
    let chunks = ChunkParts::open(prefix, &mf);
    let index = read_index(prefix, &mf);
    for pg in 0..mf.pages.len() {
        let pd = mf.pages[pg];
        mf.load_page(pg, index_slice(&index, pg, pd.offset, pd.length), true)
            .unwrap();
    }
    let qs = parse_queries(queries);
    let t0 = Instant::now();
    let (mut loads, mut page_loads, mut opens, mut routes, mut snapped) =
        (0usize, 0usize, 0usize, 0usize, 0usize);
    let open = || -> (Runtime, Vec<bool>, Vec<bool>) {
        let rt =
            Runtime::open_cells(&manifest).unwrap_or_else(|c| die(&format!("rt_cells_open: {c}")));
        (
            rt,
            vec![false; mf.pages.len()],
            vec![false; mf.chunk_count()],
        )
    };
    let (mut rt, mut loaded_pages, mut loaded_chunks) = open();
    opens += 1;
    let mut more = 0;
    let mut out = String::new();
    for (k, f) in qs {
        if rt.out()[OUT_BYTES] > budget {
            drop(rt);
            (rt, loaded_pages, loaded_chunks) = open();
            opens += 1;
        }
        let fetch = |rt: &mut Runtime,
                     loaded_pages: &mut [bool],
                     loaded_chunks: &mut [bool],
                     page_loads: &mut usize,
                     loads: &mut usize| {
            let items = rt.needed();
            if items.is_empty() {
                die("NEEDS_DATA without needed items");
            }
            let mut progressed = false;
            for (kind, id) in items {
                if kind == FFI_NEED_PAGE {
                    let pg = id as usize;
                    if pg >= loaded_pages.len() {
                        die(&format!("NEEDS_DATA requested out-of-range page {pg}"));
                    }
                    if !loaded_pages[pg] {
                        let pd = mf.pages[pg];
                        let st = rt.load_page(
                            id,
                            &index[pd.offset as usize..(pd.offset + pd.length as u64) as usize],
                        );
                        if st != OK {
                            die(&format!("load of page {pg}: status {st}"));
                        }
                        loaded_pages[pg] = true;
                        *page_loads += 1;
                        progressed = true;
                    }
                } else if kind == FFI_NEED_CHUNK {
                    let ch = id as usize;
                    if ch >= loaded_chunks.len() {
                        die(&format!("NEEDS_DATA requested out-of-range chunk {ch}"));
                    }
                    if !loaded_chunks[ch] {
                        let (b, e) = mf
                            .range(ch)
                            .unwrap_or_else(|| die(&format!("chunk {ch} not in loaded pages")));
                        let st = rt.load(id, chunks.slice(b, e));
                        if st != OK {
                            die(&format!("load of chunk {ch}: status {st}"));
                        }
                        loaded_chunks[ch] = true;
                        *loads += 1;
                        progressed = true;
                    }
                } else {
                    die(&format!("NEEDS_DATA unknown kind {kind}"));
                }
            }
            if !progressed {
                die("NEEDS_DATA made no progress (requested already-loaded items)");
            }
        };
        let (mut s0, mut s1, mut r);
        loop {
            s0 = rt.snap(0, k, f[0], f[1], f[4]);
            if s0 == NEEDS_DATA {
                fetch(
                    &mut rt,
                    &mut loaded_pages,
                    &mut loaded_chunks,
                    &mut page_loads,
                    &mut loads,
                );
                continue;
            }
            s1 = rt.snap(1, k, f[2], f[3], f[4]);
            if s1 == NEEDS_DATA {
                fetch(
                    &mut rt,
                    &mut loaded_pages,
                    &mut loaded_chunks,
                    &mut page_loads,
                    &mut loads,
                );
                continue;
            }
            r = if s0 == OK && s1 == OK {
                rt.route(k)
            } else {
                ERR_NO_SNAP
            };
            if r == NEEDS_DATA {
                fetch(
                    &mut rt,
                    &mut loaded_pages,
                    &mut loaded_chunks,
                    &mut page_loads,
                    &mut loads,
                );
                continue;
            }
            break;
        }
        snapped += (s0 == OK) as usize + (s1 == OK) as usize;
        routes += (r == OK) as usize;
        route_line(
            &mut out,
            rt.out(),
            rt.polyline(),
            (s0, s1, r),
            all_fields,
            polyline,
        );
        if alternatives > 0 {
            let before = loads;
            let status = loop {
                let status = if r == OK {
                    rt.alternatives(k, alternatives)
                } else {
                    r
                };
                if status != NEEDS_DATA {
                    break status;
                }
                fetch(
                    &mut rt,
                    &mut loaded_pages,
                    &mut loaded_chunks,
                    &mut page_loads,
                    &mut loads,
                );
            };
            more += loads - before;
            alternative_lines(&mut out, &mut rt, status, polyline);
        }
    }
    print!("{out}");
    if alternatives > 0 {
        eprintln!("{more} of the chunks for the alternatives");
    }
    eprintln!(
        "cell-route {prefix}: {} queries, {snapped} snaps found, {routes} routes; {page_loads} pages + {loads} chunks loaded, runtime opened {opens} times (budget {:.0} MB); {:.1} s",
        out.lines()
            .filter(|l| !l.starts_with(['P', 'H', 'A', 'a']))
            .count(),
        budget / 1e6,
        t0.elapsed().as_secs_f64()
    );
}

/// Query points for `cch route` and `cch cell-route`, as the on-disk
/// oracle test draws them: per metric (`--metrics 0,1`, default all),
/// `--per-metric N` queries (default 1000), half their starts within 2
/// units of a random snapping segment of the monolithic PACK (mapped), the
/// others uniform over the extent of its points; the ends drawn the same
/// way (long routes across the region), but for a third of the queries
/// 100 m to 100 km from the start (log-uniform); every other query with a
/// snapping radius of 30 units (some find nothing), the others unbounded;
/// `--seed S`.
fn cmd_queries(pack_path: &str, o: &[(String, String)]) {
    use std::fmt::Write;
    let mapped = map(pack_path);
    let pack = cch_build::cch::pack::Pack::from_bytes(&mapped)
        .unwrap_or_else(|e| die(&format!("{pack_path}: {e}")));
    let per: usize = num(o, "per-metric", 1000);
    let seed: u64 = num(o, "seed", 17);
    let metrics: Vec<u32> = match o.iter().rev().find(|(k, _)| k == "metrics") {
        Some((_, v)) => v
            .split(',')
            .map(|s| s.parse().unwrap_or_else(|_| die("bad --metrics")))
            .collect(),
        None => (0..pack.metric_count() as u32).collect(),
    };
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
    let pt = |rng: &mut Rng| {
        let u = |r: &mut Rng| r.below_u32(1 << 20) as f64 / (1 << 20) as f64;
        if !pack.snap_seg.is_empty() && rng.below_u32(2) == 0 {
            let s = pack
                .snap_seg
                .get(rng.below(pack.snap_seg.len() as u64) as usize);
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
    let mut out = String::new();
    for &k in &metrics {
        for q in 0..per {
            let a = pt(&mut rng);
            // A third of the queries end within 100 m to 100 km of their
            // start (short and medium routes); the others anywhere.
            let b = if q % 3 == 2 {
                let u = |r: &mut Rng| r.below_u32(1 << 20) as f64 / (1 << 20) as f64;
                let r = 10f64.powf(2.0 + 3.0 * u(&mut rng));
                (
                    a.0 + r * (2.0 * u(&mut rng) - 1.0),
                    a.1 + r * (2.0 * u(&mut rng) - 1.0),
                )
            } else {
                pt(&mut rng)
            };
            let r = if q % 2 == 1 { "30" } else { "inf" };
            let _ = writeln!(out, "{k} {:?} {:?} {:?} {:?} {r}", a.0, a.1, b.0, b.1);
        }
    }
    print!("{out}");
}

fn loadavg() -> String {
    std::fs::read_to_string("/proc/loadavg").map_or_else(
        |_| "?".into(),
        |l| l.split_whitespace().take(3).collect::<Vec<_>>().join(" "),
    )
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
        let rt = open_runtime(&bytes, pack_path);
        opens.push(t.elapsed());
        drop(rt);
    }
    opens.sort();
    let mut rt = cch_build::runtime::Runtime::open(&bytes).unwrap();
    let pack = cch_build::cch::pack::Pack::from_bytes(&bytes).unwrap();
    println!(
        "pack {pack_path}: {} bytes, {} nodes, {} arcs, {} edges, {} segments; runtime allocates {:.1} MB at open; zero-copy {}",
        bytes.len(),
        rt.out()[OUT_NODES],
        rt.out()[OUT_ARCS],
        rt.out()[OUT_EDGES],
        rt.out()[OUT_SEGMENTS],
        rt.out()[OUT_BYTES] / 1e6,
        rt.out()[OUT_ZERO_COPY] == 1.0
    );
    println!(
        "open (copy, parse, validate, components, snapping tree, allocations): min {} median {}",
        ms(opens[0]),
        ms(opens[runs / 2])
    );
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
    let metrics = pack.metric_count() as u32;
    let names: Vec<&str> = pack
        .profiles
        .iter()
        .copied()
        .chain(std::iter::once("length_dm"))
        .collect();
    let min = |v: &mut Vec<Duration>| {
        v.sort();
        v[0]
    };
    for k in 0..metrics {
        // Snapping restricted to the largest strongly connected component.
        let w = pack.weights(k as usize);
        let open = (0..pack.edge_count())
            .filter(|&e| {
                let g = pack.metric_group[k as usize];
                [0, 1].iter().any(|&r| {
                    pack.arcs(g, e as u32, r)
                        .iter()
                        .any(|&a| w[a as usize] != INF)
                })
            })
            .count();
        let snappable = pack
            .edge_mask
            .iter()
            .filter(|&&m| m & (1 << k) != 0)
            .count();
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
            .map(|_| {
                (
                    ext[0] + rng.unit() * (ext[2] - ext[0]),
                    ext[1] + rng.unit() * (ext[3] - ext[1]),
                )
            })
            .collect();
        // Each pass snaps both points of every query, then does the step measured.
        let mut pass = |step: &mut dyn FnMut(&mut cch_build::runtime::Runtime)| {
            let mut v = Vec::new();
            for _ in 0..runs {
                let t0 = Instant::now();
                for i in 0..queries {
                    let (a, b) = (pts[2 * i], pts[2 * i + 1]);
                    if rt.snap(0, k, a.0, a.1, f64::INFINITY) == OK
                        && rt.snap(1, k, b.0, b.1, f64::INFINITY) == OK
                    {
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
            if rt.snap(0, k, a.0, a.1, f64::INFINITY) == OK
                && rt.snap(1, k, b.0, b.1, f64::INFINITY) == OK
                && rt.route(k) == OK
            {
                found += 1;
                q += rt.out()[OUT_QUERIES];
                points += rt.out()[OUT_POINTS];
            }
        }
        let per = |d: Duration| d.as_secs_f64() * 1e6 / queries as f64;
        println!(
            "metric {:<9} {snappable} of {open} open edges snappable ({} outside the largest component); customise {}; snap {:.2} µs; \
             query {:.2} µs ({:.1} CCH queries); unpack + polyline {:.2} µs ({:.0} points); route {:.2} µs; {found} routes of {queries}",
            names[k as usize],
            open - snappable,
            ms(custom),
            per(snaps) / 2.0,
            per(costs) - per(snaps),
            q / found.max(1) as f64,
            per(routes) - per(costs),
            points / found.max(1) as f64,
            per(routes) - per(snaps)
        );
    }
    println!(
        "load average after: {} (minimum of {runs} passes each)",
        loadavg()
    );
}

/// The browser's fetching of a cell pack, simulated natively
/// ([`cch_build::fetchsim`]): per profile (`--profiles P1,P2`, default
/// all), from a fresh start, a short and a long route (`--short`, `--long`:
/// LON0,LAT0,LON1,LAT1) in the modes `--modes strict,hybrid` (default: the
/// short route strict, the long one hybrid; `all`: both routes in both
/// modes), with byte ranges at most `--gap` bytes apart merged; the
/// requests, the bytes, the cells fetched by cause against the cells the
/// path lies in, the customisation time (native) and the runtime's bytes.
/// One line `R ...` per case gives the route (cost, length, points, arcs)
/// to compare with `cch route`, one line `A ...` what its alternatives add.
fn cmd_cell_fetch(prefix: &str, o: &[(String, String)]) {
    use cch_build::cch::cellrt::SnapResult;
    use cch_build::cch::cells::{GROUP_CELLS, GROUP_FIRST_CELL, Manifest};
    use cch_build::fetchsim::{Cause, Sim, project};
    let manifest = read(&format!("{prefix}.rcells"));
    let mf = Manifest::from_bytes(&manifest).unwrap_or_else(|e| {
        die(&format!(
            "{prefix}.rcells: {e} (an older cell pack: rebuild it with cch cells)"
        ))
    });
    let chunks = ChunkParts::open(prefix, &mf);
    let index = read_index(prefix, &mf);
    let gap: u64 = num(o, "gap", 16384);
    let quad = |name: &str, default: [f64; 4]| -> [f64; 4] {
        o.iter()
            .rev()
            .find(|(k, _)| k == name)
            .map_or(default, |(_, v)| {
                let x: Vec<f64> = v
                    .split(',')
                    .map(|s| s.parse().unwrap_or_else(|_| die(&format!("bad --{name}"))))
                    .collect();
                if x.len() != 4 {
                    die(&format!("bad --{name}"));
                }
                [x[0], x[1], x[2], x[3]]
            })
    };
    let opt_str = |name: &str| {
        o.iter()
            .rev()
            .find(|(k, _)| k == name)
            .map(|(_, v)| v.clone())
    };
    let short = quad("short", [6.1265, 49.6095, 6.1345, 49.6130]);
    let long = quad("long", [5.98, 49.495, 6.16, 50.11]);
    let cases: Vec<([f64; 4], &str)> = vec![(short, "short"), (long, "long")];
    let kb = |b: u64| format!("{:.0} kB", b as f64 / 1e3);
    println!(
        "{prefix}: chunks {}, manifest {}, index {}, gap {gap} bytes",
        kb(chunks.total_len()),
        kb(manifest.len() as u64),
        kb(index.len() as u64)
    );
    let profiles: Vec<String> = mf.profiles.clone();
    let only: Option<Vec<String>> =
        opt_str("profiles").map(|v| v.split(',').map(str::to_string).collect());
    for (k, name) in profiles.iter().enumerate() {
        if only.as_ref().is_some_and(|l| !l.contains(name)) {
            continue;
        }
        for &(q, what) in &cases {
            let mut s = Sim::new_parts(&manifest, &index, chunks.as_slices(), gap);
            let a = project(s.r.manifest(), q[0], q[1]);
            let b = project(s.r.manifest(), q[2], q[3]);
            let g = s.r.group_of(k);
            let first = s.r.manifest().group_info(g, GROUP_FIRST_CELL) as usize;
            let ncells = s.r.manifest().group_info(g, GROUP_CELLS) as usize;
            let path = s.route(k, a, b);
            let cells_of = |c: Cause| -> usize {
                (first..first + ncells)
                    .filter(|&i| s.cause[i] == Some(c))
                    .count()
            };
            let fetched: usize = (first..first + ncells)
                .filter(|&i| s.cause[i].is_some())
                .count();
            let ns = s.r.manifest().piece_count() as u32;
            let needed = path
                .as_ref()
                .map_or(0, |parts| parts.iter().filter(|&&p| p >= ns).count());
            println!(
                "{name:<8} {what:<6}: total {} in {} req (manifest {} + pages {} + geom {} + piece {} + metric {} + cell {} + gaps {}); {fetched}/{ncells} cells (snap {}, route {}), path in {needed} cells, {} pieces loaded; route+custom {:.1} ms; peak runtime {:.1} MB",
                kb(s.bytes),
                s.requests,
                kb(manifest.len() as u64),
                kb(s.by_kind[4]),
                kb(s.by_kind[0]),
                kb(s.by_kind[1]),
                kb(s.by_kind[2]),
                kb(s.by_kind[3]),
                kb(s.by_kind[5]),
                cells_of(Cause::Snap),
                cells_of(Cause::Route),
                s.r.loaded_pieces(),
                1e3 * s.route_s,
                s.peak_bytes as f64 / 1e6
            );
            match s.last {
                Some([c, l, p, n]) if path.is_some() => {
                    println!("R {name} {what}: cost {c} length_dm {l} points {p} arcs {n}")
                }
                _ => println!("R {name} {what}: no route"),
            }
            if path.is_some() {
                let before = (s.bytes, s.requests, s.route_s);
                let (n, rounds) = s.alternatives(k);
                println!(
                    "A {name} {what}: {n} alternatives, {} more in {} req, {rounds} rounds; {:.1} ms",
                    kb(s.bytes - before.0),
                    s.requests - before.1,
                    1e3 * (s.route_s - before.2)
                );
            }
            if path.is_some() {
                let built = s.r.trees_built;
                let with_trees = s.r.bytes();
                s.r.drop_snap_trees();
                let t = Instant::now();
                let found = |r: Result<_, _>| assert_eq!(r, Ok(SnapResult::Found));
                found(s.r.snap(0, k, a.0, a.1, f64::INFINITY));
                found(s.r.snap(1, k, b.0, b.1, f64::INFINITY));
                let cold = t.elapsed();
                let rebuilt = s.r.trees_built - built;
                let best = |f: &mut dyn FnMut()| {
                    (0..5)
                        .map(|_| {
                            let t = Instant::now();
                            f();
                            t.elapsed()
                        })
                        .min()
                        .unwrap()
                };
                let snaps = best(&mut || {
                    found(s.r.snap(0, k, a.0, a.1, f64::INFINITY));
                    found(s.r.snap(1, k, b.0, b.1, f64::INFINITY));
                });
                let route = best(&mut || assert!(s.r.route(k, true).is_ok()));
                let cost_only = best(&mut || assert!(s.r.route(k, false).is_ok()));
                let us = |d: Duration| d.as_secs_f64() * 1e6;
                println!(
                    "T {name} {what}: {built} snapping trees built ({:.1} MB runtime); first snaps {:.0} µs ({rebuilt} trees); warm snap+snap {:.0} µs; route {:.0} µs, unpack {:.0} µs",
                    with_trees as f64 / 1e6,
                    us(cold),
                    us(snaps),
                    us(route),
                    us(route.saturating_sub(cost_only))
                );
            }
        }
    }
}

fn main() {
    cch_build::single_arena();
    let args: Vec<String> = std::env::args().skip(1).collect();
    match args.first().map(String::as_str) {
        Some("build") if args.len() >= 3 => cmd_build(&args[1], &args[2], &opts(&args[3..])),
        Some("check") if args.len() >= 3 => cmd_check(&args[1], &args[2], &opts(&args[3..])),
        Some("stats") if args.len() == 2 => cmd_stats(&args[1]),
        Some("filter") if args.len() == 4 => cmd_filter(&args[1], &args[2], &args[3]),
        Some("cells") if args.len() >= 3 => cmd_cells(&args[1], &args[2], &opts(&args[3..])),
        Some("cell-split") if args.len() >= 3 => {
            cmd_cell_split(&args[1], &args[2], &opts(&args[3..]))
        }
        Some("regroup") if args.len() >= 3 => cmd_regroup(&args[1], &args[2], &opts(&args[3..])),
        Some("perfect") if args.len() >= 3 => cmd_perfect(&args[1], &args[2], &opts(&args[3..])),
        Some("cell-fetch") if args.len() >= 2 => cmd_cell_fetch(&args[1], &opts(&args[2..])),
        Some("cell-curve") if args.len() >= 2 => cmd_cell_curve(&args[1], &opts(&args[2..])),
        Some("bench-cells") if args.len() >= 2 => cmd_bench_cells(&args[1], &opts(&args[2..])),
        Some("custom") if args.len() >= 3 => cmd_custom(&args[1], &args[2], &opts(&args[3..])),
        Some("route") if args.len() >= 3 => cmd_route(&args[1], &args[2], &opts(&args[3..])),
        Some("cell-route") if args.len() >= 3 => {
            cmd_cell_route(&args[1], &args[2], &opts(&args[3..]))
        }
        Some("queries") if args.len() >= 2 => cmd_queries(&args[1], &opts(&args[2..])),
        Some("part-sizes") if args.len() >= 2 => cmd_part_sizes(&args[1], &opts(&args[2..])),
        Some("bench-pack") if args.len() >= 2 => cmd_bench_pack(&args[1], &opts(&args[2..])),
        _ => usage(),
    }
}
