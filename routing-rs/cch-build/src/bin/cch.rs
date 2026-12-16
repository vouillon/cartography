//! `cch`: build a CCH from a graph file, and check it against Dijkstra.
//!
//! ```text
//! cch build GRAPH OUT.cch [--open P1,P2] [--legacy 1] [--leaf N] [--cutter if|fc] [--dirs K]
//!           [--reduce 0|1] [--balance B] [--init F] [--threads T] [--fraction F]
//!     order (FlowCutter on the reduced graph by default; --legacy 1: the M7
//!     inertial flow) + contract, write the topology, print stats; with
//!     --open, the topology of the arcs open to one of those profiles (a
//!     profile group), on the vertices of those arcs only
//! cch custom GRAPH CCH [--metric NAME]... [--runs R] [--threads T]
//!     customisation timings (T > 1: parallel over separator subtrees)
//! cch filter GRAPH P1,P2 OUT.graph
//!     the subgraph of the arcs open to some of these profiles, on their vertices
//! cch regroup OLD.routing OUT.routing [--groups SPEC] [--threads T] ...
//!     a routing pack (format 1 or 3) rewritten in format 3 with one topology
//!     per profile group: SPEC is `;`-separated groups of `,`-separated
//!     profiles, `length` naming the group of the length metric (default
//!     `car;bicycle,foot,length`)
//! cch cells PACK.routing OUT [--max N] [--max-bytes B] [--cells N] [--boxes N] [--hybrid 0|1]
//!         [--share-min B] [--estimate format5|phase1] [--est-* X]
//!     the pack in cells (OUT.rcells, OUT.rchunks), cells of at most N vertices
//! cch cell-curve PACK.routing --max-bytes B1,B2,... [--max N]
//!     figures of the cut for several cell sizes (bytes, gzip, boundaries)
//! cch bench-cells OUT [--runs R] [--queries N] [--reps R] [--cells N] [--permille P] [--only-t 1]
//!     the cell runtime: loads, customisation (all, one cell + T, T), routes, memory
//! cch check GRAPH CCH [--metric NAME]... [--pairs N] [--seed S] [--runs R]
//!     customise for each metric (default: every edge attribute), run N
//!     random queries with unpacking, compare with Dijkstra, print timings
//! cch stats CCH
//! cch route PACK QUERIES [--polyline 0|1|2] [--fields all]
//!     the reference of the browser tests: for each line `metric x0 y0 x1 y1
//!     max_dist` of QUERIES (frame coordinates, f64 as printed by
//!     JavaScript), snaps both points and routes through the runtime's
//!     export table (the code of the wasm module, natively); prints one line
//!     per query (see `cmd_route`), and the polyline after it if asked
//! cch cell-route PREFIX QUERIES [--polyline 0|1|2] [--fields all] [--hybrid 0|1] [--budget MB]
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
        "usage: cch build GRAPH OUT.cch [--open P1,P2] [--legacy 1] [--leaf N] [--cutter if|fc] [--dirs K] [--reduce 0|1] [--balance B] [--init F] [--threads T]\n       cch custom GRAPH CCH [--metric NAME]... [--runs R] [--threads T]\n       cch filter GRAPH P1,P2 OUT.graph\n       cch regroup OLD.routing OUT.routing [--groups SPEC] [--threads T]\n       cch cells PACK OUT [--max N] [--max-bytes B] [--cells N] [--boxes N] [--hybrid 0|1] [--share-min B] [--estimate format5|phase1] [--est-* X]\n       cch cell-curve PACK --max-bytes B1,B2 [--max N] [--boxes N]\n       cch cell-fetch PREFIX [--gap B] [--short LON0,LAT0,LON1,LAT1] [--long ...] [--modes M1,M2] [--profiles P1,P2]\n       cch bench-cells OUT [--runs R] [--queries N] [--reps R] [--cells N] [--permille P] [--only-t 1]\n       cch perfect GRAPH CCH --metric NAME... [--pairs N] [--runs R]\n       cch check GRAPH CCH [--metric NAME]... [--pairs N] [--seed S] [--runs R]\n       cch stats CCH\n       cch route PACK QUERIES [--polyline 0|1|2] [--fields all]\n       cch cell-route PREFIX QUERIES [--polyline 0|1|2] [--fields all] [--hybrid 0|1] [--budget MB]\n       cch queries PACK [--per-metric N] [--metrics K1,K2] [--seed S]\n       cch bench-pack PACK [--queries N] [--runs R] [--seed S]",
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
fn order_config(o: &[(String, String)]) -> OrderConfig {
    let base = if num(o, "legacy", 0u32) == 1 {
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
        reduce: num(o, "reduce", base.reduce as u32) == 1,
        min_balance: num(o, "balance", base.min_balance),
        init_fraction: num(o, "init", base.init_fraction),
        threads: num(o, "threads", base.threads),
    }
}

/// A large input file, mapped rather than read.
fn map(path: &str) -> cch_build::Mapped {
    cch_build::Mapped::open(path).unwrap_or_else(|e| die(&format!("{path}: {e}")))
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
    let (cch, t) = cch_build::group::build_group(&g, &open, &cfg).unwrap_or_else(|e| die(&e));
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

/// The options of the cut: `--max N` (most vertices of a cell, default no
/// limit), `--max-bytes B` (most bytes of a cell with its geometry) or
/// `--cells N` (a group's bytes over N, when larger; defaults:
/// [`cch_build::cells::CutOptions`]'s), `--boxes N` (boxes per cell for
/// snapping), `--hybrid 0|1`, `--share-min B` (geometry chunks shared with
/// an earlier group copied below B bytes), the byte estimate's coefficients
/// (`--est-vertex`, `--est-arc`, `--est-edge`, `--est-profile`,
/// `--est-geom-edge`, `--est-geom-point`, `--est-geom-seg`: bytes per unit;
/// `--estimate format5` or `phase1`: format 5's, format 6's before its
/// phase 2).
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
        hybrid: num(o, "hybrid", 1u32) == 1,
        boxes: num(o, "boxes", d.boxes),
        share_min: num(o, "share-min", d.share_min),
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

/// Cuts a routing pack into cells (format 6): writes OUT.rcells (manifest)
/// and OUT.rchunks; see [`cut_options`].
fn cmd_cells(pack_path: &str, out: &str, o: &[(String, String)]) {
    let bytes = map(pack_path);
    let pack = cch_build::cch::pack::Pack::from_bytes(&bytes)
        .unwrap_or_else(|e| die(&format!("{pack_path}: {e}")));
    cch_build::memtrace("pack");
    let t = Instant::now();
    let (m, c) = (format!("{out}.rcells"), format!("{out}.rchunks"));
    // The chunks are written as they are made.
    let (manifest, stats) = std::fs::File::create(&c)
        .and_then(|f| {
            let mut w = std::io::BufWriter::new(f);
            let r = cch_build::cells::split_into(&pack, &cut_options(o), &mut w)?;
            std::io::Write::flush(&mut w)?;
            Ok(r)
        })
        .unwrap_or_else(|e| die(&format!("{c}: {e}")));
    cch_build::memtrace("split");
    let dt = t.elapsed();
    std::fs::write(&m, &manifest).unwrap_or_else(|e| die(&format!("{m}: {e}")));
    let chunks = std::fs::metadata(&c).map(|x| x.len()).unwrap_or(0);
    println!(
        "cut in {}; wrote {m} ({} bytes) and {c} ({chunks} bytes)",
        ms(dt),
        manifest.len()
    );
    print_cell_stats(&stats);
}

/// Parses a profile group spec: groups separated by `;`, profiles by `,`;
/// `length` names the group of the length metric (default: the last one).
/// Returns the group of each metric (profiles in pack order, then length).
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
        groups[profiles.len()] = parts.len().saturating_sub(1) as u32;
    }
    if let Some(k) = groups[..profiles.len()].iter().position(|&g| g == u32::MAX) {
        die(&format!("--groups: profile {} in no group", profiles[k]));
    }
    if (0..parts.len() as u32).any(|g| !groups[..profiles.len()].contains(&g)) {
        die("--groups: a group without a profile");
    }
    groups
}

/// Rewrites a routing pack of format 1 or 3 into format 3 with the profile
/// groups `--groups SPEC` (default `car;bicycle,foot,length`), one topology
/// built per group (`--threads T` and the other build options).
fn cmd_regroup(old: &str, out: &str, o: &[(String, String)]) {
    use cch_build::cch::flat::Container;
    use cch_build::cch::pack::{MAGIC, Parts};
    let bytes = read(old);
    let c = Container::parse(&bytes, MAGIC, 1)
        .or_else(|_| Container::parse(&bytes, MAGIC, 3))
        .unwrap_or_else(|e| die(&format!("{old}: {e}")));
    let frame = c
        .f64s("frame", Some(8))
        .unwrap_or_else(|e| die(&format!("{old}: {e}")));
    let names = std::str::from_utf8(c.u8s("profiles", None).unwrap())
        .unwrap()
        .to_string();
    let profiles: Vec<&str> = names
        .strip_suffix('\n')
        .map_or_else(Vec::new, |b| b.split('\n').collect());
    let graph_bytes = c
        .u8s("graph", None)
        .unwrap_or_else(|e| die(&format!("{old}: {e}")));
    let g = load_graph(graph_bytes, old);
    let spec = o
        .iter()
        .rev()
        .find(|(k, _)| k == "groups")
        .map_or("car;bicycle,foot,length", |(_, v)| v.as_str());
    let groups = parse_groups(spec, &profiles);
    let cfg = order_config(o);
    let ng = groups[..profiles.len()]
        .iter()
        .max()
        .map_or(0, |&g| g as usize + 1);
    let mut cchs = Vec::new();
    for gi in 0..ng {
        let names: Vec<&str> = (0..profiles.len())
            .filter(|&k| groups[k] == gi as u32)
            .map(|k| profiles[k])
            .collect();
        let t = Instant::now();
        let (cch, _) = cch_build::group::build_group(&g, if ng == 1 { &[] } else { &names }, &cfg)
            .unwrap_or_else(|e| die(&e));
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
    let arc_edge = c.u32s("arc_edge", None).unwrap();
    let shape_first = c.u32s("shape_first", None).unwrap();
    let shape_xy = c.f32s("shape_xy", None).unwrap();
    let snap_seg = c.u32s("snap_seg", None).unwrap();
    let parts = Parts {
        frame: fr,
        profiles: &profiles,
        graph: graph_bytes,
        groups: &groups,
        cchs: &cch_refs,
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
        let mut v: Vec<[usize; 6]> = gs.per_cell.clone();
        let med = |v: &mut Vec<[usize; 6]>, i: usize| -> (usize, usize, usize) {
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
        let (p0, p1, p2) = med(&mut v, 4);
        let (q0, q1, q2) = med(&mut v, 5);
        let total: usize = v.iter().map(|x| x[3]).sum();
        let n = gs.nodes;
        println!(
            "group {g} ({}): {n} vertices, {} cells; T {} vertices ({:.2}%), {} arcs, {} bytes (+ geometry {} bytes); hybrid defaults {} bytes ({:.1}% of the directions set); {} cell boxes",
            gs.metrics.join(","),
            gs.cells,
            gs.t_nodes,
            100.0 * gs.t_nodes as f64 / n.max(1) as f64,
            gs.t_arcs,
            gs.t_bytes,
            gs.t_geom_bytes,
            gs.ext_bytes,
            100.0 * gs.ext_set as f64 / gs.ext_all.max(1) as f64,
            gs.boxes
        );
        println!(
            "  cell vertices min/median/max {n0}/{n1}/{n2}; boundary {b0}/{b1}/{b2} (total {}); boundary pairs {p0}/{p1}/{p2}",
            v.iter().map(|x| x[1]).sum::<usize>()
        );
        println!(
            "  cell bytes min/median/max {y0}/{y1}/{y2}, total {total}; with its geometry chunks {q0}/{q1}/{q2}"
        );
    }
    println!(
        "geometry: {} chunks, {} bytes (stored once, but copies for later groups' T: {} bytes; shared by later groups' cells: {} bytes); manifest {} bytes",
        s.geoms, s.geom_bytes, s.geom_copy_bytes, s.geom_shared_bytes, s.manifest_bytes
    );
}

/// The cut-size curve: for each `--max` (comma-separated), the figures of
/// the cut and gzip sizes (per group: T, median and largest cell, with
/// their geometry; all).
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
        let mf = cch_build::cch::cells::Manifest::from_bytes(&cp.manifest).unwrap();
        // A part's bytes: its routing chunk and its geometry chunks.
        let part_bytes = |p: usize| -> Vec<u8> {
            let mut v = Vec::new();
            for &q in mf.geoms_of(p) {
                let (b, e) = mf.range(
                    mf.geom_chunk_of(q as usize, mf.part_group[p] as usize)
                        .unwrap(),
                );
                v.extend_from_slice(&cp.chunks[b as usize..e as usize]);
            }
            let (b, e) = mf.range(mf.part_chunk[p] as usize);
            v.extend_from_slice(&cp.chunks[b as usize..e as usize]);
            v
        };
        println!("\n--max-bytes {max}");
        print_cell_stats(&cp.stats);
        for g in 0..mf.groups() {
            let t = mf.t_part(g);
            let mut sizes: Vec<(usize, usize)> = (t + 1
                ..t + 1 + mf.group_info(g, cch_build::cch::cells::GROUP_CELLS) as usize)
                .map(|p| (part_bytes(p).len(), p))
                .collect();
            sizes.sort();
            let tb = part_bytes(t);
            if sizes.is_empty() {
                println!(
                    "gzip group {g}: T + geometry {} -> {}",
                    tb.len(),
                    gzip_len(&tb)
                );
                continue;
            }
            let (med, big) = (
                part_bytes(sizes[sizes.len() / 2].1),
                part_bytes(sizes[sizes.len() - 1].1),
            );
            println!(
                "gzip group {g} (with geometry): T {} -> {}, median cell {} -> {}, largest cell {} -> {}",
                tb.len(),
                gzip_len(&tb),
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

/// Timings and memory of the cell runtime (direct API, single thread):
/// load, customisation (all, one cell + T, T only), routes; memory with all
/// cells and with 3.
fn cmd_bench_cells(prefix: &str, o: &[(String, String)]) {
    use cch_build::cch::cellrt::{CellRouter, SnapResult};
    let runs: usize = num(o, "runs", 5).max(1);
    let queries: usize = num(o, "queries", 2000);
    let only_t = num(o, "only-t", 0u32) == 1;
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
    println!(
        "load average before: {}; peak RSS so far {} KB",
        loadavg(),
        vm_hwm_kb()
    );
    let open = || {
        let (b, l) = boxed(&manifest);
        CellRouter::new(b, l).unwrap_or_else(|e| {
            die(&format!(
                "manifest: {e} (an older cell pack: rebuild it with cch cells)"
            ))
        })
    };
    // Loads part `p` and what it needs.
    let load = |r: &mut CellRouter, p: usize| {
        for ch in r.missing(p) {
            let (b, e) = r.manifest().range(ch as usize);
            let (buf, l) = boxed(&chunks[b as usize..e as usize]);
            r.load(ch as usize, buf, l)
                .unwrap_or_else(|e| die(&format!("chunk {ch}: {e}")));
        }
    };
    let cells_of = |r: &CellRouter, g: usize| -> Vec<usize> {
        let t = r.manifest().t_part(g);
        (t + 1
            ..t + 1
                + r.manifest()
                    .group_info(g, cch_build::cch::cells::GROUP_CELLS) as usize)
            .collect()
    };
    // By decreasing arcs.
    let largest = |r: &CellRouter, g: usize| -> Vec<usize> {
        let mut by = cells_of(r, g);
        by.sort_by_key(|&p| {
            std::cmp::Reverse(r.manifest().cell_stats[4 * r.manifest().part_cell(p).unwrap() + 2])
        });
        by
    };
    if num(o, "three", 0u32) == 1 {
        // Only the skeleton of metric 0 and its three largest cells (peak RSS
        // of this case).
        let mut r = open();
        let g = r.group_of(0);
        let tp0 = r.manifest().t_part(g);
        load(&mut r, tp0);
        for &p in largest(&r, g).iter().take(3) {
            load(&mut r, p);
        }
        r.customize(0).unwrap();
        println!(
            "T + 3 largest cells, metric 0 customised: runtime {:.1} MB; peak RSS {} KB (chunks file {} MB held by the tool)",
            r.bytes() as f64 / 1e6,
            vm_hwm_kb(),
            chunks.len() / 1_000_000
        );
        return;
    }
    let mut r = open();
    r.resume_permille = num(o, "permille", r.resume_permille);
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
        let tp0 = r.manifest().t_part(g);
        load(&mut r, tp0);
        let t_load = t0.elapsed();
        let t0 = Instant::now();
        let cs = cells_of(&r, g);
        for &p in &cs {
            load(&mut r, p);
        }
        let all_load = t0.elapsed();
        println!(
            "group {g}: {} cells; load T {}, all cells {} (with geometry not loaded yet: copy, hash, checks, derived arrays, snapping trees)",
            cs.len(),
            ms(t_load),
            ms(all_load)
        );
    }
    let min = |v: &mut Vec<Duration>| {
        v.sort();
        v[0]
    };
    for k in 0..metrics {
        let g = r.group_of(k);
        let tp = r.manifest().t_part(g);
        let cs = cells_of(&r, g);
        let mut ext = [
            f64::INFINITY,
            f64::INFINITY,
            f64::NEG_INFINITY,
            f64::NEG_INFINITY,
        ];
        for &p in &cs {
            let c = r.manifest().part_cell(p).unwrap();
            let b = &r.manifest().cell_bbox[4 * c..4 * c + 4];
            if b[0] <= b[2] {
                ext = [
                    ext[0].min(b[0] as f64),
                    ext[1].min(b[1] as f64),
                    ext[2].max(b[2] as f64),
                    ext[3].max(b[3] as f64),
                ];
            }
        }
        let by = largest(&r, g);
        let big = by.first().copied().unwrap_or(tp);
        let first = Instant::now();
        r.customize(k).unwrap();
        let first = first.elapsed();
        let (mut full, mut one, mut tonly) = (Vec::new(), Vec::new(), Vec::new());
        r.incremental = false;
        for _ in 0..runs {
            for &p in &cs {
                r.forget(p, k);
            }
            r.forget(tp, k);
            let t = Instant::now();
            r.customize(k).unwrap();
            full.push(t.elapsed());
            r.forget(big, k);
            let t = Instant::now();
            r.customize(k).unwrap();
            one.push(t.elapsed());
            r.forget(tp, k);
            let t = Instant::now();
            r.customize(k).unwrap();
            tonly.push(t.elapsed());
        }
        // One more cell: each cell (up to 40, the largest first) unloaded,
        // T customised, then loaded again: the T step, full and incremental.
        // Each timing is the minimum of `reps` repetitions of the same
        // unload / customise / load / customise sequence (the noise of a
        // loaded machine is one-sided).
        let nt = r
            .manifest()
            .group_info(g, cch_build::cch::cells::GROUP_T_NODES);
        let reps: usize = num(o, "reps", 3).max(1);
        let (mut inc_t, mut full_t, mut verts, mut ratio) =
            (Vec::new(), Vec::new(), Vec::new(), Vec::new());
        let mut modes = [0usize; 4];
        let (mut un_inc, mut un_full, mut un_ratio, mut un_modes) =
            (Vec::new(), Vec::new(), Vec::new(), [0usize; 4]);
        for &p in by.iter().take(num(o, "cells", 40)) {
            let mut best = [Duration::MAX; 2];
            let mut best_un = [Duration::MAX; 2];
            for _ in 0..reps {
                for incremental in [false, true] {
                    r.incremental = incremental;
                    r.unload(r.manifest().part_chunk[p] as usize).unwrap();
                    let t = Instant::now();
                    r.customize(k).unwrap();
                    let b = &mut best_un[incremental as usize];
                    *b = (*b).min(t.elapsed());
                    if incremental {
                        un_modes[(r.last_t_mode as usize).min(3)] += 1;
                    }
                    load(&mut r, p);
                    r.customize_cells(k).unwrap();
                    let t = Instant::now();
                    r.customize_skeleton(k).unwrap();
                    let dt = t.elapsed();
                    let b = &mut best[incremental as usize];
                    *b = (*b).min(dt);
                }
            }
            verts.push(r.last_t_vertices);
            modes[(r.last_t_mode as usize).min(3)] += 1;
            full_t.push(best[0]);
            inc_t.push(best[1]);
            ratio.push(best[1].as_secs_f64() / best[0].as_secs_f64().max(1e-9));
            un_full.push(best_un[0]);
            un_inc.push(best_un[1]);
            un_ratio.push(best_un[1].as_secs_f64() / best_un[0].as_secs_f64().max(1e-9));
        }
        un_inc.sort();
        un_full.sort();
        un_ratio.sort_by(f64::total_cmp);
        r.incremental = true;
        inc_t.sort();
        full_t.sort();
        verts.sort();
        ratio.sort_by(f64::total_cmp);
        let q = |v: &[Duration], f: f64| {
            v.get(((v.len() as f64 - 1.0) * f).round() as usize)
                .copied()
                .unwrap_or_default()
        };
        let qr = |f: f64| {
            ratio
                .get(((ratio.len() as f64 - 1.0) * f).round() as usize)
                .copied()
                .unwrap_or(0.0)
        };
        let dist = |v: &[Duration]| {
            format!(
                "{}/{}/{}/{}",
                ms(q(v, 0.0)),
                ms(q(v, 0.5)),
                ms(q(v, 0.95)),
                ms(q(v, 1.0))
            )
        };
        println!(
            "metric {:<9} T after loading one cell ({} cells, all others loaded; min/median/p95/max, best of {reps}): full {}; incremental {}; \
             incremental/full per cell median {:.2} p95 {:.2} max {:.2}; modes full/decrease/recompute/resumed {:?}; T vertices recomputed median {} of {nt} (max {})",
            names[k],
            inc_t.len(),
            dist(&full_t),
            dist(&inc_t),
            qr(0.5),
            qr(0.95),
            qr(1.0),
            modes,
            verts.get(verts.len() / 2).copied().unwrap_or(0),
            verts.last().copied().unwrap_or(0)
        );
        let qu = |f: f64| {
            un_ratio
                .get(((un_ratio.len() as f64 - 1.0) * f).round() as usize)
                .copied()
                .unwrap_or(0.0)
        };
        println!(
            "metric {:<9} T after unloading one cell: full {}; incremental {}; incremental/full per cell median {:.2} p95 {:.2} max {:.2}; modes (of {reps} runs each) {:?}",
            names[k],
            dist(&un_full),
            dist(&un_inc),
            qu(0.5),
            qu(0.95),
            qu(1.0),
            un_modes
        );
        if only_t {
            continue;
        }
        // Routes: random points in the cells' extent.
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
        // The same snaps alone (the snapping trees are built by now).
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
        let big_arcs = r
            .manifest()
            .part_cell(big)
            .map_or(0, |c| r.manifest().cell_stats[4 * c + 2]);
        println!(
            "metric {:<9} customise: first {} (allocates), all cells + T {}, largest cell ({} arcs) + T {}, T only {} (T in full); snap+snap+route {:.1} µs ({found} routes of {queries}), of which snap+snap {:.1} µs",
            names[k],
            ms(first),
            ms(min(&mut full)),
            big_arcs,
            ms(min(&mut one)),
            ms(min(&mut tonly)),
            best.as_secs_f64() * 1e6 / queries as f64,
            best_snaps.as_secs_f64() * 1e6 / queries as f64
        );
    }
    println!(
        "runtime bytes with all cells and every metric customised: {:.1} MB; peak RSS {} KB",
        r.bytes() as f64 / 1e6,
        vm_hwm_kb()
    );
    drop(r);
    if only_t {
        return;
    }
    // Per group: T and the three largest cells, its first metric.
    for g in 0..cch_build::cch::cells::Manifest::from_bytes(&manifest)
        .unwrap()
        .groups()
    {
        let mut r = open();
        let tp0 = r.manifest().t_part(g);
        load(&mut r, tp0);
        for &p in largest(&r, g).iter().take(3) {
            load(&mut r, p);
        }
        let k = (0..metrics).find(|&k| r.group_of(k) == g).unwrap();
        r.customize(k).unwrap();
        println!(
            "runtime bytes with T + 3 largest cells of group {g}, metric {} customised: {:.1} MB",
            names[k],
            r.bytes() as f64 / 1e6
        );
    }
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
    let names: Vec<String> = o
        .iter()
        .filter(|(k, _)| k == "metric")
        .map(|(_, v)| v.clone())
        .collect();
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
    use cch_build::cch::cells::{Cell, Manifest, Skeleton, defaults_from_bytes};
    let manifest = read(&format!("{prefix}.rcells"));
    let chunks = map(&format!("{prefix}.rchunks"));
    let mf = Manifest::from_bytes(&manifest).unwrap_or_else(|e| die(&format!("{e}")));
    let chunk = |c: usize| {
        let (b, e) = mf.range(c);
        &chunks[b as usize..e as usize]
    };
    let bp = |v: &[u32]| {
        let mut s = Vec::new();
        bp32::encode(v, &mut s);
        s.len()
    };
    // 0-1-2-4 StreamVByte: 2 control bits per value, 0, 1, 2 or 4 data bytes.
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
    // Head deltas: per vertex x (local id), its heads h1 < h2 ...: h - prev - 1,
    // prev from x.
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
        rank4: usize,
        rank_bp: usize,
        bnd4: usize,
        bnd_bp: usize,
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
            // Stored as w + 1 (0: closed).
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
        if a.rank4 > 0 {
            println!(
                "  rank {:.3} MB -> BP32 deltas {:.3} MB; boundary {:.3} MB -> BP32 deltas {:.3} MB",
                mb(a.rank4),
                mb(a.rank_bp),
                mb(a.bnd4),
                mb(a.bnd_bp)
            );
        }
    };
    for g in 0..mf.groups() {
        let tp = mf.t_part(g);
        let tb = chunk(mf.part_chunk[tp] as usize);
        let t = Skeleton::from_bytes(tb, g, &mf).unwrap_or_else(|e| die(&format!("T {g}: {e}")));
        let mut a = Acc::default();
        let (d, deg) = deltas(&t.up_first_out, &t.up_head);
        a.verts = t.node_count();
        a.arcs = t.up_head.len();
        a.head4 = 4 * a.arcs;
        a.head_svb = svb(&d);
        a.head_bp = bp(&d);
        a.delta1 = d.iter().filter(|&&x| x == 0).count();
        a.first4 = 4 * t.up_first_out.len();
        a.deg_bp = bp(&deg);
        a.rank4 = 4 * t.rank.len();
        let rd: Vec<u32> = t
            .rank
            .iter()
            .scan(0u32, |p, &r| {
                let x = r - *p;
                *p = r + 1;
                Some(x)
            })
            .collect();
        a.rank_bp = bp(&rd);
        a.bnd4 = 4 * (t.boundary.len() + t.boundary_first.len());
        let mut bd = Vec::new();
        let mut bdeg = Vec::new();
        for c in 0..t.boundary_first.len() - 1 {
            let b = t.boundary_of(c);
            bdeg.push(b.len() as u32);
            let mut prev = 0u32;
            for &v in b {
                bd.push(v - prev);
                prev = v + 1;
            }
        }
        a.bnd_bp = bp(&bd) + bp(&bdeg);
        edges_acc(&mut a, &t.edges);
        print(&format!("group {g} T ({} bytes)", tb.len()), &a);
        // Defaults of the group's metrics.
        for k in (0..mf.metrics()).filter(|&k| mf.metric_group[k] as usize == g) {
            let Some(c) = mf.defaults_of(k) else { continue };
            let ext = defaults_from_bytes(chunk(c), k, &mf, &t).unwrap();
            let (mut n, mut ovf) = (0usize, 0usize);
            let (mut w, mut mid, mut mid_cell) = (Vec::new(), Vec::new(), Vec::new());
            for x in 0..t.node_count() {
                for i in t.up_first_out[x] as usize..t.up_first_out[x + 1] as usize {
                    for d in 0..2 {
                        let m = ext[4 * i + 2 + d];
                        if m != INVALID {
                            n += 1;
                            let wt = ext[4 * i + d];
                            ovf += (wt >= 0xFFFE) as usize;
                            w.push(wt);
                            mid.push(t.rank[x] - m);
                            mid_cell.push(mf.cell_of_rank(g, m).map_or(0, |c| c as u32));
                        }
                    }
                }
            }
            let lebs: usize = mid
                .iter()
                .map(|&x| (32 - x.leading_zeros()).div_ceil(7).max(1) as usize)
                .sum();
            println!(
                "  defaults of metric {k}: {} bytes, {n} directions set; w -> u16 {:.3} MB + {ovf} overflows ({:.3}%), BP32 {:.3} MB; mid (rank of the tail minus it) BP32 {:.3} MB, LEB128 {:.3} MB, SVB {:.3} MB; set {:.3} MB",
                chunk(c).len(),
                2.0 * n as f64 / 1e6,
                100.0 * ovf as f64 / n.max(1) as f64,
                bp(&w) as f64 / 1e6,
                bp(&mid) as f64 / 1e6,
                lebs as f64 / 1e6,
                svb(&mid) as f64 / 1e6,
                (2 * t.up_head.len()).div_ceil(8) as f64 / 1e6
            );
            let _ = mid_cell;
        }
        // Cells.
        let mut a = Acc::default();
        let first = mf.group_info(g, cch_build::cch::cells::GROUP_FIRST_CELL) as usize;
        for c in first..first + mf.group_info(g, cch_build::cch::cells::GROUP_CELLS) as usize {
            let cb = chunk(mf.part_chunk[mf.cell_part(c)] as usize);
            let cell = Cell::from_bytes(cb, c, &mf, &t).unwrap();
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
        print(&format!("group {g} cells"), &a);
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
    }
    out.push('\n');
    let poly = if r == OK { poly } else { &[] };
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
        let f: Vec<f64> = line
            .split_whitespace()
            .map(|w| {
                w.parse()
                    .unwrap_or_else(|_| die(&format!("{path}:{}: bad number {w}", i + 1)))
            })
            .collect();
        if f.len() != 6 {
            die(&format!(
                "{path}:{}: expected metric x0 y0 x1 y1 max_dist",
                i + 1
            ));
        }
        qs.push((f[0] as u32, [f[1], f[2], f[3], f[4], f[5]]));
    }
    qs
}

/// One output line per query:
/// `snap0 snap1 route cost length_dm points arcs kind edge0 seg0 edge1 seg1 x0 y0 x1 y1`
/// (statuses as in `cch::ffi`; route fields 0 unless both snaps were found;
/// the snapped points last, shortest round-trip `f64`); with `--fields all`,
/// then per slot `found t dist frac` (every snap field the cell runtime
/// must give back). Then with `--polyline 1` a line `P x y x y ...` (the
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
fn cmd_cell_route(prefix: &str, queries: &str, o: &[(String, String)]) {
    use cch_build::cch::cells::Manifest;
    use cch_build::cch::ffi::*;
    use cch_build::runtime::Runtime;
    let polyline = num(o, "polyline", 0u32);
    let all_fields = o.iter().any(|(k, v)| k == "fields" && v == "all");
    let hybrid = num(o, "hybrid", 1u32) == 1;
    let budget = num(o, "budget", 2000.0f64) * 1e6;
    let manifest = read(&format!("{prefix}.rcells"));
    let chunks = map(&format!("{prefix}.rchunks"));
    let mf = Manifest::from_bytes(&manifest).unwrap_or_else(|e| {
        die(&format!(
            "{prefix}.rcells: {e} (an older cell pack: rebuild it with cch cells)"
        ))
    });
    let qs = parse_queries(queries);
    let used: std::collections::BTreeSet<u32> = qs.iter().map(|q| q.0).collect();
    let chunk = |c: usize| {
        let (b, e) = mf.range(c);
        &chunks[b as usize..e as usize]
    };
    let t0 = Instant::now();
    let (mut loads, mut opens, mut routes, mut snapped) = (0usize, 0usize, 0usize, 0usize);
    let load = |rt: &mut Runtime, loaded: &mut Vec<bool>, c: usize, loads: &mut usize| {
        if !loaded[c] {
            let st = rt.load(c as u32, chunk(c));
            if st != OK {
                die(&format!("load of chunk {c}: status {st}"));
            }
            loaded[c] = true;
            *loads += 1;
        }
    };
    let load_part = |rt: &mut Runtime, loaded: &mut Vec<bool>, p: usize, loads: &mut usize| {
        for &q in mf.geoms_of(p) {
            let c = mf
                .geom_chunk_of(q as usize, mf.part_group[p] as usize)
                .expect("a copy for the group");
            load(rt, loaded, c, loads);
        }
        load(rt, loaded, mf.part_chunk[p] as usize, loads);
    };
    // A fresh runtime with the skeletons and defaults of the queries' metrics
    // (every part in strict mode), customised.
    let open = |loads: &mut usize| -> (Runtime, Vec<bool>) {
        let mut rt =
            Runtime::open_cells(&manifest).unwrap_or_else(|c| die(&format!("rt_cells_open: {c}")));
        let mut loaded = vec![false; mf.chunks()];
        if hybrid {
            if rt.hybrid(true) != OK {
                die("the cell pack has no defaults (hybrid mode)");
            }
            for &k in &used {
                load_part(
                    &mut rt,
                    &mut loaded,
                    mf.t_part(mf.metric_group[k as usize] as usize),
                    loads,
                );
                if let Some(c) = mf.defaults_of(k as usize) {
                    load(&mut rt, &mut loaded, c, loads);
                }
            }
        } else {
            for p in 0..mf.parts() {
                if used
                    .iter()
                    .any(|&k| mf.metric_group[k as usize] == mf.part_group[p])
                {
                    load_part(&mut rt, &mut loaded, p, loads);
                }
            }
        }
        for &k in &used {
            if rt.customize(k) != OK {
                die("customisation failed");
            }
        }
        (rt, loaded)
    };
    let (mut rt, mut loaded) = open(&mut loads);
    opens += 1;
    let mut out = String::new();
    for (k, f) in qs {
        if rt.out()[OUT_BYTES] > budget {
            drop(rt);
            (rt, loaded) = open(&mut loads);
            opens += 1;
        }
        if rt.customize(k) != OK {
            die("customisation failed");
        }
        let fetch = |rt: &mut Runtime, loaded: &mut Vec<bool>, loads: &mut usize| {
            let c = rt.out()[OUT_NEED_CELL];
            let mut all = rt.needed();
            if all.is_empty() && c >= 0.0 {
                all.push(c as u32);
            }
            if all.is_empty() {
                die("NEEDS_CELL without a cell");
            }
            for &c in &all {
                load_part(rt, loaded, mf.cell_part(c as usize), loads);
            }
            if rt.customize(k) != OK {
                die("customisation failed");
            }
        };
        let (mut s0, mut s1, mut r);
        loop {
            s0 = rt.snap(0, k, f[0], f[1], f[4]);
            if s0 == NEEDS_CELL {
                fetch(&mut rt, &mut loaded, &mut loads);
                continue;
            }
            s1 = rt.snap(1, k, f[2], f[3], f[4]);
            if s1 == NEEDS_CELL {
                fetch(&mut rt, &mut loaded, &mut loads);
                continue;
            }
            r = if s0 == OK && s1 == OK {
                rt.route(k)
            } else {
                ERR_NO_SNAP
            };
            if r == NEEDS_CELL {
                fetch(&mut rt, &mut loaded, &mut loads);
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
    }
    print!("{out}");
    eprintln!(
        "cell-route {prefix}: {} queries, {snapped} snaps found, {routes} routes; {loads} chunks loaded, runtime opened {opens} times (budget {:.0} MB); {:.1} s",
        out.lines().filter(|l| !l.starts_with(['P', 'H'])).count(),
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
    for p in pack.shape_xy.as_chunks::<2>().0 {
        ext = [
            ext[0].min(p[0] as f64),
            ext[1].min(p[1] as f64),
            ext[2].max(p[0] as f64),
            ext[3].max(p[1] as f64),
        ];
    }
    let mut rng = Rng::new(seed);
    let pt = |rng: &mut Rng| {
        let u = |r: &mut Rng| r.below_u32(1 << 20) as f64 / (1 << 20) as f64;
        if rng.below_u32(2) == 0 {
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
    for p in pack.shape_xy.as_chunks::<2>().0 {
        ext = [
            ext[0].min(p[0] as f64),
            ext[1].min(p[1] as f64),
            ext[2].max(p[0] as f64),
            ext[3].max(p[1] as f64),
        ];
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
                pack.edge_arcs[e]
                    .iter()
                    .any(|&a| a != cch_build::cch::INVALID && w[a as usize] != INF)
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
/// to compare with `cch route`.
fn cmd_cell_fetch(prefix: &str, o: &[(String, String)]) {
    use cch_build::cch::cellrt::SnapResult;
    use cch_build::fetchsim::{Cause, Sim, project};
    let manifest = read(&format!("{prefix}.rcells"));
    let chunks = map(&format!("{prefix}.rchunks"));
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
    // Luxembourg's cases of web/test/route.sh.
    let short = quad("short", [6.1265, 49.6095, 6.1345, 49.6130]);
    let long = quad("long", [5.98, 49.495, 6.16, 50.11]);
    let modes = opt_str("modes").unwrap_or_else(|| "short-strict,long-hybrid".into());
    let modes = if modes == "all" {
        "short-strict,short-hybrid,long-strict,long-hybrid".to_string()
    } else {
        modes
    };
    let cases: Vec<(bool, [f64; 4], &str)> = modes
        .split(',')
        .map(|m| match m {
            "short-strict" => (false, short, "short strict"),
            "short-hybrid" => (true, short, "short hybrid"),
            "long-strict" => (false, long, "long strict"),
            "long-hybrid" => (true, long, "long hybrid"),
            _ => die("bad --modes (short-strict, short-hybrid, long-strict, long-hybrid, all)"),
        })
        .collect();
    let kb = |b: u64| format!("{:.0} kB", b as f64 / 1e3);
    if let Err(e) = cch_build::cch::cells::Manifest::from_bytes(&manifest) {
        die(&format!(
            "{prefix}.rcells: {e} (an older cell pack: rebuild it with cch cells)"
        ));
    }
    println!(
        "{prefix}: chunks {}, manifest {}, gap {gap} bytes",
        kb(chunks.len() as u64),
        kb(manifest.len() as u64)
    );
    let profiles: Vec<String> = Sim::new(&manifest, &chunks, gap)
        .r
        .manifest()
        .profiles
        .iter()
        .map(|s| s.to_string())
        .collect();
    let only: Option<Vec<String>> =
        opt_str("profiles").map(|v| v.split(',').map(str::to_string).collect());
    for (k, name) in profiles.iter().enumerate() {
        if only.as_ref().is_some_and(|l| !l.contains(name)) {
            continue;
        }
        for &(hybrid, q, what) in &cases {
            let mut s = Sim::new(&manifest, &chunks, gap);
            s.r.set_hybrid(hybrid).unwrap();
            s.start(k);
            let (b0, r0, c0, m0) = (s.bytes, s.requests, s.custom_s, s.r.bytes());
            let k0 = s.by_kind;
            let a = project(s.r.manifest(), q[0], q[1]);
            let b = project(s.r.manifest(), q[2], q[3]);
            let g = s.r.group_of(k);
            let first =
                s.r.manifest()
                    .group_info(g, cch_build::cch::cells::GROUP_FIRST_CELL)
                    as usize;
            let ncells =
                s.r.manifest()
                    .group_info(g, cch_build::cch::cells::GROUP_CELLS) as usize;
            let path = s.route(k, a, b);
            let cells_of = |c: Cause| -> usize {
                (first..first + ncells)
                    .filter(|&i| s.cause[i] == Some(c))
                    .count()
            };
            let fetched: Vec<usize> = (first..first + ncells)
                .filter(|&i| s.cause[i].is_some())
                .collect();
            let needed = path.as_ref().map_or(0, |parts| {
                parts
                    .iter()
                    .filter(|&&p| s.r.manifest().part_cell(p as usize).is_some())
                    .count()
            });
            println!(
                "{name:<8} {what:<13}: start {} in {r0} req, T customised in {:.1} ms, runtime {:.1} MB; route +{} in {} req; {} of {ncells} cells fetched (snap {}, box {}, unpack {}), path in {needed} cells; customisation {:.1} ms; runtime peak {:.1} MB",
                kb(b0),
                1e3 * c0,
                m0 as f64 / 1e6,
                kb(s.bytes - b0),
                s.requests - r0,
                fetched.len(),
                cells_of(Cause::Snap),
                cells_of(Cause::Box),
                cells_of(Cause::Unpack),
                1e3 * (s.custom_s - c0),
                s.peak_bytes as f64 / 1e6
            );
            let kd: Vec<String> = (0..5).map(|i| kb(s.by_kind[i] - k0[i])).collect();
            let ks: Vec<String> = (0..4).map(|i| kb(k0[i])).collect();
            println!(
                "B {name} {what}: start geometry {}, T {}; route geometry {}, T {}, cells {}, defaults {}, gaps {}",
                ks[0], ks[1], kd[0], kd[1], kd[2], kd[3], kd[4]
            );
            match s.last {
                Some([c, l, p, n]) if path.is_some() => {
                    println!("R {name} {what}: cost {c} length_dm {l} points {p} arcs {n}")
                }
                _ => println!("R {name} {what}: no route"),
            }
            // With what the route needed loaded: the snaps again after
            // dropping the snapping trees (they build the trees they reach),
            // then warm (best of 5), and the route with and without its
            // unpacking (polyline included).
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
                    "T {name} {what}: {built} snapping trees built ({:.1} MB of runtime with them); first snaps {:.0} µs ({rebuilt} trees built); warm snap+snap {:.0} µs; route {:.0} µs, of which unpacking {:.0} µs",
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
