//! Exact two-level nested dissection for large (country/planet-scale) graphs.
//!
//! Instead of running 4-direction FlowCutter on the entire 300M-node graph at
//! depth 0 (which peaks at ~85–95 GB RAM and saturates only 4 threads), this
//! module:
//!
//! 1. **Coarsens** any part larger than `cfg.region_size` into ~16K–32K
//!    spatially compact, connected supernodes (adaptive KD-tree + per-leaf
//!    connected components).
//! 2. Runs **weighted coarse FlowCutter** across all `cfg.directions` inertial
//!    directions on the tiny coarse graph (~10–30 ms).
//! 3. **Refines** each coarse cut on a narrow $h$-hop fine boundary strip
//!    using exact unit-node-capacity min-cut ([`FlowCutter::min_node_cut`]),
//!    producing a razor-thin exact fine vertex separator (identical quality to
//!    full-graph FlowCutter at ~5–10% of the memory and time), and picks the
//!    direction with the best exact fine expansion.
//! 4. Recurses until every leaf region has at most `cfg.region_size` nodes,
//!    forming a top-level separator tree whose leaf regions are strictly
//!    vertex-disjoint with zero inter-region edges.
//! 5. Runs the existing [`crate::order::nested_dissection`] independently on
//!    each leaf region with bounded concurrency (keeping peak RSS strictly
//!    bounded while saturating all cores across regions), then stitches the
//!    regional orders and [`SeparatorTree`]s under the top-level separators.
//!
//! The output is a standard, mathematically exact [`NestedDissection`] — one
//! unified global CCH preserving all cross-regional/cross-continental shortest
//! paths with zero approximation, and 100% deterministic across any thread
//! count.

use crate::cutter::{FlowCutter, LocalGraph};
use crate::order::{NestedDissection, OrderConfig, nested_dissection};
use crate::undirected::SymGraph;
use cch::{INVALID, SeparatorTree};
use std::borrow::Cow;
use std::sync::atomic::{AtomicU32, AtomicUsize, Ordering as AtomicOrdering};

/// A coarse weighted undirected graph whose supernodes partition a fine vertex
/// subset `verts`, with every supernode connected in the induced fine graph.
struct CoarseGraph {
    nc: usize,
    /// Number of fine vertices in each supernode.
    weight: Vec<u32>,
    /// Mean projected coordinates of each supernode.
    x: Vec<f64>,
    y: Vec<f64>,
    /// CSR of fine vertices belonging to each supernode (global ids, ascending
    /// within each supernode).
    first_member: Vec<u32>,
    members: Vec<u32>,
    /// Symmetric coarse adjacency CSR (sorted by head).
    first_out: Vec<u32>,
    head: Vec<u32>,
    /// Exact count of fine edges crossing between the two supernodes.
    edge_weight: Vec<u32>,
    /// Reverse arc index for each arc in `head`.
    twin: Vec<u32>,
}

impl CoarseGraph {
    #[inline]
    fn members_of(&self, s: usize) -> &[u32] {
        &self.members[self.first_member[s] as usize..self.first_member[s + 1] as usize]
    }

    #[inline]
    fn arcs(&self, s: usize) -> std::ops::Range<usize> {
        self.first_out[s] as usize..self.first_out[s + 1] as usize
    }
}

/// Top-level separator tree above leaf regions.
enum TopNode {
    Leaf(usize), // index into leaves Vec
    Branch {
        sep: Vec<u32>,
        children: Vec<TopNode>,
    },
}

/// Computes an exact two-level nested-dissection order of `g`.
/// Caller ensures `cfg.region_size > 0 && g.node_count() > cfg.region_size`.
pub fn nested_dissection_two_level(
    g: &SymGraph,
    lon: &[i32],
    lat: &[i32],
    cfg: &OrderConfig,
) -> NestedDissection {
    let n = g.node_count();
    let threads = if cfg.threads == 0 {
        std::thread::available_parallelism().map_or(1, |p| p.get())
    } else {
        cfg.threads
    };

    // Equirectangular projection scale around mean latitude.
    let mean_lat = if n == 0 {
        0.0
    } else {
        lat.iter().map(|&l| l as f64).sum::<f64>() / n as f64
    };
    let cos_lat = (mean_lat * 1e-7).to_radians().cos().max(1e-6);

    let t_top0 = std::time::Instant::now();
    let all_verts: Vec<u32> = (0..n as u32).collect();
    // Single reusable global scratch array (4 B/node) for KD-tree cell, winning
    // cut materialization, and O(1) leaf subgraph extraction. All concurrent
    // subtrees and leaf regions are strictly vertex-disjoint with zero crossing
    // edges, so Relaxed atomic accesses are race-free and compile to plain loads/stores.
    let gscratch: Vec<AtomicU32> = (0..n).map(|_| AtomicU32::new(INVALID)).collect();
    let (top, leaves) = build_top_tree(g, lon, lat, cos_lat, all_verts, cfg, threads, &gscratch);
    let t_top = t_top0.elapsed();
    if std::env::var_os("CCH_MEMTRACE").is_some() {
        eprintln!(
            "[two_level] top_tree: {:.1} ms, {} leaves (min {}, max {})",
            t_top.as_secs_f64() * 1e3,
            leaves.len(),
            leaves.iter().map(|v| v.len()).min().unwrap_or(0),
            leaves.iter().map(|v| v.len()).max().unwrap_or(0),
        );
    }
    crate::memtrace("two_level top_tree");

    // If top-level could not split into multiple leaves, fall back to monolithic.
    if leaves.len() <= 1 && matches!(top, TopNode::Leaf(_)) {
        drop(gscratch);
        let mut mono = cfg.clone();
        mono.region_size = 0;
        mono.threads = threads;
        return nested_dissection(g, lon, lat, &mono);
    }

    // Dissect each leaf region independently with bounded concurrency so peak
    // RSS stays small while saturating all threads across regions.
    let k_leaves = leaves.len();
    // Aim for ~4 threads per active region (so all 4 FlowCutter directions run
    // in parallel inside each region) while capping concurrent regions to keep
    // peak RAM bounded.
    let conc = if threads <= 4 || k_leaves <= 1 {
        1
    } else {
        (threads / 4).clamp(1, 8).min(k_leaves)
    };
    let sub_threads = (threads / conc).max(1);
    let mut sub_cfg = cfg.clone();
    sub_cfg.region_size = 0;
    sub_cfg.threads = sub_threads;

    // Schedule largest regions first so no straggler sits at the tail.
    let mut job_order: Vec<usize> = (0..k_leaves).collect();
    job_order.sort_by(|&a, &b| {
        leaves[b]
            .len()
            .cmp(&leaves[a].len())
            .then_with(|| a.cmp(&b))
    });

    let mut leaf_results: Vec<Option<NestedDissection>> = (0..k_leaves).map(|_| None).collect();
    let results_mu = std::sync::Mutex::new(&mut leaf_results);
    let next_job = AtomicUsize::new(0);
    // Track how many regions are still in-flight or queued so tail regions
    // (when fewer than `conc` remain) scale up to use all available threads
    // instead of leaving half the machine idle.
    let active_regions = AtomicUsize::new(0);
    let gscratch_ref = &gscratch;

    std::thread::scope(|s| {
        for _ in 0..conc {
            s.spawn(|| {
                loop {
                    let idx = next_job.fetch_add(1, AtomicOrdering::Relaxed);
                    if idx >= k_leaves {
                        break;
                    }
                    let cur_active = active_regions.fetch_add(1, AtomicOrdering::AcqRel) + 1;
                    let rem_total = (k_leaves - idx).max(cur_active);
                    let eff_conc = rem_total.min(conc).max(1);
                    let mut job_cfg = sub_cfg.clone();
                    job_cfg.threads = (threads / eff_conc).max(sub_threads).min(threads);
                    let leaf_id = job_order[idx];
                    let verts = &leaves[leaf_id];
                    let nd = order_leaf_region(g, lon, lat, verts, gscratch_ref, &job_cfg);
                    active_regions.fetch_sub(1, AtomicOrdering::AcqRel);
                    results_mu.lock().unwrap()[leaf_id] = Some(nd);
                }
            });
        }
    });
    drop(gscratch);
    drop(leaves);
    crate::trim();

    let leaf_nds: Vec<NestedDissection> = leaf_results
        .into_iter()
        .map(|o| o.expect("leaf ordered"))
        .collect();
    stitch_top_tree(&top, &leaf_nds, n)
}

/// Extracts the induced subgraph of `verts` (ascending global ids) in O(|verts| + |E|),
/// runs monolithic [`nested_dissection`], and remaps `order` back to global ids.
fn order_leaf_region(
    g: &SymGraph,
    lon: &[i32],
    lat: &[i32],
    verts: &[u32],
    gscratch: &[AtomicU32],
    sub_cfg: &OrderConfig,
) -> NestedDissection {
    let m = verts.len();
    if m == 0 {
        return NestedDissection {
            order: Vec::new(),
            tree: SeparatorTree::default(),
        };
    }
    for (i, &u) in verts.iter().enumerate() {
        gscratch[u as usize].store(i as u32, AtomicOrdering::Relaxed);
    }
    let mut first_out = Vec::with_capacity(m + 1);
    first_out.push(0u32);
    let mut adj = Vec::with_capacity(m * 3);
    for &u in verts {
        for &v in g.neighbors(u) {
            let lv = gscratch[v as usize].load(AtomicOrdering::Relaxed);
            if lv != INVALID {
                adj.push(lv);
            }
        }
        first_out.push(adj.len() as u32);
    }
    for &u in verts {
        gscratch[u as usize].store(INVALID, AtomicOrdering::Relaxed);
    }
    let sym = SymGraph { first_out, adj };
    let sub_lon: Vec<i32> = verts.iter().map(|&u| lon[u as usize]).collect();
    let sub_lat: Vec<i32> = verts.iter().map(|&u| lat[u as usize]).collect();
    let mut nd = nested_dissection(&sym, &sub_lon, &sub_lat, sub_cfg);
    drop(sym);
    drop(sub_lon);
    drop(sub_lat);
    for u in &mut nd.order {
        *u = verts[*u as usize];
    }
    nd
}

fn offset_top_node(node: &mut TopNode, off: usize) {
    if off == 0 {
        return;
    }
    match node {
        TopNode::Leaf(id) => *id += off,
        TopNode::Branch { children, .. } => {
            for ch in children {
                offset_top_node(ch, off);
            }
        }
    }
}

/// Recursively builds the top-level separator tree until every leaf has at most
/// `cfg.region_size` vertices, recursing in parallel across vertex-disjoint
/// child subtrees and disconnected components while preserving deterministic
/// leaf numbering.
#[allow(clippy::too_many_arguments)]
fn build_top_tree(
    g: &SymGraph,
    lon: &[i32],
    lat: &[i32],
    cos_lat: f64,
    verts: Vec<u32>,
    cfg: &OrderConfig,
    threads: usize,
    gscratch: &[AtomicU32],
) -> (TopNode, Vec<Vec<u32>>) {
    if verts.len() <= cfg.region_size {
        return (TopNode::Leaf(0), vec![verts]);
    }

    let t_c0 = std::time::Instant::now();
    let target_supernodes = (verts.len() / 256).clamp(512, 12_288);
    let cg = coarsen_subset(
        g,
        lon,
        lat,
        cos_lat,
        &verts,
        target_supernodes,
        threads,
        gscratch,
    );
    let t_c1 = std::time::Instant::now();

    // Check connected components of the coarse graph (exact components of the
    // fine induced subgraph because every supernode is connected).
    let comps = coarse_components(&cg);
    if comps.len() > 1 {
        // Extract all component vertex lists and drop `cg` + `comps` before
        // recursing on large continents so peak top-tree RAM stays bounded.
        enum PendingComp {
            Leaf(Vec<u32>),
            Large(Vec<u32>),
        }
        let mut pending = Vec::new();
        let mut packed: Vec<u32> = Vec::new();
        for comp in comps {
            let mut cverts: Vec<u32> = Vec::new();
            for &s in &comp {
                cverts.extend_from_slice(cg.members_of(s as usize));
            }
            cverts.sort_unstable();
            if cverts.len() > cfg.region_size {
                if !packed.is_empty() {
                    packed.sort_unstable();
                    pending.push(PendingComp::Leaf(std::mem::take(&mut packed)));
                }
                pending.push(PendingComp::Large(cverts));
            } else {
                if !packed.is_empty() && packed.len() + cverts.len() > cfg.region_size {
                    packed.sort_unstable();
                    pending.push(PendingComp::Leaf(std::mem::take(&mut packed)));
                }
                packed.extend_from_slice(&cverts);
            }
        }
        if !packed.is_empty() {
            packed.sort_unstable();
            pending.push(PendingComp::Leaf(packed));
        }
        drop((cg, verts));
        let large_count = pending
            .iter()
            .filter(|p| matches!(p, PendingComp::Large(_)))
            .count();
        let sub_results: Vec<(TopNode, Vec<Vec<u32>>)> = if threads >= 2 && large_count >= 2 {
            let large_total: usize = pending
                .iter()
                .map(|p| match p {
                    PendingComp::Large(v) => v.len(),
                    PendingComp::Leaf(_) => 0,
                })
                .sum();
            std::thread::scope(|scope| {
                enum Slot<'a> {
                    Done((TopNode, Vec<Vec<u32>>)),
                    Spawned(std::thread::ScopedJoinHandle<'a, (TopNode, Vec<Vec<u32>>)>),
                }
                let mut slots = Vec::with_capacity(pending.len());
                for item in pending {
                    match item {
                        PendingComp::Leaf(v) => slots.push(Slot::Done((TopNode::Leaf(0), vec![v]))),
                        PendingComp::Large(cverts) => {
                            let t_sub = ((threads * cverts.len() + large_total / 2)
                                / large_total.max(1))
                            .clamp(1, threads);
                            slots.push(Slot::Spawned(scope.spawn(move || {
                                build_top_tree(g, lon, lat, cos_lat, cverts, cfg, t_sub, gscratch)
                            })));
                        }
                    }
                }
                slots
                    .into_iter()
                    .map(|s| match s {
                        Slot::Done(r) => r,
                        Slot::Spawned(h) => h.join().unwrap(),
                    })
                    .collect()
            })
        } else {
            pending
                .into_iter()
                .map(|item| match item {
                    PendingComp::Leaf(v) => (TopNode::Leaf(0), vec![v]),
                    PendingComp::Large(cverts) => {
                        build_top_tree(g, lon, lat, cos_lat, cverts, cfg, threads, gscratch)
                    }
                })
                .collect()
        };
        let mut children = Vec::with_capacity(sub_results.len());
        let mut leaves = Vec::new();
        for (mut node, sub_leaves) in sub_results {
            offset_top_node(&mut node, leaves.len());
            leaves.extend(sub_leaves);
            children.push(node);
        }
        return (
            TopNode::Branch {
                sep: Vec::new(),
                children,
            },
            leaves,
        );
    }

    // Connected part larger than `region_size`: evaluate all `directions` in
    // parallel (coarse weighted FlowCutter + exact fine boundary-strip min-cut),
    // and pick the cut with the best exact fine expansion.
    let k = cfg.directions.clamp(1, 16);
    let t_cut0 = std::time::Instant::now();
    let fine_cuts: Vec<Option<RefineCut>> = if threads > 1 && k > 1 {
        std::thread::scope(|s| {
            let mut handles = Vec::with_capacity(k);
            for dir in 0..k {
                let cg_ref = &cg;
                handles.push(s.spawn(move || {
                    coarse_cut_dir(cg_ref, dir, k, cfg)
                        .and_then(|side_a| refine_cut_fine(g, cg_ref, side_a))
                }));
            }
            handles.into_iter().map(|h| h.join().unwrap()).collect()
        })
    } else {
        (0..k)
            .map(|dir| {
                coarse_cut_dir(&cg, dir, k, cfg).and_then(|side_a| refine_cut_fine(g, &cg, side_a))
            })
            .collect()
    };
    let t_ref1 = std::time::Instant::now();
    if std::env::var_os("CCH_MEMTRACE").is_some() {
        eprintln!(
            "[two_level] split n={} nc={}: coarsen={:.1}ms cut+refine={:.1}ms",
            verts.len(),
            cg.nc,
            (t_c1 - t_c0).as_secs_f64() * 1e3,
            (t_ref1 - t_cut0).as_secs_f64() * 1e3,
        );
    }

    let best = pick_best_fine_cut(fine_cuts, verts.len(), cfg.min_balance);
    let Some(best_cut) = best else {
        drop(cg);
        return (TopNode::Leaf(0), vec![verts]);
    };
    let (sep, a, b) = materialize_cut(best_cut, &cg, &verts, gscratch);
    drop((cg, verts));

    debug_assert_valid_separator(g, &sep, &a, &b, gscratch);

    let ((child_a, mut leaves), (mut child_b, leaves_b)) =
        if threads >= 2 && a.len() > cfg.region_size && b.len() > cfg.region_size {
            let total_ab = a.len() + b.len();
            let t_a = ((threads * a.len() + total_ab / 2) / total_ab).clamp(1, threads - 1);
            let t_b = threads - t_a;
            std::thread::scope(|s| {
                let h = s.spawn(|| build_top_tree(g, lon, lat, cos_lat, a, cfg, t_a, gscratch));
                let res_b = build_top_tree(g, lon, lat, cos_lat, b, cfg, t_b, gscratch);
                (h.join().unwrap(), res_b)
            })
        } else {
            (
                build_top_tree(g, lon, lat, cos_lat, a, cfg, threads, gscratch),
                build_top_tree(g, lon, lat, cos_lat, b, cfg, threads, gscratch),
            )
        };
    offset_top_node(&mut child_b, leaves.len());
    leaves.extend(leaves_b);
    (
        TopNode::Branch {
            sep,
            children: vec![child_a, child_b],
        },
        leaves,
    )
}

/// Coarsens `verts` (ascending global ids) into spatially compact connected
/// supernodes using an adaptive KD-tree followed by per-leaf connected
/// components.
#[allow(clippy::too_many_arguments)]
fn coarsen_subset(
    g: &SymGraph,
    lon: &[i32],
    lat: &[i32],
    cos_lat: f64,
    verts: &[u32],
    target_supernodes: usize,
    threads: usize,
    gscratch: &[AtomicU32],
) -> CoarseGraph {
    let m = verts.len();
    let leaf_cap = (m / target_supernodes.max(1)).max(2);
    let mut perm = verts.to_vec();
    let mut ranges: Vec<(usize, usize)> = Vec::new();
    kd_partition(&mut perm, lon, lat, cos_lat, leaf_cap, threads, &mut ranges);

    // Assign KD-tree cell id to every vertex in `verts`.
    for (cid, &(lo, hi)) in ranges.iter().enumerate() {
        let c = cid as u32;
        for &u in &perm[lo..hi] {
            gscratch[u as usize].store(c, AtomicOrdering::Relaxed);
        }
    }

    // Split each KD-tree cell into its induced connected components.
    let mut raw_first: Vec<u32> = Vec::with_capacity(ranges.len() + 1);
    raw_first.push(0);
    let mut raw_members: Vec<u32> = Vec::with_capacity(m);
    let mut raw_weight: Vec<u32> = Vec::with_capacity(ranges.len());
    // Encode `cell_id` with high bit `0x8000_0000` for visited: zero extra
    // memory and O(1) lookup.
    const VIS_BIT: u32 = 1u32 << 31;
    let mut queue: Vec<u32> = Vec::new();

    for (cid, &(lo, hi)) in ranges.iter().enumerate() {
        let c = cid as u32;
        let cv = c | VIS_BIT;
        // Sort cell vertices ascending so component discovery order is 100%
        // deterministic regardless of select_nth_unstable ordering.
        perm[lo..hi].sort_unstable();
        for i in lo..hi {
            let start = perm[i];
            if gscratch[start as usize].load(AtomicOrdering::Relaxed) != c {
                continue;
            }
            gscratch[start as usize].store(cv, AtomicOrdering::Relaxed);
            queue.clear();
            queue.push(start);
            let mut qi = 0;
            while qi < queue.len() {
                let u = queue[qi];
                qi += 1;
                for &v in g.neighbors(u) {
                    if gscratch[v as usize].load(AtomicOrdering::Relaxed) == c {
                        gscratch[v as usize].store(cv, AtomicOrdering::Relaxed);
                        queue.push(v);
                    }
                }
            }
            raw_members.extend_from_slice(&queue);
            raw_first.push(raw_members.len() as u32);
            raw_weight.push(queue.len() as u32);
        }
    }

    let raw_nc = raw_weight.len();
    for s in 0..raw_nc {
        let su = s as u32;
        for &u in &raw_members[raw_first[s] as usize..raw_first[s + 1] as usize] {
            gscratch[u as usize].store(su, AtomicOrdering::Relaxed);
        }
    }

    // Merge tiny boundary-sliced stubs (< leaf_cap / 2) into their heaviest
    // adjacent supernode (2 deterministic passes). Because we only merge along
    // an existing edge of `g`, every merged supernode stays 100% connected,
    // while collapsing 5-10x fragment explosion from KD-tree box cuts.
    let min_w = (leaf_cap / 2).max(4) as u32;
    let max_w = (leaf_cap * 3).max(16) as u32;
    let mut uf: Vec<u32> = (0..raw_nc as u32).collect();
    let mut uf_w = raw_weight.clone();
    fn uf_find(uf: &mut [u32], mut x: u32) -> u32 {
        while uf[x as usize] != x {
            let p = uf[x as usize];
            uf[x as usize] = uf[p as usize];
            x = p;
        }
        x
    }
    let mut nb_roots: Vec<u32> = Vec::new();
    for _pass in 0..2 {
        let mut merged_any = false;
        for s in 0..raw_nc {
            let rs = uf_find(&mut uf, s as u32);
            if rs != s as u32 || uf_w[rs as usize] >= min_w {
                continue;
            }
            nb_roots.clear();
            for &u in &raw_members[raw_first[s] as usize..raw_first[s + 1] as usize] {
                for &v in g.neighbors(u) {
                    let gv = gscratch[v as usize].load(AtomicOrdering::Relaxed);
                    if gv != INVALID {
                        let rv = uf_find(&mut uf, gv);
                        if rv != rs {
                            nb_roots.push(rv);
                        }
                    }
                }
            }
            if nb_roots.is_empty() {
                continue;
            }
            nb_roots.sort_unstable();
            // Pick neighbor root with highest crossing edge count, then
            // smallest weight, then smallest id (strictly deterministic).
            let mut best_r = INVALID;
            let mut best_cnt = 0usize;
            let mut best_w = u32::MAX;
            let mut i = 0;
            while i < nb_roots.len() {
                let r = nb_roots[i];
                let mut j = i + 1;
                while j < nb_roots.len() && nb_roots[j] == r {
                    j += 1;
                }
                let cnt = j - i;
                let rw = uf_w[r as usize];
                if rw + uf_w[rs as usize] <= max_w
                    && (cnt > best_cnt
                        || (cnt == best_cnt && (rw < best_w || (rw == best_w && r < best_r))))
                {
                    best_r = r;
                    best_cnt = cnt;
                    best_w = rw;
                }
                i = j;
            }
            if best_r != INVALID {
                uf[rs as usize] = best_r;
                uf_w[best_r as usize] += uf_w[rs as usize];
                merged_any = true;
            }
        }
        if !merged_any {
            break;
        }
    }

    // Compact merged supernodes into contiguous ids 0..nc.
    let mut final_id = vec![INVALID; raw_nc];
    let mut nc = 0usize;
    for s in 0..raw_nc {
        let r = uf_find(&mut uf, s as u32) as usize;
        if final_id[r] == INVALID {
            final_id[r] = nc as u32;
            nc += 1;
        }
        final_id[s] = final_id[r];
    }
    let mut weight = vec![0u32; nc];
    for s in 0..raw_nc {
        weight[final_id[s] as usize] += raw_weight[s];
    }
    let mut first_member = Vec::with_capacity(nc + 1);
    first_member.push(0u32);
    for &w in &weight {
        first_member.push(first_member.last().unwrap() + w);
    }
    let mut next_m = first_member[..nc].to_vec();
    let mut members = vec![0u32; m];
    let mut sum_x = vec![0.0f64; nc];
    let mut sum_y = vec![0.0f64; nc];
    for s in 0..raw_nc {
        let fid = final_id[s] as usize;
        let fid32 = fid as u32;
        let mut sx = 0.0f64;
        let mut sy = 0.0f64;
        for &u in &raw_members[raw_first[s] as usize..raw_first[s + 1] as usize] {
            let pos = next_m[fid] as usize;
            next_m[fid] += 1;
            members[pos] = u;
            gscratch[u as usize].store(fid32, AtomicOrdering::Relaxed);
            sx += lon[u as usize] as f64 * cos_lat;
            sy += lat[u as usize] as f64;
        }
        sum_x[fid] += sx;
        sum_y[fid] += sy;
    }
    drop((
        raw_first,
        raw_members,
        raw_weight,
        uf,
        uf_w,
        final_id,
        next_m,
    ));
    let mut cx = Vec::with_capacity(nc);
    let mut cy = Vec::with_capacity(nc);
    for s in 0..nc {
        let w = weight[s] as f64;
        cx.push(sum_x[s] / w);
        cy.push(sum_y[s] / w);
    }
    drop((sum_x, sum_y));

    // Sort each supernode's member list ascending and build weighted symmetric
    // coarse adjacency CSR in parallel (`gscratch` is read-only here).
    let build_slice =
        |s_lo: usize, s_hi: usize, mem_slice: &mut [u32]| -> (Vec<u32>, Vec<u32>, Vec<u32>) {
            let base_m = first_member[s_lo] as usize;
            let mut counts = Vec::with_capacity(s_hi - s_lo);
            let mut heads = Vec::new();
            let mut weights = Vec::new();
            let mut nb_buf: Vec<u32> = Vec::new();
            for s in s_lo..s_hi {
                let su = s as u32;
                let mb = first_member[s] as usize - base_m;
                let me = first_member[s + 1] as usize - base_m;
                mem_slice[mb..me].sort_unstable();
                nb_buf.clear();
                for &u in &mem_slice[mb..me] {
                    for &v in g.neighbors(u) {
                        let sv = gscratch[v as usize].load(AtomicOrdering::Relaxed);
                        if sv != INVALID && sv != su {
                            nb_buf.push(sv);
                        }
                    }
                }
                nb_buf.sort_unstable();
                let before = heads.len();
                let mut i = 0;
                while i < nb_buf.len() {
                    let t = nb_buf[i];
                    let mut j = i + 1;
                    while j < nb_buf.len() && nb_buf[j] == t {
                        j += 1;
                    }
                    heads.push(t);
                    weights.push((j - i) as u32);
                    i = j;
                }
                counts.push((heads.len() - before) as u32);
            }
            (counts, heads, weights)
        };

    let (first_out, head, edge_weight) = if threads > 1 && nc >= 1024 {
        let chunks = threads.min(nc / 256).max(1);
        let parts: Vec<(Vec<u32>, Vec<u32>, Vec<u32>)> = std::thread::scope(|scope| {
            let mut handles = Vec::with_capacity(chunks);
            let mut rest = members.as_mut_slice();
            let mut prev_m = 0usize;
            for t in 0..chunks {
                let lo = t * nc / chunks;
                let hi = (t + 1) * nc / chunks;
                let end_m = first_member[hi] as usize;
                let (chunk_mem, tail) = rest.split_at_mut(end_m - prev_m);
                rest = tail;
                prev_m = end_m;
                handles.push(scope.spawn(move || build_slice(lo, hi, chunk_mem)));
            }
            handles.into_iter().map(|h| h.join().unwrap()).collect()
        });
        let total_e: usize = parts.iter().map(|(_, h, _)| h.len()).sum();
        let mut first_out = Vec::with_capacity(nc + 1);
        first_out.push(0u32);
        let mut head = Vec::with_capacity(total_e);
        let mut edge_weight = Vec::with_capacity(total_e);
        for (counts, h, w) in parts {
            for c in counts {
                first_out.push(first_out.last().unwrap() + c);
            }
            head.extend_from_slice(&h);
            edge_weight.extend_from_slice(&w);
        }
        (first_out, head, edge_weight)
    } else {
        let (counts, head, edge_weight) = build_slice(0, nc, &mut members);
        let mut first_out = Vec::with_capacity(nc + 1);
        first_out.push(0u32);
        for c in counts {
            first_out.push(first_out.last().unwrap() + c);
        }
        (first_out, head, edge_weight)
    };

    // Precompute reverse arc indices once (shared across all `k` coarse cut directions).
    let mc = head.len();
    let mut twin = vec![0u32; mc];
    for u in 0..nc as u32 {
        let b = first_out[u as usize] as usize;
        let e = first_out[u as usize + 1] as usize;
        for a in b..e {
            let v = head[a] as usize;
            let rb = first_out[v] as usize;
            let re = first_out[v + 1] as usize;
            let i = head[rb..re]
                .binary_search(&u)
                .expect("coarse graph is not symmetric");
            twin[a] = (rb + i) as u32;
        }
    }

    // Clean `gscratch` back to INVALID for every vertex in `verts`.
    for &u in verts {
        gscratch[u as usize].store(INVALID, AtomicOrdering::Relaxed);
    }

    CoarseGraph {
        nc,
        weight,
        x: cx,
        y: cy,
        first_member,
        members,
        first_out,
        head,
        edge_weight,
        twin,
    }
}

/// Deterministic recursive KD-tree median split along the longer projected
/// bounding-box axis, producing leaf slices `(lo, hi)` of size `<= leaf_cap`.
fn kd_partition(
    perm: &mut [u32],
    lon: &[i32],
    lat: &[i32],
    cos_lat: f64,
    leaf_cap: usize,
    threads: usize,
    out: &mut Vec<(usize, usize)>,
) {
    fn rec(
        slice: &mut [u32],
        base: usize,
        lon: &[i32],
        lat: &[i32],
        cos_lat: f64,
        leaf_cap: usize,
        threads: usize,
        out: &mut Vec<(usize, usize)>,
    ) {
        let len = slice.len();
        if len <= leaf_cap {
            if len > 0 {
                out.push((base, base + len));
            }
            return;
        }
        let mut min_lon = i32::MAX;
        let mut max_lon = i32::MIN;
        let mut min_lat = i32::MAX;
        let mut max_lat = i32::MIN;
        for &u in slice.iter() {
            let x = lon[u as usize];
            let y = lat[u as usize];
            if x < min_lon {
                min_lon = x;
            }
            if x > max_lon {
                max_lon = x;
            }
            if y < min_lat {
                min_lat = y;
            }
            if y > max_lat {
                max_lat = y;
            }
        }
        let span_x = (max_lon as i64 - min_lon as i64) as f64 * cos_lat;
        let span_y = (max_lat as i64 - min_lat as i64) as f64;
        let mid = len / 2;
        if span_x >= span_y {
            slice.select_nth_unstable_by(mid, |&a, &b| {
                lon[a as usize]
                    .cmp(&lon[b as usize])
                    .then_with(|| a.cmp(&b))
            });
        } else {
            slice.select_nth_unstable_by(mid, |&a, &b| {
                lat[a as usize]
                    .cmp(&lat[b as usize])
                    .then_with(|| a.cmp(&b))
            });
        }
        let (left, right) = slice.split_at_mut(mid);
        if threads >= 2 && len >= 65_536 {
            let t_left = threads / 2;
            let t_right = threads - t_left;
            let mut out_l = Vec::new();
            let mut out_r = Vec::new();
            std::thread::scope(|s| {
                let h = s.spawn(|| {
                    rec(left, base, lon, lat, cos_lat, leaf_cap, t_left, &mut out_l);
                });
                rec(
                    right,
                    base + mid,
                    lon,
                    lat,
                    cos_lat,
                    leaf_cap,
                    t_right,
                    &mut out_r,
                );
                h.join().unwrap();
            });
            out.extend_from_slice(&out_l);
            out.extend_from_slice(&out_r);
        } else {
            rec(left, base, lon, lat, cos_lat, leaf_cap, 1, out);
            rec(right, base + mid, lon, lat, cos_lat, leaf_cap, 1, out);
        }
    }

    rec(perm, 0, lon, lat, cos_lat, leaf_cap, threads, out);
}

/// Connected components of `cg` (ascending supernode ids, ordered by smallest
/// supernode id).
fn coarse_components(cg: &CoarseGraph) -> Vec<Vec<u32>> {
    let nc = cg.nc;
    let mut seen = vec![false; nc];
    let mut comps = Vec::new();
    for s in 0..nc {
        if seen[s] {
            continue;
        }
        seen[s] = true;
        let mut comp = vec![s as u32];
        let mut qi = 0;
        while qi < comp.len() {
            let u = comp[qi] as usize;
            qi += 1;
            for a in cg.arcs(u) {
                let v = cg.head[a] as usize;
                if !seen[v] {
                    seen[v] = true;
                    comp.push(v as u32);
                }
            }
        }
        comp.sort_unstable();
        comps.push(comp);
    }
    comps
}

/// Weighted coarse FlowCutter along inertial direction `dir` of `k`.
/// Returns `side_a: Vec<bool>` (length `cg.nc`) partitioning `cg` into two
/// non-empty sides with low crossing fine-edge count and good fine-vertex
/// balance.
fn coarse_cut_dir(cg: &CoarseGraph, dir: usize, k: usize, cfg: &OrderConfig) -> Option<Vec<bool>> {
    let nc = cg.nc;
    if nc < 2 {
        return None;
    }
    let total_w: u64 = cg.weight.iter().map(|&w| w as u64).sum();
    if total_w < 2 {
        return None;
    }

    // Inertial order of supernodes for direction `dir`.
    let angle = std::f64::consts::PI * dir as f64 / k as f64;
    let (ca, sa) = (angle.cos(), angle.sin());
    let mut order: Vec<u32> = (0..nc as u32).collect();
    order.sort_unstable_by(|&a, &b| {
        let pa = ca * cg.x[a as usize] + sa * cg.y[a as usize];
        let pb = ca * cg.x[b as usize] + sa * cg.y[b as usize];
        pa.total_cmp(&pb).then_with(|| a.cmp(&b))
    });
    let mut pos = vec![0u32; nc];
    for (i, &u) in order.iter().enumerate() {
        pos[u as usize] = i as u32;
    }

    let m = cg.head.len();

    // Initial terminals: prefix and suffix of inertial order covering
    // `init_fraction` of fine vertex weight on each end.
    let target_init = ((total_w as f64 * cfg.init_fraction) as u64).max(1);
    let mut side = vec![0u8; nc]; // 0 = FREE, 1 = SOURCE, 2 = SINK
    let mut join = vec![0u32; nc];
    let mut term_w_a = 0u64;
    let mut src_end = 0usize;
    while src_end + 1 < nc && (src_end == 0 || term_w_a < target_init) {
        let u = order[src_end] as usize;
        if term_w_a + cg.weight[u] as u64 > total_w / 2 && src_end > 0 {
            break;
        }
        side[u] = 1;
        term_w_a += cg.weight[u] as u64;
        src_end += 1;
    }
    let mut term_w_b = 0u64;
    let mut snk_cnt = 0usize;
    for &u32_id in order[src_end..].iter().rev() {
        let u = u32_id as usize;
        if snk_cnt > 0 && term_w_b >= target_init {
            break;
        }
        if snk_cnt > 0 && term_w_b + cg.weight[u] as u64 > total_w / 2 {
            break;
        }
        side[u] = 2;
        term_w_b += cg.weight[u] as u64;
        snk_cnt += 1;
    }
    if snk_cnt == 0 {
        return None;
    }

    let mut flow = vec![0i32; m];
    let mut total_flow: u64 = 0;
    let mut level = vec![INVALID; nc];
    let mut cur = vec![0u32; nc];
    let mut queue: Vec<u32> = Vec::with_capacity(nc);
    let mut path: Vec<u32> = Vec::new();
    let mut in_a = vec![false; nc];
    let mut in_b = vec![false; nc];
    let mut reached_a: Vec<u32> = Vec::new();
    let mut reached_b: Vec<u32> = Vec::new();
    let mut bound_a: Vec<u32> = Vec::new();
    let mut bound_b: Vec<u32> = Vec::new();
    let mut front_a: Vec<u32> = Vec::new();
    let mut front_b: Vec<u32> = Vec::new();
    // Bit 0: in front_a, Bit 1: in front_b.
    let mut front_flag = vec![0u8; nc];
    let push_front_and_bound = |u: usize,
                                s_id: u8,
                                side: &[u8],
                                front: &mut Vec<u32>,
                                front_flag: &mut [u8],
                                bound: &mut Vec<u32>| {
        let bit = if s_id == 1 { 1u8 } else { 2u8 };
        let mut is_bound = false;
        for a in cg.arcs(u) {
            let v = cg.head[a] as usize;
            let sv = side[v];
            if sv != s_id {
                is_bound = true;
                if sv == 0 && (front_flag[v] & bit) == 0 {
                    front_flag[v] |= bit;
                    front.push(v as u32);
                }
            }
        }
        if is_bound {
            bound.push(u as u32);
        }
    };
    for u in 0..nc {
        if side[u] == 1 {
            push_front_and_bound(u, 1, &side, &mut front_a, &mut front_flag, &mut bound_a);
        } else if side[u] == 2 {
            push_front_and_bound(u, 2, &side, &mut front_b, &mut front_flag, &mut bound_b);
        }
    }

    // Saturate initial max-flow from boundary sources only.
    total_flow += dinic_saturate_from::<true>(
        cg, &bound_a, &side, &mut flow, &mut level, &mut cur, &mut queue, &mut path,
    );

    let mut best: Option<(u64, u64, u8, u32)> = None; // (flow, small, side_id, time)
    let mut time = 0u32;
    let mut need_recompute_a = true;
    let mut need_recompute_b = true;
    let mut w_a = 0u64;
    let mut w_b = 0u64;
    let mut newly_a: Vec<u32> = Vec::new();
    let mut newly_b: Vec<u32> = Vec::new();

    loop {
        time += 1;
        if need_recompute_a {
            newly_a.clear();
            w_a = recompute_reach(
                cg,
                &flow,
                &side,
                1,
                true,
                term_w_a,
                &mut bound_a,
                &mut in_a,
                &mut reached_a,
                &mut queue,
                &mut newly_a,
            );
            need_recompute_a = false;
        }
        if need_recompute_b {
            newly_b.clear();
            w_b = recompute_reach(
                cg,
                &flow,
                &side,
                2,
                false,
                term_w_b,
                &mut bound_b,
                &mut in_b,
                &mut reached_b,
                &mut queue,
                &mut newly_b,
            );
            need_recompute_b = false;
        }

        // Grow whichever reachable side has smaller fine-vertex weight.
        let active: u8 = if w_a <= w_b { 1 } else { 2 };
        let w_act = if active == 1 { w_a } else { w_b };
        // Assimilate newly reachable free nodes into `active`.
        if active == 1 {
            for &u in &newly_a {
                let ui = u as usize;
                if side[ui] == 0 {
                    side[ui] = 1;
                    join[ui] = time;
                    term_w_a += cg.weight[ui] as u64;
                    push_front_and_bound(ui, 1, &side, &mut front_a, &mut front_flag, &mut bound_a);
                }
            }
            newly_a.clear();
        } else {
            for &u in &newly_b {
                let ui = u as usize;
                if side[ui] == 0 {
                    side[ui] = 2;
                    join[ui] = time;
                    term_w_b += cg.weight[ui] as u64;
                    push_front_and_bound(ui, 2, &side, &mut front_b, &mut front_flag, &mut bound_b);
                }
            }
            newly_b.clear();
        }
        let small = w_act.min(total_w - w_act);
        if small > 0 && small as f64 >= cfg.min_balance * total_w as f64 {
            let is_better = match best {
                None => true,
                Some((bf, bs, _, _)) => {
                    let lhs = total_flow as u128 * bs as u128;
                    let rhs = bf as u128 * small as u128;
                    lhs < rhs || (lhs == rhs && small > bs)
                }
            };
            if is_better {
                best = Some((total_flow, small, active, time));
            }
        }
        if let Some((bf, bs, _, _)) = best {
            if total_flow as u128 * 2 * bs as u128 > bf as u128 * total_w as u128 {
                break;
            }
        }

        // Pick a frontier node to pierce on the active side (O(|frontier|),
        // compacting already-assimilated entries in place).
        let pick_front =
            |s_id: u8, front: &mut Vec<u32>, in_oth: &[bool], side: &[u8]| -> Option<(u32, bool)> {
                let mut best_p: Option<(bool, u32, u32)> = None;
                let flip = s_id == 2;
                let mut keep = 0usize;
                for i in 0..front.len() {
                    let u = front[i];
                    let ui = u as usize;
                    if side[ui] != 0 {
                        continue;
                    }
                    front[keep] = u;
                    keep += 1;
                    let aug = in_oth[ui];
                    let key = if flip {
                        (nc as u32 - 1) - pos[ui]
                    } else {
                        pos[ui]
                    };
                    let cand = (aug, key, u);
                    if best_p.is_none_or(|p| cand < p) {
                        best_p = Some(cand);
                    }
                }
                front.truncate(keep);
                best_p.map(|(aug, _, u)| (u, aug))
            };

        let (pierce_side, x, may_aug) = if active == 1 {
            match pick_front(1, &mut front_a, &in_b, &side) {
                Some((x, aug)) => (1u8, x, aug),
                None => match pick_front(2, &mut front_b, &in_a, &side) {
                    Some((x, aug)) => (2u8, x, aug),
                    None => break,
                },
            }
        } else {
            match pick_front(2, &mut front_b, &in_a, &side) {
                Some((x, aug)) => (2u8, x, aug),
                None => match pick_front(1, &mut front_a, &in_b, &side) {
                    Some((x, aug)) => (1u8, x, aug),
                    None => break,
                },
            }
        };

        let xi = x as usize;
        side[xi] = pierce_side;
        join[xi] = time + 1;
        if pierce_side == 1 {
            term_w_a += cg.weight[xi] as u64;
            push_front_and_bound(xi, 1, &side, &mut front_a, &mut front_flag, &mut bound_a);
        } else {
            term_w_b += cg.weight[xi] as u64;
            push_front_and_bound(xi, 2, &side, &mut front_b, &mut front_flag, &mut bound_b);
        }
        if may_aug {
            let delta = if pierce_side == 1 {
                dinic_saturate_from::<true>(
                    cg,
                    &[x],
                    &side,
                    &mut flow,
                    &mut level,
                    &mut cur,
                    &mut queue,
                    &mut path,
                )
            } else {
                dinic_saturate_from::<false>(
                    cg,
                    &[x],
                    &side,
                    &mut flow,
                    &mut level,
                    &mut cur,
                    &mut queue,
                    &mut path,
                )
            };
            total_flow += delta;
            if delta > 0 {
                need_recompute_a = true;
                need_recompute_b = true;
            } else if pierce_side == 1 {
                w_a += extend_reach(
                    cg,
                    &flow,
                    &side,
                    true,
                    x,
                    &mut in_a,
                    &mut reached_a,
                    &mut queue,
                    &mut newly_a,
                );
            } else {
                w_b += extend_reach(
                    cg,
                    &flow,
                    &side,
                    false,
                    x,
                    &mut in_b,
                    &mut reached_b,
                    &mut queue,
                    &mut newly_b,
                );
            }
        } else if pierce_side == 1 {
            w_a += extend_reach(
                cg,
                &flow,
                &side,
                true,
                x,
                &mut in_a,
                &mut reached_a,
                &mut queue,
                &mut newly_a,
            );
        } else {
            w_b += extend_reach(
                cg,
                &flow,
                &side,
                false,
                x,
                &mut in_b,
                &mut reached_b,
                &mut queue,
                &mut newly_b,
            );
        }
    }

    if let Some((_, _, bside, btime)) = best {
        let mut side_a = vec![false; nc];
        for u in 0..nc {
            let in_best = side[u] == bside && join[u] <= btime;
            side_a[u] = if bside == 1 { in_best } else { !in_best };
        }
        let na = side_a.iter().filter(|&&b| b).count();
        if na > 0 && na < nc {
            return Some(side_a);
        }
    }

    // Fallback: balanced inertial cut at 50% fine weight.
    let mut side_a = vec![false; nc];
    let mut acc = 0u64;
    let mut cnt = 0usize;
    for &u in &order {
        if cnt > 0 && acc >= total_w / 2 {
            break;
        }
        side_a[u as usize] = true;
        acc += cg.weight[u as usize] as u64;
        cnt += 1;
    }
    if cnt > 0 && cnt < nc {
        Some(side_a)
    } else {
        None
    }
}

#[allow(clippy::too_many_arguments)]
fn dinic_saturate_from<const FORWARD: bool>(
    cg: &CoarseGraph,
    starts: &[u32],
    side: &[u8],
    flow: &mut [i32],
    level: &mut [u32],
    cur: &mut [u32],
    queue: &mut Vec<u32>,
    path: &mut Vec<u32>,
) -> u64 {
    let source_side = if FORWARD { 1u8 } else { 2u8 };
    let target_side = if FORWARD { 2u8 } else { 1u8 };
    let mut pushed_total = 0u64;
    loop {
        queue.clear();
        for &s in starts {
            let si = s as usize;
            if level[si] == INVALID {
                level[si] = 0;
                cur[si] = cg.first_out[si];
                queue.push(s);
            }
        }
        let mut sink_level = INVALID;
        let mut qi = 0;
        while qi < queue.len() {
            let u = queue[qi] as usize;
            qi += 1;
            let lu = level[u];
            if side[u] == target_side {
                sink_level = sink_level.min(lu);
                continue;
            }
            if lu >= sink_level {
                continue;
            }
            for a in cg.arcs(u) {
                let v = cg.head[a] as usize;
                if side[v] == source_side || level[v] != INVALID {
                    continue;
                }
                let res = if FORWARD {
                    cg.edge_weight[a] as i32 - flow[a]
                } else {
                    cg.edge_weight[a] as i32 + flow[a]
                };
                if res > 0 {
                    level[v] = lu + 1;
                    cur[v] = cg.first_out[v];
                    queue.push(v as u32);
                }
            }
        }
        if sink_level == INVALID {
            for &v in queue.iter() {
                level[v as usize] = INVALID;
            }
            break;
        }
        for &s_u32 in starts {
            let s = s_u32 as usize;
            if level[s] != 0 {
                continue;
            }
            let mut u = s;
            path.clear();
            loop {
                if side[u] == target_side {
                    let mut bn = i32::MAX;
                    for &a in path.iter() {
                        let ai = a as usize;
                        let r = if FORWARD {
                            cg.edge_weight[ai] as i32 - flow[ai]
                        } else {
                            cg.edge_weight[ai] as i32 + flow[ai]
                        };
                        if r < bn {
                            bn = r;
                        }
                    }
                    if FORWARD {
                        for &a in path.iter() {
                            let ai = a as usize;
                            flow[ai] += bn;
                            flow[cg.twin[ai] as usize] -= bn;
                        }
                    } else {
                        for &a in path.iter() {
                            let ai = a as usize;
                            flow[ai] -= bn;
                            flow[cg.twin[ai] as usize] += bn;
                        }
                    }
                    pushed_total += bn as u64;
                    // Backtrack to the earliest saturated arc on `path`.
                    let mut cut_at = 0usize;
                    for (idx, &a) in path.iter().enumerate() {
                        let ai = a as usize;
                        let r = if FORWARD {
                            cg.edge_weight[ai] as i32 - flow[ai]
                        } else {
                            cg.edge_weight[ai] as i32 + flow[ai]
                        };
                        if r == 0 {
                            cut_at = idx;
                            break;
                        }
                    }
                    let first_sat = path[cut_at] as usize;
                    u = cg.head[cg.twin[first_sat] as usize] as usize;
                    path.truncate(cut_at);
                    cur[u] += 1;
                    continue;
                }
                let end = cg.first_out[u + 1];
                let mut advanced = false;
                while cur[u] < end {
                    let a = cur[u] as usize;
                    let v = cg.head[a] as usize;
                    if level[v] == level[u] + 1 {
                        let r = if FORWARD {
                            cg.edge_weight[a] as i32 - flow[a]
                        } else {
                            cg.edge_weight[a] as i32 + flow[a]
                        };
                        if r > 0 {
                            path.push(a as u32);
                            u = v;
                            advanced = true;
                            break;
                        }
                    }
                    cur[u] += 1;
                }
                if !advanced {
                    level[u] = INVALID;
                    match path.pop() {
                        None => break,
                        Some(a) => {
                            u = cg.head[cg.twin[a as usize] as usize] as usize;
                            cur[u] += 1;
                        }
                    }
                }
            }
        }
        for &v in queue.iter() {
            level[v as usize] = INVALID;
        }
    }
    pushed_total
}

#[allow(clippy::too_many_arguments)]
fn recompute_reach(
    cg: &CoarseGraph,
    flow: &[i32],
    side: &[u8],
    s_id: u8,
    forward: bool,
    term_w: u64,
    bound: &mut Vec<u32>,
    reached: &mut [bool],
    reached_list: &mut Vec<u32>,
    queue: &mut Vec<u32>,
    newly_free: &mut Vec<u32>,
) -> u64 {
    for &u in reached_list.iter() {
        reached[u as usize] = false;
    }
    reached_list.clear();
    queue.clear();
    let mut keep = 0usize;
    for i in 0..bound.len() {
        let u = bound[i];
        let ui = u as usize;
        if cg.arcs(ui).any(|a| side[cg.head[a] as usize] != s_id) {
            bound[keep] = u;
            keep += 1;
            queue.push(u);
        }
    }
    bound.truncate(keep);
    let mut w = term_w;
    let mut qi = 0;
    while qi < queue.len() {
        let u = queue[qi] as usize;
        qi += 1;
        for a in cg.arcs(u) {
            let v = cg.head[a] as usize;
            if side[v] != 0 || reached[v] {
                continue;
            }
            let res = if forward {
                cg.edge_weight[a] as i32 - flow[a]
            } else {
                // Reverse residual arc v -> u has capacity cap + flow(u -> v).
                cg.edge_weight[a] as i32 + flow[a]
            };
            if res > 0 {
                reached[v] = true;
                reached_list.push(v as u32);
                w += cg.weight[v] as u64;
                queue.push(v as u32);
                newly_free.push(v as u32);
            }
        }
    }
    w
}

#[allow(clippy::too_many_arguments)]
fn extend_reach(
    cg: &CoarseGraph,
    flow: &[i32],
    side: &[u8],
    forward: bool,
    start: u32,
    reached: &mut [bool],
    reached_list: &mut Vec<u32>,
    queue: &mut Vec<u32>,
    newly_free: &mut Vec<u32>,
) -> u64 {
    let si = start as usize;
    if reached[si] {
        return 0;
    }
    reached[si] = true;
    reached_list.push(start);
    let mut added = cg.weight[si] as u64;
    queue.clear();
    queue.push(start);
    let mut qi = 0;
    while qi < queue.len() {
        let u = queue[qi] as usize;
        qi += 1;
        for a in cg.arcs(u) {
            let v = cg.head[a] as usize;
            if side[v] != 0 || reached[v] {
                continue;
            }
            let res = if forward {
                cg.edge_weight[a] as i32 - flow[a]
            } else {
                cg.edge_weight[a] as i32 + flow[a]
            };
            if res > 0 {
                reached[v] = true;
                reached_list.push(v as u32);
                added += cg.weight[v] as u64;
                queue.push(v as u32);
                newly_free.push(v as u32);
            }
        }
    }
    added
}

/// Compact open-addressed `u32 -> u32` hash map (using `INVALID` as empty
/// sentinel), sized to `O(|strip|)` so all 4 directions refine in parallel
/// without allocating `O(N)` per-thread arrays.
struct U32Map {
    keys: Vec<u32>,
    vals: Vec<u32>,
    mask: usize,
}

impl U32Map {
    fn with_capacity(expected: usize) -> Self {
        let cap = (expected.saturating_mul(2).max(16)).next_power_of_two();
        U32Map {
            keys: vec![INVALID; cap],
            vals: vec![0; cap],
            mask: cap - 1,
        }
    }

    #[inline(always)]
    fn slot(&self, k: u32) -> usize {
        (k.wrapping_mul(0x9E37_79B1) as usize) & self.mask
    }

    #[inline(always)]
    fn insert(&mut self, k: u32, v: u32) {
        let mut i = self.slot(k);
        loop {
            let cur = self.keys[i];
            if cur == INVALID || cur == k {
                self.keys[i] = k;
                self.vals[i] = v;
                return;
            }
            i = (i + 1) & self.mask;
        }
    }

    #[inline(always)]
    fn get(&self, k: u32) -> u32 {
        let mut i = self.slot(k);
        loop {
            let cur = self.keys[i];
            if cur == k {
                return self.vals[i];
            }
            if cur == INVALID {
                return INVALID;
            }
            i = (i + 1) & self.mask;
        }
    }
}

/// Compact result of refining one coarse cut direction: stores only the
/// `O(|strip|)` min-cut output so `O(n)` exterior vertex lists are materialized
/// (in linear ascending order, zero sorting) only for the single winning direction.
enum RefineCut {
    Strip {
        sep: Vec<u32>,
        strip_a: Vec<u32>,
        strip_b: Vec<u32>,
        side_a: Vec<bool>,
        dist: Vec<u32>,
        h_a: u32,
        h_b: u32,
        a_len: usize,
        b_len: usize,
    },
    Full {
        sep: Vec<u32>,
        a: Vec<u32>,
        b: Vec<u32>,
    },
}

impl RefineCut {
    fn sep_len(&self) -> usize {
        match self {
            RefineCut::Strip { sep, .. } | RefineCut::Full { sep, .. } => sep.len(),
        }
    }
    fn a_len(&self) -> usize {
        match self {
            RefineCut::Strip { a_len, .. } => *a_len,
            RefineCut::Full { a, .. } => a.len(),
        }
    }
    fn b_len(&self) -> usize {
        match self {
            RefineCut::Strip { b_len, .. } => *b_len,
            RefineCut::Full { b, .. } => b.len(),
        }
    }
}

/// Refines a coarse cut `side_a` into an exact fine vertex separator by solving
/// exact unit-node-capacity min-cut on a narrow $h$-hop fine boundary strip
/// around the coarse cut.
fn refine_cut_fine(g: &SymGraph, cg: &CoarseGraph, side_a: Vec<bool>) -> Option<RefineCut> {
    const MAX_HOPS: u32 = 4;
    let nc = cg.nc;
    let total_w: usize = cg.weight.iter().map(|&w| w as usize).sum();

    // Compute coarse hop distance from the cut boundary independently inside
    // `side_a` and `!side_a`.
    let mut dist = vec![INVALID; nc];
    let mut q_a: Vec<u32> = Vec::new();
    let mut q_b: Vec<u32> = Vec::new();
    for s in 0..nc {
        let sa = side_a[s];
        for a in cg.arcs(s) {
            if side_a[cg.head[a] as usize] != sa {
                dist[s] = 0;
                if sa {
                    q_a.push(s as u32);
                } else {
                    q_b.push(s as u32);
                }
                break;
            }
        }
    }
    let bfs_side = |q: &mut Vec<u32>, target_side: bool, dist: &mut [u32]| -> u32 {
        let mut max_d = 0u32;
        let mut qi = 0;
        while qi < q.len() {
            let u = q[qi] as usize;
            qi += 1;
            let du = dist[u];
            if du > max_d {
                max_d = du;
            }
            if du >= MAX_HOPS {
                continue;
            }
            for a in cg.arcs(u) {
                let v = cg.head[a] as usize;
                if side_a[v] == target_side && dist[v] == INVALID {
                    dist[v] = du + 1;
                    q.push(v as u32);
                }
            }
        }
        max_d
    };
    let max_da = bfs_side(&mut q_a, true, &mut dist);
    let max_db = bfs_side(&mut q_b, false, &mut dist);

    // Choose strip depth per side so strip fine vertex count stays <= ~10%
    // per side (and always >= 1 if exterior shell exists).
    let max_strip_side = (total_w / 10).max(25_000);
    let choose_h = |max_d: u32, target_side: bool| -> u32 {
        if max_d == 0 {
            return 0;
        }
        let mut layer_w = [0usize; (MAX_HOPS as usize) + 1];
        for s in 0..nc {
            if side_a[s] == target_side && dist[s] <= MAX_HOPS {
                layer_w[dist[s] as usize] += cg.weight[s] as usize;
            }
        }
        let mut h = 1u32;
        let mut acc = layer_w[0];
        while h < max_d && h < MAX_HOPS {
            if acc + layer_w[h as usize] > max_strip_side {
                break;
            }
            acc += layer_w[h as usize];
            h += 1;
        }
        h
    };
    let h_a = choose_h(max_da, true);
    let h_b = choose_h(max_db, false);

    if h_a >= 1 && h_b >= 1 {
        let mut est_strip = 0usize;
        for s in 0..nc {
            let h = if side_a[s] { h_a } else { h_b };
            if dist[s] <= h {
                est_strip += cg.weight[s] as usize;
            }
        }
        let mut local_id = U32Map::with_capacity(est_strip);
        let mut strip_verts: Vec<u32> = Vec::with_capacity(est_strip);
        let mut strip_a_count = 0usize;
        let mut strip_b_count = 0usize;
        for s in 0..nc {
            let in_free = if side_a[s] {
                dist[s] < h_a
            } else {
                dist[s] < h_b
            };
            if in_free {
                for &u in cg.members_of(s) {
                    local_id.insert(u, strip_verts.len() as u32);
                    strip_verts.push(u);
                }
                if side_a[s] {
                    strip_a_count += cg.weight[s] as usize;
                } else {
                    strip_b_count += cg.weight[s] as usize;
                }
            }
        }
        let n_free = strip_verts.len() as u32;
        let mut sources: Vec<u32> = Vec::new();
        let mut sinks: Vec<u32> = Vec::new();
        // Exterior shell on side A (`dist == h_a`): only fine vertices directly
        // adjacent to `strip_a` (local id < n_free).
        for s in 0..nc {
            if side_a[s] && dist[s] == h_a {
                for &u in cg.members_of(s) {
                    if g.neighbors(u).iter().any(|&v| local_id.get(v) < n_free) {
                        let lid = strip_verts.len() as u32;
                        local_id.insert(u, lid);
                        strip_verts.push(u);
                        sources.push(lid);
                    }
                }
            }
        }
        // Exterior shell on side B (`dist == h_b`): only fine vertices directly
        // adjacent to `strip_b` (local id < n_free).
        for s in 0..nc {
            if !side_a[s] && dist[s] == h_b {
                for &u in cg.members_of(s) {
                    if g.neighbors(u).iter().any(|&v| local_id.get(v) < n_free) {
                        let lid = strip_verts.len() as u32;
                        local_id.insert(u, lid);
                        strip_verts.push(u);
                        sinks.push(lid);
                    }
                }
            }
        }

        if !sources.is_empty() && !sinks.is_empty() {
            // Build induced LocalGraph on `strip_verts`.
            let nw = strip_verts.len();
            let mut first_out = Vec::with_capacity(nw + 1);
            first_out.push(0u32);
            let mut head = Vec::with_capacity(nw * 3);
            for &u in &strip_verts {
                let start = head.len();
                for &v in g.neighbors(u) {
                    let lv = local_id.get(v);
                    if lv != INVALID {
                        head.push(lv);
                    }
                }
                head[start..].sort_unstable();
                first_out.push(head.len() as u32);
            }
            drop(local_id);

            let total_a_w: usize = (0..nc)
                .filter(|&s| side_a[s])
                .map(|s| cg.weight[s] as usize)
                .sum();
            let total_b_w = total_w - total_a_w;
            let ext_a = total_a_w - strip_a_count - sources.len();
            let ext_b = total_b_w - strip_b_count - sinks.len();

            let lg = LocalGraph {
                first_out: &first_out,
                head: &head,
            };
            let mut fc = FlowCutter::new(&lg);
            let cut_opt = fc.min_node_cut(&sources, &sinks, ext_a, ext_b);

            if let Some(cut) = cut_opt {
                let a_len = ext_a + cut.a.len();
                let b_len = ext_b + cut.b.len();
                debug_assert_eq!(a_len + cut.sep.len() + b_len, total_w);
                if a_len > 0 && b_len > 0 {
                    let sep: Vec<u32> = cut.sep.iter().map(|&l| strip_verts[l as usize]).collect();
                    let strip_a: Vec<u32> =
                        cut.a.iter().map(|&l| strip_verts[l as usize]).collect();
                    let strip_b: Vec<u32> =
                        cut.b.iter().map(|&l| strip_verts[l as usize]).collect();
                    return Some(RefineCut::Strip {
                        sep,
                        strip_a,
                        strip_b,
                        side_a,
                        dist,
                        h_a,
                        h_b,
                        a_len,
                        b_len,
                    });
                }
                return None;
            }
        }
    }

    // Fallback: exact minimum vertex cover of the fine edges crossing the
    // coarse cut (guaranteed valid even for tiny/1-hop coarse partitions).
    fallback_crossing_cover(g, cg, &side_a).map(|(sep, a, b)| RefineCut::Full { sep, a, b })
}

/// Materializes the winning [`RefineCut`] into strictly ascending `(sep, a, b)`
/// global vertex lists in O(|verts|) with zero sorting.
fn materialize_cut(
    cut: RefineCut,
    cg: &CoarseGraph,
    verts: &[u32],
    gscratch: &[AtomicU32],
) -> (Vec<u32>, Vec<u32>, Vec<u32>) {
    match cut {
        RefineCut::Full { sep, a, b } => (sep, a, b),
        RefineCut::Strip {
            sep,
            strip_a,
            strip_b,
            side_a,
            dist,
            h_a,
            h_b,
            a_len,
            b_len,
        } => {
            // Tag all exterior supernodes first, then overwrite strip vertices
            // (including boundary shell vertices at dist == h_a / h_b).
            for s in 0..cg.nc {
                if side_a[s] {
                    if dist[s] >= h_a {
                        for &u in cg.members_of(s) {
                            gscratch[u as usize].store(1, AtomicOrdering::Relaxed);
                        }
                    }
                } else if dist[s] >= h_b {
                    for &u in cg.members_of(s) {
                        gscratch[u as usize].store(2, AtomicOrdering::Relaxed);
                    }
                }
            }
            for &u in &strip_a {
                gscratch[u as usize].store(1, AtomicOrdering::Relaxed);
            }
            for &u in &strip_b {
                gscratch[u as usize].store(2, AtomicOrdering::Relaxed);
            }
            for &u in &sep {
                gscratch[u as usize].store(3, AtomicOrdering::Relaxed);
            }
            let mut a = Vec::with_capacity(a_len);
            let mut b = Vec::with_capacity(b_len);
            let mut sep_out = Vec::with_capacity(sep.len());
            for &u in verts {
                let ui = u as usize;
                let tag = gscratch[ui].load(AtomicOrdering::Relaxed);
                gscratch[ui].store(INVALID, AtomicOrdering::Relaxed);
                match tag {
                    1 => a.push(u),
                    2 => b.push(u),
                    3 => sep_out.push(u),
                    _ => unreachable!("vertex missing from materialized cut"),
                }
            }
            debug_assert_eq!(a.len(), a_len);
            debug_assert_eq!(b.len(), b_len);
            debug_assert_eq!(sep_out.len(), sep.len());
            (sep_out, a, b)
        }
    }
}

/// Exact minimum vertex cover (König via [`crate::flow::cut_cover`]) of the
/// fine edges crossing between `side_a` and `!side_a`.
fn fallback_crossing_cover(
    g: &SymGraph,
    cg: &CoarseGraph,
    side_a: &[bool],
) -> Option<(Vec<u32>, Vec<u32>, Vec<u32>)> {
    let nc = cg.nc;
    // Collect boundary supernodes (only those touching the opposite side).
    let mut b_cap = 0usize;
    let mut is_bound = vec![false; nc];
    for s in 0..nc {
        let sa = side_a[s];
        for a in cg.arcs(s) {
            if side_a[cg.head[a] as usize] != sa {
                is_bound[s] = true;
                b_cap += cg.weight[s] as usize;
                break;
            }
        }
    }
    let mut b_tag = U32Map::with_capacity(b_cap);
    for s in 0..nc {
        if is_bound[s] {
            let tag = if side_a[s] { 1u32 } else { 2u32 };
            for &u in cg.members_of(s) {
                b_tag.insert(u, tag);
            }
        }
    }
    let mut b_verts: Vec<u32> = Vec::new();
    let mut b_side: Vec<bool> = Vec::new();
    let mut edges: Vec<(u32, u32)> = Vec::new();
    for s in 0..nc {
        if !is_bound[s] || !side_a[s] {
            continue;
        }
        for &u in cg.members_of(s) {
            for &v in g.neighbors(u) {
                let gv = b_tag.get(v);
                if gv != INVALID && (gv & 3) == 2 {
                    let gu = b_tag.get(u);
                    let lu = if (gu >> 2) == 0 {
                        let id = b_verts.len() as u32 + 1;
                        b_verts.push(u);
                        b_side.push(true);
                        b_tag.insert(u, 1 | (id << 2));
                        id - 1
                    } else {
                        (gu >> 2) - 1
                    };
                    let lv = if (gv >> 2) == 0 {
                        let id = b_verts.len() as u32 + 1;
                        b_verts.push(v);
                        b_side.push(false);
                        b_tag.insert(v, 2 | (id << 2));
                        id - 1
                    } else {
                        (gv >> 2) - 1
                    };
                    edges.push((lu, lv));
                }
            }
        }
    }
    let nb = b_verts.len();
    let mut fg_adj: Vec<Vec<u32>> = vec![Vec::new(); nb];
    for &(lu, lv) in &edges {
        fg_adj[lu as usize].push(lv);
        fg_adj[lv as usize].push(lu);
    }
    let mut first_out = Vec::with_capacity(nb + 1);
    first_out.push(0u32);
    let mut head = Vec::with_capacity(edges.len() * 2);
    for l in &mut fg_adj {
        l.sort_unstable();
        l.dedup();
        head.extend_from_slice(l);
        first_out.push(head.len() as u32);
    }
    let fg = crate::flow::FlowGraph {
        first_out,
        head,
        twin: Vec::new(),
    };
    let cover = crate::flow::cut_cover(&fg, &b_side);
    for (i, &cov) in cover.iter().enumerate() {
        if cov {
            b_tag.insert(b_verts[i], 3); // separator
        }
    }
    let mut sep = Vec::new();
    let mut a_verts = Vec::new();
    let mut b_out = Vec::new();
    for s in 0..nc {
        if is_bound[s] {
            for &u in cg.members_of(s) {
                match b_tag.get(u) & 3 {
                    3 => sep.push(u),
                    1 => a_verts.push(u),
                    _ => b_out.push(u),
                }
            }
        } else if side_a[s] {
            a_verts.extend_from_slice(cg.members_of(s));
        } else {
            b_out.extend_from_slice(cg.members_of(s));
        }
    }
    sep.sort_unstable();
    a_verts.sort_unstable();
    b_out.sort_unstable();
    if !a_verts.is_empty() && !b_out.is_empty() {
        Some((sep, a_verts, b_out))
    } else {
        None
    }
}

/// Picks the cut with the smallest exact fine expansion `|sep| / min(|a|, |b|)`
/// (preferring cuts meeting `min_balance`, and breaking ties by larger smaller
/// side, then earlier direction).
fn pick_best_fine_cut(
    cuts: Vec<Option<RefineCut>>,
    total_n: usize,
    min_balance: f64,
) -> Option<RefineCut> {
    let mut best_bal: Option<RefineCut> = None;
    let mut best_any: Option<RefineCut> = None;
    let better = |cand: &RefineCut, cur: &RefineCut| -> bool {
        let (fs, ss) = (
            cand.sep_len() as u128,
            cand.a_len().min(cand.b_len()) as u128,
        );
        let (bf, bs) = (cur.sep_len() as u128, cur.a_len().min(cur.b_len()) as u128);
        let lhs = fs * bs;
        let rhs = bf * ss;
        lhs < rhs || (lhs == rhs && ss > bs)
    };
    for c in cuts.into_iter().flatten() {
        let small = c.a_len().min(c.b_len());
        if small == 0 {
            continue;
        }
        let non_sep = total_n.saturating_sub(c.sep_len());
        if small as f64 >= min_balance * non_sep as f64 {
            if best_bal.as_ref().is_none_or(|b| better(&c, b)) {
                best_bal = Some(c);
            }
        } else if best_any.as_ref().is_none_or(|b| better(&c, b)) {
            best_any = Some(c);
        }
    }
    best_bal.or(best_any)
}

#[cfg(debug_assertions)]
fn debug_assert_valid_separator(
    g: &SymGraph,
    sep: &[u32],
    a: &[u32],
    b: &[u32],
    gscratch: &[AtomicU32],
) {
    for &u in a {
        gscratch[u as usize].store(1, AtomicOrdering::Relaxed);
    }
    for &u in b {
        gscratch[u as usize].store(2, AtomicOrdering::Relaxed);
    }
    for &u in sep {
        gscratch[u as usize].store(3, AtomicOrdering::Relaxed);
    }
    for &u in a {
        for &v in g.neighbors(u) {
            debug_assert_ne!(
                gscratch[v as usize].load(AtomicOrdering::Relaxed),
                2,
                "invalid two-level separator: edge ({u}, {v}) crosses A to B"
            );
        }
    }
    for &u in a.iter().chain(b.iter()).chain(sep.iter()) {
        gscratch[u as usize].store(INVALID, AtomicOrdering::Relaxed);
    }
}

#[cfg(not(debug_assertions))]
fn debug_assert_valid_separator(
    _g: &SymGraph,
    _sep: &[u32],
    _a: &[u32],
    _b: &[u32],
    _gscratch: &[AtomicU32],
) {
}

/// Stitches the top-level separator tree and the independently ordered leaf
/// [`NestedDissection`]s into one unified global [`NestedDissection`].
fn stitch_top_tree(top: &TopNode, leaf_nds: &[NestedDissection], n: usize) -> NestedDissection {
    let mut order: Vec<u32> = Vec::with_capacity(n);
    let mut parent: Vec<u32> = Vec::new();
    let mut begin: Vec<u32> = Vec::new();
    let mut own_begin: Vec<u32> = Vec::new();
    let mut end: Vec<u32> = Vec::new();

    #[allow(clippy::too_many_arguments)]
    fn emit(
        node: &TopNode,
        p: u32,
        leaf_nds: &[NestedDissection],
        order: &mut Vec<u32>,
        parent: &mut Vec<u32>,
        begin: &mut Vec<u32>,
        own_begin: &mut Vec<u32>,
        end: &mut Vec<u32>,
    ) {
        match node {
            TopNode::Leaf(id) => {
                let nd = &leaf_nds[*id];
                let rank_off = order.len() as u32;
                let node_off = parent.len() as u32;
                let lt = &nd.tree;
                for i in 0..lt.len() {
                    parent.push(if i == 0 { p } else { lt.parent[i] + node_off });
                    begin.push(lt.begin[i] + rank_off);
                    own_begin.push(lt.own_begin[i] + rank_off);
                    end.push(lt.end[i] + rank_off);
                }
                order.extend_from_slice(&nd.order);
            }
            TopNode::Branch { sep, children } => {
                let me = parent.len() as u32;
                let b = order.len() as u32;
                parent.push(p);
                begin.push(b);
                own_begin.push(0);
                end.push(0);
                for ch in children {
                    emit(ch, me, leaf_nds, order, parent, begin, own_begin, end);
                }
                own_begin[me as usize] = order.len() as u32;
                order.extend_from_slice(sep);
                end[me as usize] = order.len() as u32;
            }
        }
    }

    emit(
        top,
        INVALID,
        leaf_nds,
        &mut order,
        &mut parent,
        &mut begin,
        &mut own_begin,
        &mut end,
    );
    assert_eq!(order.len(), n, "two-level order is not a permutation");
    let tree = SeparatorTree {
        parent: Cow::Owned(parent),
        begin: Cow::Owned(begin),
        own_begin: Cow::Owned(own_begin),
        end: Cow::Owned(end),
    };
    debug_assert_eq!(tree.validate(n), Ok(()));
    NestedDissection { order, tree }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{build, dijkstra::Dijkstra, generate, rng::Rng};
    use cch::{Metric, Query};

    #[test]
    fn two_level_grid_exact_and_deterministic() {
        let mut rng = Rng::new(42);
        let g = generate::EdgeList::grid(&mut rng, 30, 30, 0.95, 0.1).into_graph();
        let w = generate::random_metric(&mut rng, g.edge_count(), 1000, 0.0, 0.05);
        let cfg1 = OrderConfig {
            region_size: 250,
            threads: 1,
            ..OrderConfig::default()
        };
        let cfg4 = OrderConfig {
            region_size: 250,
            threads: 4,
            ..OrderConfig::default()
        };
        let (cch1, _) = build(&g, &cfg1);
        let (cch4, _) = build(&g, &cfg4);
        assert_eq!(cch1.validate(), Ok(()));
        assert_eq!(
            cch1, cch4,
            "two-level must be bit-identical across thread counts"
        );

        let mut m = Metric::new(&cch1);
        m.customize(&cch1, &w).unwrap();
        let mut q = Query::new(&cch1);
        let mut dij = Dijkstra::new(g.node_count());
        for s in (0..g.node_count() as u32).step_by(37) {
            for t in (0..g.node_count() as u32).step_by(53) {
                let d_cch = q.distance(&cch1, &m, s, t);
                let d_dij = dij.run(&g, &w, s, Some(t));
                assert_eq!(d_cch, d_dij, "mismatch for ({s}, {t})");
            }
        }
    }

    #[test]
    fn two_level_bridge_and_disconnected_exact() {
        // Two 20x20 "continents" connected by 2 narrow bridges (like Suez/Darien),
        // plus a disconnected 8x8 island.
        let (w1, h1) = (20u32, 20u32);
        let n1 = (w1 * h1) as usize;
        let (w2, h2) = (20u32, 20u32);
        let n2 = (w2 * h2) as usize;
        let (w3, h3) = (8u32, 8u32);
        let n3 = (w3 * h3) as usize;
        let n = n1 + n2 + n3;
        let mut edges: Vec<(u32, u32)> = Vec::new();
        let mut lon = vec![0i32; n];
        let mut lat = vec![0i32; n];
        let mut add_grid = |base: usize, w: u32, h: u32, ox: i32, oy: i32| {
            for y in 0..h {
                for x in 0..w {
                    let u = (base + (y * w + x) as usize) as u32;
                    lon[u as usize] = ox + (x as i32) * 10_000;
                    lat[u as usize] = oy + (y as i32) * 10_000;
                    if x + 1 < w {
                        let v = u + 1;
                        edges.push((u, v));
                        edges.push((v, u));
                    }
                    if y + 1 < h {
                        let v = u + w;
                        edges.push((u, v));
                        edges.push((v, u));
                    }
                }
            }
        };
        add_grid(0, w1, h1, 0, 0);
        add_grid(n1, w2, h2, 500_000, 0);
        add_grid(n1 + n2, w3, h3, 0, 500_000);
        // Two narrow cross-continental bridges.
        let b1_l = (5 * w1 + (w1 - 1)) as u32;
        let b1_r = (n1 as u32) + 5 * w2;
        let b2_l = (14 * w1 + (w1 - 1)) as u32;
        let b2_r = (n1 as u32) + 14 * w2;
        for (u, v) in [(b1_l, b1_r), (b1_r, b1_l), (b2_l, b2_r), (b2_r, b2_l)] {
            edges.push((u, v));
        }
        let (mut g, _) = cch::Graph::from_edges(n, &edges, lon, lat).unwrap();
        let w: Vec<u32> = (0..g.edge_count()).map(|i| 10 + (i as u32 % 17)).collect();
        g.set_attr("weight", w.clone()).unwrap();

        let cfg = OrderConfig {
            region_size: 200,
            threads: 4,
            ..OrderConfig::default()
        };
        let (cch, _) = build(&g, &cfg);
        assert_eq!(cch.validate(), Ok(()));
        let mut m = Metric::new(&cch);
        m.customize(&cch, &w).unwrap();
        let mut q = Query::new(&cch);
        let mut dij = Dijkstra::new(n);
        // Cross-continent, intra-continent, and island pairs.
        for &s in &[
            0u32,
            100,
            399,
            n1 as u32,
            (n1 + 200) as u32,
            (n1 + n2) as u32,
        ] {
            for &t in &[
                15u32,
                350,
                (n1 + 10) as u32,
                (n1 + 399) as u32,
                (n1 + n2 + 63) as u32,
            ] {
                assert_eq!(
                    q.distance(&cch, &m, s, t),
                    dij.run(&g, &w, s, Some(t)),
                    "cross-continent mismatch ({s}, {t})"
                );
            }
        }
    }
}
