//! Contraction: chordal completion of the undirected graph along an order.
//!
//! Eliminating node `x` makes its upward neighbourhood `N⁺(x)` a clique.
//! Instead of inserting that clique, it is enough to merge `N⁺(x) \ {p}`
//! into `N⁺(p)` where `p = min N⁺(x)` is `x`'s elimination-tree parent: the
//! rest of the clique appears when `p` and its ancestors are eliminated in
//! turn. So, in increasing rank order,
//!
//! ```text
//! N⁺(x) = original upward neighbours of x  ∪  ⋃ over children c of x of N⁺(c) \ {x}
//! ```
//!
//! and each finished list is appended to the flat upward CSR. Each arc is
//! read once more when its tail's parent is processed, so the cost is
//! O(arcs · log(degree)) for sorting, with a per-node stamp array for
//! deduplication and no per-node allocation.

use crate::order::NestedDissection;
use crate::undirected::SymGraph;
use cch::topology::{DIR_DOWN, DIR_NONE, DIR_UP};
use cch::{Cch, Graph, INVALID, SeparatorTree};
use std::borrow::Cow;
use std::collections::BinaryHeap;
use std::sync::atomic::{AtomicUsize, Ordering as AtomicOrdering};

/// Builds the CCH topology of `graph` for the order and tree in `nd`.
/// `sym` must be `SymGraph::from_graph(graph)`.
pub fn contract(graph: &Graph, sym: &SymGraph, nd: &NestedDissection) -> Cch<'static> {
    contract_with_order(graph, sym, &nd.order, nd.tree.clone())
}

/// Same as [`contract`] with an explicit order (rank → node) and tree.
pub fn contract_with_order(
    graph: &Graph,
    sym: &SymGraph,
    order: &[u32],
    tree: SeparatorTree<'static>,
) -> Cch<'static> {
    contract_owned(graph, None, None, sym.clone(), order.to_vec(), tree)
}

/// Low-memory contraction: consumes `sym` and `order`, drops `sym` and
/// elimination scratch before allocating the downward index and edge map, and
/// maps `graph`'s edges directly into the global id space when `keep` / `vertex`
/// describe a profile-group subgraph (zero intermediate `Graph` or `expand`
/// copies).
pub fn contract_owned(
    graph: &Graph,
    keep: Option<&[bool]>,
    vertex: Option<&[u32]>,
    sym: SymGraph,
    order: Vec<u32>,
    tree: SeparatorTree<'static>,
) -> Cch<'static> {
    contract_owned_with_threads(graph, keep, vertex, sym, order, tree, 1)
}

/// Parallel chordal completion over disjoint subtrees of `tree`, producing
/// bit-for-bit identical `(up_first_out, up_head, parent)` to the sequential
/// algorithm while bounding per-worker stamp memory to `O(subtree_size)`.
fn chordal_complete_parallel(
    sym_opt: &mut Option<SymGraph>,
    order: &[u32],
    local_rank: &[u32],
    tree: &SeparatorTree<'_>,
    threads: usize,
) -> Option<(Vec<u32>, Vec<u32>, Vec<u32>)> {
    let n = order.len();
    let k = tree.len();
    if threads <= 1 || n < 65_536 || k <= 1 {
        return None;
    }
    let sym = sym_opt.as_ref().unwrap();

    // Build children linked lists of the separator tree.
    let mut tree_first_child = vec![INVALID; k];
    let mut tree_next_sibling = vec![INVALID; k];
    for i in (1..k).rev() {
        let p = tree.parent[i] as usize;
        tree_next_sibling[i] = tree_first_child[p];
        tree_first_child[p] = i as u32;
    }

    // Greedily split the largest subtrees until we have ~4 * threads disjoint
    // frontier subtrees, leaving only a small set of expanded ancestor separators.
    let target = (4 * threads).max(8);
    let min_split = (n / (target * 2)).clamp(8_192, 65_536) as u32;
    let mut is_expanded = vec![false; k];
    let mut heap: BinaryHeap<(u32, u32)> = BinaryHeap::new();
    heap.push((tree.end[0] - tree.begin[0], 0));
    while heap.len() < target {
        let Some(&(sz, t)) = heap.peek() else {
            break;
        };
        if sz < min_split || tree_first_child[t as usize] == INVALID {
            break;
        }
        heap.pop();
        is_expanded[t as usize] = true;
        let mut c = tree_first_child[t as usize];
        while c != INVALID {
            let csz = tree.end[c as usize] - tree.begin[c as usize];
            if csz > 0 {
                heap.push((csz, c));
            }
            c = tree_next_sibling[c as usize];
        }
    }
    if heap.len() <= 1 {
        return None;
    }

    let mut frontier: Vec<u32> = heap.into_iter().map(|(_, t)| t).collect();
    frontier.sort_unstable_by_key(|&t| tree.begin[t as usize]);
    let nf = frontier.len();

    // Schedule largest frontier subtrees first to minimize tail stragglers.
    let mut work_order: Vec<usize> = (0..nf).collect();
    work_order.sort_unstable_by(|&a, &b| {
        let ta = frontier[a] as usize;
        let tb = frontier[b] as usize;
        (tree.end[tb] - tree.begin[tb])
            .cmp(&(tree.end[ta] - tree.begin[ta]))
            .then_with(|| a.cmp(&b))
    });

    struct SubResult {
        lo: u32,
        up_off: Vec<u32>,
        up_head: Vec<u32>,
        parent: Vec<u32>,
        ext_children: Vec<(u32, u32)>,
    }

    let mut sub_results: Vec<Option<SubResult>> = (0..nf).map(|_| None).collect();
    let res_mu = std::sync::Mutex::new(&mut sub_results);
    let next_job = AtomicUsize::new(0);

    std::thread::scope(|s| {
        for _ in 0..threads.min(nf) {
            s.spawn(|| {
                let mut buf: Vec<u32> = Vec::new();
                loop {
                    let wi = next_job.fetch_add(1, AtomicOrdering::Relaxed);
                    if wi >= nf {
                        break;
                    }
                    let fi = work_order[wi];
                    let t = frontier[fi] as usize;
                    let lo = tree.begin[t];
                    let hi = tree.end[t];
                    let local_n = (hi - lo) as usize;

                    // Collect own-rank ranges of ancestors of `t` (strictly >= hi).
                    let mut anc_ranges: Vec<(u32, u32, u32)> = Vec::new();
                    let mut anc_total = 0u32;
                    let mut p = tree.parent[t];
                    while p != INVALID {
                        let pi = p as usize;
                        let a_lo = tree.own_begin[pi];
                        let a_hi = tree.end[pi];
                        if a_lo < a_hi {
                            anc_ranges.push((a_lo, a_hi, local_n as u32 + anc_total));
                            anc_total += a_hi - a_lo;
                        }
                        p = tree.parent[pi];
                    }

                    let mut stamp = vec![INVALID; local_n + anc_total as usize];
                    let mut first_child = vec![INVALID; local_n];
                    let mut next_sibling = vec![INVALID; local_n];
                    let mut up_off = Vec::with_capacity(local_n + 1);
                    up_off.push(0u32);
                    let mut up_head = Vec::with_capacity(local_n * 3);
                    let mut parent = vec![INVALID; local_n];
                    let mut ext_children: Vec<(u32, u32)> = Vec::new();

                    let stamp_slot = |y: u32| -> usize {
                        if y < hi {
                            (y - lo) as usize
                        } else {
                            for &(a_lo, a_hi, off) in &anc_ranges {
                                if y >= a_lo && y < a_hi {
                                    return (off + (y - a_lo)) as usize;
                                }
                            }
                            unreachable!(
                                "arc ({y}) outside subtree [{lo}..{hi}) and its ancestors"
                            );
                        }
                    };

                    for x in lo..hi {
                        let lx = (x - lo) as usize;
                        buf.clear();
                        for &v in sym.neighbors(order[x as usize]) {
                            let y = local_rank[v as usize];
                            if y > x {
                                let sl = stamp_slot(y);
                                if stamp[sl] != x {
                                    stamp[sl] = x;
                                    buf.push(y);
                                }
                            }
                        }
                        let mut c = first_child[lx];
                        while c != INVALID {
                            let lc = (c - lo) as usize;
                            let b = up_off[lc] as usize;
                            let e = up_off[lc + 1] as usize;
                            for &y in &up_head[b..e] {
                                if y != x {
                                    let sl = stamp_slot(y);
                                    if stamp[sl] != x {
                                        stamp[sl] = x;
                                        buf.push(y);
                                    }
                                }
                            }
                            c = next_sibling[lc];
                        }
                        buf.sort_unstable();
                        up_head.extend_from_slice(&buf);
                        up_off.push(up_head.len() as u32);
                        if let Some(&par) = buf.first() {
                            parent[lx] = par;
                            if par < hi {
                                let lp = (par - lo) as usize;
                                next_sibling[lx] = first_child[lp];
                                first_child[lp] = x;
                            } else {
                                ext_children.push((par, x));
                            }
                        }
                    }

                    res_mu.lock().unwrap()[fi] = Some(SubResult {
                        lo,
                        up_off,
                        up_head,
                        parent,
                        ext_children,
                    });
                }
            });
        }
    });

    let subs: Vec<SubResult> = sub_results.into_iter().map(|o| o.unwrap()).collect();

    // Collect expanded ancestor own-rank ranges in ascending rank order.
    let mut anc_segs: Vec<(u32, u32)> = Vec::new();
    for i in 0..k {
        if is_expanded[i] && tree.own_begin[i] < tree.end[i] {
            anc_segs.push((tree.own_begin[i], tree.end[i]));
        }
    }
    anc_segs.sort_unstable_by_key(|&(a_lo, _)| a_lo);

    // Map ancestor ranks to compact indices `0..anc_total`.
    let mut anc_seg_off: Vec<(u32, u32, usize)> = Vec::with_capacity(anc_segs.len());
    let mut anc_ranks: Vec<u32> = Vec::new();
    for &(a_lo, a_hi) in &anc_segs {
        anc_seg_off.push((a_lo, a_hi, anc_ranks.len()));
        anc_ranks.extend(a_lo..a_hi);
    }
    let anc_total = anc_ranks.len();

    let anc_slot = |r: u32| -> usize {
        let i = anc_seg_off.partition_point(|&(a_lo, _, _)| a_lo <= r) - 1;
        let (a_lo, a_hi, off) = anc_seg_off[i];
        debug_assert!(r >= a_lo && r < a_hi);
        off + (r - a_lo) as usize
    };

    // Group frontier external children by their ancestor parent slot.
    let mut anc_ext_children: Vec<Vec<(usize, u32)>> = vec![Vec::new(); anc_total];
    for (si, sub) in subs.iter().enumerate() {
        for &(par, child) in &sub.ext_children {
            anc_ext_children[anc_slot(par)].push((si, child));
        }
    }

    // Finish the tiny set of ancestor separator nodes sequentially in ascending rank order.
    let mut anc_own_children: Vec<Vec<usize>> = vec![Vec::new(); anc_total];
    let mut anc_up_off = Vec::with_capacity(anc_total + 1);
    anc_up_off.push(0u32);
    let mut anc_up_head: Vec<u32> = Vec::new();
    let mut anc_parent = vec![INVALID; anc_total];
    let mut anc_stamp = vec![INVALID; anc_total];
    let mut buf: Vec<u32> = Vec::new();

    for (ai, &x) in anc_ranks.iter().enumerate() {
        buf.clear();
        for &v in sym.neighbors(order[x as usize]) {
            let y = local_rank[v as usize];
            if y > x {
                let sl = anc_slot(y);
                if anc_stamp[sl] != x {
                    anc_stamp[sl] = x;
                    buf.push(y);
                }
            }
        }
        for &(si, c) in &anc_ext_children[ai] {
            let sub = &subs[si];
            let lc = (c - sub.lo) as usize;
            let b = sub.up_off[lc] as usize;
            let e = sub.up_off[lc + 1] as usize;
            for &y in &sub.up_head[b..e] {
                if y != x {
                    let sl = anc_slot(y);
                    if anc_stamp[sl] != x {
                        anc_stamp[sl] = x;
                        buf.push(y);
                    }
                }
            }
        }
        for &cai in &anc_own_children[ai] {
            let b = anc_up_off[cai] as usize;
            let e = anc_up_off[cai + 1] as usize;
            for &y in &anc_up_head[b..e] {
                if y != x {
                    let sl = anc_slot(y);
                    if anc_stamp[sl] != x {
                        anc_stamp[sl] = x;
                        buf.push(y);
                    }
                }
            }
        }
        buf.sort_unstable();
        anc_up_head.extend_from_slice(&buf);
        anc_up_off.push(anc_up_head.len() as u32);
        if let Some(&par) = buf.first() {
            anc_parent[ai] = par;
            anc_own_children[anc_slot(par)].push(ai);
        }
    }

    // Merge frontier and ancestor segments in ascending rank order into final CSR.
    // Free `sym` and ancestor scratch before allocating the full CSR, and drop each
    // frontier subtree as soon as it is copied into `up_head` to cut Planet peak RSS.
    let _ = sym_opt.take();
    drop(anc_ext_children);
    drop(anc_own_children);
    drop(anc_stamp);
    drop(buf);
    enum Seg {
        Sub(usize),
        Anc(usize),
    }
    let mut segs: Vec<(u32, Seg)> = Vec::with_capacity(nf + anc_seg_off.len());
    for (si, sub) in subs.iter().enumerate() {
        segs.push((sub.lo, Seg::Sub(si)));
    }
    for (ai, &(a_lo, _, _)) in anc_seg_off.iter().enumerate() {
        segs.push((a_lo, Seg::Anc(ai)));
    }
    segs.sort_unstable_by_key(|&(lo, _)| lo);

    let mut total_arcs: usize = anc_up_head.len();
    for sub in &subs {
        total_arcs += sub.up_head.len();
    }
    assert!(total_arcs < INVALID as usize, "too many arcs for u32 ids");
    let mut subs: Vec<Option<SubResult>> = subs.into_iter().map(Some).collect();

    let mut up_first_out = Vec::with_capacity(n + 1);
    up_first_out.push(0u32);
    let mut up_head = Vec::with_capacity(total_arcs);
    let mut parent = Vec::with_capacity(n);

    for (_, seg) in segs {
        let base_arc = up_head.len() as u32;
        match seg {
            Seg::Sub(si) => {
                let sub = subs[si].take().unwrap();
                for &off in &sub.up_off[1..] {
                    up_first_out.push(base_arc + off);
                }
                up_head.extend_from_slice(&sub.up_head);
                parent.extend_from_slice(&sub.parent);
                drop(sub);
            }
            Seg::Anc(si) => {
                let (a_lo, a_hi, off0) = anc_seg_off[si];
                let len = (a_hi - a_lo) as usize;
                let h0 = anc_up_off[off0] as usize;
                let h1 = anc_up_off[off0 + len] as usize;
                for i in 1..=len {
                    up_first_out.push(base_arc + (anc_up_off[off0 + i] - anc_up_off[off0]));
                }
                up_head.extend_from_slice(&anc_up_head[h0..h1]);
                parent.extend_from_slice(&anc_parent[off0..off0 + len]);
            }
        }
    }
    debug_assert_eq!(up_first_out.len(), n + 1);
    debug_assert_eq!(parent.len(), n);
    debug_assert_eq!(up_head.len(), total_arcs);
    Some((up_first_out, up_head, parent))
}

/// Low-memory contraction using `threads` worker threads for disjoint subtree
/// chordal completion and original-edge mapping (bit-identical for any thread count).
pub fn contract_owned_with_threads(
    graph: &Graph,
    keep: Option<&[bool]>,
    vertex: Option<&[u32]>,
    sym: SymGraph,
    mut order: Vec<u32>,
    tree: SeparatorTree<'static>,
    threads: usize,
) -> Cch<'static> {
    let threads = if threads == 0 {
        std::thread::available_parallelism().map_or(1, |p| p.get())
    } else {
        threads
    };
    let gn = graph.node_count();
    let n = order.len();
    assert_eq!(sym.node_count(), n);
    if let Some(v) = vertex {
        assert_eq!(v.len(), n);
    } else {
        assert_eq!(gn, n);
    }
    let mut local_rank = vec![INVALID; n];
    for (x, &u) in order.iter().enumerate() {
        assert!(
            local_rank[u as usize] == INVALID,
            "order is not a permutation"
        );
        local_rank[u as usize] = x as u32;
    }

    // Chordal completion (parallel over disjoint SeparatorTree subtrees when large).
    let mut sym_opt = Some(sym);
    let (up_first_out, mut up_head, parent) = if let Some(res) =
        chordal_complete_parallel(&mut sym_opt, &order, &local_rank, &tree, threads)
    {
        res
    } else {
        let sym = sym_opt.take().unwrap();
        let mut up_first_out = Vec::with_capacity(n + 1);
        up_first_out.push(0u32);
        let mut up_head: Vec<u32> = Vec::with_capacity(sym.adj.len());
        let mut parent = vec![INVALID; n];
        let mut first_child = vec![INVALID; n];
        let mut next_sibling = vec![INVALID; n];
        let mut stamp = vec![INVALID; n];
        let mut buf: Vec<u32> = Vec::new();
        for x in 0..n as u32 {
            buf.clear();
            for &v in sym.neighbors(order[x as usize]) {
                let y = local_rank[v as usize];
                if y > x && stamp[y as usize] != x {
                    stamp[y as usize] = x;
                    buf.push(y);
                }
            }
            let mut c = first_child[x as usize];
            while c != INVALID {
                let (b, e) = (
                    up_first_out[c as usize] as usize,
                    up_first_out[c as usize + 1] as usize,
                );
                for y in up_head[b..e].iter().copied() {
                    if y != x && stamp[y as usize] != x {
                        stamp[y as usize] = x;
                        buf.push(y);
                    }
                }
                c = next_sibling[c as usize];
            }
            buf.sort_unstable();
            up_head.extend_from_slice(&buf);
            assert!(
                up_head.len() < INVALID as usize,
                "too many arcs for u32 ids"
            );
            up_first_out.push(up_head.len() as u32);
            if let Some(&p) = buf.first() {
                parent[x as usize] = p;
                next_sibling[x as usize] = first_child[p as usize];
                first_child[p as usize] = x;
            }
        }
        (up_first_out, up_head, parent)
    };

    // Release symmetric graph (if sequential path ran) before allocating the
    // downward transpose and original-edge map.
    drop(sym_opt);
    up_head.shrink_to_fit();
    let rank = match vertex {
        None => local_rank,
        Some(vmap) => {
            drop(local_rank);
            for u in &mut order {
                *u = vmap[*u as usize];
            }
            let mut global_rank = vec![INVALID; gn];
            for (x, &u) in order.iter().enumerate() {
                global_rank[u as usize] = x as u32;
            }
            global_rank
        }
    };
    crate::trim();
    let a = up_head.len();

    // Downward index (transpose), tails ascending per head.
    let mut down_first_out = vec![0u32; n + 1];
    for &y in &up_head {
        down_first_out[y as usize + 1] += 1;
    }
    for i in 0..n {
        down_first_out[i + 1] += down_first_out[i];
    }
    let mut next: Vec<u32> = down_first_out[..n].to_vec();
    let mut down_tail = vec![0u32; a];
    let mut down_arc = vec![0u32; a];
    for z in 0..n {
        let arcs = up_first_out[z] as usize..up_first_out[z + 1] as usize;
        for (arc, &y) in arcs.clone().zip(&up_head[arcs]) {
            let y = y as usize;
            let k = next[y] as usize;
            next[y] += 1;
            down_tail[k] = z as u32;
            down_arc[k] = arc as u32;
        }
    }
    drop(next);

    // Original edge → arc and direction (parallel over vertex ranges).
    let m = graph.edge_count();
    let mut edge_arc = vec![INVALID; m];
    let mut edge_dir = vec![DIR_NONE; m];
    if threads > 1 && m >= 65_536 && gn > 0 {
        let chunks = threads.min(gn);
        let mut u_bounds: Vec<usize> = Vec::with_capacity(chunks + 1);
        u_bounds.push(0);
        for c in 1..chunks {
            let target_e = (m as u64 * c as u64 / chunks as u64) as u64;
            let u = graph.first_out[..gn].partition_point(|&off| u64::from(off) < target_e);
            u_bounds.push(u.min(gn));
        }
        u_bounds.push(gn);

        let rank_ref = &rank;
        let up_fo_ref = &up_first_out;
        let up_hd_ref = &up_head;
        let mut rem_arc = edge_arc.as_mut_slice();
        let mut rem_dir = edge_dir.as_mut_slice();
        let mut tasks: Vec<(usize, usize, usize, &mut [u32], &mut [u8])> =
            Vec::with_capacity(chunks);
        for c in 0..chunks {
            let u0 = u_bounds[c];
            let u1 = u_bounds[c + 1];
            let e0 = graph.first_out[u0] as usize;
            let e1 = graph.first_out[u1] as usize;
            let len = e1 - e0;
            let (a_slice, a_rest) = rem_arc.split_at_mut(len);
            let (d_slice, d_rest) = rem_dir.split_at_mut(len);
            rem_arc = a_rest;
            rem_dir = d_rest;
            if u0 < u1 {
                tasks.push((u0, u1, e0, a_slice, d_slice));
            }
        }
        std::thread::scope(|s| {
            for (u0, u1, e0, a_slice, d_slice) in tasks {
                s.spawn(move || {
                    for u in u0..u1 {
                        let ru = rank_ref[u];
                        if ru == INVALID {
                            continue;
                        }
                        for e in graph.out_edges(u as u32) {
                            if let Some(k) = keep
                                && !k[e]
                            {
                                continue;
                            }
                            let rv = rank_ref[graph.head[e] as usize];
                            if ru == rv {
                                continue;
                            }
                            let (lo, hi) = (ru.min(rv), ru.max(rv));
                            let r = up_fo_ref[lo as usize] as usize
                                ..up_fo_ref[lo as usize + 1] as usize;
                            let i = up_hd_ref[r.clone()]
                                .binary_search(&hi)
                                .expect("original edge missing from the chordal graph");
                            let idx = e - e0;
                            a_slice[idx] = (r.start + i) as u32;
                            d_slice[idx] = if ru < rv { DIR_UP } else { DIR_DOWN };
                        }
                    }
                });
            }
        });
    } else {
        for u in 0..gn as u32 {
            let ru = rank[u as usize];
            if ru == INVALID {
                continue;
            }
            for e in graph.out_edges(u) {
                if let Some(k) = keep
                    && !k[e]
                {
                    continue;
                }
                let rv = rank[graph.head[e] as usize];
                if ru == rv {
                    continue;
                }
                let (lo, hi) = (ru.min(rv), ru.max(rv));
                let r = up_first_out[lo as usize] as usize..up_first_out[lo as usize + 1] as usize;
                let i = up_head[r.clone()]
                    .binary_search(&hi)
                    .expect("original edge missing from the chordal graph");
                edge_arc[e] = (r.start + i) as u32;
                edge_dir[e] = if ru < rv { DIR_UP } else { DIR_DOWN };
            }
        }
    }

    let cch = Cch {
        order: Cow::Owned(order),
        rank: Cow::Owned(rank),
        up_first_out: Cow::Owned(up_first_out),
        up_head: Cow::Owned(up_head),
        parent: Cow::Owned(parent),
        down_first_out: Cow::Owned(down_first_out),
        down_tail: Cow::Owned(down_tail),
        down_arc: Cow::Owned(down_arc),
        edge_arc: Cow::Owned(edge_arc),
        edge_dir: Cow::Owned(edge_dir),
        tree,
    };
    debug_assert_eq!(cch.validate(), Ok(()));
    cch
}
