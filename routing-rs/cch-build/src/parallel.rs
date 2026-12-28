//! Parallel customisation (native only): disjoint subtrees of the separator
//! tree have disjoint rank ranges and disjoint arc ranges, and the lower
//! triangles of their arcs stay inside them, so they are customised by
//! independent threads; the separators above them are then customised in
//! ascending rank order, as usual. The result is the sequential one, bit for
//! bit (same candidates per arc, same tie-breaking).

use cch::customize::{How, Metric, Pair, Up, relax, relax_mapped};
use cch::{Cch, Error, INVALID};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

/// Rank ranges of independent subtrees (ascending, disjoint) chosen by
/// splitting the largest subtree until there are `tasks` of them or the
/// largest is smaller than `min_size`; and the rank ranges owned by the tree
/// nodes split along the way (the "top", in ascending order).
pub fn plan(cch: &Cch, tasks: usize, min_size: u32) -> (Vec<(u32, u32)>, Vec<(u32, u32)>) {
    let t = &cch.tree;
    if t.is_empty() {
        return (Vec::new(), Vec::new());
    }
    let mut children: Vec<Vec<u32>> = vec![Vec::new(); t.len()];
    for i in 1..t.len() {
        children[t.parent[i] as usize].push(i as u32);
    }
    let size = |i: u32| t.end[i as usize] - t.begin[i as usize];
    let mut open: Vec<u32> = vec![0];
    let mut top: Vec<(u32, u32)> = Vec::new();
    loop {
        let Some((k, &big)) = open
            .iter()
            .enumerate()
            .filter(|(_, i)| !children[**i as usize].is_empty())
            .max_by_key(|(_, i)| (size(**i), u32::MAX - **i))
        else {
            break;
        };
        if open.len() >= tasks || size(big) < min_size {
            break;
        }
        open.swap_remove(k);
        open.extend_from_slice(&children[big as usize]);
        if t.own_begin[big as usize] < t.end[big as usize] {
            top.push((t.own_begin[big as usize], t.end[big as usize]));
        }
    }
    let mut ranges: Vec<(u32, u32)> = open
        .iter()
        .map(|&i| (t.begin[i as usize], t.end[i as usize]))
        .filter(|r| r.0 < r.1)
        .collect();
    ranges.sort_unstable();
    top.sort_unstable();
    (ranges, top)
}

/// Customises `metric` for `weights` with `threads` threads (see the module
/// documentation). Same result as [`Metric::customize`].
pub fn customize(
    cch: &Cch,
    metric: &mut Metric,
    weights: &[u32],
    threads: usize,
) -> Result<(), Error> {
    let threads = crate::resolve_threads(threads);
    if threads <= 1 {
        return metric.customize(cch, weights);
    }
    metric.init(cch, weights)?;
    let (ranges, top) = plan(cch, 8 * threads, 2048);
    let up = Up::of(cch);
    let (w, how, node_arc) = metric.parts_mut();
    // 2-level sparse page table mapping `top` separator vertices `y -> slot`
    // in O(1) (shared read-only across all workers, <10 MB even on Planet) so
    // `relax_mapped`'s inner triangle loop never binary-searches `top`, while
    // each worker still only allocates `(range_len + top_total)` scratch.
    const PAGE_SHIFT: u32 = 10;
    const PAGE_SIZE: usize = 1 << PAGE_SHIFT;
    const PAGE_MASK: usize = PAGE_SIZE - 1;
    let n_nodes = cch.node_count();
    let mut top_page_dir: Vec<u32> = vec![INVALID; n_nodes.div_ceil(PAGE_SIZE)];
    let mut top_pages: Vec<u32> = Vec::new();
    let mut top_total = 0u32;
    for &(tb, te) in &top {
        for y in tb..te {
            let pg = (y >> PAGE_SHIFT) as usize;
            let base = if top_page_dir[pg] == INVALID {
                let b_off = top_pages.len() as u32;
                top_page_dir[pg] = b_off;
                top_pages.resize(top_pages.len() + PAGE_SIZE, INVALID);
                b_off
            } else {
                top_page_dir[pg]
            };
            top_pages[base as usize + (y as usize & PAGE_MASK)] = top_total;
            top_total += 1;
        }
    }
    let top_page_dir_ref = &top_page_dir;
    let top_pages_ref = &top_pages;
    {
        // Disjoint arc slices, one per range.
        let mut slices: Vec<Mutex<Option<(u32, u32, usize, &mut [Pair], &mut [[How; 2]])>>> =
            Vec::new();
        let (mut wr, mut hr): (&mut [Pair], &mut [[How; 2]]) = (&mut w[..], &mut how[..]);
        let mut at = 0usize;
        for &(b, e) in &ranges {
            let (ab, ae) = (
                cch.up_first_out[b as usize] as usize,
                cch.up_first_out[e as usize] as usize,
            );
            let (_, rest) = std::mem::take(&mut wr).split_at_mut(ab - at);
            let (mine, rest) = rest.split_at_mut(ae - ab);
            wr = rest;
            let (_, hrest) = std::mem::take(&mut hr).split_at_mut(ab - at);
            let (hmine, hrest) = hrest.split_at_mut(ae - ab);
            hr = hrest;
            at = ae;
            slices.push(Mutex::new(Some((b, e, ab, mine, hmine))));
        }
        // Largest first, for balance.
        let mut todo: Vec<usize> = (0..slices.len()).collect();
        todo.sort_by_key(|&i| {
            let (b, e) = ranges[i];
            std::cmp::Reverse(cch.up_first_out[e as usize] - cch.up_first_out[b as usize])
        });
        let next = AtomicUsize::new(0);
        let failed = Mutex::new(None);
        std::thread::scope(|s| {
            for _ in 0..threads.min(todo.len()) {
                s.spawn(|| {
                    let mut scratch: Vec<u32> = Vec::new();
                    loop {
                        let k = next.fetch_add(1, Ordering::Relaxed);
                        let Some(&i) = todo.get(k) else { break };
                        let Some((b, e, ab, ws, hs)) = slices[i].lock().unwrap().take() else {
                            continue;
                        };
                        let local_len = (e - b) as usize;
                        let need = local_len + top_total as usize;
                        if scratch.len() < need {
                            scratch.resize(need, INVALID);
                        }
                        let slot = |y: u32| -> Option<usize> {
                            if y >= b && y < e {
                                Some((y - b) as usize)
                            } else {
                                let base = *top_page_dir_ref.get((y >> PAGE_SHIFT) as usize)?;
                                if base != INVALID {
                                    let s = top_pages_ref[base as usize + (y as usize & PAGE_MASK)];
                                    if s != INVALID {
                                        return Some(local_len + s as usize);
                                    }
                                }
                                None
                            }
                        };
                        if let Err(err) = relax_mapped::<false>(
                            &up,
                            b..e,
                            ab,
                            ws,
                            hs,
                            &mut scratch[..need],
                            |z| z,
                            slot,
                        ) {
                            *failed.lock().unwrap() = Some(err);
                        }
                    }
                });
            }
        });
        if let Some(err) = failed.into_inner().unwrap() {
            node_arc.fill(INVALID);
            return Err(err);
        }
    }
    for (b, e) in top {
        relax::<false>(&up, b..e, 0, w, how, node_arc, |z| z)?;
    }
    Ok(())
}
