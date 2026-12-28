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
    // Prefix offsets for `top` ranges so each worker only allocates
    // `(range_len + top_total)` scratch instead of `O(N)` (~1.2 GB/thread on Planet).
    let mut top_off: Vec<u32> = Vec::with_capacity(top.len() + 1);
    let mut top_total = 0u32;
    for &(tb, te) in &top {
        top_off.push(top_total);
        top_total += te - tb;
    }
    top_off.push(top_total);
    let top_ref = &top;
    let top_off_ref = &top_off;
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
                                let idx = top_ref.partition_point(|&(_, te)| te <= y);
                                if idx < top_ref.len() {
                                    let (tb, te) = top_ref[idx];
                                    if y >= tb && y < te {
                                        return Some(
                                            local_len + (top_off_ref[idx] + (y - tb)) as usize,
                                        );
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
