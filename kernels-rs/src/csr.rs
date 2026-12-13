//! Lock-free parallel CSR graph construction kernels (degree counting,
//! atomic arc scatter, and unsigned-u32 canonical tail sorting).

use std::sync::atomic::{AtomicU32, Ordering};

/// Atomically increments `deg[tails[i]]` for `i` in `0..len`.
///
/// # Safety
/// Every `tails[i]` (as `u32 as usize`) must be in bounds of `deg`, and `deg`
/// must be 4-byte aligned with no non-atomic concurrent writes.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_csr_add_degrees(tails: *const i32, len: usize, deg: *mut i32) {
    if len == 0 {
        return;
    }
    let deg_atomic = deg as *const AtomicU32;
    for i in 0..len {
        let u = unsafe { *tails.add(i) } as u32 as usize;
        unsafe { (*deg_atomic.add(u)).fetch_add(1, Ordering::Relaxed) };
    }
}

/// Scatters `len` packed arcs into CSR output arrays using atomic per-tail cursors.
///
/// Metric `p` of arc `i` is read from `w_flat[p * w_stride + i]` and written to
/// `out_metric_ptrs[p][a]`, where `a = first_out[u] + cursor[u].fetch_add(1)`.
///
/// # Safety
/// All pointers must be valid for their respective ranges, and total arcs
/// scattered per tail must match `first_out[u + 1] - first_out[u]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_csr_scatter_arcs(
    tails: *const i32,
    heads: *const i32,
    lengths: *const i32,
    arc_edges: *const i32,
    w_flat: *const i32,
    w_stride: usize,
    np: usize,
    len: usize,
    first_out: *const i64,
    cursor: *mut i32,
    out_head: *mut i32,
    out_length: *mut i32,
    out_arc_edge: *mut i32,
    out_metric_ptrs: *const i64,
) {
    if len == 0 {
        return;
    }
    let cur_atomic = cursor as *const AtomicU32;
    // Cache up to 8 metric output pointers on the stack to avoid repeated indirections.
    let mut m_stack = [std::ptr::null_mut::<i32>(); 8];
    let mut m_vec = Vec::new();
    let m_ptrs: &[*mut i32] = if np <= 8 {
        for p in 0..np {
            m_stack[p] = unsafe { *out_metric_ptrs.add(p) } as *mut i32;
        }
        &m_stack[..np]
    } else {
        m_vec.reserve_exact(np);
        for p in 0..np {
            m_vec.push(unsafe { *out_metric_ptrs.add(p) } as *mut i32);
        }
        &m_vec[..]
    };

    for i in 0..len {
        let u = unsafe { *tails.add(i) } as u32 as usize;
        let k = unsafe { (*cur_atomic.add(u)).fetch_add(1, Ordering::Relaxed) } as usize;
        let a = (unsafe { *first_out.add(u) } as usize) + k;
        unsafe {
            *out_head.add(a) = *heads.add(i);
            *out_length.add(a) = *lengths.add(i);
            if !out_arc_edge.is_null() {
                *out_arc_edge.add(a) = *arc_edges.add(i);
            }
            for p in 0..np {
                *m_ptrs[p].add(a) = *w_flat.add(p * w_stride + i);
            }
        }
    }
}

/// Canonicalizes adjacency lists for vertices `u` in `u_start..u_end` by sorting
/// each tail's slice `[first_out[u]..first_out[u+1])` by `arc_edge[a] as u32` ascending.
///
/// # Safety
/// Vertex range `u_start..u_end` must be disjoint across concurrent callers and all
/// CSR arrays must be valid through `first_out[u_end]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_csr_sort_tails(
    u_start: usize,
    u_end: usize,
    first_out: *const i64,
    arc_edge: *mut i32,
    head: *mut i32,
    length: *mut i32,
    out_metric_ptrs: *const i64,
    np: usize,
) {
    if u_start >= u_end {
        return;
    }
    let mut m_stack = [std::ptr::null_mut::<i32>(); 8];
    let mut m_vec = Vec::new();
    let m_ptrs: &[*mut i32] = if np <= 8 {
        for p in 0..np {
            m_stack[p] = unsafe { *out_metric_ptrs.add(p) } as *mut i32;
        }
        &m_stack[..np]
    } else {
        m_vec.reserve_exact(np);
        for p in 0..np {
            m_vec.push(unsafe { *out_metric_ptrs.add(p) } as *mut i32);
        }
        &m_vec[..]
    };

    let mut saved_m_stack = [0i32; 8];
    let mut saved_m_vec = if np > 8 { vec![0i32; np] } else { Vec::new() };
    let mut large_order: Vec<(u32, usize)> = Vec::new();
    let mut large_tmp: Vec<i32> = Vec::new();

    for u in u_start..u_end {
        let lo = unsafe { *first_out.add(u) } as usize;
        let hi = unsafe { *first_out.add(u + 1) } as usize;
        let deg = hi - lo;
        if deg <= 1 {
            continue;
        }
        if deg == 2 {
            let k0 = unsafe { *arc_edge.add(lo) } as u32;
            let k1 = unsafe { *arc_edge.add(lo + 1) } as u32;
            if k0 > k1 {
                unsafe {
                    std::ptr::swap(arc_edge.add(lo), arc_edge.add(lo + 1));
                    std::ptr::swap(head.add(lo), head.add(lo + 1));
                    std::ptr::swap(length.add(lo), length.add(lo + 1));
                    for &mp in m_ptrs {
                        std::ptr::swap(mp.add(lo), mp.add(lo + 1));
                    }
                }
            }
            continue;
        }
        if deg <= 32 {
            let saved_m: &mut [i32] = if np <= 8 {
                &mut saved_m_stack[..np]
            } else {
                &mut saved_m_vec[..]
            };
            for i in (lo + 1)..hi {
                let ki_i32 = unsafe { *arc_edge.add(i) };
                let ki = ki_i32 as u32;
                let prev = unsafe { *arc_edge.add(i - 1) } as u32;
                if prev <= ki {
                    continue;
                }
                let hi_v = unsafe { *head.add(i) };
                let li = unsafe { *length.add(i) };
                for p in 0..np {
                    saved_m[p] = unsafe { *m_ptrs[p].add(i) };
                }
                let mut j = i;
                while j > lo && (unsafe { *arc_edge.add(j - 1) } as u32) > ki {
                    unsafe {
                        *arc_edge.add(j) = *arc_edge.add(j - 1);
                        *head.add(j) = *head.add(j - 1);
                        *length.add(j) = *length.add(j - 1);
                        for &mp in m_ptrs {
                            *mp.add(j) = *mp.add(j - 1);
                        }
                    }
                    j -= 1;
                }
                unsafe {
                    *arc_edge.add(j) = ki_i32;
                    *head.add(j) = hi_v;
                    *length.add(j) = li;
                    for p in 0..np {
                        *m_ptrs[p].add(j) = saved_m[p];
                    }
                }
            }
            continue;
        }

        // Rare high-degree vertex: O(deg log deg) sort + gather into reusable scratch.
        large_order.clear();
        large_order.reserve(deg);
        for k in 0..deg {
            large_order.push((unsafe { *arc_edge.add(lo + k) } as u32, k));
        }
        large_order.sort_unstable_by_key(|&(key, _)| key);
        if large_tmp.len() < deg {
            large_tmp.resize(deg, 0);
        }
        let permute = |arr: *mut i32, tmp: &mut [i32], order: &[(u32, usize)]| {
            for (dst_i, &(_, src_k)) in order.iter().enumerate() {
                tmp[dst_i] = unsafe { *arr.add(lo + src_k) };
            }
            unsafe {
                std::ptr::copy_nonoverlapping(tmp.as_ptr(), arr.add(lo), deg);
            }
        };
        permute(arc_edge, &mut large_tmp, &large_order);
        permute(head, &mut large_tmp, &large_order);
        permute(length, &mut large_tmp, &large_order);
        for &mp in m_ptrs {
            permute(mp, &mut large_tmp, &large_order);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::thread;

    #[test]
    fn csr_parallel_scatter_and_unsigned_sort_matches_sequential() {
        // Vertices 0..6 with degrees: 0, 1, 2, 5, 45, 3 (covering 0, 1, 2, <=32, >32, and u32 > 2^31).
        let n = 6usize;
        let mut arcs: Vec<(i32, i32, i32, i32, i32, i32)> = Vec::new();
        let base_key: u32 = 0x7FFF_FFFE; // straddles signed i32 boundary!
        let mut key = base_key;
        let mut push = |u: i32, h: i32, l: i32, w0: i32, w1: i32| {
            arcs.push((u, h, l, key as i32, w0, w1));
            key = key.wrapping_add(1);
        };
        push(1, 10, 100, 1, 2);
        push(2, 20, 200, 3, 4);
        push(2, 21, 201, 5, 6);
        for i in 0..5 {
            push(3, 30 + i, 300 + i, 10 + i, 20 + i);
        }
        for i in 0..45 {
            push(4, 400 + i, 4000 + i, 100 + i, 200 + i);
        }
        push(5, 50, 500, -1, 7);
        push(5, 51, 501, 8, -1);
        push(5, 52, 502, 9, 10);

        // Reverse chunk order across 4 threads to force out-of-order scatter.
        let m = arcs.len();
        let mut deg = vec![0i32; n];
        let deg_addr = deg.as_mut_ptr() as usize;
        let chunks: Vec<Vec<_>> = arcs.chunks(14).map(|c| c.to_vec()).collect();
        thread::scope(|s| {
            for ch in chunks.iter().rev() {
                s.spawn(move || {
                    let tails: Vec<i32> = ch.iter().map(|x| x.0).collect();
                    unsafe {
                        osmk_csr_add_degrees(tails.as_ptr(), tails.len(), deg_addr as *mut i32);
                    }
                });
            }
        });
        let mut first_out = vec![0i64; n + 1];
        for u in 0..n {
            first_out[u + 1] = first_out[u] + deg[u] as i64;
        }
        assert_eq!(first_out[n] as usize, m);

        let mut cursor = vec![0i32; n];
        let mut out_head = vec![0i32; m];
        let mut out_len = vec![0i32; m];
        let mut out_ae = vec![0i32; m];
        let mut out_m0 = vec![0i32; m];
        let mut out_m1 = vec![0i32; m];
        let m_ptrs = [out_m0.as_mut_ptr() as i64, out_m1.as_mut_ptr() as i64];

        let fo_addr = first_out.as_ptr() as usize;
        let cur_addr = cursor.as_mut_ptr() as usize;
        let oh_addr = out_head.as_mut_ptr() as usize;
        let ol_addr = out_len.as_mut_ptr() as usize;
        let oae_addr = out_ae.as_mut_ptr() as usize;
        let mp_addr = m_ptrs.as_ptr() as usize;

        thread::scope(|s| {
            for ch in chunks.iter().rev() {
                s.spawn(move || {
                    let len = ch.len();
                    let stride = len + 3;
                    let tails: Vec<i32> = ch.iter().map(|x| x.0).collect();
                    let heads: Vec<i32> = ch.iter().map(|x| x.1).collect();
                    let lens: Vec<i32> = ch.iter().map(|x| x.2).collect();
                    let aes: Vec<i32> = ch.iter().map(|x| x.3).collect();
                    let mut w_flat = vec![0i32; 2 * stride];
                    for (i, x) in ch.iter().enumerate() {
                        w_flat[i] = x.4;
                        w_flat[stride + i] = x.5;
                    }
                    unsafe {
                        osmk_csr_scatter_arcs(
                            tails.as_ptr(),
                            heads.as_ptr(),
                            lens.as_ptr(),
                            aes.as_ptr(),
                            w_flat.as_ptr(),
                            stride,
                            2,
                            len,
                            fo_addr as *const i64,
                            cur_addr as *mut i32,
                            oh_addr as *mut i32,
                            ol_addr as *mut i32,
                            oae_addr as *mut i32,
                            mp_addr as *const i64,
                        );
                    }
                });
            }
        });

        unsafe {
            osmk_csr_sort_tails(
                0,
                n,
                first_out.as_ptr(),
                out_ae.as_mut_ptr(),
                out_head.as_mut_ptr(),
                out_len.as_mut_ptr(),
                m_ptrs.as_ptr(),
                2,
            );
        }

        // Verify exact sequential order within every vertex, including across 0x7FFF_FFFF -> 0x8000_0000.
        let mut expected_by_u: Vec<Vec<(i32, i32, i32, i32, i32)>> = vec![Vec::new(); n];
        for &(u, h, l, ae, w0, w1) in &arcs {
            expected_by_u[u as usize].push((h, l, ae, w0, w1));
        }
        for u in 0..n {
            let lo = first_out[u] as usize;
            let hi = first_out[u + 1] as usize;
            assert_eq!(hi - lo, expected_by_u[u].len());
            for (k, &(eh, el, eae, ew0, ew1)) in expected_by_u[u].iter().enumerate() {
                let a = lo + k;
                assert_eq!(out_head[a], eh);
                assert_eq!(out_len[a], el);
                assert_eq!(out_ae[a], eae);
                assert_eq!(out_m0[a], ew0);
                assert_eq!(out_m1[a], ew1);
            }
        }
    }
}
