//! Hot geometry kernels over flat coordinate slices (100% bit-for-bit identical
//! to the OCaml implementations in spatial/geom/).

use std::cell::RefCell;
use std::cmp::Ordering;

#[inline(always)]
fn det_sign(a: i64, b: i64, c: i64, d: i64) -> i32 {
    let p = (a as i128) * (b as i128);
    let q = (c as i128) * (d as i128);
    if p < q {
        -1
    } else if p > q {
        1
    } else {
        0
    }
}

#[inline(always)]
fn orient(ax: i64, ay: i64, bx: i64, by: i64, cx: i64, cy: i64) -> i32 {
    det_sign(bx - ax, cy - ay, by - ay, cx - ax)
}

#[inline(always)]
fn between(a: i64, b: i64, c: i64) -> bool {
    if a <= b {
        a <= c && c <= b
    } else {
        b <= c && c <= a
    }
}

#[inline(always)]
fn on_segment(px: i64, py: i64, ax: i64, ay: i64, bx: i64, by: i64) -> bool {
    between(ax, bx, px) && between(ay, by, py) && orient(ax, ay, bx, by, px, py) == 0
}

#[inline(always)]
fn turn_nonneg_i64(ax: i64, ay: i64, bx: i64, by: i64, cx: i64, cy: i64) -> bool {
    let p = ((bx - ax) as i128) * ((cy - ay) as i128);
    let q = ((by - ay) as i128) * ((cx - ax) as i128);
    p >= q
}

#[inline(always)]
fn turn_nonpos_i64(ax: i64, ay: i64, bx: i64, by: i64, cx: i64, cy: i64) -> bool {
    let p = ((bx - ax) as i128) * ((cy - ay) as i128);
    let q = ((by - ay) as i128) * ((cx - ax) as i128);
    p <= q
}

/// Exact fast-path turn when caller guarantees `|bx - ax| * |cy - ay| <= i64::MAX`
/// and `|by - ay| * |cx - ax| <= i64::MAX` (e.g. bbox `sx * sy <= i64::MAX`).
#[inline(always)]
fn turn_nonneg_safe64(ax: i64, ay: i64, bx: i64, by: i64, cx: i64, cy: i64) -> bool {
    (bx - ax) * (cy - ay) >= (by - ay) * (cx - ax)
}

#[inline(always)]
fn turn_nonpos_safe64(ax: i64, ay: i64, bx: i64, by: i64, cx: i64, cy: i64) -> bool {
    (bx - ax) * (cy - ay) <= (by - ay) * (cx - ax)
}

#[inline(always)]
fn orient_safe64(ax: i64, ay: i64, bx: i64, by: i64, cx: i64, cy: i64) -> i32 {
    let p = (bx - ax) * (cy - ay);
    let q = (by - ay) * (cx - ax);
    if p < q {
        -1
    } else if p > q {
        1
    } else {
        0
    }
}

#[inline(always)]
fn segments_intersect_no_bbox_safe64(
    ax: i64,
    ay: i64,
    bx: i64,
    by: i64,
    cx: i64,
    cy: i64,
    dx: i64,
    dy: i64,
) -> bool {
    let o1 = orient_safe64(ax, ay, bx, by, cx, cy);
    let o2 = orient_safe64(ax, ay, bx, by, dx, dy);
    if (o1 > 0 && o2 > 0) || (o1 < 0 && o2 < 0) {
        return false;
    }
    let o3 = orient_safe64(cx, cy, dx, dy, ax, ay);
    let o4 = orient_safe64(cx, cy, dx, dy, bx, by);
    if (o3 > 0 && o4 > 0) || (o3 < 0 && o4 < 0) {
        return false;
    }
    if o1 * o2 < 0 && o3 * o4 < 0 {
        return true;
    }
    (o1 == 0 && between(ax, bx, cx) && between(ay, by, cy))
        || (o2 == 0 && between(ax, bx, dx) && between(ay, by, dy))
        || (o3 == 0 && between(cx, dx, ax) && between(cy, dy, ay))
        || (o4 == 0 && between(cx, dx, bx) && between(cy, dy, by))
}

#[inline(always)]
fn segments_intersect_no_bbox(
    ax: i64,
    ay: i64,
    bx: i64,
    by: i64,
    cx: i64,
    cy: i64,
    dx: i64,
    dy: i64,
) -> bool {
    let o1 = orient(ax, ay, bx, by, cx, cy);
    let o2 = orient(ax, ay, bx, by, dx, dy);
    if (o1 > 0 && o2 > 0) || (o1 < 0 && o2 < 0) {
        return false;
    }
    let o3 = orient(cx, cy, dx, dy, ax, ay);
    let o4 = orient(cx, cy, dx, dy, bx, by);
    if (o3 > 0 && o4 > 0) || (o3 < 0 && o4 < 0) {
        return false;
    }
    if o1 * o2 < 0 && o3 * o4 < 0 {
        return true;
    }
    (o1 == 0 && between(ax, bx, cx) && between(ay, by, cy))
        || (o2 == 0 && between(ax, bx, dx) && between(ay, by, dy))
        || (o3 == 0 && between(cx, dx, ax) && between(cy, dy, ay))
        || (o4 == 0 && between(cx, dx, bx) && between(cy, dy, by))
}

#[inline(always)]
fn segments_intersect(
    ax: i64,
    ay: i64,
    bx: i64,
    by: i64,
    cx: i64,
    cy: i64,
    dx: i64,
    dy: i64,
) -> bool {
    let (ax0, ax1) = if ax <= bx { (ax, bx) } else { (bx, ax) };
    let (cx0, cx1) = if cx <= dx { (cx, dx) } else { (dx, cx) };
    if ax1 < cx0 || cx1 < ax0 {
        return false;
    }
    let (ay0, ay1) = if ay <= by { (ay, by) } else { (by, ay) };
    let (cy0, cy1) = if cy <= dy { (cy, dy) } else { (dy, cy) };
    if ay1 < cy0 || cy1 < ay0 {
        return false;
    }
    segments_intersect_no_bbox(ax, ay, bx, by, cx, cy, dx, dy)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn bbox_mask_8_avx2(
    xs: *const i32,
    ys: *const i32,
    x0: i32,
    x1: i32,
    y0: i32,
    y1: i32,
) -> u32 {
    use std::arch::x86_64::*;
    let px = unsafe { _mm256_loadu_si256(xs as *const __m256i) };
    let py = unsafe { _mm256_loadu_si256(ys as *const __m256i) };
    let vx0 = _mm256_set1_epi32(x0);
    let vx1 = _mm256_set1_epi32(x1);
    let vy0 = _mm256_set1_epi32(y0);
    let vy1 = _mm256_set1_epi32(y1);
    let out_x = _mm256_or_si256(_mm256_cmpgt_epi32(vx0, px), _mm256_cmpgt_epi32(px, vx1));
    let out_y = _mm256_or_si256(_mm256_cmpgt_epi32(vy0, py), _mm256_cmpgt_epi32(py, vy1));
    let out = _mm256_or_si256(out_x, out_y);
    (!_mm256_movemask_ps(_mm256_castsi256_ps(out)) as u32) & 0xff
}

#[inline(always)]
fn ring_sign_and_bbox_i32(xs: &[i32], ys: &[i32]) -> (i32, i32, i32, i32, i32) {
    let n = xs.len();
    if n < 3 {
        return (0, 0, 0, 0, 0);
    }
    let x0_32 = unsafe { *xs.get_unchecked(0) };
    let y0_32 = unsafe { *ys.get_unchecked(0) };
    let x0 = x0_32 as i64;
    let y0 = y0_32 as i64;
    let mut xmin = x0_32;
    let mut xmax = x0_32;
    let mut ymin = y0_32;
    let mut ymax = y0_32;
    let prev_x32 = unsafe { *xs.get_unchecked(1) };
    let prev_y32 = unsafe { *ys.get_unchecked(1) };
    xmin = xmin.min(prev_x32);
    xmax = xmax.max(prev_x32);
    ymin = ymin.min(prev_y32);
    ymax = ymax.max(prev_y32);
    let mut ax = prev_x32 as i64 - x0;
    let mut ay = prev_y32 as i64 - y0;
    let mut sum64: i64 = 0;
    for i in 2..n {
        let cur_x32 = unsafe { *xs.get_unchecked(i) };
        let cur_y32 = unsafe { *ys.get_unchecked(i) };
        xmin = xmin.min(cur_x32);
        xmax = xmax.max(cur_x32);
        ymin = ymin.min(cur_y32);
        ymax = ymax.max(cur_y32);
        let bx = cur_x32 as i64 - x0;
        let by = cur_y32 as i64 - y0;
        sum64 = sum64.wrapping_add(ax.wrapping_mul(by).wrapping_sub(ay.wrapping_mul(bx)));
        ax = bx;
        ay = by;
    }
    let sx = xmax as i64 - xmin as i64;
    let sy = ymax as i64 - ymin as i64;
    // Exact in i64 whenever (n - 2) * sx * sy <= i64::MAX (for n <= 64, sx, sy < 2^27
    // guarantees 62 * 2^54 < 2^60 << i64::MAX).
    let sign = if n <= 64 && ((sx | sy) >> 27) == 0 {
        if sum64 > 0 {
            1
        } else if sum64 < 0 {
            -1
        } else {
            0
        }
    } else {
        ring_sign_i32(xs, ys)
    };
    (sign, xmin, xmax, ymin, ymax)
}

#[inline(always)]
fn ring_sign_i32(xs: &[i32], ys: &[i32]) -> i32 {
    let n = xs.len();
    if n < 3 {
        return 0;
    }
    let x0 = xs[0] as i64;
    let y0 = ys[0] as i64;
    let mut sum: i128 = 0;
    for i in 1..n - 1 {
        let ax = (xs[i] as i64 - x0) as i128;
        let ay = (ys[i] as i64 - y0) as i128;
        let bx = (xs[i + 1] as i64 - x0) as i128;
        let by = (ys[i + 1] as i64 - y0) as i128;
        sum += ax * by - ay * bx;
    }
    if sum > 0 {
        1
    } else if sum < 0 {
        -1
    } else {
        0
    }
}

#[inline(always)]
fn ocaml_float_cmp(a: f64, b: f64) -> Ordering {
    let an = a.is_nan();
    let bn = b.is_nan();
    if an {
        if bn {
            Ordering::Equal
        } else {
            Ordering::Less
        }
    } else if bn {
        Ordering::Greater
    } else if a < b {
        Ordering::Less
    } else if a > b {
        Ordering::Greater
    } else {
        Ordering::Equal
    }
}

// =============================================================================
// 1. Earcut polygon triangulation (exact match to spatial/geom/triangulate.ml)
// =============================================================================

#[derive(Clone, Copy)]
struct EarNode {
    vi: i32,
    x: i32,
    y: i32,
    prev: i32,
    next: i32,
    reflex_idx: i32,
}

struct EarcutState {
    nodes: Vec<EarNode>,
    reflex_x: Vec<i32>,
    reflex_y: Vec<i32>,
    reflex_node: Vec<i32>,
    // 2D uniform reflex grid (reflex vertices only) for O(1) expected ear checks
    // on large/holed polygons while preserving 100% bit-exact ear decisions.
    grid_head: Vec<i32>,
    grid_row_mask: Vec<u64>,
    r_prev: Vec<i32>,
    r_next: Vec<i32>,
    r_cell: Vec<i32>,
    grid_g: usize,
    grid_shift: u32,
    grid_inv_x: f64,
    grid_inv_y: f64,
    grid_active: bool,
    has_avx2: bool,
    use_i64: bool,
    holes: Vec<i32>,
    out: Vec<isize>,
    offset: isize,
    minx: i32,
    miny: i32,
    sx: i64,
    sy: i64,
    budget: i64,
    #[cfg(test)]
    force_linear: bool,
    // Points where the rings meet (two passes or more, of one ring or several): sorted
    // by key, each with the nodes at the point (copies made by bridges included).
    // Empty unless the polygon has holes and such points: the merging of holes then
    // splices a hole touching the outer ring at a shared point, and picks the pass of
    // a bridge's end by its sector (see `find_touch`, `pass_for_bridge`).
    touch: Vec<(u64, Vec<i32>)>,
    in_outer: Vec<bool>,
    keys: Vec<(u64, i32)>,
}

#[inline(always)]
fn point_key(x: i32, y: i32) -> u64 {
    ((x as u32 as u64) << 32) | (y as u32 as u64)
}

// Angles measured counter-clockwise from the direction `r`, in [0, 2 pi): the order of
// directions `d1`, `d2` (nonzero vectors), exactly (half-turn first, then orientation).
#[inline(always)]
fn cross_i128(ax: i64, ay: i64, bx: i64, by: i64) -> i128 {
    (ax as i128) * (by as i128) - (ay as i128) * (bx as i128)
}

#[inline(always)]
fn angle_half(rx: i64, ry: i64, dx: i64, dy: i64) -> u8 {
    let c = cross_i128(rx, ry, dx, dy);
    if c > 0 || (c == 0 && (rx as i128) * (dx as i128) + (ry as i128) * (dy as i128) > 0) {
        0
    } else {
        1
    }
}

#[inline(always)]
fn angle_cmp(r: (i64, i64), d1: (i64, i64), d2: (i64, i64)) -> Ordering {
    let h1 = angle_half(r.0, r.1, d1.0, d1.1);
    let h2 = angle_half(r.0, r.1, d2.0, d2.1);
    if h1 != h2 {
        return h1.cmp(&h2);
    }
    let c = cross_i128(d1.0, d1.1, d2.0, d2.1);
    if c > 0 {
        Ordering::Less
    } else if c < 0 {
        Ordering::Greater
    } else {
        Ordering::Equal
    }
}

impl EarcutState {
    fn new() -> Self {
        #[cfg(target_arch = "x86_64")]
        let has_avx2 = std::arch::is_x86_feature_detected!("avx2");
        #[cfg(not(target_arch = "x86_64"))]
        let has_avx2 = false;
        Self {
            nodes: Vec::with_capacity(64),
            reflex_x: Vec::with_capacity(32),
            reflex_y: Vec::with_capacity(32),
            reflex_node: Vec::with_capacity(32),
            grid_head: Vec::new(),
            grid_row_mask: Vec::new(),
            r_prev: Vec::new(),
            r_next: Vec::new(),
            r_cell: Vec::new(),
            grid_g: 0,
            grid_shift: 0,
            grid_inv_x: 0.0,
            grid_inv_y: 0.0,
            grid_active: false,
            has_avx2,
            use_i64: false,
            holes: Vec::with_capacity(8),
            out: Vec::with_capacity(128),
            offset: 0,
            minx: 0,
            miny: 0,
            sx: 0,
            sy: 0,
            budget: 0,
            #[cfg(test)]
            force_linear: false,
            touch: Vec::new(),
            in_outer: Vec::new(),
            keys: Vec::new(),
        }
    }

    #[inline(always)]
    fn reset(&mut self, cap: usize, offset: isize, budget: i64) {
        self.nodes.clear();
        self.reflex_x.clear();
        self.reflex_y.clear();
        self.reflex_node.clear();
        self.out.clear();
        if self.nodes.capacity() < cap {
            self.nodes.reserve(cap);
        }
        self.offset = offset;
        self.grid_active = false;
        self.use_i64 = false;
        self.minx = 0;
        self.miny = 0;
        self.sx = 0;
        self.sy = 0;
        self.budget = budget;
        self.touch.clear();
    }

    #[inline(always)]
    fn new_node(&mut self, i: i32, x: i32, y: i32) -> i32 {
        let p = self.nodes.len() as i32;
        self.nodes.push(EarNode {
            vi: i,
            x,
            y,
            prev: -1,
            next: -1,
            reflex_idx: -1,
        });
        p
    }

    #[inline(always)]
    fn remove_node(&mut self, p: i32) {
        let pu = p as usize;
        let np = self.nodes[pu].next;
        let pp = self.nodes[pu].prev;
        self.nodes[np as usize].prev = pp;
        self.nodes[pp as usize].next = np;
    }

    #[inline(always)]
    fn equals(&self, a: i32, b: i32) -> bool {
        let na = self.nodes[a as usize];
        let nb = self.nodes[b as usize];
        na.x == nb.x && na.y == nb.y
    }

    #[inline(always)]
    fn turn(&self, a: i32, b: i32, c: i32) -> i32 {
        let na = self.nodes[a as usize];
        let nb = self.nodes[b as usize];
        let nc = self.nodes[c as usize];
        orient(
            na.x as i64,
            na.y as i64,
            nb.x as i64,
            nb.y as i64,
            nc.x as i64,
            nc.y as i64,
        )
    }

    #[inline(always)]
    fn turn_nonpos(&self, a: i32, b: i32, c: i32) -> bool {
        let na = unsafe { *self.nodes.get_unchecked(a as usize) };
        let nb = unsafe { *self.nodes.get_unchecked(b as usize) };
        let nc = unsafe { *self.nodes.get_unchecked(c as usize) };
        if self.use_i64 {
            turn_nonpos_safe64(
                na.x as i64,
                na.y as i64,
                nb.x as i64,
                nb.y as i64,
                nc.x as i64,
                nc.y as i64,
            )
        } else {
            turn_nonpos_i64(
                na.x as i64,
                na.y as i64,
                nb.x as i64,
                nb.y as i64,
                nc.x as i64,
                nc.y as i64,
            )
        }
    }

    #[inline(always)]
    fn emit(&mut self, a: i32, b: i32, c: i32) {
        let off = self.offset;
        self.out.push(self.nodes[a as usize].vi as isize + off);
        self.out.push(self.nodes[b as usize].vi as isize + off);
        self.out.push(self.nodes[c as usize].vi as isize + off);
    }

    fn linked_list(&mut self, xs: &[i32], ys: &[i32], base: usize, len: usize, ccw: bool) -> i32 {
        if len == 0 {
            return -1;
        }
        let rxs = &xs[base..base + len];
        let rys = &ys[base..base + len];
        let s = ring_sign_i32(rxs, rys);
        let forward = if ccw { s > 0 } else { s <= 0 };
        let base_node = self.nodes.len() as i32;
        self.nodes.reserve(len);
        let len_i32 = len as i32;
        if forward {
            for k in 0..len {
                let ki = k as i32;
                let prev = base_node + if k == 0 { len_i32 - 1 } else { ki - 1 };
                let next = base_node + if k + 1 == len { 0 } else { ki + 1 };
                self.nodes.push(EarNode {
                    vi: (base + k) as i32,
                    x: rxs[k],
                    y: rys[k],
                    prev,
                    next,
                    reflex_idx: -1,
                });
            }
        } else {
            for k in 0..len {
                let j = len - 1 - k;
                let ki = k as i32;
                let prev = base_node + if k == 0 { len_i32 - 1 } else { ki - 1 };
                let next = base_node + if k + 1 == len { 0 } else { ki + 1 };
                self.nodes.push(EarNode {
                    vi: (base + j) as i32,
                    x: rxs[j],
                    y: rys[j],
                    prev,
                    next,
                    reflex_idx: -1,
                });
            }
        }
        let mut last = base_node + len_i32 - 1;
        let first = base_node;
        if self.equals(last, first) {
            let l = last;
            self.remove_node(l);
            last = self.nodes[l as usize].next;
        }
        last
    }

    fn filter_points(&mut self, start: i32, end_in: i32) -> i32 {
        if start < 0 {
            return start;
        }
        let mut end = if end_in < 0 { start } else { end_in };
        let mut p = start;
        loop {
            let mut again = false;
            let node = self.nodes[p as usize];
            let np = node.next;
            let pp = node.prev;
            if self.equals(p, np) || self.turn(pp, p, np) == 0 {
                self.remove_node(p);
                p = pp;
                end = p;
                if p == self.nodes[p as usize].next {
                    break;
                }
                again = true;
            } else {
                p = np;
            }
            if !again && p == end {
                break;
            }
        }
        end
    }

    #[inline(always)]
    fn cell_x(&self, x: i32) -> usize {
        if x <= self.minx {
            0
        } else {
            let c = (((x as i64 - self.minx as i64) as f64) * self.grid_inv_x) as usize;
            let max_c = self.grid_g - 1;
            if c > max_c {
                max_c
            } else {
                c
            }
        }
    }

    #[inline(always)]
    fn cell_y(&self, y: i32) -> usize {
        if y <= self.miny {
            0
        } else {
            let c = (((y as i64 - self.miny as i64) as f64) * self.grid_inv_y) as usize;
            let max_c = self.grid_g - 1;
            if c > max_c {
                max_c
            } else {
                c
            }
        }
    }

    #[inline(always)]
    fn grid_insert(&mut self, u: i32) {
        let uu = u as usize;
        let nd = unsafe { *self.nodes.get_unchecked(uu) };
        let gx = self.cell_x(nd.x);
        let gy = self.cell_y(nd.y);
        let cell = (gy << self.grid_shift) + gx;
        let head = unsafe { *self.grid_head.get_unchecked(cell) };
        unsafe {
            *self.r_prev.get_unchecked_mut(uu) = -1;
            *self.r_next.get_unchecked_mut(uu) = head;
            *self.r_cell.get_unchecked_mut(uu) = cell as i32;
            if head >= 0 {
                *self.r_prev.get_unchecked_mut(head as usize) = u;
            } else {
                *self.grid_row_mask.get_unchecked_mut(gy) |= 1u64 << gx;
            }
            *self.grid_head.get_unchecked_mut(cell) = u;
        }
    }

    #[inline(always)]
    fn grid_remove(&mut self, u: i32) {
        let uu = u as usize;
        unsafe {
            let cell = *self.r_cell.get_unchecked(uu) as usize;
            let prev = *self.r_prev.get_unchecked(uu);
            let next = *self.r_next.get_unchecked(uu);
            if prev >= 0 {
                *self.r_next.get_unchecked_mut(prev as usize) = next;
            } else {
                *self.grid_head.get_unchecked_mut(cell) = next;
                if next < 0 {
                    let gy = cell >> self.grid_shift;
                    let gx = cell & (self.grid_g - 1);
                    *self.grid_row_mask.get_unchecked_mut(gy) &= !(1u64 << gx);
                }
            }
            if next >= 0 {
                *self.r_prev.get_unchecked_mut(next as usize) = prev;
            }
        }
    }

    fn rebuild_reflex(&mut self, start: i32) {
        self.reflex_x.clear();
        self.reflex_y.clear();
        self.reflex_node.clear();
        let mut p = start;
        loop {
            let pu = p as usize;
            let nd = self.nodes[pu];
            if self.turn_nonpos(nd.prev, p, nd.next) {
                let idx = self.reflex_node.len() as i32;
                self.nodes[pu].reflex_idx = idx;
                self.reflex_x.push(nd.x);
                self.reflex_y.push(nd.y);
                self.reflex_node.push(p);
            } else {
                self.nodes[pu].reflex_idx = -1;
            }
            p = nd.next;
            if p == start {
                break;
            }
        }
        let n_ref = self.reflex_node.len();
        #[cfg(test)]
        let allow_grid = !self.force_linear;
        #[cfg(not(test))]
        let allow_grid = true;
        if allow_grid && n_ref >= 96 && (self.sx > 0 || self.sy > 0) {
            let shift = if n_ref <= 128 {
                3u32
            } else if n_ref <= 512 {
                4u32
            } else if n_ref <= 2048 {
                5u32
            } else {
                6u32
            };
            let g = 1usize << shift;
            self.grid_g = g;
            self.grid_shift = shift;
            self.grid_inv_x = if self.sx > 0 {
                (g as f64) / ((self.sx as f64) + 1.0)
            } else {
                0.0
            };
            self.grid_inv_y = if self.sy > 0 {
                (g as f64) / ((self.sy as f64) + 1.0)
            } else {
                0.0
            };
            self.grid_head.clear();
            self.grid_head.resize(g * g, -1);
            self.grid_row_mask.clear();
            self.grid_row_mask.resize(g, 0u64);
            let n_nodes = self.nodes.len();
            if self.r_prev.len() < n_nodes {
                self.r_prev.resize(n_nodes, -1);
                self.r_next.resize(n_nodes, -1);
                self.r_cell.resize(n_nodes, 0);
            }
            for k in 0..n_ref {
                let u = unsafe { *self.reflex_node.get_unchecked(k) };
                self.grid_insert(u);
            }
            self.grid_active = true;
        } else {
            self.grid_active = false;
        }
    }

    #[inline(always)]
    fn update_reflex(&mut self, u: i32) {
        let uu = u as usize;
        let nd = self.nodes[uu];
        let now_reflex = self.turn_nonpos(nd.prev, u, nd.next);
        let old_idx = nd.reflex_idx;
        if now_reflex {
            if old_idx < 0 {
                let idx = self.reflex_node.len() as i32;
                self.nodes[uu].reflex_idx = idx;
                self.reflex_x.push(nd.x);
                self.reflex_y.push(nd.y);
                self.reflex_node.push(u);
                if self.grid_active {
                    self.grid_insert(u);
                }
            }
        } else if old_idx >= 0 {
            let last_x = self.reflex_x.pop().unwrap();
            let last_y = self.reflex_y.pop().unwrap();
            let last_node = self.reflex_node.pop().unwrap();
            let oi = old_idx as usize;
            if oi < self.reflex_node.len() {
                self.reflex_x[oi] = last_x;
                self.reflex_y[oi] = last_y;
                self.reflex_node[oi] = last_node;
                self.nodes[last_node as usize].reflex_idx = old_idx;
            }
            self.nodes[uu].reflex_idx = -1;
            if self.grid_active {
                self.grid_remove(u);
            }
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    unsafe fn is_ear_reflex_avx2<const USE_I64: bool>(
        &self,
        a: i32,
        c: i32,
        ax: i32,
        ay: i32,
        bx: i32,
        by: i32,
        cx: i32,
        cy: i32,
    ) -> bool {
        use std::arch::x86_64::*;
        let x0 = ax.min(bx.min(cx));
        let x1 = ax.max(bx.max(cx));
        let y0 = ay.min(by.min(cy));
        let y1 = ay.max(by.max(cy));
        let (ax64, ay64) = (ax as i64, ay as i64);
        let (bx64, by64) = (bx as i64, by as i64);
        let (cx64, cy64) = (cx as i64, cy as i64);
        let vx0 = _mm256_set1_epi32(x0);
        let vx1 = _mm256_set1_epi32(x1);
        let vy0 = _mm256_set1_epi32(y0);
        let vy1 = _mm256_set1_epi32(y1);
        let rx = self.reflex_x.as_ptr();
        let ry = self.reflex_y.as_ptr();
        let rn = self.reflex_node.as_ptr();
        let len = self.reflex_node.len();
        let mut i = 0usize;
        while i + 8 <= len {
            let vpx = unsafe { _mm256_loadu_si256(rx.add(i) as *const __m256i) };
            let vpy = unsafe { _mm256_loadu_si256(ry.add(i) as *const __m256i) };
            let oob_x = _mm256_or_si256(_mm256_cmpgt_epi32(vx0, vpx), _mm256_cmpgt_epi32(vpx, vx1));
            let oob_y = _mm256_or_si256(_mm256_cmpgt_epi32(vy0, vpy), _mm256_cmpgt_epi32(vpy, vy1));
            let oob = _mm256_or_si256(oob_x, oob_y);
            let mut mask = (!_mm256_movemask_ps(_mm256_castsi256_ps(oob))) & 0xFF;
            while mask != 0 {
                let bit = mask.trailing_zeros() as usize;
                mask &= mask - 1;
                let k = i + bit;
                let p = unsafe { *rn.add(k) };
                if p != a && p != c {
                    let px = unsafe { *rx.add(k) };
                    let py = unsafe { *ry.add(k) };
                    if !(ax == px && ay == py) {
                        let (px64, py64) = (px as i64, py as i64);
                        let hit = if USE_I64 {
                            turn_nonneg_safe64(ax64, ay64, bx64, by64, px64, py64)
                                && turn_nonneg_safe64(bx64, by64, cx64, cy64, px64, py64)
                                && turn_nonneg_safe64(cx64, cy64, ax64, ay64, px64, py64)
                        } else {
                            turn_nonneg_i64(ax64, ay64, bx64, by64, px64, py64)
                                && turn_nonneg_i64(bx64, by64, cx64, cy64, px64, py64)
                                && turn_nonneg_i64(cx64, cy64, ax64, ay64, px64, py64)
                        };
                        if hit {
                            return false;
                        }
                    }
                }
            }
            i += 8;
        }
        while i < len {
            let px = unsafe { *rx.add(i) };
            if px >= x0 && px <= x1 {
                let py = unsafe { *ry.add(i) };
                if py >= y0 && py <= y1 {
                    let p = unsafe { *rn.add(i) };
                    if p != a && p != c && !(ax == px && ay == py) {
                        let (px64, py64) = (px as i64, py as i64);
                        let hit = if USE_I64 {
                            turn_nonneg_safe64(ax64, ay64, bx64, by64, px64, py64)
                                && turn_nonneg_safe64(bx64, by64, cx64, cy64, px64, py64)
                                && turn_nonneg_safe64(cx64, cy64, ax64, ay64, px64, py64)
                        } else {
                            turn_nonneg_i64(ax64, ay64, bx64, by64, px64, py64)
                                && turn_nonneg_i64(bx64, by64, cx64, cy64, px64, py64)
                                && turn_nonneg_i64(cx64, cy64, ax64, ay64, px64, py64)
                        };
                        if hit {
                            return false;
                        }
                    }
                }
            }
            i += 1;
        }
        true
    }

    #[inline(always)]
    fn is_ear_reflex(&self, ear: i32, a: i32, c: i32) -> bool {
        let na = unsafe { *self.nodes.get_unchecked(a as usize) };
        let nb = unsafe { *self.nodes.get_unchecked(ear as usize) };
        let nc = unsafe { *self.nodes.get_unchecked(c as usize) };
        let (ax, ay) = (na.x, na.y);
        let (bx, by) = (nb.x, nb.y);
        let (cx, cy) = (nc.x, nc.y);
        #[cfg(target_arch = "x86_64")]
        if self.has_avx2 && self.reflex_node.len() >= 8 {
            return if self.use_i64 {
                unsafe { self.is_ear_reflex_avx2::<true>(a, c, ax, ay, bx, by, cx, cy) }
            } else {
                unsafe { self.is_ear_reflex_avx2::<false>(a, c, ax, ay, bx, by, cx, cy) }
            };
        }
        let x0 = ax.min(bx.min(cx));
        let x1 = ax.max(bx.max(cx));
        let y0 = ay.min(by.min(cy));
        let y1 = ay.max(by.max(cy));
        let dx_box = x1.wrapping_sub(x0) as u32;
        let dy_box = y1.wrapping_sub(y0) as u32;
        let (ax64, ay64) = (ax as i64, ay as i64);
        let (bx64, by64) = (bx as i64, by as i64);
        let (cx64, cy64) = (cx as i64, cy as i64);
        let (abx, aby) = (bx64 - ax64, by64 - ay64);
        let (bcx, bcy) = (cx64 - bx64, cy64 - by64);
        let (cax, cay) = (ax64 - cx64, ay64 - cy64);
        let len = self.reflex_node.len();
        let use_i64 = self.use_i64;
        let mut i = 0usize;
        #[cfg(target_arch = "x86_64")]
        if len >= 8 && std::arch::is_x86_feature_detected!("avx2") {
            let rx_ptr = self.reflex_x.as_ptr();
            let ry_ptr = self.reflex_y.as_ptr();
            while i + 8 <= len {
                let mut mask =
                    unsafe { bbox_mask_8_avx2(rx_ptr.add(i), ry_ptr.add(i), x0, x1, y0, y1) };
                while mask != 0 {
                    let lane = mask.trailing_zeros() as usize;
                    mask &= mask - 1;
                    let idx = i + lane;
                    let p = unsafe { *self.reflex_node.get_unchecked(idx) };
                    if p != a && p != c {
                        let px = unsafe { *rx_ptr.add(idx) };
                        let py = unsafe { *ry_ptr.add(idx) };
                        if !(ax == px && ay == py) {
                            let (px64, py64) = (px as i64, py as i64);
                            let hit = if use_i64 {
                                abx * (py64 - ay64) >= aby * (px64 - ax64)
                                    && bcx * (py64 - by64) >= bcy * (px64 - bx64)
                                    && cax * (py64 - cy64) >= cay * (px64 - cx64)
                            } else {
                                (abx as i128) * ((py64 - ay64) as i128)
                                    >= (aby as i128) * ((px64 - ax64) as i128)
                                    && (bcx as i128) * ((py64 - by64) as i128)
                                        >= (bcy as i128) * ((px64 - bx64) as i128)
                                    && (cax as i128) * ((py64 - cy64) as i128)
                                        >= (cay as i128) * ((px64 - cx64) as i128)
                            };
                            if hit {
                                return false;
                            }
                        }
                    }
                }
                i += 8;
            }
        }
        while i < len {
            let px = unsafe { *self.reflex_x.get_unchecked(i) };
            let py = unsafe { *self.reflex_y.get_unchecked(i) };
            if ((px.wrapping_sub(x0) as u32) <= dx_box) & ((py.wrapping_sub(y0) as u32) <= dy_box) {
                let p = unsafe { *self.reflex_node.get_unchecked(i) };
                if p != a && p != c && !(ax == px && ay == py) {
                    let (px64, py64) = (px as i64, py as i64);
                    let hit = if use_i64 {
                        abx * (py64 - ay64) >= aby * (px64 - ax64)
                            && bcx * (py64 - by64) >= bcy * (px64 - bx64)
                            && cax * (py64 - cy64) >= cay * (px64 - cx64)
                    } else {
                        (abx as i128) * ((py64 - ay64) as i128)
                            >= (aby as i128) * ((px64 - ax64) as i128)
                            && (bcx as i128) * ((py64 - by64) as i128)
                                >= (bcy as i128) * ((px64 - bx64) as i128)
                            && (cax as i128) * ((py64 - cy64) as i128)
                                >= (cay as i128) * ((px64 - cx64) as i128)
                    };
                    if hit {
                        return false;
                    }
                }
            }
            i += 1;
        }
        true
    }

    #[inline(always)]
    fn is_ear_grid_impl<const USE_I64: bool>(&self, ear: i32, a: i32, c: i32) -> bool {
        let na = unsafe { *self.nodes.get_unchecked(a as usize) };
        let nb = unsafe { *self.nodes.get_unchecked(ear as usize) };
        let nc = unsafe { *self.nodes.get_unchecked(c as usize) };
        let (ax, ay) = (na.x, na.y);
        let (bx, by) = (nb.x, nb.y);
        let (cx, cy) = (nc.x, nc.y);
        let x0 = ax.min(bx.min(cx));
        let x1 = ax.max(bx.max(cx));
        let y0 = ay.min(by.min(cy));
        let y1 = ay.max(by.max(cy));
        let dx_box = x1.wrapping_sub(x0) as u32;
        let dy_box = y1.wrapping_sub(y0) as u32;
        let gx0 = self.cell_x(x0);
        let gx1 = self.cell_x(x1);
        let gy0 = self.cell_y(y0);
        let gy1 = self.cell_y(y1);
        let width = (gx1 - gx0 + 1) as u32;
        let col_mask: u64 = if width >= 64 {
            u64::MAX
        } else {
            ((1u64 << width) - 1) << gx0
        };
        let (ax64, ay64) = (ax as i64, ay as i64);
        let (bx64, by64) = (bx as i64, by as i64);
        let (cx64, cy64) = (cx as i64, cy as i64);
        let (abx, aby) = (bx64 - ax64, by64 - ay64);
        let (bcx, bcy) = (cx64 - bx64, cy64 - by64);
        let (cax, cay) = (ax64 - cx64, ay64 - cy64);
        let shift = self.grid_shift;
        for gy in gy0..=gy1 {
            let mut m = unsafe { *self.grid_row_mask.get_unchecked(gy) } & col_mask;
            if m == 0 {
                continue;
            }
            let row_base = gy << shift;
            while m != 0 {
                let gx = m.trailing_zeros() as usize;
                m &= m - 1;
                let mut p = unsafe { *self.grid_head.get_unchecked(row_base + gx) };
                while p >= 0 {
                    if p != a && p != c {
                        let np = unsafe { *self.nodes.get_unchecked(p as usize) };
                        let px = np.x;
                        let py = np.y;
                        if ((px.wrapping_sub(x0) as u32) <= dx_box)
                            & ((py.wrapping_sub(y0) as u32) <= dy_box)
                            && !(ax == px && ay == py)
                        {
                            let (px64, py64) = (px as i64, py as i64);
                            let hit = if USE_I64 {
                                abx * (py64 - ay64) >= aby * (px64 - ax64)
                                    && bcx * (py64 - by64) >= bcy * (px64 - bx64)
                                    && cax * (py64 - cy64) >= cay * (px64 - cx64)
                            } else {
                                (abx as i128) * ((py64 - ay64) as i128)
                                    >= (aby as i128) * ((px64 - ax64) as i128)
                                    && (bcx as i128) * ((py64 - by64) as i128)
                                        >= (bcy as i128) * ((px64 - bx64) as i128)
                                    && (cax as i128) * ((py64 - cy64) as i128)
                                        >= (cay as i128) * ((px64 - cx64) as i128)
                            };
                            if hit {
                                return false;
                            }
                        }
                    }
                    p = unsafe { *self.r_next.get_unchecked(p as usize) };
                }
            }
        }
        true
    }

    #[inline(always)]
    fn is_ear_grid(&self, ear: i32, a: i32, c: i32) -> bool {
        if self.use_i64 {
            self.is_ear_grid_impl::<true>(ear, a, c)
        } else {
            self.is_ear_grid_impl::<false>(ear, a, c)
        }
    }

    #[inline(always)]
    fn intersects(&self, p1: i32, q1: i32, p2: i32, q2: i32) -> bool {
        let np1 = self.nodes[p1 as usize];
        let nq1 = self.nodes[q1 as usize];
        let np2 = self.nodes[p2 as usize];
        let nq2 = self.nodes[q2 as usize];
        segments_intersect(
            np1.x as i64,
            np1.y as i64,
            nq1.x as i64,
            nq1.y as i64,
            np2.x as i64,
            np2.y as i64,
            nq2.x as i64,
            nq2.y as i64,
        )
    }

    #[inline(always)]
    fn locally_inside(&self, a: i32, b: i32) -> bool {
        let na = self.nodes[a as usize];
        let pa = na.prev;
        let next_a = na.next;
        if self.turn(pa, a, next_a) > 0 {
            self.turn(a, b, next_a) <= 0 && self.turn(a, pa, b) <= 0
        } else {
            self.turn(a, b, pa) > 0 || self.turn(a, next_a, b) > 0
        }
    }

    fn middle_inside(&self, a: i32, b: i32) -> bool {
        let na = self.nodes[a as usize];
        let nb = self.nodes[b as usize];
        let mx = na.x as i64 + nb.x as i64;
        let my = na.y as i64 + nb.y as i64;
        let mut p = a;
        let mut inside = false;
        loop {
            let np = self.nodes[p as usize];
            let q = np.next;
            let nq = self.nodes[q as usize];
            let py = 2 * np.y as i64;
            let qy = 2 * nq.y as i64;
            if (py > my) != (qy > my) {
                let o = orient(2 * np.x as i64, py, 2 * nq.x as i64, qy, mx, my);
                if (py < qy && o > 0) || (py > qy && o < 0) {
                    inside = !inside;
                }
            }
            p = q;
            if p == a {
                break;
            }
        }
        inside
    }

    fn intersects_polygon(&mut self, a: i32, b: i32) -> bool {
        let via = self.nodes[a as usize].vi;
        let vib = self.nodes[b as usize].vi;
        let mut p = a;
        loop {
            let np = self.nodes[p as usize];
            let q = np.next;
            let nq = self.nodes[q as usize];
            self.budget -= 1;
            if np.vi != via
                && nq.vi != via
                && np.vi != vib
                && nq.vi != vib
                && self.intersects(p, q, a, b)
            {
                return true;
            }
            p = q;
            if p == a {
                break;
            }
        }
        false
    }

    fn is_valid_diagonal(&mut self, a: i32, b: i32) -> bool {
        let na = self.nodes[a as usize];
        let nb = self.nodes[b as usize];
        let vib = nb.vi;
        self.nodes[na.next as usize].vi != vib
            && self.nodes[na.prev as usize].vi != vib
            && !self.intersects_polygon(a, b)
            && ((self.locally_inside(a, b)
                && self.locally_inside(b, a)
                && self.middle_inside(a, b)
                && (self.turn(na.prev, a, nb.prev) != 0 || self.turn(a, nb.prev, b) != 0))
                || (self.equals(a, b)
                    && self.turn(na.prev, a, na.next) < 0
                    && self.turn(nb.prev, b, nb.next) < 0))
    }

    fn split_polygon(&mut self, a: i32, b: i32) -> i32 {
        let na = self.nodes[a as usize];
        let nb = self.nodes[b as usize];
        let a2 = self.new_node(na.vi, na.x, na.y);
        let b2 = self.new_node(nb.vi, nb.x, nb.y);
        let an = na.next;
        let bp = nb.prev;
        self.nodes[a as usize].next = b;
        self.nodes[b as usize].prev = a;
        self.nodes[a2 as usize].next = an;
        self.nodes[an as usize].prev = a2;
        self.nodes[b2 as usize].next = a2;
        self.nodes[a2 as usize].prev = b2;
        self.nodes[bp as usize].next = b2;
        self.nodes[b2 as usize].prev = bp;
        b2
    }

    fn cure_local_intersections(&mut self, start_in: i32) -> i32 {
        let mut p = start_in;
        let mut start = start_in;
        loop {
            let np_node = self.nodes[p as usize];
            let a = np_node.prev;
            let np = np_node.next;
            let b = self.nodes[np as usize].next;
            if !self.equals(a, b)
                && self.intersects(a, p, np, b)
                && self.locally_inside(a, b)
                && self.locally_inside(b, a)
            {
                self.emit(a, p, b);
                let q = p;
                let qn = self.nodes[q as usize].next;
                self.remove_node(q);
                self.remove_node(qn);
                p = b;
                start = b;
            }
            p = self.nodes[p as usize].next;
            if p == start {
                break;
            }
        }
        self.filter_points(p, -1)
    }

    fn earcut_linked(&mut self, ear_in: i32, pass: i32) {
        if ear_in < 0 {
            return;
        }
        let n0 = self.nodes[ear_in as usize];
        if n0.prev == n0.next {
            return;
        }
        if self.nodes.len() <= 64 {
            self.grid_active = false;
            let use_i64 = self.use_i64;
            let mut reflex_mask: u64 = 0;
            let mut u = ear_in;
            loop {
                let nu = unsafe { *self.nodes.get_unchecked(u as usize) };
                if self.turn_nonpos(nu.prev, u, nu.next) {
                    reflex_mask |= 1u64 << (u as u32);
                }
                u = nu.next;
                if u == ear_in {
                    break;
                }
            }
            let mut ear = ear_in;
            let mut stop = ear_in;
            while unsafe {
                let ne = *self.nodes.get_unchecked(ear as usize);
                ne.prev != ne.next
            } {
                let ne = unsafe { *self.nodes.get_unchecked(ear as usize) };
                let pv = ne.prev;
                let nx = ne.next;
                let ok = if (reflex_mask & (1u64 << (ear as u32))) != 0 {
                    false
                } else {
                    let mut cand = reflex_mask & !((1u64 << (pv as u32)) | (1u64 << (nx as u32)));
                    if cand == 0 {
                        true
                    } else {
                        let na = unsafe { *self.nodes.get_unchecked(pv as usize) };
                        let nc = unsafe { *self.nodes.get_unchecked(nx as usize) };
                        let (ax, ay) = (na.x, na.y);
                        let (bx, by) = (ne.x, ne.y);
                        let (cx, cy) = (nc.x, nc.y);
                        let x0 = ax.min(bx.min(cx));
                        let x1 = ax.max(bx.max(cx));
                        let y0 = ay.min(by.min(cy));
                        let y1 = ay.max(by.max(cy));
                        let dx_box = x1.wrapping_sub(x0) as u32;
                        let dy_box = y1.wrapping_sub(y0) as u32;
                        let (ax64, ay64) = (ax as i64, ay as i64);
                        let (bx64, by64) = (bx as i64, by as i64);
                        let (cx64, cy64) = (cx as i64, cy as i64);
                        let (abx, aby) = (bx64 - ax64, by64 - ay64);
                        let (bcx, bcy) = (cx64 - bx64, cy64 - by64);
                        let (cax, cay) = (ax64 - cx64, ay64 - cy64);
                        let mut good = true;
                        while cand != 0 {
                            let p = cand.trailing_zeros() as usize;
                            cand &= cand - 1;
                            let np = unsafe { *self.nodes.get_unchecked(p) };
                            let px = np.x;
                            let py = np.y;
                            if ((px.wrapping_sub(x0) as u32) <= dx_box)
                                & ((py.wrapping_sub(y0) as u32) <= dy_box)
                                && !(ax == px && ay == py)
                            {
                                let (px64, py64) = (px as i64, py as i64);
                                let hit = if use_i64 {
                                    abx * (py64 - ay64) >= aby * (px64 - ax64)
                                        && bcx * (py64 - by64) >= bcy * (px64 - bx64)
                                        && cax * (py64 - cy64) >= cay * (px64 - cx64)
                                } else {
                                    (abx as i128) * ((py64 - ay64) as i128)
                                        >= (aby as i128) * ((px64 - ax64) as i128)
                                        && (bcx as i128) * ((py64 - by64) as i128)
                                            >= (bcy as i128) * ((px64 - bx64) as i128)
                                        && (cax as i128) * ((py64 - cy64) as i128)
                                            >= (cay as i128) * ((px64 - cx64) as i128)
                                };
                                if hit {
                                    good = false;
                                    break;
                                }
                            }
                        }
                        good
                    }
                };
                if ok {
                    self.emit(pv, ear, nx);
                    let nx_next = unsafe { self.nodes.get_unchecked(nx as usize).next };
                    self.remove_node(ear);
                    if pv == nx_next {
                        break;
                    }
                    let pv_prev = unsafe { self.nodes.get_unchecked(pv as usize).prev };
                    if self.turn_nonpos(pv_prev, pv, nx) {
                        reflex_mask |= 1u64 << (pv as u32);
                    } else {
                        reflex_mask &= !(1u64 << (pv as u32));
                    }
                    if self.turn_nonpos(pv, nx, nx_next) {
                        reflex_mask |= 1u64 << (nx as u32);
                    } else {
                        reflex_mask &= !(1u64 << (nx as u32));
                    }
                    ear = nx_next;
                    stop = ear;
                } else {
                    ear = nx;
                    if ear == stop {
                        match pass {
                            0 => {
                                let e = self.filter_points(ear, -1);
                                self.earcut_linked(e, 1);
                            }
                            1 => {
                                let e = self.filter_points(ear, -1);
                                let e = self.cure_local_intersections(e);
                                self.earcut_linked(e, 2);
                            }
                            _ => self.split_earcut(ear),
                        }
                        break;
                    }
                }
            }
            return;
        }
        self.rebuild_reflex(ear_in);
        let mut ear = ear_in;
        let mut stop = ear_in;
        while unsafe {
            let ne = *self.nodes.get_unchecked(ear as usize);
            ne.prev != ne.next
        } {
            let ne = unsafe { *self.nodes.get_unchecked(ear as usize) };
            let pv = ne.prev;
            let nx = ne.next;
            let ok = if ne.reflex_idx >= 0 {
                false
            } else if self.reflex_node.is_empty() {
                true
            } else if self.grid_active && self.reflex_node.len() >= 64 {
                self.is_ear_grid(ear, pv, nx)
            } else {
                self.is_ear_reflex(ear, pv, nx)
            };
            if ok {
                self.emit(pv, ear, nx);
                let nx_next = self.nodes[nx as usize].next;
                self.remove_node(ear);
                if pv == nx_next {
                    break;
                }
                self.update_reflex(pv);
                self.update_reflex(nx);
                ear = nx_next;
                stop = ear;
            } else {
                ear = nx;
                if ear == stop {
                    match pass {
                        0 => {
                            let e = self.filter_points(ear, -1);
                            self.earcut_linked(e, 1);
                        }
                        1 => {
                            let e = self.filter_points(ear, -1);
                            let e = self.cure_local_intersections(e);
                            self.earcut_linked(e, 2);
                        }
                        _ => self.split_earcut(ear),
                    }
                    break;
                }
            }
        }
    }

    fn split_earcut(&mut self, start: i32) {
        let mut a = start;
        loop {
            let mut b = self.nodes[self.nodes[a as usize].next as usize].next;
            while b != self.nodes[a as usize].prev {
                if self.budget <= 0 {
                    return;
                }
                if self.nodes[a as usize].vi != self.nodes[b as usize].vi
                    && self.is_valid_diagonal(a, b)
                {
                    let c = self.split_polygon(a, b);
                    let a_next = self.nodes[a as usize].next;
                    let a_f = self.filter_points(a, a_next);
                    let c_next = self.nodes[c as usize].next;
                    let c_f = self.filter_points(c, c_next);
                    self.earcut_linked(a_f, 0);
                    self.earcut_linked(c_f, 0);
                    return;
                }
                b = self.nodes[b as usize].next;
            }
            a = self.nodes[a as usize].next;
            if a == start {
                break;
            }
        }
    }

    // Whether the ring comes to `p` and goes back the way it came (its neighbours on the
    // same side of it, on one line: a spike's tip).
    #[inline(always)]
    fn is_spike(&self, p: i32) -> bool {
        let np = self.nodes[p as usize];
        let a = self.nodes[np.prev as usize];
        let b = self.nodes[np.next as usize];
        let (ax, ay) = (a.x as i64 - np.x as i64, a.y as i64 - np.y as i64);
        let (bx, by) = (b.x as i64 - np.x as i64, b.y as i64 - np.y as i64);
        cross_i128(ax, ay, bx, by) == 0
            && (ax as i128) * (bx as i128) + (ay as i128) * (by as i128) > 0
    }

    // Removes the spikes of a ring (a zero-width part going out and back: Sutherland-
    // Hodgman's bridges along a cell's border, a ring touching itself at a point it
    // reaches and leaves the same way), and the repeated points left where a spike was
    // cut off, until none is left; nothing if the ring has no spike. The area of every
    // region is unchanged. Returns a node of the ring, -1 if fewer than 3 are left.
    fn remove_spikes(&mut self, start: i32) -> i32 {
        let mut any = false;
        let mut p = start;
        loop {
            if self.is_spike(p) {
                any = true;
                break;
            }
            p = self.nodes[p as usize].next;
            if p == start {
                break;
            }
        }
        if !any {
            return start;
        }
        let mut p = start;
        let mut end = start;
        loop {
            let np = self.nodes[p as usize];
            if np.next == p || np.next == np.prev {
                return -1;
            }
            if self.is_spike(p) || self.equals(p, np.next) {
                self.remove_node(p);
                p = np.prev;
                end = p;
                continue;
            }
            p = np.next;
            if p == end {
                break;
            }
        }
        p
    }

    fn leftmost(&self, start: i32) -> i32 {
        let mut p = start;
        let mut best = start;
        let mut best_x = self.nodes[best as usize].x;
        let mut best_y = self.nodes[best as usize].y;
        loop {
            let nd = self.nodes[p as usize];
            if nd.x < best_x || (nd.x == best_x && nd.y < best_y) {
                best = p;
                best_x = nd.x;
                best_y = nd.y;
            }
            p = nd.next;
            if p == start {
                break;
            }
        }
        best
    }

    #[inline(always)]
    fn sector_contains_sector(&self, m: i32, p: i32) -> bool {
        let nm = self.nodes[m as usize];
        let np = self.nodes[p as usize];
        self.turn(nm.prev, m, np.prev) > 0 && self.turn(np.next, m, nm.next) > 0
    }

    fn find_hole_bridge(&self, hole: i32, outer: i32) -> i32 {
        let nh = self.nodes[hole as usize];
        let hx = nh.x as i64;
        let hy = nh.y as i64;
        if self.equals(hole, outer) {
            return outer;
        }
        let mut qx = f64::NEG_INFINITY;
        let mut m = -1i32;
        let mut other = -1i32;
        let mut p = outer;
        loop {
            let np = self.nodes[p as usize];
            let pn = np.next;
            let npn = self.nodes[pn as usize];
            if nh.x == npn.x && nh.y == npn.y {
                return pn;
            }
            let py = np.y as i64;
            let pny = npn.y as i64;
            if hy <= py && hy >= pny && pny != py {
                let o = self.turn(p, pn, hole);
                if o >= 0 {
                    let px = np.x as i64;
                    let pnx = npn.x as i64;
                    let xf = (px as f64)
                        + ((hy - py) as f64) * ((pnx - px) as f64) / ((pny - py) as f64);
                    if o == 0 {
                        return if px < pnx { p } else { pn };
                    } else if xf > qx {
                        qx = xf;
                        if px < pnx {
                            m = p;
                            other = pn;
                        } else {
                            m = pn;
                            other = p;
                        }
                    }
                }
            }
            p = pn;
            if p == outer {
                break;
            }
        }
        if m < 0 {
            return -1;
        }
        let m0 = m;
        let o = other;
        let nm0 = self.nodes[m0 as usize];
        let mx = nm0.x as i64;
        let my = nm0.y as i64;
        let i_is_m = my == hy;
        let in_tri = |q: i32| -> bool {
            let qy = self.nodes[q as usize].y as i64;
            let o_im = if i_is_m { 0 } else { self.turn(m0, o, q) };
            let horiz = qy.cmp(&hy) as i32;
            if hy < my {
                self.turn(hole, m0, q) >= 0 && o_im >= 0 && horiz >= 0
            } else {
                -o_im >= 0 && self.turn(m0, hole, q) >= 0 && -horiz >= 0
            }
        };
        let mut tan_num: i64 = 1;
        let mut tan_den: i64 = 0;
        let mut best = m0;
        let mut cur = m0;
        loop {
            let nc = self.nodes[cur as usize];
            let px = nc.x as i64;
            let py = nc.y as i64;
            if hx >= px && px >= mx && hx != px && in_tri(cur) {
                let num = (hy - py).abs();
                let den = hx - px;
                let c = det_sign(num, tan_den, tan_num, den);
                if self.locally_inside(cur, hole)
                    && (c < 0
                        || (c == 0
                            && (px > self.nodes[best as usize].x as i64
                                || (px == self.nodes[best as usize].x as i64
                                    && self.sector_contains_sector(best, cur)))))
                {
                    best = cur;
                    tan_num = num;
                    tan_den = den;
                }
            }
            cur = nc.next;
            if cur == m0 {
                break;
            }
        }
        best
    }

    fn eliminate_hole(&mut self, hole: i32, outer: i32) -> i32 {
        if !self.touch.is_empty() {
            return self.eliminate_hole_touching(hole, outer);
        }
        let bridge = self.find_hole_bridge(hole, outer);
        if bridge < 0 {
            return outer;
        }
        let bridge_reverse = self.split_polygon(bridge, hole);
        let br_next = self.nodes[bridge_reverse as usize].next;
        let _ = self.filter_points(bridge_reverse, br_next);
        let b_next = self.nodes[bridge as usize].next;
        self.filter_points(bridge, b_next)
    }

    // ---- Rings meeting at points ----
    //
    // Both kinds of rings keep the polygon on their left (the outer ring is linked
    // counter-clockwise, the holes clockwise), so at a node `o` of the outer ring at a
    // point T the polygon is, near T, the sector swept counter-clockwise from the
    // direction of `o`'s next point to that of its previous one; and a hole node `h` at T
    // occupies the sector swept from its previous point to its next one. A ring can pass
    // through T several times (Sutherland-Hodgman gives a cell corner twice, OSM rings
    // touch themselves): each pass has its own sector, and a neighbour at T itself (a
    // repeated point) is not a direction, so the neighbours are taken past it. A pass
    // that comes to T and goes back the way it came (a spike) has an empty sector.

    #[inline(always)]
    fn is_live(&self, n: i32) -> bool {
        let p = self.nodes[n as usize].prev;
        p >= 0 && self.nodes[p as usize].next == n
    }

    // The neighbour of `n` (previous or next) past the nodes at `n`'s point; -1 if all are.
    fn away(&self, n: i32, forward: bool) -> i32 {
        let nn = self.nodes[n as usize];
        let mut m = if forward { nn.next } else { nn.prev };
        while m != n {
            let nm = self.nodes[m as usize];
            if nm.x != nn.x || nm.y != nn.y {
                return m;
            }
            m = if forward { nm.next } else { nm.prev };
        }
        -1
    }

    #[inline(always)]
    fn dir(&self, from: i32, to: i32) -> (i64, i64) {
        let a = self.nodes[from as usize];
        let b = self.nodes[to as usize];
        (b.x as i64 - a.x as i64, b.y as i64 - a.y as i64)
    }

    // Whether the hole's pass at `h` fits in the sector of the outer ring's pass at `o`
    // (same point): `Some(true)` with a sector of nonzero width, `Some(false)` a spike,
    // `None` if it does not fit (or `o`'s sector is empty).
    fn hole_fits(&self, o: i32, h: i32) -> Option<bool> {
        let (po, no, ph, nh) = (
            self.away(o, false),
            self.away(o, true),
            self.away(h, false),
            self.away(h, true),
        );
        if po < 0 || no < 0 || ph < 0 || nh < 0 {
            return None;
        }
        let r = self.dir(o, no);
        let (dpo, dph, dnh) = (self.dir(o, po), self.dir(o, ph), self.dir(o, nh));
        if angle_half(r.0, r.1, dpo.0, dpo.1) == 0 && cross_i128(r.0, r.1, dpo.0, dpo.1) == 0 {
            return None;
        }
        let w = angle_cmp(r, dph, dnh);
        if w != Ordering::Greater && angle_cmp(r, dnh, dpo) != Ordering::Greater {
            Some(w == Ordering::Less)
        } else {
            None
        }
    }

    // Whether the direction from `o` to the point `t` lies strictly inside the sector of
    // the outer ring's pass at `o` (never, if that sector is empty).
    fn sector_has(&self, o: i32, t: i32) -> bool {
        let (po, no) = (self.away(o, false), self.away(o, true));
        if po < 0 || no < 0 {
            return false;
        }
        let r = self.dir(o, no);
        let (dpo, dt) = (self.dir(o, po), self.dir(o, t));
        if dt == (0, 0) {
            return false;
        }
        let along = |d: (i64, i64)| {
            angle_half(r.0, r.1, d.0, d.1) == 0 && cross_i128(r.0, r.1, d.0, d.1) == 0
        };
        !along(dpo) && !along(dt) && angle_cmp(r, dt, dpo) == Ordering::Less
    }

    fn touch_nodes(&self, x: i32, y: i32) -> Option<usize> {
        self.touch
            .binary_search_by_key(&point_key(x, y), |e| e.0)
            .ok()
    }

    // The points of the polygon where rings meet: two passes or more, after the rings and
    // holes are linked. Leaves `touch` empty when there is none.
    fn find_touch_points(&mut self) {
        self.keys.clear();
        for i in 0..self.nodes.len() {
            if self.is_live(i as i32) {
                let nd = self.nodes[i];
                self.keys.push((point_key(nd.x, nd.y), i as i32));
            }
        }
        self.keys.sort_unstable();
        let mut i = 0;
        let n = self.keys.len();
        while i < n {
            let mut j = i + 1;
            while j < n && self.keys[j].0 == self.keys[i].0 {
                j += 1;
            }
            if j - i >= 2 {
                // passes: nodes whose previous node is elsewhere
                let mut passes = 0;
                for k in i..j {
                    let nd = self.nodes[self.keys[k].1 as usize];
                    let pv = self.nodes[nd.prev as usize];
                    if pv.x != nd.x || pv.y != nd.y {
                        passes += 1;
                    }
                }
                if passes >= 2 {
                    let v: Vec<i32> = self.keys[i..j].iter().map(|e| e.1).collect();
                    self.touch.push((self.keys[i].0, v));
                }
            }
            i = j;
        }
    }

    fn note_copy(&mut self, n: i32) {
        let nd = self.nodes[n as usize];
        if let Some(k) = self.touch_nodes(nd.x, nd.y) {
            self.touch[k].1.push(n);
        }
        if self.in_outer.len() <= n as usize {
            self.in_outer.resize(n as usize + 1, false);
        }
        self.in_outer[n as usize] = true;
    }

    // When the hole's leftmost point (`hole`, where earcut v3 starts the hole's bridge, or
    // splices the hole if the outer ring has a vertex there) is a point of the outer ring:
    // a pass of the hole there and a pass of the outer ring there such that the hole's
    // sector fits in the outer ring's. One of nonzero width if there is one: a spike's
    // empty sector fits anywhere, but splicing there would leave the hole's real pass at
    // the point crossing the outer ring. Only at the leftmost point: splicing at any
    // shared point, as the user's other triangulator does, covered two pieces of the
    // clipped test corpus wrongly that the bridge covers exactly.
    fn find_touch(&self, hole: i32) -> Option<(i32, i32)> {
        let lm = self.nodes[hole as usize];
        let k = self.touch_nodes(lm.x, lm.y)?;
        let mut spike = None;
        let mut h = hole;
        loop {
            let nh = self.nodes[h as usize];
            if nh.x == lm.x && nh.y == lm.y {
                for &o in &self.touch[k].1 {
                    if (o as usize) < self.in_outer.len()
                        && self.in_outer[o as usize]
                        && self.is_live(o)
                    {
                        match self.hole_fits(o, h) {
                            Some(true) => return Some((o, h)),
                            Some(false) => {
                                if spike.is_none() {
                                    spike = Some((o, h))
                                }
                            }
                            None => (),
                        }
                    }
                }
            }
            h = nh.next;
            if h == hole {
                break;
            }
        }
        spike
    }

    // The end of a bridge from the hole's point `hole`: of the outer ring's passes at the
    // point of `bridge`, one whose sector holds the bridge strictly (`bridge` itself if it
    // does, or if none does).
    fn pass_for_bridge(&self, bridge: i32, hole: i32) -> i32 {
        let nb = self.nodes[bridge as usize];
        let Some(k) = self.touch_nodes(nb.x, nb.y) else {
            return bridge;
        };
        if self.sector_has(bridge, hole) {
            return bridge;
        }
        for &o in &self.touch[k].1 {
            if o != bridge
                && (o as usize) < self.in_outer.len()
                && self.in_outer[o as usize]
                && self.is_live(o)
                && self.sector_has(o, hole)
            {
                return o;
            }
        }
        bridge
    }

    fn eliminate_hole_touching(&mut self, hole: i32, outer: i32) -> i32 {
        let (bridge, h) = match self.find_touch(hole) {
            Some((o, h)) => {
                // after the last node of the outer ring's pass at the point
                let mut o = o;
                loop {
                    let nx = self.nodes[o as usize].next;
                    if self.equals(nx, o) && nx != o {
                        o = nx
                    } else {
                        break;
                    }
                }
                (o, h)
            }
            None => {
                let b = self.find_hole_bridge(hole, outer);
                if b < 0 {
                    return outer;
                }
                (self.pass_for_bridge(b, hole), hole)
            }
        };
        let mut p = h;
        loop {
            if self.in_outer.len() <= p as usize {
                self.in_outer.resize(p as usize + 1, false);
            }
            self.in_outer[p as usize] = true;
            p = self.nodes[p as usize].next;
            if p == h {
                break;
            }
        }
        let bridge_reverse = self.split_polygon(bridge, h);
        let a2 = self.nodes[bridge_reverse as usize].next;
        self.note_copy(bridge_reverse);
        self.note_copy(a2);
        let br_next = self.nodes[bridge_reverse as usize].next;
        let _ = self.filter_points(bridge_reverse, br_next);
        let b_next = self.nodes[bridge as usize].next;
        self.filter_points(bridge, b_next)
    }

    fn triangulate(&mut self, xs: &[i32], ys: &[i32], rings_tagged: &[isize], offset: isize) {
        let nr = rings_tagged.len().saturating_sub(1);
        let n = xs.len();
        if nr == 0 {
            self.out.clear();
            return;
        }
        let r0 = (rings_tagged[0] >> 1) as usize;
        let r1 = (rings_tagged[1] >> 1) as usize;
        if r1 < r0 + 3 {
            self.out.clear();
            return;
        }
        let cap = n + 2 * nr + 16;
        self.reset(cap, offset, (200 * n as i64) + 100_000);
        let outer = self.linked_list(xs, ys, r0, r1 - r0, true);
        if outer < 0 || self.nodes[outer as usize].next == self.nodes[outer as usize].prev {
            return;
        }
        let outer = if nr > 1 {
            self.remove_spikes(outer)
        } else {
            outer
        };
        if outer < 0 {
            return;
        }
        let mut outer = outer;
        if nr > 1 {
            self.holes.clear();
            for k in 1..nr {
                let rk0 = (rings_tagged[k] >> 1) as usize;
                let rk1 = (rings_tagged[k + 1] >> 1) as usize;
                if rk1 >= rk0 + 3 {
                    let l = self.linked_list(xs, ys, rk0, rk1 - rk0, false);
                    let l = if l >= 0 { self.remove_spikes(l) } else { l };
                    if l >= 0 {
                        let lm = self.leftmost(l);
                        self.holes.push(lm);
                    }
                }
            }
            self.find_touch_points();
            if !self.touch.is_empty() {
                self.in_outer.clear();
                self.in_outer.resize(self.nodes.len(), false);
                let mut p = outer;
                loop {
                    self.in_outer[p as usize] = true;
                    p = self.nodes[p as usize].next;
                    if p == outer {
                        break;
                    }
                }
            }
            let nodes = &self.nodes;
            self.holes.sort_by(|&a, &b| {
                let na = nodes[a as usize];
                let nb = nodes[b as usize];
                match na.x.cmp(&nb.x) {
                    Ordering::Equal => match na.y.cmp(&nb.y) {
                        Ordering::Equal => {
                            let nna = nodes[na.next as usize];
                            let nnb = nodes[nb.next as usize];
                            let sa = (nna.y as i64 - na.y as i64) as f64
                                / (nna.x as i64 - na.x as i64) as f64;
                            let sb = (nnb.y as i64 - nb.y as i64) as f64
                                / (nnb.x as i64 - nb.x as i64) as f64;
                            ocaml_float_cmp(sa, sb)
                        }
                        o => o,
                    },
                    o => o,
                }
            });
            for idx in 0..self.holes.len() {
                let h = self.holes[idx];
                outer = self.eliminate_hole(h, outer);
            }
        }
        if n > 0 {
            let mut xmin = xs[0];
            let mut xmax = xs[0];
            let mut ymin = ys[0];
            let mut ymax = ys[0];
            for i in 1..n {
                let vx = unsafe { *xs.get_unchecked(i) };
                let vy = unsafe { *ys.get_unchecked(i) };
                if vx < xmin {
                    xmin = vx;
                }
                if vx > xmax {
                    xmax = vx;
                }
                if vy < ymin {
                    ymin = vy;
                }
                if vy > ymax {
                    ymax = vy;
                }
            }
            self.minx = xmin;
            self.miny = ymin;
            let sx = xmax as i64 - xmin as i64;
            let sy = ymax as i64 - ymin as i64;
            self.sx = sx;
            self.sy = sy;
            #[cfg(test)]
            let allow_i64 = !self.force_linear;
            #[cfg(not(test))]
            let allow_i64 = true;
            self.use_i64 = allow_i64 && (sx as u128) * (sy as u128) <= (i64::MAX as u128);
        }
        self.earcut_linked(outer, 0);
    }
}

thread_local! {
    static EARCUT: RefCell<EarcutState> = RefCell::new(EarcutState::new());
}

/// Stack-allocated fast path for single-ring polygons with `3 <= len <= 64`:
/// tracks reflex vertices in a single `u64` bitmask, avoids `EARCUT` TLS/Vec traffic,
/// and writes tagged OCaml indices directly into `dst`. Returns `None` if pass 0 stalls
trait TriOut {
    fn capacity(&self) -> usize;
    unsafe fn write_tri(&mut self, pos: usize, a: isize, b: isize, c: isize);
}

struct TaggedOut<'a>(&'a mut [isize]);
impl<'a> TriOut for TaggedOut<'a> {
    #[inline(always)]
    fn capacity(&self) -> usize {
        self.0.len()
    }
    #[inline(always)]
    unsafe fn write_tri(&mut self, pos: usize, a: isize, b: isize, c: isize) {
        unsafe {
            *self.0.get_unchecked_mut(pos) = (a << 1) | 1;
            *self.0.get_unchecked_mut(pos + 1) = (b << 1) | 1;
            *self.0.get_unchecked_mut(pos + 2) = (c << 1) | 1;
        }
    }
}

struct I32Out<'a>(&'a mut [i32]);
impl<'a> TriOut for I32Out<'a> {
    #[inline(always)]
    fn capacity(&self) -> usize {
        self.0.len()
    }
    #[inline(always)]
    unsafe fn write_tri(&mut self, pos: usize, a: isize, b: isize, c: isize) {
        unsafe {
            *self.0.get_unchecked_mut(pos) = a as i32;
            *self.0.get_unchecked_mut(pos + 1) = b as i32;
            *self.0.get_unchecked_mut(pos + 2) = c as i32;
        }
    }
}

/// Fast zero-allocation earcut for small single-ring polygons (`len <= 64`).
/// Returns `None` if pass 0 stalls (falling back to full `EarcutState` pass 1/2/split)
/// or if `dst` is too small.
#[inline]
fn try_triangulate_small_single_ring<O: TriOut>(
    xs: &[i32],
    ys: &[i32],
    r0: usize,
    r1: usize,
    offset: isize,
    dst: &mut O,
) -> Option<isize> {
    use std::mem::MaybeUninit;
    let len = r1 - r0;
    if len < 3 || len > 64 || r1 > xs.len() || dst.capacity() < 3 * (len - 2) {
        return None;
    }
    let rxs = &xs[r0..r1];
    let rys = &ys[r0..r1];
    let base_v = r0 as isize + offset;
    // Ultra-fast zero-array paths for non-degenerate triangles and strictly convex quads.
    if len == 3 {
        let (x0, y0) = (rxs[0] as i64, rys[0] as i64);
        let (x1, y1) = (rxs[1] as i64, rys[1] as i64);
        let (x2, y2) = (rxs[2] as i64, rys[2] as i64);
        if x2 == x0 && y2 == y0 {
            return Some(0);
        }
        let sign = if ((x0 | x1 | x2 | y0 | y1 | y2) as u64) <= 0x3fff_ffff {
            let c = (x1 - x0) * (y2 - y0) - (y1 - y0) * (x2 - x0);
            if c > 0 {
                1
            } else if c < 0 {
                -1
            } else {
                0
            }
        } else {
            let c = ((x1 - x0) as i128) * ((y2 - y0) as i128)
                - ((y1 - y0) as i128) * ((x2 - x0) as i128);
            if c > 0 {
                1
            } else if c < 0 {
                -1
            } else {
                0
            }
        };
        if sign > 0 {
            unsafe { dst.write_tri(0, base_v + 1, base_v + 2, base_v) };
            return Some(3);
        } else if sign < 0 {
            unsafe { dst.write_tri(0, base_v + 1, base_v, base_v + 2) };
            return Some(3);
        } else {
            return None;
        }
    }
    if len == 4 {
        let (x0, y0) = (rxs[0] as i64, rys[0] as i64);
        let (x3, y3) = (rxs[3] as i64, rys[3] as i64);
        if !(x3 == x0 && y3 == y0) {
            let (x1, y1) = (rxs[1] as i64, rys[1] as i64);
            let (x2, y2) = (rxs[2] as i64, rys[2] as i64);
            let (dx1, dy1) = (x1 - x0, y1 - y0);
            let (dx2, dy2) = (x2 - x0, y2 - y0);
            let (dx3, dy3) = (x3 - x0, y3 - y0);
            let m = dx1.unsigned_abs()
                | dy1.unsigned_abs()
                | dx2.unsigned_abs()
                | dy2.unsigned_abs()
                | dx3.unsigned_abs()
                | dy3.unsigned_abs();
            let (all_pos, all_neg) = if m <= 0x1fff_ffff {
                let t0 = dy3 * dx1 - dx3 * dy1;
                let t1 = dx1 * (dy2 - dy1) - dy1 * (dx2 - dx1);
                let t2 = (dx2 - dx1) * (dy3 - dy2) - (dy2 - dy1) * (dx3 - dx2);
                let t3 = (dy3 - dy2) * dx3 - (dx3 - dx2) * dy3;
                (
                    t0 > 0 && t1 > 0 && t2 > 0 && t3 > 0,
                    t0 < 0 && t1 < 0 && t2 < 0 && t3 < 0,
                )
            } else {
                let t0 = (dy3 as i128) * (dx1 as i128) - (dx3 as i128) * (dy1 as i128);
                let t1 =
                    (dx1 as i128) * ((dy2 - dy1) as i128) - (dy1 as i128) * ((dx2 - dx1) as i128);
                let t2 = ((dx2 - dx1) as i128) * ((dy3 - dy2) as i128)
                    - ((dy2 - dy1) as i128) * ((dx3 - dx2) as i128);
                let t3 =
                    ((dy3 - dy2) as i128) * (dx3 as i128) - ((dx3 - dx2) as i128) * (dy3 as i128);
                (
                    t0 > 0 && t1 > 0 && t2 > 0 && t3 > 0,
                    t0 < 0 && t1 < 0 && t2 < 0 && t3 < 0,
                )
            };
            if all_pos {
                unsafe {
                    dst.write_tri(0, base_v + 2, base_v + 3, base_v);
                    dst.write_tri(3, base_v, base_v + 1, base_v + 2);
                }
                return Some(6);
            } else if all_neg {
                unsafe {
                    dst.write_tri(0, base_v + 1, base_v, base_v + 3);
                    dst.write_tri(3, base_v + 3, base_v + 2, base_v + 1);
                }
                return Some(6);
            }
        }
    }
    if len == 5 {
        let (x0, y0) = (rxs[0] as i64, rys[0] as i64);
        let (x4, y4) = (rxs[4] as i64, rys[4] as i64);
        if !(x4 == x0 && y4 == y0) {
            let (x1, y1) = (rxs[1] as i64, rys[1] as i64);
            let (x2, y2) = (rxs[2] as i64, rys[2] as i64);
            let (x3, y3) = (rxs[3] as i64, rys[3] as i64);
            let (dx1, dy1) = (x1 - x0, y1 - y0);
            let (dx2, dy2) = (x2 - x0, y2 - y0);
            let (dx3, dy3) = (x3 - x0, y3 - y0);
            let (dx4, dy4) = (x4 - x0, y4 - y0);
            let m = dx1.unsigned_abs()
                | dy1.unsigned_abs()
                | dx2.unsigned_abs()
                | dy2.unsigned_abs()
                | dx3.unsigned_abs()
                | dy3.unsigned_abs()
                | dx4.unsigned_abs()
                | dy4.unsigned_abs();
            if m <= 0x1fff_ffff {
                let (e0x, e0y) = (dx1, dy1);
                let (e1x, e1y) = (dx2 - dx1, dy2 - dy1);
                let (e2x, e2y) = (dx3 - dx2, dy3 - dy2);
                let (e3x, e3y) = (dx4 - dx3, dy4 - dy3);
                let (e4x, e4y) = (-dx4, -dy4);
                let t0 = e4x * e0y - e4y * e0x;
                let t1 = e0x * e1y - e0y * e1x;
                let t2 = e1x * e2y - e1y * e2x;
                let t3 = e2x * e3y - e2y * e3x;
                let t4 = e3x * e4y - e3y * e4x;
                let all_pos = t0 > 0 && t1 > 0 && t2 > 0 && t3 > 0 && t4 > 0;
                let all_neg = !all_pos && t0 < 0 && t1 < 0 && t2 < 0 && t3 < 0 && t4 < 0;
                if all_pos || all_neg {
                    let mut rev = 0u32;
                    let mut first = 0i32;
                    let mut prev = 0i32;
                    for ex in [e0x, e1x, e2x, e3x, e4x] {
                        let s = if ex > 0 {
                            1
                        } else if ex < 0 {
                            -1
                        } else {
                            0
                        };
                        if s != 0 {
                            if first == 0 {
                                first = s;
                            } else if prev != 0 && s != prev {
                                rev += 1;
                            }
                            prev = s;
                        }
                    }
                    if first != 0 && prev != 0 && first != prev {
                        rev += 1;
                    }
                    if rev <= 2 {
                        if all_pos {
                            unsafe {
                                dst.write_tri(0, base_v + 3, base_v + 4, base_v);
                                dst.write_tri(3, base_v, base_v + 1, base_v + 2);
                                dst.write_tri(6, base_v + 2, base_v + 3, base_v);
                            }
                        } else {
                            unsafe {
                                dst.write_tri(0, base_v + 1, base_v, base_v + 4);
                                dst.write_tri(3, base_v + 4, base_v + 3, base_v + 2);
                                dst.write_tri(6, base_v + 2, base_v + 1, base_v + 4);
                            }
                        }
                        return Some(9);
                    }
                }
            }
        }
    }
    if len == 6 {
        let (x0, y0) = (rxs[0] as i64, rys[0] as i64);
        let (x5, y5) = (rxs[5] as i64, rys[5] as i64);
        if !(x5 == x0 && y5 == y0) {
            let (x1, y1) = (rxs[1] as i64, rys[1] as i64);
            let (x2, y2) = (rxs[2] as i64, rys[2] as i64);
            let (x3, y3) = (rxs[3] as i64, rys[3] as i64);
            let (x4, y4) = (rxs[4] as i64, rys[4] as i64);
            let (dx1, dy1) = (x1 - x0, y1 - y0);
            let (dx2, dy2) = (x2 - x0, y2 - y0);
            let (dx3, dy3) = (x3 - x0, y3 - y0);
            let (dx4, dy4) = (x4 - x0, y4 - y0);
            let (dx5, dy5) = (x5 - x0, y5 - y0);
            let m = dx1.unsigned_abs()
                | dy1.unsigned_abs()
                | dx2.unsigned_abs()
                | dy2.unsigned_abs()
                | dx3.unsigned_abs()
                | dy3.unsigned_abs()
                | dx4.unsigned_abs()
                | dy4.unsigned_abs()
                | dx5.unsigned_abs()
                | dy5.unsigned_abs();
            if m <= 0x1fff_ffff {
                let (e0x, e0y) = (dx1, dy1);
                let (e1x, e1y) = (dx2 - dx1, dy2 - dy1);
                let (e2x, e2y) = (dx3 - dx2, dy3 - dy2);
                let (e3x, e3y) = (dx4 - dx3, dy4 - dy3);
                let (e4x, e4y) = (dx5 - dx4, dy5 - dy4);
                let (e5x, e5y) = (-dx5, -dy5);
                let t0 = e5x * e0y - e5y * e0x;
                let t1 = e0x * e1y - e0y * e1x;
                let t2 = e1x * e2y - e1y * e2x;
                let t3 = e2x * e3y - e2y * e3x;
                let t4 = e3x * e4y - e3y * e4x;
                let t5 = e4x * e5y - e4y * e5x;
                let all_pos = t0 > 0 && t1 > 0 && t2 > 0 && t3 > 0 && t4 > 0 && t5 > 0;
                let all_neg = !all_pos && t0 < 0 && t1 < 0 && t2 < 0 && t3 < 0 && t4 < 0 && t5 < 0;
                if all_pos || all_neg {
                    let mut rev = 0u32;
                    let mut first = 0i32;
                    let mut prev = 0i32;
                    for ex in [e0x, e1x, e2x, e3x, e4x, e5x] {
                        let s = if ex > 0 {
                            1
                        } else if ex < 0 {
                            -1
                        } else {
                            0
                        };
                        if s != 0 {
                            if first == 0 {
                                first = s;
                            } else if prev != 0 && s != prev {
                                rev += 1;
                            }
                            prev = s;
                        }
                    }
                    if first != 0 && prev != 0 && first != prev {
                        rev += 1;
                    }
                    if rev <= 2 {
                        if all_pos {
                            unsafe {
                                dst.write_tri(0, base_v + 4, base_v + 5, base_v);
                                dst.write_tri(3, base_v, base_v + 1, base_v + 2);
                                dst.write_tri(6, base_v + 2, base_v + 3, base_v + 4);
                                dst.write_tri(9, base_v + 4, base_v, base_v + 2);
                            }
                        } else {
                            unsafe {
                                dst.write_tri(0, base_v + 1, base_v, base_v + 5);
                                dst.write_tri(3, base_v + 5, base_v + 4, base_v + 3);
                                dst.write_tri(6, base_v + 3, base_v + 2, base_v + 1);
                                dst.write_tri(9, base_v + 1, base_v + 5, base_v + 3);
                            }
                        }
                        return Some(12);
                    }
                }
            }
        }
    }
    let (s, xmin, xmax, ymin, ymax) = ring_sign_and_bbox_i32(rxs, rys);
    let forward = s > 0;
    let mut px_u = [MaybeUninit::<i32>::uninit(); 64];
    let mut py_u = [MaybeUninit::<i32>::uninit(); 64];
    let mut prev_u = [MaybeUninit::<u8>::uninit(); 64];
    let mut next_u = [MaybeUninit::<u8>::uninit(); 64];
    let last_idx = (len - 1) as u8;
    let (px, py): (&[i32], &[i32]) = if forward {
        for k in 0..len {
            prev_u[k].write(if k == 0 { last_idx } else { (k - 1) as u8 });
            next_u[k].write(if k + 1 == len { 0 } else { (k + 1) as u8 });
        }
        (rxs, rys)
    } else {
        for k in 0..len {
            let j = len - 1 - k;
            px_u[k].write(unsafe { *rxs.get_unchecked(j) });
            py_u[k].write(unsafe { *rys.get_unchecked(j) });
            prev_u[k].write(if k == 0 { last_idx } else { (k - 1) as u8 });
            next_u[k].write(if k + 1 == len { 0 } else { (k + 1) as u8 });
        }
        unsafe {
            (
                std::slice::from_raw_parts(px_u.as_ptr() as *const i32, len),
                std::slice::from_raw_parts(py_u.as_ptr() as *const i32, len),
            )
        }
    };
    let prev = unsafe { std::slice::from_raw_parts_mut(prev_u.as_mut_ptr() as *mut u8, len) };
    let next = unsafe { std::slice::from_raw_parts_mut(next_u.as_mut_ptr() as *mut u8, len) };
    let v_of = |k: usize| -> isize {
        if forward {
            base_v + k as isize
        } else {
            base_v + (len - 1 - k) as isize
        }
    };
    let n_eff = if unsafe {
        *px.get_unchecked(len - 1) == *px.get_unchecked(0)
            && *py.get_unchecked(len - 1) == *py.get_unchecked(0)
    } {
        let pv = unsafe { *prev.get_unchecked(len - 1) } as usize;
        let nx = unsafe { *next.get_unchecked(len - 1) } as usize;
        unsafe {
            *next.get_unchecked_mut(pv) = nx as u8;
            *prev.get_unchecked_mut(nx) = pv as u8;
        }
        len - 1
    } else {
        len
    };
    if n_eff < 3 {
        return Some(0);
    }
    let last = if n_eff == len { len - 1 } else { 0 };
    let sx = xmax as i64 - xmin as i64;
    let sy = ymax as i64 - ymin as i64;
    let use_i64 = (sx as u128) * (sy as u128) <= (i64::MAX as u128);

    let mut reflex_mask: u64 = 0;
    let mut x_reversals: u32 = 0;
    let mut prev_dx_sign: i32 = 0;
    let mut first_dx_sign: i32 = 0;
    let mut pvx = unsafe { *px.get_unchecked(n_eff - 1) } as i64;
    let mut pvy = unsafe { *py.get_unchecked(n_eff - 1) } as i64;
    let mut ux = unsafe { *px.get_unchecked(0) } as i64;
    let mut uy = unsafe { *py.get_unchecked(0) } as i64;
    for k in 0..n_eff {
        let nx_idx = if k + 1 < n_eff { k + 1 } else { 0 };
        let nxx = unsafe { *px.get_unchecked(nx_idx) } as i64;
        let nxy = unsafe { *py.get_unchecked(nx_idx) } as i64;
        let is_ref = if use_i64 {
            turn_nonpos_safe64(pvx, pvy, ux, uy, nxx, nxy)
        } else {
            turn_nonpos_i64(pvx, pvy, ux, uy, nxx, nxy)
        };
        if is_ref {
            reflex_mask |= 1u64 << k;
        }
        let dx_sign = if nxx > ux {
            1
        } else if nxx < ux {
            -1
        } else {
            0
        };
        if dx_sign != 0 {
            if first_dx_sign == 0 {
                first_dx_sign = dx_sign;
            } else if prev_dx_sign != 0 && dx_sign != prev_dx_sign {
                x_reversals += 1;
            }
            prev_dx_sign = dx_sign;
        }
        pvx = ux;
        pvy = uy;
        ux = nxx;
        uy = nxy;
    }
    if first_dx_sign != 0 && prev_dx_sign != 0 && first_dx_sign != prev_dx_sign {
        x_reversals += 1;
    }
    let mut ear = last;
    let mut out_pos = 0usize;
    // Strictly convex simple polygon (all turns > 0 and <= 2 x-direction reversals, so
    // winding number == 1): every clipped vertex preserves strict convexity, avoiding
    // all per-clip turn re-checks while emitting the exact same earcut order.
    if reflex_mask == 0 && x_reversals <= 2 {
        while unsafe { *prev.get_unchecked(ear) != *next.get_unchecked(ear) } {
            let pv = unsafe { *prev.get_unchecked(ear) } as usize;
            let nx = unsafe { *next.get_unchecked(ear) } as usize;
            unsafe {
                dst.write_tri(out_pos, v_of(pv), v_of(ear), v_of(nx));
            }
            out_pos += 3;
            let nx_next = unsafe { *next.get_unchecked(nx) } as usize;
            unsafe {
                *next.get_unchecked_mut(pv) = nx as u8;
                *prev.get_unchecked_mut(nx) = pv as u8;
            }
            if pv == nx_next {
                break;
            }
            ear = nx_next;
        }
        return Some(out_pos as isize);
    }
    let mut stop = last;
    if use_i64 {
        while unsafe { *prev.get_unchecked(ear) != *next.get_unchecked(ear) } {
            let pv = unsafe { *prev.get_unchecked(ear) } as usize;
            let nx = unsafe { *next.get_unchecked(ear) } as usize;
            let ok = if (reflex_mask & (1u64 << ear)) != 0 {
                false
            } else {
                let mut cand = reflex_mask & !((1u64 << pv) | (1u64 << nx));
                if cand == 0 {
                    true
                } else {
                    let (ax, ay) = unsafe { (*px.get_unchecked(pv), *py.get_unchecked(pv)) };
                    let (bx, by) = unsafe { (*px.get_unchecked(ear), *py.get_unchecked(ear)) };
                    let (cx, cy) = unsafe { (*px.get_unchecked(nx), *py.get_unchecked(nx)) };
                    let x0 = ax.min(bx.min(cx));
                    let x1 = ax.max(bx.max(cx));
                    let y0 = ay.min(by.min(cy));
                    let y1 = ay.max(by.max(cy));
                    let dx_box = x1.wrapping_sub(x0) as u32;
                    let dy_box = y1.wrapping_sub(y0) as u32;
                    let mut good = true;
                    while cand != 0 {
                        let p = cand.trailing_zeros() as usize;
                        cand &= cand - 1;
                        let qx = unsafe { *px.get_unchecked(p) };
                        let qy = unsafe { *py.get_unchecked(p) };
                        if ((qx.wrapping_sub(x0) as u32) <= dx_box)
                            & ((qy.wrapping_sub(y0) as u32) <= dy_box)
                            && !(ax == qx && ay == qy)
                        {
                            let (ax64, ay64) = (ax as i64, ay as i64);
                            let (bx64, by64) = (bx as i64, by as i64);
                            let (cx64, cy64) = (cx as i64, cy as i64);
                            let (px64, py64) = (qx as i64, qy as i64);
                            if (bx64 - ax64) * (py64 - ay64) >= (by64 - ay64) * (px64 - ax64)
                                && (cx64 - bx64) * (py64 - by64) >= (cy64 - by64) * (px64 - bx64)
                                && (ax64 - cx64) * (py64 - cy64) >= (ay64 - cy64) * (px64 - cx64)
                            {
                                good = false;
                                break;
                            }
                        }
                    }
                    good
                }
            };
            if ok {
                unsafe {
                    dst.write_tri(out_pos, v_of(pv), v_of(ear), v_of(nx));
                }
                out_pos += 3;
                let nx_next = unsafe { *next.get_unchecked(nx) } as usize;
                unsafe {
                    *next.get_unchecked_mut(pv) = nx as u8;
                    *prev.get_unchecked_mut(nx) = pv as u8;
                }
                if pv == nx_next {
                    break;
                }
                let pv_prev = unsafe { *prev.get_unchecked(pv) } as usize;
                let pvx = unsafe { *px.get_unchecked(pv) } as i64;
                let pvy = unsafe { *py.get_unchecked(pv) } as i64;
                let nxx = unsafe { *px.get_unchecked(nx) } as i64;
                let nxy = unsafe { *py.get_unchecked(nx) } as i64;
                if turn_nonpos_safe64(
                    unsafe { *px.get_unchecked(pv_prev) } as i64,
                    unsafe { *py.get_unchecked(pv_prev) } as i64,
                    pvx,
                    pvy,
                    nxx,
                    nxy,
                ) {
                    reflex_mask |= 1u64 << pv;
                } else {
                    reflex_mask &= !(1u64 << pv);
                }
                if turn_nonpos_safe64(
                    pvx,
                    pvy,
                    nxx,
                    nxy,
                    unsafe { *px.get_unchecked(nx_next) } as i64,
                    unsafe { *py.get_unchecked(nx_next) } as i64,
                ) {
                    reflex_mask |= 1u64 << nx;
                } else {
                    reflex_mask &= !(1u64 << nx);
                }
                ear = nx_next;
                stop = ear;
            } else {
                ear = nx;
                if ear == stop {
                    return None;
                }
            }
        }
    } else {
        while unsafe { *prev.get_unchecked(ear) != *next.get_unchecked(ear) } {
            let pv = unsafe { *prev.get_unchecked(ear) } as usize;
            let nx = unsafe { *next.get_unchecked(ear) } as usize;
            let ok = if (reflex_mask & (1u64 << ear)) != 0 {
                false
            } else {
                let mut cand = reflex_mask & !((1u64 << pv) | (1u64 << nx));
                if cand == 0 {
                    true
                } else {
                    let (ax, ay) = unsafe { (*px.get_unchecked(pv), *py.get_unchecked(pv)) };
                    let (bx, by) = unsafe { (*px.get_unchecked(ear), *py.get_unchecked(ear)) };
                    let (cx, cy) = unsafe { (*px.get_unchecked(nx), *py.get_unchecked(nx)) };
                    let x0 = ax.min(bx.min(cx));
                    let x1 = ax.max(bx.max(cx));
                    let y0 = ay.min(by.min(cy));
                    let y1 = ay.max(by.max(cy));
                    let dx_box = x1.wrapping_sub(x0) as u32;
                    let dy_box = y1.wrapping_sub(y0) as u32;
                    let mut good = true;
                    while cand != 0 {
                        let p = cand.trailing_zeros() as usize;
                        cand &= cand - 1;
                        let qx = unsafe { *px.get_unchecked(p) };
                        let qy = unsafe { *py.get_unchecked(p) };
                        if ((qx.wrapping_sub(x0) as u32) <= dx_box)
                            & ((qy.wrapping_sub(y0) as u32) <= dy_box)
                            && !(ax == qx && ay == qy)
                        {
                            let (ax64, ay64) = (ax as i64, ay as i64);
                            let (bx64, by64) = (bx as i64, by as i64);
                            let (cx64, cy64) = (cx as i64, cy as i64);
                            let (px64, py64) = (qx as i64, qy as i64);
                            if ((bx64 - ax64) as i128) * ((py64 - ay64) as i128)
                                >= ((by64 - ay64) as i128) * ((px64 - ax64) as i128)
                                && ((cx64 - bx64) as i128) * ((py64 - by64) as i128)
                                    >= ((cy64 - by64) as i128) * ((px64 - bx64) as i128)
                                && ((ax64 - cx64) as i128) * ((py64 - cy64) as i128)
                                    >= ((ay64 - cy64) as i128) * ((px64 - cx64) as i128)
                            {
                                good = false;
                                break;
                            }
                        }
                    }
                    good
                }
            };
            if ok {
                unsafe {
                    dst.write_tri(out_pos, v_of(pv), v_of(ear), v_of(nx));
                }
                out_pos += 3;
                let nx_next = unsafe { *next.get_unchecked(nx) } as usize;
                unsafe {
                    *next.get_unchecked_mut(pv) = nx as u8;
                    *prev.get_unchecked_mut(nx) = pv as u8;
                }
                if pv == nx_next {
                    break;
                }
                let pv_prev = unsafe { *prev.get_unchecked(pv) } as usize;
                let pvx = unsafe { *px.get_unchecked(pv) } as i64;
                let pvy = unsafe { *py.get_unchecked(pv) } as i64;
                let nxx = unsafe { *px.get_unchecked(nx) } as i64;
                let nxy = unsafe { *py.get_unchecked(nx) } as i64;
                if turn_nonpos_i64(
                    unsafe { *px.get_unchecked(pv_prev) } as i64,
                    unsafe { *py.get_unchecked(pv_prev) } as i64,
                    pvx,
                    pvy,
                    nxx,
                    nxy,
                ) {
                    reflex_mask |= 1u64 << pv;
                } else {
                    reflex_mask &= !(1u64 << pv);
                }
                if turn_nonpos_i64(
                    pvx,
                    pvy,
                    nxx,
                    nxy,
                    unsafe { *px.get_unchecked(nx_next) } as i64,
                    unsafe { *py.get_unchecked(nx_next) } as i64,
                ) {
                    reflex_mask |= 1u64 << nx;
                } else {
                    reflex_mask &= !(1u64 << nx);
                }
                ear = nx_next;
                stop = ear;
            } else {
                ear = nx;
                if ear == stop {
                    return None;
                }
            }
        }
    }
    Some(out_pos as isize)
}

/// Triangulate a polygon into `out_tagged` (OCaml `int array` starting at caller's write offset).
/// Returns number of indices written (`>= 0`), or `-needed` if `out_cap` was too small
/// (in which case the caller resizes and calls `osmk_triangulate_drain`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_triangulate_polygon(
    xs: *const i32,
    ys: *const i32,
    n_verts: usize,
    rings_tagged: *const isize,
    n_rings_plus_1: usize,
    offset: isize,
    out_tagged: *mut isize,
    out_cap: usize,
) -> isize {
    if n_verts < 3 || n_rings_plus_1 < 2 {
        return 0;
    }
    let xs = unsafe { std::slice::from_raw_parts(xs, n_verts) };
    let ys = unsafe { std::slice::from_raw_parts(ys, n_verts) };
    let rings = unsafe { std::slice::from_raw_parts(rings_tagged, n_rings_plus_1) };
    if n_rings_plus_1 == 2 {
        let r0 = (rings[0] >> 1) as usize;
        let r1 = (rings[1] >> 1) as usize;
        if r1 < r0 + 3 {
            return 0;
        }
        let len = r1 - r0;
        if len <= 64 && out_cap >= 3 * (len - 2) {
            let mut dst = TaggedOut(unsafe { std::slice::from_raw_parts_mut(out_tagged, out_cap) });
            if let Some(written) =
                try_triangulate_small_single_ring(xs, ys, r0, r1, offset, &mut dst)
            {
                return written;
            }
        }
    }
    EARCUT.with(|cell| {
        let mut st = cell.borrow_mut();
        st.triangulate(xs, ys, rings, offset);
        let len = st.out.len();
        if len == 0 {
            return 0;
        }
        if len > out_cap {
            return -(len as isize);
        }
        let dst = unsafe { std::slice::from_raw_parts_mut(out_tagged, len) };
        for (d, &v) in dst.iter_mut().zip(st.out.iter()) {
            *d = (v << 1) | 1;
        }
        len as isize
    })
}

/// Triangulate a single-ring polygon (`0..len`) directly into an `i32` buffer (zero
/// OCaml array allocation or tagged-int copy). Returns indices written (`>= 0`), or
/// `-needed` if `out_cap` was too small (caller resizes and calls `osmk_triangulate_drain_i32`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_triangulate_single_ring_i32(
    xs: *const i32,
    ys: *const i32,
    len: usize,
    out_i32: *mut i32,
    out_cap: usize,
) -> isize {
    if len < 3 {
        return 0;
    }
    let xs = unsafe { std::slice::from_raw_parts(xs, len) };
    let ys = unsafe { std::slice::from_raw_parts(ys, len) };
    if len <= 64 && out_cap >= 3 * (len - 2) {
        let mut dst = I32Out(unsafe { std::slice::from_raw_parts_mut(out_i32, out_cap) });
        if let Some(written) = try_triangulate_small_single_ring(xs, ys, 0, len, 0, &mut dst) {
            return written;
        }
    }
    let rings_tagged = [1isize, ((len as isize) << 1) | 1];
    EARCUT.with(|cell| {
        let mut st = cell.borrow_mut();
        st.triangulate(xs, ys, &rings_tagged, 0);
        let n = st.out.len();
        if n == 0 {
            return 0;
        }
        if n > out_cap {
            return -(n as isize);
        }
        let dst = unsafe { std::slice::from_raw_parts_mut(out_i32, n) };
        for (d, &v) in dst.iter_mut().zip(st.out.iter()) {
            *d = v as i32;
        }
        n as isize
    })
}

/// Triangulate a whole fill row (multi-polygon, OCaml tagged arrays) and return its exact
/// coverage error `|sum(tri_area2) - poly_area2| + 2 * sum(cw_area2)` without allocating
/// any OCaml triangle arrays or copying into Bigarrays. Returns `-1` if any coordinate
/// exceeds `i32` or the error overflows OCaml `int`, signalling the caller to fall back.
struct RowErrorSink<'a> {
    xs: &'a [i32],
    ys: &'a [i32],
    got: i128,
    cw: i128,
}

impl TriOut for RowErrorSink<'_> {
    #[inline(always)]
    fn capacity(&self) -> usize {
        usize::MAX
    }
    #[inline(always)]
    unsafe fn write_tri(&mut self, _pos: usize, a: isize, b: isize, c: isize) {
        let xa = unsafe { *self.xs.get_unchecked(a as usize) } as i128;
        let ya = unsafe { *self.ys.get_unchecked(a as usize) } as i128;
        let xb = unsafe { *self.xs.get_unchecked(b as usize) } as i128;
        let yb = unsafe { *self.ys.get_unchecked(b as usize) } as i128;
        let xc = unsafe { *self.xs.get_unchecked(c as usize) } as i128;
        let yc = unsafe { *self.ys.get_unchecked(c as usize) } as i128;
        let o = (xb - xa) * (yc - ya) - (xc - xa) * (yb - ya);
        self.got += o;
        if o < 0 {
            self.cw -= o;
        }
    }
}

struct RowErrorScratch {
    xs: Vec<i32>,
    ys: Vec<i32>,
    rings: Vec<isize>,
}

impl RowErrorScratch {
    fn new() -> Self {
        Self {
            xs: Vec::with_capacity(128),
            ys: Vec::with_capacity(128),
            rings: Vec::with_capacity(16),
        }
    }
}

thread_local! {
    static ROW_ERR: RefCell<RowErrorScratch> = RefCell::new(RowErrorScratch::new());
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_row_error_tagged(
    xs_tagged: *const isize,
    ys_tagged: *const isize,
    n_verts: usize,
    parts_tagged: *const isize,
    n_parts_plus_1: usize,
    polys_tagged: *const isize,
    n_polys_plus_1: usize,
) -> isize {
    if n_polys_plus_1 < 2 || n_parts_plus_1 < 2 {
        return 0;
    }
    let xs = unsafe { std::slice::from_raw_parts(xs_tagged, n_verts) };
    let ys = unsafe { std::slice::from_raw_parts(ys_tagged, n_verts) };
    let parts = unsafe { std::slice::from_raw_parts(parts_tagged, n_parts_plus_1) };
    let polys = unsafe { std::slice::from_raw_parts(polys_tagged, n_polys_plus_1) };
    let np = n_polys_plus_1 - 1;

    // Fast path: single-polygon, single-ring triangle or strictly convex quad.
    if np == 1 && n_parts_plus_1 == 2 {
        let v0 = (parts[0] >> 1) as usize;
        let v1 = (parts[1] >> 1) as usize;
        let m = v1.saturating_sub(v0);
        if m == 3 {
            let x0 = (xs[v0] >> 1) as i64;
            let x1 = (xs[v0 + 1] >> 1) as i64;
            let x2 = (xs[v0 + 2] >> 1) as i64;
            let y0 = (ys[v0] >> 1) as i64;
            let y1 = (ys[v0 + 1] >> 1) as i64;
            let y2 = (ys[v0 + 2] >> 1) as i64;
            if x0 >= i32::MIN as i64
                && x0 <= i32::MAX as i64
                && x1 >= i32::MIN as i64
                && x1 <= i32::MAX as i64
                && x2 >= i32::MIN as i64
                && x2 <= i32::MAX as i64
                && y0 >= i32::MIN as i64
                && y0 <= i32::MAX as i64
                && y1 >= i32::MIN as i64
                && y1 <= i32::MAX as i64
                && y2 >= i32::MIN as i64
                && y2 <= i32::MAX as i64
            {
                return 0;
            }
        } else if m == 4 {
            let x0 = (xs[v0] >> 1) as i64;
            let x1 = (xs[v0 + 1] >> 1) as i64;
            let x2 = (xs[v0 + 2] >> 1) as i64;
            let x3 = (xs[v0 + 3] >> 1) as i64;
            let y0 = (ys[v0] >> 1) as i64;
            let y1 = (ys[v0 + 1] >> 1) as i64;
            let y2 = (ys[v0 + 2] >> 1) as i64;
            let y3 = (ys[v0 + 3] >> 1) as i64;
            if x0 >= i32::MIN as i64
                && x0 <= i32::MAX as i64
                && x1 >= i32::MIN as i64
                && x1 <= i32::MAX as i64
                && x2 >= i32::MIN as i64
                && x2 <= i32::MAX as i64
                && x3 >= i32::MIN as i64
                && x3 <= i32::MAX as i64
                && y0 >= i32::MIN as i64
                && y0 <= i32::MAX as i64
                && y1 >= i32::MIN as i64
                && y1 <= i32::MAX as i64
                && y2 >= i32::MIN as i64
                && y2 <= i32::MAX as i64
                && y3 >= i32::MIN as i64
                && y3 <= i32::MAX as i64
            {
                let o0 = orient(x0, y0, x1, y1, x2, y2);
                let o1 = orient(x1, y1, x2, y2, x3, y3);
                let o2 = orient(x2, y2, x3, y3, x0, y0);
                let o3 = orient(x3, y3, x0, y0, x1, y1);
                if (o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0) || (o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0)
                {
                    return 0;
                }
            }
        }
    }

    ROW_ERR.with(|rcell| {
        let mut rsc = rcell.borrow_mut();
        rsc.xs.clear();
        rsc.ys.clear();
        rsc.xs.reserve(n_verts);
        rsc.ys.reserve(n_verts);
        for i in 0..n_verts {
            let x = (unsafe { *xs.get_unchecked(i) } >> 1) as i64;
            let y = (unsafe { *ys.get_unchecked(i) } >> 1) as i64;
            if x < i32::MIN as i64
                || x > i32::MAX as i64
                || y < i32::MIN as i64
                || y > i32::MAX as i64
            {
                return -1;
            }
            rsc.xs.push(x as i32);
            rsc.ys.push(y as i32);
        }

        let mut want: i128 = 0;
        let mut got: i128 = 0;
        let mut cw: i128 = 0;

        for p in 0..np {
            let r0 = (polys[p] >> 1) as usize;
            let r1 = (polys[p + 1] >> 1) as usize;
            if r1 <= r0 {
                continue;
            }
            for k in r0..r1 {
                let a0 = (parts[k] >> 1) as usize;
                let a1 = (parts[k + 1] >> 1) as usize;
                let m = a1.saturating_sub(a0);
                if m >= 3 {
                    let x0 = rsc.xs[a0] as i128;
                    let y0 = rsc.ys[a0] as i128;
                    let mut s: i128 = 0;
                    for i in 1..(m - 1) {
                        let xi = rsc.xs[a0 + i] as i128 - x0;
                        let yi = rsc.ys[a0 + i] as i128 - y0;
                        let x2 = rsc.xs[a0 + i + 1] as i128 - x0;
                        let y2 = rsc.ys[a0 + i + 1] as i128 - y0;
                        s += xi * y2 - x2 * yi;
                    }
                    let a = s.abs();
                    if k == r0 {
                        want += a;
                    } else {
                        want -= a;
                    }
                }
            }

            let v0 = (parts[r0] >> 1) as usize;
            let v1 = (parts[r1] >> 1) as usize;
            let len = v1.saturating_sub(v0);
            if len < 3 {
                continue;
            }
            let pxs = &rsc.xs[v0..v1];
            let pys = &rsc.ys[v0..v1];
            if r1 - r0 == 1 {
                if len <= 64 {
                    let mut sink = RowErrorSink {
                        xs: pxs,
                        ys: pys,
                        got,
                        cw,
                    };
                    if try_triangulate_small_single_ring(pxs, pys, 0, len, 0, &mut sink).is_some() {
                        got = sink.got;
                        cw = sink.cw;
                        continue;
                    }
                }
                let rings_t = [1isize, ((len as isize) << 1) | 1];
                EARCUT.with(|ecell| {
                    let mut st = ecell.borrow_mut();
                    st.triangulate(pxs, pys, &rings_t, 0);
                    let mut i = 0;
                    let n = st.out.len();
                    while i + 2 < n {
                        let a = st.out[i] as usize;
                        let b = st.out[i + 1] as usize;
                        let c = st.out[i + 2] as usize;
                        let xa = unsafe { *pxs.get_unchecked(a) } as i128;
                        let ya = unsafe { *pys.get_unchecked(a) } as i128;
                        let xb = unsafe { *pxs.get_unchecked(b) } as i128;
                        let yb = unsafe { *pys.get_unchecked(b) } as i128;
                        let xc = unsafe { *pxs.get_unchecked(c) } as i128;
                        let yc = unsafe { *pys.get_unchecked(c) } as i128;
                        let o = (xb - xa) * (yc - ya) - (xc - xa) * (yb - ya);
                        got += o;
                        if o < 0 {
                            cw -= o;
                        }
                        i += 3;
                    }
                });
            } else {
                rsc.rings.clear();
                for k in r0..=r1 {
                    let off = ((parts[k] >> 1) as usize - v0) as isize;
                    rsc.rings.push((off << 1) | 1);
                }
                let pxs = &rsc.xs[v0..v1];
                let pys = &rsc.ys[v0..v1];
                let rslice = &rsc.rings;
                EARCUT.with(|ecell| {
                    let mut st = ecell.borrow_mut();
                    st.triangulate(pxs, pys, rslice, 0);
                    let mut i = 0;
                    let n = st.out.len();
                    while i + 2 < n {
                        let a = st.out[i] as usize;
                        let b = st.out[i + 1] as usize;
                        let c = st.out[i + 2] as usize;
                        let xa = unsafe { *pxs.get_unchecked(a) } as i128;
                        let ya = unsafe { *pys.get_unchecked(a) } as i128;
                        let xb = unsafe { *pxs.get_unchecked(b) } as i128;
                        let yb = unsafe { *pys.get_unchecked(b) } as i128;
                        let xc = unsafe { *pxs.get_unchecked(c) } as i128;
                        let yc = unsafe { *pys.get_unchecked(c) } as i128;
                        let o = (xb - xa) * (yc - ya) - (xc - xa) * (yb - ya);
                        got += o;
                        if o < 0 {
                            cw -= o;
                        }
                        i += 3;
                    }
                });
            }
        }

        let err = (got - want).abs() + (cw << 1);
        if err > (isize::MAX >> 2) as i128 {
            -1
        } else {
            err as isize
        }
    })
}

/// Drain previously computed triangulation output directly into an `i32` buffer.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_triangulate_drain_i32(out_i32: *mut i32, out_cap: usize) -> isize {
    EARCUT.with(|cell| {
        let st = cell.borrow();
        let len = st.out.len().min(out_cap);
        if len == 0 {
            return 0;
        }
        let dst = unsafe { std::slice::from_raw_parts_mut(out_i32, len) };
        for (d, &v) in dst.iter_mut().zip(st.out.iter().take(len)) {
            *d = v as i32;
        }
        len as isize
    })
}

/// Pack `anchors`, `deltas`, and `part_lens` for an entire v3 draw group `[g0, g1)`
/// whose features do not need vertex-index remapping (`not need_at`).
/// `layout_code`: 0 = Raw, 1 = Closed, 2 = Open.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_v3_pack_group_points_i32(
    order_tagged: *const isize,
    g0: usize,
    g1: usize,
    f0_grp: usize,
    oxq: i64,
    oyq: i64,
    layout_code: i32,
    raw_ring_parts: i32,
    cm: *const i32,
    cs: usize,
    c_ixs: *const i32,
    c_iys: *const i32,
    c_parts: *const i32,
    anchors_tagged: *mut isize,
    deltas_tagged: *mut isize,
    part_lens_tagged: *mut isize,
    p_start: usize,
    dl_start: usize,
    pl_start: usize,
    out_state_tagged: *mut isize,
) {
    let o_flags = 2 * cs;
    let o_voff = 4 * cs;
    let o_poff = 5 * cs;
    let mut ax: i64 = 0;
    let mut ay: i64 = 0;
    let mut cur_p = p_start;
    let mut cur_dl = dl_start;
    let mut cur_pl = pl_start;
    unsafe {
        if layout_code == 0 {
            for idx in g0..g1 {
                let fi = (*order_tagged.add(idx) >> 1) as usize;
                let k = f0_grp + (idx - g0);
                let v0 = *cm.add(o_voff + fi) as usize;
                let p0 = *cm.add(o_poff + fi) as usize;
                let np = (*cm.add(o_poff + fi + 1) as usize) - p0 - 1;
                let mut px: i64 = 0;
                let mut py: i64 = 0;
                let mut first = true;
                let part_count = if raw_ring_parts != 0 { np } else { 1 };
                for r in 0..part_count {
                    let a = if raw_ring_parts != 0 {
                        *c_parts.add(p0 + r) as usize
                    } else {
                        *c_parts.add(p0) as usize
                    };
                    let e = if raw_ring_parts != 0 {
                        *c_parts.add(p0 + r + 1) as usize
                    } else {
                        *c_parts.add(p0 + np) as usize
                    };
                    let len_p = e - a;
                    *part_lens_tagged.add(cur_pl) = ((len_p as isize) << 1) | 1;
                    cur_pl += 1;
                    if len_p > 0 {
                        let v_start = if first {
                            let x = *c_ixs.add(v0 + a) as i64 - oxq;
                            let y = *c_iys.add(v0 + a) as i64 - oyq;
                            *anchors_tagged.add(2 * k) = (((x - ax) as isize) << 1) | 1;
                            *anchors_tagged.add(2 * k + 1) = (((y - ay) as isize) << 1) | 1;
                            ax = x;
                            ay = y;
                            px = x;
                            py = y;
                            first = false;
                            a + 1
                        } else {
                            a
                        };
                        for v in v_start..e {
                            let x = *c_ixs.add(v0 + v) as i64 - oxq;
                            let y = *c_iys.add(v0 + v) as i64 - oyq;
                            *deltas_tagged.add(cur_dl) = (((x - px) as isize) << 1) | 1;
                            *deltas_tagged.add(cur_dl + 1) = (((y - py) as isize) << 1) | 1;
                            cur_dl += 2;
                            px = x;
                            py = y;
                        }
                        cur_p += len_p;
                    }
                }
            }
        } else {
            let is_open = layout_code == 2;
            for idx in g0..g1 {
                let fi = (*order_tagged.add(idx) >> 1) as usize;
                let k = f0_grp + (idx - g0);
                let closed = (*cm.add(o_flags + fi) & 1) != 0;
                let closing = closed && is_open;
                let extra_pts: usize = if closed { 2 } else { 1 };
                let v0 = *cm.add(o_voff + fi) as usize;
                let p0 = *cm.add(o_poff + fi) as usize;
                let np = (*cm.add(o_poff + fi + 1) as usize) - p0 - 1;
                let mut px: i64 = 0;
                let mut py: i64 = 0;
                let mut first = true;
                for r in 0..np {
                    let a = *c_parts.add(p0 + r) as usize;
                    let e = *c_parts.add(p0 + r + 1) as usize;
                    let len_p = e - a;
                    let pl_val = len_p + if closing { 1 } else { 0 };
                    *part_lens_tagged.add(cur_pl) = ((pl_val as isize) << 1) | 1;
                    cur_pl += 1;
                    if len_p > 0 {
                        let v_start = if first {
                            let x = *c_ixs.add(v0 + a) as i64 - oxq;
                            let y = *c_iys.add(v0 + a) as i64 - oyq;
                            *anchors_tagged.add(2 * k) = (((x - ax) as isize) << 1) | 1;
                            *anchors_tagged.add(2 * k + 1) = (((y - ay) as isize) << 1) | 1;
                            ax = x;
                            ay = y;
                            px = x;
                            py = y;
                            first = false;
                            a + 1
                        } else {
                            a
                        };
                        for v in v_start..e {
                            let x = *c_ixs.add(v0 + v) as i64 - oxq;
                            let y = *c_iys.add(v0 + v) as i64 - oyq;
                            *deltas_tagged.add(cur_dl) = (((x - px) as isize) << 1) | 1;
                            *deltas_tagged.add(cur_dl + 1) = (((y - py) as isize) << 1) | 1;
                            cur_dl += 2;
                            px = x;
                            py = y;
                        }
                        cur_p += len_p;
                    }
                    if closing {
                        let x = *c_ixs.add(v0 + a) as i64 - oxq;
                        let y = *c_iys.add(v0 + a) as i64 - oyq;
                        *deltas_tagged.add(cur_dl) = (((x - px) as isize) << 1) | 1;
                        *deltas_tagged.add(cur_dl + 1) = (((y - py) as isize) << 1) | 1;
                        cur_dl += 2;
                        px = x;
                        py = y;
                    }
                    cur_p += extra_pts;
                }
            }
        }
        *out_state_tagged.add(0) = ((cur_p as isize) << 1) | 1;
        *out_state_tagged.add(1) = ((cur_dl as isize) << 1) | 1;
        *out_state_tagged.add(2) = ((cur_pl as isize) << 1) | 1;
    }
}

/// Drain previously computed triangulation output after OCaml resized `out_tagged`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_triangulate_drain(out_tagged: *mut isize, out_cap: usize) -> isize {
    EARCUT.with(|cell| {
        let st = cell.borrow();
        let len = st.out.len().min(out_cap);
        if len == 0 {
            return 0;
        }
        let dst = unsafe { std::slice::from_raw_parts_mut(out_tagged, len) };
        for (d, &v) in dst.iter_mut().zip(st.out.iter()) {
            *d = (v << 1) | 1;
        }
        len as isize
    })
}

// =============================================================================
// 2. Ring self-intersection sweep (exact match to spatial/geom/predicates.ml)
// =============================================================================

#[derive(Clone, Copy)]
struct SweepEdge {
    xmin: i64,
    xmax: i64,
    ymin: i64,
    ymax: i64,
    flags_and_idx: usize, // bit 0: ax > bx, bit 1: ay > by, bits 2..: edge idx
}

#[inline(always)]
fn make_sweep_edge(ax: i64, ay: i64, bx: i64, by: i64, idx: usize) -> SweepEdge {
    let (xmin, xmax, fx) = if ax <= bx { (ax, bx, 0) } else { (bx, ax, 1) };
    let (ymin, ymax, fy) = if ay <= by { (ay, by, 0) } else { (by, ay, 2) };
    SweepEdge {
        xmin,
        xmax,
        ymin,
        ymax,
        flags_and_idx: (idx << 2) | fx | fy,
    }
}

#[inline(always)]
fn adj_spike(ax: i64, ay: i64, bx: i64, by: i64, cx: i64, cy: i64, o: i32) -> bool {
    o == 0 && det_sign(bx - ax, cx - bx, -(by - ay), cy - by) < 0
}

#[inline(always)]
fn check_n3_n4_fast(x0: i64, y0: i64, x1: i64, y1: i64, x2: i64, y2: i64, x3: i64, y3: i64) -> i32 {
    let o0 = orient(x0, y0, x1, y1, x2, y2);
    let o1 = orient(x1, y1, x2, y2, x3, y3);
    let o2 = orient(x2, y2, x3, y3, x0, y0);
    let o3 = orient(x3, y3, x0, y0, x1, y1);
    if (o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0) || (o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0) {
        return 0;
    }
    if adj_spike(x0, y0, x1, y1, x2, y2, o0)
        || adj_spike(x1, y1, x2, y2, x3, y3, o1)
        || adj_spike(x2, y2, x3, y3, x0, y0, o2)
        || adj_spike(x3, y3, x0, y0, x1, y1, o3)
        || segments_intersect(x0, y0, x1, y1, x2, y2, x3, y3)
        || segments_intersect(x1, y1, x2, y2, x3, y3, x0, y0)
    {
        return 1;
    }
    0
}

const SMALL_SELF_INTERSECT_MAX: usize = 16;

#[derive(Clone, Copy)]
struct SweepEdge32 {
    xmin: i32,
    xmax: i32,
    ymin: i32,
    ymax: i32,
    flags_and_idx: u32, // bit 0: ax > bx, bit 1: ay > by, bits 2..: edge idx
}

#[inline(always)]
fn make_sweep_edge32(ax: i32, ay: i32, bx: i32, by: i32, idx: usize) -> SweepEdge32 {
    let (xmin, xmax, fx) = if ax <= bx {
        (ax, bx, 0u32)
    } else {
        (bx, ax, 1u32)
    };
    let (ymin, ymax, fy) = if ay <= by {
        (ay, by, 0u32)
    } else {
        (by, ay, 2u32)
    };
    SweepEdge32 {
        xmin,
        xmax,
        ymin,
        ymax,
        flags_and_idx: ((idx as u32) << 2) | fx | fy,
    }
}

#[inline(always)]
fn is_safe64_bbox(xmin: i64, xmax: i64, ymin: i64, ymax: i64) -> bool {
    let sx = (xmax as i128 - xmin as i128) as u128;
    let sy = (ymax as i128 - ymin as i128) as u128;
    sx.checked_mul(sy).is_some_and(|p| p <= i64::MAX as u128)
}

#[inline]
fn check_small_nonconvex_impl<const SAFE64: bool>(xs: &[i64], ys: &[i64]) -> i32 {
    let n = xs.len();
    debug_assert!(n >= 5 && n <= SMALL_SELF_INTERSECT_MAX);
    let mut xmin = std::mem::MaybeUninit::<[i64; SMALL_SELF_INTERSECT_MAX]>::uninit();
    let mut xmax = std::mem::MaybeUninit::<[i64; SMALL_SELF_INTERSECT_MAX]>::uninit();
    let mut ymin = std::mem::MaybeUninit::<[i64; SMALL_SELF_INTERSECT_MAX]>::uninit();
    let mut ymax = std::mem::MaybeUninit::<[i64; SMALL_SELF_INTERSECT_MAX]>::uninit();
    let xmin_p = xmin.as_mut_ptr() as *mut i64;
    let xmax_p = xmax.as_mut_ptr() as *mut i64;
    let ymin_p = ymin.as_mut_ptr() as *mut i64;
    let ymax_p = ymax.as_mut_ptr() as *mut i64;
    unsafe {
        for e in 0..n {
            let e1 = if e + 1 < n { e + 1 } else { 0 };
            let ax = *xs.get_unchecked(e);
            let ay = *ys.get_unchecked(e);
            let bx = *xs.get_unchecked(e1);
            let by = *ys.get_unchecked(e1);
            if ax <= bx {
                *xmin_p.add(e) = ax;
                *xmax_p.add(e) = bx;
            } else {
                *xmin_p.add(e) = bx;
                *xmax_p.add(e) = ax;
            }
            if ay <= by {
                *ymin_p.add(e) = ay;
                *ymax_p.add(e) = by;
            } else {
                *ymin_p.add(e) = by;
                *ymax_p.add(e) = ay;
            }
        }
        for e in 0..n - 2 {
            let ex0 = *xmin_p.add(e);
            let ex1 = *xmax_p.add(e);
            let ey0 = *ymin_p.add(e);
            let ey1 = *ymax_p.add(e);
            let ax = *xs.get_unchecked(e);
            let ay = *ys.get_unchecked(e);
            let bx = *xs.get_unchecked(e + 1);
            let by = *ys.get_unchecked(e + 1);
            let f_end = if e == 0 { n - 1 } else { n };
            for f in e + 2..f_end {
                if ex0 <= *xmax_p.add(f)
                    && *xmin_p.add(f) <= ex1
                    && ey0 <= *ymax_p.add(f)
                    && *ymin_p.add(f) <= ey1
                {
                    let f1 = if f + 1 < n { f + 1 } else { 0 };
                    let cx = *xs.get_unchecked(f);
                    let cy = *ys.get_unchecked(f);
                    let dx = *xs.get_unchecked(f1);
                    let dy = *ys.get_unchecked(f1);
                    let hit = if SAFE64 {
                        segments_intersect_no_bbox_safe64(ax, ay, bx, by, cx, cy, dx, dy)
                    } else {
                        segments_intersect_no_bbox(ax, ay, bx, by, cx, cy, dx, dy)
                    };
                    if hit {
                        return 1;
                    }
                }
            }
        }
    }
    0
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn check_small_nonconvex_i32_avx2<const SAFE64: bool>(xs: &[i32], ys: &[i32]) -> i32 {
    use std::arch::x86_64::*;
    let n = xs.len();
    debug_assert!(n >= 5 && n <= SMALL_SELF_INTERSECT_MAX);
    let mut xmin = std::mem::MaybeUninit::<[i32; SMALL_SELF_INTERSECT_MAX + 8]>::uninit();
    let mut xmax = std::mem::MaybeUninit::<[i32; SMALL_SELF_INTERSECT_MAX + 8]>::uninit();
    let mut ymin = std::mem::MaybeUninit::<[i32; SMALL_SELF_INTERSECT_MAX + 8]>::uninit();
    let mut ymax = std::mem::MaybeUninit::<[i32; SMALL_SELF_INTERSECT_MAX + 8]>::uninit();
    let xmin_p = xmin.as_mut_ptr() as *mut i32;
    let xmax_p = xmax.as_mut_ptr() as *mut i32;
    let ymin_p = ymin.as_mut_ptr() as *mut i32;
    let ymax_p = ymax.as_mut_ptr() as *mut i32;
    unsafe {
        for e in 0..n {
            let e1 = if e + 1 < n { e + 1 } else { 0 };
            let ax = *xs.get_unchecked(e);
            let ay = *ys.get_unchecked(e);
            let bx = *xs.get_unchecked(e1);
            let by = *ys.get_unchecked(e1);
            *xmin_p.add(e) = ax.min(bx);
            *xmax_p.add(e) = ax.max(bx);
            *ymin_p.add(e) = ay.min(by);
            *ymax_p.add(e) = ay.max(by);
        }
        for e in n..n + 8 {
            *xmin_p.add(e) = i32::MAX;
            *xmax_p.add(e) = i32::MIN;
            *ymin_p.add(e) = i32::MAX;
            *ymax_p.add(e) = i32::MIN;
        }
        for e in 0..n - 2 {
            let ex0 = *xmin_p.add(e);
            let ex1 = *xmax_p.add(e);
            let ey0 = *ymin_p.add(e);
            let ey1 = *ymax_p.add(e);
            let vex0 = _mm256_set1_epi32(ex0);
            let vex1 = _mm256_set1_epi32(ex1);
            let vey0 = _mm256_set1_epi32(ey0);
            let vey1 = _mm256_set1_epi32(ey1);
            let ax = *xs.get_unchecked(e) as i64;
            let ay = *ys.get_unchecked(e) as i64;
            let bx = *xs.get_unchecked(e + 1) as i64;
            let by = *ys.get_unchecked(e + 1) as i64;
            let f_end = if e == 0 { n - 1 } else { n };
            let mut f = e + 2;
            while f < f_end {
                let fx0 = _mm256_loadu_si256(xmin_p.add(f) as *const __m256i);
                let fx1 = _mm256_loadu_si256(xmax_p.add(f) as *const __m256i);
                let fy0 = _mm256_loadu_si256(ymin_p.add(f) as *const __m256i);
                let fy1 = _mm256_loadu_si256(ymax_p.add(f) as *const __m256i);
                let sep = _mm256_or_si256(
                    _mm256_or_si256(_mm256_cmpgt_epi32(vex0, fx1), _mm256_cmpgt_epi32(fx0, vex1)),
                    _mm256_or_si256(_mm256_cmpgt_epi32(vey0, fy1), _mm256_cmpgt_epi32(fy0, vey1)),
                );
                let rem = (f_end - f).min(8);
                let valid_mask = (1u32 << rem) - 1;
                let mut hit_mask =
                    (!(_mm256_movemask_ps(_mm256_castsi256_ps(sep)) as u32)) & valid_mask;
                while hit_mask != 0 {
                    let lane = hit_mask.trailing_zeros() as usize;
                    hit_mask &= hit_mask - 1;
                    let fi = f + lane;
                    let f1 = if fi + 1 < n { fi + 1 } else { 0 };
                    let cx = *xs.get_unchecked(fi) as i64;
                    let cy = *ys.get_unchecked(fi) as i64;
                    let dx = *xs.get_unchecked(f1) as i64;
                    let dy = *ys.get_unchecked(f1) as i64;
                    let hit = if SAFE64 {
                        segments_intersect_no_bbox_safe64(ax, ay, bx, by, cx, cy, dx, dy)
                    } else {
                        segments_intersect_no_bbox(ax, ay, bx, by, cx, cy, dx, dy)
                    };
                    if hit {
                        return 1;
                    }
                }
                f += 8;
            }
        }
    }
    0
}

fn check_small_nonconvex_i32_scalar<const SAFE64: bool>(xs: &[i32], ys: &[i32]) -> i32 {
    let n = xs.len();
    let mut xmin = std::mem::MaybeUninit::<[i32; SMALL_SELF_INTERSECT_MAX]>::uninit();
    let mut xmax = std::mem::MaybeUninit::<[i32; SMALL_SELF_INTERSECT_MAX]>::uninit();
    let mut ymin = std::mem::MaybeUninit::<[i32; SMALL_SELF_INTERSECT_MAX]>::uninit();
    let mut ymax = std::mem::MaybeUninit::<[i32; SMALL_SELF_INTERSECT_MAX]>::uninit();
    let xmin_p = xmin.as_mut_ptr() as *mut i32;
    let xmax_p = xmax.as_mut_ptr() as *mut i32;
    let ymin_p = ymin.as_mut_ptr() as *mut i32;
    let ymax_p = ymax.as_mut_ptr() as *mut i32;
    unsafe {
        for e in 0..n {
            let e1 = if e + 1 < n { e + 1 } else { 0 };
            let ax = *xs.get_unchecked(e);
            let ay = *ys.get_unchecked(e);
            let bx = *xs.get_unchecked(e1);
            let by = *ys.get_unchecked(e1);
            *xmin_p.add(e) = ax.min(bx);
            *xmax_p.add(e) = ax.max(bx);
            *ymin_p.add(e) = ay.min(by);
            *ymax_p.add(e) = ay.max(by);
        }
        for e in 0..n - 2 {
            let ex0 = *xmin_p.add(e);
            let ex1 = *xmax_p.add(e);
            let ey0 = *ymin_p.add(e);
            let ey1 = *ymax_p.add(e);
            let ax = *xs.get_unchecked(e) as i64;
            let ay = *ys.get_unchecked(e) as i64;
            let bx = *xs.get_unchecked(e + 1) as i64;
            let by = *ys.get_unchecked(e + 1) as i64;
            let f_end = if e == 0 { n - 1 } else { n };
            for f in e + 2..f_end {
                if ex0 <= *xmax_p.add(f)
                    && *xmin_p.add(f) <= ex1
                    && ey0 <= *ymax_p.add(f)
                    && *ymin_p.add(f) <= ey1
                {
                    let f1 = if f + 1 < n { f + 1 } else { 0 };
                    let cx = *xs.get_unchecked(f) as i64;
                    let cy = *ys.get_unchecked(f) as i64;
                    let dx = *xs.get_unchecked(f1) as i64;
                    let dy = *ys.get_unchecked(f1) as i64;
                    let hit = if SAFE64 {
                        segments_intersect_no_bbox_safe64(ax, ay, bx, by, cx, cy, dx, dy)
                    } else {
                        segments_intersect_no_bbox(ax, ay, bx, by, cx, cy, dx, dy)
                    };
                    if hit {
                        return 1;
                    }
                }
            }
        }
    }
    0
}

/// Fast self-intersection check for an already-cleaned `i32` ring with known bbox
/// `(bx0, by0, bx1, by1)` and default budget (`-1`). Avoids `i64` copy, duplicate
/// removal, redundant bbox scans, and stack zero-initialization.
#[inline]
fn check_clean_ring_i32_fast(
    xs: &[i32],
    ys: &[i32],
    bx0: i32,
    by0: i32,
    bx1: i32,
    by1: i32,
) -> i32 {
    let n = xs.len();
    if n < 3 {
        return 0;
    }
    if n == 3 {
        return if orient(
            xs[0] as i64,
            ys[0] as i64,
            xs[1] as i64,
            ys[1] as i64,
            xs[2] as i64,
            ys[2] as i64,
        ) == 0
        {
            1
        } else {
            0
        };
    }
    if n == 4 {
        return check_n3_n4_fast(
            xs[0] as i64,
            ys[0] as i64,
            xs[1] as i64,
            ys[1] as i64,
            xs[2] as i64,
            ys[2] as i64,
            xs[3] as i64,
            ys[3] as i64,
        );
    }
    let safe64 = is_safe64_bbox(bx0 as i64, bx1 as i64, by0 as i64, by1 as i64);
    let mut ax = unsafe { *xs.get_unchecked(0) } as i64;
    let mut ay = unsafe { *ys.get_unchecked(0) } as i64;
    let mut bx = unsafe { *xs.get_unchecked(1) } as i64;
    let mut by = unsafe { *ys.get_unchecked(1) } as i64;
    let x_last = unsafe { *xs.get_unchecked(n - 1) } as i64;
    let y_last = unsafe { *ys.get_unchecked(n - 1) } as i64;
    let mut prev_dir = (ax > x_last) || (ax == x_last && ay > y_last);
    let mut all_pos = true;
    let mut all_neg = true;
    let mut reversals: u32 = 0;
    for e in 0..n {
        let c_idx = if e + 2 < n { e + 2 } else { e + 2 - n };
        let cx = unsafe { *xs.get_unchecked(c_idx) } as i64;
        let cy = unsafe { *ys.get_unchecked(c_idx) } as i64;
        let o = if safe64 {
            orient_safe64(ax, ay, bx, by, cx, cy)
        } else {
            orient(ax, ay, bx, by, cx, cy)
        };
        if adj_spike(ax, ay, bx, by, cx, cy, o) {
            return 1;
        }
        all_pos &= o > 0;
        all_neg &= o < 0;
        let dir = (bx > ax) || (bx == ax && by > ay);
        if dir != prev_dir {
            reversals += 1;
            prev_dir = dir;
        }
        ax = bx;
        ay = by;
        bx = cx;
        by = cy;
    }
    if (all_pos || all_neg) && reversals == 2 {
        return 0;
    }
    if n <= SMALL_SELF_INTERSECT_MAX {
        #[cfg(target_arch = "x86_64")]
        if std::is_x86_feature_detected!("avx2") {
            return unsafe {
                if safe64 {
                    check_small_nonconvex_i32_avx2::<true>(xs, ys)
                } else {
                    check_small_nonconvex_i32_avx2::<false>(xs, ys)
                }
            };
        }
        return if safe64 {
            check_small_nonconvex_i32_scalar::<true>(xs, ys)
        } else {
            check_small_nonconvex_i32_scalar::<false>(xs, ys)
        };
    }
    unsafe { osmk_ring_self_intersects_i32(xs.as_ptr(), ys.as_ptr(), n, -1) }
}

#[inline]
fn check_small_nonconvex(xs: &[i64], ys: &[i64], safe64: bool) -> i32 {
    if safe64 {
        check_small_nonconvex_impl::<true>(xs, ys)
    } else {
        check_small_nonconvex_impl::<false>(xs, ys)
    }
}

#[inline]
fn check_ring_i64_small(xs: &[i64], ys: &[i64], budget: i64) -> Option<i32> {
    let n = xs.len();
    if n < 3 {
        return Some(0);
    }
    if budget < 0 && n == 3 {
        return Some(if orient(xs[0], ys[0], xs[1], ys[1], xs[2], ys[2]) == 0 {
            1
        } else {
            0
        });
    }
    if budget < 0 && n == 4 {
        return Some(check_n3_n4_fast(
            xs[0], ys[0], xs[1], ys[1], xs[2], ys[2], xs[3], ys[3],
        ));
    }
    let mut xmin = xs[0];
    let mut xmax = xs[0];
    let mut ymin = ys[0];
    let mut ymax = ys[0];
    for i in 1..n {
        let x = unsafe { *xs.get_unchecked(i) };
        let y = unsafe { *ys.get_unchecked(i) };
        xmin = xmin.min(x);
        xmax = xmax.max(x);
        ymin = ymin.min(y);
        ymax = ymax.max(y);
    }
    let safe64 = is_safe64_bbox(xmin, xmax, ymin, ymax);
    let mut ax = xs[0];
    let mut ay = ys[0];
    let mut bx = xs[1];
    let mut by = ys[1];
    let x_last = xs[n - 1];
    let y_last = ys[n - 1];
    let mut prev_dir = (ax > x_last) || (ax == x_last && ay > y_last);
    let mut all_pos = true;
    let mut all_neg = true;
    let mut reversals: u32 = 0;
    for e in 0..n {
        let c_idx = if e + 2 < n { e + 2 } else { e + 2 - n };
        let cx = unsafe { *xs.get_unchecked(c_idx) };
        let cy = unsafe { *ys.get_unchecked(c_idx) };
        let o = if safe64 {
            orient_safe64(ax, ay, bx, by, cx, cy)
        } else {
            orient(ax, ay, bx, by, cx, cy)
        };
        if adj_spike(ax, ay, bx, by, cx, cy, o) {
            return Some(1);
        }
        all_pos &= o > 0;
        all_neg &= o < 0;
        let dir = (bx > ax) || (bx == ax && by > ay);
        if dir != prev_dir {
            reversals += 1;
            prev_dir = dir;
        }
        ax = bx;
        ay = by;
        bx = cx;
        by = cy;
    }
    if budget < 0 {
        if (all_pos || all_neg) && reversals == 2 {
            return Some(0);
        }
        if n <= SMALL_SELF_INTERSECT_MAX {
            return Some(check_small_nonconvex(xs, ys, safe64));
        }
    }
    None
}

struct SweepState {
    xs: Vec<i64>,
    ys: Vec<i64>,
    xs32: Vec<i32>,
    ys32: Vec<i32>,
    edges: Vec<SweepEdge>,
    edges32: Vec<SweepEdge32>,
}

impl SweepState {
    fn new() -> Self {
        Self {
            xs: Vec::with_capacity(64),
            ys: Vec::with_capacity(64),
            xs32: Vec::with_capacity(64),
            ys32: Vec::with_capacity(64),
            edges: Vec::with_capacity(32),
            edges32: Vec::with_capacity(32),
        }
    }

    #[inline(always)]
    fn run_sweep_edges_impl<const SAFE64: bool>(&mut self, n: usize, budget_in: i64) -> i32 {
        let budget = if budget_in < 0 {
            (64 * n as i64) + 1024
        } else {
            budget_in
        };
        if n <= 24 {
            for i in 1..n {
                let key = self.edges[i];
                let kmin = key.xmin;
                let mut j = i;
                while j > 0 && self.edges[j - 1].xmin > kmin {
                    self.edges[j] = self.edges[j - 1];
                    j -= 1;
                }
                self.edges[j] = key;
            }
        } else {
            self.edges.sort_unstable_by_key(|e| e.xmin);
        }

        let edges = self.edges.as_slice();
        let n_m1 = n - 1;
        let mut work: i64 = 0;
        for i in 0..n {
            let ei = unsafe { *edges.get_unchecked(i) };
            let xmax = ei.xmax;
            let ymin_i = ei.ymin;
            let ymax_i = ei.ymax;
            let e = ei.flags_and_idx >> 2;
            let (ax, bx) = if (ei.flags_and_idx & 1) == 0 {
                (ei.xmin, xmax)
            } else {
                (xmax, ei.xmin)
            };
            let (ay, by) = if (ei.flags_and_idx & 2) == 0 {
                (ymin_i, ymax_i)
            } else {
                (ymax_i, ymin_i)
            };
            let rem = (budget - work).max(0) as usize;
            let end = n.min((i + 1).saturating_add(rem));
            let mut j = i + 1;
            while j < end {
                let ej = unsafe { *edges.get_unchecked(j) };
                if ej.xmin > xmax {
                    break;
                }
                if !(ymax_i < ej.ymin || ej.ymax < ymin_i) {
                    let f = ej.flags_and_idx >> 2;
                    let diff = e.abs_diff(f);
                    if diff != 1 && diff != n_m1 {
                        let (cx, dx) = if (ej.flags_and_idx & 1) == 0 {
                            (ej.xmin, ej.xmax)
                        } else {
                            (ej.xmax, ej.xmin)
                        };
                        let (cy, dy) = if (ej.flags_and_idx & 2) == 0 {
                            (ej.ymin, ej.ymax)
                        } else {
                            (ej.ymax, ej.ymin)
                        };
                        let hit = if SAFE64 {
                            segments_intersect_no_bbox_safe64(ax, ay, bx, by, cx, cy, dx, dy)
                        } else {
                            segments_intersect_no_bbox(ax, ay, bx, by, cx, cy, dx, dy)
                        };
                        if hit {
                            return 1;
                        }
                    }
                }
                j += 1;
            }
            work += (j - (i + 1)) as i64;
            if j == end && end < n && unsafe { edges.get_unchecked(end).xmin } <= xmax {
                return -1;
            }
        }
        0
    }

    /// Runs the sorted x-interval sweep on `self.edges[0..n]`.
    /// Returns: 0 = false, 1 = true, -1 = budget exceeded (None).
    fn run_sweep_edges(&mut self, n: usize, budget_in: i64, safe64: bool) -> i32 {
        if safe64 {
            self.run_sweep_edges_impl::<true>(n, budget_in)
        } else {
            self.run_sweep_edges_impl::<false>(n, budget_in)
        }
    }

    #[inline(always)]
    fn run_sweep_edges32_impl<const SAFE64: bool>(&mut self, n: usize, budget_in: i64) -> i32 {
        let budget = if budget_in < 0 {
            (64 * n as i64) + 1024
        } else {
            budget_in
        };
        if n <= 24 {
            for i in 1..n {
                let key = self.edges32[i];
                let kmin = key.xmin;
                let mut j = i;
                while j > 0 && self.edges32[j - 1].xmin > kmin {
                    self.edges32[j] = self.edges32[j - 1];
                    j -= 1;
                }
                self.edges32[j] = key;
            }
        } else {
            self.edges32.sort_unstable_by_key(|e| e.xmin);
        }

        let edges = self.edges32.as_slice();
        let n_m1 = (n - 1) as u32;
        let mut work: i64 = 0;
        for i in 0..n {
            let ei = unsafe { *edges.get_unchecked(i) };
            let xmax = ei.xmax;
            let ymin_i = ei.ymin;
            let ymax_i = ei.ymax;
            let e = ei.flags_and_idx >> 2;
            let (ax, bx) = if (ei.flags_and_idx & 1) == 0 {
                (ei.xmin as i64, xmax as i64)
            } else {
                (xmax as i64, ei.xmin as i64)
            };
            let (ay, by) = if (ei.flags_and_idx & 2) == 0 {
                (ymin_i as i64, ymax_i as i64)
            } else {
                (ymax_i as i64, ymin_i as i64)
            };
            let rem = (budget - work).max(0) as usize;
            let end = n.min((i + 1).saturating_add(rem));
            let mut j = i + 1;
            while j < end {
                let ej = unsafe { *edges.get_unchecked(j) };
                if ej.xmin > xmax {
                    break;
                }
                if !(ymax_i < ej.ymin || ej.ymax < ymin_i) {
                    let f = ej.flags_and_idx >> 2;
                    let diff = e.abs_diff(f);
                    if diff != 1 && diff != n_m1 {
                        let (cx, dx) = if (ej.flags_and_idx & 1) == 0 {
                            (ej.xmin as i64, ej.xmax as i64)
                        } else {
                            (ej.xmax as i64, ej.xmin as i64)
                        };
                        let (cy, dy) = if (ej.flags_and_idx & 2) == 0 {
                            (ej.ymin as i64, ej.ymax as i64)
                        } else {
                            (ej.ymax as i64, ej.ymin as i64)
                        };
                        let hit = if SAFE64 {
                            segments_intersect_no_bbox_safe64(ax, ay, bx, by, cx, cy, dx, dy)
                        } else {
                            segments_intersect_no_bbox(ax, ay, bx, by, cx, cy, dx, dy)
                        };
                        if hit {
                            return 1;
                        }
                    }
                }
                j += 1;
            }
            work += (j - (i + 1)) as i64;
            if j == end && end < n && unsafe { edges.get_unchecked(end).xmin } <= xmax {
                return -1;
            }
        }
        0
    }

    fn run_sweep_edges32(&mut self, n: usize, budget_in: i64, safe64: bool) -> i32 {
        if safe64 {
            self.run_sweep_edges32_impl::<true>(n, budget_in)
        } else {
            self.run_sweep_edges32_impl::<false>(n, budget_in)
        }
    }
}

thread_local! {
    static SWEEP: RefCell<SweepState> = RefCell::new(SweepState::new());
}

#[inline(always)]
fn locate_scaled_edge(
    ax: i64,
    ay: i64,
    bx: i64,
    by: i64,
    px: i64,
    py: i64,
    inside: &mut bool,
) -> bool {
    let ymin = ay.min(by);
    let ymax = ay.max(by);
    if py >= ymin && py <= ymax {
        let xmin = ax.min(bx);
        let xmax = ax.max(bx);
        if px >= xmin && px <= xmax && orient(ax, ay, bx, by, px, py) == 0 {
            return true;
        }
        if (ay > py) != (by > py) && px <= xmax {
            if px < xmin {
                *inside = !*inside;
            } else {
                let o = orient(ax, ay, bx, by, px, py);
                if (ay < by && o > 0) || (ay > by && o < 0) {
                    *inside = !*inside;
                }
            }
        }
    }
    false
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn locate_scaled_i32_avx2(xs: &[i32], ys: &[i32], s: i64, px: i64, py: i64) -> i32 {
    use std::arch::x86_64::*;
    let n = xs.len();
    let mut inside = false;
    // y values strictly > py_hi have s*y > py; y values strictly < py_lo have s*y < py.
    // For s in {1, 2} and i32 y, clamp bounds cleanly to i32.
    let (y_gt, y_lt) = if s == 1 {
        if py > i32::MAX as i64 || py < i32::MIN as i64 {
            return 0;
        }
        (py as i32, py as i32)
    } else {
        // s == 2: 2*y > py <=> y > floor(py / 2); 2*y < py <=> y < ceil(py / 2)
        let lo = py.div_euclid(2);
        let hi = (py + 1).div_euclid(2);
        if lo > i32::MAX as i64 || hi < i32::MIN as i64 {
            return 0;
        }
        (
            lo.clamp(i32::MIN as i64, i32::MAX as i64) as i32,
            hi.clamp(i32::MIN as i64, i32::MAX as i64) as i32,
        )
    };
    let v_gt = _mm256_set1_epi32(y_gt);
    let v_lt = _mm256_set1_epi32(y_lt);
    let xptr = xs.as_ptr();
    let yptr = ys.as_ptr();
    let mut i = 0usize;
    while i + 9 <= n {
        // Check 8 consecutive edges (i..i+8), touching vertices i..=i+8.
        let y0 = unsafe { _mm256_loadu_si256(yptr.add(i) as *const __m256i) };
        let y1 = unsafe { _mm256_loadu_si256(yptr.add(i + 1) as *const __m256i) };
        let all_above =
            _mm256_and_si256(_mm256_cmpgt_epi32(y0, v_gt), _mm256_cmpgt_epi32(y1, v_gt));
        let all_below =
            _mm256_and_si256(_mm256_cmpgt_epi32(v_lt, y0), _mm256_cmpgt_epi32(v_lt, y1));
        let skip = _mm256_or_si256(all_above, all_below);
        let mut active = (!_mm256_movemask_ps(_mm256_castsi256_ps(skip))) & 0xFF;
        while active != 0 {
            let bit = active.trailing_zeros() as usize;
            active &= active - 1;
            let k = i + bit;
            let ax = (unsafe { *xptr.add(k) } as i64) * s;
            let ay = (unsafe { *yptr.add(k) } as i64) * s;
            let bx = (unsafe { *xptr.add(k + 1) } as i64) * s;
            let by = (unsafe { *yptr.add(k + 1) } as i64) * s;
            if locate_scaled_edge(ax, ay, bx, by, px, py, &mut inside) {
                return 1;
            }
        }
        i += 8;
    }
    while i < n {
        let j = if i + 1 < n { i + 1 } else { 0 };
        let ax = (unsafe { *xptr.add(i) } as i64) * s;
        let ay = (unsafe { *yptr.add(i) } as i64) * s;
        let bx = (unsafe { *xptr.add(j) } as i64) * s;
        let by = (unsafe { *yptr.add(j) } as i64) * s;
        if locate_scaled_edge(ax, ay, bx, by, px, py, &mut inside) {
            return 1;
        }
        i += 1;
    }
    if inside {
        2
    } else {
        0
    }
}

/// Exact point-in-ring crossing test on scaled (`s` = 1 or 2) `i32` coordinates.
/// Returns: 0 = Outside, 1 = Boundary, 2 = Inside.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_locate_scaled_i32(
    xs_ptr: *const i32,
    ys_ptr: *const i32,
    n: usize,
    s: i64,
    px: i64,
    py: i64,
) -> i32 {
    if n == 0 {
        return 0;
    }
    let xs = unsafe { std::slice::from_raw_parts(xs_ptr, n) };
    let ys = unsafe { std::slice::from_raw_parts(ys_ptr, n) };
    #[cfg(target_arch = "x86_64")]
    if n >= 16 && (s == 1 || s == 2) && std::arch::is_x86_feature_detected!("avx2") {
        return unsafe { locate_scaled_i32_avx2(xs, ys, s, px, py) };
    }
    let mut inside = false;
    let mut ax = (unsafe { *xs.get_unchecked(0) } as i64) * s;
    let mut ay = (unsafe { *ys.get_unchecked(0) } as i64) * s;
    for i in 0..n {
        let j = if i + 1 < n { i + 1 } else { 0 };
        let bx = (unsafe { *xs.get_unchecked(j) } as i64) * s;
        let by = (unsafe { *ys.get_unchecked(j) } as i64) * s;
        if locate_scaled_edge(ax, ay, bx, by, px, py, &mut inside) {
            return 1;
        }
        ax = bx;
        ay = by;
    }
    if inside {
        2
    } else {
        0
    }
}

/// Ring self-intersection on OCaml tagged `int array`s (already deduplicated).
/// `budget < 0` means default budget. Returns: 0 = Some false, 1 = Some true, -1 = None.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_ring_self_intersects_tagged(
    xs_tagged: *const isize,
    ys_tagged: *const isize,
    n: usize,
    budget: i64,
) -> i32 {
    if n < 3 {
        return 0;
    }
    let xs_in = unsafe { std::slice::from_raw_parts(xs_tagged, n) };
    let ys_in = unsafe { std::slice::from_raw_parts(ys_tagged, n) };
    if budget < 0 && n == 3 {
        return if orient(
            (xs_in[0] >> 1) as i64,
            (ys_in[0] >> 1) as i64,
            (xs_in[1] >> 1) as i64,
            (ys_in[1] >> 1) as i64,
            (xs_in[2] >> 1) as i64,
            (ys_in[2] >> 1) as i64,
        ) == 0
        {
            1
        } else {
            0
        };
    }
    if budget < 0 && n == 4 {
        return check_n3_n4_fast(
            (xs_in[0] >> 1) as i64,
            (ys_in[0] >> 1) as i64,
            (xs_in[1] >> 1) as i64,
            (ys_in[1] >> 1) as i64,
            (xs_in[2] >> 1) as i64,
            (ys_in[2] >> 1) as i64,
            (xs_in[3] >> 1) as i64,
            (ys_in[3] >> 1) as i64,
        );
    }

    if budget < 0 && n <= SMALL_SELF_INTERSECT_MAX {
        let mut xs_buf = std::mem::MaybeUninit::<[i64; SMALL_SELF_INTERSECT_MAX]>::uninit();
        let mut ys_buf = std::mem::MaybeUninit::<[i64; SMALL_SELF_INTERSECT_MAX]>::uninit();
        let xp = xs_buf.as_mut_ptr() as *mut i64;
        let yp = ys_buf.as_mut_ptr() as *mut i64;
        unsafe {
            for i in 0..n {
                *xp.add(i) = (*xs_in.get_unchecked(i) >> 1) as i64;
                *yp.add(i) = (*ys_in.get_unchecked(i) >> 1) as i64;
            }
            if let Some(res) = check_ring_i64_small(
                std::slice::from_raw_parts(xp, n),
                std::slice::from_raw_parts(yp, n),
                budget,
            ) {
                return res;
            }
        }
    }

    // Single-pass adjacent-spike + strict convexity + bbox check directly on input slices.
    let x_last = (xs_in[n - 1] >> 1) as i64;
    let y_last = (ys_in[n - 1] >> 1) as i64;
    let mut ax = (xs_in[0] >> 1) as i64;
    let mut ay = (ys_in[0] >> 1) as i64;
    let mut bx = (xs_in[1] >> 1) as i64;
    let mut by = (ys_in[1] >> 1) as i64;
    let mut xmin = ax.min(bx);
    let mut xmax = ax.max(bx);
    let mut ymin = ay.min(by);
    let mut ymax = ay.max(by);
    let mut prev_dir = (ax > x_last) || (ax == x_last && ay > y_last);
    let mut all_pos = true;
    let mut all_neg = true;
    let mut reversals: u32 = 0;
    for e in 0..n {
        let c_idx = if e + 2 < n { e + 2 } else { e + 2 - n };
        let cx = (unsafe { *xs_in.get_unchecked(c_idx) } >> 1) as i64;
        let cy = (unsafe { *ys_in.get_unchecked(c_idx) } >> 1) as i64;
        xmin = xmin.min(cx);
        xmax = xmax.max(cx);
        ymin = ymin.min(cy);
        ymax = ymax.max(cy);
        let o = orient(ax, ay, bx, by, cx, cy);
        if adj_spike(ax, ay, bx, by, cx, cy, o) {
            return 1;
        }
        all_pos &= o > 0;
        all_neg &= o < 0;
        let dir = (bx > ax) || (bx == ax && by > ay);
        if dir != prev_dir {
            reversals += 1;
            prev_dir = dir;
        }
        ax = bx;
        ay = by;
        bx = cx;
        by = cy;
    }
    if budget < 0 && (all_pos || all_neg) && reversals == 2 {
        return 0;
    }
    let safe64 = is_safe64_bbox(xmin, xmax, ymin, ymax);

    SWEEP.with(|cell| {
        let mut st = cell.borrow_mut();
        st.edges.clear();
        st.edges.reserve(n);
        let mut px = (xs_in[0] >> 1) as i64;
        let mut py = (ys_in[0] >> 1) as i64;
        let first_x = px;
        let first_y = py;
        for e in 0..n - 1 {
            let nx = (unsafe { *xs_in.get_unchecked(e + 1) } >> 1) as i64;
            let ny = (unsafe { *ys_in.get_unchecked(e + 1) } >> 1) as i64;
            st.edges.push(make_sweep_edge(px, py, nx, ny, e));
            px = nx;
            py = ny;
        }
        st.edges
            .push(make_sweep_edge(px, py, first_x, first_y, n - 1));
        st.run_sweep_edges(n, budget, safe64)
    })
}

/// Ring self-intersection on `int32` Bigarrays (with cyclic duplicate removal).
/// `budget < 0` means default budget. Returns: 0 = Some false, 1 = Some true, -1 = None.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_ring_self_intersects_i32(
    xs: *const i32,
    ys: *const i32,
    n0: usize,
    budget: i64,
) -> i32 {
    if n0 < 3 {
        return 0;
    }
    let xs_in = unsafe { std::slice::from_raw_parts(xs, n0) };
    let ys_in = unsafe { std::slice::from_raw_parts(ys, n0) };
    if n0 <= SMALL_SELF_INTERSECT_MAX + 1 {
        let mut xs_buf = std::mem::MaybeUninit::<[i64; SMALL_SELF_INTERSECT_MAX + 1]>::uninit();
        let mut ys_buf = std::mem::MaybeUninit::<[i64; SMALL_SELF_INTERSECT_MAX + 1]>::uninit();
        let xp = xs_buf.as_mut_ptr() as *mut i64;
        let yp = ys_buf.as_mut_ptr() as *mut i64;
        let mut n = 0usize;
        let mut xmin = i64::MAX;
        let mut xmax = i64::MIN;
        let mut ymin = i64::MAX;
        let mut ymax = i64::MIN;
        unsafe {
            for i in 0..n0 {
                let x = *xs_in.get_unchecked(i) as i64;
                let y = *ys_in.get_unchecked(i) as i64;
                if n == 0 || *xp.add(n - 1) != x || *yp.add(n - 1) != y {
                    *xp.add(n) = x;
                    *yp.add(n) = y;
                    xmin = xmin.min(x);
                    xmax = xmax.max(x);
                    ymin = ymin.min(y);
                    ymax = ymax.max(y);
                    n += 1;
                }
            }
            while n > 1 && *xp == *xp.add(n - 1) && *yp == *yp.add(n - 1) {
                n -= 1;
            }
            let xs_s = std::slice::from_raw_parts(xp, n);
            let ys_s = std::slice::from_raw_parts(yp, n);
            if let Some(res) = check_ring_i64_small(xs_s, ys_s, budget) {
                return res;
            }
            let safe64 = is_safe64_bbox(xmin, xmax, ymin, ymax);
            return SWEEP.with(|cell| {
                let mut st = cell.borrow_mut();
                st.edges.clear();
                st.edges.reserve(n);
                for e in 0..n - 1 {
                    st.edges.push(make_sweep_edge(
                        xs_s[e],
                        ys_s[e],
                        xs_s[e + 1],
                        ys_s[e + 1],
                        e,
                    ));
                }
                st.edges.push(make_sweep_edge(
                    xs_s[n - 1],
                    ys_s[n - 1],
                    xs_s[0],
                    ys_s[0],
                    n - 1,
                ));
                st.run_sweep_edges(n, budget, safe64)
            });
        }
    }
    SWEEP.with(|cell| {
        let mut st = cell.borrow_mut();
        st.xs32.clear();
        st.ys32.clear();
        let mut xmin = i32::MAX;
        let mut xmax = i32::MIN;
        let mut ymin = i32::MAX;
        let mut ymax = i32::MIN;
        for i in 0..n0 {
            let x = unsafe { *xs_in.get_unchecked(i) };
            let y = unsafe { *ys_in.get_unchecked(i) };
            let l = st.xs32.len();
            if l == 0 || st.xs32[l - 1] != x || st.ys32[l - 1] != y {
                st.xs32.push(x);
                st.ys32.push(y);
                xmin = xmin.min(x);
                xmax = xmax.max(x);
                ymin = ymin.min(y);
                ymax = ymax.max(y);
            }
        }
        while st.xs32.len() > 1 {
            let last = st.xs32.len() - 1;
            if st.xs32[0] == st.xs32[last] && st.ys32[0] == st.ys32[last] {
                st.xs32.pop();
                st.ys32.pop();
            } else {
                break;
            }
        }
        let n = st.xs32.len();
        if n < 3 {
            return 0;
        }
        if budget < 0 && n == 3 {
            return if orient(
                st.xs32[0] as i64,
                st.ys32[0] as i64,
                st.xs32[1] as i64,
                st.ys32[1] as i64,
                st.xs32[2] as i64,
                st.ys32[2] as i64,
            ) == 0
            {
                1
            } else {
                0
            };
        }
        if budget < 0 && n == 4 {
            return check_n3_n4_fast(
                st.xs32[0] as i64,
                st.ys32[0] as i64,
                st.xs32[1] as i64,
                st.ys32[1] as i64,
                st.xs32[2] as i64,
                st.ys32[2] as i64,
                st.xs32[3] as i64,
                st.ys32[3] as i64,
            );
        }

        let safe64 = is_safe64_bbox(xmin as i64, xmax as i64, ymin as i64, ymax as i64);
        // Single-pass adjacent-spike + strict convexity check.
        let mut ax = st.xs32[0] as i64;
        let mut ay = st.ys32[0] as i64;
        let mut bx = st.xs32[1] as i64;
        let mut by = st.ys32[1] as i64;
        let x_last = st.xs32[n - 1] as i64;
        let y_last = st.ys32[n - 1] as i64;
        let mut prev_dir = (ax > x_last) || (ax == x_last && ay > y_last);
        let mut all_pos = true;
        let mut all_neg = true;
        let mut reversals: u32 = 0;
        for e in 0..n {
            let c_idx = if e + 2 < n { e + 2 } else { e + 2 - n };
            let cx = unsafe { *st.xs32.get_unchecked(c_idx) } as i64;
            let cy = unsafe { *st.ys32.get_unchecked(c_idx) } as i64;
            let o = if safe64 {
                orient_safe64(ax, ay, bx, by, cx, cy)
            } else {
                orient(ax, ay, bx, by, cx, cy)
            };
            if adj_spike(ax, ay, bx, by, cx, cy, o) {
                return 1;
            }
            all_pos &= o > 0;
            all_neg &= o < 0;
            let dir = (bx > ax) || (bx == ax && by > ay);
            if dir != prev_dir {
                reversals += 1;
                prev_dir = dir;
            }
            ax = bx;
            ay = by;
            bx = cx;
            by = cy;
        }
        if budget < 0 && (all_pos || all_neg) && reversals == 2 {
            return 0;
        }
        if budget < 0 && n <= SMALL_SELF_INTERSECT_MAX {
            let mut xs_buf = [0i64; SMALL_SELF_INTERSECT_MAX];
            let mut ys_buf = [0i64; SMALL_SELF_INTERSECT_MAX];
            for i in 0..n {
                xs_buf[i] = st.xs32[i] as i64;
                ys_buf[i] = st.ys32[i] as i64;
            }
            return check_small_nonconvex(&xs_buf[..n], &ys_buf[..n], safe64);
        }

        if n < (1usize << 30) {
            st.edges32.clear();
            st.edges32.reserve(n);
            for e in 0..n - 1 {
                let edge = make_sweep_edge32(
                    unsafe { *st.xs32.get_unchecked(e) },
                    unsafe { *st.ys32.get_unchecked(e) },
                    unsafe { *st.xs32.get_unchecked(e + 1) },
                    unsafe { *st.ys32.get_unchecked(e + 1) },
                    e,
                );
                st.edges32.push(edge);
            }
            let last_edge = make_sweep_edge32(
                st.xs32[n - 1],
                st.ys32[n - 1],
                st.xs32[0],
                st.ys32[0],
                n - 1,
            );
            st.edges32.push(last_edge);
            st.run_sweep_edges32(n, budget, safe64)
        } else {
            st.edges.clear();
            st.edges.reserve(n);
            for e in 0..n - 1 {
                let edge = make_sweep_edge(
                    st.xs32[e] as i64,
                    st.ys32[e] as i64,
                    st.xs32[e + 1] as i64,
                    st.ys32[e + 1] as i64,
                    e,
                );
                st.edges.push(edge);
            }
            let last_edge = make_sweep_edge(
                st.xs32[n - 1] as i64,
                st.ys32[n - 1] as i64,
                st.xs32[0] as i64,
                st.ys32[0] as i64,
                n - 1,
            );
            st.edges.push(last_edge);
            st.run_sweep_edges(n, budget, safe64)
        }
    })
}

// =============================================================================
// 3. Douglas-Peucker simplification (exact match to spatial/geom/simplify.ml)
// =============================================================================

struct SimplifyState {
    stack: Vec<(usize, usize)>,
    keep: Vec<u8>,
    kept_idx: Vec<usize>,
    xs_buf: Vec<i32>,
    ys_buf: Vec<i32>,
}

impl SimplifyState {
    fn new() -> Self {
        Self {
            stack: Vec::with_capacity(64),
            keep: Vec::with_capacity(64),
            kept_idx: Vec::with_capacity(64),
            xs_buf: Vec::with_capacity(64),
            ys_buf: Vec::with_capacity(64),
        }
    }

    fn simplify_line_slices(
        &mut self,
        xs: &[i32],
        ys: &[i32],
        tol2: f64,
        out: &mut [isize],
    ) -> usize {
        let n = xs.len();
        self.keep.clear();
        self.keep.resize(n, 0);
        self.keep[0] = 1;
        self.keep[n - 1] = 1;
        self.dp(tol2, xs, ys, usize::MAX, 0, n - 1);
        let mut w = 0usize;
        for i in 0..n {
            if self.keep[i] != 0 {
                out[w] = ((i as isize) << 1) | 1;
                w += 1;
            }
        }
        w
    }

    fn simplify_ring_slices(
        &mut self,
        xs: &[i32],
        ys: &[i32],
        tol2: f64,
        keep_minimum: i32,
        out: &mut [isize],
    ) -> usize {
        let n = xs.len();
        let x0 = xs[0] as i64;
        let y0 = ys[0] as i64;
        let mut far = 0usize;
        let mut far_d = -1.0f64;
        for i in 1..n {
            let px = (unsafe { *xs.get_unchecked(i) } as i64 - x0) as f64;
            let py = (unsafe { *ys.get_unchecked(i) } as i64 - y0) as f64;
            let d = px * px + py * py;
            if d > far_d {
                far_d = d;
                far = i;
            }
        }
        let k = far;
        self.keep.clear();
        self.keep.resize(n + 1, 0);
        self.keep[0] = 1;
        self.keep[k] = 1;
        self.keep[n] = 1;
        self.dp(tol2, xs, ys, n, 0, k);
        self.dp(tol2, xs, ys, n, k, n);
        self.keep[n] = 0;

        let mut all_collinear = true;
        let x0 = xs[0] as i64;
        let y0 = ys[0] as i64;
        let xk = xs[k] as i64;
        let yk = ys[k] as i64;
        for i in 1..n {
            if orient(x0, y0, xk, yk, xs[i] as i64, ys[i] as i64) != 0 {
                all_collinear = false;
                break;
            }
        }
        if k == 0 || all_collinear || ring_sign_i32(xs, ys) == 0 {
            return 0;
        }
        self.kept_idx.clear();
        for i in 0..n {
            if self.keep[i] != 0 {
                self.kept_idx.push(i);
            }
        }
        let count = self.kept_idx.len();
        let kept_nonzero = if count >= 3 {
            let k0 = self.kept_idx[0];
            let kx0 = xs[k0] as i64;
            let ky0 = ys[k0] as i64;
            let mut sum: i128 = 0;
            for j in 1..count - 1 {
                let a = self.kept_idx[j];
                let b = self.kept_idx[j + 1];
                let ax = (xs[a] as i64 - kx0) as i128;
                let ay = (ys[a] as i64 - ky0) as i128;
                let bx = (xs[b] as i64 - kx0) as i128;
                let by = (ys[b] as i64 - ky0) as i128;
                sum += ax * by - ay * bx;
            }
            sum != 0
        } else {
            false
        };
        if kept_nonzero {
            for (w, &i) in self.kept_idx.iter().enumerate() {
                out[w] = ((i as isize) << 1) | 1;
            }
            return count;
        }
        if keep_minimum == 0 {
            return 0;
        }
        let dx = (xk - x0) as f64;
        let dy = (yk - y0) as f64;
        let mut best: isize = -1;
        let mut best_d: f64 = -1.0;
        for i in 1..n {
            if i != k && orient(x0, y0, xk, yk, xs[i] as i64, ys[i] as i64) != 0 {
                let d =
                    (dx * ((ys[i] as i64 - y0) as f64) - dy * ((xs[i] as i64 - x0) as f64)).abs();
                if d > best_d {
                    best_d = d;
                    best = i as isize;
                }
            }
        }
        let mut tri = [0usize, k, best as usize];
        tri.sort_unstable();
        out[0] = ((tri[0] as isize) << 1) | 1;
        out[1] = ((tri[1] as isize) << 1) | 1;
        out[2] = ((tri[2] as isize) << 1) | 1;
        3
    }

    #[inline(always)]
    unsafe fn load_tagged_coords(
        &mut self,
        xs_tagged: *const isize,
        ys_tagged: *const isize,
        n: usize,
    ) -> bool {
        self.xs_buf.clear();
        self.ys_buf.clear();
        self.xs_buf.reserve(n);
        self.ys_buf.reserve(n);
        let xs_ptr = self.xs_buf.as_mut_ptr();
        let ys_ptr = self.ys_buf.as_mut_ptr();
        for i in 0..n {
            let x = unsafe { *xs_tagged.add(i) } >> 1;
            let y = unsafe { *ys_tagged.add(i) } >> 1;
            if x < i32::MIN as isize
                || x > i32::MAX as isize
                || y < i32::MIN as isize
                || y > i32::MAX as isize
            {
                return false;
            }
            unsafe {
                *xs_ptr.add(i) = x as i32;
                *ys_ptr.add(i) = y as i32;
            }
        }
        unsafe {
            self.xs_buf.set_len(n);
            self.ys_buf.set_len(n);
        }
        true
    }

    #[inline(always)]
    fn dist2(xs: &[i32], ys: &[i32], p: usize, a: usize, b: usize) -> f64 {
        let ax = xs[a] as i64;
        let ay = ys[a] as i64;
        let dx = (xs[b] as i64 - ax) as f64;
        let dy = (ys[b] as i64 - ay) as f64;
        let px = (xs[p] as i64 - ax) as f64;
        let py = (ys[p] as i64 - ay) as f64;
        let d2 = dx * dx + dy * dy;
        let t = dx * px + dy * py;
        if d2 == 0.0 || t <= 0.0 {
            px * px + py * py
        } else if t >= d2 {
            let qx = px - dx;
            let qy = py - dy;
            qx * qx + qy * qy
        } else {
            let cr = dx * py - dy * px;
            cr * cr / d2
        }
    }

    #[inline(always)]
    fn badness(tol2: f64, xs: &[i32], ys: &[i32], p: usize, a: usize, b: usize) -> f64 {
        if tol2 == 0.0 {
            if on_segment(
                xs[p] as i64,
                ys[p] as i64,
                xs[a] as i64,
                ys[a] as i64,
                xs[b] as i64,
                ys[b] as i64,
            ) {
                -1.0
            } else {
                Self::dist2(xs, ys, p, a, b).max(f64::MIN_POSITIVE)
            }
        } else {
            let d = Self::dist2(xs, ys, p, a, b);
            if d > tol2 {
                d
            } else {
                -1.0
            }
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    unsafe fn dp_scan_avx2(
        xs: &[i32],
        ys: &[i32],
        a: usize,
        b: usize,
        ax: i64,
        ay: i64,
        dx: f64,
        dy: f64,
        d2: f64,
        tol2: f64,
    ) -> isize {
        use std::arch::x86_64::*;
        const GUARD: f64 = 1.0 - 1e-12;
        let mut best: isize = -1;
        let mut best_d: f64 = -1.0;
        let mut thresh_cr2 = tol2 * d2 * GUARD;
        let ax_v = _mm256_set1_pd(ax as f64);
        let ay_v = _mm256_set1_pd(ay as f64);
        let dx_v = _mm256_set1_pd(dx);
        let dy_v = _mm256_set1_pd(dy);
        let d2_v = _mm256_set1_pd(d2);
        let zero_v = _mm256_setzero_pd();
        let mut thr_v = _mm256_set1_pd(thresh_cr2);
        let xs_ptr = xs.as_ptr();
        let ys_ptr = ys.as_ptr();
        let mut i = a + 1;
        while i + 4 <= b {
            let xv =
                unsafe { _mm256_cvtepi32_pd(_mm_loadu_si128(xs_ptr.add(i) as *const __m128i)) };
            let yv =
                unsafe { _mm256_cvtepi32_pd(_mm_loadu_si128(ys_ptr.add(i) as *const __m128i)) };
            let px = _mm256_sub_pd(xv, ax_v);
            let py = _mm256_sub_pd(yv, ay_v);
            let t = _mm256_add_pd(_mm256_mul_pd(dx_v, px), _mm256_mul_pd(dy_v, py));
            let out_seg = _mm256_or_pd(
                _mm256_cmp_pd::<_CMP_LE_OQ>(t, zero_v),
                _mm256_cmp_pd::<_CMP_GE_OQ>(t, d2_v),
            );
            let cr = _mm256_sub_pd(_mm256_mul_pd(dx_v, py), _mm256_mul_pd(dy_v, px));
            let cr2 = _mm256_mul_pd(cr, cr);
            let cand = _mm256_or_pd(out_seg, _mm256_cmp_pd::<_CMP_GE_OQ>(cr2, thr_v));
            let mut mask = _mm256_movemask_pd(cand) as u32;
            while mask != 0 {
                let lane = mask.trailing_zeros() as usize;
                mask &= mask - 1;
                let idx = i + lane;
                let spx = (unsafe { *xs.get_unchecked(idx) } as i64 - ax) as f64;
                let spy = (unsafe { *ys.get_unchecked(idx) } as i64 - ay) as f64;
                let st = dx * spx + dy * spy;
                if st <= 0.0 {
                    let d = spx * spx + spy * spy;
                    if d > tol2 && d > best_d {
                        best_d = d;
                        best = idx as isize;
                        thresh_cr2 = best_d * d2 * GUARD;
                        thr_v = _mm256_set1_pd(thresh_cr2);
                    }
                } else if st >= d2 {
                    let qx = spx - dx;
                    let qy = spy - dy;
                    let d = qx * qx + qy * qy;
                    if d > tol2 && d > best_d {
                        best_d = d;
                        best = idx as isize;
                        thresh_cr2 = best_d * d2 * GUARD;
                        thr_v = _mm256_set1_pd(thresh_cr2);
                    }
                } else {
                    let scr = dx * spy - dy * spx;
                    let scr2 = scr * scr;
                    if scr2 >= thresh_cr2 {
                        let d = scr2 / d2;
                        if d > tol2 && d > best_d {
                            best_d = d;
                            best = idx as isize;
                            thresh_cr2 = best_d * d2 * GUARD;
                            thr_v = _mm256_set1_pd(thresh_cr2);
                        }
                    }
                }
            }
            i += 4;
        }
        while i < b {
            let spx = (unsafe { *xs.get_unchecked(i) } as i64 - ax) as f64;
            let spy = (unsafe { *ys.get_unchecked(i) } as i64 - ay) as f64;
            let st = dx * spx + dy * spy;
            if st <= 0.0 {
                let d = spx * spx + spy * spy;
                if d > tol2 && d > best_d {
                    best_d = d;
                    best = i as isize;
                    thresh_cr2 = best_d * d2 * GUARD;
                }
            } else if st >= d2 {
                let qx = spx - dx;
                let qy = spy - dy;
                let d = qx * qx + qy * qy;
                if d > tol2 && d > best_d {
                    best_d = d;
                    best = i as isize;
                    thresh_cr2 = best_d * d2 * GUARD;
                }
            } else {
                let scr = dx * spy - dy * spx;
                let scr2 = scr * scr;
                if scr2 >= thresh_cr2 {
                    let d = scr2 / d2;
                    if d > tol2 && d > best_d {
                        best_d = d;
                        best = i as isize;
                        thresh_cr2 = best_d * d2 * GUARD;
                    }
                }
            }
            i += 1;
        }
        best
    }

    fn dp(&mut self, tol2: f64, xs: &[i32], ys: &[i32], n_wrap: usize, i0: usize, i1: usize) {
        debug_assert!(i1 <= n_wrap && i1 <= xs.len());
        #[cfg(target_arch = "x86_64")]
        let use_avx2 = std::arch::is_x86_feature_detected!("avx2");
        self.stack.clear();
        self.stack.push((i0, i1));
        while let Some((a, b)) = self.stack.pop() {
            if a + 1 >= b {
                continue;
            }
            let ia = if a == n_wrap { 0 } else { a };
            let ib = if b == n_wrap { 0 } else { b };
            let mut best: isize = -1;
            let mut best_d: f64 = -1.0;
            if tol2 > 0.0 {
                let ax = unsafe { *xs.get_unchecked(ia) } as i64;
                let ay = unsafe { *ys.get_unchecked(ia) } as i64;
                let dx = (unsafe { *xs.get_unchecked(ib) } as i64 - ax) as f64;
                let dy = (unsafe { *ys.get_unchecked(ib) } as i64 - ay) as f64;
                let d2 = dx * dx + dy * dy;
                if d2 == 0.0 {
                    for i in (a + 1)..b {
                        let px = (unsafe { *xs.get_unchecked(i) } as i64 - ax) as f64;
                        let py = (unsafe { *ys.get_unchecked(i) } as i64 - ay) as f64;
                        let d = px * px + py * py;
                        if d > tol2 && d > best_d {
                            best_d = d;
                            best = i as isize;
                        }
                    }
                } else {
                    #[cfg(target_arch = "x86_64")]
                    let did_avx2 = if use_avx2 && b - (a + 1) >= 4 {
                        best =
                            unsafe { Self::dp_scan_avx2(xs, ys, a, b, ax, ay, dx, dy, d2, tol2) };
                        true
                    } else {
                        false
                    };
                    #[cfg(not(target_arch = "x86_64"))]
                    let did_avx2 = false;
                    if !did_avx2 {
                        // Guarded fdiv: skip cr*cr/d2 whenever cr*cr is strictly below
                        // (1 - 1e-12) * max(tol2, best_d) * d2; exact fdiv on candidates
                        // preserves 100% IEEE-754 bit-exact winner selection.
                        const GUARD: f64 = 1.0 - 1e-12;
                        let mut thresh_cr2 = tol2 * d2 * GUARD;
                        for i in (a + 1)..b {
                            let px = (unsafe { *xs.get_unchecked(i) } as i64 - ax) as f64;
                            let py = (unsafe { *ys.get_unchecked(i) } as i64 - ay) as f64;
                            let t = dx * px + dy * py;
                            if t <= 0.0 {
                                let d = px * px + py * py;
                                if d > tol2 && d > best_d {
                                    best_d = d;
                                    best = i as isize;
                                    thresh_cr2 = best_d * d2 * GUARD;
                                }
                            } else if t >= d2 {
                                let qx = px - dx;
                                let qy = py - dy;
                                let d = qx * qx + qy * qy;
                                if d > tol2 && d > best_d {
                                    best_d = d;
                                    best = i as isize;
                                    thresh_cr2 = best_d * d2 * GUARD;
                                }
                            } else {
                                let cr = dx * py - dy * px;
                                let cr2 = cr * cr;
                                if cr2 >= thresh_cr2 {
                                    let d = cr2 / d2;
                                    if d > tol2 && d > best_d {
                                        best_d = d;
                                        best = i as isize;
                                        thresh_cr2 = best_d * d2 * GUARD;
                                    }
                                }
                            }
                        }
                    }
                }
            } else {
                for i in (a + 1)..b {
                    let d = Self::badness(tol2, xs, ys, i, ia, ib);
                    if d > best_d {
                        best_d = d;
                        best = i as isize;
                    }
                }
            }
            if best >= 0 {
                let bi = best as usize;
                self.keep[bi] = 1;
                self.stack.push((a, bi));
                self.stack.push((bi, b));
            }
        }
    }
}

thread_local! {
    static SIMPLIFY: RefCell<SimplifyState> = RefCell::new(SimplifyState::new());
}

/// Simplify a polyline; writes kept vertex indices (tagged OCaml ints) into `out_tagged`
/// (which must have length >= `n`). Returns number of kept indices.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_simplify_line(
    xs: *const i32,
    ys: *const i32,
    n: usize,
    tol2: f64,
    out_tagged: *mut isize,
) -> usize {
    if n == 0 {
        return 0;
    }
    let out = unsafe { std::slice::from_raw_parts_mut(out_tagged, n) };
    if n <= 2 {
        for i in 0..n {
            out[i] = ((i as isize) << 1) | 1;
        }
        return n;
    }
    let xs = unsafe { std::slice::from_raw_parts(xs, n) };
    let ys = unsafe { std::slice::from_raw_parts(ys, n) };
    SIMPLIFY.with(|cell| cell.borrow_mut().simplify_line_slices(xs, ys, tol2, out))
}

/// Simplify a polyline directly from OCaml tagged `int array` slices (returns -1 on int32 overflow).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_simplify_line_tagged(
    xs_tagged: *const isize,
    ys_tagged: *const isize,
    n: usize,
    tol2: f64,
    out_tagged: *mut isize,
) -> isize {
    if n == 0 {
        return 0;
    }
    let out = unsafe { std::slice::from_raw_parts_mut(out_tagged, n) };
    SIMPLIFY.with(|cell| {
        let mut st = cell.borrow_mut();
        if !unsafe { st.load_tagged_coords(xs_tagged, ys_tagged, n) } {
            return -1;
        }
        if n <= 2 {
            for i in 0..n {
                out[i] = ((i as isize) << 1) | 1;
            }
            return n as isize;
        }
        let xs = unsafe { std::slice::from_raw_parts(st.xs_buf.as_ptr(), n) };
        let ys = unsafe { std::slice::from_raw_parts(st.ys_buf.as_ptr(), n) };
        st.simplify_line_slices(xs, ys, tol2, out) as isize
    })
}

/// Simplify a ring; writes kept vertex indices (tagged OCaml ints) into `out_tagged`
/// (which must have length >= `n`). `keep_minimum != 0` corresponds to `Keep_minimum`.
/// Returns number of kept indices (0 if dropped).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_simplify_ring(
    xs: *const i32,
    ys: *const i32,
    n: usize,
    tol2: f64,
    keep_minimum: i32,
    out_tagged: *mut isize,
) -> usize {
    if n < 3 {
        return 0;
    }
    let xs = unsafe { std::slice::from_raw_parts(xs, n) };
    let ys = unsafe { std::slice::from_raw_parts(ys, n) };
    let out = unsafe { std::slice::from_raw_parts_mut(out_tagged, n) };
    SIMPLIFY.with(|cell| {
        cell.borrow_mut()
            .simplify_ring_slices(xs, ys, tol2, keep_minimum, out)
    })
}

/// Simplify a ring directly from OCaml tagged `int array` slices (returns -1 on int32 overflow).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_simplify_ring_tagged(
    xs_tagged: *const isize,
    ys_tagged: *const isize,
    n: usize,
    tol2: f64,
    keep_minimum: i32,
    out_tagged: *mut isize,
) -> isize {
    let out = if n == 0 {
        &mut [][..]
    } else {
        unsafe { std::slice::from_raw_parts_mut(out_tagged, n) }
    };
    SIMPLIFY.with(|cell| {
        let mut st = cell.borrow_mut();
        if !unsafe { st.load_tagged_coords(xs_tagged, ys_tagged, n) } {
            return -1;
        }
        if n < 3 {
            return 0;
        }
        let xs = unsafe { std::slice::from_raw_parts(st.xs_buf.as_ptr(), n) };
        let ys = unsafe { std::slice::from_raw_parts(st.ys_buf.as_ptr(), n) };
        st.simplify_ring_slices(xs, ys, tol2, keep_minimum, out) as isize
    })
}

// =============================================================================
// 4. Sutherland-Hodgman polygon clipping (exact match to spatial/geom/clip.ml)
// =============================================================================

#[inline(always)]
fn round_div(n: i64, d: i64) -> i64 {
    let q = if n >= 0 { n / d } else { -((-n + d - 1) / d) };
    let r = n - q * d;
    if 2 * r >= d {
        q + 1
    } else {
        q
    }
}

const SMALL_INTERP: i64 = 0x8000_0000;

#[inline(always)]
fn interpolate(a0: i64, da: i64, t: i64, dt: i64) -> i64 {
    if t.abs() < SMALL_INTERP && da.abs() < SMALL_INTERP {
        a0 + round_div(t * da, dt)
    } else {
        a0 + ((t as f64) * (da as f64) / (dt as f64)).round() as i64
    }
}

#[inline(always)]
fn crossing_x(ax: i64, ay: i64, bx: i64, by: i64, x: i64) -> i64 {
    if ax < bx || (ax == bx && ay <= by) {
        interpolate(ay, by - ay, x - ax, bx - ax)
    } else {
        interpolate(by, ay - by, x - bx, ax - bx)
    }
}

#[inline(always)]
fn crossing_y(ax: i64, ay: i64, bx: i64, by: i64, y: i64) -> i64 {
    if ay < by || (ay == by && ax <= bx) {
        interpolate(ax, bx - ax, y - ay, by - ay)
    } else {
        interpolate(bx, ax - bx, y - by, ay - by)
    }
}

#[inline(always)]
fn clamp_i64(lo: i64, hi: i64, v: i64) -> i64 {
    if v < lo {
        lo
    } else if v > hi {
        hi
    } else {
        v
    }
}

struct ClipWork {
    xs: Vec<i64>,
    ys: Vec<i64>,
    src: Vec<i32>,
}

impl ClipWork {
    fn new() -> Self {
        Self {
            xs: Vec::with_capacity(64),
            ys: Vec::with_capacity(64),
            src: Vec::with_capacity(64),
        }
    }

    #[inline(always)]
    fn clear(&mut self) {
        self.xs.clear();
        self.ys.clear();
        self.src.clear();
    }

    #[inline(always)]
    fn push(&mut self, x: i64, y: i64, s: i32) {
        self.xs.push(x);
        self.ys.push(y);
        self.src.push(s);
    }
}

struct ClipState {
    w1: ClipWork,
    w2: ClipWork,
    out_xs: Vec<i64>,
    out_ys: Vec<i64>,
}

impl ClipState {
    fn new() -> Self {
        Self {
            w1: ClipWork::new(),
            w2: ClipWork::new(),
            out_xs: Vec::with_capacity(64),
            out_ys: Vec::with_capacity(64),
        }
    }
}

fn clip_pass(
    xmin: i64,
    ymin: i64,
    xmax: i64,
    ymax: i64,
    cxs: &[i32],
    cys: &[i32],
    side: u8,
    w: &ClipWork,
    o: &mut ClipWork,
) {
    let n = cxs.len();
    o.clear();
    let m = w.xs.len();
    if m == 0 {
        return;
    }
    let inside = |x: i64, y: i64| -> bool {
        match side {
            0 => x >= xmin,
            1 => x <= xmax,
            2 => y >= ymin,
            _ => y <= ymax,
        }
    };
    let cut = |sx: i64, sy: i64, ex: i64, ey: i64, source: i32| -> (i64, i64) {
        let (ax, ay, bx, by) = if source >= 0 {
            let s = source as usize;
            let j = if s + 1 == n { 0 } else { s + 1 };
            (cxs[s] as i64, cys[s] as i64, cxs[j] as i64, cys[j] as i64)
        } else {
            (sx, sy, ex, ey)
        };
        match side {
            0 => (xmin, crossing_x(ax, ay, bx, by, xmin)),
            1 => (xmax, crossing_x(ax, ay, bx, by, xmax)),
            2 => (
                clamp_i64(xmin, xmax, crossing_y(ax, ay, bx, by, ymin)),
                ymin,
            ),
            _ => (
                clamp_i64(xmin, xmax, crossing_y(ax, ay, bx, by, ymax)),
                ymax,
            ),
        }
    };
    for k in 0..m {
        let s = if k == 0 { m - 1 } else { k - 1 };
        let sx = w.xs[s];
        let sy = w.ys[s];
        let ex = w.xs[k];
        let ey = w.ys[k];
        let source = w.src[k];
        let si = inside(sx, sy);
        let ei = inside(ex, ey);
        if ei {
            if !si {
                let (x, y) = cut(sx, sy, ex, ey, source);
                o.push(x, y, -1);
            }
            o.push(ex, ey, source);
        } else if si {
            let (x, y) = cut(sx, sy, ex, ey, source);
            o.push(x, y, source);
        }
    }
}

fn finish_clipped_into_out(w: &ClipWork, out_xs: &mut Vec<i64>, out_ys: &mut Vec<i64>) -> bool {
    out_xs.clear();
    out_ys.clear();
    let m = w.xs.len();
    for k in 0..m {
        let x = w.xs[k];
        let y = w.ys[k];
        let l = out_xs.len();
        if l == 0 || out_xs[l - 1] != x || out_ys[l - 1] != y {
            out_xs.push(x);
            out_ys.push(y);
        }
    }
    while out_xs.len() > 1 {
        let last = out_xs.len() - 1;
        if out_xs[0] == out_xs[last] && out_ys[0] == out_ys[last] {
            out_xs.pop();
            out_ys.pop();
        } else {
            break;
        }
    }
    let len = out_xs.len();
    if len < 3 {
        out_xs.clear();
        out_ys.clear();
        return false;
    }
    let x0 = out_xs[0];
    let y0 = out_ys[0];
    let mut sum: i128 = 0;
    for i in 1..len - 1 {
        let ax = (out_xs[i] - x0) as i128;
        let ay = (out_ys[i] - y0) as i128;
        let bx = (out_xs[i + 1] - x0) as i128;
        let by = (out_ys[i + 1] - y0) as i128;
        sum += ax * by - ay * bx;
    }
    if sum == 0 {
        out_xs.clear();
        out_ys.clear();
        return false;
    }
    true
}

thread_local! {
    static CLIP: RefCell<ClipState> = RefCell::new(ClipState::new());
}

/// Clip a ring against `[xmin, xmax]` (passes 0 and 1). Stores result in `CLIP.w1`.
/// Returns number of vertices in the x-clipped ring.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_clip_ring_x(
    xs: *const i32,
    ys: *const i32,
    n: usize,
    xmin: i64,
    xmax: i64,
) -> usize {
    if n < 3 {
        return 0;
    }
    let cxs = unsafe { std::slice::from_raw_parts(xs, n) };
    let cys = unsafe { std::slice::from_raw_parts(ys, n) };
    CLIP.with(|cell| {
        let st = &mut *cell.borrow_mut();
        st.w1.clear();
        for i in 0..n {
            let src = if i == 0 {
                (n - 1) as i32
            } else {
                (i - 1) as i32
            };
            st.w1.push(cxs[i] as i64, cys[i] as i64, src);
        }
        clip_pass(xmin, 0, xmax, 0, cxs, cys, 0, &st.w1, &mut st.w2);
        clip_pass(xmin, 0, xmax, 0, cxs, cys, 1, &st.w2, &mut st.w1);
        st.w1.xs.len()
    })
}

/// Copy `CLIP.w1` (from `osmk_clip_ring_x`) into caller's tagged OCaml int arrays.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_clip_ring_x_drain(
    out_xs: *mut isize,
    out_ys: *mut isize,
    out_src: *mut isize,
    len: usize,
) {
    if len == 0 {
        return;
    }
    let dxs = unsafe { std::slice::from_raw_parts_mut(out_xs, len) };
    let dys = unsafe { std::slice::from_raw_parts_mut(out_ys, len) };
    let dsrc = unsafe { std::slice::from_raw_parts_mut(out_src, len) };
    CLIP.with(|cell| {
        let st = cell.borrow();
        let m = st.w1.xs.len().min(len);
        for i in 0..m {
            dxs[i] = ((st.w1.xs[i] as isize) << 1) | 1;
            dys[i] = ((st.w1.ys[i] as isize) << 1) | 1;
            dsrc[i] = ((st.w1.src[i] as isize) << 1) | 1;
        }
    });
}

/// Run passes 2 & 3 on an x-clipped ring (tagged OCaml arrays), dedup, check non-zero area,
/// and write tagged output into `out_xs`/`out_ys`. Returns count (>= 0) or `-needed`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_clip_ring_y_finish(
    cxs: *const i32,
    cys: *const i32,
    cn: usize,
    wxs_tagged: *const isize,
    wys_tagged: *const isize,
    wsrc_tagged: *const isize,
    wn: usize,
    xmin: i64,
    ymin: i64,
    xmax: i64,
    ymax: i64,
    out_xs: *mut isize,
    out_ys: *mut isize,
    out_cap: usize,
) -> isize {
    if cn < 3 || wn == 0 {
        return 0;
    }
    let cxs = unsafe { std::slice::from_raw_parts(cxs, cn) };
    let cys = unsafe { std::slice::from_raw_parts(cys, cn) };
    let wxs = unsafe { std::slice::from_raw_parts(wxs_tagged, wn) };
    let wys = unsafe { std::slice::from_raw_parts(wys_tagged, wn) };
    let wsrc = unsafe { std::slice::from_raw_parts(wsrc_tagged, wn) };
    CLIP.with(|cell| {
        let st = &mut *cell.borrow_mut();
        st.w1.clear();
        for i in 0..wn {
            st.w1.push(
                (wxs[i] >> 1) as i64,
                (wys[i] >> 1) as i64,
                (wsrc[i] >> 1) as i32,
            );
        }
        clip_pass(xmin, ymin, xmax, ymax, cxs, cys, 2, &st.w1, &mut st.w2);
        clip_pass(xmin, ymin, xmax, ymax, cxs, cys, 3, &st.w2, &mut st.w1);
        if !finish_clipped_into_out(&st.w1, &mut st.out_xs, &mut st.out_ys) {
            return 0;
        }
        let len = st.out_xs.len();
        if len > out_cap {
            return -(len as isize);
        }
        let dxs = unsafe { std::slice::from_raw_parts_mut(out_xs, len) };
        let dys = unsafe { std::slice::from_raw_parts_mut(out_ys, len) };
        for i in 0..len {
            dxs[i] = ((st.out_xs[i] as isize) << 1) | 1;
            dys[i] = ((st.out_ys[i] as isize) << 1) | 1;
        }
        len as isize
    })
}

/// Full 4-pass polygon ring clip into caller's tagged `out_xs`/`out_ys`.
/// Returns count (>= 0) or `-needed` (drain with `osmk_clip_out_drain`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_clip_ring_full(
    cxs: *const i32,
    cys: *const i32,
    cn: usize,
    xmin: i64,
    ymin: i64,
    xmax: i64,
    ymax: i64,
    out_xs: *mut isize,
    out_ys: *mut isize,
    out_cap: usize,
) -> isize {
    if cn < 3 {
        return 0;
    }
    let cxs = unsafe { std::slice::from_raw_parts(cxs, cn) };
    let cys = unsafe { std::slice::from_raw_parts(cys, cn) };
    // Fast bbox check
    let mut bxmin = cxs[0];
    let mut bxmax = cxs[0];
    let mut bymin = cys[0];
    let mut bymax = cys[0];
    for i in 1..cn {
        let x = cxs[i];
        let y = cys[i];
        if x < bxmin {
            bxmin = x;
        }
        if x > bxmax {
            bxmax = x;
        }
        if y < bymin {
            bymin = y;
        }
        if y > bymax {
            bymax = y;
        }
    }
    if (bxmax as i64) < xmin
        || (bxmin as i64) > xmax
        || (bymax as i64) < ymin
        || (bymin as i64) > ymax
    {
        return 0;
    }
    CLIP.with(|cell| {
        let st = &mut *cell.borrow_mut();
        st.w1.clear();
        for i in 0..cn {
            let src = if i == 0 {
                (cn - 1) as i32
            } else {
                (i - 1) as i32
            };
            st.w1.push(cxs[i] as i64, cys[i] as i64, src);
        }
        clip_pass(xmin, ymin, xmax, ymax, cxs, cys, 0, &st.w1, &mut st.w2);
        clip_pass(xmin, ymin, xmax, ymax, cxs, cys, 1, &st.w2, &mut st.w1);
        clip_pass(xmin, ymin, xmax, ymax, cxs, cys, 2, &st.w1, &mut st.w2);
        clip_pass(xmin, ymin, xmax, ymax, cxs, cys, 3, &st.w2, &mut st.w1);
        if !finish_clipped_into_out(&st.w1, &mut st.out_xs, &mut st.out_ys) {
            return 0;
        }
        let len = st.out_xs.len();
        if len > out_cap {
            return -(len as isize);
        }
        let dxs = unsafe { std::slice::from_raw_parts_mut(out_xs, len) };
        let dys = unsafe { std::slice::from_raw_parts_mut(out_ys, len) };
        for i in 0..len {
            dxs[i] = ((st.out_xs[i] as isize) << 1) | 1;
            dys[i] = ((st.out_ys[i] as isize) << 1) | 1;
        }
        len as isize
    })
}

/// Drain `CLIP.out_xs`/`CLIP.out_ys` after OCaml resized output buffers.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_clip_out_drain(
    out_xs: *mut isize,
    out_ys: *mut isize,
    out_cap: usize,
) -> isize {
    CLIP.with(|cell| {
        let st = cell.borrow();
        let len = st.out_xs.len().min(out_cap);
        if len == 0 {
            return 0;
        }
        let dxs = unsafe { std::slice::from_raw_parts_mut(out_xs, len) };
        let dys = unsafe { std::slice::from_raw_parts_mut(out_ys, len) };
        for i in 0..len {
            dxs[i] = ((st.out_xs[i] as isize) << 1) | 1;
            dys[i] = ((st.out_ys[i] as isize) << 1) | 1;
        }
        len as isize
    })
}

// =============================================================================
// 5. Polylabel quadtree search (exact match to spatial/geom/polylabel.ml)
// =============================================================================

#[derive(Clone, Copy)]
struct PolyCell {
    cx: f64,
    cy: f64,
    d: f64,
}

#[derive(Clone, Copy)]
#[repr(C)]
struct HeapCell {
    cx: f64,
    cy: f64,
    h: f64,
    max: f64,
    hint: u32,
}

#[derive(Clone, Copy)]
#[repr(C)]
struct EdgeBox {
    min_x: f64,
    max_x: f64,
    min_y: f64,
    max_y: f64,
}

const POLYLABEL_BLOCK: usize = 16;
const POLYLABEL_BLOCK_MIN_EDGES: usize = 48;

struct PolylabelState {
    eax: Vec<f64>,
    eay: Vec<f64>,
    eby: Vec<f64>,
    edx: Vec<f64>,
    edy: Vec<f64>,
    elen2: Vec<f64>,
    eboxes: Vec<EdgeBox>,
    blocks: Vec<EdgeBox>,
    heap: Vec<HeapCell>,
}

impl PolylabelState {
    fn new() -> Self {
        Self {
            eax: Vec::with_capacity(64),
            eay: Vec::with_capacity(64),
            eby: Vec::with_capacity(64),
            edx: Vec::with_capacity(64),
            edy: Vec::with_capacity(64),
            elen2: Vec::with_capacity(64),
            eboxes: Vec::with_capacity(64),
            blocks: Vec::with_capacity(16),
            heap: Vec::with_capacity(64),
        }
    }

    fn build_blocks(&mut self) {
        self.blocks.clear();
        let ne = self.eboxes.len();
        if ne < POLYLABEL_BLOCK_MIN_EDGES {
            return;
        }
        let nb = (ne + POLYLABEL_BLOCK - 1) / POLYLABEL_BLOCK;
        self.blocks.reserve(nb);
        let eb = self.eboxes.as_ptr();
        let mut e = 0usize;
        while e < ne {
            let end = (e + POLYLABEL_BLOCK).min(ne);
            let first = unsafe { *eb.add(e) };
            let mut min_x = first.min_x;
            let mut max_x = first.max_x;
            let mut min_y = first.min_y;
            let mut max_y = first.max_y;
            let mut j = e + 1;
            while j < end {
                let b = unsafe { *eb.add(j) };
                if b.min_x < min_x {
                    min_x = b.min_x;
                }
                if b.max_x > max_x {
                    max_x = b.max_x;
                }
                if b.min_y < min_y {
                    min_y = b.min_y;
                }
                if b.max_y > max_y {
                    max_y = b.max_y;
                }
                j += 1;
            }
            self.blocks.push(EdgeBox {
                min_x,
                max_x,
                min_y,
                max_y,
            });
            e = end;
        }
    }

    #[inline(always)]
    fn heap_push(&mut self, c: HeapCell) {
        let mut i = self.heap.len();
        self.heap.push(c);
        let ptr = self.heap.as_mut_ptr();
        while i > 0 {
            let p = (i - 1) >> 1;
            let parent = unsafe { *ptr.add(p) };
            if parent.max < c.max {
                unsafe { *ptr.add(i) = parent };
                i = p;
            } else {
                break;
            }
        }
        unsafe { *ptr.add(i) = c };
    }

    #[inline(always)]
    fn heap_pop(&mut self) -> HeapCell {
        let n = self.heap.len() - 1;
        let ptr = self.heap.as_mut_ptr();
        let top = unsafe { *ptr };
        let last = unsafe { *ptr.add(n) };
        unsafe { self.heap.set_len(n) };
        if n > 0 {
            let mut i = 0usize;
            loop {
                let l = (i << 1) + 1;
                if l >= n {
                    break;
                }
                let mut c = l;
                let mut child = unsafe { *ptr.add(l) };
                if l + 1 < n {
                    let right = unsafe { *ptr.add(l + 1) };
                    if right.max > child.max {
                        c = l + 1;
                        child = right;
                    }
                }
                if child.max > last.max {
                    unsafe { *ptr.add(i) = child };
                    i = c;
                } else {
                    break;
                }
            }
            unsafe { *ptr.add(i) = last };
        }
        top
    }

    fn build_edges(&mut self, xs: &[i32], ys: &[i32], rings_tagged: &[isize], ox: i64, oy: i64) {
        let nr = rings_tagged.len().saturating_sub(1);
        let r_start = (rings_tagged[0] >> 1) as usize;
        let r_end = (rings_tagged[nr] >> 1) as usize;
        let ne = r_end.saturating_sub(r_start);
        self.eax.clear();
        self.eay.clear();
        self.eby.clear();
        self.edx.clear();
        self.edy.clear();
        self.elen2.clear();
        self.eboxes.clear();
        self.eax.reserve(ne);
        self.eay.reserve(ne);
        self.eby.reserve(ne);
        self.edx.reserve(ne);
        self.edy.reserve(ne);
        self.elen2.reserve(ne);
        self.eboxes.reserve(ne);
        for k in 0..nr {
            let r0 = (rings_tagged[k] >> 1) as usize;
            let r1 = (rings_tagged[k + 1] >> 1) as usize;
            let n = r1.saturating_sub(r0);
            for i in 0..n {
                let a = r0 + i;
                let b = r0 + if i + 1 == n { 0 } else { i + 1 };
                let ax = (xs[a] as i64 - ox) as f64;
                let ay = (ys[a] as i64 - oy) as f64;
                let bx = (xs[b] as i64 - ox) as f64;
                let by = (ys[b] as i64 - oy) as f64;
                let dx = bx - ax;
                let dy = by - ay;
                self.eax.push(ax);
                self.eay.push(ay);
                self.eby.push(by);
                self.edx.push(dx);
                self.edy.push(dy);
                self.elen2.push(dx * dx + dy * dy);
                self.eboxes.push(EdgeBox {
                    min_x: if ax < bx { ax } else { bx },
                    max_x: if ax > bx { ax } else { bx },
                    min_y: if ay < by { ay } else { by },
                    max_y: if ay > by { ay } else { by },
                });
            }
        }
        self.build_blocks();
    }

    #[inline(always)]
    fn signed_distance_scalar(&self, x: f64, y: f64) -> f64 {
        let ne = self.eax.len();
        let eax = &self.eax;
        let eay = &self.eay;
        let eby = &self.eby;
        let edx = &self.edx;
        let edy = &self.edy;
        let elen2 = &self.elen2;
        let mut inside = false;
        let mut best = f64::INFINITY;
        for e in 0..ne {
            let ax = eax[e];
            let ay = eay[e];
            let by = eby[e];
            let dx = edx[e];
            let dy = edy[e];
            if (ay > y) != (by > y) && x < (dx * (y - ay) / dy) + ax {
                inside = !inside;
            }
            let len2 = elen2[e];
            let mut t = if len2 == 0.0 {
                0.0
            } else {
                (((x - ax) * dx) + ((y - ay) * dy)) / len2
            };
            if t < 0.0 {
                t = 0.0;
            } else if t > 1.0 {
                t = 1.0;
            }
            let qx = ax + (t * dx) - x;
            let qy = ay + (t * dy) - y;
            let d2 = (qx * qx) + (qy * qy);
            if d2 < best {
                best = d2;
            }
        }
        if best == 0.0 {
            0.0
        } else if inside {
            best.sqrt()
        } else {
            -best.sqrt()
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    unsafe fn signed_distance_avx2(&self, x: f64, y: f64) -> f64 {
        use std::arch::x86_64::*;
        let ne = self.eax.len();
        let eax = self.eax.as_ptr();
        let eay = self.eay.as_ptr();
        let eby = self.eby.as_ptr();
        let edx = self.edx.as_ptr();
        let edy = self.edy.as_ptr();
        let elen2 = self.elen2.as_ptr();

        let vx = _mm256_set1_pd(x);
        let vy = _mm256_set1_pd(y);
        let vzero = _mm256_setzero_pd();
        let vone = _mm256_set1_pd(1.0);
        let mut vbest = _mm256_set1_pd(f64::INFINITY);
        let mut inside_bits: u32 = 0;

        let mut i = 0usize;
        while i + 4 <= ne {
            let ax = unsafe { _mm256_loadu_pd(eax.add(i)) };
            let ay = unsafe { _mm256_loadu_pd(eay.add(i)) };
            let by = unsafe { _mm256_loadu_pd(eby.add(i)) };
            let dx = unsafe { _mm256_loadu_pd(edx.add(i)) };
            let dy = unsafe { _mm256_loadu_pd(edy.add(i)) };

            let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
            let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
            let straddle = _mm256_xor_pd(ay_gt, by_gt);
            let smask = _mm256_movemask_pd(straddle);
            if smask != 0 {
                let x_cross = _mm256_add_pd(
                    _mm256_div_pd(_mm256_mul_pd(dx, _mm256_sub_pd(vy, ay)), dy),
                    ax,
                );
                let x_lt = _mm256_cmp_pd::<_CMP_LT_OQ>(vx, x_cross);
                let hit = _mm256_and_pd(straddle, x_lt);
                inside_bits ^= _mm256_movemask_pd(hit) as u32;
            }

            let len2 = unsafe { _mm256_loadu_pd(elen2.add(i)) };
            let num = _mm256_add_pd(
                _mm256_mul_pd(_mm256_sub_pd(vx, ax), dx),
                _mm256_mul_pd(_mm256_sub_pd(vy, ay), dy),
            );
            let t_raw = _mm256_div_pd(num, len2);
            let nz = _mm256_cmp_pd::<_CMP_NEQ_OQ>(len2, vzero);
            let t0 = _mm256_and_pd(t_raw, nz);
            let t = _mm256_max_pd(_mm256_min_pd(t0, vone), vzero);
            let qx = _mm256_sub_pd(_mm256_add_pd(ax, _mm256_mul_pd(t, dx)), vx);
            let qy = _mm256_sub_pd(_mm256_add_pd(ay, _mm256_mul_pd(t, dy)), vy);
            let d2 = _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy));
            vbest = _mm256_min_pd(vbest, d2);
            i += 4;
        }

        let mut lanes = [0.0f64; 4];
        unsafe { _mm256_storeu_pd(lanes.as_mut_ptr(), vbest) };
        let mut best = lanes[0].min(lanes[1]).min(lanes[2].min(lanes[3]));
        let mut inside = (inside_bits.count_ones() & 1) != 0;

        while i < ne {
            let ax = self.eax[i];
            let ay = self.eay[i];
            let by = self.eby[i];
            let dx = self.edx[i];
            let dy = self.edy[i];
            if (ay > y) != (by > y) && x < (dx * (y - ay) / dy) + ax {
                inside = !inside;
            }
            let len2 = self.elen2[i];
            let mut t = if len2 == 0.0 {
                0.0
            } else {
                (((x - ax) * dx) + ((y - ay) * dy)) / len2
            };
            if t < 0.0 {
                t = 0.0;
            } else if t > 1.0 {
                t = 1.0;
            }
            let qx = ax + (t * dx) - x;
            let qy = ay + (t * dy) - y;
            let d2 = (qx * qx) + (qy * qy);
            if d2 < best {
                best = d2;
            }
            i += 1;
        }

        if best == 0.0 {
            0.0
        } else if inside {
            best.sqrt()
        } else {
            -best.sqrt()
        }
    }

    #[inline(always)]
    fn edge_dist2_1pt(&self, e: usize, x: f64, y: f64) -> f64 {
        let ax = unsafe { *self.eax.get_unchecked(e) };
        let ay = unsafe { *self.eay.get_unchecked(e) };
        let len2 = unsafe { *self.elen2.get_unchecked(e) };
        if len2 == 0.0 {
            let qx = ax - x;
            let qy = ay - y;
            qx * qx + qy * qy
        } else {
            let dx = unsafe { *self.edx.get_unchecked(e) };
            let dy = unsafe { *self.edy.get_unchecked(e) };
            let mut t = (((x - ax) * dx) + ((y - ay) * dy)) / len2;
            if t < 0.0 {
                t = 0.0;
            } else if t > 1.0 {
                t = 1.0;
            }
            let qx = ax + (t * dx) - x;
            let qy = ay + (t * dy) - y;
            qx * qx + qy * qy
        }
    }

    fn signed_distance_blocks_1pt(&self, x: f64, y: f64, hint: u32) -> (f64, u32) {
        let ne = self.eax.len();
        let eax = self.eax.as_ptr();
        let eay = self.eay.as_ptr();
        let eby = self.eby.as_ptr();
        let edx = self.edx.as_ptr();
        let edy = self.edy.as_ptr();
        let elen2 = self.elen2.as_ptr();
        let eboxes = self.eboxes.as_ptr();
        let blocks = self.blocks.as_ptr();
        let nb = self.blocks.len();

        let mut best_edge = if (hint as usize) < ne { hint } else { 0 };
        let mut best = if (hint as usize) < ne {
            self.edge_dist2_1pt(hint as usize, x, y)
        } else {
            f64::INFINITY
        };
        let mut inside = false;

        for b in 0..nb {
            let bb = unsafe { *blocks.add(b) };
            let mx_b = (bb.max_x - bb.min_x) * 1e-9 + 1e-6;
            let may_cross = bb.max_y > y && bb.min_y <= y && x <= bb.max_x + mx_b;
            let may_improve = if best < f64::INFINITY {
                let dx_lb = (bb.min_x - x).max(x - bb.max_x).max(0.0);
                let dy_lb = (bb.min_y - y).max(y - bb.max_y).max(0.0);
                (dx_lb * dx_lb + dy_lb * dy_lb) * 0.9999 <= best
            } else {
                true
            };
            if !may_cross && !may_improve {
                continue;
            }
            let e0 = b * POLYLABEL_BLOCK;
            let e1 = (e0 + POLYLABEL_BLOCK).min(ne);
            if !may_improve {
                if x < bb.min_x - mx_b {
                    for e in e0..e1 {
                        let ay = unsafe { *eay.add(e) };
                        let by = unsafe { *eby.add(e) };
                        if (ay > y) != (by > y) {
                            inside = !inside;
                        }
                    }
                } else {
                    for e in e0..e1 {
                        let ay = unsafe { *eay.add(e) };
                        let by = unsafe { *eby.add(e) };
                        if (ay > y) != (by > y) {
                            let eb = unsafe { *eboxes.add(e) };
                            let mx = (eb.max_x - eb.min_x) * 1e-9 + 1e-6;
                            if x < eb.min_x - mx {
                                inside = !inside;
                            } else if x <= eb.max_x + mx {
                                let ax = unsafe { *eax.add(e) };
                                let dx = unsafe { *edx.add(e) };
                                let dy = unsafe { *edy.add(e) };
                                if x < (dx * (y - ay) / dy) + ax {
                                    inside = !inside;
                                }
                            }
                        }
                    }
                }
            } else {
                for e in e0..e1 {
                    let eb = unsafe { *eboxes.add(e) };
                    if may_cross && eb.max_y > y && eb.min_y <= y {
                        let ay = unsafe { *eay.add(e) };
                        let by = unsafe { *eby.add(e) };
                        if (ay > y) != (by > y) {
                            let mx = (eb.max_x - eb.min_x) * 1e-9 + 1e-6;
                            if x < eb.min_x - mx {
                                inside = !inside;
                            } else if x <= eb.max_x + mx {
                                let ax = unsafe { *eax.add(e) };
                                let dx = unsafe { *edx.add(e) };
                                let dy = unsafe { *edy.add(e) };
                                if x < (dx * (y - ay) / dy) + ax {
                                    inside = !inside;
                                }
                            }
                        }
                    }
                    if best < f64::INFINITY {
                        let dx_lb = (eb.min_x - x).max(x - eb.max_x).max(0.0);
                        let dy_lb = (eb.min_y - y).max(y - eb.max_y).max(0.0);
                        if (dx_lb * dx_lb + dy_lb * dy_lb) * 0.9999 > best {
                            continue;
                        }
                    }
                    let ax = unsafe { *eax.add(e) };
                    let ay = unsafe { *eay.add(e) };
                    let len2 = unsafe { *elen2.add(e) };
                    let d2 = if len2 == 0.0 {
                        let qx = ax - x;
                        let qy = ay - y;
                        qx * qx + qy * qy
                    } else {
                        let dx = unsafe { *edx.add(e) };
                        let dy = unsafe { *edy.add(e) };
                        let mut t = (((x - ax) * dx) + ((y - ay) * dy)) / len2;
                        if t < 0.0 {
                            t = 0.0;
                        } else if t > 1.0 {
                            t = 1.0;
                        }
                        let qx = ax + (t * dx) - x;
                        let qy = ay + (t * dy) - y;
                        qx * qx + qy * qy
                    };
                    if d2 < best {
                        best = d2;
                        best_edge = e as u32;
                    }
                }
            }
        }

        let d = if best == 0.0 {
            0.0
        } else if inside {
            best.sqrt()
        } else {
            -best.sqrt()
        };
        (d, best_edge)
    }

    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    #[inline]
    unsafe fn signed_distance_4pts_small_avx2(&self, xs4: [f64; 4], ys4: [f64; 4]) -> [f64; 4] {
        use std::arch::x86_64::*;
        let ne = self.eax.len();
        let eax = self.eax.as_ptr();
        let eay = self.eay.as_ptr();
        let eby = self.eby.as_ptr();
        let edx = self.edx.as_ptr();
        let edy = self.edy.as_ptr();
        let elen2 = self.elen2.as_ptr();

        let vx = unsafe { _mm256_loadu_pd(xs4.as_ptr()) };
        let vy = unsafe { _mm256_loadu_pd(ys4.as_ptr()) };
        let vzero = _mm256_setzero_pd();
        let vone = _mm256_set1_pd(1.0);
        let mut vbest = _mm256_set1_pd(f64::INFINITY);
        let mut inside_bits: u32 = 0;

        for e in 0..ne {
            let ax = _mm256_set1_pd(unsafe { *eax.add(e) });
            let ay = _mm256_set1_pd(unsafe { *eay.add(e) });
            let by = _mm256_set1_pd(unsafe { *eby.add(e) });
            let dx = _mm256_set1_pd(unsafe { *edx.add(e) });
            let dy = _mm256_set1_pd(unsafe { *edy.add(e) });

            let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
            let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
            let straddle = _mm256_xor_pd(ay_gt, by_gt);
            let x_cross = _mm256_add_pd(
                _mm256_div_pd(_mm256_mul_pd(dx, _mm256_sub_pd(vy, ay)), dy),
                ax,
            );
            let x_lt = _mm256_cmp_pd::<_CMP_LT_OQ>(vx, x_cross);
            let hit = _mm256_and_pd(straddle, x_lt);
            inside_bits ^= _mm256_movemask_pd(hit) as u32;

            let len2_s = unsafe { *elen2.add(e) };
            let d2 = if len2_s == 0.0 {
                let qx = _mm256_sub_pd(ax, vx);
                let qy = _mm256_sub_pd(ay, vy);
                _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
            } else {
                let len2 = _mm256_set1_pd(len2_s);
                let num = _mm256_add_pd(
                    _mm256_mul_pd(_mm256_sub_pd(vx, ax), dx),
                    _mm256_mul_pd(_mm256_sub_pd(vy, ay), dy),
                );
                let t0 = _mm256_div_pd(num, len2);
                let t = _mm256_max_pd(_mm256_min_pd(t0, vone), vzero);
                let qx = _mm256_sub_pd(_mm256_add_pd(ax, _mm256_mul_pd(t, dx)), vx);
                let qy = _mm256_sub_pd(_mm256_add_pd(ay, _mm256_mul_pd(t, dy)), vy);
                _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
            };
            vbest = _mm256_min_pd(vbest, d2);
        }

        let vsqrt = _mm256_sqrt_pd(vbest);
        let mut out = [0.0f64; 4];
        unsafe { _mm256_storeu_pd(out.as_mut_ptr(), vsqrt) };
        for k in 0..4 {
            let b = out[k];
            if b != 0.0 && ((inside_bits >> k) & 1) == 0 {
                out[k] = -b;
            }
        }
        out
    }

    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    unsafe fn signed_distance_4pts_avx2(
        &self,
        xs4: [f64; 4],
        ys4: [f64; 4],
        x_lo: f64,
        x_hi: f64,
        y_lo: f64,
        y_hi: f64,
        hint: u32,
        kill_d2: f64,
    ) -> (Option<[f64; 4]>, u32) {
        use std::arch::x86_64::*;
        let ne = self.eax.len();
        if ne < 16 {
            return (
                Some(unsafe { self.signed_distance_4pts_small_avx2(xs4, ys4) }),
                0,
            );
        }
        let eax = self.eax.as_ptr();
        let eay = self.eay.as_ptr();
        let eby = self.eby.as_ptr();
        let edx = self.edx.as_ptr();
        let edy = self.edy.as_ptr();
        let elen2 = self.elen2.as_ptr();
        let eboxes = self.eboxes.as_ptr();

        let vx = unsafe { _mm256_loadu_pd(xs4.as_ptr()) };
        let vy = unsafe { _mm256_loadu_pd(ys4.as_ptr()) };
        let vzero = _mm256_setzero_pd();
        let vone = _mm256_set1_pd(1.0);
        let has_kill = kill_d2 > 0.0;
        let vkill = _mm256_set1_pd(kill_d2);
        let mut vbest = _mm256_set1_pd(f64::INFINITY);
        let mut max_vbest = f64::INFINITY;
        let mut inside_bits: u32 = 0;
        let hint_idx = if (hint as usize) < ne {
            hint as usize
        } else {
            usize::MAX
        };
        let mut best_edge = if hint_idx < ne { hint } else { 0 };

        macro_rules! eval_dist_4pts {
            ($e:expr) => {{
                let ax = _mm256_set1_pd(unsafe { *eax.add($e) });
                let ay = _mm256_set1_pd(unsafe { *eay.add($e) });
                let len2_s = unsafe { *elen2.add($e) };
                if len2_s == 0.0 {
                    let qx = _mm256_sub_pd(ax, vx);
                    let qy = _mm256_sub_pd(ay, vy);
                    _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
                } else {
                    let dx = _mm256_set1_pd(unsafe { *edx.add($e) });
                    let dy = _mm256_set1_pd(unsafe { *edy.add($e) });
                    let len2 = _mm256_set1_pd(len2_s);
                    let num = _mm256_add_pd(
                        _mm256_mul_pd(_mm256_sub_pd(vx, ax), dx),
                        _mm256_mul_pd(_mm256_sub_pd(vy, ay), dy),
                    );
                    let t0 = _mm256_div_pd(num, len2);
                    let t = _mm256_max_pd(_mm256_min_pd(t0, vone), vzero);
                    let qx = _mm256_sub_pd(_mm256_add_pd(ax, _mm256_mul_pd(t, dx)), vx);
                    let qy = _mm256_sub_pd(_mm256_add_pd(ay, _mm256_mul_pd(t, dy)), vy);
                    _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
                }
            }};
        }

        if ne < POLYLABEL_BLOCK_MIN_EDGES {
            if hint_idx < ne {
                vbest = eval_dist_4pts!(hint_idx);
                if has_kill && _mm256_movemask_pd(_mm256_cmp_pd::<_CMP_LT_OQ>(vbest, vkill)) == 0xF
                {
                    return (None, hint);
                }
                let hi = _mm256_extractf128_pd::<1>(vbest);
                let lo = _mm256_castpd256_pd128(vbest);
                let m2 = _mm_max_pd(lo, hi);
                let m1 = _mm_max_sd(m2, _mm_unpackhi_pd(m2, m2));
                max_vbest = _mm_cvtsd_f64(m1);
            }
            for e in 0..ne {
                let eb = unsafe { *eboxes.add(e) };
                if eb.max_y > y_lo && eb.min_y <= y_hi {
                    let ay = _mm256_set1_pd(unsafe { *eay.add(e) });
                    let by = _mm256_set1_pd(unsafe { *eby.add(e) });
                    let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
                    let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
                    let straddle = _mm256_xor_pd(ay_gt, by_gt);
                    let smask = _mm256_movemask_pd(straddle) as u32;
                    if smask != 0 {
                        let mx = (eb.max_x - eb.min_x) * 1e-9 + 1e-6;
                        if x_hi < eb.min_x - mx {
                            inside_bits ^= smask;
                        } else if x_lo <= eb.max_x + mx {
                            let ax = _mm256_set1_pd(unsafe { *eax.add(e) });
                            let dx = _mm256_set1_pd(unsafe { *edx.add(e) });
                            let dy = _mm256_set1_pd(unsafe { *edy.add(e) });
                            let x_cross = _mm256_add_pd(
                                _mm256_div_pd(_mm256_mul_pd(dx, _mm256_sub_pd(vy, ay)), dy),
                                ax,
                            );
                            let x_lt = _mm256_cmp_pd::<_CMP_LT_OQ>(vx, x_cross);
                            let hit = _mm256_and_pd(straddle, x_lt);
                            inside_bits ^= _mm256_movemask_pd(hit) as u32;
                        }
                    }
                }

                if e == hint_idx {
                    continue;
                }
                if max_vbest < f64::INFINITY {
                    let dx_lb = (eb.min_x - x_hi).max(x_lo - eb.max_x).max(0.0);
                    let dy_lb = (eb.min_y - y_hi).max(y_lo - eb.max_y).max(0.0);
                    if (dx_lb * dx_lb + dy_lb * dy_lb) * 0.9999 > max_vbest {
                        continue;
                    }
                }

                let d2 = eval_dist_4pts!(e);
                let imp = _mm256_cmp_pd::<_CMP_LT_OQ>(d2, vbest);
                if _mm256_movemask_pd(imp) != 0 {
                    vbest = _mm256_min_pd(vbest, d2);
                    best_edge = e as u32;
                    if has_kill
                        && _mm256_movemask_pd(_mm256_cmp_pd::<_CMP_LT_OQ>(vbest, vkill)) == 0xF
                    {
                        return (None, best_edge);
                    }
                    let hi = _mm256_extractf128_pd::<1>(vbest);
                    let lo = _mm256_castpd256_pd128(vbest);
                    let m2 = _mm_max_pd(lo, hi);
                    let m1 = _mm_max_sd(m2, _mm_unpackhi_pd(m2, m2));
                    max_vbest = _mm_cvtsd_f64(m1);
                }
            }
        } else {
            if hint_idx < ne {
                vbest = eval_dist_4pts!(hint_idx);
                if has_kill && _mm256_movemask_pd(_mm256_cmp_pd::<_CMP_LT_OQ>(vbest, vkill)) == 0xF
                {
                    return (None, hint);
                }
                let hi = _mm256_extractf128_pd::<1>(vbest);
                let lo = _mm256_castpd256_pd128(vbest);
                let m2 = _mm_max_pd(lo, hi);
                let m1 = _mm_max_sd(m2, _mm_unpackhi_pd(m2, m2));
                max_vbest = _mm_cvtsd_f64(m1);
            }
            let blocks = self.blocks.as_ptr();
            let nb = self.blocks.len();
            for b in 0..nb {
                let bb = unsafe { *blocks.add(b) };
                let mx_b = (bb.max_x - bb.min_x) * 1e-9 + 1e-6;
                let may_cross = bb.max_y > y_lo && bb.min_y <= y_hi && x_lo <= bb.max_x + mx_b;
                let may_improve = if max_vbest < f64::INFINITY {
                    let dx_lb = (bb.min_x - x_hi).max(x_lo - bb.max_x).max(0.0);
                    let dy_lb = (bb.min_y - y_hi).max(y_lo - bb.max_y).max(0.0);
                    (dx_lb * dx_lb + dy_lb * dy_lb) * 0.9999 <= max_vbest
                } else {
                    true
                };
                if !may_cross && !may_improve {
                    continue;
                }
                let e0 = b * POLYLABEL_BLOCK;
                let e1 = (e0 + POLYLABEL_BLOCK).min(ne);
                if !may_improve {
                    if x_hi < bb.min_x - mx_b {
                        for e in e0..e1 {
                            let ay = _mm256_set1_pd(unsafe { *eay.add(e) });
                            let by = _mm256_set1_pd(unsafe { *eby.add(e) });
                            let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
                            let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
                            let straddle = _mm256_xor_pd(ay_gt, by_gt);
                            inside_bits ^= _mm256_movemask_pd(straddle) as u32;
                        }
                    } else {
                        for e in e0..e1 {
                            let eb = unsafe { *eboxes.add(e) };
                            if eb.max_y > y_lo && eb.min_y <= y_hi {
                                let ay = _mm256_set1_pd(unsafe { *eay.add(e) });
                                let by = _mm256_set1_pd(unsafe { *eby.add(e) });
                                let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
                                let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
                                let straddle = _mm256_xor_pd(ay_gt, by_gt);
                                let smask = _mm256_movemask_pd(straddle) as u32;
                                if smask != 0 {
                                    let mx = (eb.max_x - eb.min_x) * 1e-9 + 1e-6;
                                    if x_hi < eb.min_x - mx {
                                        inside_bits ^= smask;
                                    } else if x_lo <= eb.max_x + mx {
                                        let ax = _mm256_set1_pd(unsafe { *eax.add(e) });
                                        let dx = _mm256_set1_pd(unsafe { *edx.add(e) });
                                        let dy = _mm256_set1_pd(unsafe { *edy.add(e) });
                                        let x_cross = _mm256_add_pd(
                                            _mm256_div_pd(
                                                _mm256_mul_pd(dx, _mm256_sub_pd(vy, ay)),
                                                dy,
                                            ),
                                            ax,
                                        );
                                        let x_lt = _mm256_cmp_pd::<_CMP_LT_OQ>(vx, x_cross);
                                        let hit = _mm256_and_pd(straddle, x_lt);
                                        inside_bits ^= _mm256_movemask_pd(hit) as u32;
                                    }
                                }
                            }
                        }
                    }
                } else {
                    for e in e0..e1 {
                        let eb = unsafe { *eboxes.add(e) };
                        if may_cross && eb.max_y > y_lo && eb.min_y <= y_hi {
                            let ay = _mm256_set1_pd(unsafe { *eay.add(e) });
                            let by = _mm256_set1_pd(unsafe { *eby.add(e) });
                            let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
                            let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
                            let straddle = _mm256_xor_pd(ay_gt, by_gt);
                            let smask = _mm256_movemask_pd(straddle) as u32;
                            if smask != 0 {
                                let mx = (eb.max_x - eb.min_x) * 1e-9 + 1e-6;
                                if x_hi < eb.min_x - mx {
                                    inside_bits ^= smask;
                                } else if x_lo <= eb.max_x + mx {
                                    let ax = _mm256_set1_pd(unsafe { *eax.add(e) });
                                    let dx = _mm256_set1_pd(unsafe { *edx.add(e) });
                                    let dy = _mm256_set1_pd(unsafe { *edy.add(e) });
                                    let x_cross = _mm256_add_pd(
                                        _mm256_div_pd(_mm256_mul_pd(dx, _mm256_sub_pd(vy, ay)), dy),
                                        ax,
                                    );
                                    let x_lt = _mm256_cmp_pd::<_CMP_LT_OQ>(vx, x_cross);
                                    let hit = _mm256_and_pd(straddle, x_lt);
                                    inside_bits ^= _mm256_movemask_pd(hit) as u32;
                                }
                            }
                        }

                        if e == hint_idx {
                            continue;
                        }
                        if max_vbest < f64::INFINITY {
                            let dx_lb = (eb.min_x - x_hi).max(x_lo - eb.max_x).max(0.0);
                            let dy_lb = (eb.min_y - y_hi).max(y_lo - eb.max_y).max(0.0);
                            if (dx_lb * dx_lb + dy_lb * dy_lb) * 0.9999 > max_vbest {
                                continue;
                            }
                        }

                        let d2 = eval_dist_4pts!(e);
                        let imp = _mm256_cmp_pd::<_CMP_LT_OQ>(d2, vbest);
                        if _mm256_movemask_pd(imp) != 0 {
                            vbest = _mm256_min_pd(vbest, d2);
                            best_edge = e as u32;
                            if has_kill
                                && _mm256_movemask_pd(_mm256_cmp_pd::<_CMP_LT_OQ>(vbest, vkill))
                                    == 0xF
                            {
                                return (None, best_edge);
                            }
                            let hi = _mm256_extractf128_pd::<1>(vbest);
                            let lo = _mm256_castpd256_pd128(vbest);
                            let m2 = _mm_max_pd(lo, hi);
                            let m1 = _mm_max_sd(m2, _mm_unpackhi_pd(m2, m2));
                            max_vbest = _mm_cvtsd_f64(m1);
                        }
                    }
                }
            }
        }

        let vsqrt = _mm256_sqrt_pd(vbest);
        let mut out = [0.0f64; 4];
        unsafe { _mm256_storeu_pd(out.as_mut_ptr(), vsqrt) };
        for k in 0..4 {
            let b = out[k];
            if b != 0.0 && ((inside_bits >> k) & 1) == 0 {
                out[k] = -b;
            }
        }
        (Some(out), best_edge)
    }

    #[inline(always)]
    fn signed_distance(&self, use_avx2: bool, x: f64, y: f64, hint: u32) -> (f64, u32) {
        if self.eax.len() >= POLYLABEL_BLOCK_MIN_EDGES {
            return self.signed_distance_blocks_1pt(x, y, hint);
        }
        #[cfg(target_arch = "x86_64")]
        if use_avx2 && self.eax.len() >= 4 {
            return (unsafe { self.signed_distance_avx2(x, y) }, 0);
        }
        let _ = use_avx2;
        (self.signed_distance_scalar(x, y), 0)
    }

    #[inline(always)]
    fn signed_distance_4pts(
        &self,
        use_avx2: bool,
        xs4: [f64; 4],
        ys4: [f64; 4],
        x_lo: f64,
        x_hi: f64,
        y_lo: f64,
        y_hi: f64,
        hint: u32,
        kill_d2: f64,
    ) -> (Option<[f64; 4]>, u32) {
        #[cfg(target_arch = "x86_64")]
        if use_avx2 {
            return unsafe {
                self.signed_distance_4pts_avx2(xs4, ys4, x_lo, x_hi, y_lo, y_hi, hint, kill_d2)
            };
        }
        let _ = (use_avx2, x_lo, x_hi, y_lo, y_hi, hint, kill_d2);
        (
            Some([
                self.signed_distance_scalar(xs4[0], ys4[0]),
                self.signed_distance_scalar(xs4[1], ys4[1]),
                self.signed_distance_scalar(xs4[2], ys4[2]),
                self.signed_distance_scalar(xs4[3], ys4[3]),
            ]),
            0,
        )
    }

    fn build_edges_tagged(
        &mut self,
        xs_tagged: &[isize],
        ys_tagged: &[isize],
        rings_tagged: &[isize],
        r0_idx: usize,
        r1_idx: usize,
        ox: i64,
        oy: i64,
    ) {
        let v_start = (rings_tagged[r0_idx] >> 1) as usize;
        let v_end = (rings_tagged[r1_idx] >> 1) as usize;
        let ne = v_end.saturating_sub(v_start);
        self.eax.clear();
        self.eay.clear();
        self.eby.clear();
        self.edx.clear();
        self.edy.clear();
        self.elen2.clear();
        self.eboxes.clear();
        self.eax.reserve(ne);
        self.eay.reserve(ne);
        self.eby.reserve(ne);
        self.edx.reserve(ne);
        self.edy.reserve(ne);
        self.elen2.reserve(ne);
        let need_boxes = ne >= 16;
        if need_boxes {
            self.eboxes.reserve(ne);
        }
        for k in r0_idx..r1_idx {
            let a0 = (rings_tagged[k] >> 1) as usize;
            let a1 = (rings_tagged[k + 1] >> 1) as usize;
            let n = a1.saturating_sub(a0);
            for i in 0..n {
                let a = a0 + i;
                let b = a0 + if i + 1 == n { 0 } else { i + 1 };
                let ax = ((xs_tagged[a] >> 1) as i64 - ox) as f64;
                let ay = ((ys_tagged[a] >> 1) as i64 - oy) as f64;
                let bx = ((xs_tagged[b] >> 1) as i64 - ox) as f64;
                let by = ((ys_tagged[b] >> 1) as i64 - oy) as f64;
                let dx = bx - ax;
                let dy = by - ay;
                self.eax.push(ax);
                self.eay.push(ay);
                self.eby.push(by);
                self.edx.push(dx);
                self.edy.push(dy);
                self.elen2.push(dx * dx + dy * dy);
                if need_boxes {
                    self.eboxes.push(EdgeBox {
                        min_x: if ax < bx { ax } else { bx },
                        max_x: if ax > bx { ax } else { bx },
                        min_y: if ay < by { ay } else { by },
                        max_y: if ay > by { ay } else { by },
                    });
                }
            }
        }
        if ne >= POLYLABEL_BLOCK_MIN_EDGES {
            self.build_blocks();
        } else {
            self.blocks.clear();
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    unsafe fn search_prepared_avx2(
        &mut self,
        ox: i64,
        oy: i64,
        w: f64,
        hgt: f64,
        gx: f64,
        gy: f64,
        precision: f64,
    ) -> (f64, f64) {
        let sqrt2 = 2.0f64.sqrt();
        let cell_size = w.min(hgt);
        let ne = self.eax.len();

        let (d0, hint0) = self.signed_distance(true, gx - (ox as f64), gy - (oy as f64), u32::MAX);
        let mut best = PolyCell {
            cx: gx - (ox as f64),
            cy: gy - (oy as f64),
            d: d0,
        };
        let (d1, mut cur_hint) = self.signed_distance(true, w / 2.0, hgt / 2.0, hint0);
        if d1 > best.d {
            best = PolyCell {
                cx: w / 2.0,
                cy: hgt / 2.0,
                d: d1,
            };
        }

        let consider_d = |st: &mut PolylabelState,
                          best: &mut PolyCell,
                          cx: f64,
                          cy: f64,
                          h: f64,
                          d: f64,
                          hint: u32| {
            let max = d + (h * sqrt2);
            if max > best.d + precision {
                st.heap_push(HeapCell {
                    cx,
                    cy,
                    h,
                    max,
                    hint,
                });
            }
            if d > best.d {
                *best = PolyCell { cx, cy, d };
            }
        };

        let h = cell_size / 2.0;
        let mut x = 0.0;
        while x < w {
            let mut y = 0.0;
            while y < hgt {
                let (d, eh) = self.signed_distance(true, x + h, y + h, cur_hint);
                cur_hint = eh;
                consider_d(self, &mut best, x + h, y + h, h, d, eh);
                y += cell_size;
            }
            x += cell_size;
        }

        if ne == 4 {
            use std::arch::x86_64::*;
            let vzero = _mm256_setzero_pd();
            let vone = _mm256_set1_pd(1.0);
            let eax4 = [
                _mm256_set1_pd(self.eax[0]),
                _mm256_set1_pd(self.eax[1]),
                _mm256_set1_pd(self.eax[2]),
                _mm256_set1_pd(self.eax[3]),
            ];
            let eay4 = [
                _mm256_set1_pd(self.eay[0]),
                _mm256_set1_pd(self.eay[1]),
                _mm256_set1_pd(self.eay[2]),
                _mm256_set1_pd(self.eay[3]),
            ];
            let eby4 = [
                _mm256_set1_pd(self.eby[0]),
                _mm256_set1_pd(self.eby[1]),
                _mm256_set1_pd(self.eby[2]),
                _mm256_set1_pd(self.eby[3]),
            ];
            let edx4 = [
                _mm256_set1_pd(self.edx[0]),
                _mm256_set1_pd(self.edx[1]),
                _mm256_set1_pd(self.edx[2]),
                _mm256_set1_pd(self.edx[3]),
            ];
            let edy4 = [
                _mm256_set1_pd(self.edy[0]),
                _mm256_set1_pd(self.edy[1]),
                _mm256_set1_pd(self.edy[2]),
                _mm256_set1_pd(self.edy[3]),
            ];
            let elen2_s = [self.elen2[0], self.elen2[1], self.elen2[2], self.elen2[3]];
            let elen2_4 = [
                _mm256_set1_pd(elen2_s[0]),
                _mm256_set1_pd(elen2_s[1]),
                _mm256_set1_pd(elen2_s[2]),
                _mm256_set1_pd(elen2_s[3]),
            ];
            let all_nz =
                elen2_s[0] != 0.0 && elen2_s[1] != 0.0 && elen2_s[2] != 0.0 && elen2_s[3] != 0.0;
            while !self.heap.is_empty() {
                let c = self.heap_pop();
                if c.max - best.d <= precision {
                    break;
                }
                let h = c.h / 2.0;
                let x_lo = c.cx - h;
                let x_hi = c.cx + h;
                let y_lo = c.cy - h;
                let y_hi = c.cy + h;
                let xs4 = [x_lo, x_hi, x_lo, x_hi];
                let ys4 = [y_lo, y_lo, y_hi, y_hi];
                let vx = unsafe { _mm256_loadu_pd(xs4.as_ptr()) };
                let vy = unsafe { _mm256_loadu_pd(ys4.as_ptr()) };
                let mut vbest = _mm256_set1_pd(f64::INFINITY);
                let mut inside_bits: u32 = 0;
                for e in 0..4 {
                    let ax = eax4[e];
                    let ay = eay4[e];
                    let by = eby4[e];
                    let dx = edx4[e];
                    let dy = edy4[e];
                    let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
                    let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
                    let straddle = _mm256_xor_pd(ay_gt, by_gt);
                    let x_cross = _mm256_add_pd(
                        _mm256_div_pd(_mm256_mul_pd(dx, _mm256_sub_pd(vy, ay)), dy),
                        ax,
                    );
                    let x_lt = _mm256_cmp_pd::<_CMP_LT_OQ>(vx, x_cross);
                    let hit = _mm256_and_pd(straddle, x_lt);
                    inside_bits ^= _mm256_movemask_pd(hit) as u32;
                    let d2 = if all_nz || elen2_s[e] != 0.0 {
                        let num = _mm256_add_pd(
                            _mm256_mul_pd(_mm256_sub_pd(vx, ax), dx),
                            _mm256_mul_pd(_mm256_sub_pd(vy, ay), dy),
                        );
                        let t0 = _mm256_div_pd(num, elen2_4[e]);
                        let t = _mm256_max_pd(_mm256_min_pd(t0, vone), vzero);
                        let qx = _mm256_sub_pd(_mm256_add_pd(ax, _mm256_mul_pd(t, dx)), vx);
                        let qy = _mm256_sub_pd(_mm256_add_pd(ay, _mm256_mul_pd(t, dy)), vy);
                        _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
                    } else {
                        let qx = _mm256_sub_pd(ax, vx);
                        let qy = _mm256_sub_pd(ay, vy);
                        _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
                    };
                    vbest = _mm256_min_pd(vbest, d2);
                }
                let vsqrt = _mm256_sqrt_pd(vbest);
                let mut ds = [0.0f64; 4];
                unsafe { _mm256_storeu_pd(ds.as_mut_ptr(), vsqrt) };
                for k in 0..4 {
                    let b = ds[k];
                    if b != 0.0 && ((inside_bits >> k) & 1) == 0 {
                        ds[k] = -b;
                    }
                }
                consider_d(self, &mut best, x_lo, y_lo, h, ds[0], 0);
                consider_d(self, &mut best, x_hi, y_lo, h, ds[1], 0);
                consider_d(self, &mut best, x_lo, y_hi, h, ds[2], 0);
                consider_d(self, &mut best, x_hi, y_hi, h, ds[3], 0);
            }
        } else if ne < 16 {
            while !self.heap.is_empty() {
                let c = self.heap_pop();
                if c.max - best.d <= precision {
                    break;
                }
                let h = c.h / 2.0;
                let x_lo = c.cx - h;
                let x_hi = c.cx + h;
                let y_lo = c.cy - h;
                let y_hi = c.cy + h;
                let ds = unsafe {
                    self.signed_distance_4pts_small_avx2(
                        [x_lo, x_hi, x_lo, x_hi],
                        [y_lo, y_lo, y_hi, y_hi],
                    )
                };
                consider_d(self, &mut best, x_lo, y_lo, h, ds[0], 0);
                consider_d(self, &mut best, x_hi, y_lo, h, ds[1], 0);
                consider_d(self, &mut best, x_lo, y_hi, h, ds[2], 0);
                consider_d(self, &mut best, x_hi, y_hi, h, ds[3], 0);
            }
        } else {
            while !self.heap.is_empty() {
                let c = self.heap_pop();
                if c.max - best.d <= precision {
                    break;
                }
                let h = c.h / 2.0;
                let x_lo = c.cx - h;
                let x_hi = c.cx + h;
                let y_lo = c.cy - h;
                let y_hi = c.cy + h;
                let min_useful = best.d.min(best.d + precision - (h * sqrt2));
                let kill_d2 = if min_useful > 0.0 {
                    let t = min_useful * 0.999999;
                    t * t
                } else {
                    -1.0
                };
                let (ds_opt, eh) = unsafe {
                    self.signed_distance_4pts_avx2(
                        [x_lo, x_hi, x_lo, x_hi],
                        [y_lo, y_lo, y_hi, y_hi],
                        x_lo,
                        x_hi,
                        y_lo,
                        y_hi,
                        c.hint,
                        kill_d2,
                    )
                };
                if let Some(ds) = ds_opt {
                    consider_d(self, &mut best, x_lo, y_lo, h, ds[0], eh);
                    consider_d(self, &mut best, x_hi, y_lo, h, ds[1], eh);
                    consider_d(self, &mut best, x_lo, y_hi, h, ds[2], eh);
                    consider_d(self, &mut best, x_hi, y_hi, h, ds[3], eh);
                }
            }
        }

        (best.cx + (ox as f64), best.cy + (oy as f64))
    }

    fn search_prepared(
        &mut self,
        ox: i64,
        oy: i64,
        w: f64,
        hgt: f64,
        gx: f64,
        gy: f64,
        precision: f64,
    ) -> (f64, f64) {
        self.heap.clear();
        #[cfg(target_arch = "x86_64")]
        if std::is_x86_feature_detected!("avx2") {
            return unsafe { self.search_prepared_avx2(ox, oy, w, hgt, gx, gy, precision) };
        }
        let use_avx2 = false;

        let sqrt2 = 2.0f64.sqrt();
        let cell_size = w.min(hgt);

        let (d0, hint0) =
            self.signed_distance(use_avx2, gx - (ox as f64), gy - (oy as f64), u32::MAX);
        let mut best = PolyCell {
            cx: gx - (ox as f64),
            cy: gy - (oy as f64),
            d: d0,
        };
        let (d1, mut cur_hint) = self.signed_distance(use_avx2, w / 2.0, hgt / 2.0, hint0);
        if d1 > best.d {
            best = PolyCell {
                cx: w / 2.0,
                cy: hgt / 2.0,
                d: d1,
            };
        }

        let consider_d = |st: &mut PolylabelState,
                          best: &mut PolyCell,
                          cx: f64,
                          cy: f64,
                          h: f64,
                          d: f64,
                          hint: u32| {
            let max = d + (h * sqrt2);
            if max > best.d + precision {
                st.heap_push(HeapCell {
                    cx,
                    cy,
                    h,
                    max,
                    hint,
                });
            }
            if d > best.d {
                *best = PolyCell { cx, cy, d };
            }
        };

        let h = cell_size / 2.0;
        let mut x = 0.0;
        while x < w {
            let mut y = 0.0;
            while y < hgt {
                let (d, eh) = self.signed_distance(use_avx2, x + h, y + h, cur_hint);
                cur_hint = eh;
                consider_d(self, &mut best, x + h, y + h, h, d, eh);
                y += cell_size;
            }
            x += cell_size;
        }

        while !self.heap.is_empty() {
            let c = self.heap_pop();
            if c.max - best.d <= precision {
                break;
            }
            let h = c.h / 2.0;
            let x_lo = c.cx - h;
            let x_hi = c.cx + h;
            let y_lo = c.cy - h;
            let y_hi = c.cy + h;
            let xs4 = [x_lo, x_hi, x_lo, x_hi];
            let ys4 = [y_lo, y_lo, y_hi, y_hi];
            let min_useful = best.d.min(best.d + precision - (h * sqrt2));
            let kill_d2 = if min_useful > 0.0 {
                let t = min_useful * 0.999999;
                t * t
            } else {
                -1.0
            };
            let (ds_opt, eh) = self
                .signed_distance_4pts(use_avx2, xs4, ys4, x_lo, x_hi, y_lo, y_hi, c.hint, kill_d2);
            if let Some(ds) = ds_opt {
                consider_d(self, &mut best, x_lo, y_lo, h, ds[0], eh);
                consider_d(self, &mut best, x_hi, y_lo, h, ds[1], eh);
                consider_d(self, &mut best, x_lo, y_hi, h, ds[2], eh);
                consider_d(self, &mut best, x_hi, y_hi, h, ds[3], eh);
            }
        }

        (best.cx + (ox as f64), best.cy + (oy as f64))
    }

    fn search(
        &mut self,
        xs: &[i32],
        ys: &[i32],
        rings_tagged: &[isize],
        ox: i64,
        oy: i64,
        w: f64,
        hgt: f64,
        gx: f64,
        gy: f64,
        precision: f64,
    ) -> (f64, f64) {
        self.build_edges(xs, ys, rings_tagged, ox, oy);
        self.search_prepared(ox, oy, w, hgt, gx, gy, precision)
    }

    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    unsafe fn signed_distance_origin0_4pts_avx2(
        &self,
        xs4: [f64; 4],
        ys4: [f64; 4],
        ox_f: f64,
        oy_f: f64,
    ) -> [f64; 4] {
        use std::arch::x86_64::*;
        let ne = self.eax.len();
        let eax = self.eax.as_ptr();
        let eay = self.eay.as_ptr();
        let eby = self.eby.as_ptr();
        let edx = self.edx.as_ptr();
        let edy = self.edy.as_ptr();
        let elen2 = self.elen2.as_ptr();
        let eboxes = self.eboxes.as_ptr();

        let x_lo = xs4[0].min(xs4[1]).min(xs4[2]).min(xs4[3]);
        let x_hi = xs4[0].max(xs4[1]).max(xs4[2]).max(xs4[3]);
        let y_lo = ys4[0].min(ys4[1]).min(ys4[2]).min(ys4[3]);
        let y_hi = ys4[0].max(ys4[1]).max(ys4[2]).max(ys4[3]);

        let vx = unsafe { _mm256_loadu_pd(xs4.as_ptr()) };
        let vy = unsafe { _mm256_loadu_pd(ys4.as_ptr()) };
        let vzero = _mm256_setzero_pd();
        let vone = _mm256_set1_pd(1.0);
        let mut vbest = _mm256_set1_pd(f64::INFINITY);
        let mut max_vbest = f64::INFINITY;
        let mut inside_bits: u32 = 0;

        if ne < 16 {
            for e in 0..ne {
                let ax = _mm256_set1_pd(unsafe { *eax.add(e) } + ox_f);
                let ay = _mm256_set1_pd(unsafe { *eay.add(e) } + oy_f);
                let by = _mm256_set1_pd(unsafe { *eby.add(e) } + oy_f);
                let dx = _mm256_set1_pd(unsafe { *edx.add(e) });
                let dy = _mm256_set1_pd(unsafe { *edy.add(e) });

                let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
                let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
                let straddle = _mm256_xor_pd(ay_gt, by_gt);
                if _mm256_movemask_pd(straddle) != 0 {
                    let x_cross = _mm256_add_pd(
                        _mm256_div_pd(_mm256_mul_pd(dx, _mm256_sub_pd(vy, ay)), dy),
                        ax,
                    );
                    let x_lt = _mm256_cmp_pd::<_CMP_LT_OQ>(vx, x_cross);
                    let hit = _mm256_and_pd(straddle, x_lt);
                    inside_bits ^= _mm256_movemask_pd(hit) as u32;
                }

                let len2_s = unsafe { *elen2.add(e) };
                let d2 = if len2_s == 0.0 {
                    let qx = _mm256_sub_pd(ax, vx);
                    let qy = _mm256_sub_pd(ay, vy);
                    _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
                } else {
                    let len2 = _mm256_set1_pd(len2_s);
                    let num = _mm256_add_pd(
                        _mm256_mul_pd(_mm256_sub_pd(vx, ax), dx),
                        _mm256_mul_pd(_mm256_sub_pd(vy, ay), dy),
                    );
                    let t0 = _mm256_div_pd(num, len2);
                    let t = _mm256_max_pd(_mm256_min_pd(t0, vone), vzero);
                    let qx = _mm256_sub_pd(_mm256_add_pd(ax, _mm256_mul_pd(t, dx)), vx);
                    let qy = _mm256_sub_pd(_mm256_add_pd(ay, _mm256_mul_pd(t, dy)), vy);
                    _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
                };
                vbest = _mm256_min_pd(vbest, d2);
            }
        } else {
            for e in 0..ne {
                let eb = unsafe { *eboxes.add(e) };
                let emin_x = eb.min_x + ox_f;
                let emax_x = eb.max_x + ox_f;
                let emin_y = eb.min_y + oy_f;
                let emax_y = eb.max_y + oy_f;
                if emax_y > y_lo && emin_y <= y_hi {
                    let ay = _mm256_set1_pd(unsafe { *eay.add(e) } + oy_f);
                    let by = _mm256_set1_pd(unsafe { *eby.add(e) } + oy_f);
                    let ay_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(ay, vy);
                    let by_gt = _mm256_cmp_pd::<_CMP_GT_OQ>(by, vy);
                    let straddle = _mm256_xor_pd(ay_gt, by_gt);
                    let smask = _mm256_movemask_pd(straddle) as u32;
                    if smask != 0 {
                        let mx = (emax_x - emin_x) * 1e-9 + 1e-6;
                        if x_hi < emin_x - mx {
                            inside_bits ^= smask;
                        } else if x_lo <= emax_x + mx {
                            let ax = _mm256_set1_pd(unsafe { *eax.add(e) } + ox_f);
                            let dx = _mm256_set1_pd(unsafe { *edx.add(e) });
                            let dy = _mm256_set1_pd(unsafe { *edy.add(e) });
                            let x_cross = _mm256_add_pd(
                                _mm256_div_pd(_mm256_mul_pd(dx, _mm256_sub_pd(vy, ay)), dy),
                                ax,
                            );
                            let x_lt = _mm256_cmp_pd::<_CMP_LT_OQ>(vx, x_cross);
                            let hit = _mm256_and_pd(straddle, x_lt);
                            inside_bits ^= _mm256_movemask_pd(hit) as u32;
                        }
                    }
                }

                if max_vbest < f64::INFINITY {
                    let dx_lb = (emin_x - x_hi).max(x_lo - emax_x).max(0.0);
                    let dy_lb = (emin_y - y_hi).max(y_lo - emax_y).max(0.0);
                    if (dx_lb * dx_lb + dy_lb * dy_lb) * 0.9999 > max_vbest {
                        continue;
                    }
                }

                let ax = _mm256_set1_pd(unsafe { *eax.add(e) } + ox_f);
                let ay = _mm256_set1_pd(unsafe { *eay.add(e) } + oy_f);
                let len2_s = unsafe { *elen2.add(e) };
                let d2 = if len2_s == 0.0 {
                    let qx = _mm256_sub_pd(ax, vx);
                    let qy = _mm256_sub_pd(ay, vy);
                    _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
                } else {
                    let dx = _mm256_set1_pd(unsafe { *edx.add(e) });
                    let dy = _mm256_set1_pd(unsafe { *edy.add(e) });
                    let len2 = _mm256_set1_pd(len2_s);
                    let num = _mm256_add_pd(
                        _mm256_mul_pd(_mm256_sub_pd(vx, ax), dx),
                        _mm256_mul_pd(_mm256_sub_pd(vy, ay), dy),
                    );
                    let t0 = _mm256_div_pd(num, len2);
                    let t = _mm256_max_pd(_mm256_min_pd(t0, vone), vzero);
                    let qx = _mm256_sub_pd(_mm256_add_pd(ax, _mm256_mul_pd(t, dx)), vx);
                    let qy = _mm256_sub_pd(_mm256_add_pd(ay, _mm256_mul_pd(t, dy)), vy);
                    _mm256_add_pd(_mm256_mul_pd(qx, qx), _mm256_mul_pd(qy, qy))
                };
                let imp = _mm256_cmp_pd::<_CMP_LT_OQ>(d2, vbest);
                if _mm256_movemask_pd(imp) != 0 {
                    vbest = _mm256_min_pd(vbest, d2);
                    let hi = _mm256_extractf128_pd::<1>(vbest);
                    let lo = _mm256_castpd256_pd128(vbest);
                    let m2 = _mm_max_pd(lo, hi);
                    let m1 = _mm_max_sd(m2, _mm_unpackhi_pd(m2, m2));
                    max_vbest = _mm_cvtsd_f64(m1);
                }
            }
        }

        let vsqrt = _mm256_sqrt_pd(vbest);
        let mut out = [0.0f64; 4];
        unsafe { _mm256_storeu_pd(out.as_mut_ptr(), vsqrt) };
        for k in 0..4 {
            let b = out[k];
            if b != 0.0 && ((inside_bits >> k) & 1) == 0 {
                out[k] = -b;
            }
        }
        out
    }

    fn signed_distance_origin0_scalar(&self, x: f64, y: f64, ox_f: f64, oy_f: f64) -> f64 {
        let ne = self.eax.len();
        let mut inside = false;
        let mut best = f64::INFINITY;
        for e in 0..ne {
            let ax = self.eax[e] + ox_f;
            let ay = self.eay[e] + oy_f;
            let by = self.eby[e] + oy_f;
            let dx = self.edx[e];
            let dy = self.edy[e];
            if (ay > y) != (by > y) && x < (dx * (y - ay) / dy) + ax {
                inside = !inside;
            }
            let len2 = self.elen2[e];
            let mut t = if len2 == 0.0 {
                0.0
            } else {
                (((x - ax) * dx) + ((y - ay) * dy)) / len2
            };
            if t < 0.0 {
                t = 0.0;
            } else if t > 1.0 {
                t = 1.0;
            }
            let qx = ax + (t * dx) - x;
            let qy = ay + (t * dy) - y;
            let d2 = (qx * qx) + (qy * qy);
            if d2 < best {
                best = d2;
            }
        }
        if best == 0.0 {
            0.0
        } else if inside {
            best.sqrt()
        } else {
            -best.sqrt()
        }
    }
}

#[inline(always)]
fn locate_ring_tagged(
    xs_tagged: &[isize],
    ys_tagged: &[isize],
    a0: usize,
    a1: usize,
    px: i64,
    py: i64,
) -> i32 {
    let n = a1.saturating_sub(a0);
    if n == 0 {
        return 0;
    }
    let mut inside = false;
    let mut ax = (unsafe { *xs_tagged.get_unchecked(a0) } >> 1) as i64;
    let mut ay = (unsafe { *ys_tagged.get_unchecked(a0) } >> 1) as i64;
    for i in 0..n {
        let j = a0 + if i + 1 < n { i + 1 } else { 0 };
        let bx = (unsafe { *xs_tagged.get_unchecked(j) } >> 1) as i64;
        let by = (unsafe { *ys_tagged.get_unchecked(j) } >> 1) as i64;
        if locate_scaled_edge(ax, ay, bx, by, px, py, &mut inside) {
            return 1;
        }
        ax = bx;
        ay = by;
    }
    if inside {
        2
    } else {
        0
    }
}

#[inline(always)]
fn point_in_polygon_tagged(
    xs_tagged: &[isize],
    ys_tagged: &[isize],
    rings_tagged: &[isize],
    r0_idx: usize,
    r1_idx: usize,
    px: i64,
    py: i64,
) -> i32 {
    if r1_idx <= r0_idx {
        return 0;
    }
    let o0 = (rings_tagged[r0_idx] >> 1) as usize;
    let o1 = (rings_tagged[r0_idx + 1] >> 1) as usize;
    let loc = locate_ring_tagged(xs_tagged, ys_tagged, o0, o1, px, py);
    if loc != 2 {
        return loc;
    }
    for k in (r0_idx + 1)..r1_idx {
        let h0 = (rings_tagged[k] >> 1) as usize;
        let h1 = (rings_tagged[k + 1] >> 1) as usize;
        match locate_ring_tagged(xs_tagged, ys_tagged, h0, h1, px, py) {
            0 => {}
            1 => return 1,
            _ => return 0,
        }
    }
    2
}

fn centroid_tagged(
    xs_tagged: &[isize],
    ys_tagged: &[isize],
    rings_tagged: &[isize],
    r0_idx: usize,
    r1_idx: usize,
) -> (f64, f64) {
    let v0 = (rings_tagged[r0_idx] >> 1) as usize;
    let v1 = (rings_tagged[r1_idx] >> 1) as usize;
    let x0 = (xs_tagged[v0] >> 1) as i64;
    let y0 = (ys_tagged[v0] >> 1) as i64;
    let mut sa = 0.0f64;
    let mut sx = 0.0f64;
    let mut sy = 0.0f64;
    for k in r0_idx..r1_idx {
        let a0 = (rings_tagged[k] >> 1) as usize;
        let a1 = (rings_tagged[k + 1] >> 1) as usize;
        let m = a1.saturating_sub(a0);
        if m >= 3 {
            let rx0 = (xs_tagged[a0] >> 1) as i64;
            let ry0 = (ys_tagged[a0] >> 1) as i64;
            let mut area2: i128 = 0;
            for i in 1..(m - 1) {
                let ax = ((xs_tagged[a0 + i] >> 1) as i64 - rx0) as i128;
                let ay = ((ys_tagged[a0 + i] >> 1) as i64 - ry0) as i128;
                let bx = ((xs_tagged[a0 + i + 1] >> 1) as i64 - rx0) as i128;
                let by = ((ys_tagged[a0 + i + 1] >> 1) as i64 - ry0) as i128;
                area2 += ax * by - ay * bx;
            }
            let sign_r = if area2 > 0 {
                1.0f64
            } else if area2 < 0 {
                -1.0f64
            } else {
                0.0f64
            };
            let want = if k == r0_idx { 1.0f64 } else { -1.0f64 };
            let s = if sign_r == 0.0 { 0.0 } else { want * sign_r };
            for i in 0..m {
                let j = if i + 1 == m { 0 } else { i + 1 };
                let ax = ((xs_tagged[a0 + i] >> 1) as i64 - x0) as f64;
                let ay = ((ys_tagged[a0 + i] >> 1) as i64 - y0) as f64;
                let bx = ((xs_tagged[a0 + j] >> 1) as i64 - x0) as f64;
                let by = ((ys_tagged[a0 + j] >> 1) as i64 - y0) as f64;
                let cr = s * ((ax * by) - (bx * ay));
                sa += cr;
                sx += (ax + bx) * cr;
                sy += (ay + by) * cr;
            }
        }
    }
    if sa == 0.0 {
        let n = v1.saturating_sub(v0);
        let mut mx = 0.0f64;
        let mut my = 0.0f64;
        for i in v0..v1 {
            mx += ((xs_tagged[i] >> 1) as i64 - x0) as f64;
            my += ((ys_tagged[i] >> 1) as i64 - y0) as f64;
        }
        (x0 as f64 + (mx / n as f64), y0 as f64 + (my / n as f64))
    } else {
        (x0 as f64 + (sx / (3.0 * sa)), y0 as f64 + (sy / (3.0 * sa)))
    }
}

fn finish_tagged(
    st: &PolylabelState,
    use_avx2: bool,
    xs_tagged: &[isize],
    ys_tagged: &[isize],
    rings_tagged: &[isize],
    r0_idx: usize,
    r1_idx: usize,
    ox_f: f64,
    oy_f: f64,
    fx: f64,
    fy: f64,
) -> Option<(i64, i64, f64)> {
    const OFFSETS: [(i64, i64); 9] = [
        (0, 0),
        (1, 0),
        (-1, 0),
        (0, 1),
        (0, -1),
        (1, 1),
        (1, -1),
        (-1, 1),
        (-1, -1),
    ];
    let x0 = fx.round();
    let y0 = fy.round();
    let mut cand_x = [0.0f64; 9];
    let mut cand_y = [0.0f64; 9];
    let mut cand_xi = [0i64; 9];
    let mut cand_yi = [0i64; 9];
    let mut nc = 0usize;
    for &(dx, dy) in &OFFSETS {
        let cx = x0 + (dx as f64);
        let cy = y0 + (dy as f64);
        let xi = cx as i64;
        let yi = cy as i64;
        if point_in_polygon_tagged(xs_tagged, ys_tagged, rings_tagged, r0_idx, r1_idx, xi, yi) == 2
        {
            cand_x[nc] = cx;
            cand_y[nc] = cy;
            cand_xi[nc] = xi;
            cand_yi[nc] = yi;
            nc += 1;
        }
    }
    if nc == 0 {
        return None;
    }
    let mut dists = [0.0f64; 9];
    let mut i = 0usize;
    #[cfg(target_arch = "x86_64")]
    if use_avx2 {
        while i + 4 <= nc {
            let ds = unsafe {
                st.signed_distance_origin0_4pts_avx2(
                    [cand_x[i], cand_x[i + 1], cand_x[i + 2], cand_x[i + 3]],
                    [cand_y[i], cand_y[i + 1], cand_y[i + 2], cand_y[i + 3]],
                    ox_f,
                    oy_f,
                )
            };
            dists[i] = ds[0];
            dists[i + 1] = ds[1];
            dists[i + 2] = ds[2];
            dists[i + 3] = ds[3];
            i += 4;
        }
    }
    let _ = use_avx2;
    while i < nc {
        dists[i] = st.signed_distance_origin0_scalar(cand_x[i], cand_y[i], ox_f, oy_f);
        i += 1;
    }
    let mut best_idx = 0usize;
    let mut best_d = dists[0];
    for k in 1..nc {
        if dists[k] > best_d {
            best_d = dists[k];
            best_idx = k;
        }
    }
    Some((cand_xi[best_idx], cand_yi[best_idx], best_d))
}

thread_local! {
    static POLYLABEL: RefCell<PolylabelState> = RefCell::new(PolylabelState::new());
}

/// Polylabel quadtree search; writes `(best_x, best_y)` into `out_xy[0..2]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_polylabel_search(
    xs: *const i32,
    ys: *const i32,
    n_verts: usize,
    rings_tagged: *const isize,
    n_rings_plus_1: usize,
    ox: i64,
    oy: i64,
    w: f64,
    hgt: f64,
    gx: f64,
    gy: f64,
    precision: f64,
    out_xy: *mut f64,
) {
    if n_verts == 0 || n_rings_plus_1 < 2 {
        return;
    }
    let xs = unsafe { std::slice::from_raw_parts(xs, n_verts) };
    let ys = unsafe { std::slice::from_raw_parts(ys, n_verts) };
    let rings = unsafe { std::slice::from_raw_parts(rings_tagged, n_rings_plus_1) };
    let out = unsafe { std::slice::from_raw_parts_mut(out_xy, 2) };
    POLYLABEL.with(|cell| {
        let mut st = cell.borrow_mut();
        let (bx, by) = st.search(xs, ys, rings, ox, oy, w, hgt, gx, gy, precision);
        out[0] = bx;
        out[1] = by;
    });
}

/// Full Polylabel (bbox + centroid + 4-pt AVX2 search + exact finish/fallback) directly on
/// OCaml tagged `int array`s for polygon rings `[r0_idx, r1_idx)`.
/// `precision < 0.0` uses the default `max(1.0, max(w, h) / 1000.0)`; otherwise `max(precision, 1e-3)`.
/// Writes `out_xy[0] = x`, `out_xy[1] = y`, `out_dist[0] = distance`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_polylabel_tagged(
    xs_tagged: *const isize,
    ys_tagged: *const isize,
    n_verts: usize,
    rings_tagged: *const isize,
    n_rings_plus_1: usize,
    r0_idx: usize,
    r1_idx: usize,
    precision_in: f64,
    out_xy: *mut i64,
    out_dist: *mut f64,
) {
    if n_verts == 0 || r1_idx <= r0_idx || r1_idx >= n_rings_plus_1 {
        return;
    }
    let xs = unsafe { std::slice::from_raw_parts(xs_tagged, n_verts) };
    let ys = unsafe { std::slice::from_raw_parts(ys_tagged, n_verts) };
    let rings = unsafe { std::slice::from_raw_parts(rings_tagged, n_rings_plus_1) };
    let o0 = (rings[r0_idx] >> 1) as usize;
    let o1 = (rings[r0_idx + 1] >> 1) as usize;
    let v0 = o0;
    let v1 = (rings[r1_idx] >> 1) as usize;
    if v1 <= v0 || o1 <= o0 || v1 > n_verts {
        return;
    }
    let mut xmin = i64::MAX;
    let mut ymin = i64::MAX;
    let mut xmax = i64::MIN;
    let mut ymax = i64::MIN;
    for i in o0..o1 {
        let x = (xs[i] >> 1) as i64;
        let y = (ys[i] >> 1) as i64;
        if x < xmin {
            xmin = x;
        }
        if x > xmax {
            xmax = x;
        }
        if y < ymin {
            ymin = y;
        }
        if y > ymax {
            ymax = y;
        }
    }
    let ox = xmin;
    let oy = ymin;
    let w = (xmax - xmin) as f64;
    let hgt = (ymax - ymin) as f64;
    let precision = if precision_in >= 0.0 {
        precision_in.max(1e-3)
    } else {
        1.0f64.max(w.max(hgt) / 1000.0)
    };
    let (gx, gy) = centroid_tagged(xs, ys, rings, r0_idx, r1_idx);
    #[cfg(target_arch = "x86_64")]
    let use_avx2 = std::is_x86_feature_detected!("avx2");
    #[cfg(not(target_arch = "x86_64"))]
    let use_avx2 = false;

    let (rx, ry, rdist) = POLYLABEL.with(|cell| {
        let mut st = cell.borrow_mut();
        st.build_edges_tagged(xs, ys, rings, r0_idx, r1_idx, ox, oy);
        let ox_f = ox as f64;
        let oy_f = oy as f64;
        let fallback = |st: &PolylabelState| -> (i64, i64, f64) {
            if let Some(res) = finish_tagged(
                st, use_avx2, xs, ys, rings, r0_idx, r1_idx, ox_f, oy_f, gx, gy,
            ) {
                res
            } else {
                let rxi = gx.round() as i64;
                let ryi = gy.round() as i64;
                if point_in_polygon_tagged(xs, ys, rings, r0_idx, r1_idx, rxi, ryi) == 0 {
                    ((xs[v0] >> 1) as i64, (ys[v0] >> 1) as i64, 0.0)
                } else {
                    (rxi, ryi, 0.0)
                }
            }
        };
        let cell_size = w.min(hgt);
        if cell_size <= 0.0 {
            fallback(&st)
        } else {
            let (fx, fy) = st.search_prepared(ox, oy, w, hgt, gx, gy, precision);
            match finish_tagged(
                &st, use_avx2, xs, ys, rings, r0_idx, r1_idx, ox_f, oy_f, fx, fy,
            ) {
                Some(res) => res,
                None => fallback(&st),
            }
        }
    });
    unsafe {
        *out_xy = rx;
        *out_xy.add(1) = ry;
        *out_dist = rdist;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_polylabel_avx2_matches_scalar_bit_exact() {
        let xs = [0i32, 100, 100, 70, 70, 30, 30, 0, 10, 20, 20, 10];
        let ys = [0i32, 0, 100, 100, 40, 40, 100, 100, 10, 10, 20, 20];
        let rings = [(0isize << 1) | 1, (8isize << 1) | 1, (12isize << 1) | 1];
        let mut st = PolylabelState::new();
        st.build_edges(&xs, &ys, &rings, 0, 0);
        for xi in -10..110 {
            for yi in -10..110 {
                let x = xi as f64 + 0.25;
                let y = yi as f64 + 0.5;
                let sc = st.signed_distance_scalar(x, y);
                #[cfg(target_arch = "x86_64")]
                if std::is_x86_feature_detected!("avx2") {
                    let av = unsafe { st.signed_distance_avx2(x, y) };
                    assert_eq!(
                        sc.to_bits(),
                        av.to_bits(),
                        "mismatch at ({x}, {y}): {sc} vs {av}"
                    );
                }
            }
        }
        #[cfg(target_arch = "x86_64")]
        if std::is_x86_feature_detected!("avx2") {
            let xs4 = [12.25, 45.5, 85.75, -5.0];
            let ys4 = [15.5, 35.25, 75.0, 50.0];
            let x_lo = xs4.iter().copied().fold(f64::INFINITY, f64::min);
            let x_hi = xs4.iter().copied().fold(f64::NEG_INFINITY, f64::max);
            let y_lo = ys4.iter().copied().fold(f64::INFINITY, f64::min);
            let y_hi = ys4.iter().copied().fold(f64::NEG_INFINITY, f64::max);
            let d4 = unsafe {
                st.signed_distance_4pts_avx2(xs4, ys4, x_lo, x_hi, y_lo, y_hi, u32::MAX, -1.0)
            }
            .0
            .unwrap();
            for k in 0..4 {
                let sc = st.signed_distance_scalar(xs4[k], ys4[k]);
                assert_eq!(sc.to_bits(), d4[k].to_bits(), "4pts mismatch lane {k}");
            }
            let mut st_shifted = PolylabelState::new();
            st_shifted.build_edges(&xs, &ys, &rings, 50, 30);
            let d4_0 =
                unsafe { st_shifted.signed_distance_origin0_4pts_avx2(xs4, ys4, 50.0, 30.0) };
            for k in 0..4 {
                let sc = st.signed_distance_scalar(xs4[k], ys4[k]);
                assert_eq!(
                    sc.to_bits(),
                    d4_0[k].to_bits(),
                    "origin0 4pts mismatch lane {k}"
                );
            }
        }
    }

    #[test]
    fn test_sweep_pentagram_and_convex() {
        // Regular 5-pointed star (all turns > 0, winding number 2 -> MUST report self-intersecting!)
        let pts = [(0i32, 100), (-59, -81), (95, 31), (-95, 31), (59, -81)];
        let xs: Vec<i32> = pts.iter().map(|p| p.0).collect();
        let ys: Vec<i32> = pts.iter().map(|p| p.1).collect();
        let r = unsafe { osmk_ring_self_intersects_i32(xs.as_ptr(), ys.as_ptr(), xs.len(), -1) };
        assert_eq!(r, 1, "pentagram must self-intersect");

        // Strictly convex hexagon -> must report 0
        let hex = [(0i32, 0), (10, 0), (15, 5), (10, 10), (0, 10), (-5, 5)];
        let hxs: Vec<i32> = hex.iter().map(|p| p.0).collect();
        let hys: Vec<i32> = hex.iter().map(|p| p.1).collect();
        let r2 =
            unsafe { osmk_ring_self_intersects_i32(hxs.as_ptr(), hys.as_ptr(), hxs.len(), -1) };
        assert_eq!(r2, 0, "convex hexagon must not self-intersect");
    }

    #[test]
    fn test_hilbert_scalar_and_avx2_batch() {
        fn key_ref(order: u32, x: u32, y: u32) -> i64 {
            let mut d: u64 = 0;
            let mut state: u32 = 0;
            for level in (0..order).rev() {
                let mut bx = (x >> level) & 1;
                let mut by = (y >> level) & 1;
                if (state & 2) != 0 {
                    bx ^= 1;
                    by ^= 1;
                }
                let (cx, cy) = if (state & 1) != 0 { (by, bx) } else { (bx, by) };
                let digit = (3 * cx) ^ cy;
                let h = if cy == 1 {
                    0
                } else if cx == 1 {
                    3
                } else {
                    1
                };
                state ^= h;
                d = (d << 2) | (digit as u64);
            }
            d as i64
        }

        // Test all orders 1..=31
        let mut seed: u64 = 0x1234_5678_9ABC_DEF0;
        let mut next_u32 = || -> u32 {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (seed >> 32) as u32
        };
        for order in 1..=31u32 {
            let mask = (1u32 << order) - 1;
            let corners = [(0, 0), (mask, 0), (0, mask), (mask, mask)];
            for &(x, y) in &corners {
                assert_eq!(osmk_hilbert_key(order, x, y), key_ref(order, x, y));
            }
            for _ in 0..50 {
                let x = next_u32() & mask;
                let y = next_u32() & mask;
                assert_eq!(osmk_hilbert_key(order, x, y), key_ref(order, x, y));
            }
        }

        // Test batch i32 and i64 (length 37 to hit AVX2 + scalar tail)
        let n = 37usize;
        let mut lons32 = Vec::with_capacity(n);
        let mut lats32 = Vec::with_capacity(n);
        let mut lons64 = Vec::with_capacity(n);
        let mut lats64 = Vec::with_capacity(n);
        for i in 0..n {
            let lon = if i == 0 {
                -1_800_000_000
            } else if i == 1 {
                1_800_000_000
            } else {
                ((next_u32() % 3_600_000_001) as i64 - 1_800_000_000) as i32
            };
            let lat = if i == 0 {
                -900_000_000
            } else if i == 1 {
                900_000_000
            } else {
                ((next_u32() % 1_800_000_001) as i64 - 900_000_000) as i32
            };
            lons32.push(lon);
            lats32.push(lat);
            lons64.push(lon as i64);
            lats64.push(lat as i64);
        }
        let mut out32 = vec![0i64; n];
        let mut out64 = vec![0i64; n];
        let ok32 = unsafe {
            osmk_hilbert_of_lon_lat_i32_batch(
                lons32.as_ptr(),
                lats32.as_ptr(),
                out32.as_mut_ptr(),
                n,
            )
        };
        let ok64 = unsafe {
            osmk_hilbert_of_lon_lat_i64_batch(
                lons64.as_ptr(),
                lats64.as_ptr(),
                out64.as_mut_ptr(),
                n,
            )
        };
        assert_eq!(ok32, 1);
        assert_eq!(ok64, 1);
        for i in 0..n {
            let x = ((lons64[i] + 1_800_000_000) / 2) as u32;
            let y = (lats64[i] + 900_000_000) as u32;
            let expected = key_ref(31, x, y);
            assert_eq!(out32[i], expected, "i32 batch mismatch at {i}");
            assert_eq!(out64[i], expected, "i64 batch mismatch at {i}");
            assert_eq!(osmk_hilbert_of_lon_lat(lons64[i], lats64[i]), expected);
        }
        // Out-of-range coordinates clamp to [-180°, 180°] x [-90°, 90°].
        let oob_lons32 = [
            -1_800_000_001i32,
            1_800_000_001,
            i32::MIN,
            i32::MAX,
            0,
            0,
            -2_000_000_000,
            2_000_000_000,
            -1_900_000_000,
        ];
        let oob_lats32 = [
            -900_000_001i32,
            900_000_001,
            i32::MIN,
            i32::MAX,
            -900_000_001,
            900_000_001,
            -1_000_000_000,
            1_000_000_000,
            950_000_000,
        ];
        let oob_lons64: Vec<i64> = oob_lons32.iter().map(|&v| v as i64).collect();
        let oob_lats64: Vec<i64> = oob_lats32.iter().map(|&v| v as i64).collect();
        let mut oob_out32 = vec![0i64; oob_lons32.len()];
        let mut oob_out64 = vec![0i64; oob_lons64.len()];
        assert_eq!(
            unsafe {
                osmk_hilbert_of_lon_lat_i32_batch(
                    oob_lons32.as_ptr(),
                    oob_lats32.as_ptr(),
                    oob_out32.as_mut_ptr(),
                    oob_lons32.len(),
                )
            },
            1
        );
        assert_eq!(
            unsafe {
                osmk_hilbert_of_lon_lat_i64_batch(
                    oob_lons64.as_ptr(),
                    oob_lats64.as_ptr(),
                    oob_out64.as_mut_ptr(),
                    oob_lons64.len(),
                )
            },
            1
        );
        for i in 0..oob_lons32.len() {
            let cl_lon = oob_lons64[i].clamp(-1_800_000_000, 1_800_000_000);
            let cl_lat = oob_lats64[i].clamp(-900_000_000, 900_000_000);
            let expected = osmk_hilbert_of_lon_lat(cl_lon, cl_lat);
            assert_eq!(oob_out32[i], expected);
            assert_eq!(oob_out64[i], expected);
            assert_eq!(
                osmk_hilbert_of_lon_lat(oob_lons64[i], oob_lats64[i]),
                expected
            );
        }
    }
}

// =============================================================================
// 6. Parallel-prefix 2D Hilbert curve (exact match to spatial/hilbert.ml)
// =============================================================================

#[inline(always)]
fn spread_u32_to_u64(v: u32) -> u64 {
    let mut x = v as u64;
    x = (x | (x << 16)) & 0x0000_FFFF_0000_FFFF;
    x = (x | (x << 8)) & 0x00FF_00FF_00FF_00FF;
    x = (x | (x << 4)) & 0x0F0F_0F0F_0F0F_0F0F;
    x = (x | (x << 2)) & 0x3333_3333_3333_3333;
    (x | (x << 1)) & 0x5555_5555_5555_5555
}

#[inline(always)]
fn interleave_scalar(i1: u32, i0: u32) -> i64 {
    ((spread_u32_to_u64(i1) << 1) | spread_u32_to_u64(i0)) as i64
}

#[inline(always)]
fn hilbert_i1_i0_scalar(order: u32, x: u32, y: u32) -> (u32, u32) {
    let m = (1u32 << order).wrapping_sub(1);
    let x = x & m;
    let y = y & m;
    let a = x ^ y;
    let b = m ^ a;
    let c = m ^ (x | y);
    let d = x & (m ^ y);
    let mut aa = a | (b >> 1);
    let mut bb = (a >> 1) ^ a;
    let mut cc = ((c >> 1) ^ (b & (d >> 1))) ^ c;
    let mut dd = ((a & (c >> 1)) ^ (d >> 1)) ^ d;
    if order > 2 {
        let (a, b, c, d) = (aa, bb, cc, dd);
        let ab = a ^ b;
        aa = (a & (a >> 2)) ^ (b & (b >> 2));
        bb = (a & (b >> 2)) ^ (b & (ab >> 2));
        cc ^= (a & (c >> 2)) ^ (b & (d >> 2));
        dd ^= (b & (c >> 2)) ^ (ab & (d >> 2));
    }
    if order > 4 {
        let (a, b, c, d) = (aa, bb, cc, dd);
        let ab = a ^ b;
        aa = (a & (a >> 4)) ^ (b & (b >> 4));
        bb = (a & (b >> 4)) ^ (b & (ab >> 4));
        cc ^= (a & (c >> 4)) ^ (b & (d >> 4));
        dd ^= (b & (c >> 4)) ^ (ab & (d >> 4));
    }
    if order > 8 {
        let (a, b, c, d) = (aa, bb, cc, dd);
        let ab = a ^ b;
        aa = (a & (a >> 8)) ^ (b & (b >> 8));
        bb = (a & (b >> 8)) ^ (b & (ab >> 8));
        cc ^= (a & (c >> 8)) ^ (b & (d >> 8));
        dd ^= (b & (c >> 8)) ^ (ab & (d >> 8));
    }
    if order > 16 {
        let ab = aa ^ bb;
        cc ^= (aa & (cc >> 16)) ^ (bb & (dd >> 16));
        dd ^= (bb & (cc >> 16)) ^ (ab & (dd >> 16));
    }
    let a = cc ^ (cc >> 1);
    let b = dd ^ (dd >> 1);
    let i0 = x ^ y;
    let i1 = b | (m ^ (i0 | a));
    (i1, i0)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "bmi2")]
#[inline]
unsafe fn interleave_bmi2(i1: u32, i0: u32) -> i64 {
    use std::arch::x86_64::_pdep_u64;
    (_pdep_u64(i1 as u64, 0xAAAA_AAAA_AAAA_AAAA) | _pdep_u64(i0 as u64, 0x5555_5555_5555_5555))
        as i64
}

#[unsafe(no_mangle)]
pub extern "C" fn osmk_hilbert_key(order: u32, x: u32, y: u32) -> i64 {
    let (i1, i0) = hilbert_i1_i0_scalar(order, x, y);
    #[cfg(target_arch = "x86_64")]
    if std::is_x86_feature_detected!("bmi2") {
        return unsafe { interleave_bmi2(i1, i0) };
    }
    interleave_scalar(i1, i0)
}

#[unsafe(no_mangle)]
pub extern "C" fn osmk_hilbert_of_lon_lat(lon: i64, lat: i64) -> i64 {
    let lon = lon.clamp(-1_800_000_000, 1_800_000_000);
    let lat = lat.clamp(-900_000_000, 900_000_000);
    let x = ((lon + 1_800_000_000) / 2) as u32;
    let y = (lat + 900_000_000) as u32;
    let (i1, i0) = hilbert_i1_i0_scalar(31, x, y);
    #[cfg(target_arch = "x86_64")]
    if std::is_x86_feature_detected!("bmi2") {
        return unsafe { interleave_bmi2(i1, i0) };
    }
    interleave_scalar(i1, i0)
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2,bmi2")]
unsafe fn hilbert_of_lon_lat_i32_batch_avx2(
    lons: *const i32,
    lats: *const i32,
    dst: *mut i64,
    len: usize,
) -> i32 {
    use std::arch::x86_64::*;
    let vmin_lon = _mm256_set1_epi32(-1_800_000_000);
    let vmax_lon = _mm256_set1_epi32(1_800_000_000);
    let vmin_lat = _mm256_set1_epi32(-900_000_000);
    let vmax_lat = _mm256_set1_epi32(900_000_000);
    let voff_lon = _mm256_set1_epi32(1_800_000_000);
    let voff_lat = _mm256_set1_epi32(900_000_000);
    let vmask = _mm256_set1_epi32(0x7FFF_FFFF);

    let mut i = 0usize;
    while i + 8 <= len {
        let vlon = unsafe { _mm256_loadu_si256(lons.add(i) as *const __m256i) };
        let vlat = unsafe { _mm256_loadu_si256(lats.add(i) as *const __m256i) };
        let vlon = _mm256_min_epi32(_mm256_max_epi32(vlon, vmin_lon), vmax_lon);
        let vlat = _mm256_min_epi32(_mm256_max_epi32(vlat, vmin_lat), vmax_lat);
        let vx = _mm256_srli_epi32::<1>(_mm256_add_epi32(vlon, voff_lon));
        let vy = _mm256_add_epi32(vlat, voff_lat);

        let a = _mm256_xor_si256(vx, vy);
        let b = _mm256_xor_si256(vmask, a);
        let c = _mm256_xor_si256(vmask, _mm256_or_si256(vx, vy));
        let d = _mm256_and_si256(vx, _mm256_xor_si256(vmask, vy));

        let mut aa = _mm256_or_si256(a, _mm256_srli_epi32::<1>(b));
        let mut bb = _mm256_xor_si256(_mm256_srli_epi32::<1>(a), a);
        let mut cc = _mm256_xor_si256(
            _mm256_xor_si256(
                _mm256_srli_epi32::<1>(c),
                _mm256_and_si256(b, _mm256_srli_epi32::<1>(d)),
            ),
            c,
        );
        let mut dd = _mm256_xor_si256(
            _mm256_xor_si256(
                _mm256_and_si256(a, _mm256_srli_epi32::<1>(c)),
                _mm256_srli_epi32::<1>(d),
            ),
            d,
        );

        macro_rules! round {
            ($sh:literal) => {
                let (a, b, c, d) = (aa, bb, cc, dd);
                let ab = _mm256_xor_si256(a, b);
                aa = _mm256_xor_si256(
                    _mm256_and_si256(a, _mm256_srli_epi32::<$sh>(a)),
                    _mm256_and_si256(b, _mm256_srli_epi32::<$sh>(b)),
                );
                bb = _mm256_xor_si256(
                    _mm256_and_si256(a, _mm256_srli_epi32::<$sh>(b)),
                    _mm256_and_si256(b, _mm256_srli_epi32::<$sh>(ab)),
                );
                cc = _mm256_xor_si256(
                    c,
                    _mm256_xor_si256(
                        _mm256_and_si256(a, _mm256_srli_epi32::<$sh>(c)),
                        _mm256_and_si256(b, _mm256_srli_epi32::<$sh>(d)),
                    ),
                );
                dd = _mm256_xor_si256(
                    d,
                    _mm256_xor_si256(
                        _mm256_and_si256(b, _mm256_srli_epi32::<$sh>(c)),
                        _mm256_and_si256(ab, _mm256_srli_epi32::<$sh>(d)),
                    ),
                );
            };
        }
        round!(2);
        round!(4);
        round!(8);

        let ab = _mm256_xor_si256(aa, bb);
        cc = _mm256_xor_si256(
            cc,
            _mm256_xor_si256(
                _mm256_and_si256(aa, _mm256_srli_epi32::<16>(cc)),
                _mm256_and_si256(bb, _mm256_srli_epi32::<16>(dd)),
            ),
        );
        dd = _mm256_xor_si256(
            dd,
            _mm256_xor_si256(
                _mm256_and_si256(bb, _mm256_srli_epi32::<16>(cc)),
                _mm256_and_si256(ab, _mm256_srli_epi32::<16>(dd)),
            ),
        );

        let fa = _mm256_xor_si256(cc, _mm256_srli_epi32::<1>(cc));
        let fb = _mm256_xor_si256(dd, _mm256_srli_epi32::<1>(dd));
        let vi0 = _mm256_xor_si256(vx, vy);
        let vi1 = _mm256_or_si256(fb, _mm256_xor_si256(vmask, _mm256_or_si256(vi0, fa)));

        let mut i0s = [0u32; 8];
        let mut i1s = [0u32; 8];
        unsafe {
            _mm256_storeu_si256(i0s.as_mut_ptr() as *mut __m256i, vi0);
            _mm256_storeu_si256(i1s.as_mut_ptr() as *mut __m256i, vi1);
            for k in 0..8 {
                *dst.add(i + k) = (_pdep_u64(i1s[k] as u64, 0xAAAA_AAAA_AAAA_AAAA)
                    | _pdep_u64(i0s[k] as u64, 0x5555_5555_5555_5555))
                    as i64;
            }
        }
        i += 8;
    }

    while i < len {
        let lon = (unsafe { *lons.add(i) } as i64).clamp(-1_800_000_000, 1_800_000_000);
        let lat = (unsafe { *lats.add(i) } as i64).clamp(-900_000_000, 900_000_000);
        let x_off = lon + 1_800_000_000;
        let y_off = lat + 900_000_000;
        let (i1, i0) = hilbert_i1_i0_scalar(31, (x_off as u64 >> 1) as u32, y_off as u32);
        unsafe {
            *dst.add(i) = (_pdep_u64(i1 as u64, 0xAAAA_AAAA_AAAA_AAAA)
                | _pdep_u64(i0 as u64, 0x5555_5555_5555_5555)) as i64;
        }
        i += 1;
    }
    1
}

/// Batch `Hilbert.of_lon_lat` over `i32` Bigarrays (clamping coordinates to WGS-84 bounds).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_hilbert_of_lon_lat_i32_batch(
    lons: *const i32,
    lats: *const i32,
    dst: *mut i64,
    len: usize,
) -> i32 {
    if len == 0 {
        return 1;
    }
    #[cfg(target_arch = "x86_64")]
    if len >= 8 && std::is_x86_feature_detected!("avx2") && std::is_x86_feature_detected!("bmi2") {
        return unsafe { hilbert_of_lon_lat_i32_batch_avx2(lons, lats, dst, len) };
    }
    let lons = unsafe { std::slice::from_raw_parts(lons, len) };
    let lats = unsafe { std::slice::from_raw_parts(lats, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, len) };
    for i in 0..len {
        let lon = (lons[i] as i64).clamp(-1_800_000_000, 1_800_000_000);
        let lat = (lats[i] as i64).clamp(-900_000_000, 900_000_000);
        let x_off = lon + 1_800_000_000;
        let y_off = lat + 900_000_000;
        let (i1, i0) = hilbert_i1_i0_scalar(31, (x_off as u64 >> 1) as u32, y_off as u32);
        dst[i] = interleave_scalar(i1, i0);
    }
    1
}

/// Batch `Hilbert.of_lon_lat` over `i64` Bigarrays (clamping coordinates to WGS-84 bounds).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_hilbert_of_lon_lat_i64_batch(
    lons: *const i64,
    lats: *const i64,
    dst: *mut i64,
    len: usize,
) -> i32 {
    if len == 0 {
        return 1;
    }
    let lons = unsafe { std::slice::from_raw_parts(lons, len) };
    let lats = unsafe { std::slice::from_raw_parts(lats, len) };
    let dst = unsafe { std::slice::from_raw_parts_mut(dst, len) };
    #[cfg(target_arch = "x86_64")]
    let use_bmi2 = std::is_x86_feature_detected!("bmi2");
    #[cfg(not(target_arch = "x86_64"))]
    let use_bmi2 = false;
    for i in 0..len {
        let lon = lons[i].clamp(-1_800_000_000, 1_800_000_000);
        let lat = lats[i].clamp(-900_000_000, 900_000_000);
        let x_off = lon + 1_800_000_000;
        let y_off = lat + 900_000_000;
        let (i1, i0) = hilbert_i1_i0_scalar(31, (x_off as u64 >> 1) as u32, y_off as u32);
        #[cfg(target_arch = "x86_64")]
        if use_bmi2 {
            dst[i] = unsafe { interleave_bmi2(i1, i0) };
            continue;
        }
        dst[i] = interleave_scalar(i1, i0);
    }
    1
}

// ---- AVX2 Mercator projection & fused Tier-3 single-part snap kernel ----

const MERC_RADIUS: f64 = 6_378_137.0;
const MERC_DEG: f64 = std::f64::consts::PI / 180.0;
const MERC_BINS: usize = 1620;
const MERC_STRIDE: usize = 5;
const MERC_UNIT_M: f64 = 2.0 * std::f64::consts::PI * MERC_RADIUS / 360e7;

#[inline(always)]
fn merc_max_lat() -> f64 {
    ((2.0 * std::f64::consts::PI.exp().atan()) - std::f64::consts::FRAC_PI_2) / MERC_DEG
}

#[inline(always)]
fn merc_y_of_lat_exact(lat_deg: f64) -> f64 {
    let max_lat = merc_max_lat();
    let lat = if lat_deg > max_lat {
        max_lat
    } else if lat_deg < -max_lat {
        -max_lat
    } else {
        lat_deg
    };
    MERC_RADIUS
        * ((std::f64::consts::FRAC_PI_4) + (lat * MERC_DEG / 2.0))
            .tan()
            .ln()
}

#[inline(always)]
fn round_to_i64(u: f64) -> i64 {
    let t = u as i64;
    let d = u - (t as f64);
    if d >= 0.5 {
        t + 1
    } else if d <= -0.5 {
        t - 1
    } else {
        t
    }
}

fn merc_table() -> &'static [f64; MERC_BINS * MERC_STRIDE] {
    static TABLE: std::sync::OnceLock<Box<[f64; MERC_BINS * MERC_STRIDE]>> =
        std::sync::OnceLock::new();
    TABLE.get_or_init(|| {
        let mut t = vec![0.0f64; MERC_BINS * MERC_STRIDE].into_boxed_slice();
        let rad_per_unit = 1e-7 * std::f64::consts::PI / 180.0;
        let r = MERC_RADIUS;
        let h_rad = (262_144.0f64) * rad_per_unit;
        let h4_24 = h_rad * h_rad * h_rad * h_rad / 24.0;
        for b in 0..MERC_BINS {
            let lat_c = (b << 19) + 262_144;
            let phi = (lat_c as f64) * rad_per_unit;
            let sec = 1.0 / phi.cos();
            let tan_p = phi.tan();
            let c0 = merc_y_of_lat_exact((lat_c as f64) * 1e-7);
            let c1 = r * sec * rad_per_unit;
            let c2 = 0.5 * r * sec * tan_p * rad_per_unit * rad_per_unit;
            let c3 = (1.0 / 6.0)
                * r
                * sec
                * (1.0 + (2.0 * tan_p * tan_p))
                * rad_per_unit
                * rad_per_unit
                * rad_per_unit;
            let phi_hi = (((b + 1) << 19) as f64) * rad_per_unit;
            let sec_hi = 1.0 / phi_hi.cos();
            let tan_hi = phi_hi.tan();
            let d4_max = r * sec_hi * tan_hi * (5.0 + (6.0 * tan_hi * tan_hi));
            let err = (d4_max * h4_24 * 2.0) + 1e-6;
            let off = b * MERC_STRIDE;
            t[off] = c0;
            t[off + 1] = c1;
            t[off + 2] = c2;
            t[off + 3] = c3;
            t[off + 4] = err;
        }
        t.try_into().unwrap()
    })
}

#[inline(always)]
fn fast_x_rounded_scalar(lon: i64, origin_x: f64, quantum: f64) -> i64 {
    let lon_deg = (lon as f64) * 1e-7;
    let x_m = (MERC_RADIUS * lon_deg) * MERC_DEG;
    round_to_i64((x_m - origin_x) / quantum)
}

#[inline(always)]
fn fast_y_rounded_scalar(
    lat: i64,
    origin_y: f64,
    scale: f64,
    tbl: &[f64; MERC_BINS * MERC_STRIDE],
) -> i64 {
    let neg = lat < 0;
    let alat = if neg { -lat } else { lat };
    let bin = (alat >> 19) as usize;
    if alat >= 0 && bin < MERC_BINS {
        let off = bin * MERC_STRIDE;
        let dl = (alat - (((bin as i64) << 19) + 262_144)) as f64;
        let y0 = unsafe {
            *tbl.get_unchecked(off)
                + dl * (*tbl.get_unchecked(off + 1)
                    + dl * (*tbl.get_unchecked(off + 2) + dl * *tbl.get_unchecked(off + 3)))
        };
        let y = if neg { -y0 } else { y0 };
        let u = (y - origin_y) / scale;
        let t = u as i64;
        let d = u - (t as f64);
        let ad = d.abs();
        let dist = if ad >= 0.5 { 1.0 - ad } else { ad };
        let eps = (unsafe { *tbl.get_unchecked(off + 4) } / scale) + 1e-9;
        if dist <= 0.5 - eps {
            if d >= 0.5 {
                t + 1
            } else if d <= -0.5 {
                t - 1
            } else {
                t
            }
        } else {
            round_to_i64((merc_y_of_lat_exact((lat as f64) * 1e-7) - origin_y) / scale)
        }
    } else {
        round_to_i64((merc_y_of_lat_exact((lat as f64) * 1e-7) - origin_y) / scale)
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
#[inline]
unsafe fn round_pd_to_i32_exact(u: std::arch::x86_64::__m256d) -> std::arch::x86_64::__m128i {
    use std::arch::x86_64::*;
    let t = _mm256_round_pd(u, _MM_FROUND_TO_ZERO | _MM_FROUND_NO_EXC);
    let d = _mm256_sub_pd(u, t);
    let half = _mm256_set1_pd(0.5);
    let nhalf = _mm256_set1_pd(-0.5);
    let one = _mm256_set1_pd(1.0);
    let none = _mm256_set1_pd(-1.0);
    let zero = _mm256_setzero_pd();
    let ge = _mm256_cmp_pd(d, half, _CMP_GE_OQ);
    let le = _mm256_cmp_pd(d, nhalf, _CMP_LE_OQ);
    let adj = _mm256_add_pd(
        _mm256_blendv_pd(zero, one, ge),
        _mm256_blendv_pd(zero, none, le),
    );
    _mm256_cvttpd_epi32(_mm256_add_pd(t, adj))
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn project_grid_i32_avx2(
    lons: &[i32],
    lats: &[i32],
    out_x: &mut [i32],
    out_y: &mut [i32],
    origin_x: f64,
    origin_y: f64,
    quantum: f64,
    tbl: &[f64; MERC_BINS * MERC_STRIDE],
) -> Option<(i32, i32, i32, i32)> {
    use std::arch::x86_64::*;
    unsafe {
        let n = lons.len();
        let v_1e7 = _mm256_set1_pd(1e-7);
        let v_rad = _mm256_set1_pd(MERC_RADIUS);
        let v_deg = _mm256_set1_pd(MERC_DEG);
        let v_ox = _mm256_set1_pd(origin_x);
        let v_oy = _mm256_set1_pd(origin_y);
        let v_q = _mm256_set1_pd(quantum);
        let v_half = _mm256_set1_pd(0.5);
        let v_nhalf = _mm256_set1_pd(-0.5);
        let v_one = _mm256_set1_pd(1.0);
        let v_none = _mm256_set1_pd(-1.0);
        let v_zero = _mm256_setzero_pd();
        let v_abs_mask = _mm256_castsi256_pd(_mm256_set1_epi64x(0x7fff_ffff_ffff_ffffu64 as i64));
        let v_sign_bit = _mm256_set1_pd(-0.0);
        let v_1e9 = _mm256_set1_pd(1e-9);
        let v_lim = _mm256_set1_pd(2_000_000_000.0);

        let mut v_min_x = _mm_set1_epi32(i32::MAX);
        let mut v_max_x = _mm_set1_epi32(i32::MIN);
        let mut v_min_y = _mm_set1_epi32(i32::MAX);
        let mut v_max_y = _mm_set1_epi32(i32::MIN);

        let mut i = 0usize;
        while i + 4 <= n {
            let lons4 = _mm_loadu_si128(lons.as_ptr().add(i) as *const __m128i);
            let lats4 = _mm_loadu_si128(lats.as_ptr().add(i) as *const __m128i);

            // X: exact IEEE-754 ((RADIUS * (lon * 1e-7)) * DEG - origin_x) / quantum
            let lon_d = _mm256_cvtepi32_pd(lons4);
            let x_m = _mm256_mul_pd(_mm256_mul_pd(v_rad, _mm256_mul_pd(lon_d, v_1e7)), v_deg);
            let ux = _mm256_div_pd(_mm256_sub_pd(x_m, v_ox), v_q);
            let ux_ok = _mm256_movemask_pd(_mm256_cmp_pd(
                _mm256_and_pd(ux, v_abs_mask),
                v_lim,
                _CMP_LT_OQ,
            )) == 0xF;
            let rx4 = if ux_ok {
                round_pd_to_i32_exact(ux)
            } else {
                let mut tmp = [0i32; 4];
                for k in 0..4 {
                    let v =
                        fast_x_rounded_scalar(*lons.get_unchecked(i + k) as i64, origin_x, quantum);
                    if v < i32::MIN as i64 || v > i32::MAX as i64 {
                        return None;
                    }
                    tmp[k] = v as i32;
                }
                _mm_loadu_si128(tmp.as_ptr() as *const __m128i)
            };
            _mm_storeu_si128(out_x.as_mut_ptr().add(i) as *mut __m128i, rx4);
            v_min_x = _mm_min_epi32(v_min_x, rx4);
            v_max_x = _mm_max_epi32(v_max_x, rx4);

            // Y: 4-wide cubic Horner in merc_table with same-bin broadcast fast path
            let l0 = *lats.get_unchecked(i);
            let l1 = *lats.get_unchecked(i + 1);
            let l2 = *lats.get_unchecked(i + 2);
            let l3 = *lats.get_unchecked(i + 3);
            let a0 = (l0 as i64).abs();
            let a1 = (l1 as i64).abs();
            let a2 = (l2 as i64).abs();
            let a3 = (l3 as i64).abs();
            let b0 = (a0 >> 19) as usize;
            let b1 = (a1 >> 19) as usize;
            let b2 = (a2 >> 19) as usize;
            let b3 = (a3 >> 19) as usize;
            let ry4 = if b0 < MERC_BINS && b1 < MERC_BINS && b2 < MERC_BINS && b3 < MERC_BINS {
                let (c0, c1, c2, c3, err, dl) = if b0 == b1 && b1 == b2 && b2 == b3 {
                    let off = b0 * MERC_STRIDE;
                    let center = ((b0 as i64) << 19) + 262_144;
                    let dl = _mm256_set_pd(
                        (a3 - center) as f64,
                        (a2 - center) as f64,
                        (a1 - center) as f64,
                        (a0 - center) as f64,
                    );
                    (
                        _mm256_set1_pd(*tbl.get_unchecked(off)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 1)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 2)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 3)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 4)),
                        dl,
                    )
                } else {
                    let o0 = b0 * MERC_STRIDE;
                    let o1 = b1 * MERC_STRIDE;
                    let o2 = b2 * MERC_STRIDE;
                    let o3 = b3 * MERC_STRIDE;
                    let dl = _mm256_set_pd(
                        (a3 - (((b3 as i64) << 19) + 262_144)) as f64,
                        (a2 - (((b2 as i64) << 19) + 262_144)) as f64,
                        (a1 - (((b1 as i64) << 19) + 262_144)) as f64,
                        (a0 - (((b0 as i64) << 19) + 262_144)) as f64,
                    );
                    (
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3),
                            *tbl.get_unchecked(o2),
                            *tbl.get_unchecked(o1),
                            *tbl.get_unchecked(o0),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 1),
                            *tbl.get_unchecked(o2 + 1),
                            *tbl.get_unchecked(o1 + 1),
                            *tbl.get_unchecked(o0 + 1),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 2),
                            *tbl.get_unchecked(o2 + 2),
                            *tbl.get_unchecked(o1 + 2),
                            *tbl.get_unchecked(o0 + 2),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 3),
                            *tbl.get_unchecked(o2 + 3),
                            *tbl.get_unchecked(o1 + 3),
                            *tbl.get_unchecked(o0 + 3),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 4),
                            *tbl.get_unchecked(o2 + 4),
                            *tbl.get_unchecked(o1 + 4),
                            *tbl.get_unchecked(o0 + 4),
                        ),
                        dl,
                    )
                };
                let y0 = _mm256_add_pd(
                    c0,
                    _mm256_mul_pd(
                        dl,
                        _mm256_add_pd(
                            c1,
                            _mm256_mul_pd(dl, _mm256_add_pd(c2, _mm256_mul_pd(dl, c3))),
                        ),
                    ),
                );
                let lat_d = _mm256_cvtepi32_pd(lats4);
                let neg_sign = _mm256_and_pd(lat_d, v_sign_bit);
                let y = _mm256_xor_pd(y0, neg_sign);
                let uy = _mm256_div_pd(_mm256_sub_pd(y, v_oy), v_q);
                let t = _mm256_round_pd(uy, _MM_FROUND_TO_ZERO | _MM_FROUND_NO_EXC);
                let d = _mm256_sub_pd(uy, t);
                let ad = _mm256_and_pd(d, v_abs_mask);
                let ge_h = _mm256_cmp_pd(ad, v_half, _CMP_GE_OQ);
                let dist = _mm256_blendv_pd(ad, _mm256_sub_pd(v_one, ad), ge_h);
                let eps = _mm256_add_pd(_mm256_div_pd(err, v_q), v_1e9);
                let safe = _mm256_cmp_pd(dist, _mm256_sub_pd(v_half, eps), _CMP_LE_OQ);
                let in_range = _mm256_cmp_pd(_mm256_and_pd(uy, v_abs_mask), v_lim, _CMP_LT_OQ);
                if _mm256_movemask_pd(_mm256_and_pd(safe, in_range)) == 0xF {
                    let ge = _mm256_cmp_pd(d, v_half, _CMP_GE_OQ);
                    let le = _mm256_cmp_pd(d, v_nhalf, _CMP_LE_OQ);
                    let adj = _mm256_add_pd(
                        _mm256_blendv_pd(v_zero, v_one, ge),
                        _mm256_blendv_pd(v_zero, v_none, le),
                    );
                    _mm256_cvttpd_epi32(_mm256_add_pd(t, adj))
                } else {
                    let mut tmp = [0i32; 4];
                    for k in 0..4 {
                        let v = fast_y_rounded_scalar(
                            *lats.get_unchecked(i + k) as i64,
                            origin_y,
                            quantum,
                            tbl,
                        );
                        if v < i32::MIN as i64 || v > i32::MAX as i64 {
                            return None;
                        }
                        tmp[k] = v as i32;
                    }
                    _mm_loadu_si128(tmp.as_ptr() as *const __m128i)
                }
            } else {
                let mut tmp = [0i32; 4];
                for k in 0..4 {
                    let v = fast_y_rounded_scalar(
                        *lats.get_unchecked(i + k) as i64,
                        origin_y,
                        quantum,
                        tbl,
                    );
                    if v < i32::MIN as i64 || v > i32::MAX as i64 {
                        return None;
                    }
                    tmp[k] = v as i32;
                }
                _mm_loadu_si128(tmp.as_ptr() as *const __m128i)
            };
            _mm_storeu_si128(out_y.as_mut_ptr().add(i) as *mut __m128i, ry4);
            v_min_y = _mm_min_epi32(v_min_y, ry4);
            v_max_y = _mm_max_epi32(v_max_y, ry4);
            i += 4;
        }

        let mut min_x_a = [0i32; 4];
        let mut max_x_a = [0i32; 4];
        let mut min_y_a = [0i32; 4];
        let mut max_y_a = [0i32; 4];
        _mm_storeu_si128(min_x_a.as_mut_ptr() as *mut __m128i, v_min_x);
        _mm_storeu_si128(max_x_a.as_mut_ptr() as *mut __m128i, v_max_x);
        _mm_storeu_si128(min_y_a.as_mut_ptr() as *mut __m128i, v_min_y);
        _mm_storeu_si128(max_y_a.as_mut_ptr() as *mut __m128i, v_max_y);
        let mut gx0 = min_x_a[0].min(min_x_a[1]).min(min_x_a[2]).min(min_x_a[3]);
        let mut gx1 = max_x_a[0].max(max_x_a[1]).max(max_x_a[2]).max(max_x_a[3]);
        let mut gy0 = min_y_a[0].min(min_y_a[1]).min(min_y_a[2]).min(min_y_a[3]);
        let mut gy1 = max_y_a[0].max(max_y_a[1]).max(max_y_a[2]).max(max_y_a[3]);

        while i < n {
            let vx = fast_x_rounded_scalar(*lons.get_unchecked(i) as i64, origin_x, quantum);
            let vy = fast_y_rounded_scalar(*lats.get_unchecked(i) as i64, origin_y, quantum, tbl);
            if vx < i32::MIN as i64
                || vx > i32::MAX as i64
                || vy < i32::MIN as i64
                || vy > i32::MAX as i64
            {
                return None;
            }
            let x = vx as i32;
            let y = vy as i32;
            *out_x.get_unchecked_mut(i) = x;
            *out_y.get_unchecked_mut(i) = y;
            if x < gx0 {
                gx0 = x;
            }
            if x > gx1 {
                gx1 = x;
            }
            if y < gy0 {
                gy0 = y;
            }
            if y > gy1 {
                gy1 = y;
            }
            i += 1;
        }
        Some((gx0, gy0, gx1, gy1))
    }
}

struct TierSnapScratch {
    bx: Vec<i32>,
    by: Vec<i32>,
    k: Vec<usize>,
    tx: Vec<i32>,
    ty: Vec<i32>,
}

impl TierSnapScratch {
    fn new() -> Self {
        Self {
            bx: Vec::new(),
            by: Vec::new(),
            k: Vec::new(),
            tx: Vec::new(),
            ty: Vec::new(),
        }
    }
}

thread_local! {
    static TIER_SNAP: RefCell<TierSnapScratch> = RefCell::new(TierSnapScratch::new());
}

#[inline(always)]
fn is_clean_ring_i32(xs: &[i32], ys: &[i32]) -> bool {
    let n = xs.len();
    if n <= 1 {
        return true;
    }
    if n == 2 {
        return !(xs[0] == xs[1] && ys[0] == ys[1]);
    }
    let mut x_prev = xs[n - 1];
    let mut y_prev = ys[n - 1];
    let mut x_prev2 = xs[n - 2];
    let mut y_prev2 = ys[n - 2];
    for i in 0..n {
        let x = unsafe { *xs.get_unchecked(i) };
        let y = unsafe { *ys.get_unchecked(i) };
        if (x == x_prev && y == y_prev) || (x == x_prev2 && y == y_prev2) {
            return false;
        }
        x_prev2 = x_prev;
        y_prev2 = y_prev;
        x_prev = x;
        y_prev = y;
    }
    true
}

fn clean_ring_i32_in_place(
    bx: &mut [i32],
    by: &mut [i32],
    k_buf: &mut Vec<usize>,
    tx: &mut Vec<i32>,
    ty: &mut Vec<i32>,
) -> usize {
    let n = bx.len();
    k_buf.clear();
    if k_buf.capacity() < n {
        k_buf.reserve(n - k_buf.capacity());
    }
    for i in 0..n {
        let m = k_buf.len();
        let xi = unsafe { *bx.get_unchecked(i) };
        let yi = unsafe { *by.get_unchecked(i) };
        if m > 0 {
            let p1 = unsafe { *k_buf.get_unchecked(m - 1) };
            if unsafe { *bx.get_unchecked(p1) } == xi && unsafe { *by.get_unchecked(p1) } == yi {
                continue;
            }
            if m >= 2 {
                let p2 = unsafe { *k_buf.get_unchecked(m - 2) };
                if unsafe { *bx.get_unchecked(p2) } == xi && unsafe { *by.get_unchecked(p2) } == yi
                {
                    k_buf.pop();
                    continue;
                }
            }
        }
        k_buf.push(i);
    }
    let mut s = 0usize;
    let mut m = k_buf.len();
    let mut changed = true;
    while changed && m - s >= 2 {
        changed = false;
        let ks = k_buf[s];
        let km1 = k_buf[m - 1];
        if bx[ks] == bx[km1] && by[ks] == by[km1] {
            m -= 1;
            changed = true;
        } else if m - s >= 3 && bx[k_buf[m - 2]] == bx[ks] && by[k_buf[m - 2]] == by[ks] {
            m -= 1;
            changed = true;
        } else if m - s >= 3 && bx[km1] == bx[k_buf[s + 1]] && by[km1] == by[k_buf[s + 1]] {
            s += 1;
            changed = true;
        }
    }
    let out_n = m - s;
    tx.clear();
    ty.clear();
    for &idx in &k_buf[s..m] {
        tx.push(unsafe { *bx.get_unchecked(idx) });
        ty.push(unsafe { *by.get_unchecked(idx) });
    }
    bx[..out_n].copy_from_slice(&tx[..out_n]);
    by[..out_n].copy_from_slice(&ty[..out_n]);
    out_n
}

#[inline(always)]
fn bounds_i32(xs: &[i32], ys: &[i32]) -> (i32, i32, i32, i32) {
    let mut x0 = i32::MAX;
    let mut y0 = i32::MAX;
    let mut x1 = i32::MIN;
    let mut y1 = i32::MIN;
    for i in 0..xs.len() {
        let x = unsafe { *xs.get_unchecked(i) };
        let y = unsafe { *ys.get_unchecked(i) };
        if x < x0 {
            x0 = x;
        }
        if x > x1 {
            x1 = x;
        }
        if y < y0 {
            y0 = y;
        }
        if y > y1 {
            y1 = y;
        }
    }
    (x0, y0, x1, y1)
}

/// Fused Tier-3 single-part grid projection + cleaning + area/cell/self-intersect check.
/// Returns 0 if not handled (caller falls back to general `transform_full`), or
/// `(n << 3) | ((clean as isize) << 2) | ((undecided as isize) << 1) | 1` with cleaned
/// tagged grid coordinates written to `out_x_tagged[0..n]` and `out_y_tagged[0..n]`.
#[inline(always)]
unsafe fn tier_snap_single_i32_impl<const TO_I32: bool>(
    lons: *const i32,
    lats: *const i32,
    nv_in: usize,
    origin_x: f64,
    origin_y: f64,
    quantum: f64,
    flags: u32,
    cx: i64,
    cy: i64,
    gcell: i64,
    out_x_tagged: *mut isize,
    out_y_tagged: *mut isize,
    out_x_i32: *mut i32,
    out_y_i32: *mut i32,
) -> isize {
    unsafe {
        if nv_in == 0 {
            return 0;
        }
        let closed = (flags & 1) != 0;
        let fill = (flags & 2) != 0;
        let check_cell = (flags & 4) != 0;
        let lons_s = std::slice::from_raw_parts(lons, nv_in);
        let lats_s = std::slice::from_raw_parts(lats, nv_in);
        let tbl = merc_table();

        TIER_SNAP.with(|cell| {
            let mut st = cell.borrow_mut();
            if st.bx.len() < nv_in {
                st.bx.resize(nv_in, 0);
                st.by.resize(nv_in, 0);
            }
            let TierSnapScratch { bx, by, k, tx, ty } = &mut *st;
            let bx_s = &mut bx[..nv_in];
            let by_s = &mut by[..nv_in];

            let bbox_opt = {
                #[cfg(target_arch = "x86_64")]
                {
                    if nv_in >= 4 && std::is_x86_feature_detected!("avx2") {
                        project_grid_i32_avx2(
                            lons_s, lats_s, bx_s, by_s, origin_x, origin_y, quantum, tbl,
                        )
                    } else {
                        let mut x0 = i32::MAX;
                        let mut y0 = i32::MAX;
                        let mut x1 = i32::MIN;
                        let mut y1 = i32::MIN;
                        let mut ok = true;
                        for i in 0..nv_in {
                            let vx = fast_x_rounded_scalar(
                                *lons_s.get_unchecked(i) as i64,
                                origin_x,
                                quantum,
                            );
                            let vy = fast_y_rounded_scalar(
                                *lats_s.get_unchecked(i) as i64,
                                origin_y,
                                quantum,
                                tbl,
                            );
                            if vx < i32::MIN as i64
                                || vx > i32::MAX as i64
                                || vy < i32::MIN as i64
                                || vy > i32::MAX as i64
                            {
                                ok = false;
                                break;
                            }
                            let x = vx as i32;
                            let y = vy as i32;
                            *bx_s.get_unchecked_mut(i) = x;
                            *by_s.get_unchecked_mut(i) = y;
                            if x < x0 {
                                x0 = x;
                            }
                            if x > x1 {
                                x1 = x;
                            }
                            if y < y0 {
                                y0 = y;
                            }
                            if y > y1 {
                                y1 = y;
                            }
                        }
                        if ok {
                            Some((x0, y0, x1, y1))
                        } else {
                            None
                        }
                    }
                }
                #[cfg(not(target_arch = "x86_64"))]
                {
                    let mut x0 = i32::MAX;
                    let mut y0 = i32::MAX;
                    let mut x1 = i32::MIN;
                    let mut y1 = i32::MIN;
                    let mut ok = true;
                    for i in 0..nv_in {
                        let vx = fast_x_rounded_scalar(
                            *lons_s.get_unchecked(i) as i64,
                            origin_x,
                            quantum,
                        );
                        let vy = fast_y_rounded_scalar(
                            *lats_s.get_unchecked(i) as i64,
                            origin_y,
                            quantum,
                            tbl,
                        );
                        if vx < i32::MIN as i64
                            || vx > i32::MAX as i64
                            || vy < i32::MIN as i64
                            || vy > i32::MAX as i64
                        {
                            ok = false;
                            break;
                        }
                        let x = vx as i32;
                        let y = vy as i32;
                        *bx_s.get_unchecked_mut(i) = x;
                        *by_s.get_unchecked_mut(i) = y;
                        if x < x0 {
                            x0 = x;
                        }
                        if x > x1 {
                            x1 = x;
                        }
                        if y < y0 {
                            y0 = y;
                        }
                        if y > y1 {
                            y1 = y;
                        }
                    }
                    if ok {
                        Some((x0, y0, x1, y1))
                    } else {
                        None
                    }
                }
            };

            let (gx0, gy0, gx1, gy1) = match bbox_opt {
                Some(b) => b,
                None => return 0,
            };

            if !closed {
                // Clean consecutive duplicates in place
                let mut w = 1usize;
                for i in 1..nv_in {
                    let x = *bx_s.get_unchecked(i);
                    let y = *by_s.get_unchecked(i);
                    if x != *bx_s.get_unchecked(w - 1) || y != *by_s.get_unchecked(w - 1) {
                        *bx_s.get_unchecked_mut(w) = x;
                        *by_s.get_unchecked_mut(w) = y;
                        w += 1;
                    }
                }
                if w < 2 {
                    return 0;
                }
                let clean = w == nv_in;
                let (bx0, by0, bx1, by1) = if clean {
                    (gx0, gy0, gx1, gy1)
                } else {
                    bounds_i32(&bx_s[..w], &by_s[..w])
                };
                if check_cell
                    && ((bx0 as i64 - cx).div_euclid(gcell) != (bx1 as i64 - cx).div_euclid(gcell)
                        || (by0 as i64 - cy).div_euclid(gcell)
                            != (by1 as i64 - cy).div_euclid(gcell))
                {
                    return 0;
                }
                if TO_I32 {
                    std::ptr::copy_nonoverlapping(bx_s.as_ptr(), out_x_i32, w);
                    std::ptr::copy_nonoverlapping(by_s.as_ptr(), out_y_i32, w);
                } else {
                    for i in 0..w {
                        *out_x_tagged.add(i) = ((*bx_s.get_unchecked(i) as isize) << 1) | 1;
                        *out_y_tagged.add(i) = ((*by_s.get_unchecked(i) as isize) << 1) | 1;
                    }
                }
                ((w as isize) << 3) | ((clean as isize) << 2) | 1
            } else {
                let clean = is_clean_ring_i32(bx_s, by_s);
                let (n, bx0, by0, bx1, by1) = if clean {
                    (nv_in, gx0, gy0, gx1, gy1)
                } else {
                    let n = clean_ring_i32_in_place(bx_s, by_s, k, tx, ty);
                    if n < 3 {
                        return 0;
                    }
                    let (x0, y0, x1, y1) = bounds_i32(&bx_s[..n], &by_s[..n]);
                    (n, x0, y0, x1, y1)
                };
                if n < 3 {
                    return 0;
                }
                // Exact shoelace area2 != 0
                let mut area2: i128 = 0;
                let mut px = *bx_s.get_unchecked(n - 1) as i128;
                let mut py = *by_s.get_unchecked(n - 1) as i128;
                for i in 0..n {
                    let x = *bx_s.get_unchecked(i) as i128;
                    let y = *by_s.get_unchecked(i) as i128;
                    area2 += px * y - x * py;
                    px = x;
                    py = y;
                }
                if area2 == 0 {
                    return 0;
                }
                if check_cell
                    && ((bx0 as i64 - cx).div_euclid(gcell) != (bx1 as i64 - cx).div_euclid(gcell)
                        || (by0 as i64 - cy).div_euclid(gcell)
                            != (by1 as i64 - cy).div_euclid(gcell))
                {
                    return 0;
                }
                let undecided = if !fill || n == 3 {
                    false
                } else {
                    let r = check_clean_ring_i32_fast(&bx_s[..n], &by_s[..n], bx0, by0, bx1, by1);
                    if r == 1 {
                        return 0;
                    }
                    r != 0
                };
                if TO_I32 {
                    std::ptr::copy_nonoverlapping(bx_s.as_ptr(), out_x_i32, n);
                    std::ptr::copy_nonoverlapping(by_s.as_ptr(), out_y_i32, n);
                } else {
                    for i in 0..n {
                        *out_x_tagged.add(i) = ((*bx_s.get_unchecked(i) as isize) << 1) | 1;
                        *out_y_tagged.add(i) = ((*by_s.get_unchecked(i) as isize) << 1) | 1;
                    }
                }
                ((n as isize) << 3) | ((clean as isize) << 2) | ((undecided as isize) << 1) | 1
            }
        })
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_tier_snap_single_i32(
    lons: *const i32,
    lats: *const i32,
    nv_in: usize,
    origin_x: f64,
    origin_y: f64,
    quantum: f64,
    flags: u32,
    cx: i64,
    cy: i64,
    gcell: i64,
    out_x_tagged: *mut isize,
    out_y_tagged: *mut isize,
) -> isize {
    unsafe {
        tier_snap_single_i32_impl::<false>(
            lons,
            lats,
            nv_in,
            origin_x,
            origin_y,
            quantum,
            flags,
            cx,
            cy,
            gcell,
            out_x_tagged,
            out_y_tagged,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
        )
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_tier_snap_single_i32_to_i32(
    lons: *const i32,
    lats: *const i32,
    nv_in: usize,
    origin_x: f64,
    origin_y: f64,
    quantum: f64,
    flags: u32,
    cx: i64,
    cy: i64,
    gcell: i64,
    out_x_i32: *mut i32,
    out_y_i32: *mut i32,
) -> isize {
    unsafe {
        tier_snap_single_i32_impl::<true>(
            lons,
            lats,
            nv_in,
            origin_x,
            origin_y,
            quantum,
            flags,
            cx,
            cy,
            gcell,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            out_x_i32,
            out_y_i32,
        )
    }
}

/// Batch project OCaml tagged `ys` -> tagged `py` (`proj_y`, origin=0, scale=unit_m).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_project_y_tagged(
    ys_tagged: *const isize,
    py_tagged: *mut isize,
    n: usize,
) {
    let tbl = merc_table();
    unsafe {
        #[cfg(target_arch = "x86_64")]
        if n >= 4 && std::is_x86_feature_detected!("avx2") {
            project_y_tagged_avx2(ys_tagged, py_tagged, n, tbl);
            return;
        }
        for i in 0..n {
            let lat = (*ys_tagged.add(i)) >> 1;
            let y = fast_y_rounded_scalar(lat as i64, 0.0, MERC_UNIT_M, tbl);
            *py_tagged.add(i) = ((y as isize) << 1) | 1;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn project_y_tagged_avx2(
    ys_tagged: *const isize,
    py_tagged: *mut isize,
    n: usize,
    tbl: &[f64; MERC_BINS * MERC_STRIDE],
) {
    use std::arch::x86_64::*;
    unsafe {
        let v_scale = _mm256_set1_pd(MERC_UNIT_M);
        let v_half = _mm256_set1_pd(0.5);
        let v_nhalf = _mm256_set1_pd(-0.5);
        let v_one = _mm256_set1_pd(1.0);
        let v_none = _mm256_set1_pd(-1.0);
        let v_zero = _mm256_setzero_pd();
        let v_abs_mask = _mm256_castsi256_pd(_mm256_set1_epi64x(0x7fff_ffff_ffff_ffffu64 as i64));
        let v_sign_bit = _mm256_set1_pd(-0.0);
        let v_1e9 = _mm256_set1_pd(1e-9);
        let v_lim = _mm256_set1_pd(2_000_000_000.0);

        let mut i = 0usize;
        while i + 4 <= n {
            let l0 = ((*ys_tagged.add(i)) >> 1) as i64;
            let l1 = ((*ys_tagged.add(i + 1)) >> 1) as i64;
            let l2 = ((*ys_tagged.add(i + 2)) >> 1) as i64;
            let l3 = ((*ys_tagged.add(i + 3)) >> 1) as i64;
            let a0 = l0.abs();
            let a1 = l1.abs();
            let a2 = l2.abs();
            let a3 = l3.abs();
            let b0 = (a0 >> 19) as usize;
            let b1 = (a1 >> 19) as usize;
            let b2 = (a2 >> 19) as usize;
            let b3 = (a3 >> 19) as usize;
            if b0 < MERC_BINS && b1 < MERC_BINS && b2 < MERC_BINS && b3 < MERC_BINS {
                let (c0, c1, c2, c3, err, dl) = if b0 == b1 && b1 == b2 && b2 == b3 {
                    let off = b0 * MERC_STRIDE;
                    let center = ((b0 as i64) << 19) + 262_144;
                    let dl = _mm256_set_pd(
                        (a3 - center) as f64,
                        (a2 - center) as f64,
                        (a1 - center) as f64,
                        (a0 - center) as f64,
                    );
                    (
                        _mm256_set1_pd(*tbl.get_unchecked(off)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 1)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 2)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 3)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 4)),
                        dl,
                    )
                } else {
                    let o0 = b0 * MERC_STRIDE;
                    let o1 = b1 * MERC_STRIDE;
                    let o2 = b2 * MERC_STRIDE;
                    let o3 = b3 * MERC_STRIDE;
                    let dl = _mm256_set_pd(
                        (a3 - (((b3 as i64) << 19) + 262_144)) as f64,
                        (a2 - (((b2 as i64) << 19) + 262_144)) as f64,
                        (a1 - (((b1 as i64) << 19) + 262_144)) as f64,
                        (a0 - (((b0 as i64) << 19) + 262_144)) as f64,
                    );
                    (
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3),
                            *tbl.get_unchecked(o2),
                            *tbl.get_unchecked(o1),
                            *tbl.get_unchecked(o0),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 1),
                            *tbl.get_unchecked(o2 + 1),
                            *tbl.get_unchecked(o1 + 1),
                            *tbl.get_unchecked(o0 + 1),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 2),
                            *tbl.get_unchecked(o2 + 2),
                            *tbl.get_unchecked(o1 + 2),
                            *tbl.get_unchecked(o0 + 2),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 3),
                            *tbl.get_unchecked(o2 + 3),
                            *tbl.get_unchecked(o1 + 3),
                            *tbl.get_unchecked(o0 + 3),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 4),
                            *tbl.get_unchecked(o2 + 4),
                            *tbl.get_unchecked(o1 + 4),
                            *tbl.get_unchecked(o0 + 4),
                        ),
                        dl,
                    )
                };
                let y0 = _mm256_add_pd(
                    c0,
                    _mm256_mul_pd(
                        dl,
                        _mm256_add_pd(
                            c1,
                            _mm256_mul_pd(dl, _mm256_add_pd(c2, _mm256_mul_pd(dl, c3))),
                        ),
                    ),
                );
                let lat_d = _mm256_set_pd(l3 as f64, l2 as f64, l1 as f64, l0 as f64);
                let y = _mm256_xor_pd(y0, _mm256_and_pd(lat_d, v_sign_bit));
                let uy = _mm256_div_pd(y, v_scale);
                let t = _mm256_round_pd(uy, _MM_FROUND_TO_ZERO | _MM_FROUND_NO_EXC);
                let d = _mm256_sub_pd(uy, t);
                let ad = _mm256_and_pd(d, v_abs_mask);
                let ge_h = _mm256_cmp_pd(ad, v_half, _CMP_GE_OQ);
                let dist = _mm256_blendv_pd(ad, _mm256_sub_pd(v_one, ad), ge_h);
                let eps = _mm256_add_pd(_mm256_div_pd(err, v_scale), v_1e9);
                let safe = _mm256_cmp_pd(dist, _mm256_sub_pd(v_half, eps), _CMP_LE_OQ);
                let in_range = _mm256_cmp_pd(_mm256_and_pd(uy, v_abs_mask), v_lim, _CMP_LT_OQ);
                if _mm256_movemask_pd(_mm256_and_pd(safe, in_range)) == 0xF {
                    let ge = _mm256_cmp_pd(d, v_half, _CMP_GE_OQ);
                    let le = _mm256_cmp_pd(d, v_nhalf, _CMP_LE_OQ);
                    let adj = _mm256_add_pd(
                        _mm256_blendv_pd(v_zero, v_one, ge),
                        _mm256_blendv_pd(v_zero, v_none, le),
                    );
                    let r4 = _mm256_cvttpd_epi32(_mm256_add_pd(t, adj));
                    let mut out4 = [0i32; 4];
                    _mm_storeu_si128(out4.as_mut_ptr() as *mut __m128i, r4);
                    *py_tagged.add(i) = ((out4[0] as isize) << 1) | 1;
                    *py_tagged.add(i + 1) = ((out4[1] as isize) << 1) | 1;
                    *py_tagged.add(i + 2) = ((out4[2] as isize) << 1) | 1;
                    *py_tagged.add(i + 3) = ((out4[3] as isize) << 1) | 1;
                    i += 4;
                    continue;
                }
            }
            *py_tagged.add(i) =
                ((fast_y_rounded_scalar(l0, 0.0, MERC_UNIT_M, tbl) as isize) << 1) | 1;
            *py_tagged.add(i + 1) =
                ((fast_y_rounded_scalar(l1, 0.0, MERC_UNIT_M, tbl) as isize) << 1) | 1;
            *py_tagged.add(i + 2) =
                ((fast_y_rounded_scalar(l2, 0.0, MERC_UNIT_M, tbl) as isize) << 1) | 1;
            *py_tagged.add(i + 3) =
                ((fast_y_rounded_scalar(l3, 0.0, MERC_UNIT_M, tbl) as isize) << 1) | 1;
            i += 4;
        }
        while i < n {
            let lat = ((*ys_tagged.add(i)) >> 1) as i64;
            *py_tagged.add(i) =
                ((fast_y_rounded_scalar(lat, 0.0, MERC_UNIT_M, tbl) as isize) << 1) | 1;
            i += 1;
        }
    }
}

const UNPROJ_BINS: usize = 1720;
const UNPROJ_SHIFT: usize = 20; // bin width = 2^20 = 1_048_576, half-bin = 524_288
const UNPROJ_HALF_BIN: i64 = 1 << (UNPROJ_SHIFT - 1);

#[inline(always)]
fn unproj_y_exact_f64(y: i64) -> f64 {
    let ym = (y as f64) * MERC_UNIT_M;
    let lat = ((2.0 * (ym / MERC_RADIUS).exp().atan()) - std::f64::consts::FRAC_PI_2) / MERC_DEG;
    lat * 1e7
}

fn unproj_merc_table() -> &'static [f64; UNPROJ_BINS * MERC_STRIDE] {
    static TABLE: std::sync::OnceLock<Box<[f64; UNPROJ_BINS * MERC_STRIDE]>> =
        std::sync::OnceLock::new();
    TABLE.get_or_init(|| {
        let mut t = vec![0.0f64; UNPROJ_BINS * MERC_STRIDE].into_boxed_slice();
        let s = MERC_UNIT_M / MERC_RADIUS;
        let h = UNPROJ_HALF_BIN as f64;
        // |gd^(4)(u)| <= 5 everywhere, so |R4| <= (5/24) * s^3 * h^4 in 1e-7 deg units.
        let err = ((5.0 / 24.0) * s * s * s * h * h * h * h * 2.0) + 1e-6;
        for b in 0..UNPROJ_BINS {
            let y_c = ((b as i64) << UNPROJ_SHIFT) + UNPROJ_HALF_BIN;
            let u = (y_c as f64) * s;
            let sech = 1.0 / u.cosh();
            let tanh = u.tanh();
            let c0 = unproj_y_exact_f64(y_c);
            let c1 = sech;
            let c2 = -0.5 * sech * tanh * s;
            let c3 = (1.0 / 6.0) * sech * (2.0 * tanh * tanh - 1.0) * s * s;
            let off = b * MERC_STRIDE;
            t[off] = c0;
            t[off + 1] = c1;
            t[off + 2] = c2;
            t[off + 3] = c3;
            t[off + 4] = err;
        }
        t.try_into().unwrap()
    })
}

#[inline(always)]
fn fast_unproj_y_scalar(y: i64, tbl: &[f64; UNPROJ_BINS * MERC_STRIDE]) -> i64 {
    let neg = y < 0;
    let ay = if neg { -y } else { y };
    let bin = (ay >> UNPROJ_SHIFT) as usize;
    if ay >= 0 && bin < UNPROJ_BINS {
        let off = bin * MERC_STRIDE;
        let dy = (ay - (((bin as i64) << UNPROJ_SHIFT) + UNPROJ_HALF_BIN)) as f64;
        let v0 = unsafe {
            *tbl.get_unchecked(off)
                + dy * (*tbl.get_unchecked(off + 1)
                    + dy * (*tbl.get_unchecked(off + 2) + dy * *tbl.get_unchecked(off + 3)))
        };
        let u = if neg { -v0 } else { v0 };
        let t = u as i64;
        let d = u - (t as f64);
        let ad = d.abs();
        let dist = if ad >= 0.5 { 1.0 - ad } else { ad };
        let eps = unsafe { *tbl.get_unchecked(off + 4) } + 1e-9;
        if dist <= 0.5 - eps {
            return if d >= 0.5 {
                t + 1
            } else if d <= -0.5 {
                t - 1
            } else {
                t
            };
        }
    }
    round_to_i64(unproj_y_exact_f64(y))
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn unproj_y_4_avx2(
    y0: i64,
    y1: i64,
    y2: i64,
    y3: i64,
    tbl: &[f64; UNPROJ_BINS * MERC_STRIDE],
) -> [i64; 4] {
    use std::arch::x86_64::*;
    let a0 = y0.abs();
    let a1 = y1.abs();
    let a2 = y2.abs();
    let a3 = y3.abs();
    let b0 = (a0 >> UNPROJ_SHIFT) as usize;
    let b1 = (a1 >> UNPROJ_SHIFT) as usize;
    let b2 = (a2 >> UNPROJ_SHIFT) as usize;
    let b3 = (a3 >> UNPROJ_SHIFT) as usize;
    if b0 < UNPROJ_BINS && b1 < UNPROJ_BINS && b2 < UNPROJ_BINS && b3 < UNPROJ_BINS {
        unsafe {
            let v_half = _mm256_set1_pd(0.5);
            let v_nhalf = _mm256_set1_pd(-0.5);
            let v_one = _mm256_set1_pd(1.0);
            let v_none = _mm256_set1_pd(-1.0);
            let v_zero = _mm256_setzero_pd();
            let v_abs_mask =
                _mm256_castsi256_pd(_mm256_set1_epi64x(0x7fff_ffff_ffff_ffffu64 as i64));
            let v_sign_bit = _mm256_set1_pd(-0.0);
            let v_1e9 = _mm256_set1_pd(1e-9);
            let v_lim = _mm256_set1_pd(2_000_000_000.0);

            let (c0, c1, c2, c3, err, dy) = if b0 == b1 && b1 == b2 && b2 == b3 {
                let off = b0 * MERC_STRIDE;
                let center = ((b0 as i64) << UNPROJ_SHIFT) + UNPROJ_HALF_BIN;
                let dy = _mm256_set_pd(
                    (a3 - center) as f64,
                    (a2 - center) as f64,
                    (a1 - center) as f64,
                    (a0 - center) as f64,
                );
                (
                    _mm256_set1_pd(*tbl.get_unchecked(off)),
                    _mm256_set1_pd(*tbl.get_unchecked(off + 1)),
                    _mm256_set1_pd(*tbl.get_unchecked(off + 2)),
                    _mm256_set1_pd(*tbl.get_unchecked(off + 3)),
                    _mm256_set1_pd(*tbl.get_unchecked(off + 4)),
                    dy,
                )
            } else {
                let o0 = b0 * MERC_STRIDE;
                let o1 = b1 * MERC_STRIDE;
                let o2 = b2 * MERC_STRIDE;
                let o3 = b3 * MERC_STRIDE;
                let dy = _mm256_set_pd(
                    (a3 - (((b3 as i64) << UNPROJ_SHIFT) + UNPROJ_HALF_BIN)) as f64,
                    (a2 - (((b2 as i64) << UNPROJ_SHIFT) + UNPROJ_HALF_BIN)) as f64,
                    (a1 - (((b1 as i64) << UNPROJ_SHIFT) + UNPROJ_HALF_BIN)) as f64,
                    (a0 - (((b0 as i64) << UNPROJ_SHIFT) + UNPROJ_HALF_BIN)) as f64,
                );
                (
                    _mm256_set_pd(
                        *tbl.get_unchecked(o3),
                        *tbl.get_unchecked(o2),
                        *tbl.get_unchecked(o1),
                        *tbl.get_unchecked(o0),
                    ),
                    _mm256_set_pd(
                        *tbl.get_unchecked(o3 + 1),
                        *tbl.get_unchecked(o2 + 1),
                        *tbl.get_unchecked(o1 + 1),
                        *tbl.get_unchecked(o0 + 1),
                    ),
                    _mm256_set_pd(
                        *tbl.get_unchecked(o3 + 2),
                        *tbl.get_unchecked(o2 + 2),
                        *tbl.get_unchecked(o1 + 2),
                        *tbl.get_unchecked(o0 + 2),
                    ),
                    _mm256_set_pd(
                        *tbl.get_unchecked(o3 + 3),
                        *tbl.get_unchecked(o2 + 3),
                        *tbl.get_unchecked(o1 + 3),
                        *tbl.get_unchecked(o0 + 3),
                    ),
                    _mm256_set_pd(
                        *tbl.get_unchecked(o3 + 4),
                        *tbl.get_unchecked(o2 + 4),
                        *tbl.get_unchecked(o1 + 4),
                        *tbl.get_unchecked(o0 + 4),
                    ),
                    dy,
                )
            };
            let v0 = _mm256_add_pd(
                c0,
                _mm256_mul_pd(
                    dy,
                    _mm256_add_pd(
                        c1,
                        _mm256_mul_pd(dy, _mm256_add_pd(c2, _mm256_mul_pd(dy, c3))),
                    ),
                ),
            );
            let y_d = _mm256_set_pd(y3 as f64, y2 as f64, y1 as f64, y0 as f64);
            let u = _mm256_xor_pd(v0, _mm256_and_pd(y_d, v_sign_bit));
            let t = _mm256_round_pd(u, _MM_FROUND_TO_ZERO | _MM_FROUND_NO_EXC);
            let d = _mm256_sub_pd(u, t);
            let ad = _mm256_and_pd(d, v_abs_mask);
            let ge_h = _mm256_cmp_pd(ad, v_half, _CMP_GE_OQ);
            let dist = _mm256_blendv_pd(ad, _mm256_sub_pd(v_one, ad), ge_h);
            let eps = _mm256_add_pd(err, v_1e9);
            let safe = _mm256_cmp_pd(dist, _mm256_sub_pd(v_half, eps), _CMP_LE_OQ);
            let in_range = _mm256_cmp_pd(_mm256_and_pd(u, v_abs_mask), v_lim, _CMP_LT_OQ);
            if _mm256_movemask_pd(_mm256_and_pd(safe, in_range)) == 0xF {
                let ge = _mm256_cmp_pd(d, v_half, _CMP_GE_OQ);
                let le = _mm256_cmp_pd(d, v_nhalf, _CMP_LE_OQ);
                let adj = _mm256_add_pd(
                    _mm256_blendv_pd(v_zero, v_one, ge),
                    _mm256_blendv_pd(v_zero, v_none, le),
                );
                let r4 = _mm256_cvttpd_epi32(_mm256_add_pd(t, adj));
                let mut out4 = [0i32; 4];
                _mm_storeu_si128(out4.as_mut_ptr() as *mut __m128i, r4);
                return [
                    out4[0] as i64,
                    out4[1] as i64,
                    out4[2] as i64,
                    out4[3] as i64,
                ];
            }
        }
    }
    [
        fast_unproj_y_scalar(y0, tbl),
        fast_unproj_y_scalar(y1, tbl),
        fast_unproj_y_scalar(y2, tbl),
        fast_unproj_y_scalar(y3, tbl),
    ]
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn unproj_y_tagged_avx2(
    py_tagged: *const isize,
    out_tagged: *mut isize,
    n: usize,
    tbl: &[f64; UNPROJ_BINS * MERC_STRIDE],
) {
    let mut i = 0usize;
    while i + 4 <= n {
        let r = unsafe {
            unproj_y_4_avx2(
                ((*py_tagged.add(i)) >> 1) as i64,
                ((*py_tagged.add(i + 1)) >> 1) as i64,
                ((*py_tagged.add(i + 2)) >> 1) as i64,
                ((*py_tagged.add(i + 3)) >> 1) as i64,
                tbl,
            )
        };
        unsafe {
            *out_tagged.add(i) = ((r[0] as isize) << 1) | 1;
            *out_tagged.add(i + 1) = ((r[1] as isize) << 1) | 1;
            *out_tagged.add(i + 2) = ((r[2] as isize) << 1) | 1;
            *out_tagged.add(i + 3) = ((r[3] as isize) << 1) | 1;
        }
        i += 4;
    }
    while i < n {
        let y = (unsafe { *py_tagged.add(i) } >> 1) as i64;
        unsafe { *out_tagged.add(i) = ((fast_unproj_y_scalar(y, tbl) as isize) << 1) | 1 };
        i += 1;
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn emit_ring_unproj_tagged_avx2(
    xs_tagged: *const isize,
    py_tagged: *const isize,
    idx_tagged: *const isize,
    rx_tagged: *mut isize,
    ry_tagged: *mut isize,
    n: usize,
    tbl: &[f64; UNPROJ_BINS * MERC_STRIDE],
) {
    let mut i = 0usize;
    while i + 4 <= n {
        unsafe {
            let v0 = ((*idx_tagged.add(i)) >> 1) as usize;
            let v1 = ((*idx_tagged.add(i + 1)) >> 1) as usize;
            let v2 = ((*idx_tagged.add(i + 2)) >> 1) as usize;
            let v3 = ((*idx_tagged.add(i + 3)) >> 1) as usize;
            *rx_tagged.add(i) = *xs_tagged.add(v0);
            *rx_tagged.add(i + 1) = *xs_tagged.add(v1);
            *rx_tagged.add(i + 2) = *xs_tagged.add(v2);
            *rx_tagged.add(i + 3) = *xs_tagged.add(v3);
            let r = unproj_y_4_avx2(
                ((*py_tagged.add(v0)) >> 1) as i64,
                ((*py_tagged.add(v1)) >> 1) as i64,
                ((*py_tagged.add(v2)) >> 1) as i64,
                ((*py_tagged.add(v3)) >> 1) as i64,
                tbl,
            );
            *ry_tagged.add(i) = ((r[0] as isize) << 1) | 1;
            *ry_tagged.add(i + 1) = ((r[1] as isize) << 1) | 1;
            *ry_tagged.add(i + 2) = ((r[2] as isize) << 1) | 1;
            *ry_tagged.add(i + 3) = ((r[3] as isize) << 1) | 1;
        }
        i += 4;
    }
    while i < n {
        unsafe {
            let v = ((*idx_tagged.add(i)) >> 1) as usize;
            *rx_tagged.add(i) = *xs_tagged.add(v);
            let y = ((*py_tagged.add(v)) >> 1) as i64;
            *ry_tagged.add(i) = ((fast_unproj_y_scalar(y, tbl) as isize) << 1) | 1;
        }
        i += 1;
    }
}

/// Batch unproject OCaml tagged `py` -> tagged `lat` (`unproj_y`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_unproj_y_tagged(
    py_tagged: *const isize,
    out_tagged: *mut isize,
    n: usize,
) {
    let tbl = unproj_merc_table();
    unsafe {
        #[cfg(target_arch = "x86_64")]
        if n >= 4 && std::is_x86_feature_detected!("avx2") {
            unproj_y_tagged_avx2(py_tagged, out_tagged, n, tbl);
            return;
        }
        for i in 0..n {
            let y = ((*py_tagged.add(i)) >> 1) as i64;
            *out_tagged.add(i) = ((fast_unproj_y_scalar(y, tbl) as isize) << 1) | 1;
        }
    }
}

/// Gather `rx[i] = xs[idx[i]]` and `ry[i] = unproj_y(py[idx[i]])` for OCaml tagged arrays.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_emit_ring_unproj_tagged(
    xs_tagged: *const isize,
    py_tagged: *const isize,
    idx_tagged: *const isize,
    rx_tagged: *mut isize,
    ry_tagged: *mut isize,
    n: usize,
) {
    let tbl = unproj_merc_table();
    unsafe {
        #[cfg(target_arch = "x86_64")]
        if n >= 4 && std::is_x86_feature_detected!("avx2") {
            emit_ring_unproj_tagged_avx2(
                xs_tagged, py_tagged, idx_tagged, rx_tagged, ry_tagged, n, tbl,
            );
            return;
        }
        for i in 0..n {
            let v = ((*idx_tagged.add(i)) >> 1) as usize;
            *rx_tagged.add(i) = *xs_tagged.add(v);
            let y = ((*py_tagged.add(v)) >> 1) as i64;
            *ry_tagged.add(i) = ((fast_unproj_y_scalar(y, tbl) as isize) << 1) | 1;
        }
    }
}

/// Batch project OCaml tagged `(xs, ys)` -> tagged grid `(gx, gy)`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_project_grid_tagged(
    xs_tagged: *const isize,
    ys_tagged: *const isize,
    gx_tagged: *mut isize,
    gy_tagged: *mut isize,
    n: usize,
    origin_x: f64,
    origin_y: f64,
    quantum: f64,
) {
    let tbl = merc_table();
    unsafe {
        #[cfg(target_arch = "x86_64")]
        if n >= 4 && std::is_x86_feature_detected!("avx2") {
            project_grid_tagged_avx2(
                xs_tagged, ys_tagged, gx_tagged, gy_tagged, n, origin_x, origin_y, quantum, tbl,
            );
            return;
        }
        for i in 0..n {
            let lon = ((*xs_tagged.add(i)) >> 1) as i64;
            let lat = ((*ys_tagged.add(i)) >> 1) as i64;
            *gx_tagged.add(i) = ((fast_x_rounded_scalar(lon, origin_x, quantum) as isize) << 1) | 1;
            *gy_tagged.add(i) =
                ((fast_y_rounded_scalar(lat, origin_y, quantum, tbl) as isize) << 1) | 1;
        }
    }
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
unsafe fn project_grid_tagged_avx2(
    xs_tagged: *const isize,
    ys_tagged: *const isize,
    gx_tagged: *mut isize,
    gy_tagged: *mut isize,
    n: usize,
    origin_x: f64,
    origin_y: f64,
    quantum: f64,
    tbl: &[f64; MERC_BINS * MERC_STRIDE],
) {
    use std::arch::x86_64::*;
    unsafe {
        let v_1e7 = _mm256_set1_pd(1e-7);
        let v_rad = _mm256_set1_pd(MERC_RADIUS);
        let v_deg = _mm256_set1_pd(MERC_DEG);
        let v_ox = _mm256_set1_pd(origin_x);
        let v_oy = _mm256_set1_pd(origin_y);
        let v_q = _mm256_set1_pd(quantum);
        let v_half = _mm256_set1_pd(0.5);
        let v_nhalf = _mm256_set1_pd(-0.5);
        let v_one = _mm256_set1_pd(1.0);
        let v_none = _mm256_set1_pd(-1.0);
        let v_zero = _mm256_setzero_pd();
        let v_abs_mask = _mm256_castsi256_pd(_mm256_set1_epi64x(0x7fff_ffff_ffff_ffffu64 as i64));
        let v_sign_bit = _mm256_set1_pd(-0.0);
        let v_1e9 = _mm256_set1_pd(1e-9);
        let v_lim = _mm256_set1_pd(2_000_000_000.0);

        let mut i = 0usize;
        while i + 4 <= n {
            let x0 = ((*xs_tagged.add(i)) >> 1) as i64;
            let x1 = ((*xs_tagged.add(i + 1)) >> 1) as i64;
            let x2 = ((*xs_tagged.add(i + 2)) >> 1) as i64;
            let x3 = ((*xs_tagged.add(i + 3)) >> 1) as i64;
            let lon_d = _mm256_set_pd(x3 as f64, x2 as f64, x1 as f64, x0 as f64);
            let x_m = _mm256_mul_pd(_mm256_mul_pd(v_rad, _mm256_mul_pd(lon_d, v_1e7)), v_deg);
            let ux = _mm256_div_pd(_mm256_sub_pd(x_m, v_ox), v_q);
            if _mm256_movemask_pd(_mm256_cmp_pd(
                _mm256_and_pd(ux, v_abs_mask),
                v_lim,
                _CMP_LT_OQ,
            )) == 0xF
            {
                let rx4 = round_pd_to_i32_exact(ux);
                let mut out4 = [0i32; 4];
                _mm_storeu_si128(out4.as_mut_ptr() as *mut __m128i, rx4);
                *gx_tagged.add(i) = ((out4[0] as isize) << 1) | 1;
                *gx_tagged.add(i + 1) = ((out4[1] as isize) << 1) | 1;
                *gx_tagged.add(i + 2) = ((out4[2] as isize) << 1) | 1;
                *gx_tagged.add(i + 3) = ((out4[3] as isize) << 1) | 1;
            } else {
                *gx_tagged.add(i) =
                    ((fast_x_rounded_scalar(x0, origin_x, quantum) as isize) << 1) | 1;
                *gx_tagged.add(i + 1) =
                    ((fast_x_rounded_scalar(x1, origin_x, quantum) as isize) << 1) | 1;
                *gx_tagged.add(i + 2) =
                    ((fast_x_rounded_scalar(x2, origin_x, quantum) as isize) << 1) | 1;
                *gx_tagged.add(i + 3) =
                    ((fast_x_rounded_scalar(x3, origin_x, quantum) as isize) << 1) | 1;
            }

            let l0 = ((*ys_tagged.add(i)) >> 1) as i64;
            let l1 = ((*ys_tagged.add(i + 1)) >> 1) as i64;
            let l2 = ((*ys_tagged.add(i + 2)) >> 1) as i64;
            let l3 = ((*ys_tagged.add(i + 3)) >> 1) as i64;
            let a0 = l0.abs();
            let a1 = l1.abs();
            let a2 = l2.abs();
            let a3 = l3.abs();
            let b0 = (a0 >> 19) as usize;
            let b1 = (a1 >> 19) as usize;
            let b2 = (a2 >> 19) as usize;
            let b3 = (a3 >> 19) as usize;
            if b0 < MERC_BINS && b1 < MERC_BINS && b2 < MERC_BINS && b3 < MERC_BINS {
                let (c0, c1, c2, c3, err, dl) = if b0 == b1 && b1 == b2 && b2 == b3 {
                    let off = b0 * MERC_STRIDE;
                    let center = ((b0 as i64) << 19) + 262_144;
                    let dl = _mm256_set_pd(
                        (a3 - center) as f64,
                        (a2 - center) as f64,
                        (a1 - center) as f64,
                        (a0 - center) as f64,
                    );
                    (
                        _mm256_set1_pd(*tbl.get_unchecked(off)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 1)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 2)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 3)),
                        _mm256_set1_pd(*tbl.get_unchecked(off + 4)),
                        dl,
                    )
                } else {
                    let o0 = b0 * MERC_STRIDE;
                    let o1 = b1 * MERC_STRIDE;
                    let o2 = b2 * MERC_STRIDE;
                    let o3 = b3 * MERC_STRIDE;
                    let dl = _mm256_set_pd(
                        (a3 - (((b3 as i64) << 19) + 262_144)) as f64,
                        (a2 - (((b2 as i64) << 19) + 262_144)) as f64,
                        (a1 - (((b1 as i64) << 19) + 262_144)) as f64,
                        (a0 - (((b0 as i64) << 19) + 262_144)) as f64,
                    );
                    (
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3),
                            *tbl.get_unchecked(o2),
                            *tbl.get_unchecked(o1),
                            *tbl.get_unchecked(o0),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 1),
                            *tbl.get_unchecked(o2 + 1),
                            *tbl.get_unchecked(o1 + 1),
                            *tbl.get_unchecked(o0 + 1),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 2),
                            *tbl.get_unchecked(o2 + 2),
                            *tbl.get_unchecked(o1 + 2),
                            *tbl.get_unchecked(o0 + 2),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 3),
                            *tbl.get_unchecked(o2 + 3),
                            *tbl.get_unchecked(o1 + 3),
                            *tbl.get_unchecked(o0 + 3),
                        ),
                        _mm256_set_pd(
                            *tbl.get_unchecked(o3 + 4),
                            *tbl.get_unchecked(o2 + 4),
                            *tbl.get_unchecked(o1 + 4),
                            *tbl.get_unchecked(o0 + 4),
                        ),
                        dl,
                    )
                };
                let y0 = _mm256_add_pd(
                    c0,
                    _mm256_mul_pd(
                        dl,
                        _mm256_add_pd(
                            c1,
                            _mm256_mul_pd(dl, _mm256_add_pd(c2, _mm256_mul_pd(dl, c3))),
                        ),
                    ),
                );
                let lat_d = _mm256_set_pd(l3 as f64, l2 as f64, l1 as f64, l0 as f64);
                let y = _mm256_xor_pd(y0, _mm256_and_pd(lat_d, v_sign_bit));
                let uy = _mm256_div_pd(_mm256_sub_pd(y, v_oy), v_q);
                let t = _mm256_round_pd(uy, _MM_FROUND_TO_ZERO | _MM_FROUND_NO_EXC);
                let d = _mm256_sub_pd(uy, t);
                let ad = _mm256_and_pd(d, v_abs_mask);
                let ge_h = _mm256_cmp_pd(ad, v_half, _CMP_GE_OQ);
                let dist = _mm256_blendv_pd(ad, _mm256_sub_pd(v_one, ad), ge_h);
                let eps = _mm256_add_pd(_mm256_div_pd(err, v_q), v_1e9);
                let safe = _mm256_cmp_pd(dist, _mm256_sub_pd(v_half, eps), _CMP_LE_OQ);
                let in_range = _mm256_cmp_pd(_mm256_and_pd(uy, v_abs_mask), v_lim, _CMP_LT_OQ);
                if _mm256_movemask_pd(_mm256_and_pd(safe, in_range)) == 0xF {
                    let ge = _mm256_cmp_pd(d, v_half, _CMP_GE_OQ);
                    let le = _mm256_cmp_pd(d, v_nhalf, _CMP_LE_OQ);
                    let adj = _mm256_add_pd(
                        _mm256_blendv_pd(v_zero, v_one, ge),
                        _mm256_blendv_pd(v_zero, v_none, le),
                    );
                    let ry4 = _mm256_cvttpd_epi32(_mm256_add_pd(t, adj));
                    let mut out4 = [0i32; 4];
                    _mm_storeu_si128(out4.as_mut_ptr() as *mut __m128i, ry4);
                    *gy_tagged.add(i) = ((out4[0] as isize) << 1) | 1;
                    *gy_tagged.add(i + 1) = ((out4[1] as isize) << 1) | 1;
                    *gy_tagged.add(i + 2) = ((out4[2] as isize) << 1) | 1;
                    *gy_tagged.add(i + 3) = ((out4[3] as isize) << 1) | 1;
                    i += 4;
                    continue;
                }
            }
            *gy_tagged.add(i) =
                ((fast_y_rounded_scalar(l0, origin_y, quantum, tbl) as isize) << 1) | 1;
            *gy_tagged.add(i + 1) =
                ((fast_y_rounded_scalar(l1, origin_y, quantum, tbl) as isize) << 1) | 1;
            *gy_tagged.add(i + 2) =
                ((fast_y_rounded_scalar(l2, origin_y, quantum, tbl) as isize) << 1) | 1;
            *gy_tagged.add(i + 3) =
                ((fast_y_rounded_scalar(l3, origin_y, quantum, tbl) as isize) << 1) | 1;
            i += 4;
        }
        while i < n {
            let lon = ((*xs_tagged.add(i)) >> 1) as i64;
            let lat = ((*ys_tagged.add(i)) >> 1) as i64;
            *gx_tagged.add(i) = ((fast_x_rounded_scalar(lon, origin_x, quantum) as isize) << 1) | 1;
            *gy_tagged.add(i) =
                ((fast_y_rounded_scalar(lat, origin_y, quantum, tbl) as isize) << 1) | 1;
            i += 1;
        }
    }
}

// ---- Fast multi-ring intersection sweep (Topology.rings_meet) ----

#[derive(Clone, Copy)]
struct RingsMeetEdge {
    x0: i64,
    x1: i64,
    y0: i64,
    y1: i64,
    ax: i64,
    ay: i64,
    bx: i64,
    by: i64,
    ring: u32,
    idx: u32,
}

struct RingsMeetState {
    edges: Vec<RingsMeetEdge>,
    active: Vec<usize>,
}

impl RingsMeetState {
    fn new() -> Self {
        Self {
            edges: Vec::new(),
            active: Vec::new(),
        }
    }
}

thread_local! {
    static RINGS_MEET: RefCell<RingsMeetState> = RefCell::new(RingsMeetState::new());
}

#[unsafe(no_mangle)]
pub extern "C" fn osmk_rings_meet_reset(total_edges: usize) {
    RINGS_MEET.with(|cell| {
        let mut st = cell.borrow_mut();
        st.edges.clear();
        let cap = st.edges.capacity();
        if cap < total_edges {
            st.edges.reserve(total_edges - cap);
        }
    });
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_rings_meet_push_tagged(
    ring: u32,
    xs_tagged: *const isize,
    ys_tagged: *const isize,
    m: usize,
) {
    if m == 0 {
        return;
    }
    RINGS_MEET.with(|cell| {
        let mut st = cell.borrow_mut();
        let mut base_idx = st.edges.len() as u32;
        for i in 0..m {
            let j = if i + 1 == m { 0 } else { i + 1 };
            let ax = unsafe { (*xs_tagged.add(i)) >> 1 } as i64;
            let ay = unsafe { (*ys_tagged.add(i)) >> 1 } as i64;
            let bx = unsafe { (*xs_tagged.add(j)) >> 1 } as i64;
            let by = unsafe { (*ys_tagged.add(j)) >> 1 } as i64;
            let (x0, x1) = if ax <= bx { (ax, bx) } else { (bx, ax) };
            let (y0, y1) = if ay <= by { (ay, by) } else { (by, ay) };
            st.edges.push(RingsMeetEdge {
                x0,
                x1,
                y0,
                y1,
                ax,
                ay,
                bx,
                by,
                ring,
                idx: base_idx,
            });
            base_idx += 1;
        }
    });
}

/// Runs the sweep-line test for two distinct rings touching or crossing.
/// Returns: 0 = false (disjoint), 1 = true (meet), -1 = undecided (budget exhausted).
#[unsafe(no_mangle)]
pub extern "C" fn osmk_rings_meet_run() -> i32 {
    RINGS_MEET.with(|cell| {
        let mut st = cell.borrow_mut();
        let RingsMeetState { edges, active } = &mut *st;
        let n = edges.len();
        if n < 2 {
            return 0;
        }
        edges.sort_unstable_by_key(|e| (e.x0, e.idx));
        active.clear();
        let acap = active.capacity();
        if acap < n {
            active.reserve(n - acap);
        }
        let mut budget: i64 = (64 * (n as i64)) + 1024;
        for k in 0..n {
            let ek = unsafe { *edges.get_unchecked(k) };
            let mut w = 0usize;
            let cur_m = active.len();
            for i in 0..cur_m {
                let f = unsafe { *active.get_unchecked(i) };
                let ef = unsafe { *edges.get_unchecked(f) };
                if ef.x1 >= ek.x0 {
                    unsafe { *active.get_unchecked_mut(w) = f };
                    w += 1;
                    if ef.ring != ek.ring && ef.y1 >= ek.y0 && ef.y0 <= ek.y1 {
                        budget -= 1;
                        if budget < 0 {
                            return -1;
                        }
                        if segments_intersect_no_bbox(
                            ef.ax, ef.ay, ef.bx, ef.by, ek.ax, ek.ay, ek.bx, ek.by,
                        ) {
                            return 1;
                        }
                    }
                }
            }
            active.truncate(w);
            active.push(k);
        }
        0
    })
}

// ---- Fast triangulation walk encoder (Tri_codec.try_fast_walk_i32_sub) ----

#[repr(C)]
#[derive(Clone, Copy)]
struct TriHtSlot {
    key: u64,
    val: i32,
    tag: u32,
}

impl TriHtSlot {
    const EMPTY: Self = Self {
        key: 0,
        val: 0,
        tag: 0,
    };
}

struct TriWalkState {
    ht: Vec<TriHtSlot>,
    epoch: u32,
    stack: Vec<u64>,
}

impl TriWalkState {
    fn new() -> Self {
        Self {
            ht: vec![TriHtSlot::EMPTY; 64],
            epoch: 0,
            stack: Vec::with_capacity(64),
        }
    }

    #[inline]
    fn ht_reset(&mut self, min_cap: usize) -> usize {
        if self.ht.len() < min_cap {
            let mut cap = 64usize;
            while cap < min_cap {
                cap <<= 1;
            }
            self.ht.clear();
            self.ht.resize(cap, TriHtSlot::EMPTY);
            self.epoch = 1;
        } else {
            self.epoch = self.epoch.wrapping_add(1);
            if self.epoch == 0 {
                self.ht.fill(TriHtSlot::EMPTY);
                self.epoch = 1;
            }
        }
        self.ht.len() - 1
    }
}

thread_local! {
    static TRI_WALK: RefCell<TriWalkState> = RefCell::new(TriWalkState::new());
}

#[inline(always)]
fn tri_ht_hash(k: u64) -> usize {
    let h = k.wrapping_mul(0x1e37_79b9_7f4a_7c15);
    (h ^ (h >> 32)) as usize
}

/// Fast single-ring triangulation walk encoder directly on `int32` triangle indices.
/// Returns: 1 = forward walk encoded, -1 = reversed walk encoded, 0 = fallback to general.
/// Writes `nt` OCaml-tagged 2-bit masks (0..3) into `masks_tagged[0..nt]`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_tri_fast_walk_i32(
    tris: *const i32,
    nt: usize,
    masks_tagged: *mut isize,
) -> i32 {
    let m = nt + 2;
    if nt < 3 || m > (1usize << 30) {
        return 0;
    }
    let tris_s = unsafe { std::slice::from_raw_parts(tris, nt * 3) };
    let a0 = tris_s[0] as i64;
    let b0 = tris_s[1] as i64;
    let c0 = tris_s[2] as i64;
    let (p0, q0, r0) = if a0 <= b0 && a0 <= c0 {
        (a0, b0, c0)
    } else if b0 <= c0 {
        (b0, c0, a0)
    } else {
        (c0, a0, b0)
    };
    let mi = m as i64;
    let dir = if p0 >= 0 && p0 < q0 && q0 < r0 && r0 < mi {
        1i32
    } else if p0 >= 0 && p0 < r0 && r0 < q0 && q0 < mi {
        -1i32
    } else {
        return 0;
    };
    let rev = dir < 0;
    let m1 = mi - 1;

    if nt <= 8 {
        let mut keys = [0u64; 8];
        let mut vals = [0u32; 8];
        for t in 0..nt {
            let h0 = 3 * t;
            let mut a = unsafe { *tris_s.get_unchecked(h0) } as i64;
            let mut b = unsafe { *tris_s.get_unchecked(h0 + 1) } as i64;
            let mut c = unsafe { *tris_s.get_unchecked(h0 + 2) } as i64;
            if rev {
                a = m1 - a;
                b = m1 - b;
                c = m1 - c;
            }
            let (i, k, j) = if a < b && a < c {
                (a, b, c)
            } else if b < c {
                (b, c, a)
            } else {
                (c, a, b)
            };
            if !(i >= 0 && i < k && k < j && j < mi) {
                return 0;
            }
            keys[t] = ((i as u64) << 32) | (j as u64);
            vals[t] = k as u32;
        }
        let mut stack = [0u64; 16];
        let mut sp = 1usize;
        stack[0] = m1 as u64;
        let mut visited = 0usize;
        while sp > 0 {
            sp -= 1;
            let key = stack[sp];
            let i = key >> 32;
            let j = key & 0xffff_ffff;
            let mut k_opt = u32::MAX;
            for idx in 0..nt {
                if keys[idx] == key {
                    k_opt = vals[idx];
                    break;
                }
            }
            if k_opt == u32::MAX {
                return 0;
            }
            let k = k_opt as u64;
            let left = k > i + 1;
            let right = j > k + 1;
            let mask_val = ((left as isize) | ((right as isize) << 1)) as isize;
            unsafe { *masks_tagged.add(visited) = (mask_val << 1) | 1 };
            visited += 1;
            if right {
                stack[sp] = (k << 32) | j;
                sp += 1;
            }
            if left {
                stack[sp] = (i << 32) | k;
                sp += 1;
            }
        }
        return if visited == nt { dir } else { 0 };
    }

    TRI_WALK.with(|cell| {
        let mut st = cell.borrow_mut();
        let mask = st.ht_reset(2 * nt);
        let epoch = st.epoch;
        let ht = st.ht.as_mut_ptr();
        for t in 0..nt {
            let h0 = 3 * t;
            let mut a = unsafe { *tris_s.get_unchecked(h0) } as i64;
            let mut b = unsafe { *tris_s.get_unchecked(h0 + 1) } as i64;
            let mut c = unsafe { *tris_s.get_unchecked(h0 + 2) } as i64;
            if rev {
                a = m1 - a;
                b = m1 - b;
                c = m1 - c;
            }
            let (i, k, j) = if a < b && a < c {
                (a, b, c)
            } else if b < c {
                (b, c, a)
            } else {
                (c, a, b)
            };
            if !(i >= 0 && i < k && k < j && j < mi) {
                return 0;
            }
            let key = ((i as u64) << 32) | (j as u64);
            let mut slot = tri_ht_hash(key) & mask;
            loop {
                let s = unsafe { &mut *ht.add(slot) };
                if s.tag != epoch {
                    s.tag = epoch;
                    s.key = key;
                    s.val = k as i32;
                    break;
                }
                if s.key == key {
                    return 0;
                }
                slot = (slot + 1) & mask;
            }
        }
        st.stack.clear();
        st.stack.push(m1 as u64);
        let mut visited = 0usize;
        while let Some(key) = st.stack.pop() {
            let i = key >> 32;
            let j = key & 0xffff_ffff;
            let mut slot = tri_ht_hash(key) & mask;
            let k_val = loop {
                let s = unsafe { &*ht.add(slot) };
                if s.tag != epoch {
                    return 0;
                }
                if s.key == key {
                    break s.val as u64;
                }
                slot = (slot + 1) & mask;
            };
            let left = k_val > i + 1;
            let right = j > k_val + 1;
            let mask_val = ((left as isize) | ((right as isize) << 1)) as isize;
            unsafe { *masks_tagged.add(visited) = (mask_val << 1) | 1 };
            visited += 1;
            if right {
                st.stack.push((k_val << 32) | j);
            }
            if left {
                st.stack.push((i << 32) | k_val);
            }
        }
        if visited == nt {
            dir
        } else {
            0
        }
    })
}

// ---- General Tri_codec feature encoder (holes, multi-component, arbitrary walks) ----

struct TriGeneralState {
    tris: Vec<i32>,
    twin: Vec<i32>,
    nxt: Vec<i32>,
    seen: Vec<u8>,
    loop_tmp: Vec<i32>,
    loop_offs: Vec<usize>,
    loop_elems: Vec<i32>,
    pos: Vec<i32>,
    loop_of: Vec<i32>,
    par: Vec<i32>,
    comp: Vec<i32>,
    lpar: Vec<i32>,
    walk_offs: Vec<usize>,
    walk_elems: Vec<i32>,
    by_comp_offs: Vec<usize>,
    by_comp_elems: Vec<i32>,
    comp_map: Vec<usize>,
    comp_count: Vec<usize>,
    ht: Vec<TriHtSlot>,
    epoch: u32,
    stack: Vec<u64>,
}

impl TriGeneralState {
    fn new() -> Self {
        Self {
            tris: Vec::new(),
            twin: Vec::new(),
            nxt: Vec::new(),
            seen: Vec::new(),
            loop_tmp: Vec::new(),
            loop_offs: Vec::new(),
            loop_elems: Vec::new(),
            pos: Vec::new(),
            loop_of: Vec::new(),
            par: Vec::new(),
            comp: Vec::new(),
            lpar: Vec::new(),
            walk_offs: Vec::new(),
            walk_elems: Vec::new(),
            by_comp_offs: Vec::new(),
            by_comp_elems: Vec::new(),
            comp_map: Vec::new(),
            comp_count: Vec::new(),
            ht: Vec::new(),
            epoch: 0,
            stack: Vec::new(),
        }
    }

    fn ht_reset(&mut self, min_size: usize) -> usize {
        let mut sz = 16usize;
        while sz < min_size {
            sz <<= 1;
        }
        if self.ht.len() < sz {
            self.ht.resize(sz, TriHtSlot::EMPTY);
        }
        self.epoch = self.epoch.wrapping_add(1);
        if self.epoch == 0 {
            self.ht.fill(TriHtSlot::EMPTY);
            self.epoch = 1;
        }
        sz - 1
    }
}

thread_local! {
    static TRI_GENERAL: RefCell<TriGeneralState> = RefCell::new(TriGeneralState::new());
}

#[inline(always)]
fn half_next(h: usize) -> usize {
    if h % 3 == 2 {
        h - 2
    } else {
        h + 1
    }
}

#[inline(always)]
fn half_prev(h: usize) -> usize {
    if h % 3 == 0 {
        h + 2
    } else {
        h - 1
    }
}

#[inline(always)]
fn uf_find(par: &mut [i32], mut x: usize) -> usize {
    let mut r = x;
    while par[r] as usize != r {
        r = par[r] as usize;
    }
    while par[x] as usize != r {
        let nx = par[x] as usize;
        par[x] = r as i32;
        x = nx;
    }
    r
}

fn trace_loops(
    n: usize,
    twin: &[i32],
    nxt: &mut Vec<i32>,
    seen: &mut Vec<u8>,
    loop_tmp: &mut Vec<i32>,
    out_offs: &mut Vec<usize>,
    out_elems: &mut Vec<i32>,
) -> bool {
    nxt.clear();
    nxt.resize(n, -1);
    for h in 0..n {
        if unsafe { *twin.get_unchecked(h) } < 0 {
            let mut h1 = half_next(h);
            let mut guard = 0usize;
            while unsafe { *twin.get_unchecked(h1) } >= 0 {
                h1 = half_next(unsafe { *twin.get_unchecked(h1) } as usize);
                guard += 1;
                if guard > n {
                    return false;
                }
            }
            unsafe { *nxt.get_unchecked_mut(h) = h1 as i32 };
        }
    }
    seen.clear();
    seen.resize(n, 0);
    if loop_tmp.len() < n {
        loop_tmp.resize(n, 0);
    }
    out_offs.clear();
    out_elems.clear();
    out_offs.push(0);
    for h in 0..n {
        if unsafe { *nxt.get_unchecked(h) } >= 0 && unsafe { *seen.get_unchecked(h) } == 0 {
            let mut len = 0usize;
            let mut x = h;
            while unsafe { *seen.get_unchecked(x) } == 0 {
                unsafe {
                    *seen.get_unchecked_mut(x) = 1;
                    *loop_tmp.get_unchecked_mut(len) = x as i32;
                }
                len += 1;
                x = unsafe { *nxt.get_unchecked(x) } as usize;
            }
            if x != h {
                return false;
            }
            out_elems.extend_from_slice(&loop_tmp[..len]);
            out_offs.push(out_elems.len());
        }
    }
    true
}

fn build_fans(
    n: usize,
    twin: &[i32],
    offs: &[usize],
    elems: &[i32],
    pos: &mut Vec<i32>,
    loop_of: &mut Vec<i32>,
) -> bool {
    pos.clear();
    pos.resize(n, -1);
    loop_of.clear();
    loop_of.resize(n, -1);
    let nl = offs.len().saturating_sub(1);
    for l in 0..nl {
        let a = offs[l];
        let b = offs[l + 1];
        for (p, &h_i32) in elems[a..b].iter().enumerate() {
            let h = h_i32 as usize;
            unsafe {
                *pos.get_unchecked_mut(h) = p as i32;
                *loop_of.get_unchecked_mut(h) = l as i32;
            }
            let mut x = unsafe { *twin.get_unchecked(half_prev(h)) };
            while x >= 0 {
                let xu = x as usize;
                if unsafe { *pos.get_unchecked(xu) } >= 0 {
                    return false;
                }
                unsafe {
                    *pos.get_unchecked_mut(xu) = p as i32;
                    *loop_of.get_unchecked_mut(xu) = l as i32;
                }
                x = unsafe { *twin.get_unchecked(half_prev(xu)) };
            }
        }
    }
    true
}

#[inline]
fn rotation_of_loop(tris: &[i32], lp: &[i32]) -> usize {
    let m = lp.len();
    for i in 0..m {
        let prev_i = if i == 0 { m - 1 } else { i - 1 };
        let d = tris[lp[i] as usize] - tris[lp[prev_i] as usize];
        if d != 1 && d != -1 {
            return i;
        }
    }
    0
}

/// Core general Tri_codec feature encoder (exact mirror of `Tri_codec.encode_feature_into`).
/// Reads `st.tris[0..n]` (all >= 0, `n = 3 * nt >= 3`).
/// Writes OCaml-tagged 2-bit masks into `masks_tagged[0..nt]`,
/// walk offsets into `walk_offs_tagged[0..=ncomp]`, and walk vertex indices into `walk_verts_tagged`.
/// Returns: >0 = `ncomp` (Ok), -1 = Repeated_vertex, -2 = Shared_edge, -3 = Open_boundary,
///          -4 = Interior_vertex, -5 = Not_a_disc, -6 = Against_walk, 0 = fallback.
unsafe fn tri_encode_general_core(
    st: &mut TriGeneralState,
    masks_tagged: *mut isize,
    walk_offs_tagged: *mut isize,
    walk_verts_tagged: *mut isize,
) -> i32 {
    let n = st.tris.len();
    if n == 0 || n % 3 != 0 {
        return 0;
    }
    let nt = n / 3;

    // 1. twins
    st.twin.clear();
    st.twin.resize(n, -1);
    if n <= 24 {
        for t in 0..nt {
            let h0 = 3 * t;
            let v0 = st.tris[h0];
            let v1 = st.tris[h0 + 1];
            let v2 = st.tris[h0 + 2];
            if v0 == v1 || v1 == v2 || v2 == v0 {
                return -1;
            }
            for t2 in 0..t {
                let g0 = 3 * t2;
                let w0 = st.tris[g0];
                let w1 = st.tris[g0 + 1];
                let w2 = st.tris[g0 + 2];
                let edges_h = [(h0, v0, v1), (h0 + 1, v1, v2), (h0 + 2, v2, v0)];
                let edges_g = [(g0, w0, w1), (g0 + 1, w1, w2), (g0 + 2, w2, w0)];
                for &(h, u, v) in &edges_h {
                    for &(g, a, b) in &edges_g {
                        if a == u && b == v {
                            return -2;
                        }
                        if a == v && b == u {
                            st.twin[h] = g as i32;
                            st.twin[g] = h as i32;
                        }
                    }
                }
            }
        }
    } else {
        let mask = st.ht_reset(4 * nt);
        let epoch = st.epoch;
        let ht = st.ht.as_mut_ptr();
        for t in 0..nt {
            let h0 = 3 * t;
            let v0 = st.tris[h0];
            let v1 = st.tris[h0 + 1];
            let v2 = st.tris[h0 + 2];
            if v0 == v1 || v1 == v2 || v2 == v0 {
                return -1;
            }
            let edges = [(h0, v0, v1), (h0 + 1, v1, v2), (h0 + 2, v2, v0)];
            for &(h, u, v) in &edges {
                let (lo, hi) = if u < v {
                    (u as u32 as u64, v as u32 as u64)
                } else {
                    (v as u32 as u64, u as u32 as u64)
                };
                let k = (lo << 32) | hi;
                let mut slot = tri_ht_hash(k) & mask;
                loop {
                    let s = unsafe { &mut *ht.add(slot) };
                    if s.tag != epoch {
                        s.tag = epoch;
                        s.key = k;
                        s.val = h as i32;
                        break;
                    }
                    if s.key == k {
                        let prev = s.val as usize;
                        if st.tris[prev] == u || st.twin[prev] >= 0 {
                            return -2;
                        }
                        st.twin[h] = prev as i32;
                        st.twin[prev] = h as i32;
                        break;
                    }
                    slot = (slot + 1) & mask;
                }
            }
        }
    }

    // 2. trace loops
    if !trace_loops(
        n,
        &st.twin,
        &mut st.nxt,
        &mut st.seen,
        &mut st.loop_tmp,
        &mut st.loop_offs,
        &mut st.loop_elems,
    ) {
        return -3;
    }

    // 3. fans
    if !build_fans(
        n,
        &st.twin,
        &st.loop_offs,
        &st.loop_elems,
        &mut st.pos,
        &mut st.loop_of,
    ) {
        return -5;
    }
    for h in 0..n {
        if unsafe { *st.loop_of.get_unchecked(h) } < 0 {
            return -4;
        }
    }

    // 4. connected components (numbered in order of first triangle)
    st.par.clear();
    st.par.extend(0..(nt as i32));
    for h in 0..n {
        let hp = unsafe { *st.twin.get_unchecked(h) };
        if hp >= 0 {
            let a = uf_find(&mut st.par, h / 3);
            let b = uf_find(&mut st.par, (hp as usize) / 3);
            st.par[a] = b as i32;
        }
    }
    st.comp.clear();
    st.comp.resize(nt, -1);
    let mut ncomp = 0usize;
    for t in 0..nt {
        let r = uf_find(&mut st.par, t);
        if st.comp[r] < 0 {
            st.comp[r] = ncomp as i32;
            ncomp += 1;
        }
        st.comp[t] = st.comp[r];
    }

    let nl = st.loop_offs.len() - 1;
    // 5. cuts / rotation / walk_of + wpos
    if nl == 1 && ncomp == 1 {
        let m = st.loop_elems.len();
        let rot = rotation_of_loop(&st.tris, &st.loop_elems);
        st.by_comp_offs.clear();
        st.by_comp_elems.clear();
        st.by_comp_offs.push(0);
        if rot == 0 {
            st.by_comp_elems.extend_from_slice(&st.loop_elems);
        } else {
            st.by_comp_elems.extend_from_slice(&st.loop_elems[rot..m]);
            st.by_comp_elems.extend_from_slice(&st.loop_elems[0..rot]);
            let rot_i = rot as i32;
            let m_i = m as i32;
            for h in 0..n {
                let p = unsafe { *st.pos.get_unchecked(h) } - rot_i;
                unsafe { *st.pos.get_unchecked_mut(h) = if p < 0 { p + m_i } else { p } };
            }
        }
        st.by_comp_offs.push(m);
    } else {
        st.lpar.clear();
        st.lpar.extend(0..(nl as i32));
        let mut any_cut = false;
        for h in 0..n {
            let hp = st.twin[h];
            if hp >= 0 && st.tris[h] < st.tris[half_next(h)] {
                let a = uf_find(&mut st.lpar, st.loop_of[h] as usize);
                let b = uf_find(&mut st.lpar, st.loop_of[half_next(h)] as usize);
                if a != b {
                    st.lpar[a] = b as i32;
                    st.twin[h] = -1;
                    st.twin[hp as usize] = -1;
                    any_cut = true;
                }
            }
        }
        if any_cut {
            if !trace_loops(
                n,
                &st.twin,
                &mut st.nxt,
                &mut st.seen,
                &mut st.loop_tmp,
                &mut st.walk_offs,
                &mut st.walk_elems,
            ) {
                return -3;
            }
        } else {
            st.walk_offs.clear();
            st.walk_offs.extend_from_slice(&st.loop_offs);
            st.walk_elems.clear();
            st.walk_elems.extend_from_slice(&st.loop_elems);
        }
        let nw = st.walk_offs.len() - 1;
        if nw != ncomp {
            return -5;
        }
        st.comp_map.clear();
        st.comp_map.resize(ncomp, usize::MAX);
        for w in 0..nw {
            let a = st.walk_offs[w];
            let c = st.comp[(st.walk_elems[a] as usize) / 3] as usize;
            if st.comp_map[c] != usize::MAX {
                return -5;
            }
            st.comp_map[c] = w;
        }
        st.by_comp_offs.clear();
        st.by_comp_elems.clear();
        st.by_comp_offs.push(0);
        for c in 0..ncomp {
            let w = st.comp_map[c];
            let a = st.walk_offs[w];
            let b = st.walk_offs[w + 1];
            let lp = &st.walk_elems[a..b];
            let rot = rotation_of_loop(&st.tris, lp);
            if rot == 0 {
                st.by_comp_elems.extend_from_slice(lp);
            } else {
                st.by_comp_elems.extend_from_slice(&lp[rot..]);
                st.by_comp_elems.extend_from_slice(&lp[..rot]);
            }
            st.by_comp_offs.push(st.by_comp_elems.len());
        }
        if !build_fans(
            n,
            &st.twin,
            &st.by_comp_offs,
            &st.by_comp_elems,
            &mut st.pos,
            &mut st.loop_of,
        ) {
            return -5;
        }
    }

    // 6. Apex table + preorder DFS masks
    if ncomp == 1 {
        let m = st.by_comp_elems.len();
        if nt != m.saturating_sub(2) {
            return -5;
        }
        let m_u64 = m as u64;
        if nt <= 8 {
            let mut a_key = [0u64; 8];
            let mut a_val = [0u32; 8];
            for t in 0..nt {
                let h0 = 3 * t;
                if st.loop_of[h0] != 0 || st.loop_of[h0 + 1] != 0 || st.loop_of[h0 + 2] != 0 {
                    return -5;
                }
                let a = st.pos[h0];
                let b = st.pos[h0 + 1];
                let d = st.pos[h0 + 2];
                let (i, k, j) = if a < b && a < d {
                    (a, b, d)
                } else if b < d {
                    (b, d, a)
                } else {
                    (d, a, b)
                };
                if !(i < k && k < j) {
                    return -6;
                }
                let key = (i as u64) * m_u64 + (j as u64);
                for prev in 0..t {
                    if a_key[prev] == key {
                        return -6;
                    }
                }
                a_key[t] = key;
                a_val[t] = k as u32;
            }
            let mut stack = [0u64; 16];
            let mut sp = 1usize;
            stack[0] = (m - 1) as u64;
            let mut visited = 0usize;
            while sp > 0 {
                sp -= 1;
                let packed = stack[sp];
                let i = packed >> 32;
                let j = packed & 0xffff_ffff;
                let key = i * m_u64 + j;
                let mut k_opt = u32::MAX;
                for idx in 0..nt {
                    if a_key[idx] == key {
                        k_opt = a_val[idx];
                        break;
                    }
                }
                if k_opt == u32::MAX {
                    return -5;
                }
                let k = k_opt as u64;
                let left = k > i + 1;
                let right = j > k + 1;
                let mask_val = (left as isize) | ((right as isize) << 1);
                unsafe { *masks_tagged.add(visited) = (mask_val << 1) | 1 };
                visited += 1;
                if right {
                    stack[sp] = (k << 32) | j;
                    sp += 1;
                }
                if left {
                    stack[sp] = (i << 32) | k;
                    sp += 1;
                }
            }
            if visited != nt {
                return -5;
            }
        } else {
            let mask = st.ht_reset(2 * nt);
            let epoch = st.epoch;
            for t in 0..nt {
                let h0 = 3 * t;
                if unsafe { *st.loop_of.get_unchecked(h0) } != 0
                    || unsafe { *st.loop_of.get_unchecked(h0 + 1) } != 0
                    || unsafe { *st.loop_of.get_unchecked(h0 + 2) } != 0
                {
                    return -5;
                }
                let a = unsafe { *st.pos.get_unchecked(h0) };
                let b = unsafe { *st.pos.get_unchecked(h0 + 1) };
                let d = unsafe { *st.pos.get_unchecked(h0 + 2) };
                let (i, k, j) = if a < b && a < d {
                    (a, b, d)
                } else if b < d {
                    (b, d, a)
                } else {
                    (d, a, b)
                };
                if !(i < k && k < j) {
                    return -6;
                }
                let key = ((i as u64) << 32) | (j as u64);
                let mut slot = tri_ht_hash(key) & mask;
                let ht = st.ht.as_mut_ptr();
                loop {
                    let s = unsafe { &mut *ht.add(slot) };
                    if s.tag != epoch {
                        s.tag = epoch;
                        s.key = key;
                        s.val = k;
                        break;
                    }
                    if s.key == key {
                        return -6;
                    }
                    slot = (slot + 1) & mask;
                }
            }
            st.stack.clear();
            st.stack.push((m - 1) as u64);
            let mut visited = 0usize;
            let ht = st.ht.as_ptr();
            while let Some(key) = st.stack.pop() {
                let i = key >> 32;
                let j = key & 0xffff_ffff;
                let mut slot = tri_ht_hash(key) & mask;
                let k_val = loop {
                    let s = unsafe { &*ht.add(slot) };
                    if s.tag != epoch {
                        return -5;
                    }
                    if s.key == key {
                        break s.val as u64;
                    }
                    slot = (slot + 1) & mask;
                };
                let left = k_val > i + 1;
                let right = j > k_val + 1;
                let mask_val = (left as isize) | ((right as isize) << 1);
                unsafe { *masks_tagged.add(visited) = (mask_val << 1) | 1 };
                visited += 1;
                if right {
                    st.stack.push((k_val << 32) | j);
                }
                if left {
                    st.stack.push((i << 32) | k_val);
                }
            }
            if visited != nt {
                return -5;
            }
        }
    } else {
        // Multi-component: key by `(c, i, j)` using offset `base_c = by_comp_offs[c]` so
        // `(base_c + i, base_c + j)` is globally unique across all components.
        let mask = st.ht_reset(2 * nt);
        let epoch = st.epoch;
        let ht = st.ht.as_mut_ptr();
        st.comp_count.clear();
        st.comp_count.resize(ncomp, 0);
        for t in 0..nt {
            let h0 = 3 * t;
            let c_i32 = st.loop_of[h0];
            if c_i32 != st.comp[t] || st.loop_of[h0 + 1] != c_i32 || st.loop_of[h0 + 2] != c_i32 {
                return -5;
            }
            let c = c_i32 as usize;
            let a = st.pos[h0];
            let b = st.pos[h0 + 1];
            let d = st.pos[h0 + 2];
            let (i, k, j) = if a < b && a < d {
                (a, b, d)
            } else if b < d {
                (b, d, a)
            } else {
                (d, a, b)
            };
            if !(i < k && k < j) {
                return -6;
            }
            let base_c = st.by_comp_offs[c] as u64;
            let key = ((base_c + i as u64) << 32) | (base_c + j as u64);
            let mut slot = tri_ht_hash(key) & mask;
            loop {
                let s = unsafe { &mut *ht.add(slot) };
                if s.tag != epoch {
                    s.tag = epoch;
                    s.key = key;
                    s.val = k;
                    break;
                }
                if s.key == key {
                    return -6;
                }
                slot = (slot + 1) & mask;
            }
            st.comp_count[c] += 1;
        }
        let mut out_pos = 0usize;
        let ht = st.ht.as_ptr();
        for c in 0..ncomp {
            let base_c = st.by_comp_offs[c] as u64;
            let m = st.by_comp_offs[c + 1] - st.by_comp_offs[c];
            if st.comp_count[c] != m.saturating_sub(2) {
                return -5;
            }
            st.stack.clear();
            st.stack.push((m - 1) as u64);
            let mut visited = 0usize;
            while let Some(packed) = st.stack.pop() {
                let i = packed >> 32;
                let j = packed & 0xffff_ffff;
                let key = ((base_c + i) << 32) | (base_c + j);
                let mut slot = tri_ht_hash(key) & mask;
                let k_val = loop {
                    let s = unsafe { &*ht.add(slot) };
                    if s.tag != epoch {
                        return -5;
                    }
                    if s.key == key {
                        break s.val as u64;
                    }
                    slot = (slot + 1) & mask;
                };
                visited += 1;
                let left = k_val > i + 1;
                let right = j > k_val + 1;
                let mask_val = (left as isize) | ((right as isize) << 1);
                unsafe { *masks_tagged.add(out_pos) = (mask_val << 1) | 1 };
                out_pos += 1;
                if right {
                    st.stack.push((k_val << 32) | j);
                }
                if left {
                    st.stack.push((i << 32) | k_val);
                }
            }
            if visited != m - 2 {
                return -5;
            }
        }
    }

    // 7. Write flattened walk offsets and vertex indices (OCaml-tagged ints)
    for c in 0..=ncomp {
        let o = st.by_comp_offs[c] as isize;
        unsafe { *walk_offs_tagged.add(c) = (o << 1) | 1 };
    }
    let total_v = st.by_comp_elems.len();
    for idx in 0..total_v {
        let h = unsafe { *st.by_comp_elems.get_unchecked(idx) } as usize;
        let v = unsafe { *st.tris.get_unchecked(h) } as isize;
        unsafe { *walk_verts_tagged.add(idx) = (v << 1) | 1 };
    }
    ncomp as i32
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_tri_encode_general_i32(
    tris: *const i32,
    n: usize,
    masks_tagged: *mut isize,
    walk_offs_tagged: *mut isize,
    walk_verts_tagged: *mut isize,
) -> i32 {
    if n == 0 || n % 3 != 0 {
        return 0;
    }
    TRI_GENERAL.with(|cell| {
        let mut st = cell.borrow_mut();
        st.tris.clear();
        st.tris.reserve(n);
        let src = unsafe { std::slice::from_raw_parts(tris, n) };
        for &v in src {
            if v < 0 {
                return 0;
            }
            st.tris.push(v);
        }
        unsafe {
            tri_encode_general_core(&mut st, masks_tagged, walk_offs_tagged, walk_verts_tagged)
        }
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_tri_encode_general_tagged(
    tris_tagged: *const isize,
    n: usize,
    masks_tagged: *mut isize,
    walk_offs_tagged: *mut isize,
    walk_verts_tagged: *mut isize,
) -> i32 {
    if n == 0 || n % 3 != 0 {
        return 0;
    }
    TRI_GENERAL.with(|cell| {
        let mut st = cell.borrow_mut();
        st.tris.clear();
        st.tris.reserve(n);
        let src = unsafe { std::slice::from_raw_parts(tris_tagged, n) };
        for &tv in src {
            let v = tv >> 1;
            if v < 0 || v > i32::MAX as isize {
                return 0;
            }
            st.tris.push(v as i32);
        }
        unsafe {
            tri_encode_general_core(&mut st, masks_tagged, walk_offs_tagged, walk_verts_tagged)
        }
    })
}

/// Computes per-feature bounding boxes for a v3 staging slice in one tight loop.
/// `meta` holds `v_off[0..=len]` starting at `o_voff`.
/// Writes `f64` min/max directly into unboxed OCaml `float array`s `bx0, by0, bx1, by1`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_slice_boxes_i32(
    ixs: *const i32,
    iys: *const i32,
    voffs: *const i32,
    len: usize,
    bx0: *mut f64,
    by0: *mut f64,
    bx1: *mut f64,
    by1: *mut f64,
) {
    for k in 0..len {
        let v0 = unsafe { *voffs.add(k) } as usize;
        let v1 = unsafe { *voffs.add(k + 1) } as usize;
        if v1 <= v0 {
            unsafe {
                *bx0.add(k) = f64::INFINITY;
                *by0.add(k) = f64::INFINITY;
                *bx1.add(k) = f64::NEG_INFINITY;
                *by1.add(k) = f64::NEG_INFINITY;
            }
        } else {
            let mut x0 = unsafe { *ixs.add(v0) };
            let mut x1 = x0;
            let mut y0 = unsafe { *iys.add(v0) };
            let mut y1 = y0;
            let mut idx = v0 + 1;
            while idx < v1 {
                let x = unsafe { *ixs.add(idx) };
                let y = unsafe { *iys.add(idx) };
                if x < x0 {
                    x0 = x;
                }
                if x > x1 {
                    x1 = x;
                }
                if y < y0 {
                    y0 = y;
                }
                if y > y1 {
                    y1 = y;
                }
                idx += 1;
            }
            unsafe {
                *bx0.add(k) = x0 as f64;
                *by0.add(k) = y0 as f64;
                *bx1.add(k) = x1 as f64;
                *by1.add(k) = y1 as f64;
            }
        }
    }
}

/// Computes exact fill-check oracle metrics on off-heap `int32` coordinates & triangles:
/// `out_tagged[0] = want_area2`, `out_tagged[1] = got_area2`, `out_tagged[2] = drawn_area2`,
/// `out_tagged[3] = zero_count`, `out_tagged[4] = has_clockwise (0/1)`.
/// `polys_is_i32`: 1 if `polys_ptr` is `*const i32`, 0 if `*const i64`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn osmk_check_fill_i32(
    xs: *const i32,
    ys: *const i32,
    v0: usize,
    parts: *const i32,
    p0: usize,
    polys_ptr: *const u8,
    polys_is_i32: i32,
    poly_lo: usize,
    poly_hi: usize,
    tris: *const i32,
    t0: usize,
    t1: usize,
    out_tagged: *mut isize,
) {
    let np = poly_hi.saturating_sub(poly_lo).saturating_sub(1);
    let mut want: i64 = 0;
    for p in 0..np {
        let (r0, r1) = if polys_is_i32 != 0 {
            let pp = polys_ptr as *const i32;
            (
                unsafe { *pp.add(poly_lo + p) } as usize,
                unsafe { *pp.add(poly_lo + p + 1) } as usize,
            )
        } else {
            let pp = polys_ptr as *const i64;
            (
                unsafe { *pp.add(poly_lo + p) } as usize,
                unsafe { *pp.add(poly_lo + p + 1) } as usize,
            )
        };
        for k in r0..r1 {
            let pk = unsafe { *parts.add(p0 + k) } as usize;
            let pk1 = unsafe { *parts.add(p0 + k + 1) } as usize;
            let n = pk1 - pk;
            let mut s: i64 = 0;
            if n >= 3 {
                let a = v0 + pk;
                let x0 = unsafe { *xs.add(a) } as i64;
                let y0 = unsafe { *ys.add(a) } as i64;
                let mut i = 1usize;
                while i + 1 < n {
                    let xi = unsafe { *xs.add(a + i) } as i64 - x0;
                    let yi = unsafe { *ys.add(a + i) } as i64 - y0;
                    let xj = unsafe { *xs.add(a + i + 1) } as i64 - x0;
                    let yj = unsafe { *ys.add(a + i + 1) } as i64 - y0;
                    s += xi * yj - xj * yi;
                    i += 1;
                }
            }
            let area = s.abs();
            if k == r0 {
                want += area;
            } else {
                want -= area;
            }
        }
    }

    let nt = t1.saturating_sub(t0) / 3;
    let mut got: i64 = 0;
    let mut drawn: i64 = 0;
    let mut zero: i64 = 0;
    let mut clockwise: i64 = 0;
    let mut t = 0usize;
    while t < nt {
        let base = t0 + 3 * t;
        let a = v0 + (unsafe { *tris.add(base) } as usize);
        let b = v0 + (unsafe { *tris.add(base + 1) } as usize);
        let c = v0 + (unsafe { *tris.add(base + 2) } as usize);
        let xa = unsafe { *xs.add(a) } as i64;
        let ya = unsafe { *ys.add(a) } as i64;
        let o = (unsafe { *xs.add(b) } as i64 - xa) * (unsafe { *ys.add(c) } as i64 - ya)
            - (unsafe { *xs.add(c) } as i64 - xa) * (unsafe { *ys.add(b) } as i64 - ya);
        if o == 0 {
            zero += 1;
        } else if o < 0 {
            clockwise = 1;
        }
        got += o;
        drawn += o.abs();
        t += 1;
    }

    unsafe {
        *out_tagged.add(0) = ((want as isize) << 1) | 1;
        *out_tagged.add(1) = ((got as isize) << 1) | 1;
        *out_tagged.add(2) = ((drawn as isize) << 1) | 1;
        *out_tagged.add(3) = ((zero as isize) << 1) | 1;
        *out_tagged.add(4) = ((clockwise as isize) << 1) | 1;
    }
}

#[cfg(test)]
mod tier_proj_tests {
    use super::*;

    #[test]
    fn avx2_mercator_projection_matches_exact_reference() {
        let tbl = merc_table();
        let mut seed: u64 = 0x1234_5678_9abc_def0;
        let mut next_u64 = || {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            seed
        };
        let n = 4099;
        let mut lons = Vec::with_capacity(n);
        let mut lats = Vec::with_capacity(n);
        for i in 0..n {
            let lon = if i % 7 == 0 {
                ((next_u64() % 3_600_000_000) as i64 - 1_800_000_000) as i32
            } else {
                // Cluster in France-like bins
                23_500_000 + ((next_u64() % 200_000) as i32 - 100_000)
            };
            let lat = if i % 7 == 0 {
                ((next_u64() % 1_700_000_000) as i64 - 850_000_000) as i32
            } else {
                488_500_000 + ((next_u64() % 200_000) as i32 - 100_000)
            };
            lons.push(lon);
            lats.push(lat);
        }
        let origin_x = 261_600.12345;
        let origin_y = 6_249_500.6789;
        let quantum = 0.07464553543474244;

        let xs_tag: Vec<isize> = lons.iter().map(|&v| ((v as isize) << 1) | 1).collect();
        let ys_tag: Vec<isize> = lats.iter().map(|&v| ((v as isize) << 1) | 1).collect();
        let mut py_tag = vec![0isize; n];
        let mut gx_tag = vec![0isize; n];
        let mut gy_tag = vec![0isize; n];
        unsafe {
            osmk_project_y_tagged(ys_tag.as_ptr(), py_tag.as_mut_ptr(), n);
            osmk_project_grid_tagged(
                xs_tag.as_ptr(),
                ys_tag.as_ptr(),
                gx_tag.as_mut_ptr(),
                gy_tag.as_mut_ptr(),
                n,
                origin_x,
                origin_y,
                quantum,
            );
        }
        for i in 0..n {
            let exp_py = round_to_i64(merc_y_of_lat_exact((lats[i] as f64) * 1e-7) / MERC_UNIT_M);
            assert_eq!(
                (py_tag[i] >> 1) as i64,
                exp_py,
                "proj_y mismatch at {i} lat={}",
                lats[i]
            );
            let exp_gx = fast_x_rounded_scalar(lons[i] as i64, origin_x, quantum);
            let exp_gy =
                round_to_i64((merc_y_of_lat_exact((lats[i] as f64) * 1e-7) - origin_y) / quantum);
            assert_eq!((gx_tag[i] >> 1) as i64, exp_gx, "grid_x mismatch at {i}");
            assert_eq!(
                (gy_tag[i] >> 1) as i64,
                exp_gy,
                "grid_y mismatch at {i} lat={}",
                lats[i]
            );
            assert_eq!(
                fast_y_rounded_scalar(lats[i] as i64, origin_y, quantum, tbl),
                exp_gy
            );
        }
        // Test osmk_unproj_y_tagged and osmk_emit_ring_unproj_tagged across full valid range
        let mut unproj_out = vec![0isize; n];
        let idx_tag: Vec<isize> = (0..n).map(|i| ((i as isize) << 1) | 1).collect();
        let mut rx_out = vec![0isize; n];
        let mut ry_out = vec![0isize; n];
        unsafe {
            osmk_unproj_y_tagged(py_tag.as_ptr(), unproj_out.as_mut_ptr(), n);
            osmk_emit_ring_unproj_tagged(
                xs_tag.as_ptr(),
                py_tag.as_ptr(),
                idx_tag.as_ptr(),
                rx_out.as_mut_ptr(),
                ry_out.as_mut_ptr(),
                n,
            );
        }
        for i in 0..n {
            let py_v = (py_tag[i] >> 1) as i64;
            let exp_lat = round_to_i64(unproj_y_exact_f64(py_v));
            assert_eq!(
                (unproj_out[i] >> 1) as i64,
                exp_lat,
                "unproj_y mismatch at {i} py={py_v}"
            );
            assert_eq!(rx_out[i], xs_tag[i]);
            assert_eq!(
                (ry_out[i] >> 1) as i64,
                exp_lat,
                "emit_ring unproj mismatch at {i}"
            );
        }
        // Sweep dense edge cases around bin boundaries, zero, and poles
        let edge_ys: Vec<i64> = vec![
            0,
            1,
            -1,
            524_287,
            524_288,
            524_289,
            -524_288,
            1_048_575,
            1_048_576,
            1_048_577,
            -1_048_576,
            550_000_000,
            -550_000_000,
            1_799_999_999,
            1_800_000_000,
            -1_800_000_000,
            1_850_000_000,
            -1_850_000_000,
        ];
        let edge_tag: Vec<isize> = edge_ys.iter().map(|&v| ((v as isize) << 1) | 1).collect();
        let mut edge_out = vec![0isize; edge_ys.len()];
        unsafe {
            osmk_unproj_y_tagged(edge_tag.as_ptr(), edge_out.as_mut_ptr(), edge_ys.len());
        }
        for (i, &y) in edge_ys.iter().enumerate() {
            assert_eq!(
                (edge_out[i] >> 1) as i64,
                round_to_i64(unproj_y_exact_f64(y))
            );
        }
        // Also test osmk_tier_snap_single_i32 on a simple square ring
        let r_lons = [23_500_000i32, 23_501_000, 23_501_000, 23_500_000];
        let r_lats = [488_500_000i32, 488_500_000, 488_501_000, 488_501_000];
        let mut ox = [0isize; 4];
        let mut oy = [0isize; 4];
        let res = unsafe {
            osmk_tier_snap_single_i32(
                r_lons.as_ptr(),
                r_lats.as_ptr(),
                4,
                origin_x,
                origin_y,
                quantum,
                1 | 2 | 4,
                0,
                0,
                100_000,
                ox.as_mut_ptr(),
                oy.as_mut_ptr(),
            )
        };
        assert_eq!(res & 1, 1);
        assert_eq!(res >> 3, 4);
        assert_eq!((res >> 2) & 1, 1);
        assert_eq!((res >> 1) & 1, 0);
        let mut ox32 = [0i32; 4];
        let mut oy32 = [0i32; 4];
        let res32 = unsafe {
            osmk_tier_snap_single_i32_to_i32(
                r_lons.as_ptr(),
                r_lats.as_ptr(),
                4,
                origin_x,
                origin_y,
                quantum,
                1 | 2 | 4,
                0,
                0,
                100_000,
                ox32.as_mut_ptr(),
                oy32.as_mut_ptr(),
            )
        };
        assert_eq!(res32, res);
        for i in 0..4 {
            assert_eq!(ox32[i] as isize, ox[i] >> 1);
            assert_eq!(oy32[i] as isize, oy[i] >> 1);
        }
    }
}

#[cfg(test)]
mod small_self_intersect_tests {
    use super::*;

    #[test]
    fn small_nonconvex_matches_sweep() {
        let mut rng: u64 = 0x1234_5678_9abc_def0;
        let mut next_u64 = || {
            rng ^= rng << 13;
            rng ^= rng >> 7;
            rng ^= rng << 17;
            rng
        };
        let mut st = SweepState::new();
        for _ in 0..5000 {
            let n = 3 + (next_u64() as usize % 16); // 3..18
            let span = match next_u64() % 3 {
                0 => 6i64,
                1 => 25i64,
                _ => 10_000i64,
            };
            let mut xs_i32 = Vec::with_capacity(n + 1);
            let mut ys_i32 = Vec::with_capacity(n + 1);
            for _ in 0..n {
                xs_i32.push(((next_u64() % (span as u64)) as i64 - span / 2) as i32);
                ys_i32.push(((next_u64() % (span as u64)) as i64 - span / 2) as i32);
            }
            if next_u64() % 2 == 0 {
                xs_i32.push(xs_i32[0]);
                ys_i32.push(ys_i32[0]);
            }
            // Reference via SweepState (with explicit large budget to bypass fast paths).
            st.xs.clear();
            st.ys.clear();
            for i in 0..xs_i32.len() {
                let x = xs_i32[i] as i64;
                let y = ys_i32[i] as i64;
                if st.xs.is_empty() || *st.xs.last().unwrap() != x || *st.ys.last().unwrap() != y {
                    st.xs.push(x);
                    st.ys.push(y);
                }
            }
            while st.xs.len() > 1
                && st.xs[0] == *st.xs.last().unwrap()
                && st.ys[0] == *st.ys.last().unwrap()
            {
                st.xs.pop();
                st.ys.pop();
            }
            let m = st.xs.len();
            let expected = if m < 3 {
                0
            } else {
                let mut spike = false;
                for e in 0..m {
                    let b = (e + 1) % m;
                    let c = (e + 2) % m;
                    let o = orient(st.xs[e], st.ys[e], st.xs[b], st.ys[b], st.xs[c], st.ys[c]);
                    if adj_spike(
                        st.xs[e], st.ys[e], st.xs[b], st.ys[b], st.xs[c], st.ys[c], o,
                    ) {
                        spike = true;
                        break;
                    }
                }
                if spike {
                    1
                } else {
                    st.edges.clear();
                    for e in 0..m {
                        let e1 = (e + 1) % m;
                        st.edges
                            .push(make_sweep_edge(st.xs[e], st.ys[e], st.xs[e1], st.ys[e1], e));
                    }
                    st.run_sweep_edges(m, -1, false)
                }
            };
            let got_i32 = unsafe {
                osmk_ring_self_intersects_i32(xs_i32.as_ptr(), ys_i32.as_ptr(), xs_i32.len(), -1)
            };
            assert_eq!(got_i32, expected, "i32 mismatch for n={m}");
            let xs_tag: Vec<isize> = st.xs.iter().map(|&v| ((v as isize) << 1) | 1).collect();
            let ys_tag: Vec<isize> = st.ys.iter().map(|&v| ((v as isize) << 1) | 1).collect();
            let got_tag = unsafe {
                osmk_ring_self_intersects_tagged(xs_tag.as_ptr(), ys_tag.as_ptr(), m, -1)
            };
            assert_eq!(got_tag, expected, "tagged mismatch for n={m}");
        }
    }

    #[test]
    fn small_single_ring_earcut_matches_full() {
        let mut rng: u64 = 0xfedc_ba98_7654_3210;
        let mut next_u64 = || {
            rng ^= rng << 13;
            rng ^= rng >> 7;
            rng ^= rng << 17;
            rng
        };
        let mut st = EarcutState::new();
        let mut out_fast = vec![0isize; 256];
        for case in 0..3000 {
            let n = 3 + (next_u64() as usize % 62); // 3..64
            let mut xs = Vec::with_capacity(n + 1);
            let mut ys = Vec::with_capacity(n + 1);
            if case % 2 == 0 {
                // Star-shaped / notched polygon (always simple, exercises reflex bits)
                let mut angles: Vec<f64> = (0..n)
                    .map(|i| {
                        let base = (i as f64) * std::f64::consts::TAU / (n as f64);
                        base + ((next_u64() % 1000) as f64 / 1000.0) * 0.5 / (n as f64)
                    })
                    .collect();
                if next_u64() % 2 == 0 {
                    angles.reverse();
                }
                for a in angles {
                    let rad = 50.0 + (next_u64() % 200) as f64;
                    xs.push((rad * a.cos()).round() as i32);
                    ys.push((rad * a.sin()).round() as i32);
                }
            } else {
                // Arbitrary random points (may self-intersect / trigger pass 1/2 fallback)
                let span = if case % 4 == 1 { 12i64 } else { 500i64 };
                for _ in 0..n {
                    xs.push(((next_u64() % span as u64) as i64 - span / 2) as i32);
                    ys.push(((next_u64() % span as u64) as i64 - span / 2) as i32);
                }
            }
            if next_u64() % 3 == 0 && xs.len() < 64 {
                xs.push(xs[0]);
                ys.push(ys[0]);
            }
            let rings_tagged = [1isize, ((xs.len() as isize) << 1) | 1];
            let offset = (next_u64() % 7) as isize;
            st.triangulate(&xs, &ys, &rings_tagged, offset);
            let expected: Vec<isize> = st.out.iter().map(|&v| (v << 1) | 1).collect();
            let written = unsafe {
                osmk_triangulate_polygon(
                    xs.as_ptr(),
                    ys.as_ptr(),
                    xs.len(),
                    rings_tagged.as_ptr(),
                    rings_tagged.len(),
                    offset,
                    out_fast.as_mut_ptr(),
                    out_fast.len(),
                )
            };
            assert!(written >= 0);
            assert_eq!(
                &out_fast[..written as usize],
                &expected[..],
                "mismatch case={case} n={}",
                xs.len()
            );
            if offset == 0 {
                let mut out_i32 = vec![0i32; 512];
                let w32 = unsafe {
                    osmk_triangulate_single_ring_i32(
                        xs.as_ptr(),
                        ys.as_ptr(),
                        xs.len(),
                        out_i32.as_mut_ptr(),
                        out_i32.len(),
                    )
                };
                assert_eq!(w32, written);
                let exp32: Vec<i32> = st.out.iter().map(|&v| v as i32).collect();
                assert_eq!(
                    &out_i32[..w32 as usize],
                    &exp32[..],
                    "i32 mismatch case={case} n={}",
                    xs.len()
                );
            }
        }
    }

    #[test]
    fn locate_scaled_matches_reference() {
        let mut seed: u64 = 0x517cc1b727220a95;
        let mut next_u64 = || {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            seed
        };
        let ref_locate = |xs: &[i32], ys: &[i32], s: i64, px: i64, py: i64| -> i32 {
            let n = xs.len();
            let mut inside = false;
            for i in 0..n {
                let j = if i + 1 < n { i + 1 } else { 0 };
                let ax = (xs[i] as i64) * s;
                let ay = (ys[i] as i64) * s;
                let bx = (xs[j] as i64) * s;
                let by = (ys[j] as i64) * s;
                let on_seg = ax.min(bx) <= px
                    && px <= ax.max(bx)
                    && ay.min(by) <= py
                    && py <= ay.max(by)
                    && orient(ax, ay, bx, by, px, py) == 0;
                if on_seg {
                    return 1;
                }
                if (ay > py) != (by > py) {
                    let o = orient(ax, ay, bx, by, px, py);
                    if (ay < by && o > 0) || (ay > by && o < 0) {
                        inside = !inside;
                    }
                }
            }
            if inside {
                2
            } else {
                0
            }
        };
        for case in 0..300 {
            let n = 3 + (next_u64() as usize % 120);
            let mut xs = Vec::with_capacity(n);
            let mut ys = Vec::with_capacity(n);
            for i in 0..n {
                let a = (i as f64) * std::f64::consts::TAU / (n as f64);
                let rad = 20.0 + (next_u64() % 180) as f64;
                xs.push((rad * a.cos()).round() as i32);
                ys.push((rad * a.sin()).round() as i32);
            }
            for _ in 0..20 {
                let s = if next_u64() % 2 == 0 { 1 } else { 2 };
                let (px, py) = match next_u64() % 4 {
                    0 => {
                        let k = next_u64() as usize % n;
                        ((xs[k] as i64) * s, (ys[k] as i64) * s)
                    }
                    1 => {
                        let k = next_u64() as usize % n;
                        let k2 = (k + 1) % n;
                        if s == 2 {
                            (xs[k] as i64 + xs[k2] as i64, ys[k] as i64 + ys[k2] as i64)
                        } else {
                            (
                                (xs[k] as i64 + xs[k2] as i64) / 2,
                                (ys[k] as i64 + ys[k2] as i64) / 2,
                            )
                        }
                    }
                    _ => (
                        ((next_u64() % 500) as i64 - 250) * s + ((next_u64() % 3) as i64 - 1),
                        ((next_u64() % 500) as i64 - 250) * s + ((next_u64() % 3) as i64 - 1),
                    ),
                };
                let exp = ref_locate(&xs, &ys, s, px, py);
                let got = unsafe { osmk_locate_scaled_i32(xs.as_ptr(), ys.as_ptr(), n, s, px, py) };
                assert_eq!(got, exp, "case={case} n={n} s={s} p=({px},{py})");
            }
        }
    }

    #[test]
    fn earcut_grid_matches_linear_reflex_bit_exact() {
        let mut seed: u64 = 0xfeed_face_cafe_1234;
        let mut next_u64 = || {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            seed
        };
        let mut st_grid = EarcutState::new();
        let mut st_lin = EarcutState::new();
        st_lin.force_linear = true;
        for &n in &[70usize, 140, 320, 900, 2600] {
            for trial in 0..4 {
                let scale: f64 = if trial == 3 { 1.5e9 } else { 10_000.0 };
                let mut xs = Vec::with_capacity(n);
                let mut ys = Vec::with_capacity(n);
                for i in 0..n {
                    let a = (i as f64) * std::f64::consts::TAU / (n as f64);
                    let r = if i % 2 == 0 {
                        scale * (0.4 + 0.5 * ((next_u64() % 1000) as f64 / 1000.0))
                    } else {
                        scale * (0.1 + 0.25 * ((next_u64() % 1000) as f64 / 1000.0))
                    };
                    xs.push((r * a.cos()).round() as i32);
                    ys.push((r * a.sin()).round() as i32);
                }
                let rings = [1isize, ((n as isize) << 1) | 1];
                st_grid.triangulate(&xs, &ys, &rings, 0);
                st_lin.triangulate(&xs, &ys, &rings, 0);
                assert_eq!(st_grid.out, st_lin.out, "ring mismatch n={n} trial={trial}");
            }
        }
        // Holed polygon with many reflex vertices in outer ring and 4 star-shaped holes
        let mut xs = Vec::new();
        let mut ys = Vec::new();
        let mut rings = vec![1isize];
        let n_outer = 240usize;
        for i in 0..n_outer {
            let a = (i as f64) * std::f64::consts::TAU / (n_outer as f64);
            let r = if i % 2 == 0 { 100_000.0 } else { 75_000.0 };
            xs.push((r * a.cos()).round() as i32);
            ys.push((r * a.sin()).round() as i32);
        }
        rings.push(((xs.len() as isize) << 1) | 1);
        for &(cx, cy) in &[
            (-25_000.0, -25_000.0),
            (25_000.0, -25_000.0),
            (25_000.0, 25_000.0),
            (-25_000.0, 25_000.0),
        ] {
            let nh = 40usize;
            for i in 0..nh {
                let a = -((i as f64) * std::f64::consts::TAU / (nh as f64));
                let r = if i % 2 == 0 { 12_000.0 } else { 6_000.0 };
                xs.push((cx + r * a.cos()).round() as i32);
                ys.push((cy + r * a.sin()).round() as i32);
            }
            rings.push(((xs.len() as isize) << 1) | 1);
        }
        st_grid.triangulate(&xs, &ys, &rings, 0);
        st_lin.triangulate(&xs, &ys, &rings, 0);
        assert_eq!(st_grid.out, st_lin.out, "holed polygon mismatch");
    }
}
