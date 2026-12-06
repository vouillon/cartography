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
    let o1 = orient(ax, ay, bx, by, cx, cy);
    let o2 = orient(ax, ay, bx, by, dx, dy);
    let o3 = orient(cx, cy, dx, dy, ax, ay);
    let o4 = orient(cx, cy, dx, dy, bx, by);
    (o1 * o2 < 0 && o3 * o4 < 0)
        || (o1 == 0 && on_segment(cx, cy, ax, ay, bx, by))
        || (o2 == 0 && on_segment(dx, dy, ax, ay, bx, by))
        || (o3 == 0 && on_segment(ax, ay, cx, cy, dx, dy))
        || (o4 == 0 && on_segment(bx, by, cx, cy, dx, dy))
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
        if bn { Ordering::Equal } else { Ordering::Less }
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

struct EarcutState {
    vi: Vec<i32>,
    x: Vec<i32>,
    y: Vec<i32>,
    prev: Vec<i32>,
    next: Vec<i32>,
    z: Vec<i32>,
    prevz: Vec<i32>,
    nextz: Vec<i32>,
    holes: Vec<i32>,
    z_nodes: Vec<i32>,
    out: Vec<isize>,
    count: usize,
    offset: isize,
    hashed: bool,
    minx: i32,
    miny: i32,
    size: i64,
    budget: i64,
}

impl EarcutState {
    fn new() -> Self {
        Self {
            vi: Vec::with_capacity(64),
            x: Vec::with_capacity(64),
            y: Vec::with_capacity(64),
            prev: Vec::with_capacity(64),
            next: Vec::with_capacity(64),
            z: Vec::new(),
            prevz: Vec::new(),
            nextz: Vec::new(),
            holes: Vec::with_capacity(8),
            z_nodes: Vec::new(),
            out: Vec::with_capacity(128),
            count: 0,
            offset: 0,
            hashed: false,
            minx: 0,
            miny: 0,
            size: 0,
            budget: 0,
        }
    }

    #[inline(always)]
    fn reset(&mut self, cap: usize, offset: isize, budget: i64) {
        self.vi.clear();
        self.x.clear();
        self.y.clear();
        self.prev.clear();
        self.next.clear();
        self.z.clear();
        self.prevz.clear();
        self.nextz.clear();
        self.holes.clear();
        self.out.clear();
        if self.vi.capacity() < cap {
            self.vi.reserve(cap);
            self.x.reserve(cap);
            self.y.reserve(cap);
            self.prev.reserve(cap);
            self.next.reserve(cap);
        }
        self.count = 0;
        self.offset = offset;
        self.hashed = false;
        self.minx = 0;
        self.miny = 0;
        self.size = 0;
        self.budget = budget;
    }

    #[inline(always)]
    fn new_node(&mut self, i: i32, x: i32, y: i32) -> i32 {
        let p = self.count as i32;
        self.count += 1;
        self.vi.push(i);
        self.x.push(x);
        self.y.push(y);
        self.prev.push(-1);
        self.next.push(-1);
        if self.hashed {
            self.z.push(0);
            self.prevz.push(-1);
            self.nextz.push(-1);
        }
        p
    }

    #[inline(always)]
    fn insert_node(&mut self, i: i32, x: i32, y: i32, last: i32) -> i32 {
        let p = self.new_node(i, x, y);
        let pu = p as usize;
        if last < 0 {
            self.prev[pu] = p;
            self.next[pu] = p;
        } else {
            let lu = last as usize;
            let nl = self.next[lu];
            self.next[pu] = nl;
            self.prev[pu] = last;
            self.prev[nl as usize] = p;
            self.next[lu] = p;
        }
        p
    }

    #[inline(always)]
    fn remove_node(&mut self, p: i32) {
        let pu = p as usize;
        let np = self.next[pu];
        let pp = self.prev[pu];
        self.prev[np as usize] = pp;
        self.next[pp as usize] = np;
        if self.hashed {
            let pz = self.prevz[pu];
            let nz = self.nextz[pu];
            if pz >= 0 {
                self.nextz[pz as usize] = nz;
            }
            if nz >= 0 {
                self.prevz[nz as usize] = pz;
            }
        }
    }

    #[inline(always)]
    fn equals(&self, a: i32, b: i32) -> bool {
        let au = a as usize;
        let bu = b as usize;
        self.x[au] == self.x[bu] && self.y[au] == self.y[bu]
    }

    #[inline(always)]
    fn turn(&self, a: i32, b: i32, c: i32) -> i32 {
        let au = a as usize;
        let bu = b as usize;
        let cu = c as usize;
        orient(
            self.x[au] as i64,
            self.y[au] as i64,
            self.x[bu] as i64,
            self.y[bu] as i64,
            self.x[cu] as i64,
            self.y[cu] as i64,
        )
    }

    #[inline(always)]
    fn emit(&mut self, a: i32, b: i32, c: i32) {
        let off = self.offset;
        self.out.push(self.vi[a as usize] as isize + off);
        self.out.push(self.vi[b as usize] as isize + off);
        self.out.push(self.vi[c as usize] as isize + off);
    }

    fn linked_list(&mut self, xs: &[i32], ys: &[i32], base: usize, len: usize, ccw: bool) -> i32 {
        let rxs = &xs[base..base + len];
        let rys = &ys[base..base + len];
        let s = ring_sign_i32(rxs, rys);
        let forward = if ccw { s > 0 } else { s <= 0 };
        let mut last = -1i32;
        if forward {
            for j in 0..len {
                last = self.insert_node((base + j) as i32, rxs[j], rys[j], last);
            }
        } else {
            for j in (0..len).rev() {
                last = self.insert_node((base + j) as i32, rxs[j], rys[j], last);
            }
        }
        if last >= 0 && self.equals(last, self.next[last as usize]) {
            let l = last;
            self.remove_node(l);
            last = self.next[l as usize];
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
            let np = self.next[p as usize];
            let pp = self.prev[p as usize];
            if self.equals(p, np) || self.turn(pp, p, np) == 0 {
                self.remove_node(p);
                p = pp;
                end = p;
                if p == self.next[p as usize] {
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
    fn z_order(&self, x: i32, y: i32) -> i32 {
        #[inline(always)]
        fn spread(v: i64) -> i32 {
            let mut v = v as u32;
            v = (v | (v << 8)) & 0x00FF_00FF;
            v = (v | (v << 4)) & 0x0F0F_0F0F;
            v = (v | (v << 2)) & 0x3333_3333;
            ((v | (v << 1)) & 0x5555_5555) as i32
        }
        let sx = ((x as i64 - self.minx as i64) * 32767) / self.size;
        let sy = ((y as i64 - self.miny as i64) * 32767) / self.size;
        spread(sx) | (spread(sy) << 1)
    }

    fn index_curve(&mut self, start: i32) {
        if self.z.len() < self.count {
            self.z.resize(self.count, 0);
            self.prevz.resize(self.count, -1);
            self.nextz.resize(self.count, -1);
        }
        self.z_nodes.clear();
        let mut p = start;
        loop {
            let pu = p as usize;
            self.z[pu] = self.z_order(self.x[pu], self.y[pu]);
            self.z_nodes.push(p);
            p = self.next[pu];
            if p == start {
                break;
            }
        }
        let z = &self.z;
        self.z_nodes.sort_by_key(|&u| z[u as usize]);
        let n = self.z_nodes.len();
        for k in 0..n {
            let u = self.z_nodes[k] as usize;
            self.prevz[u] = if k == 0 { -1 } else { self.z_nodes[k - 1] };
            self.nextz[u] = if k + 1 == n { -1 } else { self.z_nodes[k + 1] };
        }
    }

    #[inline(always)]
    fn point_in_triangle(&self, a: i32, b: i32, c: i32, p: i32) -> bool {
        self.turn(a, b, p) >= 0 && self.turn(b, c, p) >= 0 && self.turn(c, a, p) >= 0
    }

    #[inline(always)]
    fn in_triangle_except_first(&self, a: i32, b: i32, c: i32, p: i32) -> bool {
        !self.equals(a, p) && self.point_in_triangle(a, b, c, p)
    }

    #[inline(always)]
    fn in_bbox(&self, p: i32, x0: i32, y0: i32, x1: i32, y1: i32) -> bool {
        let pu = p as usize;
        let px = self.x[pu];
        let py = self.y[pu];
        px >= x0 && px <= x1 && py >= y0 && py <= y1
    }

    #[inline(always)]
    fn reflex_or_flat(&self, p: i32) -> bool {
        let pu = p as usize;
        self.turn(self.prev[pu], p, self.next[pu]) <= 0
    }

    fn is_ear(&self, ear: i32) -> bool {
        let eu = ear as usize;
        let a = self.prev[eu];
        let b = ear;
        let c = self.next[eu];
        if self.turn(a, b, c) <= 0 {
            return false;
        }
        let au = a as usize;
        let cu = c as usize;
        let x0 = self.x[au].min(self.x[eu].min(self.x[cu]));
        let x1 = self.x[au].max(self.x[eu].max(self.x[cu]));
        let y0 = self.y[au].min(self.y[eu].min(self.y[cu]));
        let y1 = self.y[au].max(self.y[eu].max(self.y[cu]));
        let mut p = self.next[cu];
        while p != a {
            if self.in_bbox(p, x0, y0, x1, y1)
                && self.in_triangle_except_first(a, b, c, p)
                && self.reflex_or_flat(p)
            {
                return false;
            }
            p = self.next[p as usize];
        }
        true
    }

    fn is_ear_hashed(&self, ear: i32) -> bool {
        let eu = ear as usize;
        let a = self.prev[eu];
        let b = ear;
        let c = self.next[eu];
        if self.turn(a, b, c) <= 0 {
            return false;
        }
        let au = a as usize;
        let cu = c as usize;
        let x0 = self.x[au].min(self.x[eu].min(self.x[cu]));
        let x1 = self.x[au].max(self.x[eu].max(self.x[cu]));
        let y0 = self.y[au].min(self.y[eu].min(self.y[cu]));
        let y1 = self.y[au].max(self.y[eu].max(self.y[cu]));
        let minz = self.z_order(x0, y0);
        let maxz = self.z_order(x1, y1);
        let blocks = |q: i32| -> bool {
            q != a
                && q != c
                && self.in_bbox(q, x0, y0, x1, y1)
                && self.in_triangle_except_first(a, b, c, q)
                && self.reflex_or_flat(q)
        };
        let mut p = self.prevz[eu];
        let mut n = self.nextz[eu];
        while p >= 0 && self.z[p as usize] >= minz && n >= 0 && self.z[n as usize] <= maxz {
            if blocks(p) {
                return false;
            }
            p = self.prevz[p as usize];
            if blocks(n) {
                return false;
            }
            n = self.nextz[n as usize];
        }
        while p >= 0 && self.z[p as usize] >= minz {
            if blocks(p) {
                return false;
            }
            p = self.prevz[p as usize];
        }
        while n >= 0 && self.z[n as usize] <= maxz {
            if blocks(n) {
                return false;
            }
            n = self.nextz[n as usize];
        }
        true
    }

    #[inline(always)]
    fn intersects(&self, p1: i32, q1: i32, p2: i32, q2: i32) -> bool {
        segments_intersect(
            self.x[p1 as usize] as i64,
            self.y[p1 as usize] as i64,
            self.x[q1 as usize] as i64,
            self.y[q1 as usize] as i64,
            self.x[p2 as usize] as i64,
            self.y[p2 as usize] as i64,
            self.x[q2 as usize] as i64,
            self.y[q2 as usize] as i64,
        )
    }

    #[inline(always)]
    fn locally_inside(&self, a: i32, b: i32) -> bool {
        let au = a as usize;
        let pa = self.prev[au];
        let na = self.next[au];
        if self.turn(pa, a, na) > 0 {
            self.turn(a, b, na) <= 0 && self.turn(a, pa, b) <= 0
        } else {
            self.turn(a, b, pa) > 0 || self.turn(a, na, b) > 0
        }
    }

    fn middle_inside(&self, a: i32, b: i32) -> bool {
        let mx = self.x[a as usize] as i64 + self.x[b as usize] as i64;
        let my = self.y[a as usize] as i64 + self.y[b as usize] as i64;
        let mut p = a;
        let mut inside = false;
        loop {
            let pu = p as usize;
            let q = self.next[pu];
            let qu = q as usize;
            let py = 2 * self.y[pu] as i64;
            let qy = 2 * self.y[qu] as i64;
            if (py > my) != (qy > my) {
                let o = orient(2 * self.x[pu] as i64, py, 2 * self.x[qu] as i64, qy, mx, my);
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
        let via = self.vi[a as usize];
        let vib = self.vi[b as usize];
        let mut p = a;
        loop {
            let pu = p as usize;
            let q = self.next[pu];
            let qu = q as usize;
            self.budget -= 1;
            if self.vi[pu] != via
                && self.vi[qu] != via
                && self.vi[pu] != vib
                && self.vi[qu] != vib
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
        let au = a as usize;
        let bu = b as usize;
        let vib = self.vi[bu];
        self.vi[self.next[au] as usize] != vib
            && self.vi[self.prev[au] as usize] != vib
            && !self.intersects_polygon(a, b)
            && ((self.locally_inside(a, b)
                && self.locally_inside(b, a)
                && self.middle_inside(a, b)
                && (self.turn(self.prev[au], a, self.prev[bu]) != 0
                    || self.turn(a, self.prev[bu], b) != 0))
                || (self.equals(a, b)
                    && self.turn(self.prev[au], a, self.next[au]) < 0
                    && self.turn(self.prev[bu], b, self.next[bu]) < 0))
    }

    fn split_polygon(&mut self, a: i32, b: i32) -> i32 {
        let au = a as usize;
        let bu = b as usize;
        let a2 = self.new_node(self.vi[au], self.x[au], self.y[au]);
        let b2 = self.new_node(self.vi[bu], self.x[bu], self.y[bu]);
        let an = self.next[au];
        let bp = self.prev[bu];
        self.next[au] = b;
        self.prev[bu] = a;
        self.next[a2 as usize] = an;
        self.prev[an as usize] = a2;
        self.next[b2 as usize] = a2;
        self.prev[a2 as usize] = b2;
        self.next[bp as usize] = b2;
        self.prev[b2 as usize] = bp;
        b2
    }

    fn cure_local_intersections(&mut self, start_in: i32) -> i32 {
        let mut p = start_in;
        let mut start = start_in;
        loop {
            let pu = p as usize;
            let a = self.prev[pu];
            let np = self.next[pu];
            let b = self.next[np as usize];
            if !self.equals(a, b)
                && self.intersects(a, p, np, b)
                && self.locally_inside(a, b)
                && self.locally_inside(b, a)
            {
                self.emit(a, p, b);
                let q = p;
                self.remove_node(q);
                self.remove_node(self.next[q as usize]);
                p = b;
                start = b;
            }
            p = self.next[p as usize];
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
        if pass == 0 && self.hashed {
            self.index_curve(ear_in);
        }
        let mut ear = ear_in;
        let mut stop = ear_in;
        while self.prev[ear as usize] != self.next[ear as usize] {
            let pv = self.prev[ear as usize];
            let nx = self.next[ear as usize];
            let ok = if self.hashed {
                self.is_ear_hashed(ear)
            } else {
                self.is_ear(ear)
            };
            if ok {
                self.emit(pv, ear, nx);
                self.remove_node(ear);
                ear = self.next[nx as usize];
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
            let mut b = self.next[self.next[a as usize] as usize];
            while b != self.prev[a as usize] {
                if self.budget <= 0 {
                    return;
                }
                if self.vi[a as usize] != self.vi[b as usize] && self.is_valid_diagonal(a, b) {
                    let c = self.split_polygon(a, b);
                    let a_next = self.next[a as usize];
                    let a_f = self.filter_points(a, a_next);
                    let c_next = self.next[c as usize];
                    let c_f = self.filter_points(c, c_next);
                    self.earcut_linked(a_f, 0);
                    self.earcut_linked(c_f, 0);
                    return;
                }
                b = self.next[b as usize];
            }
            a = self.next[a as usize];
            if a == start {
                break;
            }
        }
    }

    fn leftmost(&self, start: i32) -> i32 {
        let mut p = start;
        let mut best = start;
        loop {
            let pu = p as usize;
            let bu = best as usize;
            if self.x[pu] < self.x[bu] || (self.x[pu] == self.x[bu] && self.y[pu] < self.y[bu]) {
                best = p;
            }
            p = self.next[pu];
            if p == start {
                break;
            }
        }
        best
    }

    #[inline(always)]
    fn sector_contains_sector(&self, m: i32, p: i32) -> bool {
        let mu = m as usize;
        let pu = p as usize;
        self.turn(self.prev[mu], m, self.prev[pu]) > 0
            && self.turn(self.next[pu], m, self.next[mu]) > 0
    }

    fn find_hole_bridge(&self, hole: i32, outer: i32) -> i32 {
        let hx = self.x[hole as usize] as i64;
        let hy = self.y[hole as usize] as i64;
        if self.equals(hole, outer) {
            return outer;
        }
        let mut qx = f64::NEG_INFINITY;
        let mut m = -1i32;
        let mut other = -1i32;
        let mut p = outer;
        loop {
            let pu = p as usize;
            let pn = self.next[pu];
            let pnu = pn as usize;
            if self.equals(hole, pn) {
                return pn;
            }
            let py = self.y[pu] as i64;
            let pny = self.y[pnu] as i64;
            if hy <= py && hy >= pny && pny != py {
                let o = self.turn(p, pn, hole);
                if o >= 0 {
                    let px = self.x[pu] as i64;
                    let pnx = self.x[pnu] as i64;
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
        let mx = self.x[m0 as usize] as i64;
        let my = self.y[m0 as usize] as i64;
        let i_is_m = my == hy;
        let in_tri = |q: i32| -> bool {
            let qy = self.y[q as usize] as i64;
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
            let px = self.x[cur as usize] as i64;
            let py = self.y[cur as usize] as i64;
            if hx >= px && px >= mx && hx != px && in_tri(cur) {
                let num = (hy - py).abs();
                let den = hx - px;
                let c = det_sign(num, tan_den, tan_num, den);
                if self.locally_inside(cur, hole)
                    && (c < 0
                        || (c == 0
                            && (px > self.x[best as usize] as i64
                                || (px == self.x[best as usize] as i64
                                    && self.sector_contains_sector(best, cur)))))
                {
                    best = cur;
                    tan_num = num;
                    tan_den = den;
                }
            }
            cur = self.next[cur as usize];
            if cur == m0 {
                break;
            }
        }
        best
    }

    fn eliminate_hole(&mut self, hole: i32, outer: i32) -> i32 {
        let bridge = self.find_hole_bridge(hole, outer);
        if bridge < 0 {
            return outer;
        }
        let bridge_reverse = self.split_polygon(bridge, hole);
        let br_next = self.next[bridge_reverse as usize];
        let _ = self.filter_points(bridge_reverse, br_next);
        let b_next = self.next[bridge as usize];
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
        if outer < 0 || self.next[outer as usize] == self.prev[outer as usize] {
            return;
        }
        let mut outer = outer;
        if nr > 1 {
            for k in 1..nr {
                let rk0 = (rings_tagged[k] >> 1) as usize;
                let rk1 = (rings_tagged[k + 1] >> 1) as usize;
                if rk1 >= rk0 + 3 {
                    let l = self.linked_list(xs, ys, rk0, rk1 - rk0, false);
                    if l >= 0 {
                        let lm = self.leftmost(l);
                        self.holes.push(lm);
                    }
                }
            }
            let x = &self.x;
            let y = &self.y;
            let next = &self.next;
            self.holes.sort_by(|&a, &b| {
                let au = a as usize;
                let bu = b as usize;
                match x[au].cmp(&x[bu]) {
                    Ordering::Equal => match y[au].cmp(&y[bu]) {
                        Ordering::Equal => {
                            let na = next[au] as usize;
                            let nb = next[bu] as usize;
                            let sa = (y[na] as i64 - y[au] as i64) as f64
                                / (x[na] as i64 - x[au] as i64) as f64;
                            let sb = (y[nb] as i64 - y[bu] as i64) as f64
                                / (x[nb] as i64 - x[bu] as i64) as f64;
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
        if n > 80 {
            let mut xmin = xs[0];
            let mut xmax = xs[0];
            let mut ymin = ys[0];
            let mut ymax = ys[0];
            for i in 1..n {
                let vx = xs[i];
                let vy = ys[i];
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
            self.size = sx.max(sy);
            if self.size > 0 {
                self.z.resize(self.count, 0);
                self.prevz.resize(self.count, -1);
                self.nextz.resize(self.count, -1);
                self.hashed = true;
            }
        }
        self.earcut_linked(outer, 0);
    }
}

thread_local! {
    static EARCUT: RefCell<EarcutState> = RefCell::new(EarcutState::new());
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

struct SweepState {
    xs: Vec<i64>,
    ys: Vec<i64>,
    exmins: Vec<i64>,
    exmaxs: Vec<i64>,
    order: Vec<usize>,
}

impl SweepState {
    fn new() -> Self {
        Self {
            xs: Vec::with_capacity(64),
            ys: Vec::with_capacity(64),
            exmins: Vec::with_capacity(32),
            exmaxs: Vec::with_capacity(32),
            order: Vec::with_capacity(32),
        }
    }

    #[inline(always)]
    fn adj_spike(ax: i64, ay: i64, bx: i64, by: i64, cx: i64, cy: i64, o: i32) -> bool {
        o == 0 && det_sign(bx - ax, cx - bx, -(by - ay), cy - by) < 0
    }

    /// Expects `xs[0..2*n]` and `ys[0..2*n]` populated (cyclic copy).
    /// `budget < 0` means default `(64 * n) + 1024` (and enables n=3/4 fast paths).
    /// Returns: 0 = false, 1 = true, -1 = budget exceeded (None).
    fn run_sweep(&mut self, n: usize, budget_in: i64) -> i32 {
        if n < 3 {
            return 0;
        }
        let xs = &self.xs;
        let ys = &self.ys;
        if budget_in < 0 && n == 3 {
            return if orient(xs[0], ys[0], xs[1], ys[1], xs[2], ys[2]) == 0 {
                1
            } else {
                0
            };
        }
        if budget_in < 0 && n == 4 {
            let (x0, y0) = (xs[0], ys[0]);
            let (x1, y1) = (xs[1], ys[1]);
            let (x2, y2) = (xs[2], ys[2]);
            let (x3, y3) = (xs[3], ys[3]);
            let o0 = orient(x0, y0, x1, y1, x2, y2);
            let o1 = orient(x1, y1, x2, y2, x3, y3);
            let o2 = orient(x2, y2, x3, y3, x0, y0);
            let o3 = orient(x3, y3, x0, y0, x1, y1);
            if (o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0) || (o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0) {
                return 0;
            }
            if Self::adj_spike(x0, y0, x1, y1, x2, y2, o0)
                || Self::adj_spike(x1, y1, x2, y2, x3, y3, o1)
                || Self::adj_spike(x2, y2, x3, y3, x0, y0, o2)
                || Self::adj_spike(x3, y3, x0, y0, x1, y1, o3)
                || segments_intersect(x0, y0, x1, y1, x2, y2, x3, y3)
                || segments_intersect(x1, y1, x2, y2, x3, y3, x0, y0)
            {
                return 1;
            }
            return 0;
        }

        // Adjacent spikes first (exact match to OCaml: checked before budget sweep).
        for e in 0..n {
            let ax = xs[e];
            let ay = ys[e];
            let bx = xs[e + 1];
            let by = ys[e + 1];
            let cx = xs[e + 2];
            let cy = ys[e + 2];
            let o = orient(ax, ay, bx, by, cx, cy);
            if Self::adj_spike(ax, ay, bx, by, cx, cy, o) {
                return 1;
            }
        }

        let budget = if budget_in < 0 {
            (64 * n as i64) + 1024
        } else {
            budget_in
        };
        self.exmins.clear();
        self.exmaxs.clear();
        self.order.clear();
        for e in 0..n {
            let a = self.xs[e];
            let b = self.xs[e + 1];
            if a <= b {
                self.exmins.push(a);
                self.exmaxs.push(b);
            } else {
                self.exmins.push(b);
                self.exmaxs.push(a);
            }
            self.order.push(e);
        }
        let exmins = &self.exmins;
        if n <= 24 {
            for i in 1..n {
                let key = self.order[i];
                let kmin = exmins[key];
                let mut j = i;
                while j > 0 && exmins[self.order[j - 1]] > kmin {
                    self.order[j] = self.order[j - 1];
                    j -= 1;
                }
                self.order[j] = key;
            }
        } else {
            self.order.sort_by_key(|&e| exmins[e]);
        }

        let xs = &self.xs;
        let ys = &self.ys;
        let exmins = &self.exmins;
        let exmaxs = &self.exmaxs;
        let order = &self.order;
        let mut work: i64 = 0;
        for i in 0..n {
            let e = order[i];
            let xmax = exmaxs[e];
            let mut j = i + 1;
            while j < n && exmins[order[j]] <= xmax {
                let f = order[j];
                work += 1;
                if work > budget {
                    return -1;
                }
                let adjacent = (e + 1 == f)
                    || (f + 1 == e)
                    || (e == 0 && f == n - 1)
                    || (f == 0 && e == n - 1);
                if !adjacent
                    && segments_intersect(
                        xs[e],
                        ys[e],
                        xs[e + 1],
                        ys[e + 1],
                        xs[f],
                        ys[f],
                        xs[f + 1],
                        ys[f + 1],
                    )
                {
                    return 1;
                }
                j += 1;
            }
        }
        0
    }
}

thread_local! {
    static SWEEP: RefCell<SweepState> = RefCell::new(SweepState::new());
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
    SWEEP.with(|cell| {
        let mut st = cell.borrow_mut();
        st.xs.resize(2 * n, 0);
        st.ys.resize(2 * n, 0);
        for i in 0..n {
            let x = (xs_in[i] >> 1) as i64;
            let y = (ys_in[i] >> 1) as i64;
            st.xs[i] = x;
            st.ys[i] = y;
            st.xs[n + i] = x;
            st.ys[n + i] = y;
        }
        st.run_sweep(n, budget)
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
    SWEEP.with(|cell| {
        let mut st = cell.borrow_mut();
        st.xs.clear();
        st.ys.clear();
        for i in 0..n0 {
            let x = xs_in[i] as i64;
            let y = ys_in[i] as i64;
            let l = st.xs.len();
            if l == 0 || st.xs[l - 1] != x || st.ys[l - 1] != y {
                st.xs.push(x);
                st.ys.push(y);
            }
        }
        while st.xs.len() > 1 {
            let last = st.xs.len() - 1;
            if st.xs[0] == st.xs[last] && st.ys[0] == st.ys[last] {
                st.xs.pop();
                st.ys.pop();
            } else {
                break;
            }
        }
        let n = st.xs.len();
        if n < 3 {
            return 0;
        }
        st.xs.resize(2 * n, 0);
        st.ys.resize(2 * n, 0);
        for i in 0..n {
            st.xs[n + i] = st.xs[i];
            st.ys[n + i] = st.ys[i];
        }
        st.run_sweep(n, budget)
    })
}

// =============================================================================
// 3. Douglas-Peucker simplification (exact match to spatial/geom/simplify.ml)
// =============================================================================

struct SimplifyState {
    stack: Vec<(usize, usize)>,
    keep: Vec<u8>,
    kept_idx: Vec<usize>,
}

impl SimplifyState {
    fn new() -> Self {
        Self {
            stack: Vec::with_capacity(64),
            keep: Vec::with_capacity(64),
            kept_idx: Vec::with_capacity(64),
        }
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
            if d > tol2 { d } else { -1.0 }
        }
    }

    fn dp(&mut self, tol2: f64, xs: &[i32], ys: &[i32], n_wrap: usize, i0: usize, i1: usize) {
        self.stack.clear();
        self.stack.push((i0, i1));
        while let Some((a, b)) = self.stack.pop() {
            let ia = if a == n_wrap { 0 } else { a };
            let ib = if b == n_wrap { 0 } else { b };
            let mut best: isize = -1;
            let mut best_d: f64 = -1.0;
            for i in (a + 1)..b {
                let ii = if i == n_wrap { 0 } else { i };
                let d = Self::badness(tol2, xs, ys, ii, ia, ib);
                if d > best_d {
                    best_d = d;
                    best = i as isize;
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
    SIMPLIFY.with(|cell| {
        let mut st = cell.borrow_mut();
        st.keep.clear();
        st.keep.resize(n, 0);
        st.keep[0] = 1;
        st.keep[n - 1] = 1;
        st.dp(tol2, xs, ys, usize::MAX, 0, n - 1);
        let mut w = 0usize;
        for i in 0..n {
            if st.keep[i] != 0 {
                out[w] = ((i as isize) << 1) | 1;
                w += 1;
            }
        }
        w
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
        let mut st = cell.borrow_mut();
        let mut far = 0usize;
        let mut far_d = -1.0f64;
        for i in 1..n {
            let d = SimplifyState::dist2(xs, ys, i, 0, 0);
            if d > far_d {
                far_d = d;
                far = i;
            }
        }
        let k = far;
        st.keep.clear();
        st.keep.resize(n + 1, 0);
        st.keep[0] = 1;
        st.keep[k] = 1;
        st.keep[n] = 1;
        st.dp(tol2, xs, ys, n, 0, k);
        st.dp(tol2, xs, ys, n, k, n);
        st.keep[n] = 0;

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
        st.kept_idx.clear();
        for i in 0..n {
            if st.keep[i] != 0 {
                st.kept_idx.push(i);
            }
        }
        let count = st.kept_idx.len();
        let kept_nonzero = if count >= 3 {
            let k0 = st.kept_idx[0];
            let kx0 = xs[k0] as i64;
            let ky0 = ys[k0] as i64;
            let mut sum: i128 = 0;
            for j in 1..count - 1 {
                let a = st.kept_idx[j];
                let b = st.kept_idx[j + 1];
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
            for (w, &i) in st.kept_idx.iter().enumerate() {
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
                let d = (dx * ((ys[i] as i64 - y0) as f64) - dy * ((xs[i] as i64 - x0) as f64)).abs();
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
    })
}

// =============================================================================
// 4. Sutherland-Hodgman polygon clipping (exact match to spatial/geom/clip.ml)
// =============================================================================

#[inline(always)]
fn round_div(n: i64, d: i64) -> i64 {
    let q = if n >= 0 { n / d } else { -((-n + d - 1) / d) };
    let r = n - q * d;
    if 2 * r >= d { q + 1 } else { q }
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
    if v < lo { lo } else if v > hi { hi } else { v }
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
            2 => (clamp_i64(xmin, xmax, crossing_y(ax, ay, bx, by, ymin)), ymin),
            _ => (clamp_i64(xmin, xmax, crossing_y(ax, ay, bx, by, ymax)), ymax),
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
            let src = if i == 0 { (n - 1) as i32 } else { (i - 1) as i32 };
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
            st.w1.push((wxs[i] >> 1) as i64, (wys[i] >> 1) as i64, (wsrc[i] >> 1) as i32);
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
        if x < bxmin { bxmin = x; }
        if x > bxmax { bxmax = x; }
        if y < bymin { bymin = y; }
        if y > bymax { bymax = y; }
    }
    if (bxmax as i64) < xmin || (bxmin as i64) > xmax || (bymax as i64) < ymin || (bymin as i64) > ymax {
        return 0;
    }
    CLIP.with(|cell| {
        let st = &mut *cell.borrow_mut();
        st.w1.clear();
        for i in 0..cn {
            let src = if i == 0 { (cn - 1) as i32 } else { (i - 1) as i32 };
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
