//! Writer of the cell pack ([`cch::cells`], format 3) from a monolithic
//! routing pack: per profile group, the cut of its separator tree into
//! cells, the skeleton T and the hybrid defaults (optional); the geometry
//! chunks; the manifest.

use cch::cells::{
    CELL_MAGIC, DEFAULTS_MAGIC, E_BWD, E_FWD, E_SOURCE_LOW, GEOM_MAGIC, MANIFEST_MAGIC, SIZE_CELLS, SIZE_CHUNKS, SIZE_EDGES, SIZE_GEOMS,
    SIZE_GROUPS, SIZE_HYBRID, SIZE_MAX_EDGE_POINTS, SIZE_METRICS, SIZE_POINTS, SIZE_SEGMENTS, SIZES, SKELETON_MAGIC, VERSION, hash64,
};
use cch::flat::Writer;
use cch::pack::Pack;
use cch::{Cch, INF, INVALID, Metric, SeparatorTree};
use std::collections::BTreeMap;

/// Cells: rank ranges made of whole consecutive sibling subtrees of at most
/// `max` ranks in total (a single subtree may be larger only if it is a
/// leaf of the tree). Ascending, disjoint; the other ranks are T.
pub fn choose_cells(tree: &SeparatorTree, max: u32) -> Vec<(u32, u32)> {
    let k = tree.len();
    let mut out = Vec::new();
    if k == 0 {
        return out;
    }
    let mut children: Vec<Vec<u32>> = vec![Vec::new(); k];
    for i in 1..k {
        children[tree.parent[i] as usize].push(i as u32);
    }
    let size = |i: u32| tree.end[i as usize] - tree.begin[i as usize];
    if size(0) <= max || children[0].is_empty() {
        out.push((tree.begin[0], tree.end[0]));
        return out;
    }
    // Tree nodes too large to be in a cell: their own ranks go to T.
    let mut stack = vec![0u32];
    let mut found: Vec<(u32, u32)> = Vec::new();
    while let Some(i) = stack.pop() {
        let mut cur: Option<(u32, u32)> = None;
        for &c in &children[i as usize] {
            let (b, e) = (tree.begin[c as usize], tree.end[c as usize]);
            if size(c) <= max || children[c as usize].is_empty() {
                match cur {
                    Some((cb, ce)) if ce == b && e - cb <= max => cur = Some((cb, e)),
                    _ => {
                        if let Some(r) = cur.take() {
                            found.push(r);
                        }
                        cur = Some((b, e));
                    }
                }
            } else {
                if let Some(r) = cur.take() {
                    found.push(r);
                }
                stack.push(c);
            }
        }
        if let Some(r) = cur {
            found.push(r);
        }
    }
    found.sort_unstable();
    out.extend(found.into_iter().filter(|r| r.0 < r.1));
    out
}

/// Figures of the cut of one group, for the reports.
#[derive(Clone, Debug, Default)]
pub struct GroupStats {
    /// Its metrics' names.
    pub metrics: Vec<String>,
    /// Vertices of its topology.
    pub nodes: usize,
    /// Cell count.
    pub cells: usize,
    /// T vertices and arcs.
    pub t_nodes: usize,
    /// See `t_nodes`.
    pub t_arcs: usize,
    /// T chunk bytes.
    pub t_bytes: usize,
    /// Bytes of T's geometry chunks.
    pub t_geom_bytes: usize,
    /// Bytes of the hybrid defaults (its metrics; one chunk each).
    pub ext_bytes: usize,
    /// Per cell: vertices, boundary vertices, arcs, bytes, contribution
    /// pairs, bytes of its geometry chunks.
    pub per_cell: Vec<[usize; 6]>,
}

/// Figures of a cut, for the reports.
#[derive(Clone, Debug, Default)]
pub struct CellStats {
    /// Per group.
    pub groups: Vec<GroupStats>,
    /// Geometry chunks and their bytes.
    pub geoms: usize,
    /// See `geoms`.
    pub geom_bytes: usize,
    /// Manifest bytes.
    pub manifest_bytes: usize,
}

/// The written files.
pub struct CellPack {
    /// The manifest file.
    pub manifest: Vec<u8>,
    /// The chunks file.
    pub chunks: Vec<u8>,
    /// Figures.
    pub stats: CellStats,
}

/// The routing data of the edges of one part, being collected.
#[derive(Default)]
struct EdgeData {
    end: Vec<u32>,
    arc: Vec<u32>,
    flags: Vec<u8>,
    w: Vec<Vec<u32>>,
}

impl EdgeData {
    fn write(&self, w: &mut Writer, profiles: &[&str]) {
        w.u32s("e_end", &self.end).u32s("e_arc", &self.arc).u8s("e_flags", &self.flags);
        for (p, name) in profiles.iter().enumerate() {
            w.u32s(&format!("e_w:{name}"), &self.w[p]);
        }
    }
}

/// The geometry of the edges of one chunk, being collected.
#[derive(Default)]
struct GeomData {
    len: Vec<u32>,
    mask: Vec<u32>,
    id: Vec<u32>,
    point: Vec<u32>,
    shape_first: Vec<u32>,
    shape_xy: Vec<f32>,
    snap_seg: Vec<u32>,
}

/// The cut of one group's topology.
struct GroupCut<'c> {
    cch: &'c Cch<'c>,
    cells: Vec<(u32, u32)>,
    cell_of: Vec<u32>,
    t_ranks: Vec<u32>,
    t_local: Vec<u32>,
    t_first: Vec<u32>,
    t_head: Vec<u32>,
    /// Per cell: upward CSR (local handles) and boundary (T-local).
    c_first: Vec<Vec<u32>>,
    c_head: Vec<Vec<u32>>,
    boundary: Vec<Vec<u32>>,
}

fn cut<'c>(cch: &'c Cch<'c>, max_cell: u32) -> GroupCut<'c> {
    let n = cch.node_count();
    let cells = choose_cells(&cch.tree, max_cell.max(1));
    let mut cell_of = vec![INVALID; n];
    for (c, &(b, e)) in cells.iter().enumerate() {
        for r in b..e {
            cell_of[r as usize] = c as u32;
        }
    }
    let t_ranks: Vec<u32> = (0..n as u32).filter(|&r| cell_of[r as usize] == INVALID).collect();
    let mut t_local = vec![INVALID; n];
    for (i, &r) in t_ranks.iter().enumerate() {
        t_local[r as usize] = i as u32;
    }
    let mut t_first = vec![0u32];
    let mut t_head = Vec::new();
    for &r in &t_ranks {
        for a in cch.up_arcs(r) {
            let h = cch.up_head[a];
            assert!(t_local[h as usize] != INVALID, "an arc of T leaves T");
            t_head.push(t_local[h as usize]);
        }
        t_first.push(t_head.len() as u32);
    }
    let (mut c_first, mut c_head, mut bounds) = (Vec::new(), Vec::new(), Vec::new());
    for (c, &(b, e)) in cells.iter().enumerate() {
        let k = e - b;
        let mut boundary: Vec<u32> = Vec::new();
        for r in b..e {
            for a in cch.up_arcs(r) {
                let h = cch.up_head[a];
                if cell_of[h as usize] != c as u32 {
                    assert!(t_local[h as usize] != INVALID, "an arc joins two cells");
                    assert!(h >= e, "a boundary vertex below its cell");
                    boundary.push(t_local[h as usize]);
                }
            }
        }
        boundary.sort_unstable();
        boundary.dedup();
        let mut first = vec![0u32];
        let mut head = Vec::new();
        for r in b..e {
            for a in cch.up_arcs(r) {
                let h = cch.up_head[a];
                head.push(if cell_of[h as usize] == c as u32 { h - b } else { k + boundary.binary_search(&t_local[h as usize]).unwrap() as u32 });
            }
            first.push(head.len() as u32);
        }
        c_first.push(first);
        c_head.push(head);
        bounds.push(boundary);
    }
    GroupCut { cch, cells, cell_of, t_ranks, t_local, t_first, t_head, c_first, c_head, boundary: bounds }
}

impl GroupCut<'_> {
    /// The part (0: T, `c + 1`: cell `c`) of rank pair `(ru, rv)` of an edge.
    fn part_of(&self, ru: u32, rv: u32) -> u32 {
        let (cu, cv) = (self.cell_of[ru as usize], self.cell_of[rv as usize]);
        assert!(cu == INVALID || cv == INVALID || cu == cv, "an edge joins two cells");
        let c = if cu != INVALID { cu } else { cv };
        if c == INVALID { 0 } else { c + 1 }
    }

    /// Local handle of rank `r` in part `part`.
    fn local(&self, part: u32, r: u32) -> u32 {
        if part == 0 {
            return self.t_local[r as usize];
        }
        let c = part as usize - 1;
        let (b, e) = self.cells[c];
        if r >= b && r < e { r - b } else { (e - b) + self.boundary[c].binary_search(&self.t_local[r as usize]).unwrap() as u32 }
    }

    /// The local arc of part `part` joining local handles `lo < hi`.
    fn arc(&self, part: u32, lo: u32, hi: u32) -> u32 {
        let (first, head) = if part == 0 { (&self.t_first, &self.t_head) } else { (&self.c_first[part as usize - 1], &self.c_head[part as usize - 1]) };
        let r = first[lo as usize] as usize..first[lo as usize + 1] as usize;
        let i = head[r.clone()].binary_search(&hi).expect("edge arc in its part");
        (r.start + i) as u32
    }

    /// Per metric of the group, the hybrid defaults: for each T arc, the
    /// best weight up and down through the cells' lower triangles.
    fn defaults(&self, weights: &[u32]) -> Vec<u32> {
        let cch = self.cch;
        let mut metric = Metric::new(cch);
        metric.customize(cch, weights).expect("customisation of the pack");
        let (t_first, t_head) = (&self.t_first, &self.t_head);
        let mut x = [INF, INF, INVALID, INVALID].repeat(t_head.len());
        for &(b, e) in &self.cells {
            for z in b..e {
                let arcs = cch.up_arcs(z);
                let from = cch.up_head[arcs.clone()].partition_point(|&h| h < e);
                let bs: Vec<(u32, usize)> = arcs.clone().skip(from).map(|a| (self.t_local[cch.up_head[a] as usize], a)).collect();
                for i in 0..bs.len() {
                    for j in i + 1..bs.len() {
                        let ((u, au), (v, av)) = (bs[i], bs[j]);
                        let r = t_first[u as usize] as usize..t_first[u as usize + 1] as usize;
                        let ta = r.start + t_head[r].binary_search(&v).expect("chordal T");
                        let (wu, wv) = (metric.w[au], metric.w[av]);
                        let up = wu[1].saturating_add(wv[0]);
                        let down = wv[1].saturating_add(wu[0]);
                        let s = &mut x[4 * ta..4 * ta + 4];
                        if up < s[0] {
                            s[0] = up;
                            s[2] = z;
                        }
                        if down < s[1] {
                            s[1] = down;
                            s[3] = z;
                        }
                    }
                }
            }
        }
        x
    }
}

/// Splits a monolithic pack into cells of at most `max_cell` vertices per
/// group; with `hybrid`, the default contributions of the cells per metric.
pub fn split(pack: &Pack, max_cell: u32, hybrid: bool) -> CellPack {
    let ng = pack.group_count();
    let nk = pack.metric_count();
    let ne = pack.edge_count();
    let profiles: Vec<&str> = pack.profiles.clone();
    let cuts: Vec<GroupCut> = pack.cchs.iter().map(|c| cut(c, max_cell)).collect();
    // Parts: per group, T then its cells.
    let mut first_part = Vec::with_capacity(ng);
    let mut np = 0u32;
    for c in &cuts {
        first_part.push(np);
        np += 1 + c.cells.len() as u32;
    }
    let group_profiles: Vec<Vec<usize>> = (0..ng).map(|g| (0..profiles.len()).filter(|&k| pack.metric_group[k] == g).collect()).collect();
    let group_mask: Vec<u32> = (0..ng).map(|g| (0..nk).filter(|&k| pack.metric_group[k] == g).fold(0, |m, k| m | 1 << k)).collect();
    // Each edge's key: its part in each group, or INVALID.
    let mut keys: Vec<Vec<u32>> = Vec::with_capacity(ne);
    for e in 0..ne {
        let [u, v] = pack.edge_ends[e];
        let [fa, ba] = pack.edge_arcs[e];
        let mut key = vec![INVALID; ng];
        for g in 0..ng {
            let open = |a: u32| a != INVALID && group_profiles[g].iter().any(|&k| pack.weights(k)[a as usize] != INF);
            if open(fa) || open(ba) {
                let cch = &pack.cchs[g];
                let (ru, rv) = (cch.rank[u as usize], cch.rank[v as usize]);
                assert!(ru != INVALID && rv != INVALID, "an edge of a group outside its topology");
                key[g] = first_part[g] + cuts[g].part_of(ru, rv);
            }
        }
        assert!(key.iter().any(|&p| p != INVALID), "an edge in no group");
        keys.push(key);
    }
    // Geometry chunks: one per key, ordered by the first part needing them.
    let mut by_key: BTreeMap<(u32, &[u32]), Vec<u32>> = BTreeMap::new();
    for (e, key) in keys.iter().enumerate() {
        let first = key.iter().copied().filter(|&p| p != INVALID).min().unwrap();
        by_key.entry((first, key)).or_default().push(e as u32);
    }
    let geom_edges: Vec<Vec<u32>> = by_key.values().cloned().collect();
    let geom_keys: Vec<&[u32]> = by_key.keys().map(|k| k.1).collect();
    let nq = geom_edges.len();
    let mut edge_geom = vec![(0u32, 0u32); ne];
    for (q, es) in geom_edges.iter().enumerate() {
        for (i, &e) in es.iter().enumerate() {
            edge_geom[e as usize] = (q as u32, i as u32);
        }
    }
    // Geometry of each part, and the local index of each edge in it.
    let mut part_geom: Vec<Vec<u32>> = vec![Vec::new(); np as usize];
    for (q, key) in geom_keys.iter().enumerate() {
        for &p in key.iter().filter(|&&p| p != INVALID) {
            part_geom[p as usize].push(q as u32);
        }
    }
    // Geometry data.
    let mut gdata: Vec<GeomData> = (0..nq).map(|_| GeomData { shape_first: vec![0], ..Default::default() }).collect();
    let mut max_points = 0u32;
    for (q, es) in geom_edges.iter().enumerate() {
        let gd = &mut gdata[q];
        for &e in es {
            gd.len.push(pack.edge_length[e as usize]);
            gd.mask.push(pack.edge_mask[e as usize]);
            gd.id.push(e);
            let pr = pack.points(e);
            gd.point.push(pr.start);
            max_points = max_points.max(pr.end - pr.start);
            for p in pr {
                let (x, y) = pack.point(p);
                gd.shape_xy.extend_from_slice(&[x as f32, y as f32]);
            }
            gd.shape_first.push((gd.shape_xy.len() / 2) as u32);
        }
    }
    // Segments, in the pack's (Hilbert) order; boxes and masks of cells.
    let total_cells: usize = cuts.iter().map(|c| c.cells.len()).sum();
    let mut bbox = vec![[f32::INFINITY, f32::INFINITY, f32::NEG_INFINITY, f32::NEG_INFINITY]; total_cells];
    let mut cmask = vec![0u32; total_cells];
    let mut first_cell = Vec::with_capacity(ng);
    let mut acc = 0usize;
    for c in &cuts {
        first_cell.push(acc);
        acc += c.cells.len();
    }
    for (i, &s) in pack.snap_seg.iter().enumerate() {
        let e = pack.seg_edge[i] as usize;
        let (q, le) = edge_geom[e];
        let gd = &mut gdata[q as usize];
        gd.snap_seg.push(gd.shape_first[le as usize] + (s - pack.shape_first[e]));
        for g in 0..ng {
            let p = keys[e][g];
            if p == INVALID || p == first_part[g] {
                continue;
            }
            let c = first_cell[g] + (p - first_part[g] - 1) as usize;
            for pt in [s, s + 1] {
                let (x, y) = pack.point(pt);
                let (x, y) = (x as f32, y as f32);
                let b = &mut bbox[c];
                *b = [b[0].min(x), b[1].min(y), b[2].max(x), b[3].max(y)];
            }
            cmask[c] |= pack.edge_mask[e] & group_mask[g];
        }
    }
    // Routing data of each part's edges, in the part's edge order.
    let mut edata: Vec<EdgeData> = (0..np as usize).map(|p| {
        let g = first_part.iter().rposition(|&f| f as usize <= p).unwrap();
        EdgeData { w: vec![Vec::new(); group_profiles[g].len()], ..Default::default() }
    }).collect();
    for p in 0..np as usize {
        let g = first_part.iter().rposition(|&f| f as usize <= p).unwrap();
        let cutg = &cuts[g];
        let cch = &pack.cchs[g];
        let lp = p as u32 - first_part[g];
        for &q in &part_geom[p] {
            for &e in &geom_edges[q as usize] {
                let [u, v] = pack.edge_ends[e as usize];
                let (ru, rv) = (cch.rank[u as usize], cch.rank[v as usize]);
                let (lu, lv) = (cutg.local(lp, ru), cutg.local(lp, rv));
                let arc = if ru == rv { INVALID } else if ru < rv { cutg.arc(lp, lu, lv) } else { cutg.arc(lp, lv, lu) };
                let [fa, ba] = pack.edge_arcs[e as usize];
                let open = |a: u32| a != INVALID && group_profiles[g].iter().any(|&k| pack.weights(k)[a as usize] != INF);
                let mut flags = 0u8;
                if ru < rv {
                    flags |= E_SOURCE_LOW;
                }
                if open(fa) {
                    flags |= E_FWD;
                }
                if open(ba) {
                    flags |= E_BWD;
                }
                let ed = &mut edata[p];
                ed.end.extend_from_slice(&[lu, lv]);
                ed.arc.push(arc);
                ed.flags.push(flags);
                for (s, &k) in group_profiles[g].iter().enumerate() {
                    let wt = pack.weights(k);
                    let x = |a: u32| if a == INVALID { INF } else { wt[a as usize] };
                    ed.w[s].extend_from_slice(&[x(fa), x(ba)]);
                }
            }
        }
    }
    // Chunks: per group, per part (T, then cells), the geometry chunks it is
    // the first to need, then its routing chunk; then the defaults.
    let mut chunks: Vec<Vec<u8>> = Vec::new();
    let mut part_chunk = vec![0u32; np as usize];
    let mut geom_chunk = vec![INVALID; nq];
    let mut stats = CellStats { geoms: nq, ..Default::default() };
    let metric_names: Vec<String> = profiles.iter().map(|s| s.to_string()).chain(std::iter::once("length_dm".into())).collect();
    let mut defaults_chunk = vec![INVALID; nk];
    let mut cell_stats: Vec<u32> = Vec::with_capacity(4 * total_cells);
    for g in 0..ng {
        let cutg = &cuts[g];
        let gprof: Vec<&str> = group_profiles[g].iter().map(|&k| profiles[k]).collect();
        let mut gs = GroupStats {
            metrics: (0..nk).filter(|&k| pack.metric_group[k] == g).map(|k| metric_names[k].clone()).collect(),
            nodes: cutg.cch.node_count(),
            cells: cutg.cells.len(),
            t_nodes: cutg.t_ranks.len(),
            t_arcs: cutg.t_head.len(),
            ..Default::default()
        };
        for lp in 0..=cutg.cells.len() {
            let p = first_part[g] as usize + lp;
            for &q in &part_geom[p] {
                if geom_chunk[q as usize] != INVALID {
                    continue;
                }
                let gd = &gdata[q as usize];
                let mut w = Writer::new(GEOM_MAGIC, VERSION);
                w.u32s("head", &[q, gd.len.len() as u32])
                    .u32s("e_len", &gd.len)
                    .u32s("e_mask", &gd.mask)
                    .u32s("e_id", &gd.id)
                    .u32s("e_point", &gd.point)
                    .u32s("shape_first", &gd.shape_first)
                    .f32s("shape_xy", &gd.shape_xy)
                    .u32s("snap_seg", &gd.snap_seg);
                let b = w.finish();
                stats.geom_bytes += b.len();
                geom_chunk[q as usize] = chunks.len() as u32;
                chunks.push(b);
            }
            let ed = &edata[p];
            let ne_p = ed.arc.len() as u32;
            let bytes = if lp == 0 {
                let mut w = Writer::new(SKELETON_MAGIC, VERSION);
                let mut bfirst = vec![0u32];
                let mut bound = Vec::new();
                for b in &cutg.boundary {
                    bound.extend_from_slice(b);
                    bfirst.push(bound.len() as u32);
                }
                w.u32s("head", &[g as u32, ne_p])
                    .u32s("rank", &cutg.t_ranks)
                    .u32s("up_first_out", &cutg.t_first)
                    .u32s("up_head", &cutg.t_head)
                    .u32s("boundary_first", &bfirst)
                    .u32s("boundary", &bound);
                ed.write(&mut w, &gprof);
                let b = w.finish();
                gs.t_bytes = b.len();
                gs.t_geom_bytes = part_geom[p].iter().map(|&q| chunks[geom_chunk[q as usize] as usize].len()).sum();
                b
            } else {
                let c = lp - 1;
                let (b, e) = cutg.cells[c];
                let k = e - b;
                let (first, head) = (&cutg.c_first[c], &cutg.c_head[c]);
                let mut w = Writer::new(CELL_MAGIC, VERSION);
                w.u32s("head", &[g as u32, c as u32, b, k, cutg.boundary[c].len() as u32, ne_p]).u32s("up_first_out", first).u32s("up_head", head);
                ed.write(&mut w, &gprof);
                let bytes = w.finish();
                // Contribution pairs (as the runtime derives them), for the report.
                let mut pairs: Vec<(u32, u32)> = Vec::new();
                for x in 0..k as usize {
                    let bs: Vec<u32> = head[first[x] as usize..first[x + 1] as usize].iter().copied().filter(|&h| h >= k).collect();
                    for i in 0..bs.len() {
                        for j in i + 1..bs.len() {
                            pairs.push((bs[i], bs[j]));
                        }
                    }
                }
                pairs.sort_unstable();
                pairs.dedup();
                let geom_all: usize = part_geom[p].iter().map(|&q| chunks[geom_chunk[q as usize] as usize].len()).sum();
                gs.per_cell.push([k as usize, cutg.boundary[c].len(), head.len(), bytes.len(), pairs.len(), geom_all]);
                cell_stats.extend_from_slice(&[k, cutg.boundary[c].len() as u32, head.len() as u32, ne_p]);
                bytes
            };
            part_chunk[p] = chunks.len() as u32;
            chunks.push(bytes);
        }
        stats.groups.push(gs);
    }
    if hybrid {
        for k in 0..nk {
            let g = pack.metric_group[k];
            let x = cuts[g].defaults(pack.weights(k));
            let mut w = Writer::new(DEFAULTS_MAGIC, VERSION);
            w.u32s("ext", &x);
            let b = w.finish();
            stats.groups[g].ext_bytes += b.len();
            defaults_chunk[k] = chunks.len() as u32;
            chunks.push(b);
        }
    }
    assert!(geom_chunk.iter().all(|&c| c != INVALID), "a geometry chunk no part needs");
    // Chunks file: the chunks one after the other (each is copied into an
    // aligned buffer when loaded).
    let mut file = Vec::new();
    let mut offsets = Vec::with_capacity(chunks.len() + 1);
    let mut hashes = Vec::with_capacity(2 * chunks.len());
    for ch in &chunks {
        offsets.push(file.len() as f64);
        let h = hash64(ch);
        hashes.extend_from_slice(&[h as u32, (h >> 32) as u32]);
        file.extend_from_slice(ch);
    }
    offsets.push(file.len() as f64);
    // Manifest.
    let mut sizes = vec![0u32; SIZES];
    sizes[SIZE_EDGES] = ne as u32;
    sizes[SIZE_POINTS] = (pack.shape_xy.len() / 2) as u32;
    sizes[SIZE_SEGMENTS] = pack.snap_seg.len() as u32;
    sizes[SIZE_METRICS] = nk as u32;
    sizes[SIZE_HYBRID] = hybrid as u32;
    sizes[SIZE_MAX_EDGE_POINTS] = max_points;
    sizes[SIZE_GROUPS] = ng as u32;
    sizes[SIZE_CELLS] = total_cells as u32;
    sizes[SIZE_GEOMS] = nq as u32;
    sizes[SIZE_CHUNKS] = chunks.len() as u32;
    let mut names = Vec::new();
    for p in &profiles {
        names.extend_from_slice(p.as_bytes());
        names.push(b'\n');
    }
    let metric_group: Vec<u32> = pack.metric_group.iter().map(|&g| g as u32).collect();
    let group: Vec<u32> = (0..ng)
        .flat_map(|g| [cuts[g].cch.node_count() as u32, cuts[g].t_ranks.len() as u32, cuts[g].t_head.len() as u32, first_cell[g] as u32, cuts[g].cells.len() as u32, first_part[g]])
        .collect();
    let cell_rank: Vec<u32> = cuts.iter().flat_map(|c| c.cells.iter().flat_map(|&(b, e)| [b, e])).collect();
    let cell_bbox: Vec<f32> = bbox.iter().flatten().copied().collect();
    let mut pg_first = vec![0u32];
    let mut pg = Vec::new();
    for p in &part_geom {
        pg.extend_from_slice(p);
        pg_first.push(pg.len() as u32);
    }
    let geom_n: Vec<u32> = geom_edges.iter().map(|e| e.len() as u32).collect();
    let mut w = Writer::new(MANIFEST_MAGIC, VERSION);
    w.f64s("frame", &pack.frame)
        .u8s("profiles", &names)
        .u32s("sizes", &sizes)
        .u32s("metric_group", &metric_group)
        .u32s("group", &group)
        .u32s("cell_rank", &cell_rank)
        .f32s("cell_bbox", &cell_bbox)
        .u32s("cell_mask", &cmask)
        .u32s("cell_stats", &cell_stats)
        .u32s("part_chunk", &part_chunk)
        .u32s("part_geom_first", &pg_first)
        .u32s("part_geom", &pg)
        .u32s("geom_chunk", &geom_chunk)
        .u32s("geom_edges", &geom_n)
        .u32s("defaults_chunk", &defaults_chunk)
        .f64s("chunk_offset", &offsets)
        .u32s("chunk_hash", &hashes);
    let manifest = w.finish();
    stats.manifest_bytes = manifest.len();
    CellPack { manifest, chunks: file, stats }
}
