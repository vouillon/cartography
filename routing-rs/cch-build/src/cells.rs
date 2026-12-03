//! Writer of the cell pack ([`cch::cells`]) from a version-1 routing pack:
//! the cut of the separator tree into cells, the skeleton T, the chunks, the
//! manifest and, optionally, the hybrid defaults.

use cch::cells::{
    E_BWD, E_FWD, E_SOURCE_LOW, MANIFEST_MAGIC, SIZE_CELLS, SIZE_EDGES, SIZE_HYBRID, SIZE_MAX_EDGE_POINTS, SIZE_METRICS, SIZE_POINTS,
    SIZE_RANKS, SIZE_SEGMENTS, SIZE_T_ARCS, SIZE_T_NODES, SIZES, SKELETON_MAGIC, VERSION, CELL_MAGIC, DEFAULTS_MAGIC, hash64,
};
use cch::flat::Writer;
use cch::pack::Pack;
use cch::{INF, INVALID, Metric, SeparatorTree};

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

/// Figures of a cut, for the reports.
#[derive(Clone, Debug, Default)]
pub struct CellStats {
    /// Cell count.
    pub cells: usize,
    /// T vertices and arcs.
    pub t_nodes: usize,
    /// See `t_nodes`.
    pub t_arcs: usize,
    /// T chunk bytes.
    pub t_bytes: usize,
    /// Bytes of the hybrid defaults (all metrics; one chunk each).
    pub ext_bytes: usize,
    /// Per cell: vertices, boundary vertices, arcs, bytes, contribution pairs.
    pub per_cell: Vec<[usize; 5]>,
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

/// The edges of one part, being collected.
#[derive(Default)]
struct EdgeData {
    end: Vec<u32>,
    arc: Vec<u32>,
    flags: Vec<u8>,
    len: Vec<u32>,
    w: Vec<Vec<u32>>,
    mask: Vec<u32>,
    id: Vec<u32>,
    point: Vec<u32>,
    shape_first: Vec<u32>,
    shape_xy: Vec<f32>,
    snap_seg: Vec<u32>,
}

impl EdgeData {
    fn new(profiles: usize) -> Self {
        EdgeData { w: vec![Vec::new(); profiles], shape_first: vec![0], ..Default::default() }
    }

    fn write(&self, w: &mut Writer, profiles: &[&str]) {
        w.u32s("e_end", &self.end).u32s("e_arc", &self.arc).u8s("e_flags", &self.flags).u32s("e_len", &self.len);
        for (p, name) in profiles.iter().enumerate() {
            w.u32s(&format!("e_w:{name}"), &self.w[p]);
        }
        w.u32s("e_mask", &self.mask)
            .u32s("e_id", &self.id)
            .u32s("e_point", &self.point)
            .u32s("shape_first", &self.shape_first)
            .f32s("shape_xy", &self.shape_xy)
            .u32s("snap_seg", &self.snap_seg);
    }
}

/// Splits a version-1 pack into cells of at most `max_cell` vertices; with
/// `hybrid`, T carries the default contributions of the cells per metric.
pub fn split(pack: &Pack, max_cell: u32, hybrid: bool) -> CellPack {
    let cch = &pack.cch;
    let n = cch.node_count();
    let cells = choose_cells(&cch.tree, max_cell.max(1));
    let m = cells.len();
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
    // T's upward graph.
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
    // Cells: local upward graphs and boundaries.
    struct CellData {
        first: Vec<u32>,
        head: Vec<u32>,
        boundary: Vec<u32>,
        edges: EdgeData,
    }
    let profiles: Vec<&str> = pack.profiles.clone();
    let np = profiles.len();
    let mut cdata: Vec<CellData> = Vec::with_capacity(m);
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
        cdata.push(CellData { first, head, boundary, edges: EdgeData::new(np) });
    }
    // Edges.
    let mut tedges = EdgeData::new(np);
    let ne = pack.edge_count();
    let mut edge_part = vec![0u32; ne]; // 0: T, c + 1: cell c
    let mut edge_local = vec![0u32; ne];
    let mut max_points = 0u32;
    for e in 0..ne {
        let [u, v] = pack.edge_ends[e];
        let (ru, rv) = (cch.rank[u as usize], cch.rank[v as usize]);
        let (cu, cv) = (cell_of[ru as usize], cell_of[rv as usize]);
        assert!(cu == INVALID || cv == INVALID || cu == cv, "an edge joins two cells");
        let c = if cu != INVALID { cu } else { cv };
        let local = |r: u32, cd: Option<&CellData>| -> u32 {
            match cd {
                None => t_local[r as usize],
                Some(cd) => {
                    let (b, e2) = cells[c as usize];
                    if r >= b && r < e2 { r - b } else { (e2 - b) + cd.boundary.binary_search(&t_local[r as usize]).unwrap() as u32 }
                }
            }
        };
        let cdr = if c == INVALID { None } else { Some(&cdata[c as usize]) };
        let (lu, lv) = (local(ru, cdr), local(rv, cdr));
        let arc = if ru == rv {
            INVALID
        } else {
            let (lo, hi) = if ru < rv { (lu, lv) } else { (lv, lu) };
            let (first, head): (&[u32], &[u32]) = match cdr {
                None => (&t_first, &t_head),
                Some(cd) => (&cd.first, &cd.head),
            };
            let r = first[lo as usize] as usize..first[lo as usize + 1] as usize;
            let i = head[r.clone()].binary_search(&hi).expect("edge arc in its part");
            (r.start + i) as u32
        };
        let ed: &mut EdgeData = if c == INVALID { &mut tedges } else { &mut cdata[c as usize].edges };
        let [fa, ba] = pack.edge_arcs[e];
        let mut flags = 0u8;
        if ru < rv {
            flags |= E_SOURCE_LOW;
        }
        if fa != INVALID {
            flags |= E_FWD;
        }
        if ba != INVALID {
            flags |= E_BWD;
        }
        edge_part[e] = if c == INVALID { 0 } else { c + 1 };
        edge_local[e] = ed.arc.len() as u32;
        ed.end.extend_from_slice(&[lu, lv]);
        ed.arc.push(arc);
        ed.flags.push(flags);
        ed.len.push(pack.edge_length[e]);
        for p in 0..np {
            let wt = pack.weights(p);
            let g = |a: u32| if a == INVALID { INF } else { wt[a as usize] };
            ed.w[p].extend_from_slice(&[g(fa), g(ba)]);
        }
        ed.mask.push(pack.edge_mask[e]);
        ed.id.push(e as u32);
        let pr = pack.points(e as u32);
        ed.point.push(pr.start);
        max_points = max_points.max(pr.end - pr.start);
        for p in pr {
            let (x, y) = pack.point(p);
            ed.shape_xy.extend_from_slice(&[x as f32, y as f32]);
        }
        ed.shape_first.push((ed.shape_xy.len() / 2) as u32);
    }
    // Segments, in the pack's (Hilbert) order; boxes and masks of cells.
    let mut bbox = vec![[f32::INFINITY, f32::INFINITY, f32::NEG_INFINITY, f32::NEG_INFINITY]; m];
    let mut cmask = vec![0u32; m];
    for (i, &s) in pack.snap_seg.iter().enumerate() {
        let e = pack.seg_edge[i] as usize;
        let part = edge_part[e];
        let ed = if part == 0 { &mut tedges } else { &mut cdata[part as usize - 1].edges };
        let le = edge_local[e] as usize;
        let ls = ed.shape_first[le] + (s - pack.shape_first[e]);
        ed.snap_seg.push(ls);
        if part > 0 {
            let c = part as usize - 1;
            for q in [s, s + 1] {
                let (x, y) = pack.point(q);
                let (x, y) = (x as f32, y as f32);
                let b = &mut bbox[c];
                *b = [b[0].min(x), b[1].min(y), b[2].max(x), b[3].max(y)];
            }
            cmask[c] |= pack.edge_mask[e];
        }
    }
    // Hybrid defaults: per metric, per T arc, the best cell triangle.
    let mut ext: Vec<Vec<u32>> = Vec::new();
    if hybrid {
        let mut metric = Metric::new(cch);
        for k in 0..pack.metric_count() {
            metric.customize(cch, pack.weights(k)).expect("customisation of the pack");
            let mut x = vec![INF, INF, INVALID, INVALID].repeat(t_head.len());
            for &(b, e) in &cells {
                for z in b..e {
                    let arcs = cch.up_arcs(z);
                    let from = cch.up_head[arcs.clone()].partition_point(|&h| h < e);
                    let bs: Vec<(u32, usize)> = arcs.clone().skip(from).map(|a| (t_local[cch.up_head[a] as usize], a)).collect();
                    for i in 0..bs.len() {
                        for j in i + 1..bs.len() {
                            let ((u, au), (v, av)) = (bs[i], bs[j]);
                            let r = t_first[u as usize] as usize..t_first[u as usize + 1] as usize;
                            let ta = r.start + t_head[r].binary_search(&v).expect("chordal T");
                            let wu = metric.w[au];
                            let wv = metric.w[av];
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
            ext.push(x);
        }
    }
    // Chunks.
    let mut chunks: Vec<Vec<u8>> = Vec::with_capacity(m + 1);
    let mut stats = CellStats { cells: m, t_nodes: t_ranks.len(), t_arcs: t_head.len(), ..Default::default() };
    {
        let mut w = Writer::new(SKELETON_MAGIC, VERSION);
        let mut bfirst = vec![0u32];
        let mut bound = Vec::new();
        for cd in &cdata {
            bound.extend_from_slice(&cd.boundary);
            bfirst.push(bound.len() as u32);
        }
        w.u32s("rank", &t_ranks).u32s("up_first_out", &t_first).u32s("up_head", &t_head).u32s("boundary_first", &bfirst).u32s("boundary", &bound);
        tedges.write(&mut w, &profiles);
        chunks.push(w.finish());
        stats.t_bytes = chunks[0].len();
    }
    for (c, cd) in cdata.iter().enumerate() {
        let (b, e) = cells[c];
        let mut w = Writer::new(CELL_MAGIC, VERSION);
        w.u32s("head", &[c as u32, b, e - b, cd.boundary.len() as u32]).u32s("up_first_out", &cd.first).u32s("up_head", &cd.head);
        cd.edges.write(&mut w, &profiles);
        let bytes = w.finish();
        // Contribution pairs (as the runtime derives them), for the report.
        let k = e - b;
        let mut pairs: Vec<(u32, u32)> = Vec::new();
        for x in 0..k as usize {
            let hs = &cd.head[cd.first[x] as usize..cd.first[x + 1] as usize];
            let bs: Vec<u32> = hs.iter().copied().filter(|&h| h >= k).collect();
            for i in 0..bs.len() {
                for j in i + 1..bs.len() {
                    pairs.push((bs[i], bs[j]));
                }
            }
        }
        pairs.sort_unstable();
        pairs.dedup();
        stats.per_cell.push([k as usize, cd.boundary.len(), cd.head.len(), bytes.len(), pairs.len()]);
        chunks.push(bytes);
    }
    // The defaults, one chunk per metric, after the cells.
    for x in &ext {
        let mut w = Writer::new(DEFAULTS_MAGIC, VERSION);
        w.u32s("ext", x);
        let b = w.finish();
        stats.ext_bytes += b.len();
        chunks.push(b);
    }
    // Chunks file: the chunks one after the other (each is copied into an
    // aligned buffer when loaded).
    let mut file = Vec::new();
    let mut offsets = Vec::with_capacity(m + 2);
    let mut hashes = Vec::with_capacity(2 * (m + 1));
    for ch in &chunks {
        offsets.push(file.len() as f64);
        let h = hash64(ch);
        hashes.extend_from_slice(&[h as u32, (h >> 32) as u32]);
        file.extend_from_slice(ch);
    }
    offsets.push(file.len() as f64);
    // Manifest.
    let mut sizes = vec![0u32; SIZES];
    sizes[SIZE_RANKS] = n as u32;
    sizes[SIZE_CELLS] = m as u32;
    sizes[SIZE_T_NODES] = t_ranks.len() as u32;
    sizes[SIZE_T_ARCS] = t_head.len() as u32;
    sizes[SIZE_EDGES] = ne as u32;
    sizes[SIZE_POINTS] = (pack.shape_xy.len() / 2) as u32;
    sizes[SIZE_SEGMENTS] = pack.snap_seg.len() as u32;
    sizes[SIZE_METRICS] = pack.metric_count() as u32;
    sizes[SIZE_HYBRID] = hybrid as u32;
    sizes[SIZE_MAX_EDGE_POINTS] = max_points;
    let mut names = Vec::new();
    for p in &profiles {
        names.extend_from_slice(p.as_bytes());
        names.push(b'\n');
    }
    let cell_rank: Vec<u32> = cells.iter().flat_map(|&(b, e)| [b, e]).collect();
    let cell_bbox: Vec<f32> = bbox.iter().flatten().copied().collect();
    let cell_stats: Vec<u32> = (0..m).flat_map(|c| [stats.per_cell[c][0] as u32, stats.per_cell[c][1] as u32, stats.per_cell[c][2] as u32, cdata[c].edges.arc.len() as u32]).collect();
    let mut w = Writer::new(MANIFEST_MAGIC, VERSION);
    w.f64s("frame", &pack.frame)
        .u8s("profiles", &names)
        .u32s("sizes", &sizes)
        .u32s("cell_rank", &cell_rank)
        .f64s("chunk_offset", &offsets)
        .u32s("chunk_hash", &hashes)
        .f32s("cell_bbox", &cell_bbox)
        .u32s("cell_mask", &cmask)
        .u32s("cell_stats", &cell_stats);
    let manifest = w.finish();
    stats.manifest_bytes = manifest.len();
    CellPack { manifest, chunks: file, stats }
}
