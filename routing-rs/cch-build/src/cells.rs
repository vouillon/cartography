//! Writer of the cell pack ([`cch::cells`], format 6) from a monolithic
//! routing pack: per profile group, the cut of its separator tree into
//! cells (at most so many vertices and bytes each: the depth of the cut is
//! chosen per group), the skeleton T and the hybrid defaults (optional); the
//! geometry chunks (each stored once, its edges in Hilbert order, its
//! shapes as BP32 deltas on the 0.1 grid); the manifest.

use cch::bp32::{self, zigzag32};
use cch::cells::{
    CELL_MAGIC, DEFAULTS_MAGIC, E_BWD, E_FWD, E_SOURCE_LOW, GEOM_MAGIC, GEOM_VERSION,
    MANIFEST_MAGIC, MANIFEST_REVISION, MANIFEST_VERSION, QUANTUM_MM, SIZE_CELLS, SIZE_CHUNKS,
    SIZE_EDGES, SIZE_GEOM_VERSION, SIZE_GEOMS, SIZE_GROUPS, SIZE_HYBRID, SIZE_MANIFEST_REVISION,
    SIZE_MAX_EDGE_POINTS, SIZE_METRICS, SIZE_PART_VERSION, SIZE_POINTS, SIZE_SEGMENTS, SIZES,
    SKELETON_MAGIC, VERSION, gaps, grid_of, hash64, up_deltas,
};
use cch::flat::Writer;
use cch::pack::Pack;
use cch::{Cch, INF, INVALID, Metric, SeparatorTree};
use std::collections::BTreeMap;
use std::io::Write;

/// Cells: rank ranges made of whole consecutive sibling subtrees of at most
/// `max` ranks in total (a single subtree may be larger only if it is a
/// leaf of the tree). Ascending, disjoint; the other ranks are T.
pub fn choose_cells(tree: &SeparatorTree, max: u32) -> Vec<(u32, u32)> {
    choose_cells_by(tree, |b, e| e - b <= max)
}

/// Cells as [`choose_cells`], of rank ranges `[b, e)` small enough by
/// `fits(b, e)` (monotone: a range within a fitting one fits).
pub fn choose_cells_by(tree: &SeparatorTree, fits: impl Fn(u32, u32) -> bool) -> Vec<(u32, u32)> {
    let k = tree.len();
    let mut out = Vec::new();
    if k == 0 {
        return out;
    }
    let mut children: Vec<Vec<u32>> = vec![Vec::new(); k];
    for i in 1..k {
        children[tree.parent[i] as usize].push(i as u32);
    }
    let small = |i: u32| fits(tree.begin[i as usize], tree.end[i as usize]);
    if small(0) || children[0].is_empty() {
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
            if small(c) || children[c as usize].is_empty() {
                match cur {
                    Some((cb, ce)) if ce == b && fits(cb, e) => cur = Some((cb, e)),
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
    /// Directions of T arcs with a default (not infinite), all its metrics,
    /// and of all its T arcs (2 per arc and metric).
    pub ext_set: usize,
    /// See `ext_set`.
    pub ext_all: usize,
    /// Cell boxes.
    pub boxes: usize,
    /// Per cell: vertices, boundary vertices, arcs, bytes, contribution
    /// pairs, bytes with its geometry chunks.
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
    /// Geometry bytes a part of a later group shares with an earlier one
    /// (each chunk is stored once: format 5; format 4 had a copy per group).
    pub geom_shared_bytes: usize,
    /// Bytes of the copies made for the T of a later group, and of small
    /// shared chunks (under `SHARE_MIN`).
    pub geom_copy_bytes: usize,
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

/// The BP32 stream of `v`.
fn bp(v: &[u32]) -> Vec<u8> {
    let mut s = Vec::new();
    bp32::encode(v, &mut s);
    s
}

impl EdgeData {
    /// The edge sections (format 6 of the parts): the arcs (BP32 of `arc +
    /// 1`, 0 for a loop) and the loops' vertices (the ends of the other
    /// edges are their arc's), the flags, the weights.
    /// `first_out`, `head`: the part's upward CSR, against which the ends
    /// derived at load are checked here.
    fn write(&self, w: &mut Writer, profiles: &[&str], first_out: &[u32], head: &[u32]) {
        for (i, &a) in self.arc.iter().enumerate() {
            let (s, t) = (self.end[2 * i], self.end[2 * i + 1]);
            if a == INVALID {
                assert_eq!(s, t, "edge {i} without an arc is not a loop");
            } else {
                let tail = (first_out.partition_point(|&o| o <= a) - 1) as u32;
                let ends = if self.flags[i] & E_SOURCE_LOW != 0 {
                    (tail, head[a as usize])
                } else {
                    (head[a as usize], tail)
                };
                assert_eq!((s, t), ends, "edge {i}: its ends are not its arc's");
            }
        }
        let arcs: Vec<u32> = self.arc.iter().map(|&a| a.wrapping_add(1)).collect();
        let loops: Vec<u32> = (0..self.arc.len())
            .filter(|&i| self.arc[i] == INVALID)
            .map(|i| self.end[2 * i])
            .collect();
        w.u8s("e_arc", &bp(&arcs)).u8s("e_loop", &bp(&loops)).u8s(
            "e_flags",
            &bp(&self.flags.iter().map(|&f| f as u32).collect::<Vec<_>>()),
        );
        for (p, name) in profiles.iter().enumerate() {
            let ws: Vec<u32> = self.w[p].iter().map(|&x| x.wrapping_add(1)).collect();
            w.u8s(&format!("e_w:{name}"), &bp(&ws));
        }
    }
}

/// The 0-1-2-4 StreamVByte of `v`.
fn svb_bytes(v: &[u32]) -> Vec<u8> {
    let mut s = Vec::new();
    cch::svb::encode(v, &mut s);
    s
}

/// Geometry chunks shared between groups are stored once from this size up
/// (format 5); smaller ones get a copy next to each part needing them. 32
/// kB since format 6's geometry (16 kB before, on chunks about 4 times
/// larger): the copies cost file size, not route bytes, and save requests
/// (Île-de-France bicycle long, hybrid: 51 requests at 16 kB, 39 at 32 kB,
/// 85 with no copy; +1.5% of the file).
pub const SHARE_MIN: usize = 32768;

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

fn cut<'c>(cch: &'c Cch<'c>, cells: Vec<(u32, u32)>) -> GroupCut<'c> {
    let n = cch.node_count();
    let mut cell_of = vec![INVALID; n];
    for (c, &(b, e)) in cells.iter().enumerate() {
        for r in b..e {
            cell_of[r as usize] = c as u32;
        }
    }
    let t_ranks: Vec<u32> = (0..n as u32)
        .filter(|&r| cell_of[r as usize] == INVALID)
        .collect();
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
                head.push(if cell_of[h as usize] == c as u32 {
                    h - b
                } else {
                    k + boundary.binary_search(&t_local[h as usize]).unwrap() as u32
                });
            }
            first.push(head.len() as u32);
        }
        c_first.push(first);
        c_head.push(head);
        bounds.push(boundary);
    }
    GroupCut {
        cch,
        cells,
        cell_of,
        t_ranks,
        t_local,
        t_first,
        t_head,
        c_first,
        c_head,
        boundary: bounds,
    }
}

impl GroupCut<'_> {
    /// The part (0: T, `c + 1`: cell `c`) of rank pair `(ru, rv)` of an edge.
    fn part_of(&self, ru: u32, rv: u32) -> u32 {
        let (cu, cv) = (self.cell_of[ru as usize], self.cell_of[rv as usize]);
        assert!(
            cu == INVALID || cv == INVALID || cu == cv,
            "an edge joins two cells"
        );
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
        if r >= b && r < e {
            r - b
        } else {
            (e - b)
                + self.boundary[c]
                    .binary_search(&self.t_local[r as usize])
                    .unwrap() as u32
        }
    }

    /// The local arc of part `part` joining local handles `lo < hi`.
    fn arc(&self, part: u32, lo: u32, hi: u32) -> u32 {
        let (first, head) = if part == 0 {
            (&self.t_first, &self.t_head)
        } else {
            (
                &self.c_first[part as usize - 1],
                &self.c_head[part as usize - 1],
            )
        };
        let r = first[lo as usize] as usize..first[lo as usize + 1] as usize;
        let i = head[r.clone()]
            .binary_search(&hi)
            .expect("edge arc in its part");
        (r.start + i) as u32
    }

    /// Per metric of the group, the hybrid defaults: for each T arc, the
    /// best weight up and down through the cells' lower triangles.
    fn defaults(&self, weights: &[u32]) -> Vec<u32> {
        let cch = self.cch;
        let mut metric = Metric::new(cch);
        metric
            .customize(cch, weights)
            .expect("customisation of the pack");
        let (t_first, t_head) = (&self.t_first, &self.t_head);
        let mut x = [INF, INF, INVALID, INVALID].repeat(t_head.len());
        for &(b, e) in &self.cells {
            for z in b..e {
                let arcs = cch.up_arcs(z);
                let from = cch.up_head[arcs.clone()].partition_point(|&h| h < e);
                let bs: Vec<(u32, usize)> = arcs
                    .clone()
                    .skip(from)
                    .map(|a| (self.t_local[cch.up_head[a] as usize], a))
                    .collect();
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

/// The byte estimate of the cut: the bytes of a cell with its geometry
/// chunks, from its vertices, arcs and edges (an edge counts in the cell of
/// its lower end), in bytes per unit. The defaults are measured on the
/// chunks of the current format (Luxembourg and Île-de-France: see
/// `bench/m10-france.md`); [`Estimate::FORMAT5`] counted format 5's.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Estimate {
    /// Per vertex (`up_first_out`).
    pub vertex: f64,
    /// Per upward arc (`up_head`).
    pub arc: f64,
    /// Per edge, its routing data (`e_end`, `e_arc`, `e_flags`)...
    pub edge: f64,
    /// ... and per profile of the group (`e_w:<profile>`).
    pub profile: f64,
    /// Per edge, its geometry (lengths, ids, masks, point counts, anchors,
    /// the chunk's header shared out)...
    pub geom_edge: f64,
    /// ... per shape point...
    pub geom_point: f64,
    /// ... and per snapping segment.
    pub geom_seg: f64,
}

impl Estimate {
    /// Format 5's sizes (the estimate of format 5 and of format 6's first
    /// phase): geometry at 20 bytes per edge, 8 per point and 4 per segment.
    pub const FORMAT5: Estimate = Estimate {
        vertex: 4.0,
        arc: 4.0,
        edge: 13.0,
        profile: 8.0,
        geom_edge: 20.0,
        geom_point: 8.0,
        geom_seg: 4.0,
    };
}

impl Estimate {
    /// Format 6 before its phase 2: geometry about 7.8 bytes per edge and
    /// 2.85 per point after its first (Île-de-France: 7.3 in the edges'
    /// sections, 0.45 of chunk headers; Luxembourg 8.9), the routing data
    /// as format 5's `u32` arrays.
    pub const PHASE1: Estimate = Estimate {
        geom_edge: 5.0,
        geom_point: 2.85,
        geom_seg: 0.0,
        ..Estimate::FORMAT5
    };
}

impl Default for Estimate {
    /// The chunks of format 6 since its phase 2: the geometry as
    /// [`Estimate::PHASE1`]; the routing data compact (`cch part-sizes` on
    /// Luxembourg, Île-de-France and France: degrees 0.37 to 0.51 bytes per
    /// vertex, StreamVByte heads 0.77 to 0.90 per arc, arcs and flags about
    /// 2 per edge, BP32 weights 1.7 to 2.2 per edge and profile).
    fn default() -> Self {
        Estimate {
            vertex: 0.45,
            arc: 0.85,
            edge: 2.0,
            profile: 2.0,
            ..Estimate::PHASE1
        }
    }
}

/// Options of [`split_with`].
#[derive(Clone, Copy, Debug)]
pub struct CutOptions {
    /// Most vertices of a cell.
    pub max_vertices: u32,
    /// Most bytes of a cell with its geometry (an estimate: the chunks'
    /// arrays, not their headers), whatever its group: so the cut is deeper
    /// in a group whose vertices weigh more...
    pub max_bytes: u64,
    /// ... or, when larger, the group's bytes over this many cells (0: no
    /// such bound): a cap on the cells of a group, hence on the size of its
    /// T and defaults in a large region.
    pub cells: u32,
    /// Writes the hybrid defaults.
    pub hybrid: bool,
    /// Most boxes per cell covering its segments (rounded down to a power of
    /// two: the leaves of a k-d split).
    pub boxes: u32,
    /// A geometry chunk shared with a part of an earlier group is stored
    /// once from this size up; smaller ones get a copy next to each part
    /// needing them (default [`SHARE_MIN`]).
    pub share_min: usize,
    /// The byte estimate of the cut.
    pub estimate: Estimate,
}

impl Default for CutOptions {
    fn default() -> Self {
        CutOptions {
            max_vertices: u32::MAX,
            max_bytes: 128 << 10,
            cells: 100,
            hybrid: true,
            boxes: 16,
            share_min: SHARE_MIN,
            estimate: Estimate::default(),
        }
    }
}

/// Splits a monolithic pack into cells of at most `max_cell` vertices per
/// group; with `hybrid`, the default contributions of the cells per metric.
pub fn split(pack: &Pack, max_cell: u32, hybrid: bool) -> CellPack {
    split_with(
        pack,
        &CutOptions {
            max_vertices: max_cell,
            max_bytes: u64::MAX,
            cells: 0,
            hybrid,
            ..Default::default()
        },
    )
}

/// Boxes covering segments (`[min x, min y, max x, max y]` each): the
/// leaves of a k-d split of depth `depth` (each node cut at the median of
/// its segments' centres along its box's longer side).
fn kd_boxes(segs: &mut [[f32; 4]], depth: u32, out: &mut Vec<[f32; 4]>) {
    let mut b = [
        f32::INFINITY,
        f32::INFINITY,
        f32::NEG_INFINITY,
        f32::NEG_INFINITY,
    ];
    for s in segs.iter() {
        b = [
            b[0].min(s[0]),
            b[1].min(s[1]),
            b[2].max(s[2]),
            b[3].max(s[3]),
        ];
    }
    if segs.is_empty() {
        return;
    }
    if depth == 0 || segs.len() <= 1 {
        out.push(b);
        return;
    }
    let axis = if b[2] - b[0] >= b[3] - b[1] { 0 } else { 1 };
    segs.sort_by(|p, q| (p[axis] + p[axis + 2]).total_cmp(&(q[axis] + q[axis + 2])));
    let (lo, hi) = segs.split_at_mut(segs.len() / 2);
    kd_boxes(lo, depth - 1, out);
    kd_boxes(hi, depth - 1, out);
}

/// The Hilbert key (order 16) of `(x, y)`, each in `0..65536`.
pub fn hilbert_key(mut x: u32, mut y: u32) -> u32 {
    const N: u32 = 1 << 16;
    let mut d = 0u32;
    let mut s = N / 2;
    while s > 0 {
        let rx = (x & s != 0) as u32;
        let ry = (y & s != 0) as u32;
        d += s * s * ((3 * rx) ^ ry);
        if ry == 0 {
            if rx == 1 {
                x = N - 1 - x;
                y = N - 1 - y;
            }
            core::mem::swap(&mut x, &mut y);
        }
        s /= 2;
    }
    d
}

/// Sorts edges by the Hilbert key of the centre of their points' extent,
/// over the extent of all their points (ties: by id).
fn hilbert_sort(pack: &Pack, es: &mut [u32]) {
    let ext = |e: u32| {
        pack.points(e).fold(
            [
                f64::INFINITY,
                f64::INFINITY,
                f64::NEG_INFINITY,
                f64::NEG_INFINITY,
            ],
            |b, p| {
                let (x, y) = pack.point(p);
                [b[0].min(x), b[1].min(y), b[2].max(x), b[3].max(y)]
            },
        )
    };
    let mids: Vec<(f64, f64)> = es
        .iter()
        .map(|&e| {
            let b = ext(e);
            ((b[0] + b[2]) / 2.0, (b[1] + b[3]) / 2.0)
        })
        .collect();
    let (mut x0, mut y0, mut x1, mut y1) = (
        f64::INFINITY,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NEG_INFINITY,
    );
    for &(x, y) in &mids {
        (x0, y0, x1, y1) = (x0.min(x), y0.min(y), x1.max(x), y1.max(y));
    }
    let q = |v: f64, lo: f64, hi: f64| {
        if hi > lo {
            ((v - lo) / (hi - lo) * 65535.0) as u32
        } else {
            0
        }
    };
    let mut keyed: Vec<(u32, u32)> = es
        .iter()
        .zip(&mids)
        .map(|(&e, &(x, y))| (hilbert_key(q(x, x0, x1), q(y, y0, y1)), e))
        .collect();
    keyed.sort_unstable();
    for (slot, (_, e)) in es.iter_mut().zip(keyed) {
        *slot = e;
    }
}

/// Splits a monolithic pack into cells (see [`CutOptions`]).
pub fn split_with(pack: &Pack, opt: &CutOptions) -> CellPack {
    let mut chunks = Vec::new();
    let (manifest, stats) = split_into(pack, opt, &mut chunks).expect("writing to memory");
    CellPack {
        manifest,
        chunks,
        stats,
    }
}

/// The chunks file being written: each chunk's offset and hash, for the
/// manifest.
struct ChunkSink<'w, W: Write> {
    w: &'w mut W,
    offsets: Vec<f64>,
    hashes: Vec<u32>,
    len: u64,
}

impl<W: Write> ChunkSink<'_, W> {
    /// Appends a chunk; its index.
    fn push(&mut self, ch: &[u8]) -> std::io::Result<u32> {
        let k = self.offsets.len() as u32;
        self.offsets.push(self.len as f64);
        let h = hash64(ch);
        self.hashes.extend_from_slice(&[h as u32, (h >> 32) as u32]);
        self.w.write_all(ch)?;
        self.len += ch.len() as u64;
        Ok(k)
    }

    fn count(&self) -> u32 {
        self.offsets.len() as u32
    }
}

/// [`split_with`], the chunks file written to `out` as the chunks are made
/// (at the scale of a country it is several gigabytes); returns the manifest
/// and the figures.
pub fn split_into<W: Write>(
    pack: &Pack,
    opt: &CutOptions,
    out: &mut W,
) -> std::io::Result<(Vec<u8>, CellStats)> {
    let hybrid = opt.hybrid;
    let ng = pack.group_count();
    let nk = pack.metric_count();
    let ne = pack.edge_count();
    let profiles: Vec<&str> = pack.profiles.clone();
    let group_profiles: Vec<Vec<usize>> = (0..ng)
        .map(|g| {
            (0..profiles.len())
                .filter(|&k| pack.metric_group[k] == g)
                .collect()
        })
        .collect();
    let group_mask: Vec<u32> = (0..ng)
        .map(|g| {
            (0..nk)
                .filter(|&k| pack.metric_group[k] == g)
                .fold(0, |m, k| m | 1 << k)
        })
        .collect();
    let open_in = |g: usize, a: u32| {
        a != INVALID
            && group_profiles[g]
                .iter()
                .any(|&k| pack.weights(k)[a as usize] != INF)
    };
    // Format 6 stores the coordinates on the 0.1 grid: so must the
    // monolithic pack (osmq routing-pack rounds them), for the cell pack to
    // give back its float32 values bit for bit.
    if let Some(v) = pack.shape_xy.iter().find(|&&v| grid_of(v).is_none()) {
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            format!(
                "shape coordinate {v} is not on the 0.1 grid: a monolithic pack from before \
                 cell pack format 6; rebuild it with osmq routing-pack"
            ),
        ));
    }
    let mut segs_of = vec![0u32; ne];
    for &e in pack.seg_edge.iter() {
        segs_of[e as usize] += 1;
    }
    // The cell pack snaps to every segment of every edge (its snapping trees
    // are over edges): so must the monolithic pack, the oracle. Its
    // `snap_seg` names each segment once (as `osmq routing-pack` writes it).
    {
        let mut seen = vec![0u64; (pack.shape_xy.len() / 2).div_ceil(64)];
        for &p in pack.snap_seg.iter() {
            assert!(
                seen[p as usize / 64] & 1 << (p % 64) == 0,
                "snap_seg names a segment twice"
            );
            seen[p as usize / 64] |= 1 << (p % 64);
        }
        assert!(
            (0..ne).all(|e| segs_of[e] as usize + 1 == pack.points(e as u32).len()),
            "snap_seg leaves out segments: the cell pack snaps to every segment"
        );
    }
    // Bytes of each rank of each group (its arcs; the routing data and the
    // geometry of the edges whose lower end it is), for the cut
    // ([`Estimate`]).
    let est = &opt.estimate;
    let cuts: Vec<GroupCut> = pack
        .cchs
        .iter()
        .enumerate()
        .map(|(g, cch)| {
            let n = cch.node_count();
            let mut w: Vec<f64> = (0..n as u32)
                .map(|r| est.vertex + est.arc * cch.up_arcs(r).len() as f64)
                .collect();
            for e in 0..ne {
                let [fa, ba] = pack.edge_arcs[e];
                if !(open_in(g, fa) || open_in(g, ba)) {
                    continue;
                }
                let [u, v] = pack.edge_ends[e];
                let r = cch.rank[u as usize].min(cch.rank[v as usize]);
                let pts = pack.points(e as u32);
                w[r as usize] += est.edge
                    + est.profile * group_profiles[g].len() as f64
                    + est.geom_edge
                    + est.geom_point * (pts.end - pts.start) as f64
                    + est.geom_seg * segs_of[e] as f64;
            }
            let mut prefix = Vec::with_capacity(n + 1);
            prefix.push(0u64);
            let mut acc = 0.0f64;
            for x in w {
                acc += x;
                prefix.push(acc.round() as u64);
            }
            let total = *prefix.last().unwrap();
            let max_bytes = if opt.cells == 0 {
                opt.max_bytes
            } else {
                opt.max_bytes.max(total / u64::from(opt.cells))
            };
            let cells = choose_cells_by(&cch.tree, |b, e| {
                e - b <= opt.max_vertices.max(1)
                    && prefix[e as usize] - prefix[b as usize] <= max_bytes
            });
            cut(cch, cells)
        })
        .collect();
    crate::memtrace("cuts");
    // Parts: per group, T then its cells.
    let mut first_part = Vec::with_capacity(ng);
    let mut np = 0u32;
    for c in &cuts {
        first_part.push(np);
        np += 1 + c.cells.len() as u32;
    }
    // Each edge's key: its part in each group, or INVALID (`ng` values per
    // edge, in one array: a vector per edge would be several times larger).
    let mut keys_flat: Vec<u32> = vec![INVALID; ne * ng];
    for e in 0..ne {
        let [u, v] = pack.edge_ends[e];
        let [fa, ba] = pack.edge_arcs[e];
        let key = &mut keys_flat[e * ng..(e + 1) * ng];
        for g in 0..ng {
            if open_in(g, fa) || open_in(g, ba) {
                let cch = &pack.cchs[g];
                let (ru, rv) = (cch.rank[u as usize], cch.rank[v as usize]);
                assert!(
                    ru != INVALID && rv != INVALID,
                    "an edge of a group outside its topology"
                );
                key[g] = first_part[g] + cuts[g].part_of(ru, rv);
            }
        }
        assert!(key.iter().any(|&p| p != INVALID), "an edge in no group");
    }
    // (A slice per edge would cost 16 bytes an edge: computed when needed.)
    let key_of = |e: usize| &keys_flat[e * ng..(e + 1) * ng];
    crate::memtrace("keys");
    // Geometry chunks: one per key, ordered by the first part needing them.
    let mut by_key: BTreeMap<(u32, &[u32]), Vec<u32>> = BTreeMap::new();
    for e in 0..ne {
        let key = key_of(e);
        let first = key.iter().copied().filter(|&p| p != INVALID).min().unwrap();
        by_key.entry((first, key)).or_default().push(e as u32);
    }
    let (geom_keys, mut geom_edges): (Vec<&[u32]>, Vec<Vec<u32>>) =
        by_key.into_iter().map(|(k, es)| (k.1, es)).unzip();
    let nq = geom_edges.len();
    // The edges of each chunk in Hilbert order of their midpoints (the
    // snapping tree's leaves are runs of 16 edges in this order; and the
    // anchors' deltas are short).
    for es in geom_edges.iter_mut() {
        hilbert_sort(pack, es);
    }
    crate::memtrace("geom_edges");
    // Geometry of each part, and the local index of each edge in it.
    let mut part_geom: Vec<Vec<u32>> = vec![Vec::new(); np as usize];
    for (q, key) in geom_keys.iter().enumerate() {
        for &p in key.iter().filter(|&&p| p != INVALID) {
            part_geom[p as usize].push(q as u32);
        }
    }
    // The snapping segments of each edge (CSR, in segment order): the
    // geometry chunks and the cells' boxes are made from them one at a time,
    // so that the geometry is never held whole (about 2 GB for France).
    let nseg = pack.snap_seg.len();
    let mut eseg_first = Vec::with_capacity(ne + 1);
    eseg_first.push(0u32);
    for e in 0..ne {
        eseg_first.push(eseg_first[e] + segs_of[e]);
    }
    drop(segs_of);
    let mut eseg = vec![0u32; nseg];
    {
        let mut fill: Vec<u32> = eseg_first[..ne].to_vec();
        for (i, &e) in pack.seg_edge.iter().enumerate() {
            eseg[fill[e as usize] as usize] = i as u32;
            fill[e as usize] += 1;
        }
    }
    let segs_of_edge =
        |e: u32| &eseg[eseg_first[e as usize] as usize..eseg_first[e as usize + 1] as usize];
    let max_points = (0..ne as u32)
        .map(|e| pack.points(e).len() as u32)
        .max()
        .unwrap_or(0);
    // The bytes of geometry chunk `q` (format 6): its edges' geometry (in the
    // chunk's order), the points on the 0.1 grid (checked above).
    let mask_bytes = cch::cells::mask_bytes(nk);
    let geom_bytes = |q: usize| -> Vec<u8> {
        let es = &geom_edges[q];
        let grid = |v: f64| grid_of(v as f32).expect("checked");
        let mut b = [i32::MAX, i32::MAX, i32::MIN, i32::MIN];
        let mut np = 0usize;
        for &e in es {
            for p in pack.points(e) {
                let (x, y) = pack.point(p);
                let (x, y) = (grid(x), grid(y));
                b = [b[0].min(x), b[1].min(y), b[2].max(x), b[3].max(y)];
                np += 1;
            }
        }
        if es.is_empty() {
            b = [0; 4];
        }
        let (mut len, mut id, mut counts) = (Vec::new(), Vec::new(), Vec::new());
        let mut mask = Vec::with_capacity(es.len() * mask_bytes);
        let (mut anchors, mut deltas) = (Vec::new(), Vec::new());
        let (mut px, mut py) = (b[0], b[1]);
        for &e in es {
            len.push(pack.edge_length[e as usize]);
            mask.extend_from_slice(&pack.edge_mask[e as usize].to_le_bytes()[..mask_bytes]);
            id.push(e);
            let r = pack.points(e);
            counts.push(r.len() as u32 - 2);
            let mut first = true;
            for p in r {
                let (x, y) = pack.point(p);
                let (x, y) = (grid(x), grid(y));
                let d = [zigzag32(x - px), zigzag32(y - py)];
                if first {
                    anchors.extend_from_slice(&d);
                    first = false;
                } else {
                    deltas.extend_from_slice(&d);
                }
                (px, py) = (x, y);
            }
            // The next anchor is from this edge's first point.
            let (x, y) = pack.point(pack.points(e).start);
            (px, py) = (grid(x), grid(y));
        }
        let enc = |v: &[u32]| {
            let mut s = Vec::new();
            bp32::encode(v, &mut s);
            s
        };
        let mut ids = Vec::new();
        bp32::encode_deltas(&id, &mut ids);
        let mut w = Writer::new(GEOM_MAGIC, GEOM_VERSION);
        w.u32s(
            "head",
            &[
                q as u32,
                es.len() as u32,
                np as u32,
                QUANTUM_MM,
                b[0] as u32,
                b[1] as u32,
                b[2] as u32,
                b[3] as u32,
            ],
        )
        .u8s("e_mask", &mask)
        .u8s("e_len", &enc(&len))
        .u8s("e_id", &ids)
        .u8s("shape_counts", &enc(&counts))
        .u8s("pt_anchors", &enc(&anchors))
        .u8s("pt_deltas", &enc(&deltas));
        w.finish()
    };
    // Boxes and masks of cells, from their segments (those of the edges of
    // their geometry chunks), in the pack's order.
    let total_cells: usize = cuts.iter().map(|c| c.cells.len()).sum();
    let mut bbox = vec![
        [
            f32::INFINITY,
            f32::INFINITY,
            f32::NEG_INFINITY,
            f32::NEG_INFINITY
        ];
        total_cells
    ];
    let mut cmask = vec![0u32; total_cells];
    let mut first_cell = Vec::with_capacity(ng);
    let mut acc = 0usize;
    for c in &cuts {
        first_cell.push(acc);
        acc += c.cells.len();
    }
    let depth = 31 - opt.boxes.max(1).leading_zeros();
    let mut box_first = vec![0u32];
    let mut boxes: Vec<[f32; 4]> = Vec::new();
    let seg_box = |i: u32| {
        let s = pack.snap_seg[i as usize];
        let (x0, y0) = pack.point(s);
        let (x1, y1) = pack.point(s + 1);
        [
            (x0 as f32).min(x1 as f32),
            (y0 as f32).min(y1 as f32),
            (x0 as f32).max(x1 as f32),
            (y0 as f32).max(y1 as f32),
        ]
    };
    let mut segs: Vec<[f32; 4]> = Vec::new();
    let mut ids: Vec<u32> = Vec::new();
    for g in 0..ng {
        for lc in 0..cuts[g].cells.len() {
            let c = first_cell[g] + lc;
            let p = first_part[g] as usize + 1 + lc;
            ids.clear();
            for &q in &part_geom[p] {
                for &e in &geom_edges[q as usize] {
                    let ss = segs_of_edge(e);
                    if !ss.is_empty() {
                        cmask[c] |= pack.edge_mask[e as usize] & group_mask[g];
                    }
                    ids.extend_from_slice(ss);
                }
            }
            ids.sort_unstable();
            segs.clear();
            for &i in &ids {
                let sb = seg_box(i);
                let b = &mut bbox[c];
                *b = [
                    b[0].min(sb[0]),
                    b[1].min(sb[1]),
                    b[2].max(sb[2]),
                    b[3].max(sb[3]),
                ];
                segs.push(sb);
            }
            kd_boxes(&mut segs, depth, &mut boxes);
            box_first.push(boxes.len() as u32);
        }
    }
    drop(segs);
    drop(ids);
    crate::memtrace("boxes");
    // Routing data of a part's edges, in the part's edge order (made when
    // its chunk is written).
    let edata_of = |p: usize| -> EdgeData {
        let g = first_part.iter().rposition(|&f| f as usize <= p).unwrap();
        let mut ed = EdgeData {
            w: vec![Vec::new(); group_profiles[g].len()],
            ..Default::default()
        };
        let cutg = &cuts[g];
        let cch = &pack.cchs[g];
        let lp = p as u32 - first_part[g];
        for &q in &part_geom[p] {
            for &e in &geom_edges[q as usize] {
                let [u, v] = pack.edge_ends[e as usize];
                let (ru, rv) = (cch.rank[u as usize], cch.rank[v as usize]);
                let (lu, lv) = (cutg.local(lp, ru), cutg.local(lp, rv));
                let arc = if ru == rv {
                    INVALID
                } else if ru < rv {
                    cutg.arc(lp, lu, lv)
                } else {
                    cutg.arc(lp, lv, lu)
                };
                let [fa, ba] = pack.edge_arcs[e as usize];
                let mut flags = 0u8;
                if ru < rv {
                    flags |= E_SOURCE_LOW;
                }
                if open_in(g, fa) {
                    flags |= E_FWD;
                }
                if open_in(g, ba) {
                    flags |= E_BWD;
                }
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
        ed
    };
    crate::memtrace("edata");
    // Chunks: per group, per part (T, then cells), its geometry chunks not
    // written yet (format 5: one copy, shared by the groups, next to the
    // first part needing it), then its routing chunk; after T, the group's
    // defaults.
    let mut chunks = ChunkSink {
        w: out,
        offsets: Vec::new(),
        hashes: Vec::new(),
        len: 0,
    };
    let mut part_chunk = vec![0u32; np as usize];
    let mut geom_chunk = vec![INVALID; nq * ng];
    let mut geom_written = vec![INVALID; nq];
    let mut geom_size = vec![0usize; nq];
    let mut stats = CellStats {
        geoms: nq,
        ..Default::default()
    };
    let metric_names: Vec<String> = profiles
        .iter()
        .map(|s| s.to_string())
        .chain(std::iter::once("length_dm".into()))
        .collect();
    let mut defaults_chunk = vec![INVALID; nk];
    let mut cell_stats: Vec<u32> = Vec::with_capacity(4 * total_cells);
    for g in 0..ng {
        let cutg = &cuts[g];
        let gprof: Vec<&str> = group_profiles[g].iter().map(|&k| profiles[k]).collect();
        let mut gs = GroupStats {
            metrics: (0..nk)
                .filter(|&k| pack.metric_group[k] == g)
                .map(|k| metric_names[k].clone())
                .collect(),
            nodes: cutg.cch.node_count(),
            cells: cutg.cells.len(),
            t_nodes: cutg.t_ranks.len(),
            t_arcs: cutg.t_head.len(),
            boxes: (box_first[first_cell[g] + cutg.cells.len()] - box_first[first_cell[g]])
                as usize,
            ..Default::default()
        };
        for lp in 0..=cutg.cells.len() {
            let p = first_part[g] as usize + lp;
            for &q in &part_geom[p] {
                let q = q as usize;
                if geom_written[q] == INVALID {
                    let b = geom_bytes(q);
                    geom_size[q] = b.len();
                    stats.geom_bytes += b.len();
                    geom_written[q] = chunks.push(&b)?;
                    geom_chunk[q * ng + g] = geom_written[q];
                } else if lp == 0 || geom_size[q] < opt.share_min {
                    // A later group's T: a copy of its own, so that T and its
                    // geometry stay one range (the first fetch of any route;
                    // shared with the cells of an earlier group, it would be
                    // hundreds of requests: 984 for France's bicycle T). And
                    // small chunks: a request each saves little (format 5,
                    // France, 1 MB cells: half of the shared chunks were
                    // under 4 kB, 60% under 16 kB, 33 MB in all).
                    let b = geom_bytes(q);
                    stats.geom_copy_bytes += b.len();
                    geom_chunk[q * ng + g] = chunks.push(&b)?;
                } else {
                    // Shared with a part of an earlier group: stored once.
                    stats.geom_shared_bytes += geom_size[q];
                    geom_chunk[q * ng + g] = geom_written[q];
                }
            }
            let geom_all: usize = part_geom[p].iter().map(|&q| geom_size[q as usize]).sum();
            let ed = &edata_of(p);
            let ne_p = ed.arc.len() as u32;
            let bytes = if lp == 0 {
                let mut w = Writer::new(SKELETON_MAGIC, VERSION);
                let (deg, d) = up_deltas(&cutg.t_first, &cutg.t_head);
                let (counts, bgaps): (Vec<u32>, Vec<u32>) = (
                    cutg.boundary.iter().map(|b| b.len() as u32).collect(),
                    cutg.boundary.iter().flat_map(|b| gaps(b)).collect(),
                );
                w.u32s("head", &[g as u32, ne_p])
                    .u8s("rank", &bp(&gaps(&cutg.t_ranks)))
                    .u8s("up_degree", &bp(&deg))
                    .u8s("up_head", &svb_bytes(&d))
                    .u8s("boundary_count", &bp(&counts))
                    .u8s("boundary", &bp(&bgaps));
                ed.write(&mut w, &gprof, &cutg.t_first, &cutg.t_head);
                let b = w.finish();
                gs.t_bytes = b.len();
                gs.t_geom_bytes = geom_all;
                b
            } else {
                let c = lp - 1;
                let (b, e) = cutg.cells[c];
                let k = e - b;
                let (first, head) = (&cutg.c_first[c], &cutg.c_head[c]);
                let mut w = Writer::new(CELL_MAGIC, VERSION);
                w.u32s(
                    "head",
                    &[
                        g as u32,
                        c as u32,
                        b,
                        k,
                        cutg.boundary[c].len() as u32,
                        ne_p,
                    ],
                )
                .u8s("up_degree", &bp(&up_deltas(first, head).0))
                .u8s("up_head", &svb_bytes(&up_deltas(first, head).1));
                ed.write(&mut w, &gprof, first, head);
                let bytes = w.finish();
                // Contribution pairs (as the runtime derives them), for the report.
                let mut pairs: Vec<(u32, u32)> = Vec::new();
                for x in 0..k as usize {
                    let bs: Vec<u32> = head[first[x] as usize..first[x + 1] as usize]
                        .iter()
                        .copied()
                        .filter(|&h| h >= k)
                        .collect();
                    for i in 0..bs.len() {
                        for j in i + 1..bs.len() {
                            pairs.push((bs[i], bs[j]));
                        }
                    }
                }
                pairs.sort_unstable();
                pairs.dedup();
                gs.per_cell.push([
                    k as usize,
                    cutg.boundary[c].len(),
                    head.len(),
                    bytes.len(),
                    pairs.len(),
                    bytes.len() + geom_all,
                ]);
                cell_stats.extend_from_slice(&[
                    k,
                    cutg.boundary[c].len() as u32,
                    head.len() as u32,
                    ne_p,
                ]);
                bytes
            };
            part_chunk[p] = chunks.push(&bytes)?;
            if lp == 0 && hybrid {
                for k in (0..nk).filter(|&k| pack.metric_group[k] == g) {
                    let x = cutg.defaults(pack.weights(k));
                    gs.ext_set += x
                        .chunks_exact(4)
                        .map(|e| (e[2] != INVALID) as usize + (e[3] != INVALID) as usize)
                        .sum::<usize>();
                    gs.ext_all += x.len() / 2;
                    // Sparse: a bit per arc direction, then the weights and
                    // middle vertices of the directions set.
                    // (format 6: the weights in BP32, the middle vertices
                    // as BP32 of their rank below the arc's tail).
                    let mut set = vec![0u32; (x.len() / 2).div_ceil(32)];
                    let (mut dw, mut dm) = (Vec::new(), Vec::new());
                    for (u, &ru) in cutg.t_ranks.iter().enumerate() {
                        let arcs = cutg.t_first[u] as usize..cutg.t_first[u + 1] as usize;
                        for (i, e) in arcs
                            .clone()
                            .zip(x[4 * arcs.start..4 * arcs.end].as_chunks::<4>().0)
                        {
                            for d in 0..2 {
                                if e[2 + d] != INVALID {
                                    assert!(e[2 + d] < ru && e[d] < INF, "default of T arc {i}");
                                    set[(2 * i + d) / 32] |= 1 << ((2 * i + d) % 32);
                                    dw.push(e[d]);
                                    dm.push(ru - 1 - e[2 + d]);
                                }
                            }
                        }
                    }
                    let mut w = Writer::new(DEFAULTS_MAGIC, VERSION);
                    w.u32s("set", &set).u8s("w", &bp(&dw)).u8s("mid", &bp(&dm));
                    let b = w.finish();
                    gs.ext_bytes += b.len();
                    defaults_chunk[k] = chunks.push(&b)?;
                }
            }
        }
        stats.groups.push(gs);
    }
    crate::memtrace("chunks");
    // Chunks file: the chunks one after the other (each is copied into an
    // aligned buffer when loaded), written as they were made.
    let nchunks = chunks.count();
    let ChunkSink {
        mut offsets,
        hashes,
        len,
        ..
    } = chunks;
    offsets.push(len as f64);
    // Manifest.
    let mut sizes = vec![0u32; SIZES];
    sizes[SIZE_GEOM_VERSION] = GEOM_VERSION;
    sizes[SIZE_PART_VERSION] = VERSION;
    sizes[SIZE_MANIFEST_REVISION] = MANIFEST_REVISION;
    sizes[SIZE_EDGES] = ne as u32;
    sizes[SIZE_POINTS] = (pack.shape_xy.len() / 2) as u32;
    sizes[SIZE_SEGMENTS] = pack.snap_seg.len() as u32;
    sizes[SIZE_METRICS] = nk as u32;
    sizes[SIZE_HYBRID] = hybrid as u32;
    sizes[SIZE_MAX_EDGE_POINTS] = max_points;
    sizes[SIZE_GROUPS] = ng as u32;
    sizes[SIZE_CELLS] = total_cells as u32;
    sizes[SIZE_GEOMS] = nq as u32;
    sizes[SIZE_CHUNKS] = nchunks;
    let mut names = Vec::new();
    for p in &profiles {
        names.extend_from_slice(p.as_bytes());
        names.push(b'\n');
    }
    let metric_group: Vec<u32> = pack.metric_group.iter().map(|&g| g as u32).collect();
    let group: Vec<u32> = (0..ng)
        .flat_map(|g| {
            [
                cuts[g].cch.node_count() as u32,
                cuts[g].t_ranks.len() as u32,
                cuts[g].t_head.len() as u32,
                first_cell[g] as u32,
                cuts[g].cells.len() as u32,
                first_part[g],
            ]
        })
        .collect();
    let cell_rank: Vec<u32> = cuts
        .iter()
        .flat_map(|c| c.cells.iter().flat_map(|&(b, e)| [b, e]))
        .collect();
    let cell_bbox: Vec<f32> = bbox.iter().flatten().copied().collect();
    let cell_boxes: Vec<f32> = boxes.iter().flatten().copied().collect();
    let mut pg_first = vec![0u32];
    let mut pg = Vec::new();
    for p in &part_geom {
        pg.extend_from_slice(p);
        pg_first.push(pg.len() as u32);
    }
    let geom_n: Vec<u32> = geom_edges.iter().map(|e| e.len() as u32).collect();
    let mut w = Writer::new(MANIFEST_MAGIC, MANIFEST_VERSION);
    w.f64s("frame", &pack.frame)
        .u8s("profiles", &names)
        .u32s("sizes", &sizes)
        .u32s("metric_group", &metric_group)
        .u32s("group", &group)
        .u32s("cell_rank", &cell_rank)
        .f32s("cell_bbox", &cell_bbox)
        .u32s("cell_box_first", &box_first)
        .f32s("cell_boxes", &cell_boxes)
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
    Ok((manifest, stats))
}
