//! Writer of the cell pack ([`cch::cells`], format 9) from a monolithic
//! routing pack: per profile group, the cut of its separator tree into
//! self-contained cells (`OSMRCELL`) and path-wise precomputed separator
//! pieces (`OSMRSEPP` + per-metric `OSMRSEPM`), shared geometry chunks
//! (`OSMRGEOM` in Hilbert order with BP32 0.1-grid shapes), a small root
//! manifest (`NAME.rcells`) and optional spatial index pages
//! (`NAME.rcellsidx`, `OSMRCPAG`), all content-hashed with `SHA-256/128`.

use crate::partition::tree_cells;
use cch::bp32::{self, zigzag32};
use cch::cells::{
    CELL_MAGIC, CHUNK_CELL, CHUNK_GEOM, CHUNK_PIECE, CHUNK_PIECE_METRIC, CHUNK_TRANSIT, E_BWD,
    E_FWD, E_SOURCE_LOW, GEOM_MAGIC, HASH_BYTES, MANIFEST_MAGIC, NAMED_VERSION, PAGE_MAGIC,
    PIECE_LEAF, PIECE_MAGIC, PIECE_METRIC_MAGIC, QUANTUM_MM, SIZE_CELLS, SIZE_CHUNKS,
    SIZE_CHUNKS_BYTES_HI, SIZE_CHUNKS_BYTES_LO, SIZE_EDGES, SIZE_GEOMS, SIZE_GROUPS,
    SIZE_INDEX_BYTES_HI, SIZE_INDEX_BYTES_LO, SIZE_MAX_EDGE_POINTS, SIZE_METRICS, SIZE_PAGES,
    SIZE_PIECES, SIZE_POINTS, SIZE_ROOT_CHUNKS, SIZE_SEGMENTS, SIZES, TRANSIT_MAGIC, VERSION,
    VERSION_7, VERSION_9, encode_piece_how, gaps, gaps_from, grid_of, up_deltas,
};
use cch::customize::{EDGE, NO_HOW};
use cch::flat::Writer;
use cch::pack::Pack;
use cch::sha256::sha256_128;
use cch::{Cch, INF, INVALID, Metric, SeparatorTree};
use std::collections::{BTreeMap, HashMap};
use std::io::{Read, Seek, SeekFrom, Write};
use std::sync::atomic::{AtomicU64, Ordering};

/// Default maximum upward arcs coalesced into a leaf separator piece.
pub const DEFAULT_PIECE_MAX_ARCS: usize = 65_536;

/// Default cells per manifest index page (`OSMRCPAG` in `NAME.rcellsidx`).
pub const DEFAULT_PAGE_CELLS: usize = 32;

/// Cells: rank ranges made of whole consecutive sibling subtrees of at most
/// `max` ranks in total (a single subtree may be larger only if it is a
/// leaf of the tree). Ascending, disjoint; the other ranks are separator
/// pieces.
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

/// Kept cells may grow to this many times the size limit...
const KEEP_UP_TO: f64 = 1.25;
/// ... and are merged with a neighbour or with the separator above them
/// when the whole is at most this share of it. Between the two, a cell stays
/// as it is: near the limit, an edit would otherwise split a cell and the
/// next one merge it again.
const MERGE_UP_TO: f64 = 0.75;

/// Cells as [`choose_cells_by`], keeping those of `kept` (ascending rank
/// ranges made of whole sibling subtrees, the cells of the previous build):
/// `fits(b, e, s)`: the range is within `s` times the size limit. The parts
/// without a kept cell are cut as [`choose_cells_by`] does.
pub fn choose_cells_keeping(
    tree: &SeparatorTree,
    kept: &[(u32, u32)],
    fits: impl Fn(u32, u32, f64) -> bool,
) -> Vec<(u32, u32)> {
    let k = tree.len();
    if kept.is_empty() || k == 0 {
        return choose_cells_by(tree, |b, e| fits(b, e, 1.0));
    }
    let of = tree_cells(tree, kept);
    // Whether a subtree has a kept cell below it.
    let mut above = vec![false; k];
    let mut children: Vec<Vec<u32>> = vec![Vec::new(); k];
    for i in (1..k).rev() {
        let p = tree.parent[i] as usize;
        above[p] |= above[i] || (of[i] != INVALID && of[p] == INVALID);
        children[p].push(i as u32);
    }
    let range = |i: u32| (tree.begin[i as usize], tree.end[i as usize]);
    let keeps = |i: u32| {
        let c = of[i as usize];
        c != INVALID && fits(kept[c as usize].0, kept[c as usize].1, KEEP_UP_TO)
    };
    let small = |i: u32| {
        let (b, e) = range(i);
        let limit = if above[i as usize] { MERGE_UP_TO } else { 1.0 };
        keeps(i) || children[i as usize].is_empty() || fits(b, e, limit)
    };
    if small(0) {
        return vec![range(0)];
    }
    let mut out: Vec<(u32, u32)> = Vec::new();
    let mut stack = vec![0u32];
    while let Some(i) = stack.pop() {
        // The small children: the ranks and the kept cell of each, those of
        // one kept cell together.
        let mut parts: Vec<(u32, u32, u32)> = Vec::new();
        // `children` were pushed last first.
        for &c in children[i as usize].iter().rev() {
            let (b, e) = range(c);
            if !small(c) {
                stack.push(c);
                continue;
            }
            let cell = if keeps(c) { of[c as usize] } else { INVALID };
            match parts.last_mut() {
                Some(p) if cell != INVALID && p.2 == cell => p.1 = e,
                _ => parts.push((b, e, cell)),
            }
        }
        // Neighbours are joined while they fit.
        let mut run: Option<(u32, u32, bool)> = None;
        for (b, e, cell) in parts {
            let is_kept = cell != INVALID;
            if let Some((rb, re, run_kept)) = run {
                let any = run_kept || is_kept;
                if re == b && fits(rb, e, if any { MERGE_UP_TO } else { 1.0 }) {
                    run = Some((rb, e, any));
                    continue;
                }
                out.push((rb, re));
            }
            run = Some((b, e, is_kept));
        }
        out.extend(run.map(|r| (r.0, r.1)));
    }
    out.retain(|r| r.0 < r.1);
    out.sort_unstable();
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
    /// Separator piece count.
    pub pieces: usize,
    /// Manifest page count (0 when unpaged).
    pub pages: usize,
    /// Total separator vertices and upward arcs across all pieces.
    pub t_nodes: usize,
    /// See `t_nodes`.
    pub t_arcs: usize,
    /// Total `OSMRSEPP` bytes across all pieces.
    pub piece_bytes: usize,
    /// Total geometry bytes of all pieces.
    pub piece_geom_bytes: usize,
    /// Total `OSMRSEPM` bytes across all pieces and metrics of the group.
    pub piece_metric_bytes: usize,
    /// Total `OSMRTRAN` bytes across all pieces and metrics of the group.
    pub transit_bytes: usize,
    /// Cell boxes.
    pub boxes: usize,
    /// The rank range of each cell.
    pub cell_ranks: Vec<(u32, u32)>,
    /// Per cell: vertices, boundary vertices, arcs, cell bytes, bytes with its
    /// geometry chunks.
    pub per_cell: Vec<[usize; 5]>,
}

/// Figures of a cut, for the reports.
#[derive(Clone, Debug, Default)]
pub struct CellStats {
    /// Per group.
    pub groups: Vec<GroupStats>,
    /// Geometry chunks and their unique bytes.
    pub geoms: usize,
    /// See `geoms`.
    pub geom_bytes: usize,
    /// Geometry bytes a part of a later group shares with an earlier one.
    pub geom_shared_bytes: usize,
    /// Bytes of the copies made for pieces of a later group and small shared
    /// chunks (under `SHARE_MIN`).
    pub geom_copy_bytes: usize,
    /// Root manifest bytes (`NAME.rcells`).
    pub manifest_bytes: usize,
    /// Index pages file bytes (`NAME.rcellsidx`, 0 when unpaged).
    pub index_bytes: usize,
}

/// The written files.
pub struct CellPack {
    /// The root manifest file (`NAME.rcells`).
    pub manifest: Vec<u8>,
    /// The manifest index pages file (`NAME.rcellsidx`; empty when unpaged).
    pub index: Vec<u8>,
    /// The chunks file (`NAME.rchunks`).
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
    /// The directions listed in [`cch::cells::Moved`], the arcs of each, and
    /// their ends.
    m_dir: Vec<u32>,
    m_count: Vec<u32>,
    m_ends: Vec<[u32; 2]>,
}

/// The BP32 stream of `v`.
fn bp(v: &[u32]) -> Vec<u8> {
    let mut s = Vec::new();
    bp32::encode(v, &mut s);
    s
}

impl EdgeData {
    /// Writes edge sections (`e_arc`, `e_loop`, `e_flags`, `e_w:<profile>`).
    fn write(&self, w: &mut Writer, profiles: &[&str], first_out: &[u32], head: &[u32]) {
        #[cfg(debug_assertions)]
        for (i, &a) in self.arc.iter().enumerate() {
            let (s, t) = (self.end[2 * i], self.end[2 * i + 1]);
            if a == INVALID {
                debug_assert_eq!(s, t, "edge {i} without an arc is not a loop");
            } else {
                let tail = (first_out.partition_point(|&o| o <= a) - 1) as u32;
                let ends = if self.flags[i] & E_SOURCE_LOW != 0 {
                    (tail, head[a as usize])
                } else {
                    (head[a as usize], tail)
                };
                debug_assert_eq!((s, t), ends, "edge {i}: its ends are not its arc's");
            }
        }
        let _ = (first_out, head);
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
        if self.m_dir.is_empty() {
            return;
        }
        let mut ends = Vec::with_capacity(2 * self.m_ends.len());
        let mut arcs = self.m_ends.iter();
        for (&d, &n) in self.m_dir.iter().zip(&self.m_count) {
            let (e, r) = (d as usize / 2, d as usize % 2);
            let base = [self.end[2 * e + r], self.end[2 * e + 1 - r]];
            for x in arcs.by_ref().take(n as usize) {
                let z = |s: usize| zigzag32((x[s] as i32).wrapping_sub(base[s] as i32));
                ends.extend_from_slice(&[z(0), z(1)]);
            }
        }
        let counted = |n: usize, v: &[u32]| {
            let mut out = (n as u32).to_le_bytes().to_vec();
            bp32::encode(v, &mut out);
            out
        };
        let less_one: Vec<u32> = self.m_count.iter().map(|n| n - 1).collect();
        w.u8s("m_dir", &counted(self.m_dir.len(), &gaps(&self.m_dir)))
            .u8s("m_count", &bp(&less_one))
            .u8s("m_ends", &counted(self.m_ends.len(), &ends));
    }

    /// The version of a chunk with these edges.
    fn version(&self) -> u32 {
        if self.m_dir.is_empty() {
            VERSION_7
        } else {
            VERSION_9
        }
    }
}

/// The 0-1-2-4 StreamVByte of `v`.
fn svb_bytes(v: &[u32]) -> Vec<u8> {
    let mut s = Vec::new();
    cch::svb::encode(v, &mut s);
    s
}

/// Geometry chunks shared between groups are stored once from this size up;
/// smaller ones get a copy next to each part needing them.
pub const SHARE_MIN: usize = 16384;

/// One separator piece being built for a group.
struct PieceBuild {
    /// Local parent piece index within the group, or [`INVALID`] for a root piece.
    parent: u32,
    begin: u32,
    own_begin: u32,
    end: u32,
    flags: u8,
    /// Global ranks owned by this piece (strictly ascending).
    ranks: Vec<u32>,
    /// Upward CSR offsets (`ranks.len() + 1`).
    first: Vec<u32>,
    /// Upward heads in dense ancestor-local ID space.
    head: Vec<u32>,
    /// Global CCH upward arc index for each local upward arc.
    global_arc: Vec<u32>,
    /// Ancestor chain `[lp, parent(lp), ..., root]` (local piece indices).
    anc_pieces: Vec<u32>,
    /// Cumulative vertex offsets along `anc_pieces`.
    anc_voff: Vec<u32>,
}

/// The cut of one group's topology into separator pieces and cells.
struct GroupCut<'c> {
    cch: &'c Cch<'c>,
    cells: Vec<(u32, u32)>,
    cell_of: Vec<u32>,
    cell_parent_piece: Vec<u32>,
    pieces: Vec<PieceBuild>,
    piece_of: Vec<u32>,
    piece_local: Vec<u32>,
    /// Per cell: upward CSR (local handles) and boundary (ancestor-local IDs
    /// in `cell_parent_piece[c]`'s ancestor chain).
    c_first: Vec<Vec<u32>>,
    c_head: Vec<Vec<u32>>,
    boundary: Vec<Vec<u32>>,
}

/// Assigns `piece_id` as `cell_parent_piece` for all cells starting inside
/// rank range `[b, e)`, verifying they stay within `bound`.
fn assign_cells_parent(
    cells: &[(u32, u32)],
    b: u32,
    e: u32,
    bound: u32,
    piece_id: u32,
    out: &mut [u32],
) {
    let lo = cells.partition_point(|&(cb, _)| cb < b);
    let mut c = lo;
    while c < cells.len() && cells[c].0 < e {
        assert!(cells[c].1 <= bound, "cell crosses separator node boundary");
        out[c] = piece_id;
        c += 1;
    }
}

fn cut<'c>(cch: &'c Cch<'c>, cells: Vec<(u32, u32)>, piece_max_arcs: usize) -> GroupCut<'c> {
    let n = cch.node_count();
    let mut cell_of = vec![INVALID; n];
    for (c, &(b, e)) in cells.iter().enumerate() {
        for r in b..e {
            cell_of[r as usize] = c as u32;
        }
    }
    let tree = &cch.tree;
    let k_tree = tree.len();
    let mut children: Vec<Vec<u32>> = vec![Vec::new(); k_tree];
    for i in 1..k_tree {
        children[tree.parent[i] as usize].push(i as u32);
    }
    let mut own_nodes = vec![0usize; k_tree];
    let mut sub_nodes = vec![0usize; k_tree];
    let mut sub_arcs = vec![0usize; k_tree];
    for i in (0..k_tree).rev() {
        let mut on = 0usize;
        let mut oa = 0usize;
        for r in tree.own_begin[i]..tree.end[i] {
            if cell_of[r as usize] == INVALID {
                on += 1;
                oa += cch.up_arcs(r).len();
            }
        }
        own_nodes[i] = on;
        let mut sn = on;
        let mut sa = oa;
        for &ch in &children[i] {
            sn += sub_nodes[ch as usize];
            sa += sub_arcs[ch as usize];
        }
        sub_nodes[i] = sn;
        sub_arcs[i] = sa;
    }

    let mut pieces: Vec<PieceBuild> = Vec::new();
    let mut cell_parent_piece = vec![INVALID; cells.len()];
    #[allow(clippy::too_many_arguments)]
    fn emit_pieces(
        i: usize,
        parent_piece: u32,
        parent_bound: u32,
        tree: &SeparatorTree,
        children: &[Vec<u32>],
        own_nodes: &[usize],
        sub_nodes: &[usize],
        sub_arcs: &[usize],
        cell_of: &[u32],
        cells: &[(u32, u32)],
        piece_max_arcs: usize,
        pieces: &mut Vec<PieceBuild>,
        cell_parent_piece: &mut [u32],
    ) {
        if sub_nodes[i] == 0 {
            assign_cells_parent(
                cells,
                tree.begin[i],
                tree.end[i],
                parent_bound,
                parent_piece,
                cell_parent_piece,
            );
            return;
        }
        if sub_arcs[i] <= piece_max_arcs {
            let has_desc_t = sub_nodes[i] > own_nodes[i];
            let flags = if has_desc_t { PIECE_LEAF } else { 0 };
            let scan_start = if has_desc_t {
                tree.begin[i]
            } else {
                tree.own_begin[i]
            };
            let ranks: Vec<u32> = (scan_start..tree.end[i])
                .filter(|&r| cell_of[r as usize] == INVALID)
                .collect();
            debug_assert_eq!(ranks.len(), sub_nodes[i]);
            let lp = pieces.len() as u32;
            pieces.push(PieceBuild {
                parent: parent_piece,
                begin: tree.begin[i],
                own_begin: tree.own_begin[i],
                end: tree.end[i],
                flags,
                ranks,
                first: Vec::new(),
                head: Vec::new(),
                global_arc: Vec::new(),
                anc_pieces: Vec::new(),
                anc_voff: Vec::new(),
            });
            assign_cells_parent(
                cells,
                tree.begin[i],
                tree.end[i],
                tree.end[i],
                lp,
                cell_parent_piece,
            );
            return;
        }
        let next_parent = if own_nodes[i] == 0 {
            parent_piece
        } else {
            let ranks: Vec<u32> = (tree.own_begin[i]..tree.end[i])
                .filter(|&r| cell_of[r as usize] == INVALID)
                .collect();
            debug_assert_eq!(ranks.len(), own_nodes[i]);
            let lp = pieces.len() as u32;
            pieces.push(PieceBuild {
                parent: parent_piece,
                begin: tree.begin[i],
                own_begin: tree.own_begin[i],
                end: tree.end[i],
                flags: 0,
                ranks,
                first: Vec::new(),
                head: Vec::new(),
                global_arc: Vec::new(),
                anc_pieces: Vec::new(),
                anc_voff: Vec::new(),
            });
            lp
        };
        for &ch in &children[i] {
            emit_pieces(
                ch as usize,
                next_parent,
                tree.own_begin[i],
                tree,
                children,
                own_nodes,
                sub_nodes,
                sub_arcs,
                cell_of,
                cells,
                piece_max_arcs,
                pieces,
                cell_parent_piece,
            );
        }
    }

    if k_tree > 0 {
        emit_pieces(
            0,
            INVALID,
            tree.end[0],
            tree,
            &children,
            &own_nodes,
            &sub_nodes,
            &sub_arcs,
            &cell_of,
            &cells,
            piece_max_arcs,
            &mut pieces,
            &mut cell_parent_piece,
        );
    }

    // Build rank -> (piece, local_idx) map and ancestor chains.
    let mut piece_of = vec![INVALID; n];
    let mut piece_local = vec![INVALID; n];
    for (lp, pb) in pieces.iter().enumerate() {
        for (li, &r) in pb.ranks.iter().enumerate() {
            assert_eq!(piece_of[r as usize], INVALID, "rank in two pieces");
            piece_of[r as usize] = lp as u32;
            piece_local[r as usize] = li as u32;
        }
    }
    for r in 0..n {
        assert!(
            (cell_of[r] == INVALID) != (piece_of[r] == INVALID),
            "rank {r} must be in exactly one cell or piece"
        );
    }

    let np = pieces.len();
    for lp in 0..np {
        let mut ancs = Vec::new();
        let mut voff = Vec::new();
        let mut cur = lp as u32;
        let mut off = 0u32;
        while cur != INVALID {
            ancs.push(cur);
            voff.push(off);
            off += pieces[cur as usize].ranks.len() as u32;
            cur = pieces[cur as usize].parent;
        }
        voff.push(off);
        pieces[lp].anc_pieces = ancs;
        pieces[lp].anc_voff = voff;
    }

    let to_anc = |pieces: &[PieceBuild], lp: usize, target_rank: u32| -> u32 {
        let tp = piece_of[target_rank as usize];
        assert!(tp != INVALID, "target rank {target_rank} not in any piece");
        let tl = piece_local[target_rank as usize];
        let pb = &pieces[lp];
        let j = pb
            .anc_pieces
            .iter()
            .position(|&ap| ap == tp)
            .expect("target piece is an ancestor");
        pb.anc_voff[j] + tl
    };

    // Build each piece's upward CSR in dense ancestor-local ID space.
    for lp in 0..np {
        let mut first = Vec::with_capacity(pieces[lp].ranks.len() + 1);
        first.push(0u32);
        let mut head = Vec::new();
        let mut global_arc = Vec::new();
        for (u, &r) in pieces[lp].ranks.iter().enumerate() {
            let mut prev: Option<u32> = None;
            for a in cch.up_arcs(r) {
                let h = cch.up_head[a];
                let ah = to_anc(&pieces, lp, h);
                assert!(ah > u as u32, "piece upward head not strictly above tail");
                if let Some(p) = prev {
                    assert!(ah > p, "piece upward heads not strictly ascending");
                }
                prev = Some(ah);
                head.push(ah);
                global_arc.push(a as u32);
            }
            first.push(head.len() as u32);
        }
        pieces[lp].first = first;
        pieces[lp].head = head;
        pieces[lp].global_arc = global_arc;
    }

    // Build each cell's upward CSR and ancestor-local boundary list.
    let (mut c_first, mut c_head, mut bounds) = (
        Vec::with_capacity(cells.len()),
        Vec::with_capacity(cells.len()),
        Vec::with_capacity(cells.len()),
    );
    for (c, &(b, e)) in cells.iter().enumerate() {
        let k = e - b;
        let pp = cell_parent_piece[c];
        let mut boundary: Vec<u32> = Vec::new();
        for r in b..e {
            for a in cch.up_arcs(r) {
                let h = cch.up_head[a];
                if cell_of[h as usize] != c as u32 {
                    assert!(piece_of[h as usize] != INVALID, "an arc joins two cells");
                    assert!(h >= e, "a boundary vertex below its cell");
                    assert!(pp != INVALID, "cell with boundary has no parent piece");
                    boundary.push(to_anc(&pieces, pp as usize, h));
                }
            }
        }
        boundary.sort_unstable();
        boundary.dedup();
        let mut first = Vec::with_capacity(k as usize + 1);
        first.push(0u32);
        let mut head = Vec::new();
        for r in b..e {
            for a in cch.up_arcs(r) {
                let h = cch.up_head[a];
                head.push(if cell_of[h as usize] == c as u32 {
                    h - b
                } else {
                    let ah = to_anc(&pieces, pp as usize, h);
                    k + boundary.binary_search(&ah).unwrap() as u32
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
        cell_parent_piece,
        pieces,
        piece_of,
        piece_local,
        c_first,
        c_head,
        boundary: bounds,
    }
}

impl GroupCut<'_> {
    fn to_anc(&self, lp: usize, target_rank: u32) -> u32 {
        let tp = self.piece_of[target_rank as usize];
        assert!(tp != INVALID, "target rank not in any piece");
        let tl = self.piece_local[target_rank as usize];
        let pb = &self.pieces[lp];
        let j = pb
            .anc_pieces
            .iter()
            .position(|&ap| ap == tp)
            .expect("target piece is an ancestor");
        pb.anc_voff[j] + tl
    }

    /// Number of parts (`pieces + cells`) in this group.
    fn part_count(&self) -> usize {
        self.pieces.len() + self.cells.len()
    }

    /// Local part index (`0..S_g` for pieces, `S_g..S_g+M_g` for cells) of an
    /// original edge with endpoint ranks `(ru, rv)`.
    fn part_of(&self, ru: u32, rv: u32) -> u32 {
        let (cu, cv) = (self.cell_of[ru as usize], self.cell_of[rv as usize]);
        assert!(
            cu == INVALID || cv == INVALID || cu == cv,
            "an edge joins two cells"
        );
        let c = if cu != INVALID { cu } else { cv };
        if c != INVALID {
            return self.pieces.len() as u32 + c;
        }
        let lo = ru.min(rv);
        let lp = self.piece_of[lo as usize];
        assert!(lp != INVALID, "edge rank not in any piece");
        lp
    }

    /// Local handle of rank `r` in local part `lp`.
    fn local(&self, lp: u32, r: u32) -> u32 {
        let ns = self.pieces.len() as u32;
        if lp < ns {
            return self.to_anc(lp as usize, r);
        }
        let c = (lp - ns) as usize;
        let (b, e) = self.cells[c];
        if r >= b && r < e {
            r - b
        } else {
            let pp = self.cell_parent_piece[c];
            let ah = self.to_anc(pp as usize, r);
            (e - b) + self.boundary[c].binary_search(&ah).unwrap() as u32
        }
    }

    /// The local arc of local part `lp` joining local handles `lo < hi`.
    fn arc(&self, lp: u32, lo: u32, hi: u32) -> u32 {
        let ns = self.pieces.len() as u32;
        let (first, head) = if lp < ns {
            let pb = &self.pieces[lp as usize];
            (&pb.first, &pb.head)
        } else {
            let c = (lp - ns) as usize;
            (&self.c_first[c], &self.c_head[c])
        };
        let r = first[lo as usize] as usize..first[lo as usize + 1] as usize;
        let i = head[r.clone()]
            .binary_search(&hi)
            .expect("edge arc in its part");
        (r.start + i) as u32
    }
}

/// The byte estimate of the cut: the bytes of a cell with its geometry
/// chunks, from its vertices, arcs and edges (an edge counts in the cell of
/// its lower end), in bytes per unit.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Estimate {
    /// Per vertex (`up_first_out`).
    pub vertex: f64,
    /// Per upward arc (`up_head`).
    pub arc: f64,
    /// Per edge, its routing data (`e_arc`, `e_flags`)...
    pub edge: f64,
    /// ... and per profile of the group (`e_w:<profile>`).
    pub profile: f64,
    /// Per edge, its geometry...
    pub geom_edge: f64,
    /// ... per shape point...
    pub geom_point: f64,
    /// ... and per snapping segment.
    pub geom_seg: f64,
}

impl Estimate {
    /// Format 5's sizes.
    pub const FORMAT5: Estimate = Estimate {
        vertex: 4.0,
        arc: 4.0,
        edge: 13.0,
        profile: 8.0,
        geom_edge: 20.0,
        geom_point: 8.0,
        geom_seg: 4.0,
    };

    /// Format 6 phase 1 sizes.
    pub const PHASE1: Estimate = Estimate {
        geom_edge: 5.0,
        geom_point: 2.85,
        geom_seg: 0.0,
        ..Estimate::FORMAT5
    };
}

impl Default for Estimate {
    /// Format 6/7 compact chunk sizes.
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
    /// Most bytes of a cell with its geometry (an estimate).
    pub max_bytes: u64,
    /// Optional cap on the cells of a group (0: no cap).
    pub cells: u32,
    /// Most upward arcs coalesced into a leaf separator piece (default
    /// [`DEFAULT_PIECE_MAX_ARCS`]).
    pub piece_max_arcs: usize,
    /// Cells per `OSMRCPAG` manifest page in `NAME.rcellsidx` (0: inline all
    /// cells in `NAME.rcells`; default [`DEFAULT_PAGE_CELLS`]).
    pub page_cells: usize,
    /// Most boxes per cell covering its segments (rounded down to a power of
    /// two: the leaves of a k-d split).
    pub boxes: u32,
    /// A geometry chunk shared with a part of an earlier group is stored once
    /// from this size up; smaller ones get a copy next to each part needing
    /// them (default [`SHARE_MIN`]).
    pub share_min: usize,
    /// Emit Layer 1 bounded-depth prefetch in `OSMRSEPM` and sparsity-gated
    /// Layer 2 pre-unpacked `OSMRTRAN` transit chunks with transit/local
    /// geometry split (format 10; default `true`). Set `false` for legacy
    /// format 9/7 output.
    pub transit: bool,
    /// Emit exact `(length_dm, time_ds)` shortcut summaries in `OSMRSEPM` so
    /// `ROUTE_COST_ONLY` returns exact length/time with 0 transit fetches
    /// (format 10; default `false` to save ~10–12% pack size and per-query
    /// `OSMRSEPM` bandwidth).
    pub summaries: bool,
    /// Sparsity gate for per-group Layer 2 `OSMRTRAN` + transit-geometry split:
    /// a group receives `OSMRTRAN` iff `(transit_edges / cell_edges) * metrics <= transit_max_ratio`
    /// (default `0.75`). Set `f32::INFINITY` to force all groups, or `0.0` to
    /// disable `OSMRTRAN` while keeping Layer 1 prefetch.
    pub transit_max_ratio: f32,
    /// Maximum piece-tree lookahead depth for Layer 1 `need_items` prefetch
    /// (default `3`, strictly O(1) items per arc at Planet scale; `0` = unbounded).
    pub prefetch_depth: usize,
    /// The byte estimate of the cut.
    pub estimate: Estimate,
}

impl Default for CutOptions {
    fn default() -> Self {
        CutOptions {
            max_vertices: u32::MAX,
            max_bytes: 128 << 10,
            cells: 0,
            piece_max_arcs: DEFAULT_PIECE_MAX_ARCS,
            page_cells: DEFAULT_PAGE_CELLS,
            boxes: 16,
            share_min: SHARE_MIN,
            transit: true,
            summaries: false,
            transit_max_ratio: 0.75,
            prefetch_depth: 3,
            estimate: Estimate::default(),
        }
    }
}

impl CutOptions {
    /// The options that shape the cells, as text: the cells of a partition
    /// made with others are not kept ([`crate::partition`]).
    pub fn key(&self) -> String {
        format!(
            "vertices {} bytes {} cells {} {:?}",
            self.max_vertices, self.max_bytes, self.cells, self.estimate
        )
    }
}

/// Splits a monolithic pack into cells of at most `max_cell` vertices per
/// group.
pub fn split(pack: &Pack, max_cell: u32) -> CellPack {
    split_with(
        pack,
        &CutOptions {
            max_vertices: max_cell,
            max_bytes: u64::MAX,
            cells: 0,
            ..Default::default()
        },
    )
}

/// Boxes covering segments (`[min x, min y, max x, max y]` each): the leaves
/// of a k-d split of depth `depth`.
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
    let mid = segs.len() / 2;
    segs.select_nth_unstable_by(mid, |p, q| {
        (p[axis] + p[axis + 2])
            .total_cmp(&(q[axis] + q[axis + 2]))
            .then_with(|| p[0].total_cmp(&q[0]))
            .then_with(|| p[1].total_cmp(&q[1]))
            .then_with(|| p[2].total_cmp(&q[2]))
            .then_with(|| p[3].total_cmp(&q[3]))
    });
    let (lo, hi) = segs.split_at_mut(mid);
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

/// Sorts edges by the Hilbert key of the centre of their points' extent.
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
    let (manifest, index, stats) = split_into(pack, opt, &mut chunks).expect("writing to memory");
    CellPack {
        manifest,
        index,
        chunks,
        stats,
    }
}

/// Metadata recorded for each chunk appended to `NAME.rchunks`.
struct ChunkRecord {
    kind: u8,
    arg0: u32,
    arg1: u32,
    offset: u64,
    length: u32,
    hash: [u8; HASH_BYTES],
}

/// The chunks file being written: each chunk's metadata and SHA-256/128 hash.
struct ChunkSink<'w, W: Write> {
    w: &'w mut W,
    records: Vec<ChunkRecord>,
    len: u64,
}

impl<W: Write> ChunkSink<'_, W> {
    /// Appends a chunk with a precomputed hash; returns its global chunk id.
    fn push_hashed(
        &mut self,
        kind: u8,
        arg0: u32,
        arg1: u32,
        ch: &[u8],
        hash: [u8; HASH_BYTES],
    ) -> std::io::Result<u32> {
        let id = self.records.len() as u32;
        let length = u32::try_from(ch.len()).expect("chunk fits in u32");
        self.records.push(ChunkRecord {
            kind,
            arg0,
            arg1,
            offset: self.len,
            length,
            hash,
        });
        self.w.write_all(ch)?;
        self.len += ch.len() as u64;
        Ok(id)
    }

    fn count(&self) -> u32 {
        self.records.len() as u32
    }
}

/// Temporary blob store for pre-encoded `OSMRSEPM` chunks: stays in memory up
/// to `MEM_CAP` bytes (zero I/O for regional extracts) and spills overflow
/// blobs to a temporary file so Planet-scale builds stay bounded in RAM.
struct SpillStore {
    blobs: Vec<(SpillEntry, [u8; HASH_BYTES])>,
    mem_bytes: usize,
    file: Option<std::fs::File>,
    file_path: Option<std::path::PathBuf>,
    file_len: u64,
}

enum SpillEntry {
    Mem(Vec<u8>),
    File { off: u64, len: usize },
    Taken,
}

impl SpillStore {
    const MEM_CAP: usize = 256 * 1024 * 1024;

    fn new() -> Self {
        Self {
            blobs: Vec::new(),
            mem_bytes: 0,
            file: None,
            file_path: None,
            file_len: 0,
        }
    }

    fn push(&mut self, bytes: Vec<u8>, hash: [u8; HASH_BYTES]) -> std::io::Result<usize> {
        let id = self.blobs.len();
        if self.mem_bytes.saturating_add(bytes.len()) <= Self::MEM_CAP {
            self.mem_bytes += bytes.len();
            self.blobs.push((SpillEntry::Mem(bytes), hash));
            return Ok(id);
        }
        if self.file.is_none() {
            static SEQ: AtomicU64 = AtomicU64::new(0);
            let n = SEQ.fetch_add(1, Ordering::Relaxed);
            let path = std::env::temp_dir()
                .join(format!("cch-cells-spill-{}-{n}.tmp", std::process::id()));
            let f = std::fs::OpenOptions::new()
                .create(true)
                .truncate(true)
                .read(true)
                .write(true)
                .open(&path)?;
            self.file = Some(f);
            self.file_path = Some(path);
        }
        let off = self.file_len;
        let len = bytes.len();
        self.file.as_mut().unwrap().write_all(&bytes)?;
        self.file_len += len as u64;
        self.blobs.push((SpillEntry::File { off, len }, hash));
        Ok(id)
    }

    fn take(&mut self, id: usize, buf: &mut Vec<u8>) -> std::io::Result<[u8; HASH_BYTES]> {
        let (entry, hash) = &mut self.blobs[id];
        let h = *hash;
        match std::mem::replace(entry, SpillEntry::Taken) {
            SpillEntry::Mem(v) => {
                self.mem_bytes = self.mem_bytes.saturating_sub(v.len());
                *buf = v;
            }
            SpillEntry::File { off, len } => {
                buf.resize(len, 0);
                let f = self.file.as_mut().unwrap();
                f.seek(SeekFrom::Start(off))?;
                f.read_exact(buf)?;
            }
            SpillEntry::Taken => unreachable!("SpillStore blob taken twice"),
        }
        Ok(h)
    }
}

impl Drop for SpillStore {
    fn drop(&mut self) {
        self.file.take();
        if let Some(p) = self.file_path.take() {
            let _ = std::fs::remove_file(p);
        }
    }
}

/// Writes the chunk table sections for the given chunk ids into `w`.
fn write_chunk_table(w: &mut Writer, ids: &[u32], records: &[ChunkRecord]) {
    let n = ids.len();
    let mut kinds = Vec::with_capacity(n);
    let mut arg0 = Vec::with_capacity(n);
    let mut arg1 = Vec::with_capacity(n);
    let mut offsets = Vec::with_capacity(n);
    let mut lens = Vec::with_capacity(n);
    let mut hashes = Vec::with_capacity(HASH_BYTES * n);
    for &id in ids {
        let r = &records[id as usize];
        kinds.push(r.kind);
        arg0.push(r.arg0);
        arg1.push(r.arg1);
        offsets.push(r.offset as f64);
        lens.push(r.length);
        hashes.extend_from_slice(&r.hash);
    }
    w.u32s("chunk_id", ids)
        .u8s("chunk_kind", &kinds)
        .u32s("chunk_arg0", &arg0)
        .u32s("chunk_arg1", &arg1)
        .f64s("chunk_offset", &offsets)
        .u32s("chunk_len", &lens)
        .u8s("chunk_hash", &hashes);
}

/// Cell metadata collected before emitting `OSMRCPAG` pages or inline sections.
struct CellMetaArrays {
    rank: Vec<[u32; 2]>,
    parent_piece: Vec<u32>,
    bbox: Vec<[f32; 4]>,
    box_first: Vec<u32>,
    boxes: Vec<[f32; 4]>,
    mask: Vec<u32>,
    stats: Vec<[u32; 4]>,
    chunk: Vec<u32>,
    geoms: Vec<Vec<u32>>,
    geom_chunks: Vec<Vec<u32>>,
    tgeom_count: Vec<u32>,
    transit_chunks: Vec<Vec<u32>>,
    use_transit: bool,
}

/// Writes the cell sections for cells `range` (rebasing `cell_box_first` and
/// `cell_geom_first` to 0).
fn write_cells_sections(w: &mut Writer, cm: &CellMetaArrays, range: std::ops::Range<usize>) {
    let m = range.len();
    let mut ranks = Vec::with_capacity(2 * m);
    let mut parent_piece = Vec::with_capacity(m);
    let mut bbox = Vec::with_capacity(4 * m);
    let mut box_first = Vec::with_capacity(m + 1);
    let mut boxes = Vec::new();
    let mut mask = Vec::with_capacity(m);
    let mut stats = Vec::with_capacity(4 * m);
    let mut cell_chunk = Vec::with_capacity(m);
    let mut geom_first = Vec::with_capacity(m + 1);
    let mut geoms = Vec::new();
    let mut geom_chunks = Vec::new();
    let mut tgeom_count = Vec::with_capacity(m);
    let mut transit_first = Vec::with_capacity(m + 1);
    let mut transit_chunks = Vec::new();
    box_first.push(0u32);
    geom_first.push(0u32);
    transit_first.push(0u32);
    for c in range {
        ranks.extend_from_slice(&cm.rank[c]);
        parent_piece.push(cm.parent_piece[c]);
        bbox.extend_from_slice(&cm.bbox[c]);
        let (b0, b1) = (cm.box_first[c] as usize, cm.box_first[c + 1] as usize);
        for b in &cm.boxes[b0..b1] {
            boxes.extend_from_slice(b);
        }
        box_first.push((boxes.len() / 4) as u32);
        mask.push(cm.mask[c]);
        stats.extend_from_slice(&cm.stats[c]);
        cell_chunk.push(cm.chunk[c]);
        geoms.extend_from_slice(&cm.geoms[c]);
        geom_chunks.extend_from_slice(&cm.geom_chunks[c]);
        geom_first.push(geoms.len() as u32);
        if cm.use_transit {
            tgeom_count.push(cm.tgeom_count[c]);
            if cm.transit_chunks[c].iter().any(|&x| x != INVALID) {
                transit_chunks.extend_from_slice(&cm.transit_chunks[c]);
            }
            transit_first.push(transit_chunks.len() as u32);
        }
    }
    w.u32s("cell_rank", &ranks)
        .u32s("cell_parent_piece", &parent_piece)
        .f32s("cell_bbox", &bbox)
        .u32s("cell_box_first", &box_first)
        .f32s("cell_boxes", &boxes)
        .u32s("cell_mask", &mask)
        .u32s("cell_stats", &stats)
        .u32s("cell_chunk", &cell_chunk)
        .u32s("cell_geom_first", &geom_first)
        .u32s("cell_geom", &geoms)
        .u32s("cell_geom_chunk", &geom_chunks);
    if cm.use_transit {
        w.u32s("cell_tgeom_count", &tgeom_count)
            .u32s("cell_transit_first", &transit_first)
            .u32s("cell_transit_chunk", &transit_chunks);
    }
}

/// [`split_with`], the chunks file written to `out` as the chunks are made;
/// returns `(manifest, index, stats)` where `index` is empty when unpaged.
pub fn split_into<W: Write>(
    pack: &Pack,
    opt: &CutOptions,
    out: &mut W,
) -> std::io::Result<(Vec<u8>, Vec<u8>, CellStats)> {
    split_into_keeping(pack, opt, &[], out)
}

/// [`split_into`], keeping the cells `kept` of each group where their sizes
/// allow ([`choose_cells_keeping`]; a group past the end: none).
pub fn split_into_keeping<W: Write>(
    pack: &Pack,
    opt: &CutOptions,
    kept: &[Vec<(u32, u32)>],
    out: &mut W,
) -> std::io::Result<(Vec<u8>, Vec<u8>, CellStats)> {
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
    let group_metrics: Vec<Vec<usize>> = (0..ng)
        .map(|g| (0..nk).filter(|&k| pack.metric_group[k] == g).collect())
        .collect();
    let group_mask: Vec<u32> = (0..ng)
        .map(|g| group_metrics[g].iter().fold(0, |m, &k| m | 1 << k))
        .collect();
    // An arc of each direction of an edge in the graph of a group: all have the
    // same weights.
    let arcs_in = |g: usize, e: usize| {
        [0, 1].map(|r| pack.arcs(g, e as u32, r).first().map_or(INVALID, |&a| a))
    };
    let open_in = |g: usize, a: u32| {
        a != INVALID
            && group_profiles[g]
                .iter()
                .any(|&k| pack.weights(k)[a as usize] != INF)
    };
    if let cch::pack::ShapeCoords::F32(xy) = &pack.shape_xy
        && let Some(&v) = xy.iter().find(|&&v| grid_of(v).is_none())
    {
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            format!(
                "shape coordinate {v} is not on the 0.1 grid: a monolithic pack from before \
                 cell pack format 6; rebuild it with osmq routing-pack"
            ),
        ));
    }
    {
        let np_pts = pack.point_count();
        let expected_segs = np_pts.saturating_sub(ne);
        assert_eq!(
            pack.snap_seg.len(),
            expected_segs,
            "snap_seg leaves out segments: the cell pack snaps to every segment"
        );
        let mut is_end = vec![0u64; np_pts.div_ceil(64)];
        for e in 1..=ne {
            let last = (pack.shape_first.get(e) - 1) as usize;
            is_end[last / 64] |= 1u64 << (last % 64);
        }
        let mut seen = vec![0u64; np_pts.div_ceil(64)];
        for i in 0..pack.snap_seg.len() {
            let pu = pack.snap_seg.get(i) as usize;
            assert!(
                pu + 1 < np_pts && (is_end[pu / 64] & (1u64 << (pu % 64))) == 0,
                "snap_seg names an invalid segment"
            );
            assert!(
                seen[pu / 64] & (1u64 << (pu % 64)) == 0,
                "snap_seg names a segment twice"
            );
            seen[pu / 64] |= 1u64 << (pu % 64);
        }
    }

    // Cut each group's separator tree into cells and separator pieces.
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
                let [fa, ba] = arcs_in(g, e);
                if !(open_in(g, fa) || open_in(g, ba)) {
                    continue;
                }
                let [u, v] = pack.edge_ends[e];
                let r = cch.rank[u as usize].min(cch.rank[v as usize]);
                let pts = pack.points(e as u32);
                let npts = (pts.end - pts.start) as usize;
                w[r as usize] += est.edge
                    + est.profile * group_profiles[g].len() as f64
                    + est.geom_edge
                    + est.geom_point * npts as f64
                    + est.geom_seg * (npts - 1) as f64;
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
            let kept = kept.get(g).map_or(&[][..], |k| k);
            let cells = choose_cells_keeping(&cch.tree, kept, |b, e, s| {
                let scaled = |x: u64| (x as f64 * s) as u64;
                (e - b) as u64 <= scaled(opt.max_vertices.max(1) as u64)
                    && prefix[e as usize] - prefix[b as usize] <= scaled(max_bytes)
            });
            cut(cch, cells, opt.piece_max_arcs)
        })
        .collect();
    crate::memtrace("cuts");

    // Global offsets of pieces, cells, and parts (per group: pieces then cells).
    let mut first_piece = Vec::with_capacity(ng);
    let mut first_cell = Vec::with_capacity(ng);
    let mut first_part = Vec::with_capacity(ng);
    let (mut total_pieces, mut total_cells, mut np) = (0usize, 0usize, 0u32);
    for c in &cuts {
        first_piece.push(total_pieces);
        first_cell.push(total_cells);
        first_part.push(np);
        total_pieces += c.pieces.len();
        total_cells += c.cells.len();
        np += c.part_count() as u32;
    }

    // Assign each edge its owning part in each group.
    // Separator pieces each receive at most one dedicated (unshared) geometry
    // chunk so piece geometry is never fragmented across hundreds of cells of
    // another group; cell edges continue to share geometry chunks across groups.
    let mut piece_edge_lists: Vec<Vec<u32>> = vec![Vec::new(); total_pieces];
    let mut keys_flat: Vec<u32> = vec![INVALID; ne * ng];
    for e in 0..ne {
        let [u, v] = pack.edge_ends[e];
        let key = &mut keys_flat[e * ng..(e + 1) * ng];
        let mut in_any = false;
        for g in 0..ng {
            let [fa, ba] = arcs_in(g, e);
            if open_in(g, fa) || open_in(g, ba) {
                let cch = &pack.cchs[g];
                let (ru, rv) = (cch.rank[u as usize], cch.rank[v as usize]);
                assert!(
                    ru != INVALID && rv != INVALID,
                    "an edge of a group outside its topology"
                );
                let lp = cuts[g].part_of(ru, rv);
                let ns_g = cuts[g].pieces.len() as u32;
                if lp < ns_g {
                    piece_edge_lists[first_piece[g] + lp as usize].push(e as u32);
                } else {
                    key[g] = first_part[g] + lp;
                }
                in_any = true;
            }
        }
        assert!(in_any, "an edge in no group");
    }
    let key_of = |e: usize| &keys_flat[e * ng..(e + 1) * ng];
    crate::memtrace("keys");

    let n_threads = std::thread::available_parallelism()
        .map(usize::from)
        .unwrap_or(1);
    let use_transit = opt.transit && total_pieces > 0;
    let use_summaries = use_transit && opt.summaries;
    let paged = opt.page_cells > 0 && total_cells > opt.page_cells;
    let mut group_first_page = vec![0u32; ng];
    if paged {
        let mut acc = 0u32;
        for g in 0..ng {
            group_first_page[g] = acc;
            acc += cuts[g].cells.len().div_ceil(opt.page_cells) as u32;
        }
    }

    // Dedicated piece geometry chunks do not depend on `edge_transit_mask`, so
    // build and Hilbert-sort them upfront so `edge_local` is final before the
    // single customization pass below.
    let mut geom_edges: Vec<Vec<u32>> = Vec::new();
    let mut geom_tmask: Vec<u32> = Vec::new();
    let mut part_geom: Vec<Vec<u32>> = vec![Vec::new(); np as usize];
    for g in 0..ng {
        let ns_g = cuts[g].pieces.len();
        for lp in 0..ns_g {
            let p_global = first_piece[g] + lp;
            let es = std::mem::take(&mut piece_edge_lists[p_global]);
            if !es.is_empty() {
                let q = geom_edges.len() as u32;
                geom_edges.push(es);
                geom_tmask.push(0);
                part_geom[first_part[g] as usize + lp].push(q);
            }
        }
    }
    drop(piece_edge_lists);
    let piece_geoms = geom_edges.len();
    if n_threads > 1 && piece_geoms >= 8 {
        let chunk = piece_geoms.div_ceil(n_threads);
        std::thread::scope(|sc| {
            for slice in geom_edges[..piece_geoms].chunks_mut(chunk) {
                sc.spawn(move || {
                    for es in slice {
                        hilbert_sort(pack, es);
                    }
                });
            }
        });
    } else {
        for es in &mut geom_edges[..piece_geoms] {
            hilbert_sort(pack, es);
        }
    }

    let encode_sparse_down = |up: &[u32], down: &[u32]| -> Vec<u8> {
        let mut arcs = Vec::new();
        let mut vals = Vec::new();
        for (i, (&u, &d)) in up.iter().zip(down).enumerate() {
            if d != u {
                arcs.push(i as u32);
                vals.push(d);
            }
        }
        let ab = bp(&gaps(&arcs));
        let vb = bp(&vals);
        let mut out = Vec::with_capacity(8 + ab.len() + vb.len());
        out.extend_from_slice(&(arcs.len() as u32).to_le_bytes());
        out.extend_from_slice(&(ab.len() as u32).to_le_bytes());
        out.extend_from_slice(&ab);
        out.extend_from_slice(&vb);
        out
    };

    const LEAF_TAG: u32 = 1 << 31;
    struct RawTransit {
        /// `2 * orig_e + along` (mapped to cell-local transit geom edge in Pass 3).
        leaf_orig_e: Vec<u32>,
        leaf_w: Vec<u32>,
        leaf_time: Vec<u32>,
        leaf_head: Vec<u32>,
        nodes: Vec<(u32, u32)>,
    }
    struct PendingPm {
        p_global: u32,
        k: u32,
        a_p: u32,
        is_len_metric: bool,
        same_time: bool,
        w_up: Vec<u8>,
        w_down: Vec<u8>,
        how_up: Vec<u8>,
        how_down: Vec<u8>,
        len_up: Vec<u8>,
        len_down: Vec<u8>,
        time_up: Vec<u8>,
        time_down: Vec<u8>,
        n_sets: u32,
        need_items_len: u32,
        need_set: Vec<u8>,
        need_deg: Vec<u8>,
        need_items: Vec<u8>,
        tref_len: u32,
        tref_arc: Vec<u8>,
        tref_cell: Vec<u8>,
        tref_root: Vec<u8>,
    }
    let finish_pm = |pm: PendingPm, with_tref: bool| -> (Vec<u8>, [u8; HASH_BYTES]) {
        let tref_len = if with_tref { pm.tref_len } else { 0 };
        let has_ext = (use_summaries && (!pm.is_len_metric || !pm.same_time))
            || pm.n_sets > 0
            || tref_len > 0;
        let pm_ver = if has_ext { VERSION } else { VERSION_7 };
        let mut mw = Writer::new(PIECE_METRIC_MAGIC, pm_ver);
        mw.u32s("head", &[pm.p_global, pm.k, pm.a_p])
            .u8s("w_up", &pm.w_up)
            .u8s("w_down", &pm.w_down)
            .u8s("how_up", &pm.how_up)
            .u8s("how_down", &pm.how_down);
        if use_transit {
            if use_summaries {
                if !pm.is_len_metric {
                    mw.u8s("len_up", &pm.len_up).u8s("len_down", &pm.len_down);
                }
                if !pm.same_time {
                    mw.u8s("time_up", &pm.time_up)
                        .u8s("time_down", &pm.time_down);
                }
            }
            if pm.n_sets > 0 || tref_len > 0 {
                mw.u32s("ext_head", &[pm.n_sets, pm.need_items_len, tref_len]);
                if pm.n_sets > 0 {
                    mw.u8s("need_set", &pm.need_set)
                        .u8s("need_deg", &pm.need_deg)
                        .u8s("need_items", &pm.need_items);
                }
                if tref_len > 0 {
                    mw.u8s("tref_arc", &pm.tref_arc)
                        .u8s("tref_cell", &pm.tref_cell)
                        .u8s("tref_root", &pm.tref_root);
                }
            }
        }
        let bytes = mw.finish();
        let hash = sha256_128(&bytes);
        (bytes, hash)
    };

    // Single customization pass per `(group, metric)`: computes `OSMRSEPM`
    // chunks, Layer 1 prefetch `need_set`s, Layer 2 `RawTransit` DAGs, and
    // `edge_transit_mask` in one pass (no duplicate `parallel::customize` and
    // no dense `cch.arc_count()` helper arrays).
    let mut group_has_transit = vec![false; ng];
    let mut edge_transit_mask: Vec<u32> = if use_transit && opt.transit_max_ratio > 0.0 {
        vec![0; ne]
    } else {
        Vec::new()
    };
    let mut pm_store = SpillStore::new();
    let mut pm_blob_ids: Vec<Vec<Vec<usize>>> = vec![Vec::new(); ng];
    let mut raw_transits: Vec<Vec<Vec<Option<RawTransit>>>> = (0..ng).map(|_| Vec::new()).collect();

    for g in 0..ng {
        let cutg = &cuts[g];
        let cch = cutg.cch;
        let ns_g = cutg.pieces.len();
        let nm_g = cutg.cells.len();
        if ns_g == 0 {
            continue;
        }
        let gmetrics = &group_metrics[g];
        let n_ranks = cch.node_count();
        let gbit = 1u32 << g;
        let cell_part_lo = first_part[g] + ns_g as u32;

        // Compact separator-rank metadata (`< 1%` of `n_ranks`): replaces dense
        // `sep_arc_idx` (`4 B/arc`) and `arc_tail` (`4 B/arc`).
        let mut total_sep_ranks = 0u32;
        let mut total_sep_arcs = 0usize;
        let mut sep_piece: Vec<u32> = Vec::new();
        let mut sep_arc_base: Vec<u32> = Vec::new();
        let mut piece_depth = vec![0u16; ns_g];
        let mut rank_owner = if use_transit {
            vec![INVALID; n_ranks]
        } else {
            Vec::new()
        };
        if use_transit {
            for (lp, pb) in cutg.pieces.iter().enumerate() {
                for &r in &pb.ranks {
                    let sr = total_sep_ranks;
                    total_sep_ranks += 1;
                    rank_owner[r as usize] = sr;
                    sep_piece.push(lp as u32);
                    sep_arc_base.push(total_sep_arcs as u32);
                    total_sep_arcs += cch.up_arcs(r).len();
                }
                let mut d = 0u16;
                let mut cur = pb.parent;
                while cur != INVALID {
                    d = d.saturating_add(1);
                    cur = cutg.pieces[cur as usize].parent;
                }
                piece_depth[lp] = d;
            }
            for (lc, &(b, e)) in cutg.cells.iter().enumerate() {
                rank_owner[b as usize..e as usize].fill(total_sep_ranks + lc as u32);
            }
        }

        let mut might_have_transit = use_transit && opt.transit_max_ratio > 0.0 && nm_g > 0;
        let cell_edges_g = if might_have_transit {
            (0..ne)
                .filter(|&e| {
                    let p = key_of(e)[g];
                    p != INVALID && p >= cell_part_lo
                })
                .count()
        } else {
            0
        };
        let mut transit_edges_g = 0usize;
        let mut group_transits: Vec<Vec<Option<RawTransit>>> = Vec::new();
        let mut pending_pms: Vec<Vec<PendingPm>> = Vec::new();
        pm_blob_ids[g] = vec![Vec::new(); gmetrics.len()];

        // Precompute each piece's `orig_e -> local_e` map once per group.
        let piece_edge_maps: Vec<HashMap<u32, u32>> = (0..ns_g)
            .map(|lp| {
                let part = first_part[g] as usize + lp;
                let mut m = HashMap::new();
                let mut le = 0u32;
                for &q in &part_geom[part] {
                    for &e in &geom_edges[q as usize] {
                        m.insert(e, le);
                        le += 1;
                    }
                }
                m
            })
            .collect();

        let max_d = opt.prefetch_depth;
        let mut metric = Metric::new(cch);

        for (mi, &k) in gmetrics.iter().enumerate() {
            crate::parallel::customize(cch, &mut metric, pack.weights(k), n_threads)
                .expect("customisation of the pack");

            let is_len_metric = k >= profiles.len();
            let time_k = pack.time_metric[k];
            let same_time = time_k == k;
            let time_w = pack.weights(time_k);
            let kw = pack.weights(k);

            let mut arc_len: Vec<[u32; 2]> = Vec::new();
            let mut arc_time: Vec<[u32; 2]> = Vec::new();
            let mut sep_need_pool: Vec<(u32, u16)> = Vec::new();
            let mut sep_need_span: Vec<(usize, usize)> = Vec::new();
            let mut sep_tref: Vec<(u32, u32)> = Vec::new();

            if use_transit {
                if use_summaries {
                    if !is_len_metric {
                        arc_len = vec![[0; 2]; cch.arc_count()];
                    }
                    if !same_time {
                        arc_time = vec![[INF; 2]; cch.arc_count()];
                    }
                    if !is_len_metric || !same_time {
                        for r in 0..n_ranks {
                            for a in cch.up_arcs(r as u32) {
                                let v = cch.up_head[a];
                                for d in 0..2 {
                                    let h = metric.how[a][d];
                                    if h == NO_HOW {
                                        continue;
                                    }
                                    if h & EDGE != 0 {
                                        let orig_a = h & !EDGE;
                                        if !is_len_metric {
                                            let orig_e =
                                                (pack.edge_of_arc(g, orig_a) >> 1) as usize;
                                            arc_len[a][d] = pack.edge_length[orig_e];
                                        }
                                        if !same_time {
                                            arc_time[a][d] = time_w[orig_a as usize];
                                        }
                                    } else {
                                        let z = h;
                                        let zu = cch.find_arc(z, r as u32).unwrap() as usize;
                                        let zv = cch.find_arc(z, v).unwrap() as usize;
                                        let (d1, d2) = if d == 0 { (1, 0) } else { (0, 1) };
                                        if !is_len_metric {
                                            arc_len[a][d] = arc_len[zu][d1]
                                                .saturating_add(arc_len[zv][d2])
                                                .min(INF - 1);
                                        }
                                        if !same_time {
                                            let t1 = arc_time[zu][d1];
                                            let t2 = arc_time[zv][d2];
                                            arc_time[a][d] = if t1 == INF || t2 == INF {
                                                INF
                                            } else {
                                                t1.saturating_add(t2).min(INF - 1)
                                            };
                                        }
                                    }
                                }
                            }
                        }
                    }
                }

                // Walk separator ranks in ascending order to build Layer 1
                // `sep_need_pool` and collect per-cell transit roots in exact
                // `(r, a, d)` order for parallel cell DAG construction.
                sep_need_span = vec![(0, 0); total_sep_arcs * 2];
                let mut merged: Vec<(u32, u16)> = Vec::new();
                // `(sa, d, z, left_a, left_d, right_a, right_d)` per cell.
                let mut cell_roots: Vec<Vec<(u32, u8, u32, u32, u8, u32, u8)>> =
                    if might_have_transit {
                        vec![Vec::new(); nm_g]
                    } else {
                        Vec::new()
                    };

                for r in 0..n_ranks {
                    let sr = rank_owner[r];
                    if sr >= total_sep_ranks {
                        continue;
                    }
                    let lp = sep_piece[sr as usize] as usize;
                    let sa_base = sep_arc_base[sr as usize] as usize;
                    let r_first = cch.up_first_out[r] as usize;
                    let d_lp = piece_depth[lp] as usize;
                    let max_item_depth = if max_d == 0 { usize::MAX } else { d_lp + max_d };
                    for a in cch.up_arcs(r as u32) {
                        let sa = sa_base + (a - r_first);
                        let v = cch.up_head[a];
                        for d in 0..2 {
                            let h = metric.how[a][d];
                            if h == NO_HOW || h & EDGE != 0 {
                                continue;
                            }
                            let z = h;
                            let zu = cch.find_arc(z, r as u32).unwrap();
                            let zv = cch.find_arc(z, v).unwrap();
                            let (left_a, left_d, right_a, right_d) = if d == 0 {
                                (zu, 1, zv, 0)
                            } else {
                                (zv, 1, zu, 0)
                            };
                            let z_own = rank_owner[z as usize];
                            if z_own >= total_sep_ranks {
                                let lc = (z_own - total_sep_ranks) as usize;
                                if might_have_transit {
                                    cell_roots[lc].push((
                                        sa as u32,
                                        d as u8,
                                        z,
                                        left_a,
                                        left_d as u8,
                                        right_a,
                                        right_d as u8,
                                    ));
                                }
                                if paged {
                                    let pg = group_first_page[g] + (lc / opt.page_cells) as u32;
                                    let b = sep_need_pool.len();
                                    sep_need_pool.push((2 * pg + 1, piece_depth[lp]));
                                    sep_need_span[2 * sa + d] = (b, b + 1);
                                }
                            } else {
                                let z_sr = z_own as usize;
                                let zp = sep_piece[z_sr] as usize;
                                let z_first = cch.up_first_out[z as usize] as usize;
                                let z_base = sep_arc_base[z_sr] as usize;
                                let sl1 = z_base + (left_a as usize - z_first);
                                let sl2 = z_base + (right_a as usize - z_first);
                                merged.clear();
                                if zp != lp && (piece_depth[zp] as usize) <= max_item_depth {
                                    merged
                                        .push((2 * (first_piece[g] + zp) as u32, piece_depth[zp]));
                                }
                                let (b1, e1) = sep_need_span[2 * sl1 + left_d];
                                for &(code, dep) in &sep_need_pool[b1..e1] {
                                    if (dep as usize) <= max_item_depth {
                                        merged.push((code, dep));
                                    }
                                }
                                let (b2, e2) = sep_need_span[2 * sl2 + right_d];
                                for &(code, dep) in &sep_need_pool[b2..e2] {
                                    if (dep as usize) <= max_item_depth {
                                        merged.push((code, dep));
                                    }
                                }
                                merged.sort_unstable();
                                merged.dedup_by_key(|x| x.0);
                                if !merged.is_empty() {
                                    let b = sep_need_pool.len();
                                    sep_need_pool.extend_from_slice(&merged);
                                    sep_need_span[2 * sa + d] = (b, sep_need_pool.len());
                                }
                            }
                        }
                    }
                }

                // Parallel per-cell Transit DAG construction using tiny per-cell
                // `local_memo` (~100 KB/thread instead of `8 B/arc` globally) and
                // carrying tail `u` on the stack (no `arc_tail` array).
                if might_have_transit {
                    let metric_how = &metric.how;
                    let build_one_cell =
                        |lc: usize,
                         roots: &[(u32, u8, u32, u32, u8, u32, u8)],
                         local_memo: &mut Vec<[u32; 2]>,
                         pstack: &mut Vec<(u32, u32, usize, bool)>|
                         -> (Option<RawTransit>, Vec<(u32, u8, u32)>) {
                            if roots.is_empty() {
                                return (None, Vec::new());
                            }
                            let (cb, ce) = cutg.cells[lc];
                            let arc_base = cch.up_first_out[cb as usize] as usize;
                            let arc_len_c = cch.up_first_out[ce as usize] as usize - arc_base;
                            local_memo.clear();
                            local_memo.resize(arc_len_c, [INVALID; 2]);
                            let mut leaf_map: HashMap<(u32, u32), u32> = HashMap::new();
                            let mut node_map: HashMap<(u32, u32), u32> = HashMap::new();
                            let mut tb = RawTransit {
                                leaf_orig_e: Vec::new(),
                                leaf_w: Vec::new(),
                                leaf_time: Vec::new(),
                                leaf_head: Vec::new(),
                                nodes: Vec::new(),
                            };
                            let push_node = |node_map: &mut HashMap<(u32, u32), u32>,
                                             tb: &mut RawTransit,
                                             l: u32,
                                             r: u32|
                             -> u32 {
                                *node_map.entry((l, r)).or_insert_with(|| {
                                    let nid = tb.nodes.len() as u32;
                                    tb.nodes.push((l, r));
                                    nid
                                })
                            };
                            let mut build_dag = |a0: u32,
                                                 u0: u32,
                                                 d0: usize,
                                                 tb: &mut RawTransit,
                                                 node_map: &mut HashMap<(u32, u32), u32>|
                             -> u32 {
                                if local_memo[a0 as usize - arc_base][d0] != INVALID {
                                    return local_memo[a0 as usize - arc_base][d0];
                                }
                                pstack.clear();
                                pstack.push((a0, u0, d0, false));
                                while let Some((a, u, d, done)) = pstack.pop() {
                                    let au = a as usize;
                                    let la = au - arc_base;
                                    if local_memo[la][d] != INVALID {
                                        continue;
                                    }
                                    let h = metric_how[au][d];
                                    assert!(h != NO_HOW, "transit arc has NO_HOW");
                                    if h & EDGE != 0 {
                                        let orig_a = h & !EDGE;
                                        let ed = pack.edge_of_arc(g, orig_a);
                                        let orig_e = ed >> 1;
                                        let along = (ed & 1) == 0;
                                        let head_rank = if d == 0 { cch.up_head[au] } else { u };
                                        let id = *leaf_map
                                            .entry((orig_a, head_rank))
                                            .or_insert_with(|| {
                                                let idx = tb.leaf_orig_e.len() as u32;
                                                tb.leaf_orig_e.push(2 * orig_e + u32::from(along));
                                                tb.leaf_w.push(kw[orig_a as usize]);
                                                if !same_time {
                                                    tb.leaf_time.push(time_w[orig_a as usize]);
                                                }
                                                tb.leaf_head.push(head_rank);
                                                LEAF_TAG | idx
                                            });
                                        local_memo[la][d] = id;
                                    } else {
                                        let z = h;
                                        let v = cch.up_head[au];
                                        let zu = cch.find_arc(z, u).unwrap();
                                        let zv = cch.find_arc(z, v).unwrap();
                                        let (left_a, left_d, right_a, right_d) = if d == 0 {
                                            (zu, 1, zv, 0)
                                        } else {
                                            (zv, 1, zu, 0)
                                        };
                                        if !done {
                                            pstack.push((a, u, d, true));
                                            if local_memo[right_a as usize - arc_base][right_d]
                                                == INVALID
                                            {
                                                pstack.push((right_a, z, right_d, false));
                                            }
                                            if local_memo[left_a as usize - arc_base][left_d]
                                                == INVALID
                                            {
                                                pstack.push((left_a, z, left_d, false));
                                            }
                                        } else {
                                            let l = local_memo[left_a as usize - arc_base][left_d];
                                            let r =
                                                local_memo[right_a as usize - arc_base][right_d];
                                            assert!(l != INVALID && r != INVALID);
                                            local_memo[la][d] = push_node(node_map, tb, l, r);
                                        }
                                    }
                                }
                                local_memo[a0 as usize - arc_base][d0]
                            };
                            let mut trefs = Vec::with_capacity(roots.len());
                            for &(sa, d, z, la, ld, ra, rd) in roots {
                                let l = build_dag(la, z, ld as usize, &mut tb, &mut node_map);
                                let rnode = build_dag(ra, z, rd as usize, &mut tb, &mut node_map);
                                let root_nid = push_node(&mut node_map, &mut tb, l, rnode);
                                trefs.push((sa, d, root_nid));
                            }
                            let nl = tb.leaf_orig_e.len() as u32;
                            for (_, _, root) in &mut trefs {
                                if *root & LEAF_TAG != 0 {
                                    *root &= !LEAF_TAG;
                                } else {
                                    *root += nl;
                                }
                            }
                            (Some(tb), trefs)
                        };

                    let mut results: Vec<(Option<RawTransit>, Vec<(u32, u8, u32)>)> =
                        (0..nm_g).map(|_| (None, Vec::new())).collect();
                    if n_threads > 1 && nm_g >= 16 {
                        let chunk = nm_g.div_ceil(n_threads);
                        let roots_ref = &cell_roots;
                        std::thread::scope(|sc| {
                            for (ci, res_slice) in results.chunks_mut(chunk).enumerate() {
                                let lc0 = ci * chunk;
                                sc.spawn(move || {
                                    let mut local_memo = Vec::new();
                                    let mut pstack = Vec::new();
                                    for (off, slot) in res_slice.iter_mut().enumerate() {
                                        let lc = lc0 + off;
                                        *slot = build_one_cell(
                                            lc,
                                            &roots_ref[lc],
                                            &mut local_memo,
                                            &mut pstack,
                                        );
                                    }
                                });
                            }
                        });
                    } else {
                        let mut local_memo = Vec::new();
                        let mut pstack = Vec::new();
                        for lc in 0..nm_g {
                            results[lc] =
                                build_one_cell(lc, &cell_roots[lc], &mut local_memo, &mut pstack);
                        }
                    }

                    sep_tref = vec![(INVALID, INVALID); total_sep_arcs * 2];
                    let mut metric_transits: Vec<Option<RawTransit>> = Vec::with_capacity(nm_g);
                    for (lc, (tb_opt, trefs)) in results.into_iter().enumerate() {
                        if let Some(ref tb) = tb_opt {
                            for &raw_e in &tb.leaf_orig_e {
                                let orig_e = (raw_e >> 1) as usize;
                                if edge_transit_mask[orig_e] & gbit == 0 {
                                    edge_transit_mask[orig_e] |= gbit;
                                    let p = key_of(orig_e)[g];
                                    if p != INVALID && p >= cell_part_lo {
                                        transit_edges_g += 1;
                                    }
                                }
                            }
                        }
                        for (sa, d, root) in trefs {
                            sep_tref[2 * sa as usize + d as usize] = (lc as u32, root);
                        }
                        metric_transits.push(tb_opt);
                    }

                    // Early-exit the sparsity gate as soon as accumulated
                    // transit edges exceed `transit_max_ratio`.
                    let ratio = (transit_edges_g as f64 / cell_edges_g.max(1) as f64)
                        * (gmetrics.len() as f64);
                    if ratio > f64::from(opt.transit_max_ratio) {
                        might_have_transit = false;
                        group_transits.clear();
                        sep_tref.clear();
                        for m in &mut edge_transit_mask {
                            *m &= !gbit;
                        }
                        // Flush any earlier metrics' `PendingPm` without `tref`.
                        for (prev_mi, prev_pms) in pending_pms.drain(..).enumerate() {
                            let finished: Vec<(Vec<u8>, [u8; HASH_BYTES])> = if n_threads > 1
                                && prev_pms.len() >= 4
                            {
                                let mut out_v: Vec<Option<(Vec<u8>, [u8; HASH_BYTES])>> =
                                    (0..prev_pms.len()).map(|_| None).collect();
                                let mut src: Vec<Option<PendingPm>> =
                                    prev_pms.into_iter().map(Some).collect();
                                let chunk = src.len().div_ceil(n_threads);
                                std::thread::scope(|sc| {
                                    for (s_sl, o_sl) in
                                        src.chunks_mut(chunk).zip(out_v.chunks_mut(chunk))
                                    {
                                        sc.spawn(move || {
                                            for (pm_o, dst) in s_sl.iter_mut().zip(o_sl) {
                                                *dst = Some(finish_pm(pm_o.take().unwrap(), false));
                                            }
                                        });
                                    }
                                });
                                out_v.into_iter().map(Option::unwrap).collect()
                            } else {
                                prev_pms.into_iter().map(|p| finish_pm(p, false)).collect()
                            };
                            let mut ids = Vec::with_capacity(ns_g);
                            for (bytes, hash) in finished {
                                ids.push(pm_store.push(bytes, hash)?);
                            }
                            pm_blob_ids[g][prev_mi] = ids;
                        }
                    } else {
                        group_transits.push(metric_transits);
                    }
                }
            }

            // Parallel per-piece `OSMRSEPM` encoding for `(g, mi, k)`.
            let metric_w = &metric.w;
            let metric_how = &metric.how;
            let arc_len_ref = &arc_len;
            let arc_time_ref = &arc_time;
            let sep_need_pool_ref = &sep_need_pool;
            let sep_need_span_ref = &sep_need_span;
            let sep_tref_ref = &sep_tref;
            let rank_owner_ref = &rank_owner;
            let sep_arc_base_ref = &sep_arc_base;
            let piece_edge_maps_ref = &piece_edge_maps;

            let build_piece_pm = |lp: usize| -> PendingPm {
                let p_global = first_piece[g] + lp;
                let pb = &cutg.pieces[lp];
                let edge_map = &piece_edge_maps_ref[lp];
                let a_p = pb.head.len();
                let mut w_up = Vec::with_capacity(a_p);
                let mut w_down = Vec::with_capacity(a_p);
                let mut how_up = Vec::with_capacity(a_p);
                let mut how_down = Vec::with_capacity(a_p);
                let mut len_up = if use_summaries && !is_len_metric {
                    Vec::with_capacity(a_p)
                } else {
                    Vec::new()
                };
                let mut len_down = if use_summaries && !is_len_metric {
                    Vec::with_capacity(a_p)
                } else {
                    Vec::new()
                };
                let mut time_up = if use_summaries && !same_time {
                    Vec::with_capacity(a_p)
                } else {
                    Vec::new()
                };
                let mut time_down = if use_summaries && !same_time {
                    Vec::with_capacity(a_p)
                } else {
                    Vec::new()
                };
                let is_internal = pb.flags & PIECE_LEAF == 0;
                let mut arc_need_set = if use_transit && is_internal {
                    Vec::with_capacity(a_p)
                } else {
                    Vec::new()
                };
                let mut need_set_map: HashMap<Vec<u32>, u32> = HashMap::new();
                let mut need_sets: Vec<(Vec<u32>, u32)> = Vec::new();
                let mut tmp_need: Vec<u32> = Vec::new();
                let mut tref_arc = Vec::new();
                let mut tref_cell = Vec::new();
                let mut tref_root = Vec::new();

                for (u, &tail_rank) in pb.ranks.iter().enumerate() {
                    let arcs = pb.first[u] as usize..pb.first[u + 1] as usize;
                    let (sa_base, r_first) = if use_transit {
                        let sr = rank_owner_ref[tail_rank as usize] as usize;
                        (
                            sep_arc_base_ref[sr] as usize,
                            cch.up_first_out[tail_rank as usize] as usize,
                        )
                    } else {
                        (0, 0)
                    };
                    for la in arcs {
                        let ga = pb.global_arc[la] as usize;
                        let [wu, wd] = metric_w[ga];
                        w_up.push(wu.wrapping_add(1));
                        w_down.push(wd.wrapping_add(1));
                        let [hu, hd] = metric_how[ga];
                        let map_how = |h: u32| -> u32 {
                            if h == NO_HOW {
                                NO_HOW
                            } else if h & EDGE != 0 {
                                let g_arc = h & !EDGE;
                                let orig_e = pack.edge_of_arc(g, g_arc) >> 1;
                                let local_e = *edge_map.get(&orig_e).unwrap_or_else(|| {
                                    panic!(
                                        "piece {p_global} arc {la} references edge {orig_e} not in piece"
                                    )
                                });
                                EDGE | local_e
                            } else {
                                assert!(h < tail_rank, "piece mid rank not below tail");
                                h
                            }
                        };
                        how_up.push(encode_piece_how(map_how(hu), tail_rank));
                        how_down.push(encode_piece_how(map_how(hd), tail_rank));
                        if use_transit {
                            if use_summaries {
                                if !is_len_metric {
                                    len_up.push(arc_len_ref[ga][0]);
                                    len_down.push(arc_len_ref[ga][1]);
                                }
                                if !same_time {
                                    time_up.push(arc_time_ref[ga][0].wrapping_add(1));
                                    time_down.push(arc_time_ref[ga][1].wrapping_add(1));
                                }
                            }
                            let sa = sa_base + (ga - r_first);
                            if is_internal {
                                tmp_need.clear();
                                for d in 0..2 {
                                    let (nb, ne_i) = sep_need_span_ref[2 * sa + d];
                                    tmp_need.extend(
                                        sep_need_pool_ref[nb..ne_i].iter().map(|&(code, _)| code),
                                    );
                                }
                                if tmp_need.is_empty() {
                                    arc_need_set.push(0);
                                } else {
                                    tmp_need.sort_unstable();
                                    tmp_need.dedup();
                                    let sid = if let Some(&id) = need_set_map.get(&tmp_need) {
                                        need_sets[id as usize].1 += 1;
                                        id
                                    } else {
                                        let id = need_sets.len() as u32;
                                        let key = tmp_need.clone();
                                        need_sets.push((key.clone(), 1));
                                        need_set_map.insert(key, id);
                                        id
                                    };
                                    arc_need_set.push(sid + 1);
                                }
                            }
                            if might_have_transit {
                                for d in 0..2 {
                                    let (lc_ref, root) = sep_tref_ref[2 * sa + d];
                                    if lc_ref != INVALID {
                                        tref_arc.push((2 * la + d) as u32);
                                        tref_cell.push(lc_ref);
                                        tref_root.push(root);
                                    }
                                }
                            }
                        }
                    }
                }
                let n_sets = need_sets.len();
                let mut need_deg = Vec::with_capacity(n_sets);
                let mut need_items = Vec::new();
                if n_sets > 0 {
                    let mut order: Vec<usize> = (0..n_sets).collect();
                    order.sort_unstable_by(|&a, &b| {
                        need_sets[b].1.cmp(&need_sets[a].1).then_with(|| a.cmp(&b))
                    });
                    let mut remap = vec![0u32; n_sets];
                    for (new_i, &old_i) in order.iter().enumerate() {
                        remap[old_i] = (new_i + 1) as u32;
                        need_deg.push(need_sets[old_i].0.len() as u32);
                        need_items.extend_from_slice(&need_sets[old_i].0);
                    }
                    for x in &mut arc_need_set {
                        if *x > 0 {
                            *x = remap[(*x - 1) as usize];
                        }
                    }
                }
                PendingPm {
                    p_global: p_global as u32,
                    k: k as u32,
                    a_p: a_p as u32,
                    is_len_metric,
                    same_time,
                    w_up: bp(&w_up),
                    w_down: bp(&w_down),
                    how_up: bp(&how_up),
                    how_down: bp(&how_down),
                    len_up: if use_summaries && !is_len_metric {
                        bp(&len_up)
                    } else {
                        Vec::new()
                    },
                    len_down: if use_summaries && !is_len_metric {
                        encode_sparse_down(&len_up, &len_down)
                    } else {
                        Vec::new()
                    },
                    time_up: if use_summaries && !same_time {
                        bp(&time_up)
                    } else {
                        Vec::new()
                    },
                    time_down: if use_summaries && !same_time {
                        encode_sparse_down(&time_up, &time_down)
                    } else {
                        Vec::new()
                    },
                    n_sets: n_sets as u32,
                    need_items_len: need_items.len() as u32,
                    need_set: if n_sets > 0 {
                        bp(&arc_need_set)
                    } else {
                        Vec::new()
                    },
                    need_deg: if n_sets > 0 {
                        bp(&need_deg)
                    } else {
                        Vec::new()
                    },
                    need_items: if n_sets > 0 {
                        bp(&need_items)
                    } else {
                        Vec::new()
                    },
                    tref_len: tref_arc.len() as u32,
                    tref_arc: if !tref_arc.is_empty() {
                        bp(&gaps(&tref_arc))
                    } else {
                        Vec::new()
                    },
                    tref_cell: if !tref_arc.is_empty() {
                        bp(&tref_cell)
                    } else {
                        Vec::new()
                    },
                    tref_root: if !tref_arc.is_empty() {
                        bp(&tref_root)
                    } else {
                        Vec::new()
                    },
                }
            };

            if might_have_transit {
                let pms: Vec<PendingPm> = if n_threads > 1 && ns_g >= 4 {
                    let mut slots: Vec<Option<PendingPm>> = (0..ns_g).map(|_| None).collect();
                    let chunk = ns_g.div_ceil(n_threads);
                    std::thread::scope(|sc| {
                        for (ci, sl) in slots.chunks_mut(chunk).enumerate() {
                            let lp0 = ci * chunk;
                            sc.spawn(move || {
                                for (off, dst) in sl.iter_mut().enumerate() {
                                    *dst = Some(build_piece_pm(lp0 + off));
                                }
                            });
                        }
                    });
                    slots.into_iter().map(Option::unwrap).collect()
                } else {
                    (0..ns_g).map(build_piece_pm).collect()
                };
                pending_pms.push(pms);
            } else {
                let finished: Vec<(Vec<u8>, [u8; HASH_BYTES])> = if n_threads > 1 && ns_g >= 4 {
                    let mut slots: Vec<Option<(Vec<u8>, [u8; HASH_BYTES])>> =
                        (0..ns_g).map(|_| None).collect();
                    let chunk = ns_g.div_ceil(n_threads);
                    std::thread::scope(|sc| {
                        for (ci, sl) in slots.chunks_mut(chunk).enumerate() {
                            let lp0 = ci * chunk;
                            sc.spawn(move || {
                                for (off, dst) in sl.iter_mut().enumerate() {
                                    *dst = Some(finish_pm(build_piece_pm(lp0 + off), false));
                                }
                            });
                        }
                    });
                    slots.into_iter().map(Option::unwrap).collect()
                } else {
                    (0..ns_g)
                        .map(|lp| finish_pm(build_piece_pm(lp), false))
                        .collect()
                };
                let mut ids = Vec::with_capacity(ns_g);
                for (bytes, hash) in finished {
                    ids.push(pm_store.push(bytes, hash)?);
                }
                pm_blob_ids[g][mi] = ids;
            }
        }

        if might_have_transit {
            group_has_transit[g] = true;
            raw_transits[g] = group_transits;
            for (mi, pms) in pending_pms.into_iter().enumerate() {
                let finished: Vec<(Vec<u8>, [u8; HASH_BYTES])> = if n_threads > 1 && pms.len() >= 4
                {
                    let mut out_v: Vec<Option<(Vec<u8>, [u8; HASH_BYTES])>> =
                        (0..pms.len()).map(|_| None).collect();
                    let mut src: Vec<Option<PendingPm>> = pms.into_iter().map(Some).collect();
                    let chunk = src.len().div_ceil(n_threads);
                    std::thread::scope(|sc| {
                        for (s_sl, o_sl) in src.chunks_mut(chunk).zip(out_v.chunks_mut(chunk)) {
                            sc.spawn(move || {
                                for (pm_o, dst) in s_sl.iter_mut().zip(o_sl) {
                                    *dst = Some(finish_pm(pm_o.take().unwrap(), true));
                                }
                            });
                        }
                    });
                    out_v.into_iter().map(Option::unwrap).collect()
                } else {
                    pms.into_iter().map(|p| finish_pm(p, true)).collect()
                };
                let mut ids = Vec::with_capacity(ns_g);
                for (bytes, hash) in finished {
                    ids.push(pm_store.push(bytes, hash)?);
                }
                pm_blob_ids[g][mi] = ids;
            }
        }
    }
    crate::memtrace("customize");

    // Cell geometry chunks: one per unique (cell-part key, transit_mask)
    // ordered by the first cell needing it.
    let mut cell_tgeom_count: Vec<u32> = vec![0; total_cells];
    let mut by_key: BTreeMap<(u32, &[u32], u32), Vec<u32>> = BTreeMap::new();
    for e in 0..ne {
        let key = key_of(e);
        if let Some(first) = key.iter().copied().filter(|&p| p != INVALID).min() {
            let tm = if !edge_transit_mask.is_empty() {
                edge_transit_mask[e]
            } else {
                0
            };
            by_key.entry((first, key, tm)).or_default().push(e as u32);
        }
    }
    for ((_, key, tm), es) in by_key {
        let q = geom_edges.len() as u32;
        geom_edges.push(es);
        geom_tmask.push(tm);
        for &p in key.iter().filter(|&&p| p != INVALID) {
            part_geom[p as usize].push(q);
        }
    }
    // For each cell, partition its `part_geom` into `[transit_geoms (sorted), local_geoms (sorted)]`
    // and record `cell_tgeom_count[c_global]`.
    if use_transit {
        for g in 0..ng {
            let ns_g = cuts[g].pieces.len();
            let nm_g = cuts[g].cells.len();
            let gbit = 1u32 << g;
            for lc in 0..nm_g {
                let c_global = first_cell[g] + lc;
                let part = first_part[g] as usize + ns_g + lc;
                let mut tr = Vec::new();
                let mut loc = Vec::new();
                for &q in &part_geom[part] {
                    if geom_tmask[q as usize] & gbit != 0 {
                        tr.push(q);
                    } else {
                        loc.push(q);
                    }
                }
                tr.sort_unstable();
                loc.sort_unstable();
                cell_tgeom_count[c_global] = tr.len() as u32;
                tr.extend_from_slice(&loc);
                part_geom[part] = tr;
            }
        }
    }
    drop(keys_flat);
    drop(edge_transit_mask);
    let nq = geom_edges.len();
    let cell_geoms = nq - piece_geoms;
    if n_threads > 1 && cell_geoms >= 64 {
        let chunk = cell_geoms.div_ceil(n_threads);
        std::thread::scope(|sc| {
            for slice in geom_edges[piece_geoms..].chunks_mut(chunk) {
                sc.spawn(move || {
                    for es in slice {
                        hilbert_sort(pack, es);
                    }
                });
            }
        });
    } else {
        for es in &mut geom_edges[piece_geoms..] {
            hilbert_sort(pack, es);
        }
    }
    crate::memtrace("geom_edges");

    let max_points = (0..ne as u32)
        .map(|e| {
            let r = pack.points(e);
            (r.end - r.start) as u32
        })
        .max()
        .unwrap_or(0);

    let mask_bytes = cch::cells::mask_bytes(nk);
    let geom_bytes = |q: usize| -> Vec<u8> {
        let es = &geom_edges[q];
        let mut b = [i32::MAX, i32::MAX, i32::MIN, i32::MIN];
        let mut npts = 0usize;
        for &e in es {
            for p in pack.points(e) {
                let (x, y) = pack.point_grid(p).expect("checked");
                b = [b[0].min(x), b[1].min(y), b[2].max(x), b[3].max(y)];
                npts += 1;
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
            counts.push((r.end - r.start) as u32 - 2);
            let mut first = true;
            for p in r {
                let (x, y) = pack.point_grid(p).expect("checked");
                let d = [zigzag32(x - px), zigzag32(y - py)];
                if first {
                    anchors.extend_from_slice(&d);
                    first = false;
                } else {
                    deltas.extend_from_slice(&d);
                }
                (px, py) = (x, y);
            }
            (px, py) = pack.point_grid(pack.points(e).start).expect("checked");
        }
        let mut ids = Vec::new();
        bp32::encode_deltas(&id, &mut ids);
        let mut w = Writer::new(GEOM_MAGIC, VERSION_7);
        w.u32s(
            "head",
            &[
                q as u32,
                es.len() as u32,
                npts as u32,
                QUANTUM_MM,
                b[0] as u32,
                b[1] as u32,
                b[2] as u32,
                b[3] as u32,
            ],
        )
        .u8s("e_mask", &mask)
        .u8s("e_len", &bp(&len))
        .u8s("e_id", &ids)
        .u8s("shape_counts", &bp(&counts))
        .u8s("pt_anchors", &bp(&anchors))
        .u8s("pt_deltas", &bp(&deltas));
        w.finish()
    };

    // Bounding boxes and snapping masks of pieces and cells.
    let empty_box = [
        f32::INFINITY,
        f32::INFINITY,
        f32::NEG_INFINITY,
        f32::NEG_INFINITY,
    ];
    let mut piece_bbox = vec![empty_box; total_pieces];
    let mut piece_mask = vec![0u32; total_pieces];
    let mut cell_bbox = vec![empty_box; total_cells];
    let mut cell_mask = vec![0u32; total_cells];
    let depth = 31 - opt.boxes.max(1).leading_zeros();
    let mut box_first = vec![0u32];
    let mut boxes: Vec<[f32; 4]> = Vec::new();
    let seg_box_pt = |s: u64| {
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
    for g in 0..ng {
        let ns_g = cuts[g].pieces.len();
        for lp in 0..ns_g {
            let p_global = first_piece[g] + lp;
            let part = first_part[g] as usize + lp;
            for &q in &part_geom[part] {
                for &e in &geom_edges[q as usize] {
                    let r = pack.points(e);
                    if r.end > r.start + 1 {
                        piece_mask[p_global] |= pack.edge_mask[e as usize] & group_mask[g];
                        for s in r.start..r.end - 1 {
                            let sb = seg_box_pt(s);
                            let b = &mut piece_bbox[p_global];
                            *b = [
                                b[0].min(sb[0]),
                                b[1].min(sb[1]),
                                b[2].max(sb[2]),
                                b[3].max(sb[3]),
                            ];
                        }
                    }
                }
            }
        }
        let nm_g = cuts[g].cells.len();
        if n_threads > 1 && nm_g >= 64 {
            let chunk = nm_g.div_ceil(n_threads);
            let mut per_cell_boxes: Vec<Vec<[f32; 4]>> = vec![Vec::new(); nm_g];
            let cell_bbox_g = &mut cell_bbox[first_cell[g]..first_cell[g] + nm_g];
            let cell_mask_g = &mut cell_mask[first_cell[g]..first_cell[g] + nm_g];
            let part_geom_ref = &part_geom;
            let geom_edges_ref = &geom_edges;
            let fp_g = first_part[g] as usize + ns_g;
            let gmask = group_mask[g];
            std::thread::scope(|sc| {
                for (ci, ((bb_slice, mk_slice), bx_slice)) in cell_bbox_g
                    .chunks_mut(chunk)
                    .zip(cell_mask_g.chunks_mut(chunk))
                    .zip(per_cell_boxes.chunks_mut(chunk))
                    .enumerate()
                {
                    let lc0 = ci * chunk;
                    sc.spawn(move || {
                        let mut local_segs: Vec<[f32; 4]> = Vec::new();
                        for (off, ((bb, mk), bx)) in bb_slice
                            .iter_mut()
                            .zip(mk_slice.iter_mut())
                            .zip(bx_slice.iter_mut())
                            .enumerate()
                        {
                            let part = fp_g + lc0 + off;
                            local_segs.clear();
                            for &q in &part_geom_ref[part] {
                                for &e in &geom_edges_ref[q as usize] {
                                    let r = pack.points(e);
                                    if r.end > r.start + 1 {
                                        *mk |= pack.edge_mask[e as usize] & gmask;
                                        for s in r.start..r.end - 1 {
                                            let sb = seg_box_pt(s);
                                            *bb = [
                                                bb[0].min(sb[0]),
                                                bb[1].min(sb[1]),
                                                bb[2].max(sb[2]),
                                                bb[3].max(sb[3]),
                                            ];
                                            local_segs.push(sb);
                                        }
                                    }
                                }
                            }
                            kd_boxes(&mut local_segs, depth, bx);
                        }
                    });
                }
            });
            for bx in per_cell_boxes {
                boxes.extend_from_slice(&bx);
                box_first.push(boxes.len() as u32);
            }
        } else {
            for lc in 0..nm_g {
                let c_global = first_cell[g] + lc;
                let part = first_part[g] as usize + ns_g + lc;
                segs.clear();
                for &q in &part_geom[part] {
                    for &e in &geom_edges[q as usize] {
                        let r = pack.points(e);
                        if r.end > r.start + 1 {
                            cell_mask[c_global] |= pack.edge_mask[e as usize] & group_mask[g];
                            for s in r.start..r.end - 1 {
                                let sb = seg_box_pt(s);
                                let b = &mut cell_bbox[c_global];
                                *b = [
                                    b[0].min(sb[0]),
                                    b[1].min(sb[1]),
                                    b[2].max(sb[2]),
                                    b[3].max(sb[3]),
                                ];
                                segs.push(sb);
                            }
                        }
                    }
                }
                kd_boxes(&mut segs, depth, &mut boxes);
                box_first.push(boxes.len() as u32);
            }
        }
    }
    drop(segs);
    crate::memtrace("boxes");

    // Routing data of a part's edges, in the part's edge order.
    let edata_of = |part: usize| -> EdgeData {
        let g = first_part
            .iter()
            .rposition(|&f| f as usize <= part)
            .unwrap();
        let mut ed = EdgeData {
            w: vec![Vec::new(); group_profiles[g].len()],
            ..Default::default()
        };
        let cutg = &cuts[g];
        let cch = &pack.cchs[g];
        let copies = pack.copies[g].as_ref();
        let lp = part as u32 - first_part[g];
        for &q in &part_geom[part] {
            for &e in &geom_edges[q as usize] {
                let [fa, ba] = arcs_in(g, e as usize);
                let fwd_open = open_in(g, fa);
                let bwd_open = open_in(g, ba);
                let ends = pack.edge_ends[e as usize];
                // Fast path: groups without copies have no moved arcs (no binary searches
                // or per-edge heap allocations). Groups with copies read [tail, head]
                // directly from `copies.moved_ends` in O(1).
                let (u, v, m0, m1) = match copies {
                    None => (ends[0], ends[1], None, None),
                    Some(c) => {
                        let moved_for = |open: bool, r: usize| -> Option<&[[u32; 3]]> {
                            if !open {
                                return None;
                            }
                            let sl = c.moved_ends(e, r)?;
                            let plain = [ends[r], ends[1 - r]];
                            if !sl.is_empty() && !(sl.len() == 1 && [sl[0][1], sl[0][2]] == plain) {
                                Some(sl)
                            } else {
                                None
                            }
                        };
                        let m0 = moved_for(fwd_open, 0);
                        let m1 = moved_for(bwd_open, 1);
                        let [u, v] = match (m0, m1) {
                            (Some(a), _) if ends[0] != ends[1] && (!bwd_open || m1.is_some()) => {
                                [a[0][1], a[0][2]]
                            }
                            (None, Some(b)) if ends[0] != ends[1] && !fwd_open => {
                                [b[0][2], b[0][1]]
                            }
                            _ => ends,
                        };
                        (u, v, m0, m1)
                    }
                };
                let (ru, rv) = (cch.rank[u as usize], cch.rank[v as usize]);
                let (lu, lv) = (cutg.local(lp, ru), cutg.local(lp, rv));
                let i = ed.arc.len() as u32;
                for (r, m) in [(0u32, m0), (1u32, m1)] {
                    if let Some(sl) = m {
                        ed.m_dir.push(2 * i + r);
                        ed.m_count.push(sl.len() as u32);
                        let local = |x: u32| cutg.local(lp, cch.rank[x as usize]);
                        ed.m_ends
                            .extend(sl.iter().map(|&[_, a, b]| [local(a), local(b)]));
                    }
                }
                let arc = if ru == rv {
                    INVALID
                } else if ru < rv {
                    cutg.arc(lp, lu, lv)
                } else {
                    cutg.arc(lp, lv, lu)
                };
                let mut flags = 0u8;
                if ru < rv {
                    flags |= E_SOURCE_LOW;
                }
                if fwd_open {
                    flags |= E_FWD;
                }
                if bwd_open {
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

    // Emit chunks: per group, pieces (with geoms + OSMRSEPP + OSMRSEPMs), then
    // cells (with geoms + OSMRCELL).
    let mut chunks = ChunkSink {
        w: out,
        records: Vec::new(),
        len: 0,
    };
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

    let mut piece_chunk = vec![0u32; total_pieces];
    let mut piece_edges_count = vec![0u32; total_pieces];
    let mut piece_metric_chunks: Vec<Vec<u32>> = vec![Vec::new(); total_pieces];
    let mut piece_geom_chunks: Vec<Vec<u32>> = vec![Vec::new(); total_pieces];
    let mut cell_chunk = vec![0u32; total_cells];
    let mut cell_geom_chunks: Vec<Vec<u32>> = vec![Vec::new(); total_cells];
    let mut cell_transit_chunks: Vec<Vec<u32>> = vec![Vec::new(); total_cells];
    let mut cell_stats = vec![[0u32; 4]; total_cells];

    let mut pm_buf = Vec::new();
    let cell_batch = (64 * n_threads).min(512).max(1);

    for g in 0..ng {
        let cutg = &cuts[g];
        let cch = cutg.cch;
        let ns_g = cutg.pieces.len();
        let nm_g = cutg.cells.len();
        let gprof: Vec<&str> = group_profiles[g].iter().map(|&k| profiles[k]).collect();
        let gmetrics = &group_metrics[g];
        let g_transit = group_has_transit[g];

        let mut gs = GroupStats {
            metrics: gmetrics.iter().map(|&k| metric_names[k].clone()).collect(),
            nodes: cch.node_count(),
            cells: nm_g,
            pieces: ns_g,
            t_nodes: cutg.pieces.iter().map(|p| p.ranks.len()).sum(),
            t_arcs: cutg.pieces.iter().map(|p| p.head.len()).sum(),
            boxes: (box_first[first_cell[g] + nm_g] - box_first[first_cell[g]]) as usize,
            cell_ranks: cutg.cells.clone(),
            ..Default::default()
        };

        // Pass 1: parallel-encode each piece's dedicated geometry chunk and
        // `OSMRSEPP` + SHA-256, then emit contiguously in BFS piece order.
        if ns_g > 0 {
            let build_piece_out = |lp: usize| {
                let p_global = first_piece[g] + lp;
                let part = first_part[g] as usize + lp;
                let pb = &cutg.pieces[lp];
                let mut gblobs: Vec<(u32, Vec<u8>, [u8; HASH_BYTES])> =
                    Vec::with_capacity(part_geom[part].len());
                for &q in &part_geom[part] {
                    let b = geom_bytes(q as usize);
                    let h = sha256_128(&b);
                    gblobs.push((q, b, h));
                }
                let ed = edata_of(part);
                let ne_p = ed.arc.len() as u32;
                let rank_base = if pb.flags & PIECE_LEAF == 0 {
                    pb.own_begin
                } else {
                    pb.begin
                };
                let (deg, hd) = up_deltas(&pb.first, &pb.head);
                let mut w = Writer::new(PIECE_MAGIC, ed.version());
                w.u32s(
                    "head",
                    &[g as u32, p_global as u32, pb.ranks.len() as u32, ne_p],
                )
                .u8s("rank", &bp(&gaps_from(&pb.ranks, rank_base)))
                .u8s("up_degree", &bp(&deg))
                .u8s("up_head", &svb_bytes(&hd));
                ed.write(&mut w, &gprof, &pb.first, &pb.head);
                let p_bytes = w.finish();
                let p_hash = sha256_128(&p_bytes);
                (gblobs, ne_p, p_bytes, p_hash)
            };
            let built: Vec<_> = if n_threads > 1 && ns_g >= 4 {
                let mut slots = (0..ns_g).map(|_| None).collect::<Vec<_>>();
                let chunk = ns_g.div_ceil(n_threads);
                std::thread::scope(|sc| {
                    for (ci, sl) in slots.chunks_mut(chunk).enumerate() {
                        let lp0 = ci * chunk;
                        sc.spawn(move || {
                            for (off, dst) in sl.iter_mut().enumerate() {
                                *dst = Some(build_piece_out(lp0 + off));
                            }
                        });
                    }
                });
                slots.into_iter().map(Option::unwrap).collect()
            } else {
                (0..ns_g).map(build_piece_out).collect()
            };
            for (lp, (gblobs, ne_p, p_bytes, p_hash)) in built.into_iter().enumerate() {
                let p_global = first_piece[g] + lp;
                let mut gcs = Vec::with_capacity(gblobs.len());
                let mut geom_all = 0usize;
                for (q, b, h) in gblobs {
                    let q_idx = q as usize;
                    geom_size[q_idx] = b.len();
                    stats.geom_bytes += b.len();
                    let ch =
                        chunks.push_hashed(CHUNK_GEOM, q, geom_edges[q_idx].len() as u32, &b, h)?;
                    geom_written[q_idx] = ch;
                    geom_all += b.len();
                    gcs.push(ch);
                }
                piece_geom_chunks[p_global] = gcs;
                gs.piece_geom_bytes += geom_all;
                piece_edges_count[p_global] = ne_p;
                gs.piece_bytes += p_bytes.len();
                piece_chunk[p_global] =
                    chunks.push_hashed(CHUNK_PIECE, p_global as u32, 0, &p_bytes, p_hash)?;
                piece_metric_chunks[p_global] = vec![0u32; gmetrics.len()];
            }
        }

        if use_transit {
            for lc in 0..nm_g {
                cell_transit_chunks[first_cell[g] + lc] = vec![INVALID; gmetrics.len()];
            }
        }

        // Pass 2: stream pre-encoded `OSMRSEPM` chunks in `(mi, lp)` order.
        if ns_g > 0 {
            for (mi, &k) in gmetrics.iter().enumerate() {
                for lp in 0..ns_g {
                    let p_global = first_piece[g] + lp;
                    let blob_id = pm_blob_ids[g][mi][lp];
                    let hash = pm_store.take(blob_id, &mut pm_buf)?;
                    gs.piece_metric_bytes += pm_buf.len();
                    piece_metric_chunks[p_global][mi] = chunks.push_hashed(
                        CHUNK_PIECE_METRIC,
                        p_global as u32,
                        k as u32,
                        &pm_buf,
                        hash,
                    )?;
                }
            }
        }

        // Pass 3: emit cells in bounded parallel batches (`transit geoms ->
        // OSMRTRANs -> local geoms -> OSMRCELL`). Cells within a group have
        // disjoint `part_geom` lists, so all encoding + SHA-256 is lock-free.
        let mut group_transits = std::mem::take(&mut raw_transits[g]);
        let mut lc0 = 0usize;
        while lc0 < nm_g {
            let lc1 = (lc0 + cell_batch).min(nm_g);
            let bn = lc1 - lc0;

            // Take raw transits for this batch out of `group_transits` so each
            // cell worker owns and frees its `RawTransit`s immediately.
            let mut batch_rt: Vec<Vec<Option<RawTransit>>> = if g_transit {
                (lc0..lc1)
                    .map(|lc| {
                        (0..gmetrics.len())
                            .map(|mi| group_transits[mi][lc].take())
                            .collect()
                    })
                    .collect()
            } else {
                (0..bn).map(|_| Vec::new()).collect()
            };

            let geom_written_ref = &geom_written;
            let geom_size_ref = &geom_size;
            let build_cell_out = |lc: usize, rts: Vec<Option<RawTransit>>| {
                let c_global = first_cell[g] + lc;
                let part = first_part[g] as usize + ns_g + lc;
                let tcnt = if g_transit {
                    cell_tgeom_count[c_global] as usize
                } else {
                    0
                };
                // Encode `OSMRTRAN` chunks for this cell (if `g_transit`).
                let mut transits: Vec<Option<(Vec<u8>, [u8; HASH_BYTES])>> = if g_transit {
                    let mut tmap: HashMap<u32, u32> = HashMap::new();
                    let mut le = 0u32;
                    for &q in &part_geom[part][..tcnt] {
                        for &e in &geom_edges[q as usize] {
                            tmap.insert(e, le);
                            le += 1;
                        }
                    }
                    let base = cutg.cells[lc].0 as i64;
                    rts.into_iter()
                        .enumerate()
                        .map(|(mi, tb_opt)| {
                            let tb = tb_opt?;
                            if tb.leaf_orig_e.is_empty() && tb.nodes.is_empty() {
                                return None;
                            }
                            let k = gmetrics[mi];
                            let same_time = pack.time_metric[k] == k;
                            let nl = tb.leaf_orig_e.len() as u32;
                            let nn = tb.nodes.len();
                            let remap = |x: u32| -> u32 {
                                if x & LEAF_TAG != 0 {
                                    x & !LEAF_TAG
                                } else {
                                    nl + x
                                }
                            };
                            let mut leaf_edge = Vec::with_capacity(tb.leaf_orig_e.len());
                            for &raw_e in &tb.leaf_orig_e {
                                let orig_e = raw_e >> 1;
                                let along = raw_e & 1;
                                let te = *tmap.get(&orig_e).unwrap_or_else(|| {
                                    panic!("transit edge {orig_e} missing from cell {lc} tgeoms")
                                });
                                leaf_edge.push(2 * te + along);
                            }
                            let mut lw = Vec::with_capacity(tb.leaf_w.len());
                            for &w in &tb.leaf_w {
                                lw.push(w.wrapping_add(1));
                            }
                            let mut lhead_zz = Vec::with_capacity(tb.leaf_head.len());
                            for &hr in &tb.leaf_head {
                                lhead_zz.push(zigzag32((hr as i64 - base) as i32));
                            }
                            let mut node_left_d = Vec::with_capacity(nn);
                            let mut node_right_d = Vec::with_capacity(nn);
                            for (i, &(l, r)) in tb.nodes.iter().enumerate() {
                                let cur = nl + i as u32;
                                let rl = remap(l);
                                let rr = remap(r);
                                debug_assert!(rl < cur && rr < cur);
                                node_left_d.push(cur - 1 - rl);
                                node_right_d.push(cur - 1 - rr);
                            }
                            let mut tw = Writer::new(TRANSIT_MAGIC, VERSION);
                            tw.u32s("head", &[c_global as u32, k as u32, nl, nn as u32])
                                .u8s("leaf_edge", &bp(&leaf_edge))
                                .u8s("leaf_w", &bp(&lw))
                                .u8s("leaf_head", &bp(&lhead_zz))
                                .u8s("node_left", &bp(&node_left_d))
                                .u8s("node_right", &bp(&node_right_d));
                            if !same_time {
                                let mut lt = Vec::with_capacity(tb.leaf_time.len());
                                for &t in &tb.leaf_time {
                                    lt.push(t.wrapping_add(1));
                                }
                                tw.u8s("leaf_time", &bp(&lt));
                            }
                            let tbytes = tw.finish();
                            let thash = sha256_128(&tbytes);
                            Some((tbytes, thash))
                        })
                        .collect()
                } else {
                    Vec::new()
                };

                // Encode geometry chunks needed by this cell (unwritten or
                // small copies); large already-written chunks are shared.
                let mut gblobs: Vec<(u32, Option<(Vec<u8>, [u8; HASH_BYTES])>)> =
                    Vec::with_capacity(part_geom[part].len());
                for &q in &part_geom[part] {
                    let q_idx = q as usize;
                    let blob = if geom_written_ref[q_idx] == INVALID
                        || geom_size_ref[q_idx] < opt.share_min
                    {
                        let b = geom_bytes(q_idx);
                        let h = sha256_128(&b);
                        Some((b, h))
                    } else {
                        None
                    };
                    gblobs.push((q, blob));
                }

                // Encode `OSMRCELL`.
                let ed = edata_of(part);
                let ne_p = ed.arc.len() as u32;
                let (b, e) = cutg.cells[lc];
                let k = e - b;
                let (first, head) = (&cutg.c_first[lc], &cutg.c_head[lc]);
                let (deg, hd) = up_deltas(first, head);
                let mut w = Writer::new(CELL_MAGIC, ed.version());
                w.u32s(
                    "head",
                    &[
                        g as u32,
                        lc as u32,
                        b,
                        k,
                        cutg.boundary[lc].len() as u32,
                        ne_p,
                    ],
                )
                .u8s("boundary", &bp(&gaps(&cutg.boundary[lc])))
                .u8s("up_degree", &bp(&deg))
                .u8s("up_head", &svb_bytes(&hd));
                ed.write(&mut w, &gprof, first, head);
                let cbytes = w.finish();
                let chash = sha256_128(&cbytes);
                // Silence unused-mut warning in case of refactor.
                transits.shrink_to_fit();
                (transits, gblobs, ne_p, k, head.len(), cbytes, chash)
            };

            let built: Vec<_> = if n_threads > 1 && bn >= 4 {
                let mut slots = (0..bn).map(|_| None).collect::<Vec<_>>();
                let chunk = bn.div_ceil(n_threads);
                std::thread::scope(|sc| {
                    for (ci, (rt_sl, out_sl)) in batch_rt
                        .chunks_mut(chunk)
                        .zip(slots.chunks_mut(chunk))
                        .enumerate()
                    {
                        let b0 = ci * chunk;
                        sc.spawn(move || {
                            for (off, (rts, dst)) in
                                rt_sl.iter_mut().zip(out_sl.iter_mut()).enumerate()
                            {
                                let lc = lc0 + b0 + off;
                                *dst = Some(build_cell_out(lc, std::mem::take(rts)));
                            }
                        });
                    }
                });
                slots.into_iter().map(Option::unwrap).collect()
            } else {
                batch_rt
                    .into_iter()
                    .enumerate()
                    .map(|(off, rts)| build_cell_out(lc0 + off, rts))
                    .collect()
            };

            for (off, (mut transits, gblobs, ne_p, k, head_len, cbytes, chash)) in
                built.into_iter().enumerate()
            {
                let lc = lc0 + off;
                let c_global = first_cell[g] + lc;
                let tcnt = if g_transit {
                    cell_tgeom_count[c_global] as usize
                } else {
                    0
                };
                let mut gcs = Vec::with_capacity(gblobs.len());
                let mut geom_all = 0usize;
                let n_gblobs = gblobs.len();
                for (gi, (q, blob)) in gblobs.into_iter().enumerate() {
                    if g_transit && gi == tcnt {
                        for (mi, &mk) in gmetrics.iter().enumerate() {
                            if let Some((tbytes, thash)) = transits[mi].take() {
                                gs.transit_bytes += tbytes.len();
                                cell_transit_chunks[c_global][mi] = chunks.push_hashed(
                                    CHUNK_TRANSIT,
                                    c_global as u32,
                                    mk as u32,
                                    &tbytes,
                                    thash,
                                )?;
                            }
                        }
                    }
                    let q_idx = q as usize;
                    let ch = if geom_written[q_idx] == INVALID {
                        let (b, h) = blob.unwrap();
                        geom_size[q_idx] = b.len();
                        stats.geom_bytes += b.len();
                        let ch = chunks.push_hashed(
                            CHUNK_GEOM,
                            q,
                            geom_edges[q_idx].len() as u32,
                            &b,
                            h,
                        )?;
                        geom_written[q_idx] = ch;
                        ch
                    } else if geom_size[q_idx] < opt.share_min {
                        let (b, h) = blob.unwrap();
                        stats.geom_copy_bytes += b.len();
                        chunks.push_hashed(CHUNK_GEOM, q, geom_edges[q_idx].len() as u32, &b, h)?
                    } else {
                        stats.geom_shared_bytes += geom_size[q_idx];
                        geom_written[q_idx]
                    };
                    geom_all += geom_size[q_idx];
                    gcs.push(ch);
                }
                if g_transit && tcnt == n_gblobs {
                    for (mi, &mk) in gmetrics.iter().enumerate() {
                        if let Some((tbytes, thash)) = transits[mi].take() {
                            gs.transit_bytes += tbytes.len();
                            cell_transit_chunks[c_global][mi] = chunks.push_hashed(
                                CHUNK_TRANSIT,
                                c_global as u32,
                                mk as u32,
                                &tbytes,
                                thash,
                            )?;
                        }
                    }
                }
                cell_geom_chunks[c_global] = gcs;
                gs.per_cell.push([
                    k as usize,
                    cutg.boundary[lc].len(),
                    head_len,
                    cbytes.len(),
                    cbytes.len() + geom_all,
                ]);
                cell_stats[c_global] = [k, cutg.boundary[lc].len() as u32, head_len as u32, ne_p];
                cell_chunk[c_global] =
                    chunks.push_hashed(CHUNK_CELL, c_global as u32, 0, &cbytes, chash)?;
            }
            lc0 = lc1;
        }

        stats.groups.push(gs);
    }
    drop(pm_store);
    crate::memtrace("chunks");

    let nchunks = chunks.count();
    let chunks_bytes = chunks.len;
    let records = chunks.records;

    // Collect cell metadata arrays.
    let mut cm_rank = Vec::with_capacity(total_cells);
    let mut cm_parent_piece = Vec::with_capacity(total_cells);
    let mut cm_geoms = Vec::with_capacity(total_cells);
    for g in 0..ng {
        let cutg = &cuts[g];
        let ns_g = cutg.pieces.len();
        for lc in 0..cutg.cells.len() {
            let (b, e) = cutg.cells[lc];
            cm_rank.push([b, e]);
            let lp = cutg.cell_parent_piece[lc];
            cm_parent_piece.push(if lp == INVALID {
                INVALID
            } else {
                first_piece[g] as u32 + lp
            });
            let part = first_part[g] as usize + ns_g + lc;
            cm_geoms.push(part_geom[part].clone());
        }
    }
    let cm = CellMetaArrays {
        rank: cm_rank,
        parent_piece: cm_parent_piece,
        bbox: cell_bbox,
        box_first,
        boxes,
        mask: cell_mask,
        stats: cell_stats,
        chunk: cell_chunk,
        geoms: cm_geoms,
        geom_chunks: cell_geom_chunks,
        tgeom_count: cell_tgeom_count,
        transit_chunks: cell_transit_chunks,
        use_transit,
    };

    // Build optional manifest index pages (`OSMRCPAG` in `NAME.rcellsidx`).
    let paged = opt.page_cells > 0 && total_cells > opt.page_cells;
    let mut index_bytes_buf: Vec<u8> = Vec::new();
    let mut first_page = Vec::with_capacity(ng);
    let mut group_pages = Vec::with_capacity(ng);
    let mut pg_group = Vec::new();
    let mut pg_cells = Vec::new();
    let mut pg_rank = Vec::new();
    let mut pg_bbox = Vec::new();
    let mut pg_box_first = vec![0u32];
    let mut pg_boxes: Vec<[f32; 4]> = Vec::new();
    let mut pg_mask = Vec::new();
    let mut pg_offset = Vec::new();
    let mut pg_len = Vec::new();
    let mut pg_hash = Vec::new();

    if paged {
        let mut cell_bxs: Vec<[f32; 4]> = Vec::new();
        for g in 0..ng {
            first_page.push(pg_group.len() as u32);
            let c0 = first_cell[g];
            let nm_g = cuts[g].cells.len();
            let mut c = c0;
            while c < c0 + nm_g {
                let cc = opt.page_cells.min(c0 + nm_g - c);
                let pg_id = pg_group.len() as u32;
                let mut ch_ids = Vec::new();
                let mut bb = empty_box;
                let mut mask = 0u32;
                cell_bxs.clear();
                for ci in c..c + cc {
                    ch_ids.push(cm.chunk[ci]);
                    ch_ids.extend_from_slice(&cm.geom_chunks[ci]);
                    if cm.use_transit {
                        ch_ids.extend(
                            cm.transit_chunks[ci]
                                .iter()
                                .copied()
                                .filter(|&x| x != INVALID),
                        );
                    }
                    let cb = cm.bbox[ci];
                    if cb[0].is_finite() {
                        bb = [
                            bb[0].min(cb[0]),
                            bb[1].min(cb[1]),
                            bb[2].max(cb[2]),
                            bb[3].max(cb[3]),
                        ];
                    }
                    let (b0, b1) = (cm.box_first[ci] as usize, cm.box_first[ci + 1] as usize);
                    cell_bxs.extend_from_slice(&cm.boxes[b0..b1]);
                    mask |= cm.mask[ci];
                }
                kd_boxes(&mut cell_bxs, 2, &mut pg_boxes);
                pg_box_first.push(pg_boxes.len() as u32);
                ch_ids.sort_unstable();
                ch_ids.dedup();
                let mut pw = Writer::new(PAGE_MAGIC, VERSION_7);
                pw.u32s("head", &[pg_id, g as u32, c as u32, cc as u32]);
                write_chunk_table(&mut pw, &ch_ids, &records);
                write_cells_sections(&mut pw, &cm, c..c + cc);
                let pbytes = pw.finish();
                let off = index_bytes_buf.len() as u64;
                let len = u32::try_from(pbytes.len()).expect("page fits in u32");
                let h = sha256_128(&pbytes);
                index_bytes_buf.extend_from_slice(&pbytes);

                pg_group.push(g as u32);
                pg_cells.extend_from_slice(&[c as u32, cc as u32]);
                pg_rank.extend_from_slice(&[cm.rank[c][0], cm.rank[c + cc - 1][1]]);
                pg_bbox.extend_from_slice(&bb);
                pg_mask.push(mask);
                pg_offset.push(off as f64);
                pg_len.push(len);
                pg_hash.extend_from_slice(&h);
                c += cc;
            }
            let npg_g = pg_group.len() as u32 - first_page[g];
            group_pages.push(npg_g);
            stats.groups[g].pages = npg_g as usize;
        }
    } else {
        for _ in 0..ng {
            first_page.push(0u32);
            group_pages.push(0u32);
        }
    }
    let npg = pg_group.len();
    let index_bytes = index_bytes_buf.len() as u64;

    // Root chunk list: all chunks when unpaged, or all piece/piece-metric/piece-geom
    // chunks when paged.
    let root_chunk_ids: Vec<u32> = if !paged {
        (0..nchunks).collect()
    } else {
        let mut ids = Vec::new();
        for p in 0..total_pieces {
            ids.push(piece_chunk[p]);
            ids.extend_from_slice(&piece_metric_chunks[p]);
            ids.extend_from_slice(&piece_geom_chunks[p]);
        }
        ids.sort_unstable();
        ids.dedup();
        ids
    };

    // Build root manifest (`OSMRCMAN`).
    let mut sizes = vec![0u32; SIZES];
    sizes[SIZE_EDGES] = ne as u32;
    sizes[SIZE_POINTS] = pack.point_count().min(u32::MAX as usize) as u32;
    sizes[SIZE_SEGMENTS] = pack.snap_seg.len().min(u32::MAX as usize) as u32;
    sizes[SIZE_METRICS] = nk as u32;
    sizes[SIZE_MAX_EDGE_POINTS] = max_points;
    sizes[SIZE_GROUPS] = ng as u32;
    sizes[SIZE_PIECES] = total_pieces as u32;
    sizes[SIZE_CELLS] = total_cells as u32;
    sizes[SIZE_GEOMS] = nq as u32;
    sizes[SIZE_CHUNKS] = nchunks;
    sizes[SIZE_ROOT_CHUNKS] = root_chunk_ids.len() as u32;
    sizes[SIZE_PAGES] = npg as u32;
    sizes[SIZE_INDEX_BYTES_LO] = index_bytes as u32;
    sizes[SIZE_INDEX_BYTES_HI] = (index_bytes >> 32) as u32;
    sizes[SIZE_CHUNKS_BYTES_LO] = chunks_bytes as u32;
    sizes[SIZE_CHUNKS_BYTES_HI] = (chunks_bytes >> 32) as u32;

    let mut names = Vec::new();
    for p in &profiles {
        names.extend_from_slice(p.as_bytes());
        names.push(b'\n');
    }
    let metric_group: Vec<u32> = pack.metric_group.iter().map(|&g| g as u32).collect();
    let time_metric: Vec<u32> = pack.time_metric.iter().map(|&k| k as u32).collect();
    let group: Vec<u32> = (0..ng)
        .flat_map(|g| {
            [
                cuts[g].cch.node_count() as u32,
                first_piece[g] as u32,
                cuts[g].pieces.len() as u32,
                first_cell[g] as u32,
                cuts[g].cells.len() as u32,
                first_page[g],
                group_pages[g],
                group_metrics[g].len() as u32,
            ]
        })
        .collect();

    // Piece sections.
    let mut p_parent = Vec::with_capacity(total_pieces);
    let mut p_range = Vec::with_capacity(3 * total_pieces);
    let mut p_flags = Vec::with_capacity(total_pieces);
    let mut p_nodes = Vec::with_capacity(total_pieces);
    let mut p_arcs = Vec::with_capacity(total_pieces);
    let mut pm_first = Vec::with_capacity(total_pieces + 1);
    let mut pm_chunk = Vec::new();
    let mut pgeom_first = Vec::with_capacity(total_pieces + 1);
    let mut pgeom = Vec::new();
    let mut pgeom_chunk = Vec::new();
    pm_first.push(0u32);
    pgeom_first.push(0u32);
    for g in 0..ng {
        for (lp, pb) in cuts[g].pieces.iter().enumerate() {
            let p_global = first_piece[g] + lp;
            let part = first_part[g] as usize + lp;
            p_parent.push(if pb.parent == INVALID {
                INVALID
            } else {
                first_piece[g] as u32 + pb.parent
            });
            p_range.extend_from_slice(&[pb.begin, pb.own_begin, pb.end]);
            p_flags.push(pb.flags);
            p_nodes.push(pb.ranks.len() as u32);
            p_arcs.push(pb.head.len() as u32);
            pm_chunk.extend_from_slice(&piece_metric_chunks[p_global]);
            pm_first.push(pm_chunk.len() as u32);
            pgeom.extend_from_slice(&part_geom[part]);
            pgeom_chunk.extend_from_slice(&piece_geom_chunks[p_global]);
            pgeom_first.push(pgeom.len() as u32);
        }
    }
    let p_bbox_flat: Vec<f32> = piece_bbox.iter().flatten().copied().collect();

    let mf_ver = if use_transit { VERSION } else { VERSION_9 };
    let mut w = Writer::new(MANIFEST_MAGIC, mf_ver);
    w.f64s("frame", &pack.frame)
        .u8s("profiles", &names)
        .u32s("sizes", &sizes)
        .u32s("metric_group", &metric_group)
        .u32s("time_metric", &time_metric)
        .u32s("group", &group)
        .u32s("piece_parent", &p_parent)
        .u32s("piece_range", &p_range)
        .u8s("piece_flags", &p_flags)
        .u32s("piece_nodes", &p_nodes)
        .u32s("piece_arcs", &p_arcs)
        .u32s("piece_edges", &piece_edges_count)
        .f32s("piece_bbox", &p_bbox_flat)
        .u32s("piece_mask", &piece_mask)
        .u32s("piece_chunk", &piece_chunk)
        .u32s("piece_metric_first", &pm_first)
        .u32s("piece_metric_chunk", &pm_chunk)
        .u32s("piece_geom_first", &pgeom_first)
        .u32s("piece_geom", &pgeom)
        .u32s("piece_geom_chunk", &pgeom_chunk);
    write_chunk_table(&mut w, &root_chunk_ids, &records);
    if paged {
        let pg_boxes_flat: Vec<f32> = pg_boxes.iter().flatten().copied().collect();
        w.u32s("page_group", &pg_group)
            .u32s("page_cells", &pg_cells)
            .u32s("page_rank", &pg_rank)
            .f32s("page_bbox", &pg_bbox)
            .u32s("page_box_first", &pg_box_first)
            .f32s("page_boxes", &pg_boxes_flat)
            .u32s("page_mask", &pg_mask)
            .f64s("page_offset", &pg_offset)
            .u32s("page_len", &pg_len)
            .u8s("page_hash", &pg_hash);
    } else if total_cells > 0 {
        write_cells_sections(&mut w, &cm, 0..total_cells);
    }
    let manifest = w.finish();
    stats.manifest_bytes = manifest.len();
    stats.index_bytes = index_bytes_buf.len();
    Ok((manifest, index_bytes_buf, stats))
}

/// Computes greedy chunk-aligned cut points `[B_1, B_2, ...]` from a loaded
/// cell-pack manifest (with all index pages already loaded) so that every part
/// is at most `max_bytes` bytes and no chunk crosses a cut point.
pub fn plan_chunk_cuts(mf: &cch::cells::Manifest, max_bytes: u64) -> Result<Vec<u64>, String> {
    if max_bytes == 0 {
        return Err(String::from("max_bytes must be positive"));
    }
    let total = mf.chunks_bytes();
    let mut spans: Vec<(u64, u32)> = Vec::with_capacity(mf.chunk_count());
    for i in 0..mf.chunk_count() {
        let Some(ck) = mf.chunk(i) else {
            return Err(format!("chunk {i} metadata not loaded"));
        };
        spans.push((ck.offset, ck.length));
    }
    spans.sort_unstable();
    spans.dedup();
    if total <= max_bytes {
        return Ok(Vec::new());
    }
    let mut part_start = 0u64;
    let mut prev_end = 0u64;
    let mut cuts = Vec::new();
    for &(o, len) in &spans {
        let end = o
            .checked_add(len as u64)
            .ok_or_else(|| format!("chunk offset overflow at {o}"))?;
        if end > total {
            return Err(format!("chunk {o}+{len} exceeds total {total}"));
        }
        if o < prev_end {
            return Err(format!("overlapping chunk at {o}"));
        }
        if len as u64 > max_bytes {
            return Err(format!(
                "chunk of {len} bytes exceeds max_bytes {max_bytes}"
            ));
        }
        if end - part_start > max_bytes {
            let cut = if o - part_start <= max_bytes {
                o
            } else {
                prev_end
            };
            if cut <= part_start || cut - part_start > max_bytes || end - cut > max_bytes {
                return Err(format!(
                    "cannot cut before offset {o} within {max_bytes} bytes"
                ));
            }
            cuts.push(cut);
            part_start = cut;
        }
        prev_end = end;
    }
    if total - part_start > max_bytes {
        if prev_end > part_start && total - prev_end <= max_bytes {
            cuts.push(prev_end);
        } else {
            return Err(format!(
                "trailing {} bytes exceed max_bytes {max_bytes}",
                total - part_start
            ));
        }
    }
    Ok(cuts)
}

/// Rewrites an `OSMRCMAN` manifest copying all sections verbatim but
/// the optional ones: `chunk_parts` when `cuts` is non-empty, and `data_file`,
/// the name of the file of chunks (without which it is that of the manifest).
/// The version is still 9 if it was, else 8 with a name and 7 without.
pub fn rewrite_manifest_with_parts(
    manifest: &[u8],
    cuts: &[u64],
    data: Option<&str>,
) -> Result<Vec<u8>, cch::Error> {
    let (c, _) = cch::cells::parse_manifest(manifest)?;
    let version = if manifest[8..12] == VERSION.to_le_bytes() {
        VERSION
    } else if manifest[8..12] == VERSION_9.to_le_bytes() {
        VERSION_9
    } else if data.is_some() {
        NAMED_VERSION
    } else {
        VERSION_7
    };
    let mut w = Writer::new(MANIFEST_MAGIC, version);
    for s in c.sections() {
        if s.name == "chunk_parts" || s.name == "data_file" {
            continue;
        }
        w.raw(s.name, s.dtype, s.count, s.bytes);
    }
    if !cuts.is_empty() {
        let f: Vec<f64> = cuts.iter().map(|&b| b as f64).collect();
        w.f64s("chunk_parts", &f);
    }
    if let Some(name) = data {
        if !cch::cells::is_data_name(name) {
            return Err(cch::Error::BadSection("data_file"));
        }
        w.u8s("data_file", name.as_bytes());
    }
    Ok(w.finish())
}
