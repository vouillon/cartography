//! A native model of the browser's fetching of a cell pack
//! (`web/routing.ml` and `web/route_ui.ml`): byte ranges merged when at most
//! `gap` bytes apart, fetching manifest index pages from `NAME.rcellsidx` and
//! chunks (geometry, separator pieces, precomputed piece metrics, cells) from
//! `NAME.rchunks` on demand.

use cch::cellrt::{CellError, CellRouter, Need, SnapResult};
use cch::cells::{Chunk, Manifest};

/// Why a cell was fetched.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Cause {
    /// A snap asked for it.
    Snap,
    /// Route query / unpacking asked for it.
    Route,
}

/// The state of a simulated client.
pub struct Sim<'a> {
    index: &'a [u8],
    chunks: Vec<&'a [u8]>,
    /// The runtime.
    pub r: CellRouter,
    /// Ranges at most this many bytes apart are fetched in one request.
    pub gap: u64,
    /// Requests made (the root manifest excluded).
    pub requests: u64,
    /// Bytes fetched (the root manifest included, plus pages, chunks, and gaps).
    pub bytes: u64,
    /// Bytes fetched by kind: `[geom, piece, piece_metric+transit, cell, page, gaps]`.
    pub by_kind: [u64; 6],
    /// Bytes fetched specifically for `OSMRTRAN` transit chunks (included in `by_kind[2]`).
    pub transit_bytes: u64,
    /// Per cell (over all groups): why it was fetched, if it was.
    pub cause: Vec<Option<Cause>>,
    /// The last route found: cost, length (dm), polyline points, path arcs.
    pub last: Option<[u32; 4]>,
    /// Time spent in route/customisation calls, seconds.
    pub route_s: f64,
    /// Most bytes the runtime held ([`CellRouter::bytes`]).
    pub peak_bytes: usize,
}

fn boxed(b: &[u8]) -> (Box<[u64]>, usize) {
    let mut v = vec![0u64; b.len().div_ceil(8)];
    for (i, c) in b.chunks(8).enumerate() {
        let mut w = [0u8; 8];
        w[..c.len()].copy_from_slice(c);
        v[i] = u64::from_le_bytes(w);
    }
    (v.into_boxed_slice(), b.len())
}

/// Frame coordinates of a longitude and latitude (degrees): Mercator metres
/// from the frame's origin, as `Map_pack.project`.
pub fn project(mf: &Manifest, lon: f64, lat: f64) -> (f64, f64) {
    const R: f64 = 6_378_137.0;
    let d = core::f64::consts::PI / 180.0;
    let x = R * lon * d;
    let y = R * (core::f64::consts::FRAC_PI_4 + lat * d / 2.0).tan().ln();
    (x - mf.frame[0], y - mf.frame[1])
}

impl<'a> Sim<'a> {
    /// Opens a root manifest backed by a single `.rchunks` slice; nothing loaded yet.
    pub fn new(manifest: &[u8], index: &'a [u8], chunks: &'a [u8], gap: u64) -> Self {
        Self::new_parts(manifest, index, vec![chunks], gap)
    }

    /// Opens a root manifest backed by one or more `.rchunks` part slices.
    pub fn new_parts(manifest: &[u8], index: &'a [u8], chunks: Vec<&'a [u8]>, gap: u64) -> Self {
        let r = CellRouter::from_bytes(manifest).expect("manifest");
        let cells = r.manifest().cell_count();
        let peak_bytes = r.bytes();
        Sim {
            index,
            chunks,
            r,
            gap,
            requests: 0,
            bytes: manifest.len() as u64,
            by_kind: [0; 6],
            transit_bytes: 0,
            cause: vec![None; cells],
            last: None,
            route_s: 0.0,
            peak_bytes,
        }
    }

    /// Fetches and loads a batch of [`Need`] items (pages from `index`, chunks
    /// from `chunks`), coalescing byte ranges within `self.gap`.
    pub fn fetch_needed(&mut self, items: &[Need], cause: Cause) {
        let mut pages: Vec<u32> = Vec::new();
        let mut chs: Vec<u32> = Vec::new();
        for &item in items {
            match item {
                Need::Page(pg) if !self.r.page_loaded(pg as usize) => pages.push(pg),
                Need::Chunk(ch) if !self.r.is_loaded(ch as usize) => chs.push(ch),
                _ => {}
            }
        }

        // Pages from `NAME.rcellsidx`.
        pages.sort_unstable_by_key(|&pg| self.r.manifest().pages[pg as usize].offset);
        pages.dedup();
        let mut end = None::<u64>;
        for &pg in &pages {
            let pd = self.r.manifest().pages[pg as usize];
            let (b, e) = (pd.offset, pd.offset + pd.length as u64);
            self.by_kind[4] += e - b;
            match end {
                Some(x) if b <= x + self.gap => {
                    self.bytes += e.saturating_sub(x);
                    self.by_kind[5] += b.saturating_sub(x);
                    end = Some(x.max(e));
                }
                _ => {
                    self.requests += 1;
                    self.bytes += e - b;
                    end = Some(e);
                }
            }
        }
        for pg in pages {
            let pd = self.r.manifest().pages[pg as usize];
            let (b, e) = (pd.offset as usize, (pd.offset + pd.length as u64) as usize);
            self.r
                .load_page(pg as usize, &self.index[b..e], false)
                .expect("page loads");
        }

        // Chunks from `NAME.rchunks` (possibly split across parts).
        chs.sort_unstable_by_key(|&c| self.r.manifest().range(c as usize).expect("chunk").0);
        chs.dedup();
        let mut cur_part: Option<(usize, u64)> = None;
        for &c in &chs {
            let meta = self.r.manifest().chunk(c as usize).expect("chunk");
            let (b, e) = (meta.offset, meta.offset + meta.length as u64);
            let (part, _) = cch::cells::part_of(&self.r.manifest().chunk_parts, b);
            let kind = match meta.kind {
                Chunk::Geom(_) => 0,
                Chunk::Piece(_) => 1,
                Chunk::PieceMetric(_, _) => 2,
                Chunk::Transit(_, _) => {
                    self.transit_bytes += e - b;
                    2
                }
                Chunk::Cell(cell_id) => {
                    self.cause[cell_id as usize].get_or_insert(cause);
                    3
                }
            };
            self.by_kind[kind] += e - b;
            match cur_part {
                Some((p, x)) if p == part && b <= x + self.gap => {
                    self.bytes += e.saturating_sub(x);
                    self.by_kind[5] += b.saturating_sub(x);
                    cur_part = Some((part, x.max(e)));
                }
                _ => {
                    self.requests += 1;
                    self.bytes += e - b;
                    cur_part = Some((part, e));
                }
            }
        }
        let load_order = |mf: &Manifest, c: u32| match mf.chunk(c as usize).expect("chunk").kind {
            Chunk::Geom(_) => 0,
            Chunk::Piece(_) => 1,
            Chunk::PieceMetric(_, _) => 2,
            Chunk::Transit(_, _) => 2,
            Chunk::Cell(_) => 3,
        };
        chs.sort_unstable_by_key(|&c| (load_order(self.r.manifest(), c), c));
        for c in chs {
            let (b, e) = self.r.manifest().range(c as usize).expect("chunk");
            let (p, base) = cch::cells::part_of(&self.r.manifest().chunk_parts, b);
            let slice = &self.chunks[p][(b - base) as usize..(e - base) as usize];
            let (buf, l) = boxed(slice);
            self.r.load(c as usize, buf, l, false).expect("chunk loads");
        }
        self.peak_bytes = self.peak_bytes.max(self.r.bytes());
    }

    /// Snaps, fetching any needed pages, cells, or pieces.
    pub fn snap(&mut self, slot: usize, k: usize, (x, y): (f64, f64)) -> SnapResult {
        loop {
            match self.r.snap(slot, k, x, y, f64::INFINITY).unwrap() {
                SnapResult::Need => {
                    let items = self.r.needed();
                    self.fetch_needed(&items, Cause::Snap);
                }
                s => return s,
            }
        }
    }

    /// Routes from `a` to `b` with metric `k`, fetching any needed pages,
    /// root-path pieces/metrics, and corridor pieces/cells on demand.
    pub fn route(&mut self, k: usize, a: (f64, f64), b: (f64, f64)) -> Option<Vec<u32>> {
        self.snap(0, k, a);
        self.snap(1, k, b);
        if self.r.endpoints[0].is_none() || self.r.endpoints[1].is_none() {
            return None;
        }
        loop {
            let t = std::time::Instant::now();
            let res = self.r.route(k, true);
            self.route_s += t.elapsed().as_secs_f64();
            self.peak_bytes = self.peak_bytes.max(self.r.bytes());
            match res {
                Ok(route) => {
                    self.last = Some([route.cost, route.length_dm, route.points, route.arcs]);
                    let mut parts: Vec<u32> = self.r.path_parts(route.arcs as usize).collect();
                    parts.extend(self.r.endpoints.iter().flatten().map(|e| e.part));
                    parts.sort_unstable();
                    parts.dedup();
                    return Some(parts);
                }
                Err(CellError::Need) => {
                    let items = self.r.needed();
                    self.fetch_needed(&items, Cause::Route);
                    if self.r.endpoints[0].is_none() {
                        self.snap(0, k, a);
                    }
                    if self.r.endpoints[1].is_none() {
                        self.snap(1, k, b);
                    }
                }
                Err(e) => panic!("route: {e:?}"),
            }
        }
    }

    /// Looks for the alternatives of the last route, fetching what they ask for, and
    /// measures them; returns how many there are, and how many times
    /// something was fetched.
    pub fn alternatives(&mut self, k: usize) -> (usize, u32) {
        let mut rounds = 0;
        loop {
            let t = std::time::Instant::now();
            let res = self.r.alternatives(k, cch::alt::MAX);
            self.route_s += t.elapsed().as_secs_f64();
            self.peak_bytes = self.peak_bytes.max(self.r.bytes());
            match res {
                Ok(n) => {
                    for i in 0..n {
                        self.r.alternative(i).expect("alternative");
                    }
                    return (n, rounds);
                }
                Err(CellError::Need) => {
                    let items = self.r.needed();
                    self.fetch_needed(&items, Cause::Route);
                    rounds += 1;
                }
                Err(e) => panic!("alternatives: {e:?}"),
            }
        }
    }
}
