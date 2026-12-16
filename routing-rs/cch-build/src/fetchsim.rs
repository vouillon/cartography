//! A native model of the browser's fetching of a cell pack (`web/routing.ml`
//! and `web/route_ui.ml`), for tuning the cut and the file layout without a
//! browser: the same requests (byte ranges merged when at most `gap` bytes
//! apart, the gap counted as fetched), the same policy (the profile's T at
//! start; the cells a snap asks for; in strict mode, the cells with a box
//! of their segments meeting the endpoints' box grown by a quarter of its
//! diagonal and 500 units; in hybrid mode, the profile's defaults, then the
//! cells unpacking asks for, all at once), and the cause of each cell
//! fetched. The browser test
//! (`web/test/route.sh`) gives the reference figures.

use cch::cellrt::{CellError, CellRouter, SnapResult};
use cch::cells::{Chunk, GROUP_CELLS, GROUP_FIRST_CELL, Manifest};

/// Why a cell was fetched.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Cause {
    /// A snap asked for it.
    Snap,
    /// The strict mode's box around the endpoints.
    Box,
    /// Unpacking asked for it (hybrid mode).
    Unpack,
}

/// The state of a simulated client.
pub struct Sim<'a> {
    chunks: &'a [u8],
    /// The runtime.
    pub r: CellRouter,
    /// Ranges at most this many bytes apart are fetched in one request.
    pub gap: u64,
    /// Requests made (the manifest excluded).
    pub requests: u64,
    /// Bytes fetched (the manifest included, and the gaps).
    pub bytes: u64,
    /// Bytes fetched by kind: geometry, skeletons, cells, defaults (the
    /// chunks' own bytes), the gaps between merged ranges.
    pub by_kind: [u64; 5],
    /// Per cell (over all groups): why it was fetched, if it was.
    pub cause: Vec<Option<Cause>>,
    /// The last route found: cost, length (dm), polyline points, path arcs.
    pub last: Option<[u32; 4]>,
    /// Time spent customising (the cells' step and T's), seconds, since
    /// the start.
    pub custom_s: f64,
    /// Most bytes the runtime held ([`CellRouter::bytes`]), sampled after
    /// each customisation.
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
    /// Opens a manifest; nothing loaded.
    pub fn new(manifest: &[u8], chunks: &'a [u8], gap: u64) -> Self {
        let (b, l) = boxed(manifest);
        let r = CellRouter::new(b, l).expect("manifest");
        let cells = r.manifest().cells();
        Sim {
            chunks,
            r,
            gap,
            requests: 0,
            bytes: manifest.len() as u64,
            by_kind: [0; 5],
            cause: vec![None; cells],
            last: None,
            custom_s: 0.0,
            peak_bytes: 0,
        }
    }

    /// Customises metric `k`, timed.
    pub fn customize(&mut self, k: usize) {
        let t = std::time::Instant::now();
        self.r.customize(k).unwrap();
        self.custom_s += t.elapsed().as_secs_f64();
        self.peak_bytes = self.peak_bytes.max(self.r.bytes());
    }

    /// Fetches and loads chunks not loaded yet: their byte ranges merged
    /// when at most `gap` apart; loaded geometry first, then skeletons,
    /// cells, defaults.
    pub fn fetch(&mut self, chunks: &[u32]) {
        let mut todo: Vec<u32> = chunks
            .iter()
            .copied()
            .filter(|&c| !self.r.is_loaded(c as usize))
            .collect();
        todo.sort_unstable_by_key(|&c| self.r.manifest().range(c as usize).0);
        todo.dedup();
        let mut end = None::<u64>;
        for &c in &todo {
            let (b, e) = self.r.manifest().range(c as usize);
            let kind = match self.r.manifest().chunk_kind[c as usize] {
                Chunk::Geom(_) => 0,
                Chunk::Part(p) if self.r.manifest().part_cell(p as usize).is_none() => 1,
                Chunk::Part(_) => 2,
                Chunk::Defaults(_) => 3,
            };
            self.by_kind[kind] += e - b;
            match end {
                Some(x) if b <= x + self.gap => {
                    self.bytes += e.saturating_sub(x);
                    self.by_kind[4] += b.saturating_sub(x);
                    end = Some(x.max(e));
                }
                _ => {
                    self.requests += 1;
                    self.bytes += e - b;
                    end = Some(e);
                }
            }
        }
        let rank = |mf: &Manifest, c: u32| match mf.chunk_kind[c as usize] {
            Chunk::Geom(_) => 0,
            Chunk::Part(p) if mf.part_cell(p as usize).is_none() => 1,
            Chunk::Part(_) => 2,
            Chunk::Defaults(_) => 3,
        };
        todo.sort_unstable_by_key(|&c| (rank(self.r.manifest(), c), c));
        for c in todo {
            let (b, e) = self.r.manifest().range(c as usize);
            let (buf, l) = boxed(&self.chunks[b as usize..e as usize]);
            self.r.load(c as usize, buf, l).expect("chunk loads");
        }
    }

    /// Fetches parts and what they need, in one batch.
    pub fn fetch_parts(&mut self, parts: &[usize]) {
        let mut all = Vec::new();
        for &p in parts {
            all.extend(self.r.missing(p));
        }
        self.fetch(&all);
    }

    /// Fetches cells (over all groups) for `cause`.
    pub fn fetch_cells(&mut self, cells: &[u32], cause: Cause) {
        for &c in cells {
            self.cause[c as usize].get_or_insert(cause);
        }
        let parts: Vec<usize> = cells
            .iter()
            .map(|&c| self.r.manifest().cell_part(c as usize))
            .collect();
        self.fetch_parts(&parts);
    }

    /// The start: the T of metric `k`'s group.
    pub fn start(&mut self, k: usize) {
        let t = self.r.manifest().t_part(self.r.group_of(k));
        self.fetch_parts(&[t]);
        self.customize(k);
    }

    /// Snaps, fetching the cells asked for.
    pub fn snap(&mut self, slot: usize, k: usize, (x, y): (f64, f64)) -> SnapResult {
        loop {
            match self.r.snap(slot, k, x, y, f64::INFINITY).unwrap() {
                SnapResult::NeedCell(c) => {
                    self.fetch_cells(&[c], Cause::Snap);
                    self.customize(k);
                }
                s => return s,
            }
        }
    }

    /// The cells of the group of `k` whose box meets the endpoints' box
    /// grown by a quarter of its diagonal and 500 units (strict mode).
    pub fn around_endpoints(&self, k: usize) -> Vec<u32> {
        let (Some(a), Some(b)) = (self.r.endpoints[0], self.r.endpoints[1]) else {
            return Vec::new();
        };
        let (ax, ay, bx, by) = (a.snap.x, a.snap.y, b.snap.x, b.snap.y);
        let m = 500.0 + 0.25 * (ax - bx).hypot(ay - by);
        let (x0, y0, x1, y1) = (
            ax.min(bx) - m,
            ay.min(by) - m,
            ax.max(bx) + m,
            ay.max(by) + m,
        );
        let mf = self.r.manifest();
        let g = self.r.group_of(k);
        let first = mf.group_info(g, GROUP_FIRST_CELL) as usize;
        (first..first + mf.group_info(g, GROUP_CELLS) as usize)
            .filter(|&c| {
                let meets = |bb: &[f32]| {
                    let (b0, b1, b2, b3) = (bb[0] as f64, bb[1] as f64, bb[2] as f64, bb[3] as f64);
                    b0 <= b2 && b0 <= x1 && b2 >= x0 && b1 <= y1 && b3 >= y0
                };
                !self.r.part_loaded(mf.cell_part(c))
                    && meets(&mf.cell_bbox[4 * c..4 * c + 4])
                    && mf.boxes_of(c).chunks_exact(4).any(meets)
            })
            .map(|c| c as u32)
            .collect()
    }

    /// A route from `a` to `b` with metric `k` as the client makes it:
    /// snaps, then (strict) the box's cells or (hybrid) the defaults, then
    /// the route, fetching the cells unpacking asks for. Returns the parts
    /// the path's edges (and the endpoints) lie in, or None without a route.
    pub fn route(&mut self, k: usize, a: (f64, f64), b: (f64, f64)) -> Option<Vec<u32>> {
        self.snap(0, k, a);
        self.snap(1, k, b);
        if self.r.endpoints[0].is_none() || self.r.endpoints[1].is_none() {
            return None;
        }
        if self.r.hybrid() {
            if let Some(d) = self.r.manifest().defaults_of(k) {
                self.fetch(&[d as u32]);
            }
        } else {
            let cells = self.around_endpoints(k);
            self.fetch_cells(&cells, Cause::Box);
        }
        loop {
            self.customize(k);
            // The snaps survive loads elsewhere; a load into their part
            // drops them: snap again (the cells are loaded by now).
            if self.r.endpoints[0].is_none() {
                self.snap(0, k, a);
            }
            if self.r.endpoints[1].is_none() {
                self.snap(1, k, b);
            }
            match self.r.route(k, true) {
                Ok(route) => {
                    self.last = Some([route.cost, route.length_dm, route.points, route.arcs]);
                    let mut parts: Vec<u32> = self.r.path_parts(route.arcs as usize).collect();
                    parts.extend(self.r.endpoints.iter().flatten().map(|e| e.part));
                    parts.sort_unstable();
                    parts.dedup();
                    return Some(parts);
                }
                Err(CellError::NeedCell(_)) => {
                    let cells = self.r.needed_cells().to_vec();
                    self.fetch_cells(&cells, Cause::Unpack)
                }
                Err(e) => panic!("route: {e:?}"),
            }
        }
    }

    /// Bytes of a part with its geometry chunks.
    pub fn part_bytes(&self, p: usize) -> u64 {
        let mf = self.r.manifest();
        let (b, e) = mf.range(mf.part_chunk[p] as usize);
        let grp = mf.part_group[p] as usize;
        let g: u64 = mf
            .geoms_of(p)
            .iter()
            .map(|&q| {
                let (b, e) = mf.range(mf.geom_chunk_of(q as usize, grp).expect("copy"));
                e - b
            })
            .sum();
        e - b + g
    }
}
