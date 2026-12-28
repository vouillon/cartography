//! The export table of the routing runtime (PLAN.md §7: a hand-written
//! C-style interface, pointers and lengths into the module's linear memory,
//! no `wasm-bindgen`). The same functions are the native API of the tests and
//! of the `cch route` reference tool, so the browser and the native runs
//! execute the same code.
//!
//! # Calls (ABI 6, cell pack formats 7 to 9)
//!
//! | function | grows memory | returns |
//! | :-- | :-- | :-- |
//! | `rt_alloc(len) -> ptr` | yes | an 8-aligned buffer of `len` bytes, null if `len` is 0 |
//! | `rt_free(ptr, len)` | no | frees a buffer not given to `rt_open` |
//! | `rt_open(ptr, len) -> handle` | yes | a router over the monolithic routing pack in the buffer, which it now owns; null on error |
//! | `rt_error() -> code` | no | why the last `rt_open` / `rt_cells_open` failed (0: it did not) |
//! | `rt_close(handle)` | no | frees the router and its buffer |
//! | `rt_out(handle) -> *f64` | no | the result record (`OUT_LEN` f64s); fixed address |
//! | `rt_polyline(handle) -> *f32` | no | the polyline arena (`OUT_POLY_CAPACITY` points of `x, y`) |
//! | `rt_customize(handle, metric) -> status` | cells: yes | customises a metric (cells: currently loaded cells of its group; pieces are precomputed) |
//! | `rt_customize_weights(handle, metric, ptr, count) -> status` | no | monolithic only: customises with caller weights |
//! | `rt_snap(handle, slot, metric, x, y, max_dist) -> status` | cells: yes | snaps `(x, y)` into slot 0 or 1; on cells returns `NEEDS_DATA` with needed pages/chunks at `rt_cells_needed` |
//! | `rt_route(handle, metric, flags) -> status` | cells: yes | routes slot 0 to slot 1; on cells lazily customises cells and returns `NEEDS_DATA` with needed pages/chunks at `rt_cells_needed` |
//! | `rt_alternatives(handle, metric, max) -> status` | yes | looks for at most `max` (2 are enough) alternatives to the route from slot 0 to slot 1 ([`crate::alt`]); their number in `out[OUT_ALTERNATIVES]`, `NOT_FOUND` if none; on cells returns `NEEDS_DATA` as `rt_route`. The record and the polyline of the last route stay |
//! | `rt_alternative(handle, i) -> status` | yes | puts alternative `i` in the record and the polyline, as `rt_route` does; until the next snap, customisation, unloading or `rt_alternatives` |
//! | `rt_cells_open(ptr, len) -> handle` | yes | opens a root manifest (format 7, 8 or 9) (`NAME.rcells`) |
//! | `rt_cells_load_page(handle, page, ptr, len, verified) -> status` | yes | loads `OSMRCPAG` page `page` from `NAME.rcellsidx` (`verified != 0` skips Rust SHA-256) |
//! | `rt_cells_load(handle, chunk, ptr, len, verified) -> status` | yes | loads chunk `chunk` from `NAME.rchunks` (`verified != 0` skips Rust SHA-256) |
//! | `rt_cells_unload(handle, chunk) -> status` | no | unloads chunk `chunk` |
//! | `rt_cells_needed(handle) -> *u32` | no | interleaved `[kind, id, ...]` (`out[OUT_NEED_COUNT]` pairs: `0 = page`, `1 = chunk`) |

use crate::Error;
use crate::cellrt::{CellError, CellRouter, NEED_CHUNK, NEED_PAGE, Owned, SnapResult};
use crate::cells::{GROUP_RANKS, SIZE_EDGES, SIZE_SEGMENTS};
use crate::pack::Pack;
use crate::route::{Kind, Route, RouteError, Router};
use alloc::boxed::Box;
use core::sync::atomic::{AtomicI32, Ordering};

/// Version of this interface, in `out[OUT_VERSION]`. 6: [`rt_alternatives`],
/// [`rt_alternative`] and [`OUT_ALTERNATIVES`]; 5: [`OUT_TIME`]; 4: cell
/// pack formats 7 to 9 (path-wise precomputed separator pieces, paged manifest index,
/// SHA-256/128, unified `NEED_PAGE`/`NEED_CHUNK` list).
pub const ABI_VERSION: u32 = 6;

/// Status: success.
pub const OK: i32 = 0;
/// Status: nothing found.
pub const NOT_FOUND: i32 = 1;
/// Status: unloaded manifest page(s) or chunk(s) are needed (`rt_cells_needed`).
pub const NEEDS_DATA: i32 = 2;
/// Alias of [`NEEDS_DATA`].
pub const NEEDS_CELL: i32 = NEEDS_DATA;
/// Null or closed handle, or a bad argument (slot, pointer, count).
pub const ERR_ARG: i32 = -1;
/// Metric index out of range.
pub const ERR_METRIC: i32 = -2;
/// The metric is not customised.
pub const ERR_NOT_CUSTOMIZED: i32 = -3;
/// A snap slot is empty.
pub const ERR_NO_SNAP: i32 = -4;
/// A result buffer is too small.
pub const ERR_OVERFLOW: i32 = -5;
/// Inconsistent data (corrupt topology).
pub const ERR_INVALID: i32 = -6;
/// Invalid pack, manifest, page, or chunk format / hash.
pub const ERR_FORMAT: i32 = -7;

/// `rt_route` flag: compute the cost only (no unpacking, length or polyline).
pub const ROUTE_COST_ONLY: u32 = 1;

/// Re-export of [`NEED_PAGE`] (`0`).
pub const FFI_NEED_PAGE: u32 = NEED_PAGE;
/// Re-export of [`NEED_CHUNK`] (`1`).
pub const FFI_NEED_CHUNK: u32 = NEED_CHUNK;

/// Record length (f64 values).
pub const OUT_LEN: usize = 64;
/// [`ABI_VERSION`].
pub const OUT_VERSION: usize = 0;
/// Number of profiles (metrics are these, then the length metric if the pack has it).
pub const OUT_PROFILES: usize = 1;
/// Polyline capacity, in points.
pub const OUT_POLY_CAPACITY: usize = 2;
/// Graph nodes.
pub const OUT_NODES: usize = 3;
/// Graph arcs.
pub const OUT_ARCS: usize = 4;
/// Edges (shapes).
pub const OUT_EDGES: usize = 5;
/// Snappable segments.
pub const OUT_SEGMENTS: usize = 6;
/// Bytes allocated by the router (estimate).
pub const OUT_BYTES: usize = 7;
/// Status of the last call.
pub const OUT_STATUS: usize = 8;
/// Route cost.
pub const OUT_COST: usize = 9;
/// Route length, decimetres.
pub const OUT_LENGTH_DM: usize = 10;
/// Polyline points written.
pub const OUT_POINTS: usize = 11;
/// Arcs in the graph path.
pub const OUT_PATH_ARCS: usize = 12;
/// 0 none, 1 along one edge, 2 through the graph.
pub const OUT_KIND: usize = 13;
/// CCH queries run.
pub const OUT_QUERIES: usize = 14;
/// Elimination-tree nodes visited.
pub const OUT_VISITED: usize = 15;
/// First snap slot.
pub const OUT_SNAP: usize = 16;
/// Values per snap slot.
pub const SNAP_LEN: usize = 16;
/// 1 when the slot holds a snapped point.
pub const SNAP_FOUND: usize = 0;
/// Metric it was snapped for.
pub const SNAP_METRIC: usize = 1;
/// Query point x.
pub const SNAP_QX: usize = 2;
/// Query point y.
pub const SNAP_QY: usize = 3;
/// Edge.
pub const SNAP_EDGE: usize = 4;
/// Segment: its index in its edge.
pub const SNAP_SEG: usize = 5;
/// Position on the segment.
pub const SNAP_T: usize = 6;
/// Snapped point x.
pub const SNAP_X: usize = 7;
/// Snapped point y.
pub const SNAP_Y: usize = 8;
/// Distance from the query point (frame units).
pub const SNAP_DIST: usize = 9;
/// Fraction of the edge's length from its source.
pub const SNAP_FRAC: usize = 10;
/// Source vertex of the edge.
pub const SNAP_U: usize = 11;
/// Target vertex of the edge.
pub const SNAP_V: usize = 12;
/// 1 when `rt_open` uses every array of the pack in place (no copy).
pub const OUT_ZERO_COPY: usize = 48;
/// Cell packs: first needed id after `NEEDS_DATA`, else -1.
pub const OUT_NEED_ID: usize = 49;
/// Cell packs: total number of cells.
pub const OUT_CELLS: usize = 50;
/// Cell packs: loaded cells.
pub const OUT_LOADED: usize = 51;
/// Cell packs: cells customised by the last `rt_customize` or `rt_route`.
pub const OUT_CUSTOM_CELLS: usize = 52;
/// Cell packs: total separator pieces.
pub const OUT_PIECES: usize = 53;
/// Cell packs: loaded separator pieces.
pub const OUT_LOADED_PIECES: usize = 54;
/// Cell packs: total manifest index pages (`0` when unpaged).
pub const OUT_PAGES: usize = 55;
/// Cell packs: loaded manifest index pages.
pub const OUT_LOADED_PAGES: usize = 56;
/// Cell packs: number of `(kind, id)` pairs at `rt_cells_needed` after `NEEDS_DATA`, else 0.
pub const OUT_NEED_COUNT: usize = 57;
/// Travel time of the route, deciseconds: the cost, unless the metric has
/// another one for the time ([`Pack::time_metric`]).
pub const OUT_TIME: usize = 58;
/// Alternatives found by the last `rt_alternatives`.
pub const OUT_ALTERNATIVES: usize = 59;

enum Engine {
    Mono(Owned<Router<'static>>),
    Cells(Box<CellRouter>),
}

/// A router over a pack (monolithic, or in cells) and its result record.
pub struct Handle {
    engine: Engine,
    out: Box<[f64; OUT_LEN]>,
}

/// Takes back an `rt_alloc` buffer.
///
/// # Safety
/// `ptr` and `len` come from one `rt_alloc` call, not freed.
unsafe fn take(ptr: *mut u8, len: usize) -> Box<[u64]> {
    // SAFETY: by contract, `ptr` is a `Box<[u64]>` of `words(len)` words.
    unsafe {
        Box::from_raw(core::ptr::slice_from_raw_parts_mut(
            ptr as *mut u64,
            words(len),
        ))
    }
}

static LAST_ERROR: AtomicI32 = AtomicI32::new(0);

fn words(len: usize) -> usize {
    len.div_ceil(8)
}

/// Allocates `len` bytes, 8-aligned and zeroed. Null if `len` is 0.
#[unsafe(no_mangle)]
pub extern "C" fn rt_alloc(len: usize) -> *mut u8 {
    if len == 0 {
        return core::ptr::null_mut();
    }
    let b: Box<[u64]> = alloc::vec![0u64; words(len)].into_boxed_slice();
    Box::into_raw(b) as *mut u8
}

/// Frees a buffer from [`rt_alloc`] that was not passed to an ownership-taking call.
///
/// # Safety
/// `ptr` and `len` come from one `rt_alloc` call, freed once.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_free(ptr: *mut u8, len: usize) {
    if !ptr.is_null() && len > 0 {
        // SAFETY: by contract, `ptr` is a `Box<[u64]>` of `words(len)` words.
        drop(unsafe {
            Box::from_raw(core::ptr::slice_from_raw_parts_mut(
                ptr as *mut u64,
                words(len),
            ))
        });
    }
}

/// Why the last [`rt_open`] or [`rt_cells_open`] failed (0 if it did not).
#[unsafe(no_mangle)]
pub extern "C" fn rt_error() -> i32 {
    LAST_ERROR.load(Ordering::Relaxed)
}

fn put_sizes(h: &mut Handle) {
    let o = &mut h.out;
    o[OUT_VERSION] = ABI_VERSION as f64;
    match &h.engine {
        Engine::Mono(r) => {
            let p = &r.pack;
            o[OUT_PROFILES] = p.profiles.len() as f64;
            o[OUT_POLY_CAPACITY] = r.polyline_capacity() as f64;
            o[OUT_NODES] = p.graph.node_count() as f64;
            o[OUT_ARCS] = p.graph.edge_count() as f64;
            o[OUT_EDGES] = p.edge_count() as f64;
            o[OUT_SEGMENTS] = p.snap_seg.len() as f64;
            o[OUT_BYTES] = r.bytes() as f64;
            o[OUT_ZERO_COPY] = if p.zero_copy() { 1.0 } else { 0.0 };
            o[OUT_CELLS] = 0.0;
            o[OUT_PIECES] = 0.0;
            o[OUT_PAGES] = 0.0;
        }
        Engine::Cells(r) => {
            let m = r.manifest();
            o[OUT_PROFILES] = m.profiles.len() as f64;
            o[OUT_POLY_CAPACITY] = r.polyline_capacity() as f64;
            o[OUT_NODES] = (0..m.groups())
                .map(|g| m.group_info(g, GROUP_RANKS))
                .max()
                .unwrap_or(0) as f64;
            o[OUT_EDGES] = m.sizes[SIZE_EDGES] as f64;
            o[OUT_SEGMENTS] = m.sizes[SIZE_SEGMENTS] as f64;
            o[OUT_BYTES] = r.bytes() as f64;
            o[OUT_CELLS] = m.cell_count() as f64;
            o[OUT_LOADED] = r.loaded_cells() as f64;
            o[OUT_PIECES] = m.piece_count() as f64;
            o[OUT_LOADED_PIECES] = r.loaded_pieces() as f64;
            o[OUT_PAGES] = m.pages.len() as f64;
            o[OUT_LOADED_PAGES] = r.loaded_pages() as f64;
            o[OUT_ZERO_COPY] = 0.0;
        }
    }
}

/// Opens a monolithic routing pack held in an [`rt_alloc`] buffer, taking ownership of it.
///
/// # Safety
/// `ptr` and `len` come from one `rt_alloc` call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_open(ptr: *mut u8, len: usize) -> *mut Handle {
    if ptr.is_null() || len == 0 {
        LAST_ERROR.store(ERR_ARG, Ordering::Relaxed);
        return core::ptr::null_mut();
    }
    // SAFETY: by contract.
    let buf = unsafe { take(ptr, len) };
    match Owned::new(buf, len, |b| Pack::from_bytes(b).map(Router::new)) {
        Ok(router) => open_handle(Engine::Mono(router)),
        Err(_) => {
            LAST_ERROR.store(ERR_FORMAT, Ordering::Relaxed);
            core::ptr::null_mut()
        }
    }
}

/// Opens a monolithic routing pack in place from static mapped bytes (native tools).
pub fn rt_open_static(bytes: &'static [u8]) -> *mut Handle {
    match Owned::borrowed(bytes, |b| Pack::from_bytes(b).map(Router::new_lazy)) {
        Ok(router) => open_handle(Engine::Mono(router)),
        Err(_) => {
            LAST_ERROR.store(ERR_FORMAT, Ordering::Relaxed);
            core::ptr::null_mut()
        }
    }
}

fn open_handle(engine: Engine) -> *mut Handle {
    let mut out = Box::new([0.0; OUT_LEN]);
    out[OUT_NEED_ID] = -1.0;
    let mut h = Box::new(Handle { engine, out });
    put_sizes(&mut h);
    LAST_ERROR.store(OK, Ordering::Relaxed);
    Box::into_raw(h)
}

/// Opens a cell pack's root manifest held in an [`rt_alloc`] buffer,
/// taking ownership of it.
///
/// # Safety
/// As [`rt_open`].
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_open(ptr: *mut u8, len: usize) -> *mut Handle {
    if ptr.is_null() || len == 0 {
        LAST_ERROR.store(ERR_ARG, Ordering::Relaxed);
        return core::ptr::null_mut();
    }
    // SAFETY: by contract.
    let buf = unsafe { take(ptr, len) };
    match CellRouter::new(buf, len) {
        Ok(r) => open_handle(Engine::Cells(Box::new(r))),
        Err(_) => {
            LAST_ERROR.store(ERR_FORMAT, Ordering::Relaxed);
            core::ptr::null_mut()
        }
    }
}

fn cells(h: &mut Handle) -> Option<&mut CellRouter> {
    match &mut h.engine {
        Engine::Cells(r) => Some(r),
        Engine::Mono(_) => None,
    }
}

/// Loads manifest index page `page` (`OSMRCPAG`) from an [`rt_alloc`] buffer,
/// taking ownership of it. When `verified != 0`, skips Rust `SHA-256/128`.
///
/// # Safety
/// `h` is null or an open handle; `ptr` and `len` come from one `rt_alloc` call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_load_page(
    h: *mut Handle,
    page: u32,
    ptr: *mut u8,
    len: usize,
    verified: u32,
) -> i32 {
    if ptr.is_null() || len == 0 {
        // SAFETY: by contract.
        return match unsafe { handle(h) } {
            Some(h) => status(h, ERR_ARG),
            None => ERR_ARG,
        };
    }
    // SAFETY: by contract.
    let buf = unsafe { take(ptr, len) };
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    let s = match cells(h) {
        None => ERR_ARG,
        Some(r) => {
            if len.div_ceil(8) > buf.len() {
                ERR_FORMAT
            } else {
                // SAFETY: `len <= 8 * buf.len()`.
                let bytes = unsafe { core::slice::from_raw_parts(buf.as_ptr() as *const u8, len) };
                match r.load_page(page as usize, bytes, verified != 0) {
                    Ok(()) => OK,
                    Err(Error::Invalid("no such page")) => ERR_ARG,
                    Err(_) => ERR_FORMAT,
                }
            }
        }
    };
    put_sizes(h);
    status(h, s)
}

/// Loads chunk `chunk` of a cell pack from an [`rt_alloc`] buffer, taking
/// ownership of it. When `verified != 0`, skips Rust `SHA-256/128`.
///
/// # Safety
/// `h` is null or an open handle; `ptr` and `len` come from one `rt_alloc` call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_load(
    h: *mut Handle,
    chunk: u32,
    ptr: *mut u8,
    len: usize,
    verified: u32,
) -> i32 {
    if ptr.is_null() || len == 0 {
        // SAFETY: by contract.
        return match unsafe { handle(h) } {
            Some(h) => status(h, ERR_ARG),
            None => ERR_ARG,
        };
    }
    // SAFETY: by contract.
    let buf = unsafe { take(ptr, len) };
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    let s = match cells(h) {
        None => ERR_ARG,
        Some(r) => match r.load(chunk as usize, buf, len, verified != 0) {
            Ok(()) => OK,
            Err(Error::Invalid(
                "no such chunk" | "load the part's geometry first" | "cell page not loaded",
            )) => ERR_ARG,
            Err(_) => ERR_FORMAT,
        },
    };
    put_sizes(h);
    status(h, s)
}

/// Unloads chunk `chunk`.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_unload(h: *mut Handle, chunk: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    let s = match cells(h) {
        Some(r) => {
            if r.unload(chunk as usize).is_ok() {
                OK
            } else {
                ERR_ARG
            }
        }
        None => ERR_ARG,
    };
    put_sizes(h);
    status(h, s)
}

/// Interleaved `[kind, id, ...]` needed items from the last `NEEDS_DATA` return
/// (`2 * out[OUT_NEED_COUNT]` u32 values; `0 = page`, `1 = chunk`).
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_needed(h: *mut Handle) -> *const u32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return core::ptr::null();
    };
    match cells(h) {
        Some(r) => r.needed_flat().as_ptr(),
        None => core::ptr::null(),
    }
}

/// Releases a handle and its buffers. Null is ignored.
///
/// # Safety
/// `h` comes from `rt_open` / `rt_cells_open` and is closed once.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_close(h: *mut Handle) {
    if h.is_null() {
        return;
    }
    // SAFETY: by contract.
    drop(unsafe { Box::from_raw(h) });
}

/// # Safety
/// `h` is null or comes from `rt_open` / `rt_cells_open` and is not closed.
unsafe fn handle<'h>(h: *mut Handle) -> Option<&'h mut Handle> {
    // SAFETY: by contract.
    unsafe { h.as_mut() }
}

/// The result record (`OUT_LEN` f64 values), null for a null handle.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_out(h: *mut Handle) -> *mut f64 {
    // SAFETY: by contract.
    match unsafe { handle(h) } {
        Some(h) => h.out.as_mut_ptr(),
        None => core::ptr::null_mut(),
    }
}

/// The polyline arena (`out[OUT_POLY_CAPACITY]` points, `x, y` as `f32`).
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_polyline(h: *mut Handle) -> *const f32 {
    // SAFETY: by contract.
    match unsafe { handle(h) } {
        Some(h) => match &h.engine {
            Engine::Mono(r) => r.polyline().as_ptr(),
            Engine::Cells(r) => r.polyline().as_ptr(),
        },
        None => core::ptr::null(),
    }
}

fn status(h: &mut Handle, s: i32) -> i32 {
    h.out[OUT_STATUS] = s as f64;
    s
}

fn customize_status(r: Result<(), Error>) -> i32 {
    match r {
        Ok(()) => OK,
        Err(Error::Invalid("metric index")) => ERR_METRIC,
        Err(Error::Invalid(
            "metric length differs from edge count" | "weights: not one per arc",
        )) => ERR_ARG,
        Err(_) => ERR_INVALID,
    }
}

/// Customises metric `metric`.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_customize(h: *mut Handle, metric: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    let s = match &mut h.engine {
        Engine::Mono(r) => customize_status(r.customize(metric as usize)),
        Engine::Cells(r) => match r.customize(metric as usize) {
            Ok(()) => OK,
            Err(e) => cell_error(e),
        },
    };
    if let Engine::Cells(r) = &h.engine {
        h.out[OUT_CUSTOM_CELLS] = r.last_customized_cells as f64;
    }
    put_sizes(h);
    status(h, s)
}

/// Customises metric slot `metric` with `count` caller weights at `weights` (monolithic only).
///
/// # Safety
/// `h` is null or an open handle; `weights` points to `count` readable, 4-aligned `u32`s.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_customize_weights(
    h: *mut Handle,
    metric: u32,
    weights: *const u32,
    count: usize,
) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    if weights.is_null()
        || !weights.is_aligned()
        || count > (isize::MAX as usize) / core::mem::size_of::<u32>()
    {
        return status(h, ERR_ARG);
    }
    // SAFETY: by contract.
    let w = unsafe { core::slice::from_raw_parts(weights, count) };
    let s = match &mut h.engine {
        Engine::Mono(r) => customize_status(r.customize_with(metric as usize, w)),
        Engine::Cells(_) => ERR_ARG,
    };
    status(h, s)
}

fn cell_error(e: CellError) -> i32 {
    match e {
        CellError::Route(e) => route_error(e),
        CellError::Need => NEEDS_DATA,
    }
}

fn route_error(e: RouteError) -> i32 {
    match e {
        RouteError::BadMetric => ERR_METRIC,
        RouteError::NotCustomized => ERR_NOT_CUSTOMIZED,
        RouteError::NoSnap => ERR_NO_SNAP,
        RouteError::Overflow => ERR_OVERFLOW,
        RouteError::Inconsistent => ERR_INVALID,
    }
}

fn put_needed(h: &mut Handle) {
    if let Engine::Cells(r) = &h.engine {
        let flat = r.needed_flat();
        let n = flat.len() / 2;
        h.out[OUT_NEED_COUNT] = n as f64;
        h.out[OUT_NEED_ID] = if n > 0 { flat[1] as f64 } else { -1.0 };
    }
}

/// Snaps `(x, y)` (frame coordinates) for `metric` into `slot` (0 or 1).
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_snap(
    h: *mut Handle,
    slot: u32,
    metric: u32,
    x: f64,
    y: f64,
    max_dist: f64,
) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    if slot > 1 {
        return status(h, ERR_ARG);
    }
    let base = OUT_SNAP + SNAP_LEN * slot as usize;
    h.out[OUT_NEED_ID] = -1.0;
    h.out[OUT_NEED_COUNT] = 0.0;
    let r: Result<Option<[f64; 13]>, i32> = match &mut h.engine {
        Engine::Mono(r) => match r.snap(slot as usize, metric as usize, x, y, max_dist) {
            Ok(true) => {
                let e = r.endpoints[slot as usize].unwrap_or_default();
                let [u, v] = r.pack.edge_ends[e.snap.edge as usize];
                let seg = e.snap.seg - r.pack.shape_first.get(e.snap.edge as usize);
                Ok(Some([
                    1.0,
                    e.qx,
                    e.qy,
                    e.metric as f64,
                    e.snap.edge as f64,
                    seg as f64,
                    e.snap.t,
                    e.snap.x,
                    e.snap.y,
                    e.snap.d2,
                    e.frac,
                    u as f64,
                    v as f64,
                ]))
            }
            Ok(false) => Ok(None),
            Err(e) => Err(route_error(e)),
        },
        Engine::Cells(r) => match r.snap(slot as usize, metric as usize, x, y, max_dist) {
            Ok(SnapResult::Found) => {
                let e = r.endpoints[slot as usize].unwrap_or_default();
                let (edge, seg, u, v) = r.endpoint_ids(&e);
                Ok(Some([
                    1.0,
                    e.qx,
                    e.qy,
                    e.metric as f64,
                    edge as f64,
                    seg as f64,
                    e.snap.t,
                    e.snap.x,
                    e.snap.y,
                    e.snap.d2,
                    e.frac,
                    u as f64,
                    v as f64,
                ]))
            }
            Ok(SnapResult::None) => Ok(None),
            Ok(SnapResult::Need) => Err(NEEDS_DATA),
            Err(e) => Err(cell_error(e)),
        },
    };
    let s = if let Err(ERR_METRIC) = r {
        ERR_METRIC
    } else {
        let rec = &mut h.out[base..base + SNAP_LEN];
        rec.fill(0.0);
        match r {
            Ok(Some(v)) => {
                rec[SNAP_FOUND] = v[0];
                rec[SNAP_QX] = v[1];
                rec[SNAP_QY] = v[2];
                rec[SNAP_METRIC] = v[3];
                rec[SNAP_EDGE] = v[4];
                rec[SNAP_SEG] = v[5];
                rec[SNAP_T] = v[6];
                rec[SNAP_X] = v[7];
                rec[SNAP_Y] = v[8];
                rec[SNAP_DIST] = v[9].sqrt();
                rec[SNAP_FRAC] = v[10];
                rec[SNAP_U] = v[11];
                rec[SNAP_V] = v[12];
                OK
            }
            Ok(None) => {
                rec[SNAP_METRIC] = metric as f64;
                rec[SNAP_QX] = x;
                rec[SNAP_QY] = y;
                NOT_FOUND
            }
            Err(e) => {
                rec[SNAP_METRIC] = metric as f64;
                rec[SNAP_QX] = x;
                rec[SNAP_QY] = y;
                e
            }
        }
    };
    if s == NEEDS_DATA {
        put_needed(h);
    }
    put_sizes(h);
    status(h, s)
}

/// Routes from slot 0 to slot 1 with `metric`.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_route(h: *mut Handle, metric: u32, flags: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    let with_path = flags & ROUTE_COST_ONLY == 0;
    h.out[OUT_NEED_ID] = -1.0;
    h.out[OUT_NEED_COUNT] = 0.0;
    let res: Result<Route, i32> = match &mut h.engine {
        Engine::Mono(r) => r.route(metric as usize, with_path).map_err(route_error),
        Engine::Cells(r) => r.route(metric as usize, with_path).map_err(cell_error),
    };
    if let Engine::Cells(r) = &h.engine {
        h.out[OUT_CUSTOM_CELLS] = r.last_customized_cells as f64;
    }
    put_route(h, res)
}

/// Looks for at most `max` alternatives to the route from slot 0 to slot 1 with `metric`.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_alternatives(h: *mut Handle, metric: u32, max: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    h.out[OUT_NEED_ID] = -1.0;
    h.out[OUT_NEED_COUNT] = 0.0;
    let (k, max) = (metric as usize, max as usize);
    let found = match &mut h.engine {
        Engine::Mono(r) => r.alternatives(k, max).map_err(route_error),
        Engine::Cells(r) => r.alternatives(k, max).map_err(cell_error),
    };
    if let Engine::Cells(r) = &h.engine {
        h.out[OUT_CUSTOM_CELLS] = r.last_customized_cells as f64;
    }
    h.out[OUT_ALTERNATIVES] = found.unwrap_or(0) as f64;
    let s = match found {
        Ok(0) => NOT_FOUND,
        Ok(_) => OK,
        Err(e) => e,
    };
    if s == NEEDS_DATA {
        put_needed(h);
    }
    put_sizes(h);
    status(h, s)
}

/// Puts alternative `i` of the last [`rt_alternatives`] in the record and the polyline.
/// `NOT_FOUND` if there is no such one.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_alternative(h: *mut Handle, i: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    h.out[OUT_NEED_ID] = -1.0;
    h.out[OUT_NEED_COUNT] = 0.0;
    let res = match &mut h.engine {
        Engine::Mono(r) => r.alternative(i as usize).map_err(route_error),
        Engine::Cells(r) => r.alternative(i as usize).map_err(cell_error),
    };
    put_route(h, res)
}

/// The result of a route in the record.
fn put_route(h: &mut Handle, res: Result<Route, i32>) -> i32 {
    let s = match res {
        Ok(r) => {
            h.out[OUT_COST] = r.cost as f64;
            h.out[OUT_LENGTH_DM] = r.length_dm as f64;
            h.out[OUT_TIME] = r.time as f64;
            h.out[OUT_POINTS] = r.points as f64;
            h.out[OUT_PATH_ARCS] = r.arcs as f64;
            h.out[OUT_KIND] = match r.kind {
                Kind::None => 0.0,
                Kind::Direct => 1.0,
                Kind::Graph => 2.0,
            };
            h.out[OUT_QUERIES] = r.queries as f64;
            h.out[OUT_VISITED] = r.visited as f64;
            if r.kind == Kind::None { NOT_FOUND } else { OK }
        }
        Err(e) => {
            h.out[OUT_COST] = 0.0;
            h.out[OUT_LENGTH_DM] = 0.0;
            h.out[OUT_TIME] = 0.0;
            h.out[OUT_POINTS] = 0.0;
            h.out[OUT_PATH_ARCS] = 0.0;
            h.out[OUT_KIND] = 0.0;
            h.out[OUT_QUERIES] = 0.0;
            h.out[OUT_VISITED] = 0.0;
            if e == NEEDS_DATA {
                put_needed(h);
            }
            e
        }
    };
    put_sizes(h);
    status(h, s)
}
