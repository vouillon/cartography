//! The export table of the routing runtime (PLAN.md §7: a hand-written
//! C-style interface, pointers and lengths into the module's linear memory,
//! no `wasm-bindgen`). The same functions are the native API of the tests and
//! of the `cch route` reference tool, so the browser and the native runs
//! execute the same code.
//!
//! # Calls
//!
//! | function | grows memory | returns |
//! | :-- | :-- | :-- |
//! | `rt_alloc(len) -> ptr` | yes | an 8-aligned buffer of `len` bytes, null if `len` is 0 |
//! | `rt_free(ptr, len)` | no | frees a buffer not given to `rt_open` |
//! | `rt_open(ptr, len) -> handle` | yes | a router over the routing pack in the buffer, which it now owns; null on error, see `rt_error` |
//! | `rt_error() -> code` | no | why the last `rt_open` failed (0: it did not) |
//! | `rt_close(handle)` | no | frees the router and its buffer |
//! | `rt_out(handle) -> *f64` | no | the result record (below); fixed address |
//! | `rt_polyline(handle) -> *f32` | no | the polyline arena, `OUT_POLY_CAPACITY` points of `x, y`; fixed address on a monolithic handle; on a cell handle it moves when `rt_route` grows it (`OUT_POLY_CAPACITY` changes) |
//! | `rt_customize(handle, metric) -> status` | no | customises a metric with the pack's weights |
//! | `rt_customize_weights(handle, metric, ptr, count) -> status` | no | same with caller weights (`u32` per arc, e.g. in an `rt_alloc` buffer) |
//! | `rt_snap(handle, slot, metric, x, y, max_dist) -> status` | cells only | snaps a point (frame coordinates) into slot 0 (origin) or 1 (destination); on a cell handle it builds the snapping tree of a geometry chunk the first time a snap reaches it |
//! | `rt_route(handle, metric, flags) -> status` | cells only | routes from slot 0 to slot 1, writes the record and the polyline; flag `ROUTE_COST_ONLY` skips the unpacking (cost, kind and query counts only); on a cell handle the unpacking buffers and the polyline arena grow to fit the route (doubling), which may move the arena |
//! | `rt_cells_open(ptr, len) -> handle` | yes | a router over a cell pack ([`crate::cells`]): the manifest in an `rt_alloc` buffer, which it now owns; nothing loaded yet |
//! | `rt_cells_load(handle, chunk, ptr, len) -> status` | yes | loads a chunk (numbered as in the manifest: a geometry chunk, a group's skeleton T or cell, or a metric's defaults) from an `rt_alloc` buffer, which it now owns (freed at once if invalid: `ERR_FORMAT`; `ERR_ARG` when what it needs is not loaded: its geometry chunks, its group's T); the polyline arena may move |
//! | `rt_cells_unload(handle, chunk) -> status` | no | unloads a chunk (a T: its group's cells and defaults too; a geometry chunk: the parts using it) |
//! | `rt_cells_customize(handle, metric, step) -> status` | yes | `rt_customize` in two steps, to time them: 1 the loaded cells that need it, 2 T |
//! | `rt_cells_hybrid(handle, on) -> status` | no | hybrid mode (default contributions of unloaded cells, if the pack has them) or strict |
//! | `rt_cells_incremental(handle, on) -> status` | no | customise T incrementally (1, default) or in full every time (0: the reference, for timing) |
//! | `rt_cells_needed(handle) -> *u32` | no | the cells the last `rt_route` needs (`out[OUT_NEED_COUNT]` of them, the first in `out[OUT_NEED_CELL]`); fixed address |
//!
//! On a cell handle, `rt_customize` customises the loaded cells that need it
//! and T, and may allocate the first time a metric is customised on a part
//! (16 bytes per arc); `rt_snap` returns `NEEDS_CELL` with the cell (index
//! over all groups) in `out[OUT_NEED_CELL]` when an unloaded cell of the
//! metric's group may hold a nearer road;
//! `rt_route` returns `NEEDS_CELL` when unpacking crosses unloaded cells
//! (hybrid mode only: in strict mode a route never leaves the loaded
//! parts), all of them listed at `rt_cells_needed`. `rt_customize_weights` is not available (`ERR_ARG`).
//!
//! Metrics are numbered as the pack's profiles, then the length metric
//! (decimetres over the arcs of its profile group, ignoring the other
//! restrictions: for tests).
//!
//! # Memory protocol
//!
//! Monolithic packs: only `rt_alloc` and `rt_open` allocate, hence only they can grow the wasm
//! memory and detach typed-array views on it. `rt_open` allocates everything
//! the other calls need, sized from the pack: the customised metrics (one per
//! metric), the query and unpacking scratch (bounded stacks, see
//! [`crate::query`]), the snapping tree and stack, the path buffer (one entry
//! per arc) and the polyline arena (all shape points plus twice the longest
//! edge plus 4: a shortest path uses each edge at most once in its middle,
//! and partly the edges of its endpoints). A path that would not fit returns
//! `ERR_OVERFLOW` instead of growing anything. So a caller creates its views
//! (of the record, of the polyline) after `rt_open` and keeps them until
//! `rt_close`; checking that `memory.buffer` is still the same object after a
//! call is cheap and catches a violation.
//!
//! Cell packs: `rt_alloc`, `rt_cells_open`, `rt_cells_load`,
//! `rt_customize`, `rt_snap` (a geometry chunk's snapping tree, built when a
//! snap first reaches the chunk) and `rt_route` (the unpacking buffers and
//! the polyline arena, grown to fit the route: they were sized to every
//! loaded chunk at each load before, ABI 2) may allocate; `rt_cells_unload`
//! does not. A caller re-creates its views after those calls if
//! `memory.buffer` changed, and asks `rt_polyline` again when
//! `out[OUT_POLY_CAPACITY]` changed (only `rt_route` changes it).
//!
//! # Status codes
//!
//! `0` success, `1` nothing found (no open road within `max_dist`, or no
//! route), negative: errors (`ERR_*`). No call panics on any input that
//! passed `rt_open`'s validation; every handle, slot and metric is checked.
//!
//! # The result record (`f64` values, all integers exact)
//!
//! `OUT_*` indices: sizes after `rt_open` (and whether the pack is used in
//! place, `OUT_ZERO_COPY`); status of the last call; the last
//! route (cost in the metric's unit, deciseconds for travel times; length in
//! decimetres; points written to the polyline; arcs; kind 0 none, 1 along one
//! edge, 2 through the graph; queries and tree nodes visited); and per snap
//! slot (`OUT_SNAP + SNAP_LEN * slot + SNAP_*`): found, metric, query point,
//! edge, segment, position on the segment, snapped point, distance, fraction
//! of the edge from its source, source and target vertices.
//!
//! This module is the only place where the crate needs `std`'s allocator and
//! panic handler (a cdylib needs both); on wasm32, `std` provides them
//! without touching any host API.

use crate::Error;
use crate::cellrt::{CellError, CellRouter, Owned, SnapResult};
use crate::pack::Pack;
use crate::route::{Kind, Route, RouteError, Router};
use alloc::boxed::Box;
use core::sync::atomic::{AtomicI32, Ordering};

/// Version of this interface, in `out[OUT_VERSION]`. 3 (cell pack format 6):
/// on a cell handle `rt_snap` and `rt_route` may allocate and `rt_route` may
/// move the polyline arena; `SNAP_SEG` is the segment's index in its edge.
pub const ABI_VERSION: u32 = 3;

/// Status: success.
pub const OK: i32 = 0;
/// Status: nothing found.
pub const NOT_FOUND: i32 = 1;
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
/// Inconsistent data (customisation of a corrupt topology).
pub const ERR_INVALID: i32 = -6;
/// `rt_open`: not a valid routing pack.
pub const ERR_FORMAT: i32 = -7;

/// Status: an unloaded cell is needed (`out[OUT_NEED_CELL]`).
pub const NEEDS_CELL: i32 = 2;
/// Status: the skeleton of a cell pack is not loaded.
pub const ERR_NO_SKELETON: i32 = -8;

/// `rt_route` flag: compute the cost only (no unpacking, length or polyline).
pub const ROUTE_COST_ONLY: u32 = 1;

/// Record length (f64 values).
pub const OUT_LEN: usize = 64;
/// [`ABI_VERSION`].
pub const OUT_VERSION: usize = 0;
/// Number of profiles (metrics are these, then the length metric).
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
/// Bytes allocated by `rt_open` beyond the pack (estimate).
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
/// Segment: its index in its edge (ABI 3; the index of its first point in
/// the monolithic pack's `shape_xy` in ABI 2).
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
/// Cell packs: the cell a call needs (after `NEEDS_CELL`), else -1.
pub const OUT_NEED_CELL: usize = 49;
/// Cell packs: number of cells.
pub const OUT_CELLS: usize = 50;
/// Cell packs: loaded cells.
pub const OUT_LOADED: usize = 51;
/// Cell packs: cells customised by the last `rt_customize`.
pub const OUT_CUSTOM_CELLS: usize = 52;
/// Cell packs: 1 in hybrid mode.
pub const OUT_HYBRID: usize = 53;
/// Cell packs: the groups whose skeleton is loaded (bit set).
pub const OUT_SKELETON: usize = 54;
/// Cell packs: T vertices recomputed by the last customisation of T.
pub const OUT_T_VERTICES: usize = 55;
/// Cell packs: how the last customisation of T ran: 0 in full, 1 decreases
/// propagated, 2 vertices recomputed, 3 either switched to the full pass part
/// way.
pub const OUT_T_MODE: usize = 56;
/// Cell packs: the number of cells the last `rt_route` needs (after
/// `NEEDS_CELL`; the list at `rt_cells_needed`), else 0.
pub const OUT_NEED_COUNT: usize = 57;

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
/// Grows the wasm memory when needed.
#[unsafe(no_mangle)]
pub extern "C" fn rt_alloc(len: usize) -> *mut u8 {
    if len == 0 {
        return core::ptr::null_mut();
    }
    let b: Box<[u64]> = alloc::vec![0u64; words(len)].into_boxed_slice();
    Box::into_raw(b) as *mut u8
}

/// Frees a buffer from [`rt_alloc`] that was not passed to [`rt_open`].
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

/// Why the last [`rt_open`] failed (0 if it did not).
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
        }
        Engine::Cells(r) => {
            let m = r.manifest();
            o[OUT_PROFILES] = m.profiles.len() as f64;
            o[OUT_POLY_CAPACITY] = r.polyline_capacity() as f64;
            o[OUT_NODES] = (0..m.groups())
                .map(|g| m.group_info(g, crate::cells::GROUP_RANKS))
                .max()
                .unwrap_or(0) as f64;
            o[OUT_EDGES] = m.sizes[crate::cells::SIZE_EDGES] as f64;
            o[OUT_SEGMENTS] = m.sizes[crate::cells::SIZE_SEGMENTS] as f64;
            o[OUT_BYTES] = r.bytes() as f64;
            o[OUT_CELLS] = m.cells() as f64;
            o[OUT_LOADED] = r.loaded_cells() as f64;
            o[OUT_HYBRID] = if r.hybrid() { 1.0 } else { 0.0 };
            o[OUT_SKELETON] = (0..m.groups())
                .filter(|&g| r.skeleton_loaded(g))
                .fold(0u32, |a, g| a | 1 << g) as f64;
            o[OUT_ZERO_COPY] = 0.0;
        }
    }
}

/// Opens a routing pack held in an [`rt_alloc`] buffer, taking ownership of
/// it (freed by [`rt_close`], or now if the pack is invalid). Allocates
/// everything later calls need. Null on error ([`rt_error`] says why).
///
/// # Safety
/// `ptr` and `len` come from one `rt_alloc` call; the caller does not use or
/// free the buffer afterwards (it may still read it).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_open(ptr: *mut u8, len: usize) -> *mut Handle {
    if ptr.is_null() || len == 0 {
        LAST_ERROR.store(ERR_ARG, Ordering::Relaxed);
        return core::ptr::null_mut();
    }
    // SAFETY: by contract; the buffer is owned by the router from now on
    // (freed with it, or now if the pack is invalid).
    let buf = unsafe { take(ptr, len) };
    match Owned::new(buf, len, |b| Pack::from_bytes(b).map(Router::new)) {
        Ok(router) => open_handle(Engine::Mono(router)),
        Err(_) => {
            LAST_ERROR.store(ERR_FORMAT, Ordering::Relaxed);
            core::ptr::null_mut()
        }
    }
}

/// Opens a routing pack in place, without copying it: for the native tools,
/// whose pack is a file mapped for the whole run (a country's pack is several
/// gigabytes: France's copy alone left no room under 8 GB). The same router
/// as [`rt_open`] otherwise, except that each metric's arrays are allocated
/// at its first customisation ([`Router::new_lazy`]): the tools customise only
/// the metrics they use. Null on error ([`rt_error`]).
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
    out[OUT_NEED_CELL] = -1.0;
    let mut h = Box::new(Handle { engine, out });
    put_sizes(&mut h);
    LAST_ERROR.store(OK, Ordering::Relaxed);
    Box::into_raw(h)
}

/// Opens a cell pack's manifest held in an [`rt_alloc`] buffer, taking
/// ownership of it. Nothing is loaded yet. Null on error ([`rt_error`]).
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

/// Loads chunk `chunk` of a cell pack from an [`rt_alloc`] buffer, taking
/// ownership of it in every case.
///
/// # Safety
/// `h` is null or an open handle; `ptr` and `len` as for [`rt_open`].
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_load(
    h: *mut Handle,
    chunk: u32,
    ptr: *mut u8,
    len: usize,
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
        Some(r) => match r.load(chunk as usize, buf, len) {
            Ok(()) => OK,
            Err(Error::Invalid(
                "no such chunk" | "load the skeleton first" | "load the part's geometry first",
            )) => ERR_ARG,
            Err(_) => ERR_FORMAT,
        },
    };
    put_sizes(h);
    status(h, s)
}

/// Unloads chunk `chunk` (a T: its whole group; a geometry chunk: the parts
/// using it).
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

/// One step of the customisation of a cell pack: 1 the cells, 2 T.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_customize(h: *mut Handle, metric: u32, step: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    let s = match cells(h) {
        Some(r) => {
            let res = match step {
                1 => r.customize_cells(metric as usize),
                2 => r.customize_skeleton(metric as usize),
                _ => Err(CellError::Route(RouteError::BadMetric)),
            };
            let (n, tv, tm) = (r.last_customized_cells, r.last_t_vertices, r.last_t_mode);
            h.out[OUT_CUSTOM_CELLS] = n as f64;
            h.out[OUT_T_VERTICES] = tv as f64;
            h.out[OUT_T_MODE] = tm as f64;
            match res {
                Ok(()) => OK,
                Err(e) => cell_error(e),
            }
        }
        None => ERR_ARG,
    };
    put_sizes(h);
    status(h, s)
}

/// Hybrid (`on` = 1) or strict (0) mode.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_hybrid(h: *mut Handle, on: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    let s = match cells(h) {
        Some(r) => {
            if r.set_hybrid(on == 1).is_ok() {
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

/// Incremental (`on` = 1, the default) or full customisation of T.
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_cells_incremental(h: *mut Handle, on: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    let s = match cells(h) {
        Some(r) => {
            r.incremental = on == 1;
            OK
        }
        None => ERR_ARG,
    };
    status(h, s)
}

/// The cells the last [`rt_route`] needs (`out[OUT_NEED_COUNT]` of them):
/// a fixed address (allocated at open, one entry per cell); null for a
/// monolithic or null handle.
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
        Some(r) => r.needed_cells().as_ptr(),
        None => core::ptr::null(),
    }
}

/// Releases a handle and its pack buffer. Null is ignored.
///
/// # Safety
/// `h` comes from `rt_open` and is closed once.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_close(h: *mut Handle) {
    if h.is_null() {
        return;
    }
    // SAFETY: by contract; the router owns its buffers and frees them.
    drop(unsafe { Box::from_raw(h) });
}

/// The handle behind a pointer, if not null.
///
/// # Safety
/// `h` is null or comes from `rt_open` and is not closed.
unsafe fn handle<'h>(h: *mut Handle) -> Option<&'h mut Handle> {
    // SAFETY: by contract.
    unsafe { h.as_mut() }
}

/// The result record ([`OUT_LEN`] values), null for a null handle.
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

/// The polyline arena (`out[OUT_POLY_CAPACITY]` points, `x, y` as `f32`),
/// null for a null handle.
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
        Err(Error::Invalid("metric length differs from edge count")) => ERR_ARG,
        Err(_) => ERR_INVALID,
    }
}

/// Customises metric `metric` with the pack's weights.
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
        h.out[OUT_T_VERTICES] = r.last_t_vertices as f64;
        h.out[OUT_T_MODE] = r.last_t_mode as f64;
    }
    put_sizes(h);
    status(h, s)
}

/// Customises metric slot `metric` with `count` caller weights at `weights`.
///
/// # Safety
/// `h` is null or an open handle; `weights` points to `count` readable,
/// 4-aligned `u32`s.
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
    if weights.is_null() || !weights.is_aligned() {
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
        CellError::NoSkeleton => ERR_NO_SKELETON,
        CellError::NeedCell(_) => NEEDS_CELL,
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

/// Snaps `(x, y)` (frame coordinates) for `metric` into `slot` (0: origin,
/// 1: destination), within `max_dist` (frame units; infinity for no limit).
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
    h.out[OUT_NEED_CELL] = -1.0;
    // (found, query x, y, metric, edge, segment, t, x, y, d2, frac, u, v)
    let r: Result<Option<[f64; 13]>, i32> = match &mut h.engine {
        Engine::Mono(r) => match r.snap(slot as usize, metric as usize, x, y, max_dist) {
            Ok(true) => {
                let e = r.endpoints[slot as usize].unwrap_or_default();
                let [u, v] = r.pack.edge_ends[e.snap.edge as usize];
                // The segment's index in its edge (ABI 3; its first point's
                // index in the pack before): the cell pack has no global
                // point numbering.
                let seg = e.snap.seg - r.pack.shape_first[e.snap.edge as usize];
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
            Ok(SnapResult::NeedCell(c)) => {
                h.out[OUT_NEED_CELL] = c as f64;
                Err(NEEDS_CELL)
            }
            Err(e) => Err(cell_error(e)),
        },
    };
    let rec = &mut h.out[base..base + SNAP_LEN];
    rec.fill(0.0);
    let s = match r {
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
    };
    if matches!(h.engine, Engine::Cells(_)) {
        // A snapping tree may have been built.
        put_sizes(h);
    }
    status(h, s)
}

/// Routes from slot 0 to slot 1 with `metric`; writes the route fields of the
/// record and the polyline (unless `flags` has [`ROUTE_COST_ONLY`]).
///
/// # Safety
/// `h` is null or an open handle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_route(h: *mut Handle, metric: u32, flags: u32) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else {
        return ERR_ARG;
    };
    for i in OUT_COST..=OUT_VISITED {
        h.out[i] = 0.0;
    }
    h.out[OUT_NEED_CELL] = -1.0;
    h.out[OUT_NEED_COUNT] = 0.0;
    let with_path = flags & ROUTE_COST_ONLY == 0;
    let res: Result<Route, i32> = match &mut h.engine {
        Engine::Mono(r) => r.route(metric as usize, with_path).map_err(route_error),
        Engine::Cells(r) => r.route(metric as usize, with_path).map_err(|e| {
            if let CellError::NeedCell(c) = e {
                h.out[OUT_NEED_CELL] = c as f64;
                h.out[OUT_NEED_COUNT] = r.needed_cells().len() as f64;
            }
            cell_error(e)
        }),
    };
    let s = match res {
        Ok(r) => {
            let o = &mut h.out;
            o[OUT_COST] = r.cost as f64;
            o[OUT_LENGTH_DM] = r.length_dm as f64;
            o[OUT_POINTS] = r.points as f64;
            o[OUT_PATH_ARCS] = r.arcs as f64;
            o[OUT_KIND] = match r.kind {
                Kind::None => 0.0,
                Kind::Direct => 1.0,
                Kind::Graph => 2.0,
            };
            o[OUT_QUERIES] = r.queries as f64;
            o[OUT_VISITED] = r.visited as f64;
            if r.kind == Kind::None { NOT_FOUND } else { OK }
        }
        Err(e) => e,
    };
    if matches!(h.engine, Engine::Cells(_)) {
        // The polyline may have grown (and moved).
        put_sizes(h);
    }
    status(h, s)
}
