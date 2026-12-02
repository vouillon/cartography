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
//! | `rt_polyline(handle) -> *f32` | no | the polyline arena, `OUT_POLY_CAPACITY` points of `x, y`; fixed address |
//! | `rt_customize(handle, metric) -> status` | no | customises a metric with the pack's weights |
//! | `rt_customize_weights(handle, metric, ptr, count) -> status` | no | same with caller weights (`u32` per arc, e.g. in an `rt_alloc` buffer) |
//! | `rt_snap(handle, slot, metric, x, y, max_dist) -> status` | no | snaps a point (frame coordinates) into slot 0 (origin) or 1 (destination) |
//! | `rt_route(handle, metric, flags) -> status` | no | routes from slot 0 to slot 1, writes the record and the polyline; flag `ROUTE_COST_ONLY` skips the unpacking (cost, kind and query counts only) |
//!
//! Metrics are numbered as the pack's profiles, then the length metric
//! (decimetres over every arc, ignoring profile restrictions: for tests).
//!
//! # Memory protocol
//!
//! Only `rt_alloc` and `rt_open` allocate, hence only they can grow the wasm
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
use crate::pack::Pack;
use crate::route::{Kind, RouteError, Router};
use alloc::boxed::Box;
use core::sync::atomic::{AtomicI32, Ordering};

/// Version of this interface, in `out[OUT_VERSION]`.
pub const ABI_VERSION: u32 = 1;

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
/// Segment (its first point).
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

/// A router over a pack in an owned buffer, and its result record.
pub struct Handle {
    // Declared before `buffer`: dropped first, as it borrows from it.
    router: Router<'static>,
    out: Box<[f64; OUT_LEN]>,
    buffer: *mut u64,
    words: usize,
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
        drop(unsafe { Box::from_raw(core::ptr::slice_from_raw_parts_mut(ptr as *mut u64, words(len))) });
    }
}

/// Why the last [`rt_open`] failed (0 if it did not).
#[unsafe(no_mangle)]
pub extern "C" fn rt_error() -> i32 {
    LAST_ERROR.load(Ordering::Relaxed)
}

fn put_sizes(h: &mut Handle) {
    let p = &h.router.pack;
    let o = &mut h.out;
    o[OUT_VERSION] = ABI_VERSION as f64;
    o[OUT_PROFILES] = p.profiles.len() as f64;
    o[OUT_POLY_CAPACITY] = h.router.polyline_capacity() as f64;
    o[OUT_NODES] = p.graph.node_count() as f64;
    o[OUT_ARCS] = p.graph.edge_count() as f64;
    o[OUT_EDGES] = p.edge_count() as f64;
    o[OUT_SEGMENTS] = p.snap_seg.len() as f64;
    o[OUT_BYTES] = h.router.bytes() as f64;
    o[OUT_ZERO_COPY] = if p.zero_copy() { 1.0 } else { 0.0 };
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
    // SAFETY: the buffer is live and initialised (zeroed by `rt_alloc`, then
    // written by the caller) and owned by the handle from now on; it is freed
    // only in `rt_close`, after the borrowing router is dropped, so `'static`
    // is never observed beyond the buffer's lifetime.
    let bytes: &'static [u8] = unsafe { core::slice::from_raw_parts(ptr, len) };
    match Pack::from_bytes(bytes) {
        Ok(pack) => {
            let mut h = Box::new(Handle {
                router: Router::new(pack),
                out: Box::new([0.0; OUT_LEN]),
                buffer: ptr as *mut u64,
                words: words(len),
            });
            put_sizes(&mut h);
            LAST_ERROR.store(OK, Ordering::Relaxed);
            Box::into_raw(h)
        }
        Err(_) => {
            // SAFETY: same contract as `rt_free`.
            unsafe { rt_free(ptr, len) };
            LAST_ERROR.store(ERR_FORMAT, Ordering::Relaxed);
            core::ptr::null_mut()
        }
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
    // SAFETY: by contract; the router borrowing the buffer is dropped with
    // the handle before the buffer is freed.
    unsafe {
        let b = Box::from_raw(h);
        let (buffer, words) = (b.buffer, b.words);
        drop(b);
        drop(Box::from_raw(core::ptr::slice_from_raw_parts_mut(buffer, words)));
    }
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
        Some(h) => h.router.polyline().as_ptr(),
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
    let Some(h) = (unsafe { handle(h) }) else { return ERR_ARG };
    let s = customize_status(h.router.customize(metric as usize));
    status(h, s)
}

/// Customises metric slot `metric` with `count` caller weights at `weights`.
///
/// # Safety
/// `h` is null or an open handle; `weights` points to `count` readable,
/// 4-aligned `u32`s.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rt_customize_weights(h: *mut Handle, metric: u32, weights: *const u32, count: usize) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else { return ERR_ARG };
    if weights.is_null() || !weights.is_aligned() {
        return status(h, ERR_ARG);
    }
    // SAFETY: by contract.
    let w = unsafe { core::slice::from_raw_parts(weights, count) };
    let s = customize_status(h.router.customize_with(metric as usize, w));
    status(h, s)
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
pub unsafe extern "C" fn rt_snap(h: *mut Handle, slot: u32, metric: u32, x: f64, y: f64, max_dist: f64) -> i32 {
    // SAFETY: by contract.
    let Some(h) = (unsafe { handle(h) }) else { return ERR_ARG };
    if slot > 1 {
        return status(h, ERR_ARG);
    }
    let r = h.router.snap(slot as usize, metric as usize, x, y, max_dist);
    let base = OUT_SNAP + SNAP_LEN * slot as usize;
    let rec = &mut h.out[base..base + SNAP_LEN];
    rec.fill(0.0);
    let s = match r {
        Ok(true) => {
            let e = h.router.endpoints[slot as usize].unwrap_or_default();
            let [u, v] = h.router.pack.edge_ends[e.snap.edge as usize];
            rec[SNAP_FOUND] = 1.0;
            rec[SNAP_METRIC] = e.metric as f64;
            rec[SNAP_QX] = e.qx;
            rec[SNAP_QY] = e.qy;
            rec[SNAP_EDGE] = e.snap.edge as f64;
            rec[SNAP_SEG] = e.snap.seg as f64;
            rec[SNAP_T] = e.snap.t;
            rec[SNAP_X] = e.snap.x;
            rec[SNAP_Y] = e.snap.y;
            rec[SNAP_DIST] = e.snap.d2.sqrt();
            rec[SNAP_FRAC] = e.frac;
            rec[SNAP_U] = u as f64;
            rec[SNAP_V] = v as f64;
            OK
        }
        Ok(false) => {
            rec[SNAP_METRIC] = metric as f64;
            rec[SNAP_QX] = x;
            rec[SNAP_QY] = y;
            NOT_FOUND
        }
        Err(e) => route_error(e),
    };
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
    let Some(h) = (unsafe { handle(h) }) else { return ERR_ARG };
    for i in OUT_COST..=OUT_VISITED {
        h.out[i] = 0.0;
    }
    let s = match h.router.route(metric as usize, flags & ROUTE_COST_ONLY == 0) {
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
        Err(e) => route_error(e),
    };
    status(h, s)
}
