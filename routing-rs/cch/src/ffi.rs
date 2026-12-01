//! Provisional C-style export table (PLAN.md §7: pointers and lengths into
//! the module's linear memory, no `wasm-bindgen`).
//!
//! This is *not* the designed interface; it exists so that the wasm build
//! links the real customisation and query code (an export-less cdylib is
//! empty) and to show the shape is workable. The caller:
//!
//! 1. `cch_alloc(len)` a buffer, copies a CCH file into it, and hands it
//!    to `cch_open(ptr, len)`, which takes ownership and returns an engine
//!    handle (null on a malformed file);
//! 2. `cch_alloc`s a metric buffer (`u32` per original edge), fills it,
//!    `cch_customize(engine, ptr, count)` (0 on success), `cch_free`s it;
//! 3. `cch_query(engine, s, t)` returns a distance (`u32::MAX` if none);
//!    `cch_path(engine)` unpacks it and returns the number of edges, whose
//!    ids are at `cch_path_edges(engine)` until the next call;
//! 4. `cch_close(engine)`.
//!
//! Every allocation is 8-aligned so file sections can be used in place.
//!
//! This module is the only place where the crate links `std`: a cdylib needs
//! an allocator and a panic handler, and on wasm32 `std` provides both
//! without touching any host API. The algorithm modules stay `no_std`.

extern crate std;

use crate::{Cch, Metric, Query};
use alloc::boxed::Box;
use alloc::vec::Vec;

/// Runtime state behind a handle.
pub struct Engine {
    // Declared before `buffer`: dropped first, as it borrows from it.
    cch: Cch<'static>,
    metric: Metric,
    query: Query,
    edges: Vec<u32>,
    nodes: Vec<u32>,
    buffer: *mut u64,
    words: usize,
}

fn words(len: usize) -> usize {
    len.div_ceil(8)
}

/// Allocates `len` bytes, 8-aligned. Returns null if `len` is 0.
#[unsafe(no_mangle)]
pub extern "C" fn cch_alloc(len: usize) -> *mut u8 {
    if len == 0 {
        return core::ptr::null_mut();
    }
    let b: Box<[u64]> = alloc::vec![0u64; words(len)].into_boxed_slice();
    Box::into_raw(b) as *mut u8
}

/// Frees a buffer from [`cch_alloc`] that was not passed to [`cch_open`].
///
/// # Safety
/// `ptr` and `len` must come from one `cch_alloc` call, freed once.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cch_free(ptr: *mut u8, len: usize) {
    if !ptr.is_null() {
        // SAFETY: by contract, `ptr` is a `Box<[u64]>` of `words(len)` words.
        drop(unsafe { Box::from_raw(core::ptr::slice_from_raw_parts_mut(ptr as *mut u64, words(len))) });
    }
}

/// Opens a CCH file held in a [`cch_alloc`] buffer, taking ownership of it.
/// Returns null (and frees the buffer) if the file is malformed.
///
/// # Safety
/// `ptr` and `len` must come from one `cch_alloc` call; the buffer must not
/// be used or freed by the caller afterwards.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cch_open(ptr: *mut u8, len: usize) -> *mut Engine {
    if ptr.is_null() {
        return core::ptr::null_mut();
    }
    // SAFETY: the buffer is live, initialised (zeroed by `cch_alloc`) and
    // owned by the engine from now on; it is freed only in `cch_close`,
    // after the borrowing `Cch` is dropped, so `'static` is never observed
    // beyond the buffer's lifetime.
    let bytes: &'static [u8] = unsafe { core::slice::from_raw_parts(ptr, len) };
    match Cch::from_bytes(bytes) {
        Ok(cch) => {
            let metric = Metric::new(&cch);
            let query = Query::new(&cch);
            Box::into_raw(Box::new(Engine {
                cch,
                metric,
                query,
                edges: Vec::new(),
                nodes: Vec::new(),
                buffer: ptr as *mut u64,
                words: words(len),
            }))
        }
        Err(_) => {
            // SAFETY: same contract as `cch_free`.
            unsafe { cch_free(ptr, len) };
            core::ptr::null_mut()
        }
    }
}

/// Customises with `count` weights at `weights`. Returns 0 on success.
///
/// # Safety
/// `engine` comes from `cch_open`; `weights` points to `count` readable `u32`s.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cch_customize(engine: *mut Engine, weights: *const u32, count: usize) -> i32 {
    // SAFETY: by contract.
    let (e, w) = unsafe { (&mut *engine, core::slice::from_raw_parts(weights, count)) };
    match e.metric.customize(&e.cch, w) {
        Ok(()) => 0,
        Err(_) => 1,
    }
}

/// Distance from original node `s` to `t`, `u32::MAX` if unreachable.
///
/// # Safety
/// `engine` comes from `cch_open`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cch_query(engine: *mut Engine, s: u32, t: u32) -> u32 {
    // SAFETY: by contract.
    let e = unsafe { &mut *engine };
    e.query.distance(&e.cch, &e.metric, s, t)
}

/// Unpacks the last query's path; returns its number of original edges
/// (0 if there is none, or if `s = t`).
///
/// # Safety
/// `engine` comes from `cch_open`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cch_path(engine: *mut Engine) -> usize {
    // SAFETY: by contract.
    let e = unsafe { &mut *engine };
    match e.query.path(&e.cch, &e.metric, &mut e.edges, &mut e.nodes) {
        Ok(()) => e.edges.len(),
        Err(_) => 0,
    }
}

/// Pointer to the edge ids of the last [`cch_path`], valid until the next
/// call on this engine.
///
/// # Safety
/// `engine` comes from `cch_open`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cch_path_edges(engine: *mut Engine) -> *const u32 {
    // SAFETY: by contract.
    unsafe { (*engine).edges.as_ptr() }
}

/// Releases an engine and its file buffer.
///
/// # Safety
/// `engine` comes from `cch_open` and is closed once.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cch_close(engine: *mut Engine) {
    if engine.is_null() {
        return;
    }
    // SAFETY: by contract; the `Cch` borrowing the buffer is dropped with
    // the engine before the buffer is freed.
    unsafe {
        let e = Box::from_raw(engine);
        let (buffer, words) = (e.buffer, e.words);
        drop(e);
        drop(Box::from_raw(core::ptr::slice_from_raw_parts_mut(buffer, words)));
    }
}
