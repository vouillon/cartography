//! The routing runtime through its export table ([`cch::ffi`]), as the
//! browser calls it: a safe wrapper for the native tests and the `cch route`
//! reference tool, so that they run exactly the code path of the wasm
//! module.

use cch::ffi::{self, Handle, OUT_LEN, OUT_POINTS};

/// Copies bytes into an `rt_alloc` buffer (null for no bytes).
fn copy_in(bytes: &[u8]) -> *mut u8 {
    let p = ffi::rt_alloc(bytes.len());
    if !p.is_null() {
        // SAFETY: `p` holds `bytes.len()` writable bytes.
        unsafe { core::ptr::copy_nonoverlapping(bytes.as_ptr(), p, bytes.len()) };
    }
    p
}

/// An open routing pack.
pub struct Runtime {
    h: *mut Handle,
}

impl Runtime {
    /// Copies `bytes` into an `rt_alloc` buffer and opens it. `Err` holds
    /// `rt_error()`.
    pub fn open(bytes: &[u8]) -> Result<Self, i32> {
        let p = ffi::rt_alloc(bytes.len());
        if p.is_null() {
            return Err(ffi::ERR_ARG);
        }
        // SAFETY: `p` holds `bytes.len()` writable bytes; `rt_open` takes it.
        let h = unsafe {
            core::ptr::copy_nonoverlapping(bytes.as_ptr(), p, bytes.len());
            ffi::rt_open(p, bytes.len())
        };
        if h.is_null() {
            Err(ffi::rt_error())
        } else {
            Ok(Runtime { h })
        }
    }

    /// Opens bytes that live for the rest of the program (a mapped file never
    /// unmapped) in place: [`Runtime::open`] without its copy (`rt_open_static`).
    pub fn open_static(bytes: &'static [u8]) -> Result<Self, i32> {
        let h = ffi::rt_open_static(bytes);
        if h.is_null() {
            Err(ffi::rt_error())
        } else {
            Ok(Runtime { h })
        }
    }

    /// Opens a cell pack's root manifest (`rt_cells_open`).
    pub fn open_cells(manifest: &[u8]) -> Result<Self, i32> {
        let p = copy_in(manifest);
        if p.is_null() {
            return Err(ffi::ERR_ARG);
        }
        // SAFETY: `p` holds the bytes; `rt_cells_open` takes it.
        let h = unsafe { ffi::rt_cells_open(p, manifest.len()) };
        if h.is_null() {
            Err(ffi::rt_error())
        } else {
            Ok(Runtime { h })
        }
    }

    /// `rt_cells_load_page` of a manifest index page (with Rust SHA-256 verification).
    pub fn load_page(&mut self, page: u32, bytes: &[u8]) -> i32 {
        self.load_page_with(page, bytes, false)
    }

    /// `rt_cells_load_page` with explicit `verified` flag.
    pub fn load_page_with(&mut self, page: u32, bytes: &[u8], verified: bool) -> i32 {
        let p = copy_in(bytes);
        // SAFETY: open handle; `p` holds the bytes and is taken.
        unsafe { ffi::rt_cells_load_page(self.h, page, p, bytes.len(), verified as u32) }
    }

    /// `rt_cells_load` of a chunk (with Rust SHA-256 verification).
    pub fn load(&mut self, chunk: u32, bytes: &[u8]) -> i32 {
        self.load_with(chunk, bytes, false)
    }

    /// `rt_cells_load` with explicit `verified` flag.
    pub fn load_with(&mut self, chunk: u32, bytes: &[u8], verified: bool) -> i32 {
        let p = copy_in(bytes);
        // SAFETY: open handle; `p` holds the bytes and is taken.
        unsafe { ffi::rt_cells_load(self.h, chunk, p, bytes.len(), verified as u32) }
    }

    /// `rt_cells_unload`.
    pub fn unload(&mut self, chunk: u32) -> i32 {
        // SAFETY: open handle.
        unsafe { ffi::rt_cells_unload(self.h, chunk) }
    }

    /// The `(kind, id)` pairs needed by the last `NEEDS_DATA` call (`rt_cells_needed`).
    pub fn needed(&self) -> Vec<(u32, u32)> {
        let n = self.out()[ffi::OUT_NEED_COUNT] as usize;
        // SAFETY: open cell handle; the list has `2 * n` entries.
        let p = unsafe { ffi::rt_cells_needed(self.h) };
        if p.is_null() || n == 0 {
            Vec::new()
        } else {
            unsafe { core::slice::from_raw_parts(p, 2 * n) }
                .chunks_exact(2)
                .map(|pair| (pair[0], pair[1]))
                .collect()
        }
    }

    /// The result record.
    pub fn out(&self) -> &[f64] {
        // SAFETY: an open handle's record has OUT_LEN values and lives as long
        // as the handle.
        unsafe { core::slice::from_raw_parts(ffi::rt_out(self.h), OUT_LEN) }
    }

    /// The points of the last route, `x, y` interleaved.
    pub fn polyline(&self) -> &[f32] {
        let n = self.out()[OUT_POINTS] as usize;
        // SAFETY: the arena holds at least the points written by the last route.
        unsafe { core::slice::from_raw_parts(ffi::rt_polyline(self.h), 2 * n) }
    }

    /// Address of the polyline arena (checks that it never moves).
    pub fn polyline_ptr(&self) -> *const f32 {
        // SAFETY: open handle.
        unsafe { ffi::rt_polyline(self.h) }
    }

    /// `rt_customize`.
    pub fn customize(&mut self, metric: u32) -> i32 {
        // SAFETY: open handle.
        unsafe { ffi::rt_customize(self.h, metric) }
    }

    /// `rt_customize_weights`.
    pub fn customize_weights(&mut self, metric: u32, w: &[u32]) -> i32 {
        // SAFETY: open handle, `w` readable and aligned.
        unsafe { ffi::rt_customize_weights(self.h, metric, w.as_ptr(), w.len()) }
    }

    /// `rt_snap`.
    pub fn snap(&mut self, slot: u32, metric: u32, x: f64, y: f64, max_dist: f64) -> i32 {
        // SAFETY: open handle.
        unsafe { ffi::rt_snap(self.h, slot, metric, x, y, max_dist) }
    }

    /// `rt_route`, with the path.
    pub fn route(&mut self, metric: u32) -> i32 {
        // SAFETY: open handle.
        unsafe { ffi::rt_route(self.h, metric, 0) }
    }

    /// `rt_route` with `ROUTE_COST_ONLY`.
    pub fn route_cost(&mut self, metric: u32) -> i32 {
        // SAFETY: open handle.
        unsafe { ffi::rt_route(self.h, metric, ffi::ROUTE_COST_ONLY) }
    }

    /// `rt_alternatives`.
    pub fn alternatives(&mut self, metric: u32, max: u32) -> i32 {
        // SAFETY: open handle.
        unsafe { ffi::rt_alternatives(self.h, metric, max) }
    }

    /// `rt_alternative`.
    pub fn alternative(&mut self, i: u32) -> i32 {
        // SAFETY: open handle.
        unsafe { ffi::rt_alternative(self.h, i) }
    }

    /// The raw handle (tests of argument checking).
    pub fn raw(&self) -> *mut Handle {
        self.h
    }
}

impl Drop for Runtime {
    fn drop(&mut self) {
        // SAFETY: opened once, closed once.
        unsafe { ffi::rt_close(self.h) }
    }
}
