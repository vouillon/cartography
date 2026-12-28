//! CCH runtime: the part of Customizable Contraction Hierarchies that runs
//! on the client (PLAN.md M7, M8, §7 "Client").
//!
//! This crate is `no_std` + `alloc` on purpose: it cannot touch files,
//! threads or clocks, so it builds unchanged for `wasm32-unknown-unknown`
//! and works on byte slices that the caller obtained however it likes
//! (mmap natively, an OPFS read or a fetch in the browser).
//!
//! Contents:
//!
//! - [`flat`]: the little-endian section container both file formats use.
//! - [`graph`]: a directed graph in CSR form with node coordinates and
//!   per-edge `u32` attributes, and its file format.
//! - [`topology`]: the metric-independent CCH (order, upward graph,
//!   elimination tree, separator tree, original-edge → arc map) and its
//!   file format. Built by the `cch-build` crate.
//! - [`customize`]: metric-dependent basic customisation (triangle
//!   relaxation), re-runnable for any metric over the same topology.
//! - [`query`]: elimination-tree query and path unpacking.
//! - [`pack`]: the routing pack (graph, one CCH topology per profile group,
//!   edge shapes, snappable segments) that the client loads.
//! - [`copies`]: turn restrictions: a group's graph with copies of vertices.
//! - [`snap`]: nearest open road segment (a packed R-tree built at load).
//! - [`route`]: routing between snapped positions (mid-edge endpoints),
//!   distance, time and polyline, with no allocation after load.
//! - [`alt`]: alternatives to a route.
//! - [`cells`]: the routing pack in cells (formats 7 to 9): root manifest
//!   (`NAME.rcells`), optional paged spatial index (`NAME.rcellsidx`),
//!   path-wise precomputed separator pieces (`OSMRSEPP`/`OSMRSEPM`),
//!   self-contained cells (`OSMRCELL`), shared Hilbert geometry chunks
//!   (`OSMRGEOM`), and unified `SHA-256/128` content hashing.
//! - [`cellrt`]: demand-paged routing over any loaded subset of pages and
//!   chunks: lazy per-cell customisation, snapping, queries, path unpacking,
//!   and alternative routes that report missing pages/chunks via `NEEDS_DATA`.
//! - [`ffi`]: the C-style export table of the wasm module (and of the native
//!   tests and tools), with its memory protocol.
//!
//! Conventions:
//!
//! - Node and edge ids are `u32`. Ranks are positions in the contraction
//!   order: rank 0 is contracted first, the top separator has the highest
//!   ranks.
//! - A weight is a `u32`. [`INF`] (`u32::MAX`) means "no edge in this
//!   direction". Path weights are added with saturation, so a path whose
//!   total reaches `u32::MAX` is treated as unreachable. Metrics must
//!   keep realistic path totals well below that (decimetres or
//!   deciseconds fit easily for any route on Earth).
//! - Arrays are flat struct-of-arrays, borrowed from the file bytes when
//!   alignment and endianness allow, copied otherwise ([`flat`]).

#![no_std]
#![warn(missing_docs)]

extern crate alloc;
// Linked for the cdylib's allocator and panic handler (see `ffi`), and used
// for `f64::sqrt` (a single IEEE instruction natively and in wasm, so both
// give the same results). No host API is used: no files, threads or clocks.
extern crate std;

pub mod alt;
pub mod bp32;
pub mod cellrt;
pub mod cells;
pub mod copies;
pub mod customize;
pub mod ffi;
pub mod flat;
pub mod graph;
pub mod pack;
pub mod query;
pub mod route;
pub mod sha256;
pub mod snap;
pub mod svb;
pub mod topology;

pub use customize::Metric;
pub use graph::Graph;
pub use query::Query;
pub use topology::{Cch, SeparatorTree};

/// Infinite weight: no edge, or no path.
pub const INF: u32 = u32::MAX;

/// Invalid id (no node, no arc, no edge, no parent).
pub const INVALID: u32 = u32::MAX;

/// Errors from reading files or running a customisation on a topology that
/// turns out to be inconsistent. Never a panic: malformed input from disk or
/// network must end here.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    /// The input ends before a structure it announces.
    Truncated,
    /// The first 8 bytes are not the expected magic.
    BadMagic,
    /// Unsupported format version.
    BadVersion(u32),
    /// Structural problem in the container (header, section table).
    BadContainer(&'static str),
    /// A required section is absent.
    MissingSection(&'static str),
    /// A section exists but has the wrong type or length.
    BadSection(&'static str),
    /// The arrays are well-formed individually but inconsistent together.
    Invalid(&'static str),
}

impl core::fmt::Display for Error {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            Error::Truncated => write!(f, "truncated input"),
            Error::BadMagic => write!(f, "bad magic"),
            Error::BadVersion(v) => write!(f, "unsupported version {v}"),
            Error::BadContainer(s) => write!(f, "bad container: {s}"),
            Error::MissingSection(s) => write!(f, "missing section {s}"),
            Error::BadSection(s) => write!(f, "bad section {s}"),
            Error::Invalid(s) => write!(f, "invalid data: {s}"),
        }
    }
}

/// Checks a CSR offset array: length `n + 1`, starts at 0, non-decreasing,
/// ends at `m`.
pub(crate) fn check_first_out(
    first_out: &[u32],
    n: usize,
    m: usize,
    what: &'static str,
) -> Result<(), Error> {
    if first_out.len() != n + 1 || first_out[0] != 0 || first_out[n] as usize != m {
        return Err(Error::BadSection(what));
    }
    if first_out.windows(2).any(|w| w[0] > w[1]) {
        return Err(Error::Invalid(what));
    }
    Ok(())
}
