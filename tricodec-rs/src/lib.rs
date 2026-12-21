//! Decoder of the coded triangles of map chunks (PLAN.md M6c): the
//! `tri_topology` and `tri_bits` sections of a chunk (`Map_chunk`, coded by
//! `osm/render/format/tri_codec.ml`) to the index buffer the client draws.
//! A port of the OCaml decoder (`Tri_codec.decode_ints`), which is its
//! oracle: the same indices in the same order, for every chunk (the
//! differential test, `tests/differential.rs`, compares them on whole maps).
//! It exists because the OCaml decoder, compiled by wasm_of_ocaml, takes about
//! 200 ns per triangle on the browser's main thread.
//!
//! The format (the header comment of `tri_codec.mli`), in short: a
//! triangulated feature is a binary tree hanging from a boundary edge of
//! each of its components; per component, its walk (a sequence of the
//! chunk's points, stored as runs of consecutive points in `tri_topology`)
//! and the preorder of its tree, two bits per triangle (has a left child,
//! has a right one) in `tri_bits`.
//!
//! This crate is `no_std` and the decoder does not allocate: it works on
//! slices the caller provides (the chunk's bytes, the output buffer, two
//! scratch arrays), so it builds unchanged for `wasm32-unknown-unknown` with
//! no allocator.
//!
//! Contents:
//!
//! - [`container`]: the section container of the map files, read in place.
//! - [`chunk`]: the sections of a chunk the decoder needs, and the checks of
//!   its groups and features (those of `Map_chunk.check` it relies on).
//! - [`decode`]: the streams and the iterative tree walk.
//! - [`ffi`]: the C-style export table of the wasm module, with its memory
//!   protocol (arenas grown by one call only).
//!
//! Conventions:
//!
//! - No input makes the decoder panic or access memory outside the slices
//!   it is given: every count read from the chunk is checked before it is
//!   used, in `i64` or `u64` where a sum of untrusted values could overflow.
//!   A malformed chunk gives an [`Error`]; the output buffer may then hold
//!   anything (but nothing was written outside it).
//! - Indices are `u16` when the chunk has at most [`MAX_U16_POINTS`] points,
//!   else `u32`; little-endian in byte buffers.

#![no_std]
#![warn(missing_docs)]

// Natively (tests, examples, the host cdylib) `std` provides the panic
// handler, and the native arenas of `ffi`. On wasm32 nothing needs `std` or an
// allocator: a panic (never expected: see the conventions) traps.
#[cfg(not(target_arch = "wasm32"))]
extern crate std;

#[cfg(target_arch = "wasm32")]
#[panic_handler]
fn panic(_: &core::panic::PanicInfo) -> ! {
    core::arch::wasm32::unreachable()
}

pub mod bp32;
pub mod chunk;
pub mod chunk_v3;
pub mod container;
pub mod decode;
pub mod ffi;
pub mod rice;
mod smooth;

pub use chunk::Chunk;

/// Up to this many points, indices are `u16` (`Map_chunk.max_u16_points`;
/// 65,535 is WebGL2's primitive restart index, so never an index).
pub const MAX_U16_POINTS: usize = 65_535;

/// Magic of a chunk.
pub const CHUNK_MAGIC: &[u8; 8] = b"OSMCHUNK";

/// Version of the chunk format.
pub const CHUNK_VERSION: u32 = 2;

/// Why a chunk does not decode. Each has a distinct code ([`Error::code`],
/// the negative values of `td_decode`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Error {
    /// The chunk has no coded triangles (neither `tri_topology` nor
    /// `tri_bits`: not a chunk of format version 2, where both are always
    /// present).
    NoCoded,
    /// Not a valid chunk container: header (magic, version, `file_len` not
    /// the length of the slice), section table (unknown type, misaligned
    /// payload, payload out of the file), a section missing or of the wrong
    /// type, a section length that is not a whole number of records, one of
    /// `tri_topology` and `tri_bits` without the other.
    Container,
    /// The groups or the features are inconsistent (ranges not contiguous,
    /// out of their sections, negative counts, a feature's points out of its
    /// group's), or announce too many indices (`2^30` or more).
    Groups,
    /// `tri_topology` ends inside a varint, or a varint is longer than 4
    /// bytes.
    Varint,
    /// A walk, run or explicit point out of its feature's points, a walk of
    /// less than 3 points, or more triangles, components or runs than the
    /// group has room for.
    Range,
    /// The masks do not make a tree on the walk (it would step past the
    /// walk's end, or end before it with triangles still waiting).
    Tree,
    /// `tri_bits` holds fewer masks than the walks need.
    Bits,
    /// The counts do not match: a group's decoded indices differ from its
    /// `index_count`, or bytes are left in `tri_topology` or `tri_bits`.
    Mismatch,
    /// The output buffer is too small for the chunk's indices (or, in a byte
    /// buffer, not aligned on the index size).
    Output,
    /// A scratch array is too small (see [`decode::scratch_len`]).
    Scratch,
    /// `ffi`: no arena reserved, or a chunk longer than the input arena.
    Arg,
}

impl Error {
    /// The code of this error in the export table: a negative `i32`.
    pub fn code(self) -> i32 {
        match self {
            Error::NoCoded => -1,
            Error::Container => -2,
            Error::Groups => -3,
            Error::Varint => -4,
            Error::Range => -5,
            Error::Tree => -6,
            Error::Bits => -7,
            Error::Mismatch => -8,
            Error::Output => -9,
            Error::Scratch => -10,
            Error::Arg => -11,
        }
    }
}

/// Decodes the coded triangles of a chunk (the whole container, as stored in
/// the data file) into `out`, as little-endian `u16` when the chunk has at
/// most [`MAX_U16_POINTS`] points, else `u32` ([`Chunk::index_bytes`]).
/// `walk` and `stack` are scratch, each at least
/// [`decode::scratch_len`]`(indices)` long. Returns the number of indices,
/// [`Chunk::index_count`].
///
/// `out` must be aligned on the index size ([`Error::Output`] otherwise).
pub fn decode(
    chunk: &[u8],
    out: &mut [u8],
    walk: &mut [u32],
    stack: &mut [u32],
) -> Result<usize, Error> {
    Chunk::parse(chunk)?.decode_bytes(out, walk, stack)
}
