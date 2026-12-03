//! The export table of the decoder (a hand-written C-style interface,
//! addresses into the module's linear memory, no `wasm-bindgen`), a thin
//! layer over [`crate::decode()`]. The same functions work natively (tests).
//!
//! # Calls
//!
//! | function | grows memory | returns |
//! | :-- | :-- | :-- |
//! | `td_version() -> u32` | no | [`ABI_VERSION`] |
//! | `td_reserve(chunk_bytes, max_indices) -> u32` | yes | 1 when the arenas hold a chunk of `chunk_bytes` bytes and `max_indices` indices, 0 if memory could not grow (the arenas are then as before) |
//! | `td_input() -> *mut u8` | no | the input arena (null before the first successful `td_reserve`) |
//! | `td_output() -> *mut u8` | no | the output arena (null likewise) |
//! | `td_decode(chunk_len) -> i32` | no | decodes the chunk in the first `chunk_len` bytes of the input arena into the output arena: the number of indices (>= 0), or an error code (< 0) |
//! | `td_index_bytes() -> u32` | no | bytes per index of the last successful `td_decode` (2 or 4; 0 after an error) |
//!
//! # Memory protocol
//!
//! The module has one region of its linear memory, past everything else it
//! uses (on wasm32: from the end of the memory at the first `td_reserve`;
//! the module has no allocator), holding four arenas, each starting at a
//! multiple of 64 bytes:
//!
//! ```text
//! input   chunk_bytes          the chunk, copied by the caller (the whole
//!                              container, as in the data file)
//! output  4 * max_indices      the indices, u16 or u32 little-endian
//! walk    4 * (max_indices / 3 + 2)    scratch: a component's walk
//! stack   4 * (max_indices / 3 + 2)    scratch: the triangles waiting
//! ```
//!
//! Only `td_reserve` grows the memory, hence only it can detach typed-array
//! views of `memory.buffer`: a caller reserves for the largest chunk it will
//! decode (a manifest gives every chunk's length; `index_count` is bounded
//! by the groups, `3 * triangles`), makes its views after that call, and
//! keeps them until the next `td_reserve`. Reservations only grow (each
//! arena is the largest asked so far), and a call asking no more than what
//! is reserved changes nothing. A `td_reserve` that grows anything may move
//! the output and scratch arenas (not the input arena's start, nor what it
//! holds) and loses their contents: take `td_input()` and `td_output()`
//! again after it.
//!
//! Then per chunk: copy its bytes to `td_input()` (`Uint8Array.set`), call
//! `td_decode(len)`, read `n` indices at `td_output()` as `Uint16Array` or
//! `Uint32Array` (`td_index_bytes()`, or from the chunk's points: `u32` above
//! 65,535 points), valid until the next `td_decode` or `td_reserve`.
//!
//! # Error codes
//!
//! [`crate::Error::code`]: `-1` no coded triangles, `-2` bad container,
//! `-3` bad groups or features, `-4` truncated or overlong varint, `-5` a
//! walk, run or point out of range, `-6` masks that do not make a tree on
//! the walk, `-7` `tri_bits` truncated, `-8` counts mismatch (indices of a
//! group, bytes left in a stream), `-9` output arena too small, `-10`
//! scratch too small (not expected: `td_reserve` sizes it from
//! `max_indices`), `-11` no arena reserved or `chunk_len` above the input
//! arena. No input makes `td_decode` panic or access memory outside the
//! arenas.
//!
//! The module is single-threaded (as a wasm instance); natively, the arenas
//! are behind a lock, but the addresses handed out are not: one user at a
//! time.

use crate::Error;
use crate::decode::scratch_len;
use core::sync::atomic::{AtomicU32, AtomicUsize, Ordering};

/// Version of this interface.
pub const ABI_VERSION: u32 = 1;

/// Arena alignment in bytes.
const ALIGN: u64 = 64;

/// The reservation: arena sizes (bytes) and the region's start (0: none).
static BASE: AtomicUsize = AtomicUsize::new(0);
static IN_BYTES: AtomicUsize = AtomicUsize::new(0);
static MAX_INDICES: AtomicUsize = AtomicUsize::new(0);
static INDEX_BYTES: AtomicU32 = AtomicU32::new(0);

fn round(x: u64) -> u64 {
    x.div_ceil(ALIGN) * ALIGN
}

/// Arena offsets from the region's start, and the region's length, in
/// bytes (`u64`: no overflow for any `u32` arguments).
#[derive(Clone, Copy)]
struct Layout {
    output: u64,
    walk: u64,
    stack: u64,
    end: u64,
    scratch: u64,
}

fn layout(in_bytes: u64, max_indices: u64) -> Layout {
    let scratch = scratch_len(max_indices as usize) as u64;
    let output = round(in_bytes);
    let walk = output + round(4 * max_indices);
    let stack = walk + round(4 * scratch);
    let end = stack + round(4 * scratch);
    Layout { output, walk, stack, end, scratch }
}

/// Makes the region `bytes` long, keeping its start and contents on wasm32.
/// Its start, or `None` if memory cannot grow.
#[cfg(target_arch = "wasm32")]
fn region(bytes: u64) -> Option<usize> {
    use core::arch::wasm32::{memory_grow, memory_size};
    const PAGE: u64 = 65536;
    let mut base = BASE.load(Ordering::Relaxed) as u64;
    if base == 0 {
        // Nothing else uses memory past its end: the module has no allocator.
        base = memory_size(0) as u64 * PAGE;
    }
    let end = base.checked_add(bytes)?;
    let have = memory_size(0) as u64 * PAGE;
    if end > 1 << 32 {
        return None;
    }
    if end > have {
        let pages = (end - have).div_ceil(PAGE) as usize;
        if memory_grow(0, pages) == usize::MAX {
            return None;
        }
    }
    Some(base as usize)
}

#[cfg(not(target_arch = "wasm32"))]
static NATIVE: std::sync::Mutex<std::vec::Vec<u64>> = std::sync::Mutex::new(std::vec::Vec::new());

/// Natively: a vector of `u64` (8-aligned; it may move when it grows).
#[cfg(not(target_arch = "wasm32"))]
fn region(bytes: u64) -> Option<usize> {
    let words = usize::try_from(bytes.div_ceil(8)).ok()?;
    let mut v = NATIVE.lock().unwrap_or_else(|e| e.into_inner());
    let len = v.len();
    if len < words {
        v.try_reserve_exact(words - len).ok()?;
        v.resize(words, 0);
    }
    Some(v.as_mut_ptr() as usize)
}

/// [`ABI_VERSION`].
#[unsafe(no_mangle)]
pub extern "C" fn td_version() -> u32 {
    ABI_VERSION
}

/// Makes sure the arenas hold a chunk of `chunk_bytes` bytes, `max_indices`
/// indices and the scratch for them (module doc). The only call that grows
/// memory. 1 on success, 0 if memory could not grow (nothing changed).
#[unsafe(no_mangle)]
pub extern "C" fn td_reserve(chunk_bytes: u32, max_indices: u32) -> u32 {
    let base = BASE.load(Ordering::Relaxed);
    let old_in = IN_BYTES.load(Ordering::Relaxed);
    let old_max = MAX_INDICES.load(Ordering::Relaxed);
    let in_bytes = old_in.max(chunk_bytes as usize);
    let max = old_max.max(max_indices as usize);
    if base != 0 && in_bytes == old_in && max == old_max {
        return 1;
    }
    let l = layout(in_bytes as u64, max as u64);
    match region(l.end) {
        Some(b) => {
            BASE.store(b, Ordering::Relaxed);
            IN_BYTES.store(in_bytes, Ordering::Relaxed);
            MAX_INDICES.store(max, Ordering::Relaxed);
            1
        }
        None => 0,
    }
}

/// The input arena (null before the first successful [`td_reserve`]).
#[unsafe(no_mangle)]
pub extern "C" fn td_input() -> *mut u8 {
    BASE.load(Ordering::Relaxed) as *mut u8
}

/// The output arena (null before the first successful [`td_reserve`]).
#[unsafe(no_mangle)]
pub extern "C" fn td_output() -> *mut u8 {
    let base = BASE.load(Ordering::Relaxed);
    if base == 0 {
        return core::ptr::null_mut();
    }
    let l = layout(IN_BYTES.load(Ordering::Relaxed) as u64, MAX_INDICES.load(Ordering::Relaxed) as u64);
    (base + l.output as usize) as *mut u8
}

/// Bytes per index of the last successful [`td_decode`]: 2 or 4 (0 after
/// an error or before any decode).
#[unsafe(no_mangle)]
pub extern "C" fn td_index_bytes() -> u32 {
    INDEX_BYTES.load(Ordering::Relaxed)
}

/// Decodes the chunk in the first `chunk_len` bytes of the input arena into
/// the output arena. The number of indices, or a negative error code
/// ([`crate::Error::code`]).
#[unsafe(no_mangle)]
pub extern "C" fn td_decode(chunk_len: u32) -> i32 {
    INDEX_BYTES.store(0, Ordering::Relaxed);
    match decode_arenas(chunk_len as usize) {
        Ok((n, size)) => {
            INDEX_BYTES.store(size as u32, Ordering::Relaxed);
            n as i32
        }
        Err(e) => e.code(),
    }
}

fn decode_arenas(chunk_len: usize) -> Result<(usize, usize), Error> {
    let base = BASE.load(Ordering::Relaxed);
    let in_bytes = IN_BYTES.load(Ordering::Relaxed);
    let max = MAX_INDICES.load(Ordering::Relaxed);
    if base == 0 || chunk_len > in_bytes {
        return Err(Error::Arg);
    }
    let l = layout(in_bytes as u64, max as u64);
    let at = |off: u64| base + off as usize;
    // SAFETY: the region is `l.end` bytes from `base`, reserved by
    // `td_reserve` (and not freed or moved since: only `td_reserve` changes
    // it). The four arenas are disjoint ranges of it; the output and scratch
    // ones start at multiples of 64 from `base`, itself 8-aligned (natively)
    // or 64 KiB-aligned (wasm32), so the `u32` views are aligned. The bytes
    // are initialised (zeroed when grown, then written by us or the caller).
    // The module is used by one thread at a time (module doc).
    let (input, out, walk, stack) = unsafe {
        (
            core::slice::from_raw_parts(at(0) as *const u8, chunk_len),
            core::slice::from_raw_parts_mut(at(l.output) as *mut u8, 4 * max),
            core::slice::from_raw_parts_mut(at(l.walk) as *mut u32, l.scratch as usize),
            core::slice::from_raw_parts_mut(at(l.stack) as *mut u32, l.scratch as usize),
        )
    };
    let chunk = crate::Chunk::parse(input)?;
    let n = chunk.decode_bytes(out, walk, stack)?;
    Ok((n, chunk.index_bytes()))
}
