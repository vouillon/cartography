//! The export table of the decoder (a hand-written C-style interface,
//! addresses into the module's linear memory, no `wasm-bindgen`), a thin
//! layer over [`crate::decode()`]. The same functions work natively (tests).
//!
//! # Calls
//!
//! | function | grows memory | returns |
//! | :-- | :-- | :-- |
//! | `td_version() -> u32` | no | [`ABI_VERSION`] |
//! | `td_reserve(chunk_bytes, max_points, max_indices, max_features) -> u32` | yes | 1 when all arenas fit; 0 if the counts are more than chunks of `chunk_bytes` bytes can hold, or if memory could not grow (nothing changed) |
//! | `td_input() -> *mut u8` | no | the input arena (null before the first successful `td_reserve`) |
//! | `td_points() -> *mut f32` | no | the unpacked point arena (null likewise) |
//! | `td_indices() -> *mut u8` | no | the unpacked index arena (null likewise) |
//! | `td_decode(chunk_len) -> i32` | no | decodes the chunk in the first `chunk_len` bytes of the input arena (a chunk of format 2, or the geometry prefix of a chunk of format 3, alone or followed by its tail) into the output arena: the number of indices (>= 0), or an error code (< 0) |
//! | `td_point_count() -> u32` | no | unpacked point count of the last successful decode |
//! | `td_index_count() -> u32` | no | index count of the last successful decode |
//! | `td_index_bytes() -> u32` | no | bytes per index of the last successful decode (2 or 4; 0 after an error) |
//!
//! # Memory protocol
//!
//! The module has one region of its linear memory, past everything else it
//! uses (on wasm32: from the end of the memory at the first `td_reserve`;
//! the module has no allocator), holding these arenas, each starting at a
//! multiple of 64 bytes:
//!
//! ```text
//! input      chunk_bytes
//! points     8 * max_points             unpacked points (f32 x, y), v3 chunks
//! indices    4 * max_indices            u16 or u32 indices
//! feat_point 4 * max_features           scratch: first point of every feature (v3)
//! extra      4 * max_features           scratch: extra parts of every feature (v3)
//! part_lens  4 * max_points             scratch: part lengths (v3; parts <= points)
//! values     8 * max_points             scratch: point values (v3; 2 per stored vertex)
//! quot       2 * max_points + 32        scratch: quotient bytes of a Rice stream (v3)
//! escm       4 * ceil(max_points / 16)  scratch: escape masks of a Rice stream (v3)
//! walk       4 * (max_indices / 3 + 2)  scratch: Tri_codec walk
//! stack      4 * (max_indices / 3 + 2)  scratch: Tri_codec stack
//! groups     36 * min(4096, chunk_bytes / 5)  scratch: the groups expanded (v3)
//! ```
//!
//! The counts are bounded by what a chunk of `chunk_bytes` bytes (the largest reserved
//! so far) can hold, whatever its format, before anything is reserved: at most 8 points, 4 features and 12
//! indices per byte (v3: 2 points per feature and 8 per byte of `pt_deltas_rice`, 4
//! features per byte of `pt_anchors_rice`, 12 indices per byte of `tri_bits` and 1
//! per byte of `tri_topology`; v2: 8 bytes per point, 4 per feature, and the same
//! triangle coding). A reservation beyond them (a hostile manifest or head) is refused:
//! `td_reserve` returns 0, as when memory cannot grow.
//!
//! Only `td_reserve` grows the memory, hence only it can detach typed-array
//! views of `memory.buffer`: a caller reserves for the largest chunk it will
//! decode (a manifest gives every chunk's length, points and features;
//! `index_count` is bounded by the groups, `3 * triangles`), makes its views
//! after that call, and keeps them until the next `td_reserve`. Reservations
//! only grow (each arena is the largest asked so far), and a call asking no
//! more than what is reserved changes nothing. A `td_reserve` that grows
//! anything may move the output and scratch arenas (not the input arena's
//! start, nor what it holds) and loses their contents: take `td_input()`,
//! `td_points()`, and `td_indices()` again after it.
//!
//! Then per chunk: copy its bytes to `td_input()` (`Uint8Array.set`), call
//! `td_decode(len)`, read `n` indices at `td_indices()` as `Uint16Array` or
//! `Uint32Array` (`td_index_bytes()`, or from the chunk's points: `u32` above
//! 65,535 points) and, for a chunk of format 3, `2 * td_point_count()` `f32` at
//! `td_points()` (a chunk of format 2 has its points in its own `points`
//! section: `td_point_count()` is 0 and the points arena is not written); valid
//! until the next `td_decode` or `td_reserve`.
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
pub const ABI_VERSION: u32 = 3;

/// Arena alignment in bytes.
const ALIGN: u64 = 64;

/// The reservation: arena sizes (bytes) and the region's start (0: none).
static BASE: AtomicUsize = AtomicUsize::new(0);
static IN_BYTES: AtomicUsize = AtomicUsize::new(0);
static MAX_POINTS: AtomicUsize = AtomicUsize::new(0);
static MAX_INDICES: AtomicUsize = AtomicUsize::new(0);
static MAX_FEATURES: AtomicUsize = AtomicUsize::new(0);
static POINT_COUNT: AtomicU32 = AtomicU32::new(0);
static INDEX_COUNT: AtomicU32 = AtomicU32::new(0);
static INDEX_BYTES: AtomicU32 = AtomicU32::new(0);

fn round(x: u64) -> u64 {
    x.div_ceil(ALIGN) * ALIGN
}

/// Arena offsets from the region's start, and the region's length, in
/// bytes (`u64`: no overflow for any `u32` arguments). Each arena is exactly
/// the length of the slice `decode_arenas` makes of it (rounded up to 64).
#[derive(Clone, Copy)]
struct Layout {
    points: u64,
    indices: u64,
    feat_point: u64,
    extra: u64,
    part_lens: u64,
    values: u64,
    quot: u64,
    escm: u64,
    walk: u64,
    stack: u64,
    groups: u64,
    end: u64,
    scratch: u64,
}

fn layout(in_bytes: u64, max_points: u64, max_indices: u64, max_features: u64) -> Layout {
    let scratch = scratch_len(max_indices as usize) as u64;
    let points = round(in_bytes);
    let indices = points + round(8 * max_points);
    let feat_point = indices + round(4 * max_indices);
    let extra = feat_point + round(4 * max_features);
    let part_lens = extra + round(4 * max_features);
    let values = part_lens + round(4 * max_points);
    let quot = values + round(8 * max_points);
    let escm = quot + round(quot_len(max_points));
    let walk = escm + round(4 * escm_len(max_points));
    let stack = walk + round(4 * scratch);
    let groups = stack + round(4 * scratch);
    let end = groups + round(4 * groups_len(in_bytes));
    Layout {
        points,
        indices,
        feat_point,
        extra,
        part_lens,
        values,
        quot,
        escm,
        walk,
        stack,
        groups,
        end,
        scratch,
    }
}

/// The groups scratch of a v3 chunk of at most `in_bytes` bytes, in `u32`.
fn groups_len(in_bytes: u64) -> u64 {
    crate::chunk_v3::groups_len(usize::try_from(in_bytes).unwrap_or(usize::MAX)) as u64
}

/// Whether chunks of `in_bytes` bytes can hold these counts (module doc).
fn plausible(in_bytes: u64, max_points: u64, max_indices: u64, max_features: u64) -> bool {
    max_points <= 8 * in_bytes && max_features <= 4 * in_bytes && max_indices <= 12 * in_bytes
}

/// Bytes of the quotient scratch: a Rice stream has at most 2 values per point.
fn quot_len(max_points: u64) -> u64 {
    2 * max_points + 32
}

/// Escape masks (`u32`) of a Rice stream: one per 32 values.
fn escm_len(max_points: u64) -> u64 {
    (2 * max_points).div_ceil(32)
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
/// memory. 1 on success, 0 if the counts are more than chunks of that many bytes
/// (the largest reserved so far) can hold, or if memory could not grow (nothing
/// changed either way).
#[unsafe(no_mangle)]
pub extern "C" fn td_reserve(
    chunk_bytes: u32,
    max_points: u32,
    max_indices: u32,
    max_features: u32,
) -> u32 {
    let base = BASE.load(Ordering::Relaxed);
    let old_in = IN_BYTES.load(Ordering::Relaxed);
    let old_points = MAX_POINTS.load(Ordering::Relaxed);
    let old_max = MAX_INDICES.load(Ordering::Relaxed);
    let old_features = MAX_FEATURES.load(Ordering::Relaxed);
    let in_bytes = old_in.max(chunk_bytes as usize);
    let points = old_points.max(max_points as usize);
    let max = old_max.max(max_indices as usize);
    let features = old_features.max(max_features as usize);
    if !plausible(in_bytes as u64, points as u64, max as u64, features as u64) {
        return 0;
    }
    if base != 0
        && in_bytes == old_in
        && points == old_points
        && max == old_max
        && features == old_features
    {
        return 1;
    }
    let l = layout(in_bytes as u64, points as u64, max as u64, features as u64);
    match region(l.end) {
        Some(b) => {
            BASE.store(b, Ordering::Relaxed);
            IN_BYTES.store(in_bytes, Ordering::Relaxed);
            MAX_POINTS.store(points, Ordering::Relaxed);
            MAX_INDICES.store(max, Ordering::Relaxed);
            MAX_FEATURES.store(features, Ordering::Relaxed);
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

/// The point output arena (null before the first successful [`td_reserve`]).
#[unsafe(no_mangle)]
pub extern "C" fn td_points() -> *mut f32 {
    let base = BASE.load(Ordering::Relaxed);
    if base == 0 {
        return core::ptr::null_mut::<f32>();
    }
    let l = layout(
        IN_BYTES.load(Ordering::Relaxed) as u64,
        MAX_POINTS.load(Ordering::Relaxed) as u64,
        MAX_INDICES.load(Ordering::Relaxed) as u64,
        MAX_FEATURES.load(Ordering::Relaxed) as u64,
    );
    (base + l.points as usize) as *mut f32
}

/// The index output arena.
#[unsafe(no_mangle)]
pub extern "C" fn td_indices() -> *mut u8 {
    let base = BASE.load(Ordering::Relaxed);
    if base == 0 {
        return core::ptr::null_mut();
    }
    let l = layout(
        IN_BYTES.load(Ordering::Relaxed) as u64,
        MAX_POINTS.load(Ordering::Relaxed) as u64,
        MAX_INDICES.load(Ordering::Relaxed) as u64,
        MAX_FEATURES.load(Ordering::Relaxed) as u64,
    );
    (base + l.indices as usize) as *mut u8
}

/// Number of unpacked points from the last successful decode.
#[unsafe(no_mangle)]
pub extern "C" fn td_point_count() -> u32 {
    POINT_COUNT.load(Ordering::Relaxed)
}

/// Number of indices from the last successful decode.
#[unsafe(no_mangle)]
pub extern "C" fn td_index_count() -> u32 {
    INDEX_COUNT.load(Ordering::Relaxed)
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
    POINT_COUNT.store(0, Ordering::Relaxed);
    INDEX_COUNT.store(0, Ordering::Relaxed);
    INDEX_BYTES.store(0, Ordering::Relaxed);
    match decode_arenas(chunk_len as usize) {
        Ok((points, n, size)) => {
            POINT_COUNT.store(points as u32, Ordering::Relaxed);
            INDEX_COUNT.store(n as u32, Ordering::Relaxed);
            INDEX_BYTES.store(size as u32, Ordering::Relaxed);
            n as i32
        }
        Err(e) => e.code(),
    }
}

fn decode_arenas(chunk_len: usize) -> Result<(usize, usize, usize), Error> {
    let base = BASE.load(Ordering::Relaxed);
    let in_bytes = IN_BYTES.load(Ordering::Relaxed);
    let max_points = MAX_POINTS.load(Ordering::Relaxed);
    let max = MAX_INDICES.load(Ordering::Relaxed);
    let max_features = MAX_FEATURES.load(Ordering::Relaxed);
    if base == 0 || chunk_len > in_bytes {
        return Err(Error::Arg);
    }
    let l = layout(
        in_bytes as u64,
        max_points as u64,
        max as u64,
        max_features as u64,
    );
    let at = |off: u64| base + off as usize;
    // SAFETY: the region is `l.end` bytes from `base`, reserved by
    // `td_reserve` (and not freed or moved since: only `td_reserve` changes
    // it). The arenas are disjoint ranges of it (`layout`: each slice below is
    // at most its arena's length); the output and scratch ones start at
    // multiples of 64 from `base`, itself 8-aligned (natively) or 64
    // KiB-aligned (wasm32), so the `u32` and `f32` views are aligned. The bytes
    // are initialised (zeroed when grown, then written by us or the caller).
    // The module is used by one thread at a time (module doc).
    let (
        input,
        points,
        indices,
        feat_point,
        extra,
        part_lens,
        values,
        quot,
        escm,
        walk,
        stack,
        groups,
    ) = unsafe {
        (
            core::slice::from_raw_parts(at(0) as *const u8, chunk_len),
            core::slice::from_raw_parts_mut(at(l.points) as *mut f32, 2 * max_points),
            core::slice::from_raw_parts_mut(at(l.indices) as *mut u8, 4 * max),
            core::slice::from_raw_parts_mut(at(l.feat_point) as *mut u32, max_features),
            core::slice::from_raw_parts_mut(at(l.extra) as *mut u32, max_features),
            core::slice::from_raw_parts_mut(at(l.part_lens) as *mut u32, max_points),
            core::slice::from_raw_parts_mut(at(l.values) as *mut u32, 2 * max_points),
            core::slice::from_raw_parts_mut(
                at(l.quot) as *mut u8,
                quot_len(max_points as u64) as usize,
            ),
            core::slice::from_raw_parts_mut(
                at(l.escm) as *mut u32,
                escm_len(max_points as u64) as usize,
            ),
            core::slice::from_raw_parts_mut(at(l.walk) as *mut u32, l.scratch as usize),
            core::slice::from_raw_parts_mut(at(l.stack) as *mut u32, l.scratch as usize),
            core::slice::from_raw_parts_mut(
                at(l.groups) as *mut u32,
                groups_len(in_bytes as u64) as usize,
            ),
        )
    };
    if input.len() < 12 {
        return Err(Error::Arg);
    }
    // Version 4: format 3 (its geometry prefix); otherwise format 2 (version 2, or
    // refused: version 3 is format 3 in the shared container, of maps to rebuild).
    if u32::from_le_bytes(input[8..12].try_into().unwrap()) == crate::chunk_v3::VERSION {
        let chunk = crate::chunk_v3::ChunkV3::parse(input, groups)?;
        let npoints =
            chunk.decode_points(points, feat_point, part_lens, extra, values, quot, escm)?;
        let n = chunk.decode_indices(feat_point, indices, walk, stack)?;
        Ok((npoints, n, chunk.index_bytes()))
    } else {
        let chunk = crate::Chunk::parse(input)?;
        let n = chunk.decode_bytes(indices, walk, stack)?;
        Ok((0, n, chunk.index_bytes()))
    }
}

/// Benchmarks (feature `bench`): decodes the BP32 stream of `len` bytes at `src` (in
/// the input arena) into `count` values of the values arena. 0, or an error code.
#[cfg(feature = "bench")]
#[unsafe(no_mangle)]
pub extern "C" fn td_bench_bp32(src: u32, len: u32, count: u32) -> i32 {
    bench_bp32(src, len, count, false)
}

/// The same with the first decoder of the crate (one bit at a time), for comparison.
#[cfg(feature = "bench")]
#[unsafe(no_mangle)]
pub extern "C" fn td_bench_bp32_bitwise(src: u32, len: u32, count: u32) -> i32 {
    bench_bp32(src, len, count, true)
}

/// Benchmarks (feature `bench`): decodes the Rice stream (`pt_anchors_rice`,
/// `pt_deltas_rice`) of `len` bytes at `src` (in the input arena) into `count` values of
/// the values arena. 0, or an error code.
#[cfg(feature = "bench")]
#[unsafe(no_mangle)]
pub extern "C" fn td_bench_rice(src: u32, len: u32, count: u32) -> i32 {
    let base = BASE.load(Ordering::Relaxed);
    let in_bytes = IN_BYTES.load(Ordering::Relaxed);
    let max_points = MAX_POINTS.load(Ordering::Relaxed);
    if base == 0 || (src as usize) + (len as usize) > in_bytes || count as usize > 2 * max_points {
        return Error::Arg.code();
    }
    let l = layout(
        in_bytes as u64,
        max_points as u64,
        MAX_INDICES.load(Ordering::Relaxed) as u64,
        MAX_FEATURES.load(Ordering::Relaxed) as u64,
    );
    // SAFETY: within the input, values, quot and escm arenas (see decode_arenas).
    let (input, values, quot, escm) = unsafe {
        (
            core::slice::from_raw_parts((base + src as usize) as *const u8, len as usize),
            core::slice::from_raw_parts_mut((base + l.values as usize) as *mut u32, 2 * max_points),
            core::slice::from_raw_parts_mut(
                (base + l.quot as usize) as *mut u8,
                quot_len(max_points as u64) as usize,
            ),
            core::slice::from_raw_parts_mut(
                (base + l.escm as usize) as *mut u32,
                escm_len(max_points as u64) as usize,
            ),
        )
    };
    match crate::rice::decode(input, count as usize, values, quot, escm) {
        Ok(_) => 0,
        Err(e) => e.code(),
    }
}

#[cfg(feature = "bench")]
fn bitwise(bytes: &[u8], count: usize, out: &mut [u32]) -> Result<(), Error> {
    let (mut at, mut dst) = (0usize, 0usize);
    while dst < count {
        let bw = *bytes.get(at).ok_or(Error::Varint)? as usize;
        at += 1;
        if bw > 32 {
            return Err(Error::Container);
        }
        let n = core::cmp::min(32, count - dst);
        let data = bytes
            .get(at..at + (n * bw).div_ceil(8))
            .ok_or(Error::Varint)?;
        let mut bit = 0usize;
        for i in 0..n {
            let mut value = 0u32;
            for j in 0..bw {
                if data[(bit + j) / 8] & (1 << ((bit + j) & 7)) != 0 {
                    value |= 1u32 << j;
                }
            }
            out[dst + i] = value;
            bit += bw;
        }
        at += data.len();
        dst += n;
    }
    if at == bytes.len() {
        Ok(())
    } else {
        Err(Error::Mismatch)
    }
}

#[cfg(feature = "bench")]
fn bench_bp32(src: u32, len: u32, count: u32, old: bool) -> i32 {
    let base = BASE.load(Ordering::Relaxed);
    let in_bytes = IN_BYTES.load(Ordering::Relaxed);
    let max_points = MAX_POINTS.load(Ordering::Relaxed);
    if base == 0 || (src as usize) + (len as usize) > in_bytes || count as usize > 2 * max_points {
        return Error::Arg.code();
    }
    let l = layout(
        in_bytes as u64,
        max_points as u64,
        MAX_INDICES.load(Ordering::Relaxed) as u64,
        MAX_FEATURES.load(Ordering::Relaxed) as u64,
    );
    // SAFETY: within the input and values arenas (checked above; see decode_arenas).
    let (input, values) = unsafe {
        (
            core::slice::from_raw_parts((base + src as usize) as *const u8, len as usize),
            core::slice::from_raw_parts_mut((base + l.values as usize) as *mut u32, 2 * max_points),
        )
    };
    let r = if old {
        bitwise(input, count as usize, values)
    } else {
        crate::bp32::decode(input, count as usize, values).map(|_| ())
    };
    match r {
        Ok(()) => 0,
        Err(e) => e.code(),
    }
}

#[cfg(test)]
mod tests {
    use super::{layout, plausible, td_reserve};

    /// Every arena holds the slice `decode_arenas` makes of it, before the next one.
    #[test]
    fn arenas_are_disjoint_and_inside() {
        for &(i, p, n, f) in &[
            (0u64, 0u64, 0u64, 0u64),
            (100, 1, 0, 0),
            (5000, 70000, 0, 3),
            (1 << 20, 3, 1 << 20, 70000),
            (1, 1 << 24, 9, 1 << 22),
        ] {
            let l = layout(i, p, n, f);
            let s = super::scratch_len(n as usize) as u64;
            let arenas = [
                (0, i),
                (l.points, 8 * p),
                (l.indices, 4 * n),
                (l.feat_point, 4 * f),
                (l.extra, 4 * f),
                (l.part_lens, 4 * p),
                (l.values, 8 * p),
                (l.quot, super::quot_len(p)),
                (l.escm, 4 * super::escm_len(p)),
                (l.walk, 4 * s),
                (l.stack, 4 * s),
                (l.groups, 4 * super::groups_len(i)),
            ];
            for w in arenas.windows(2) {
                assert!(w[0].0 + w[0].1 <= w[1].0, "{w:?}");
                assert_eq!(w[1].0 % 64, 0);
            }
            let last = arenas[arenas.len() - 1];
            assert!(last.0 + last.1 <= l.end);
        }
    }

    /// Counts no chunk of that many bytes can hold are refused before reserving.
    #[test]
    fn implausible_counts_refused() {
        assert!(plausible(100, 800, 1200, 400));
        assert!(!plausible(100, 801, 0, 0));
        assert!(!plausible(100, 0, 1201, 0));
        assert!(!plausible(100, 0, 0, 401));
        assert!(!plausible(0, 1, 0, 0));
        // A head of 2^31 - 1 points for a chunk of 1 KB: refused, nothing reserved.
        assert_eq!(td_reserve(1024, i32::MAX as u32, 0, 0), 0);
        assert_eq!(td_reserve(1024, 0, u32::MAX, 0), 0);
        assert_eq!(td_reserve(1024, 0, 0, u32::MAX), 0);
    }
}
