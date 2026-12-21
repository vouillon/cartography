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
//! points     8 * draw_points             unpacked points (f32 x, y), v3 chunks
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
//! With smoothing, draw_points reserves the original points plus up to four
//! points per source point for the road strokes. Otherwise it equals max_points.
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
pub const ABI_VERSION: u32 = 5;

/// Return code of [`td_decode_v3`] when the parsed chunk needs a larger reservation
/// (call [`td_reserve`] using [`td_point_count`], [`td_index_count`], [`td_feature_count`]
/// and call [`td_decode_v3`] again without re-copying the input).
pub const NEED_RESERVE: i32 = -12;

/// Texture row width (points) for single-call `texSubImage2D` padding.
const ROW_PAD: u64 = 1024;

/// Arena alignment in bytes.
const ALIGN: u64 = 64;

/// The reservation: arena sizes (bytes) and the region's start (0: none).
static BASE: AtomicUsize = AtomicUsize::new(0);
static IN_BYTES: AtomicUsize = AtomicUsize::new(0);
static MAX_POINTS: AtomicUsize = AtomicUsize::new(0);
static MAX_DRAW_POINTS: AtomicUsize = AtomicUsize::new(0);
static MAX_INDICES: AtomicUsize = AtomicUsize::new(0);
static MAX_FEATURES: AtomicUsize = AtomicUsize::new(0);
static POINT_COUNT: AtomicU32 = AtomicU32::new(0);
static INDEX_COUNT: AtomicU32 = AtomicU32::new(0);
static INDEX_BYTES: AtomicU32 = AtomicU32::new(0);
static FEATURE_COUNT: AtomicU32 = AtomicU32::new(0);
static ROUTE_COUNT: AtomicU32 = AtomicU32::new(0);
static GROUP_COUNT: AtomicU32 = AtomicU32::new(0);
static PREFIX_LEN: AtomicU32 = AtomicU32::new(0);
static TIER: AtomicU32 = AtomicU32::new(0);
static ORIGIN_X_LO: AtomicU32 = AtomicU32::new(0);
static ORIGIN_X_HI: AtomicU32 = AtomicU32::new(0);
static ORIGIN_Y_LO: AtomicU32 = AtomicU32::new(0);
static ORIGIN_Y_HI: AtomicU32 = AtomicU32::new(0);
static DIST_COUNT: AtomicU32 = AtomicU32::new(0);
static OFFSET_POINT_COUNT: AtomicU32 = AtomicU32::new(0);
static OFFSET_SLICE_COUNT: AtomicU32 = AtomicU32::new(0);

#[allow(clippy::declare_interior_mutable_const)]
const ZERO_U32: AtomicU32 = AtomicU32::new(0);
static SMOOTH_TIER: AtomicU32 = AtomicU32::new(u32::MAX);
static ROAD_CLASSES: [AtomicU32; 8] = [ZERO_U32; 8];
static DASHED_MASK: [AtomicU32; 128] = [ZERO_U32; 128];
static OFFSET_MASK: [AtomicU32; 128] = [ZERO_U32; 128];

fn store_f64(lo: &AtomicU32, hi: &AtomicU32, v: f64) {
    let bits = v.to_bits();
    lo.store(bits as u32, Ordering::Relaxed);
    hi.store((bits >> 32) as u32, Ordering::Relaxed);
}

fn load_f64(lo: &AtomicU32, hi: &AtomicU32) -> f64 {
    let bits = (lo.load(Ordering::Relaxed) as u64) | ((hi.load(Ordering::Relaxed) as u64) << 32);
    f64::from_bits(bits)
}

fn load_mask(src: &[AtomicU32; 128]) -> [u32; 128] {
    let mut out = [0u32; 128];
    for (d, s) in out.iter_mut().zip(src.iter()) {
        *d = s.load(Ordering::Relaxed);
    }
    out
}

fn distances_width(n: usize) -> usize {
    let mut w = 1usize;
    while w < 1024 && w * w < n {
        w *= 2;
    }
    w
}

fn pad_rg32f(buf: &mut [f32], count: usize, row_w: usize) {
    if count == 0 {
        return;
    }
    let rem = count & (row_w - 1);
    if rem != 0 {
        let pad = row_w - rem;
        let end = 2 * (count + pad);
        if end <= buf.len() {
            buf[2 * count..end].fill(0.0);
        }
    }
}

fn round(x: u64) -> u64 {
    x.div_ceil(ALIGN) * ALIGN
}

/// Capacity (in points) of the wrapped closed-ring offset arena.
fn offset_points_cap(max_points: u64) -> u64 {
    max_points + max_points.div_ceil(2) + ROW_PAD
}

/// Capacity (in slice records of 4 `u32`s) of the offset slice arena.
fn offset_slices_cap(max_points: u64) -> u64 {
    max_points / 2 + 2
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
    source_ranges: u64,
    group_boxes: u64,
    group_dist_shifts: u64,
    group_offset_ranges: u64,
    distances: u64,
    offset_points: u64,
    offset_slices: u64,
    route_ranges: u64,
    end: u64,
    scratch: u64,
}

fn layout(
    in_bytes: u64,
    max_points: u64,
    max_indices: u64,
    max_features: u64,
    draw_points: u64,
) -> Layout {
    let scratch = scratch_len(max_indices as usize) as u64;
    let gl = groups_len(in_bytes);
    let max_groups = gl / 9;
    let points = round(in_bytes);
    let indices = points + round(8 * (draw_points + ROW_PAD));
    let feat_point = indices + round(4 * max_indices);
    let extra = feat_point + round(4 * max_features);
    let part_lens = extra + round(4 * max_features);
    let values = part_lens + round(4 * max_points);
    let quot = values + round(8 * max_points);
    let escm = quot + round(quot_len(max_points));
    let walk = escm + round(4 * escm_len(max_points));
    let stack = walk + round(4 * scratch);
    let groups = stack + round(4 * scratch);
    let source_ranges = groups + round(4 * gl);
    let group_boxes = source_ranges + round(8 * max_groups);
    let group_dist_shifts = group_boxes + round(16 * max_groups);
    let group_offset_ranges = group_dist_shifts + round(4 * max_groups);
    let distances = group_offset_ranges + round(8 * max_groups);
    let offset_points = distances + round(8 * (draw_points + ROW_PAD));
    let offset_slices = offset_points + round(8 * offset_points_cap(draw_points));
    let route_ranges = offset_slices + round(16 * offset_slices_cap(max_points));
    let end = route_ranges + round(16 * max_features);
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
        source_ranges,
        group_boxes,
        group_dist_shifts,
        group_offset_ranges,
        distances,
        offset_points,
        offset_slices,
        route_ranges,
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

/// Enable road smoothing for a class in the full-detail tier. Set before
/// reserving so that only opt-in decoders need extra output space.
#[unsafe(no_mangle)]
pub extern "C" fn td_set_smooth(tier: u32, cls: u32) {
    if cls < 256 && tier < 256 {
        SMOOTH_TIER.store(tier, Ordering::Relaxed);
        ROAD_CLASSES[cls as usize / 32].fetch_or(1 << (cls % 32), Ordering::Relaxed);
    }
}

/// Clear all stroke masks and disable smoothing.
#[unsafe(no_mangle)]
pub extern "C" fn td_clear_masks() {
    SMOOTH_TIER.store(u32::MAX, Ordering::Relaxed);
    for w in &ROAD_CLASSES {
        w.store(0, Ordering::Relaxed);
    }
    for w in &DASHED_MASK {
        w.store(0, Ordering::Relaxed);
    }
    for w in &OFFSET_MASK {
        w.store(0, Ordering::Relaxed);
    }
}

/// Marks `(cls, bucket)` as having a dashed stroke layer (`cls < 256`, `bucket < 16`).
#[unsafe(no_mangle)]
pub extern "C" fn td_set_dashed(cls: u32, bucket: u32) {
    if cls < 256 && bucket < 16 {
        let key = ((cls as usize) << 4) | (bucket as usize);
        DASHED_MASK[key >> 5].fetch_or(1u32 << (key & 31), Ordering::Relaxed);
    }
}

/// Marks `(cls, bucket)` as having an offset stroke layer (`cls < 256`, `bucket < 16`).
#[unsafe(no_mangle)]
pub extern "C" fn td_set_offset(cls: u32, bucket: u32) {
    if cls < 256 && bucket < 16 {
        let key = ((cls as usize) << 4) | (bucket as usize);
        OFFSET_MASK[key >> 5].fetch_or(1u32 << (key & 31), Ordering::Relaxed);
    }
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
    // Triangle indices still address the original points. Only the renderer
    // outputs need space for additional, subdivided road lines.
    let old_draw = MAX_DRAW_POINTS.load(Ordering::Relaxed);
    let factor = if SMOOTH_TIER.load(Ordering::Relaxed) == u32::MAX {
        1
    } else {
        1 + crate::smooth::MAX_SEGMENTS
    };
    let Some(draw) = points.checked_mul(factor).map(|d| d.max(old_draw)) else {
        return 0;
    };
    if base != 0
        && draw == old_draw
        && in_bytes == old_in
        && points == old_points
        && max == old_max
        && features == old_features
    {
        return 1;
    }
    let l = layout(
        in_bytes as u64,
        points as u64,
        max as u64,
        features as u64,
        draw as u64,
    );
    match region(l.end) {
        Some(b) => {
            BASE.store(b, Ordering::Relaxed);
            IN_BYTES.store(in_bytes, Ordering::Relaxed);
            MAX_POINTS.store(points, Ordering::Relaxed);
            MAX_DRAW_POINTS.store(draw, Ordering::Relaxed);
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

fn current_layout() -> Option<(usize, Layout)> {
    let base = BASE.load(Ordering::Relaxed);
    if base == 0 {
        return None;
    }
    let l = layout(
        IN_BYTES.load(Ordering::Relaxed) as u64,
        MAX_POINTS.load(Ordering::Relaxed) as u64,
        MAX_INDICES.load(Ordering::Relaxed) as u64,
        MAX_FEATURES.load(Ordering::Relaxed) as u64,
        MAX_DRAW_POINTS.load(Ordering::Relaxed) as u64,
    );
    Some((base, l))
}

/// The point output arena (null before the first successful [`td_reserve`]).
#[unsafe(no_mangle)]
pub extern "C" fn td_points() -> *mut f32 {
    match current_layout() {
        Some((base, l)) => (base + l.points as usize) as *mut f32,
        None => core::ptr::null_mut(),
    }
}

/// The index output arena.
#[unsafe(no_mangle)]
pub extern "C" fn td_indices() -> *mut u8 {
    match current_layout() {
        Some((base, l)) => (base + l.indices as usize) as *mut u8,
        None => core::ptr::null_mut(),
    }
}

/// The expanded v3 group records (`9 * td_group_count()` `u32`s).
#[unsafe(no_mangle)]
pub extern "C" fn td_groups() -> *const u32 {
    match current_layout() {
        Some((base, l)) => (base + l.groups as usize) as *const u32,
        None => core::ptr::null(),
    }
}

/// Original point ranges before smoothing (two u32 per group).
#[unsafe(no_mangle)]
pub extern "C" fn td_source_ranges() -> *const u32 {
    match current_layout() {
        Some((base, l)) => (base + l.source_ranges as usize) as *const u32,
        None => core::ptr::null(),
    }
}

/// Per-group tight bounding boxes (`4 * td_group_count()` `f32`s: min_x, min_y, max_x, max_y).
#[unsafe(no_mangle)]
pub extern "C" fn td_group_boxes() -> *const f32 {
    match current_layout() {
        Some((base, l)) => (base + l.group_boxes as usize) as *const f32,
        None => core::ptr::null(),
    }
}

/// Per-group shifts into `td_distances()` (`i32::MIN` when not dashed).
#[unsafe(no_mangle)]
pub extern "C" fn td_group_dist_shifts() -> *const i32 {
    match current_layout() {
        Some((base, l)) => (base + l.group_dist_shifts as usize) as *const i32,
        None => core::ptr::null(),
    }
}

/// Per-group `(slice_first, slice_count)` into `td_offset_slices()` (`2 * td_group_count()` `u32`s).
#[unsafe(no_mangle)]
pub extern "C" fn td_group_offset_ranges() -> *const u32 {
    match current_layout() {
        Some((base, l)) => (base + l.group_offset_ranges as usize) as *const u32,
        None => core::ptr::null(),
    }
}

/// Packed `(s, total_len)` distances for dashed groups (`2 * td_dist_count()` `f32`s, row-padded).
#[unsafe(no_mangle)]
pub extern "C" fn td_distances() -> *const f32 {
    match current_layout() {
        Some((base, l)) => (base + l.distances as usize) as *const f32,
        None => core::ptr::null(),
    }
}

/// Packed wrapped closed-ring points (`2 * td_offset_point_count()` `f32`s, row-padded).
#[unsafe(no_mangle)]
pub extern "C" fn td_offset_points() -> *const f32 {
    match current_layout() {
        Some((base, l)) => (base + l.offset_points as usize) as *const f32,
        None => core::ptr::null(),
    }
}

/// Offset slice descriptors (`4 * td_offset_slice_count()` `u32`s: wrapped, first, count, orig_first).
#[unsafe(no_mangle)]
pub extern "C" fn td_offset_slices() -> *const u32 {
    match current_layout() {
        Some((base, l)) => (base + l.offset_slices as usize) as *const u32,
        None => core::ptr::null(),
    }
}

/// Number of unpacked points from the last successful decode (or required points on `NEED_RESERVE`).
#[unsafe(no_mangle)]
pub extern "C" fn td_point_count() -> u32 {
    POINT_COUNT.load(Ordering::Relaxed)
}

/// Number of indices from the last successful decode (or required indices on `NEED_RESERVE`).
#[unsafe(no_mangle)]
pub extern "C" fn td_index_count() -> u32 {
    INDEX_COUNT.load(Ordering::Relaxed)
}

/// Bytes per index of the last successful decode: 2 or 4 (0 after an error or before any decode).
#[unsafe(no_mangle)]
pub extern "C" fn td_index_bytes() -> u32 {
    INDEX_BYTES.load(Ordering::Relaxed)
}

/// Number of features of the last decoded v3 chunk (or required features on `NEED_RESERVE`).
#[unsafe(no_mangle)]
pub extern "C" fn td_feature_count() -> u32 {
    FEATURE_COUNT.load(Ordering::Relaxed)
}

/// Number of groups of the last decoded v3 chunk.
#[unsafe(no_mangle)]
pub extern "C" fn td_group_count() -> u32 {
    GROUP_COUNT.load(Ordering::Relaxed)
}

/// Geometry prefix byte length of the last decoded v3 chunk.
#[unsafe(no_mangle)]
pub extern "C" fn td_prefix_len() -> u32 {
    PREFIX_LEN.load(Ordering::Relaxed)
}

/// Tier of the last decoded v3 chunk.
#[unsafe(no_mangle)]
pub extern "C" fn td_tier() -> u32 {
    TIER.load(Ordering::Relaxed)
}

/// X origin (Mercator metres) of the last decoded v3 chunk.
#[unsafe(no_mangle)]
pub extern "C" fn td_origin_x() -> f64 {
    load_f64(&ORIGIN_X_LO, &ORIGIN_X_HI)
}

/// Y origin (Mercator metres) of the last decoded v3 chunk.
#[unsafe(no_mangle)]
pub extern "C" fn td_origin_y() -> f64 {
    load_f64(&ORIGIN_Y_LO, &ORIGIN_Y_HI)
}

/// Number of distance texels written to `td_distances()`.
#[unsafe(no_mangle)]
pub extern "C" fn td_dist_count() -> u32 {
    DIST_COUNT.load(Ordering::Relaxed)
}

/// Number of wrapped closed-ring points written to `td_offset_points()`.
#[unsafe(no_mangle)]
pub extern "C" fn td_offset_point_count() -> u32 {
    OFFSET_POINT_COUNT.load(Ordering::Relaxed)
}

/// Number of slice records written to `td_offset_slices()`.
#[unsafe(no_mangle)]
pub extern "C" fn td_offset_slice_count() -> u32 {
    OFFSET_SLICE_COUNT.load(Ordering::Relaxed)
}

/// Four u32 per marked line: membership, group, first draw point, count.
#[unsafe(no_mangle)]
pub extern "C" fn td_route_ranges() -> *const u32 {
    match current_layout() {
        Some((base, l)) => (base + l.route_ranges as usize) as *const u32,
        None => core::ptr::null(),
    }
}

#[unsafe(no_mangle)]
/// Number of four-word records in td_route_ranges().
pub extern "C" fn td_route_count() -> u32 {
    ROUTE_COUNT.load(Ordering::Relaxed)
}

fn clear_outputs() {
    ROUTE_COUNT.store(0, Ordering::Relaxed);
    POINT_COUNT.store(0, Ordering::Relaxed);
    INDEX_COUNT.store(0, Ordering::Relaxed);
    INDEX_BYTES.store(0, Ordering::Relaxed);
    FEATURE_COUNT.store(0, Ordering::Relaxed);
    GROUP_COUNT.store(0, Ordering::Relaxed);
    PREFIX_LEN.store(0, Ordering::Relaxed);
    TIER.store(0, Ordering::Relaxed);
    DIST_COUNT.store(0, Ordering::Relaxed);
    OFFSET_POINT_COUNT.store(0, Ordering::Relaxed);
    OFFSET_SLICE_COUNT.store(0, Ordering::Relaxed);
}

/// Smooth a single planner polyline (interleaved f32 xy at td_input) for
/// display only. Return the number of vertices at td_points and the same
/// number of distance pairs at td_distances, or a negative error code.
#[unsafe(no_mangle)]
pub extern "C" fn td_smooth_line(count: u32) -> i32 {
    clear_outputs();
    let n = count as usize;
    let Some((base, l)) = current_layout() else {
        return Error::Arg.code();
    };
    if n < 2 || n > IN_BYTES.load(Ordering::Relaxed) / 8 {
        return Error::Arg.code();
    }
    let cap = MAX_DRAW_POINTS.load(Ordering::Relaxed);
    if n > cap / crate::smooth::MAX_SEGMENTS {
        return Error::Output.code();
    }
    // SAFETY: td_reserve aligns the three disjoint arenas. The checks
    // above bound the input and both outputs by the reserved sizes.
    let (src, dst, distances) = unsafe {
        (
            core::slice::from_raw_parts(base as *const f32, 2 * n),
            core::slice::from_raw_parts_mut((base + l.points as usize) as *mut f32, 2 * cap),
            core::slice::from_raw_parts_mut((base + l.distances as usize) as *mut f32, 2 * cap),
        )
    };
    let written = crate::smooth::line(src, dst);
    crate::chunk_v3::arc_lengths(&dst[..2 * written], &mut distances[..2 * written]);
    POINT_COUNT.store(written as u32, Ordering::Relaxed);
    DIST_COUNT.store(written as u32, Ordering::Relaxed);
    written as i32
}

/// Decodes the chunk in the first `chunk_len` bytes of the input arena into
/// the output arena. The number of indices, or a negative error code
/// ([`crate::Error::code`]).
#[unsafe(no_mangle)]
pub extern "C" fn td_decode(chunk_len: u32) -> i32 {
    clear_outputs();
    match decode_arenas(chunk_len as usize, None) {
        Ok(n) => n as i32,
        Err(code) => code,
    }
}

/// Decodes a format-3 geometry prefix of `chunk_len` bytes, checking that its
/// prefix length equals `chunk_len` and its point and feature counts match
/// `expected_points` and `expected_features` (from the manifest). Returns the
/// number of indices (`>= 0`), [`NEED_RESERVE`] (`-12`) if the chunk requires
/// larger output arenas (with required counts stored in `td_point_count`,
/// `td_index_count`, `td_feature_count`), or a negative [`crate::Error::code`].
#[unsafe(no_mangle)]
pub extern "C" fn td_decode_v3(
    chunk_len: u32,
    expected_points: u32,
    expected_features: u32,
) -> i32 {
    clear_outputs();
    match decode_arenas(
        chunk_len as usize,
        Some((expected_points as usize, expected_features as usize)),
    ) {
        Ok(n) => n as i32,
        Err(code) => code,
    }
}

fn decode_arenas(chunk_len: usize, expect_v3: Option<(usize, usize)>) -> Result<usize, i32> {
    let base = BASE.load(Ordering::Relaxed);
    let in_bytes = IN_BYTES.load(Ordering::Relaxed);
    let max_points = MAX_POINTS.load(Ordering::Relaxed);
    let max = MAX_INDICES.load(Ordering::Relaxed);
    let max_features = MAX_FEATURES.load(Ordering::Relaxed);
    let draw = MAX_DRAW_POINTS.load(Ordering::Relaxed);
    if base == 0 || chunk_len > in_bytes {
        return Err(Error::Arg.code());
    }
    let l = layout(
        in_bytes as u64,
        max_points as u64,
        max as u64,
        max_features as u64,
        draw as u64,
    );
    let gl = groups_len(in_bytes as u64) as usize;
    let max_groups = gl / 9;
    let at = |off: u64| base + off as usize;
    // SAFETY: the region is `l.end` bytes from `base`, reserved by
    // `td_reserve` (and not freed or moved since: only `td_reserve` changes
    // it). The arenas are disjoint ranges of it (`layout`: each slice below is
    // at most its arena's length); the output and scratch ones start at
    // multiples of 64 from `base`, itself 8-aligned (natively) or 64
    // KiB-aligned (wasm32), so the `u32` and `f32` views are aligned.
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
        source_ranges,
        group_boxes,
        group_dist_shifts,
        group_offset_ranges,
        distances,
        offset_points,
        offset_slices,
        route_ranges,
    ) = unsafe {
        (
            core::slice::from_raw_parts(at(0) as *const u8, chunk_len),
            core::slice::from_raw_parts_mut(
                at(l.points) as *mut f32,
                2 * (draw + ROW_PAD as usize),
            ),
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
            core::slice::from_raw_parts_mut(at(l.groups) as *mut u32, gl),
            core::slice::from_raw_parts_mut(at(l.source_ranges) as *mut u32, 2 * max_groups),
            core::slice::from_raw_parts_mut(at(l.group_boxes) as *mut f32, 4 * max_groups),
            core::slice::from_raw_parts_mut(at(l.group_dist_shifts) as *mut i32, max_groups),
            core::slice::from_raw_parts_mut(at(l.group_offset_ranges) as *mut u32, 2 * max_groups),
            core::slice::from_raw_parts_mut(
                at(l.distances) as *mut f32,
                2 * (draw + ROW_PAD as usize),
            ),
            core::slice::from_raw_parts_mut(
                at(l.offset_points) as *mut f32,
                2 * offset_points_cap(draw as u64) as usize,
            ),
            core::slice::from_raw_parts_mut(
                at(l.offset_slices) as *mut u32,
                4 * offset_slices_cap(max_points as u64) as usize,
            ),
            core::slice::from_raw_parts_mut(at(l.route_ranges) as *mut u32, 4 * max_features),
        )
    };
    if input.len() < 12 {
        return Err(Error::Arg.code());
    }
    let is_v3 = matches!(
        u32::from_le_bytes(input[8..12].try_into().unwrap()),
        crate::chunk_v3::VERSION | crate::chunk_v3::ROUTE_VERSION
    );
    if is_v3 {
        let chunk = crate::chunk_v3::ChunkV3::parse(input, groups).map_err(Error::code)?;
        if let Some((exp_pts, exp_feats)) = expect_v3 {
            if chunk.prefix_len() != chunk_len
                || chunk.points() != exp_pts
                || chunk.feature_count() != exp_feats
            {
                return Err(Error::Mismatch.code());
            }
            if chunk.points() > max_points
                || chunk.index_count() > max
                || chunk.feature_count() > max_features
            {
                POINT_COUNT.store(chunk.points() as u32, Ordering::Relaxed);
                INDEX_COUNT.store(chunk.index_count() as u32, Ordering::Relaxed);
                FEATURE_COUNT.store(chunk.feature_count() as u32, Ordering::Relaxed);
                return Err(NEED_RESERVE);
            }
        }
        let dashed_mask = load_mask(&DASHED_MASK);
        let offset_mask = load_mask(&OFFSET_MASK);
        let roads = ROAD_CLASSES.each_ref().map(|w| w.load(Ordering::Relaxed));
        let smooth = expect_v3.is_some() && chunk.tier() == SMOOTH_TIER.load(Ordering::Relaxed);
        let ng = chunk.group_count();
        let mut smooth_counts = smooth.then(|| [0; crate::chunk_v3::MAX_GROUPS]);
        let mut aux = crate::chunk_v3::PointsAux {
            route_ranges,
            smoothing: smooth_counts.as_mut().map(|counts| (&roads, counts)),
            group_boxes,
            group_dist_shifts,
            group_offset_ranges,
            dashed_mask: &dashed_mask,
            offset_mask: &offset_mask,
            distances,
            offset_points,
            offset_slices,
        };
        let counts = chunk
            .decode_points_ex(
                points, feat_point, part_lens, extra, values, quot, escm, &mut aux,
            )
            .map_err(Error::code)?;
        pad_rg32f(points, counts.points, ROW_PAD as usize);
        pad_rg32f(
            aux.distances,
            counts.dist_points,
            distances_width(counts.dist_points),
        );
        pad_rg32f(
            aux.offset_points,
            counts.offset_points,
            distances_width(counts.offset_points),
        );
        let n = chunk
            .decode_indices(feat_point, indices, walk, stack)
            .map_err(Error::code)?;
        POINT_COUNT.store(counts.points as u32, Ordering::Relaxed);
        INDEX_COUNT.store(n as u32, Ordering::Relaxed);
        INDEX_BYTES.store(chunk.index_bytes() as u32, Ordering::Relaxed);
        FEATURE_COUNT.store(chunk.feature_count() as u32, Ordering::Relaxed);
        GROUP_COUNT.store(chunk.group_count() as u32, Ordering::Relaxed);
        PREFIX_LEN.store(chunk.prefix_len() as u32, Ordering::Relaxed);
        TIER.store(chunk.tier(), Ordering::Relaxed);
        store_f64(&ORIGIN_X_LO, &ORIGIN_X_HI, chunk.origin_x());
        store_f64(&ORIGIN_Y_LO, &ORIGIN_Y_HI, chunk.origin_y());
        ROUTE_COUNT.store(counts.route_count as u32, Ordering::Relaxed);
        DIST_COUNT.store(counts.dist_points as u32, Ordering::Relaxed);
        OFFSET_POINT_COUNT.store(counts.offset_points as u32, Ordering::Relaxed);
        OFFSET_SLICE_COUNT.store(counts.offset_slices as u32, Ordering::Relaxed);
        // Keep the original groups intact until triangle decoding has finished.
        let mut first = chunk.points() as u32;
        for (src, g) in source_ranges
            .chunks_exact_mut(2)
            .zip(groups.chunks_exact(9))
            .take(ng)
        {
            src.copy_from_slice(&g[3..5]);
        }
        if let Some(ref sizes) = smooth_counts {
            for (g, &count) in groups.chunks_exact_mut(9).zip(&sizes[..ng]) {
                if count != 0 {
                    g[3] = first.to_le();
                    g[4] = count.to_le();
                    first += count;
                }
            }
        }
        Ok(n)
    } else if expect_v3.is_some() {
        Err(Error::Container.code())
    } else {
        let chunk = crate::Chunk::parse(input).map_err(Error::code)?;
        let n = chunk
            .decode_bytes(indices, walk, stack)
            .map_err(Error::code)?;
        POINT_COUNT.store(0, Ordering::Relaxed);
        INDEX_COUNT.store(n as u32, Ordering::Relaxed);
        INDEX_BYTES.store(chunk.index_bytes() as u32, Ordering::Relaxed);
        Ok(n)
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
        MAX_DRAW_POINTS.load(Ordering::Relaxed) as u64,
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
        MAX_DRAW_POINTS.load(Ordering::Relaxed) as u64,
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
            let draw = p * 5;
            let l = layout(i, p, n, f, draw);
            let s = super::scratch_len(n as usize) as u64;
            let gl = super::groups_len(i);
            let mg = gl / 9;
            let arenas = [
                (0, i),
                (l.points, 8 * (draw + super::ROW_PAD)),
                (l.indices, 4 * n),
                (l.feat_point, 4 * f),
                (l.extra, 4 * f),
                (l.part_lens, 4 * p),
                (l.values, 8 * p),
                (l.quot, super::quot_len(p)),
                (l.escm, 4 * super::escm_len(p)),
                (l.walk, 4 * s),
                (l.stack, 4 * s),
                (l.groups, 4 * gl),
                (l.source_ranges, 8 * mg),
                (l.group_boxes, 16 * mg),
                (l.group_dist_shifts, 4 * mg),
                (l.group_offset_ranges, 8 * mg),
                (l.distances, 8 * (draw + super::ROW_PAD)),
                (l.offset_points, 8 * super::offset_points_cap(draw)),
                (l.offset_slices, 16 * super::offset_slices_cap(p)),
                (l.route_ranges, 16 * f),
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
