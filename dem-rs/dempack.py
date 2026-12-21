"""Shared Web Mercator tile addressing and DEMPACK2 assembly."""

import hashlib
import io
import math
import os
from pathlib import Path
import struct
import tempfile
from bisect import bisect_right

HEADER = struct.Struct("<8sBBHBBHIIQQQIIQ")
PAGE = 1024
LIMIT = (4**16 - 1) // 3  # all possible z0..z15 Web Mercator tiles (< 2^32)
MAX_LAT = math.degrees(math.atan(math.sinh(math.pi)))
LATITUDE_CAPS = {11: 75.0, 12: 60.0}


def part_path(base, part):
    """Return the path/URL/key for part `part` (0 = base, >=1 inserts .%03d before ext)."""
    if part <= 0:
        return base
    if isinstance(base, Path):
        if base.suffix:
            return base.with_name(f"{base.stem}.{part:03d}{base.suffix}")
        return base.with_name(f"{base.name}.{part:03d}")
    cut = len(base)
    for ch in ("?", "#"):
        idx = base.find(ch)
        if idx != -1 and idx < cut:
            cut = idx
    path, suffix = base[:cut], base[cut:]
    slash = path.rfind("/")
    dot = path.rfind(".")
    tag = f".{part:03d}"
    if dot > slash + 1:
        path = path[:dot] + tag + path[dot:]
    else:
        path = path + tag
    return path + suffix


def part_of(parts, offset):
    """Return (part_index, part_base_offset) for virtual byte `offset`."""
    p = bisect_right(parts, offset)
    return p, (0 if p == 0 else parts[p - 1])


def part_end(parts, total, p):
    """Virtual exclusive end offset of part `p`."""
    return parts[p] if p < len(parts) else total


def tile_id(z, x, y):
    """XYZ (north at y=0), Hilbert order starting NW, SW, SE, NE at z1."""
    d = (4**z - 1) // 3
    for bit in reversed(range(z)):
        s = 1 << bit
        rx, ry = int(bool(x & s)), int(bool(y & s))
        d += s * s * ((3 * rx) ^ ry)
        if not ry:
            if rx:
                x, y = s - 1 - x, s - 1 - y
            x, y = y, x
    return d


def extent(bbox, z):
    west, south, east, north = bbox
    n = 2**z

    def row(lat):
        return n * (1 - math.asinh(math.tan(math.radians(lat))) / math.pi) / 2

    return (math.floor(n * (west + 180) / 360), math.floor(row(north)),
            math.ceil(n * (east + 180) / 360), math.ceil(row(south)))


def region_bounds(bbox, lo, hi, *, latitude_caps=None):
    w, s, e, n = bbox
    if not (-180 <= w < e <= 180 and -MAX_LAT < s < n < MAX_LAT):
        raise ValueError("invalid Web Mercator bounds")
    if not 0 <= lo <= hi <= 15:
        raise ValueError("expected 0 <= min-zoom <= max-zoom <= 15")
    requested = {}
    for z in range(lo, hi + 1):
        l, t, r, b = extent(bbox, z)
        if latitude_caps and z in latitude_caps:
            cap = latitude_caps[z]
            _, ct, _, cb = extent((-180, -cap, 180, cap), z)
            t, b = max(t, ct), min(b, cb)
            if t >= b:
                l = t = r = b = 0
        requested[z] = (l, t, r, b)
    if not any(l < r and t < b for l, t, r, b in requested.values()):
        raise ValueError("region has no tiles within latitude caps")
    if sum((r-l)*(b-t) for l, t, r, b in requested.values()) > LIMIT:
        raise ValueError(f"region exceeds {LIMIT} tiles, reduce bounds or zoom")
    return requested


def stage_tiles(data, blobs):
    """Write unique D1 payloads once in arrival order, retaining only metadata."""
    index = {}
    candidates = {}
    for key, blob in blobs:
        if key in index:
            raise ValueError(f"duplicate DEM tile ID {key}")
        if len(index) >= LIMIT:
            raise ValueError(f"region exceeds {LIMIT} tiles")
        if blob[1] & 1:
            index[key] = (1 << 63) | int.from_bytes(blob[8:12], "little")
            continue
        size = len(blob)
        if size >= 1 << 19:
            raise ValueError("D1 blob exceeds 19-bit length")
        digest = hashlib.sha256(blob).digest()[:16]
        # Never merge unequal payloads solely because their store keys match.
        positions = candidates.setdefault((digest, size), [])
        for pos in positions:
            data.seek(pos)
            if data.read(size) == blob:
                break
        else:
            pos = data.seek(0, os.SEEK_END)
            data.write(blob)
            positions.append(pos)
        index[key] = (pos, size, digest)
    return index


def directory_layout(runs, page_size=None):
    """Return the number of pages and the starts of the leaves and payloads."""
    if page_size is None:
        page_size = PAGE
    pages = (runs+page_size-1)//page_size
    leaves = HEADER.size + pages * 32
    start = leaves + runs * 36
    return pages, leaves, start


def footprint_field(bounds, hi):
    """Optional sparse overlay rectangle, half-open XYZ at the maximum zoom."""
    if bounds is None:
        return 0
    l, t, r, b = bounds
    if not (0 <= l < r <= 1 << hi and 0 <= t < b <= 1 << hi):
        raise ValueError("invalid sparse overlay footprint")
    return l | t << 16 | r << 32 | b << 48


def write_directory(out, lo, hi, count, entries, hashes, length, footprint=None):
    """Write a unified paged DEMPACK2 directory with self-verifying leaves."""
    if not count or not entries:
        raise ValueError("empty DEM pack")
    page_size = PAGE
    runs = len(entries)
    pages, leaves, start = directory_layout(runs, page_size)
    out.write(HEADER.pack(b"DEMPACK2", lo, hi, 256, 2, 0, page_size,
                          pages, runs, leaves, start, length, count, len(hashes)//16,
                          footprint_field(footprint, hi)))

    # Each leaf carries the global blob index and content key, including
    # references to payloads first encountered in a different leaf.
    def leaf(rows):
        buf = bytearray()
        for key, run, ref, index in rows:
            digest = hashes[index*16:index*16+16] if index is not None else bytes(16)
            buf.extend(struct.pack("<IIQI16s", key, run, ref, index or 0, digest))
        return buf

    for i in range(0, runs, page_size):
        rows = entries[i:i+page_size]
        buf = leaf(rows)
        end = rows[-1][0] + rows[-1][1]
        out.write(struct.pack("<IIII16s", rows[0][0], end, i, len(rows),
                              hashlib.sha256(buf).digest()[:16]))
    for i in range(0, runs, page_size):
        out.write(leaf(entries[i:i+page_size]))


def write_archive(out, blobs, lo, hi, *, scratch=None, footprint=None):
    """Assemble DEMPACK2 in Hilbert order from a single pass over arbitrary input."""
    with tempfile.TemporaryFile(dir=scratch) as data:
        index = stage_tiles(data, blobs)
        write_indexed(out, data, index, lo, hi, footprint=footprint)


class Layout:
    """Assign output offsets and merge runs as tiles arrive in Hilbert order."""

    def __init__(self):
        self.entries = []
        self.offsets = {}
        self.hashes = bytearray()
        self.length = 0
        self.count = 0

    def add(self, key, ref):
        ordinal = None
        if isinstance(ref, tuple):
            pos, size, digest = ref
            # First occurrence in sorted order determines both the
            # payload offset and the position in the store key table.
            if pos in self.offsets:
                ref, ordinal = self.offsets[pos]
                if ref >> 44 != size or self.hashes[ordinal*16:ordinal*16+16] != digest:
                    raise ValueError("inconsistent DEM payload reference")
            else:
                ref, ordinal = self.length | size << 44, len(self.offsets)
                self.offsets[pos] = ref, ordinal
                self.hashes.extend(digest)
                self.length += size
        entries = self.entries
        if entries and entries[-1][0]+entries[-1][1] == key and entries[-1][2] == ref:
            entries[-1][1] += 1
        else:
            entries.append([key, 1, ref, ordinal])
        self.count += 1


def write_indexed(out, data, index, lo, hi, *, verify=False, footprint=None):
    """Copy unique payloads from a staging file or an existing pack."""
    if not index:
        raise ValueError("empty DEM pack")
    layout = Layout()
    for key in sorted(index):
        layout.add(key, index[key])
    write_directory(out, lo, hi, layout.count, layout.entries, layout.hashes, layout.length, footprint)
    for pos, (ref, ordinal) in layout.offsets.items():
        data.seek(pos)
        size = ref >> 44
        blob = data.read(size)
        if len(blob) != size:
            raise OSError("truncated staged D1 tile")
        if verify and hashlib.sha256(blob).digest()[:16] != layout.hashes[ordinal*16:ordinal*16+16]:
            raise ValueError("DEM payload checksum mismatch")
        out.write(blob)


def archive(blobs, lo, hi, *, footprint=None):
    """Convenience wrapper for small in-memory packs."""
    out = io.BytesIO()
    write_archive(out, blobs, lo, hi, footprint=footprint)
    return out.getvalue()


def hilbert_runs(z, left, top, right, bottom):
    """Return sorted, merged (start, count) Hilbert tile ID runs for [left, right) x [top, bottom)."""
    if left >= right or top >= bottom:
        return []
    n = 1 << z
    if not (0 <= left < right <= n and 0 <= top < bottom <= n):
        raise ValueError(f"rectangle out of range for z{z}")
    zoom_base = (4**z - 1) // 3
    spans = []

    def visit(cx, cy, k):
        size = 1 << k
        x0, y0 = cx << k, cy << k
        x1, y1 = x0 + size, y0 + size
        if x1 <= left or x0 >= right or y1 <= top or y0 >= bottom:
            return
        if left <= x0 and x1 <= right and top <= y0 and y1 <= bottom:
            parent_z = z - k
            parent_local = tile_id(parent_z, cx, cy) - (4**parent_z - 1) // 3
            spans.append((zoom_base + (parent_local << (2 * k)), 1 << (2 * k)))
            return
        nk = k - 1
        cx2, cy2 = cx << 1, cy << 1
        visit(cx2, cy2, nk)
        visit(cx2, cy2 + 1, nk)
        visit(cx2 + 1, cy2, nk)
        visit(cx2 + 1, cy2 + 1, nk)

    visit(0, 0, z)
    spans.sort()
    merged = []
    for start, count in spans:
        if merged and merged[-1][0] + merged[-1][1] == start:
            merged[-1][1] += count
        else:
            merged.append([start, count])
    return [(s, c) for s, c in merged]


def write_flat_archive(out, bounds, value=0.0, *, footprint=None):
    """Write a canonical DEMPACK2 whose every tile is constant `value` in O(perimeter) time."""
    non_empty = sorted(z for z, (l, t, r, b) in bounds.items() if l < r and t < b)
    if not non_empty:
        raise ValueError("empty DEM pack")
    val = 0.0 if value == 0.0 else float(value)
    if not math.isfinite(val):
        raise ValueError("flat fill value must be finite")
    ref = (1 << 63) | struct.unpack("<I", struct.pack("<f", val))[0]
    entries = []
    count = 0
    for z in non_empty:
        l, t, r, b = bounds[z]
        for start, run in hilbert_runs(z, l, t, r, b):
            if entries and entries[-1][0] + entries[-1][1] == start and entries[-1][2] == ref:
                entries[-1][1] += run
            else:
                entries.append([start, run, ref, None])
            count += run
    if count > LIMIT:
        raise ValueError(f"region exceeds {LIMIT} tiles")
    write_directory(out, non_empty[0], non_empty[-1], count, entries, b"", 0, footprint=footprint)
    return count
