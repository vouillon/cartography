#!/usr/bin/env python3
"""Extract a rectangular offline region from a local DEMPACK1 without re-encoding."""

import argparse
from bisect import bisect_left
import hashlib
from pathlib import Path
import struct
import tempfile

from dempack import (HEADER, LIMIT, PAGE, RESIDENT_LIMIT, Layout, directory_layout,
                     footprint_field, region_bounds, tile_id, write_indexed)


def check(ok):
    if not ok:
        raise ValueError("invalid or unsupported DEMPACK1 directory")


def read(f, pos, size):
    f.seek(pos)
    data = f.read(size)
    if len(data) != size:
        raise ValueError("truncated DEMPACK1")
    return data


class Directory:
    """Read a small directory in full or only the pages covering the crop."""

    def __init__(self, f):
        self.f = f
        (magic, self.minimum, self.maximum, pitch, gutter, self.flags, pages, root, self.leaves,
         self.data, self.length, self.count, self.unique, rect) = HEADER.unpack(read(f, 0, HEADER.size))
        check(magic == b"DEMPACK1" and pitch == 256 and gutter == 2 and self.flags in (2, 6))
        check(self.minimum <= self.maximum <= 15 and root == HEADER.size)
        self.footprint = None
        if rect:
            self.footprint = tuple((rect >> bit) & 65535 for bit in (0, 16, 32, 48))
            footprint_field(self.footprint, self.maximum)
        check(0 < self.count <= LIMIT and self.unique <= self.count and 0 < pages <= self.count)
        check(self.data+self.length == f.seek(0, 2))
        check(20*self.unique <= self.length <= ((1 << 19)-1)*self.unique)
        if self.flags == 2:
            check(self.count <= RESIDENT_LIMIT and pages <= 64 and self.leaves == root+16*pages)
            runs = self.data-self.leaves-16*self.unique
            check(16*pages <= runs <= 16*self.count)
        else:
            check(self.leaves == root+32*pages)
            check(36*pages <= self.data-self.leaves <= 36*self.count)

        self.low, self.high = (4**self.minimum-1)//3, (4**(self.maximum+1)-1)//3
        self.prefix = read(f, root, self.leaves-root)

    def small_runs(self):
        # Small directories assign content keys in first-reference order.
        # Scan all their runs, even if the first use lies outside the crop.
        keys = read(self.f, self.data-16*self.unique, 16*self.unique)
        seen = {}
        cursor = total = next_offset = 0
        for first, offset, length, n in struct.iter_unpack("<IIII", self.prefix):
            check(offset == cursor and 0 < n <= 1024 and length == n*16)
            cursor += length
            check(self.leaves+cursor <= self.data-16*self.unique)
            page = read(self.f, self.leaves+offset, length)
            for i, (start, run, ref) in enumerate(struct.iter_unpack("<IIQ", page)):
                check(i or start == first)
                total += run
                digest = None
                if not ref >> 63:
                    pos, size = ref & ((1 << 44)-1), ref >> 44
                    if pos not in seen:
                        check(pos == next_offset and len(seen) < self.unique)
                        next_offset += size
                        seen[pos] = size, len(seen)
                    stored, index = seen[pos]
                    check(stored == size)
                    digest = keys[16*index:16*index+16]
                yield start, run, ref, digest
        check(self.leaves+cursor == self.data-16*self.unique and total == self.count)
        check(next_offset == self.length and len(seen) == self.unique)

    def paged_runs(self, wanted):
        # The paged directory carries content keys in each leaf, so unrelated
        # pages need no I/O, even when two pages share the same payload.
        low = self.low
        cursor = 0
        for first, stop, offset, size, key in struct.iter_unpack("<IIII16s", self.prefix):
            check(low <= first < stop <= self.high and offset == cursor)
            check(0 < size <= PAGE*36 and size % 36 == 0)
            low = stop
            cursor += size
            check(self.leaves+cursor <= self.data)
            i = bisect_left(wanted, first)
            if i == len(wanted) or wanted[i] >= stop:
                continue
            page = read(self.f, self.leaves+offset, size)
            if hashlib.sha256(page).digest()[:16] != key:
                raise ValueError("DEM page checksum mismatch")
            end = first
            for i, (start, run, ref, index, digest) in enumerate(struct.iter_unpack("<IIQI16s", page)):
                check((i or start == first) and start >= end and start+run <= stop and run <= self.count)
                check(index == 0 if ref >> 63 else index < self.unique)
                end = start+run
                yield start, run, ref, digest
            check(end == stop)
        check(self.leaves+cursor == self.data)

    def crop_footprint(self, bbox, hi):
        if self.footprint is None:
            return None
        a, b, c, d = self.footprint
        scale = 1 << (self.maximum-hi)
        l, t, r, bottom = region_bounds(bbox, hi, hi)[hi]
        left, top = max(l, a//scale), max(t, b//scale)
        right, end = min(r, (c+scale-1)//scale), min(bottom, (d+scale-1)//scale)
        if left >= right or top >= end:
            raise ValueError("requested region is outside the sparse overlay footprint")
        return left, top, right, end

    def select(self, bbox, lo, hi, *, allow_sparse=False):
        lo = self.minimum if lo is None else lo
        hi = self.maximum if hi is None else hi
        if not self.minimum <= lo <= hi <= self.maximum:
            raise ValueError(f"requested zooms must be within z{self.minimum}–{self.maximum}")
        bounds = region_bounds(bbox, lo, hi)
        sparse = allow_sparse and self.footprint is not None
        if sparse:
            self.crop_footprint(bbox, hi)
        elif sum((r-l)*(b-t) for l, t, r, b in bounds.values()) > self.count:
            raise ValueError("source pack does not cover the requested region")
        wanted = sorted(tile_id(z, x, y) for z, (l, t, r, b) in bounds.items()
                        for y in range(t, b) for x in range(l, r))
        runs = self.small_runs() if self.flags == 2 else self.paged_runs(wanted)
        low = self.low
        index = {}
        for first, run, ref, digest in runs:
            check(low <= first and 0 < run and first+run <= self.high)
            low = first+run
            if ref >> 63:
                # Inline float32. Reject reserved bits and a non-finite exponent.
                check(ref >> 32 == 1 << 31 and ref & 0x7f800000 != 0x7f800000)
                entry = ref
            else:
                pos, size = ref & ((1 << 44)-1), ref >> 44
                check(size >= 20 and pos+size <= self.length)
                entry = self.data+pos, size, digest
            i = bisect_left(wanted, first)
            while i < len(wanted) and wanted[i] < low:
                index[wanted[i]] = entry
                i += 1
        if not index:
            raise ValueError("source pack has no tiles in the requested region")
        if not sparse and len(index) != len(wanted):
            raise ValueError(f"source pack is missing {len(wanted)-len(index)} requested tiles")
        return index, lo, hi


def sizes(source, bbox, lo=None, hi=None):
    """Exact cumulative pack sizes through each zoom, using only the directory."""
    with source.open("rb", buffering=0) as f:
        index, lo, hi = Directory(f).select(bbox, lo, hi, allow_sparse=True)
    # Each zoom occupies a consecutive Hilbert ID range. Keep a single
    # layout so shared payloads and merged runs can span zoom boundaries.
    layout = Layout()
    keys = iter(sorted(index))
    key = next(keys, None)
    for z in range(lo, hi+1):
        stop = (4**(z+1)-1)//3
        while key is not None and key < stop:
            layout.add(key, index[key])
            key = next(keys, None)
        if not layout.count:
            continue
        unique = len(layout.offsets)
        _, _, directory = directory_layout(layout.count, len(layout.entries), unique)
        yield lo, z, layout.count, unique, directory, layout.length


def extract(source, target, bbox, lo=None, hi=None):
    if target.exists() and source.samefile(target):
        raise ValueError("output must differ from the source pack")
    with source.open("rb") as f:
        directory = Directory(f)
        index, lo, hi = directory.select(bbox, lo, hi, allow_sparse=True)
        with tempfile.TemporaryDirectory(dir=target.parent) as scratch:
            tmp = Path(scratch) / target.name
            with tmp.open("wb") as out:
                write_indexed(out, f, index, lo, hi, verify=True,
                              footprint=directory.crop_footprint(bbox, hi))
                size = out.tell()
            tmp.replace(target)
    return len(index), size


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    action = parser.add_mutually_exclusive_group(required=True)
    action.add_argument("--out", type=Path, help="write the selected tiles here")
    action.add_argument("--sizes", action="store_true",
                        help="report exact pack sizes through each zoom without writing a file")
    parser.add_argument("--bbox", nargs=4, type=float, required=True,
                        metavar=("WEST", "SOUTH", "EAST", "NORTH"))
    parser.add_argument("--min-zoom", type=int, help="default to the source minimum")
    parser.add_argument("--max-zoom", type=int, help="default to the source maximum")
    args = parser.parse_args()
    try:
        if args.sizes:
            rows = list(sizes(args.source, args.bbox, args.min_zoom, args.max_zoom))
            print("Zooms        Tiles   Payloads   Directory (B)     Terrain (B)        Pack (B)")
            for lo, hi, count, unique, directory, length in rows:
                zoom = f"z{lo}" if hi == lo else f"z{lo}–{hi}"
                print(f"{zoom:<7} {count:>10,} {unique:>10,} {directory:>15,} "
                      f"{length:>15,} {directory+length:>15,}")
            return
        count, size = extract(args.source, args.out, args.bbox, args.min_zoom, args.max_zoom)
    except (ValueError, OSError) as exc:
        parser.error(str(exc))
    print(f"{args.out}: {count:,} tiles, {size:,} bytes")


if __name__ == "__main__":
    main()
