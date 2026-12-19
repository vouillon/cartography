#!/usr/bin/env python3
"""Extract a rectangular offline region from a local DEMPACK2 without re-encoding."""

import argparse
from bisect import bisect_left
import hashlib
from pathlib import Path
import struct
import tempfile

from dempack import (HEADER, LIMIT, Layout, directory_layout,
                     footprint_field, region_bounds, tile_id, write_indexed)


def check(ok):
    if not ok:
        raise ValueError("invalid or unsupported DEMPACK2 directory")


def read(f, pos, size):
    f.seek(pos)
    data = f.read(size)
    if len(data) != size:
        raise ValueError("truncated DEMPACK2")
    return data


class Directory:
    """Read only the DEMPACK2 directory pages covering the requested crop."""

    def __init__(self, f):
        self.f = f
        (magic, self.minimum, self.maximum, pitch, gutter, self.flags, self.page_size,
         self.pages, self.runs, self.leaves, self.data, self.length, self.count,
         self.unique, rect) = HEADER.unpack(read(f, 0, HEADER.size))
        check(magic == b"DEMPACK2" and pitch == 256 and gutter == 2 and self.flags == 0)
        check(self.minimum <= self.maximum <= 15 and 1 <= self.page_size <= 65535)
        self.footprint = None
        if rect:
            self.footprint = tuple((rect >> bit) & 65535 for bit in (0, 16, 32, 48))
            footprint_field(self.footprint, self.maximum)
        check(0 < self.pages <= self.runs <= self.count <= LIMIT)
        check((self.pages - 1) * self.page_size < self.runs <= self.pages * self.page_size)
        check(self.unique <= self.runs)
        check(self.leaves == HEADER.size + 32 * self.pages)
        check(self.data == self.leaves + 36 * self.runs)
        check(self.data + self.length == f.seek(0, 2))
        check(20 * self.unique <= self.length <= ((1 << 19) - 1) * self.unique)

        self.low, self.high = (4**self.minimum-1)//3, (4**(self.maximum+1)-1)//3
        self.prefix = read(f, HEADER.size, self.leaves - HEADER.size)

    def paged_runs(self, wanted):
        # Each leaf carries content keys, so unrelated pages need no I/O,
        # even when two pages share the same payload.
        low = self.low
        cursor = 0
        for idx, (first, stop, run_offset, run_count, key) in enumerate(struct.iter_unpack("<IIII16s", self.prefix)):
            check(low <= first < stop <= self.high and run_offset == cursor)
            check(run_count == self.page_size if idx + 1 < self.pages else 0 < run_count <= self.page_size)
            low = stop
            cursor += run_count
            check(cursor <= self.runs)
            i = bisect_left(wanted, first)
            if i == len(wanted) or wanted[i] >= stop:
                continue
            page = read(self.f, self.leaves + run_offset * 36, run_count * 36)
            if hashlib.sha256(page).digest()[:16] != key:
                raise ValueError("DEM page checksum mismatch")
            end = first
            for i, (start, run, ref, index, digest) in enumerate(struct.iter_unpack("<IIQI16s", page)):
                check((i or start == first) and start >= end and start+run <= stop and run <= self.count)
                check((index == 0 and digest == bytes(16)) if ref >> 63 else index < self.unique)
                end = start+run
                yield start, run, ref, digest
            check(end == stop)
        check(cursor == self.runs)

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
        low = self.low
        index = {}
        for first, run, ref, digest in self.paged_runs(wanted):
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
        _, _, directory = directory_layout(len(layout.entries))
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
