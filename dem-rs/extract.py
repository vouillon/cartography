#!/usr/bin/env python3
"""Extract a rectangular offline region from a local DEMPACK2 without re-encoding."""

import argparse
from bisect import bisect_left
import hashlib
from pathlib import Path
import struct
import tempfile

from dempack import (HEADER, LIMIT, Layout, directory_layout,
                     footprint_field, part_end, part_of, part_path,
                     region_bounds, tile_id, write_indexed)


def check(ok):
    if not ok:
        raise ValueError("invalid or unsupported DEMPACK2 directory")


def read(f, pos, size):
    f.seek(pos)
    data = f.read(size)
    if len(data) != size:
        raise ValueError("truncated DEMPACK2")
    return data


def _span_fits_part(parts, total, pos, size):
    if not parts or size == 0:
        return pos + size <= total
    p, _ = part_of(parts, pos)
    return pos + size <= part_end(parts, total, p)


class PartReader:
    """File-like virtual byte reader over a single or multi-part DEMPACK2."""

    def __init__(self, f, parts, total):
        self.f = f
        self.parts = list(parts)
        self.total = total
        self._pos = 0
        self._handles = {0: f}
        self._base = Path(f.name) if getattr(f, "name", None) else None

    def _handle(self, p):
        h = self._handles.get(p)
        if h is None:
            if self._base is None:
                raise ValueError("split DEMPACK2 requires a file path on disk")
            h = part_path(self._base, p).open("rb")
            self._handles[p] = h
        return h

    def seek(self, pos, whence=0):
        if whence == 0:
            self._pos = pos
        elif whence == 1:
            self._pos += pos
        elif whence == 2:
            self._pos = self.total + pos
        else:
            raise ValueError(f"unsupported whence {whence}")
        return self._pos

    def read(self, size):
        if size <= 0:
            return b""
        if not self.parts:
            data = read(self.f, self._pos, size)
            self._pos += len(data)
            return data
        p, base = part_of(self.parts, self._pos)
        stop = part_end(self.parts, self.total, p)
        if self._pos + size > stop:
            raise ValueError(f"DEMPACK2 read {self._pos}+{size} crosses part {p} end {stop}")
        data = read(self._handle(p), self._pos - base, size)
        self._pos += len(data)
        return data

    def close(self):
        for p, h in list(self._handles.items()):
            if p != 0:
                h.close()
        self._handles = {0: self.f}

    def __enter__(self):
        return self

    def __exit__(self, *_):
        self.close()


class Directory:
    """Read only the DEMPACK2 directory pages covering the requested crop."""

    def __init__(self, f):
        self.f = f
        (magic, self.minimum, self.maximum, pitch, gutter, self.flags, self.page_size,
         self.pages, self.runs, self.leaves, self.data, self.length, self.count,
         self.unique, rect) = HEADER.unpack(read(f, 0, HEADER.size))
        check(magic == b"DEMPACK2" and pitch == 256 and gutter == 2 and self.flags in (0, 1))
        check(self.minimum <= self.maximum <= 15 and 1 <= self.page_size <= 65535)
        self.footprint = None
        if rect:
            self.footprint = tuple((rect >> bit) & 65535 for bit in (0, 16, 32, 48))
            footprint_field(self.footprint, self.maximum)
        check(0 < self.pages <= self.runs <= self.count <= LIMIT)
        check((self.pages - 1) * self.page_size < self.runs <= self.pages * self.page_size)
        check(self.unique <= self.runs)
        root_end = HEADER.size + 32 * self.pages
        total = self.data + self.length
        if self.flags == 0:
            self.parts = []
            check(self.leaves == root_end)
        else:
            check(self.leaves >= root_end + 16 and (self.leaves - root_end) % 8 == 0)
            table = read(f, root_end, self.leaves - root_end)
            (part_count,) = struct.unpack_from("<Q", table, 0)
            check(1 <= part_count <= 65535 and self.leaves == root_end + 8 + 8 * part_count)
            self.parts = list(struct.unpack_from(f"<{part_count}Q", table, 8))
            prev = self.leaves
            for idx, cut in enumerate(self.parts):
                check((cut >= prev if idx == 0 else cut > prev) and cut < total)
                prev = cut
        check(self.data == self.leaves + 36 * self.runs)
        part0_size = self.parts[0] if self.parts else total
        check(part0_size == f.seek(0, 2))
        check(20 * self.unique <= self.length <= ((1 << 19) - 1) * self.unique)

        self.low, self.high = (4**self.minimum-1)//3, (4**(self.maximum+1)-1)//3
        self.prefix = read(f, HEADER.size, root_end - HEADER.size)
        self.reader = PartReader(f, self.parts, total)

    def close(self):
        self.reader.close()

    def __enter__(self):
        return self

    def __exit__(self, *_):
        self.close()

    def paged_runs(self, wanted):
        # Each leaf carries content keys, so unrelated pages need no I/O,
        # even when two pages share the same payload.
        low = self.low
        cursor = 0
        total = self.data + self.length
        for idx, (first, stop, run_offset, run_count, key) in enumerate(struct.iter_unpack("<IIII16s", self.prefix)):
            check(low <= first < stop <= self.high and run_offset == cursor)
            check(run_count == self.page_size if idx + 1 < self.pages else 0 < run_count <= self.page_size)
            low = stop
            cursor += run_count
            check(cursor <= self.runs)
            i = bisect_left(wanted, first)
            if i == len(wanted) or wanted[i] >= stop:
                continue
            page_off = self.leaves + run_offset * 36
            page_len = run_count * 36
            check(_span_fits_part(self.parts, total, page_off, page_len))
            page = read(self.reader, page_off, page_len)
            if hashlib.sha256(page).digest()[:16] != key:
                raise ValueError("DEM page checksum mismatch")
            end = first
            for i, (start, run, ref, index, digest) in enumerate(struct.iter_unpack("<IIQI16s", page)):
                check((i or start == first) and start >= end and start+run <= stop and run <= self.count)
                check((index == 0 and digest == bytes(16)) if ref >> 63 else index < self.unique)
                if not (ref >> 63):
                    pos, size = ref & ((1 << 44) - 1), ref >> 44
                    check(_span_fits_part(self.parts, total, self.data + pos, size))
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
    with source.open("rb", buffering=0) as f, Directory(f) as d:
        index, lo, hi = d.select(bbox, lo, hi, allow_sparse=True)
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
    with source.open("rb") as f, Directory(f) as directory:
        index, lo, hi = directory.select(bbox, lo, hi, allow_sparse=True)
        with tempfile.TemporaryDirectory(dir=target.parent) as scratch:
            tmp = Path(scratch) / target.name
            with tmp.open("wb") as out:
                write_indexed(out, directory.reader, index, lo, hi, verify=True,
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
