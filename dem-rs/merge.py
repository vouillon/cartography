#!/usr/bin/env python3
"""Merge multiple DEMPACK2 archives into one Hilbert-ordered pack without re-encoding."""

import argparse
import hashlib
import os
from pathlib import Path
import struct
import tempfile

from dempack import LIMIT, write_indexed
from extract import Directory, read


def iter_pack(f, directory):
    """Yield (key, entry) for every tile in a DEMPACK2, verifying page checksums."""
    # Cache already-read payload bytes by (pos, size) within this pack so
    # repeated references don't re-read or re-hash the same payload.
    for first, stop, run_offset, run_count, page_key in struct.iter_unpack("<IIII16s", directory.prefix):
        page = read(f, directory.leaves + run_offset * 36, run_count * 36)
        if hashlib.sha256(page).digest()[:16] != page_key:
            raise ValueError("DEM page checksum mismatch")
        for start, run, ref, index, digest in struct.iter_unpack("<IIQI16s", page):
            if ref >> 63:
                entry = ref
            else:
                pos, size = ref & ((1 << 44) - 1), ref >> 44
                entry = (directory.data + pos, size, digest)
            for key in range(start, start + run):
                yield key, entry


def merge(sources, out, *, allow_identical=False, footprint=None):
    """Stream-merge input DEMPACK2 files, deduplicating identical D1 payloads."""
    if not sources:
        raise ValueError("expected at least one source pack")
    if out.exists() and any(out.samefile(p) for p in sources if p.exists()):
        raise ValueError("output must differ from the source packs")

    with tempfile.TemporaryDirectory(dir=out.parent) as scratch:
        with tempfile.TemporaryFile(dir=scratch) as data:
            index = {}
            candidates = {}  # (digest, size) -> [staged_pos]
            lo, hi = 15, 0

            for path in sources:
                with path.open("rb") as f:
                    d = Directory(f)
                    lo = min(lo, d.minimum)
                    hi = max(hi, d.maximum)
                    # Map source byte offset -> staged (pos, size, digest) within this file.
                    mapped = {}
                    for key, entry in iter_pack(f, d):
                        if isinstance(entry, int):
                            staged = entry
                        else:
                            src_pos, size, digest = entry
                            staged = mapped.get(src_pos)
                            if staged is None:
                                blob = read(f, src_pos, size)
                                if hashlib.sha256(blob).digest()[:16] != digest:
                                    raise ValueError(f"DEM payload checksum mismatch in {path}")
                                positions = candidates.setdefault((digest, size), [])
                                for pos in positions:
                                    data.seek(pos)
                                    if data.read(size) == blob:
                                        staged = (pos, size, digest)
                                        break
                                else:
                                    pos = data.seek(0, os.SEEK_END)
                                    data.write(blob)
                                    positions.append(pos)
                                    staged = (pos, size, digest)
                                mapped[src_pos] = staged
                        if key in index:
                            if allow_identical and index[key] == staged:
                                continue
                            raise ValueError(f"duplicate DEM tile ID {key} in {path}")
                        if len(index) >= LIMIT:
                            raise ValueError(f"merged pack exceeds {LIMIT} tiles")
                        index[key] = staged

            tmp = Path(scratch) / out.name
            with tmp.open("wb") as target:
                write_indexed(target, data, index, lo, hi, footprint=footprint)
                size = target.tell()
            tmp.replace(out)
    return len(index), len(candidates), size, lo, hi


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--allow-identical", action="store_true",
                        help="ignore duplicate tile IDs when their payloads are identical")
    parser.add_argument("sources", nargs="+", type=Path)
    args = parser.parse_args()
    try:
        count, unique, size, lo, hi = merge(
            args.sources, args.out, allow_identical=args.allow_identical)
    except (ValueError, OSError) as exc:
        parser.error(str(exc))
    print(f"{args.out}: z{lo}–{hi}, {count:,} tiles, {unique:,} unique payloads, {size:,} bytes")


if __name__ == "__main__":
    main()
