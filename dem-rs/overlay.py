#!/usr/bin/env python3
"""Extend a rectangular detail pack with lower zooms matched to a specific base."""

import argparse
from functools import lru_cache
import hashlib
import os
from pathlib import Path
import struct
import subprocess
import tempfile

import numpy as np

from build import encode_tile, reduce_axis
from dempack import region_bounds, tile_id, write_archive
from extract import Directory, read


def payload(file, entry):
    if isinstance(entry, int):
        return struct.pack("<BBHHHIfHH", 0xd1, 0x41, 260, 260, 0, entry & 0xffffffff, 1., 0, 0)
    offset, size, digest = entry
    blob = read(file, offset, size)
    if hashlib.sha256(blob).digest()[:16] != digest:
        raise ValueError("DEM payload checksum mismatch")
    return blob


def grid(encoder, blob):
    raw = subprocess.check_output([encoder, "--decode"], input=blob)
    return np.frombuffer(raw, "<f4").reshape(260, 260)


def reduced(load, footprint, x, y, scale, *, sample_only=False):
    """Filter one parent on the global lattice, with all child filter taps.

    Only the requested parent's 260 samples and the filter margins are
    assembled. Never retain a region-wide mosaic. Extend the nearest sample
    outside coverage, where the parent will be taken from the base anyway.
    """
    left, top, right, bottom = footprint

    def axis(k, lo, hi):
        pad = 0 if sample_only else 2*(scale-1)
        start = (256*k-2)*scale - pad
        stop = (256*k+257)*scale + pad + 1
        pos = np.clip(np.arange(start, stop, scale if sample_only else 1), lo*256, hi*256)
        tiles = np.minimum(pos//256, hi-1)
        cuts = np.flatnonzero(np.diff(tiles)) + 1
        for indices in np.split(np.arange(len(pos)), cuts):
            tile = int(tiles[indices[0]])
            yield tile, slice(indices[0], indices[-1]+1), pos[indices]-tile*256+2

    xs = list(axis(x, left, right))
    ys = list(axis(y, top, bottom))
    a = np.empty((ys[-1][1].stop, xs[-1][1].stop), np.float32)
    for j, rows, iy in ys:
        for i, cols, ix in xs:
            a[rows, cols] = load(i, j)[np.ix_(iy, ix)]
    while not sample_only and scale > 1:
        a = reduce_axis(reduce_axis(a).T).T
        scale //= 2
    return a


def weights(footprint, x, y, scale):
    """Same 24 first-detail texels as the runtime ramp, in world coordinates."""
    left, top, right, bottom = footprint

    def axis(k, lo, hi):
        pos = (256*k + np.arange(-2, 258))*scale
        distance = np.minimum(pos-lo*256, hi*256-pos)
        t = np.clip(distance/24, 0, 1)
        # Keep all four samples shared with an untouched tile bit-exact.
        return np.where(distance <= 2*scale, 0., t*t*(3-2*t))

    return axis(y, top, bottom)[:, None] * axis(x, left, right)


def extend(base, detail, out, bbox, levels, encoder):
    if not 1 <= levels <= 3:
        raise ValueError("expected one to three lower levels")
    if out.exists() and (out.samefile(base) or out.samefile(detail)):
        raise ValueError("output must differ from the input packs")
    with base.open("rb") as coarse, detail.open("rb") as fine:
        b, d = Directory(coarse), Directory(fine)
        first = d.minimum
        if b.maximum != first-1 or b.minimum > first-levels:
            raise ValueError("base must end immediately below detail and cover all override zooms")
        bounds = region_bounds(bbox, first-levels, d.maximum)
        footprint = bounds[first]
        for z in range(first+1, d.maximum+1):
            if bounds[z] != tuple(i << (z-first) for i in footprint):
                raise ValueError("detail footprint must cover the same rectangle at every zoom")
        parents, _, _ = b.select(bbox, first-levels, first-1)
        children, _, _ = d.select(bbox, first, d.maximum)

        @lru_cache(maxsize=32)
        def load(i, j):
            return grid(encoder, payload(fine, children[tile_id(first, i, j)]))

        def tiles():
            for z in range(first-levels, first):
                scale = 1 << (first-z)
                # Reach full strength at the finest base zoom. Spread
                # the source change over the preceding zooms.
                strength = 1 - ((first-z-1)/levels)**2
                l, t, r, bottom = bounds[z]
                for y in range(t, bottom):
                    for x in range(l, r):
                        key = tile_id(z, x, y)
                        original = grid(encoder, payload(coarse, parents[key]))
                        if not np.all(original*4 == np.rint(original*4)):
                            raise ValueError("overrides require base heights on the quarter-metre grid")
                        heights = reduced(load, footprint, x, y, scale)
                        w = strength * weights(footprint, x, y, scale)
                        merged = original + w*(heights-original)
                        yield key, encode_tile(encoder, merged, np.array([[0.25]]))
            # Preserve the original detail bytes and content keys.
            for key, entry in children.items():
                yield key, payload(fine, entry)

        with tempfile.TemporaryDirectory(dir=out.parent) as scratch:
            tmp = Path(scratch) / out.name
            with tmp.open("wb") as target:
                write_archive(target, tiles(), first-levels, d.maximum, scratch=scratch)
            tmp.replace(out)
        return len(parents), len(children)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base", type=Path)
    parser.add_argument("detail", type=Path)
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument("--bbox", nargs=4, type=float, required=True, metavar=("WEST","SOUTH","EAST","NORTH"))
    parser.add_argument("--levels", type=int, choices=(1, 2, 3), default=3)
    args = parser.parse_args()
    target = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent / "target"))
    encoder = target / "release" / "dem"
    if not encoder.is_file():
        parser.error("first run cargo build --offline --release --manifest-path dem-rs/Cargo.toml")
    try:
        counts = extend(args.base, args.detail, args.out, args.bbox, args.levels, encoder)
    except (ValueError, OSError, subprocess.CalledProcessError) as exc:
        parser.error(str(exc))
    print(f"{args.out}: {counts[0]} overrides, {counts[1]} detail tiles, {args.out.stat().st_size:,} bytes")


if __name__ == "__main__":
    main()
