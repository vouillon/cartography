#!/usr/bin/env python3
"""Build a small, lossless DEMPACK1 from local, datum-matched DEMs in metres."""

import argparse
import hashlib
import math
import os
from pathlib import Path
import struct
import subprocess

import numpy as np
from osgeo import gdal

WORLD = 2 * math.pi * 6378137
LIMIT = 1024  # One uncompressed 16 KiB leaf, independent of GPU capacity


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


def reduce_axis(grid):
    # Centred binomial filter at even vertices. Drop two input samples at
    # either end so the caller can track the exact world-grid origin.
    return (grid[:-4:2] + 4 * grid[1:-3:2] + 6 * grid[2:-2:2] +
            4 * grid[3:-1:2] + grid[4::2]) * (1 / 16)


def tiles(paths, bbox, lo, hi):
    bounds = {z: extent(bbox, z) for z in range(lo, hi + 1)}
    if sum((r-l)*(b-t) for l, t, r, b in bounds.values()) > LIMIT:
        raise ValueError(f"region exceeds {LIMIT} tiles, reduce bounds or zoom")
    # Include the complete coarsest tiles, two gutter samples, and the
    # support of every subsequent low-pass filter. Warp once, never per tile.
    l, t, r, b = bounds[lo]
    scale = 2**(hi-lo)
    margin = 4 * scale - 2
    x0, y0 = l*256*scale-margin, t*256*scale-margin
    x1, y1 = r*256*scale+margin, b*256*scale+margin
    w, h = x1-x0+1, y1-y0+1
    if w*h > 32_000_000:
        raise ValueError("regional mosaic too large, raise --min-zoom")
    step = WORLD / (256 * 2**hi)
    # GDAL's bounds describe pixel edges. Centres must land on XYZ vertices.
    edges = ((x0-0.5)*step-WORLD/2, WORLD/2-(y1+0.5)*step,
             (x1+0.5)*step-WORLD/2, WORLD/2-(y0-0.5)*step)
    src = gdal.BuildVRT("", paths, strict=True, VRTNodata="nan")
    warped = gdal.Warp("", src, format="MEM", dstSRS="EPSG:3857",
                       outputBounds=edges, width=w, height=h, errorThreshold=0,
                       outputType=gdal.GDT_Float32, dstNodata=float("nan"),
                       resampleAlg="lanczos", overviewLevel="NONE")
    grid = warped.ReadAsArray()
    if grid.ndim != 2:
        raise ValueError("expected single-band height rasters")
    for z in reversed(bounds):
        l, t, r, b = bounds[z]
        for y in range(t, b):
            for x in range(l, r):
                i, j = x*256-x0-2, y*256-y0-2
                tile = grid[j:j+260, i:i+260]
                if tile.shape != (260, 260) or not np.isfinite(tile).all():
                    raise ValueError(f"missing heights in {z}/{x}/{y}, supply neighbouring DEMs")
                yield tile_id(z, x, y), tile
        if z > lo:
            grid = reduce_axis(reduce_axis(grid).T).T
            x0, y0 = (x0+2)//2, (y0+2)//2


def archive(blobs, lo, hi):
    # One uncompressed leaf for a regional pack. bytes keys compare actual
    # contents on hash collisions. First occurrence determines data order.
    entries, offsets, data = [], {}, bytearray()
    for key, blob in sorted(blobs):
        if blob[1] & 1:
            ref = (1 << 63) | int.from_bytes(blob[8:12], "little")
        else:
            if blob not in offsets:
                if len(blob) >= 1 << 19:
                    raise ValueError("D1 blob exceeds 19-bit length")
                offsets[blob] = len(data)
                data.extend(blob)
            ref = offsets[blob] | len(blob) << 44
        if entries and entries[-1][0]+entries[-1][1] == key and entries[-1][2] == ref:
            entries[-1][1] += 1
        else:
            entries.append([key, 1, ref])
    leaf = b"".join(struct.pack("<IIQ", *e) for e in entries)
    root = struct.pack("<IIII", entries[0][0], 0, len(leaf), len(entries))
    # Flag bit 1 (mask 2): SHA-256/128 keys for the offline store, indexed
    # by first occurrence, once per distinct blob. Keep offsets data-relative.
    hashes = b"".join(hashlib.sha256(blob).digest()[:16] for blob in offsets)
    header = struct.pack("<8sBBHBBHQQQQIIQ", b"DEMPACK1", lo, hi, 256, 2, 2, 1,
                         64, 80, 80+len(leaf)+len(hashes), len(data), len(blobs), len(offsets), 0)
    return header + root + leaf + hashes + data


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--bbox", nargs=4, type=float, required=True,
                        metavar=("WEST", "SOUTH", "EAST", "NORTH"))
    parser.add_argument("--min-zoom", type=int, default=10)
    parser.add_argument("--max-zoom", type=int, default=12)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("sources", nargs="+")
    args = parser.parse_args()
    w, s, e, n = args.bbox
    if not (-180 <= w < e <= 180 and -85.05112878 < s < n < 85.05112878):
        parser.error("invalid Web Mercator bounds")
    lo, hi = args.min_zoom, args.max_zoom
    if not 0 <= lo <= hi <= 15:
        parser.error("expected 0 <= min-zoom <= max-zoom <= 15")
    gdal.UseExceptions()
    target = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent / "target"))
    encoder = target / "release" / "dem"
    if not encoder.is_file():
        parser.error("first run cargo build --offline --release --manifest-path dem-rs/Cargo.toml")
    blobs = []
    for key, grid in tiles(args.sources, args.bbox, lo, hi):
        blob = subprocess.check_output([encoder], input=grid.astype("<f4", copy=False).tobytes())
        blobs.append((key, blob))
    pack = archive(blobs, lo, hi)
    args.out.write_bytes(pack)
    print(f"{args.out}: {len(blobs)} tiles, {len(pack):,} bytes")


if __name__ == "__main__":
    main()
