#!/usr/bin/env python3
"""Compare blending before and after reduction on the small Steg fixture."""

import argparse
import os
from pathlib import Path
import sys

import numpy as np
from osgeo import gdal

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from build import encode_tile, reduce_axis, tiles
from dempack import archive, region_bounds, tile_id
from extract import Directory
from overlay import grid, payload

BBOX = (9.537, 47.101, 9.579, 47.159)
BOUNDS = region_bounds(BBOX, 10, 15)


def sample_axis(a, start, scale):
    """Sample the viewer's cubic spline along rows, including the last vertex."""
    pos = np.arange(start*scale, 256*scale+1) / scale
    i = np.minimum(pos.astype(int), 255)
    t = pos-i
    return (a[:, i+1]*(1-t)**3 + a[:, i+2]*(4-6*t*t+3*t**3) +
            a[:, i+3]*(4-6*(1-t)**2+3*(1-t)**3) + a[:, i+4]*t**3) / 6


def reduce(a):
    # Preserve the NW vertex. Retained samples are >2 parent texels from
    # every side, beyond the cumulative support of all padding.
    padded = np.pad(a, 2, mode="edge")
    return reduce_axis(reduce_axis(padded).T).T


def ramp(length, scale):
    u = np.arange(length*scale+1)/scale
    t = np.minimum(1, np.minimum(u, length-u)/24)
    return t*t*(3-2*t)


def variants(source, top, parents):
    scale = 1 << (top-13)
    # The detail rectangle is the eastern half of a single z12 tile.
    base = sample_axis(sample_axis(parents[12], 128, 2*scale).T, 0, 2*scale).T
    weight = ramp(512, scale)[:, None] * ramp(256, scale)
    blended = base + weight*(source-base)
    weighted = weight*source
    packs = {name: {} for name in ("height", "residual", "weighted", "full")}
    for z in range(top-1, 9, -1):
        blended, base, weighted, weight = map(reduce, (blended, base, weighted, weight))
        if z > 12:
            continue
        x, y, _, _ = BOUNDS[z]
        left, north, _, _ = BOUNDS[13]
        col = (256*left >> (13-z)) - 256*x + 2
        row = (256*north >> (13-z)) - 256*y + 2
        h, w = blended.shape
        # Match overlay.weights exactly. The distance from a retained
        # coefficient to every edge must exceed two parent texels.
        crop = np.s_[3:-3, 3:-3]
        interior = np.s_[row+3:row+h-3, col+3:col+w-3]
        original = parents[z][interior]
        strength = 1-((12-z)/3)**2
        delta = blended[crop]-original
        for name, correction in (
            ("height", strength*delta),
            ("full", delta),
            ("residual", strength*(blended[crop]-base[crop])),
            ("weighted", strength*(weighted[crop]-weight[crop]*original)),
        ):
            target = parents[z].copy()
            target[interior] = original + correction
            packs[name][z] = target
    return packs


def main():
    gdal.UseExceptions()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("data", type=Path)
    parser.add_argument("tif", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    args.output.mkdir(exist_ok=True, parents=True)
    target = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).resolve().parents[1]/"target"))
    encoder = target/"release"/"dem"
    with (args.data/"swiss-wide.dempack").open("rb") as f:
        entries, _, _ = Directory(f).select(BBOX, 10, 12)
        keys = {z: tile_id(z, *BOUNDS[z][:2]) for z in range(10, 13)}
        parents = {z: grid(encoder, payload(f, entries[k])) for z, k in keys.items()}
    with (args.data/"steg-lidar.dempack").open("rb") as f:
        entries, _, _ = Directory(f).select(BBOX, 13, 15)
        children = {k: payload(f, e) for k, e in entries.items()}

    # Keep every z13+ payload unchanged. The shader already blends these.
    for top in (13, 15):
        left, north, right, bottom = BOUNDS[top]
        source = np.full((256*(bottom-north)+1, 256*(right-left)+1), np.nan, np.float32)
        if top == 13:
            grids = (((13, left, y), grid(encoder, children[tile_id(13, left, y)]))
                     for y in range(north, bottom))
        else:
            grids = tiles([args.tif], BBOX, top, top)
        for (_, x, y), a in grids:
            i, j = 256*(x-left), 256*(y-north)
            source[j:j+257, i:i+257] = a[2:259, 2:259]
        assert np.isfinite(source).all()
        for name, overrides in variants(source, top, parents).items():
            blobs = [(k, encode_tile(encoder, overrides[z], np.array([[0.25]])))
                     for z, k in keys.items()]
            path = args.output/f"steg-{name}-{top}.dempack"
            size = path.write_bytes(archive(blobs+list(children.items()), 10, 15))
            print(path, size)


if __name__ == "__main__":
    main()
