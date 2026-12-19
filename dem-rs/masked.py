#!/usr/bin/env python3
"""Build a terrain overlay from datum-matched DEMs with irregular NoData gaps."""

import argparse
from functools import lru_cache
import os
from pathlib import Path
import subprocess
import tempfile

import numpy as np
from osgeo import gdal, osr

from build import WARP_PAD, common_edges, encoded_tiles, plan_steps, reduce_axis, window_reader
from dempack import region_bounds, tile_id, write_archive
from extract import Directory
from masked_cache import Cache
from overlay import grid, payload, reduced, weights


def feather(valid, radius, encoder=None):
    """Smoothstep of exact Euclidean distance to the nearest missing vertex.

    Compute squared distances before taking square roots so both paths
    agree exactly, even at diagonal seams between independent windows.
    """
    if valid.all() or not valid.any():
        return valid.astype(np.float32)
    if encoder is not None and radius > 4:
        h, w = valid.shape
        data = subprocess.check_output([encoder, "--distance", str(w), str(h), str(radius)],
                                       input=valid.tobytes())
        best = np.frombuffer(data, "<u2").reshape(valid.shape)
    else:
        # For small radii a few NumPy passes avoid a process launch.
        x = np.arange(valid.shape[1], dtype=np.int32)
        west = np.maximum.accumulate(np.where(valid, -radius, x), axis=1)
        east = np.minimum.accumulate(np.where(valid, len(x)+radius, x)[:, ::-1], axis=1)[:, ::-1]
        across = np.minimum(np.minimum(x-west, east-x), radius)**2
        best = across.copy()
        for dy in range(1, min(radius, len(valid))):
            np.minimum(best[dy:], across[:-dy]+dy*dy, out=best[dy:])
            np.minimum(best[:-dy], across[dy:]+dy*dy, out=best[:-dy])
    t = np.sqrt(best.astype(np.float32))/radius
    return t*t*(3-2*t)


def refine_axis(a, half):
    # Cubic B-spline subdivision preserves the rendered parent surface.
    # Refining samples of that surface instead would smooth it a second time.
    i = np.arange(130) + 128*half + 1
    out = np.empty((len(a), 260), np.float64)
    out[:, ::2] = (a[:, i-1] + 6*a[:, i] + a[:, i+1])/8
    out[:, 1::2] = (a[:, i] + a[:, i+1])/2
    return out


def refine(a, dx, dy):
    return refine_axis(refine_axis(a.astype(np.float64, copy=False), dx).T, dy).T


def merge(parent, numerator, mass, weight):
    # Keep NoData out of every low-pass sum. A missing centre still has
    # zero weight even if the kernel reaches across a small hole.
    height = np.divide(numerator, mass, where=mass>0, out=np.zeros_like(numerator))
    return (parent + weight*(height-parent)).astype(np.float32)


def masked_steps(a, weight, z):
    """Refine only the blocks that contain some of the fallback surface."""
    steps = plan_steps(a, "rough", z=z)
    minimum = weight.reshape(4, 65, 4, 65).min(axis=(1, 3))
    steps[minimum < 1] = 0.25
    if np.ptp(a) < 8188 and np.any(minimum == 0):
        steps[minimum == 0] = 0.125
        # The block format holds at most three doublings from the finest grid.
        np.minimum(steps, 1., out=steps)
    return steps


def patch(read, first, hi, x, y, width, encoder=None):
    """One first-detail tile, descendants and filter support in world coordinates."""
    scale = 1 << (hi-first)
    radius = width*scale
    pad = 2*scale + 2*(scale-1)
    start = WARP_PAD-pad-radius
    size = 259*scale+1+4*(scale-1)+2*radius
    source = read(x*256*scale+start, y*256*scale+start, size, size)
    valid = np.isfinite(source)
    crop = np.s_[radius:-radius, radius:-radius]
    weight = feather(valid, radius, encoder)[crop]
    mass = valid[crop].astype(np.float32)
    numerator = np.where(valid[crop], source[crop], np.float32(0.))
    for z in range(hi, first-1, -1):
        for j in range(scale):
            for i in range(scale):
                row, col = 256*j+pad-2, 256*i+pad-2
                tile = np.s_[row:row+260, col:col+260]
                yield (z, x*scale+i, y*scale+j), numerator[tile], mass[tile], weight[tile]
        if z > first:
            numerator = reduce_axis(reduce_axis(numerator).T).T
            mass = reduce_axis(reduce_axis(mass).T).T
            # Keep the same physical distance and exact zeros at every zoom.
            weight = weight[2:-2:2, 2:-2:2]
            pad = (pad-2)//2
            scale //= 2


def build(base, sources, out, bbox, levels, hi, width, encoder, *, sparse=False,
          jobs=1, warp_jobs=1, shard_dir=None):
    if out.exists() and any(out.samefile(path) for path in [base, *sources] if Path(path).exists()):
        raise ValueError("output must differ from the input files")
    if jobs < 1 or warp_jobs < 1:
        raise ValueError("worker counts must be positive")
    if not 1 <= levels <= 3 or not 1 <= width <= 32:
        raise ValueError("expected 1–3 override levels and a feather width of 1–32")
    with base.open("rb") as coarse, tempfile.TemporaryDirectory(dir=out.parent) as scratch:
        directory = Directory(coarse)
        first = directory.maximum+1
        if not first <= hi <= min(first+2, 15):
            raise ValueError("expected one to three detail levels above the base, up to z15")
        bounds = region_bounds(bbox, first-levels, hi)
        footprint = bounds[first]
        entries, _, _ = directory.select(bbox, first-levels, first-1)

        cache = (Cache(shard_dir, sources, first, hi, width, sparse, footprint, encoder, __file__)
                 if shard_dir else None)

        @lru_cache(maxsize=32)
        def background(z, x, y):
            if z < first:
                return grid(encoder, payload(coarse, entries[tile_id(z, x, y)]))
            return refine(background(z-1, x//2, y//2), x%2, y%2)

        def plan_patch(read, x, y):
            tiles = []
            covered = False
            for xyz, num, mass, w in patch(read, first, hi, x, y, width, encoder):
                if xyz[0] == first:
                    # Even an empty tile can supply a parent's filter margins.
                    fields = np.stack((num, mass, w))
                if w[1:, 1:].any():
                    covered = True
                elif sparse:
                    continue
                if np.all(w == 1) and np.all(mass == 1):
                    a = num
                else:
                    a = merge(background(*xyz), num, mass, w)
                tiles.append((xyz, a, masked_steps(a, w, xyz[0])))
            return covered, fields, tiles

        def records(samples, components):
            steps = {}
            covered = False
            left, top, right, bottom = footprint
            with window_reader(sources, hi, warp_jobs) as read:
                for y in range(top, bottom):
                    for x in range(left, right):
                        if cache:
                            entry = entries[tile_id(first-1, x//2, y//2)]
                            result = cache.plan(x, y, payload(coarse, entry), lambda: plan_patch(read, x, y))
                        else:
                            result = plan_patch(read, x, y)
                        present, inputs, tiles = result
                        covered |= present
                        components.write(inputs.astype("<f4", copy=False).tobytes())
                        for xyz, a, step in tiles:
                            steps[xyz] = step
                            samples.write(a.astype("<f4", copy=False).tobytes())
            if not covered:
                raise ValueError("no valid detail in the requested region")

            @lru_cache(maxsize=32)
            def fields(i, j):
                size = 3*260*260*4
                components.seek(((j-top)*(right-left)+i-left)*size)
                return np.frombuffer(components.read(size), "<f4").reshape(3, 260, 260)

            def override(z, x, y):
                scale = 1 << (first-z)
                strength = 1-((first-z-1)/levels)**2

                def field(k, *, sample_only=False):
                    return reduced(lambda i, j: fields(i, j)[k], footprint,
                                   x, y, scale, sample_only=sample_only)

                w = strength*weights(footprint, x, y, scale)*field(2, sample_only=True)
                if sparse and not w.any():
                    return None
                parent = background(z, x, y)
                if not np.all(parent*4 == np.rint(parent*4)):
                    raise ValueError("overrides require base heights on the quarter-metre grid")
                a = merge(parent, field(0), field(1), w)
                if sparse and np.all(np.abs(a-parent) < 0.125):
                    return None
                return a

            for z in range(first-levels, first):
                l, t, r, b = bounds[z]
                for y in range(t, b):
                    for x in range(l, r):
                        if cache:
                            entry = entries[tile_id(z, x, y)]
                            a = cache.parent(z, x, y, levels, payload(coarse, entry), override)
                        else:
                            a = override(z, x, y)
                        if a is not None:
                            yield (z, x, y), a, np.array([[0.25]])
            samples.seek(0)
            for xyz, plan in steps.items():
                a = np.frombuffer(samples.read(260*260*4), "<f4").reshape(260, 260)
                yield xyz, common_edges(a, xyz, steps), plan

        tmp = Path(scratch)/out.name
        with tmp.open("wb") as target, tempfile.TemporaryFile(dir=scratch) as samples, \
                tempfile.TemporaryFile(dir=scratch) as components:
            outer = tuple(v << (hi-first) for v in footprint) if sparse else None
            encoded = encoded_tiles(encoder, jobs, records(samples, components), cache=cache)
            blobs = ((tile_id(*xyz), blob) for xyz, blob, _ in encoded)
            write_archive(target, blobs, first-levels, hi,
                          scratch=scratch, footprint=outer)
        tmp.replace(out)
        if cache:
            print(dict(cache.stats))
            return cache.stats


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base", type=Path)
    parser.add_argument("sources", nargs="+")
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--bbox", nargs=4, type=float, required=True, metavar=("WEST","SOUTH","EAST","NORTH"))
    parser.add_argument("--jobs", "-j", type=int, default=min(4, os.cpu_count() or 1),
                        help="persistent encoder workers (default: %(default)s)")
    parser.add_argument("--warp-jobs", type=int, default=1, help="parallel GDAL readers per window")
    parser.add_argument("--shard-dir", type=Path, help="resume from local patch and tile checkpoints")
    parser.add_argument("--levels", type=int, default=3, help="lower overrides (1–3)")
    parser.add_argument("--max-zoom", type=int, default=15)
    parser.add_argument("--sparse", action="store_true", help="omit empty detail and unchanged overrides")
    parser.add_argument("--feather", type=int, default=24, help="gap fade in first-detail texels (1–32)")
    args = parser.parse_args()
    gdal.UseExceptions()
    osr.UseExceptions()
    target = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent/"target"))
    encoder = target/"release"/"dem"
    if not encoder.is_file():
        parser.error("first run cargo build --offline --release --manifest-path dem-rs/Cargo.toml")
    try:
        build(args.base, args.sources, args.out, args.bbox, args.levels, args.max_zoom,
              args.feather, encoder, sparse=args.sparse,
              jobs=args.jobs, warp_jobs=args.warp_jobs, shard_dir=args.shard_dir)
    except (ValueError, OSError, RuntimeError, subprocess.CalledProcessError) as exc:
        parser.error(str(exc))
    print(f"{args.out}: {args.out.stat().st_size:,} bytes")


if __name__ == "__main__":
    main()
