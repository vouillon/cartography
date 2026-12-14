#!/usr/bin/env python3
"""Measure spatial and wavelet quantization against the unrounded DEM pyramid."""

import argparse
import struct
import subprocess

import numpy as np

from build import encode_tile, extent, region_args, tile_id, tiles, vertical_step


def shape(source, step):
    """Offset alternate samples by a fraction of their neighbours' rounding error.

    Only adjust the interior. All four overlap samples stay exactly as for
    ordinary rounding. Each shifted site depends on four unshifted sites.
    """
    rounded = np.copysign(np.floor(np.abs(source)/step + 0.5), source)
    e = rounded*step - source
    shift = (e[3:-5, 4:-4] + e[5:-3, 4:-4] + e[4:-4, 3:-5] + e[4:-4, 5:-3])/4
    adjusted = source.copy()
    interior = adjusted[4:-4, 4:-4]
    interior[::2, 1::2] -= shift[::2, 1::2]
    interior[1::2, ::2] -= shift[1::2, ::2]
    return adjusted


class Metrics:
    def __init__(self):
        self.sizes = []
        self.square = self.peak = self.filtered = self.slope = self.gap = 0.
        self.pairs = self.unequal = 0
        self.pending = {}

    def add(self, xyz, size, grid, source):
        self.sizes.append(size)
        error = grid - source
        self.square += np.sum(error**2)
        self.peak = max(self.peak, np.abs(error).max())
        # Cubic B-spline at the 257 x 257 core vertices. Filtering the
        # difference is equivalent to subtracting the two filtered surfaces.
        e = error[1:, 1:]
        e = e[:-2] + 4*e[1:-1] + e[2:]
        e = (e[:, :-2] + 4*e[:, 1:-1] + e[:, 2:]) / 36
        self.filtered += np.sum(e**2)
        # Shader partials at the same vertices, in metres per texel.
        for a in (error, error.T):
            d = a[3:, 1:] - a[1:-2, 1:]
            d = (d[:, :-2] + 4*d[:, 1:-1] + d[:, 2:])/12
            self.slope += np.sum(d**2)
        # build.tiles can finish a block before visiting its neighbour.
        # Pair edges in either order. Copy to avoid retaining whole grids.
        z, x, y = xyz
        for key, edge in [((z, x, y, 0), grid[:, :4]), ((z, x+1, y, 0), grid[:, -4:]),
                          ((z, x, y, 1), grid[:4]), ((z, x, y+1, 1), grid[-4:])]:
            other = self.pending.pop(key, None)
            if other is None:
                self.pending[key] = edge.copy()
            else:
                d = np.abs(other-edge).max()
                self.pairs += 1
                self.unequal += int(d > 0)
                self.gap = max(self.gap, d)

    def report(self, step, name):
        count = len(self.sizes)
        mean = np.mean(self.sizes)
        print(f"{step:8.7g} {name:10} {count:5} {mean:10.2f} {mean/8450:6.3f} "
              f"{np.sqrt(self.square/count)/260:8.5f} {self.peak:8.5f} "
              f"{np.sqrt(self.filtered/count)/257:8.5f} "
              f"{np.sqrt(self.slope/count)/257:8.5f} {self.unequal:4}/{self.pairs:<4} {self.gap:6.3f}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--extra-step", type=vertical_step, action="append", default=[],
                        help="additional shared grid spacing to measure in metres")
    parser.add_argument("--shape", action="store_true", help="test alternate-sample error feedback")
    args, encoder = region_args(parser)
    profiles = encoder.parent / "examples" / "profiles"
    if not profiles.is_file():
        parser.error("build the release profiles example first")
    cases = {0.25: ["lossless", "balanced", "ultra", "rim"],
             0.5: ["lossless", "rim"], 0.75: ["lossless"], 1.: ["lossless"]}
    for step in args.extra_step:
        cases.setdefault(step, ["lossless"])
    batches = [(step, names, False) for step, names in cases.items()]
    if args.shape:
        batches.extend((step, ["shaped"], True) for step in (0.5, 1.))
    coords = {}
    for z in range(args.min_zoom, args.max_zoom+1):
        left, top, right, bottom = extent(args.bbox, z)
        for x in range(left, right):
            for y in range(top, bottom):
                coords[tile_id(z, x, y)] = (z, x, y)
    results = {(s, p): Metrics() for s, profiles_for_step, _ in batches for p in profiles_for_step}
    record = np.dtype([("size", "<u4"), ("samples", "<u2", (260, 260))])
    for key, grid in tiles(args.sources, args.bbox, args.min_zoom, args.max_zoom):
        source = grid.astype(np.float64)
        for step, tests, shaped in batches:
            modes = ["lossless"] if shaped else tests
            blob = encode_tile(encoder, shape(source, step) if shaped else grid, step)
            base, actual = struct.unpack_from("<ff", blob, 8)
            assert actual == step
            data = subprocess.check_output([profiles, str(len(blob)), *modes], input=blob)
            for name, row in zip(tests, np.frombuffer(data, record), strict=True):
                decoded = base + actual*row["samples"].astype(np.float64)
                results[step, name].add(coords[key], row["size"], decoded, source)
    print("  step_m profile    tiles mean_bytes    bpp    rms_m    max_m spline_m gradient     edges  gap_m")
    for (step, name), metrics in sorted(results.items(), key=lambda item: item[0][0]):
        metrics.report(step, name)


if __name__ == "__main__":
    main()
