#!/usr/bin/env python3
"""Measure filtering and spatial quantization against the original DEM pyramid."""

import argparse
import struct

import numpy as np

from build import (RULES, common_edges, encode_tile, gradient_squared, prefilter, pyramid,
                   region_args, relief_step, source_tiles, vertical_step, windows)


def paired_tiles(args):
    """Keep the original unfiltered pyramid as reference for every metric."""
    if args.prefilter == "none":
        for xyz, grid in source_tiles(args):
            yield xyz, grid, grid
        return
    for grid, region in windows(args.sources, args.bbox, args.min_zoom, args.max_zoom, 2):
        raw = pyramid(grid[2:-2, 2:-2], *region)
        filtered = pyramid(prefilter(grid, args.prefilter), *region)
        for (xyz, source), (key, adjusted) in zip(raw, filtered, strict=True):
            assert xyz == key
            yield xyz, source, adjusted


def roughness(grid, gentle):
    """Squared departure from a local plane proxy at unique core vertices.

    This high-frequency signal includes real terrain detail as well as noise.
    """
    a = grid.astype(np.float64, copy=False)
    mean = (a[1:-3, 2:-2] + a[3:-1, 2:-2] + a[2:-2, 1:-3] + a[2:-2, 3:-1])/4
    return np.sum((a[2:-2, 2:-2] - mean)[gentle]**2)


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
        self.gentle = 0.
        self.gentle_count = 0
        self.pairs = self.unequal = 0
        self.pending = {}

    def add(self, xyz, size, grid, source, gentle):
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
        self.gentle += np.sum(e[gentle]**2)
        self.gentle_count += np.count_nonzero(gentle)
        self.slope += np.sum(gradient_squared(error))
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
        gentle = np.sqrt(self.gentle/self.gentle_count) if self.gentle_count else np.nan
        print(f"{step:>8} {name:10} {count:5} {mean:10.2f} {mean/8450:6.3f} "
              f"{np.sqrt(self.square/count)/260:8.5f} {self.peak:8.5f} "
              f"{np.sqrt(self.filtered/count)/257:8.5f} {gentle:8.5f} "
              f"{np.sqrt(self.slope/count)/257:8.5f} {self.unequal:4}/{self.pairs:<4} {self.gap:6.3f}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--extra-step", type=vertical_step, action="append", default=[],
                        help="additional shared grid spacing to measure in metres")
    parser.add_argument("--shape", action="store_true", help="test alternate-sample error feedback")
    parser.add_argument("--sweep", action="store_true", help="compare additional block thresholds")
    parser.add_argument("--adaptive-only", action="store_true", help="skip the standard fixed steps")
    args, encoder = region_args(parser)
    rules = RULES.copy()
    if args.sweep:
        rules.update({"2m80": (4, 80, 2.), "2m95": (4, 95, 2.),
                      "1m80": (4, 80, 1.), "1m90": (4, 90, 1.)})
    fixed = set(args.extra_step)
    if not args.adaptive_only:
        fixed.update([0.25, 0.5, 0.75, 1.])
    plans = {name: {} for name in rules}
    for xyz, grid in source_tiles(args):
        for name, options in rules.items():
            plans[name][xyz] = relief_step(grid, *options)

    results = {}
    groups = {}
    before = after = count = 0
    for xyz, original, grid in paired_tiles(args):
        source = original.astype(np.float64)
        gentle = gradient_squared(source) < 2**2
        if args.prefilter != "none" and xyz[0] == args.max_zoom:
            mask = gentle[:-1, :-1]
            before += roughness(source, mask)
            after += roughness(grid, mask)
            count += np.count_nonzero(mask)

        def measure(name, mode, adjusted, steps):
            data = encode_tile(encoder, adjusted, steps, roundtrip=True)
            base, actual = struct.unpack_from("<ff", data, 8)
            assert actual == steps.min()
            size = len(data) - 260*260*2
            q = np.frombuffer(data, "<u2", offset=size).reshape(260, 260)
            decoded = base + actual*q.astype(np.float64)
            results.setdefault((name, mode), Metrics()).add(xyz, size, decoded, source, gentle)
            return size

        for step in sorted(fixed):
            measure(step, "fixed", grid, np.array([[step]]))
            if args.shape and step in (0.5, 1.):
                measure(step, "shaped", shape(grid.astype(np.float64), step), np.array([[step]]))
        for name, plan in plans.items():
            size = measure(name, "D1", common_edges(grid, xyz, plan), plan[xyz])
            key = plans["adaptive"][xyz].item()
            groups.setdefault(key, {}).setdefault(name, []).append(size)
    print("Mosaic prefilter:", args.prefilter)
    if count:
        print(f"Gentle z{args.max_zoom} roughness before quantization (m RMS): "
              f"{np.sqrt(before/count):.5f} -> {np.sqrt(after/count):.5f}")
    print("  step_m mode       tiles mean_bytes    bpp    rms_m    max_m spline_m gentle_m gradient     edges  gap_m")
    for (name, mode), metrics in results.items():
        metrics.report(name, mode)
    print("Mean bytes grouped by original tile step")
    for step, modes in sorted(groups.items()):
        print(f"{step:g} m ({len(modes['adaptive'])} tiles)", " ".join(
            f"{name}={np.mean(values):.0f}" for name, values in modes.items()))


if __name__ == "__main__":
    main()
