#!/usr/bin/env python3
"""Measure spatial quantization against the unrounded DEM pyramid."""

import argparse
import struct

import numpy as np

from build import (HYBRIDS, POLICIES, RULES, block_roughness, common_edges, core_cuts,
                   encode_tile, gradient_squared, hybrid_steps, region_args, rough_steps,
                   planned_sources, steps_from_gradient, vertical_step)


def spline(grid):
    """Cubic B-spline at the 257 x 257 core vertices."""
    a = grid[1:, 1:]
    a = a[:-2] + 4*a[1:-1] + a[2:]
    return (a[:, :-2] + 4*a[:, 1:-1] + a[:, 2:])/36


def contour_bands(grid):
    """10 m elevation bands, excluding duplicate south and east vertices."""
    return np.floor(spline(grid)[:-1, :-1]/10)


def lowland_steps(z, grid, gradient2, base, *, experiments=True):
    """Try coarser z12 floors on top of hybrid2 with valley protection."""
    rough = block_roughness(z, grid, gradient2)
    default = rough_steps(base, rough)
    if not experiments:
        return {"rough": default}
    sensitive = np.zeros((4, 4), dtype=int)
    if z == 12:
        height = spline(grid)
        risk = (np.abs(height - 10*np.rint(height/10)) <= 0.4) & (gradient2 < 0.75**2)
        # Include the far boundary in both adjacent blocks for the guard.
        cuts = core_cuts(4)
        for y, (top, bottom) in enumerate(zip(cuts, cuts[1:])):
            for x, (left, right) in enumerate(zip(cuts, cuts[1:])):
                sensitive[y, x] = np.count_nonzero(risk[top:bottom+1, left:right+1])

    def floor(mask, step=0.5):
        return np.maximum(base, np.where(mask, step, 0.25)) if z == 12 else base

    return {
        "rough": default,
        "rough-strict": floor(rough >= 0.5),
        "rough-1m": np.maximum(default, floor(rough >= 0.625, 1.)),
        "floor-0.5": floor(True),
        "rough+guard16": np.where(sensitive < 16, default, base),
        **{f"guard{n}": floor(sensitive < n) for n in (1, 4, 16, 64)},
    }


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
        e = spline(error)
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
        print(f"{step:>16} {name:10} {count:5} {mean:10.2f} {mean/8450:6.3f} "
              f"{np.sqrt(self.square/count)/260:8.5f} {self.peak:8.5f} "
              f"{np.sqrt(self.filtered/count)/257:8.5f} {gentle:8.5f} "
              f"{np.sqrt(self.slope/count)/257:8.5f} {self.unequal:4}/{self.pairs:<4} {self.gap:6.3f}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--extra-step", type=vertical_step, action="append", default=[],
                        help="additional shared grid spacing to measure in metres")
    parser.add_argument("--shape", action="store_true", help="test alternate-sample error feedback")
    parser.add_argument("--sweep", action="store_true", help="compare additional block thresholds")
    parser.add_argument("--lowlands", action="store_true",
                        help="compare z12 roughness and contour guards against hybrid2+valleys")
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
    hybrids = {(mode if policy == "balanced" else mode+"+"+policy): (target, policy)
               for mode, target in HYBRIDS.items() for policy in POLICIES}
    plans.update({name: {} for name in hybrids})

    def plan_tile(xyz, grid):
        gradient2 = gradient_squared(grid)
        for name, options in rules.items():
            plans[name][xyz] = steps_from_gradient(gradient2[:-1, :-1], *options)
        whole = plans["adaptive"][xyz].item()
        for name, (target, policy) in hybrids.items():
            plans[name][xyz] = hybrid_steps(whole, plans[target][xyz], policy)
        base = plans["hybrid2+valleys"][xyz]
        variants = lowland_steps(xyz[0], grid, gradient2, base, experiments=args.lowlands)
        for name, steps in variants.items():
            plans.setdefault(name, {})[xyz] = steps

    results = {}
    groups = {}
    band_errors = {}
    splits = {}
    vertices = 0
    for xyz, grid in planned_sources(args, plan_tile):
        source = grid.astype(np.float64)
        gentle = gradient_squared(source) < 2**2
        decoded_tiles = {}
        bands = contour_bands(source) if args.lowlands and xyz[0] == 12 else None
        if bands is not None:
            vertices += bands.size

        def measure(name, mode, adjusted, steps):
            # Candidate plans often agree. Reuse an encode only when both
            # the steps and the input (including rounded overlaps) agree.
            key = (np.broadcast_to(steps, (4, 4)).tobytes(), adjusted.tobytes())
            if key not in decoded_tiles:
                data = encode_tile(encoder, adjusted, steps, roundtrip=True)
                base, actual = struct.unpack_from("<ff", data, 8)
                assert actual == steps.min()
                size = len(data) - 260*260*2
                q = np.frombuffer(data, "<u2", offset=size).reshape(260, 260)
                decoded = base + actual*q.astype(np.float64)
                changed = np.count_nonzero(contour_bands(decoded) != bands) if bands is not None else 0
                decoded_tiles[key] = size, decoded, changed
            size, decoded, changed = decoded_tiles[key]
            results.setdefault((name, mode), Metrics()).add(xyz, size, decoded, source, gentle)
            if bands is not None and mode == "D1":
                band_errors[name] = band_errors.get(name, 0) + changed
            return size

        for step in sorted(fixed):
            measure(step, "fixed", grid, np.array([[step]]))
            if args.shape and step in (0.5, 1.):
                measure(step, "shaped", shape(source, step), np.array([[step]]))
        for name, plan in plans.items():
            size = measure(name, "D1", common_edges(grid, xyz, plan), plan[xyz])
            splits[name] = splits.get(name, 0) + int(plan[xyz].min() != plan[xyz].max())
            key = plans["adaptive"][xyz].item()
            groups.setdefault(key, {}).setdefault(name, []).append(size)
    print("          step_m mode       tiles mean_bytes    bpp    rms_m    max_m spline_m gentle_m gradient     edges  gap_m")
    for (name, mode), metrics in results.items():
        metrics.report(name, mode)
    if band_errors:
        print(f"Vertices in a different 10 m band from source (of {vertices} at z12)")
        print(" ".join(f"{name}={errors}" for name, errors in band_errors.items()))
    print("Split tiles:", " ".join(f"{name}={count}" for name, count in splits.items()))
    print("Mean bytes grouped by original tile step")
    for step, modes in sorted(groups.items()):
        print(f"{step:g} m ({len(modes['adaptive'])} tiles)", " ".join(
            f"{name}={np.mean(values):.0f}" for name, values in modes.items()))


if __name__ == "__main__":
    main()
