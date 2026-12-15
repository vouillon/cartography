#!/usr/bin/env python3
"""Build a regional DEMPACK1 from local, datum-matched DEMs in metres."""

import argparse
from collections import Counter
import hashlib
import math
import os
from pathlib import Path
import struct
import subprocess

import numpy as np
from osgeo import gdal

WORLD = 2 * math.pi * 6378137
LIMIT = 16384  # Resident directory, independent of GPU capacity
PAGE = 256  # 4 KiB of uncompressed run entries
MAX_SAMPLES = 32_000_000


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
    block = (math.isqrt(MAX_SAMPLES) - 2*margin - 1) // (256*scale)
    if block < 1:
        raise ValueError("zoom span too large, raise --min-zoom")
    step = WORLD / (256 * 2**hi)
    # GDAL's bounds describe pixel edges. Centres must land on XYZ vertices.
    edges = ((x0-0.5)*step-WORLD/2, WORLD/2-(y1+0.5)*step,
             (x1+0.5)*step-WORLD/2, WORLD/2-(y0-0.5)*step)
    src = gdal.BuildVRT("", paths, strict=True, VRTNodata="nan")
    # For larger grids use one virtual warp. All windows read the same GDAL
    # blocks, including overlapping halos, so resampling agrees at the seams.
    small = w*h <= MAX_SAMPLES
    warped = gdal.Warp("", src, format="MEM" if small else "VRT", dstSRS="EPSG:3857",
                       outputBounds=edges, width=w, height=h, errorThreshold=0,
                       outputType=gdal.GDT_Float32, dstNodata=float("nan"),
                       resampleAlg="lanczos", overviewLevel="NONE")
    if small:
        block = max(r-l, b-t)
    for top in range(t, b, block):
        for left in range(l, r, block):
            width, height = min(block, r-left), min(block, b-top)
            pitch = 256*scale
            grid = warped.ReadAsArray((left-l)*pitch, (top-t)*pitch,
                                      width*pitch+2*margin+1, height*pitch+2*margin+1)
            yield from pyramid(grid, left*pitch-margin, top*pitch-margin, bounds, lo)


def pyramid(grid, x0, y0, bounds, lo):
    if grid.ndim != 2:
        raise ValueError("expected single-band height rasters")
    for z in reversed(bounds):
        l, t, r, b = bounds[z]
        # Only the cores assigned to this block, clipped to the requested ROI.
        margin = 4 * (2**(z-lo)) - 2
        for y in range(max(t, (y0+margin)//256), min(b, (y0+grid.shape[0]-margin)//256)):
            for x in range(max(l, (x0+margin)//256), min(r, (x0+grid.shape[1]-margin)//256)):
                i, j = x*256-x0-2, y*256-y0-2
                tile = grid[j:j+260, i:i+260]
                if tile.shape != (260, 260) or not np.isfinite(tile).all():
                    raise ValueError(f"missing heights in {z}/{x}/{y}, supply neighbouring DEMs")
                yield (z, x, y), tile
        if z > lo:
            grid = reduce_axis(reduce_axis(grid).T).T
            x0, y0 = (x0+2)//2, (y0+2)//2


def archive(blobs, lo, hi):
    # Deduplicate across all leaves. bytes keys compare actual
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
    root = bytearray()
    for i in range(0, len(entries), PAGE):
        count = min(PAGE, len(entries)-i)
        root.extend(struct.pack("<IIII", entries[i][0], i*16, count*16, count))
    leaves = 64 + len(root)
    # Flag bit 1 (mask 2): SHA-256/128 keys for the offline store, indexed
    # by first occurrence, once per distinct blob. Keep offsets data-relative.
    hashes = b"".join(hashlib.sha256(blob).digest()[:16] for blob in offsets)
    header = struct.pack("<8sBBHBBHQQQQIIQ", b"DEMPACK1", lo, hi, 256, 2, 2, len(root)//16,
                         64, leaves, leaves+len(leaf)+len(hashes), len(data), len(blobs), len(offsets), 0)
    return header + root + leaf + hashes + data


def gradient_squared(grid):
    """Squared slope in metres per texel at the 257 x 257 core vertices."""
    def partial(a):
        d = a[3:, 1:] - a[1:-2, 1:]
        return (d[:, :-2] + 4*d[:, 1:-1] + d[:, 2:])/12

    return partial(grid)**2 + partial(grid.T).T**2


def core_cuts(divisions):
    # Core vertices occupy indices 2..257. Clip the outside 65-sample
    # blocks accordingly, keeping the interior cuts at 65, 130 and 195.
    return [0] + [i*260//divisions - 2 for i in range(1, divisions)] + [256]


def steps_from_gradient(gradient2, divisions, coverage, maximum):
    """Select the coarsest grid with four steps of rise per texel at
    the requested fraction of core vertices, falling back to 0.25 m.
    Each unique core vertex belongs to the block containing its sample.
    """
    cuts = core_cuts(divisions)
    result = np.full((divisions, divisions), 0.25)
    for y in range(divisions):
        for x in range(divisions):
            g = gradient2[cuts[y]:cuts[y+1], cuts[x]:cuts[x+1]]
            for step in (2., 1., 0.5):
                if step <= maximum and np.count_nonzero(g >= (4*step)**2)*100 >= g.size*coverage:
                    result[y, x] = step
                    break
    return result


def block_roughness(z, grid, gradient2):
    """Median absolute deviation from the four neighbours' mean on gentle terrain."""
    rough = np.zeros((4, 4))
    if z != 12:
        return rough
    neighbours = (grid[1:-3, 2:-2] + grid[3:-1, 2:-2]
                  + grid[2:-2, 1:-3] + grid[2:-2, 3:-1])
    residual = np.abs(grid[2:-2, 2:-2] - neighbours/4)
    cuts = core_cuts(4)
    for y, (top, bottom) in enumerate(zip(cuts, cuts[1:])):
        for x, (left, right) in enumerate(zip(cuts, cuts[1:])):
            area = np.s_[top:bottom, left:right]
            gentle = gradient2[area] < 2**2
            if gentle.mean() >= 0.4:
                rough[y, x] = np.median(residual[area][gentle])
    return rough


def rough_steps(base, rough):
    """Allow a rough block to split a previously uniform hybrid plan."""
    return np.maximum(base, np.where(rough >= 0.375, 0.5, 0.25))


def common_edges(grid, xyz, steps):
    """Round each overlap directly from source, including four-way corners.

    Split each axis into two gutters and the block interiors. Along a
    gutter, both the local block and the opposite neighbour contribute.
    The two axes together identify up to four incident blocks per sample.
    """
    z, x, y = xyz
    local = steps[xyz]
    n = len(local)
    width = 260//n
    strips = [(slice(4), [(0, 0), (-1, n-1)])]
    for i in range(n):
        strips.append((slice(max(4, i*width), min(256, (i+1)*width)), [(0, i)]))
    strips.append((slice(256, None), [(0, n-1), (1, 0)]))

    result = grid
    for rows, ys in strips:
        for cols, xs in strips:
            if len(xs) == len(ys) == 1:
                continue
            shared = max(steps[z, x+dx, y+dy][by, bx]
                         for dy, by in ys for dx, bx in xs if (z, x+dx, y+dy) in steps)
            if shared > local[ys[0][1], xs[0][1]]:
                if result is grid:
                    result = grid.copy()
                a = grid[rows, cols].astype(np.float64)
                result[rows, cols] = shared * np.copysign(np.floor(np.abs(a)/shared + 0.5), a)
    return result


def source_tiles(args):
    return tiles(args.sources, args.bbox, args.min_zoom, args.max_zoom)


RULES = {"adaptive": (1, 80, 1.), "blocks": (4, 85, 1.), "blocks2": (4, 90, 2.)}
HYBRIDS = {"hybrid": "blocks", "hybrid2": "blocks2"}
POLICIES = ("balanced", "size", "valleys")
PROFILES = (*RULES, *HYBRIDS, "rough")


def hybrid_steps(whole, blocks, policy):
    """Lock the 16 effective steps before any shared edges are rounded.

    Equal entries produce a zero shift word and the whole-tile transform,
    even when the common block step differs from the whole-tile estimate.
    """
    finest = blocks.min()
    if finest == blocks.max() or (policy == "valleys" and whole >= 1. and finest == 0.25):
        return blocks
    # Each doubling saves about 475 bytes. Splitting alone costs about
    # 256 bytes on the Alpine sample. The size policy charges refinements
    # against savings. The other policies count only coarser blocks.
    changes = np.log2(blocks/whole)
    split = changes.sum() >= 1 if policy == "size" else np.maximum(changes, 0).sum() >= 4
    return blocks if split else np.full_like(blocks, whole)


def plan_steps(grid, mode, policy="balanced", *, z=12):
    gradient2 = gradient_squared(grid)[:-1, :-1]
    if mode in RULES:
        return steps_from_gradient(gradient2, *RULES[mode])
    use_roughness = mode == "rough"
    if use_roughness:
        mode, policy = "hybrid2", "valleys"
    target = steps_from_gradient(gradient2, *RULES[HYBRIDS[mode]])
    whole = steps_from_gradient(gradient2, *RULES["adaptive"]).item()
    base = hybrid_steps(whole, target, policy)
    return rough_steps(base, block_roughness(z, grid, gradient2)) if use_roughness else base


def planned_tiles(args, step):
    """Plan all steps before cutting overlaps across GDAL window boundaries."""
    if step in PROFILES:
        steps = {xyz: plan_steps(grid, step, args.hybrid_policy, z=xyz[0])
                 for xyz, grid in source_tiles(args)}
        for xyz, grid in source_tiles(args):
            yield xyz, common_edges(grid, xyz, steps), steps[xyz]
    else:
        for xyz, grid in source_tiles(args):
            yield xyz, grid, np.array([[step]])


def encode_tile(encoder, grid, steps, roundtrip=False):
    finest = steps.min()
    shifts = sum(int(math.log2(s/finest)) << (2*i) for i, s in enumerate(steps.flat))
    cmd = [encoder] + (["--roundtrip"] if roundtrip else []) + [str(finest), str(shifts)]
    return subprocess.check_output(cmd, input=grid.astype("<f4", copy=False).tobytes())


def region_args(parser):
    parser.add_argument("--bbox", nargs=4, type=float, required=True,
                        metavar=("WEST", "SOUTH", "EAST", "NORTH"))
    parser.add_argument("--min-zoom", type=int, default=10)
    parser.add_argument("--max-zoom", type=int, default=12)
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
    return args, encoder


def vertical_step(value):
    step = float(value)
    if not 0.125 <= step <= 4 or not (step*64).is_integer():
        raise argparse.ArgumentTypeError("expected 0.125..4 m in increments of 1/64 m")
    return step


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--step", default="rough",
                        type=lambda s: s if s in PROFILES else vertical_step(s),
                        help="rough (default, hybrid2 with valley protection and z12 roughness), "
                             "adaptive, blocks or hybrid (up to 1 m), blocks2 or "
                             "hybrid2 (up to 2 m), or fixed metres in multiples of 1/64")
    parser.add_argument("--hybrid-policy", choices=POLICIES,
                        help="selection policy for hybrid and hybrid2 only (default: balanced)")
    args, encoder = region_args(parser)
    if args.hybrid_policy and args.step not in HYBRIDS:
        parser.error("--hybrid-policy requires --step hybrid or hybrid2")
    args.hybrid_policy = args.hybrid_policy or "balanced"
    lo, hi = args.min_zoom, args.max_zoom
    blobs = []
    counts = Counter()
    for xyz, grid, step in planned_tiles(args, args.step):
        blob = encode_tile(encoder, grid, step)
        blobs.append((tile_id(*xyz), blob))
        counts.update(step.flat)
    pack = archive(blobs, lo, hi)
    args.out.write_bytes(pack)
    print(f"{args.out}: {len(blobs)} tiles, {len(pack):,} bytes")
    label = "Block steps:" if sum(counts.values()) > len(blobs) else "Tile steps:"
    print(label, ", ".join(f"{n} × {s:g} m" for s, n in sorted(counts.items())))
    if args.step in HYBRIDS or args.step == "rough":
        print("Split tiles:", sum(blob[1] == 0x44 for _, blob in blobs))


if __name__ == "__main__":
    main()
