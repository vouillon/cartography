#!/usr/bin/env python3
"""Build a regional DEMPACK2 from local, datum-matched DEMs in metres."""

import argparse
from collections import Counter, deque
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack, contextmanager, nullcontext
import math
import os
from pathlib import Path
from queue import SimpleQueue
import struct
import subprocess
import tempfile
from threading import local

import numpy as np
from osgeo import gdal

from dempack import archive, region_bounds, tile_id, write_archive
import shards

WORLD = 2 * math.pi * 6378137
MAX_SAMPLES = 32_000_000
WARP_PAD = 256


def reduce_axis(grid):
    # Centred binomial filter at even vertices. Drop two input samples at
    # either end so the caller can track the exact world-grid origin.
    return (grid[:-4:2] + 4 * grid[1:-3:2] + 6 * grid[2:-2:2] +
            4 * grid[3:-1:2] + grid[4::2]) * (1 / 16)


def glo30_grid(path):
    """Recognize the one-degree point grids in the public GLO-30 COGs."""
    ds = gdal.Open(str(path))
    if ds.RasterYSize != 3600 or ds.RasterCount != 1 or ds.GetMetadataItem("AREA_OR_POINT") != "Point":
        return None
    srs = ds.GetSpatialRef()
    if srs is None or srs.GetAuthorityCode(None) != "4326":
        return None
    x, dx, rx, y, ry, dy = ds.GetGeoTransform()
    west, north = round(x+dx/2), round(y+dy/2)
    # Use the middle of the latitude band in either hemisphere. The
    # last row and column of the original shared grid are absent.
    lat = abs(north-0.5)
    width = next((w for limit, w in ((50, 3600), (60, 2400), (70, 1800),
                                     (80, 1200), (85, 720), (90, 360)) if lat < limit), None)
    if (ds.RasterXSize != width or rx or ry or abs(dx*width-1) > 1e-9
            or abs(dy*3600+1) > 1e-9 or abs(x+dx/2-west) > 1e-9 or abs(y+dy/2-north) > 1e-9):
        return None
    return width, west, north


def mosaic(paths):
    """Avoid GDAL's average pixel width across GLO-30 latitude bands."""
    def vrt(inputs):
        return gdal.BuildVRT("", inputs, strict=True, VRTNodata="nan")

    grids = []
    for path in paths:
        grid = glo30_grid(path)
        if grid is None:
            return vrt(paths)
        grids.append(grid)
    widths = {width for width, _, _ in grids}
    if len(widths) <= 1:
        return vrt(paths)

    # Keep the finest inputs untouched. Assemble each coarser row before
    # interpolating so Lanczos can read across longitude boundaries.
    finest = max(widths)
    fine, rows = [], {}
    for path, (width, west, north) in zip(paths, grids):
        if width == finest:
            fine.append(path)
        else:
            rows.setdefault(north, []).append((west, path))
    sources = [vrt(fine)]
    for north, row in rows.items():
        left = min(x for x, _ in row)
        right = max(x for x, _ in row) + 1
        # The NW sample centre is on the integer meridian and parallel.
        x0, y0 = left-0.5/finest, north+0.5/3600
        sources.append(gdal.Warp(
            "", vrt([p for _, p in row]), format="VRT",
            outputBounds=(x0, y0-1, right-0.5/finest, y0),
            width=(right-left)*finest, height=3600, errorThreshold=0,
            resampleAlg="lanczos", overviewLevel="NONE", dstNodata=float("nan")))
    return vrt(sources)


def warp(paths, hi):
    # Anchor the virtual warp AND its GDAL blocks to the world grid.
    # Changing the requested bounds must not change Lanczos sampling.
    # Pixel centres land on XYZ vertices. Pad beyond the outer vertices
    # for gutters and filter support. Only requested windows are read.
    n = 256 * 2**hi
    step = WORLD / n
    pad = WARP_PAD
    start = -WORLD/2 - (pad+0.5)*step
    end = WORLD/2 + (pad-0.5)*step
    src = mosaic(paths)

    def make(alg):
        return gdal.Warp("", src, format="VRT", dstSRS="EPSG:3857",
                         outputBounds=(start, -end, end, -start),
                         width=n+2*pad, height=n+2*pad, errorThreshold=0,
                         outputType=gdal.GDT_Float32, dstNodata=float("nan"),
                         resampleAlg=alg, overviewLevel="NONE")

    # Pair Lanczos with a bilinear VRT on the same grid so read_blocks can
    # clamp ringing (e.g. coastal cliffs overshooting below 0 m sea) to the
    # local 3x3 bilinear envelope without softening smooth slopes.
    return make("lanczos"), make("bilinear")


def _read_band(band, x0, y0, grid, start_row, stop_row):
    bw, bh = band.GetBlockSize()
    height, width = grid.shape
    for y in range(start_row*bh, stop_row*bh, bh):
        top, bottom = max(y, y0), min(y+bh, y0+height)
        for x in range(x0//bw*bw, x0+width, bw):
            left, right = max(x, x0), min(x+bw, x0+width)
            block = band.ReadAsArray(x, y, min(bw, band.XSize-x), min(bh, band.YSize-y))
            grid[top-y0:bottom-y0, left-x0:right-x0] = block[top-y:bottom-y, left-x:right-x]


def _clamp_stripe(band, x0, y0, sub):
    height, width = sub.shape
    env = np.full((height+2, width+2), np.nan, dtype=np.float32)
    l, t = max(x0-1, 0), max(y0-1, 0)
    r, b = min(x0+width+1, band.XSize), min(y0+height+1, band.YSize)
    if l < r and t < b:
        _, bh = band.GetBlockSize()
        _read_band(band, l, t, env[t-(y0-1):b-(y0-1), l-(x0-1):r-(x0-1)],
                   t//bh, (b+bh-1)//bh)
    lo = np.fmin(np.fmin(env[:-2], env[1:-1]), env[2:])
    lo = np.fmin(np.fmin(lo[:, :-2], lo[:, 1:-1]), lo[:, 2:])
    hi = np.fmax(np.fmax(env[:-2], env[1:-1]), env[2:])
    hi = np.fmax(np.fmax(hi[:, :-2], hi[:, 1:-1]), hi[:, 2:])
    valid = np.isfinite(sub) & np.isfinite(lo)
    np.clip(sub, lo, hi, out=sub, where=valid)


def read_blocks(warped, x0, y0, grid, stripe=0, stripes=1):
    """Fill a disjoint stripe of complete GDAL block rows in a window.

    GDAL may combine blocks in a large RasterIO request. The resulting
    Lanczos values can differ by a few float32 ULPs between windows,
    enough to round shared heights to opposite sides of a half step.
    """
    warped, envelope = warped if isinstance(warped, tuple) else (warped, None)
    band = warped.GetRasterBand(1)
    _, bh = band.GetBlockSize()
    height = grid.shape[0]
    first = y0//bh
    rows = (y0+height+bh-1)//bh - first
    start = first + rows*stripe//stripes
    stop = first + rows*(stripe+1)//stripes
    if start >= stop:
        return
    _read_band(band, x0, y0, grid, start, stop)
    if envelope is not None:
        r0 = max(start*bh, y0) - y0
        r1 = min(stop*bh, y0+height) - y0
        _clamp_stripe(envelope.GetRasterBand(1), x0, y0+r0, grid[r0:r1])


@contextmanager
def window_reader(paths, hi, jobs):
    """One private GDAL warp per reader, one shared output grid per window."""
    state = local()

    def fill(x, y, grid, i):
        if not hasattr(state, "warped"):
            state.warped = warp(paths, hi)
        read_blocks(state.warped, x, y, grid, i, jobs)

    def read(x, y, width, height):
        grid = np.empty((height, width), dtype=np.float32)
        # Deep pyramids can extend past the padded world. Treat missing
        # support exactly like any other gap in the input mosaic.
        end = 256*(1 << hi)+2*WARP_PAD
        if x < 0 or y < 0 or x+width > end or y+height > end:
            grid.fill(np.nan)
            l, t = max(x, 0), max(y, 0)
            r, b = min(x+width, end), min(y+height, end)
            if l < r and t < b:
                grid[t-y:b-y, l-x:r-x] = read(l, t, r-l, b-t)
            return grid
        if jobs == 1:
            fill(x, y, grid, 0)
        else:
            pending = [pool.submit(fill, x, y, grid, i) for i in range(jobs)]
            for task in pending:
                task.result()
        return grid

    with ThreadPoolExecutor(max_workers=jobs) as pool:
        yield read


def planning_bounds(requested, known=None):
    """Omit a halo strip only if all its plans, including corners, are known."""
    result = {}
    for z, (l, t, r, b) in requested.items():
        west, north = max(0, l-1), max(0, t-1)
        east, south = min(2**z, r+1), min(2**z, b+1)
        if known and all((z, west, y) in known for y in range(north, south)):
            west = l
        if known and all((z, x, north) in known for x in range(west, east)):
            north = t
        result[z] = west, north, east, south
    return result


class ShardCache:
    """Share the reader and border plans, never the source height grids."""

    def __init__(self, read):
        self.read = read
        self.row = None
        self.known = {}

    def begin(self, bounds):
        # Shards arrive west to east, then north to south. A resumed
        # build can skip whole shards, so only reuse observed coordinates.
        top = bounds[min(bounds)][1]
        if self.row != top:
            self.known = {k: v for k, v in self.known.items() if k[2] >= bounds[k[0]][1]-1}
            self.row = top
        return {key: self.known[key] for key in self.area(bounds) if self.known.get(key) is not None}

    @staticmethod
    def area(bounds):
        for z, (l, t, r, b) in planning_bounds(bounds).items():
            for y in range(t, b):
                for x in range(l, r):
                    yield z, x, y

    def finish(self, bounds, steps):
        # Keep the last core and first halo tiles on the east and south.
        # None records an incomplete optional neighbour. A later shard
        # still reads and validates every tile in its own requested area.
        for key in self.area(bounds):
            z, x, y = key
            _, _, right, bottom = bounds[z]
            if x >= right-1 or y >= bottom-1:
                self.known[key] = steps.get(key)
            else:
                self.known.pop(key, None)


def tiles(paths, bbox, lo, hi, *, planning=False, bounds=None, warp_jobs=1, cache=None):
    requested = region_bounds(bbox, lo, hi) if bounds is None else bounds
    bounds = requested
    if planning:
        bounds = planning_bounds(requested, cache.known if cache else None)
    # Include the complete coarsest tiles, two gutter samples, and the
    # support of every subsequent low-pass filter. Warp once, never per tile.
    _, _, r, b = bounds[lo]
    # A missing finer halo may still require a coarser tile whose own
    # plan is cached. Read the union required by all zoom levels.
    l = min(box[0] >> (z-lo) for z, box in bounds.items())
    t = min(box[1] >> (z-lo) for z, box in bounds.items())
    scale = 2**(hi-lo)
    margin = 4 * scale - 2
    pitch = 256*scale
    block = (math.isqrt(MAX_SAMPLES) - 2*margin - 1) // pitch
    reader = nullcontext(cache.read) if cache else window_reader(paths, hi, warp_jobs)
    with reader as read:
        for top in range(t, b, max(1, block)):
            for left in range(l, r, max(1, block)):
                if block < 1:
                    yield from staged_tile(read, lo, hi, left, top, bounds, requested)
                    continue
                width, height = min(block, r-left), min(block, b-top)
                x0, y0 = left*pitch-margin, top*pitch-margin
                grid = read(x0+WARP_PAD, y0+WARP_PAD,
                            width*pitch+2*margin+1, height*pitch+2*margin+1)
                yield from pyramid(grid, x0, y0, bounds, lo, requested,
                                   (left, top, left+width, top+height))


def pyramid(grid, x0, y0, bounds, lo, requested, core):
    """Emit the owned tiles, returning the unquantized grid for the parent."""
    if grid.ndim != 2:
        raise ValueError("expected single-band height rasters")
    left, top, right, bottom = core
    for z in reversed(bounds):
        l, t, r, b = bounds[z]
        scale = 1 << (z-lo)
        for y in range(max(t, top*scale), min(b, bottom*scale)):
            for x in range(max(l, left*scale), min(r, right*scale)):
                i, j = x*256-x0-2, y*256-y0-2
                tile = grid[j:j+260, i:i+260]
                if tile.shape != (260, 260) or not np.isfinite(tile).all():
                    # The input mosaic can end inside the planning ring.
                    west, north, east, south = requested[z]
                    if not (west <= x < east and north <= y < south):
                        continue
                    raise ValueError(f"missing heights in {z}/{x}/{y}, supply neighbouring DEMs")
                yield (z, x, y), tile
        if z > lo:
            grid = reduce_axis(reduce_axis(grid).T).T
            x0, y0 = (x0+2)//2, (y0+2)//2
    return grid


def staged_tile(read, z, hi, x, y, bounds, requested):
    """Check coarse coverage before reading a potentially large subtree."""
    l, t, r, b = bounds[z]
    needed = l <= x < r and t <= y < b
    if needed:
        # A missing extreme sample propagates through the binomial filter.
        # A complete set of corners still requires checking the interior.
        scale = 1 << (hi-z)
        pad = 2*(scale-1)

        def ends(k):
            return (k*256-2)*scale-pad, (k*256+257)*scale+pad

        if all(np.isfinite(read(i+WARP_PAD, j+WARP_PAD, 1, 1)[0, 0])
               for i in ends(x) for j in ends(y)):
            support = (256*x-2, 256*y-2, 256*x+258, 256*y+258)
            yield from stage_grid(read, z, hi, x, y, bounds, requested, support)
            return
        l, t, r, b = requested[z]
        if l <= x < r and t <= y < b:
            raise ValueError(f"missing heights in {z}/{x}/{y}, supply neighbouring DEMs")

    # A missing or already planned neighbour can contain finer tiles
    # still needed for a shared edge.
    for k in range(z+1, hi+1):
        l, t, r, b = bounds[k]
        factor = 1 << (k-z)
        if x*factor < r and (x+1)*factor > l and y*factor < b and (y+1)*factor > t:
            for cy in (2*y, 2*y+1):
                for cx in (2*x, 2*x+1):
                    yield from staged_tile(read, z+1, hi, cx, cy, bounds, requested)
            break


def child_spans(k, start, end):
    """Split inclusive filter support at child tile boundaries, retaining gutters."""
    # The two outer strips can extend beyond a full tile in very deep
    # pyramids. Split those too, without giving them any output tiles.
    first = min(2*k, (start+2)//256+1)
    last = max(2*k+1, (end-2)//256-1)
    for i in range(first, last+1):
        yield i, start if i == first else 256*i-2, end if i == last else 256*i+258


def stage_grid(read, z, hi, x, y, bounds, requested, support, *, emit=True):
    """Reduce depth first, assembling only one level of unrounded children.

    Support bounds are inclusive sample coordinates at z, independent of
    ownership. Each reduction needs two more fine samples on either side.
    """
    left, top, right, bottom = support
    core = (x, y, x+1, y+1) if emit else (0, 0, 0, 0)
    scale = 1 << (hi-z)
    pad = 2*(scale-1)
    w, h = (right-left)*scale+2*pad+1, (bottom-top)*scale+2*pad+1
    if w*h <= MAX_SAMPLES:
        x0, y0 = left*scale-pad, top*scale-pad
        grid = read(x0+WARP_PAD, y0+WARP_PAD, w, h)
        levels = {k: bounds[k] for k in range(z, hi+1)}
        return (yield from pyramid(grid, x0, y0, levels, z, requested, core))
    if z == hi:
        raise ValueError("sample budget too small for a terrain tile and filter margins")

    x0, y0 = 2*left-2, 2*top-2
    x1, y1 = 2*right+2, 2*bottom+2
    joined = np.empty((y1-y0+1, x1-x0+1), np.float32)
    for cy, b, d in child_spans(y, y0, y1):
        for cx, a, c in child_spans(x, x0, x1):
            owned = emit and cx//2 == x and cy//2 == y
            child = yield from stage_grid(read, z+1, hi, cx, cy, bounds, requested,
                                          (a, b, c, d), emit=owned)
            joined[b-y0:d-y0+1, a-x0:c-x0+1] = child
    grid = reduce_axis(reduce_axis(joined).T).T
    return (yield from pyramid(grid, left, top, {z: bounds[z]}, z, requested, core))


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


def source_tiles(args, *, planning=False, bounds=None, cache=None):
    return tiles(args.sources, args.bbox, args.min_zoom, args.max_zoom,
                 planning=planning, bounds=bounds, warp_jobs=getattr(args, "warp_jobs", 1), cache=cache)


def planned_sources(args, plan, bounds=None, *, cache=None):
    """Plan through the halo once, then replay just the requested float32 tiles."""
    if bounds is None:
        bounds = region_bounds(args.bbox, args.min_zoom, args.max_zoom)
    keys = []
    # Wide zoom spans can exceed the memory budget even in a single
    # checkpoint. Spill without retaining the original GDAL windows.
    with tempfile.SpooledTemporaryFile(max_size=4*MAX_SAMPLES) as samples:
        for xyz, grid in source_tiles(args, planning=True, bounds=bounds, cache=cache):
            plan(xyz, grid)
            z, x, y = xyz
            l, t, r, b = bounds[z]
            if l <= x < r and t <= y < b:
                keys.append(xyz)
                samples.write(grid.astype("<f4", copy=False).tobytes())
        samples.seek(0)
        for xyz in keys:
            grid = np.frombuffer(samples.read(260*260*4), "<f4").reshape(260, 260)
            yield xyz, grid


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


def planned_tiles(args, step, *, bounds=None, cache=None):
    """Lock all steps before rounding any overlap, including shard boundaries."""
    if step in PROFILES:
        steps = cache.begin(bounds) if cache else {}

        def plan(xyz, grid):
            if xyz not in steps:
                steps[xyz] = plan_steps(grid, step, args.hybrid_policy, z=xyz[0])

        for xyz, grid in planned_sources(args, plan, bounds, cache=cache):
            yield xyz, common_edges(grid, xyz, steps), steps[xyz]
        if cache:
            cache.finish(bounds, steps)
    else:
        for xyz, grid in source_tiles(args, bounds=bounds, cache=cache):
            yield xyz, grid, np.array([[step]])


def parameters(steps):
    if steps.size not in (1, 16):
        raise ValueError("expected 1 or 16 step values")
    finest = float(steps.min())
    if not finest > 0:
        raise ValueError("step must be positive")
    shifts = 0
    for i, s in enumerate(steps.flat):
        ratio = float(s) / finest
        shift = round(math.log2(ratio)) if ratio > 0 else -1
        if not 0 <= shift <= 3 or ratio != 1 << shift:
            raise ValueError("block steps must be power-of-two multiples within 1–8x of the finest step")
        shifts |= shift << (2*i)
    return finest, shifts


def encode_tile(encoder, grid, steps, roundtrip=False):
    finest, shifts = parameters(steps)
    cmd = [encoder] + (["--roundtrip"] if roundtrip else []) + [str(finest), str(shifts)]
    return subprocess.check_output(cmd, input=grid.astype("<f4", copy=False).tobytes())


def encoded_tiles(encoder, jobs, tiles, *, cache=None):
    """Bound the queue of detached rasters passed to the Rust encoders."""
    workers = SimpleQueue()

    def encode(xyz, data, steps):
        worker = workers.get()
        try:
            worker.stdin.write(struct.pack("<fI", *parameters(steps)))
            worker.stdin.write(data)
            worker.stdin.flush()
            header = worker.stdout.read(4)
            size = int.from_bytes(header, "little")
            if len(header) != 4 or not 20 <= size < 1 << 19:
                raise OSError("invalid or missing D1 length")
            blob = worker.stdout.read(size)
            if len(blob) != size:
                raise OSError("truncated D1 tile")
            return xyz, blob, steps
        except OSError as exc:
            raise RuntimeError(f"encoder failed for {xyz}: {exc}") from exc
        finally:
            workers.put(worker)

    with ExitStack() as stack:
        for _ in range(jobs):
            worker = subprocess.Popen([encoder, "--stream"], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
            workers.put(stack.enter_context(worker))
        pending = deque()
        with ThreadPoolExecutor(max_workers=jobs) as pool:
            for xyz, grid, steps in tiles:
                # Never retain views into complete GDAL windows in queued work.
                data = grid.astype("<f4", copy=False).tobytes()
                if cache is None:
                    pending.append(pool.submit(encode, xyz, data, steps))
                else:
                    pending.append(pool.submit(cache.encode, xyz, data, steps, encode))
                if len(pending) >= 2*jobs:
                    yield pending.popleft().result()
            for future in pending:
                yield future.result()


def region_args(parser):
    parser.add_argument("--bbox", nargs=4, type=float, required=True,
                        metavar=("WEST", "SOUTH", "EAST", "NORTH"))
    parser.add_argument("--min-zoom", type=int, default=10)
    parser.add_argument("--max-zoom", type=int, default=12)
    parser.add_argument("sources", nargs="+")
    args = parser.parse_args()
    try:
        region_bounds(args.bbox, args.min_zoom, args.max_zoom)
    except ValueError as exc:
        parser.error(str(exc))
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


def build_region(args, encoder):
    def encode(bounds, cache=None):
        planned = planned_tiles(args, args.step, bounds=bounds, cache=cache)
        for xyz, blob, steps in encoded_tiles(encoder, args.jobs, planned):
            yield tile_id(*xyz), blob, steps

    def checkpointed(bounds):
        key = shards.build_key(args, encoder, Path(__file__))
        with window_reader(args.sources, args.max_zoom, args.warp_jobs) as read:
            cache = ShardCache(read)
            yield from shards.resume(args.shard_dir, key, bounds, lambda part: encode(part, cache))

    bounds = region_bounds(args.bbox, args.min_zoom, args.max_zoom)
    records = checkpointed(bounds) if args.shard_dir else encode(bounds)
    counts = Counter()
    count = split = 0

    def blobs():
        nonlocal count, split
        for key, blob, steps in records:
            count += 1
            split += blob[1] == 0x44
            counts.update(steps.flat)
            yield key, blob

    with tempfile.TemporaryDirectory(dir=args.out.parent) as scratch:
        tmp = Path(scratch) / args.out.name
        with tmp.open("wb") as out:
            write_archive(out, blobs(), args.min_zoom, args.max_zoom, scratch=scratch)
            size = out.tell()
        tmp.replace(args.out)
    return count, size, counts, split


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--jobs", "-j", type=int, default=min(4, os.cpu_count() or 1),
                        help="persistent encoder workers (default: %(default)s)")
    parser.add_argument("--warp-jobs", type=int, default=1,
                        help="independent GDAL readers sharing each output window (default: 1)")
    parser.add_argument("--shard-dir", type=Path,
                        help="checkpoint completed regional shards here and reuse them on the next run")
    parser.add_argument("--step", default="rough",
                        type=lambda s: s if s in PROFILES else vertical_step(s),
                        help="rough (default, hybrid2 with valley protection and z12 roughness), "
                             "adaptive, blocks or hybrid (up to 1 m), blocks2 or "
                             "hybrid2 (up to 2 m), or fixed metres in multiples of 1/64")
    parser.add_argument("--hybrid-policy", choices=POLICIES,
                        help="selection policy for hybrid and hybrid2 only (default: balanced)")
    args, encoder = region_args(parser)
    if args.jobs < 1:
        parser.error("--jobs must be positive")
    if args.warp_jobs < 1:
        parser.error("--warp-jobs must be positive")
    if args.hybrid_policy and args.step not in HYBRIDS:
        parser.error("--hybrid-policy requires --step hybrid or hybrid2")
    args.hybrid_policy = args.hybrid_policy or "balanced"
    count, size, counts, split = build_region(args, encoder)
    print(f"{args.out}: {count} tiles, {size:,} bytes")
    label = "Block steps:" if sum(counts.values()) > count else "Tile steps:"
    print(label, ", ".join(f"{n} × {s:g} m" for s, n in sorted(counts.items())))
    if args.step in HYBRIDS or args.step == "rough":
        print("Split tiles:", split)


if __name__ == "__main__":
    main()
