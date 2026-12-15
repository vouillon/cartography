#!/usr/bin/env python3
"""Build a regional DEMPACK1 from local, datum-matched DEMs in metres."""

import argparse
from collections import Counter, deque
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack, contextmanager, nullcontext
import hashlib
import io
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
import shards

WORLD = 2 * math.pi * 6378137
PAGE = 256
RESIDENT_LIMIT = 16384
LIMIT = 65535 * PAGE  # u16 root count, at most one run per tile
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


def region_bounds(bbox, lo, hi):
    requested = {z: extent(bbox, z) for z in range(lo, hi + 1)}
    if sum((r-l)*(b-t) for l, t, r, b in requested.values()) > LIMIT:
        raise ValueError(f"region exceeds {LIMIT} tiles, reduce bounds or zoom")
    return requested


WARP_PAD = 256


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
    warped = gdal.Warp("", src, format="VRT", dstSRS="EPSG:3857",
                       outputBounds=(start, -end, end, -start),
                       width=n+2*pad, height=n+2*pad, errorThreshold=0,
                       outputType=gdal.GDT_Float32, dstNodata=float("nan"),
                       resampleAlg="lanczos", overviewLevel="NONE")
    return warped


def read_blocks(warped, x0, y0, grid, stripe=0, stripes=1):
    """Fill a disjoint stripe of complete GDAL block rows in a window.

    GDAL may combine blocks in a large RasterIO request. The resulting
    Lanczos values can differ by a few float32 ULPs between windows,
    enough to round shared heights to opposite sides of a half step.
    """
    band = warped.GetRasterBand(1)
    bw, bh = band.GetBlockSize()
    height, width = grid.shape
    first = y0//bh
    rows = (y0+height+bh-1)//bh - first
    start = first + rows*stripe//stripes
    stop = first + rows*(stripe+1)//stripes
    for y in range(start*bh, stop*bh, bh):
        top, bottom = max(y, y0), min(y+bh, y0+height)
        for x in range(x0//bw*bw, x0+width, bw):
            left, right = max(x, x0), min(x+bw, x0+width)
            block = band.ReadAsArray(x, y, min(bw, band.XSize-x), min(bh, band.YSize-y))
            grid[top-y0:bottom-y0, left-x0:right-x0] = block[top-y:bottom-y, left-x:right-x]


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
    if block < 1:
        raise ValueError("zoom span too large, raise --min-zoom")
    reader = nullcontext(cache.read) if cache else window_reader(paths, hi, warp_jobs)
    with reader as read:
        for top in range(t, b, block):
            for left in range(l, r, block):
                width, height = min(block, r-left), min(block, b-top)
                x0, y0 = left*pitch-margin, top*pitch-margin
                grid = read(x0+WARP_PAD, y0+WARP_PAD,
                            width*pitch+2*margin+1, height*pitch+2*margin+1)
                yield from pyramid(grid, x0, y0, bounds, lo, requested)


def pyramid(grid, x0, y0, bounds, lo, requested):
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
                    # The input mosaic can end inside the planning ring.
                    west, north, east, south = requested[z]
                    if not (west <= x < east and north <= y < south):
                        continue
                    raise ValueError(f"missing heights in {z}/{x}/{y}, supply neighbouring DEMs")
                yield (z, x, y), tile
        if z > lo:
            grid = reduce_axis(reduce_axis(grid).T).T
            x0, y0 = (x0+2)//2, (y0+2)//2


def stage_tiles(data, blobs):
    """Write unique D1 payloads once in arrival order, retaining only metadata."""
    index = {}
    candidates = {}
    for key, blob in blobs:
        if key in index:
            raise ValueError(f"duplicate DEM tile ID {key}")
        if len(index) >= LIMIT:
            raise ValueError(f"region exceeds {LIMIT} tiles")
        if blob[1] & 1:
            index[key] = (1 << 63) | int.from_bytes(blob[8:12], "little")
            continue
        size = len(blob)
        if size >= 1 << 19:
            raise ValueError("D1 blob exceeds 19-bit length")
        digest = hashlib.sha256(blob).digest()[:16]
        # Never merge unequal payloads solely because their store keys match.
        positions = candidates.setdefault((digest, size), [])
        for pos in positions:
            data.seek(pos)
            if data.read(size) == blob:
                break
        else:
            pos = data.seek(0, os.SEEK_END)
            data.write(blob)
            positions.append(pos)
        index[key] = (pos, size, digest)
    return index


def write_directory(out, lo, hi, count, entries, hashes, length):
    """Keep small packs compatible. Larger packs have independently verifiable leaves."""
    pages = (len(entries)+PAGE-1)//PAGE
    paged = count > RESIDENT_LIMIT
    leaves = 64 + pages * (32 if paged else 16)
    start = leaves + (len(entries)*36 if paged else len(entries)*16 + len(hashes))
    out.write(struct.pack("<8sBBHBBHQQQQIIQ", b"DEMPACK1", lo, hi, 256, 2, 6 if paged else 2,
                          pages, 64, leaves, start, length, count, len(hashes)//16, 0))
    if not paged:
        for i in range(0, len(entries), PAGE):
            n = min(PAGE, len(entries)-i)
            out.write(struct.pack("<IIII", entries[i][0], i*16, n*16, n))
        for key, run, ref, _ in entries:
            out.write(struct.pack("<IIQ", key, run, ref))
        out.write(hashes)
        return

    # Each leaf carries the global blob index and content key, including
    # references to payloads first encountered in a different leaf.
    def leaf(rows):
        buf = bytearray()
        for key, run, ref, index in rows:
            digest = hashes[index*16:index*16+16] if index is not None else bytes(16)
            buf.extend(struct.pack("<IIQI16s", key, run, ref, index or 0, digest))
        return buf

    for i in range(0, len(entries), PAGE):
        rows = entries[i:i+PAGE]
        buf = leaf(rows)
        end = rows[-1][0] + rows[-1][1]
        out.write(struct.pack("<IIII16s", rows[0][0], end, i*36, len(buf),
                              hashlib.sha256(buf).digest()[:16]))
    for i in range(0, len(entries), PAGE):
        out.write(leaf(entries[i:i+PAGE]))


def write_archive(out, blobs, lo, hi, *, scratch=None):
    """Assemble DEMPACK1 in Hilbert order from a single pass over arbitrary input."""
    with tempfile.TemporaryFile(dir=scratch) as data:
        index = stage_tiles(data, blobs)
        entries, offsets = [], {}
        hashes = bytearray()
        length = 0
        for key in sorted(index):
            ref = index[key]
            ordinal = None
            if isinstance(ref, tuple):
                pos, size, digest = ref
                # First occurrence in sorted order determines both the
                # payload offset and the position in the store key table.
                if pos not in offsets:
                    offsets[pos] = (length | size << 44, len(offsets))
                    hashes.extend(digest)
                    length += size
                ref, ordinal = offsets[pos]
            if entries and entries[-1][0]+entries[-1][1] == key and entries[-1][2] == ref:
                entries[-1][1] += 1
            else:
                entries.append([key, 1, ref, ordinal])
        write_directory(out, lo, hi, len(index), entries, hashes, length)
        for pos, (ref, _) in offsets.items():
            data.seek(pos)
            size = ref >> 44
            blob = data.read(size)
            if len(blob) != size:
                raise OSError("truncated staged D1 tile")
            out.write(blob)


def archive(blobs, lo, hi):
    """Convenience wrapper for small in-memory packs."""
    out = io.BytesIO()
    write_archive(out, blobs, lo, hi)
    return out.getvalue()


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
    # A complete checkpoint shard fits in RAM. Larger builds spill to a
    # temporary file, retaining no references to the original GDAL windows.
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
    finest = steps.min()
    shifts = sum(int(math.log2(s/finest)) << (2*i) for i, s in enumerate(steps.flat))
    return finest, shifts


def encode_tile(encoder, grid, steps, roundtrip=False):
    finest, shifts = parameters(steps)
    cmd = [encoder] + (["--roundtrip"] if roundtrip else []) + [str(finest), str(shifts)]
    return subprocess.check_output(cmd, input=grid.astype("<f4", copy=False).tobytes())


def encoded_tiles(encoder, jobs, tiles):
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
                pending.append(pool.submit(encode, xyz, data, steps))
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
