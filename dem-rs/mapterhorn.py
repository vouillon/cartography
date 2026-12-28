#!/usr/bin/env python3
"""Build DEMPACK2 archives directly from Mapterhorn PMTiles (Terrarium 512x512 WebP).

Build a wide range of zooms in several runs (z6-9, z10-12, then z13-14), and join the
packs with merge.py. Coarse tiles are reduced from those of --max-zoom, so a run reads all
of these under each tile of --min-zoom that --bbox touches and under the tiles around it,
and holds them in memory: z6-14 of a few islands takes in the neighbouring continent. A
shard (--shard-dir) is at least one tile of --min-zoom, so shards alone do not avoid it.
"""

import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor, as_completed
import gzip
import io
import math
import os
from pathlib import Path
import struct
import tempfile
import threading
import time
import urllib.error
import urllib.request

import numpy as np
from PIL import Image

from build import (HYBRIDS, POLICIES, PROFILES, common_edges, encoded_tiles,
                   plan_steps, planning_bounds, reduce_axis, vertical_step)
from dempack import LATITUDE_CAPS, region_bounds, tile_id, write_archive, write_flat_archive
from extract import Directory, read as pack_read
from merge import merge

DEFAULT_BASE_URL = "https://download.mapterhorn.com"
USER_AGENT = "osm-ng-mapterhorn/1.0"


def _read_varint(buf, pos):
    val = shift = 0
    while True:
        b = buf[pos]
        pos += 1
        val |= (b & 0x7F) << shift
        if not (b & 0x80):
            return val, pos
        shift += 7


def _decode_directory(raw):
    """Decode a PMTiles v3 directory into [(tile_id, offset, length, run_length)]."""
    pos = 0
    n, pos = _read_varint(raw, pos)
    ids = [0] * n
    acc = 0
    for i in range(n):
        d, pos = _read_varint(raw, pos)
        acc += d
        ids[i] = acc
    runs = [0] * n
    for i in range(n):
        runs[i], pos = _read_varint(raw, pos)
    lengths = [0] * n
    for i in range(n):
        lengths[i], pos = _read_varint(raw, pos)
    offsets = [0] * n
    prev_off = prev_len = 0
    for i in range(n):
        o, pos = _read_varint(raw, pos)
        off = prev_off + prev_len if (i > 0 and o == 0) else o - 1
        offsets[i] = off
        prev_off, prev_len = off, lengths[i]
    return list(zip(ids, offsets, lengths, runs))


def _decompress(data, compression):
    if compression in (0, 1):
        return data
    if compression == 2:
        return gzip.decompress(data)
    raise ValueError(f"unsupported PMTiles compression code {compression}")


def decode_terrarium_webp(raw):
    """Decode a 512x512 Terrarium WebP tile into float32 metres."""
    with Image.open(io.BytesIO(raw)) as im:
        arr = np.asarray(im.convert("RGB"), dtype=np.float32)
    return arr[..., 0] * 256.0 + arr[..., 1] + arr[..., 2] * (1.0 / 256.0) - 32768.0


def shift_to_vertices(pixels):
    """Shift a pixel-center grid (H+3, W+3) by (-0.5, -0.5) to vertex-aligned (H, W).

    Uses separable 4-tap centered cubic (-1, 9, 9, -1)/16 clamped to the local
    2x2 pixel [min, max] envelope to preserve sharp ridges without coastal ringing.
    """
    p = np.asarray(pixels, dtype=np.float32)
    # Local 2x2 envelope around each vertex (between p[1:-1, 1:-1] and p[2:, 2:]).
    c00 = p[1:-2, 1:-2]
    c01 = p[1:-2, 2:-1]
    c10 = p[2:-1, 1:-2]
    c11 = p[2:-1, 2:-1]
    lo = np.minimum(np.minimum(c00, c01), np.minimum(c10, c11))
    hi = np.maximum(np.maximum(c00, c01), np.maximum(c10, c11))
    # Horizontal half-pixel cubic on rows [0..H+2], cols -> W.
    hx = (-p[:, :-3] + 9.0 * p[:, 1:-2] + 9.0 * p[:, 2:-1] - p[:, 3:]) * (1.0 / 16.0)
    # Vertical half-pixel cubic -> (H, W).
    v = (-hx[:-3, :] + 9.0 * hx[1:-2, :] + 9.0 * hx[2:-1, :] - hx[3:, :]) * (1.0 / 16.0)
    return np.clip(v, lo, hi)


class PMTiles:
    """Minimal PMTiles v3 reader supporting local files and coalesced HTTP Range reads."""

    def __init__(self, source, *, retries=5, backoff=0.5, timeout=30):
        self.source = str(source)
        self.is_remote = self.source.startswith(("http://", "https://"))
        self.retries = retries
        self.backoff = backoff
        self.timeout = timeout
        self._lock = threading.Lock()
        self._leaves = {}
        self.missing = False

        try:
            hdr = self._read_range(0, 127)
        except urllib.error.HTTPError as exc:
            if exc.code == 404:
                self.missing = True
                return
            raise
        if len(hdr) != 127 or hdr[:7] != b"PMTiles" or hdr[7] != 3:
            raise ValueError(f"{self.source}: expected PMTiles v3 header")
        (self.root_off, self.root_len, _, _, self.leaf_off, self.leaf_len,
         self.data_off, self.data_len, _, _, _) = struct.unpack("<11Q", hdr[8:96])
        _, self.int_comp, self.tile_comp, self.tile_type, self.min_zoom, self.max_zoom = (
            struct.unpack("<6B", hdr[96:102]))
        self.root = _decode_directory(_decompress(self._read_range(self.root_off, self.root_len), self.int_comp))

    def _read_range(self, offset, length):
        if length <= 0:
            return b""
        if not self.is_remote:
            with open(self.source, "rb") as f:
                f.seek(offset)
                data = f.read(length)
            if len(data) != length:
                raise OSError(f"{self.source}: truncated read at {offset}")
            return data
        last_err = None
        for attempt in range(max(1, self.retries)):
            req = urllib.request.Request(
                self.source,
                headers={
                    "Range": f"bytes={offset}-{offset + length - 1}",
                    "User-Agent": USER_AGENT,
                },
            )
            try:
                with urllib.request.urlopen(req, timeout=self.timeout) as resp:
                    if resp.status not in (200, 206):
                        raise OSError(f"unexpected HTTP {resp.status}")
                    data = resp.read()
                if len(data) != length:
                    raise OSError(f"truncated HTTP range: got {len(data)} of {length} B")
                return data
            except urllib.error.HTTPError as exc:
                code = exc.code
                exc.close()
                if code not in (408, 429) and not (500 <= code < 600):
                    raise
                last_err = exc
            except (urllib.error.URLError, OSError, TimeoutError) as exc:
                last_err = exc
            if attempt + 1 < self.retries:
                time.sleep(min(20.0, self.backoff * (2 ** attempt)))
        raise OSError(f"failed range read on {self.source}: {last_err}") from last_err

    def _leaf(self, off, length):
        key = (off, length)
        with self._lock:
            cached = self._leaves.get(key)
        if cached is not None:
            return cached
        entries = _decode_directory(_decompress(self._read_range(self.leaf_off + off, length), self.int_comp))
        with self._lock:
            self._leaves[key] = entries
        return entries

    def locate(self, tid):
        """Return (absolute_offset, length) for tile ID tid, or None if absent."""
        if self.missing:
            return None
        entries = self.root
        for _ in range(4):
            lo, hi, idx = 0, len(entries) - 1, -1
            while lo <= hi:
                mid = (lo + hi) // 2
                if entries[mid][0] <= tid:
                    idx = mid
                    lo = mid + 1
                else:
                    hi = mid - 1
            if idx < 0:
                return None
            eid, off, length, run = entries[idx]
            if run == 0:
                entries = self._leaf(off, length)
                continue
            if tid < eid + run:
                return self.data_off + off, length
            return None
        return None

    def fetch_many(self, tids, *, max_gap=65536, max_chunk=4 << 20, download_jobs=8):
        """Fetch raw tile payloads for tids using coalesced parallel HTTP Range reads."""
        if self.missing or not tids:
            return {}
        located = []
        # Locate sequentially (or with thread pool for leaf fetches); leaf pages are cached.
        unique_tids = sorted(set(tids))
        for tid in unique_tids:
            loc = self.locate(tid)
            if loc is not None:
                located.append((loc[0], loc[1], tid))
        if not located:
            return {}
        located.sort()

        # Coalesce nearby byte spans into multi-tile Range requests.
        chunks = []
        cur_start, cur_end, cur_items = located[0][0], located[0][0] + located[0][1], [located[0]]
        for off, length, tid in located[1:]:
            end = max(cur_end, off + length)
            if off - cur_end <= max_gap and end - cur_start <= max_chunk:
                cur_end = end
                cur_items.append((off, length, tid))
            else:
                chunks.append((cur_start, cur_end - cur_start, cur_items))
                cur_start, cur_end, cur_items = off, off + length, [(off, length, tid)]
        chunks.append((cur_start, cur_end - cur_start, cur_items))

        results = {}

        def fetch_chunk(chunk):
            start, span, items = chunk
            buf = self._read_range(start, span)
            out = {}
            for off, length, tid in items:
                raw = buf[off - start:off - start + length]
                if self.tile_comp not in (0, 1):
                    raw = _decompress(raw, self.tile_comp)
                out[tid] = raw
            return out

        workers = max(1, min(download_jobs, len(chunks)))
        if workers == 1 or not self.is_remote:
            for ch in chunks:
                results.update(fetch_chunk(ch))
        else:
            with ThreadPoolExecutor(max_workers=workers) as pool:
                for fut in as_completed(pool.submit(fetch_chunk, ch) for ch in chunks):
                    results.update(fut.result())
        return results


class MapterhornSource:
    """Resolve and fetch Mapterhorn 512x512 Terrarium tiles across planet + z6 archives."""

    def __init__(self, base_url=DEFAULT_BASE_URL, *, cache_dir=None, download_jobs=8, retries=5):
        self.base_url = str(base_url).rstrip("/")
        self.cache_dir = Path(cache_dir) if cache_dir else None
        self.download_jobs = download_jobs
        self.retries = retries
        self._archives = {}
        self._lock = threading.Lock()

    def _archive_name(self, z, x, y):
        if z <= 12:
            return "planet.pmtiles"
        return f"6-{x >> (z - 6)}-{y >> (z - 6)}.pmtiles"

    def _archive(self, name):
        with self._lock:
            arch = self._archives.get(name)
        if arch is not None:
            return arch
        src = f"{self.base_url}/{name}" if self.base_url.startswith(("http://", "https://")) else str(Path(self.base_url) / name)
        arch = PMTiles(src, retries=self.retries)
        with self._lock:
            self._archives.setdefault(name, arch)
            return self._archives[name]

    def _cache_path(self, z, x, y):
        return self.cache_dir / str(z) / str(x) / f"{y}.webp"

    def fetch_tiles(self, coords, *, log=None):
        """Return dict[(z, x, y)] -> float32 (512, 512) array (missing ocean tiles omitted)."""
        coords = sorted(set(coords))
        raw_map = {}
        to_fetch = {}  # archive_name -> [(tid, (z, x, y))]

        for z, x, y in coords:
            if self.cache_dir is not None:
                cp = self._cache_path(z, x, y)
                if cp.is_file():
                    data = cp.read_bytes()
                    if data:
                        raw_map[(z, x, y)] = data
                    continue
            name = self._archive_name(z, x, y)
            to_fetch.setdefault(name, []).append((tile_id(z, x, y), (z, x, y)))

        total_bytes = 0
        for name, items in sorted(to_fetch.items()):
            arch = self._archive(name)
            tids = [tid for tid, _ in items]
            by_tid = arch.fetch_many(tids, download_jobs=self.download_jobs)
            for tid, key in items:
                raw = by_tid.get(tid)
                if raw is not None:
                    raw_map[key] = raw
                    total_bytes += len(raw)
                if self.cache_dir is not None:
                    cp = self._cache_path(*key)
                    cp.parent.mkdir(parents=True, exist_ok=True)
                    tmp = cp.parent / f".{cp.name}.{os.getpid()}.part"
                    tmp.write_bytes(raw if raw is not None else b"")
                    tmp.replace(cp)

        if log and to_fetch:
            n_req = sum(len(v) for v in to_fetch.values())
            log(f"Fetched {len(raw_map)}/{len(coords)} Mapterhorn tiles "
                f"({total_bytes / (1 << 20):.1f} MiB downloaded for {n_req} uncached)")

        # Decode WebP tiles in parallel.
        decoded = {}
        if raw_map:
            with ThreadPoolExecutor(max_workers=max(1, min(os.cpu_count() or 4, len(raw_map)))) as pool:
                futs = {pool.submit(decode_terrarium_webp, raw): key for key, raw in raw_map.items()}
                for fut in as_completed(futs):
                    decoded[futs[fut]] = fut.result()
        return decoded


def assemble_vertex_grid(decoded, z_mh, left_dem, top_dem, right_dem, bottom_dem,
                         margin_dem, *, wrap=False, fill=0.0):
    """Assemble a vertex-aligned float32 grid at z_dem = z_mh + 1 covering
    [left_dem*256 - margin_dem .. right_dem*256 + margin_dem] inclusive.
    """
    x0 = left_dem * 256 - margin_dem
    y0 = top_dem * 256 - margin_dem
    x1 = right_dem * 256 + margin_dem + 1
    y1 = bottom_dem * 256 + margin_dem + 1
    # Need pixel-center samples [x0 - 2 .. x1 + 1) for 4-tap shift_to_vertices -> (H+3, W+3).
    px0, py0 = x0 - 2, y0 - 2
    px1, py1 = x1 + 1, y1 + 1
    buf = np.full((py1 - py0, px1 - px0), fill, dtype=np.float32)

    n_mh = 1 << z_mh
    tx0 = math.floor(px0 / 512)
    tx1 = math.floor((px1 - 1) / 512) + 1
    ty0 = math.floor(py0 / 512)
    ty1 = math.floor((py1 - 1) / 512) + 1

    for ty in range(ty0, ty1):
        cy = max(0, min(ty, n_mh - 1)) if wrap else ty
        sy0 = max(py0, ty * 512)
        sy1 = min(py1, (ty + 1) * 512)
        for tx in range(tx0, tx1):
            cx = tx % n_mh if wrap else tx
            tile = decoded.get((z_mh, cx, cy))
            if tile is None:
                continue
            sx0 = max(px0, tx * 512)
            sx1 = min(px1, (tx + 1) * 512)
            if not wrap or ty == cy:
                buf[sy0 - py0:sy1 - py0, sx0 - px0:sx1 - px0] = tile[sy0 - ty * 512:sy1 - ty * 512,
                                                                     sx0 - tx * 512:sx1 - tx * 512]
            else:
                edge_row = 0 if ty < 0 else 511
                buf[sy0 - py0:sy1 - py0, sx0 - px0:sx1 - px0] = tile[edge_row:edge_row + 1,
                                                                     sx0 - tx * 512:sx1 - tx * 512]

    return shift_to_vertices(buf), x0, y0


def _bilinear_upsample_quad(parent_grid, qx, qy):
    """Bilinearly upsample one quadrant (qx, qy in {0, 1}) of parent 260x260 grid to child 256x256 core."""
    # Parent core starts at index 2; quadrant (qx, qy) covers parent indices [2+128*q .. 2+128*(q+1)].
    i0 = 2 + 128 * qx
    j0 = 2 + 128 * qy
    sub = parent_grid[j0:j0 + 129, i0:i0 + 129]
    up = np.empty((256, 256), dtype=np.float32)
    up[0::2, 0::2] = sub[:-1, :-1]
    up[0::2, 1::2] = 0.5 * (sub[:-1, :-1] + sub[:-1, 1:])
    up[1::2, 0::2] = 0.5 * (sub[:-1, :-1] + sub[1:, :-1])
    up[1::2, 1::2] = 0.25 * (sub[:-1, :-1] + sub[:-1, 1:] + sub[1:, :-1] + sub[1:, 1:])
    return up


def _should_prune(child_grid, parent_grid, qx, qy, sparse_tol, sparse_percentile=99.0,
                  sparse_cliff_tol=None, sparse_cliff_percentile=99.9):
    """Return True iff parent_grid predicts child_grid within both broad and cliff tolerances."""
    up = _bilinear_upsample_quad(parent_grid, qx, qy)
    diff = np.abs(child_grid[2:258, 2:258] - up)
    if sparse_cliff_tol is not None:
        p_broad, p_cliff = np.percentile(diff, [sparse_percentile, sparse_cliff_percentile])
        return float(p_broad) <= sparse_tol and float(p_cliff) <= sparse_cliff_tol
    return float(np.percentile(diff, sparse_percentile)) <= sparse_tol


def tile_xy(z, tid):
    """Inverse of dempack.tile_id(z, x, y)."""
    t = tid - (4**z - 1) // 3
    x = y = 0
    for bit in range(z):
        s = 1 << bit
        q = (t >> (2 * bit)) & 3
        rx = 1 & (q >> 1)
        ry = 1 & (q ^ rx)
        if not ry:
            if rx:
                x, y = s - 1 - x, s - 1 - y
            x, y = y, x
        x += s * rx
        y += s * ry
    return x, y


def list_pack_tiles(pack_path, z, *, include_flat=False):
    """Return sorted list of (x, y) tiles present at zoom z in a DEMPACK2."""
    lo_id = (4**z - 1) // 3
    hi_id = (4**(z + 1) - 1) // 3
    coords = []
    with Path(pack_path).open("rb") as f:
        d = Directory(f)
        for first, stop, roff, rcnt, _ in struct.iter_unpack("<IIII16s", d.prefix):
            if stop <= lo_id or first >= hi_id:
                continue
            page = pack_read(f, d.leaves + roff * 36, rcnt * 36)
            for start, run, ref, _, _ in struct.iter_unpack("<IIQI16s", page):
                if (ref >> 63) and not include_flat:
                    continue
                a = max(start, lo_id)
                b = min(start + run, hi_id)
                for tid in range(a, b):
                    coords.append(tile_xy(z, tid))
    coords.sort()
    return coords


def build_from_mapterhorn(source, bbox, lo, hi, out, encoder, *, step="rough",
                          hybrid_policy="balanced", jobs=4, wrap=False,
                          latitude_caps=None, sparse_zoom=None, sparse_tol=None,
                          sparse_percentile=99.0, sparse_cliff_tol=None,
                          sparse_cliff_percentile=99.9, bounds=None, log=print):
    """Build a DEMPACK2 covering z=lo..hi directly from Mapterhorn z_mh = hi - 1 tiles."""
    if not 1 <= hi <= 15 or not 0 <= lo <= hi:
        raise ValueError("expected 0 <= min-zoom <= max-zoom <= 15 and max-zoom >= 1")
    out = Path(out)
    out.parent.mkdir(parents=True, exist_ok=True)
    requested = region_bounds(bbox, lo, hi, latitude_caps=latitude_caps) if bounds is None else bounds
    planned = planning_bounds(requested, wrap=wrap, latitude_caps=latitude_caps)
    non_empty = {z: box for z, box in planned.items() if box[0] < box[2] and box[1] < box[3]}
    if not non_empty:
        raise ValueError("region has no tiles")

    # Determine exact needed tile bounds at every zoom z in lo..hi so reduction never misses a child halo.
    z_mh = hi - 1
    n_mh = 1 << z_mh
    needed_bounds = {z: planned[z] for z in range(lo, hi + 1)}
    for z in range(lo, hi):
        l, t, r, b = needed_bounds[z]
        if l < r and t < b:
            cl, ct, cr, cb = needed_bounds[z + 1]
            # Parent [l, r) needs child tiles [2*l - 1, 2*r] inclusive -> half-open [2*l - 1, 2*r + 1).
            nl = min(cl, 2 * l - 1) if cl < cr else 2 * l - 1
            nt = min(ct, 2 * t - 1) if ct < cb else 2 * t - 1
            nr = max(cr, 2 * r + 1) if cl < cr else 2 * r + 1
            nb = max(cb, 2 * b + 1) if ct < cb else 2 * b + 1
            n_child = 1 << (z + 1)
            if not wrap:
                nl = max(0, nl)
                nr = min(n_child, nr)
            nt = max(0, nt)
            nb = min(n_child, nb)
            needed_bounds[z + 1] = (nl, nt, nr, nb)

    # Fetch all required Mapterhorn tiles at z_mh = hi - 1 (512 px == 2x2 tiles at z=hi) in one pass.
    hl, ht, hr, hb = needed_bounds[hi]
    px0, py0 = hl * 256 - 4, ht * 256 - 4
    px1, py1 = hr * 256 + 4, hb * 256 + 4
    tx0, tx1 = math.floor(px0 / 512), math.floor((px1 - 1) / 512) + 1
    ty0, ty1 = math.floor(py0 / 512), math.floor((py1 - 1) / 512) + 1
    needed = []
    for ty in range(ty0, ty1):
        cy = max(0, min(ty, n_mh - 1)) if wrap else ty
        if not (0 <= cy < n_mh):
            continue
        for tx in range(tx0, tx1):
            cx = tx % n_mh if wrap else tx
            if not (0 <= cx < n_mh):
                continue
            needed.append((z_mh, cx, cy))

    t0 = time.monotonic()
    decoded = source.fetch_tiles(needed, log=log)

    # Pure-ocean fast path: no Mapterhorn tiles exist, so every sample is flat 0.0 m.
    if not decoded:
        flat_bounds = {}
        pruned = 0
        for z, (l, t, r, b) in requested.items():
            if l >= r or t >= b:
                flat_bounds[z] = (0, 0, 0, 0)
            elif sparse_zoom is not None and sparse_tol is not None and z >= sparse_zoom and z > lo:
                pruned += (r - l) * (b - t)
                flat_bounds[z] = (0, 0, 0, 0)
            else:
                flat_bounds[z] = (l, t, r, b)
        with tempfile.TemporaryDirectory(dir=out.parent) as scratch:
            tmp = Path(scratch) / out.name
            with tmp.open("wb") as target:
                count = write_flat_archive(target, flat_bounds, 0.0)
                size = target.tell()
            tmp.replace(out)
        step_val = float(step) if isinstance(step, (int, float)) else 0.25
        per_tile = 16 if step in ("blocks", "blocks2", "hybrid", "hybrid2", "rough") else 1
        if log:
            log(f"{out}: ocean fast path, {count:,} tiles (pruned {pruned:,}), {size:,} B")
        return count, size, pruned, Counter({step_val: count * per_tile}), 0

    with tempfile.TemporaryDirectory(dir=out.parent) as scratch:
        scratch = Path(scratch)
        level_files = {}  # z -> (path, {(kx, ty): slot})
        steps_by_xyz = {}
        sparse_drop = set()
        tile_bytes = 260 * 260 * 4

        # Level hi: assemble in 16x16 tile blocks and store unquantized grids to scratch file.
        chunk = 16
        hi_path = scratch / f"z{hi}.f32"
        hi_index = {}
        pl, pt, pr, pb = planned[hi]
        n_hi = 1 << hi
        with hi_path.open("wb") as f:
            slot = 0
            for by in range(ht, hb, chunk):
                bh = min(chunk, hb - by)
                for bx in range(hl, hr, chunk):
                    bw = min(chunk, hr - bx)
                    grid, gx0, gy0 = assemble_vertex_grid(
                        decoded, z_mh, bx, by, bx + bw, by + bh, 2, wrap=wrap, fill=0.0)
                    for ty in range(by, by + bh):
                        for tx in range(bx, bx + bw):
                            i, j = tx * 256 - gx0 - 2, ty * 256 - gy0 - 2
                            tile = np.ascontiguousarray(grid[j:j + 260, i:i + 260], dtype="<f4")
                            kx = tx % n_hi if wrap else tx
                            if (kx, ty) in hi_index:
                                continue
                            f.write(tile.tobytes())
                            hi_index[(kx, ty)] = slot
                            slot += 1
                            if pl <= tx < pr and pt <= ty < pb:
                                xyz = (hi, kx, ty)
                                if step in PROFILES:
                                    steps_by_xyz[xyz] = plan_steps(tile, step, hybrid_policy, z=hi)
        level_files[hi] = (hi_path, hi_index)
        decoded.clear()  # free raw 512x512 arrays immediately

        # Reduce level-by-level from z = hi - 1 down to lo.
        for z in range(hi - 1, lo - 1, -1):
            l, t, r, b = needed_bounds[z]
            if l >= r or t >= b:
                continue
            pl, pt, pr, pb = planned[z]
            nz = 1 << z
            cz = z + 1
            cn = 1 << cz
            child_path, child_index = level_files[cz]
            out_path = scratch / f"z{z}.f32"
            z_index = {}

            with child_path.open("rb") as cf, out_path.open("wb") as f:
                # Cache recently read child rows in memory (4 rows at a time).
                row_cache = {}

                def get_child(cx, cy):
                    if wrap:
                        cx %= cn
                        cy = max(0, min(cy, cn - 1))
                    else:
                        cx = max(0, min(cx, cn - 1))
                        cy = max(0, min(cy, cn - 1))
                    row = row_cache.get(cy)
                    if row is None:
                        row = {}
                        row_cache[cy] = row
                        if len(row_cache) > 6:
                            oldest = min(row_cache)
                            if oldest != cy:
                                del row_cache[oldest]
                    tile = row.get(cx)
                    if tile is None:
                        s = child_index.get((cx, cy))
                        if s is None:
                            tile = np.zeros((260, 260), dtype=np.float32)
                        else:
                            cf.seek(s * tile_bytes)
                            tile = np.frombuffer(cf.read(tile_bytes), "<f4").reshape(260, 260)
                        row[cx] = tile
                    return tile

                slot = 0
                buf = np.empty((523, 523), dtype=np.float32)
                for ty in range(t, b):
                    cy0 = 2 * ty
                    ys = [(cy0 - 1, 0, 6, 252, 258), (cy0, 6, 262, 2, 258),
                          (cy0 + 1, 262, 518, 2, 258), (cy0 + 2, 518, 523, 2, 7)]
                    for tx in range(l, r):
                        kx = tx % nz if wrap else tx
                        if (kx, ty) in z_index:
                            continue
                        cx0 = 2 * tx
                        xs = [(cx0 - 1, 0, 6, 252, 258), (cx0, 6, 262, 2, 258),
                              (cx0 + 1, 262, 518, 2, 258), (cx0 + 2, 518, 523, 2, 7)]
                        for cy, dy0, dy1, sy0, sy1 in ys:
                            for cx, dx0, dx1, sx0, sx1 in xs:
                                buf[dy0:dy1, dx0:dx1] = get_child(cx, cy)[sy0:sy1, sx0:sx1]
                        reduced = np.ascontiguousarray(reduce_axis(reduce_axis(buf).T).T, dtype="<f4")
                        f.write(reduced.tobytes())
                        z_index[(kx, ty)] = slot
                        slot += 1
                        if pl <= tx < pr and pt <= ty < pb:
                            xyz = (z, kx, ty)
                            if step in PROFILES:
                                steps_by_xyz[xyz] = plan_steps(reduced, step, hybrid_policy, z=z)

                        # Optional sparse pruning of children at cz >= sparse_zoom.
                        if sparse_zoom is not None and sparse_tol is not None and cz >= sparse_zoom:
                            rl, rt, rr, rb = requested[cz]
                            for qy in (0, 1):
                                cy = cy0 + qy
                                if not (rt <= cy < rb):
                                    continue
                                for qx in (0, 1):
                                    cx = cx0 + qx
                                    if not (rl <= cx < rr):
                                        continue
                                    c_grid = get_child(cx, cy)
                                    if _should_prune(c_grid, reduced, qx, qy, sparse_tol,
                                                     sparse_percentile, sparse_cliff_tol,
                                                     sparse_cliff_percentile):
                                        sparse_drop.add((cz, cx % cn if wrap else cx, cy))
            level_files[z] = (out_path, z_index)

        # Encode all requested (non-pruned) tiles with common_edges and write DEMPACK2.
        def planned_records():
            for z in range(lo, hi + 1):
                l, t, r, b = requested[z]
                if l >= r or t >= b:
                    continue
                path, idx = level_files[z]
                nz = 1 << z
                with path.open("rb") as f:
                    for ty in range(t, b):
                        for tx in range(l, r):
                            kx = tx % nz if wrap else tx
                            xyz = (z, kx, ty)
                            if xyz in sparse_drop:
                                continue
                            f.seek(idx[(kx, ty)] * tile_bytes)
                            g = np.frombuffer(f.read(tile_bytes), "<f4").reshape(260, 260)
                            if step in PROFILES:
                                g = common_edges(g, xyz, steps_by_xyz, wrap=wrap)
                                st = steps_by_xyz[xyz]
                            else:
                                st = np.array([[step]])
                            yield xyz, g, st

        counts = Counter()
        count = split = 0

        def blobs():
            nonlocal count, split
            for xyz, blob, st in encoded_tiles(encoder, jobs, planned_records()):
                count += 1
                split += blob[1] == 0x44
                counts.update(st.flat)
                yield tile_id(*xyz), blob

        non_empty_z = [z for z, (l, t, r, b) in requested.items() if l < r and t < b]
        tmp = scratch / out.name
        with tmp.open("wb") as target:
            write_archive(target, blobs(), min(non_empty_z), max(non_empty_z), scratch=scratch)
            size = target.tell()
        tmp.replace(out)

    elapsed = time.monotonic() - t0
    if log:
        pruned_note = f", pruned {len(sparse_drop):,} sparse tiles" if sparse_drop else ""
        log(f"{out}: z{min(non_empty_z)}–{max(non_empty_z)}, {count:,} tiles{pruned_note}, "
            f"{size:,} bytes ({size / (1 << 20):.1f} MiB) in {elapsed:.1f}s")
    return count, size, len(sparse_drop), counts, split


def partition_bounds(requested, lo, hi, shard_hi=64):
    """Split requested bounds into disjoint integer shard bounds of at most shard_hi x shard_hi at hi."""
    l0, t0, r0, b0 = requested[lo]
    step_lo = max(1, shard_hi >> (hi - lo))
    parts = []
    for y0 in range(t0, b0, step_lo):
        y1 = min(b0, y0 + step_lo)
        for x0 in range(l0, r0, step_lo):
            x1 = min(r0, x0 + step_lo)
            part = {}
            any_tiles = False
            for z in range(lo, hi + 1):
                rl, rt, rr, rb = requested[z]
                if rl >= rr or rt >= rb:
                    part[z] = (0, 0, 0, 0)
                    continue
                scale = 1 << (z - lo)
                sl, sr = max(rl, x0 * scale), min(rr, x1 * scale)
                st, sb = max(rt, y0 * scale), min(rb, y1 * scale)
                if sl < sr and st < sb:
                    part[z] = (sl, st, sr, sb)
                    any_tiles = True
                else:
                    part[z] = (0, 0, 0, 0)
            if any_tiles:
                parts.append(((x0, y0), part))
    return parts


def _valid_shard(path):
    if not path.is_file():
        return False
    try:
        with path.open("rb") as f:
            return Directory(f).count > 0
    except (OSError, ValueError):
        return False


def build_sharded(source, bbox, lo, hi, out, shard_dir, encoder, *, step="rough",
                  hybrid_policy="balanced", jobs=4, wrap=False, latitude_caps=None,
                  sparse_zoom=None, sparse_tol=None, sparse_percentile=99.0,
                  sparse_cliff_tol=None, sparse_cliff_percentile=99.9,
                  shard_hi=64, log=print):
    """Build a large region in bounded-RAM resumable shards and merge into out."""
    out = Path(out)
    shard_dir = Path(shard_dir)
    shard_dir.mkdir(parents=True, exist_ok=True)
    requested = region_bounds(bbox, lo, hi, latitude_caps=latitude_caps)
    parts = partition_bounds(requested, lo, hi, shard_hi=shard_hi)

    shard_paths = []
    done = 0
    pending = []
    for (x0, y0), part in parts:
        sp = shard_dir / f"s_{lo}_{hi}_{x0}_{y0}.dempack"
        shard_paths.append(sp)
        if _valid_shard(sp):
            done += 1
        else:
            pending.append((x0, y0, part, sp))

    total = len(parts)
    if log:
        log(f"Sharded build z{lo}–{hi}: {total} shards ({done} already valid, {len(pending)} to build)")

    started = time.monotonic()
    built = 0
    total_pruned = 0
    for x0, y0, part, sp in pending:
        t0 = time.monotonic()
        cnt, sz, pruned, _, _ = build_from_mapterhorn(
            source, bbox, lo, hi, sp, encoder, step=step, hybrid_policy=hybrid_policy,
            jobs=jobs, wrap=wrap, latitude_caps=latitude_caps,
            sparse_zoom=sparse_zoom, sparse_tol=sparse_tol,
            sparse_percentile=sparse_percentile, sparse_cliff_tol=sparse_cliff_tol,
            sparse_cliff_percentile=sparse_cliff_percentile, bounds=part, log=None)
        built += 1
        done += 1
        total_pruned += pruned
        dt = time.monotonic() - t0
        wall = time.monotonic() - started
        eta = (wall / built) * (len(pending) - built)
        if log:
            pnote = f", pruned {pruned:,}" if pruned else ""
            log(f"[{done}/{total}] ({x0},{y0}): {cnt:,} tiles{pnote}, "
                f"{sz / (1 << 20):.1f} MiB ({dt:.1f}s) | elapsed {wall / 60:.1f}m, ETA {eta / 60:.1f}m")

    t_m = time.monotonic()
    count, unique, size, mlo, mhi = merge(shard_paths, out)
    if log:
        log(f"Merged -> {out}: z{mlo}–{mhi}, {count:,} tiles, {unique:,} unique, "
            f"{size:,} bytes ({size / (1 << 20):.1f} MiB) in {time.monotonic() - t_m:.1f}s")
    return count, size, total_pruned


def build_sparse_children(source, parent_pack, child_z, out, encoder, *, step="rough",
                          hybrid_policy="balanced", jobs=4, wrap=False,
                          sparse_tol=4.0, sparse_percentile=99.0,
                          sparse_cliff_tol=None, sparse_cliff_percentile=99.9,
                          block_size=16, log=print):
    """Build sparse child_z tiles only inside surviving non-flat (child_z - 1) parent tiles."""
    if not 2 <= child_z <= 15:
        raise ValueError("expected 2 <= child_z <= 15")
    out = Path(out)
    out.parent.mkdir(parents=True, exist_ok=True)
    parent_z = child_z - 1
    z_mh = child_z - 1
    n_mh = 1 << z_mh
    parents = list_pack_tiles(parent_pack, parent_z, include_flat=False)
    if not parents:
        raise ValueError(f"{parent_pack}: no non-flat parent tiles at z{parent_z}")

    # Group parents into spatial block_size x block_size cells to bound RAM and coalesce fetches.
    blocks = {}
    for px, py in parents:
        blocks.setdefault((px // block_size, py // block_size), []).append((px, py))
    ordered_blocks = sorted(blocks.items())

    t0 = time.monotonic()
    if log:
        log(f"Parent-guided sparse z{child_z}: {len(parents):,} surviving z{parent_z} parents "
            f"in {len(ordered_blocks)} spatial blocks")

    tile_bytes = 260 * 260 * 4
    kept_index = {}  # (child_z, cx, cy) -> slot
    kept_steps = {}
    pruned = 0

    with tempfile.TemporaryDirectory(dir=out.parent) as scratch:
        scratch = Path(scratch)
        kept_path = scratch / f"z{child_z}.f32"
        slot = 0
        with kept_path.open("wb") as kf:
            for bi, ((bx, by), cell_parents) in enumerate(ordered_blocks, 1):
                needed = set()
                for px, py in cell_parents:
                    for dy in (-1, 0, 1):
                        ny = max(0, min(py + dy, n_mh - 1)) if wrap else py + dy
                        if not (0 <= ny < n_mh):
                            continue
                        for dx in (-1, 0, 1):
                            nx = (px + dx) % n_mh if wrap else px + dx
                            if 0 <= nx < n_mh:
                                needed.add((z_mh, nx, ny))
                decoded = source.fetch_tiles(sorted(needed))
                block_kept = 0
                for px, py in cell_parents:
                    if (z_mh, px, py) not in decoded:
                        pruned += 4
                        continue
                    grid, gx0, gy0 = assemble_vertex_grid(
                        decoded, z_mh, 2 * px, 2 * py, 2 * px + 2, 2 * py + 2, 6, wrap=wrap, fill=0.0)
                    reduced = reduce_axis(reduce_axis(grid[:523, :523]).T).T
                    for qy in (0, 1):
                        cy = 2 * py + qy
                        for qx in (0, 1):
                            cx = 2 * px + qx
                            i, j = cx * 256 - gx0 - 2, cy * 256 - gy0 - 2
                            c_grid = np.ascontiguousarray(grid[j:j + 260, i:i + 260], dtype="<f4")
                            if _should_prune(c_grid, reduced, qx, qy, sparse_tol,
                                             sparse_percentile, sparse_cliff_tol,
                                             sparse_cliff_percentile):
                                pruned += 1
                                continue
                            xyz = (child_z, cx, cy)
                            kf.write(c_grid.tobytes())
                            kept_index[xyz] = slot
                            slot += 1
                            block_kept += 1
                            if step in PROFILES:
                                kept_steps[xyz] = plan_steps(c_grid, step, hybrid_policy, z=child_z)
                decoded.clear()
                if log and (bi == len(ordered_blocks) or bi % 10 == 0):
                    log(f"  block {bi}/{len(ordered_blocks)}: {len(kept_index):,} kept, {pruned:,} pruned")

        if not kept_index:
            if log:
                log(f"No z{child_z} tiles exceeded thresholds ({pruned:,} pruned); skipping {out}")
            return 0, 0, pruned, Counter(), 0

        def planned_records():
            with kept_path.open("rb") as kf:
                for xyz, s in kept_index.items():
                    kf.seek(s * tile_bytes)
                    g = np.frombuffer(kf.read(tile_bytes), "<f4").reshape(260, 260)
                    if step in PROFILES:
                        g = common_edges(g, xyz, kept_steps, wrap=wrap)
                        st = kept_steps[xyz]
                    else:
                        st = np.array([[step]])
                    yield xyz, g, st

        counts = Counter()
        count = split = 0

        def blobs():
            nonlocal count, split
            for xyz, blob, st in encoded_tiles(encoder, jobs, planned_records()):
                count += 1
                split += blob[1] == 0x44
                counts.update(st.flat)
                yield tile_id(*xyz), blob

        tmp = scratch / out.name
        with tmp.open("wb") as target:
            write_archive(target, blobs(), child_z, child_z, scratch=scratch)
            size = target.tell()
        tmp.replace(out)

    elapsed = time.monotonic() - t0
    if log:
        log(f"{out}: z{child_z}, {count:,} tiles (pruned {pruned:,}), "
            f"{size:,} bytes ({size / (1 << 20):.1f} MiB) in {elapsed:.1f}s")
    return count, size, pruned, counts, split


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--bbox", nargs=4, type=float, metavar=("W", "S", "E", "N"))
    parser.add_argument("--parent-pack", type=Path,
                        help="existing DEMPACK2 with surviving (max-zoom - 1) tiles for parent-guided sparse build")
    parser.add_argument("--min-zoom", type=int, default=6,
                        help="coarsest zoom (default: %(default)s); far from --max-zoom, it "
                             "widens the area read to whole tiles of this zoom (see above)")
    parser.add_argument("--max-zoom", type=int, default=13,
                        help="finest zoom, whose tiles are read (default: %(default)s)")
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--base-url", default=DEFAULT_BASE_URL,
                        help="Mapterhorn PMTiles base URL or local directory (default: %(default)s)")
    parser.add_argument("--cache-dir", type=Path,
                        help="optional local cache directory for fetched WebP tiles")
    parser.add_argument("--jobs", "-j", type=int, default=min(4, os.cpu_count() or 1))
    parser.add_argument("--download-jobs", type=int, default=8)
    parser.add_argument("--retries", type=int, default=5)
    parser.add_argument("--step", default="rough",
                        type=lambda s: s if s in PROFILES else vertical_step(s))
    parser.add_argument("--hybrid-policy", choices=POLICIES)
    parser.add_argument("--wrap", action="store_true")
    parser.add_argument("--latitude-caps", action="store_true")
    parser.add_argument("--sparse-zoom", type=int,
                        help="prune tiles at zoom >= N when parent tile predicts them within --sparse-tol")
    parser.add_argument("--sparse-tol", type=float,
                        help="percentile error threshold in metres for sparse pruning")
    parser.add_argument("--sparse-percentile", type=float, default=99.0,
                        help="error percentile used by --sparse-tol (default: 99.0)")
    parser.add_argument("--sparse-cliff-tol", type=float,
                        help="optional narrow-cliff error threshold (e.g. p99.9) so sea cliffs & gorges are kept")
    parser.add_argument("--sparse-cliff-percentile", type=float, default=99.9,
                        help="error percentile used by --sparse-cliff-tol (default: 99.9)")
    parser.add_argument("--shard-dir", type=Path,
                        help="build in bounded-RAM resumable shards here and merge into --out")
    parser.add_argument("--shard-size", type=int, default=64,
                        help="max shard width/height in max-zoom tiles for --shard-dir (default: 64)")
    args = parser.parse_args()
    if args.hybrid_policy and args.step not in HYBRIDS:
        parser.error("--hybrid-policy requires --step hybrid or hybrid2")
    if args.parent_pack:
        if args.sparse_tol is None:
            parser.error("--parent-pack requires --sparse-tol")
    else:
        if not args.bbox:
            parser.error("expected --bbox W S E N (or --parent-pack PATH)")
        if (args.sparse_zoom is None) != (args.sparse_tol is None):
            parser.error("--sparse-zoom and --sparse-tol must be supplied together")

    target = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent / "target"))
    encoder = target / "release" / "dem"
    if not encoder.is_file():
        parser.error("first run cargo build --offline --release --manifest-path dem-rs/Cargo.toml")

    src = MapterhornSource(
        args.base_url, cache_dir=args.cache_dir,
        download_jobs=args.download_jobs, retries=args.retries)
    caps = LATITUDE_CAPS if args.latitude_caps else None
    policy = args.hybrid_policy or "balanced"
    if args.parent_pack:
        build_sparse_children(
            src, args.parent_pack, args.max_zoom, args.out, encoder,
            step=args.step, hybrid_policy=policy, jobs=args.jobs, wrap=args.wrap,
            sparse_tol=args.sparse_tol, sparse_percentile=args.sparse_percentile,
            sparse_cliff_tol=args.sparse_cliff_tol,
            sparse_cliff_percentile=args.sparse_cliff_percentile)
    elif args.shard_dir:
        build_sharded(
            src, tuple(args.bbox), args.min_zoom, args.max_zoom, args.out, args.shard_dir, encoder,
            step=args.step, hybrid_policy=policy, jobs=args.jobs, wrap=args.wrap,
            latitude_caps=caps, sparse_zoom=args.sparse_zoom, sparse_tol=args.sparse_tol,
            sparse_percentile=args.sparse_percentile, sparse_cliff_tol=args.sparse_cliff_tol,
            sparse_cliff_percentile=args.sparse_cliff_percentile, shard_hi=args.shard_size)
    else:
        build_from_mapterhorn(
            src, tuple(args.bbox), args.min_zoom, args.max_zoom, args.out, encoder,
            step=args.step, hybrid_policy=policy, jobs=args.jobs, wrap=args.wrap,
            latitude_caps=caps, sparse_zoom=args.sparse_zoom, sparse_tol=args.sparse_tol,
            sparse_percentile=args.sparse_percentile, sparse_cliff_tol=args.sparse_cliff_tol,
            sparse_cliff_percentile=args.sparse_cliff_percentile)


if __name__ == "__main__":
    main()
