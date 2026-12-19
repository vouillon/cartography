#!/usr/bin/env python3
"""Per-shard Copernicus GLO-30 catalog lookup and resumable global macro-shard builder."""

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
import math
import os
from pathlib import Path
import re
import shutil
import tempfile
import threading
import time
import urllib.error
import urllib.parse
import urllib.request

from osgeo import gdal

from build import (HYBRIDS, POLICIES, PROFILES, build_region, vertical_step)
from coarse import reduce_from_pack
from dempack import LATITUDE_CAPS, MAX_LAT, extent, region_bounds
from extract import Directory
from merge import merge
from r2 import validate_pack

TILE_RE = re.compile(r"Copernicus_DSM_COG_10_([NS])(\d{2})_00_([EW])(\d{3})_00_DEM")
DEFAULT_BUCKET = "https://copernicus-dem-30m.s3.amazonaws.com"
VSICURL_PREFIX = "/vsicurl/"


def tile_name(lat, lon):
    ns = "N" if lat >= 0 else "S"
    ew = "E" if lon >= 0 else "W"
    return f"Copernicus_DSM_COG_10_{ns}{abs(lat):02d}_00_{ew}{abs(lon):03d}_00_DEM"


def parse_tile_coords(text):
    m = TILE_RE.search(text)
    if not m:
        return None
    ns, lat, ew, lon = m.groups()
    y = int(lat) if ns == "N" else -int(lat)
    x = int(lon) if ew == "E" else -int(lon)
    return y, x


def index_directory(root):
    """Index local GLO-30 .tif files by (south_lat, west_lon) without opening them."""
    catalog = {}
    for path in Path(root).rglob("*.tif"):
        coords = parse_tile_coords(path.name)
        if coords is not None:
            catalog[coords] = str(path)
    return catalog


def index_tile_list(path, base_url=DEFAULT_BUCKET):
    """Index a Copernicus tileList.txt as /vsicurl/ paths by (south_lat, west_lon)."""
    base = base_url.rstrip("/")
    catalog = {}
    for line in Path(path).read_text().splitlines():
        name = line.strip().rstrip("/")
        if not name:
            continue
        coords = parse_tile_coords(name)
        if coords is not None:
            catalog[coords] = f"{VSICURL_PREFIX}{base}/{name}/{name}.tif"
    return catalog


def remote_url(source):
    """Return the HTTP(S) URL for a /vsicurl/ source path, or None for local paths."""
    if source.startswith(VSICURL_PREFIX):
        return source[len(VSICURL_PREFIX):]
    if source.startswith(("http://", "https://")):
        return source
    return None


def download_file(url, dest, *, retries=5, backoff=1.0, timeout=60):
    """Download url to dest atomically with exponential-backoff retries."""
    dest = Path(dest)
    if dest.is_file() and dest.stat().st_size > 0:
        return dest
    dest.parent.mkdir(parents=True, exist_ok=True)
    last_err = None
    for attempt in range(max(1, retries)):
        part = dest.parent / f".{dest.name}.{os.getpid()}.{threading.get_ident()}.part"
        try:
            req = urllib.request.Request(url, headers={"User-Agent": "osm-ng-dem-glo30"})
            with urllib.request.urlopen(req, timeout=timeout) as resp:
                expected = resp.headers.get("Content-Length")
                expected_len = int(expected) if expected is not None else None
                written = 0
                with part.open("wb") as out:
                    while True:
                        chunk = resp.read(1 << 20)
                        if not chunk:
                            break
                        out.write(chunk)
                        written += len(chunk)
            if written == 0:
                raise OSError(f"empty download from {url}")
            if expected_len is not None and written != expected_len:
                raise OSError(f"truncated download from {url}: got {written} of {expected_len} bytes")
            part.replace(dest)
            return dest
        except urllib.error.HTTPError as exc:
            part.unlink(missing_ok=True)
            last_err = exc
            if exc.code not in (408, 429) and not (500 <= exc.code < 600):
                exc.close()
                raise
            exc.close()
        except (urllib.error.URLError, OSError, TimeoutError) as exc:
            part.unlink(missing_ok=True)
            last_err = exc
        if attempt + 1 < retries:
            time.sleep(min(30.0, backoff * (2 ** attempt)))
    raise OSError(f"failed to download {url} after {retries} attempts: {last_err}") from last_err


def ensure_tile_list(path, bucket_url=DEFAULT_BUCKET, *, retries=5, backoff=1.0, timeout=60):
    """Ensure tileList.txt exists locally, downloading it from bucket_url if missing."""
    path = Path(path)
    if path.is_file() and path.stat().st_size > 0:
        return path
    url = f"{bucket_url.rstrip('/')}/tileList.txt"
    return download_file(url, path, retries=retries, backoff=backoff, timeout=timeout)


def prefetch_sources(sources, cache_dir, *, download_jobs=8, retries=5, backoff=1.0, timeout=60):
    """Download any remote /vsicurl/ sources into cache_dir concurrently, returning local paths."""
    cache_dir = Path(cache_dir)
    cache_dir.mkdir(parents=True, exist_ok=True)
    jobs = {}
    resolved = list(sources)
    for idx, src in enumerate(sources):
        url = remote_url(src)
        if url is None:
            continue
        name = Path(urllib.parse.urlparse(url).path).name
        if not name:
            raise ValueError(f"cannot determine filename for {url}")
        dest = cache_dir / name
        resolved[idx] = str(dest)
        jobs.setdefault(url, dest)
    if not jobs:
        return resolved

    with ThreadPoolExecutor(max_workers=max(1, min(download_jobs, len(jobs)))) as pool:
        futures = {
            pool.submit(download_file, url, dest, retries=retries, backoff=backoff, timeout=timeout): url
            for url, dest in jobs.items()
        }
        for fut in as_completed(futures):
            fut.result()
    return resolved


def tile_bbox(z, x, y):
    """Geographic (west, south, east, north) bounds of XYZ tile (z, x, y)."""
    n = 1 << z
    west = x * 360.0 / n - 180.0
    east = (x + 1) * 360.0 / n - 180.0

    def lat(row):
        return math.degrees(math.atan(math.sinh(math.pi * (1 - 2 * row / n))))

    # Clamp slightly inside MAX_LAT so region_bounds accepts polar tiles.
    limit = math.nextafter(MAX_LAT, 0.0)
    north = min(limit, lat(y))
    south = max(-limit, lat(y + 1))
    return west, south, east, north


def select_tiles(catalog, bbox, *, margin_deg=0.5, wrap=True):
    """Return sorted GLO-30 source paths intersecting bbox + margin, wrapping +-180 deg."""
    west, south, east, north = bbox
    lat_lo = max(-90, math.floor(south - margin_deg))
    lat_hi = min(89, math.floor(north + margin_deg))
    lon_lo = math.floor(west - margin_deg)
    lon_hi = math.floor(east + margin_deg)
    found = []
    seen = set()
    for lat in range(lat_lo, lat_hi + 1):
        for raw_lon in range(lon_lo, lon_hi + 1):
            if wrap:
                lon = ((raw_lon + 180) % 360) - 180
            elif -180 <= raw_lon <= 179:
                lon = raw_lon
            else:
                continue
            key = (lat, lon)
            if key not in seen and key in catalog:
                seen.add(key)
                found.append(catalog[key])
    return found


def shard_bounds(macro_z, x, y, min_zoom, max_zoom, *, latitude_caps=LATITUDE_CAPS):
    """Exact integer XYZ bounds for macro-shard (macro_z, x, y), guaranteed disjoint."""
    if not 0 <= macro_z <= min_zoom <= max_zoom <= 15:
        raise ValueError("expected 0 <= macro_zoom <= min_zoom <= max_zoom <= 15")
    n = 1 << macro_z
    if not (0 <= x < n and 0 <= y < n):
        raise ValueError("macro-shard coordinate out of range")
    bounds = {}
    for z in range(min_zoom, max_zoom + 1):
        scale = 1 << (z - macro_z)
        l, t, r, b = x * scale, y * scale, (x + 1) * scale, (y + 1) * scale
        if latitude_caps and z in latitude_caps:
            _, ct, _, cb = extent((-180, -latitude_caps[z], 180, latitude_caps[z]), z)
            t, b = max(t, ct), min(b, cb)
            if t >= b:
                l = t = r = b = 0
        bounds[z] = (l, t, r, b)
    return bounds


def bounds_tile_count(bounds):
    return sum((r - l) * (b - t) for l, t, r, b in bounds.values() if l < r and t < b)


def macro_shards(macro_z, min_zoom=10, max_zoom=12, *, latitude_caps=LATITUDE_CAPS, bbox=None):
    """Yield (x, y, bbox) for all non-empty global macro-tiles at macro_z (optionally intersecting bbox)."""
    n = 1 << macro_z
    for y in range(n):
        for x in range(n):
            bounds = shard_bounds(macro_z, x, y, min_zoom, max_zoom, latitude_caps=latitude_caps)
            if not any(l < r and t < b for l, t, r, b in bounds.values()):
                continue
            sbbox = tile_bbox(macro_z, x, y)
            if bbox is not None:
                w, s, e, north = bbox
                sw, ss, se, sn = sbbox
                if se <= w or sw >= e or sn <= s or ss >= north:
                    continue
            yield x, y, sbbox


def shard_path(shards_dir, macro_z, x, y):
    return Path(shards_dir) / f"s_{macro_z}_{x}_{y}.dempack"


def is_valid_pack(path, expected_count=None):
    """Fast check that path is a readable DEMPACK2 (optionally matching tile count)."""
    path = Path(path)
    if not path.is_file():
        return False
    try:
        with path.open("rb") as f:
            d = Directory(f)
            if expected_count is not None and d.count != expected_count:
                return False
            return d.count > 0
    except (OSError, ValueError):
        return False


def _fmt_duration(seconds):
    seconds = max(0, int(round(seconds)))
    h, rem = divmod(seconds, 3600)
    m, s = divmod(rem, 60)
    if h:
        return f"{h}h{m:02d}m{s:02d}s"
    if m:
        return f"{m}m{s:02d}s"
    return f"{s}s"


def build_shard(catalog, macro_z, x, y, out, encoder, *, min_zoom=10, max_zoom=12,
                jobs=4, warp_jobs=1, step="rough", hybrid_policy="balanced",
                latitude_caps=LATITUDE_CAPS, prefetch=True, tile_cache=None,
                download_jobs=8, retries=5, backoff=1.0, timeout=60, scratch_parent=None):
    """Build a single macro-shard, using the flat fast path for ocean shards and optional COG prefetch."""
    out = Path(out)
    out.parent.mkdir(parents=True, exist_ok=True)
    bbox = tile_bbox(macro_z, x, y)
    # Expand geographic search margin enough for 1-tile planning halo at min_zoom + Lanczos support.
    margin_deg = max(0.5, 360.0 / (1 << min_zoom) * 1.5)
    sources = select_tiles(catalog, bbox, margin_deg=margin_deg, wrap=True)
    bounds = shard_bounds(macro_z, x, y, min_zoom, max_zoom, latitude_caps=latitude_caps)

    def run_with(local_sources):
        build_args = argparse.Namespace(
            sources=local_sources, bbox=bbox, min_zoom=min_zoom, max_zoom=max_zoom,
            out=out, jobs=jobs, warp_jobs=warp_jobs, shard_dir=None,
            step=step, hybrid_policy=hybrid_policy,
            fill=0.0, wrap=True, latitude_caps=latitude_caps,
        )
        return build_region(build_args, encoder, bounds=bounds)

    has_remote = any(remote_url(s) is not None for s in sources)
    if prefetch and has_remote:
        if tile_cache is not None:
            local = prefetch_sources(
                sources, tile_cache, download_jobs=download_jobs,
                retries=retries, backoff=backoff, timeout=timeout)
            count, size, counts, split = run_with(local)
        else:
            parent = scratch_parent or out.parent
            Path(parent).mkdir(parents=True, exist_ok=True)
            with tempfile.TemporaryDirectory(dir=parent, prefix=f"cogs_{macro_z}_{x}_{y}_") as tmp:
                local = prefetch_sources(
                    sources, tmp, download_jobs=download_jobs,
                    retries=retries, backoff=backoff, timeout=timeout)
                count, size, counts, split = run_with(local)
    else:
        count, size, counts, split = run_with(sources)
    return count, size, len(sources), counts, split


def run_shards(catalog, run_dir, encoder, *, macro_z=4, min_zoom=10, max_zoom=12,
               latitude_caps=LATITUDE_CAPS, bbox=None, jobs=4, warp_jobs=1,
               shard_jobs=1, step="rough", hybrid_policy="balanced",
               prefetch=True, tile_cache=None, download_jobs=8, retries=5,
               backoff=1.0, timeout=60, plan_only=False, log=print):
    """Build all selected macro-shards into run_dir/shards with resume, prefetch, and progress/ETA."""
    run_dir = Path(run_dir)
    shards_dir = run_dir / "shards"
    all_shards = list(macro_shards(macro_z, min_zoom, max_zoom, latitude_caps=latitude_caps, bbox=bbox))
    margin_deg = max(0.5, 360.0 / (1 << min_zoom) * 1.5)

    meta = []
    done_paths = []
    pending_ocean = []
    pending_land = []
    remaining_cogs = set()
    for x, y, sbbox in all_shards:
        out = shard_path(shards_dir, macro_z, x, y)
        bounds = shard_bounds(macro_z, x, y, min_zoom, max_zoom, latitude_caps=latitude_caps)
        expected = bounds_tile_count(bounds)
        sources = select_tiles(catalog, sbbox, margin_deg=margin_deg, wrap=True)
        meta.append((x, y, out, expected, len(sources)))
        if is_valid_pack(out, expected_count=expected):
            done_paths.append(out)
        elif not sources:
            pending_ocean.append((x, y, out))
        else:
            pending_land.append((x, y, out, len(sources)))
            remaining_cogs.update(sources)

    total = len(all_shards)
    total_ocean = sum(1 for *_, nsrc in meta if nsrc == 0)
    total_land = total - total_ocean
    log(f"Plan: {total} shards ({total_land} land, {total_ocean} ocean) | "
        f"{len(done_paths)} already valid, {len(pending_land)} land + {len(pending_ocean)} ocean to build | "
        f"{len(remaining_cogs):,} unique GLO-30 COGs remaining")
    if plan_only:
        return [out for _, _, out, _, _ in meta]

    shards_dir.mkdir(parents=True, exist_ok=True)
    started = time.monotonic()
    completed = len(done_paths)

    # Emit pure-ocean shards first (milliseconds each) so progress/ETA tracks real land work.
    for x, y, out in pending_ocean:
        t0 = time.monotonic()
        count, size, _, _, _ = build_shard(
            catalog, macro_z, x, y, out, encoder, min_zoom=min_zoom, max_zoom=max_zoom,
            jobs=jobs, warp_jobs=warp_jobs, step=step, hybrid_policy=hybrid_policy,
            latitude_caps=latitude_caps, prefetch=False)
        completed += 1
        log(f"[{completed}/{total}] {macro_z}/{x}/{y} ocean ({count:,} tiles, {size:,} B, {time.monotonic() - t0:.2f}s)")

    if pending_land:
        land_done = 0
        land_total = len(pending_land)
        land_started = time.monotonic()
        lock = threading.Lock()

        def worker(item):
            x, y, out, _ = item
            t0 = time.monotonic()
            count, size, nsrc, _, split = build_shard(
                catalog, macro_z, x, y, out, encoder, min_zoom=min_zoom, max_zoom=max_zoom,
                jobs=jobs, warp_jobs=warp_jobs, step=step, hybrid_policy=hybrid_policy,
                latitude_caps=latitude_caps, prefetch=prefetch, tile_cache=tile_cache,
                download_jobs=download_jobs, retries=retries, backoff=backoff,
                timeout=timeout, scratch_parent=run_dir)
            return x, y, count, size, nsrc, split, time.monotonic() - t0

        with ThreadPoolExecutor(max_workers=max(1, shard_jobs)) as pool:
            futures = [pool.submit(worker, item) for item in pending_land]
            for fut in as_completed(futures):
                x, y, count, size, nsrc, split, dt = fut.result()
                with lock:
                    completed += 1
                    land_done += 1
                    wall = time.monotonic() - land_started
                    eta = (wall / land_done) * (land_total - land_done)
                    log(f"[{completed}/{total}] {macro_z}/{x}/{y} ({nsrc} COGs, {count:,} tiles, "
                        f"{size / (1 << 20):.1f} MiB, {dt:.1f}s) | "
                        f"land {land_done}/{land_total}, elapsed {_fmt_duration(time.monotonic() - started)}, "
                        f"ETA {_fmt_duration(eta)}")

    return [out for _, _, out, _, _ in meta]


def assemble_world(shard_paths, run_dir, out_path, encoder, *, min_zoom=10, max_zoom=12,
                   step="rough", jobs=4, coarse=True, log=print):
    """Merge shards, optionally reduce z0..z{min_zoom-1}, merge into out_path, and validate."""
    run_dir = Path(run_dir)
    out_path = Path(out_path)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    newest_shard = max(p.stat().st_mtime for p in shard_paths)

    high_path = run_dir / f"z{min_zoom}_{max_zoom}.dempack"
    if not (is_valid_pack(high_path) and high_path.stat().st_mtime >= newest_shard):
        t0 = time.monotonic()
        count, unique, size, lo, hi = merge(shard_paths, high_path)
        log(f"Merged high zooms -> {high_path}: z{lo}–{hi}, {count:,} tiles, "
            f"{unique:,} unique, {size / (1 << 20):.1f} MiB ({_fmt_duration(time.monotonic() - t0)})")
    else:
        log(f"Reusing valid {high_path}")

    if coarse and min_zoom > 0:
        low_path = run_dir / f"z0_{min_zoom - 1}.dempack"
        if not (is_valid_pack(low_path) and low_path.stat().st_mtime >= high_path.stat().st_mtime):
            t0 = time.monotonic()
            size = reduce_from_pack(
                high_path, low_path, 0, min_zoom - 1, encoder, step=step, jobs=jobs, wrap=True)
            log(f"Reduced coarse zooms -> {low_path}: z0–{min_zoom - 1}, "
                f"{size / (1 << 20):.1f} MiB ({_fmt_duration(time.monotonic() - t0)})")
        else:
            log(f"Reusing valid {low_path}")
        t0 = time.monotonic()
        count, unique, size, lo, hi = merge([low_path, high_path], out_path)
        log(f"Assembled -> {out_path}: z{lo}–{hi}, {count:,} tiles, "
            f"{unique:,} unique, {size / (1 << 20):.1f} MiB ({_fmt_duration(time.monotonic() - t0)})")
    else:
        tmp = out_path.parent / f".{out_path.name}.{os.getpid()}.tmp"
        shutil.copy2(high_path, tmp)
        tmp.replace(out_path)
        log(f"Copied merged pack -> {out_path}")

    info = validate_pack(out_path, full=False)
    log(f"Validated {out_path}: DEMPACK2 z{info['min_zoom']}–{info['max_zoom']}, "
        f"{info['count']:,} tiles, {info['pages']} pages, root {info['root_bytes']:,} B")
    return info


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    src = parser.add_mutually_exclusive_group()
    src.add_argument("--glo30-dir", type=Path, help="local directory of GLO-30 COGs")
    src.add_argument("--tile-list", type=Path, help="Copernicus tileList.txt for remote GLO-30 COGs")
    parser.add_argument("--bucket-url", default=DEFAULT_BUCKET)
    parser.add_argument("--macro-zoom", type=int, default=4,
                        help="global macro-shard grid zoom (default: 4 -> 16x16 shards)")
    parser.add_argument("--shard", nargs=2, type=int, metavar=("X", "Y"),
                        help="build a single macro-shard (X, Y) at --macro-zoom")
    parser.add_argument("--list-shards", action="store_true",
                        help="print all macro-shard coordinates and exit")
    parser.add_argument("--run-dir", type=Path,
                        help="resumable workspace directory for batch shard builds")
    parser.add_argument("--plan", action="store_true",
                        help="with --run-dir, print shard/COG counts and exit without building")
    parser.add_argument("--bbox", nargs=4, type=float, metavar=("W", "S", "E", "N"),
                        help="with --run-dir or --list-shards, restrict to shards intersecting bbox")
    parser.add_argument("--assemble", type=Path,
                        help="with --run-dir, merge shards (and reduce z0..z{min-zoom-1} on full globe) into PATH")
    parser.add_argument("--no-coarse", action="store_true",
                        help="skip coarse z0..z{min-zoom-1} reduction during --assemble")
    parser.add_argument("--out", type=Path, help="output .dempack path (for --shard)")
    parser.add_argument("--min-zoom", type=int, default=10)
    parser.add_argument("--max-zoom", type=int, default=12)
    parser.add_argument("--jobs", "-j", type=int, default=min(4, os.cpu_count() or 1))
    parser.add_argument("--warp-jobs", type=int, default=1)
    parser.add_argument("--shard-jobs", type=int, default=1,
                        help="number of macro-shards to build concurrently with --run-dir (default: 1)")
    parser.add_argument("--prefetch", action=argparse.BooleanOptionalAction, default=True,
                        help="prefetch each shard's remote COGs locally with retries (default: on)")
    parser.add_argument("--tile-cache", type=Path,
                        help="optional persistent cache directory for prefetched GLO-30 COGs")
    parser.add_argument("--download-jobs", type=int, default=8,
                        help="concurrent COG downloads per shard when prefetching (default: 8)")
    parser.add_argument("--retries", type=int, default=5,
                        help="HTTP download retry attempts per COG (default: 5)")
    parser.add_argument("--step", default="rough",
                        type=lambda s: s if s in PROFILES else vertical_step(s))
    parser.add_argument("--hybrid-policy", choices=POLICIES)
    parser.add_argument("--no-latitude-caps", action="store_true",
                        help="disable default z12<=60 deg / z11<=75 deg latitude caps")
    args = parser.parse_args()

    caps = None if args.no_latitude_caps else LATITUDE_CAPS
    if args.list_shards:
        for x, y, bbox in macro_shards(args.macro_zoom, args.min_zoom, args.max_zoom,
                                       latitude_caps=caps, bbox=args.bbox):
            print(f"{x} {y} {bbox[0]:.6f} {bbox[1]:.6f} {bbox[2]:.6f} {bbox[3]:.6f}")
        return

    if not args.shard and not args.run_dir:
        parser.error("expected --shard X Y --out PATH, --run-dir DIR, or --list-shards")
    if args.shard and args.run_dir:
        parser.error("--shard and --run-dir are mutually exclusive")
    if args.shard and not args.out:
        parser.error("--shard requires --out PATH")
    if args.shard and not (args.glo30_dir or args.tile_list):
        parser.error("--shard requires --glo30-dir or --tile-list")
    if args.hybrid_policy and args.step not in HYBRIDS:
        parser.error("--hybrid-policy requires --step hybrid or hybrid2")
    if args.jobs < 1 or args.warp_jobs < 1 or args.shard_jobs < 1 or args.download_jobs < 1 or args.retries < 1:
        parser.error("job and retry counts must be positive")

    gdal.UseExceptions()
    target = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent / "target"))
    encoder = target / "release" / "dem"
    if not args.plan and not encoder.is_file():
        parser.error("first run cargo build --offline --release --manifest-path dem-rs/Cargo.toml")

    if args.glo30_dir:
        catalog = index_directory(args.glo30_dir)
    else:
        tile_list = args.tile_list or ensure_tile_list(
            args.run_dir / "tileList.txt", args.bucket_url, retries=args.retries)
        catalog = index_tile_list(tile_list, args.bucket_url)

    policy = args.hybrid_policy or "balanced"
    if args.shard:
        x, y = args.shard
        count, size, nsrc, _, split = build_shard(
            catalog, args.macro_zoom, x, y, args.out, encoder,
            min_zoom=args.min_zoom, max_zoom=args.max_zoom,
            jobs=args.jobs, warp_jobs=args.warp_jobs, step=args.step,
            hybrid_policy=policy, latitude_caps=caps, prefetch=args.prefetch,
            tile_cache=args.tile_cache, download_jobs=args.download_jobs,
            retries=args.retries)
        print(f"{args.out} (shard {args.macro_zoom}/{x}/{y}, {nsrc} GLO-30 tiles): "
              f"{count:,} tiles, {size:,} bytes, {split} split")
        return

    paths = run_shards(
        catalog, args.run_dir, encoder, macro_z=args.macro_zoom,
        min_zoom=args.min_zoom, max_zoom=args.max_zoom, latitude_caps=caps,
        bbox=args.bbox, jobs=args.jobs, warp_jobs=args.warp_jobs,
        shard_jobs=args.shard_jobs, step=args.step, hybrid_policy=policy,
        prefetch=args.prefetch, tile_cache=args.tile_cache,
        download_jobs=args.download_jobs, retries=args.retries, plan_only=args.plan)
    if args.assemble and not args.plan:
        do_coarse = not args.no_coarse and args.bbox is None and args.min_zoom > 0
        assemble_world(
            paths, args.run_dir, args.assemble, encoder,
            min_zoom=args.min_zoom, max_zoom=args.max_zoom,
            step=args.step, jobs=args.jobs * args.shard_jobs, coarse=do_coarse)


if __name__ == "__main__":
    main()
