#!/usr/bin/env python3
"""Per-shard Copernicus GLO-30 catalog lookup and global macro-shard builder."""

import argparse
import math
import os
from pathlib import Path
import re
import tempfile

from osgeo import gdal

from build import (HYBRIDS, POLICIES, PROFILES, build_region, vertical_step)
from dempack import LATITUDE_CAPS, MAX_LAT, extent, region_bounds

TILE_RE = re.compile(r"Copernicus_DSM_COG_10_([NS])(\d{2})_00_([EW])(\d{3})_00_DEM")
DEFAULT_BUCKET = "https://copernicus-dem-30m.s3.amazonaws.com"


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
            catalog[coords] = f"/vsicurl/{base}/{name}/{name}.tif"
    return catalog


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


def macro_shards(macro_z, min_zoom=10, max_zoom=12, *, latitude_caps=LATITUDE_CAPS):
    """Yield (x, y, bbox) for all non-empty global macro-tiles at macro_z."""
    n = 1 << macro_z
    for y in range(n):
        for x in range(n):
            bounds = shard_bounds(macro_z, x, y, min_zoom, max_zoom, latitude_caps=latitude_caps)
            if any(l < r and t < b for l, t, r, b in bounds.values()):
                yield x, y, tile_bbox(macro_z, x, y)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    src = parser.add_mutually_exclusive_group(required=True)
    src.add_argument("--glo30-dir", type=Path, help="local directory of GLO-30 COGs")
    src.add_argument("--tile-list", type=Path, help="Copernicus tileList.txt for /vsicurl/ reads")
    parser.add_argument("--bucket-url", default=DEFAULT_BUCKET)
    parser.add_argument("--macro-zoom", type=int, default=4,
                        help="global macro-shard grid zoom (default: 4 -> 16x16 shards)")
    parser.add_argument("--shard", nargs=2, type=int, metavar=("X", "Y"),
                        help="build a single macro-shard (X, Y) at --macro-zoom")
    parser.add_argument("--list-shards", action="store_true",
                        help="print all macro-shard coordinates and exit")
    parser.add_argument("--out", type=Path, help="output .dempack path (for --shard)")
    parser.add_argument("--min-zoom", type=int, default=10)
    parser.add_argument("--max-zoom", type=int, default=12)
    parser.add_argument("--jobs", "-j", type=int, default=min(4, os.cpu_count() or 1))
    parser.add_argument("--warp-jobs", type=int, default=1)
    parser.add_argument("--step", default="rough",
                        type=lambda s: s if s in PROFILES else vertical_step(s))
    parser.add_argument("--hybrid-policy", choices=POLICIES)
    parser.add_argument("--no-latitude-caps", action="store_true",
                        help="disable default z12<=60 deg / z11<=75 deg latitude caps")
    args = parser.parse_args()

    caps = None if args.no_latitude_caps else LATITUDE_CAPS
    if args.list_shards:
        for x, y, bbox in macro_shards(args.macro_zoom, args.min_zoom, args.max_zoom,
                                       latitude_caps=caps):
            print(f"{x} {y} {bbox[0]:.6f} {bbox[1]:.6f} {bbox[2]:.6f} {bbox[3]:.6f}")
        return

    if not args.shard or not args.out:
        parser.error("expected --shard X Y and --out PATH (or --list-shards)")
    if args.hybrid_policy and args.step not in HYBRIDS:
        parser.error("--hybrid-policy requires --step hybrid or hybrid2")
    gdal.UseExceptions()
    target = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent / "target"))
    encoder = target / "release" / "dem"
    if not encoder.is_file():
        parser.error("first run cargo build --offline --release --manifest-path dem-rs/Cargo.toml")

    catalog = index_directory(args.glo30_dir) if args.glo30_dir else index_tile_list(
        args.tile_list, args.bucket_url)
    x, y = args.shard
    bbox = tile_bbox(args.macro_zoom, x, y)
    # Expand geographic search margin enough for 1-tile planning halo at min_zoom + Lanczos support.
    margin_deg = max(0.5, 360.0 / (1 << args.min_zoom) * 1.5)
    sources = select_tiles(catalog, bbox, margin_deg=margin_deg, wrap=True)
    build_args = argparse.Namespace(
        sources=sources, bbox=bbox, min_zoom=args.min_zoom, max_zoom=args.max_zoom,
        out=args.out, jobs=args.jobs, warp_jobs=args.warp_jobs, shard_dir=None,
        step=args.step, hybrid_policy=args.hybrid_policy or "balanced",
        fill=0.0, wrap=True, latitude_caps=caps,
    )
    bounds = shard_bounds(args.macro_zoom, x, y, args.min_zoom, args.max_zoom, latitude_caps=caps)
    count, size, counts, split = build_region(build_args, encoder, bounds=bounds)
    print(f"{args.out} (shard {args.macro_zoom}/{x}/{y}, {len(sources)} GLO-30 tiles): "
          f"{count:,} tiles, {size:,} bytes, {split} split")


if __name__ == "__main__":
    main()
