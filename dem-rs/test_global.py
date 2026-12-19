"""Global DEM build tests: ocean fill, antimeridian wrap, latitude caps, merge, and coarse."""

import argparse
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

import numpy as np
from osgeo import gdal

from build import build_region, tiles
from coarse import reduce_from_pack
from dempack import LATITUDE_CAPS, region_bounds, tile_id
from extract import Directory
import glo30
from merge import merge
from overlay import grid as decode_grid, payload

ENCODER = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent / "target")) / "release" / "dem"


def make_global_raster(path, width=360, height=180):
    """Create a periodic EPSG:4326 DEM with a mountain ridge crossing +-180 deg."""
    ds = gdal.GetDriverByName("GTiff").Create(str(path), width, height, 1, gdal.GDT_Float32)
    ds.SetProjection("EPSG:4326")
    dx, dy = 360.0 / width, -180.0 / height
    ds.SetGeoTransform((-180.0, dx, 0.0, 90.0, 0.0, dy))
    y, x = np.indices((height, width), dtype=np.float32)
    lon = -180.0 + (x + 0.5) * dx
    lat = 90.0 + (y + 0.5) * dy
    # Steep ridge right on the +-180 deg meridian and mild relief elsewhere.
    dist_dateline = np.minimum(np.abs(lon - 180.0), np.abs(lon + 180.0))
    elev = np.where(dist_dateline < 25.0,
                    600.0 * np.cos(np.radians(dist_dateline * 3.6)) ** 2 * np.cos(np.radians(lat)),
                    0.0)
    # Add an isolated island at (0, 0) too.
    elev += np.where(lon ** 2 + lat ** 2 < 15.0 ** 2, 250.0, 0.0)
    ds.GetRasterBand(1).WriteArray(elev.astype(np.float32))
    ds = None


class GlobalBuilder(unittest.TestCase):
    def setUp(self):
        gdal.UseExceptions()
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.dir = Path(self.tmp.name)

    def test_ocean_fill_and_empty_sources(self):
        # Single small island; missing surrounding ocean must fill to 0 m instead of failing.
        tif = self.dir / "island.tif"
        ds = gdal.GetDriverByName("GTiff").Create(str(tif), 40, 40, 1, gdal.GDT_Float32)
        ds.SetProjection("EPSG:4326")
        ds.SetGeoTransform((0.0, 0.1, 0.0, 4.0, 0.0, -0.1))
        ds.GetRasterBand(1).Fill(100.0)
        ds = None

        result = dict(tiles([str(tif)], (-10, -10, 10, 10), 2, 3, fill=0.0, wrap=True))
        self.assertTrue(result)
        for grid in result.values():
            self.assertTrue(np.isfinite(grid).all())
        # Empty source list with fill=0 returns flat 0 m ocean without opening GDAL.
        ocean = dict(tiles([], (-10, -10, 10, 10), 2, 2, fill=0.0, wrap=True))
        self.assertTrue(all(np.all(g == 0.0) for g in ocean.values()))

    def test_antimeridian_and_polar_wrap(self):
        tif = self.dir / "world.tif"
        make_global_raster(tif)
        # z0..z2 spans the whole Earth including both poles and +-180 deg.
        world = dict(tiles([str(tif)], (-180, -85, 180, 85), 0, 2, fill=0.0, wrap=True))
        self.assertEqual(len(world), 1 + 4 + 16)
        for z in (1, 2):
            n = 1 << z
            for y in range(n):
                west = world[z, 0, y]
                east = world[z, n - 1, y]
                # East 4-column gutter of x=n-1 must match west 4-column gutter of x=0 bit-for-bit.
                np.testing.assert_array_equal(east[:, -4:], west[:, :4])
                # Adjacent interior seams also match.
                for x in range(n - 1):
                    np.testing.assert_array_equal(world[z, x, y][:, -4:], world[z, x + 1, y][:, :4])
                if y + 1 < n:
                    for x in range(n):
                        np.testing.assert_array_equal(world[z, x, y][-4:, :], world[z, x, y + 1][:4, :])

    def test_glo30_catalog_and_disjoint_macro_shards(self):
        tile_list = self.dir / "tileList.txt"
        tile_list.write_text("\n".join([
            "Copernicus_DSM_COG_10_N61_00_E006_00_DEM",
            "Copernicus_DSM_COG_10_S18_00_E179_00_DEM",
            "Copernicus_DSM_COG_10_S18_00_W180_00_DEM",
        ]))
        cat = glo30.index_tile_list(tile_list)
        self.assertEqual(len(cat), 3)
        # Box on the west side of -180 deg wraps to include E179.
        west_hits = glo30.select_tiles(cat, (-180.0, -18.0, -179.0, -17.0), margin_deg=0.5, wrap=True)
        self.assertEqual(len(west_hits), 2)
        self.assertTrue(any("E179" in p for p in west_hits) and any("W180" in p for p in west_hits))
        # Macro-shards at z2 partition z10..z12 with LATITUDE_CAPS cleanly and disjointly.
        full = region_bounds((-180, -85.051128779, 180, 85.051128779), 10, 12,
                             latitude_caps=LATITUDE_CAPS)
        seen = {z: 0 for z in range(10, 13)}
        for x, y, _ in glo30.macro_shards(2, 10, 12, latitude_caps=LATITUDE_CAPS):
            sb = glo30.shard_bounds(2, x, y, 10, 12, latitude_caps=LATITUDE_CAPS)
            for z, (l, t, r, b) in sb.items():
                seen[z] += (r - l) * (b - t)
        for z, (l, t, r, b) in full.items():
            self.assertEqual(seen[z], (r - l) * (b - t))
        # z12 must be strictly smaller than full 4096^2 due to 60 deg latitude cap.
        self.assertLess(seen[12], 4096 * 4096)
        self.assertEqual(seen[10], 1024 * 1024)

    @unittest.skipUnless(ENCODER.is_file(), "build the native release encoder for integration checks")
    def test_independent_global_shards_merge_and_coarse_reduction(self):
        tif = self.dir / "world.tif"
        make_global_raster(tif)
        caps = {3: 60.0}  # Cap z3 to |lat| <= 60 deg; z2 is global.

        # 1. Build 4 disjoint macro-shards at macro_z=1 covering z2..z3 (capped at z3).
        shard_paths = []
        for x, y, bbox in glo30.macro_shards(1, 2, 3, latitude_caps=caps):
            out = self.dir / f"shard_{x}_{y}.dempack"
            bounds = glo30.shard_bounds(1, x, y, 2, 3, latitude_caps=caps)
            args = argparse.Namespace(
                sources=[str(tif)], bbox=bbox, min_zoom=2, max_zoom=3, out=out,
                jobs=2, warp_jobs=1, shard_dir=None, step="rough",
                hybrid_policy="balanced", fill=0.0, wrap=True, latitude_caps=caps,
            )
            build_region(args, ENCODER, bounds=bounds)
            shard_paths.append(out)

        merged_high = self.dir / "high.dempack"
        merge(shard_paths, merged_high)

        # Compare against a single monolithic build of z2..z3: must be byte-identical!
        mono_high = self.dir / "mono_high.dempack"
        mono_args = argparse.Namespace(
            sources=[str(tif)], bbox=(-180, -85.051128779, 180, 85.051128779),
            min_zoom=2, max_zoom=3, out=mono_high, jobs=2, warp_jobs=1,
            shard_dir=None, step="rough", hybrid_policy="balanced",
            fill=0.0, wrap=True, latitude_caps=caps,
        )
        build_region(mono_args, ENCODER)
        self.assertEqual(merged_high.read_bytes(), mono_high.read_bytes())

        # Duplicate merge fails by default, succeeds with allow_identical=True.
        with self.assertRaisesRegex(ValueError, "duplicate"):
            merge([merged_high, shard_paths[0]], self.dir / "dup.dempack")
        merge([merged_high, shard_paths[0]], self.dir / "dup.dempack", allow_identical=True)
        self.assertEqual((self.dir / "dup.dempack").read_bytes(), merged_high.read_bytes())

        # 2. Reduce coarse z0..z1 directly from z2 of merged_high via --decode-stream.
        low = self.dir / "low.dempack"
        reduce_from_pack(merged_high, low, 0, 1, ENCODER, step="rough", jobs=2, wrap=True)

        # 3. Merge z0..z1 + z2..z3 into a single latitude-capped global DEMPACK2.
        world_pack = self.dir / "world.dempack"
        count, _, _, lo, hi = merge([low, merged_high], world_pack)
        self.assertEqual((lo, hi), (0, 3))
        full_bounds = region_bounds((-180, -85.051128779, 180, 85.051128779), 0, 3,
                                    latitude_caps=caps)
        expected_tiles = sum((r - l) * (b - t) for l, t, r, b in full_bounds.values())
        self.assertEqual(count, expected_tiles)

        # Verify antimeridian seam equality across decoded tiles in the final merged pack!
        with world_pack.open("rb") as f:
            d = Directory(f)
            self.assertEqual((d.minimum, d.maximum, d.count), (0, 3, expected_tiles))
            for z in (1, 2):
                n = 1 << z
                idx, _, _ = d.select((-180, -85, 180, 85), z, z)
                for y in range(n):
                    west = decode_grid(ENCODER, payload(f, idx[tile_id(z, 0, y)]))
                    east = decode_grid(ENCODER, payload(f, idx[tile_id(z, n - 1, y)]))
                    np.testing.assert_array_equal(east[:, -4:], west[:, :4])

        # Verify web/dem_worker.js reads the final latitude-capped world.dempack cleanly!
        js = f"""
import assert from 'node:assert/strict';
import {{readFileSync}} from 'node:fs';
import {{directory, pagedRoot, pager}} from '/home/jerome/tmp/osm-ng/web/dem_worker.js';
const buf = Uint8Array.from(readFileSync('{world_pack}')).buffer;
const root = pagedRoot(buf);
assert.equal(root.min, 0);
assert.equal(root.max, 3);
assert.equal(root.count, {expected_tiles});
const full = directory(buf, true);
assert.equal(full.tiles.length, {expected_tiles});
const get = pager(root, async p => buf.slice(p.offset, p.offset + p.len), true);
// North of 60 deg at z3 is capped (0 hits), while z2 has full coverage!
const polarZ3 = await get([{{z: 3, left: 0, top: 0, right: 8, bottom: 1}}]);
assert.equal(polarZ3.tiles.length, 0);
const polarZ2 = await get([{{z: 2, left: 0, top: 0, right: 4, bottom: 1}}]);
assert.equal(polarZ2.tiles.length, 4);
"""
        subprocess.run(["node", "-e", js], check=True)


if __name__ == "__main__":
    unittest.main()
