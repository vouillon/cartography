"""Small end-to-end checkpoint tests without national elevation downloads."""

from contextlib import redirect_stdout
import io
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
from osgeo import gdal

from build import WORLD
from dempack import archive, tile_id
from masked import build
from masked_cache import Cache, read_checked, save
from overlay import payload
from test_masked import ENCODER


class Checksums(unittest.TestCase):
    def test_partial_or_misaddressed_entries_are_misses(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp)/"checkpoint"
            key = b"x"*32
            self.assertIsNone(read_checked(path, key))
            save(path, key, b"")
            self.assertEqual(read_checked(path, key), b"")
            save(path, key, b"content")
            self.assertEqual(read_checked(path, key), b"content")
            raw = path.read_bytes()
            for data in (raw[:17], raw[:-1], raw+b"x", b"y"*32+raw[32:]):
                path.write_bytes(data)
                self.assertIsNone(read_checked(path, data[:32]))


@unittest.skipUnless(ENCODER.is_file(), "build the native release encoder for integration checks")
class Resume(unittest.TestCase):
    def setUp(self):
        gdal.UseExceptions()
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.folder = Path(folder.name)
        self.base = self.folder/"base"
        self.out = self.folder/"overlay"
        self.shards = self.folder/"cache"
        self.sources = []
        self.make_base(0)
        # One row of four complete z13 tiles, in two separate rasters.
        pitch = WORLD/(8192*256)
        for i in range(2):
            path = str(self.folder/f"{i}.tif")
            self.sources.append(path)
            ds = gdal.GetDriverByName("GTiff").Create(path, 512, 256, 1, gdal.GDT_Float32)
            ds.SetProjection("EPSG:3857")
            ds.SetGeoTransform((i*512*pitch-pitch/2, pitch, 0, pitch/2, 0, -pitch))
            band = ds.GetRasterBand(1)
            band.SetNoDataValue(-9999)
            y, x = np.indices((256, 512))
            band.WriteArray(100 + (x+512*i)*0.1 + y*0.05)
            band = ds = None
        self.bbox = (0.001, -0.043, 0.175, -0.001)

    def make_base(self, value):
        self.base.write_bytes(archive([(tile_id(12, 2048+i, 2048), payload(None, v))
                                       for i, v in enumerate([value, 0])], 12, 12))

    def run_build(self, cache=True, width=8, sparse=True):
        with redirect_stdout(io.StringIO()):
            stats = build(self.base, self.sources, self.out, self.bbox, 1, 13, width, ENCODER,
                          sparse=sparse, jobs=2 if cache else 1, warp_jobs=2 if cache else 1,
                          shard_dir=self.shards if cache else None)
        return stats, self.out.read_bytes()

    def test_interrupt_resume_and_damage(self):
        self.out.write_bytes(b"old")
        plan = Cache.plan

        def interrupt(cache, *args):
            result = plan(cache, *args)
            if cache.stats["saved patches"] == 2:
                raise KeyboardInterrupt
            return result

        with patch.object(Cache, "plan", interrupt), self.assertRaises(KeyboardInterrupt):
            self.run_build()
        self.assertEqual(self.out.read_bytes(), b"old")
        stats, resumed = self.run_build()
        self.assertEqual(stats["reused patches"], 2)
        self.assertEqual(resumed, self.run_build(cache=False)[1])
        with patch("masked.patch", side_effect=AssertionError("unexpected warp")), \
                patch("masked.reduced", side_effect=AssertionError("unexpected reduction")):
            stats, warm = self.run_build()
        self.assertEqual(warm, resumed)
        self.assertEqual(stats["reused tiles"], 6)
        for kind in ("patch", "parent", "tile"):
            next((self.shards/kind).glob("*/*/*")).write_bytes(b"truncated")
        stats, repaired = self.run_build()
        self.assertEqual(repaired, resumed)
        for kind in ("patches", "parents", "tiles"):
            self.assertEqual(stats["saved "+kind], 1)

    def test_plan_halves_in_reverse_then_build_full_region(self):
        whole = self.bbox
        # Split on the z12 boundary, then recompute the full-region overrides
        # and shared edges from the two sets of unrounded z13 patches.
        self.bbox = (0.089, -0.043, 0.175, -0.001)
        self.run_build()
        self.bbox = (0.001, -0.043, 0.087, -0.001)
        self.run_build()
        self.bbox = whole
        stats, combined = self.run_build()
        self.assertEqual(stats["reused patches"], 4)
        self.assertEqual(stats["saved parents"], 2)
        self.assertEqual(combined, self.run_build(cache=False)[1])

    def test_dense_mosaic_priority_and_mode_switch(self):
        extra = str(self.folder/"overlap.tif")
        ds = gdal.Translate(extra, self.sources[0])
        ds.GetRasterBand(1).Fill(300)
        ds = None
        self.sources.append(extra)
        _, original = self.run_build(sparse=False)
        self.sources.reverse()
        stats, changed = self.run_build(sparse=False)
        self.assertNotEqual(changed, original)
        self.assertEqual(stats["reused patches"], 1)
        self.assertEqual(changed, self.run_build(cache=False, sparse=False)[1])
        stats, sparse = self.run_build()
        self.assertEqual(stats["saved patches"], 4)
        self.assertEqual(sparse, self.run_build(cache=False)[1])

    def test_local_edit_includes_neighbour_and_reuses_far_patch(self):
        _, original = self.run_build()
        ds = gdal.Open(self.sources[0], gdal.GA_Update)
        # Add a hole at the common edge. The second raster has not changed,
        # but part of its fade, plan and shared samples must be recomputed.
        ds.GetRasterBand(1).WriteArray(np.full((100, 40), -9999, np.float32), 472, 80)
        ds = None
        stats, changed = self.run_build()
        self.assertEqual(stats["saved patches"], 3)
        self.assertEqual(stats["reused patches"], 1)
        self.assertGreater(stats["reused tiles"], 0)
        self.assertNotEqual(changed, original)
        self.assertEqual(changed, self.run_build(cache=False)[1])
        self.make_base(0x42c80000)  # 100 metres in the western parent
        stats, changed_base = self.run_build()
        self.assertEqual(stats["saved patches"], 2)
        self.assertNotEqual(changed_base, changed)
        self.assertEqual(changed_base, self.run_build(cache=False)[1])
        stats, wider = self.run_build(width=16)
        self.assertEqual(stats["saved patches"], 4)
        self.assertNotEqual(changed_base, wider)
        self.assertEqual(wider, self.run_build(cache=False, width=16)[1])
