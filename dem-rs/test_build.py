"""Small synthetic checks, no external DEM or compiled binaries needed."""
import argparse
import hashlib
import io
from pathlib import Path
import struct
import tempfile
from threading import Barrier, get_ident
import unittest
from unittest.mock import Mock, patch

import numpy as np
from osgeo import gdal

import shards
from build import (WORLD, WARP_PAD, ShardCache, archive, build_region, common_edges,
                   glo30_grid, gradient_squared, hybrid_steps, mosaic, parameters, plan_steps,
                   planned_tiles, read_blocks, region_bounds, stage_grid, tile_id, tiles,
                   vertical_step, window_reader, write_archive)
from compare import contour_bands, lowland_steps, shape, spline


class Builder(unittest.TestCase):
    def test_step_and_feedback(self):
        for bad in ["nan", "0", "0.3", "12"]:
            with self.assertRaises(argparse.ArgumentTypeError):
                vertical_step(bad)
        self.assertEqual(vertical_step("1.203125"), 77/64)
        grid = np.random.default_rng(42).normal(size=(260, 260))
        shaped = shape(grid, 0.5)
        self.assertTrue(np.any(shaped != grid))
        for a, b in [(shaped, grid), (shaped.T, grid.T)]:
            np.testing.assert_array_equal(a[:4], b[:4])
            np.testing.assert_array_equal(a[-4:], b[-4:])

    def test_relief_step(self):
        y, x = np.indices((260, 260), dtype=np.float32)
        self.assertEqual(plan_steps(3000 + x*0.1, "adaptive").item(), 0.25)
        self.assertEqual(plan_steps(2*x - 500, "adaptive").item(), 0.5)
        self.assertEqual(plan_steps(3*x + 3*y, "adaptive").item(), 1.)
        # A steep ridge sharing a tile with a broad, flat valley.
        self.assertEqual(plan_steps(np.maximum(0, 12*(x-90)), "adaptive").item(), 0.25)

    def test_lowland_roughness(self):
        y, x = np.indices((260, 260))
        # Alternating samples have zero spline gradient at each vertex.
        grid = ((x + y) % 2).astype(np.float32)
        grid *= np.repeat([0., 0.375, 0.5, 0.625], 65)
        base = np.full((4, 4), 0.25)
        base[0, 0] = 2.
        original = base.copy()
        grad = gradient_squared(grid)
        plans = lowland_steps(12, grid, grad, base)
        np.testing.assert_array_equal(plans["rough"][1], [0.25, 0.5, 0.5, 0.5])
        np.testing.assert_array_equal(plans["rough-strict"][1], [0.25, 0.25, 0.5, 0.5])
        np.testing.assert_array_equal(plans["rough-1m"][1], [0.25, 0.5, 0.5, 1.])
        for steps in plans.values():
            self.assertEqual(steps[0, 0], 2.)
        for steps in lowland_steps(11, grid, grad, base).values():
            np.testing.assert_array_equal(steps, original)
        np.testing.assert_array_equal(base, original)

    def test_rough_profile(self):
        y, x = np.indices((260, 260), dtype=np.float32)
        grid = 5*x
        grid[:65, :65] = 0.
        # A single smooth valley in a uniform 1 m tile needs valley protection.
        np.testing.assert_array_equal(plan_steps(grid, "hybrid2"), 1.)
        expected = np.ones((4, 4))
        expected[0, 0] = 0.25
        np.testing.assert_array_equal(plan_steps(grid, "rough"), expected)
        np.testing.assert_array_equal(plan_steps(9*x, "rough"), 2.)

        # Roughness alone can split a tile, and only at z12. The adjacent
        # smooth tile must see that decision when snapping the shared strip.
        smooth = np.full_like(grid, 0.2)
        noisy = smooth.copy()
        noisy[65:130, :65] += ((x+y) % 2)[65:130, :65]
        noisy[:, :4] = smooth[:, -4:]
        sources = [((11, 0, 0), noisy), ((12, 0, 0), smooth), ((12, 1, 0), noisy)]
        args = argparse.Namespace(hybrid_policy="balanced")
        bounds = {11: (0, 0, 1, 1), 12: (0, 0, 2, 1)}
        with patch("build.source_tiles", return_value=sources):
            parent, west, east = planned_tiles(args, "rough", bounds=bounds)
        np.testing.assert_array_equal(parent[2], 0.25)
        np.testing.assert_array_equal(west[2], 0.25)
        expected.fill(0.25)
        expected[1, 0] = 0.5
        np.testing.assert_array_equal(east[2], expected)
        np.testing.assert_array_equal(west[1][65:130, -4:], 0.)
        np.testing.assert_array_equal(west[1][:65, -4:], smooth[:65, -4:])

    def test_contour_bands(self):
        y, x = np.indices((260, 260), dtype=np.float64)
        grid = x - y
        np.testing.assert_array_equal(spline(grid), grid[2:259, 2:259])
        np.testing.assert_array_equal(contour_bands(grid), grid[2:258, 2:258] // 10)

    def test_lowland_contour_guard(self):
        base = np.full((4, 4), 0.25)
        grid = np.full((260, 260), -10., dtype=np.float32)
        grad = gradient_squared(grid)
        np.testing.assert_array_equal(lowland_steps(12, grid, grad, base)["guard64"], base)
        grid.fill(-15.)
        np.testing.assert_array_equal(lowland_steps(12, grid, grad, base)["guard1"], 0.5)
        # One qualifying vertex on a four-way cut protects all four blocks.
        grid.fill(10.)
        grad.fill(1.)
        grad[63, 128] = 0.
        plans = lowland_steps(12, grid, grad, base)
        expected = np.full_like(base, 0.5)
        expected[:2, 1:3] = 0.25
        np.testing.assert_array_equal(plans["guard1"], expected)
        np.testing.assert_array_equal(plans["guard4"], 0.5)

    def test_hybrid_selection(self):
        blocks = np.full((4, 4), 0.25)
        np.testing.assert_array_equal(hybrid_steps(0.5, blocks, "balanced"), blocks)
        # One two-step change and one single step fall just short of four.
        blocks[0, :2] = 1., 0.5
        np.testing.assert_array_equal(hybrid_steps(0.25, blocks, "balanced"), 0.25)
        np.testing.assert_array_equal(hybrid_steps(0.25, blocks, "size"), blocks)
        blocks[0, 1] = 1.
        np.testing.assert_array_equal(hybrid_steps(0.25, blocks, "balanced"), blocks)
        blocks.fill(1.)
        blocks[1, 1] = 0.25
        np.testing.assert_array_equal(hybrid_steps(1., blocks, "balanced"), 1.)
        np.testing.assert_array_equal(hybrid_steps(1., blocks, "valleys"), blocks)
        # Four doublings pay for two refinements of two steps each.
        blocks[0] = 2.
        blocks[2, 1] = 0.25
        np.testing.assert_array_equal(hybrid_steps(1., blocks, "balanced"), blocks)
        np.testing.assert_array_equal(hybrid_steps(1., blocks, "size"), 1.)
        blocks[3, 0] = 2.
        np.testing.assert_array_equal(hybrid_steps(1., blocks, "size"), blocks)

    def test_hybrid_edge(self):
        # The west tile keeps a single transform. Each of its four
        # shared strips must still follow the east tile's local precision.
        west, east = (1, 0, 0), (1, 1, 0)
        steps = {west: np.full((4, 4), 0.25),
                 east: np.repeat([[0.25], [0.5], [1.], [2.]], 4, axis=1)}
        grid = np.full((260, 260), -0.625, dtype=np.float32)
        adjusted = common_edges(grid, west, steps)
        np.testing.assert_array_equal(adjusted[:, :-4], grid[:, :-4])
        expected = np.repeat([[-0.625], [-0.5], [-1.], [0.]], 65, axis=0)
        np.testing.assert_array_equal(adjusted[:, -4:], expected.repeat(4, axis=1))

    def test_mixed_edges_and_four_tile_corner(self):
        y, x = np.indices((516, 516))
        source = (x - 3*y + 500.5).astype(np.float32)
        original = source.copy()
        steps = {(1, 0, 0): 0.25, (1, 0, 1): 0.5, (1, 1, 0): 0.25, (1, 1, 1): 1.}
        steps = {k: np.array([[v]]) for k, v in steps.items()}
        encoded = {}
        for xyz, step in steps.items():
            _, i, j = xyz
            raw = source[j*256:j*256+260, i*256:i*256+260]
            grid = common_edges(raw, xyz, steps)
            encoded[i, j] = step*np.copysign(np.floor(np.abs(grid)/step + 0.5), grid)
            np.testing.assert_array_equal(grid[4:-4, 4:-4], raw[4:-4, 4:-4])
        np.testing.assert_array_equal(source, original)
        for k in (0, 1):
            np.testing.assert_array_equal(encoded[0, k][:, -4:], encoded[1, k][:, :4])
            np.testing.assert_array_equal(encoded[k, 0][-4:], encoded[k, 1][:4])
        self.assertEqual(encoded[0, 0][256, 256], -12.)

    def test_block_steps_and_overlaps(self):
        # Four strips with different rises, with cuts at stored sample indices.
        rise = np.repeat([0., 2.5, 5., 9.], 65)
        grid = np.tile(rise.cumsum(), (260, 1))
        expected = np.tile([0.25, 0.5, 1., 2.], (4, 1))
        np.testing.assert_array_equal(plan_steps(grid, "blocks2"), expected)
        np.testing.assert_array_equal(plan_steps(grid, "blocks"), expected.clip(max=1.))

        # Construct an independent per-sample oracle for all overlap strips.
        rng = np.random.default_rng(42)
        source = rng.integers(-100, 100, size=(516, 516)).astype(np.float32)/8
        coarsest = np.zeros_like(source)
        steps = {}
        for y in range(2):
            for x in range(2):
                block = rng.choice([0.25, 0.5, 1., 2.], size=(4, 4))
                steps[1, x, y] = block
                part = coarsest[256*y:256*y+260, 256*x:256*x+260]
                np.maximum(part, block.repeat(65, 0).repeat(65, 1), out=part)
        def snap(a, step):
            return step*np.copysign(np.floor(np.abs(a)/step + 0.5), a)
        expected = snap(source, coarsest)
        for xyz, block in steps.items():
            _, x, y = xyz
            area = np.s_[256*y:256*y+260, 256*x:256*x+260]
            grid = common_edges(source[area], xyz, steps)
            result = snap(grid, block.repeat(65, 0).repeat(65, 1))
            np.testing.assert_array_equal(result, expected[area])

    def glo30_tile(self, west, south, width, *, point=True, offset=0):
        gdal.UseExceptions()
        path = f"/vsimem/glo30_{west}_{south}_{width}.tif"
        raster = gdal.GetDriverByName("GTiff").Create(
            path, width, 3600, 1, gdal.GDT_Float32, options=["TILED=YES", "SPARSE_OK=YES"])
        self.addCleanup(gdal.Unlink, path)
        raster.SetProjection("EPSG:4326")
        if point:
            raster.SetMetadataItem("AREA_OR_POINT", "Point")
        raster.SetGeoTransform((west+offset-0.5/width, 1/width, 0, south+1+0.5/3600, 0, -1/3600))
        # A continuous ramp across adjacent tiles at the native spacing.
        ramp = np.arange(width, dtype=np.float32) + west*width
        raster.GetRasterBand(1).WriteArray(np.tile(ramp, (8, 1)), 0, 1800)
        return path

    def test_glo30_registration(self):
        for south, width in [(-50, 3600), (-51, 2400), (60, 1800),
                             (70, 1200), (80, 720), (85, 360)]:
            path = self.glo30_tile(-1, south, width)
            self.assertEqual(glo30_grid(path), (width, -1, south+1))
        self.assertIsNone(glo30_grid(self.glo30_tile(4, 50, 2400, point=False)))
        self.assertIsNone(glo30_grid(self.glo30_tile(5, 50, 2400, offset=0.5/2400)))
        self.assertIsNone(glo30_grid(self.glo30_tile(6, 50, 3600)))

    def test_glo30_mixed_spacing(self):
        fine = self.glo30_tile(7, 49, 3600)
        coarse = self.glo30_tile(7, 50, 2400)
        east = self.glo30_tile(8, 50, 2400)
        extra = self.glo30_tile(10, 50, 2400)
        # A single spacing stays native. In a mixed set the coarse
        # tiles must be joined before resampling across the 8° meridian.
        native = mosaic([east, coarse])
        self.assertEqual(native.RasterXSize, 4800)
        np.testing.assert_array_equal(native.ReadAsArray(2390, 1802, 20, 1)[0], np.arange(19190, 19210))
        merged = mosaic([east, fine, coarse, extra])
        self.assertEqual((merged.RasterXSize, merged.RasterYSize), (14400, 7200))
        x, dx, _, y, _, dy = merged.GetGeoTransform()
        self.assertAlmostEqual(x+dx/2, 7.)
        self.assertAlmostEqual(y+dy/2, 51.)
        np.testing.assert_array_equal(merged.ReadAsArray(0, 5402, 3600, 1)[0], np.arange(25200, 28800))
        np.testing.assert_allclose(merged.ReadAsArray(3585, 1802, 30, 1)[0],
                                   19200+np.arange(-15, 15)*2/3, rtol=0, atol=0.1)
        # No terrain is invented for the missing 9–10° tile.
        self.assertTrue(np.isnan(merged.ReadAsArray(9000, 1802, 10, 1)).all())

    def test_glo30_southern_bands(self):
        # Crossing 60° S with no equatorial data should only upsample
        # longitude to the local finest grid, 2,400 samples per degree.
        fine = self.glo30_tile(-3, -60, 2400)
        south = self.glo30_tile(-3, -61, 1800)
        last = self.glo30_tile(-3, -62, 1800)
        merged = mosaic([last, south, fine])
        self.assertEqual((merged.RasterXSize, merged.RasterYSize), (2400, 10800))
        np.testing.assert_array_equal(merged.ReadAsArray(0, 1802, 2400, 1)[0], np.arange(-7200, -4800))
        for row in (5402, 9002):
            np.testing.assert_allclose(merged.ReadAsArray(1200, row, 12, 1)[0],
                                       -4500+np.arange(12)*0.75, rtol=0, atol=0.1)

    def test_warp_block_alignment(self):
        # Both views must read the block containing the rounding tie
        # with identical bounds. Also exercise clipped outer blocks.
        data = np.arange(11*17, dtype=np.float32).reshape(11, 17)
        data[5, 8] = 119.125
        calls = []

        class Band:
            XSize, YSize = 17, 11

            def GetBlockSize(self):
                return 8, 4

            def ReadAsArray(self, x, y, width, height):
                calls.append((x, y, width, height))
                return data[y:y+height, x:x+width]

        warped = Mock()
        warped.GetRasterBand.return_value = Band()
        left, right = np.empty((8, 9), np.float32), np.empty((8, 10), np.float32)
        read_blocks(warped, 3, 2, left)
        for i in range(4):
            read_blocks(warped, 7, 3, right, i, 4)
        np.testing.assert_array_equal(left, data[2:10, 3:12])
        np.testing.assert_array_equal(right, data[3:, 7:])
        np.testing.assert_array_equal(left[1:, 4:], right[:-1, :5])
        self.assertEqual(calls.count((8, 4, 8, 4)), 2)
        for x, y, width, height in calls:
            self.assertEqual((x % 8, y % 4), (0, 0))
            self.assertEqual((width, height), (min(8, 17-x), min(4, 11-y)))

    def test_parallel_window_ownership(self):
        # Force two concurrent tasks, even on a single-core runner.
        # Neither the GDAL handle nor its lifetime can span threads.
        ready = Barrier(2, timeout=5)

        def fill(owner, x, y, grid, stripe, stripes):
            ready.wait()
            self.assertEqual(owner, get_ident())
            grid[stripe::stripes] = x + stripe

        with patch("build.warp", side_effect=lambda *_: get_ident()) as create, \
                patch("build.read_blocks", side_effect=fill):
            with window_reader([], 12, 2) as read:
                for x in (2, 4):
                    grid = read(x, 0, 3, 5)
                    np.testing.assert_array_equal(grid[0::2], x)
                    np.testing.assert_array_equal(grid[1::2], x+1)
            self.assertEqual(create.call_count, 2)

    def test_parallel_window_failure(self):
        with patch("build.warp", side_effect=RuntimeError("source unavailable")):
            with self.assertRaisesRegex(RuntimeError, "source unavailable"):
                with window_reader([], 12, 2) as read:
                    read(0, 0, 512, 512)

    def test_world_filter_support(self):
        def fill(warped, x, y, grid, stripe, stripes):
            self.assertEqual((x, y, grid.shape), (0, 0, (3, 4)))
            grid.fill(1.)

        with patch("build.warp"), patch("build.read_blocks", side_effect=fill):
            with window_reader([], 12, 1) as read:
                grid = read(-1, -2, 5, 5)
                self.assertTrue(np.isnan(grid[:2]).all() and np.isnan(grid[:, 0]).all())
                np.testing.assert_array_equal(grid[2:, 1:], 1.)
            # At z5 the edge of a z12 warp cannot supply the outer
            # filter samples. Fail before reading the rest of the world.
            bounds = {z: (0, 0, 1, 1) for z in range(5, 13)}
            with self.assertRaisesRegex(ValueError, "5/0/0"):
                list(tiles([], None, 5, 12, bounds=bounds))

    def test_vertex_alignment(self):
        # A plane sampled exactly at z10 vertices around the world centre.
        # The small box straddles both axes and touches four z9 parent tiles.
        gdal.UseExceptions()
        path = "/vsimem/plane.tif"
        raster = gdal.GetDriverByName("GTiff").Create(path, 1100, 1100, 1, gdal.GDT_Float32)
        step = WORLD / (256 * 2**10)
        raster.SetGeoTransform((-550.5*step, step, 0, 550.5*step, 0, -step))
        raster.SetProjection('EPSG:3857')
        y, x = np.indices((1100, 1100))
        raster.GetRasterBand(1).WriteArray(x-550 + 2*(y-550))
        raster = None
        try:
            def read(jobs):
                return dict(tiles([path], (-0.01, -0.01, 0.01, 0.01), 9, 10, warp_jobs=jobs))
            grids = read(1)
            with patch("build.MAX_SAMPLES", 600**2):
                for jobs in (1, 2, 3):
                    windows = read(jobs)
                    self.assertEqual(grids.keys(), windows.keys())
                    for key, grid in grids.items():
                        np.testing.assert_array_equal(grid, windows[key])
        finally:
            gdal.Unlink(path)
        self.assertEqual(len(grids), 8)
        y, x = np.indices((260, 260))
        for z in (9, 10):
            c = 2**(z-1)
            for dx in (-1, 0):
                for dy in (-1, 0):
                    tile = grids[z, c+dx, c+dy]
                    expected = ((x-2+256*dx) + 2*(y-2+256*dy)) * 2**(10-z)
                    # Compare on the stored grid. GDAL approximates the Lanczos kernel.
                    np.testing.assert_array_equal(np.rint(tile * 4), expected * 4)

    def test_clamped_lanczos_no_coastal_ringing(self):
        # A 200 m cliff plunging into 0 m sea, upsampled 2x to z10.
        # Clamped Lanczos must not ring below 0 m or overshoot above 200 m,
        # and must stay bit-exact across warp_jobs and window splits.
        gdal.UseExceptions()
        path = "/vsimem/cliff.tif"
        raster = gdal.GetDriverByName("GTiff").Create(path, 600, 600, 1, gdal.GDT_Float32)
        step = 2 * WORLD / (256 * 2**10)
        raster.SetGeoTransform((-300*step, step, 0, 300*step, 0, -step))
        raster.SetProjection("EPSG:3857")
        data = np.zeros((600, 600), dtype=np.float32)
        data[:, 300:] = 200.
        raster.GetRasterBand(1).WriteArray(data)
        raster = None
        try:
            ref = dict(tiles([path], (-0.01, -0.01, 0.01, 0.01), 9, 10, warp_jobs=1))
            with patch("build.MAX_SAMPLES", 600**2):
                split = dict(tiles([path], (-0.01, -0.01, 0.01, 0.01), 9, 10, warp_jobs=2))
            self.assertEqual(ref.keys(), split.keys())
            for key, grid in ref.items():
                np.testing.assert_array_equal(grid, split[key])
                self.assertGreaterEqual(float(grid.min()), 0.)
                self.assertLessEqual(float(grid.max()), 200.)
            # Pure sea west of the cliff stays flat 0 m rather than ringing.
            west = ref[10, 511, 511]
            np.testing.assert_array_equal(west[:, :-8], 0.)
        finally:
            gdal.Unlink(path)

    def test_staged_pyramid(self):
        # Force two stages on a small pyramid and compare every float32
        # sample with a single reduction of the entire region. Missing
        # coarse neighbours still contain complete finer planning tiles.
        bounds = {8: (1, 1, 2, 2), 9: (2, 2, 4, 4), 10: (4, 4, 8, 8)}

        def collect(limit, planning, cropped):
            def read(x, y, w, h):
                self.assertLessEqual(w*h, limit)
                xx = np.arange(x, x+w, dtype=np.float32)-WARP_PAD
                yy = np.arange(y, y+h, dtype=np.float32)-WARP_PAD
                grid = 1100*np.sin(xx[None, :]/37)*np.cos(yy[:, None]/63)
                if cropped:
                    grid[:, xx < 1024-14] = np.nan
                    grid[yy > 2048+10, :] = np.nan
                return grid

            with patch("build.MAX_SAMPLES", limit):
                rows = tiles([], None, 8, 10, planning=planning, bounds=bounds,
                             cache=ShardCache(read))
                return sorted((xyz, hashlib.sha256(grid.tobytes()).digest()) for xyz, grid in rows)

        for planning, cropped in [(False, False), (True, False), (True, True)]:
            with self.subTest(planning=planning, cropped=cropped):
                reference = collect(4096**2, planning, cropped)
                self.assertEqual(len(reference), len({key for key, _ in reference}))
                self.assertEqual(collect(600**2, planning, cropped), reference)
                self.assertEqual(collect(300**2, planning, cropped), reference)

    def test_staged_missing_coarse_support(self):
        # The requested fine tile has data. A gap outside it but within
        # its required parent's footprint must still stop the build.
        bounds = {8: (1, 1, 2, 2), 9: (2, 2, 3, 3), 10: (4, 4, 5, 5)}

        def read(x, y, w, h):
            grid = np.zeros((h, w), np.float32)
            grid[:, np.arange(x, x+w) == WARP_PAD+1900] = np.nan
            return grid

        with patch("build.MAX_SAMPLES", 300**2), self.assertRaisesRegex(ValueError, "8/1/1"):
            list(tiles([], None, 8, 10, bounds=bounds, cache=ShardCache(read)))

    def test_filter_support_beyond_child_cores(self):
        # A deep ancestor may need more than a tile of additional samples.
        # Pieces read solely for its filter must not emit neighbouring tiles.
        bounds = {8: (0, 0, 4, 4), 9: (0, 0, 8, 8)}
        support = (512-300, 512-300, 768+300, 768+300)

        def collect(limit):
            def read(x, y, w, h):
                self.assertLessEqual(w*h, limit)
                xx = np.arange(x, x+w, dtype=np.float32)
                yy = np.arange(y, y+h, dtype=np.float32)
                return np.sin(xx)*np.cos(yy[:, None])

            with patch("build.MAX_SAMPLES", limit):
                gen = stage_grid(read, 8, 9, 2, 2, bounds, bounds, support)
                tiles = [(xyz, grid.tobytes()) for xyz, grid in gen]
                self.assertEqual(len(tiles), 5)
                return sorted(tiles)

        self.assertEqual(collect(600**2), collect(1800**2))

    def test_independent_regions(self):
        # A steep slope starts in the SE region. Its precision affects
        # both adjacent edges and the diagonally opposite NW corner.
        gdal.UseExceptions()
        path = "/vsimem/regions.tif"
        step = WORLD / (256 * 2**12)
        raster = gdal.GetDriverByName("GTiff").Create(path, 1100, 1100, 1, gdal.GDT_Float32)
        raster.SetGeoTransform((-550.5*step, step, 0, 550.5*step, 0, -step))
        raster.SetProjection("EPSG:3857")
        y, x = np.indices((1100, 1100))
        raster.GetRasterBand(1).WriteArray(0.625 + 10*np.maximum(0, np.minimum(x, y)-550))
        raster = None

        def build(box):
            args = argparse.Namespace(sources=[path], bbox=box, min_zoom=11, max_zoom=12,
                                      hybrid_policy="balanced")
            return {xyz: (grid.copy(), steps) for xyz, grid, steps in planned_tiles(args, "rough")}

        try:
            # 2 x 2 at z11, 4 x 4 at z12. No data beyond the outer gutters.
            whole = build((-0.15, -0.15, 0.15, 0.15))
            self.assertEqual(len(whole), 20)
            self.assertEqual(whole[12, 2048, 2048][1][0, 0], 2.)
            self.assertEqual(whole[12, 2047, 2047][0][-2, -2], 0.)
            spans = [(-0.15, 0.), (0., 0.15)]
            with patch("build.MAX_SAMPLES", 600**2), patch("dempack.LIMIT", 5):
                for west, east in spans:
                    for south, north in spans:
                        part = build((west, south, east, north))
                        self.assertEqual(len(part), 5)
                        for xyz, (grid, steps) in part.items():
                            reference, plan = whole.pop(xyz)
                            np.testing.assert_array_equal(steps, plan)
                            np.testing.assert_array_equal(grid, reference)
            self.assertFalse(whole)
            # Missing halo tiles are optional, missing output data is fatal.
            with self.assertRaisesRegex(ValueError, "missing heights"):
                build((0., 0., 0.25, 0.15))
        finally:
            gdal.Unlink(path)

    def test_shard_coverage(self):
        bounds = region_bounds((8.19, 46.14, 10.80, 47.84), 10, 12)

        def coords(region):
            return {(z, x, y) for z, (l, t, r, b) in region.items()
                    for x in range(l, r) for y in range(t, b)}

        remaining = coords(bounds)
        for part in shards.partitions(bounds):
            xyz = coords(part)
            self.assertTrue(xyz)
            self.assertLessEqual(part[12][2] - part[12][0], 16)
            self.assertTrue(xyz <= remaining)
            remaining -= xyz
        self.assertFalse(remaining)

    def test_shard_border_plans(self):
        # Four shards meet at a transition from gentle to steep terrain.
        # Compare the inputs to the encoder, including the four-way corner.
        bounds = {11: (1023, 1023, 1025, 1025), 12: (2046, 2046, 2050, 2050)}
        args = argparse.Namespace(sources=[], bbox=None, min_zoom=11, max_zoom=12,
                                  hybrid_policy="balanced")
        origin = 2048*256 + WARP_PAD

        def read(x, y, width, height):
            xx = np.arange(x-origin, x-origin+width, dtype=np.float32)
            yy = np.arange(y-origin, y-origin+height, dtype=np.float32)
            return 0.625 + 10*np.maximum(0, np.minimum(xx, yy[:, None]))

        def collect(parts):
            cache = ShardCache(read)
            return {k: (grid.tobytes(), steps.tobytes()) for part in parts
                    for k, grid, steps in planned_tiles(args, "rough", bounds=part, cache=cache)}

        parts = list(shards.partitions(bounds))
        self.assertEqual(len(parts), 4)
        reference = collect([bounds])
        with patch("build.plan_steps", wraps=plan_steps) as plan:
            self.assertEqual(collect(parts), reference)
            # One plan per distinct tile, including the one-tile ring at each zoom.
            self.assertEqual(plan.call_count, 4*4 + 6*6)
        # Reused checkpoints do not populate the cache. A diagonal alone
        # must not suppress a strip with unknown neighbours.
        diagonal = collect([parts[0], parts[3]])
        self.assertEqual(len(diagonal), 10)
        for k, payload in diagonal.items():
            self.assertEqual(payload, reference[k])

    def test_missing_halo_later_required(self):
        bounds = {12: (1023, 1000, 1025, 1001)}
        west, east = shards.partitions(bounds)
        args = argparse.Namespace(sources=[], bbox=None, min_zoom=12, max_zoom=12,
                                  hybrid_policy="balanced")

        def read(x, y, width, height):
            grid = np.zeros((height, width), np.float32)
            grid[:, 1024*256+WARP_PAD+128-x:] = np.nan
            return grid

        cache = ShardCache(read)
        self.assertEqual(len(list(planned_tiles(args, "rough", bounds=west, cache=cache))), 1)
        self.assertIsNone(cache.known[12, 1024, 1000])
        with self.assertRaisesRegex(ValueError, "missing heights in 12/1024/1000"):
            list(planned_tiles(args, "rough", bounds=east, cache=cache))

    def test_shard_reader_lifetime(self):
        def fill(warped, x, y, grid, stripe, stripes):
            grid.fill(1.)

        def encode(encoder, jobs, tiles):
            for xyz, grid, steps in tiles:
                yield xyz, struct.pack("<BB6xf8x", 0xd1, 0x41, grid[0, 0]), steps

        with tempfile.TemporaryDirectory() as tmp, patch("builtins.print"), \
                patch("shards.build_key", return_value=b"fixed"), patch("build.warp") as warp, \
                patch("build.read_blocks", side_effect=fill), patch("build.encoded_tiles", encode):
            args = argparse.Namespace(sources=[], out=Path(tmp)/"test.dempack",
                                      bbox=(-0.01, -0.01, 0.01, 0.01), min_zoom=10, max_zoom=10,
                                      jobs=1, warp_jobs=1, shard_dir=Path(tmp)/"parts", step=0.25)
            self.assertEqual(build_region(args, None)[0], 4)
            self.assertEqual(len(list(args.shard_dir.glob("*.shard"))), 4)
            warp.assert_called_once()
            first = args.out.read_bytes()
            warp.reset_mock()
            self.assertEqual(build_region(args, None)[0], 4)
            warp.assert_not_called()
            self.assertEqual(first, args.out.read_bytes())

    def test_checkpoint_recovery(self):
        bounds = {12: (15, 0, 17, 1)}
        calls = []

        def encode(part):
            x = part[12][0]
            calls.append(x)
            yield x, bytes([x])*32, np.full((4, 4), 0.25)
            if len(calls) == 2:
                raise InterruptedError()

        with tempfile.TemporaryDirectory() as tmp, patch("builtins.print"):
            directory = Path(tmp)

            def run(key=b"version1"):
                return [(i, blob, tuple(steps.flat)) for i, blob, steps in
                        shards.resume(directory, key, bounds, encode)]

            with self.assertRaises(InterruptedError):
                run()
            saved, = directory.glob("*.shard")
            expected = run()
            self.assertEqual(calls, [15, 16, 16])
            self.assertEqual(run(), expected)
            self.assertEqual(calls, [15, 16, 16])
            saved.write_bytes(saved.read_bytes()[:-1])
            self.assertEqual(run(), expected)
            self.assertEqual(calls, [15, 16, 16, 15])
            self.assertEqual(run(b"version2"), expected)
            self.assertEqual(calls[-2:], [15, 16])

    def test_pages(self):
        blob = bytes([0xd1, 0x40]) + bytes(50)
        pack = archive([(i*2, blob) for i in range(2049)], 0, 6)
        self.assertEqual(pack[:8], b"DEMPACK2")
        self.assertEqual(struct.unpack_from("<BHII", pack, 13), (0, 1024, 3, 2049))
        self.assertEqual(struct.unpack_from("<II", pack, 48), (2049, 1))
        self.assertEqual(struct.unpack_from("<IIII", pack, 64), (0, 2047, 0, 1024))
        self.assertEqual(struct.unpack_from("<IIII", pack, 96), (2048, 4095, 1024, 1024))
        self.assertEqual(struct.unpack_from("<IIII", pack, 128), (4096, 4097, 2048, 1))
        leaves, start = struct.unpack_from("<QQ", pack, 24)
        self.assertEqual(leaves, 64 + 3*32)
        self.assertEqual(start, leaves + 2049*36)
        self.assertEqual(pack[start:], blob)

    def test_paged_directory(self):
        a = bytes([0xd1, 0x40]) + bytes(18)
        b = a[:-1] + b"b"
        flat = struct.pack("<BB6xf8x", 0xd1, 0x41, -5.0)
        records = [(i, (a, b)[i % 2]) for i in range(2048)]
        records[255] = (255, flat)
        # Last two entries are the same payload. Keep them disjoint to
        # exercise a final one-record leaf referencing a previous blob.
        records.append((2050, b))
        pack = archive(reversed(records), 0, 6)
        self.assertEqual(struct.unpack_from("<BHII", pack, 13), (0, 1024, 3, 2049))
        self.assertEqual(struct.unpack_from("<II", pack, 48), (2049, 2))
        leaves, start = struct.unpack_from("<QQ", pack, 24)
        self.assertEqual(leaves, 64+3*32)
        self.assertEqual(start, leaves+2049*36)
        self.assertEqual(pack[start:], a+b)
        for i in range(3):
            first, stop, run_offset, run_count, digest = struct.unpack_from("<IIII16s", pack, 64+i*32)
            rows = records[i*1024:i*1024+1024]
            self.assertEqual((first, stop), (rows[0][0], rows[-1][0]+1))
            self.assertEqual((run_offset, run_count), (i*1024, len(rows)))
            page = pack[leaves+run_offset*36:leaves+(run_offset+run_count)*36]
            self.assertEqual(digest, hashlib.sha256(page).digest()[:16])
            for (key, blob), row in zip(rows, struct.iter_unpack("<IIQI16s", page), strict=True):
                if blob == flat:
                    ref = (1 << 63) | int.from_bytes(flat[8:12], "little")
                    self.assertEqual(row, (key, 1, ref, 0, bytes(16)))
                else:
                    index = int(blob == b)
                    ref = (len(blob) << 44) + index*len(a)
                    self.assertEqual(row, (key, 1, ref, index, hashlib.sha256(blob).digest()[:16]))

    def test_stream_order_and_deduplication(self):
        a = bytes([0xd1, 0x40]) + bytes(100)
        b = a[:-1] + b"b"
        c = a[:-1] + b"c"
        # Arrival order C, B, A differs from first occurrence in Hilbert order.
        records = [(6, c), (4, b), (1, a), (5, a), (3, b), (2, a)]
        out = io.BytesIO()
        write_archive(out, iter(records), 1, 2)
        pack = out.getvalue()
        self.assertEqual(struct.unpack_from("<II", pack, 48), (6, 3))
        self.assertEqual(struct.unpack_from("<IIII", pack, 64), (1, 7, 0, 4))
        leaves, start = struct.unpack_from("<QQ", pack, 24)
        self.assertEqual((leaves, start), (96, 96 + 4*36))
        ref = len(a) << 44
        digests = [hashlib.sha256(v).digest()[:16] for v in (a, b, c)]
        self.assertEqual(
            list(struct.iter_unpack("<IIQI16s", pack[leaves:start])),
            [(1, 2, ref, 0, digests[0]), (3, 2, ref+len(a), 1, digests[1]),
             (5, 1, ref, 0, digests[0]), (6, 1, ref+2*len(a), 2, digests[2])])
        self.assertEqual(pack[start:], a+b+c)
        # Even equal store keys cannot merge distinct bytes.
        with patch("dempack.hashlib.sha256") as digest:
            digest.return_value.digest.return_value = bytes(32)
            self.assertEqual(archive(records, 1, 2)[start:], a+b+c)
        with self.assertRaisesRegex(ValueError, "duplicate DEM tile"):
            archive([(1, a), (1, b)], 1, 1)

    def test_stream_failure_preserves_output(self):
        def partial(*args):
            yield (1, 0, 0), bytes([0xd1, 0x40]) + bytes(32), np.array([[0.25]])
            raise InterruptedError()

        with tempfile.TemporaryDirectory() as tmp, patch("build.encoded_tiles", partial):
            out = Path(tmp) / "region.dempack"
            out.write_bytes(b"previous")
            args = argparse.Namespace(out=out, bbox=(-1, -1, 1, 1), min_zoom=1, max_zoom=1,
                                      jobs=1, shard_dir=None, step=0.25)
            with self.assertRaises(InterruptedError):
                build_region(args, None)
            self.assertEqual(out.read_bytes(), b"previous")
            self.assertEqual(list(out.parent.iterdir()), [out])

    def test_directory(self):
        self.assertEqual([tile_id(1, x, y) for x, y in [(0,0), (0,1), (1,1), (1,0)]],
                         [1, 2, 3, 4])
        flat = bytes([0xd1, 0x41]) + bytes(6) + struct.pack("<f", -10.5) + bytes(8)
        blob = bytes([0xd1, 0x40]) + bytes(50)
        pack = archive([(4, blob), (2, flat), (3, flat), (1, blob)], 1, 1)
        self.assertEqual(pack[:8], b"DEMPACK2")
        self.assertEqual(struct.unpack_from("<BHII", pack, 13), (0, 1024, 1, 3))
        self.assertEqual(struct.unpack_from("<II", pack, 48), (4, 1))
        self.assertEqual(struct.unpack_from("<IIII", pack, 64), (1, 5, 0, 3))
        leaves, start = struct.unpack_from("<QQ", pack, 24)
        self.assertEqual((leaves, start), (96, 96 + 3*36))
        rows = list(struct.iter_unpack("<IIQI16s", pack[leaves:start]))
        self.assertEqual(rows[0][2], rows[2][2])
        self.assertEqual(rows[0][4], hashlib.sha256(blob).digest()[:16])
        self.assertEqual(rows[1], (2, 2, (1 << 63) | int.from_bytes(flat[8:12], "little"), 0, bytes(16)))
        self.assertEqual(pack[start:], blob)

    def test_bounds_parameters_and_empty_archive(self):
        with self.assertRaisesRegex(ValueError, "bounds"):
            region_bounds((-180, -85.0511287799, 180, 85.0511287799), 10, 12)
        with self.assertRaisesRegex(ValueError, "empty"):
            archive([], 0, 0)
        bad_steps = [
            np.array([0.25, 0.25]),
            np.array([[0.]]),
            np.full((4, 4), 0.25) * np.eye(4, dtype=float),
            np.array([[0.25, 0.75, 0.25, 0.25]] * 4),
            np.array([[0.125, 2., 0.25, 0.25]] * 4),
        ]
        for steps in bad_steps:
            with self.assertRaises(ValueError):
                parameters(steps)


if __name__ == "__main__":
    unittest.main()
