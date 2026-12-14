"""Small synthetic checks, no external DEM or compiled binaries needed."""
import argparse
import hashlib
import struct
import unittest
from unittest.mock import patch

import numpy as np
from osgeo import gdal

from build import (PREFILTERS, WORLD, archive, common_edges, prefilter, relief_step,
                   tile_id, tiles, vertical_step)
from compare import paired_tiles, roughness, shape


class Builder(unittest.TestCase):
    def test_prefilter(self):
        y, x = np.indices((521, 31), dtype=np.float32)
        plane = x*4 - y - 100
        for mode in PREFILTERS:
            expected = plane if mode == "none" else plane[2:-2, 2:-2]
            np.testing.assert_array_equal(prefilter(plane, mode), expected)

        # Impulses at a strip boundary exercise both directions of the halo.
        grid = np.zeros_like(plane)
        grid[257, 8], grid[258, 22] = 100., -100.
        for mode, sigma in [("gauss04", 0.4), ("gauss05", 0.5)]:
            kernel = np.exp(-0.5*(np.arange(-2, 3)/sigma)**2)
            kernel /= kernel.sum()
            impulse = np.outer(kernel, kernel)*100
            filtered = prefilter(grid, mode)
            np.testing.assert_allclose(filtered[253:258, 4:9], impulse, atol=1e-5)
            np.testing.assert_allclose(filtered[254:259, 18:23], -impulse, atol=1e-5)
        for mode, limit in [("clamp", 0.5), ("limited", 0.25)]:
            correction = prefilter(grid, mode) - grid[2:-2, 2:-2]
            self.assertEqual(correction[255, 6], -limit)
            self.assertEqual(correction[256, 20], limit)
            self.assertLessEqual(np.abs(correction).max(), limit)

    def test_prefilter_reference(self):
        # A single finest-level tile with its two extra filter pixels.
        grid = np.zeros((265, 265), dtype=np.float32)
        grid[130, 130] = 4
        args = argparse.Namespace(sources=[], bbox=[], min_zoom=0, max_zoom=0,
                                  prefilter="limited")
        window = grid, (-2, -2, {0: (0, 0, 1, 1)}, 0)
        with patch("compare.windows", return_value=[window]):
            [(xyz, source, filtered)] = paired_tiles(args)
        self.assertEqual(xyz, (0, 0, 0))
        self.assertEqual(source[128, 128], 4)
        self.assertEqual(filtered[128, 128], 3.75)
        mask = np.ones((256, 256), dtype=bool)
        self.assertEqual(roughness(source, mask), 20)
        self.assertLess(roughness(filtered, mask), 20)

    def test_prefilter_across_windows(self):
        # Force four windows on a common z6 corner. Check raw float32
        # heights before any step selection or overlap rounding.
        gdal.UseExceptions()
        path = "/vsimem/noisy.tif"
        raster = gdal.GetDriverByName("GTiff").Create(path, 1100, 1100, 1, gdal.GDT_Float32)
        step = WORLD / (256 * 2**7)
        raster.SetGeoTransform((-550.5*step, step, 0, 550.5*step, 0, -step))
        raster.SetProjection("EPSG:3857")
        raster.GetRasterBand(1).WriteArray(np.random.default_rng(42).normal(size=(1100, 1100)))
        raster = None
        try:
            with patch("build.MAX_SAMPLES", 600**2):
                for mode in PREFILTERS:
                    grids = dict(tiles([path], (-0.01, -0.01, 0.01, 0.01), 6, 7, mode))
                    self.assertEqual(len(grids), 8)
                    for z in (6, 7):
                        c = 2**(z-1)
                        for k in (c-1, c):
                            left, right = grids[z, c-1, k], grids[z, c, k]
                            top, bottom = grids[z, k, c-1], grids[z, k, c]
                            np.testing.assert_array_equal(left[:, -4:], right[:, :4])
                            np.testing.assert_array_equal(top[-4:], bottom[:4])
        finally:
            gdal.Unlink(path)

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
        self.assertEqual(relief_step(3000 + x*0.1), 0.25)
        self.assertEqual(relief_step(2*x - 500), 0.5)
        self.assertEqual(relief_step(3*x + 3*y), 1.)
        # A steep ridge sharing a tile with a broad, flat valley.
        self.assertEqual(relief_step(np.maximum(0, 12*(x-90))), 0.25)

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
        np.testing.assert_array_equal(relief_step(grid, 4, 90, 2.), expected)
        np.testing.assert_array_equal(relief_step(grid, 4, 85, 1.), expected.clip(max=1.))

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
            def read():
                return dict(tiles([path], (-0.01, -0.01, 0.01, 0.01), 9, 10))
            grids = read()
            with patch("build.MAX_SAMPLES", 600**2):
                windows = read()
            self.assertEqual(grids.keys(), windows.keys())
            for key, grid in grids.items():
                np.testing.assert_array_equal(np.rint(grid*4), np.rint(windows[key]*4))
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

    def test_pages(self):
        blob = bytes([0xd1, 0x40]) + bytes(50)
        pack = archive([(i*2, blob) for i in range(513)], 0, 5)
        self.assertEqual(struct.unpack_from("<H", pack, 14), (3,))
        self.assertEqual(struct.unpack_from("<II", pack, 48), (513, 1))
        self.assertEqual(struct.unpack_from("<IIII", pack, 80), (512, 4096, 4096, 256))
        self.assertEqual(struct.unpack_from("<IIII", pack, 96), (1024, 8192, 16, 1))
        self.assertEqual(pack[120:128], pack[120+8192:128+8192])
        self.assertEqual(pack[112+513*16+16:], blob)

    def test_directory(self):
        self.assertEqual([tile_id(1, x, y) for x, y in [(0,0), (0,1), (1,1), (1,0)]],
                         [1, 2, 3, 4])
        flat = bytes([0xd1, 0x41]) + bytes(6) + struct.pack("<f", -10.5) + bytes(8)
        blob = bytes([0xd1, 0x40]) + bytes(50)
        pack = archive([(4, blob), (2, flat), (3, flat), (1, blob)], 1, 1)
        self.assertEqual(struct.unpack_from("<II", pack, 48), (4, 1))
        self.assertEqual(struct.unpack_from("<IIII", pack, 64), (1, 0, 48, 3))
        self.assertEqual(struct.unpack_from("<IIfI", pack, 96), (2, 2, -10.5, 1 << 31))
        self.assertEqual(pack[88:96], pack[120:128])
        self.assertEqual(pack[13], 2)
        self.assertEqual(struct.unpack_from("<Q", pack, 32), (144,))
        self.assertEqual(pack[128:144], hashlib.sha256(blob).digest()[:16])
        self.assertEqual(pack[144:], blob)


if __name__ == "__main__":
    unittest.main()
