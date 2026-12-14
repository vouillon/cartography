"""Small synthetic checks, no external DEM or compiled binaries needed."""
import argparse
import hashlib
import struct
import unittest
from unittest.mock import patch

import numpy as np
from osgeo import gdal

from build import WORLD, archive, common_edges, hybrid_steps, plan_steps, tile_id, tiles, vertical_step
from compare import shape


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
