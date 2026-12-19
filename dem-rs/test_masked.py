"""Coverage, subdivision and edge checks independent of the Steg downloads."""

from contextlib import nullcontext
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch as mock_patch

import numpy as np
from osgeo import gdal

from build import WARP_PAD
from dempack import archive, tile_id
from extract import Directory
from masked import build, feather, masked_steps, merge, patch, refine
from overlay import payload, reduced

ENCODER = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent/"target"))/"release"/"dem"


def flat_tiles(encoder, jobs, records, *, cache=None):
    for xyz, _, steps in records:
        yield xyz, payload(None, 1 << 63), steps


class Masked(unittest.TestCase):
    def test_empty_source_preserves_output(self):
        gdal.UseExceptions()
        with tempfile.TemporaryDirectory() as folder:
            base, src, out = (Path(folder)/p for p in ("base", "empty.tif", "out"))
            base.write_bytes(archive([(0, payload(None, 1 << 63))], 0, 0))
            out.write_bytes(b"keep")
            ds = gdal.GetDriverByName("GTiff").Create(str(src), 16, 16, 1, gdal.GDT_Float32)
            ds.SetProjection("EPSG:4326")
            ds.SetGeoTransform((-100, 1, 0, 50, 0, -1))
            ds.GetRasterBand(1).SetNoDataValue(-9999)
            ds.GetRasterBand(1).Fill(-9999)
            ds = None
            with mock_patch("masked.grid", return_value=np.zeros((260, 260))), \
                    mock_patch("masked.encoded_tiles", flat_tiles):
                with self.assertRaisesRegex(ValueError, "no valid detail"):
                    build(base, [str(src)], out, (-99, 38, -92, 45), 1, 1, 24, None)
            self.assertEqual(out.read_bytes(), b"keep")

    def test_sparse_omits_empty_children_and_unchanged_parent(self):
        def read(x, y, w, h):
            u = np.arange(w)+x-WARP_PAD
            v = np.arange(h)[:, None]+y-WARP_PAD
            # One valid island at the base height and no data elsewhere.
            return np.where((u-340)**2+(v-120)**2 < 50**2, 0., np.nan).astype(np.float32)

        with tempfile.TemporaryDirectory() as folder:
            base, out = (Path(folder)/p for p in ("base", "out"))
            flat = payload(None, 1 << 63)
            base.write_bytes(archive([(0, flat)], 0, 0))
            bbox = (-179, -84, 179, 84)
            with mock_patch("masked.window_reader", return_value=nullcontext(read)), \
                    mock_patch("masked.grid", return_value=np.zeros((260, 260))), \
                    mock_patch("masked.encoded_tiles", flat_tiles):
                build(base, [], out, bbox, 1, 1, 24, None, sparse=True)
            with out.open("rb") as f:
                directory = Directory(f)
                index, _, _ = directory.select(bbox, 0, 1, allow_sparse=True)
                self.assertEqual(list(index), [tile_id(1, 1, 0)])
                self.assertEqual(directory.footprint, (0, 0, 2, 2))

    def test_distance_to_missing_vertex(self):
        y, x = np.indices((23, 28))
        for holes in ([], [(1, 0)], [(6, 12), (9, 10), (19, 25), (22, 27)]):
            distance = np.full(x.shape, 7.)
            for j, i in holes:
                distance = np.minimum(distance, np.hypot(x-i, y-j))
            t = distance/7
            np.testing.assert_allclose(feather(distance>0, 7), t*t*(3-2*t), atol=1e-6)
        np.testing.assert_array_equal(feather(x<0, 7), 0.)

    @unittest.skipUnless(ENCODER.is_file(), "build the native release encoder for parity checks")
    def test_native_feather_matches_numpy(self):
        rng = np.random.default_rng(42)
        y, x = np.indices((321, 275))
        for valid in (rng.random(x.shape) > 0.02, (x-106)**2 + (y-142)**2 > 33**2,
                      y > x//3, x == 0):
            for radius in (5, 24, 96, 128):
                np.testing.assert_array_equal(feather(valid, radius, ENCODER),
                                              feather(valid, radius))

    def test_subdivision(self):
        def sample(a, x, y):
            def taps(t):
                return np.array([(1-t)**3, 4-6*t*t+3*t**3, 1+3*t+3*t*t-3*t**3, t**3])/6
            i, j = int(x)+1, int(y)+1
            return taps(y%1) @ a[j:j+4, i:i+4] @ taps(x%1)

        parent = np.random.default_rng(42).normal(size=(260, 260))
        children = {}
        for j in range(2):
            for i in range(2):
                child = children[i, j] = refine(parent, i, j)
                for x, y in [(0., 0.), (64.3, 114.5), (255.99, 255.8)]:
                    self.assertAlmostEqual(sample(child, x, y),
                                            sample(parent, 128*i+x/2, 128*j+y/2))
        np.testing.assert_array_equal(children[0, 0][:, -4:], children[1, 0][:, :4])
        np.testing.assert_array_equal(children[0, 0][-4:], children[0, 1][:4])

    def test_patch_crossing_gap(self):
        # A hole crossing the shared x seam. The source is otherwise flat,
        # so a filter that included missing vertices would bias every ramp.
        def read(x, y, w, h):
            u = np.arange(w)+x-WARP_PAD-512
            v = np.arange(h)[:, None]+y-WARP_PAD-256
            return np.where(u*u+v*v <= 30**2, np.nan, 50.).astype(np.float32)

        tiles = {}
        for x in range(2):
            for xyz, num, mass, weight in patch(read, 1, 2, x, 0, 8):
                self.assertEqual(num.shape, (260, 260))
                a = merge(10., num, mass, weight)
                np.testing.assert_allclose(a, 10+40*weight, atol=1e-5)
                tiles[xyz] = a
        for z, x, y in tiles:
            a = tiles[z, x, y]
            if (z, x+1, y) in tiles:
                np.testing.assert_array_equal(a[:, -4:], tiles[z, x+1, y][:, :4])
            if (z, x, y+1) in tiles:
                np.testing.assert_array_equal(a[-4:], tiles[z, x, y+1][:4])
        self.assertEqual(tiles[1, 1, 0][130, 2], 10.)
        self.assertEqual(tiles[1, 1, 0][130, 21], 30.)
        self.assertEqual(tiles[2, 2, 1][2, 40], 30.)
        self.assertEqual(tiles[2, 2, 1][2, 48], 50.)

    def test_lower_mask_keeps_zero(self):
        def load(i, j):
            a = np.ones((260, 260), np.float32)
            if (i, j) == (1, 0):
                a[34, 66] = 0.
            return a
        for scale in (2, 4, 8):
            w = reduced(load, (0, 0, 2, 1), 0, 0, scale, sample_only=True)
            self.assertEqual(w.shape, (260, 260))
            self.assertEqual(w[2+32//scale, 2+320//scale], 0.)

    def test_precision_in_gap(self):
        a = np.zeros((260, 260), np.float32)
        w = np.ones_like(a)
        w[80, 130] = 0.
        w[80, 129] = 0.25
        steps = masked_steps(a, w, 15)
        self.assertEqual(steps[1, 2], 0.125)
        self.assertEqual(steps[1, 1], 0.25)
        self.assertEqual(np.count_nonzero(steps == 0.125), 1)
        # Near the u16 span limit, keep 0.25 m so base alignment and block rounding cannot overflow.
        y, x = np.indices((260, 260), dtype=np.float32)
        steep = np.full((260, 260), 0.875, dtype=np.float32)
        steep[:, 195:] = 0.875 + (x[:, 195:] - 195) * 120.
        steep[0, 259] = 8191.775
        self.assertEqual(masked_steps(steep, w, 15)[1, 2], 0.25)

    def test_sparse_retains_tile_with_east_spline_support(self):
        # Valid data starts at u=256 (index 258 of tile 1/0/0, index 2 of tile 1/1/0).
        # The west tile's rendered cubic B-spline reads indices 258 and 259, so it must stay.
        def read(x, y, w, h):
            u = np.arange(w)+x-WARP_PAD
            v = np.arange(h)[:, None]+y-WARP_PAD
            return np.where((u >= 256) & (v >= 100) & (v < 150), 10., np.nan).astype(np.float32)

        with tempfile.TemporaryDirectory() as folder:
            base, out = (Path(folder)/p for p in ("base", "out"))
            base.write_bytes(archive([(0, payload(None, 1 << 63))], 0, 0))
            bbox = (-179, -84, 179, 84)
            with mock_patch("masked.window_reader", return_value=nullcontext(read)), \
                    mock_patch("masked.grid", return_value=np.zeros((260, 260))), \
                    mock_patch("masked.encoded_tiles", flat_tiles):
                build(base, [], out, bbox, 1, 1, 1, None, sparse=True)
            with out.open("rb") as f:
                index, _, _ = Directory(f).select(bbox, 0, 1, allow_sparse=True)
                self.assertIn(tile_id(1, 0, 0), index)
                self.assertIn(tile_id(1, 1, 0), index)
                self.assertNotIn(tile_id(1, 0, 1), index)
                self.assertNotIn(tile_id(1, 1, 1), index)
