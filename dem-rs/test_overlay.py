"""Small synthetic checks for archive-matched terrain overrides."""
import io
from pathlib import Path
import tempfile
import unittest

import numpy as np

from dempack import archive
from overlay import extend, payload, reduced, weights


def plane(x, y):
    j, i = np.indices((260, 260), dtype=np.float32)
    return 256*x+i-2 + 2*(256*y+j-2)


class Overlay(unittest.TestCase):
    def test_adjacent_parents_and_partial_footprint(self):
        for scale in (2, 4, 8):
            # Two parents in each direction. Leave half the northwest
            # parent uncovered on each axis, across a four-way corner.
            footprint = (scale//2, scale//2, 2*scale, 2*scale)

            def override(x, y):
                h = reduced(plane, footprint, x, y, scale)
                w = weights(footprint, x, y, scale)
                self.assertEqual(h.shape, (260, 260))
                np.testing.assert_array_equal(h[w>0], (plane(x, y)*scale)[w>0])
                return h*w

            nw, ne, sw = override(0, 0), override(1, 0), override(0, 1)
            np.testing.assert_array_equal(nw[:, -4:], ne[:, :4])
            np.testing.assert_array_equal(nw[-4:], sw[:4])
            self.assertTrue(np.all(nw[:131] == 0) and np.all(nw[:, :131] == 0))
            self.assertTrue(np.all(ne[:, -4:] == 0) and np.all(sw[-4:] == 0))
            self.assertGreater(nw[-1, -1], 0)

    def test_flat_and_corrupt_payloads(self):
        # Float32 bit pattern of 1 m, encoded inline.
        blob = payload(io.BytesIO(), (1 << 63) | 0x3f800000)
        self.assertEqual(len(blob), 20)
        self.assertEqual(blob[1], 0x41)
        with self.assertRaisesRegex(ValueError, "checksum"):
            payload(io.BytesIO(blob), (0, len(blob), bytes(16)))

    def test_invalid_inputs_leave_output_untouched(self):
        with tempfile.TemporaryDirectory() as folder:
            base, detail, out = (Path(folder)/p for p in ("base", "detail", "out"))
            blob = payload(io.BytesIO(), 1 << 63)
            base.write_bytes(archive([(0, blob)], 0, 0))
            detail.write_bytes(archive([(1, blob)], 1, 2))
            out.write_bytes(b"keep")
            with self.assertRaisesRegex(ValueError, "same rectangle"):
                extend(base, detail, out, (-150, 45, -140, 50), 1, None)
            with self.assertRaisesRegex(ValueError, "differ"):
                extend(base, detail, base, (-180, -85, 180, 85), 1, None)
            with self.assertRaisesRegex(ValueError, "base must"):
                extend(base, detail, out, (-180, -85, 180, 85), 2, None)
            self.assertEqual(out.read_bytes(), b"keep")
