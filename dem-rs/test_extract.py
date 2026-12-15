"""Standard-library checks for offline DEMPACK1 extraction."""

from pathlib import Path
import struct
import tempfile
import unittest
from unittest.mock import patch

from dempack import archive
from extract import extract


WORLD = (-180, -85, 180, 85)
NORTH = (-180, 0, 180, 85)
A = bytes([0xd1, 0x40]) + bytes(18)
B = bytes([0xd1, 0x44]) + bytes(22)
FLAT = struct.pack("<BB6xf8x", 0xd1, 0x41, -10.5)


class Extraction(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.source = Path(tmp.name) / "region.dempack"
        self.target = Path(tmp.name) / "subset.dempack"

    def test_partial_runs_and_zoom_subset(self):
        # z1 in Hilbert order is NW, SW, SE, NE. Select NW and NE
        # from a run spanning both hemispheres and a zoom boundary.
        for blob in (A, FLAT):
            self.source.write_bytes(archive([(i, blob) for i in range(5)], 0, 1))
            expected = archive([(1, blob), (4, blob)], 1, 1)
            result = extract(self.source, self.target, NORTH, lo=1)
            self.assertEqual(result, (2, len(expected)))
            self.assertEqual(self.target.read_bytes(), expected)

    def test_first_reference_outside_crop(self):
        records = [(0, A), (1, B), (2, FLAT), (3, B), (4, A)]
        self.source.write_bytes(archive(records, 0, 1))
        extract(self.source, self.target, NORTH, lo=1)
        self.assertEqual(self.target.read_bytes(), archive([records[1], records[4]], 1, 1))
        extract(self.source, self.target, WORLD, hi=0)
        self.assertEqual(self.target.read_bytes(), archive(records[:1], 0, 0))

    def test_selective_page_reads(self):
        records = [(0, A), (1, B), (2, FLAT), (3, B), (4, A)]
        with patch("dempack.RESIDENT_LIMIT", 3), patch("dempack.PAGE", 2):
            pack = bytearray(archive(records, 0, 1))
            self.source.write_bytes(pack)
            extract(self.source, self.target, WORLD)
            self.assertEqual(self.target.read_bytes(), pack)
        # Corrupt only the middle page. Neither selected tile needs it.
        leaves, = struct.unpack_from("<Q", pack, 24)
        pack[leaves+2*36] ^= 1
        self.source.write_bytes(pack)
        extract(self.source, self.target, NORTH, lo=1)
        expected = archive([records[1], records[4]], 1, 1)
        self.assertEqual(self.target.read_bytes(), expected)
        with self.assertRaisesRegex(ValueError, "page checksum"):
            extract(self.source, self.target, WORLD)
        self.assertEqual(self.target.read_bytes(), expected)

    def test_incomplete_coverage_and_invalid_requests(self):
        pack = archive([(1, A), (2, B), (3, FLAT)], 1, 1)
        self.source.write_bytes(pack)
        for bbox, lo, hi in [(NORTH, 1, 1), (WORLD, 1, 1), (NORTH, 0, 1),
                             (NORTH, 1, 2), ((0, 0, 0, 0), 1, 1)]:
            with self.assertRaises(ValueError):
                extract(self.source, self.target, bbox, lo, hi)
        self.assertFalse(self.target.exists())
        with self.assertRaisesRegex(ValueError, "differ"):
            extract(self.source, self.source, (-180, 0, 0, 85))
        self.assertEqual(self.source.read_bytes(), pack)

    def test_corruption_preserves_output(self):
        self.target.write_bytes(b"previous")
        pack = archive([(i, A if i < 4 else B) for i in range(1, 5)], 1, 1)
        for pos in (0, 13, 24, 64, 84, 88, -1):
            with self.subTest(pos=pos):
                broken = bytearray(pack)
                broken[pos] ^= 1
                self.source.write_bytes(broken)
                with self.assertRaises(ValueError):
                    extract(self.source, self.target, WORLD)
                self.assertEqual(self.target.read_bytes(), b"previous")
        self.source.write_bytes(pack[:-1])
        with self.assertRaises(ValueError):
            extract(self.source, self.target, WORLD)
        self.assertEqual(set(self.target.parent.iterdir()), {self.source, self.target})


if __name__ == "__main__":
    unittest.main()
