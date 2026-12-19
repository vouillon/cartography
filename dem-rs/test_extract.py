"""Standard-library checks for offline DEMPACK2 extraction."""

import io
from pathlib import Path
import struct
import tempfile
import unittest
from unittest.mock import patch

from dempack import archive, write_directory
from extract import Directory, extract, sizes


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

    def test_sizes_match_each_zoom_cutoff(self):
        # A run crosses the z0/z1 boundary, then recurs after a flat tile.
        records = list(enumerate([A, A, FLAT, B, A] + [A, FLAT]*8))
        with patch("dempack.PAGE", 3):
            self.source.write_bytes(archive(records, 0, 2))
            rows = list(sizes(self.source, WORLD))
            self.assertEqual([row[:4] for row in rows], [(0, 0, 1, 1), (0, 1, 5, 2), (0, 2, 21, 2)])
            for lo, hi, count, _, directory, terrain in rows:
                self.assertEqual(extract(self.source, self.target, WORLD, lo, hi),
                                 (count, directory+terrain))
                pack = self.target.read_bytes()
                self.assertEqual(pack[:8], b"DEMPACK2")
                self.assertEqual(struct.unpack_from("<QQ", pack, 32), (directory, terrain))

    def test_sizes_use_only_directory(self):
        pack = archive([(0, A), (1, FLAT), (2, B), (3, B), (4, FLAT)], 0, 1)
        # Two nonadjacent flat tiles need separate entries and no payload bytes.
        self.source.write_bytes(pack)
        self.assertEqual(list(sizes(self.source, NORTH, lo=1)), [(1, 1, 2, 0, 64+32+2*36, 0)])
        self.assertFalse(self.target.exists())
        # A damaged selected payload is detected on extraction only.
        self.source.write_bytes(pack[:-1] + b"x")
        self.assertEqual(list(sizes(self.source, WORLD, lo=1)),
                         [(1, 1, 4, 1, 64+32+3*36, len(B))])
        with self.assertRaisesRegex(ValueError, "payload checksum"):
            extract(self.source, self.target, WORLD, lo=1)

    def test_first_reference_outside_crop(self):
        records = [(0, A), (1, B), (2, FLAT), (3, B), (4, A)]
        self.source.write_bytes(archive(records, 0, 1))
        extract(self.source, self.target, NORTH, lo=1)
        self.assertEqual(self.target.read_bytes(), archive([records[1], records[4]], 1, 1))
        extract(self.source, self.target, WORLD, hi=0)
        self.assertEqual(self.target.read_bytes(), archive(records[:1], 0, 0))

    def test_selective_page_reads(self):
        records = [(0, A), (1, B), (2, FLAT), (3, B), (4, A)]
        with patch("dempack.PAGE", 2):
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

    def test_planet_scale_tile_count_with_rle_oceans(self):
        # Whole Earth z0..z12 has 22,369,621 tiles (> old 16.78M cap).
        # With RLE ocean runs it fits cleanly in a single DEMPACK2 page.
        total = (4**13 - 1) // 3
        buf = io.BytesIO()
        write_directory(buf, 0, 12, total, [[0, total, 1 << 63, None]], b"", 0)
        self.source.write_bytes(buf.getvalue())
        with self.source.open("rb") as f:
            d = Directory(f)
            self.assertEqual(d.count, total)
            self.assertEqual(d.pages, 1)
            self.assertEqual(d.runs, 1)
            index, lo, hi = d.select((0, 0, 1, 1), 12, 12)
            self.assertEqual((lo, hi), (12, 12))
            self.assertTrue(all(v == (1 << 63) for v in index.values()))

    def test_sparse_footprint_and_extraction(self):
        for page_size in (1, 1024):
            with self.subTest(page_size=page_size), patch("dempack.PAGE", page_size):
                records = [(0, A), (1, B), (3, FLAT)]
                self.source.write_bytes(archive(records, 0, 1, footprint=(0, 0, 2, 2)))
                with self.source.open("rb") as f:
                    directory = Directory(f)
                    self.assertEqual(directory.footprint, (0, 0, 2, 2))
                    with self.assertRaises(ValueError):
                        directory.select(WORLD, 0, 1)  # base grids must be complete
                self.assertEqual(list(sizes(self.source, WORLD))[-1][2], 3)
                extract(self.source, self.target, WORLD)
                self.assertEqual(self.target.read_bytes(), self.source.read_bytes())
                extract(self.source, self.target, NORTH, lo=1)
                self.assertEqual(self.target.read_bytes(),
                                 archive([(1, B)], 1, 1, footprint=(0, 0, 2, 1)))
                extract(self.source, self.target, WORLD, hi=0)
                expected = archive([(0, A)], 0, 0, footprint=(0, 0, 1, 1))
                self.assertEqual(self.target.read_bytes(), expected)
                with self.assertRaisesRegex(ValueError, "no tiles"):
                    extract(self.source, self.target, (1, 1, 40, 45), lo=1)
                self.assertEqual(self.target.read_bytes(), expected)

    def test_invalid_sparse_footprint(self):
        for rect in [(0, 0, 3, 2), (1, 0, 1, 2), (0, 2, 2, 1)]:
            data = bytearray(archive([(1, A)], 1, 1))
            struct.pack_into("<4H", data, 56, *rect)
            self.source.write_bytes(data)
            with self.assertRaisesRegex(ValueError, "footprint"):
                extract(self.source, self.target, WORLD)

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
        for pos in (0, 13, 16, 20, 24, 64, 96, 108, -1):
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
