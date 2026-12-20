"""Tests for dem-rs/mapterhorn.py: PMTiles v3 reader, half-pixel shift, and sparse DEMPACK2 build."""

import gzip
import io
import os
from pathlib import Path
import struct
import tempfile
import unittest

import numpy as np
from PIL import Image

from dempack import tile_id
from extract import Directory
import mapterhorn
from overlay import grid as decode_grid, payload
from r2 import validate_pack

ENCODER = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent / "target")) / "release" / "dem"


def _encode_varint(val):
    out = bytearray()
    while True:
        b = val & 0x7F
        val >>= 7
        if val:
            out.append(b | 0x80)
        else:
            out.append(b)
            break
    return bytes(out)


def _encode_directory(entries):
    """Encode [(tile_id, offset, length, run)] into a PMTiles v3 directory."""
    entries = sorted(entries, key=lambda e: e[0])
    out = bytearray(_encode_varint(len(entries)))
    prev_id = 0
    for tid, _, _, _ in entries:
        out.extend(_encode_varint(tid - prev_id))
        prev_id = tid
    for _, _, _, run in entries:
        out.extend(_encode_varint(run))
    for _, _, length, _ in entries:
        out.extend(_encode_varint(length))
    prev_off = prev_len = 0
    for i, (_, off, length, _) in enumerate(entries):
        if i > 0 and off == prev_off + prev_len:
            out.extend(_encode_varint(0))
        else:
            out.extend(_encode_varint(off + 1))
        prev_off, prev_len = off, length
    return bytes(out)


def _encode_terrarium_webp(heights):
    """Encode float32 metres (512x512) into lossless Terrarium RGB WebP."""
    v = np.round((heights + 32768.0) * 256.0).astype(np.int64)
    v = np.clip(v, 0, (1 << 24) - 1)
    rgb = np.empty(heights.shape + (3,), dtype=np.uint8)
    rgb[..., 0] = (v >> 16) & 0xFF
    rgb[..., 1] = (v >> 8) & 0xFF
    rgb[..., 2] = v & 0xFF
    buf = io.BytesIO()
    Image.fromarray(rgb, mode="RGB").save(buf, format="WEBP", lossless=True)
    return buf.getvalue()


def _write_pmtiles(path, tile_blobs, min_z, max_z):
    """Write a minimal valid PMTiles v3 archive with gzipped root directory."""
    ordered = sorted(tile_blobs.items())
    data = bytearray()
    entries = []
    for tid, raw in ordered:
        off = len(data)
        data.extend(raw)
        entries.append((tid, off, len(raw), 1))
    root = gzip.compress(_encode_directory(entries))
    meta = gzip.compress(b"{}")
    root_off = 127
    meta_off = root_off + len(root)
    leaf_off = meta_off + len(meta)
    data_off = leaf_off
    hdr = bytearray(127)
    hdr[0:8] = b"PMTiles\x03"
    hdr[8:96] = struct.pack(
        "<11Q",
        root_off, len(root),
        meta_off, len(meta),
        leaf_off, 0,
        data_off, len(data),
        len(entries), len(entries), len(entries),
    )
    # clustered=1, int_comp=2 (gzip), tile_comp=1 (none), tile_type=4 (webp)
    hdr[96:102] = struct.pack("<6B", 1, 2, 1, 4, min_z, max_z)
    Path(path).write_bytes(bytes(hdr) + root + meta + bytes(data))


class MapterhornTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.dir = Path(self.tmp.name)

    def test_terrarium_roundtrip_and_clamped_vertex_shift(self):
        # Exact roundtrip to 1/256 m precision.
        yy, xx = np.indices((512, 512), dtype=np.float32)
        h = (100.0 + 0.5 * xx - 0.25 * yy).astype(np.float32)
        raw = _encode_terrarium_webp(h)
        dec = mapterhorn.decode_terrarium_webp(raw)
        np.testing.assert_allclose(dec, h, atol=1.0 / 256.0)

        # Linear ramp shifted by (-0.5, -0.5) must be exact.
        p = (10.0 + 2.0 * xx[:20, :20] + 4.0 * yy[:20, :20]).astype(np.float32)
        shifted = mapterhorn.shift_to_vertices(p)
        expected = 10.0 + 2.0 * (xx[1:18, 1:18] + 0.5) + 4.0 * (yy[1:18, 1:18] + 0.5)
        np.testing.assert_allclose(shifted, expected, atol=1e-5)

        # Sharp coastal cliff (0 m water next to 1000 m cliff) must never ring below 0 m.
        cliff = np.zeros((20, 20), dtype=np.float32)
        cliff[:, 10:] = 1000.0
        shifted_cliff = mapterhorn.shift_to_vertices(cliff)
        self.assertGreaterEqual(float(shifted_cliff.min()), 0.0)
        self.assertLessEqual(float(shifted_cliff.max()), 1000.0)

    def test_pmtiles_reader_and_sparse_dempack_build(self):
        # Build a local synthetic planet.pmtiles at z2 (512x512 -> DEMPACK2 z3):
        # West half is flat 0 m ocean, NE quadrant has a steep cliff, SE quadrant is a gentle ramp.
        blobs = {}
        n2 = 4
        for y in range(n2):
            for x in range(n2):
                yy, xx = np.indices((512, 512), dtype=np.float32)
                if x < 2:
                    h = np.zeros((512, 512), dtype=np.float32)
                elif y < 2:
                    # High-frequency sharp mountain ridge so z3 differs strongly from z2!
                    h = 500.0 + 400.0 * np.sin(xx * np.pi / 4.0) * np.cos(yy * np.pi / 4.0)
                else:
                    # Smooth linear plane so z2 bilinear upsampling matches z3 exactly (pruned!).
                    gx = x * 512.0 + xx
                    gy = y * 512.0 + yy
                    h = 100.0 + 0.05 * gx + 0.05 * gy
                blobs[tile_id(2, x, y)] = _encode_terrarium_webp(h)

        pm_path = self.dir / "planet.pmtiles"
        _write_pmtiles(pm_path, blobs, 2, 2)

        # Verify PMTiles direct locate + coalesced fetch_many.
        arch = mapterhorn.PMTiles(pm_path)
        all_tids = list(blobs.keys())
        fetched = arch.fetch_many(all_tids)
        self.assertEqual(set(fetched.keys()), set(all_tids))
        self.assertIsNone(arch.locate(tile_id(5, 0, 0)))

        # Build dense z1..z3 and sparse z1..z3 (pruning smooth z3 tiles) over eastern hemisphere.
        src = mapterhorn.MapterhornSource(self.dir, cache_dir=self.dir / "cache")
        dense_out = self.dir / "dense.dempack"
        sparse_out = self.dir / "sparse.dempack"
        bbox = (10.0, -60.0, 170.0, 60.0)

        dense_cnt, _, dense_pruned, _, _ = mapterhorn.build_from_mapterhorn(
            src, bbox, 1, 3, dense_out, ENCODER, jobs=2, log=None)
        sparse_cnt, _, sparse_pruned, _, _ = mapterhorn.build_from_mapterhorn(
            src, bbox, 1, 3, sparse_out, ENCODER, jobs=2,
            sparse_zoom=3, sparse_tol=1.0, log=None)

        self.assertEqual(dense_pruned, 0)
        self.assertGreater(sparse_pruned, 0)
        self.assertEqual(sparse_cnt + sparse_pruned, dense_cnt)

        # Both archives must pass full DEMPACK2 validation.
        dense_info = validate_pack(dense_out, full=True)
        sparse_info = validate_pack(sparse_out, full=True)
        self.assertEqual((dense_info["min_zoom"], dense_info["max_zoom"]), (1, 3))
        self.assertEqual((sparse_info["min_zoom"], sparse_info["max_zoom"]), (1, 3))

        # Mountainous NE z3 tiles must survive sparse pruning, while smooth SE z3 tiles are pruned.
        with sparse_out.open("rb") as f:
            d = Directory(f)
            ne_idx, _, _ = d.select((20.0, 20.0, 80.0, 50.0), 3, 3)
            self.assertGreater(len(ne_idx), 0)
            g = decode_grid(ENCODER, payload(f, next(iter(ne_idx.values()))))
            self.assertGreater(float(g.max() - g.min()), 200.0)
            with self.assertRaises(ValueError):
                d.select((20.0, -50.0, 80.0, -20.0), 3, 3)

        # Sharded sparse build must be byte-for-byte identical to monolithic sparse build.
        sharded_out = self.dir / "sharded.dempack"
        mapterhorn.build_sharded(
            src, bbox, 1, 3, sharded_out, self.dir / "shards", ENCODER,
            jobs=2, sparse_zoom=3, sparse_tol=1.0, shard_hi=4, log=None)
        self.assertEqual(sharded_out.read_bytes(), sparse_out.read_bytes())


if __name__ == "__main__":
    unittest.main()
