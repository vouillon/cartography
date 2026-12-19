#!/usr/bin/env python3
"""Reduce coarse zooms (e.g. z0..z9) from an existing DEMPACK2's base zoom."""

import argparse
from contextlib import ExitStack
import hashlib
import os
from pathlib import Path
import struct
import subprocess
import tempfile

import numpy as np

from build import (PROFILES, common_edges, encoded_tiles, plan_steps, reduce_axis,
                   vertical_step)
from dempack import tile_id, write_archive
from extract import Directory, read


def _flat_value(ref):
    return struct.unpack("<f", struct.pack("<I", ref & 0xffffffff))[0]


class Decoder:
    """Persistent `dem --decode-stream` worker for fast bulk D1 decoding."""

    def __init__(self, encoder):
        self.proc = subprocess.Popen(
            [encoder, "--decode-stream"], stdin=subprocess.PIPE, stdout=subprocess.PIPE)

    def __enter__(self):
        return self

    def __exit__(self, *exc):
        return self.proc.__exit__(*exc)

    def decode(self, blob):
        self.proc.stdin.write(struct.pack("<I", len(blob)))
        self.proc.stdin.write(blob)
        self.proc.stdin.flush()
        raw = self.proc.stdout.read(260 * 260 * 4)
        if len(raw) != 260 * 260 * 4:
            raise RuntimeError("truncated output from dem --decode-stream")
        return np.frombuffer(raw, "<f4").reshape(260, 260)


def load_zoom_index(f, directory, z):
    """Map (x, y) -> inline float or (offset, size, digest) for all tiles at zoom z."""
    from dempack import tile_id as _  # noqa: F401
    start_id = (4**z - 1) // 3
    stop_id = (4**(z + 1) - 1) // 3
    by_id = {}
    for first, stop, run_offset, run_count, page_key in struct.iter_unpack("<IIII16s", directory.prefix):
        if stop <= start_id or first >= stop_id:
            continue
        page = read(f, directory.leaves + run_offset * 36, run_count * 36)
        if hashlib.sha256(page).digest()[:16] != page_key:
            raise ValueError("DEM page checksum mismatch")
        for start, run, ref, _, digest in struct.iter_unpack("<IIQI16s", page):
            lo = max(start, start_id)
            hi = min(start + run, stop_id)
            if lo >= hi:
                continue
            entry = _flat_value(ref) if (ref >> 63) else (directory.data + (ref & ((1 << 44) - 1)), ref >> 44, digest)
            for tid in range(lo, hi):
                by_id[tid] = entry
    return by_id


def reduce_from_pack(source, out, lo, hi, encoder, *, step="rough", jobs=1, wrap=True):
    """Build zooms lo..hi by iteratively reducing zoom hi+1 from source DEMPACK2.

    Every tile at zoom z is produced by assembling the 2x2 children (plus a
    4-sample halo from adjacent children, wrapped horizontally across +-180 deg
    and clamped vertically at the poles when wrap=True) and applying the exact
    same 5-tap binomial filter as build.py.
    """
    if not 0 <= lo <= hi <= 14:
        raise ValueError("expected 0 <= min-zoom <= max-zoom <= 14")
    if out.exists() and out.samefile(source):
        raise ValueError("output must differ from the source pack")

    base_z = hi + 1
    with source.open("rb") as f, tempfile.TemporaryDirectory(dir=out.parent) as scratch:
        directory = Directory(f)
        if not directory.minimum <= base_z <= directory.maximum:
            raise ValueError(f"source pack must cover zoom z{base_z}")
        by_id = load_zoom_index(f, directory, base_z)
        n_base = 1 << base_z
        # Verify complete coverage at base_z.
        expected = n_base * n_base
        if len(by_id) != expected:
            raise ValueError(f"source pack has {len(by_id)} of {expected} tiles at z{base_z}")

        # Decode cache for base_z tiles (only active rows needed at once).
        with Decoder(encoder) as dec:
            def read_base(x, y):
                tid = tile_id(base_z, x, y)
                entry = by_id[tid]
                if isinstance(entry, float):
                    return entry  # scalar fast path for flat tiles
                pos, size, digest = entry
                blob = read(f, pos, size)
                if hashlib.sha256(blob).digest()[:16] != digest:
                    raise ValueError("DEM payload checksum mismatch")
                return dec.decode(blob)

            # Store unrounded reduced grids level-by-level in temporary files
            # so each parent level reduces from the exact unquantized child grids.
            level_grids = {}  # z -> (file, flat_map)

            def get_child(z, x, y):
                n = 1 << z
                if wrap:
                    x = x % n
                    y = max(0, min(y, n - 1))
                elif not (0 <= x < n and 0 <= y < n):
                    raise ValueError(f"missing child tile {z}/{x}/{y}")
                if z == base_z:
                    return read_base(x, y)
                grid_file, flat_map = level_grids[z]
                val = flat_map.get((x, y))
                if val is not None:
                    return val
                grid_file.seek((y * n + x) * 260 * 260 * 4)
                return np.frombuffer(grid_file.read(260 * 260 * 4), "<f4").reshape(260, 260)

            def reduce_tile(z, x, y):
                # Assemble 523 x 523 samples around child block (2x..2x+1, 2y..2y+1):
                # Parent sample i in -2..257 maps to child sample 2*i in -4..514,
                # and reduce_axis needs 2 extra child samples on each side: -6..516 (523 samples).
                cz = z + 1
                cn = 1 << cz
                # Check if all 3x3 or 4x4 incident child tiles are the same flat constant!
                cx0, cy0 = 2 * x, 2 * y
                xs = [(cx0 - 1, 0, 6, 252, 258), (cx0, 6, 262, 2, 258),
                      (cx0 + 1, 262, 518, 2, 258), (cx0 + 2, 518, 523, 2, 7)]
                ys = [(cy0 - 1, 0, 6, 252, 258), (cy0, 6, 262, 2, 258),
                      (cy0 + 1, 262, 518, 2, 258), (cy0 + 2, 518, 523, 2, 7)]

                # Fetch tiles (reusing within this tile assembly).
                tiles = {}
                flats = set()
                all_flat = True
                for cy, *_ in ys:
                    clamped_y = max(0, min(cy, cn - 1)) if wrap else cy
                    for cx, *_ in xs:
                        wrapped_x = cx % cn if wrap else cx
                        key = (wrapped_x, clamped_y)
                        if key not in tiles:
                            t = get_child(cz, wrapped_x, clamped_y)
                            tiles[key] = t
                            if isinstance(t, float):
                                flats.add(t)
                            else:
                                all_flat = False
                if all_flat and len(flats) == 1:
                    return next(iter(flats))

                buf = np.empty((523, 523), dtype=np.float32)
                for cy, d0, d1, s0, s1 in ys:
                    if wrap and cy < 0:
                        clamped_y, row_slice = 0, None
                    elif wrap and cy >= cn:
                        clamped_y, row_slice = cn - 1, None
                    else:
                        clamped_y, row_slice = cy, slice(s0, s1)
                    for cx, c0, c1, u0, u1 in xs:
                        t = tiles[(cx % cn if wrap else cx, clamped_y)]
                        if isinstance(t, float):
                            buf[d0:d1, c0:c1] = t
                        elif row_slice is None:
                            edge_row = t[2, u0:u1] if cy < 0 else t[258, u0:u1]
                            buf[d0:d1, c0:c1] = edge_row[None, :]
                        else:
                            buf[d0:d1, c0:c1] = t[row_slice, u0:u1]
                return reduce_axis(reduce_axis(buf).T).T

            with ExitStack() as stack:
                # Generate levels top-down from hi down to lo.
                all_steps = {}
                for z in range(hi, lo - 1, -1):
                    n = 1 << z
                    gf = stack.enter_context(tempfile.TemporaryFile(dir=scratch))
                    flat_map = {}
                    # Pre-size file only when non-flat tiles are written.
                    for y in range(n):
                        for x in range(n):
                            g = reduce_tile(z, x, y)
                            if isinstance(g, float):
                                flat_map[(x, y)] = g
                                if step in PROFILES:
                                    all_steps[(z, x, y)] = np.full((4, 4), 0.25)
                            else:
                                gf.seek((y * n + x) * 260 * 260 * 4)
                                gf.write(g.astype("<f4", copy=False).tobytes())
                                if step in PROFILES:
                                    all_steps[(z, x, y)] = plan_steps(g, step, z=z)
                    level_grids[z] = (gf, flat_map)

                def planned_records():
                    for z in range(lo, hi + 1):
                        n = 1 << z
                        gf, flat_map = level_grids[z]
                        for y in range(n):
                            for x in range(n):
                                xyz = (z, x, y)
                                val = flat_map.get((x, y))
                                if val is not None:
                                    g = np.full((260, 260), val, dtype=np.float32)
                                    if step in PROFILES:
                                        g = common_edges(g, xyz, all_steps, wrap=wrap)
                                    if np.all(g == val):
                                        yield xyz, val, None
                                    else:
                                        st = all_steps[xyz] if step in PROFILES else np.array([[step]])
                                        yield xyz, g, st
                                else:
                                    gf.seek((y * n + x) * 260 * 260 * 4)
                                    g = np.frombuffer(gf.read(260 * 260 * 4), "<f4").reshape(260, 260)
                                    if step in PROFILES:
                                        g = common_edges(g, xyz, all_steps, wrap=wrap)
                                        st = all_steps[xyz]
                                    else:
                                        st = np.array([[step]])
                                    yield xyz, g, st

                flat_blobs = []

                def non_flat():
                    for xyz, g, st in planned_records():
                        if st is None:
                            flat_blobs.append((tile_id(*xyz), struct.pack("<BB6xf8x", 0xd1, 0x41, g)))
                        else:
                            yield xyz, g, st

                def all_blobs():
                    for xyz, blob, _ in encoded_tiles(encoder, jobs, non_flat()):
                        yield tile_id(*xyz), blob
                    yield from flat_blobs

                tmp = Path(scratch) / out.name
                with tmp.open("wb") as target:
                    write_archive(target, all_blobs(), lo, hi, scratch=scratch)
                    size = target.tell()
                tmp.replace(out)
    return size


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path, help="input DEMPACK2 covering at least z(max-zoom+1)")
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--min-zoom", type=int, default=0)
    parser.add_argument("--max-zoom", type=int, default=9)
    parser.add_argument("--jobs", "-j", type=int, default=min(4, os.cpu_count() or 1))
    parser.add_argument("--step", default="rough",
                        type=lambda s: s if s in PROFILES else vertical_step(s))
    args = parser.parse_args()
    target = Path(os.environ.get("CARGO_TARGET_DIR", Path(__file__).parent / "target"))
    encoder = target / "release" / "dem"
    if not encoder.is_file():
        parser.error("first run cargo build --offline --release --manifest-path dem-rs/Cargo.toml")
    try:
        size = reduce_from_pack(args.source, args.out, args.min_zoom, args.max_zoom,
                                encoder, step=args.step, jobs=args.jobs)
    except (ValueError, OSError, RuntimeError) as exc:
        parser.error(str(exc))
    print(f"{args.out}: z{args.min_zoom}–{args.max_zoom}, {size:,} bytes")


if __name__ == "__main__":
    main()
