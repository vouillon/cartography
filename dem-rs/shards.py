"""Optional, local DEM build checkpoints. Only the merged pack goes to the viewer."""

import hashlib
import json
from pathlib import Path
import struct
import tempfile

import numpy as np
from osgeo import gdal, osr

import dempack


def build_key(args, encoder, builder):
    """Include input order, GDAL sidecars, planner and codec, independent of job count."""
    digest = hashlib.sha256()
    settings = [args.step, args.hybrid_policy, gdal.VersionInfo(), np.__version__,
                osr.GetPROJVersionMajor(), osr.GetPROJVersionMinor(), osr.GetPROJVersionMicro(),
                list(map(str, args.sources))]
    digest.update(json.dumps(settings).encode())
    paths = [builder, Path(__file__), Path(dempack.__file__), encoder]
    for source in args.sources:
        dataset = gdal.Open(str(source))
        paths.extend(Path(p) for p in (dataset.GetFileList() or [source]))
    for path in dict.fromkeys(paths):
        digest.update(str(path.resolve()).encode())
        with path.open("rb") as f:
            content = hashlib.sha256()
            for block in iter(lambda: f.read(1024*1024), b""):
                content.update(block)
            digest.update(content.digest())
    return digest.digest()


def partitions(bounds):
    """Aim for 16 x 16 finest tiles, keeping each coarsest tile intact."""
    lo, hi = min(bounds), max(bounds)
    size = max(1, 16 >> (hi-lo))
    west, north, east, south = bounds[lo]
    for y in range(north // size * size, south, size):
        for x in range(west // size * size, east, size):
            part = {}
            for z, (l, t, r, b) in bounds.items():
                scale = 1 << (z-lo)
                part[z] = (max(l, x*scale), max(t, y*scale),
                           min(r, (x+size)*scale), min(b, (y+size)*scale))
            yield part


# Hilbert ID, D1 length, number of step values (one or sixteen).
RECORD = struct.Struct("<IIB")


def write_shard(path, records):
    # Bind the checksum to the inputs and bounds via the content-derived name.
    digest = hashlib.sha256(path.name.encode())
    with tempfile.TemporaryDirectory(dir=path.parent) as scratch:
        tmp = Path(scratch) / path.name
        with tmp.open("wb") as f:
            for key, blob, steps in records:
                header = RECORD.pack(key, len(blob), steps.size)
                for data in (header, steps.astype("<f4", copy=False).tobytes(), blob):
                    f.write(data)
                    digest.update(data)
            f.write(digest.digest())
        tmp.replace(path)


def valid_shard(path):
    """Validate before sending any records to the archive writer."""
    digest = hashlib.sha256(path.name.encode())
    with path.open("rb") as f:
        remaining = path.stat().st_size - digest.digest_size
        if remaining <= 0:
            return False
        while remaining:
            block = f.read(min(remaining, 1024*1024))
            if not block:
                return False
            digest.update(block)
            remaining -= len(block)
        return digest.digest() == f.read(digest.digest_size)


def read_shard(path):
    with path.open("rb") as f:
        end = path.stat().st_size - hashlib.sha256().digest_size
        while f.tell() < end:
            key, size, n = RECORD.unpack(f.read(RECORD.size))
            if n not in (1, 16) or not 20 <= size < 1 << 19 or f.tell()+4*n+size > end:
                raise ValueError(f"invalid shard record in {path}")
            steps = np.frombuffer(f.read(4*n), "<f4", n)
            blob = f.read(size)
            if len(blob) != size:
                raise ValueError(f"truncated shard record in {path}")
            yield key, blob, steps


def resume(directory, key, bounds, encode):
    directory.mkdir(parents=True, exist_ok=True)
    for part in partitions(bounds):
        name = hashlib.sha256(key + json.dumps(part).encode()).hexdigest()
        path = directory / (name + ".shard")
        if not path.exists() or not valid_shard(path):
            write_shard(path, encode(part))
            action = "Saved"
        else:
            action = "Reused"
        count = sum((r-l)*(b-t) for l, t, r, b in part.values())
        print(f"{action} shard {part[min(part)]} ({count} tiles)", flush=True)
        yield from read_shard(path)
