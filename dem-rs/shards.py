"""Optional, local DEM build checkpoints. Only the merged pack goes to the viewer."""

import hashlib
import json
from pathlib import Path
import struct
import tempfile

import numpy as np
from osgeo import gdal


def build_key(args, encoder, builder):
    """Include input order, GDAL sidecars, planner and codec, independent of job count."""
    digest = hashlib.sha256()
    settings = [args.step, args.hybrid_policy, gdal.VersionInfo(), np.__version__,
                list(map(str, args.sources))]
    digest.update(json.dumps(settings).encode())
    paths = [builder, Path(__file__), encoder]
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
    """Cut on coarsest tile boundaries, up to 16 x 16 finest tiles per shard."""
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


def read_shard(path):
    data = path.read_bytes()
    digest = hashlib.sha256(path.name.encode())
    digest.update(memoryview(data)[:-32])
    if len(data) < 32 or digest.digest() != data[-32:]:
        return None
    records = []
    pos = 0
    while pos < len(data)-32:
        key, size, n = RECORD.unpack_from(data, pos)
        pos += RECORD.size
        steps = np.frombuffer(data, "<f4", n, pos)
        pos += 4*n
        records.append((key, data[pos:pos+size], steps))
        pos += size
    return records


def resume(directory, key, bounds, encode):
    directory.mkdir(parents=True, exist_ok=True)
    for part in partitions(bounds):
        name = hashlib.sha256(key + json.dumps(part).encode()).hexdigest()
        path = directory / (name + ".shard")
        records = read_shard(path) if path.exists() else None
        if records is None:
            records = list(encode(part))
            write_shard(path, records)
            action = "Saved"
        else:
            action = "Reused"
        print(f"{action} shard {part[min(part)]} ({len(records)} tiles)", flush=True)
        yield from records
