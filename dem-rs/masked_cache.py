"""Resumable first-detail patches and exact D1 reuse for masked terrain."""

from collections import Counter, defaultdict
from functools import lru_cache
import hashlib
import io
import json
import math
from pathlib import Path
import tempfile
from threading import Lock

import numpy as np
from osgeo import gdal, osr

import build
import dempack
import extract
import overlay


def digest(*values):
    return hashlib.sha256(json.dumps(values, separators=(",", ":")).encode()).digest()


def file_hash(path):
    with open(path, "rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


def dependencies(sources, first, hi, width, footprint):
    """Index source hashes by first-detail tile, retaining mosaic priority.

    Only local, aligned, north-up grids in known projections get spatial
    invalidation. Other layouts fall back to a complete source key.
    """
    west, north, east, south = footprint
    files = lru_cache(maxsize=None)(file_hash)
    grid = None
    local = True
    ordered = []
    cells = defaultdict(list)
    target = osr.SpatialReference()
    target.ImportFromEPSG(3857)
    pitch = build.WORLD/(1 << first)
    for path in sources:
        ds = gdal.Open(str(path))
        names = [str(Path(p).resolve()) for p in (ds.GetFileList() or [path])]
        token = digest(str(Path(path).resolve()), [(p, files(p)) for p in names])
        ordered.append(token)
        srs = ds.GetSpatialRef()
        x, dx, rx, y, ry, dy = ds.GetGeoTransform()
        if (ds.GetDriver().ShortName != "GTiff" or not srs or ds.RasterCount != 1
                or srs.GetAuthorityName(None) != "EPSG"
                or srs.GetAuthorityCode(None) not in ("3857", "2056", "4326")
                or rx or ry or dx <= 0 or dy >= 0):
            local = False
        if not local:
            continue
        if srs.GetAuthorityCode(None) == "4326" and (
                x-16*dx <= -180 or x+(ds.RasterXSize+16)*dx >= 180 or
                y-16*dy >= 85 or y+(ds.RasterYSize+16)*dy <= -85):
            local = False
            continue
        shape = (srs.ExportToWkt(), dx, dy, ds.GetRasterBand(1).DataType)
        if grid is None:
            grid = shape
            origin = x, y
            transform = osr.CoordinateTransformation(srs, target)
        offsets = ((x-origin[0])/dx, (y-origin[1])/dy)
        if grid != shape or any(abs(v-round(v)) > 1e-6 for v in offsets):
            local = False
            continue
        # Expand in source pixels for interpolation and again in destination
        # pixels for downsampling, pyramid margins and the distance halo.
        l, b, r, t = transform.TransformBounds(
            x-16*dx, y+(ds.RasterYSize+16)*dy, x+(ds.RasterXSize+16)*dx, y-16*dy, 41)
        if not (l < r and b < t and all(map(math.isfinite, (l, b, r, t)))):
            local = False
            continue
        margin = (width+4+16/(1 << (hi-first)))/256
        half = 1 << (first-1)
        for j in range(max(north, math.floor(half-t/pitch-margin)),
                       min(south, math.ceil(half-b/pitch+margin))):
            for i in range(max(west, math.floor(half+l/pitch-margin)),
                           min(east, math.ceil(half+r/pitch+margin))):
                cells[i, j].append(token)
    if not local:
        return hashlib.sha256(b"".join(ordered)).digest(), {}
    # A changed mosaic grid can move sample positions even far from the
    # changed file. Capture the geometry GDAL actually chose.
    vrt = build.mosaic(sources)
    geometry = digest(grid, vrt.GetGeoTransform(), vrt.RasterXSize, vrt.RasterYSize)
    return geometry, cells


def checksum(key, data):
    h = hashlib.sha256(key)
    h.update(data)
    return h.digest()


def read_checked(path, key):
    try:
        with path.open("rb") as f:
            if f.read(32) != key:
                return None
            expected = f.read(32)
            data = f.read()
    except FileNotFoundError:
        return None
    if checksum(key, data) == expected:
        return data
    return None


def save(path, key, data):
    # Replace one coordinate at a time. An interruption leaves either a
    # complete old record or a complete new one, never a partial payload.
    path.parent.mkdir(exist_ok=True, parents=True)
    with tempfile.TemporaryDirectory(dir=path.parent) as tmp:
        pending = Path(tmp)/path.name
        with pending.open("wb") as f:
            f.write(key)
            f.write(checksum(key, data))
            f.write(data)
        pending.replace(path)


class Cache:
    def __init__(self, folder, sources, first, hi, width, sparse, footprint, encoder, builder):
        self.folder = folder
        self.first = first
        self.footprint = footprint
        self.fields = {}
        self.stats = Counter()
        self.lock = Lock()
        geometry, self.cells = dependencies(sources, first, hi, width, footprint)
        code = [file_hash(p) for p in (builder, __file__, build.__file__, overlay.__file__,
                                       extract.__file__, dempack.__file__, encoder)]
        self.version = digest(code, gdal.VersionInfo(), np.__version__, osr.GetPROJVersionMajor(),
                              osr.GetPROJVersionMinor(), osr.GetPROJVersionMicro())
        self.settings = self.version + geometry + digest(first, hi, width, sparse)

    def path(self, kind, z, x, y):
        return self.folder/kind/str(z)/str(x)/str(y)

    def plan(self, x, y, base, compute):
        path = self.path("patch", self.first, x, y)
        h = hashlib.sha256(self.settings + digest(x, y))
        h.update(hashlib.sha256(base).digest())
        for token in self.cells.get((x, y), ()):
            h.update(token)
        key = h.digest()
        raw = read_checked(path, key)
        if raw is not None:
            with np.load(io.BytesIO(raw), allow_pickle=False) as patch:
                records = list(zip(map(tuple, patch["xyz"].tolist()), patch["grids"], patch["steps"]))
                result = bool(patch["covered"]), patch["fields"], records
            self.stats["reused patches"] += 1
        else:
            result = compute()
            covered, fields, records = result
            data = io.BytesIO()
            np.savez(data, covered=covered, fields=fields,
                     xyz=[r[0] for r in records], grids=[r[1] for r in records],
                     steps=[r[2] for r in records])
            save(path, key, data.getbuffer())
            self.stats["saved patches"] += 1
        self.fields[x, y] = hashlib.sha256(result[1].tobytes()).digest()
        print(f"{'Reused' if raw is not None else 'Saved'} patch {self.first}/{x}/{y}", flush=True)
        return result

    def parent(self, z, x, y, levels, base, compute):
        # The four-sample overlap and all reduction taps reach less than
        # one extra first-detail tile on each side, even at scale eight.
        scale = 1 << (self.first-z)
        path = self.path("parent", z, x, y)
        h = hashlib.sha256(self.settings + digest(z, x, y, levels, self.footprint))
        h.update(hashlib.sha256(base).digest())
        for j in range(y*scale-1, (y+1)*scale+1):
            for i in range(x*scale-1, (x+1)*scale+1):
                if (i, j) in self.fields:
                    h.update(self.fields[i, j])
        key = h.digest()
        raw = read_checked(path, key)
        if raw is not None:
            self.stats["reused parents"] += 1
            return np.frombuffer(raw, "<f4").reshape(260, 260) if raw else None
        a = compute(z, x, y)
        save(path, key, b"" if a is None else a.astype("<f4", copy=False).tobytes())
        self.stats["saved parents"] += 1
        return a

    def encode(self, xyz, data, steps, encode):
        # Fingerprint actual encoder inputs after parent reduction and edge
        # rounding. A changed plan can affect the neighbouring patch too.
        h = hashlib.sha256(self.version + digest(xyz, build.parameters(steps)))
        h.update(data)
        key = h.digest()
        path = self.path("tile", *xyz)
        blob = read_checked(path, key)
        if blob is not None:
            with self.lock:
                self.stats["reused tiles"] += 1
            return xyz, blob, steps
        result = encode(xyz, data, steps)
        save(path, key, result[1])
        with self.lock:
            self.stats["saved tiles"] += 1
        return result
