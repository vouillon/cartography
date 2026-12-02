#!/usr/bin/env python3
"""Independent check of the viewer's geometry against the feature tables.

Reads the geometry tables of a database with `osmq show` (not the map pack), projects
them with its own Web Mercator code for a given view, rasterises the buildings
(scanline, even-odd) and the coastlines, and compares with a screenshot of the viewer at
the same view (taken with hud=0):

- buildings: precision (the share of the screenshot's building-coloured pixels inside the
  reference mask; roads drawn over buildings lower the recall, not the precision), also
  with the reference moved by whole pixels (-2..2) and by half pixels, which must peak at
  no move, and against the mirrored reference: a mirrored, offset or mis-scaled map
  fails;
- coastlines: the share of coastline-coloured pixels of the screenshot within 2 pixels
  of the reference polyline;
- optionally, `project(lon, lat)` values reported by the page against this projection.

  reference.py OSMQ DB PNG LON LAT ZOOM [PROJECTED.json]

Standard library only. Prints one JSON document.
"""

import json
import math
import re
import struct
import subprocess
import sys
import zlib

R = 6378137.0
BUILDING = [(217, 208, 201), (185, 169, 156)]  # fill, outline (Style)
COAST = (74, 127, 174)


def merc(lon, lat):
    return (R * math.radians(lon), R * math.log(math.tan(math.pi / 4 + math.radians(lat) / 2)))


def read_png(path):
    data = open(path, 'rb').read()
    assert data[:8] == b'\x89PNG\r\n\x1a\n'
    pos, idat, w = 8, b'', None
    while pos < len(data):
        n, typ = struct.unpack('>I4s', data[pos:pos + 8])
        body = data[pos + 8:pos + 8 + n]
        if typ == b'IHDR':
            w, h, depth, ctype, _, _, interlace = struct.unpack('>IIBBBBB', body)
            assert depth == 8 and interlace == 0 and ctype in (2, 6), (depth, ctype, interlace)
            bpp = 3 if ctype == 2 else 4
        elif typ == b'IDAT':
            idat += body
        pos += 12 + n
    raw = zlib.decompress(idat)
    stride = w * bpp
    out = bytearray(h * stride)
    prev = bytearray(stride)
    i = 0
    for y in range(h):
        f = raw[i]
        line = bytearray(raw[i + 1:i + 1 + stride])
        i += 1 + stride
        for x in range(stride):
            a = line[x - bpp] if x >= bpp else 0
            b = prev[x]
            c = prev[x - bpp] if x >= bpp else 0
            if f == 1:
                line[x] = (line[x] + a) & 255
            elif f == 2:
                line[x] = (line[x] + b) & 255
            elif f == 3:
                line[x] = (line[x] + (a + b) // 2) & 255
            elif f == 4:
                p = a + b - c
                pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
                pr = a if pa <= pb and pa <= pc else (b if pb <= pc else c)
                line[x] = (line[x] + pr) & 255
        out[y * stride:(y + 1) * stride] = line
        prev = line
    return w, h, bpp, out


def show(osmq, db, table, columns):
    out = subprocess.run([osmq, 'show', db, table, '--limit', '10000000', '--columns', ','.join(columns)],
                         check=True, capture_output=True, text=True).stdout
    rows = []
    for line in out.splitlines()[2:]:
        if line.startswith('...'):
            continue
        rows.append([parse(f.strip()) for f in split_fields(line)])
    return rows


def split_fields(line):
    # Fields are separated by ' | ' outside string literals.
    fields, cur, in_str, i = [], '', False, 0
    while i < len(line):
        ch = line[i]
        if ch == '"' and (i == 0 or line[i - 1] != '\\'):
            in_str = not in_str
        if not in_str and line.startswith(' | ', i):
            fields.append(cur)
            cur, i = '', i + 3
            continue
        cur += ch
        i += 1
    fields.append(cur)
    return fields


def parse(s):
    if s.startswith('['):
        inner = s[1:-1].strip()
        if not inner:
            return []
        if inner.startswith('"'):
            return [m for m in re.findall(r'"((?:[^"\\]|\\.)*)"', inner)]
        return [int(x) for x in inner.split(';')]
    return s


def main():
    osmq, db, png, lon0, lat0, zoom = sys.argv[1:7]
    lon0, lat0, zoom = float(lon0), float(lat0), float(zoom)
    w, h, bpp, px = read_png(png)
    s = 256 * 2 ** zoom / (2 * math.pi * R)
    cx, cy = merc(lon0, lat0)

    def project(lon7, lat7, ox=0.0, oy=0.0):
        x, y = merc(lon7 * 1e-7, lat7 * 1e-7)
        return (w / 2 + (x - cx) * s + ox, h / 2 - (y - cy) * s + oy)

    rows = show(osmq, db, 'geometry/polygons', ['tag_keys', 'tag_values', 'lons', 'lats', 'rings'])
    buildings = [(lons, lats, rings) for keys, values, lons, lats, rings in rows
                 if dict(zip(keys, values)).get('building', 'no') != 'no']

    # Reference building mask, the projection moved by (ox, oy) pixels.
    def rasterise(ox, oy):
        ref = bytearray(w * h)
        count = 0
        for lons, lats, rings in buildings:
            pts = [project(a, b, ox, oy) for a, b in zip(lons, lats)]
            xs = [p[0] for p in pts]
            ys = [p[1] for p in pts]
            if max(xs) < 0 or min(xs) >= w or max(ys) < 0 or min(ys) >= h:
                continue
            count += 1
            edges = []
            for k in range(len(rings) - 1):
                a, b = rings[k], rings[k + 1]
                for i in range(a, b):
                    j = a if i == b - 1 else i + 1
                    edges.append((pts[i], pts[j]))
            for y in range(max(0, int(min(ys))), min(h, int(max(ys)) + 1)):
                yc = y + 0.5
                cross = []
                for (x1, y1), (x2, y2) in edges:
                    if (y1 <= yc) != (y2 <= yc):
                        cross.append(x1 + (yc - y1) * (x2 - x1) / (y2 - y1))
                cross.sort()
                for k in range(0, len(cross) - 1, 2):
                    lo = max(0, math.ceil(cross[k] - 0.5))
                    hi = min(w, math.ceil(cross[k + 1] - 0.5))
                    if hi > lo:
                        ref[y * w + lo:y * w + hi] = b'\x01' * (hi - lo)
        return ref, count

    def near(i, cols, tol):
        r, g, b = px[i * bpp], px[i * bpp + 1], px[i * bpp + 2]
        return any(abs(r - c[0]) + abs(g - c[1]) + abs(b - c[2]) <= tol for c in cols)

    # The screenshot's building pixels, a 4-pixel border excluded.
    shot = bytearray(1 if near(i, BUILDING, 10) and 4 <= i % w < w - 4 and 4 <= i // w < h - 4 else 0
                     for i in range(w * h))
    S = int.from_bytes(shot, 'big')
    n_shot = S.bit_count()

    def scores(ref, dx=0, dy=0):
        # Precision: the share of the screenshot's building pixels inside the reference
        # moved by (dx, dy) whole pixels; roads drawn over buildings cannot bias it.
        Rm = int.from_bytes(ref, 'big')
        k = dx + dy * w
        Rm = Rm >> (8 * k) if k >= 0 else (Rm << (-8 * k)) & ((1 << (8 * w * h)) - 1)
        inter = (S & Rm).bit_count()
        return inter / max(1, n_shot), inter / max(1, Rm.bit_count())

    ref, nb = rasterise(0, 0)
    precision, recall = scores(ref)
    result = {
        'buildings_in_view': nb,
        'screenshot_building_pixels': n_shot,
        'reference_building_pixels': sum(ref),
        'precision': precision,
        'recall': recall,
    }
    result['precision_by_shift'] = {f'{dx},{dy}': round(scores(ref, dx, dy)[0], 4)
                                    for dx in (-2, -1, 0, 1, 2) for dy in (-2, -1, 0, 1, 2) if dx == 0 or dy == 0}
    result['precision_by_subpixel_offset'] = {
        f'{ox},{oy}': round(scores(rasterise(ox, oy)[0])[0], 4)
        for ox, oy in ((0, 0), (-0.5, 0), (0.5, 0), (0, -0.5), (0, 0.5))}
    mirrored = bytearray(ref[(h - 1 - (i // w)) * w + (i % w)] for i in range(w * h))
    result['precision_if_mirrored'] = scores(mirrored)[0]

    # Coastline pixels of the screenshot near the reference coastline.
    coast = show(osmq, db, 'geometry/coastlines', ['lons', 'lats'])
    segs = []
    for lons, lats in coast:
        pts = [project(a, b) for a, b in zip(lons, lats)]
        segs += list(zip(pts, pts[1:]))
    cpx = [(i % w, i // w) for i in range(w * h) if near(i, [COAST], 40)]
    if segs and cpx:
        def dist(p, a, b):
            (x, y), (x1, y1), (x2, y2) = p, a, b
            dx, dy = x2 - x1, y2 - y1
            t = 0 if dx == dy == 0 else max(0, min(1, ((x - x1) * dx + (y - y1) * dy) / (dx * dx + dy * dy)))
            return math.hypot(x - x1 - t * dx, y - y1 - t * dy)
        sample = cpx[:: max(1, len(cpx) // 400)]
        within = sum(1 for (x, y) in sample if min(dist((x + 0.5, y + 0.5), a, b) for a, b in segs) <= 2.0)
        result['coastline_pixels_sampled'] = len(sample)
        result['coastline_within_2px'] = within / len(sample)

    if len(sys.argv) > 7:
        pts = json.load(open(sys.argv[7]))
        errs = []
        for (lon, lat), (x, y) in zip(pts['lonlat'], pts['projected']):
            rx, ry = project(lon * 1e7, lat * 1e7)
            errs.append(math.hypot(rx - x, ry - y))
        result['project_max_error_px'] = max(errs) if errs else None
    print(json.dumps(result, indent=1))


main()
