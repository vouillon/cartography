#!/usr/bin/env python3
"""Oracle side of the sea check (test-only).

Usage: sea_oracle.py PBF WORKDIR XMIN YMIN XMAX YMAX POINTS > classes

Builds the land of the rectangle (coordinates in 1e-7 degree) from the coastline of
PBF with GDAL only, and prints one letter per line of POINTS ("X Y" in 1e-7 degree):
L (land) or S (sea), then a last line "# ..." describing what was built.

- Coastline ways: ogr2ogr, layer lines (natural=coastline in other_tags), and layer
  multipolygons (closed coastline ways, natural=coastline): GDAL's own OSM reading and
  way assembly.
- Open ways are chained by their end coordinates, in their own direction (land on the
  left). Only the case of the Monaco extract is handled: exactly one open chain, both
  ends inside the rectangle. Each end is extended perpendicularly to a side of the
  rectangle: the nearest side whose segment does not cross the coastline (GEOS
  Crosses). The land ring is the chain, its two extensions, and the rectangle's border
  from the end's extension counter-clockwise back to the start's (land on the left).
- Closed coastline polygons inside the rectangle are islands: land.
- Classification: GEOS Contains on the union of the land ring and the islands.

The closing rule (extension to the nearest free side) is the same as in
Spatial_geom.Coastline, so this is not independent there; the reading, chaining,
polygon construction and point tests are.
"""
import json
import os
import subprocess
import sys

from osgeo import ogr

ogr.UseExceptions()


def ogr2ogr(pbf, work, layer, where):
    out = os.path.join(work, layer + ".geojson")
    if os.path.exists(out):
        os.remove(out)
    subprocess.run(["ogr2ogr", "-q", "-f", "GeoJSON", out, pbf, layer, "-where", where], check=True)
    with open(out) as f:
        return json.load(f)["features"]


def fixed(c):
    return (round(c[0] * 1e7), round(c[1] * 1e7))


def main():
    pbf, work = sys.argv[1], sys.argv[2]
    xmin, ymin, xmax, ymax = (int(v) for v in sys.argv[3:7])
    points = sys.argv[7]
    lines = ogr2ogr(pbf, work, "lines", "other_tags LIKE '%\"natural\"=>\"coastline\"%'")
    polys = ogr2ogr(pbf, work, "multipolygons", "natural = 'coastline'")
    ways = [[fixed(c) for c in f["geometry"]["coordinates"]] for f in lines]
    # Chains in way direction, by end coordinates.
    by_start = {}
    for w in ways:
        by_start.setdefault(w[0], []).append(w)
    ends = {w[-1] for w in ways}
    starts = [w for w in ways if w[0] not in ends]
    if len(starts) != 1:
        sys.exit("sea_oracle: %d chain starts, only one open chain is handled" % len(starts))
    chain = list(starts[0])
    used = {id(starts[0])}
    while True:
        nxt = [w for w in by_start.get(chain[-1], []) if id(w) not in used]
        if not nxt:
            break
        used.add(id(nxt[0]))
        chain.extend(nxt[0][1:])
    if len(used) != len(ways):
        sys.exit("sea_oracle: %d of %d ways chained" % (len(used), len(ways)))

    def line(pts):
        g = ogr.Geometry(ogr.wkbLineString)
        for x, y in pts:
            g.AddPoint_2D(x, y)
        return g

    coast = ogr.Geometry(ogr.wkbMultiLineString)
    coast.AddGeometry(line(chain))
    islands = []
    for f in polys:
        for poly in (f["geometry"]["coordinates"] if f["geometry"]["type"] == "MultiPolygon" else [f["geometry"]["coordinates"]]):
            ring = [fixed(c) for c in poly[0]]
            coast.AddGeometry(line(ring))
            islands.append(ring)

    def extend(x, y, taken):
        feet = sorted(
            [(x - xmin, 0, (xmin, y)), (xmax - x, 1, (xmax, y)), (y - ymin, 2, (x, ymin)), (ymax - y, 3, (x, ymax))]
        )
        for _, _, foot in feet:
            seg = line([(x, y), foot])
            if not seg.Crosses(coast) and not any(seg.Intersects(t) for t in taken):
                return foot
        return feet[0][2]

    a = extend(*chain[0], [])
    b = extend(*chain[-1], [line([chain[0], a])])
    # Border position counter-clockwise from the bottom-left corner.
    w, h = xmax - xmin, ymax - ymin

    def pos(p):
        x, y = p
        if y == ymin and x < xmax:
            return x - xmin
        if x == xmax and y < ymax:
            return w + (y - ymin)
        if y == ymax and x > xmin:
            return w + h + (xmax - x)
        return 2 * w + h + (ymax - y)

    corners = [(0, (xmin, ymin)), (w, (xmax, ymin)), (w + h, (xmax, ymax)), (2 * w + h, (xmin, ymax))]
    pb, pa = pos(b), pos(a)
    if pa > pb:
        between = [c for t, c in corners if pb < t < pa]
    else:
        between = [c for t, c in corners if t > pb] + [c for t, c in corners if t < pa]
    ring = ogr.Geometry(ogr.wkbLinearRing)
    for x, y in [a] + chain + [b] + between + [a]:
        ring.AddPoint_2D(x, y)
    land = ogr.Geometry(ogr.wkbPolygon)
    land.AddGeometry(ring)
    land = land.MakeValid()
    for isl in islands:
        r = ogr.Geometry(ogr.wkbLinearRing)
        for x, y in isl:
            r.AddPoint_2D(x, y)
        p = ogr.Geometry(ogr.wkbPolygon)
        p.AddGeometry(r)
        land = land.Union(p.MakeValid())
    out = []
    with open(points) as f:
        for l in f:
            x, y = (int(v) for v in l.split())
            pt = ogr.Geometry(ogr.wkbPoint)
            pt.AddPoint_2D(x, y)
            out.append("L" if land.Contains(pt) else "S")
    print("\n".join(out))
    print(
        "# %d ways, one chain of %d vertices, %d islands, extensions %s -> %s and %s -> %s, land area %.0f"
        % (len(ways), len(chain), len(islands), chain[0], a, chain[-1], b, land.GetArea())
    )


main()
