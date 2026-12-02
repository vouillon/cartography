#!/usr/bin/env python3
"""GDAL side of the R-tree cross-check (test_rtree_data).

Usage: gdal_check.py PBF QUERIES OUT

QUERIES: lines "at LON LAT" or "nearest LON LAT" (degrees).
OUT: the ids of every multipolygon, then of every point (one line each), then
one line per query:
  at: the ids of the multipolygons containing the point (boundary included:
      OGR Intersects), as "w<way id>" or "r<relation id>", space separated;
  nearest: "<n|w><id> <distance in degrees>" of the nearest point of the points
      layer (planar distance in degrees, no scaling).
"""
import sys
from osgeo import ogr, gdal

gdal.UseExceptions()
pbf, queries, out = sys.argv[1:4]


def features(layer_name, fields):
    ds = ogr.Open(pbf)
    layer = ds.GetLayerByName(layer_name)
    result = []
    for f in layer:
        g = f.GetGeometryRef()
        if g is None:
            continue
        values = [f.GetField(k) for k in fields]
        result.append((values, g.Clone(), g.GetEnvelope()))
    return result


polygons = features("multipolygons", ["osm_id", "osm_way_id"])
points = features("points", ["osm_id"])
point_xy = [(v[0], g.GetX(), g.GetY()) for v, g, _ in points]


def poly_id(rel, way):
    return "r%s" % rel if rel else "w%s" % way


with open(queries) as q, open(out, "w") as o:
    o.write(" ".join(poly_id(rel, way) for (rel, way), _, _ in polygons) + "\n")
    o.write(" ".join("n%s" % pid for pid, _, _ in point_xy) + "\n")
    for line in q:
        kind, lon, lat = line.split()
        x, y = float(lon), float(lat)
        if kind == "at":
            p = ogr.Geometry(ogr.wkbPoint)
            p.AddPoint_2D(x, y)
            ids = []
            for (rel, way), g, (x0, x1, y0, y1) in polygons:
                if x0 <= x <= x1 and y0 <= y <= y1 and g.Intersects(p):
                    ids.append(poly_id(rel, way))
            o.write(" ".join(sorted(ids)) + "\n")
        else:
            best = None
            for pid, px, py in point_xy:
                d = ((px - x) ** 2 + (py - y) ** 2) ** 0.5
                if best is None or d < best[1]:
                    best = (pid, d)
            o.write("n%s %.12g\n" % best)
