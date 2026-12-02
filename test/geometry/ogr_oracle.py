#!/usr/bin/env python3
"""Oracle side of the geometry comparison (test-only).

Usage: ogr_oracle.py PBF WORKDIR > table.tsv

Runs two independent tools on PBF and prints one line per feature:

  mp     SOURCE KIND ID N_POLYGONS N_RINGS AREA2 GEODESIC_M2
         areas: SOURCE is gdal (ogr2ogr, layer multipolygons) or osmium
         (osmium export, polygons); KIND is r (relation) or w (closed way).
         AREA2 is the exact doubled planar area in (1e-7 degree)^2 units,
         computed with Python integers from the coordinates rounded to 1e-7
         degree, summing |outer| - sum |holes| over polygons; GEODESIC_M2 is
         GDAL's GeodesicArea (GeographicLib, WGS84), "nan" without the osgeo
         bindings.
  line   gdal w ID N_VERTICES COORD_HASH GEODESIC_M
         ogr2ogr layer lines; COORD_HASH is sum over vertices i of
         (i + 1) * (x + 3 * y) on the 1e-7 degree integers, modulo 2^61.
  point  gdal n ID X Y
         ogr2ogr layer points, coordinates in 1e-7 degree.
  count  osmium FILTER N
         number of objects matching an `osmium tags-filter` expression.

Only the standard library is required (plus osgeo for geodesic measures).
"""
import json
import os
import subprocess
import sys

try:
    from osgeo import ogr, osr

    osr.UseExceptions()
    ogr.UseExceptions()
    SRS = osr.SpatialReference()
    SRS.ImportFromEPSG(4326)
    SRS.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
except ImportError:  # pragma: no cover
    ogr = None

MOD = 1 << 61


def fixed(c):
    return round(c[0] * 1e7), round(c[1] * 1e7)


def ring_area2(ring):
    pts = [fixed(c) for c in ring]
    if len(pts) > 1 and pts[0] == pts[-1]:
        pts = pts[:-1]
    s = 0
    n = len(pts)
    for i in range(n):
        x1, y1 = pts[i]
        x2, y2 = pts[(i + 1) % n]
        s += x1 * y2 - x2 * y1
    return abs(s)


def geodesic(geom, what):
    if ogr is None:
        return float("nan")
    try:
        g = ogr.CreateGeometryFromJson(json.dumps(geom))
        g.AssignSpatialReference(SRS)
        return g.GeodesicArea() if what == "area" else g.GeodesicLength()
    except Exception:
        return float("nan")


def describe_area(geom):
    if geom is None:
        return None
    if geom["type"] == "Polygon":
        polys = [geom["coordinates"]]
    elif geom["type"] == "MultiPolygon":
        polys = geom["coordinates"]
    else:
        return None
    nrings = sum(len(p) for p in polys)
    area2 = 0
    for p in polys:
        if not p:
            continue
        area2 += ring_area2(p[0]) - sum(ring_area2(h) for h in p[1:])
    return len(polys), nrings, area2, geodesic(geom, "area")


def features(path):
    with open(path) as f:
        for line in f:
            line = line.strip().lstrip("\x1e")
            if line:
                yield json.loads(line)


def ogr2ogr(pbf, work, layer):
    out = os.path.join(work, "gdal-%s.geojsonl" % layer)
    if os.path.exists(out):
        os.remove(out)
    subprocess.run(["ogr2ogr", "-q", "-f", "GeoJSONSeq", out, pbf, layer], check=True)
    return out


def main():
    pbf, work = sys.argv[1], sys.argv[2]
    for feat in features(ogr2ogr(pbf, work, "multipolygons")):
        p = feat.get("properties", {})
        d = describe_area(feat.get("geometry"))
        if d is None:
            continue
        if p.get("osm_id") is not None:
            kind, osm_id = "r", int(p["osm_id"])
        elif p.get("osm_way_id") is not None:
            kind, osm_id = "w", int(p["osm_way_id"])
        else:
            continue
        print("mp\tgdal\t%s\t%d\t%d\t%d\t%d\t%.6f" % ((kind, osm_id) + d))

    osmium_out = os.path.join(work, "osmium.geojsonl")
    subprocess.run(
        ["osmium", "export", "-f", "geojsonseq", "--geometry-types=polygon",
         "-a", "type,id", "-o", osmium_out, "--overwrite", pbf],
        check=True,
    )
    for feat in features(osmium_out):
        p = feat.get("properties", {})
        kind = {"relation": "r", "way": "w"}.get(p.get("@type"))
        d = describe_area(feat.get("geometry"))
        if kind is not None and d is not None:
            print("mp\tosmium\t%s\t%d\t%d\t%d\t%d\t%.6f" % ((kind, int(p["@id"])) + d))

    for feat in features(ogr2ogr(pbf, work, "lines")):
        g = feat.get("geometry")
        if g is None or g["type"] != "LineString":
            continue
        pts = [fixed(c) for c in g["coordinates"]]
        h = sum((i + 1) * (x + 3 * y) for i, (x, y) in enumerate(pts)) % MOD
        print("line\tgdal\tw\t%d\t%d\t%d\t%.6f"
              % (int(feat["properties"]["osm_id"]), len(pts), h, geodesic(g, "length")))

    for feat in features(ogr2ogr(pbf, work, "points")):
        g = feat.get("geometry")
        if g is None or g["type"] != "Point":
            continue
        x, y = fixed(g["coordinates"])
        print("point\tgdal\tn\t%d\t%d\t%d" % (int(feat["properties"]["osm_id"]), x, y))

    for expr in ["w/building", "w/highway", "w/landuse", "n/amenity"]:
        out = subprocess.run(
            ["osmium", "tags-filter", "-R", "-f", "opl", "-o", "-", pbf, expr],
            check=True, capture_output=True, text=True,
        ).stdout
        n = sum(1 for line in out.splitlines() if line[:1] == expr[0])
        print("count\tosmium\t%s\t%d" % (expr, n))
    print("info\tgeodesic\t%s" % ("yes" if ogr is not None else "no"), file=sys.stderr)


if __name__ == "__main__":
    main()
