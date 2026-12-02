#!/usr/bin/env python3
"""Oracle side of the multipolygon comparison (test-only).

Usage: oracle_gdal.py PBF WORKDIR > table.tsv

Assembles the areas of PBF with two independent tools:
  gdal    : ogr2ogr -f GeoJSONSeq PBF multipolygons  (GDAL's OSM driver)
  osmium  : osmium export -f geojsonseq --geometry-types=polygon
and prints one line per feature:
  source  kind(r|w)  osm_id  n_polygons  n_rings  area2  geodesic_m2
where area2 is the exact doubled planar area in (1e-7 degree)^2 units,
computed with Python integers from the coordinates rounded to 1e-7 degree,
summing |outer| - sum |holes| over polygons; geodesic_m2 is GDAL's
GeodesicArea (GeographicLib, WGS84) when the osgeo bindings are present,
"nan" otherwise. Only the standard library is required.
"""
import json
import os
import subprocess
import sys

try:
    from osgeo import ogr, osr

    osr.UseExceptions()
    SRS = osr.SpatialReference()
    SRS.ImportFromEPSG(4326)
    SRS.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    ogr.UseExceptions()
except ImportError:  # pragma: no cover
    ogr = None


def ring_area2(ring):
    pts = [(round(c[0] * 1e7), round(c[1] * 1e7)) for c in ring]
    if len(pts) > 1 and pts[0] == pts[-1]:
        pts = pts[:-1]
    s = 0
    n = len(pts)
    for i in range(n):
        x1, y1 = pts[i]
        x2, y2 = pts[(i + 1) % n]
        s += x1 * y2 - x2 * y1
    return abs(s)


def describe(geom):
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
    geo = float("nan")
    if ogr is not None:
        try:
            g = ogr.CreateGeometryFromJson(json.dumps(geom))
            g.AssignSpatialReference(SRS)
            geo = g.GeodesicArea()
        except Exception:
            pass
    return len(polys), nrings, area2, geo


def emit(source, kind, osm_id, geom):
    d = describe(geom)
    if d is None:
        return
    print("%s\t%s\t%d\t%d\t%d\t%d\t%.6f" % ((source, kind, osm_id) + d))


def main():
    pbf, work = sys.argv[1], sys.argv[2]
    gdal_out = os.path.join(work, "gdal.geojsonl")
    osmium_out = os.path.join(work, "osmium.geojsonl")
    for f in (gdal_out, osmium_out):
        if os.path.exists(f):
            os.remove(f)
    subprocess.run(
        ["ogr2ogr", "-q", "-f", "GeoJSONSeq", gdal_out, pbf, "multipolygons"],
        check=True,
    )
    subprocess.run(
        ["osmium", "export", "-f", "geojsonseq", "--geometry-types=polygon",
         "-a", "type,id", "-o", osmium_out, "--overwrite", pbf],
        check=True,
    )
    with open(gdal_out) as f:
        for line in f:
            line = line.strip().lstrip("\x1e")
            if not line:
                continue
            feat = json.loads(line)
            p = feat.get("properties", {})
            if p.get("osm_id") is not None:
                emit("gdal", "r", int(p["osm_id"]), feat.get("geometry"))
            elif p.get("osm_way_id") is not None:
                emit("gdal", "w", int(p["osm_way_id"]), feat.get("geometry"))
    with open(osmium_out) as f:
        for line in f:
            line = line.strip().lstrip("\x1e")
            if not line:
                continue
            feat = json.loads(line)
            p = feat.get("properties", {})
            kind = {"relation": "r", "way": "w"}.get(p.get("@type"))
            if kind is not None:
                emit("osmium", kind, int(p["@id"]), feat.get("geometry"))
    print("info\tgeodesic\t%s" % ("yes" if ogr is not None else "no"), file=sys.stderr)


if __name__ == "__main__":
    main()
