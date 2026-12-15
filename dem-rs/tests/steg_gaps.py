"""Cut synthetic NoData gaps in a copy of the datum-corrected Steg fixture."""

import argparse
import math
from pathlib import Path

from osgeo import gdal, ogr, osr


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("out", type=Path)
    parser.add_argument("--large", action="store_true", help="include whole missing tiles")
    args = parser.parse_args()
    if args.out.exists() and args.out.samefile(args.source):
        parser.error("use a separate output file")
    gdal.UseExceptions()
    osr.UseExceptions()
    src = gdal.Open(str(args.source))
    dst = gdal.GetDriverByName("GTiff").CreateCopy(str(args.out), src)
    mercator = osr.SpatialReference()
    mercator.ImportFromEPSG(3857)
    transform = osr.CoordinateTransformation(mercator, dst.GetSpatialRef())
    shapes = ogr.GetDriverByName("MEM" if int(gdal.VersionInfo()) >= 3110000 else "Memory").CreateDataSource("")
    layer = shapes.CreateLayer("gaps", dst.GetSpatialRef(), ogr.wkbPolygon)

    def cut(vertices):
        # Coordinates in z13 texels from the northwest corner of the fixture.
        ring = ogr.Geometry(ogr.wkbLinearRing)
        for u, v in vertices:
            pitch = 2*math.pi*6378137/(8192*256)
            x, y, _ = transform.TransformPoint((217*256+u)*pitch, (1220*256-v)*pitch)
            ring.AddPoint_2D(x, y)
        ring.CloseRings()
        polygon = ogr.Geometry(ogr.wkbPolygon)
        polygon.AddGeometry(ring)
        feature = ogr.Feature(layer.GetLayerDefn())
        feature.SetGeometry(polygon)
        layer.CreateFeature(feature)

    # Circle straddles both z13 tiles and four children at z14 and z15.
    cut((128+36*math.cos(i*math.pi/64), 256+36*math.sin(i*math.pi/64)) for i in range(128))
    cut([(-32, 54), (100, 112), (64, 130), (91, 156), (-32, 175)])
    if args.large:
        # Four central z15 cells plus the northwest z14 cell and its
        # descendants. Keep a little margin for rasterization and filtering.
        cut([(60, 188), (196, 188), (196, 324), (60, 324)])
        cut([(-32, -32), (132, -32), (132, 132), (-32, 132)])
    gdal.RasterizeLayer(dst, [1], layer, burn_values=[dst.GetRasterBand(1).GetNoDataValue()])
    dst.FlushCache()


if __name__ == "__main__":
    main()
