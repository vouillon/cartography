"""Prepare the Steg 2 m terrain fixture. Source: swissALTI3D ©swisstopo.

Cache only the 40 required 2026 tiles and the PROJ grids. Convert LN02 to
EGM2008 on the original LV95 pixel grid before the builder's Lanczos pass.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import hashlib
import json
from pathlib import Path
import subprocess

import numpy as np
from osgeo import gdal, osr


STAC = ("https://data.geo.admin.ch/api/stac/v1/collections/ch.swisstopo.swissalti3d/items"
        "?bbox=9.529,47.098,9.583,47.163&limit=100")
GRIDS = {
    "ch_swisstopo_chgeo2004_ETRS89_LN02.tif": "ec9638c152f4519278b3e7a781d1a7c2769bd54de39accec099bd5036f4fd214",
    "us_nga_egm08_25.tif": "4191d471eefebf24091b56dbc604353cb3b8cf8cc70e448bb9ae56a272bef17a",
}


def fetch(path, url, checksum=None):
    if not path.exists():
        tmp = path.with_suffix(path.suffix + ".part")
        subprocess.run(["curl", "-fsSL", "--retry", "2", "--max-time", "300", url, "-o", tmp], check=True)
        tmp.replace(path)
    if checksum:
        with path.open("rb") as f:
            if hashlib.file_digest(f, "sha256").hexdigest() != checksum:
                raise ValueError(f"checksum mismatch for {path}")
    return path


def sources(folder):
    for name, digest in GRIDS.items():
        fetch(folder / name, "https://cdn.proj.org/" + name, digest)
    metadata = json.loads(fetch(folder / "stac.json", STAC).read_text())
    assets = {k: a for item in metadata["features"] for k, a in item["assets"].items()}

    def tile(key):
        name = f"{key}_2_2056_5728.tif"
        asset = assets[name]
        url = f"https://data.geo.admin.ch/ch.swisstopo.swissalti3d/{key}/{name}"
        if asset["href"] != url or not asset["file:checksum"].startswith("1220"):
            raise ValueError(f"unexpected STAC entry for {name}")
        return str(fetch(folder / "raw" / name, url, asset["file:checksum"][4:].lower()))

    keys = [f"swissalti3d_2026_{x}-{y}" for x in range(2758, 2763) for y in range(1218, 1226)]
    with ThreadPoolExecutor(4) as pool:
        return list(pool.map(tile, keys))


def convert(folder):
    paths = sources(folder)
    osr.SetPROJSearchPaths([str(folder.resolve()), *osr.GetPROJSearchPaths()])
    mosaic = gdal.BuildVRT("", paths, strict=True)
    # Force the vertical operation. Nearest sampling preserves the exact
    # source cells, with no interpolation across terrain features.
    shifted = gdal.Warp("", mosaic, format="MEM", srcSRS="EPSG:2056+5728", dstSRS="EPSG:2056+3855",
                        options=["-vshift"], outputBounds=(2758000, 1218000, 2763000, 1226000),
                        xRes=2, yRes=2, resampleAlg="near", errorThreshold=0)
    grid = shifted.ReadAsArray()
    if grid.shape != (4000, 2500) or not np.isfinite(grid).all() or grid.min() < 0:
        raise ValueError("incomplete Steg height grid")
    delta = grid - mosaic.ReadAsArray()
    # Independent LV95 control point (cs2cs at E2761500, N1221000).
    # Fail on a silent identity/ballpark transform or a reversed shift.
    if abs(delta[2500, 1750] + 0.225) > 0.005 or not (-0.5 < delta.min() <= delta.max() < -0.05):
        raise ValueError("unexpected LN02 to EGM2008 correction")
    print("LN02 to EGM2008 correction (m), min/median/max", np.percentile(delta, [0, 50, 100]))
    # Heights are now metres above EGM2008. Pass only the horizontal CRS
    # to build.py to avoid applying a second vertical transformation.
    shifted.SetMetadataItem("SOURCE", "swissALTI3D 2026 ©swisstopo")
    shifted.SetMetadataItem("HEIGHT_REFERENCE", "EGM2008")
    gdal.Translate(str(folder / "steg-egm2008.tif"), shifted, outputSRS="EPSG:2056",
                   creationOptions=["TILED=YES"])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    folder = parser.parse_args().folder
    (folder / "raw").mkdir(parents=True, exist_ok=True)
    gdal.UseExceptions()
    osr.UseExceptions()
    convert(folder)
