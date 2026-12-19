"""Prepare the Steg 2 m terrain fixture. Source: swissALTI3D ©swisstopo.

Cache the Steg or Rhine Valley 2026 tiles and the PROJ grids. Convert LN02 to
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


def verify(path, checksum):
    with path.open("rb") as f:
        if hashlib.file_digest(f, "sha256").hexdigest() != checksum:
            raise ValueError(f"checksum mismatch for {path}")


def fetch(path, url, checksum=None):
    if not path.exists():
        tmp = path.with_suffix(path.suffix + ".part")
        subprocess.run(["curl", "-fsSL", "--retry", "2", "--max-time", "300", url, "-o", tmp], check=True)
        if checksum:
            try:
                verify(tmp, checksum)
            except ValueError:
                tmp.unlink(missing_ok=True)
                raise
        tmp.replace(path)
    elif checksum:
        verify(path, checksum)
    return path


def catalogue(folder, rhine):
    if not rhine:
        yield json.loads(fetch(folder / "stac.json", STAC).read_text())
        return
    prefix = STAC.split("?")[0]+"?"
    url = prefix+"bbox=9.425,47.075,9.592,47.184&limit=1000"
    for page in range(1, 21):
        if not url.startswith(prefix):
            raise ValueError("unexpected STAC continuation URL")
        name = "rhine-stac.json" if page == 1 else f"rhine-stac-{page}.json"
        data = json.loads(fetch(folder/name, url).read_text())
        yield data
        url = next((v["href"] for v in data["links"] if v["rel"] == "next"), None)
        if not url:
            return
    raise ValueError("too many STAC pages")


def sources(folder, rhine=False):
    for name, digest in GRIDS.items():
        fetch(folder / name, "https://cdn.proj.org/" + name, digest)
    assets = {k: a for page in catalogue(folder, rhine)
              for item in page["features"] for k, a in item["assets"].items()}

    def tile(key):
        name = f"{key}_2_2056_5728.tif"
        asset = assets[name]
        url = f"https://data.geo.admin.ch/ch.swisstopo.swissalti3d/{key}/{name}"
        if asset["href"] != url or not asset["file:checksum"].startswith("1220"):
            raise ValueError(f"unexpected STAC entry for {name}")
        return str(fetch(folder / "raw" / name, url, asset["file:checksum"][4:].lower()))

    keys = [f"swissalti3d_2026_{x}-{y}" for x in range(2758, 2763) for y in range(1218, 1226)]
    if rhine:
        keys = [f"swissalti3d_2026_{x}-{y}" for x in range(2750, 2764) for y in range(1215, 1229)
                if f"swissalti3d_2026_{x}-{y}_2_2056_5728.tif" in assets]
        if len(keys) != 183:
            raise ValueError("expected 183 Rhine Valley assets")
    with ThreadPoolExecutor(4) as pool:
        return list(pool.map(tile, keys))


def convert_rhine(folder):
    paths = sources(folder, True)
    osr.SetPROJSearchPaths([str(folder.resolve()), *osr.GetPROJSearchPaths()])
    out = folder/"rhine"
    out.mkdir(exist_ok=True)
    mosaic = gdal.BuildVRT("", paths, strict=True)
    shifted = vertical_shift(mosaic, (2750000, 1215000, 2764000, 1229000))
    for path in paths:
        src = gdal.Open(path)
        x, _, _, y, _, _ = src.GetGeoTransform()
        window = (int((x-2750000)/2), int((1229000-y)/2), 500, 500)
        raw = src.ReadAsArray()
        grid = shifted.ReadAsArray(*window)
        if not np.array_equal(grid != -9999, raw != -9999):
            raise ValueError(f"coverage changed for {path}")
        gdal.Translate(str(out/Path(path).name), shifted, srcWin=window,
                       outputSRS="EPSG:2056", creationOptions=["TILED=YES"])
    print(f"{len(paths)} corrected 2 m tiles in {out}")


def vertical_shift(mosaic, bounds):
    # Force the vertical operation. Nearest sampling preserves the exact
    # source cells, with no interpolation across terrain features.
    shifted = gdal.Warp("", mosaic, format="MEM", srcSRS="EPSG:2056+5728", dstSRS="EPSG:2056+3855",
                        options=["-vshift"], outputBounds=bounds, dstNodata=-9999,
                        xRes=2, yRes=2, resampleAlg="near", errorThreshold=0)
    # Check the same LV95 cell in both fixtures, one metre south of N1221000.
    x, y = (2761501-bounds[0])//2, (bounds[3]-1220999)//2
    delta = shifted.ReadAsArray(x, y, 1, 1)-mosaic.ReadAsArray(x, y, 1, 1)
    if not abs(delta.item()+0.225) <= 0.005:
        raise ValueError("unexpected LN02 to EGM2008 correction")
    shifted.SetMetadataItem("SOURCE", "swissALTI3D 2026 ©swisstopo")
    shifted.SetMetadataItem("HEIGHT_REFERENCE", "EGM2008")
    return shifted


def convert(folder):
    paths = sources(folder)
    osr.SetPROJSearchPaths([str(folder.resolve()), *osr.GetPROJSearchPaths()])
    mosaic = gdal.BuildVRT("", paths, strict=True)
    shifted = vertical_shift(mosaic, (2758000, 1218000, 2763000, 1226000))
    grid = shifted.ReadAsArray()
    if grid.shape != (4000, 2500) or not np.isfinite(grid).all() or grid.min() < 0:
        raise ValueError("incomplete Steg height grid")
    delta = grid - mosaic.ReadAsArray()
    if not (-0.5 < delta.min() <= delta.max() < -0.05):
        raise ValueError("unexpected LN02 to EGM2008 correction")
    print("LN02 to EGM2008 correction (m), min/median/max", np.percentile(delta, [0, 50, 100]))
    gdal.Translate(str(folder / "steg-egm2008.tif"), shifted, outputSRS="EPSG:2056",
                   creationOptions=["TILED=YES"])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    parser.add_argument("--rhine", action="store_true", help="prepare the larger regional fixture")
    args = parser.parse_args()
    folder = args.folder
    (folder / "raw").mkdir(parents=True, exist_ok=True)
    gdal.UseExceptions()
    osr.UseExceptions()
    if args.rhine:
        convert_rhine(folder)
    else:
        convert(folder)
