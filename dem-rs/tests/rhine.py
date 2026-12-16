"""Integration check for resumable overlays. Run after steg.py --rhine."""

import argparse
import os
from pathlib import Path
import shutil
import sys
import tempfile
from time import perf_counter
from unittest.mock import patch

from osgeo import gdal

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import masked
from masked_cache import Cache, file_hash


def check(base, folder, encoder, work):
    sources = sorted((folder/"rhine").glob("*.tif"))
    if len(sources) != 183:
        raise ValueError("first prepare the 183 Rhine Valley sources")
    # Keep the original rasters intact and change the contents at a fixed path.
    index = next(i for i, p in enumerate(sources) if "_2756-1221_" in p.name)
    source = work/sources[index].name
    shutil.copyfile(sources[index], source)
    sources[index] = source
    out = work/"rhine.dempack"
    cache = work/"checkpoints"

    def run(label, resume, jobs):
        start = perf_counter()
        stats = masked.build(base, list(map(str, sources)), out, (9.40, 47.06, 9.62, 47.20),
                             3, 15, 24, encoder, sparse=True, jobs=jobs, warp_jobs=min(2, jobs),
                             shard_dir=cache if resume else None)
        print(f"{label} {perf_counter()-start:.2f} s, {out.stat().st_size:,} bytes", flush=True)
        return stats, file_hash(out)

    _, original = run("Clean", False, 4)
    plan = Cache.plan

    def stop_after_eight(self, *args):
        result = plan(self, *args)
        if self.stats["saved patches"] == 8:
            raise KeyboardInterrupt
        return result

    with patch.object(Cache, "plan", stop_after_eight):
        try:
            run("Interrupted", True, 1)
        except KeyboardInterrupt:
            assert file_hash(out) == original
        else:
            raise AssertionError("interruption hook did not run")
    resumed, digest = run("Resumed", True, 4)
    assert resumed["reused patches"] == 8 and digest == original
    warm, digest = run("Warm", True, 1)
    assert warm["saved patches"] == warm["saved tiles"] == warm["saved parents"] == 0
    assert digest == original
    print("Checkpoint bytes", sum(p.stat().st_size for p in cache.rglob("*") if p.is_file()))

    ds = gdal.Open(str(source), gdal.GA_Update)
    band = ds.GetRasterBand(1)
    grid = band.ReadAsArray()
    grid[grid != band.GetNoDataValue()] += 2
    band.WriteArray(grid)
    band = ds = None
    changed, incremental = run("Incremental", True, 4)
    assert changed["saved patches"] and changed["reused patches"]
    assert changed["saved tiles"] and changed["reused tiles"]
    assert incremental != original
    _, clean = run("Clean after update", False, 4)
    assert incremental == clean
    print("Clean, resumed and incremental comparisons passed")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base", type=Path)
    parser.add_argument("folder", type=Path)
    args = parser.parse_args()
    gdal.UseExceptions()
    with tempfile.TemporaryDirectory(dir=args.folder) as tmp:
        target = Path(os.environ.get("CARGO_TARGET_DIR", Path(masked.__file__).parent/"target"))
        check(args.base, args.folder, target/"release"/"dem", Path(tmp))
