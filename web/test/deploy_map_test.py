#!/usr/bin/env python3
"""The files that web/deploy_map.py uploads, without network: python3 web/test/deploy_map_test.py"""

from pathlib import Path
import sys
import tempfile

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
import deploy_map  # noqa: E402

A, B = "36052c3be1f5f0b4810e655081e3df70", "e8adfb98557ef792837cd08dae7fce44"
UPLOADED = [
    "france-20261222.chunks",
    "france-20261222.001.chunks",
    "france-20261222.002.chunks",
    "france-20261222.mapidx",
    f"france-20261222.{A}.001.patches",
    f"france-20261222.{A}.002.patches",
    f"france-20261222.{A}.aside.001.patches",
    f"france-20261222.{A}.aside.patches",
    f"france-20261222.{A}.patches",
    f"france-20261222.{B}.patches",
    f"france-20261222.{A}.patchidx",
    f"france-20261222.{B}.patchidx",
]
OTHERS = [
    "france-20261222.map", "france-20261222.places.json", "france-20261201.chunks",
    f"france-20261201.{B}.patches", f"france-20261201.{B}.patchidx",
    f"france-20261222.{A}.patches.tmp", f"france-20261222.{A}.001.patches.tmp",
    f"france-20261222b.{A}.001.patches",
    f"france-20261201.{A}.patchchain", f"france-20261222b.{A}.patchchain",
]
CHAINS = [f"france-20261222.{A}.patchchain"]

with tempfile.TemporaryDirectory() as d:
    for name in UPLOADED + CHAINS + OTHERS:
        (Path(d) / name).touch()
    got = [p.name for p in deploy_map.data_files(Path(d), "france-20261222")]
    chains = [p.name for p in deploy_map.chain_files(Path(d), "france-20261222")]
if got != UPLOADED or chains != CHAINS:
    sys.exit(f"FAIL: {got}, {chains}")
print(f"ok: {len(got)} files, the parts of the patches before their index, and the chain")
