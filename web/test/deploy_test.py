#!/usr/bin/env python3
"""The names of the wasm files that web/deploy.py publishes, on a site in a directory,
without network (web/test/deploy.mjs opens it in a browser):

  web/test/build.sh && python3 web/test/deploy_test.py       (OSM_NG_BUILD_DIR as theirs)

Two builds are published in turn, the second with another routing.wasm: a page gets the
one of its build, a page of the first can still get its own once the second is there, and
the service worker takes the second whole. A third is fetched with the page closed. Needs web/data/monaco.{map,chunks,routing}."""

import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
import deploy  # noqa: E402

deploy.BUILD = os.environ.get("OSM_NG_BUILD_DIR", "_build-web")
DATA = deploy.ROOT / "web/data"
ROUTING = "data/routing.wasm"


def check(ok, what):
    if not ok:
        sys.exit(f"FAIL {what}")


def publish(out, routing):
    """As main() does: files are replaced, never deleted. The names given to the decoders."""
    read = Path.read_bytes
    Path.read_bytes = lambda p: routing if p.name == "routing.wasm" else read(p)
    try:
        files = deploy.site()
    finally:
        Path.read_bytes = read
    files.append(("build.json", deploy.build_list(files)))
    served = dict(files)
    check(len(served) == len(files), "two files of the same name")
    for rel, body in files:
        if rel != "build.json":
            _, cache = deploy.headers(rel)
            named = bool(deploy.HASHED.fullmatch(rel))
            check(named == rel.startswith("data/"), f"{rel}: name")
            check(not named or "immutable" in cache, f"{rel}: {cache}")
            check(not named or hashlib.sha256(body).hexdigest()[:16] in rel, f"{rel}: hash")
        path = out / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(body)
    listed = json.loads(served["build.json"])["files"]
    names = []
    for script in deploy.LOADERS:
        line = served[script].split(b"\n", 1)[0].decode()
        names.append(json.loads(line.removeprefix("globalThis.osmNgFiles=").removesuffix(";")))
    check(all(n == names[0] for n in names) and set(names[0]) == set(deploy.DECODERS), "names in the scripts")
    check(all(n in listed for n in names[0].values()), "names in build.json")
    return names[0]


def main():
    first = (DATA / "routing.wasm").read_bytes()
    # The same with an empty custom section, "v2".
    second = first + bytes([0, 3, 2]) + b"v2"
    with tempfile.TemporaryDirectory(prefix="osm-ng-deploy-") as tmp:
        out = Path(tmp)
        a = publish(out, first)
        for f in ("monaco.map", "monaco.chunks", "monaco.routing"):
            (out / "data" / f).symlink_to((DATA / f).resolve())
        port = subprocess.run([sys.executable, deploy.ROOT / "web/test/free_port.py"], check=True,
                              capture_output=True, text=True).stdout.strip()
        server = subprocess.Popen([sys.executable, deploy.ROOT / "web/serve.py", tmp, "--port", port,
                                   "--log", f"{tmp}/requests.log"], stderr=subprocess.DEVNULL)
        page = subprocess.Popen(["node", deploy.ROOT / "web/test/deploy.mjs", f"http://127.0.0.1:{port}/"],
                                stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True)
        try:
            loaded = page.stdout.readline().strip()
            check(loaded == a[ROUTING], f"first build: the page loaded {loaded or 'nothing'}, not {a[ROUTING]}")
            b = publish(out, second)
            check(a[ROUTING] != b[ROUTING], "two contents, one name")
            check({k: v for k, v in a.items() if k != ROUTING} == {k: v for k, v in b.items() if k != ROUTING},
                  "the name of a file unchanged changed")
            check((out / a[ROUTING]).read_bytes() == first, "the first build's runtime is gone")
            page.stdin.write("published\n")
            page.stdin.flush()
            loaded = page.stdout.readline().strip()
            check(loaded == b[ROUTING], f"second build: the page loaded {loaded or 'nothing'}, not {b[ROUTING]}")
            c = publish(out, first + bytes([0, 3, 2]) + b"v3")
            page.stdin.write("published\n")
            page.stdin.flush()
            loaded = page.stdout.readline().strip()
            check(loaded == c[ROUTING], f"third build, fetched while closed: the page loaded {loaded or 'nothing'}, not {c[ROUTING]}")
            check(page.wait(60) == 0, "the page")
            log = (out / "requests.log").read_text()
            check(f"/{ROUTING} " not in log, f"{ROUTING} was requested by its plain name")
        finally:
            page.kill()
            server.kill()
    print(f"ok: {a[ROUTING]}, then {b[ROUTING]}, then {c[ROUTING]} fetched while closed")


if __name__ == "__main__":
    main()
