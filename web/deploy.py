#!/usr/bin/env python3
"""Build the viewer and upload its code, never the map data, to Cloudflare R2.

  python3 web/deploy.py --profile cloudflare --dry-run
  python3 web/deploy.py --profile cloudflare

Needs boto3, the brotli command and the R2 endpoint, https://<account-id>.r2.cloudflarestorage.com:
--endpoint, $R2_ENDPOINT or endpoint_url in the AWS profile. Files whose checksum
and headers match the bucket are skipped. Nothing is deleted: open pages may still
load the previous build's modules.
"""

import argparse
import hashlib
import json
import os
import re
from pathlib import Path
import subprocess
import sys
import time
import urllib.request

ROOT = Path(__file__).resolve().parent.parent
BUILD = "_build-web-release"
JS = "application/javascript; charset=utf-8"
REVALIDATE = "public, max-age=300, must-revalidate"
HOUR = "public, max-age=3600"
JSON = "application/json; charset=utf-8"

STATIC = ["icon.svg", "manifest.webmanifest", "store_worker.js",
          "store_hash.js", "decode_worker.js", "dem_worker.js"]
ICONS = ["icon-192.png", "icon-512.png", "icon-maskable-512.png",
         "apple-touch-icon.png"]
# The picture of a shared link (index.html's og:image): for those who draw previews, not
# for the app, so not in build.json.
PREVIEW = "og-image.jpg"
DECODERS = ["data/dem.wasm", "data/tricodec.wasm", "data/routing.wasm"]
# Those that load them, and find their names there (names).
LOADERS = ["main.bc.js", "main.bc.wasm.js", "dem_worker.js"]
HASHED = re.compile(r"data/\w+-[0-9a-f]{16}\.wasm")
PROGRAMS = ["label_worker", "patch_worker", "main"]
# After everything they refer to.
LAST = ["index.html", "sw.js"]


def headers(rel):
    """Content-Type and Cache-Control of a file of the site."""
    if rel == "index.html":
        return "text/html; charset=utf-8", REVALIDATE
    if rel == "sw.js":
        return JS, "no-cache"
    if rel.endswith(".js"):
        return JS, REVALIDATE
    if rel.endswith(".webmanifest"):
        return "application/manifest+json; charset=utf-8", HOUR
    if rel.endswith(".svg"):
        return "image/svg+xml", "public, max-age=86400"
    if rel.endswith(".png"):
        return "image/png", "public, max-age=86400"
    if rel == PREVIEW:
        return "image/jpeg", "public, max-age=86400"
    if ".wasm.assets/" in rel or HASHED.fullmatch(rel):  # named after their contents
        return "application/wasm", "public, max-age=31536000, immutable"
    raise ValueError(f"unclassified file: {rel}")


def build():
    # Not @web/site, which copies gigabytes of map data into the build directory.
    targets = [f"web/{p}.bc{ext}" for p in PROGRAMS for ext in (".js", ".wasm.js")]
    targets += [f"web/{f}" for f in ICONS]
    subprocess.run(["dune", "build", "--root", ".", "--build-dir", BUILD,
                    "--profile", "release", *targets], cwd=ROOT, check=True)


def files_of_site():
    """(path, local file) in upload order."""
    web, out = ROOT / "web", ROOT / BUILD / "default/web"
    files = []
    for p in PROGRAMS:
        assets = sorted((out / f"{p}.bc.wasm.assets").glob("*.wasm"))
        if not assets:
            sys.exit(f"no Wasm modules for {p}: build first")
        files += [(f"{p}.bc.wasm.assets/{a.name}", a) for a in assets]
    files += [(f, web / f) for f in DECODERS + STATIC + [PREVIEW]]
    files += [(f, out / f) for f in ICONS]
    files += [(f"{p}.bc{ext}", out / f"{p}.bc{ext}")
              for p in PROGRAMS for ext in (".js", ".wasm.js")]
    files += [(f, web / f) for f in LAST]
    missing = [str(p) for _, p in files if not p.is_file()]
    if missing:
        sys.exit("missing: " + ", ".join(missing))
    return files


def site():
    """(served path, contents) in upload order. The decoders and the routing runtime are
    named after their contents, so that no cache gives a page those of another build;
    the scripts that load them begin with their names, and are never served with others."""
    files = [(rel, path.read_bytes()) for rel, path in files_of_site()]
    names = {rel: f"{rel[:-5]}-{hashlib.sha256(body).hexdigest()[:16]}.wasm"
             for rel, body in files if rel in DECODERS}
    line = f"globalThis.osmNgFiles={json.dumps(names, separators=(',', ':'))};\n".encode()
    main_wasms = [rel for rel, _ in files
                  if rel.startswith("main.bc.wasm.assets/") and rel.endswith(".wasm")]
    preloads = [f'<link rel="preload" as="fetch" crossorigin href="{w}">' for w in main_wasms]
    if "data/tricodec.wasm" in names:
        preloads.append(f'<meta name="tricodec-url" content="{names["data/tricodec.wasm"]}">')
    preload_bytes = "\n".join(preloads).encode()
    out = []
    for rel, body in files:
        if rel in LOADERS:
            body = line + body
        elif rel == "index.html":
            body = body.replace(b"<!-- PRELOADS -->", preload_bytes, 1)
        out.append((names.get(rel, rel), body))
    return out


def build_list(files):
    """build.json: the files of the build and their SHA-256, which the service worker
    (sw.js) keeps together. Not the JavaScript build, which few use."""
    shas = {rel: hashlib.sha256(body).hexdigest() for rel, body in files
            if rel not in ("sw.js", PREVIEW) and not rel.endswith(".bc.js")}
    ident = hashlib.sha256(json.dumps(shas, sort_keys=True).encode()).hexdigest()[:20]
    return json.dumps({"id": ident, "files": shas}, indent=1).encode()


def brotli(body, mode="--quality=11"):
    """Cloudflare would compress faster but less: a fifth more bytes."""
    return subprocess.run(["brotli", mode, "-c"], input=body, check=True,
                          stdout=subprocess.PIPE).stdout


def verify(url, plan, wait=330):
    """The files the public site still serves in another version. Fetch the URLs
    visitors do: Cloudflare may cache a script for its max-age (5 minutes)."""
    deadline = time.monotonic() + wait
    left = plan
    while True:
        stale = []
        for item in left:
            # As browsers ask: Cloudflare would keep the file uncompressed for a client
            # that does not know Brotli, and compress it less for the next ones.
            req = urllib.request.Request(f"{url}/{item[0]}",
                                         headers={"User-Agent": "osm-ng-deploy",
                                                  "Accept-Encoding": "br"})
            try:
                with urllib.request.urlopen(req, timeout=60) as resp:
                    got = resp.read()
                    if resp.headers.get("Content-Encoding") == "br":
                        got = brotli(got, "-d")
                    if got != item[1]:
                        stale.append(item)
            except OSError as e:
                print(f"  {item[0]}: {e}")
                stale.append(item)
        left = stale
        if not left or time.monotonic() > deadline:
            return [item[0] for item in left]
        print("waiting for the cache to expire:", ", ".join(item[0] for item in left),
              flush=True)
        time.sleep(20)


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--bucket", default="map-vouillon-org")
    ap.add_argument("--url", default="https://map.vouillon.org")
    ap.add_argument("--endpoint", default=os.environ.get("R2_ENDPOINT"))
    ap.add_argument("--profile", help="AWS credentials profile")
    ap.add_argument("--no-build", action="store_true", help="upload the last build")
    ap.add_argument("--allow-dirty", action="store_true",
                    help="deploy uncommitted changes to tracked files")
    ap.add_argument("--dry-run", action="store_true", help="compare without uploading")
    args = ap.parse_args()

    dirty = subprocess.run(["git", "status", "--porcelain", "--untracked-files=no"],
                           cwd=ROOT, check=True, capture_output=True, text=True).stdout
    if dirty and not args.allow_dirty:
        sys.exit(f"uncommitted changes (--allow-dirty to deploy them):\n{dirty}")

    import boto3
    from botocore.config import Config
    from botocore.exceptions import ClientError
    client = boto3.Session(profile_name=args.profile).client(
        "s3", endpoint_url=args.endpoint, region_name="auto",
        config=Config(request_checksum_calculation="when_required",
                      response_checksum_validation="when_required"))
    if "amazonaws.com" in client.meta.endpoint_url:
        sys.exit("no R2 endpoint: set --endpoint, $R2_ENDPOINT or the profile's endpoint_url")

    if not args.no_build:
        build()
    plan = []
    for rel, body in site():
        plan.append((rel, body, *headers(rel)))
    # Last: it names all the others.
    plan.append(("build.json", build_list([item[:2] for item in plan]), JSON, "no-cache"))

    # Compare checksums: a new main.bc.wasm.js can have the size of the old one.
    changed = []
    for item in plan:
        rel, body, ctype, cache = item
        packed = brotli(body)
        try:
            head = client.head_object(Bucket=args.bucket, Key=rel)
        except ClientError as e:
            if e.response["ResponseMetadata"]["HTTPStatusCode"] != 404:
                raise
            head = {}
        if (head.get("ETag", "").strip('"') != hashlib.md5(packed).hexdigest()
                or head.get("ContentEncoding") != "br"
                or head.get("ContentType") != ctype or head.get("CacheControl") != cache):
            changed.append((*item, packed))
    print(f"{len(changed)} of {len(plan)} files to upload to {args.bucket}")
    for rel, body, ctype, cache, packed in changed:
        print(f"  {rel} ({len(packed):,} bytes, {len(body):,} uncompressed)", flush=True)
        if not args.dry_run:
            client.put_object(Bucket=args.bucket, Key=rel, Body=packed,
                              ContentType=ctype, CacheControl=cache,
                              ContentEncoding="br")
    if args.dry_run:
        return
    bad = verify(args.url, plan)
    if bad:
        sys.exit(f"uploaded, but {args.url} still serves another version of: {', '.join(bad)}")
    print(f"{args.url} serves this build.")


if __name__ == "__main__":
    main()
