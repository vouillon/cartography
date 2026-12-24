#!/usr/bin/env python3
"""Upload a map to Cloudflare R2, its manifest last. The viewer is deploy.py's.

  osmq map-split france.map --out DIR --name france-20261222 --icons-file
  python3 web/deploy_map.py DIR/france-20261222.map --as france --profile cloudflare

The data files keep their dated names and are cached for ever: never the name of
other data. The manifest, data/france.map, names them, so replacing it switches
the site to the new map at once, and pages and stored copies on the old manifest
still find the old files. Nothing is deleted. Deploy the viewer first when the
manifest's version is new to it.

The patches from the map published before, for the updates of downloaded regions,
are uploaded as the data files. Made from the manifests exactly as published, and
from the chain of the old one (OLD-DIR/france-20261201.*.patchchain):

  osmq map-patch OLD-DIR/france-20261201.map DIR/france-20261222.map

The new chain, by which clients find these patches and those of the maps before, goes
after them and before the manifest.

Needs boto3, the brotli command and the R2 endpoint (see deploy.py). Files already
in the bucket are skipped, or copied there when they have another name.
"""

import argparse
import hashlib
import os
from pathlib import Path
import subprocess
import sys
import time

BINARY = "application/octet-stream"
JSON = "application/json; charset=utf-8"
TEXT = "text/plain; charset=utf-8"
FOREVER = "public, max-age=31536000, immutable"
HOUR = "public, max-age=3600"
PART = 64 << 20
MAX_FILE = 512_000_000  # Cloudflare caches no larger file


def etag(path):
    """The ETag of the file once uploaded, in parts of PART bytes if larger."""
    with open(path, "rb") as f:
        if path.stat().st_size < PART:
            return hashlib.md5(f.read()).hexdigest()
        parts = []
        while block := f.read(PART):
            parts.append(hashlib.md5(block).digest())
    return f"{hashlib.md5(b''.join(parts)).hexdigest()}-{len(parts)}"


def brotli(path):
    return subprocess.run(["brotli", "-q", "11", "-c", str(path)], check=True,
                          stdout=subprocess.PIPE).stdout


def data_files(folder, name):
    """The large files of the map, in the order to upload them: a client finds the patches
    by their index, so all their parts (NAME.OLD.patches, NAME.OLD.001.patches..., and
    NAME.OLD.aside.patches...) first."""
    data = sorted(folder.glob(f"{name}.chunks")) + sorted(folder.glob(f"{name}.*.chunks"))
    data += folder.glob(f"{name}.mapidx")
    return (data + sorted(folder.glob(f"{name}.*.patches"))
            + sorted(folder.glob(f"{name}.*.patchidx")))


def chain_files(folder, name):
    """The steps from the maps before, by which a client finds the indexes: after them."""
    return sorted(folder.glob(f"{name}.*.patchchain"))


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("manifest", type=Path, help="NAME.map, its other files next to it")
    ap.add_argument("--as", dest="public", required=True, metavar="MAP",
                    help="the public name: data/MAP.map")
    ap.add_argument("--bucket", default="map-vouillon-org")
    ap.add_argument("--endpoint", default=os.environ.get("R2_ENDPOINT"))
    ap.add_argument("--profile", help="AWS credentials profile")
    ap.add_argument("--dry-run", action="store_true", help="compare without uploading")
    args = ap.parse_args()

    folder, name = args.manifest.parent, args.manifest.stem
    if name == args.public:
        sys.exit(f"name the data after its date (osmq map-split --name): not {name}")
    manifest = args.manifest.read_bytes()
    data = data_files(folder, name)
    icons = [p for p in folder.glob("icons-*.txt") if p.name.encode() in manifest]
    if not data or f"{name}.chunks".encode() not in manifest:
        sys.exit(f"{args.manifest} does not name {name}.chunks, or it is missing")
    big = [p.name for p in data if p.stat().st_size >= MAX_FILE]
    if big:
        sys.exit("too large to be cached: " + ", ".join(big))

    import boto3
    from boto3.s3.transfer import TransferConfig
    from botocore.config import Config
    from botocore.exceptions import ClientError
    client = boto3.Session(profile_name=args.profile).client(
        "s3", endpoint_url=args.endpoint, region_name="auto",
        config=Config(request_checksum_calculation="when_required",
                      response_checksum_validation="when_required",
                      retries={"max_attempts": 6, "mode": "adaptive"}))
    if "amazonaws.com" in client.meta.endpoint_url:
        sys.exit("no R2 endpoint: set --endpoint, $R2_ENDPOINT or the profile's endpoint_url")

    def head(key):
        try:
            return client.head_object(Bucket=args.bucket, Key=key)
        except ClientError as e:
            if e.response["ResponseMetadata"]["HTTPStatusCode"] != 404:
                raise
            return {}

    # Large files, named for ever: other contents under the name are an error.
    pages = client.get_paginator("list_objects_v2").paginate(Bucket=args.bucket,
                                                             Prefix="data/")
    there = {o["Key"]: o["ETag"].strip('"') for page in pages
             for o in page.get("Contents", [])}
    todo = []
    for p in data:
        old, new = there.get(f"data/{p.name}"), etag(p)
        if not old:
            # Often in the bucket already, as a file of the previous map.
            todo.append((p, next((k for k, e in there.items() if e == new), None)))
        elif old != new:
            sys.exit(f"data/{p.name} is in the bucket with other contents: use another name")
    print(f"{len(todo)} of {len(data)} data files to upload to {args.bucket}")
    config = TransferConfig(multipart_threshold=PART, multipart_chunksize=PART)
    extra = {"ContentType": BINARY, "CacheControl": FOREVER}
    for p, same in todo:
        print(f"  data/{p.name} ({p.stat().st_size:,} bytes)"
              + (f", copied from {same}" if same else ""), flush=True)
        if not args.dry_run:
            start = time.monotonic()
            if same:
                client.copy({"Bucket": args.bucket, "Key": same}, args.bucket,
                            f"data/{p.name}", Config=config,
                            ExtraArgs={**extra, "MetadataDirective": "REPLACE"})
            else:
                client.upload_file(str(p), args.bucket, f"data/{p.name}", Config=config,
                                   ExtraArgs=extra)
            print(f"    {time.monotonic() - start:.0f} s", flush=True)

    # Small files, compressed; the manifest last. The chain has the identity of the map in its
    # name, but is written again if this map is published again after another one.
    small = [(p, p.name, TEXT, FOREVER) for p in icons]
    small += [(p, f"{args.public}.{kind}.json", JSON, HOUR)
              for kind in ("regions", "places", "transit")
              if (p := folder / f"{name}.{kind}.json").is_file()]
    small += [(p, p.name, BINARY, HOUR) for p in chain_files(folder, name)]
    small += [(args.manifest, f"{args.public}.map", BINARY, HOUR)]
    for p, public, ctype, cache in small:
        body, key = brotli(p), f"data/{public}"
        old = head(key)
        if (old.get("ETag", "").strip('"') == hashlib.md5(body).hexdigest()
                and old.get("ContentEncoding") == "br" and old.get("CacheControl") == cache):
            continue
        print(f"  {key} ({len(body):,} bytes, {p.stat().st_size:,} uncompressed)", flush=True)
        if not args.dry_run:
            client.put_object(Bucket=args.bucket, Key=key, Body=body, ContentType=ctype,
                              CacheControl=cache, ContentEncoding="br")
    if not args.dry_run:
        print(f"uploaded; caches may serve the previous {args.public}.map for an hour")


if __name__ == "__main__":
    main()
