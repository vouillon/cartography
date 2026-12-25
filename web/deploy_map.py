#!/usr/bin/env python3
"""Upload a map, its routing, or both, to Cloudflare R2, the manifests last. The viewer is
deploy.py's; clean_map.py removes the old versions.

  osmq map-split france.map --out DIR --name france-20261222 --icons-file
  cch cell-split france DIR --name france-20261222
  python3 web/deploy_map.py DIR/france-20261222.map DIR/france-20261222.rcells \\
      --as france --profile cloudflare

One manifest is enough when the other has not changed. The data files keep their dated names
and are cached for ever: never the name of other data. The manifests, data/france.map and
data/france.rcells, name them, so replacing these switches the site to the new version at once,
and pages and stored copies on the old manifests still find the old files. Nothing is deleted.
Deploy the viewer first when the version of a manifest is new to it.

The patches from the version published before, for the updates of downloaded regions, are found
by the chain next to each manifest (NAME.ID.patchchain) and uploaded with it. Made from the
manifests exactly as published, and from the chain of the old one, next to it:

  osmq map-patch OLD-DIR/france-20261201.map DIR/france-20261222.map
  osmq map-patch OLD-DIR/france-20261201.rcells DIR/france-20261222.rcells

In this order, so that nothing is named before it is there: the data, the patches, their
indexes, the chains, the manifest of the routing, and that of the map, whose change is what
tells a page of a new version; then a copy of each manifest in data/versions/, for clean_map.py.

Needs boto3, the brotli command and the R2 endpoint (see deploy.py). Files already
in the bucket are skipped, or copied there when they have another name.
"""

import argparse
import hashlib
import os
from pathlib import Path
import sys
import time

import map_files
from map_files import MANIFEST, MAP, ROUTING, Unreadable

BINARY = "application/octet-stream"
JSON = "application/json; charset=utf-8"
TEXT = "text/plain; charset=utf-8"
FOREVER = "public, max-age=31536000, immutable"
HOUR = "public, max-age=3600"
PART = 64 << 20
MAX_FILE = 512_000_000  # Cloudflare caches no larger file
SPLIT = {MAP: "osmq map-split", ROUTING: "cch cell-split"}


def etag(path):
    """The ETag of the file once uploaded, in parts of PART bytes if larger."""
    with open(path, "rb") as f:
        if path.stat().st_size < PART:
            return hashlib.md5(f.read()).hexdigest()
        parts = []
        while block := f.read(PART):
            parts.append(hashlib.md5(block).digest())
    return f"{hashlib.md5(b''.join(parts)).hexdigest()}-{len(parts)}"


class Version:
    """A manifest to publish and the files next to it, checked: [data], [patches] and
    [indexes] to upload, in this order; [absent]: the steps of the chain whose patches are not
    here, and must be in the bucket."""

    def __init__(self, path, public):
        self.path, self.folder, self.name = path, path.parent, path.stem
        try:
            self.manifest = m = map_files.Manifest(path.read_bytes(), self.name)
        except Unreadable as e:
            sys.exit(f"{path}: {e}")
        self.kind = m.kind
        if path.suffix != MANIFEST[m.kind]:
            sys.exit(f"{path}: a manifest of the {m.kind}, not named {MANIFEST[m.kind]}")
        split = SPLIT[m.kind]
        if map_files.base_of(self.name) is None:
            sys.exit(f"name the data after its date, as {public}-20261222 ({split} --name): "
                     f"not {self.name}")
        if not m.named or m.data != self.name + map_files.DATA[m.kind]:
            sys.exit(f"{path} does not name {self.name}{map_files.DATA[m.kind]} "
                     f"({split} --name {self.name})")
        self.data = [self.file(name, size, "of its data") for name, size in m.files]
        self.icons = []
        if m.icons:
            if not (path.parent / m.icons).is_file():
                sys.exit(f"{path.parent / m.icons} is missing")
            self.icons = [path.parent / m.icons]
        self.patches, self.indexes = [], []
        self.read_chain()
        big = [p.name for p in self.data + self.patches + self.indexes
               if p.stat().st_size >= MAX_FILE]
        if big:
            sys.exit("too large to be cached: " + ", ".join(big))

    def file(self, name, size, what):
        path = self.folder / name
        if not path.is_file():
            sys.exit(f"{path} is missing ({what})")
        if path.stat().st_size != size:
            sys.exit(f"{path}: {path.stat().st_size} bytes instead of {size} ({what})")
        return path

    def read_chain(self):
        """The patches are those of its steps that are here: an index has all of its files,
        and the last step leads to this version."""
        self.chain = self.folder / map_files.chain_name(self.manifest)
        self.steps, self.absent = [], []
        if not self.chain.is_file():
            self.chain = None
            return
        try:
            self.steps = map_files.read_chain(self.chain.read_bytes())
            if not self.steps or self.steps[-1].new != self.manifest.identity:
                raise Unreadable("does not end at this version")
            for step in self.steps:
                index = self.folder / step.index
                if not index.is_file():
                    self.absent.append(step)
                    continue
                for name, size in step.files(index.read_bytes()):
                    found = self.file(name, size, "of the patches")
                    (self.indexes if found == index else self.patches).append(found)
        except Unreadable as e:
            sys.exit(f"{self.chain}: {e}")


class Upload:
    def __init__(self, bucket, dry_run, config):
        self.bucket, self.dry_run, self.config = bucket, dry_run, config
        self.there = bucket.list()

    def large(self, paths):
        """Files named for ever: other contents under the name are an error, found before
        anything is uploaded."""
        etags = {}
        for key, o in self.there.items():
            etags.setdefault(o["ETag"].strip('"'), key)
        todo = []
        for p in paths:
            key, new = f"data/{p.name}", etag(p)
            if key not in self.there:
                # Often in the bucket already, as a file of the previous version.
                todo.append((p, key, etags.get(new)))
            elif self.there[key]["ETag"].strip('"') != new:
                sys.exit(f"{key} is in the bucket with other contents: use another name")
        print(f"{len(todo)} of {len(paths)} data files to upload to {self.bucket.name}")
        return todo

    def send_large(self, todo):
        client, name = self.bucket.client, self.bucket.name
        extra = {"ContentType": BINARY, "CacheControl": FOREVER}
        for p, key, same in todo:
            print(f"  {key} ({p.stat().st_size:,} bytes)"
                  + (f", copied from {same}" if same else ""), flush=True)
            if self.dry_run:
                continue
            start = time.monotonic()
            if same:
                client.copy({"Bucket": name, "Key": same}, name, key, Config=self.config,
                            ExtraArgs={**extra, "MetadataDirective": "REPLACE"})
            else:
                client.upload_file(str(p), name, key, Config=self.config, ExtraArgs=extra)
            print(f"    {time.monotonic() - start:.0f} s", flush=True)

    def small(self, whole, key, ctype, cache, force=False):
        """[whole] compressed, unless it is there. Returns whether it was to be written."""
        body = map_files.brotli(whole)
        old = self.bucket.head(key) if key in self.there else {}
        if (not force and old.get("ETag", "").strip('"') == hashlib.md5(body).hexdigest()
                and old.get("ContentEncoding") == "br" and old.get("CacheControl") == cache):
            return False
        print(f"  {key} ({len(body):,} bytes, {len(whole):,} uncompressed)",
              flush=True)
        if not self.dry_run:
            self.bucket.client.put_object(Bucket=self.bucket.name, Key=key, Body=body,
                                          ContentType=ctype, CacheControl=cache,
                                          ContentEncoding="br")
        return True


def check_remote(v, bucket, there):
    """The patches that are not next to the manifest. Those of the last step are needed; without
    those of a step before, browsers that old fetch whole chunks."""

    def size(name):
        return there.get(f"data/{name}", {}).get("Size")

    missing = []
    for step in v.absent:
        last = step is v.steps[-1]
        try:
            if size(step.index) != step.index_bytes:
                raise Unreadable(f"{step.index} is neither in {v.folder} nor in the bucket")
            # Only the last index is read, to know its files.
            files = (step.files(bucket.get(f"data/{step.index}")) if last
                     else [(f"{step.stem}.patches", size(f"{step.stem}.patches"))])
            for name, expected in files:
                if expected is None or size(name) != expected:
                    raise Unreadable(f"{name} is not in the bucket, or of another length")
        except Unreadable as e:
            if last:
                sys.exit(f"{v.chain}: its last step: {e}")
            missing.append(str(e))
    if len(missing) == 1:
        print(f"warning: {v.chain.name}: {missing[0]}: browsers that hold a version from before "
              "this step will fetch whole chunks to update their regions")
    elif missing:
        print(f"warning: {v.chain.name}: {len(missing)} earlier steps are not in the bucket "
              f"(last: {missing[-1]}): browsers that hold a version from before those steps "
              "will fetch whole chunks to update their regions")


def check_previous(v, bucket, there, public):
    """Whether browsers can go from the version published now to this one by patches. Returns the
    manifest of the former, if it is another one."""
    key = f"data/{public}{MANIFEST[v.kind]}"
    if key not in there:
        return None
    try:
        old = bucket.manifest(key)
    except Unreadable as e:
        print(f"warning: the version published now cannot be read: {e}")
        return None
    if old.identity == v.manifest.identity:
        return None
    if map_files.path(v.steps, old.identity, v.manifest.identity) is not None:
        return old
    print(f"warning: no patches from {old.stem}{MANIFEST[v.kind]} ({old.identity.hex()}), "
          f"published now as {key},\n"
          + ("  the chain has other versions" if v.chain else
             f"  no {map_files.chain_name(v.manifest)} next to {v.path}")
          + f": browsers will fetch whole every chunk of the {v.kind} that changed\n"
          "  in their downloaded regions, and install by themselves the small updates only. "
          "To make them:\n"
          f"  osmq map-patch OLD-DIR/{old.stem}{MANIFEST[v.kind]} {v.path}")
    return old


def publish(client, bucket_name, versions, public, *, dry_run=False, config=None):
    """[versions]: one of the map, of the routing, or of both."""
    # The map last: the update of the regions reads its manifest first, then the one of the
    # routing. So one that finds the new map finds the new routing too, and is made once.
    versions = sorted(versions, key=lambda v: v.kind == MAP)
    if len({v.kind for v in versions}) != len(versions):
        sys.exit("two manifests of the same kind")
    if not map_files.is_public(public):
        sys.exit(f"--as {public}: letters, digits, - and _, and not a dated name")
    bucket = map_files.Bucket(client, bucket_name)
    up = Upload(bucket, dry_run, config)
    replaced = {}
    for v in versions:
        check_remote(v, bucket, up.there)
        replaced[v.kind] = check_previous(v, bucket, up.there, public)
    # A client finds the patches by their index: all their files first.
    todo = up.large([p for part in ("data", "patches", "indexes")
                     for v in versions for p in getattr(v, part)])
    up.send_large(todo)
    # Small files, compressed; the manifests after all that they need. A chain has the identity of the version in
    # its name, but is written again if this version is published again after another one.
    for v in versions:
        for p in v.icons:
            up.small(p.read_bytes(), f"data/{p.name}", TEXT, FOREVER)
        if v.kind == MAP:
            for kind in ("regions", "places", "transit"):
                p = v.folder / f"{v.name}.{kind}.json"
                if p.is_file():
                    up.small(p.read_bytes(), f"data/{public}.{kind}.json", JSON, HOUR)
    for v in versions:
        if v.chain:
            up.small(v.chain.read_bytes(), f"data/{v.chain.name}", BINARY, HOUR)
    keys = {v.kind: f"data/{public}{MANIFEST[v.kind]}" for v in versions}

    def copy(kind, manifest, force=False):
        """In data/versions/, dated after the manifest online: it says that the version was
        served, and since when."""
        key = f"{map_files.VERSIONS}{public}/{manifest.stem}{MANIFEST[kind]}"
        dates = [up.there[k]["LastModified"] for k in (key, keys[kind]) if k in up.there]
        up.small(manifest.body, key, BINARY, HOUR,
                 force=force or (key in up.there and dates[0] < dates[-1]))

    # Those of the versions replaced, if missing: published before there were copies, or by a
    # run cut before the end.
    for kind, old in replaced.items():
        if old:
            copy(kind, old)
    changed = {v.kind: up.small(v.path.read_bytes(), keys[v.kind], BINARY, HOUR)
               for v in versions}
    # After the manifests, never before: this version may be given up until then. Written again
    # when a version comes back after another one, for the date.
    for v in versions:
        copy(v.kind, v.manifest, changed[v.kind])
    changed = [keys[kind] for kind in changed if changed[kind]]
    if dry_run:
        print("dry run: nothing was uploaded")
    elif changed:
        print(f"uploaded; caches may serve the previous {' and '.join(changed)} for an hour")
    else:
        print("this version was published already")


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("manifest", type=Path, nargs="+",
                    help="NAME.map, NAME.rcells or both, their other files next to them")
    ap.add_argument("--as", dest="public", required=True, metavar="MAP",
                    help="the public name: data/MAP.map, data/MAP.rcells")
    ap.add_argument("--bucket", default="map-vouillon-org")
    ap.add_argument("--endpoint", default=os.environ.get("R2_ENDPOINT"))
    ap.add_argument("--profile", help="AWS credentials profile")
    ap.add_argument("--dry-run", action="store_true",
                    help="say all that would be uploaded, without uploading")
    args = ap.parse_args()
    versions = [Version(path, args.public) for path in args.manifest]
    from boto3.s3.transfer import TransferConfig
    publish(map_files.connect(args), args.bucket, versions, args.public, dry_run=args.dry_run,
            config=TransferConfig(multipart_threshold=PART, multipart_chunksize=PART))


if __name__ == "__main__":
    main()
