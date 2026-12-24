"""What deploy_map.py and clean_map.py read of the files of a map: the manifests of maps and
of routing cell packs, the chains and the indexes of patches, their names; and the bucket."""

import hashlib
from pathlib import Path, PurePosixPath
import re
import struct
import subprocess
from datetime import datetime

MAP, ROUTING = "map", "routing"
MANIFEST = {MAP: ".map", ROUTING: ".rcells"}
DATA = {MAP: ".chunks", ROUTING: ".rchunks"}
INDEX = {MAP: ".mapidx", ROUTING: ".rcellsidx"}
PATCHES = ("patches", "patchidx", "patchchain")
MAGIC = {b"OSMMAP\0\0": MAP, b"OSMRCMAN": ROUTING}

# The manifests of the versions published, so that clean_map.py knows their files, their order
# and their dates. Apart: from there they name no file, so no page uses one by mistake.
VERSIONS = "data/versions/"


class Unreadable(Exception):
    pass


# ---- Names ----

def base_of(name):
    """france for france-20261222 or france-20261222b; None if it is not a dated name."""
    m = re.fullmatch(r"([A-Za-z0-9_-]+)-(\d{8})[a-z]?", name)
    if not m:
        return None
    try:
        datetime.strptime(m[2], "%Y%m%d")
    except ValueError:
        return None
    return m[1]


def is_public(name):
    """A name for a map on the site: never one that its data could have."""
    return bool(re.fullmatch(r"[A-Za-z0-9_-]+", name)) and base_of(name) is None


def part_name(name, p):
    """As Map_format.Parts.part_url."""
    path = PurePosixPath(name)
    return name if p == 0 else str(path.with_name(f"{path.stem}.{p:03d}{path.suffix}"))


def split_name(name):
    """(stem, extension without its dot, is it a file of patches) of a file of data or of
    patches; None for any other."""
    if m := re.fullmatch(r"([^./]+)(?:\.\d{3})?\.(chunks|rchunks)", name):
        return m[1], m[2], False
    if m := re.fullmatch(r"([^./]+)\.(mapidx|rcellsidx)", name):
        return m[1], m[2], False
    if m := re.fullmatch(r"([^./]+)(?:\.[0-9a-f]{32}){1,2}(?:\.aside)?(?:\.\d{3})?\.patches"
                         r"|([^./]+)(?:\.[0-9a-f]{32}){1,2}\.patchidx"
                         r"|([^./]+)\.[0-9a-f]{32}\.patchchain", name):
        return m[1] or m[2] or m[3], name.rpartition(".")[2], True
    return None


# ---- Files ----

def brotli(body, *options):
    return subprocess.run(["brotli", *(options or ["-q", "11"]), "-c"], input=body, check=True,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE).stdout


def sections(body):
    """The sections of a container (osm/render/format/container.mli)."""
    if len(body) < 32 or struct.unpack_from("<Q", body, 16)[0] != len(body):
        raise Unreadable("truncated, or not a container")
    found = {}
    for k in range(struct.unpack_from("<I", body, 12)[0]):
        try:
            name, dtype, _, offset, count = struct.unpack_from("<24sIIQQ", body, 32 + 48 * k)
        except struct.error:
            raise Unreadable("truncated") from None
        end = offset + count * {1: 1, 2: 2, 4: 4, 5: 4, 6: 4, 7: 8}.get(dtype, 1 << 62)
        if end > len(body):
            raise Unreadable("a section out of the file")
        found[name.rstrip(b"\0").decode("ascii", "replace")] = body[offset:end]
    return found


class Manifest:
    """A manifest, of a map or of a routing cell pack, and the files it names. [stem]: of the
    manifest's own name, that of its data when it does not name them."""

    def __init__(self, body, stem):
        self.body = body
        self.kind = MAGIC.get(body[:8])
        if not self.kind:
            raise Unreadable("neither a map nor a routing cell pack")
        s = sections(body)
        # That of the offline store, and of the patches.
        self.identity = hashlib.sha256(body).digest()[:16]
        self.named = "data_file" in s
        self.icons = None
        try:
            if self.kind == MAP:
                self.data = s["data_file"].decode()
                index = s["index_file"].decode() if "index_file" in s else ""
                meta = struct.unpack_from("<8d", s["meta"])
                total, index_bytes, cuts = meta[3], meta[1], s.get("data_parts", b"")
                self.icons = s["icons_file"].decode() if "icons_file" in s else None
            else:
                self.data = s["data_file"].decode() if self.named else stem + DATA[ROUTING]
                sizes = struct.unpack_from("<16I", s["sizes"])
                index_bytes = sizes[12] | sizes[13] << 32
                total, cuts = sizes[14] | sizes[15] << 32, s.get("chunk_parts", b"")
                index = PurePosixPath(self.data).stem + INDEX[ROUTING] if sizes[11] else ""
            cuts = [0, *struct.unpack(f"<{len(cuts) // 8}d", cuts), total]
        except (KeyError, struct.error, UnicodeDecodeError) as e:
            raise Unreadable(f"no {e}") from None
        if not self.data or any(a > b for a, b in zip(cuts, cuts[1:])):
            raise Unreadable("the parts of its data")
        # Every file with its length, the data first.
        self.files = [(part_name(self.data, p), int(b - a))
                      for p, (a, b) in enumerate(zip(cuts, cuts[1:]))]
        if index:
            self.files.append((index, int(index_bytes)))
        self.stem = PurePosixPath(self.data).stem

    def names(self):
        return [name for name, _ in self.files] + ([self.icons] if self.icons else [])


def _numbers(body, pos):
    """The numbers (uleb) from there."""
    while True:
        n = shift = 0
        while True:
            if pos[0] >= len(body):
                raise Unreadable("truncated")
            b = body[pos[0]]
            pos[0] += 1
            n |= (b & 127) << shift
            shift += 7
            if b < 128:
                break
        yield n


class Step:
    """From a version to the next (osm/render/format/patch_chain.mli)."""

    def __init__(self, old, new, data, index_bytes):
        self.old, self.new, self.data, self.index_bytes = old, new, data, index_bytes
        self.stem = f"{PurePosixPath(data).stem}.{old.hex()}"
        self.index = f"{self.stem}.patchidx"

    def owns(self, name):
        return bool(re.fullmatch(
            re.escape(self.stem) + r"(\.patchidx|(\.aside)?(\.\d{3})?\.patches)", name))

    def files(self, index):
        """The files of patches with their lengths, from the index, then the index."""
        if len(index) < 64 or index[:8] != b"OSMPATCH":
            raise Unreadable("not an index of patches")
        if index[16:32] != self.old or index[32:48] != self.new:
            raise Unreadable("the index of the patches between other versions")
        head = index[64:64 + struct.unpack_from("<I", index, 12)[0]]
        if hashlib.md5(index[16:48] + head).digest() != index[48:64]:
            raise Unreadable("wrong checksum")
        get = _numbers(head, [0])
        found = []
        for ext in (".patches", ".aside.patches"):
            for p in range(next(get)):
                part = f".{p:03d}" if p else ""
                found.append((self.stem + ext.replace(".patches", f"{part}.patches"), next(get)))
        return found + [(self.index, self.index_bytes)]


def chain_name(manifest):
    return f"{manifest.stem}.{manifest.identity.hex()}.patchchain"


def read_chain(body):
    if (len(body) < 32 or body[:8] != b"OSMCHAIN"
            or struct.unpack_from("<II", body, 8) != (1, len(body) - 32)
            or hashlib.md5(body[32:]).digest() != body[16:32]):
        raise Unreadable("not a chain of patches")
    body, pos, steps = body[32:], [0], []
    get = _numbers(body, pos)

    def take(n):
        pos[0] += n
        if pos[0] > len(body):
            raise Unreadable("truncated")
        return body[pos[0] - n:pos[0]]

    for _ in range(next(get)):
        old, new, data = take(16), take(16), take(next(get)).decode("utf-8", "replace")
        steps.append(Step(old, new, data, next(get)))
        next(get)
    return steps


def path(steps, held, newest):
    """The steps that a browser follows, as Patch_chain.path: the fewest; None: no way."""
    versions, seen = [(held, [])], {held}
    while versions:
        for version, way in versions:
            if version == newest:
                return way
        after = []
        for version, way in versions:
            # The last one added first, as there.
            for s in reversed(steps):
                if s.old == version and s.new not in seen:
                    seen.add(s.new)
                    after.append((s.new, way + [s]))
        versions = after
    return None


# ---- The bucket ----

def connect(args):
    """The client of R2, from the options of both programs."""
    import boto3
    from botocore.config import Config
    client = boto3.Session(profile_name=args.profile).client(
        "s3", endpoint_url=args.endpoint, region_name="auto",
        config=Config(request_checksum_calculation="when_required",
                      response_checksum_validation="when_required",
                      retries={"max_attempts": 6, "mode": "adaptive"}))
    if "amazonaws.com" in client.meta.endpoint_url:
        raise SystemExit(
            "no R2 endpoint: set --endpoint, $R2_ENDPOINT or the profile's endpoint_url")
    return client


class Bucket:
    def __init__(self, client, name):
        self.client, self.name = client, name

    def list(self):
        """All that is under data/, by key: Size, LastModified, ETag."""
        pages = self.client.get_paginator("list_objects_v2").paginate(Bucket=self.name,
                                                                      Prefix="data/")
        return {o["Key"]: o for page in pages for o in page.get("Contents", [])}

    def head(self, key):
        try:
            return self.client.head_object(Bucket=self.name, Key=key)
        except Exception as e:  # botocore's ClientError, not imported for the tests
            response = getattr(e, "response", None) or {}
            if response.get("ResponseMetadata", {}).get("HTTPStatusCode") != 404:
                raise
            return {}

    def get(self, key):
        """Its contents, decompressed."""
        got = self.client.get_object(Bucket=self.name, Key=key)
        body = got["Body"].read()
        if got.get("ContentEncoding") != "br":
            return body
        try:
            return brotli(body, "-d")
        except subprocess.CalledProcessError:
            raise Unreadable("not decompressed") from None

    def manifest(self, key):
        """Of an object of this name, which must be of the kind that the name says."""
        try:
            found = Manifest(self.get(key), Path(key).stem)
            if MANIFEST[found.kind] != Path(key).suffix:
                raise Unreadable("of another kind")
            return found
        except Unreadable as e:
            raise Unreadable(f"{key}: {e}") from None
