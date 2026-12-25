#!/usr/bin/env python3
"""web/deploy_map.py and web/clean_map.py on a bucket in memory, without network:

  python3 web/test/deploy_map_test.py [NAME.map | NAME.rcells ...]

The files are made up here; those given (after osmq map-split, cch cell-split --name and osmq
map-patch, the oldest version first) are published too, as versions of a map."""

from contextlib import redirect_stdout
from datetime import datetime, timedelta, timezone
import hashlib
import io
from pathlib import Path
import struct
import sys
import tempfile

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
import clean_map  # noqa: E402
import deploy_map  # noqa: E402
import map_files  # noqa: E402

NOW = datetime(2026, 12, 24, tzinfo=timezone.utc)


# ---- A bucket in memory ----

class NotFound(Exception):
    response = {"ResponseMetadata": {"HTTPStatusCode": 404}}


class Client:
    """What the programs use of boto3's. [log]: what changed the bucket."""

    def __init__(self):
        self.objects, self.log, self.now, self.fail_at = {}, [], NOW, None

    def _put(self, key, body, extra):
        if self.fail_at == key:
            raise ConnectionError(key)
        self.objects[key] = {"Body": body, "ETag": f'"{hashlib.md5(body).hexdigest()}"',
                             "LastModified": self.now, "Size": len(body), **extra}
        self.log.append(key)

    def get_paginator(self, what):
        assert what == "list_objects_v2"
        return self

    def paginate(self, Bucket, Prefix):
        keys = sorted(k for k in self.objects if k.startswith(Prefix))
        # Several pages, the last one empty.
        for i in range(0, len(keys) + 1, 7):
            yield {"Contents": [{"Key": k, **{f: self.objects[k][f] for f in
                                              ("ETag", "Size", "LastModified")}}
                                for k in keys[i:i + 7]]} if keys[i:i + 7] else {}

    def head_object(self, Bucket, Key):
        if Key not in self.objects:
            raise NotFound(Key)
        return {k: v for k, v in self.objects[Key].items() if k != "Body"}

    def get_object(self, Bucket, Key):
        if Key not in self.objects:
            raise NotFound(Key)
        o = self.objects[Key]
        return {**o, "Body": io.BytesIO(o["Body"])}

    def upload_file(self, path, Bucket, Key, Config, ExtraArgs):
        self._put(Key, Path(path).read_bytes(), ExtraArgs)

    def copy(self, source, Bucket, Key, Config, ExtraArgs):
        assert ExtraArgs.pop("MetadataDirective") == "REPLACE"
        self._put(Key, self.objects[source["Key"]]["Body"], ExtraArgs)

    def put_object(self, Bucket, Key, Body, **extra):
        self._put(Key, Body, extra)

    def delete_object(self, Bucket, Key):
        del self.objects[Key]
        self.log.append(f"-{Key}")


# ---- Files made up ----

def container(magic, version, sections):
    table, body = b"", b""
    start = 32 + 48 * len(sections)
    for name, (dtype, size, data) in sections.items():
        body += b"\0" * (-(start + len(body)) % 64)
        table += struct.pack("<24sIIQQ", name.encode(), dtype, 0, start + len(body),
                             len(data) // size)
        body += data
    return (struct.pack("<8sIIQQ", magic, version, len(sections), start + len(body), 0)
            + table + body)


def u8(s):
    return 1, 1, s.encode() if isinstance(s, str) else s


def f64(*x):
    return 7, 8, struct.pack(f"<{len(x)}d", *x)


def uleb(n):
    out = b""
    while n > 127:
        out += bytes([n & 127 | 128])
        n >>= 7
    return out + bytes([n])


def make(folder, name, kind, *, seed="", parts=2, icons=None, data_name=None,
         restrictions=False):
    """A version: its manifest and its data. [seed] makes the contents."""
    folder.mkdir(exist_ok=True)
    seed = f"{seed or name} {kind}"
    data = [f"{seed} part {p}".encode() * 3 for p in range(parts)]
    index = f"{seed} index".encode()
    ext = map_files.DATA[kind]
    for p, body in enumerate(data):
        (folder / map_files.part_name(name + ext, p)).write_bytes(body)
    (folder / (name + map_files.INDEX[kind])).write_bytes(index)
    total = sum(map(len, data))
    cuts = [sum(map(len, data[:p])) for p in range(1, parts)]
    data_name = name + ext if data_name is None else data_name
    if kind == "map":
        sections = {"meta": f64(8, len(index), 3, total, 0, 0, 0, 0), "data_file": u8(data_name),
                    "index_file": u8(name + ".mapidx")}
        if cuts:
            sections["data_parts"] = f64(*cuts)
        if icons:
            icons_file = f"icons-{hashlib.md5(icons.encode()).hexdigest()[:16]}.txt"
            (folder / icons_file).write_text(icons)
            sections["icons_file"] = u8(icons_file)
        body = container(b"OSMMAP\0\0", 16, sections)
        for k in ("regions", "places", "transit"):
            (folder / f"{name}.{k}.json").write_text(f'"{seed} {k}"')
    else:
        sizes = [0] * 11 + [1, len(index), 0, total, 0]
        sections = {"sizes": (4, 4, struct.pack("<16I", *sizes))}
        if data_name:
            sections["data_file"] = u8(data_name)
        if cuts:
            sections["chunk_parts"] = f64(*cuts)
        body = container(b"OSMRCMAN", 9 if restrictions else 8 if data_name else 7, sections)
    path = folder / (name + map_files.MANIFEST[kind])
    path.write_bytes(body)
    return path


def patch(old, new, *, parts=(30, 20)):
    """What osmq map-patch writes, the patches made up."""
    a, b = (map_files.Manifest(p.read_bytes(), p.stem) for p in (old, new))
    steps = []
    before = old.parent / map_files.chain_name(a)
    if before.is_file():
        steps = [(s.old, s.new, s.data, s.index_bytes)
                 for s in map_files.read_chain(before.read_bytes())]
    data = b.data
    if b.kind == "routing":
        data = f"{b.stem}.{b.identity.hex()}.rchunks"
    if a.identity != b.identity:
        stem = f"{data.rpartition('.')[0]}.{a.identity.hex()}"
        head = uleb(len(parts)) + b"".join(map(uleb, parts))
        for p, n in enumerate(parts):
            k = f".{p:03d}" if p else ""
            name = f"{stem}{k}.patches"
            (new.parent / name).write_bytes((name * n).encode()[:n])
        both = a.identity + b.identity
        index = (b"OSMPATCH" + struct.pack("<II", 4, len(head)) + both
                 + hashlib.md5(both + head).digest() + head + b"the rest" * 20)
        (new.parent / f"{stem}.patchidx").write_bytes(index)
        steps.append((a.identity, b.identity, data, len(index)))
    body = uleb(len(steps)) + b"".join(
        o + n + uleb(len(d)) + d.encode() + uleb(i) + uleb(70) for o, n, d, i in steps)
    (new.parent / map_files.chain_name(b)).write_bytes(
        b"OSMCHAIN" + struct.pack("<II", 1, len(body)) + hashlib.md5(body).digest() + body)


# ---- Running them ----

def deploy(client, *paths, public="france", dry_run=False):
    out = io.StringIO()
    before = len(client.log)
    with redirect_stdout(out):
        versions = [deploy_map.Version(p, public) for p in paths]
        deploy_map.publish(client, "bucket", versions, public, dry_run=dry_run)
    return client.log[before:], out.getvalue()


def refused(why, f, *args, **options):
    out = io.StringIO()
    try:
        with redirect_stdout(out):
            f(*args, **options)
    except SystemExit as e:
        assert why in str(e.code), f"{e.code!r}, not {why!r}"
        return out.getvalue()
    raise AssertionError(f"not refused: {why}")


def clean(client, public="france", typed=None, terminal=True, **options):
    """[typed]: the answer to the question, or a function of it; None: without --delete."""
    out = io.StringIO()
    before = len(client.log)

    class Terminal(io.StringIO):
        def isatty(self):
            return terminal

        def readline(self, *_):
            question = out.getvalue()
            return typed(question) if callable(typed) else typed + "\n"

    stdin, sys.stdin = sys.stdin, Terminal()
    try:
        with redirect_stdout(out):
            clean_map.clean(client, "bucket", public, delete=typed is not None,
                            now=client.now, **options)
    finally:
        sys.stdin = stdin
    return client.log[before:], out.getvalue()


def yes(question):
    return question.rpartition('Type "')[2].partition('"')[0] + "\n"


def proposed(out):
    """The keys to delete, of the list."""
    if "\nTo delete:\n" not in out:
        return []
    return [line.split()[0] for line in
            out.partition("\nTo delete:\n")[2].partition("\n\n")[0].splitlines()]


def equal(got, expected):
    assert got == expected, f"\n{got}\nnot\n{expected}"


# ---- deploy_map.py ----

def ids(*paths):
    return [map_files.Manifest(p.read_bytes(), p.stem).identity.hex() for p in paths]


def test_order(d):
    """Both, then each alone; what is uploaded, in which order; nothing again."""
    client = Client()
    map1 = make(d / "1", "france-20261201", "map", icons="a")
    routing1 = make(d / "1", "france-20261201", "routing")
    log, out = deploy(client, map1, routing1)
    assert "warning" not in out, out
    equal(log, ["data/france-20261201.rchunks", "data/france-20261201.001.rchunks",
                "data/france-20261201.rcellsidx",
                "data/france-20261201.chunks", "data/france-20261201.001.chunks",
                "data/france-20261201.mapidx",
                "data/icons-0cc175b9c0f1b6a8.txt",
                "data/france.regions.json", "data/france.places.json",
                "data/france.transit.json",
                "data/france.rcells", "data/france.map",
                "data/versions/france/france-20261201.rcells",
                "data/versions/france/france-20261201.map"])
    for key, o in client.objects.items():
        forever = key.startswith(("data/france-", "data/icons-"))
        equal((key, o["CacheControl"]),
              (key, deploy_map.FOREVER if forever else deploy_map.HOUR))
        equal((key, o.get("ContentEncoding")),
              (key, None if key.startswith("data/france-") else "br"))
    equal(map_files.brotli(client.objects["data/france.rcells"]["Body"], "-d"),
          routing1.read_bytes())
    log, out = deploy(client, map1, routing1)
    equal(log, [])
    assert "published already" in out, out

    # Both with patches; the order of the files does not depend on that of the arguments.
    map2 = make(d / "2", "france-20261222", "map", icons="b")
    routing2 = make(d / "2", "france-20261222", "routing", parts=1)
    patch(map1, map2)
    patch(routing1, routing2)
    a, b, r, s = ids(map1, map2, routing1, routing2)
    n = "data/france-20261222"
    expected = [
        f"{n}.rchunks", f"{n}.rcellsidx", f"{n}.chunks", f"{n}.001.chunks", f"{n}.mapidx",
        f"{n}.{s}.{r}.patches", f"{n}.{s}.{r}.001.patches",
        f"{n}.{a}.patches", f"{n}.{a}.001.patches",
        f"{n}.{s}.{r}.patchidx", f"{n}.{a}.patchidx",
        "data/icons-92eb5ffee6ae2fec.txt",
        "data/france.regions.json", "data/france.places.json", "data/france.transit.json",
        f"{n}.{s}.patchchain", f"{n}.{b}.patchchain",
        "data/france.rcells", "data/france.map",
        "data/versions/france/france-20261222.rcells",
        "data/versions/france/france-20261222.map"]
    before = dict(client.objects)
    log, out = deploy(client, map2, routing2, dry_run=True)
    equal(log, [])
    equal(client.objects, before)
    # What it says is what is done.
    said = [line.split()[0] for line in out.splitlines() if line.startswith("  data/")]
    equal(said, expected)
    log, out = deploy(client, map2, routing2)
    equal(log, expected)
    assert "warning" not in out, out
    equal([line.split()[0] for line in out.splitlines() if line.startswith("  data/")], expected)
    equal(client.objects[f"{n}.{b}.patchchain"]["CacheControl"], deploy_map.HOUR)

    # One alone: not the patches of the other, which are next to it with the same name.
    for one in (map1, map2), (routing1, routing2):
        alone = Client()
        deploy(alone, map1, routing1)
        log, _ = deploy(alone, one[1])
        ext = one[1].suffix
        other = {".map": ".rcells", ".rcells": ".map"}[ext]
        mine = [k for k in expected if k in log]
        equal(log, mine)
        assert f"data/france{ext}" in log and f"data/france{other}" not in log
        assert not any(k.endswith((map_files.DATA["routing" if ext == ".map" else "map"],
                                   other)) for k in log)
        kept = [k for k in log if ".patch" in k]
        equal(len(kept), 4)
        assert all((s in k) == (ext == ".rcells") for k in kept), kept

    # A version that comes back: only its manifests, whose copies take the new date.
    client.now += timedelta(days=1)
    log, out = deploy(client, map1, routing1)
    assert "no patches from france-20261222.map" in out, out
    equal(log[-4:], ["data/france.rcells", "data/france.map",
                     "data/versions/france/france-20261201.rcells",
                     "data/versions/france/france-20261201.map"])
    equal(len(log), 7)


def test_resume(d):
    """Cut at each file, then run again: the same bucket, the manifests after the rest."""
    maps = make(d / "1", "france-20261201", "map"), make(d / "2", "france-20261222", "map")
    packs = (make(d / "1", "france-20261201", "routing"),
             make(d / "2", "france-20261222", "routing"))
    patch(*maps)
    patch(*packs)
    whole = Client()
    deploy(whole, maps[0], packs[0])
    log, _ = deploy(whole, maps[1], packs[1])
    for k, key in enumerate(log):
        client = Client()
        deploy(client, maps[0], packs[0])
        client.fail_at = key
        try:
            deploy(client, maps[1], packs[1])
        except ConnectionError:
            pass
        done = client.log[-k:] if k else []
        equal(done, log[:k])
        client.fail_at = None
        again, _ = deploy(client, maps[1], packs[1])
        equal(again, log[k:])
        equal(client.objects, whole.objects)

    # A version that comes back, cut before the copy: its date is renewed by the next run.
    copy = "data/versions/france/france-20261201.map"
    client.now += timedelta(days=1)
    client.fail_at = copy
    try:
        deploy(client, maps[0])
    except ConnectionError:
        pass
    client.fail_at = None
    client.now += timedelta(days=1)
    equal(deploy(client, maps[0])[0], [copy])
    equal(deploy(client, maps[0])[0], [])


def test_missing_copy(d):
    """A run cut between the manifest and its copy, and never finished: the next version writes
    it. The same for the versions from before there were copies."""
    a, b, c = (make(d / v, f"france-{v}", "map") for v in ("20260601", "20260701", "20260801"))
    client = Client()
    client.now = datetime(2026, 6, 1, tzinfo=timezone.utc)
    deploy(client, a)
    deploy(client, b)
    copies = [f"data/versions/france/france-{v}.map" for v in ("20260601", "20260801")]
    # The first one comes back, without a new date.
    client.now = datetime(2026, 7, 1, tzinfo=timezone.utc)
    client.fail_at = copies[0]
    try:
        deploy(client, a)
    except ConnectionError:
        pass
    client.fail_at = None
    client.now = datetime(2026, 8, 1, tzinfo=timezone.utc)
    equal(deploy(client, c)[0][-3:], [copies[0], "data/france.map", copies[1]])
    client.now = NOW
    # The third is kept too, as the one before by its name.
    out = clean(client)[1]
    assert "france-20260601: the version before" in out and not proposed(out), out


def test_abandoned(d):
    """A run cut at any file and given up for another version, which was thus never served: the
    one before is still the last one served, however long ago."""
    first, second, third = (make(d / v, f"france-{v}", "map") for v in
                            ("20260601", "20260701", "20260801"))
    client = Client()
    client.now = datetime(2026, 6, 1, tzinfo=timezone.utc)
    deploy(client, first)
    log, _ = deploy(client, second)
    for key in log[:log.index("data/france.map") + 1]:
        client = Client()
        client.now = datetime(2026, 6, 1, tzinfo=timezone.utc)
        deploy(client, first)
        client.now = datetime(2026, 7, 1, tzinfo=timezone.utc)
        client.fail_at = key
        try:
            deploy(client, second)
        except ConnectionError:
            pass
        client.fail_at = None
        client.now = datetime(2026, 8, 1, tzinfo=timezone.utc)
        deploy(client, third)
        client.now = NOW
        _, out = clean(client)
        gone = proposed(out)
        assert not any("france-20260601" in k or "france-20260801" in k for k in gone), (key, gone)


def test_checks(d):
    """What is refused, before anything is uploaded."""
    client = Client()

    def bad(why, *paths, **options):
        return refused(why, deploy, client, *paths, **options)

    m = make(d / "a", "france-20261222", "map", icons="a")
    r = make(d / "a", "france-20261222", "routing")
    bad("after its date", make(d / "b", "france", "map"))
    bad("after its date", make(d / "b", "france-latest", "map"))
    bad("after its date", make(d / "b", "france-20261322", "map"))
    bad("does not name", make(d / "b", "france-20261222", "map", data_name="france.chunks"))
    for restrictions in False, True:
        bad("cch cell-split --name france-20261222",
            make(d / "b", "france-20261222", "routing", data_name="", restrictions=restrictions))
    bad("same kind", m, make(d / "b", "france-20261223", "map"))
    for public in "france-20261222", "a/b", "../x", "":
        bad("--as", m, public=public)
    wrong = d / "b" / "france-20261224.rcells"
    wrong.write_bytes(m.read_bytes())
    bad("not named .map", wrong)
    wrong.write_bytes(r.read_bytes()[:-1])
    bad("truncated", wrong)
    wrong.write_bytes(b"{}")
    bad("neither", wrong)
    for name in "france-20261222.001.chunks", "france-20261222.mapidx", next(
            (d / "a").glob("icons-*")).name:
        moved = (d / "a" / name).rename(d / "moved")
        bad("is missing", m)
        moved.rename(d / "a" / name)
    part = d / "a" / "france-20261222.001.rchunks"
    body = part.read_bytes()
    part.write_bytes(body + b"x")
    bad("bytes instead of", r)
    part.write_bytes(body)
    # The chain and its last step.
    old = make(d / "c", "france-20261201", "map")
    patch(old, m)
    a, b = ids(old, m)
    chain = d / "a" / f"france-20261222.{b}.patchchain"
    files = [f"france-20261222.{a}{x}" for x in
             (".patches", ".001.patches", ".patchidx")]
    for name in files:
        moved = (d / "a" / name).rename(d / "moved")
        bad("last step" if name.endswith("idx") else "is missing", m)
        moved.rename(d / "a" / name)
    index = d / "a" / files[-1]
    good = index.read_bytes()
    index.write_bytes(good[:8] + struct.pack("<I", 3) + good[12:])
    bad("of version 3", m)
    index.write_bytes(good)
    good = chain.read_bytes()
    chain.write_bytes(good[:-1])
    bad("not a chain", m)
    other = make(d / "c", "france-20261210", "map")
    patch(old, other)
    chain.write_bytes(next((d / "c").glob("france-20261210.*.patchchain")).read_bytes())
    bad("does not end at this version", m)
    chain.write_bytes(good)
    big, deploy_map.MAX_FILE = deploy_map.MAX_FILE, 100
    huge = make(d / "b", "france-20261225", "map", seed="x" * 100)
    bad("too large", huge)
    deploy_map.MAX_FILE = big
    equal(client.log, [])

    # Other contents under a name that is there, whichever: nothing at all is uploaded.
    deploy(client, m, r)
    before = dict(client.objects)
    for kind, name in ("map", "chunks"), ("routing", "rcellsidx"):
        again = make(d / "e", "france-20261222", kind, seed="another")
        bad("other contents", again)
    client.objects[f"data/{files[0]}"]["ETag"] = '"0"'
    bad("other contents", m)
    equal(client.objects, before)
    client.objects[f"data/{files[0]}"]["ETag"] = f'"{deploy_map.etag(d / "a" / files[0])}"'

    # The files of patches that are in the bucket only; the same data under another name.
    for name in files:
        (d / "a" / name).unlink()
    equal(deploy(client, m)[0], [])
    del client.objects[f"data/{files[1]}"]
    bad("last step", m)


def test_warnings(d):
    client = Client()
    m = [make(d / str(i), f"france-2026120{i + 1}", "map") for i in range(5)]
    deploy(client, m[0])
    _, out = deploy(client, m[1], dry_run=True)
    assert "no patches from france-20261201.map" in out, out
    assert "fetch whole every chunk" in out, out
    # A chain, but from a version that was not published.
    patch(m[1], m[2])
    log, out = deploy(client, m[2])
    assert "the chain has other versions" in out, out
    assert "data/france.map" in log
    # The next one: the step before is there.
    patch(m[2], m[3])
    _, out = deploy(client, m[3])
    assert "warning" not in out, out
    # Its patches gone from the bucket.
    patch(m[3], m[4])
    del client.objects[next(k for k in client.objects
                            if k.startswith("data/france-20261203.") and k.endswith(".patchidx"))]
    _, out = deploy(client, m[4])
    assert "browsers that hold a version from before this step" in out, out
    # Several earlier steps gone (e.g. after clean_map.py --patches-older-than): one warning.
    m5 = make(d / "5", "france-20261206", "map")
    patch(m[4], m5)
    del client.objects[next(k for k in client.objects
                            if k.startswith("data/france-20261204.") and k.endswith(".patchidx"))]
    _, out = deploy(client, m5)
    assert "2 earlier steps are not in the bucket" in out, out
    equal(out.count("warning:"), 1)
    # From a pack without a name to one that has one.
    client = Client()
    old = make(d / "old", "france", "routing", data_name="")
    for p in (d / "old").iterdir():
        client._put(f"data/{p.name}", p.read_bytes(), {})
    new = make(d / "new", "france-20261222", "routing")
    patch(old, new)
    log, out = deploy(client, new)
    assert "warning" not in out, out
    equal(log[-2], "data/france.rcells")
    assert "data/france.rchunks" in client.objects


def test_restrictions(d):
    """Turn restrictions (version 9), named, after a version without: published, then cleaned, as
    the others."""
    client = Client()
    versions = [make(d / str(i), f"france-2026{date}", "routing", restrictions=i > 0)
                for i, date in enumerate(("0601", "0701", "0801"))]
    equal([p.read_bytes()[8] for p in versions], [8, 9, 9])
    for old, new in zip([None, *versions], versions):
        if old:
            patch(old, new)
        client.now = NOW - timedelta(days=30 * (len(versions) + 1 - versions.index(new)))
        log, out = deploy(client, new)
        assert not old or "warning" not in out, out
        assert log.index("data/france.rcells") > max(
            log.index(f"data/{p.name}") for p in new.parent.glob("*.rc*") if p != new), log
        equal(client.bucket_get("data/france.rcells"), new.read_bytes())
    client.now = NOW
    _, out = clean(client)
    equal(data_only(proposed(out)), of("france-20260601", kinds=["routing"]))


def test_copied(d):
    """The same data under another name is copied within the bucket."""
    client = Client()
    deploy(client, make(d / "1", "france-20261201", "routing", seed="same"))
    _, out = deploy(client, make(d / "2", "france-20261202", "routing", seed="same"))
    assert "data/france-20261202.rchunks" in client.objects
    equal(out.count("copied from data/france-20261201."), 3)


# ---- clean_map.py ----

def release(client, d, date, *kinds, public="france", name=None, icons="a", patches=True,
            back=False):
    """Published on this date, with the patches from the version before."""
    client.now = datetime.strptime(date, "%Y%m%d").replace(tzinfo=timezone.utc)
    paths = []
    for kind in kinds or ("map", "routing"):
        path = make(d / (name or f"{public}-{date}"), name or f"{public}-{date}", kind,
                    icons=icons if kind == "map" else None)
        before = client.last.get((public, kind))
        if before and patches and not back:
            patch(before, path)
        client.last[public, kind] = path
        paths.append(path)
    deploy(client, *paths, public=public)


def bucket():
    client = Client()
    client.last = {}
    return client


def of(*names, kinds=("map", "routing")):
    """The data files of versions."""
    found = []
    for n in names:
        if "map" in kinds:
            found += [f"data/{n}.chunks", f"data/{n}.001.chunks", f"data/{n}.mapidx"]
        if "routing" in kinds:
            found += [f"data/{n}.rchunks", f"data/{n}.001.rchunks", f"data/{n}.rcellsidx"]
    return sorted(found)


def data_only(keys):
    return sorted(k for k in keys if not k.startswith((map_files.VERSIONS, "data/icons-")))


def test_clean(d):
    """Six releases, one of the map alone."""
    client = bucket()
    for i, date in enumerate(["20260701", "20260801", "20260901", "20261001", "20261120"]):
        release(client, d, date, icons=f"icons {i // 2}")
    release(client, d, "20261220", "map", icons="icons 2")
    client.now = NOW
    for name in "mystery.bin", "france.dempack", "notes/france-20260701.chunks", \
            "france-routes-20260701.chunks", "france-2026070.chunks", "francex-20260701.chunks", \
            "france-20260701.chunks.bak", "france-20260701.map.txt", "xfrance-20260701.chunks", \
            "france-20260701-old.chunks", "icons-0000000000000000.txt":
        client._put(f"data/{name}", name.encode(), {})
        client.objects[f"data/{name}"]["LastModified"] = NOW - timedelta(days=300)
    before = dict(client.objects)
    log, out = clean(client)
    equal((log, client.objects), ([], before))
    keys = proposed(out)
    # The map: 1220 now, 1120 before, 1001 until November 20, 34 days ago. The routing: 1120
    # now, 1001 before.
    equal(data_only(keys), sorted(
        of("france-20260701", "france-20260801", "france-20260901")
        + of("france-20261001", kinds=["map"])))
    icon = [f"data/icons-{hashlib.md5(f'icons {i}'.encode()).hexdigest()[:16]}.txt"
            for i in range(3)]
    equal([k for k in keys if "icons" in k], [icon[0], icon[1]])
    # The copies are the last.
    equal(keys[-7:], [f"data/versions/france/france-{v}" for v in (
        "20260701.map", "20260801.map", "20260901.map", "20261001.map",
        "20260701.rcells", "20260801.rcells", "20260901.rcells")])
    assert "nothing was deleted" in out, out
    unknown = out.partition("Kept, unknown")[2].partition("\n\n")[0]
    for name in "mystery.bin", "france.dempack", "notes/", "france-routes-", "france-2026070.", \
            "francex-", ".bak", ".map.txt", "xfrance-", "-old.", "icons-0000":
        assert name in unknown, f"{name}: {out}"
    # A longer time: that version of the map stays, and its icons.
    _, out = clean(client, days=35)
    equal(data_only(proposed(out)), of("france-20260701", "france-20260801", "france-20260901"))
    assert icon[0] in proposed(out) and icon[1] not in proposed(out)
    assert "served until 2026-11-20, less than 35 days ago" in out, out

    # Confirmations refused.
    for typed in "", "yes", "y", "delete", "delete 1 files of france", "delete france":
        refused("nothing was deleted", clean, client, typed=typed)
    refused("in a terminal", clean, client, typed=yes, terminal=False)
    refused("nothing was deleted", clean, client, typed=lambda _: "")
    equal(client.objects, before)

    # The bucket changes before the answer.
    def meanwhile(question):
        client.objects["data/france.map"] = client.objects[
            "data/versions/france/france-20260801.map"]
        return yes(question)

    refused("has changed", clean, client, typed=meanwhile)
    client.objects["data/france.map"] = before["data/france.map"]
    equal(client.objects, before)

    log, _ = clean(client, typed=yes)
    equal(log, [f"-{k}" for k in keys])
    equal(client.objects, {k: v for k, v in before.items() if k not in keys})
    _, out = clean(client)
    equal(proposed(out), [])
    assert "Nothing to delete" in out, out
    # What is left can still be published over.
    release(client, d, "20261224")
    clean(client, typed=yes)


def test_clean_days(d):
    """A version in service until lately stays, however old its files."""
    client = bucket()
    for date in "20260601", "20261222", "20261223":
        release(client, d, date, "map")
    client.now = NOW
    _, out = clean(client)
    equal(proposed(out), [])
    assert "france-20260601: served until 2026-12-22" in out, out
    _, out = clean(client, days=0)
    equal(data_only(proposed(out)), of("france-20260601", kinds=["map"]))


def test_clean_back(d):
    """A version that came back: the one before is the last served, not the last by name."""
    client = bucket()
    for date in "20260601", "20260701", "20260801":
        release(client, d, date, "map")
    release(client, d, "20260815", "map", name="france-20260601", back=True)
    client.now = NOW
    # 0601 is current, 0801 before it.
    _, out = clean(client)
    equal(data_only(proposed(out)), of("france-20260701", kinds=["map"]))
    release(client, d, "20260901", "map", patches=False)
    client.now = NOW
    # 0901 is current, 0601 before it, 0801 before it by its name.
    _, out = clean(client)
    equal(data_only(proposed(out)), of("france-20260701", kinds=["map"]))
    # Files of a version never published, more recent or not than the current one.
    for name, date in ("france-20260710", 7), ("france-20260905", 9):
        path = make(d / name, name, "map")
        for p in path.parent.glob("*.chunks"):
            client._put(f"data/{p.name}", p.read_bytes(), {})
            client.objects[f"data/{p.name}"]["LastModified"] = datetime(
                2026, date, 10, tzinfo=timezone.utc)
    _, out = clean(client)
    equal(data_only(proposed(out)), sorted(of("france-20260701", kinds=["map"]) + [
        "data/france-20260710.chunks", "data/france-20260710.001.chunks"]))
    assert "france-20260905: more recent than the current version" in out, out


def test_clean_no_copies(d):
    """Versions from before the copies, and the routing from before its names."""
    client = bucket()
    old = make(d / "old", "france", "routing", data_name="")
    client.now = datetime(2026, 6, 1, tzinfo=timezone.utc)
    for p in old.parent.iterdir():
        client._put(f"data/{p.name}", p.read_bytes(), {})
    client.last["france", "routing"] = old
    for i, date in enumerate(["20260701", "20260801", "20260901", "20261001"]):
        release(client, d, date, icons=f"i{i}")
        if i < 2:
            for k in [k for k in client.objects if k.startswith(map_files.VERSIONS)]:
                del client.objects[k]
    client.now = NOW
    _, out = clean(client)
    # The copies of 0801 were written when it was replaced. The icons of 0701, without a
    # manifest, are not known to be of this map.
    icons = [f"data/icons-{hashlib.md5(f'i{i}'.encode()).hexdigest()[:16]}.txt" for i in (0, 1)]
    equal(sorted(proposed(out)),
          sorted(of("france-20260701", "france-20260801") + of("france", kinds=["routing"])
                 + [f"data/versions/france/france-20260801{x}" for x in (".map", ".rcells")]
                 + icons[1:]))
    assert icons[0] in out.partition("unknown")[2].partition("To delete")[0], out
    # The routing without a name is in use as long as its manifest is.
    client.objects["data/france.rcells"] = {
        **client.objects["data/france.rcells"], "Body": old.read_bytes(),
        "ContentEncoding": None}
    _, out = clean(client)
    assert not any("rchunks" in k and "data/france." in k for k in proposed(out)), out
    # Nothing at all known of the versions of the routing without its manifest.
    del client.objects["data/france.rcells"]
    _, out = clean(client)
    assert not any("rc" in k for k in proposed(out)), out
    assert "the versions are not known" in out, out


def test_clean_shared_icons(d):
    """Icons that a version of another map may use, whose manifest is not known."""
    client = bucket()
    for date in "20260601", "20260701", "20260801":
        release(client, d, date, "map", icons="old" if date == "20260601" else "new")
        release(client, d, date, "map", public="spain",
                icons="old" if date < "20260801" else "new")
    client.now = NOW
    icons = f"data/icons-{hashlib.md5(b'old').hexdigest()[:16]}.txt"
    _, out = clean(client)
    assert icons not in proposed(out) and f"{icons}  " in out, out
    del client.objects["data/versions/spain/spain-20260601.map"]
    del client.objects["data/versions/spain/spain-20260701.map"]
    _, out = clean(client)
    equal(data_only(proposed(out)), of("france-20260601", kinds=["map"]))
    assert icons not in proposed(out), out
    assert "maybe of spain-20260601, spain-20260701" in out, out


def test_clean_two_maps(d):
    """Maps whose names begin alike, and maps that share data."""
    client = bucket()
    for date in "20260601", "20260701", "20260801", "20260901":
        release(client, d, date, icons=date)
        release(client, d, date, "map", public="france-routes", icons="routes " + date)
        release(client, d, date, name=f"france-{date}b", public="france")
        # Another public name for the data of the first.
        client.last.clear()
        paths = [d / f"france-{date}" / f"france-{date}{x}" for x in (".map", ".rcells")]
        deploy(client, *paths, public="lite")
    client.now = NOW
    olds = [f"france-{x}" for x in ("20260601", "20260601b", "20260701", "20260701b",
                                   "20260801", "20260801b")]
    # lite uses 0901 and 0801 before it; france 0901b, 0901 before it.
    _, out = clean(client)
    keys = proposed(out)
    # Named by the copies of lite: 0601, 0701, 0801.
    equal(data_only(keys), of(*olds[1::2]))
    assert not any("france-routes" in k for k in keys), keys
    assert "named by data/versions/lite/france-20260601.map" in out, out
    # lite's files are those of france, by their names: only the copies go.
    log, out = clean(client, public="lite", typed=yes)
    equal([k for k in log if not k.startswith("-data/versions/lite/")], [])
    assert "by its name of another map" in out or "named by" in out, out
    # Then france can let them go, but not what lite keeps.
    _, out = clean(client)
    equal(data_only(proposed(out)), of("france-20260601", "france-20260601b",
                                       "france-20260701", "france-20260701b",
                                       "france-20260801b"))
    _, out = clean(client, public="france-routes")
    equal(data_only(proposed(out)),
          of("france-routes-20260601", "france-routes-20260701", kinds=["map"]))
    # The one map only, without a routing of its own.
    assert "rchunks" not in out.partition("To delete:")[2], out


def test_clean_unreadable(d):
    """No list to delete without all the manifests."""
    client = bucket()
    for date in "20260601", "20260701", "20260801", "20260901":
        release(client, d, date)
        release(client, d, date, "map", public="spain")
    client.now = NOW
    assert proposed(clean(client)[1])
    good = dict(client.objects)
    body = good["data/france.map"]["Body"]
    plain = map_files.brotli(body, "-d")
    for key in "data/france.map", "data/france.rcells", "data/spain.map", \
            "data/versions/france/france-20260601.map", \
            "data/versions/spain/spain-20260701.map", "data/idf/paris.rcells":
        for bad in b"", b"garbage", body[:-3], plain[:-1], b"OSMRCMAN" + plain[8:], \
                b"XXXXMAP\0" + plain[8:]:
            for encoding in "br", None:
                client.objects[key] = {**good["data/france.map"], "Body": bad,
                                       "ContentEncoding": encoding}
                refused("nothing was deleted", clean, client, typed=yes)
        client.objects = dict(good)
    # The other kind under the name.
    client.objects["data/france.map"] = good["data/france.rcells"]
    refused("of another kind", clean, client, typed=yes)
    client.objects = dict(good)
    # A current version that is not whole; no version at all; a name that is not a map's.
    del client.objects["data/france-20260901.001.rchunks"]
    refused("not in the bucket", clean, client, typed=yes)
    client.objects = dict(good)
    refused("no data/italy.map", clean, client, public="italy", typed=yes)
    for name in "france-20260601", "", "..", "france/":
        refused("--map", clean, client, public=name, typed=yes)
    equal({k: v["Body"] for k, v in client.objects.items()},
          {k: v["Body"] for k, v in good.items()})


def test_clean_patches(d):
    """The steps go from the old end; what is left leads from each version to the newest."""
    client = bucket()
    dates = ["20250601", "20251001", "20260201", "20260601", "20260901", "20261201"]
    for date in dates:
        release(client, d, date)
    client.now = NOW
    _, out = clean(client)
    assert not any("patch" in k for k in proposed(out)), out
    _, out = clean(client, months=8)
    gone = [k for k in proposed(out) if "patch" in k]
    assert "map: 2 of the 5 steps" in out and "routing: 2 of the 5 steps" in out, out
    # For each kind, two steps of 4 files, and the chain to the first of their versions.
    equal(sorted({k[5:20] for k in gone}), ["france-20251001", "france-20260201"])
    equal(len(gone), 2 * (2 * 3 + 1))
    clean(client, typed=yes, months=8)
    for kind in "map", "routing":
        last = client.last["france", kind]
        m = map_files.Manifest(last.read_bytes(), last.stem)
        steps = map_files.read_chain(
            client.bucket_get(f"data/{map_files.chain_name(m)}"))
        for i, s in enumerate(steps):
            files = [k for k in client.objects if s.owns(k[len("data/"):])]
            equal(len(files), 0 if i < 2 else 3)
            equal(map_files.path(steps, s.old, m.identity), steps[i:])
    # Once more: nothing.
    _, out = clean(client, months=8)
    equal([k for k in proposed(out) if "patch" in k], [])
    # Never the last step, however old.
    client.now = NOW + timedelta(days=2000)
    _, out = clean(client, months=1)
    assert "map: 4 of the 5 steps" in out, out
    newest = [k for k in client.objects if "20261201" in k and "patch" in k]
    assert newest and not set(newest) & set(proposed(out))
    # Another map whose browsers use them.
    client.now = NOW + timedelta(days=2000)
    deploy(client, client.last["france", "map"], public="lite")
    _, out = clean(client, months=1)
    keys = [k for k in proposed(out) if "patches" in k]
    assert keys and all(len(k.split(".")[2]) == 32 for k in keys), keys  # the routing's
    # A chain that cannot be read.
    m = map_files.Manifest(client.last["france", "map"].read_bytes(), "x")
    client.objects[f"data/{map_files.chain_name(m)}"]["Body"] = b"garbage"
    refused("patchchain", clean, client, months=1, typed=yes)
    assert proposed(clean(client)[1]) is not None


def test_names(d):
    for name, base in {"france-20261222": "france", "france-20261222b": "france",
                       "france-routes-20261222": "france-routes", "france": None,
                       "france-20261322": None, "france-2026122": None,
                       "france-20261222bc": None, "france-20261222-b": None,
                       "a-20261201-20261222": "a-20261201", "-20261222": None,
                       "france.x-20261222": None}.items():
        equal((name, map_files.base_of(name)), (name, base))
    a, b = "0" * 32, "f" * 32
    for name, expected in {
            "f-20261222.chunks": ("f-20261222", "chunks", False),
            "f-20261222.012.rchunks": ("f-20261222", "rchunks", False),
            "f-20261222.12.rchunks": None, "f.mapidx": ("f", "mapidx", False),
            "f.001.mapidx": None, f"f.{a}.patches": ("f", "patches", True),
            f"f.{a}.{b}.003.patches": ("f", "patches", True),
            f"f.{a}.{b}.patchidx": ("f", "patchidx", True),
            f"f.{a}.patchchain": ("f", "patchchain", True),
            f"f.{a}.{b}.patchchain": None, "f.patches": None, f"f.{a[1:]}.patches": None,
            f"f.{a}.patches.tmp": None, "x/f.chunks": None, "f.map": None}.items():
        equal((name, map_files.split_name(name)), (name, expected))
    equal(map_files.part_name("a/f.chunks", 12), "a/f.012.chunks")


Client.bucket_get = lambda self, key: map_files.Bucket(self, "bucket").get(key)


def given(paths):
    """Real files: the versions of a map, of its routing."""
    client = Client()
    for path in paths:
        _, out = deploy(client, path)
        print(out, end="")
        client.now += timedelta(days=100)
    print(clean(client, months=2)[1])


for name, test in list(globals().items()):
    if name.startswith("test_"):
        with tempfile.TemporaryDirectory() as folder:
            test(Path(folder))
        print(f"ok: {name[5:]}")
if sys.argv[1:]:
    given([Path(p) for p in sys.argv[1:]])
