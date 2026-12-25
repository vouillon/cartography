#!/usr/bin/env python3
"""List the old versions of a map in the bucket, and remove their data. Deleted is for ever.

  python3 web/clean_map.py --map france --profile cloudflare            # only lists
  python3 web/clean_map.py --map france --profile cloudflare --delete   # lists, asks, deletes

Of the versions of data/france.map, and apart from them of those of data/france.rcells, it keeps
the current one, the one before, those published after the current one, and those that were still
served in the last --days days: open pages and the manifests that browsers have stored may use
them. The bucket tells when a file was uploaded, not when it was last used.

The data of the others (chunks and their parts, indexes, icons) is to be removed; never the
patches, which are small and serve the browsers of all the versions before. With
--patches-older-than MONTHS, those of the oldest steps of the chain too: browsers with regions of
a version from before what remains will fetch whole chunks to update them.

A version is known by the copy of its manifest that deploy_map.py leaves in
data/versions/france/, dated when it was published, or else by the names of its files,
france-20261222.*, dated when they were uploaded, or france.* without a date. In this second case
an upload that was given up looks like a version that was served: check in the list that "the
version before" is the right one. Nothing is removed
that any other manifest in the bucket names, of any map, nor what is not known to be of this map.
If any manifest cannot be read, or if what is known does not hold together, it stops.

Needs what deploy_map.py needs. A program of its own, so that the one used for each release,
with the same credentials, has no code that deletes.
"""

import argparse
from collections import defaultdict
from datetime import datetime, timedelta, timezone
import os
from pathlib import PurePosixPath
import sys

import map_files
from map_files import DATA, INDEX, MANIFEST, MAP, ROUTING, VERSIONS, Unreadable

MONTH = timedelta(days=30.44)
KINDS = (MAP, ROUTING)


def day(date):
    return date.strftime("%Y-%m-%d")


def size_text(n):
    for unit in ("bytes", "kB", "MB", "GB"):
        if n < 1000 or unit == "GB":
            return f"{n:,.0f} {unit}" if unit == "bytes" else f"{n:,.1f} {unit}"
        n /= 1000


class Version:
    def __init__(self, kind, stem):
        self.kind, self.stem = kind, stem
        self.copy = None  # the key of the copy of its manifest
        self.manifest = None
        self.keys = set()  # its data, without the icons
        self.reason = None  # why it is kept


class Plan:
    """What to keep and what to delete: nothing is written here."""

    def __init__(self, bucket, public, *, days=30, months=None, now=None):
        self.bucket, self.public = bucket, public
        self.now = now or datetime.now(timezone.utc)
        self.days, self.months = days, months
        self.objects = bucket.list()
        self.delete = {}  # key: why, in the order to delete them
        self.kept = {}  # files of this map: why
        self.notes = []
        self.read_manifests()
        self.versions = {kind: self.find_versions(kind) for kind in KINDS}
        for kind in KINDS:
            self.choose(kind)
        self.plan_data()
        if months is not None:
            self.plan_patches()
        self.classify()

    def date(self, key):
        return self.objects[key]["LastModified"]

    def size(self, keys):
        return sum(self.objects[k]["Size"] for k in keys)

    def read_manifests(self):
        """Those that serve maps, by key; the copies of the versions, by key and map. All must be
        read: what one of them names is not to be deleted."""
        self.manifests, self.copies = {}, {}
        for key in self.objects:
            if PurePosixPath(key).suffix not in MANIFEST.values():
                continue
            if key.startswith(VERSIONS):
                owner, _, name = key[len(VERSIONS):].partition("/")
                m = self.bucket.manifest(key)
                if not name or "/" in name or m.stem != PurePosixPath(name).stem:
                    raise Unreadable(f"{key}: not the copy of a version")
                self.copies[key] = (owner, m)
            else:
                self.manifests[key] = self.bucket.manifest(key)
        self.current = {kind: self.manifests[key] for kind in KINDS
                        if (key := f"data/{self.public}{MANIFEST[kind]}") in self.manifests}
        if not self.current:
            raise Unreadable(f"no data/{self.public}.map nor data/{self.public}.rcells")
        for kind, m in self.current.items():
            for name in m.names():
                if f"data/{name}" not in self.objects:
                    raise Unreadable(f"data/{self.public}{MANIFEST[kind]} names data/{name}, "
                                     "which is not in the bucket")

    def named_by(self, key, manifest):
        """The keys that a manifest names, next to it."""
        folder = "data" if key.startswith(VERSIONS) else str(PurePosixPath(key).parent)
        return {f"{folder}/{name}" for name in manifest.names()}

    def other_map(self, stem):
        """Another map of the bucket which files of this name are of."""
        base = map_files.base_of(stem) or stem
        return base != self.public and any(
            f"data/{base}{ext}" in self.manifests for ext in MANIFEST.values())

    def find_versions(self, kind):
        """By the stem of their data. Of france, france-20261222.* and france-20261222b.*, but
        neither france-routes-20261222.* nor france2.*."""
        found = {}

        def version(stem):
            return found.setdefault(stem, Version(kind, stem))

        extensions = (DATA[kind][1:], INDEX[kind][1:])
        for key in self.objects:
            name = map_files.split_name(key[len("data/"):])
            if name and name[1] in extensions:
                stem = name[0]
                if stem == self.public or map_files.base_of(stem) == self.public:
                    version(stem).keys.add(key)
        for key, (owner, m) in self.copies.items():
            if owner == self.public and m.kind == kind:
                v = version(m.stem)
                v.copy, v.manifest = key, m
                v.keys |= {k for k in self.named_by(key, m) if k in self.objects
                           and PurePosixPath(k).suffix[1:] in extensions}
        if kind in self.current:
            m = self.current[kind]
            v = version(m.stem)
            v.manifest = m
        return found

    def published(self, v):
        if v.copy:
            return self.date(v.copy)
        return max(map(self.date, v.keys))

    def choose(self, kind):
        """Sets [reason] on the versions to keep, and says when the others stopped being served."""
        versions = self.versions[kind]
        if kind not in self.current:
            for v in versions.values():
                v.reason = f"no data/{self.public}{MANIFEST[kind]}: the versions are not known"
            return
        current = versions[self.current[kind].stem]
        since = self.date(f"data/{self.public}{MANIFEST[kind]}")
        current.reason = "the current version"
        # The order of publication, which is not that of the names if a version came back.
        others = sorted((v for v in versions.values() if v is not current),
                        key=lambda v: (self.published(v), v.stem))
        before = []
        for v in others:
            if self.published(v) > since:
                v.reason = "more recent than the current version"
            else:
                before.append(v)
        # The one before. The copies say that a version was served: files alone may be of one
        # that never was; then both are kept, and so is the one before by its name.
        candidates = before[-1:] + [v for v in before if v.copy][-1:]
        by_name = sorted((v for v in before if v.stem < current.stem), key=lambda v: v.stem)
        for v in candidates + by_name[-1:]:
            v.reason = "the version before"
        recent = self.now - timedelta(days=self.days)
        for i, v in enumerate(before):
            # Served until the next one was. Of the next with files here and the next that was
            # surely served (it has a copy, or is the current one), the later.
            after = before[i + 1:]
            served = [self.published(w) for w in after if w.copy] + [since]
            v.until = max([served[0], *(self.published(w) for w in after[:1])])
            uploaded = max([*map(self.date, v.keys), self.published(v)])
            if v.reason is None and v.until > recent:
                v.reason = f"served until {day(v.until)}, less than {self.days} days ago"
            if v.reason is None and uploaded > recent:
                v.reason = f"uploaded on {day(uploaded)}, less than {self.days} days ago"

    def plan_data(self):
        dropped = [v for kind in KINDS for v in self.versions[kind].values() if not v.reason]
        copies = {v.copy for v in dropped if v.copy}
        self.protected = defaultdict(list)
        for key, m in [*self.manifests.items(),
                       *((k, m) for k, (_, m) in self.copies.items() if k not in copies)]:
            for name in self.named_by(key, m):
                self.protected[name].append(key)
        # The icons of a version are only known from its manifest, and maps share them.
        manifests = [m for _, m in self.copies.values()] + list(self.manifests.values())
        known = {m.stem for m in manifests if m.kind == MAP} | {v.stem for v in dropped}
        names = [map_files.split_name(key[len("data/"):]) for key in self.objects]
        unknown = sorted(
            stem for stem in {n[0] for n in names if n and n[1] in ("chunks", "mapidx")} - known
            if (map_files.base_of(stem) or stem) == self.public or self.other_map(stem))
        for v in dropped:
            why = f"data of {v.stem}, served until {day(v.until)}"
            for key in sorted(v.keys):
                self.propose(key, why, PurePosixPath(key).name.split(".")[0])
            icons = v.manifest.icons if v.manifest else None
            if icons and f"data/{icons}" in self.objects:
                if unknown:
                    self.kept.setdefault(f"data/{icons}", "icons, maybe of "
                                         f"{', '.join(unknown)}, whose manifest is not here")
                else:
                    self.propose(f"data/{icons}", f"icons of {v.stem}", None)
        # The copies last: until then they tell what is left of a version.
        for v in dropped:
            if v.copy:
                self.delete[v.copy] = f"the manifest of {v.stem}, for this program only"

    def propose(self, key, why, stem):
        if key in self.protected:
            self.kept[key] = "named by " + ", ".join(self.protected[key])
        elif stem and self.other_map(stem):
            self.kept[key] = "by its name of another map: clean that one"
        else:
            self.delete[key] = why

    def plan_patches(self):
        limit = self.now - self.months * MONTH
        others = []
        for key, m in self.manifests.items():
            if key not in {f"data/{self.public}{ext}" for ext in MANIFEST.values()}:
                others += self.chain(m, PurePosixPath(key).parent) or []
        for kind, m in self.current.items():
            steps = self.chain(m, "data")
            if steps is None:
                self.notes.append(f"{kind}: no chain of patches for the current version: "
                                  "no patches removed")
                continue

            def old(step):
                files = [k for k in self.objects if step.owns(k[len("data/"):])]
                return all(self.date(k) < limit for k in files)

            # From the old end, and never the last step.
            n = 0
            while n < len(steps) - 1 and old(steps[n]):
                n += 1
            # A browser takes the fewest steps, which may be older ones if a version came back.
            while n and any(s in steps[:n] for left in steps[n:]
                            for s in map_files.path(steps, left.old, m.identity) or []):
                n -= 1
            gone, left = steps[:n], steps[n:]
            versions = {s.new for s in left} | {s.old for s in left}
            for step in gone:
                files = sorted(k for k in self.objects if step.owns(k[len("data/"):])
                               and not any(s.owns(k[len("data/"):]) for s in left + others))
                # The indexes first: without one, a browser does without the patches.
                for key in sorted(files, key=lambda k: not k.endswith(".patchidx")):
                    self.delete[key] = (f"patches to {step.new.hex()[:8]}, "
                                        f"step {steps.index(step) + 1} of {len(steps)}")
                if step.new not in versions:
                    for key in self.objects:
                        if (key.endswith(f".{step.new.hex()}.patchchain")
                                and self.of_this_map(key) and self.date(key) < limit):
                            self.delete[key] = "the chain of a version whose patches go"
            self.notes.append(f"{kind}: {len(gone)} of the {len(steps)} steps of the chain "
                              f"older than {day(limit)}, from its old end")
        # Moved after the copies otherwise.
        copies = [k for k in self.delete if k.startswith(VERSIONS)]
        for key in copies:
            self.delete[key] = self.delete.pop(key)

    def chain(self, manifest, folder):
        key = f"{folder}/{map_files.chain_name(manifest)}"
        if key not in self.objects:
            return None
        try:
            return map_files.read_chain(self.bucket.get(key))
        except Unreadable as e:
            raise Unreadable(f"{key}: {e}") from None

    def of_this_map(self, key):
        name = map_files.split_name(key[len("data/"):])
        return bool(name) and (
            name[0] == self.public or map_files.base_of(name[0]) == self.public
            or (any(name[0] in self.versions[kind] for kind in KINDS)
                and not self.other_map(name[0])))

    def classify(self):
        """Why each of the other files stays; those not understood apart."""
        self.others, self.unknown = defaultdict(list), []
        mine = {k: v for kind in KINDS for v in self.versions[kind].values() for k in v.keys}
        own = {f"data/{self.public}{ext}" for ext in
               (*MANIFEST.values(), ".regions.json", ".places.json", ".transit.json")}
        for key in self.objects:
            if key in self.delete or key in self.kept:
                continue
            name = map_files.split_name(key[len("data/"):])
            if key in own:
                self.kept[key] = "served under the name of the map"
            elif key in mine and mine[key].reason:
                self.kept[key] = f"{mine[key].stem}: {mine[key].reason}"
            elif name and name[2] and self.of_this_map(key):
                self.kept[key] = "patches"
            elif key.startswith(f"{VERSIONS}{self.public}/"):
                self.kept[key] = "manifests of the versions kept"
            elif any(k in own or k.startswith(f"{VERSIONS}{self.public}/")
                     for k in self.protected.get(key, [])):
                self.kept[key] = "icons of the versions kept"
            elif key in self.manifests or key in self.copies:
                self.others["manifests of other maps"].append(key)
            elif key in self.protected:
                names = [k for k in self.protected[key] if not k.startswith(VERSIONS)]
                self.others["named by " + (names or self.protected[key])[0]].append(key)
            else:
                self.unknown.append(key)

    def show(self):
        def line(key, why):
            o = self.objects[key]
            print(f"  {key}  {size_text(o['Size'])}  {day(o['LastModified'])}  {why}")

        def group(title, keys):
            dates = sorted(map(self.date, keys))
            print(f"  {title}: {len(keys)} file{'s' * (len(keys) > 1)}, "
                  f"{size_text(self.size(keys))}, uploaded {day(dates[0])}"
                  + (f" to {day(dates[-1])}" if day(dates[0]) != day(dates[-1]) else ""))

        print(f"data/ of {self.bucket.name}: {len(self.objects)} files, "
              f"{size_text(self.size(self.objects))}")
        print("The dates are those of the uploads: when a file was last used is not known.")
        print(f"\nKept, of {self.public}:")
        whys = defaultdict(list)
        for key, why in self.kept.items():
            whys[why].append(key)
        for why, keys in sorted(whys.items()):
            if why.startswith(("named by", "by its name", "icons, maybe")):
                for key in sorted(keys):
                    line(key, why)
            else:
                group(why, keys)
        if self.others:
            print("\nKept, of other maps:")
            for why, keys in sorted(self.others.items()):
                group(why, keys)
        if self.unknown:
            print("\nKept, unknown (named by no manifest, and not by their names of "
                  f"{self.public}):")
            for key in sorted(self.unknown):
                line(key, "")
        for note in self.notes:
            print(f"\n{note}")
        if self.delete:
            print("\nTo delete:")
            for key, why in self.delete.items():
                line(key, why)
            print(f"\n{len(self.delete)} files to delete, {size_text(self.size(self.delete))}; "
                  f"{len(self.objects) - len(self.delete)} to keep, "
                  f"{size_text(self.size(self.objects) - self.size(self.delete))}")
        else:
            print("\nNothing to delete")


def confirm(question, answer):
    if not sys.stdin.isatty():
        sys.exit("--delete asks for a confirmation in a terminal: nothing was deleted")
    try:
        return input(question).strip() == answer
    except EOFError:
        return False


def clean(client, bucket_name, public, *, days=30, months=None, delete=False, now=None):
    if not map_files.is_public(public):
        sys.exit(f"--map {public}: not the public name of a map")
    if days < 0 or (months is not None and months <= 0):
        sys.exit("--days: 0 or more; --patches-older-than: more than 0")
    bucket = map_files.Bucket(client, bucket_name)

    def plan():
        try:
            return Plan(bucket, public, days=days, months=months, now=now)
        except Unreadable as e:
            sys.exit(f"{e}\nnothing was deleted: without it, what is used is not known")

    p = plan()
    p.show()
    if not p.delete:
        return
    if not delete:
        print("nothing was deleted (--delete)")
        return
    answer = f"delete {len(p.delete)} files of {public}"
    if not confirm(f'\nThey cannot be recovered. Type "{answer}" to delete them: ', answer):
        sys.exit("nothing was deleted")
    # A version may have been published while the list was read.
    again = plan()
    if ([(k, again.objects[k]["ETag"]) for k in again.delete]
            != [(k, p.objects[k]["ETag"]) for k in p.delete]):
        sys.exit("the bucket has changed since it was listed: nothing was deleted, start again")
    for key in p.delete:
        print(f"  deleting {key}", flush=True)
        client.delete_object(Bucket=bucket_name, Key=key)
    print(f"{len(p.delete)} files deleted")


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--map", required=True, help="the public name: data/MAP.map, data/MAP.rcells")
    ap.add_argument("--days", type=int, default=30, metavar="N",
                    help="keep the versions served or uploaded in the last N days (30)")
    ap.add_argument("--patches-older-than", type=float, metavar="MONTHS",
                    help="also remove the patches of the steps older than that, from the old "
                    "end of the chain")
    ap.add_argument("--delete", action="store_true",
                    help="after the list, ask for a confirmation and delete")
    ap.add_argument("--bucket", default="map-vouillon-org")
    ap.add_argument("--endpoint", default=os.environ.get("R2_ENDPOINT"))
    ap.add_argument("--profile", help="AWS credentials profile")
    args = ap.parse_args()
    clean(map_files.connect(args), args.bucket, args.map, days=args.days,
          months=args.patches_older_than, delete=args.delete)


if __name__ == "__main__":
    main()
