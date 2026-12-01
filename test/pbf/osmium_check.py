#!/usr/bin/env python3
"""Cross-check of pbf_stats against osmium (osmium-tool).

Usage: osmium_check.py OSMIUM FILE.osm.pbf

Prints statistics lines in the format of pbf_stats, computed from:
  - `osmium fileinfo -e -j FILE`: counts, min/max ids, data bbox, ordering;
  - `osmium cat -f opl FILE`: everything else (tags, refs, members, roles,
    coordinates, id checksums), parsed from the OPL text.
Lines computed both ways appear twice. The caller checks that each line
printed here appears verbatim in the pbf_stats output.
"""

import json
import re
import subprocess
import sys
import zlib

MASK64 = (1 << 64) - 1
ESCAPE = re.compile(r"%([0-9a-fA-F]+)%")


def signed64(v):
    v &= MASK64
    return v - (1 << 64) if v >> 63 else v


def unescape(s):
    """OPL escapes: %<hex code point>%."""
    return ESCAPE.sub(lambda m: chr(int(m.group(1), 16)), s).encode("utf-8")


def fixed7(s):
    """A decimal coordinate as an integer number of 1e-7 degrees, exactly."""
    neg = s.startswith("-")
    if neg:
        s = s[1:]
    whole, _, frac = s.partition(".")
    v = int(whole or "0") * 10**7 + int((frac + "0000000")[:7])
    return -v if neg else v


def degrees_to_fixed7(x):
    return int(round(x * 1e7))


class Acc:
    def __init__(self):
        self.n = 0
        self.min = None
        self.max = None
        self.xor = 0
        self.sum = 0

    def add(self, v):
        self.n += 1
        self.min = v if self.min is None else min(self.min, v)
        self.max = v if self.max is None else max(self.max, v)
        self.xor ^= v & MASK64
        self.sum = (self.sum + v) & MASK64


class Kind:
    def __init__(self):
        self.ids = Acc()
        self.tagged = 0
        self.tags = 0
        self.crc = 0


def main(osmium, path):
    out = []
    p = out.append

    info = json.loads(subprocess.run(
        [osmium, "fileinfo", "-e", "-j", path],
        check=True, capture_output=True, text=True).stdout)
    data = info["data"]
    for kind in ("nodes", "ways", "relations"):
        p("%s.count: %d" % (kind, data["count"][kind]))
        if data["count"][kind] > 0:
            p("%s.id_min: %d" % (kind, data["minid"][kind]))
            p("%s.id_max: %d" % (kind, data["maxid"][kind]))
    if data["count"]["nodes"] > 0:
        lon_min, lat_min, lon_max, lat_max = data["bbox"]
        p("nodes.lon_min: %d" % degrees_to_fixed7(lon_min))
        p("nodes.lon_max: %d" % degrees_to_fixed7(lon_max))
        p("nodes.lat_min: %d" % degrees_to_fixed7(lat_min))
        p("nodes.lat_max: %d" % degrees_to_fixed7(lat_max))
    if data["objects_ordered"]:
        p("order: ok")
    boxes = info["header"]["boxes"]
    if len(boxes) == 1:
        # osmium: (left, bottom, right, top) in degrees; pbf_stats: left
        # right top bottom in nanodegrees.
        left, bottom, right, top = (int(round(x * 1e9)) for x in boxes[0])
        p("header.bbox: %d %d %d %d" % (left, right, top, bottom))
    if "Sort.Type_then_ID" in info["header"]["option"].values():
        p("header.sort_type_then_id: yes")

    kinds = {"n": Kind(), "w": Kind(), "r": Kind()}
    lon, lat, refs, members = Acc(), Acc(), Acc(), Acc()
    member_kinds = {"n": 0, "w": 0, "r": 0}
    role_crc = 0
    proc = subprocess.Popen([osmium, "cat", "-f", "opl", path],
                            stdout=subprocess.PIPE, text=True,
                            encoding="utf-8")
    for line in proc.stdout:
        fields = line.rstrip("\n").split(" ")
        t = fields[0][0]
        k = kinds[t]
        k.ids.add(int(fields[0][1:]))
        for f in fields[1:]:
            tag, val = f[0], f[1:]
            if tag == "T" and val:
                k.tagged += 1
                for kv in val.split(","):
                    key, _, value = kv.partition("=")
                    k.tags += 1
                    k.crc = (k.crc + zlib.crc32(
                        unescape(key) + b"\0" + unescape(value))) & MASK64
            elif tag == "x" and t == "n":
                lon.add(fixed7(val))
            elif tag == "y" and t == "n":
                lat.add(fixed7(val))
            elif tag == "N" and val:
                for r in val.split(","):
                    refs.add(int(r[1:]))
            elif tag == "M" and val:
                for m in val.split(","):
                    ref, _, role = m.partition("@")
                    member_kinds[ref[0]] += 1
                    members.add(int(ref[1:]))
                    role_crc = (role_crc + zlib.crc32(unescape(role))) & MASK64
    if proc.wait() != 0:
        raise SystemExit("osmium cat failed")

    for t, name in (("n", "nodes"), ("w", "ways"), ("r", "relations")):
        k = kinds[t]
        p("%s.count: %d" % (name, k.ids.n))
        p("%s.tagged: %d" % (name, k.tagged))
        p("%s.tags: %d" % (name, k.tags))
        p("%s.tags_crc_sum: %d" % (name, k.crc))
        p("%s.id_xor: %d" % (name, signed64(k.ids.xor)))
        p("%s.id_sum: %d" % (name, signed64(k.ids.sum)))
    for name, a in (("lon", lon), ("lat", lat)):
        p("nodes.%s_xor: %d" % (name, signed64(a.xor)))
        p("nodes.%s_sum: %d" % (name, signed64(a.sum)))
    p("ways.refs: %d" % refs.n)
    p("ways.refs_xor: %d" % signed64(refs.xor))
    p("ways.refs_sum: %d" % signed64(refs.sum))
    p("relations.members: %d" % members.n)
    p("relations.members.node: %d" % member_kinds["n"])
    p("relations.members.way: %d" % member_kinds["w"])
    p("relations.members.relation: %d" % member_kinds["r"])
    p("relations.members_xor: %d" % signed64(members.xor))
    p("relations.members_sum: %d" % signed64(members.sum))
    p("relations.roles_crc_sum: %d" % role_crc)
    sys.stdout.write("\n".join(out) + "\n")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.stderr.write(__doc__)
        sys.exit(2)
    main(sys.argv[1], sys.argv[2])
