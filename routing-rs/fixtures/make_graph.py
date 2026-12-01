#!/usr/bin/env python3
"""Test-fixture generator: a rough car road graph from an OSM PBF extract.

THROWAWAY. The real graph extraction is an engine query in OCaml (PLAN.md
M7). This only exists to give the CCH tests a realistic graph.

    make_graph.py [--all] INPUT.osm.pbf OUTPUT.graph

Needs `osmium` on PATH. Vertices are nodes used twice or more by the
selected ways, or at a way end; ways are cut into edges at vertices.
Edge attributes: `length_dm` (haversine, decimetres) and `time_ds` (travel
time at a per-class speed or numeric maxspeed, deciseconds). One-way roads
(oneway=yes/1/true/-1, roundabouts, motorways) get a single direction.
Writes the OSMGRAPH format documented in cch/src/graph.rs.
"""

import math
import re
import struct
import subprocess
import sys

SPEED = {  # km/h
    "motorway": 110, "motorway_link": 60, "trunk": 90, "trunk_link": 50,
    "primary": 70, "primary_link": 45, "secondary": 60, "secondary_link": 40,
    "tertiary": 50, "tertiary_link": 35, "unclassified": 40, "residential": 30,
    "living_street": 10, "service": 15, "road": 30,
}

SKIP = {"proposed", "construction", "abandoned", "platform", "razed", "disused", "no"}
ALL = False

ESC = re.compile(r"%([0-9a-fA-F]+)%")


def unescape(s):
    return ESC.sub(lambda m: chr(int(m.group(1), 16)), s)


def tags_of(field):
    tags = {}
    if field:
        for kv in field.split(","):
            k, _, v = kv.partition("=")
            tags[unescape(k)] = unescape(v)
    return tags


def haversine_m(lon1, lat1, lon2, lat2):
    r = 6371008.8
    p1, p2 = math.radians(lat1), math.radians(lat2)
    dp, dl = p2 - p1, math.radians(lon2 - lon1)
    a = math.sin(dp / 2) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2) ** 2
    return 2 * r * math.asin(math.sqrt(a))


def read(pbf):
    cmd = ["osmium", "tags-filter", "-f", "opl", "-o", "-", pbf, "w/highway"]
    out = subprocess.run(cmd, check=True, capture_output=True, text=True).stdout
    coords, ways = {}, []
    for line in out.splitlines():
        fields = line.split(" ")
        kind = fields[0][0]
        if kind == "n":
            x = y = None
            for f in fields[1:]:
                if f.startswith("x") and len(f) > 1:
                    x = float(f[1:])
                elif f.startswith("y") and len(f) > 1:
                    y = float(f[1:])
            if x is not None and y is not None:
                coords[int(fields[0][1:])] = (x, y)
        elif kind == "w":
            tags, refs = {}, []
            for f in fields[1:]:
                if f.startswith("T"):
                    tags = tags_of(f[1:])
                elif f.startswith("N") and len(f) > 1:
                    refs = [int(r[1:]) for r in f[1:].split(",")]
            hw = tags.get("highway")
            if (hw not in SPEED and not (ALL and hw and hw not in SKIP)) or tags.get("area") == "yes" or tags.get("access") in ("no", "private"):
                continue
            ways.append((tags, refs))
    return coords, ways


def build(coords, ways):
    # Split ways at nodes without coordinates (outside the extract).
    runs = []
    for tags, refs in ways:
        run = []
        for r in refs + [None]:
            if r is not None and r in coords:
                run.append(r)
            else:
                if len(run) >= 2:
                    runs.append((tags, run))
                run = []
    uses = {}
    for _, run in runs:
        for r in run:
            uses[r] = uses.get(r, 0) + 1
    vertex = set(r for r, c in uses.items() if c >= 2)
    for _, run in runs:
        vertex.add(run[0])
        vertex.add(run[-1])
    ids = {osm: i for i, osm in enumerate(sorted(vertex))}
    edges = []  # (tail, head, length_dm, time_ds)
    for tags, run in runs:
        hw = tags["highway"]
        speed = SPEED.get(hw, 5)
        ms = tags.get("maxspeed", "")
        if ms.isdigit() and int(ms) > 0:
            speed = int(ms)
        ow = tags.get("oneway", "")
        if ow in ("yes", "1", "true"):
            fwd, bwd = True, False
        elif ow == "-1":
            fwd, bwd = False, True
        elif ow == "no":
            fwd, bwd = True, True
        elif tags.get("junction") in ("roundabout", "circular") or hw == "motorway":
            fwd, bwd = True, False
        else:
            fwd, bwd = True, True
        start, length = run[0], 0.0
        for a, b in zip(run, run[1:]):
            length += haversine_m(*coords[a], *coords[b])
            if b in vertex:
                dm = round(length * 10)
                ds = round(length / (speed / 3.6) * 10)
                u, v = ids[start], ids[b]
                if fwd:
                    edges.append((u, v, dm, ds))
                if bwd:
                    edges.append((v, u, dm, ds))
                start, length = b, 0.0
    order = sorted(vertex)
    lon = [round(coords[o][0] * 1e7) for o in order]
    lat = [round(coords[o][1] * 1e7) for o in order]
    edges.sort(key=lambda e: e[0])  # stable: keeps way order within a tail
    return len(order), edges, lon, lat


def write(path, n, edges, lon, lat):
    first_out = [0] * (n + 1)
    for u, *_ in edges:
        first_out[u + 1] += 1
    for i in range(n):
        first_out[i + 1] += first_out[i]
    sections = [
        ("first_out", 4, "I", first_out),
        ("head", 4, "I", [e[1] for e in edges]),
        ("lon", 5, "i", lon),
        ("lat", 5, "i", lat),
        ("edge:length_dm", 4, "I", [e[2] for e in edges]),
        ("edge:time_ds", 4, "I", [e[3] for e in edges]),
    ]
    align = lambda x: (x + 63) // 64 * 64
    pos = align(32 + 48 * len(sections))
    offsets = []
    for _, _, fmt, data in sections:
        offsets.append(pos)
        pos = align(pos + 4 * len(data))
    file_len = offsets[-1] + 4 * len(sections[-1][3])
    out = bytearray(b"OSMGRAPH" + struct.pack("<IIQQ", 1, len(sections), file_len, 0))
    for (name, code, _, data), off in zip(sections, offsets):
        out += name.encode().ljust(24, b"\0") + struct.pack("<IIQQ", code, 0, off, len(data))
    for (_, _, fmt, data), off in zip(sections, offsets):
        out += b"\0" * (off - len(out))
        out += struct.pack("<%d%s" % (len(data), fmt), *data)
    assert len(out) == file_len
    with open(path, "wb") as f:
        f.write(out)


def main():
    global ALL
    args = sys.argv[1:]
    if args and args[0] == "--all":
        ALL, args = True, args[1:]
    pbf, path = args
    coords, ways = read(pbf)
    n, edges, lon, lat = build(coords, ways)
    write(path, n, edges, lon, lat)
    print(f"{path}: {n} nodes, {len(edges)} edges from {len(ways)} ways")


main()
