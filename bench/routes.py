#!/usr/bin/env python3
"""Distance and duration of a fixed set of real routes, for one or several routing packs.

    python3 bench/routes.py luxembourg|paris|canary|liechtenstein PACK.routing...
        [--cch routing-rs/target/release/cch] [--dem FILE.dempack] [--dem-tool dem]
        [--roads FILE.geojsonseq] [--modes car,bike,foot]

Compares builds of the same extract (`osmq routing-pack`) before and after a change of the
metrics; bench/m10-france.md, "Realistic times", "Slopes in the travel times", "Three
profiles by bicycle" and "Turn restrictions", has its results. The routes by bicycle are given for each profile (the
only one of an older pack stands for all three). With --dem, also the climb and the descent
of each route, computed from the pack as the panel of the route does
(web/elevation_profile.ml), at zoom 12. With --roads, also the share of the distance on busy
roads without anything for bicycles, the ways of the file:

    osmium tags-filter EXTRACT.osm.pbf w/highway -o highways.osm.pbf
    osmium export highways.osm.pbf --geometry-types linestring -f geojsonseq -o FILE.geojsonseq
"""
import argparse, json, math, os, struct, subprocess, sys, tempfile

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "../dem-rs"))

CAR, BIKE, FOOT = 0, 1, 2
NAMES = ["car", "bike", "foot"]
PROFILES = [["car"], ["bicycle_fast", "bicycle", "bicycle_safe"], ["foot"]]
P = {  # lat, lon
    "Luxembourg, Gare": (49.6003, 6.1335),
    "Luxembourg, Kirchberg": (49.6297, 6.1590),
    "Luxembourg, Limpertsberg": (49.6197, 6.1245),
    "Esch-sur-Alzette": (49.4950, 5.9850),
    "Ettelbruck": (49.8470, 6.1040),
    "Clervaux": (50.0545, 6.0300),
    "Echternach": (49.8120, 6.4200),
    "Diekirch": (49.8680, 6.1590),
    "Berdorf": (49.8200, 6.3480),
    "Wiltz": (49.9660, 5.9330),
    "Vianden": (49.9345, 6.2085),
    "Nation": (48.8484, 2.3959),
    "Etoile": (48.8738, 2.2950),
    "Bastille": (48.8532, 2.3691),
    "Republique": (48.8675, 2.3638),
    "Gare du Nord": (48.8800, 2.3550),
    "Montparnasse": (48.8421, 2.3219),
    "Place d'Italie": (48.8315, 2.3557),
    "Porte de Vincennes": (48.8470, 2.4140),
    "Porte d'Orleans": (48.8230, 2.3256),
    "Hotel de Ville": (48.8565, 2.3524),
    "Pont de Bercy": (48.8383, 2.3745),
    "Pont d'Iena": (48.8597, 2.2925),
    "Sacre-Coeur": (48.8865, 2.3431),
    "Remich": (49.5442, 6.3676),
    "Schengen": (49.4716, 6.3659),
    "Bourscheid": (49.9099, 6.0645),
    "Michelau": (49.8996, 6.0903),
    "Santa Brigida": (28.0357, -15.4975),
    "Cruz de Tejeda": (28.0067, -15.5998),
    "Teror": (28.0583, -15.5488),
    "Artenara": (28.0203, -15.6469),
    "La Goleta": (27.9636, -15.6004),
    "Roque Nublo": (27.9708, -15.6126),
    "Las Canteras, north": (28.1489, -15.4300),
    "Las Canteras, south": (28.1322, -15.4440),
    "Vaduz": (47.1393, 9.5228),
    "Schaan": (47.1650, 9.5087),
    "Planken": (47.1860, 9.5465),
    "Gafadurahuette": (47.1861, 9.5685),
    "Triesenberg": (47.1182, 9.5433),
    "Steinort": (47.1135, 9.5495),
    "Silum": (47.1311, 9.5549),
    "Gaflei": (47.1420, 9.5445),
    "Schloss Vaduz": (47.1395, 9.5245),
    "Sareis": (47.1028, 9.6199),
    "Pfaelzerhuette": (47.0711, 9.6134),
}
ROUTES = {
    "luxembourg": [
        (CAR, "Luxembourg, Gare", "Luxembourg, Kirchberg"),
        (CAR, "Luxembourg, Gare", "Luxembourg, Limpertsberg"),
        (CAR, "Luxembourg, Gare", "Esch-sur-Alzette"),
        (CAR, "Luxembourg, Gare", "Clervaux"),
        (CAR, "Echternach", "Diekirch"),
        (CAR, "Wiltz", "Vianden"),
        # Changed by turn restrictions.
        (CAR, "Clervaux", "Ettelbruck"),
        (CAR, "Diekirch", "Luxembourg, Gare"),
        (BIKE, "Luxembourg, Gare", "Luxembourg, Kirchberg"),
        (BIKE, "Luxembourg, Gare", "Esch-sur-Alzette"),
        (BIKE, "Ettelbruck", "Diekirch"),
        (BIKE, "Echternach", "Diekirch"),
        (FOOT, "Luxembourg, Gare", "Luxembourg, Kirchberg"),
        (FOOT, "Luxembourg, Gare", "Luxembourg, Limpertsberg"),
        (FOOT, "Echternach", "Berdorf"),
        (BIKE, "Remich", "Schengen"),
        (BIKE, "Schengen", "Remich"),
        (BIKE, "Michelau", "Bourscheid"),
        (BIKE, "Bourscheid", "Michelau"),
        (FOOT, "Remich", "Schengen"),
        (FOOT, "Berdorf", "Echternach"),
        (FOOT, "Michelau", "Bourscheid"),
    ],
    "paris": [
        (CAR, "Nation", "Etoile"),
        (CAR, "Gare du Nord", "Place d'Italie"),
        (CAR, "Porte de Vincennes", "Porte d'Orleans"),
        (CAR, "Montparnasse", "Republique"),
        # Changed by turn restrictions.
        (CAR, "Hotel de Ville", "Bastille"),
        (CAR, "Hotel de Ville", "Nation"),
        (CAR, "Hotel de Ville", "Republique"),
        (CAR, "Hotel de Ville", "Porte d'Orleans"),
        (CAR, "Place d'Italie", "Etoile"),
        (BIKE, "Nation", "Etoile"),
        (BIKE, "Bastille", "Republique"),
        (BIKE, "Gare du Nord", "Place d'Italie"),
        (BIKE, "Porte de Vincennes", "Hotel de Ville"),
        (BIKE, "Montparnasse", "Republique"),
        # Through lights with red_turn:*:bicycle=yes.
        (BIKE, "Nation", "Porte d'Orleans"),
        (BIKE, "Bastille", "Porte d'Orleans"),
        (FOOT, "Bastille", "Republique"),
        (FOOT, "Montparnasse", "Hotel de Ville"),
        (FOOT, "Gare du Nord", "Etoile"),
        (BIKE, "Pont de Bercy", "Pont d'Iena"),
        (FOOT, "Pont de Bercy", "Pont d'Iena"),
        (BIKE, "Gare du Nord", "Sacre-Coeur"),
        (FOOT, "Gare du Nord", "Sacre-Coeur"),
    ],
    "canary": [
        (CAR, "Santa Brigida", "Cruz de Tejeda"),
        (BIKE, "Santa Brigida", "Cruz de Tejeda"),
        (BIKE, "Cruz de Tejeda", "Santa Brigida"),
        (FOOT, "Santa Brigida", "Cruz de Tejeda"),
        (FOOT, "Cruz de Tejeda", "Santa Brigida"),
        (BIKE, "Teror", "Cruz de Tejeda"),
        (FOOT, "Teror", "Cruz de Tejeda"),
        (FOOT, "Cruz de Tejeda", "Artenara"),
        (FOOT, "La Goleta", "Roque Nublo"),
        (BIKE, "Las Canteras, north", "Las Canteras, south"),
        (FOOT, "Las Canteras, north", "Las Canteras, south"),
    ],
    # With the times of the signposts in OpenStreetMap, but for the last one.
    "liechtenstein": [
        (FOOT, "Triesenberg", "Steinort"),  # 0:30
        (FOOT, "Steinort", "Triesenberg"),  # 0:25
        (FOOT, "Triesenberg", "Schloss Vaduz"),  # 1:10
        (FOOT, "Triesenberg", "Vaduz"),  # 1:30
        (FOOT, "Triesenberg", "Silum"),  # 2:15
        (FOOT, "Triesenberg", "Gaflei"),  # 2:40
        (FOOT, "Steinort", "Silum"),  # 2:00
        (FOOT, "Steinort", "Gaflei"),  # 2:30
        (FOOT, "Planken", "Gafadurahuette"),  # 1:50
        (FOOT, "Planken", "Schaan"),  # 1:20
        (FOOT, "Planken", "Vaduz"),  # 1:50
        (FOOT, "Sareis", "Pfaelzerhuette"),  # 2:00, over the Augstenberg
    ],
}


def section(pack, wanted, width):
    """The bytes of a section of elements of [width] bytes (routing-rs/cch/src/flat.rs)."""
    with open(pack, "rb") as f:
        count = struct.unpack("<8sII", f.read(16))[2]
        f.seek(32)
        for _ in range(count):
            name, _, _, at, n = struct.unpack("<24sIIQQ", f.read(48))
            if name.rstrip(b"\0") == wanted:
                f.seek(at)
                return f.read(width * n)
    raise SystemExit(f"{pack}: no section {wanted.decode()}")


def routes(cch, pack, queries, terrain, roads):
    x0, y0 = struct.unpack("<2d", section(pack, b"frame", 8)[:16])
    metrics = section(pack, b"profiles", 1).decode().rstrip("\0\n").split("\n")

    def metric(profile):
        return metrics.index(profile if profile in metrics else "bicycle")

    def xy(name):
        lat, lon = P[name]
        r = 6378137.0
        y = r * math.log(math.tan(math.pi / 4 + math.radians(lat) / 2))
        return f"{r * math.radians(lon) - x0} {y - y0}"

    with tempfile.NamedTemporaryFile("w") as f:
        for profile, a, b in queries:
            print(metric(profile), xy(a), xy(b), 1000, file=f)
        f.flush()
        out = subprocess.run([cch, "route", pack, f.name, "--polyline", "1", "--fields", "all"], check=True, capture_output=True, text=True)
    for line in out.stdout.splitlines():
        if line.startswith("P"):
            v = [float(s) for s in line.split()[1:]]
            line_xy = [(x + x0, y + y0) for x, y in zip(v[::2], v[1::2]) if math.isfinite(x)]
            yield route and route + (
                climb(terrain, line_xy) if terrain else None,
                roads.busy(line_xy) if roads else None,
            )
        else:
            fields = line.split()
            code, length, time = fields[2], fields[4], fields[-1]
            route = (float(length) / 1e4, float(time) / 600) if code == "0" else None


class Roads:
    """The ways of a file of `osmium export`, by the squares of a grid."""

    CELL = 100

    def __init__(self, path):
        self.grid = {}
        r = 6378137.0
        with open(path, encoding="utf-8") as f:
            for text in f:
                way = json.loads(text.lstrip("\x1e"))
                busy = is_busy(way["properties"])
                line = [
                    (r * math.radians(lon), r * math.log(math.tan(math.pi / 4 + math.radians(lat) / 2)))
                    for lon, lat in way["geometry"]["coordinates"]
                ]
                for a, b in zip(line, line[1:]):
                    n = 1 + int(math.dist(a, b) / self.CELL * 2)
                    at = {self.cell(a[0] + (b[0] - a[0]) * i / n, a[1] + (b[1] - a[1]) * i / n) for i in range(n + 1)}
                    for c in at:
                        self.grid.setdefault(c, []).append((a, b, busy))

    def cell(self, x, y):
        return int(x // self.CELL), int(y // self.CELL)

    def at(self, a, b):
        """Whether the road along the short segment is busy: the nearest one, by both ends."""
        i, j = self.cell(*a)
        near = (s for di in (-1, 0, 1) for dj in (-1, 0, 1) for s in self.grid.get((i + di, j + dj), ()))
        return min(((distance(a, s) + distance(b, s), s[2]) for s in near), default=(0, False))[1]

    def busy(self, line):
        total = busy = 0.0
        for a, b in zip(line, line[1:]):
            d = math.dist(a, b)
            n = 1 + int(d / 50)
            for i in range(n if d else 0):
                p, q = ((a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t) for t in ((i + 0.3) / n, (i + 0.7) / n))
                total += d / n
                busy += self.at(p, q) * d / n
        return 100 * busy / total if total else 0.0


def distance(p, segment):
    (x0, y0), (x1, y1), _ = segment
    dx, dy = x1 - x0, y1 - y0
    n = dx * dx + dy * dy
    t = max(0.0, min(1.0, ((p[0] - x0) * dx + (p[1] - y0) * dy) / n)) if n else 0.0
    return math.hypot(p[0] - x0 - t * dx, p[1] - y0 - t * dy)


def is_busy(tags):
    """Tertiary and more, not limited to 30 km/h, without a cycle lane or track of its own."""
    kind = tags.get("highway", "").removesuffix("_link")
    if kind not in ("trunk", "primary", "secondary", "tertiary"):
        return False
    if tags.get("maxspeed") in ("5", "10", "15", "20", "30", "walk", "FR:zone30", "FR:30"):
        return False
    sides = [v for k, v in tags.items() if k in ("cycleway", "cycleway:left", "cycleway:right", "cycleway:both")]
    return not any(v in ("lane", "track", "share_busway", "opposite_lane", "opposite_track") for v in sides)


class Terrain:
    """Heights at zoom 12, between the four samples around, as in web/relief.ml."""

    def __init__(self, pack, tool):
        from extract import Directory

        self.file = open(pack, "rb")
        self.directory = Directory(self.file)
        self.filter = subprocess.Popen([tool, "--decode-stream"], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
        self.tiles = {}

    def tile(self, x, y):
        from dempack import tile_id
        from extract import read

        if (x, y) not in self.tiles:
            d, key, ref = self.directory, tile_id(12, x, y), None
            for first, end, at, count, _ in struct.iter_unpack("<IIII16s", d.prefix):
                if first <= key < end:
                    page = d.reader
                    page.seek(d.leaves + 36 * at)
                    for k, run, r, _, _ in struct.iter_unpack("<IIQI16s", page.read(36 * count)):
                        if k <= key < k + run:
                            ref = r
            if ref is None:
                tile = None
            elif ref >> 63:
                tile = [struct.unpack("<f", struct.pack("<I", ref & 0xFFFFFFFF))[0]] * (260 * 260)
            else:
                d.reader.seek(d.data + (ref & ((1 << 44) - 1)))
                blob = d.reader.read(ref >> 44)
                self.filter.stdin.write(struct.pack("<I", len(blob)) + blob)
                self.filter.stdin.flush()
                tile = struct.unpack("<67600f", read_all(self.filter.stdout, 270400))
            self.tiles[x, y] = tile
        return self.tiles[x, y]

    def height(self, x, y):
        world = 2 * math.pi * 6378137.0
        fx, fy = (0.5 + x / world) * 4096, (0.5 - y / world) * 4096
        t = self.tile(int(fx), int(fy))
        if t is None:
            return None
        u, v = fx % 1 * 256 + 2, fy % 1 * 256 + 2
        i, j = int(u), int(v)
        u, v, k = u - i, v - j, j * 260 + i
        return (1 - v) * ((1 - u) * t[k] + u * t[k + 1]) + v * ((1 - u) * t[k + 260] + u * t[k + 261])


def read_all(f, n):
    b = f.read(n)
    if len(b) != n:
        raise SystemExit("the decoder of the terrain stopped")
    return b


def climb(terrain, line):
    """(up, down) in metres: a sample every 30 units of the map, changes of 3 m or more."""
    total = sum(math.dist(a, b) for a, b in zip(line, line[1:]))
    count = max(1, min(4000, math.ceil(total / 30)))
    points, start, k = [], 0.0, 0
    for a, b in zip(line, line[1:]):
        d = math.dist(a, b)
        while d and k < count and k * total / count - start <= d:
            q = (k * total / count - start) / d
            points.append((a[0] + q * (b[0] - a[0]), a[1] + q * (b[1] - a[1])))
            k += 1
        start += d
    up = down = 0.0
    anchor = None
    for x, y in points + line[-1:]:
        h = terrain.height(x, y)
        if h is None:
            continue
        if anchor is None:
            anchor = h
        elif h - anchor >= 3:
            up, anchor = up + h - anchor, h
        elif anchor - h >= 3:
            down, anchor = down + anchor - h, h
    return up, down


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("set", choices=ROUTES)
    p.add_argument("packs", nargs="+")
    p.add_argument("--cch", default="routing-rs/target/release/cch")
    p.add_argument("--dem")
    p.add_argument("--dem-tool", default="dem-rs/target/release/dem")
    p.add_argument("--roads")
    p.add_argument("--modes", default="car,bike,foot")
    a = p.parse_args()
    modes = [NAMES.index(m) for m in a.modes.split(",")]
    queries = [(p, start, end) for mode, start, end in ROUTES[a.set] if mode in modes for p in PROFILES[mode]]
    terrain = Terrain(a.dem, a.dem_tool) if a.dem else None
    roads = Roads(a.roads) if a.roads else None
    results = [list(routes(a.cch, pack, queries, terrain, roads)) for pack in a.packs]
    columns = ["km"] + ["up, down (m)"] * bool(terrain) + ["min", "km/h"] + ["busy"] * bool(roads)
    print("| | from | to |" + "".join(f" {c} |" for c in columns) * len(a.packs))
    print("|---|---|---|" + "---|" * len(columns) * len(a.packs))
    for i, (profile, start, end) in enumerate(queries):
        cells = []
        for r in results:
            if r[i] is None:
                cells.append(" none |" + " |" * (len(columns) - 1))
                continue
            km, minutes, up_down, busy = r[i]
            climbs = f" {up_down[0]:.0f}, {up_down[1]:.0f} |" if terrain else ""
            shares = f" {busy:.0f}% |" if roads else ""
            cells.append(f" {km:.1f} |{climbs} {minutes:.1f} | {km / minutes * 60:.1f} |{shares}")
        print(f"| {profile} | {start} | {end} |" + "".join(cells))
    if roads:
        # Of all the routes by bicycle: the distance and the time against those of the fast
        # one, the largest of these ratios, and the share of the distance on busy roads.
        print("\n| | km | min | most km | most min | busy |\n|---|---|---|---|---|---|")
        for pack, r in zip(a.packs, results):
            of = {p: [x for (q, _, _), x in zip(queries, r) if q == p] for p in PROFILES[BIKE]}
            fast = of["bicycle_fast"]
            for p, rs in of.items():
                km, minutes = (sum(x[k] for x in rs) / sum(x[k] for x in fast) for k in (0, 1))
                most = [max(x[k] / y[k] for x, y in zip(rs, fast)) for k in (0, 1)]
                busy = sum(x[0] * x[3] for x in rs) / sum(x[0] for x in rs)
                print(f"| {pack} {p} | {km:.3f} | {minutes:.3f} | {most[0]:.2f} | {most[1]:.2f} | {busy:.1f}% |")


main()
