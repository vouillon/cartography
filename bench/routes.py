#!/usr/bin/env python3
"""Distance and duration of a fixed set of real routes, for one or several routing packs.

    python3 bench/routes.py luxembourg|paris PACK.routing... [--cch routing-rs/target/release/cch]

Compares builds of the same extract (`osmq routing-pack`) before and after a change of the
metrics; bench/m10-france.md, "Realistic times", has its results.
"""
import argparse, math, struct, subprocess, tempfile

CAR, BIKE, FOOT = 0, 1, 2
NAMES = ["car", "bike", "foot"]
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
}
ROUTES = {
    "luxembourg": [
        (CAR, "Luxembourg, Gare", "Luxembourg, Kirchberg"),
        (CAR, "Luxembourg, Gare", "Luxembourg, Limpertsberg"),
        (CAR, "Luxembourg, Gare", "Esch-sur-Alzette"),
        (CAR, "Luxembourg, Gare", "Clervaux"),
        (CAR, "Echternach", "Diekirch"),
        (CAR, "Wiltz", "Vianden"),
        (BIKE, "Luxembourg, Gare", "Luxembourg, Kirchberg"),
        (BIKE, "Luxembourg, Gare", "Esch-sur-Alzette"),
        (BIKE, "Ettelbruck", "Diekirch"),
        (BIKE, "Echternach", "Diekirch"),
        (FOOT, "Luxembourg, Gare", "Luxembourg, Kirchberg"),
        (FOOT, "Luxembourg, Gare", "Luxembourg, Limpertsberg"),
        (FOOT, "Echternach", "Berdorf"),
    ],
    "paris": [
        (CAR, "Nation", "Etoile"),
        (CAR, "Gare du Nord", "Place d'Italie"),
        (CAR, "Porte de Vincennes", "Porte d'Orleans"),
        (CAR, "Montparnasse", "Republique"),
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
    ],
}


def origin(pack):
    """The first two numbers of the section `frame` (routing-rs/cch/src/flat.rs)."""
    with open(pack, "rb") as f:
        count = struct.unpack("<8sII", f.read(16))[2]
        f.seek(32)
        for _ in range(count):
            name, _, _, at, _ = struct.unpack("<24sIIQQ", f.read(48))
            if name.rstrip(b"\0") == b"frame":
                f.seek(at)
                return struct.unpack("<2d", f.read(16))
    raise SystemExit(f"{pack}: no frame")


def routes(cch, pack, queries):
    x0, y0 = origin(pack)

    def xy(name):
        lat, lon = P[name]
        r = 6378137.0
        y = r * math.log(math.tan(math.pi / 4 + math.radians(lat) / 2))
        return f"{r * math.radians(lon) - x0} {y - y0}"

    with tempfile.NamedTemporaryFile("w") as f:
        for metric, a, b in queries:
            print(metric, xy(a), xy(b), 1000, file=f)
        f.flush()
        out = subprocess.run([cch, "route", pack, f.name], check=True, capture_output=True, text=True)
    for line in out.stdout.splitlines():
        code, cost, length = line.split()[2:5]
        yield (float(length) / 1e4, float(cost) / 600) if code == "0" else None


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("set", choices=ROUTES)
    p.add_argument("packs", nargs="+")
    p.add_argument("--cch", default="routing-rs/target/release/cch")
    a = p.parse_args()
    queries = ROUTES[a.set]
    results = [list(routes(a.cch, pack, queries)) for pack in a.packs]
    print("| | from | to |" + " km | min | km/h |" * len(a.packs))
    print("|---|---|---|" + "---|---|---|" * len(a.packs))
    for i, (metric, start, end) in enumerate(queries):
        cells = [
            f" {r[i][0]:.1f} | {r[i][1]:.1f} | {r[i][0] / r[i][1] * 60:.1f} |" if r[i] else " none | | |"
            for r in results
        ]
        print(f"| {NAMES[metric]} | {start} | {end} |" + "".join(cells))


main()
