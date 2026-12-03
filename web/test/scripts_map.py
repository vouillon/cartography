#!/usr/bin/env python3
"""A small synthetic OSM extract with names in many scripts (M9 labels), as OPL: towns,
streets, a river, a lake and parks, each named in one script, on a grid of cells 0.012
degrees apart near (10 E, 45 N) (an empty area of a real map; no sea).

    python3 -I web/test/scripts_map.py > scripts.opl
    osmium cat scripts.opl -o scripts.osm.pbf
    osmq load scripts.osm.pbf scripts.db && osmq assemble scripts.db
    osmq render-chunks scripts.db --out web/data --name scripts

Scripts: Cyrillic, Arabic, Hebrew, Japanese, Chinese, Korean, Greek, Devanagari, Thai,
Vietnamese (stacked diacritics), Latin with accents, Georgian, Armenian, and a mixed
left-to-right and right-to-left name. The real extracts of the project have such names
only on points of interest (not labelled), hence this file."""

import sys

CELLS = [
    ("Санкт-Петербург", "Невский проспект", "Литейный проспект"),
    ("القاهرة", "شارع الجمهورية", "شارع طلعت حرب"),
    ("תל אביב-יפו", "רחוב דיזנגוף", "שדרות רוטשילד"),
    ("東京", "銀座通り", "晴海通り"),
    ("北京市", "长安街", "王府井大街"),
    ("서울", "세종대로", "종로"),
    ("Αθήνα", "Οδός Ερμού", "Λεωφόρος Βασιλίσσης Σοφίας"),
    ("मुंबई", "महात्मा गांधी मार्ग", "मरीन ड्राइव"),
    ("กรุงเทพมหานคร", "ถนนสุขุมวิท", "ถนนสีลม"),
    ("Hà Nội", "Phố Hàng Bạc", "Đường Nguyễn Thái Học"),
    ("Ærøskøbing", "Šibeniška ulica", "Straße des Zürichsees"),
    ("თბილისი", "რუსთაველის გამზირი", "აღმაშენებლის გამზირი"),
    ("Երևան", "Մաշտոցի պողոտա", "Աբովյան փողոց"),
    ("Rabat – الرباط", "Avenue Mohammed V – شارع محمد الخامس", "Rue Patrice Lumumba"),
    ("Zürich", "Bahnhofstraße", "Limmatquai"),
]
PARKS = ["حديقة الأزهر", "上野恩賜公園", "Летний сад", "Πεδίον του Άρεως", "Công viên Thống Nhất"]
LAKE = "西湖"
RIVER = "Дунай – Duna – Dunărea"

LON0, LAT0, STEP, COLS = 10.0, 45.0, 0.012, 5


def esc(s):
    """OPL escaping: anything but ASCII letters, digits and a few signs as %hex%."""
    out = []
    for ch in s:
        if ch.isascii() and (ch.isalnum() or ch in "-_.:/()"):
            out.append(ch)
        else:
            out.append("%%%x%%" % ord(ch))
    return "".join(out)


def tags(d):
    return ",".join(f"{esc(k)}={esc(v)}" for k, v in d.items())


nodes, ways = [], []
nid, wid = [1], [1]


def node(lon, lat, t=None):
    i = nid[0]
    nid[0] += 1
    nodes.append(f"n{i} v1 dV c1 t2026-01-01T00:00:00Z i1 umap T{tags(t or {})} x{lon:.7f} y{lat:.7f}")
    return i


def way(refs, t):
    i = wid[0]
    wid[0] += 1
    ways.append(f"w{i} v1 dV c1 t2026-01-01T00:00:00Z i1 umap T{tags(t)} N" + ",".join(f"n{r}" for r in refs))
    return i


def line(points, t):
    return way([node(x, y) for x, y in points], t)


def ring(points, t):
    refs = [node(x, y) for x, y in points]
    return way(refs + [refs[0]], t)


for k, (town, main, side) in enumerate(CELLS):
    cx = LON0 + (k % COLS) * STEP
    cy = LAT0 - (k // COLS) * STEP
    node(cx, cy + 0.0015, {"place": "town", "name": town, "population": str(200000 - 10000 * k)})
    # The main street, across the cell with a gentle bend; a side street, crossing it.
    line([(cx - 0.0055 + 0.001 * i, cy + 0.0004 * ((i - 5) / 5) ** 2) for i in range(11)],
         {"highway": "primary", "name": main})
    line([(cx + 0.0015, cy - 0.005 + 0.001 * i) for i in range(11)], {"highway": "residential", "name": side})
    # Minor streets with the town's name in them (more labels of the script).
    for j, dy in enumerate((-0.0035, 0.0035)):
        line([(cx - 0.004, cy + dy), (cx + 0.004, cy + dy)], {"highway": "residential", "name": f"{side} {j + 2}"})
    if k < len(PARKS):
        ring([(cx - 0.004, cy - 0.0028), (cx - 0.001, cy - 0.0028), (cx - 0.001, cy - 0.001), (cx - 0.004, cy - 0.001)],
             {"leisure": "park", "name": PARKS[k]})

# A lake and a river along the whole grid.
lx, ly = LON0 + 2 * STEP, LAT0 - 3 * STEP - 0.004
ring([(lx - 0.006, ly), (lx, ly - 0.002), (lx + 0.006, ly), (lx, ly + 0.002)], {"natural": "water", "name": LAKE})
line([(LON0 - 0.006 + 0.002 * i, LAT0 - 1.5 * STEP + 0.002 * ((i % 8) - 4) ** 2 / 4) for i in range(36)],
     {"waterway": "river", "name": RIVER})

print("\n".join(nodes + ways))
sys.exit(0)
