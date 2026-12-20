# tools/gen_poi_icons.py SRC_DIR OUT_ML OUT_TSV: the icons of the points of interest, from the SVG
# files fetched from the official repositories (Maki: github.com/mapbox/maki, branch main,
# icons/NAME.svg; Temaki: github.com/rapideditor/temaki, branch main, icons/NAME.svg), both
# CC0 1.0 (their LICENSE.txt and LICENSE.md, read). Every <path d="..."> of a file is kept,
# concatenated in order (all are plain fills, no transform, no fill-rule); numbers are
# rounded to 2 decimals (0.01 unit of a 15-unit view box: 1/100 of a pixel at 15 px) and
# the data written compactly (absolute and relative commands as in the source).
# SRC_DIR holds maki/NAME.svg and temaki/NAME.svg. Written to osm/render/poi_icons.ml and
# osm/render/poi_icons.tsv (the provenance); the build checks the path data again
# (Map_manifest.check_path).
import html, re, sys

SRC, OUT_ML, OUT_TSV = sys.argv[1:4]
# (icon name in the map, repository, file name)
ICONS = [
    ('rail', 'maki', 'rail'), ('airport', 'maki', 'airport'), ('hospital', 'maki', 'hospital'),
    ('college', 'maki', 'college'), ('museum', 'maki', 'museum'), ('castle', 'maki', 'castle'),
    ('attraction', 'maki', 'attraction'), ('stadium', 'maki', 'stadium'), ('mountain', 'maki', 'mountain'),
    ('town-hall', 'maki', 'town-hall'), ('monument', 'maki', 'monument'), ('rail-metro', 'maki', 'rail-metro'),
    ('rail-light', 'maki', 'rail-light'), ('bus', 'maki', 'bus'), ('ferry', 'maki', 'ferry'),
    ('school', 'maki', 'school'), ('police', 'maki', 'police'), ('fire-station', 'maki', 'fire-station'),
    ('post', 'maki', 'post'), ('library', 'maki', 'library'), ('theatre', 'maki', 'theatre'),
    ('cinema', 'maki', 'cinema'), ('lodging', 'maki', 'lodging'), ('campsite', 'maki', 'campsite'),
    ('fuel', 'maki', 'fuel'), ('grocery', 'maki', 'grocery'), ('pharmacy', 'maki', 'pharmacy'),
    ('doctor', 'maki', 'doctor'), ('place-of-worship', 'maki', 'place-of-worship'), ('pitch', 'maki', 'pitch'),
    ('parking', 'maki', 'parking'), ('information', 'maki', 'information'), ('art-gallery', 'maki', 'art-gallery'),
    ('waterfall', 'maki', 'waterfall'), ('tower', 'temaki', 'tower'), ('shelter', 'maki', 'shelter'),
    ('restaurant', 'maki', 'restaurant'), ('cafe', 'maki', 'cafe'), ('fast-food', 'maki', 'fast-food'),
    ('bar', 'maki', 'bar'), ('bank', 'maki', 'bank'), ('atm', 'temaki', 'atm'), ('toilet', 'maki', 'toilet'),
    ('drinking-water', 'maki', 'drinking-water'), ('bicycle-share', 'maki', 'bicycle-share'),
    ('car-rental', 'maki', 'car-rental'), ('charging-station', 'maki', 'charging-station'), ('shop', 'maki', 'shop'),
    ('water', 'maki', 'water'), ('saddle', 'temaki', 'saddle'),
    ('cave', 'osm-carto', 'natural/cave'),
    ('bakery', 'maki', 'bakery'), ('bicycle', 'maki', 'bicycle'),
    ('bicycle-parking', 'temaki', 'bicycle_parked'), ('alpine-hut', 'temaki', 'cabin'),
    ('gate', 'temaki', 'gate'), ('bollard', 'temaki', 'bollard'),
    ('power-tower', 'temaki', 'power_tower'), ('viewpoint', 'temaki', 'viewpoint'),
    # Direct upgrades & splits
    ('ford', 'osm-carto', 'highway/ford'),
    ('spring', 'osm-carto', 'natural/spring'),
    ('picnic-site', 'maki', 'picnic-site'),
    ('bicycle-repair', 'temaki', 'bicycle_repair'),
    ('fitness-centre', 'maki', 'fitness-centre'),
    ('artwork', 'temaki', 'sculpture'),
    ('memorial', 'osm-carto', 'historic/memorial'),
    ('manor', 'osm-carto', 'historic/manor'),
    ('chalet', 'osm-carto', 'tourism/chalet'),
    ('entrance', 'maki', 'entrance'),
    ('volcano', 'maki', 'volcano'),
    ('lighthouse', 'maki', 'lighthouse'),
    ('ruins', 'temaki', 'ruins'),
    ('archaeological-site', 'osm-carto', 'historic/archaeological_site'),
    ('water-tower', 'temaki', 'water_tower'),
    ('windmill', 'maki', 'windmill'),
    ('watermill', 'maki', 'watermill'),
    ('wayside-cross', 'osm-carto', 'man_made/cross'),
    ('caravan-site', 'temaki', 'camper_trailer'),
    ('stile', 'osm-carto', 'barrier/stile'),
    ('lift-gate', 'maki', 'lift-gate'),
    ('beer', 'maki', 'beer'),
    ('ice-cream', 'maki', 'ice-cream'),
    ('golf', 'maki', 'golf'),
    ('swimming', 'maki', 'swimming'),
    ('courthouse', 'temaki', 'courthouse'),
    ('embassy', 'maki', 'embassy'),
    ('prison', 'maki', 'prison'),
    ('taxi', 'maki', 'taxi'),
    ('religious-christian', 'maki', 'religious-christian'),
    ('religious-muslim', 'maki', 'religious-muslim'),
    ('religious-jewish', 'maki', 'religious-jewish'),
    ('religious-buddhist', 'maki', 'religious-buddhist'),
    ('dentist', 'maki', 'dentist'),
    ('veterinary', 'maki', 'veterinary'),
    ('zoo', 'maki', 'zoo'),
    ('aquarium', 'maki', 'aquarium'),
    ('amusement-park', 'maki', 'amusement-park'),
    ('nightclub', 'maki', 'nightclub'),
    ('convenience', 'maki', 'convenience'),
    ('butcher', 'osm-carto', 'shop/butcher'),
    ('greengrocer', 'osm-carto', 'shop/greengrocer'),
    ('alcohol-shop', 'maki', 'alcohol-shop'),
    ('confectionery', 'maki', 'confectionery'),
    ('seafood', 'osm-carto', 'shop/seafood'),
    # New POI types
    ('aerialway', 'maki', 'aerialway'),
    ('guidepost', 'osm-carto', 'tourism/guidepost'),
    ('info-board', 'temaki', 'info_board'),
    ('beach', 'maki', 'beach'),
    ('harbor', 'maki', 'harbor'),
    ('slipway', 'maki', 'slipway'),
    ('hot-spring', 'maki', 'hot-spring'),
    ('bbq', 'maki', 'bbq'),
    ('campfire', 'temaki', 'campfire'),
    ('telescope', 'temaki', 'telescope'),
    ('cairn', 'temaki', 'cairn'),
    ('hunting-stand', 'osm-carto', 'amenity/hunting_stand'),
    ('cycle-barrier', 'temaki', 'cycle_barrier'),
    ('cattle-grid', 'temaki', 'cattle_grid'),
    ('playground', 'maki', 'playground'),
    ('fountain', 'temaki', 'fountain'),
    ('post-box', 'temaki', 'post_box'),
    ('recycling', 'maki', 'recycling'),
    ('car-repair', 'maki', 'car-repair'),
    ('bookshop', 'temaki', 'book_store'),
    ('outdoor-shop', 'osm-carto', 'shop/outdoor'),
    ('sports-shop', 'osm-carto', 'shop/sports'),
    ('clothing-store', 'maki', 'clothing-store'),
    ('hardware', 'maki', 'hardware'),
    ('hairdresser', 'maki', 'hairdresser'),
    ('florist', 'maki', 'florist'),
    ('optician', 'maki', 'optician'),
    ('laundry', 'maki', 'laundry'),
    ('gift', 'maki', 'gift'),
]
# Simple geometric icons defined inline (no external SVG file).
INLINE_ICONS = [
    ('tree', [0.0, 0.0, 15.0, 15.0],
     'M7.5 1.5C10.81 1.5 13.5 4.19 13.5 7.5S10.81 13.5 7.5 13.5S1.5 10.81 1.5 7.5S4.19 1.5 7.5 1.5Z'),
]
REPO = {'maki': 'https://github.com/mapbox/maki (branch main), icons/{}.svg',
        'temaki': 'https://github.com/rapideditor/temaki (branch main), icons/{}.svg',
        'osm-carto': 'https://github.com/gravitystorm/openstreetmap-carto (branch master), symbols/{}.svg',
        'inline': 'tools/gen_poi_icons.py (inline circle)'}
LICENCE = {'maki': 'CC0 1.0 Universal (LICENSE.txt of the repository)',
           'temaki': 'CC0 1.0 Universal (LICENSE.md of the repository)',
           'osm-carto': 'CC0 1.0 Universal (LICENSE.txt of the repository)',
           'inline': 'CC0 1.0 Universal (project inline)'}
TOKEN = re.compile(r'([MmLlHhVvCcSsQqTtAaZz])|([-+]?(?:\d+\.?\d*|\.\d+)(?:[eE][-+]?\d+)?)|([\s,]+)')
ARGS = {'m': 2, 'l': 2, 'h': 1, 'v': 1, 'c': 6, 's': 4, 'q': 4, 't': 2, 'a': 7, 'z': 0}


def num(v):
    s = ('%.2f' % round(float(v), 2)).rstrip('0').rstrip('.')
    if s in ('-0', ''):
        s = '0'
    return s


def minify(d):
    """Path data with rounded numbers; checks the grammar (commands, argument counts)."""
    i = 0
    toks = []
    while i < len(d):
        m = TOKEN.match(d, i)
        if not m:
            raise ValueError('bad path data at %d: %r' % (i, d[i:i + 20]))
        if m.group(1):
            toks.append(('c', m.group(1)))
        elif m.group(2):
            toks.append(('n', m.group(2)))
        i = m.end()
    # Arc flags may be written without separators ("011"): split them.
    res = []
    k = 0
    cur = None
    count = 0
    while k < len(toks):
        kind, v = toks[k]
        if kind == 'c':
            cur = v
            count = 0
            res.append(v)
            if v in 'Zz':
                cur = None
            k += 1
            continue
        if cur is None:
            raise ValueError('number without a command')
        n = ARGS[cur.lower()]
        pos = count % n
        if cur.lower() == 'a' and pos in (3, 4):
            # A flag: a single 0 or 1, possibly glued to what follows.
            if v[0] not in '01':
                raise ValueError('arc flag %r' % v)
            res.append(v[0])
            rest = v[1:]
            if rest:
                toks[k] = ('n', rest)
            else:
                k += 1
            count += 1
            continue
        res.append(num(v))
        count += 1
        k += 1
    # Join: a separator between two numbers only when the second does not start with '-'.
    s = ''
    prev_num = False
    for t in res:
        is_num = not t.isalpha()
        if is_num and prev_num and not t.startswith('-'):
            s += ' '
        s += t
        prev_num = is_num
    return s


rows = []
for name, repo, f in ICONS:
    path = '%s/%s/%s.svg' % (SRC, repo, f)
    svg = open(path, encoding='utf-8').read()
    vb = re.search(r'viewBox="([^"]*)"', svg).group(1).split()
    vb = [float(x) for x in vb]
    svg_check = re.sub(r'<rect[^>]*\bfill="none"[^>]*/?>', '', svg)
    if re.search(r'transform|fill-rule|<(circle|rect|polygon|ellipse|g|line|polyline)[\s>]', svg_check):
        raise SystemExit('%s: not a plain path icon' % path)
    ds = [html.unescape(x) for x in re.findall(r'<path[^>]*\sd="([^"]*)"', svg)]
    if not ds:
        raise SystemExit('%s: no path' % path)
    d = ' '.join(minify(x) for x in ds)
    orig = sum(len(x) for x in ds)
    rows.append((name, repo, f, vb, d, orig))
for name, vb, raw_d in INLINE_ICONS:
    d = minify(raw_d)
    rows.append((name, 'inline', name, vb, d, len(raw_d)))

with open(OUT_ML, 'w') as o:
    o.write('(* Generated by tools/gen_poi_icons.py from the SVG files listed in poi_icons.tsv (Maki and Temaki,\n'
            '   CC0 1.0): name, view box (min x, min y, width, height), path data (numbers rounded to\n'
            '   2 decimals). Do not edit by hand. *)\n\n')
    o.write('let icons =\n  [|\n')
    for name, repo, f, vb, d, orig in rows:
        o.write('    ( %s,\n      (%s),\n      %s );\n' % (
            '"%s"' % name, ', '.join('%r' % float(x) for x in vb).replace("'", ''), '"%s"' % d))
    o.write('  |]\n')

with open(OUT_TSV, 'w') as o:
    o.write('# The icons of the points of interest (osm/render/poi_icons.ml, generated by\n'
            '# tools/gen_poi_icons.py): icon name, source file, licence, retrieved, changes.\n'
            '# Both licences were read from the repositories themselves on 2026-12-11.\n')
    o.write('icon\tsource\tlicence\tretrieved\tchanges\n')
    for name, repo, f, vb, d, orig in rows:
        o.write('%s\t%s\t%s\t2026-12-11\tpaths concatenated, numbers rounded to 2 decimals (%d -> %d bytes)\n' % (
            name, REPO[repo].format(f), LICENCE[repo], orig, len(d)))
print('icons %d, path bytes %d (source %d)' % (len(rows), sum(len(r[4]) for r in rows), sum(r[5] for r in rows)))
