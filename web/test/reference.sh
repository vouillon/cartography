#!/bin/sh
# Geometry check of the viewer against an independent rasterisation (reference.py) at
# three fixed views of Monaco, with thresholds, for the M6a pack and for the chunked map
# (M6b, tier 3; labels off: they cover buildings). Needs the database they were built from (osmq load + assemble) and
# web/data/monaco.pack, web/data/monaco.map.
#
#   web/test/reference.sh /tmp/monaco.db
set -e
DB=$1
[ -d "$DB" ] || { echo "usage: $0 MONACO_DB"; exit 2; }
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
[ -n "${NO_BUILD:-}" ] || dune build --root . --build-dir "$BUILD" ./tools/osmq.exe @web/site
OSMQ=$PWD/$BUILD/default/tools/osmq.exe
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-reference-XXXXXX")
PORT=${PORT:-$(python3 web/test/free_port.py)}
python3 web/serve.py "$BUILD/default/web" --port "$PORT" > "$WORK/http.log" 2>&1 &
SERVER=$!
trap 'kill $SERVER 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
sleep 1
for p in $SERVER; do
  kill -0 "$p" 2> /dev/null || { echo "reference.sh: a server did not start (port $PORT taken?)" >&2; exit 1; }
done
VIEWS="whole:7.4200:43.7380:14.3 harbour:7.4245:43.7350:16.2 street:7.4275:43.7395:18.2"
python3 - "$WORK" "$PORT" $VIEWS <<'PY'
import json, sys
work, port, views = sys.argv[1], sys.argv[2], [v.split(':') for v in sys.argv[3:]]
shots = []
for kind, source in [('pack', 'pack=data/monaco.pack'), ('map', 'map=data/monaco.map&layering=0&labels=0&shore=0')]:
  for name, lon, lat, zoom in views:
    lon, lat = float(lon), float(lat)
    pts = [[lon + dx, lat + dy] for dx in (-0.003, 0, 0.003) for dy in (-0.002, 0, 0.002)]
    shots.append({'name': f'{kind}-{name}', 'query': f'{source}&routing=0&hud=0&view={lon},{lat},{zoom}',
                  'width': 800, 'height': 600, 'points': pts})
json.dump({'base': f'http://127.0.0.1:{port}/', 'out': work, 'tmp': work, 'timeout_ms': 120000, 'shots': shots},
          open(f'{work}/plan.json', 'w'))
PY
set +e
node web/test/shoot.mjs "$WORK/plan.json" > "$WORK/out.json"
code=$?
set -e
if [ $code -eq 2 ]; then echo "SKIP: no headless browser"; exit 0; fi
python3 - "$WORK" "$OSMQ" "$DB" $VIEWS <<'PY'
import json, subprocess, sys
work, osmq, db, views = sys.argv[1], sys.argv[2], sys.argv[3], [v.split(':') for v in sys.argv[4:]]
out = json.load(open(f'{work}/out.json'))
plan = json.load(open(f'{work}/plan.json'))
failed = 0
for (name, lon, lat, zoom), shot, r in zip(views + views, plan['shots'], out['results']):
    name = shot['name']
    json.dump({'lonlat': shot['points'], 'projected': r['points']}, open(f'{work}/{name}.points.json', 'w'))
    ref = json.loads(subprocess.run(['python3', '-I', 'web/test/reference.py', osmq, db, r['file'], lon, lat, zoom,
                                     f'{work}/{name}.points.json'], check=True, capture_output=True, text=True).stdout)
    problems = []
    if r['errors']: problems.append(f"console errors {r['errors']}")
    if ref['precision'] < 0.9: problems.append('building precision below 0.9')
    p0 = ref['precision']
    if ref['precision_if_mirrored'] > p0 - 0.3: problems.append('mirrored reference matches too')
    # At street level, buildings are large and the precision is flat (within 0.002) for
    # moves of a pixel; a move of two pixels must lower it everywhere. The whole view,
    # with small buildings, resolves half a pixel.
    shifts = ref['precision_by_shift']
    sub = ref['precision_by_subpixel_offset']
    if max(shifts.values()) - p0 > 0.003: problems.append('a shifted reference matches better')
    if max(v for k, v in shifts.items() if '2' in k) > p0 - 0.003: problems.append('a 2-pixel shift is not worse')
    if max(sub.values()) - p0 > 0.003: problems.append('a half-pixel offset matches better')
    if 'coastline_within_2px' in ref and ref['coastline_within_2px'] < 0.95: problems.append('coastline off')
    if ref['project_max_error_px'] > 1e-6: problems.append('project() differs from the reference projection')
    print(f"{'ok  ' if not problems else 'FAIL'} {name}: {ref['buildings_in_view']} buildings, precision "
          f"{ref['precision']:.3f} (mirrored {ref['precision_if_mirrored']:.3f}), recall {ref['recall']:.3f}, "
          f"coastline within 2 px {ref.get('coastline_within_2px', float('nan')):.3f}, "
          f"project() error {ref['project_max_error_px']:.1e} px")
    print(f"     by shift {shifts}")
    print(f"     by half pixel {sub}")
    for p in problems: print('     ', p)
    failed += bool(problems)
sys.exit(1 if failed else 0)
PY
