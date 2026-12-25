#!/bin/sh
# Headless tests and measurements of the chunked maps (M6b), driver chunks.mjs:
# - Monaco: the chunked renderer (the last tier, layering off) against the M6a renderer at the
#   three reference views, pixel by pixel (differences only on antialiased edges);
# - Luxembourg, served with 40 ms of latency: a scripted path from the country to the
#   street and back with a small cache (16 MB): never a blank frame once the first tier
#   is drawn, the cache under its limit, no error; then a fast pan that must abort
#   requests (on a page of its own without the offline store, which would serve the
#   chunks the path loaded);
# - Luxembourg: four views on fresh pages: bytes and requests, time to the settled
#   frame, GPU time per frame (timer queries), CPU time (also at 1600x1200 unless
#   QUICK=1);
# - Luxembourg: tiers 1 and 2 against the full data near their most detailed zoom
#   (simplification artefacts, measured only);
# - Luxembourg, the city at zoom 14 (1600x1200), reloaded from the offline store: the
#   map of the view before its label chunks (at most 2 of its 14 read before its
#   geometry is loaded), with the default budget and with 1 ms; on a fresh page too
#   (index pages loading), and with the label worker (labelworker=1, its own reads);
# - Luxembourg: the label worker failing (labelworkerfail=start, init, crash, silent,
#   and killed): the page places the labels, the same as without the worker;
# - the coded triangles (M6c) decoded by the Rust wasm decoder and by the OCaml one
#   (decoder=ocaml), on Monaco and Liechtenstein: pixel for pixel identical (the same
#   indices);
# - Luxembourg: a dashed track (in the Gruenewald, across a shattering cell border) at
#   zooms 17, 18 and 17.55 and dpr 1 and 2.625: dashes and gaps alternating with the
#   pattern's period and share, every dash at least 2.25 widths of the track long.
# - Luxembourg: a hatched military area at zooms 16 and 17.4, dpr 1 and 2.625: the
#   hatch's share and period, and the same marks on the ground after a pan.
# GL: OSM_NG_GL if set, else the GPU when the browser starts with it, else SwiftShader.
#
#   web/test/chunks.sh       (SHOTS=1 also writes the screenshots of web/screenshots/, or of SHOTS_DIR;
#                             ONLY=order,path runs only the suites of those kinds;
#                             CHUNKS_BROWSERS=1 runs them in turn in one browser, not in two)
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
[ -n "${NO_BUILD:-}" ] || dune build --root . --build-dir "$BUILD" @web/site
SITE=$BUILD/default/web
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-chunks-XXXXXX")
PORT=${PORT:-$(python3 web/test/free_port.py)}
SLOW=$((PORT + 1))
python3 web/serve.py "$SITE" --port "$PORT" > "$WORK/http.log" 2>&1 &
FAST_PID=$!
python3 web/serve.py "$SITE" --port "$SLOW" --latency 40 --log "$WORK/slow.log" > "$WORK/http-slow.log" 2>&1 &
SLOW_PID=$!
trap 'kill $FAST_PID $SLOW_PID 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
sleep 1
for p in $FAST_PID $SLOW_PID; do
  kill -0 "$p" 2> /dev/null || { echo "chunks.sh: a server did not start (port $PORT taken?)" >&2; exit 1; }
done
python3 - "$WORK" "$PORT" "$SLOW" "$SITE" "${OSM_NG_GL:-}" "${SHOTS:-}" <<'PY'
import json, os, sys
work, port, slow, site, gl, shots = sys.argv[1:7]
has = lambda f: os.path.exists(f'{site}/data/{f}')
suites = []
if has('monaco.map') and has('monaco.pack'):
    # The street below zoom 17.5, where the pedestrian crossings appear, not in the pack.
    # Port Hercule is sea (when the database was assembled with --pbf), the Palace land.
    suites.append({'kind': 'equivalence', 'pack': 'data/monaco.pack', 'map': 'data/monaco.map', 'tier': 4, 'max_far': 0.0005,
                   'points': [[7.4265, 43.7350, [170, 211, 223], 'sea (Port Hercule)', 14], [7.4203, 43.7312, [242, 239, 233], 'land (Palace)', 16]],
                   'views': [['whole', 7.4200, 43.7380, 14.3], ['harbour', 7.4245, 43.7350, 16.2], ['street', 7.4275, 43.7395, 17.4]]})
    if shots:
        suites.append({'kind': 'views', 'map': 'data/monaco.map', 'views': [['harbour', 7.4245, 43.7350, 16.2]], 'frames': 5,
                       'shots': True, 'shot_prefix': 'monaco-map-', 'name': 'monaco'})
if has('luxembourg.map'):
    steps = []
    def lerp(a, b, n):
        for i in range(1, n + 1):
            t = i / n
            steps.append([a[k] + t * (b[k] - a[k]) for k in range(3)])
    country, city, street = [6.13, 49.78, 9.3], [6.1300, 49.6116, 13.0], [6.1310, 49.6110, 16.5]
    steps.append(country)
    lerp(country, city, 10); lerp(city, street, 10)
    lerp(street, [6.1420, 49.6050, 16.5], 8); lerp([6.1420, 49.6050, 16.5], [6.1420, 49.6050, 11.5], 8)
    lerp([6.1420, 49.6050, 11.5], [5.98, 49.50, 11.5], 8); lerp([5.98, 49.50, 11.5], [5.98, 49.50, 16.0], 6)
    lerp([5.98, 49.50, 16.0], [6.10, 49.75, 8.0], 6)
    suites.append({'kind': 'path', 'map': 'data/luxembourg.map', 'cache_mb': 16, 'steps': steps,
                   'fast_pan': {'from': [6.00, 49.60], 'to': [6.30, 49.62], 'zoom': 16.5, 'moves': 24}})
    views = [['country', 6.13, 49.78, 9.3], ['region', 5.98, 49.50, 11.8], ['city', 6.1300, 49.6116, 13.0],
             ['street', 6.1310, 49.6110, 16.5]]
    size = os.path.getsize(f'{site}/data/luxembourg.chunks')
    suites.append({'kind': 'views', 'map': 'data/luxembourg.map', 'views': views, 'frames': 30,
                   'shots': bool(shots), 'shot_prefix': 'luxembourg-', 'data_length': size, 'name': 'luxembourg'})
    if not os.environ.get('QUICK'):
        suites.append({'kind': 'views', 'map': 'data/luxembourg.map', 'views': views, 'frames': 30,
                       'size': [1600, 1200], 'data_length': size, 'name': 'luxembourg-1600'})
    if shots:
        # Bridges over a motorway interchange (layering, square bridge ends).
        suites.append({'kind': 'views', 'map': 'data/luxembourg.map', 'views': [['interchange', 6.1213, 49.5823, 16.8]],
                       'frames': 5, 'shots': True, 'shot_prefix': 'luxembourg-', 'name': 'interchange'})
    # A chunk budget per frame (chunkbudget=MS, here 1 ms: most frames hold one chunk)
    # spreads the work over frames: once settled, the same pixels.
    suites.append({'kind': 'compare', 'a': ['data/luxembourg.map', 'chunkbudget=0'], 'b': ['data/luxembourg.map', 'chunkbudget=1'],
                   'views': views, 'exact': True})
    suites.append({'kind': 'tiers', 'map': 'data/luxembourg.map', 'full': 4,
                   'views': [['tier1', 6.13, 49.70, 10.9, 1], ['tier2', 6.1300, 49.6116, 13.9, 2]]})
    # A track crossing the tier-3 cell border at 6.15234375 E. Its pattern (Style): dashes
    # of max(6 px, 3.5 widths), gaps of max(3 px, 1.5 widths); its width 2.5 m (3.24 px at
    # zoom 17 here, 1.55 Mercator metres a metre) up to 4 px (from zoom 17.3). So 70% dash,
    # a period of 5 widths: 16.2 px at zoom 17, 20 px at 18; at 17.55 that of 18 drawn
    # 2^-0.45 times (14.6 px, a dash of 2.56 widths of 4 px, measured 2.25 to 2.5: the
    # fitting and the antialiased ends); every dash must be at least 2.25 widths long.
    # Dashes in widths of the stroke need a map of manifest version 11 (757b646): format
    # 2 maps (version 6) have no dashes, version 10 dashes in pixels only. An older map
    # is not a failure of the client: the suite is skipped, said so, exit code 3.
    with open(f'{site}/data/luxembourg.map', 'rb') as f:
        lux_version = int.from_bytes(f.read(12)[8:12], 'little')
    dashes_ok = lux_version >= 11
    if not dashes_ok and (not os.environ.get('ONLY') or 'dashes' in os.environ['ONLY'].split(',')):
        with open(f'{work}/outdated', 'a') as f:
            f.write(f'dashes: web/data/luxembourg.map is of manifest version {lux_version}, built before dashes in '
                    f'widths of their stroke (version 11, osmq render-chunks DB --format-v3): suite not run\n')
    if dashes_ok: suites.append({'kind': 'dashes', 'map': 'data/luxembourg.map', 'view': [6.1525, 49.66915], 'colour': [153, 102, 0],
                   'cases': [{'zoom': 17, 'period_px': 16.2, 'fraction': 0.7, 'width_px': 3.24},
                             {'zoom': 18, 'period_px': 20, 'fraction': 0.7, 'width_px': 4},
                             {'zoom': 17.55, 'period_px': 20, 'fraction': 0.7, 'width_px': 4}],
                   'min_widths': 2.25, 'dprs': [1, 2.625],
                   'path': [[6.151857, 49.669102], [6.152099, 49.669102], [6.152340, 49.669126], [6.152662, 49.669149],
                            [6.152876, 49.669184], [6.153145, 49.669218]]})
    # Area patterns (manifest version 13, Map_pack.pattern): the military areas (Waldhof,
    # a depot near Sanem, the barracks of Diekirch), hatched red at 45 degrees, 1 px every
    # 8 px (12.5% of the area), at alpha 0.45 over what is drawn under it (woods, grass,
    # their fill), at the one of these points where the window is the most plain without
    # patterns (measured on its plain pixels: the forest's tracks left out); at zooms 16
    # (the step's period) and 17.4 (that of 17 drawn 2^0.4 times: 10.6 px), dpr 1 and
    # 2.625, and a page panned 40 px east. An older map is skipped, said so, exit code 3.
    patterns_ok = lux_version >= 13
    if not patterns_ok and (not os.environ.get('ONLY') or 'patterns' in os.environ['ONLY'].split(',')):
        with open(f'{work}/outdated', 'a') as f:
            f.write(f'patterns: web/data/luxembourg.map is of manifest version {lux_version}, built before area '
                    f'patterns (version 13, osmq render-chunks DB --format-v3): suite not run\n')
    if patterns_ok: suites.append({'kind': 'patterns', 'map': 'data/luxembourg.map',
                   'views': [[6.17448, 49.65177], [6.17557, 49.65227], [6.17665, 49.65276], [5.94905, 49.5443],
                             [5.94994, 49.54363], [5.95083, 49.54297], [5.95172, 49.5423], [6.16459, 49.87643],
                             [6.16664, 49.87549], [6.16767, 49.87643], [6.16869, 49.87737]],
                   'colour': [210, 60, 60], 'alpha': 0.45, 'angle': 45, 'spacing_px': 8,
                   'share': 0.125, 'zooms': [16, 17.4], 'dprs': [1, 2.625], 'pan_px': 40, 'min_plain': 0.5})
    # Strokes beside their line (manifest version 13 with its section "offsets",
    # Map_pack.offset): cycle lanes, blue, 1.5 px wide inside the road's edge, at half
    # its width less 0.75 px from its centre: Route de Luxembourg (primary, lanes on both
    # sides) and Rue Antoine Meyer (residential, cycleway:right=lane only: its left side
    # must stay empty), at zooms 16.5 and 18 (the primary's width clamped to 27 px, the
    # street's to 17), dpr 1 and 2.625. A map without the section is skipped, said so, exit code 3.
    with open(f'{site}/data/luxembourg.map', 'rb') as f:
        offsets_ok = lux_version >= 13 and b'offsets' in f.read()
    if not offsets_ok and (not os.environ.get('ONLY') or 'offsets' in os.environ['ONLY'].split(',')):
        with open(f'{work}/outdated', 'a') as f:
            f.write(f'offsets: web/data/luxembourg.map has no strokes beside their line (manifest version '
                    f'{lux_version}, built before them): suite not run\n')
    if offsets_ok: suites.append({'kind': 'offsets', 'map': 'data/luxembourg.map',
                   'lines': [{'name': 'Route de Luxembourg', 'view': [5.8969123, 49.6586676], 'angle': -178.7,
                              'sides': ['left', 'right'], 'ref': {'metres': 10.5, 'min_px': 1.4, 'max_px': 27}},
                             {'name': 'Rue Antoine Meyer', 'view': [6.1156524, 49.6032752], 'angle': -46.9,
                              'sides': ['right'], 'ref': {'metres': 6.5, 'min_px': 0.8, 'max_px': 17}}],
                   'colour': [42, 106, 212],
                   'ref_k': 0.5, 'px': -0.75, 'zooms': [16.5, 18], 'dprs': [1, 2.625], 'reach_px': 20,
                   'tolerance_px': 0.5, 'centre_px': 0.5})
    # Also on a fresh page (its index pages loading with the view), for both paths. The
    # worker waits for the geometry 500 ms at most, too short on a busy machine: here a
    # minute, to check the order and not the machine.
    suites.append({'kind': 'order', 'map': 'data/luxembourg.map', 'view': [6.1300, 49.6116, 14.0], 'size': [1600, 1200],
                   'params': ['labelworker=0', 'labelworker=0&chunkbudget=1', 'labelworkerhold=60000'], 'max_early': 2, 'max_early_fresh': 2, 'min_labels': 8})
    # The label worker failing at its start and later: the page places the labels.
    suites.append({'kind': 'fallback', 'map': 'data/luxembourg.map', 'views': [[6.1300, 49.6110, 17], [6.1400, 49.6080, 17]],
                   'modes': ['start', 'init', 'crash', 'silent', 'kill']})
# The Rust decoder against the OCaml one: the same indices, so the same pixels, but for
# the smoothed lines, which only the Rust one makes (smooth=0).
li_views = [['country', 9.53, 47.17, 11.0], ['city', 9.5209, 47.1410, 14.5], ['street', 9.5215, 47.1395, 17.0]]
mc_views = [['whole', 7.4200, 43.7380, 14.3], ['harbour', 7.4245, 43.7350, 16.2], ['street', 7.4275, 43.7395, 18.2]]
for name, views in [('monaco', mc_views), ('liechtenstein', li_views)]:
    if has(f'{name}.map'):
        suites.append({'kind': 'compare', 'a': [f'data/{name}.map', 'smooth=0'], 'b': [f'data/{name}.map', 'smooth=0&decoder=ocaml'],
                       'views': views, 'exact': True})
only = os.environ.get('ONLY')
if only:
    suites = [su for su in suites if su['kind'] in only.split(',')]
plan = {'base': f'http://127.0.0.1:{port}/', 'slow_base': f'http://127.0.0.1:{slow}/', 'tmp': work,
        'out': os.environ.get('SHOTS_DIR', 'web/screenshots') if shots else None, 'gl': [gl] if gl else ['gpu', 'swiftshader'], 'suites': suites,
        'results': f'{work}/results.json'}
plan['browsers'] = int(os.environ.get('CHUNKS_BROWSERS', '2'))
json.dump(plan, open(f'{work}/plan.json', 'w'))
if not suites and not os.path.exists(f'{work}/outdated'):
    print('SKIP: no chunked map in web/data/ (osmq render-chunks DB --out web/data)')
PY
# Suites skipped for an outdated map: said so, and a skip is not a pass (exit code 3 if
# nothing failed).
outdated=0
if [ -s "$WORK/outdated" ]; then sed 's/^/OUTDATED MAP: /' "$WORK/outdated"; outdated=3; fi
grep -q '"suites": \[\]' "$WORK/plan.json" && exit $outdated
set +e
timeout ${CHUNKS_TIMEOUT:-3600} node web/test/chunks.mjs "$WORK/plan.json"
code=$?
set -e
if [ $code -eq 2 ]; then exit 0; fi
if [ $outdated -ne 0 ]; then
  sed 's/^/OUTDATED MAP: /' "$WORK/outdated"
  [ $code -ne 0 ] || code=$outdated
fi
[ -f "$WORK/results.json" ] && cp "$WORK/results.json" "${RESULTS:-/dev/null}" 2>/dev/null || true
if [ -n "${SHOTS:-}" ] && command -v pngquant > /dev/null; then
  for f in web/screenshots/monaco-map-*.png web/screenshots/luxembourg-*.png; do
    [ -f "$f" ] && { pngquant --force --skip-if-larger --output "$f" 64 "$f" || true; }
  done
fi
exit $code
