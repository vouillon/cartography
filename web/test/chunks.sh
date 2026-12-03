#!/bin/sh
# Headless tests and measurements of the chunked maps (M6b), driver chunks.mjs:
# - Monaco: the chunked renderer (tier 3, layering off) against the M6a renderer at the
#   three reference views, pixel by pixel (differences only on antialiased edges);
# - Luxembourg, served with 40 ms of latency: a scripted path from the country to the
#   street and back with a small cache (16 MB): never a blank frame once the first tier
#   is drawn, the cache under its limit, no error; then a fast pan that must abort
#   requests;
# - Luxembourg: four views on fresh pages: bytes and requests, time to the settled
#   frame, GPU time per frame (timer queries), CPU time; both fill paths when
#   web/data/luxembourg-stencil.map exists (stencil fans by element buffer and by
#   WEBGL_multi_draw; also at 1600x1200 unless QUICK=1), and the pixel comparison of the
#   two paths (differences only on edges);
# - Luxembourg: tiers 1 and 2 against the full data near their most detailed zoom
#   (simplification artefacts, measured only);
# - coded triangles (M6c): on maps built with --fill all (Monaco, Liechtenstein), the
#   triangles drawn from the stored indices and from the coded ones, pixel for pixel
#   (identical: same points, same triangles); Luxembourg's coded map against its
#   triangles map (built apart, so chunked apart: AA tolerance) and its views measured.
# GL: OSM_NG_GL if set, else the GPU when the browser starts with it, else SwiftShader.
#
#   web/test/chunks.sh       (SHOTS=1 also writes the screenshots of web/screenshots/)
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
dune build --build-dir "$BUILD" @web/site
SITE=$BUILD/default/web
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-chunks-XXXXXX")
PORT=${PORT:-8772}
SLOW=$((PORT + 1))
python3 web/serve.py "$SITE" --port "$PORT" > "$WORK/http.log" 2>&1 &
FAST_PID=$!
python3 web/serve.py "$SITE" --port "$SLOW" --latency 40 --log "$WORK/slow.log" > "$WORK/http-slow.log" 2>&1 &
SLOW_PID=$!
trap 'kill $FAST_PID $SLOW_PID 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
sleep 1
python3 - "$WORK" "$PORT" "$SLOW" "$SITE" "${OSM_NG_GL:-}" "${SHOTS:-}" <<'PY'
import json, os, sys
work, port, slow, site, gl, shots = sys.argv[1:7]
has = lambda f: os.path.exists(f'{site}/data/{f}')
suites = []
if has('monaco.map') and has('monaco.pack'):
    # Port Hercule is sea (when the database was assembled with --pbf), the Palace land.
    suites.append({'kind': 'equivalence', 'pack': 'data/monaco.pack', 'map': 'data/monaco.map', 'tier': 3, 'max_far': 0.0005,
                   'points': [[7.4265, 43.7350, [170, 211, 223], 'sea (Port Hercule)', 14], [7.4203, 43.7312, [242, 239, 233], 'land (Palace)', 16]],
                   'views': [['whole', 7.4200, 43.7380, 14.3], ['harbour', 7.4245, 43.7350, 16.2], ['street', 7.4275, 43.7395, 18.2]]})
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
                   'fast_pan': {'from': [6.10, 49.60], 'to': [6.20, 49.62], 'zoom': 16.5, 'moves': 24}})
    views = [['country', 6.13, 49.78, 9.3], ['region', 5.98, 49.50, 11.8], ['city', 6.1300, 49.6116, 13.0],
             ['street', 6.1310, 49.6110, 16.5]]
    size = os.path.getsize(f'{site}/data/luxembourg.chunks')
    suites.append({'kind': 'views', 'map': 'data/luxembourg.map', 'fill': 'triangles', 'views': views, 'frames': 30,
                   'shots': bool(shots), 'shot_prefix': 'luxembourg-', 'data_length': size, 'name': 'triangles'})
    if shots:
        # Bridges over a motorway interchange (layering, square bridge ends).
        suites.append({'kind': 'views', 'map': 'data/luxembourg.map', 'views': [['interchange', 6.1213, 49.5823, 16.8]],
                       'frames': 5, 'shots': True, 'shot_prefix': 'luxembourg-', 'name': 'interchange'})
    suites.append({'kind': 'tiers', 'map': 'data/luxembourg.map', 'full': 3,
                   'views': [['tier1', 6.13, 49.70, 10.9, 1], ['tier2', 6.1300, 49.6116, 13.9, 2]]})
    if has('luxembourg-stencil.map'):
        ssize = os.path.getsize(f'{site}/data/luxembourg-stencil.chunks')
        # Stencil fans from an element buffer, then through WEBGL_multi_draw.
        for fill in ['stencil', 'stencil-multi']:
            suites.append({'kind': 'views', 'map': 'data/luxembourg-stencil.map', 'fill': fill, 'views': views, 'frames': 30,
                           'data_length': ssize, 'name': fill})
        # Both paths on four times the pixels: what scales with the fill area.
        if not os.environ.get('QUICK'):
            suites.append({'kind': 'views', 'map': 'data/luxembourg.map', 'fill': 'triangles', 'views': views, 'frames': 30,
                           'size': [1600, 1200], 'data_length': size, 'name': 'triangles-1600'})
            suites.append({'kind': 'views', 'map': 'data/luxembourg-stencil.map', 'fill': 'stencil', 'views': views,
                           'frames': 30, 'size': [1600, 1200], 'data_length': ssize, 'name': 'stencil-1600'})
        suites.append({'kind': 'compare_fill', 'maps': {'triangles': 'data/luxembourg.map', 'stencil': 'data/luxembourg-stencil.map'},
                       'views': views, 'max_far': 0.001})
        if shots:
            suites.append({'kind': 'compare_fill', 'shots': True, 'shot_prefix': 'luxembourg-fill-',
                           'maps': {'triangles': 'data/luxembourg.map', 'stencil': 'data/luxembourg-stencil.map'},
                           'views': [['city', 6.1300, 49.6116, 13.0]]})
# Coded triangles against stored indices.
li_views = [['country', 9.53, 47.17, 11.0], ['city', 9.5209, 47.1410, 14.5], ['street', 9.5215, 47.1395, 17.0]]
mc_views = [['whole', 7.4200, 43.7380, 14.3], ['harbour', 7.4245, 43.7350, 16.2], ['street', 7.4275, 43.7395, 18.2]]
for name, views in [('monaco', mc_views), ('liechtenstein', li_views)]:
    if has(f'{name}-all.map'):
        suites.append({'kind': 'compare', 'a': [f'data/{name}-all.map', 'triangles'], 'b': [f'data/{name}-all.map', 'triangles-coded'],
                       'views': views, 'exact': True})
if has('luxembourg-coded.map') and has('luxembourg.map'):
    views = [['country', 6.13, 49.78, 9.3], ['region', 5.98, 49.50, 11.8], ['city', 6.1300, 49.6116, 13.0], ['street', 6.1310, 49.6110, 16.5]]
    suites.append({'kind': 'compare', 'a': ['data/luxembourg.map', 'triangles'], 'b': ['data/luxembourg-coded.map', 'triangles-coded'],
                   'views': views, 'max_far': 0.001})
    suites.append({'kind': 'views', 'map': 'data/luxembourg-coded.map', 'fill': 'triangles-coded', 'views': views, 'frames': 30,
                   'data_length': os.path.getsize(f'{site}/data/luxembourg-coded.chunks'), 'name': 'triangles-coded'})
plan = {'base': f'http://127.0.0.1:{port}/', 'slow_base': f'http://127.0.0.1:{slow}/', 'tmp': work,
        'out': 'web/screenshots' if shots else None, 'gl': [gl] if gl else ['gpu', 'swiftshader'], 'suites': suites,
        'results': f'{work}/results.json'}
json.dump(plan, open(f'{work}/plan.json', 'w'))
if not suites:
    print('SKIP: no chunked map in web/data/ (osmq render-chunks DB --out web/data)')
PY
grep -q '"suites": \[\]' "$WORK/plan.json" && exit 0
set +e
timeout ${CHUNKS_TIMEOUT:-3600} node web/test/chunks.mjs "$WORK/plan.json"
code=$?
set -e
if [ $code -eq 2 ]; then exit 0; fi
[ -f "$WORK/results.json" ] && cp "$WORK/results.json" "${RESULTS:-/dev/null}" 2>/dev/null || true
if [ -n "${SHOTS:-}" ] && command -v pngquant > /dev/null; then
  for f in web/screenshots/monaco-map-*.png web/screenshots/luxembourg-*.png; do
    [ -f "$f" ] && { pngquant --force --skip-if-larger --output "$f" 64 "$f" || true; }
  done
fi
exit $code
