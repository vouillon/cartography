#!/bin/sh
# Headless test of routing in the viewer (both builds), against the native runtime:
# clicks, drags, profile changes and 10,000 random queries per region, every result
# compared with `cch route` on the same inputs; pixels of the route along the native
# polyline; no console or WebGL error; the wasm memory views made once. See route.mjs.
# Needs web/data/{monaco,liechtenstein}.{map,chunks,routing} (or .pack with MAP=pack) and web/data/routing.wasm
# (missing regions are skipped), and builds routing-rs's cch tool. GL: OSM_NG_GL if
# set, else the GPU when the browser starts with it, else SwiftShader.
#
#   web/test/route.sh            (SHOTS=1 also writes the route screenshots of web/screenshots/;
#                                 MAP=pack runs on the M6a packs instead of the chunked maps)
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
routing-rs/build-wasm.sh > /dev/null   # cargo does nothing when it is up to date
(cd routing-rs && cargo build --offline --release --quiet -p cch-build 2> /dev/null || cargo build --offline --release -p cch-build)
dune build --build-dir "$BUILD" @web/site
SITE=$BUILD/default/web
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-route-XXXXXX")
PORT=${PORT:-8768}
python3 web/serve.py "$SITE" --port "$PORT" > "$WORK/http.log" 2>&1 &
SERVER=$!
trap 'kill $SERVER 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
sleep 1
python3 - "$WORK" "$PORT" "$SITE" "${OSM_NG_GL:-}" "${SHOTS:-}" "${RANDOM_QUERIES:-10000}" "${MAP:-map}" <<'PY'
import json, os, sys
work, port, site, gl, shots, random, map_kind = sys.argv[1:8]
regions = []
if os.path.exists(f'{site}/data/monaco.routing'):
    rock, port_, harbour_east = [7.4206, 43.7312], [7.4235, 43.7355], [7.4262, 43.7372]
    regions.append({'name': 'monaco', 'view': [7.4225, 43.7342, 16], 'width': 800, 'height': 600,
                    'box': [7.4090, 43.7230, 7.4400, 43.7520],
                    'cases': [
                        {'name': 'rock-to-port', 'profile': 'car', 'metric': 0, 'from': rock, 'to': port_,
                         'drag': {'to': harbour_east, 'steps': 12}, 'shot': 'monaco-route-car'},
                        {'name': 'rock-to-port', 'profile': 'foot', 'metric': 2, 'from': rock, 'to': port_,
                         'drag': {'to': harbour_east, 'steps': 12}, 'shot': 'monaco-route-foot'},
                        {'name': 'rock-to-port', 'profile': 'bicycle', 'metric': 1, 'from': rock, 'to': port_,
                         'drag': {'slot': 0, 'to': [7.4180, 43.7322], 'steps': 6}}]})
if os.path.exists(f'{site}/data/liechtenstein.routing'):
    regions.append({'name': 'liechtenstein', 'view': [9.5300, 47.1700, 11.0], 'width': 800, 'height': 600,
                    'box': [9.4800, 47.0500, 9.6300, 47.2700],
                    'cases': [
                        {'name': 'balzers-to-ruggell', 'profile': 'car', 'metric': 0, 'from': [9.4985, 47.0663], 'to': [9.5254, 47.2440],
                         'drag': {'to': [9.5560, 47.2280], 'steps': 8}, 'shot': 'liechtenstein-route'},
                        {'name': 'balzers-to-ruggell', 'profile': 'foot', 'metric': 2, 'from': [9.4985, 47.0663], 'to': [9.5254, 47.2440]}]})
plan = {'base': f'http://127.0.0.1:{port}/', 'tmp': work, 'cch': 'routing-rs/target/release/cch', 'data': 'web/data',
        'out': 'web/screenshots' if shots else None, 'targets': ['wasm', 'js'],
        'gl': [gl] if gl else ['gpu', 'swiftshader'], 'random': int(random), 'regions': regions, 'timeout_ms': 120000,
        'map': map_kind}
json.dump(plan, open(f'{work}/plan.json', 'w'))
if not regions:
    print('SKIP: no routing pack in web/data/ (osmq routing-pack DB --map web/data/monaco.pack --out web/data/monaco.routing)')
PY
grep -q '"regions": \[\]' "$WORK/plan.json" && exit 0
set +e
node web/test/route.mjs "$WORK/plan.json"
code=$?
set -e
if [ $code -eq 2 ]; then exit 0; fi
if [ -n "${SHOTS:-}" ] && command -v pngquant > /dev/null; then
  for f in web/screenshots/*-route*.png; do pngquant --force --skip-if-larger --output "$f" 64 "$f" || true; done
fi
exit $code
