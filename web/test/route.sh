#!/bin/sh
# Headless test of routing in the viewer (both builds), against the native runtime:
# clicks, drags, profile changes and 10,000 random queries per region, every result
# compared with `cch route` on the same inputs; the alternatives of a route, those of
# `cch route --alternatives`, and what selecting them does; pixels of the route along the native
# polyline; no console or WebGL error; the wasm memory views made once. See route.mjs.
# Needs web/data/{monaco,liechtenstein}.{map,chunks,routing} (or .pack with MAP=pack) and
# web/data/routing.wasm (missing regions are skipped: the last line names them; exit
# code 3 when none ran), and builds routing-rs's cch tool. GL: OSM_NG_GL if set, else the
# GPU when the browser starts with it, else SwiftShader.
#
#   web/test/route.sh            (SHOTS=1 also writes the route screenshots of web/screenshots/;
#                                 MAP=pack runs on the M6a packs instead of the chunked maps;
#                                 REGIONS="monaco liechtenstein luxembourg" the regions run
#                                 (luxembourg only with a luxembourg.routing; a heavy run);
#                                 TIMINGS=1 measures the routing on thousands of queries, for
#                                 figures to keep (5 minutes more on Luxembourg), not on 200;
#                                 CELLS=0 skips the cell packs of M8; BYTES_ONLY=1 only measures
#                                 the bytes and requests of the cell packs per profile; ROUTING_DATA=DIR also takes
#                                 NAME.routing from DIR when web/data has none, copied into the
#                                 site for the run only, e.g. a Luxembourg pack kept out of web/data)
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
if [ -z "${NO_BUILD:-}" ]; then
  routing-rs/build-wasm.sh > /dev/null   # cargo does nothing when it is up to date
  (cd routing-rs && cargo build --offline --release --quiet -p cch-build 2> /dev/null || cargo build --offline --release -p cch-build)
  dune build --root . --build-dir "$BUILD" @web/site
fi
SITE=$BUILD/default/web
CCH=${CARGO_TARGET_DIR:-routing-rs/target}/release/cch; export CCH
# Cell packs (M8) of the routing packs, written into the site (they are derived from
# data/NAME.routing, the monolithic pack the native reference uses).
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-route-XXXXXX")
COPIED=
RELAY=
trap 'kill $SERVER $RELAY 2>/dev/null; rm -rf "$WORK" $COPIED' EXIT INT TERM
for r in monaco liechtenstein luxembourg; do
  # Small packs: small cells (several per group, so that they are fetched lazily);
  # Luxembourg: the tool's default (128 KiB cells).
  case $r in monaco) size="--max-bytes 65536 --cells 0";; liechtenstein) size="--max-bytes 131072 --cells 0";; *) size=;; esac
  pack=web/data/$r.routing
  if [ ! -f $pack ] && [ -n "${ROUTING_DATA:-}" ] && [ -f "$ROUTING_DATA/$r.routing" ]; then
    pack=$ROUTING_DATA/$r.routing
    cp "$pack" "$SITE/data/$r.routing"
    COPIED="$COPIED $SITE/data/$r.routing"
  fi
  if [ -f $pack ]; then
    $CCH cells $pack "$SITE/data/$r" $size > /dev/null
  fi
done
PORT=${PORT:-$(python3 web/test/free_port.py)}
python3 web/serve.py "$SITE" --port "$PORT" > "$WORK/http.log" 2>&1 &
SERVER=$!
# The native reference: cch route, run by this relay for route.mjs (node never starts it).
mkdir -p "$WORK/relay"
web/test/native_relay.sh "$WORK/relay" "$CCH" &
RELAY=$!
sleep 1
for p in $SERVER; do
  kill -0 "$p" 2> /dev/null || { echo "route.sh: a server did not start (port $PORT taken?)" >&2; exit 1; }
done
python3 - "$WORK" "$PORT" "$SITE" "${OSM_NG_GL:-}" "${SHOTS:-}" "${RANDOM_QUERIES:-10000}" "${MAP:-map}" "${CELLS:-1}" "${REGIONS:-monaco liechtenstein luxembourg}" "${ROUTING_DATA:-}" <<'PY'
import json, os, sys
work, port, site, gl, shots, random, map_kind, cells, wanted, extra = sys.argv[1:11]
wanted = wanted.split()
regions = []
if 'monaco' in wanted and os.path.exists(f'{site}/data/monaco.routing'):
    rock, port_, harbour_east = [7.4206, 43.7312], [7.4235, 43.7355], [7.4262, 43.7372]
    regions.append({'name': 'monaco', 'view': [7.4225, 43.7342, 16], 'width': 800, 'height': 600,
                    'box': [7.4090, 43.7230, 7.4400, 43.7520],
                    # Two alternatives (frame coordinates), and a profile to change to; a route
                    # whose alternatives need cells that it did not.
                    'alternatives': {'profile': 'car', 'metric': 0, 'other': 'foot', 'zoom': 15.4,
                                     'from': [24620, 23899.5], 'to': [26789.5, 25399.5],
                                     'fetches': {'profile': 'foot', 'from': [27014.4, 25836.4], 'to': [25832.4, 23618.8]}},
                    'cases': [
                        {'name': 'rock-to-port', 'profile': 'car', 'metric': 0, 'from': rock, 'to': port_,
                         'drag': {'to': harbour_east, 'steps': 12}, 'shot': 'monaco-route-car'},
                        {'name': 'rock-to-port', 'profile': 'foot', 'metric': 2, 'from': rock, 'to': port_,
                         'drag': {'to': harbour_east, 'steps': 12}, 'shot': 'monaco-route-foot'},
                        {'name': 'rock-to-port', 'profile': 'bicycle', 'metric': 1, 'from': rock, 'to': port_,
                         'drag': {'slot': 0, 'to': [7.4180, 43.7322], 'steps': 6}}]})
if 'liechtenstein' in wanted and os.path.exists(f'{site}/data/liechtenstein.routing'):
    regions.append({'name': 'liechtenstein', 'view': [9.5300, 47.1700, 11.0], 'width': 800, 'height': 600,
                    'box': [9.4800, 47.0500, 9.6300, 47.2700],
                    'alternatives': {'profile': 'bicycle', 'metric': 1, 'other': 'foot', 'zoom': 13,
                                     'from': [-41798.5, -22195.5], 'to': [-35771, -18850.5],
                                     'fetches': {'profile': 'bicycle', 'from': [-37748.9, -22026.2], 'to': [-30940.2, -22740.9]}},
                    'cases': [
                        {'name': 'balzers-to-ruggell', 'profile': 'car', 'metric': 0, 'from': [9.4985, 47.0663], 'to': [9.5254, 47.2440],
                         'drag': {'to': [9.5560, 47.2280], 'steps': 8}, 'shot': 'liechtenstein-route'},
                        {'name': 'balzers-to-ruggell', 'profile': 'foot', 'metric': 2, 'from': [9.4985, 47.0663], 'to': [9.5254, 47.2440]}]})
# Cell packs: a short route in strict mode (cells fetched around the endpoints), a drag,
# a long one in hybrid mode (cells fetched while unpacking), then every cell loaded and
# the random queries; then a turn that a relation of OpenStreetMap forbids (`restricted`: the
# points of the roads before, at and after the junction, and a route through it): the car
# goes round, the bicycle turns.
cell_cases = {
    'monaco': {'view': [7.4225, 43.7342, 16], 'short': {'profile': 'foot', 'metric': 2, 'from': [7.4206, 43.7312], 'to': [7.4235, 43.7355]},
               'drag': [7.4262, 43.7372], 'long': {'metric': 0, 'from': [7.4110, 43.7270], 'to': [7.4370, 43.7490]},
               'restricted': {'turn': [[7.41551, 43.7285719], [7.4155621, 43.7285812], [7.4155172, 43.7286043]],
                              'from': [7.4153843, 43.7285715], 'to': [7.4154210, 43.7286610]}},
    'liechtenstein': {'view': [9.5210, 47.1410, 15], 'short': {'profile': 'car', 'metric': 0, 'from': [9.5175, 47.1395], 'to': [9.5250, 47.1430]},
                      'drag': [9.5280, 47.1445], 'long': {'metric': 0, 'from': [9.4985, 47.0663], 'to': [9.5254, 47.2440]},
                      'restricted': {'turn': [[9.5222669, 47.1365179], [9.5222751, 47.1364146], [9.5223279, 47.1365088]],
                                     'from': [9.5222673, 47.1365367], 'to': [9.5223316, 47.1365301]}},
    'luxembourg': {'view': [6.1300, 49.6110, 15], 'short': {'profile': 'car', 'metric': 0, 'from': [6.1265, 49.6095], 'to': [6.1345, 49.6130]},
                   'drag': [6.1370, 49.6140], 'long': {'metric': 0, 'from': [5.9800, 49.4950], 'to': [6.1600, 50.1100]}},
}
if 'luxembourg' in wanted and os.path.exists(f'{site}/data/luxembourg.routing'):
    regions.append({'name': 'luxembourg', 'view': [6.1300, 49.6110, 15], 'width': 800, 'height': 600,
                    'box': [5.75, 49.45, 6.50, 50.17], 'cases': []})
# The regions asked for and not run, with why (the script's last line).
ran = {r['name'] for r in regions}
with open(f'{work}/skipped', 'w') as f:
    for name in wanted:
        if name not in ran:
            f.write(f"{name} (no web/data/{name}.routing{' nor ROUTING_DATA/' + name + '.routing' if extra else ''})\n")
for r in regions:
    # The monolithic pack the native reference reads.
    if extra and not os.path.exists(f"web/data/{r['name']}.routing"):
        r['data'] = extra
    if cells == '1' and os.path.exists(f"{site}/data/{r['name']}.rcells"):
        r['cells'] = cell_cases[r['name']]
plan = {'base': f'http://127.0.0.1:{port}/', 'tmp': work, 'relay': f'{work}/relay', 'data': 'web/data',
        'out': 'web/screenshots' if shots else None, 'targets': ['wasm', 'js'],
        'gl': [gl] if gl else ['gpu', 'swiftshader'], 'random': int(random), 'regions': regions, 'timeout_ms': 120000,
        'timings': os.environ.get('TIMINGS') == '1', 'map': map_kind, 'bytesOnly': os.environ.get('BYTES_ONLY') == '1'}
json.dump(plan, open(f'{work}/plan.json', 'w'))
PY
# The last line says what did not run: a region without its routing pack, or everything
# (no region: exit code 3; no browser: 0, as the other suites).
skipped=$(tr '\n' ' ' < "$WORK/skipped")
if grep -q '"regions": \[\]' "$WORK/plan.json"; then
  echo "route.sh: SKIP: no region run: ${skipped}(osmq routing-pack DB --map web/data/NAME.map --out web/data/NAME.routing)"
  exit 3
fi
set +e
node web/test/route.mjs "$WORK/plan.json"
code=$?
set -e
if [ $code -eq 2 ]; then echo "route.sh: SKIP: no headless browser"; exit 0; fi
if [ -n "${SHOTS:-}" ] && command -v pngquant > /dev/null; then
  for f in web/screenshots/*-route*.png; do pngquant --force --skip-if-larger --output "$f" 64 "$f" || true; done
fi
if [ -n "$skipped" ]; then echo "route.sh: exit $code; SKIPPED regions: $skipped"; else echo "route.sh: exit $code; no region skipped"; fi
exit $code
