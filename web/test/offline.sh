#!/bin/sh
# Headless acceptance test of the offline application (M8): the offline store, the
# service worker, manifests and identities, eviction, region download. See offline.mjs
# for the checks (a: warm reload without range requests; b: the server stopped, same
# pixels and route; c: a regenerated map and cell pack, nothing stale drawn nor routed
# on; d: eviction under a small cap; f: region download, then offline views and routes
# equal to native full-graph routes; bench: frame times of a cold benchmark path with
# the chunks from the network and from the store).
#
# Data (not regenerated here, not in web/data): OFFLINE_DATA (default
# ../osm-ng-scratch/offline/data) holds maps/NAME.{map,mapidx,chunks} (luxembourg, idf/paris)
# and regen/{v1,v2}/regen.{map,mapidx,chunks,rcells,rchunks} (two versions of Monaco: map
# chunks of 16 and 8 kB with manifests in pages of 16 chunks, cells of 64 and 32 kB; see
# web/README.md "Offline" for the commands);
# PACKS (default ../osm-ng-scratch/m8r/packs3) the cell packs NAME.{rcells,rchunks} and
# the monolithic packs NAME.routing of the native reference. Scratch (WORK, default
# ../osm-ng-scratch/offline/run): the server log, the browser profiles (OPFS lives
# there, hence not under /tmp), deleted at the end.
#
#   web/test/offline.sh                 (CHECKS="a b c d f bench" by default;
#                                        REGIONS="luxembourg paris" for a and b;
#                                        OSM_NG_GL as the other tests, OSM_NG_BUILD_DIR;
#                                        OFFLINE_TIMEOUT, default 5400 s: the whole run;
#                                        OFFLINE_QUERY=K=V&...: added to every page's URL;
#                                        OFFLINE_POIS, OFFLINE_REGION_VIEWS: check f, below)
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}
cd "$(dirname "$0")/../.."
ROOT=$(pwd)
DATA=${OFFLINE_DATA:-$ROOT/../osm-ng-scratch/offline/data}
PACKS=${PACKS:-$ROOT/../osm-ng-scratch/m8r/packs3}
WORK=${WORK:-$ROOT/../osm-ng-scratch/offline/run}
dune build --root . --build-dir "$BUILD" @web/site
(cd routing-rs && cargo build --offline --release --quiet -p cch-build 2> /dev/null || cargo build --offline --release -p cch-build)
rm -rf "$WORK"
mkdir -p "$WORK/site/data/idf"
trap 'rm -rf "$WORK"' EXIT INT TERM
# The site: the build's files, its data, then the maps and cell packs of the test.
for f in "$ROOT/$BUILD/default/web"/*; do
  [ "$(basename "$f")" = data ] || ln -s "$f" "$WORK/site/"
done
for f in "$ROOT/$BUILD/default/web/data"/*; do
  [ -f "$f" ] && ln -s "$f" "$WORK/site/data/"
done
link() { [ -f "$1" ] && ln -sfn "$1" "$WORK/site/data/$2"; return 0; }
for r in luxembourg; do
  link "$DATA/maps/$r.map" $r.map; link "$DATA/maps/$r.mapidx" $r.mapidx; link "$DATA/maps/$r.chunks" $r.chunks
  link "$PACKS/$r.rcells" $r.rcells; link "$PACKS/$r.rchunks" $r.rchunks
done
link "$DATA/maps/idf/paris.map" idf/paris.map; link "$DATA/maps/idf/paris.mapidx" idf/paris.mapidx; link "$DATA/maps/idf/paris.chunks" idf/paris.chunks
link "$PACKS/idf.rcells" idf/paris.rcells; link "$PACKS/idf.rchunks" idf/paris.rchunks
PORT=${PORT:-8843}
python3 - "$WORK" "$PORT" "$ROOT" "$DATA" "$PACKS" "${OSM_NG_GL:-swiftshader}" "${CHECKS:-a b c d f bench}" "${REGIONS:-luxembourg paris}" <<'PY'
import json, os, sys
work, port, root, data, packs, gl, checks, regions = sys.argv[1:9]
site = f'{work}/site'
plan = {'base': f'http://127.0.0.1:{port}/', 'port': int(port), 'site': site, 'serve': f'{root}/web/serve.py',
        'log': f'{work}/http.log', 'work': work, 'gl': gl, 'relay': f'{work}/relay',
        'checks': checks.split(), 'regions': [], 'timeout_s': int(os.environ.get('OFFLINE_TIMEOUT', '5400')),
        'query': os.environ.get('OFFLINE_QUERY', '')}
lux_native = f'{packs}/luxembourg.routing'
if 'luxembourg' in regions.split() and os.path.exists(f'{site}/data/luxembourg.rcells'):
    plan['regions'].append({'name': 'luxembourg', 'map': 'data/luxembourg.map', 'routing': 'data/luxembourg.rcells',
                            'view': [6.1300, 49.6110, 15], 'route': [[6.1265, 49.6095], [6.1345, 49.6130]], 'profile': 'car',
                            'native': lux_native if os.path.exists(lux_native) else None})
if 'paris' in regions.split() and os.path.exists(f'{site}/data/idf/paris.rcells'):
    # No native reference: the IdF pack takes more memory than the test's budget.
    plan['regions'].append({'name': 'paris', 'map': 'data/idf/paris.map', 'routing': 'data/idf/paris.rcells',
                            'view': [2.3475, 48.8550, 15], 'route': [[2.3380, 48.8530], [2.3560, 48.8580]], 'profile': 'car'})
if os.path.exists(f'{data}/regen/v2/regen.rcells'):
    plan['regen'] = {'dir': f'{data}/regen', 'view': [7.4225, 43.7342, 16], 'route': [[7.4206, 43.7312], [7.4235, 43.7355]],
                     'midView': [7.4180, 43.7320, 17], 'panTo': [[7.4330, 43.7470, 17], [7.4250, 43.7400, 13], [7.4250, 43.7400, 11]],
                     'midRoute': [[7.4130, 43.7280], [7.4380, 43.7480]], 'native': f'{packs}/monaco.routing'}
if os.path.exists(f'{site}/data/luxembourg.rcells'):
    plan['cap'] = {'name': 'luxembourg', 'capMb': 4, 'map': 'data/luxembourg.map', 'routing': 'data/luxembourg.rcells',
                   'view': [6.1300, 49.6110, 15], 'route': [[6.1265, 49.6095], [6.1345, 49.6130]], 'profile': 'car',
                   'path': [[6.1100, 49.6000, 15], [6.1500, 49.6200, 15], [6.0900, 49.6150, 15], [6.1700, 49.5900, 15], [5.9800, 49.5000, 14]],
                   'route2': [[5.9700, 49.4950], [5.9900, 49.5050]]}
    plan['region'] = {'name': 'luxembourg', 'map': 'data/luxembourg.map', 'routing': 'data/luxembourg.rcells',
                      'view': [6.1300, 49.6110, 14], 'views': [[6.1300, 49.6110, 15], [6.1220, 49.6070, 16], [6.1380, 49.6150, 16]],
                      'pairs': 120, 'native': lux_native}
    # OFFLINE_POIS=Z (a map with points of interest): views of the region at Z and more must
    # place some offline, as many eligible as online; OFFLINE_REGION_VIEWS=x,y,z;...: the
    # offline views instead of these.
    if os.environ.get('OFFLINE_POIS'):
        plan['region']['pois'] = float(os.environ['OFFLINE_POIS'])
    if os.environ.get('OFFLINE_REGION_VIEWS'):
        plan['region']['views'] = [[float(x) for x in v.split(',')] for v in os.environ['OFFLINE_REGION_VIEWS'].split(';')]
    plan['bench'] = [{'map': 'data/luxembourg.map', 'path': 'lux-pan', 'rounds': 3}]
if os.path.exists(f'{site}/data/idf/paris.map'):
    plan.setdefault('bench', []).append({'map': 'data/idf/paris.map', 'path': 'paris-pan', 'rounds': 3})
json.dump(plan, open(f'{work}/plan.json', 'w'), indent=1)
PY
# The native reference: cch route, run by this relay for offline.mjs (node never starts it).
mkdir -p "$WORK/relay"
web/test/native_relay.sh "$WORK/relay" "${CARGO_TARGET_DIR:-$ROOT/routing-rs/target}/release/cch" &
RELAY=$!
trap 'kill $RELAY 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
# offline.mjs bounds its own waits and stops after OFFLINE_TIMEOUT s (default 5400);
# this timeout is only the last resort (it would leave browsers behind).
timeout $((${OFFLINE_TIMEOUT:-5400} + 300)) node web/test/offline.mjs "$WORK/plan.json"
