#!/bin/sh
# Headless acceptance test of the offline application (M8): the offline store, the
# service worker, manifests and identities, eviction, region download. See offline.mjs
# for the checks (a: warm reload without range requests; b: the server stopped, same
# pixels and route; c: a regenerated map and cell pack, nothing stale drawn nor routed
# on; d: eviction under a small cap; e: a map updated on the server while a region of the
# version before is downloaded, and its cell pack replaced by ones that name their data;
# f: region download, then offline views and routes equal to native full-graph routes; g: several regions updated together; h: an
# update through patches; i: a small update installed by itself; j: a visit that starts on the
# stored version, then goes to the newest; bench: frame times of a cold benchmark path with
# the chunks from the network and from the store).
#
# Data (not in web/data): OFFLINE_DATA (default _build-offline/data at the root, ignored
# by git) holds maps/NAME.{map,mapidx,chunks} (luxembourg, idf/paris) and
# regen/{v1,v2,v4}/regen.{map,mapidx,chunks,rcells,rchunks} (three versions of Monaco: map
# chunks of 16, 8 and 9 kB with manifests in pages of 16 chunks, cells of 64, 32 and 40 kB);
# PACKS (default OFFLINE_DATA/packs) the cell packs NAME.{rcells,rchunks} and the
# monolithic packs NAME.routing of the native reference. web/test/offline_data.sh builds
# them with this tree's osmq and cch: with OFFLINE_DBS=DIR (a directory of NAME.db:
# monaco, luxembourg, idf), this script first builds what is missing or not of the
# current formats (Île-de-France needs about 6 GB: build it beforehand under that cap).
# Data still missing or outdated is never used: the checks needing it are skipped, the
# last line says which and why, and the exit code is 3 (1 when a check failed). Scratch
# (WORK, default _build-offline/run): the server log, the browser profiles (OPFS lives
# there, hence not under /tmp), deleted at the end.
#
#   web/test/offline.sh                 (CHECKS="a b c d e f g h i j bench" by default;
#                                        REGIONS="luxembourg paris" for a and b;
#                                        OSM_NG_GL: the GPU if the browser has WebGL2
#                                        with it, else software; OSM_NG_BUILD_DIR;
#                                        OFFLINE_TIMEOUT, default 5400 s: the whole run;
#                                        JOBS=N: as many checks at a time (default: 3/4 of the
#                                        cores, 6 at most, fewer when memory is short; 1: one
#                                        after the other, for the load times of a);
#                                        OFFLINE_QUERY=K=V&...: added to every page's URL;
#                                        OFFLINE_DUMP=DIR: the pictures that differ, saved there;
#                                        OFFLINE_SHOT=FILE.png: the drawer with an update, in g,
#                                        and FILE-light.png, FILE-dark.png: with the settings, in i;
#                                        OFFLINE_POIS, OFFLINE_REGION_VIEWS: check f, below;
#                                        OFFLINE_PAIR="OLD.map ... NEW.map LON,LAT,ZOOM": versions
#                                        of a map (their other files beside, of other names) and
#                                        a view of all of it: h measures the update from the
#                                        first to the last, through the patches of each to the
#                                        next;
#                                        OFFLINE_PAIR_PATCHES=DIR: their patches, made before
#                                        OFFLINE_PAIR_ROUTING="OLD.rcells ... NEW.rcells": with
#                                        as many cell packs (with files of their own names
#                                        (cch cell-split --name), or else not split; the
#                                        native reference is NEW.routing, if there))
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}
cd "$(dirname "$0")/../.."
ROOT=$(pwd)
DATA=${OFFLINE_DATA:-$ROOT/_build-offline/data}
PACKS=${PACKS:-$DATA/packs}
WORK=${WORK:-$ROOT/_build-offline/run}
export OFFLINE_DATA="$DATA" PACKS
CHECKS=${CHECKS:-a b c d e f g h i j bench}
REGIONS=${REGIONS:-luxembourg paris}
if [ -z "${NO_BUILD:-}" ]; then
  dune build --root . --build-dir "$BUILD" @web/site ./tools/osmq.exe
  (cd routing-rs && cargo build --offline --release --quiet -p cch-build 2> /dev/null || cargo build --offline --release -p cch-build)
fi
# The data sets the checks need: a and b each region, c, e, g, h, i and j the versions of Monaco, d, f
# and bench Luxembourg.
sets=
has() { case " $1 " in *" $2 "*) return 0 ;; esac; return 1; }
for c in $CHECKS; do
  case $c in
    a|b) for r in $REGIONS; do has "$sets" "$r" || sets="$sets $r"; done ;;
    c|e|g|h|i|j) has "$sets" regen || sets="$sets regen" ;;
    d|f|bench) has "$sets" luxembourg || sets="$sets luxembourg" ;;
    *) echo "offline.sh: unknown check $c" >&2; exit 2 ;;
  esac
done
# Each set built on its own: one that cannot be (a database missing, or without the
# tables it needs) is skipped below, not the end of the run.
if [ -n "${OFFLINE_DBS:-}" ]; then
  for w in $sets; do
    OSM_NG_BUILD_DIR=$BUILD web/test/offline_data.sh "$w" || echo "offline.sh: data set $w not built (offline_data.sh failed, above)"
  done
fi
# Each set present and current, or skipped.
ready=
skipped=
for w in $sets; do
  if why=$(OSM_NG_BUILD_DIR=$BUILD web/test/offline_data.sh --check "$w"); then ready="$ready $w"
  else
    skipped="$skipped $w"
    echo "offline.sh: data set $w not used:"
    echo "$why" | sed 's/^/  /'
  fi
done
rm -rf "$WORK"
mkdir -p "$WORK/site/data/idf"
trap 'rm -rf "$WORK"' EXIT INT TERM
# The site: the build's files, its data, then the maps and cell packs of the test.
for f in "$ROOT/$BUILD/default/web"/*; do
  [ "$(basename "$f")" = data ] || ln -s "$f" "$WORK/site/"
done
for f in "$ROOT/web/data"/*; do
  [ -f "$f" ] && ln -s "$f" "$WORK/site/data/"
done
link() { [ -f "$1" ] && ln -sfn "$1" "$WORK/site/data/$2"; return 0; }
# The site's data/ may hold maps of these names (web/data): only the test's are used.
rm -f "$WORK/site/data/luxembourg".* "$WORK/site/data/regen".*
if has "$ready" luxembourg; then
  link "$DATA/maps/luxembourg.map" luxembourg.map; link "$DATA/maps/luxembourg.mapidx" luxembourg.mapidx; link "$DATA/maps/luxembourg.chunks" luxembourg.chunks
  link "$PACKS/luxembourg.rcells" luxembourg.rcells; link "$PACKS/luxembourg.rcellsidx" luxembourg.rcellsidx; link "$PACKS/luxembourg.rchunks" luxembourg.rchunks
fi
if has "$ready" paris; then
  link "$DATA/maps/idf/paris.map" idf/paris.map; link "$DATA/maps/idf/paris.mapidx" idf/paris.mapidx; link "$DATA/maps/idf/paris.chunks" idf/paris.chunks
  link "$PACKS/idf.rcells" idf/paris.rcells; link "$PACKS/idf.rcellsidx" idf/paris.rcellsidx; link "$PACKS/idf.rchunks" idf/paris.rchunks
fi
# map_patch OLD NEW DIR [OPTIONS]: the patches in DIR, where the chain of OLD is, if it has one.
map_patch() {
  p_old=$1 p_new=$2 p_dir=$3; shift 3
  p_chain=$p_dir/$(basename "${p_old%.*}").$(sha256sum "$p_old" | cut -c1-32).patchchain
  [ ! -f "$p_chain" ] || set -- --chain "$p_chain" "$@"
  "$ROOT/$BUILD/default/tools/osmq.exe" map-patch "$p_old" "$p_new" --out "$p_dir" "$@" > /dev/null
}
REGEN=
has "$ready" regen && REGEN=$DATA/regen
# e, g, h, i, j: the versions under names of their own, as web/deploy_map.py publishes a map.
if [ -n "$REGEN" ] && { has "$CHECKS" e || has "$CHECKS" g || has "$CHECKS" h || has "$CHECKS" i || has "$CHECKS" j; }; then
  mkdir -p "$WORK/dated"
  for v in 1 2 4; do
    "$ROOT/$BUILD/default/tools/osmq.exe" map-split "$REGEN/v$v/regen.map" --out "$WORK/dated" --name "regen-v$v" > /dev/null
  done
  # A third version: another manifest for the first one's content.
  "$ROOT/$BUILD/default/tools/osmq.exe" map-split "$REGEN/v1/regen.map" --out "$WORK/dated" --name regen-v3 > /dev/null
  # h, i: the patches from each version to the next (v4 comes after v2 too), and those of the
  # routing (v3 has v1's); the same in parts of 10 kB, as those of a large map are in parts
  # of 480 MB.
  mkdir -p "$WORK/dated/parts"
  for out in "$WORK/dated" "$WORK/dated/parts --max-bytes 10000"; do
    for v in "v1 v2" "v2 v3" "v2 v4"; do
      map_patch "$WORK/dated/regen-${v% *}.map" "$WORK/dated/regen-${v#* }.map" $out
    done
    for v in "v1 v2" "v2 v1" "v2 v4"; do
      map_patch "$REGEN/${v% *}/regen.rcells" "$REGEN/${v#* }/regen.rcells" $out
    done
  done
fi
# e: cell packs with names of their own, after v1's which has none: with an index, v4 in parts.
if [ -n "$REGEN" ] && has "$CHECKS" e; then
  mkdir -p "$WORK/named" "$WORK/paged"
  CCH=${CARGO_TARGET_DIR:-$ROOT/routing-rs/target}/release/cch
  "$CCH" cells "$PACKS/monaco.routing" "$WORK/paged/v2" --max-bytes 32768 --cells 0 --page-cells 4 > /dev/null
  "$CCH" cells "$PACKS/monaco.routing" "$WORK/paged/v4" --max-bytes 40960 --cells 0 --page-cells 4 > /dev/null
  "$CCH" cell-split "$WORK/paged/v2" "$WORK/named" --name regen-v2 > /dev/null
  "$CCH" cell-split "$WORK/paged/v4" "$WORK/named" --name regen-v4 --max-bytes 80000 > /dev/null
  map_patch "$REGEN/v1/regen.rcells" "$WORK/named/regen-v2.rcells" "$WORK/named"
  map_patch "$WORK/named/regen-v2.rcells" "$WORK/named/regen-v4.rcells" "$WORK/named"
fi
if [ -n "${OFFLINE_PAIR:-}" ] && has "$CHECKS" h; then
  mkdir -p "$WORK/pair"
  before=
  for f in $OFFLINE_PAIR; do
    case $f in *.map) ;; *) continue ;; esac
    for x in "${f%.map}".map "${f%.map}".mapidx "${f%.map}".chunks "${f%.map}".[0-9][0-9][0-9].chunks; do
      [ ! -f "$x" ] || ln -s "$(realpath "$x")" "$WORK/pair/"
    done
    [ -z "$before" ] || [ -n "${OFFLINE_PAIR_PATCHES:-}" ] || map_patch "$before" "$f" "$WORK/pair"
    before=$f
  done
  for f in "${OFFLINE_PAIR_PATCHES:-/nonexistent}"/*.patch*; do
    [ ! -f "$f" ] || ln -s "$(realpath "$f")" "$WORK/pair/"
  done
  # As published: the manifests of all the versions have the same name, and the other files too
  # unless the manifest names them.
  before= n=0
  for f in ${OFFLINE_PAIR_ROUTING:-}; do
    mkdir -p "$WORK/pair-routing/$n"
    for x in "${f%.rcells}".rcells "${f%.rcells}".rcellsidx "${f%.rcells}".rchunks "${f%.rcells}".[0-9][0-9][0-9].rchunks; do
      [ -f "$x" ] || continue
      to=pair.${x##*.}
      case $x in *.rcells) ;; *) ! grep -qa data_file "$f" || to=$(basename "$x") ;; esac
      ln -s "$(realpath "$x")" "$WORK/pair-routing/$n/$to"
    done
    [ -z "$before" ] || map_patch "$before" "$WORK/pair-routing/$n/pair.rcells" "$WORK/pair"
    before=$WORK/pair-routing/$n/pair.rcells n=$((n + 1))
  done
fi
# About 1.5 GB for each check that runs: the browser, its GPU process and the server.
if [ -z "${JOBS:-}" ]; then
  JOBS=$(($(nproc) * 3 / 4)); [ "$JOBS" -le 6 ] || JOBS=6
  free=$(awk '/^MemAvailable/ { print int($2 / 1500000) }' /proc/meminfo)
  [ "$JOBS" -le "$free" ] || JOBS=$free
  [ "$JOBS" -ge 1 ] || JOBS=1
fi
export JOBS
PORT=${PORT:-$(python3 web/test/free_port.py)}
python3 - "$WORK" "$PORT" "$ROOT" "$REGEN" "$PACKS" "${OSM_NG_GL:-}" "$CHECKS" "$REGIONS" <<'PY'
import json, os, sys
work, port, root, regen, packs, gl, checks, regions = sys.argv[1:9]
site = f'{work}/site'
plan = {'base': f'http://127.0.0.1:{port}/', 'port': int(port), 'site': site, 'serve': f'{root}/web/serve.py',
        'log': f'{work}/http.log', 'work': work, 'gl': gl, 'relay': f'{work}/relay',
        'checks': checks.split(), 'jobs': int(os.environ['JOBS']), 'regions': [], 'timeout_s': int(os.environ.get('OFFLINE_TIMEOUT', '5400')),
        'query': os.environ.get('OFFLINE_QUERY', ''), 'shot': os.environ.get('OFFLINE_SHOT', '')}
lux_native = f'{packs}/luxembourg.routing'
if 'luxembourg' in regions.split() and os.path.exists(f'{site}/data/luxembourg.rcells'):
    plan['regions'].append({'name': 'luxembourg', 'map': 'data/luxembourg.map', 'routing': 'data/luxembourg.rcells',
                            'view': [6.1300, 49.6110, 15], 'route': [[6.1265, 49.6095], [6.1345, 49.6130]], 'profile': 'car',
                            'native': lux_native if os.path.exists(lux_native) else None})
if 'paris' in regions.split() and os.path.exists(f'{site}/data/idf/paris.rcells'):
    # No native reference: the IdF pack takes more memory than the test's budget.
    plan['regions'].append({'name': 'paris', 'map': 'data/idf/paris.map', 'routing': 'data/idf/paris.rcells',
                            'view': [2.3475, 48.8550, 15], 'route': [[2.3380, 48.8530], [2.3560, 48.8580]], 'profile': 'car'})
if os.environ.get('OFFLINE_PAIR') and 'h' in checks.split():
    *maps, view = os.environ['OFFLINE_PAIR'].split()
    old, new = maps[0], maps[-1]
    x, y, z = map(float, view.split(','))
    plan['pair'] = {'dir': f'{work}/pair', 'steps': len(maps) - 1, 'old': os.path.basename(old), 'next': os.path.basename(new), 'view': [x, y, z],
                    'views': [[x, y, 14], [x + .03, y - .05, 16], [x - .05, y + .08, 12]]}
    if os.environ.get('OFFLINE_PAIR_ROUTING'):
        packs_ = os.environ['OFFLINE_PAIR_ROUTING'].split()
        native = packs_[-1][:-len('.rcells')] + '.routing'
        plan['pair']['routing'] = {'old': f'{work}/pair-routing/0', 'next': f'{work}/pair-routing/{len(packs_) - 1}', 'native': native if os.path.exists(native) else None,
                                   'route': [[x, y], [x + .06, y - .04]]}
if regen:
    plan['regen'] = {'dir': regen, 'view': [7.4225, 43.7342, 16], 'route': [[7.4206, 43.7312], [7.4235, 43.7355]],
                     'midView': [7.4180, 43.7320, 17], 'panTo': [[7.4330, 43.7470, 17], [7.4250, 43.7400, 13], [7.4250, 43.7400, 11]],
                     'midRoute': [[7.4130, 43.7280], [7.4380, 43.7480]], 'native': f'{packs}/monaco.routing',
                     'dated': f'{work}/dated', 'named': f'{work}/named', 'regionView': [7.4225, 43.7342, 15]}
if os.path.exists(f'{site}/data/luxembourg.rcells'):
    # d: a cap between the first view and route (1.25 MB stored) and the whole path (3.46
    # MB on December 16, under the 4 MB cap of before, which evicted 40 files with cell
    # packs of format 5: likely the routing chunks of format 6, 7429fca, whose Luxembourg
    # pack is 39% smaller and a short car route's bytes about half, bench/m10-france.md).
    plan['cap'] = {'name': 'luxembourg', 'capMb': 2, 'map': 'data/luxembourg.map', 'routing': 'data/luxembourg.rcells',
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
set +e
timeout $((${OFFLINE_TIMEOUT:-5400} + 300)) node web/test/offline.mjs "$WORK/plan.json"
code=$?
set -e
if [ $code -eq 2 ]; then echo "offline.sh: SKIP: no headless browser"; exit 2; fi
# The checks that did not run for want of data: a skip is never a pass.
if [ -n "$skipped" ]; then
  missed=
  for c in $CHECKS; do
    case $c in
      a|b) for r in $REGIONS; do has "$skipped" "$r" && missed="$missed $c($r)"; done ;;
      c|e|g|h|i|j) has "$skipped" regen && missed="$missed $c" ;;
      *) has "$skipped" luxembourg && missed="$missed $c" ;;
    esac
  done
  echo "offline.sh: SKIPPED:$missed (data sets not used:$skipped; see above; OFFLINE_DBS=DIR builds them)"
  [ $code -ne 0 ] || code=3
fi
exit $code
