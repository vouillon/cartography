#!/bin/sh
# Headless test of the library for applications (Map_view), on Monaco: see map_view.mjs.
# Needs web/data/monaco.{map,chunks,routing} and web/data/{tricodec,routing}.wasm,
# routing-rs's cch tool, and fontconfig.
#
#   web/test/map_view.sh
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
if [ -z "${NO_BUILD:-}" ]; then
  web/test/build.sh
  dune build --root . --build-dir "$BUILD" @web/test/map_view/page
fi
CCH=${CARGO_TARGET_DIR:-routing-rs/target}/release/cch
# The directory of an application: its page, the programs of the map, and the map.
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-map-view-XXXXXX")
trap 'kill $SERVER 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
mkdir "$WORK/site" "$WORK/site/data"
for f in "$BUILD"/default/web/test/map_view/index.html "$BUILD"/default/web/test/map_view/page.bc.js \
  "$BUILD"/default/web/decode_worker.js "$BUILD"/default/web/label_worker.bc.js web/data/tricodec.wasm web/data/routing.wasm; do
  ln -s "$(realpath "$f")" "$WORK/site/"
done
# Any font that the map does not use by itself.
ln -s "$(fc-match -f "%{file}" serif)" "$WORK/site/serif.ttf"
for f in web/data/monaco.*; do ln -s "$(realpath "$f")" "$WORK/site/data/"; done
$CCH cells web/data/monaco.routing "$WORK/site/data/monaco" --max-bytes 65536 --cells 0 > /dev/null
PORT=${PORT:-$(python3 web/test/free_port.py)}
python3 web/serve.py "$WORK/site" --port "$PORT" > "$WORK/http.log" 2>&1 &
SERVER=$!
sleep 1
node web/test/map_view.mjs "http://127.0.0.1:$PORT/"
