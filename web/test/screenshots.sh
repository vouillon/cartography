#!/bin/sh
# Regenerates web/screenshots/: fixed views of the packs of web/data/ (monaco.pack,
# liechtenstein.pack), 800x600, HUD shown, headless Chrome with software GL (SwiftShader),
# PNGs quantised with pngquant when available. Prints the measurements as JSON.
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
[ -n "${NO_BUILD:-}" ] || dune build --root . --build-dir "$BUILD" @web/site
OUT=web/screenshots
mkdir -p "$OUT"
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-shots-XXXXXX")
PORT=${PORT:-$(python3 web/test/free_port.py)}
python3 web/serve.py "$BUILD/default/web" --port "$PORT" > "$WORK/http.log" 2>&1 &
SERVER=$!
trap 'kill $SERVER 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
sleep 1
for p in $SERVER; do
  kill -0 "$p" 2> /dev/null || { echo "screenshots.sh: a server did not start (port $PORT taken?)" >&2; exit 1; }
done
cat > "$WORK/plan.json" <<JSON
{ "base": "http://127.0.0.1:$PORT/", "out": "$OUT", "tmp": "$WORK", "timeout_ms": 120000,
  "shots": [
    { "name": "monaco-whole", "query": "pack=data/monaco.pack&view=7.4200,43.7380,14.3", "width": 800, "height": 600, "bench": 10 },
    { "name": "monaco-harbour", "query": "pack=data/monaco.pack&view=7.4245,43.7350,16.2", "width": 800, "height": 600, "bench": 10 },
    { "name": "monaco-street", "query": "pack=data/monaco.pack&view=7.4275,43.7395,18.2", "width": 800, "height": 600, "bench": 10 },
    { "name": "liechtenstein-whole", "query": "pack=data/liechtenstein.pack", "width": 800, "height": 600, "bench": 5 }
  ] }
JSON
node web/test/shoot.mjs "$WORK/plan.json"
if command -v pngquant > /dev/null; then
  for f in "$OUT"/*.png; do pngquant --force --skip-if-larger --output "$f" 64 "$f" || true; done
fi
ls -l "$OUT"
