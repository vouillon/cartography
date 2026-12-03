#!/bin/sh
# Builds the viewer (wasm and js) and serves it with the packs and chunked maps of
# web/data/ on http://127.0.0.1:${PORT:-8000}/ (index.html?pack=data/monaco.pack, or
# ?map=data/luxembourg.map), with HTTP range requests (web/serve.py). LATENCY=MS delays
# every response (to watch the fallbacks of chunked maps).
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/.."
dune build --build-dir "$BUILD" @web/site
exec python3 web/serve.py "$BUILD/default/web" --port "${PORT:-8000}" --latency "${LATENCY:-0}"
