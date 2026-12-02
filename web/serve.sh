#!/bin/sh
# Builds the viewer (wasm and js) and serves it with the packs of web/data/ on
# http://127.0.0.1:${PORT:-8000}/ (index.html?pack=data/monaco.pack).
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/.."
dune build --build-dir "$BUILD" @web/site
exec python3 -m http.server "${PORT:-8000}" --bind 127.0.0.1 --directory "$BUILD/default/web"
