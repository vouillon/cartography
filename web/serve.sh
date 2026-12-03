#!/bin/sh
# Builds the viewer (wasm and js) and serves it with the packs and chunked maps of
# web/data/ on http://127.0.0.1:${PORT:-8000}/ (index.html?pack=data/monaco.pack, or
# ?map=data/luxembourg.map), with HTTP range requests (web/serve.py). LATENCY=MS delays
# every response (to watch the fallbacks of chunked maps). PROFILE=release builds the
# release profile (smaller, faster JS and wasm: what to measure). BIND=0.0.0.0 serves on
# every interface (a phone on the same network: anyone on that network can then read
# the site; prefer `adb reverse`, see web/README.md "Measuring on a phone").
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/.."
dune build --build-dir "$BUILD" --profile "${PROFILE:-dev}" @web/site
exec python3 web/serve.py "$BUILD/default/web" --port "${PORT:-8000}" --bind "${BIND:-127.0.0.1}" --latency "${LATENCY:-0}"
