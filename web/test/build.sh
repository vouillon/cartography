#!/bin/sh
# Builds what the suites of this directory need, once: each of them does it too, but dune
# refuses to run twice at once in a build directory. To run several together:
#
#   web/test/build.sh
#   NO_BUILD=1 web/test/smoke.sh & NO_BUILD=1 web/test/route.sh & wait
#
# (NO_BUILD=1: with what is built, which must be up to date.) OSM_NG_BUILD_DIR as theirs.
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}
cd "$(dirname "$0")/../.."
routing-rs/build-wasm.sh > /dev/null
(cd routing-rs && cargo build --offline --release --quiet -p cch-build 2> /dev/null || cargo build --offline --release -p cch-build)
dune build --root . --build-dir "$BUILD" @web/site ./tools/osmq.exe
