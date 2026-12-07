#!/bin/sh
# Builds the routing runtime (the cch crate) for the browser: wasm32, release,
# no network (cargo --offline: the crate has no dependency), then wasm-opt -O3
# when available. Writes web/data/routing.wasm (a build product, gitignored).
# CARGO_TARGET_DIR is honoured, as by cargo.
#
#   routing-rs/build-wasm.sh [OUT.wasm]
set -e
cd "$(dirname "$0")"
OUT=${1:-../web/data/routing.wasm}
cargo build --offline --release --target wasm32-unknown-unknown -p cch
WASM=${CARGO_TARGET_DIR:-target}/wasm32-unknown-unknown/release/cch.wasm
if command -v wasm-opt > /dev/null; then
  wasm-opt -O3 --strip-debug "$WASM" -o "$OUT"
else
  cp "$WASM" "$OUT"
fi
echo "$OUT: $(wc -c < "$OUT") bytes, $(gzip -9c "$OUT" | wc -c) gzipped (cargo: $(wc -c < "$WASM") bytes)"
