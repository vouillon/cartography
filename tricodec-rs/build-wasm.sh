#!/bin/sh
# Builds the triangle decoder (this crate) for the browser: wasm32, release,
# no network (cargo --offline: the crate has no dependency), then wasm-opt -O3
# when available. Writes web/data/tricodec.wasm (a build product, gitignored).
#
#   tricodec-rs/build-wasm.sh [OUT.wasm]
set -e
cd "$(dirname "$0")"
OUT=${1:-../web/data/tricodec.wasm}
cargo build --offline --release --target wasm32-unknown-unknown
WASM=target/wasm32-unknown-unknown/release/tricodec.wasm
if command -v wasm-opt > /dev/null; then
  wasm-opt -O3 --strip-debug "$WASM" -o "$OUT"
else
  cp "$WASM" "$OUT"
fi
echo "$OUT: $(wc -c < "$OUT") bytes, $(gzip -9c "$OUT" | wc -c) gzipped (cargo: $(wc -c < "$WASM") bytes)"
