#!/bin/sh
# Builds the chunk decoder (this crate) for the browser: wasm32, release,
# no network (cargo --offline: the crate has no dependency), with SIMD128 (every
# browser since 2021: Chrome 91, Firefox 89, Safari 16.4), then wasm-opt -O3
# when available. Writes web/data/tricodec.wasm (a build product, gitignored).
# Honours CARGO_TARGET_DIR; SIMD=0 builds without SIMD128; FEATURES=bench adds the
# benchmark export (tricodec-rs/wasm-bench.mjs).
#
#   tricodec-rs/build-wasm.sh [OUT.wasm]
set -e
cd "$(dirname "$0")"
OUT=${1:-../web/data/tricodec.wasm}
case "$OUT" in /*) ;; *) OUT="$PWD/$OUT" ;; esac
if [ "${SIMD:-1}" = 1 ]; then
  export RUSTFLAGS="${RUSTFLAGS:+$RUSTFLAGS }-C target-feature=+simd128"
  OPT_SIMD=--enable-simd
fi
cargo build --offline --release --target wasm32-unknown-unknown ${FEATURES:+--features "$FEATURES"}
WASM=${CARGO_TARGET_DIR:-target}/wasm32-unknown-unknown/release/tricodec.wasm
if command -v wasm-opt > /dev/null; then
  wasm-opt -O3 $OPT_SIMD --strip-debug "$WASM" -o "$OUT"
else
  cp "$WASM" "$OUT"
fi
echo "$OUT: $(wc -c < "$OUT") bytes, $(gzip -9c "$OUT" | wc -c) gzipped (cargo: $(wc -c < "$WASM") bytes)"
