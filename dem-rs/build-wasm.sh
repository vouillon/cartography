#!/bin/sh
# As for tricodec, SIMD=0 builds the portable scalar decoder. Optional
# output path for the parity benchmark, relative to the caller.
set -eu
dir=$(dirname "$0")
out=${1:-"$dir/../web/data/dem.wasm"}
case "$out" in /*) ;; *) out="$PWD/$out" ;; esac
cd "$dir"
case "${SIMD:-1}" in
    1) feature=+simd128 ;;
    0) feature=-simd128 ;;
    *) echo "SIMD must be 0 or 1" >&2; exit 1 ;;
esac
export RUSTFLAGS="${RUSTFLAGS:+$RUSTFLAGS }-C target-feature=$feature"
cargo build --offline --release --lib --target wasm32-unknown-unknown
cp "${CARGO_TARGET_DIR:-target}/wasm32-unknown-unknown/release/dem.wasm" "$out"
