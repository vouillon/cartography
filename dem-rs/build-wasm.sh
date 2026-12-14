#!/bin/sh
set -eu
cd "$(dirname "$0")"
cargo build --offline --release --lib --target wasm32-unknown-unknown
cp "${CARGO_TARGET_DIR:-target}/wasm32-unknown-unknown/release/dem.wasm" ../web/data/dem.wasm
