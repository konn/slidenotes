#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

mkdir -p _build/wasm

cabal build \
  --project-file=cabal-wasm.project \
  --builddir=dist-wasm \
  -j5 \
  exe:cdcl-slides-runtime

WASM_BIN="$(
  cabal list-bin -v0 \
    --project-file=cabal-wasm.project \
    --builddir=dist-wasm \
    exe:cdcl-slides-runtime | tail -n 1
)"

LIBDIR="$(wasm32-wasi-ghc-9.12 --print-libdir)"
NODE_BIN="${NODE_BIN:-/Users/hiromi/.ghc-wasm/nodejs/bin/node}"
if ! command -v "$NODE_BIN" >/dev/null 2>&1; then
  NODE_BIN="node"
fi

"$NODE_BIN" "$LIBDIR/post-link.mjs" \
  -i "$WASM_BIN" \
  -o _build/wasm/ghc_wasm_jsffi.js

WASM_OPT="${WASM_OPT:-/Users/hiromi/.ghc-wasm/binaryen/bin/wasm-opt}"
if command -v "$WASM_OPT" >/dev/null 2>&1; then
  "$WASM_OPT" -Oz "$WASM_BIN" -o _build/wasm/slidenotes-runtime.wasm
else
  cp "$WASM_BIN" _build/wasm/slidenotes-runtime.wasm
fi

echo "Built custom CDCL Wasm runtime -> _build/wasm/slidenotes-runtime.wasm"
