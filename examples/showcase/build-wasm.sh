#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

mkdir -p _build/wasm

CABAL_JOBS="${CABAL_JOBS:-5}"

cabal build \
  --project-file=cabal-wasm.project \
  --builddir=dist-wasm \
  -j"${CABAL_JOBS}" \
  exe:showcase-slides-runtime

WASM_BIN="$(
  cabal list-bin -v0 \
    --project-file=cabal-wasm.project \
    --builddir=dist-wasm \
    exe:showcase-slides-runtime | tail -n 1
)"

LIBDIR="$(wasm32-wasi-ghc-9.12 --print-libdir)"
NODE_BIN="${NODE_BIN:-$(command -v node || echo "$HOME/.ghc-wasm/nodejs/bin/node")}"
if ! command -v "$NODE_BIN" >/dev/null 2>&1; then
  echo "node executable not found for post-link.mjs" >&2
  exit 1
fi

"$NODE_BIN" "$LIBDIR/post-link.mjs" \
  -i "$WASM_BIN" \
  -o _build/wasm/ghc_wasm_jsffi.js

WASM_OPT="${WASM_OPT:-$(command -v wasm-opt || echo "$HOME/.ghc-wasm/binaryen/bin/wasm-opt")}"
if command -v "$WASM_OPT" >/dev/null 2>&1; then
  "$WASM_OPT" \
    -Oz \
    --enable-bulk-memory \
    --enable-nontrapping-float-to-int \
    --enable-sign-ext \
    --enable-reference-types \
    --enable-simd \
    "$WASM_BIN" \
    -o _build/wasm/slidenotes-runtime.wasm
else
  cp "$WASM_BIN" _build/wasm/slidenotes-runtime.wasm
fi

echo "Built custom Showcase Wasm runtime -> _build/wasm/slidenotes-runtime.wasm"
