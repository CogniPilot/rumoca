#!/bin/sh
# Rebuild the browser solver with Rumoca and a WASI clang toolchain.
set -eu
cd "$(dirname "$0")"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
"${RUMOCA:-rumoca}" compile FlowCell.mo --source-root ../../../modelica/Rumoca --model FlowCell --target c-ode --output "$out"
"${RUMOCA:-rumoca}" compile SectionMask.mo --model SectionMask --target c-ode --output "$out"
"${WASI_CC:-wasm32-wasi-clang}" -O3 -flto -nostartfiles -I"$out" flow_grid.c \
    -Wl,--no-entry -Wl,--export=configure -Wl,--export=advance -Wl,--export=values \
    -Wl,--export=width -Wl,--export=height -Wl,--strip-all -lm \
    -o ../../../docs/user-guide/src/assets/naca-flow/flow.wasm
