#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
set -euo pipefail

suite="$(cd "$(dirname "$0")" && pwd)"
repo="$(cd "$suite/../../.." && pwd)"
sundials_source="${1:?usage: build-ark-bench.sh SUNDIALS_SOURCE SUNDIALS_BUILD OUTPUT_DIRECTORY}"
sundials_build="${2:?pass the static SUNDIALS release build directory}"
output="${3:?pass the benchmark output directory}"

mkdir -p "$output"
"${RUMOCA:-rumoca}" compile "$suite/ARKUpstreamBench.mo" \
  --source-root "$repo/modelica" -m ARKUpstreamBench.Fixture --target fmi3 -o "$output"
sources="$output/ARKUpstreamBench_Fixture/sources"
headers="$repo/crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"
mapfile -t entry < <(rg -o 'int status=rumoca_scalar_pure_[0-9]+(_reads_[0-9]+)?' \
  "$sources/rmc_assign.c" | sed 's/int status=//' | sort -u)
test "${#entry[@]}" -eq 1

mapfile -t sundials_libraries < <(find "$sundials_build/src" -name 'libsundials_*.a' | sort)
test "${#sundials_libraries[@]}" -gt 0
"${CC:-cc}" -std=c11 -O3 -DNDEBUG -ffp-contract=off -fno-fast-math \
  -DFMI3_OVERRIDE_FUNCTION_PREFIX=1 -DRUMOCA_ARK_STEP="${entry[0]}" \
  -I"$sources" -I"$headers" -I"$sundials_source/include" -I"$sundials_build/include" \
  "$suite/ark_upstream.c" "$sources/rmc_functions.c" \
  -Wl,--start-group "${sundials_libraries[@]}" -Wl,--end-group -lm -o "$output/ark_upstream"
