#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
set -euo pipefail

suite="$(cd "$(dirname "$0")" && pwd)"
repo="$(cd "$suite/../../.." && pwd)"
problem="${1:?usage: build-step-bench.sh Stiff|Oscillator OUTPUT_DIRECTORY}"
output="${2:?usage: build-step-bench.sh Stiff|Oscillator OUTPUT_DIRECTORY}"
case "$problem" in
  Stiff|Oscillator) ;;
  *) exit 2 ;;
esac

mkdir -p "$output"
"${RUMOCA:-rumoca}" compile "$suite/SolverStepBench.mo" \
  --source-root "$repo/modelica" -m "SolverStepBench.$problem" --target fmi3 -o "$output" >&2
sources="$output/SolverStepBench_$problem/sources"
headers="$repo/crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"
mapfile -t entry < <(rg -o 'int status=rumoca_scalar_pure_[0-9]+(_reads_[0-9]+)?' \
  "$sources/rmc_assign.c" | sed 's/int status=//' | sort -u)
test "${#entry[@]}" -eq 1
"${CC:-cc}" -std=c11 -O3 -DNDEBUG -DFMI3_OVERRIDE_FUNCTION_PREFIX=1 \
  -DRUMOCA_BENCH_STEP="${entry[0]}" -I"$sources" -I"$headers" \
  "$suite/step_bench.c" "$sources/rmc_functions.c" -lm -o "$output/step_bench"
