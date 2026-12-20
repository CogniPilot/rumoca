#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
set -euo pipefail

if (( $# != 3 )); then
    printf 'Usage: %s RUMOCA MODELICA_STANDARD_LIBRARY OUTPUT\n' "$0" >&2
    exit 2
fi

bench=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$bench/../../.." && pwd)
compiler=$(realpath "$1")
export MODELICAPATH=$(realpath "$2")
out=$(realpath -m "$3")
nvcc=${NVCC:-nvcc}
arch=${CUDA_ARCH:-sm_86}
export RAYON_NUM_THREADS=${RAYON_NUM_THREADS:-2}
mkdir -p "$out"

declare -A stride
for variant in Tangent Ambient; do
    model=FloatingAdjointBench_$variant
    source=$out/$variant/${model}_ode.cu
    "$compiler" --cache-dir "$out/cache" compile "$bench/FloatingAdjointBench.mo" \
        --model "FloatingAdjointBench.$variant" --source-root "$root/modelica" \
        --target cuda-ode --output "$out/$variant"
    stride[$variant]=$(awk '$1 == "#define" && $2 ~ /_Y_LEN$/ {print $3; exit}' "$source")
    awk '/^const char \*const .*_y_names\[/ {
        for (i=1; i<=12; i++) {
            if (!(getline) || $1 != "\"x[" i "]\",") exit 1
        }
        valid=1
        exit
    } END { if (!valid) exit 1 }' "$source"
    "$nvcc" -arch="$arch" --fmad=false --cubin "$source" -o "$out/$variant.cubin"
done

if [[ ${stride[Tangent]} != "${stride[Ambient]}" ]]; then
    printf 'The generated models must use the same input stride.\n' >&2
    exit 1
fi

"$nvcc" -arch="$arch" -std=c++17 -O2 --cudadevrt=none --cudart=none \
    "$bench/measure.cpp" -lcuda -o "$out/measure"
"$out/measure" "$out/Tangent.cubin" "$out/Ambient.cubin" "${stride[Tangent]}" | tee "$out/benchmark.log"
