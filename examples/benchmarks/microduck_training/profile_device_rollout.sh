#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
set -euo pipefail

if (( $# < 3 || $# > 4 )); then
  printf 'Usage: bash %s RUMOCA MODELICA_STANDARD_LIBRARY OUTPUT [f32|f64]\n' "$0" >&2
  exit 2
fi
precision=${4:-f32}
case "$precision" in
  f32|f64) ;;
  *) printf 'Expected f32 or f64\n' >&2; exit 2 ;;
esac

benchmark=$(cd "$(dirname "$0")" && pwd -P)
repo=$(cd "$benchmark/../../.." && pwd -P)
compiler=$(realpath "$1")
msl=$(realpath "$2")
output=$(realpath -m "$3")
gate="$repo/examples/benchmarks/microduck_gate"
templates="$repo/crates/rumoca-phase-codegen/src/templates/cuda-ode"
nvcc=${NVCC:-nvcc}
architecture=${CUDA_ARCHITECTURE:-sm_86}
model=NativeWalker_DeviceRollout

export RAYON_NUM_THREADS=${RAYON_NUM_THREADS:-2}
if [[ -r /run/opengl-driver/lib/libcuda.so ]]; then
  export LIBRARY_PATH="/run/opengl-driver/lib${LIBRARY_PATH:+:$LIBRARY_PATH}"
  export LD_LIBRARY_PATH="/run/opengl-driver/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
fi
mkdir "$output"
cp -r "$templates" "$output/target"
sed 's/slots\.position/slots.configuration/g; s/shapes\.position/shapes.configuration/g' \
  "$gate/gpu_layout.h.jinja" > "$output/target/layout.jinja"
if [[ "$precision" == f32 ]]; then
  sed -i -e '/^name = "cuda-ode"$/a call_precision = "f32"' \
    -e 's/^dtypes = \["f64"\]$/dtypes = ["f32", "f64"]/' "$output/target/target.toml"
fi
cat >> "$output/target/target.toml" <<'EOF'

[[files]]
path = "layout.h"
template = "layout.jinja"
EOF

{ time "$compiler" --cache-dir "$output/compiler-cache" compile "$benchmark/NativeWalker.mo" \
  --model NativeWalker.DeviceRollout --source-root "$repo/modelica" --source-root "$msl" \
  --target "$output/target" -o "$output/generated"; } > "$output/export.log" 2>&1
{ time "$nvcc" -arch="$architecture" --fmad=false --cubin -Xptxas=-v \
  "$output/generated/${model}_ode.cu" -o "$output/model.cubin"; } > "$output/ptxas.log" 2>&1
"$nvcc" -arch="$architecture" --cubin -I"$output/generated" "$gate/actions.cu" -o "$output/actions.cubin"
"$nvcc" -std=c++17 -O2 -arch="$architecture" --cudadevrt=none --cudart=none \
  -I"$output/generated" "$gate/replay.cpp" -lcuda -o "$output/replay"
"$output/replay" "$output/model.cubin" "$model" "$output/actions.cubin" \
  "$gate/fixture/commands.f32" 1024 "$output/trace.f32" | tee "$output/replay.tsv"
