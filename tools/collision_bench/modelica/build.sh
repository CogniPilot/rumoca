#!/usr/bin/env bash
set -euo pipefail
if [[ $# != 1 ]]; then echo "Usage: $0 OUTPUT_BINARY" >&2; exit 2; fi
output=$(realpath -m -- "$1")
here=$(cd "$(dirname "$0")" && pwd)
export COLLISION_BENCH_PACKAGE="$here/../../../Collision/package.mo"
if [[ -n ${MODELICA_MODELS_MSL:-} ]]; then
  MODELICA_MODELS_MSL=$(realpath -- "$MODELICA_MODELS_MSL")
  export MODELICA_MODELS_MSL
fi
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
cp "$here"/BenchKernels.mo.in "$work/BenchKernels.mo"
cp "$here"/{generate.mos,query.c,kernel.h,adapter.mk} "$work/"
cd "$work"
"${OMC:-omc}" generate.mos
"${MAKE:-make}" -f adapter.mk modelica-collision-bench CC="${CC:-cc}"
install -D -m 755 modelica-collision-bench "$output"
