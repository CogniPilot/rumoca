#!/usr/bin/env bash
set -euo pipefail
if [[ $# != 1 ]]; then echo "Usage: $0 OUTPUT_BINARY" >&2; exit 2; fi
output=$(realpath -m -- "$1")
here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../../.." && pwd)
msl=$(realpath -- "${MODELICA_MODELS_MSL:?Set MODELICA_MODELS_MSL to the MSL release directory}")
if [[ -n ${FMI3_INCLUDE:-} ]]; then
  headers=$(realpath -- "$FMI3_INCLUDE")
else
  omc=$(command -v "${OMC:-omc}") || { echo "Set FMI3_INCLUDE or install OpenModelica" >&2; exit 1; }
  omhome=$(dirname "$(dirname "$(realpath -- "$omc")")")
  headers="$omhome/include/omc/c/fmi"
fi
[[ -r "$headers/fmi3Functions.h" ]] || { echo 'Set FMI3_INCLUDE to the FMI 3 standard C header directory' >&2; exit 1; }
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
cd "$work"
cp "$here/../modelica/BenchKernels.mo.in" BenchKernels.mo
cp "$here/CollisionQuery.mo.in" CollisionQuery.mo
cp "$here/../modelica/query.c" "$here/kernel.h" .
"${RUMOCA:-rumoca}" compile CollisionQuery.mo -m CollisionQuery \
  --source-root BenchKernels.mo --source-root "$repo/Collision/package.mo" --source-root "$msl" --target fmi3 -o export
model=export/CollisionQuery
"${PYTHON:-python3}" "$here/refs.py" "$model/modelDescription.xml" >query_refs.h
"${CC:-cc}" -O3 -ffp-contract=off -std=c11 -DFMI3_OVERRIDE_FUNCTION_PREFIX=1 \
  -I"$headers" -I. -I"$model/sources" query.c "$model"/sources/*.c -lm -o modelica-collision-bench
install -D -m 755 modelica-collision-bench "$output"
