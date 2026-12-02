#!/usr/bin/env bash
# Run the rumoca checks of the libraries in modelica/ (rumoca-checks.txt):
# each model is lowered, simulated or generated with the given CLI, and the
# script fails if any of them fails. Models are named as before the move; the
# root package (Numerics or Robotics) is added here.
#
#   infra/modelica_models/check_with_rumoca.sh <rumoca-cli> <msl-dir>
set -euo pipefail
cli=$(realpath "$1")
msl=$(realpath "$2")
repo=$(cd "$(dirname "$0")/../.." && pwd)
root=$repo/modelica
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export MODELICAPATH=$msl
failed=0
while read -r kind model argument; do
  case $kind in ''|'#'*) continue ;; esac
  case ${model%%.*} in
    LinearAlgebra|Polynomials|Optimization|MathUtilities) library=Numerics ;;
    *) library=Robotics ;;
  esac
  name=$library.$model
  file=$root/$library/package.mo
  case $kind in
    dae) command=("$cli" compile "$file" --model "$name" --source-root "$root" --emit dae-json --output "$out/$name.dae.json") ;;
    galec) command=("$cli" compile "$file" --model "$name" --source-root "$root" --target galec-production --output "$out/$name") ;;
    sim) command=("$cli" sim "$file" --model "$name" --source-root "$root" --t-end "$argument" --solver rk-like --output "$out/$name.html") ;;
    *) echo "unknown check kind: $kind" >&2; exit 2 ;;
  esac
  if (cd "$out" && "${command[@]}" > "$out/log" 2>&1); then
    echo "ok   $kind $name"
  else
    echo "FAIL $kind $name"; tail -20 "$out/log"; failed=1
  fi
done < "$repo/infra/modelica_models/rumoca-checks.txt"
exit $failed
