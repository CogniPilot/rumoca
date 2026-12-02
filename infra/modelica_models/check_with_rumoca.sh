#!/usr/bin/env bash
# Run the rumoca checks of the libraries in modelica/, or in a copy of it
# (rumoca-checks.txt):
# each model is lowered, simulated or generated with the given CLI, and the
# script fails if any of them fails, except those in rumoca-known-failures.txt.
# That list is exact: a listed model that passes, fails without its expected
# text, or is not checked fails the script too.
#
#   infra/modelica_models/check_with_rumoca.sh <rumoca-cli> <msl-dir> [library-dir]
set -euo pipefail
cli=$(realpath "$1")
msl=$(realpath "$2")
repo=$(cd "$(dirname "$0")/../.." && pwd)
root=$(realpath "${3:-$repo/modelica}")
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
export MODELICAPATH=$msl
failed=0
declare -A expected=()
while IFS="|" read -r kind model text _reason; do
  case $kind in ""|"#"*) continue ;; esac
  expected["$kind $model"]=$text
done < "$repo/infra/modelica_models/rumoca-known-failures.txt"
while read -r kind model argument; do
  case $kind in ''|'#'*) continue ;; esac
  name=$model
  file=$root/${model%%.*}/package.mo
  case $kind in
    dae) command=("$cli" compile "$file" --model "$name" --source-root "$root" --emit dae-json --output "$out/$name.dae.json") ;;
    galec) command=("$cli" compile "$file" --model "$name" --source-root "$root" --target galec-production --output "$out/$name") ;;
    sim) command=("$cli" sim "$file" --model "$name" --source-root "$root" --t-end "$argument" --solver rk-like --output "$out/$name.html") ;;
    *) echo "unknown check kind: $kind" >&2; exit 2 ;;
  esac
  key="$kind $model"
  known=${expected[$key]-}
  unset "expected[$key]"
  if (cd "$out" && "${command[@]}" > "$out/log" 2>&1); then
    if [[ -n $known ]]; then
      echo "FAIL $kind $name passes but is listed as a known failure"; failed=1
    else
      echo "ok   $kind $name"
    fi
  elif [[ -n $known ]] && grep -qF -- "$known" "$out/log"; then
    echo "known $kind $name ($known)"
  else
    echo "FAIL $kind $name"; tail -20 "$out/log"; failed=1
  fi
done < "$repo/infra/modelica_models/rumoca-checks.txt"
for key in "${!expected[@]}"; do
  echo "FAIL $key is listed as a known failure but is not checked"; failed=1
done
exit $failed
