#!/usr/bin/env bash
# Run the rumoca checks of the assembled built-in library, or a supplied library
# (rumoca-checks.txt):
# each model is lowered, simulated or generated with the given CLI, and the
# script fails if any of them fails, except those in rumoca-known-failures.txt.
# That list is exact: a listed model that passes, fails without its expected
# text, or is not checked fails the script too.
#
#   infra/modelica_models/check_with_rumoca.sh <rumoca-cli> <msl-dir> [library-dir]
#
# Each check runs for at most RUMOCA_CHECK_SECONDS (default 300; the whole list
# takes about 7 minutes in CI). A check past it fails as "timed out after N s",
# which a known-failure row can name, so a compiler that never finishes fails
# the list by name instead of holding the job until it is cancelled.
set -euo pipefail
cli=$(realpath "$1")
msl=$(realpath "$2")
repo=$(cd "$(dirname "$0")/../.." && pwd)
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
if [[ $# -ge 3 ]]; then
  root=$(realpath "$3")
else
  root="$out/library"
  node "$repo/infra/modelica_models/assemble-library.mjs" "$root" --builtin
fi
export MODELICAPATH=$msl
failed=0
seconds=${RUMOCA_CHECK_SECONDS:-300}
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
  status=0 started=$SECONDS timed_out=0
  (cd "$out" && timeout --kill-after=30 "$seconds" "${command[@]}") > "$out/log" 2>&1 || status=$?
  # 124 is the cap; 137 is the cap's KILL only when the cap has passed, and
  # otherwise a kill from elsewhere (out of memory), which is not a timeout.
  if [[ $status -eq 124 ]] || [[ $status -eq 137 && $((SECONDS - started)) -ge $seconds ]]; then
    timed_out=1
    echo "timed out after $seconds s" >> "$out/log"
  fi
  if [[ $status -eq 0 ]]; then
    if [[ -n $known ]]; then
      echo "FAIL $kind $name passes but is listed as a known failure"; failed=1
    else
      echo "ok   $kind $name"
    fi
  elif [[ -n $known ]] && grep -qF -- "$known" "$out/log"; then
    echo "known $kind $name ($known)"
  elif [[ $timed_out -eq 1 ]]; then
    echo "FAIL $kind $name timed out after $seconds s"; tail -20 "$out/log"; failed=1
  else
    echo "FAIL $kind $name"; tail -20 "$out/log"; failed=1
  fi
done < "$repo/infra/modelica_models/rumoca-checks.txt"
for key in "${!expected[@]}"; do
  echo "FAIL $key is listed as a known failure but is not checked"; failed=1
done
exit $failed
