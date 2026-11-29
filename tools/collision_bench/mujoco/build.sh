#!/usr/bin/env bash
set -euo pipefail
output=${1:?Usage: build.sh OUTPUT_BINARY}
if [[ -n ${MUJOCO_DIR:-} ]]; then
  sdk=$MUJOCO_DIR
else
  sdk=$("${PYTHON:-python3}" - <<'PY'
from importlib.metadata import distribution

package = distribution("mujoco-core")
if package.version != "4.0.1":
    raise SystemExit("Install mujoco-core==4.0.1 or set MUJOCO_DIR to its SDK")
print(package.locate_file("mujoco"))
PY
)
fi
sdk=$(cd "$sdk" && pwd)
library="$sdk/libmujoco.so.4.0.1"
[[ -f "$library" ]] || library="$sdk/lib/libmujoco.so.4.0.1"
[[ -f "$library" ]] || { echo "Missing libmujoco.so.4.0.1 in $sdk" >&2; exit 1; }
mkdir -p "$(dirname "$output")"
"${CC:-cc}" -O3 -std=c11 -Wall -Wextra -Werror -I"$sdk/include" \
  "$(dirname "$0")/query.c" "$library" -Wl,-rpath,"$(dirname "$library")" -lm -o "$output"
