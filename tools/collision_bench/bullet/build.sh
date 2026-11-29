#!/usr/bin/env bash
set -euo pipefail
if [[ $# != 1 ]]; then echo "Usage: $0 OUTPUT_BINARY" >&2; exit 2; fi
here=$(cd "$(dirname "$0")" && pwd)
bullet=${BULLET_DIR:?Set BULLET_DIR to a Bullet 3.25 installation}
mkdir -p "$(dirname "$1")"
flags=()
if [[ ${BULLET_DOUBLE_PRECISION:-0} == 1 ]]; then
  flags+=(-DBT_USE_DOUBLE_PRECISION)
fi
"${CXX:-c++}" -O3 -std=c++17 -ffp-contract=off -Wall -Wextra -Werror \
  "${flags[@]}" -isystem "$bullet/include/bullet" "$here/query.cpp" -L"$bullet/lib" -Wl,-rpath,"$bullet/lib" \
  -lBulletCollision -lLinearMath -o "$1"
