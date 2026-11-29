#!/usr/bin/env bash
set -euo pipefail
sdk=${COAL_DIR:?Set COAL_DIR to the Coal SDK cmeel.prefix directory}
output=${1:?Usage: build.sh OUTPUT_BINARY}
mkdir -p "$(dirname "$output")"
"${CXX:-c++}" -std=c++17 -O3 -DNDEBUG "$(dirname "$0")/main.cpp" \
  -I"$sdk/include" -I"$sdk/include/eigen3" -L"$sdk/lib" -L"$sdk/lib64" \
  -Wl,-rpath,"$sdk/lib:$sdk/lib64" -Wl,-rpath-link,"$sdk/lib64" \
  -Wl,--no-as-needed -lcoal -lz -o "$output"
