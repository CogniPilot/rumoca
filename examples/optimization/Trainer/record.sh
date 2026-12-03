#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
set -euo pipefail
binary=$(realpath "${1:?Pass the compiled Trainer.Study executable}")
assets=$(cd "$(dirname "$0")/../../../docs/user-guide/src/assets/trainer" && pwd)
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
cd "$scratch"
run() {
    "$binary" "-inputPath=$(dirname "$binary")" "-override=fileName=$1.csv,$2" "-r=$1.mat"
}
run baseline 'iterations=0'
run step 'iterations=3'
run local 'iterations=80000'
run multi 'iterations=80000,starts=12'
run refined 'iterations=80000,useLattice=true,saveHistory=true'
awk '/^frame,/{history=1} history {print > "history.csv"; next} {print > "field.csv"}' refined.csv
mv field.csv refined.csv
for file in baseline step local multi refined history; do
    test -s "$file.csv"
    cp "$file.csv" "$assets/$file.csv"
done
