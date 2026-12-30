#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

if (( $# < 4 || $# > 5 )); then
    printf 'Usage: %s RUMOCA MUJOCO_PACKAGE OUTPUT SAME_PROCESS_CORE [BASELINE_RUMOCA]\n' "$0" >&2
    exit 2
fi

benchmark=$(cd "$(dirname "$0")" && pwd -P)
repo=$(git -C "$benchmark" rev-parse --show-toplevel)
compiler=$(realpath "$1")
mujoco=$(realpath "$2")
output=$(realpath -m "$3")
same_process_core=$4
baseline=""
if (( $# == 5 )); then baseline=$(realpath "$5"); fi

cc=${CC:-clang}
lld=${LLD:-ld.lld}
python=${PYTHON:-python3}
perf=${PERF:-perf}
read -r -a cores <<< "${CORES:-9 13}"
runs=${PAIRS:-9}
in_process_runs=${SAME_PROCESS_PAIRS:-12}
same_process_only=${SAME_PROCESS_ONLY:-0}
if [[ ! "$runs" =~ ^[1-9][0-9]*$ || ! "$in_process_runs" =~ ^[1-9][0-9]*$ ]]; then
    printf 'PAIRS and SAME_PROCESS_PAIRS must be positive integers.\n' >&2
    exit 2
fi
read -r library_revision < "$benchmark/fixture/library.rev"
native_library="$mujoco/libmujoco.so.4.1.0"
header_path=crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers
include="$output/$header_path"
fixture="$benchmark/fixture"

(cd "$fixture" && sha256sum --check SHA256SUMS)
mkdir "$output"
git -C "$repo" archive "$library_revision" modelica/Rumoca "$header_path" | tar -x -C "$output"
patch --batch --directory "$output" -p1 < "$fixture/library.patch" > "$output/overlay.log"

flags=(-std=c11 -O3 -mavx -fomit-frame-pointer -fno-math-errno -ffp-contract=off
       -flto=thin "--ld-path=$lld")
{
    "$compiler" --version
    "$cc" --version
    "$lld" --version
    if [[ "$same_process_only" != 1 ]]; then "$perf" --version; fi
    uname -a
    lscpu
    printf 'Benchmark checkout %s\n' "$(git -C "$repo" rev-parse HEAD)"
    printf 'Modelica library revision %s\n' "$library_revision"
    printf 'FMI header tree %s\n' "$(git -C "$repo" rev-parse "$library_revision:$header_path")"
    printf 'Pinned cores %s; same-process core %s\n' "${cores[*]}" "$same_process_core"
    printf 'C compile flags %s\n' "${flags[*]}"
    sha256sum "$compiler" "$native_library" "$mujoco/include/mujoco/"*.h
    if [[ -n "$baseline" ]]; then
        "$baseline" --version
        sha256sum "$baseline"
    fi
} > "$output/manifest.txt"

export_rumoca() {
    local binary=$2 work="$output/$1"
    mkdir -p "$work/run"
    cp "$fixture/WalkingBench.mo" "$fixture/native-fixture.bin" "$work"
    (
        cd "$work"
        "$binary" compile WalkingBench.mo --model WalkingBench.EulerProbe \
            --source-root "$output/modelica/Rumoca" --target fmi3 --output generated --verbose \
            > export.log 2>&1
        local fmu=generated/WalkingBench_EulerProbe
        "$python" "$benchmark/report.py" --refs "$fmu/modelDescription.xml" > run/replay-refs.h
        local sources="$fmu/sources"
        sha256sum "$sources/rmc_functions.c" > generated-functions.sha256
        "$cc" "${flags[@]}" -DRMC_WALK_PACKED_OUTPUT -I"$include" -I"$sources" -Irun \
            "$fixture/replay-fmi.c" "$sources/model.c" "$sources/rmc_rows.c" \
            "$sources/rmc_isolators.c" "$sources/rmc_functions.c" \
            "$sources/rmc_assign.c" "$sources/rmc_jacobian.c" -lm -o run/replay \
            > build.log 2>&1
        cd run
        ./replay 0 > walking-trace.bin 2> trace.log
        sha256sum walking-trace.bin > walking-trace.sha256
    )
}

export_rumoca rumoca "$compiler"
if [[ -n "$baseline" ]]; then
    export_rumoca baseline "$baseline"
    cmp "$output"/{rumoca,baseline}/run/walking-trace.bin
fi

mkdir "$output/native"
cp "$fixture/native-fixture.bin" "$fixture/walking-collisions.xml" "$output/native"
if [[ "$same_process_only" != 1 ]]; then
    "$cc" "${flags[@]}" -I"$mujoco/include" "$fixture/native-matched.c" "$native_library" \
        "-Wl,-rpath,$mujoco" -lm -o "$output/native/replay" > "$output/native/build.log" 2>&1

    for core in "${cores[@]}"; do
        report="$output/core-$core"
        mkdir "$report"
        for ((i=1; i<=runs; ++i)); do
            if [[ -n "$baseline" ]]; then
                case $((i%3)) in
                    1) order=(native baseline rumoca) ;;
                    2) order=(rumoca native baseline) ;;
                    0) order=(baseline rumoca native) ;;
                esac
            elif ((i%2)); then
                order=(native rumoca)
            else
                order=(rumoca native)
            fi
            for tag in "${order[@]}"; do
                work="$output/$tag/run"
                args=(60)
                if [[ "$tag" == native ]]; then
                    work="$output/native"
                    args=()
                fi
                (
                    cd "$work"
                    taskset -c "$core" "$perf" stat -x, -e instructions:u,cycles:u \
                        -o "$report/$tag-$i.csv" -- ./replay "${args[@]}"
                ) > "$report/$tag-$i.txt"
            done
        done
    done
fi

source="$output/rumoca/generated/WalkingBench_EulerProbe/sources"
run="$output/rumoca/run"
"$cc" "${flags[@]}" -DRMC_WALK_PACKED_OUTPUT -I"$include" -I"$source" -I"$run" -I"$mujoco/include" \
    "$fixture/walk-pair.c" "$source/model.c" "$source/rmc_rows.c" "$source/rmc_isolators.c" \
    "$source/rmc_functions.c" "$source/rmc_assign.c" "$source/rmc_jacobian.c" "$native_library" \
    "-Wl,-rpath,$mujoco" -lm -o "$run/pair" > "$output/same-process-build.log" 2>&1
(cd "$run" && taskset -c "$same_process_core" ./pair "$fixture/walking-collisions.xml" \
    "$in_process_runs" 60) > "$output/same-process.tsv"
(cd "$run" && taskset -c "$same_process_core" ./pair "$fixture/walking-collisions.xml" \
    "$in_process_runs" 60 --free) > "$output/free-same-process.tsv" 2> "$output/free-trace.log"
"$python" "$benchmark/report.py" "$output" | tee "$output/summary.json"
