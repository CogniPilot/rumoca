#!/usr/bin/env bash
# Print the runner's CPU before a job whose time or memory is judged, so a run
# can be read against the host it ran on: hosted runner logs name the image,
# not the CPU. avx512f tells apart CPU generations that differ in speed on the
# same work, such as the cost of subnormal floating-point values.
#
#   .github/scripts/record-runner-cpu.sh [cpuinfo-file]
set -euo pipefail
cpuinfo=${1:-/proc/cpuinfo}
model=$(grep -m1 '^model name' "$cpuinfo" | cut -d: -f2- | sed 's/^ *//' || true)
logical=$(grep -c '^processor' "$cpuinfo" || true)
if grep -m1 '^flags' "$cpuinfo" | grep -qw avx512f; then avx512f=yes; else avx512f=no; fi
printf 'runner cpu: %s | logical CPUs %s | avx512f %s\n' "${model:-unknown}" "$logical" "$avx512f"
