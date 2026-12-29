#!/usr/bin/env bash
# Refit and evaluate in a fresh output directory. Source files remain untouched.
set -euo pipefail
src=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$src/../../.." && pwd)
bin=${CARGO_TARGET_DIR:-"$root/target"}/msl-fast
compiler=$(realpath "${RUMOCA:-$bin/rumoca}")
replay=$(realpath "${SESSION_REPLAY:-$bin/examples/session_replay}")
out=${1:-$(mktemp -d)}
mkdir -p "$out"
cd "$out"
echo "Recording results in $PWD"
export OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 OMP_NUM_THREADS=1 PYTHONDONTWRITEBYTECODE=1
sources=(--source-root "$root/modelica/Rumoca" --source-root "$root/modelica/packs/RumPakStd")
for model in TrainLoads CheckLoads; do
    "$compiler" compile "$src/TrainLoads.mo" -m "$model" "${sources[@]}" --target rust-ode -o "$model"
    # Keep the adapter outside the compiler-owned product directory.
    cp "$model/${model}_ode.rs" .
done
cp "$src/sample.rs" .
rustc --edition=2024 -O sample.rs -o TrainLoads.bin
rustc --edition=2024 -O --cfg check_fit sample.rs -o CheckLoads.bin
python=${PYTHON:-python3}
"$python" "$src/fit.py" TrainLoads.bin LoadFit.mo --check CheckLoads.bin
"$compiler" sim prepare "$src/ControlledFlight.mo" -m ControlledFlight "${sources[@]}" \
    --output controlled.rumsim --also AdaptiveFlight=adaptive.rumsim \
    --also MatchedFlight=matched.rumsim --also InteractiveFlight=interactive.rumsim
for trial in adaptive interactive matched; do
    "$python" "$src/evaluate.py" "$compiler" "$trial.rumsim" controlled.rumsim trial.json > "$trial.json"
done
for variant in adaptive interactive matched controlled; do
    echo "$variant"
    "$replay" "$variant.rumsim" trial.json 7 | tee "$variant.log"
done
"$python" "$src/report.py"
