#!/usr/bin/env bash
# The paired MicroDuck replay, one phase per workflow step so each is timed:
#   prepare  build Pollen's reference app and install the comparison's packages
#   capture  record Pollen's constraint reference from the served app
#   compile  compile the suite's FMUs with RUMOCA_BIN (and BASELINE_BIN if set)
#            (BASELINE_BIN must be built from a commit that has the fmi-ls-wasm-kernel
#            target: an older compiler does not know the name)
#   compare  run the suite's comparison against MuJoCo
# Every phase reads its paths and flags from the same functions, so no state
# passes between steps except the files under $RUNNER_TEMP.
set -euo pipefail

fixture=infra/modelica_models/tools/collision_bench/mujoco
bench="$RUNNER_TEMP/microduck-benchmark"
pollen="$bench/pollen"
deps="$bench/deps"
web=.deps/microduck_web
# The Pollen capture and the boardwalk reference both drive Chromium.
export PLAYWRIGHT_CHROMIUM_EXECUTABLE
PLAYWRIGHT_CHROMIUM_EXECUTABLE=$(command -v chromium)

prepare() {
  mkdir -p "$bench"
  git init "$pollen"
  git -C "$pollen" remote add origin https://huggingface.co/spaces/pollen-robotics/microduck-simulator
  git -C "$pollen" lfs install --local
  git -C "$pollen" fetch --depth 1 origin "$POLLEN_REVISION"
  GIT_LFS_SKIP_SMUDGE=1 git -C "$pollen" checkout --detach FETCH_HEAD
  git -C "$pollen" lfs pull
  npm ci --prefix "$pollen/app"
  npm install --prefix "$pollen/app" --no-save "@mujoco/mujoco@$MUJOCO_VERSION"
  npm run build --prefix "$pollen/app"
  npm install --prefix "$deps" --no-save \
    "@mujoco/mujoco@$MUJOCO_VERSION" @bytecodealliance/jco-transpile@0.23.0 "playwright@$PLAYWRIGHT_VERSION"
}

capture() {
  local reference=http://127.0.0.1:4873/ server
  node "$pollen/app/node_modules/vite/bin/vite.js" preview "$pollen/app" \
    --host 127.0.0.1 --port 4873 --strictPort > "$bench/pollen.log" 2>&1 &
  server=$!
  trap 'kill "$server" 2>/dev/null || true' EXIT
  curl --fail --silent --retry 15 --retry-connrefused --retry-delay 1 "$reference" > /dev/null
  NODE_PATH="$deps/node_modules" node "$fixture/capture-pollen-constraints.cjs" "$bench/reference.json" \
    --feedback --model-binary="$bench/reference.mjb" --reference="$reference"
  kill "$server"
  wait "$server" || true
  trap - EXIT
}

boardwalk() {
  [[ "$BENCHMARK_SUITE" == boardwalk-* ]]
}

# The arena's interval probes, with the comparison flags that load them.
arena_intervals() {
  interval_models=(MicroDuckControlIntervalProbe)
  interval_flags=(--control-interval="$bench/fmu/MicroDuckControlIntervalProbe.fmu")
  case "$POSE_OUTPUT" in
    every-policy-tick)
      if [[ "$CLOCKED_PLANT" = true ]]; then
        interval_models+=(MicroDuckRigPose)
        interval_flags+=(--sampled-rig="$bench/fmu/MicroDuckRigPose.fmu" --rig-sim-hz=50)
      else
        interval_models=(MicroDuckPoseIntervalProbe)
        interval_flags=(--rig-control-interval="$bench/fmu/MicroDuckPoseIntervalProbe.fmu")
      fi
      ;;
    30-fps-at-20x)
      interval_models+=(MicroDuckRigPose)
      interval_flags+=(--sampled-rig="$bench/fmu/MicroDuckRigPose.fmu" --rig-sim-hz=1.5)
      ;;
  esac
  if [[ "$CLOCKED_PLANT" = true ]]; then
    interval_models+=(MicroDuckClockedPlant)
    interval_flags+=(--clocked-plant="$bench/fmu/MicroDuckClockedPlant.fmu")
  fi
}

compile() {
  local library="$bench/library"
  node infra/modelica_models/assemble-library.mjs "$library" --builtin
  if boardwalk; then
    node --test "$fixture/ocean-boardwalk-gate.test.mjs"
    local msl="$bench/msl" world="$library/RumPakStd/Worlds/Ocean"
    local raw=https://raw.githubusercontent.com/CogniPilot/ocean_web/82a929b913b6f5538ced096d5da0ccd8c28f29d0
    curl --fail --silent --show-error --location "$raw/viewer/assets/island/boardwalk.glb" -o "$bench/boardwalk.glb"
    curl --fail --silent --show-error --location \
      https://github.com/modelica/ModelicaStandardLibrary/releases/download/v4.1.0/ModelicaStandardLibrary_v4.1.0.zip \
      -o "$bench/msl.zip"
    (
      cd "$bench"
      sha256sum --check <<'HASHES'
0254e32e6282c79125f817d12057d63d837bf354a79b04d6b916c079836527b6  boardwalk.glb
5409cfa17797c52d866dc9d2675badc1378b4bbf88066e60899a489cb1cb8a2d  msl.zip
HASHES
    )
    unzip -q "$bench/msl.zip" -d "$msl"
    for model in MicroDuckSolidBoardwalkSystem MicroDuckWalkingSignals; do
      "$RUMOCA_BIN" compile "$world/$model.mo" --model "RumPakStd.Worlds.Ocean.$model" \
        --source-root "$library" --source-root "$msl" --target fmi-ls-wasm-kernel -o "$bench/fmu"
    done
    "$RUMOCA_BIN" compile "$fixture/MicroDuckSolidBoardwalkOneStep.mo" --model MicroDuckSolidBoardwalkOneStep \
      --source-root "$library" --source-root "$msl" --target fmi-ls-wasm-kernel -o "$bench/fmu"
    if [[ -n "${BASELINE_BIN:-}" ]]; then
      local baseline=.deps/winning-rumoca/modelica source package
      for model in MicroDuckSolidBoardwalkSystem MicroDuckWalkingSignals; do
        source=$(find -L "$baseline" -name "$model.mo" -print -quit)
        if [[ -z "$source" ]]; then
          echo "Pinned baseline has no source for $model" >&2
          return 1
        fi
        package=$(sed -n 's/^within \([[:alnum:]_.]*\);.*/\1/p' "$source")
        "$BASELINE_BIN" compile "$source" --model "${package:+$package.}$model" \
          --source-root "$baseline" --source-root "$msl" --target fmi-ls-wasm-kernel -o "$bench/baseline"
      done
    fi
    return
  fi
  arena_intervals
  for model in DampedContactProbe CoupledContactProbe ArticulatedContactProbe ArticulatedStepProbe \
    MicroDuckTreeProbe MicroDuckConstraintSystemProbe MicroDuckFreeMotionProbe MicroDuckConstraintAssemblyProbe \
    MicroDuckInertiaMotionProbe MicroDuckPackedGroundProbe MicroDuckPackedGroundConstraintProbe \
    MicroDuckPrimalStepProbe MicroDuckGroundStepProbe "${interval_models[@]}" MicroDuckArenaPolicyProbe; do
    "$RUMOCA_BIN" compile "$fixture/$model.mo" --model "$model" \
      --source-root "$library" --source-root "$fixture" --target fmi-ls-wasm-kernel -o "$bench/fmu"
  done
}

compare() {
  if boardwalk; then
    local cpus cpu
    cpus=$(awk '/^Cpus_allowed_list:/ {print $2}' /proc/self/status)
    cpu=${cpus%%[,-]*}
    local solver_flags=(--solid-planks --constraint-dry-friction --constraint-joint-limits)
    if [[ -n "${BASELINE_BIN:-}" ]]; then
      local baseline_system baseline_signals
      baseline_system=$(find "$bench/baseline" -maxdepth 1 -name "*MicroDuckSolidBoardwalkSystem.fmu" -print -quit)
      baseline_signals=$(find "$bench/baseline" -maxdepth 1 -name "*MicroDuckWalkingSignals.fmu" -print -quit)
      if [[ -z "$baseline_system" || -z "$baseline_signals" ]]; then
        echo "Pinned baseline FMUs are missing" >&2
        return 1
      fi
      solver_flags+=(--baseline-system "$baseline_system" --baseline-signals "$baseline_signals")
    fi
    if [[ "$SPARSE_INERTIA" = true ]]; then
      solver_flags+=(--sparse-inertia)
    fi
    NODE_PATH="$deps/node_modules" taskset -c "$cpu" node "$fixture/compare-ocean-boardwalk.mjs" \
      --glb "$bench/boardwalk.glb" --pollen-mjlab "$pollen/app/public/robot/mjlab" \
      --reference "$bench/reference.mjb" --mujoco "$deps/node_modules/@mujoco/mujoco" \
      --microduck-web "$web" --jco "$deps/node_modules/@bytecodealliance/jco-transpile/dist/index.js" \
      --system "$bench/fmu/RumPakStd_Worlds_Ocean_MicroDuckSolidBoardwalkSystem.fmu" \
      --signals "$bench/fmu/RumPakStd_Worlds_Ocean_MicroDuckWalkingSignals.fmu" \
      --single-step "$bench/fmu/MicroDuckSolidBoardwalkOneStep.fmu" \
      --ort "$web/site/vendor/onnxruntime-1.31.1" --policy "$web/site/policies/velstand.onnx" \
      --output "$bench/boardwalk" --gate "${BENCHMARK_SUITE#boardwalk-}" "${solver_flags[@]}"
    return
  fi
  arena_intervals
  local flags=()
  if [[ "$WARM_START" = true ]]; then
    flags+=(--paired-warm-start)
  fi
  if [[ "$SUSTAINED" = true ]]; then
    flags+=(--feedback-seconds=30)
  fi
  if [[ "$REQUIRE_FASTER" = true ]]; then
    flags+=(--require-faster)
  fi
  node "$fixture/compare-integration.mjs" \
    "$bench/fmu/DampedContactProbe.fmu" "$deps/node_modules/@mujoco/mujoco" \
    "$web" "$deps/node_modules/@bytecodealliance/jco-transpile/dist/index.js" \
    "$bench/fmu/CoupledContactProbe.fmu" "$bench/fmu/ArticulatedContactProbe.fmu" \
    "$bench/reference.json" "$bench/fmu/ArticulatedStepProbe.fmu" "$bench/fmu/MicroDuckTreeProbe.fmu" \
    "$bench/fmu/MicroDuckConstraintSystemProbe.fmu" "$bench/fmu/MicroDuckFreeMotionProbe.fmu" \
    "$bench/fmu/MicroDuckConstraintAssemblyProbe.fmu" "$bench/fmu/MicroDuckPrimalStepProbe.fmu" \
    --fused-motion="$bench/fmu/MicroDuckInertiaMotionProbe.fmu" \
    --floor-manifolds="$bench/fmu/MicroDuckPackedGroundProbe.fmu" \
    --ground-rows="$bench/fmu/MicroDuckPackedGroundConstraintProbe.fmu" \
    --ground-and-step="$bench/fmu/MicroDuckGroundStepProbe.fmu" \
    "${interval_flags[@]}" \
    --arena-policy="$bench/fmu/MicroDuckArenaPolicyProbe.fmu" \
    --walking-onnx="$pollen/app/public/policies/BEST_alpha_walking.onnx" \
    --sitstand-onnx="$pollen/app/public/policies/BEST_alpha_sitstand.onnx" \
    --paired-mujoco="$bench/reference.mjb" "${flags[@]}" | tee "$bench/report.jsonl"
}

case "${1-}" in
  prepare | capture | compile | compare) "$1" ;;
  *) echo 'usage: microduck-benchmark.sh prepare|capture|compile|compare' >&2; exit 2 ;;
esac
