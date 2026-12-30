# Native MicroDuck ∇PO walker

Use this experiment for the 14-control BAM model from NablaEngine. Each learning step covers four 5 ms physics ticks on level ground, with a target forward speed of 0.25 m/s. A rollout contains eight steps per world. The [paired reference](reference/README.md) describes the source revisions, task, optimizer, and independent evaluation protocol. The separate Pollen PPO study uses a 15-control robot.

Run the one-world and 512-world smoke tests from the repository root with the robot study environment installed.

```bash
cargo xtask verify robot-study --robot microduck --method nabla-po --scale both --smoke --plan
cargo xtask verify robot-study --robot microduck --method nabla-po --scale both --smoke
```

The smoke run checks the implementation and timing path. Assess learning with longer trials, multiple seeds and held-out commands in the common evaluator. A reward from an eight-step window can stay high until the robot first falls.

## What runs

[BamWalker.mo](BamWalker.mo) holds the pinned geometry and actuator parameters and connects the Modelica operators for the task, recurrent motor and load feedback, contact solve, integrator and learner. Rumoca emits their device functions and pullbacks. The C++/CUDA schedule in this directory is specific to a single free base, scalar hinges and spherical feet on a plane. It uses the same row order and factorization on CPU and CUDA. Each CUDA warp owns one world in the solve. The GPU also runs exploration, both policy networks, backpropagation, sampling, normalization and Adam.

The reverse solve differentiates the accepted active set. The forward pass records each accepted state and its integrator acceleration. The warm acceleration in that state provides the accepted constrained acceleration. Rebuilding rows from the matching pre-step state recovers the local Jacobians and residuals without running Newton again. A reverse seed includes previous action and actuator state, while warm starts are numerical hints. Resets cut the future-state gradient. There is no derivative for shifted event times or changes of active set.

## Inspect an individual deployment

Generate the four-world `projection` and `update` directories as in the [reference instructions](reference/README.md). Keep `out`, `DK_ARCH`, and `NVCC` from that shell. The CPU and CUDA images in a bundle form a pair. Use a fresh directory after changes to generated operators, layout or launch dimensions.

```bash
cargo build --locked --profile msl-fast -p rumoca --bin rumoca
native_walk() {
    cargo run --locked --profile msl-fast -p rumoca-exec-cuda \
        --example microduck_first_order -- "$@"
}

bundle="$out/native"
native_walk build --compiler "${CARGO_TARGET_DIR:-target}/msl-fast/rumoca" \
    --out "$bundle" --arch "$DK_ARCH" --nvcc "$NVCC"
for device in cpu cuda; do
    native_walk check --device "$device" --bundle "$bundle" \
        --projection "$out/projection/projection.json" --out "$out/check-$device.json"
    native_walk train --device "$device" --bundle "$bundle" \
        --initial "$out/update/initial.json" --updates 1 \
        --verify-one "$out/update/update.json" --out "$out/replay-$device"
done
```

- `check` compares both isolated steps and a self-propagated rollout against the external GPU reference. It checks the observation, next state, reward, masks, actuator-only projection and full pullback, including a fall and a time limit. The `directional_raw` field also reports central differences at two perturbation sizes. It retains every sample, including probes crossing a nonsmooth branch. These differences are diagnostics alongside the independent reference gates.
- `train --verify-one` replays one update with the external initial networks, ages, noise and regression samples. It fails on mismatched flags, weights, gradients, targets, network parameters or running statistics outside the specified tolerances.
- Training without `--verify-one` generates fresh noise and samples from a counter-based stream on the selected device. The distributions and seed policy are fixed, but the draws are independent of JAX's stream. Compare trained policies in the same held-out evaluator.

## Timings

`build.json` records each compiler version and argument list, source preparation time, Rumoca code generation time, host compilation time, CUDA compilation time and total wall time. CUDA uses `--split-compile=2` with `--fmad=false`. Explicit fused arithmetic in the solver remains fused. `result.json` reports steps per second over the full training interval including the first update, progress reads and GPU policy exports. The CUDA run saves the initial actor, the actor after every 100 updates and the final actor inside the clock, matching the reference checkpoint cadence. The CUDA timer starts after the deployment and input buffers have been loaded. `setup_s` records plan and device setup. `first_update_s` measures through the first synchronized report, and `warm_steps_per_second` omits that update. The total counts one transition per decision, so the numerator is worlds × 8 × updates. Policy evaluation runs after timing. CPU reference runs time the host learner alone.
