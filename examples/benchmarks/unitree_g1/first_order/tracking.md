# Four minutes of G1 motion tracking

Compare a Rumoca CUDA interval with NablaEngine's G1 tree on a single GPU.
The two arms run the same external NablaPO learner. Rumoca generates the
forward dynamics, observation kinematics and implicit reverse pass from
Modelica. The adapter registers that operation with the reference trainer.
Both policies are scored separately using MuJoCo Warp.

## Inputs and build

Use the [NablaMimic checkout](https://github.com/sailab-ai/NablaMimic/tree/98ff672828bdadd88753cb9eb3e40e76d7b8e7b6)
at `98ff672828bdadd88753cb9eb3e40e76d7b8e7b6`. Follow its setup scripts for
Python 3.12, the G1 Menagerie assets and the retargeted LAFAN1 clips.
Set `MIMIC` to the checkout, `LAFAN1_G1_DIR` to the motion directory and
`MENAGERIE_DIR` to the checked Menagerie tree. Keep the dataset external.

In the Rumoca root, enter `nix develop .#ci-template-cuda`. Use the
compiler from this checkout as `RUMOCA` and the Modelica Standard Library
4.1.0 directory as `MSL`. The deployment below targets the RTX 3090.
Use the same allocator and free memory headroom for both runs. The
fraction below was used on a 24 GiB card.

```bash
export CUDA_VISIBLE_DEVICES=0 MUJOCO_GL=disable
export XLA_PYTHON_CLIENT_ALLOCATOR=bfc XLA_PYTHON_CLIENT_PREALLOCATE=true
export XLA_PYTHON_CLIENT_MEM_FRACTION=0.83
export OMP_NUM_THREADS=2 OPENBLAS_NUM_THREADS=1
out=$(mktemp -d)
cargo build --locked --profile msl-fast -p rumoca-exec-cuda --example g1_tracking
cargo xtask verify cuda-g1-pullback "$out/plant" --step --compile-only \
    --compiler "$RUMOCA" --nvcc "$(command -v nvcc)" --msl "$MSL" \
    --deployment examples/benchmarks/unitree_g1/deployments/rtx3090-tracking.toml
physics=(--interval "$out/plant/adjoint.cubin"
    --bridge "${CARGO_TARGET_DIR:-target}/msl-fast/examples/libg1_tracking.so")
function track_g1() {
    local run="$1"
    shift
    cargo xtask verify nabla "$MIMIC" "$out/$run" \
        --python "$MIMIC/.venv/bin/python" mimic "$@"
}
XLA_PYTHON_CLIENT_PREALLOCATE=false track_g1 probe --probe \
    --worlds 2048 --seed 1 "${physics[@]}"
```

Inspect `$out/probe/probe.tsv` for cross-engine differences in the eight
outputs and six cotangents. A successful probe requires finite values
and bitwise agreement **within Rumoca** between the compact checkpoint
and full replay, including reuse of the scratch buffers. It also exercises
a synthetic deeply penetrating pose with more than 192 constraint rows.
That case is excluded from the learner and the score. Differences between
the engines can accumulate over a trajectory.

## Reverse differentiation

The probe runs both pullbacks on the same FP32 inputs and output cotangents.
Each arm reuses its own forward residuals. The final timed result of each
arm must reproduce that arm's original gradients bit for bit. Inspect
`$out/probe/pullbacks.tsv` for all 20 measured pairs in submission order.
Four warmup pairs precede them. Each pair reverses the order of the previous
pair to reduce bias from GPU clock changes. The reported ratio is the median
of the individual Rumoca times divided by their paired NablaEngine times.
Values below one favor Rumoca. Run a second seed in a new directory and
repeat with `--worlds 1` to distinguish launch latency from batched work.

Each interval covers one decision and four physics ticks. The paired elapsed
times include the JIT-compiled JAX call, input packing, observation pullback,
dynamics pullback, output assembly and synchronization. They exclude the
forward step and learning. The separate Rust CUDA event medians time the
resident Rumoca graphs for 19 rounds after three warmups. The first set
uses motion data and the second includes the synthetic contact stress case.
Use only the first for motion-tracking diagnostics.

### Calibrate the reverse schedule

The RTX 3090 deployment contains device times for the G1 tracking probe
at 1,792 and 2,048 worlds. The Rust bridge plans the reverse graph once
per batch. At both sizes, four physics ticks fit in a single invocation
of `G1Split_saved_pullback`. Other batch sizes retain the split schedule.
Full replay always uses separate stages so it can check the new path.

To repeat the calibration, copy the deployment, remove the entire
`timings` array under `[cuda_maps.pullback]` and leave
`separate_contacts = true` fixed. Set `max_span` to 0, 1, 2 and 4 in
turn. Rebuild into a fresh directory each time. Run the probe above
with seed 1 for each batch and layout, prefixing the `cargo xtask` command
with `nsys profile --trace=cuda --cuda-graph-trace=node --sample=none`.
Keep the GPU, compiler, arithmetic and input fixtures fixed.

Sum the CUDA kernel durations per decision, in nanoseconds. Use the
final 20 pairs and check the alternating order against `pullbacks.tsv`.
For span zero, add four `G1Split_saved_dual` and four
`G1Split_saved_gradient` launches. For positive spans, add all
`G1Split_saved_pullback` launches. Compare this total with one
`k_adjoint` and report `G1Split_saved_observe_reverse` and `k_kin_vjp`
separately. Divide the median total by the number of complete spans
per decision (4, 4, 2 or 1 respectively) and round to the nearest
nanosecond for each `duration_ns`. A partial final span needs its own
measurement. The table estimates device time for this workload. It
excludes host dispatch, observations and the learner.

Rebuild with those timings and run seed 19. The setup line beginning
`checkpoint dynamics estimate` reports the selected spans and their
total predicted time per decision. A forced or unmeasured batch has
no estimate. Verify the selected launches in the trace and compare the
prediction with the held-out median computed above. Measure each forced
layout on this seed too and check both replay tests. A mixed schedule can contain both split and joined launches.
Run again without profiling to measure elapsed time. Recalibrate if
you change the device, generated kernels or contact workload.

A training checkpoint holds the two matrix factors, accepted step, limit
and contact activity, and geometry for the first eight contacts. Additional
contacts reconstruct their witness from the saved pair and endpoint. All
recorded ticks can share one temporary assembly buffer. Full replay keeps
one buffer per tick for the independent check. Rebuild the Rust bridge and
CUDA module together when the checkpoint layout changes.

During training the bridge rebinds the caller's input, result and
cotangent buffers on the captured CUDA graph. It checks sizes, alignment
and output overlap before submitting work. The persistent status buffer
and the checkpoint binding remain ordered on the submission stream.
The replay check uses private fixed buffers and a separate graph.

## Check estimates during training

A probe with one distribution of contacts can give different timings
from the policy in training. Use the same profiling flags as above on
each eight-update training run. Add `--export=sqlite` and a different
`--output` stem per span. The files below come from four separate runs
with fixed widths and identical world count, seed, policy and clips.

```bash
cargo xtask compute measure-sequence \
  --worlds 1792 --ticks 4 --warmup 128 --samples 384 \
  --boundary G1Split_saved_observe_reverse \
  --split G1Split_saved_dual,G1Split_saved_gradient \
  --joined G1Split_saved_pullback \
  --deployment examples/benchmarks/unitree_g1/deployments/rtx3090-tracking.toml \
  --trace 0 "$out/split.sqlite" --trace 1 "$out/one.sqlite" \
  --trace 2 "$out/two.sqlite" --trace 4 "$out/four.sqlite"
```

The 128 warmup decisions cover two updates. The 384 measured decisions
cover six more. The tool uses the observation pullback to delimit decisions
and excludes it from the sum. It checks the order, stream, GPU and grid
of the named kernels, including the warmup. It accepts one uniform width
per trace that divides the tick count. Use a separate trace for each
width. The reported median and 95th percentile sum device times within
each decision. Inspect `max_overlap_ns` for overlapping profiler timestamps.

The signed error is 100 times the prediction divided by the measured
median, minus 100. To fit from scratch, omit `--deployment` and use
`per_invocation_ns` from the calibration runs for `duration_ns`. Check the
estimate and the chosen width on new seeds before changing a deployment.
Rerun without profiling for the training rate.

## Paired runs

Run the commands sequentially with the GPU otherwise idle. Keep the
upstream 24,000-update learning schedule even for a short run.
Setting a fixed update count instead changes the schedule. For a short
throughput diagnostic only, replace `--curve-minutes 4` with `--updates 8`
on both training commands and skip evaluation. If the device is shared and
either engine runs out of memory, reduce the allocator fraction and batch
size together for both arms. For example, use 0.75 and 1,792 worlds. Keep
those results separate from the four-minute comparison.

```bash
recipe=(--worlds 2048 --seed 1 --curve-minutes 4)
track_g1 reference "${recipe[@]}"
track_g1 rumoca "${recipe[@]}" "${physics[@]}"
XLA_PYTHON_CLIENT_PREALLOCATE=false track_g1 reference "${recipe[@]}" --evaluate
XLA_PYTHON_CLIENT_PREALLOCATE=false track_g1 rumoca "${recipe[@]}" "${physics[@]}" --evaluate
track_g1 rumoca --against "$out/reference"
```

Each training update comprises 64 decisions per world, with four 5 ms
physics steps per decision. Report aggregate **decisions per second**.
The rate excludes updates 0 and 1. The four-minute clock includes both
warmups, actor and critic learning, and any scheduled reset probes.
It starts after initial setup and stops at the end of the update that
crosses the time limit. Report actual elapsed seconds and cold compilation
time separately. Score the final EMA actor and the common 250-update
checkpoint using `lafan1_nominal_origin`. An early fall forfeits the rest
of that clip. Completion and mean return measure different outcomes.

`--against` checks the resolved recipe, dataset hashes, initial actor arrays,
device label, step counts, pullback submissions and score provenance. It
also checks that each of the 40 clips occurs once. Archive the GPU UUID,
clock and power logs separately. Repeat paired seeds and alternate run order
before drawing conclusions. A single seed measures one training trajectory
and all clips are seen in training.
