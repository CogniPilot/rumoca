# Paired GPU training measurements

The primary endpoint is completed environment transitions per wall second,
including PPO. Compare engines **within a task and width**. One transition
holds a single action for four 5 ms physics steps. A faster short update
does not establish faster learning, lower energy use or higher capacity.

| Task | Primary comparison | Decisions per world per sample | Optimizer steps |
|---|---|---:|---:|
| MicroDuck flat walking | Same hosted linear policy and PPO, swap the 15-motor simulator | 6 | 5 full batches |
| AgiBot SONIC 089 | Native Rumoca training against MJLab with MuJoCo Warp 4.1 and RSL-RL 5.5.2 | 48 | 2 updates × 5 epochs × 4 minibatches |

Both comparisons use default Warp reductions and Rumoca's nondeterministic
mode. Retain ordered controls separately. The MicroDuck learner is a
common test fixture. It cannot measure performance of Pollen's released
policy network. AgiBot uses the G1 flat PPO preset on a custom SONIC 089
velocity task. Its two updates share physics, controller and optimizer
state. The [NablaEngine G1 comparison](robot-comparisons.md#matched-g1-forward-pilot)
covers forward physics only and uses a different protocol. Do not include
it in a training average.

## Plan and interpretation

Run a single foreground GPU benchmark at a time. Record the exact source,
binaries, driver, device, simulator dependencies and configuration before
measuring. Keep telemetry for other GPU processes, power, temperature,
clocks, used memory and host load. Desktop jobs and the host scheduler
can affect the results, especially timings with one world. Sampled device
memory includes other work and can miss transient peaks.

Use the same fixed widths of one and 8,192 on the same GPU. The larger
width is a matched batch. Neither width represents a capacity search.
Select all seeds and orders before running. For the initial study the
seed list and width order were fixed as follows. Run inside
`nix develop .#ci-template-cuda` in the repository root.

```bash
set -euo pipefail
mkdir "$STUDY"
i=0
for seed in 101 203 307 409 503 607 709 811; do
  widths=(1 8192)
  if (( i % 2 )); then widths=(8192 1); fi
  for n in "${widths[@]}"; do printf '%s %s\n' "$seed" "$n"; done
  i=$((i+1))
done > "$STUDY/plan.tsv"
sha256sum "$STUDY/plan.tsv"
```

Each seed and width gets a Warp-first pair and a Rumoca-first pair. Each
arm runs in a fresh process, with one complete untimed warmup and five
timed samples. Restore the same starting state, initial parameters,
zeroed optimizer state and sampling stream before every sample. A sample
starts after reset synchronization and ends after the final PPO
synchronization. Include host submission, inference, simulation, rewards,
rollout storage, returns and optimization. Keep setup, compilation,
capture, profiling, input checks and diagnostic dumps outside the timers.

Keep every sample in acquisition order. Never replace a slow sample with
a faster one. Retain failed runs with their cause. Repair a broken
workload before repeating both orders with the same seed. Treat protocol
changes as separate studies. An interrupted plan cannot support the
planned full-cohort result.

For each engine, seed, width and order take the median of the five
durations. Divide the number of transitions by that duration to obtain
the rate. Within each pair divide the Warp duration by the Rumoca
duration. Give each order equal weight by averaging the two **log**
ratios. Average these values across seeds and exponentiate. The
individual engine rates use the same equal log weighting.

The exploratory interval uses 20,000 percentile bootstrap draws with
replacement over complete seed blocks, keeping both orders together.
The reducer uses a reproducible BLAKE3 stream. Five repeats of one reset
do not supply five independent trials. The intervals describe variation
over this small set of seed blocks on this machine. They do not cover
run-to-run variation across days, software versions or devices. Report
each width separately and show order sensitivity.

## Capture the paired runs

Use separate study roots for the two robots. Run each following pair
for every `seed n` from its plan. Set `d="$STUDY/$seed/$n"` and
`mkdir -p "$d/replays"` first. Use fresh build and capture destinations.
Redirect stdin from `/dev/null` inside a loop reading the plan.

### MicroDuck

Prepare the [hosted update and BAM servo](microduck_training/README.md#compare-one-hosted-walking-ppo-update).
Use a build with the same binned solver and live policy modules at both
widths. The reference and native arms share the Modelica task, servo,
noise, policy and optimizer kernels. They submit 25 graphs at width one
and 60 at width 8,192. The five force refreshes are included in each
sample. The first run settles the robot. The reverse run restores its
grounded position, velocity, warm acceleration and BAM history.

```bash
duck=(verify microduck-cuda "$RUMOCA" "$MSL_ROOT" "$DUCK_BUILD"
      --replay-walking --walking-reference "$REFERENCE_PYTHON" "$CHECKPOINT"
      --nvcc "$NVCC" --binned "$BINNED" --walking-servo-cubin "$BAM_CUBIN"
      --walking-policy-build "$POLICY_BUILD" --ppo-epochs 5
      --walking-seed "$seed" --walking-worlds "$n" --timing-samples 5
      --default-warp-control --compare-nondeterministic)
if [[ "$n" == 8192 ]]; then duck+=(--reuse-physics-graphs); fi
cargo xtask "${duck[@]}" --walking-contact "$d/first" \
  --walking-record-live "$d/sample1" >"$d/warp-first.log" 2>&1
cargo xtask "${duck[@]}" --walking-contact "$d/second" \
  --walking-native-first "$d/first" --walking-record-live "$d/sample2" \
  >"$d/rumoca-first.log" 2>&1
for engine in warp rumoca; do
  ln -s "../sample1/$engine" "$d/replays/$engine"
  ln -s "../sample2/$engine" "$d/replays/$engine-repeat"
done
```

Check the deterministic trace across both orders. The policy weights,
Gaussian draws, state and servo history in each replay must match
the timed input hashes. The live recordings are copies of the final
timed sample after the timer stops. All 14 unused policy heads must be
zero. The short task rejects a termination.

### AgiBot

Use the [reference and learner setup](robot-rl.md#train-an-agibot-velocity-controller)
and the [native physics arguments](agibot_speed/README.md#check-mjlab-motor-commands-and-native-physics)
to define the `agi` and `check_mjlab` arrays. Leave recorded physics and
profiler flags off. Prepare a native build with these arguments, both
reduction modes and a matching two-update sampling capture. Set
`FROZEN` to that build. Keep the external solver, learner and cuBLAS
files fixed as well. Both widths can use the same frozen build. Each
fresh build checks its local binaries and trace files against this copy.
Use the exact same task binary and port layout in MJLab.

```bash
agi[4]="$FROZEN/signals/policy_signals.cubin"
ref=("${agi[@]}" --worlds "$n" --updates 2 --seed "$seed")
cargo xtask "${ref[@]}" --repeats 1 --capture-sampling "$d/replays/warp" \
  >"$d/capture.log" 2>&1
native=(--mjlab-live-worlds "$n" --mjlab-updates 2
        --mjlab-check-sampling "$d/replays/warp" --compare-nondeterministic
        --mjlab-measured-build "$FROZEN")
run_native() {
  cargo xtask verify cuda-sonic-newton-init "$RUMOCA" "$MSL_ROOT" \
    "$d/build-$1" "${check_mjlab[@]}" "${native[@]}" "${@:2}" >"$d/$1.log" 2>&1
}
cargo xtask "${ref[@]}" --repeats 5 --preallocate-adam >"$d/warp-first-mjlab.log" 2>&1
run_native warp-first --mjlab-samples 5
run_native rumoca-first --mjlab-samples 5
cargo xtask "${ref[@]}" --repeats 5 --preallocate-adam >"$d/rumoca-first-mjlab.log" 2>&1
for engine in rumoca rumoca-repeat; do
  run_native "$engine" --mjlab-samples 1 --mjlab-record-live "$d/$engine"
  ln -s "../$engine/nondeterministic" "$d/replays/$engine"
  ln -s "../$engine/deterministic" "$d/replays/${engine}-ordered"
done
cargo xtask "${ref[@]}" --repeats 1 --capture-sampling "$d/replays/warp-repeat" \
  >"$d/repeat.log" 2>&1
cargo xtask verify training-drift "$d/replays/rumoca-ordered" \
  "$d/replays/rumoca-repeat-ordered" >"$d/ordered-repeat.tsv"
```

Verify default reductions when MJLab captures its graphs. Allocate Adam
state before measuring both sides. Check initial weights on every reset.
Use the recorded observations for the untimed learner check. The timed
runner regenerates random draws and integrates live physics at every
tick. The four live numerical checks use separate untimed executions.
A match on recorded observations alone cannot certify live parity.

## Reduce and check

Replace `TASK` with `microduck` or `agibot`. Keep both logs per order
for AgiBot. The reducer reads the entire plan, checks the sample counts,
task settings, inputs and order, and recomputes the errors from the
binary recordings before printing any ratio.

```bash
cargo xtask verify training-study "$TASK" "$STUDY" \
  --replay-report "$STUDY/errors.tsv" >"$STUDY/rates.tsv"
```

Each seed contributes two cross-engine comparisons and two comparisons
of one engine with itself. Inspect errors in rewards, actions, observations,
state where available, termination flags and updated parameters. Use
`cargo xtask verify training-drift A B --by-step` with the two replay
directories for stepwise diagnosis. Add `--microduck` for the walking
fixture. Publish iteration-limit and reset counts alongside rates.
Nonzero same-engine drift provides a comparison scale. It cannot by
itself justify declaring two solvers equivalent.

Before publication rerun on an idle machine, repeat on independent
days with counterbalanced pair order and retain a separate confirmation
set. Evaluate time to a fixed return on held-out commands in a separate
learning study. Fix the evaluation rule and physics tolerances before
seeing the confirmation results.
