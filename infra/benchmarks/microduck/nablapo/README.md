# Velocity2 demonstrations for the 14-servo BAM walker

This optional transfer experiment uses Pollen's
[Velocity2 walking teacher](https://huggingface.co/pollen-robotics/microduck-training/blob/f6514b130383bca68e1ff456e398e0915849364f/bundles/velocity2/441tzs6d_3750/bundle.json)
to initialize the small ∇PO actor. A policy trained this way starts with
walking examples. Keep its results separate from both the cold-start
robot study and Pollen's 15-motor PPO benchmark.

## Generate on CPU

From the repository root, follow the [Pollen setup](../../../../examples/benchmarks/rl-reference-setup.md)
to set `POLLEN`, `BUNDLE` and `POLLEN_PYTHON`. Follow the
[∇PO reference setup](../../../../examples/benchmarks/microduck_training/first_order/reference/README.md)
to set `cache`, `engine`, `python`, `ref` and the CUDA variables for evaluation.
Use a fresh output and the generated `walk.so` from the
[native walker build](../../../../examples/benchmarks/microduck_training/first_order/README.md).
The following command also builds that host library without CUDA.

```bash
set -eu
transfer=infra/benchmarks/microduck/nablapo
pilot=$(mktemp -d)
cargo build --locked --profile msl-fast -p rumoca --bin rumoca
cargo run --locked --profile msl-fast -p rumoca-exec-cuda --example microduck_first_order -- \
    build --compiler "${CARGO_TARGET_DIR:-target}/msl-fast/rumoca" --out "$pilot/bam"
CUDA_VISIBLE_DEVICES="" OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 \
    "$POLLEN_PYTHON" -IB "$transfer/distill.py" \
    --pollen "$POLLEN" --bundle "$BUNDLE" --engine "$engine" \
    --walk "$pilot/bam/walk.so" --out "$pilot/transfer"
"$POLLEN_PYTHON" -B "$transfer/test_distill.py"
```

By default the teacher is the published checkpoint. To use a local
teacher, add `--teacher-run "$BUILD/pair/native"` or
`--teacher-run "$BUILD/pair/stock"` and choose a fresh output directory.
Use the output of a [paired Velocity2 run](../README.md). The adapter
verifies both runs, the common evaluation and checkpoint digests before
loading the requested actor. It records the selected arm and digest.

Use a trusted local build as the host library. The adapter checks the
selected checkpoint, both robots' commanded joint names, axes, actuator
order and the initial BAM pose. It evaluates the teacher on the BAM model
with a one-decision lag on joint velocity and neutral head and body
requests. The 61-channel teacher reads its own previous output. The
51-channel learner sees the previous action actually applied in the
simulation. The trainer's command is 0.25 m/s forward.

The teacher commands offsets in radians. For each hinge we solve
`q_target = q_home + 0.5 tanh(a)` for the raw action `a`, limiting the
demonstration to ±1.6 before adding exploration noise. The generated
Rumoca host map advances the recurrent actuators and the physical state
for four 5 ms ticks at each decision. All 64 randomized starts must
survive 160 decisions each. The 10,240 samples train a 51–64–64–14 SiLU
actor using 3,500 supervised Adam steps. Observation statistics use the
published teacher's scale converted into the learner's units, including
the velocity scale and the dimensionless action history.

The output contains `demonstrations.npz`, the initial `actor.json` and
`distillation.json` with source and policy digests, package versions
and the training fit error. The JSON actor includes observation moments
and sample count. It contains no optimizer or critic state. Keep these
generated files outside version control.

## Evaluate on one GPU

Use the same upstream evaluator for the distilled seed and each trained
policy. Supply a fresh output directory for each. This checks the five
commands and eight perturbed starts on the four-sphere BAM task.

```bash
"$python" "$ref/study.py" evaluate --engine "$engine" --po "$cache/NablaPO" \
    --policy "$pilot/transfer/actor.json" --out "$pilot/evaluation"
jq '{nominal: .results[0], survived_resets: ([.resets[].result | select(.fell | not)] | length)}' \
    "$pilot/evaluation/evaluation.json"
```

Check forward displacement, velocity error, alternating support and
foot clearance alongside survival. A standing robot can stay upright with
few or no steps. The teacher's rough-terrain environment and the flat
BAM plant have different sensors and actuator dynamics. This transfer
alone establishes neither rollout parity nor success at following
arbitrary commands.

## Warm-start pilot and limits

The CPU run reproduced the initial actor byte for byte with Torch 2.9.1
and NumPy 2.4.1. All 64 demonstrations completed. The training-set
joint-target RMSE was 0.01637 rad after applying the action transform.
The native CPU projection check passed, and one CPU update ran at both
4 and 128 worlds.

**The four-world CUDA first-update replay failed.** The maximum absolute
error in `action` (`a_pi`) was `0.00004330091178417206` against a `0.000001`
limit. The pre-step and next observations, action gradient and updated
actor also exceeded their limits. The paired comparison stopped at
`train --verify-one`. No throughput claim follows from this pilot.

A separate quality check used seed 0, 128 worlds, 32 decisions per update,
action noise 0.05, target step RMS 0.03 and raw action bound 1.6. Both
learners started from the same actor, observation moments and count,
critic and zero optimizer state. Each used its own sampling stream.
The common evaluator used the original walking reward, a 5 s window
and the 0.25 m/s command.

| Checkpoint | Nominal forward distance | Support switches | Perturbed starts completed |
|---|---:|---:|---:|
| Distilled actor | 0.395 m | 18 | 8/8 |
| Rumoca update 8 | 0.549 m | 22 | 8/8 |
| NablaPO with NablaEngine update 8 | 0.617 m | 25 | 8/8 |
| Rumoca update 25 | 0.125 m before falling | 0 | 0/8 |
| NablaPO with NablaEngine update 25 | 0.117 m before falling | 0 | 0/8 |

By update 600 the nominal Rumoca rollout stayed upright with zero
support switches. The other policy fell. An independent CPU run of
Rumoca from the same initialization also fell at update 25 on all nine
starts, at decision 36 on the nominal start.

The warm-start training adapters, 32-decision schedule and checkpoint
swap tests remain scratch experiments. The commands above reproduce
distillation and scoring. To score saved checkpoints, repeat the
`evaluate` command with `--policy` pointing to a Rumoca `policy.json`
or NablaPO actor `.npz`, and give each run its own `--out`. Compare
`.results[0]` and `.resets[].result` in each `evaluation.json`.
Keep these evaluations separate from the standard paired benchmark.
