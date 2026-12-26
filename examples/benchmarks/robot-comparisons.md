# Robot training and physics comparisons

Track MuJoCo Warp and NablaEngine separately. Use the same GPU, task, world
count, time step, solver settings, precision and update schedule within a
row. For rates divide Rumoca by the reference. For times divide reference
latency by Rumoca latency. A value above 1 means higher throughput.
Leave the ratio blank until both sides have run the same workload.

## Training on a GeForce RTX 3090

Rates count environment transitions per wall-clock second including
the learner. Each transition holds one action across four 5 ms steps.
Compilation, graph capture, warmup and validation run outside the timer.

| Task | Worlds | Reference | Reference steps/s | Rumoca steps/s | Ratio |
|---|---:|---|---:|---:|---:|
| [AgiBot SONIC 089](robot-rl.md#rtx-3090-result-at-8192-worlds), PPO | 8,192 | MJLab, default Warp 4.1 | 72,164 | 84,926 | 1.177× |
| [MicroDuck flat walking](microduck_training/README.md), hosted PPO | 8,192 | Default Warp 4.1 | 177,371 | 165,429 | 0.933× |
| G1 LAFAN1 tracking, first-order | 512 | NablaMimic, NablaEngine | 61,350 | pending | — |
| G1 LAFAN1 tracking, first-order | 2,048 | NablaMimic, NablaEngine | 184,303 | pending | — |

The PPO rows use nondeterministic reductions and five warmed samples.
AgiBot runs two 24-decision updates per sample. The two learner updates
match on recorded inputs at this width. Live trajectory equality has
only been checked at smaller widths. MicroDuck runs six decisions and
five full-batch epochs per sample. It uses a small hosted policy. Keep
the released Pollen learner on a separate row when timing it end to end.
Add `--walking-worlds 8192 --reuse-physics-graphs --timing-samples 5
--default-warp-control --compare-nondeterministic` to the walking replay.
The separate deterministic MicroDuck comparison was 154,959 versus
12,867 steps/s with Warp ALL. The large deterministic ratio does not
carry over to default Warp.

For G1, discard two updates and take the difference of the last and
second cumulative step and wall-time counters. This includes training
and log overhead across ten 64-decision updates. The 2,048-world run
completed 1,310,720 measured transitions in 7.112 s. It took 100 s to
compile the update and peaked at 20.36 GB according to the upstream
allocator. Across all twelve updates the logs recorded 5,230 forward
iteration-limit reports, zero nonfinite rows or cotangent rows and
zero replay mismatches. These are short desktop runs. Check policy
quality over multiple seeds and report the spread before drawing
conclusions about time to learn.

## G1 physics on the same GPU

Measure one 20 ms control interval over 4,096 worlds. Use the two
upstream state corpora, four physics steps and ten Newton iterations.
The first column times forward execution without an adjoint tape.
The second covers the forward evaluation and exact reverse pass together.

| Implementation | Corpus | Forward (ms) | Forward + VJP (ms) |
|---|---|---:|---:|
| NablaEngine tree | mf_s0 | 3.368 | 4.874 |
| NablaEngine tree | mf_s1 | 3.317 | 4.900 |
| MuJoCo Warp 3.17 procedure | mf_s0 | 12.869 | — |
| MuJoCo Warp 3.17 procedure | mf_s1 | 12.983 | — |
| Rumoca | both | pending | pending |

The paper's procedure uses MuJoCo and MuJoCo Warp 3.17.0 with warp-lang
1.18.0, 94,687 contacts across the batch and 128 rows per world. Both
corpora had 4,096 finite final velocities and zero reported capacity
overflows. Solver and line-search iteration limits occurred. Five rounds
were retained after JIT compilation. NablaEngine achieved 3.82× and
3.91× the forward throughput of this Warp configuration. These ratios
compare the two references. Keep them separate from the 4.1 PPO results.

The [RumPakStd G1 plant](../../modelica/packs/RumPakStd/Entities/UnitreeG1/README.md)
has verified free motion and a compliant ground response. Matching
Newton contacts, joint limits, and the contact pullback is still open.
Record errors in state, control gradients and solver diagnostics before
adding speed ratios. The [Modelica policy library](../../modelica/Rumoca/ReinforcementLearning/FirstOrderPolicyOptimization.mo)
accepts explicit pullbacks. Its point example checks the update rule
independently of G1.

### Reproduce the reference runs

Enter `nix develop .#ci-template-cuda`. Set `ENGINE` to a clean
[NablaEngine checkout](https://github.com/sailab-ai/NablaEngine/tree/ac6f419878f4da47dfe6859a8316b5a409fbd656)
and `MIMIC` to a clean [NablaMimic checkout](https://github.com/sailab-ai/NablaMimic/tree/98ff672828bdadd88753cb9eb3e40e76d7b8e7b6).
Prepare the [paper benchmark environments](https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/scripts/paper_bench/README.md)
and the [tracking environment and local data](https://github.com/sailab-ai/NablaMimic/blob/98ff672828bdadd88753cb9eb3e40e76d7b8e7b6/docs/installation.md).
Set the three interpreter paths below, `MENAGERIE_DIR` and `LAFAN1_G1_DIR`.
The tracking run used nablapo 0.1.0 and nablaengine 1.0.5. Keep motion
data and trained checkpoints outside the repository.

```bash
export CUDA_VISIBLE_DEVICES=0 XLA_PYTHON_CLIENT_PREALLOCATE=false MUJOCO_GL=egl
export XLA_PYTHON_CLIENT_MEM_FRACTION=0.86
out=$(mktemp -d)
cargo xtask verify nabla "$ENGINE" "$out/tree" --python "$ENGINE_PY" engine
cargo xtask verify nabla "$ENGINE" "$out/warp" --python "$WARP_PY" warp
for n in 512 2048
do
  cargo xtask verify nabla "$MIMIC" "$out/g1-$n" --python "$MIMIC_PY" \
    mimic --worlds "$n" --updates 12
done
```

Use a fresh output directory for each run. Insert `--report-only` before
the subcommand to check saved results without starting the reference again.
For new entries retain the Git revisions, hardware, driver, raw timing
samples, memory, compilation times and failed checks alongside the results.
Never average speedups across robots, algorithms or physics-only tests.

## What to try in the scheduler

* [NablaEngine's G1 deployment](https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/host.py)
  splits work around the active constraint set. Test ordering the heaviest
  worlds first against the cost of counting rows and dispatching buckets.
  Keep world identity stable for random draws, learner inputs and resets.
* [Ampere occupancy limits](https://docs.nvidia.com/cuda/ampere-tuning-guide/index.html#occupancy)
  allow 16 blocks and 48 warps per SM on compute capability 8.6.
  A single warp per block can fill only 16 warp slots. Sweep worlds per
  block together with registers and shared memory. Require independent
  scratch and synchronization before combining worlds. Check the compiled
  resource counts and the last partial wave on each target.
* [Welder](https://www.usenix.org/conference/osdi23/presentation/shi)
  models traffic across memory levels. Charge stores, reloads and lost
  residency when choosing where to split the solve. [Mirage](https://www.usenix.org/conference/osdi25/presentation/wu-mengdi)
  prunes candidate graphs before code generation. Reject illegal
  dependencies and layouts first, then time the surviving schedules
  on held-out states. Include states that exceed the fast path's row
  budget and verify their full fallback.
