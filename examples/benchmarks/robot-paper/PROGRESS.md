# Robot training checks

These are development checks on a shared RTX 3090. Reserve publication
claims for repeated [paired runs](STUDY.md) on an idle GPU. Report aggregate
control decisions per second including policy updates, first-update latency,
peak device memory, and the elapsed time to the same held-out score. Each
comparison must identify the hardware, task, policy, solver, precision,
number of worlds, seed, number of updates, and evaluation protocol.

| Task | Reference | Check before claiming a faster trained policy |
|---|---|---|
| AgiBot SONIC 089 PPO | MJLab with MuJoCo Warp 4.1.0 and RSL-RL 5.5.2 | Compare live physics and both learner updates, then inspect full-width launches and repeat the default-mode rollouts. |
| MicroDuck PPO, 14 motors | Pollen Velocity2 walking teacher, MuJoCo Warp 3.8.1 and RSL-RL 5.0.1 | Validate the learner, all rough-terrain dynamics and the trajectory distribution. Evaluate walking at the same update and wall-time budgets. |
| MicroDuck ∇PO | NablaEngine and NablaPO on the shared velocity tracking task | Test both policies on the same independent resets. Report falls, forward speed and tracking errors. |
| Unitree G1 ∇PO | NablaEngine and NablaPO, box carry | Score pickup and carry over all 656 decisions for 256 evaluation worlds. |
| AgiBot A3 Ultra ∇PO | NablaEngine with the retargeted box task | Check the A3 plant and retargeting, then apply the same success test as for G1. |

## MicroDuck PPO

**Reset correction.** A four-world capture showed one actuator response
row and one mean inertia value at the first randomization. The pinned
Warp code writes the former by world and wraps the latter. The common
setup now supplies independent storage. The corrected four-world
capture produced mean inertias of 0.06693, 0.06664, 0.06629 and 0.06712.
Discard PPO throughput and policy scores recorded before this fix.
The isolated contact and numerical tests below identify their inputs.

- [x] Pin the release recipe and run from fresh weights. The published
  checkpoint is evidence for the recipe. Neither learner loads it.
- [x] Replay the first reference update with Rumoca. At 16 worlds and
  24 decisions, all 20 minibatches ran and the final parameters, Adam
  moments and observation statistics matched the captured update.
- [x] Compare generated sparse factorization and smooth acceleration
  against the reference with supplied inertia and force. Across four
  worlds and four ticks, the largest per-tick relative L2 error in
  acceleration was below 4.5e-8. Atomic accumulation order can vary.
- [x] Check kinematics, actuation and bias together with the smooth solve.
- [x] Replay four worlds for 20 consecutive 5 ms ticks. All 187 contact
  distances, points and frames and 13,327 Jacobian entries matched bitwise
  with the reference inputs supplied to the corresponding stages.
- [ ] Resolve the remaining differences in the combined dynamics. The
  20-tick open-loop test retained the same contact IDs but exceeded the
  1e-6 tolerance. Final relative L2 errors were 2.06e-7 for position,
  7.62e-6 for velocity and 1.46e-4 for sensors. With the reference
  inputs at each tick the combined plant disagreed on Newton iteration
  count in 6/80 solves. Keep the threshold fixed.
- [x] Check repeatability independently of the Rumoca solver. Two Warp
  captures with 96 bit-identical model arrays, identical input states
  and matching external inputs retained all contact IDs. The final
  relative L2 differences after 20 ticks were 2.74e-7 for position,
  3.51e-5 for velocity and 2.82e-3 for sensors. Two other captures
  differed already in their derived actuator responses and inverse
  weights at reset. Exclude those from the matched-input comparison.
- [x] Compare the full learner and dynamics from fresh weights. The
  100-update run below uses independent reset storage for each world.
- [x] Check the optional native rest-weight projection on four worlds.
  Max per-world relative L2 errors were 9.37e-8 for DOF inverse weights,
  1.21e-7 for body inverse weights and 6.92e-8 for actuator response
  (upper bounds rounded up). Mean inertia matched bitwise. The
  100-update trial did not enable this experimental path.
- [ ] Run the full from-scratch teacher comparison using Rumoca dynamics
  and the compiled learner. Count 3,751 updates to reach iteration 3,750.

See the [reproduction instructions](../../../infra/benchmarks/microduck/README.md).
The 15-motor flat quick start and the six-decision linear PPO benchmark
are separate experiments. The shared-physics learner diagnostic uses Warp
for both runs. Component timings exclude scene setup, compilation and
policy evaluation. The clean ten-stage plant build on this machine took
9.28 s of cumulative Modelica-to-CUDA time (longest stage 4.70 s).
The complete build including NVCC took about 77 s with two build jobs.
The learner's separate 4.73 s build included CUDA assembly.
With cooperative height-field traversal and packed convex faces, the
ten-stage compiler total was 7.68 s. A separate cold build with the
local cache enabled took 61.19 s including NVCC. The next build with
the same inputs took 1.52 s and reused all ten Modelica and all ten CUDA
artifacts. All ten cubins matched the cold build byte for byte.

A three-job rebuild of the revised plant started box–mesh and height-field
compilation first. With empty Modelica and NVCC caches the wall clock
was 90.43 s, including 82.70 s for the box–mesh CUDA stage. Regenerating
all ten modules with only NVCC outputs cached took 9.31 s. A fully
cached rebuild took 1.40 s. The three builds produced byte-identical
cubins. All 43 executable sections and the generated CUDA matched the
timed deployment. Rebuilding in a new directory changed debug records
and internal names. These timings exclude building the learner.

With workspace-backed Modelica functions, the renderer also generated
a second copy of each body inside a disabled preprocessor branch.
Skipping those definitions reduced box–mesh CUDA source from 5.41 MB
to 2.38 MB and terrain source from 3.38 MB to 1.48 MB. All 43 executable
sections matched the timed build. The same three-job procedure took
80.32 s cold, 6.71 s with only CUDA outputs cached and 1.42 s with
both caches populated. The cold build still misses the ten-second
target. Box–mesh alone spent over 73 s in NVCC.

Three alternative NVCC configurations reduced compilation time and
preserved the 20-tick contact and constraint checks. In two passes
over the 4,096-world, 18,432-contact fixture, their median collision
times were about 6%, 16% and 17% higher than the default. Keep the
default optimization level in the timed deployment.

### MicroDuck compilation

The [ten-stage build](../../../infra/benchmarks/microduck/README.md#measure-compilation-of-the-ten-physics-stages)
used three jobs on six logical CPUs of the shared Ryzen 9 5950X, with
box–mesh and height-field queued first. The compiler now shares the two
template references to the same Solve artifacts and defers scalar rows,
plans and variable metadata until a template reads them. The comparison
uses the renderer at `023626ff776b` and the revised renderer in the same
`msl-fast` configuration. The six runs alternated in ABBAAB order.

| Source generation, empty caches | Wall times (s) | Median (s) |
|---|---|---:|
| Original renderer | 7.984, 7.248, 7.707 | 7.707 |
| Revised renderer | 2.871, 2.886, 3.180 | 2.886 |

The 2.67× ratio applies to Modelica-to-CUDA compilation. All ten generated
physics sources and all 18 learner CUDA sources and headers matched byte
for byte. Five learner manifests matched after normalizing the output path.
The contact and constraint checks passed on 20 ticks. The full-chain
comparison still exceeds tolerance in the Newton solve.

With the revised renderer, a cold physics build including NVCC 12.9.86
for `sm_86` took 77.54 s. Box–mesh spent 2.52 s generating CUDA and
75.00 s in the CUDA build. All ten cached binaries matched that build.
With both physics caches warm, rebuilding the Pollen PPO learner from
scratch after restoring physics took 5.871, 5.869 and 6.114 s in total.
These measurements exclude Rust tool builds, loading the environment,
and training.

### Velocity2 training and held-out evaluation

Both arms ran 100 updates of 4,096 worlds × 24 decisions, using the
release task and seed 42. All 19 initial tensors matched, including
network parameters and observations. The two learners generated their
own subsequent trajectories. The native plant ran 9,600 integration
ticks and 2,400 refreshes. It reused exact contact data on 2,399 passes.
Pollen's MJLab task still used Warp for initialization, reset-time model
constants and terrain sensing. Both arms used the per-world reset fix.
This diagnostic used the 128-thread Newton implementation.

| Metric | Rumoca dynamics and PPO | Warp and RSL-RL |
|---|---:|---:|
| Decisions per second | 31,333 | 20,670 |
| Total training time | 313.74 s | 475.59 s |
| Collection, updates 2–100 | 299.61 s | 451.46 s |
| Learner, updates 2–100 | 8.88 s | 18.17 s |
| Last update mean reward | 0.08458 | 0.08665 |
| Terminations across 9,830,400 decisions | 103,428 | 100,107 |
| Five seconds without a reset | 128/128 | 128/128 |
| Five seconds and at least two foot transfers | 45/128 | 28/128 |
| Mean speed along command | 0.00132 m/s | 0.00094 m/s |
| Planar velocity RMSE | 0.28192 m/s | 0.28206 m/s |

Reported warm learner intervals differed by 2.05×, collection by 1.51×
and overall throughput by 1.52× on the shared device. Each final policy
ran in the same held-out Warp simulator on reset seed 43. Mean commanded
speed was 0.305 m/s on moving samples. Neither policy learned to track
that speed within the diagnostic budget. The published teacher had
3,751 updates. Use [the paired command](../../../infra/benchmarks/microduck/README.md#train-the-rough-terrain-teacher-with-rumoca-physics-and-ppo)
to regenerate the training and evaluation comparison.

The frozen release controller gives a positive control. It stayed up
for five seconds on 127/128 initial states in each plant. The median
was 17 support transfers in each. Rumoca and Warp measured respectively
0.1014 m/s and 0.1022 m/s along commands averaging 0.3038 m/s, and
102/128 and 101/128 survived with at least two transfers.

### Velocity2 at the first 250-iteration save

The next paired run used the 64-thread Newton solve, compiled rest-pose
projection, exact-geometry reuse and the original 10,000-iteration
schedule. Iterations 0 through 250 gave 251 updates and 24,674,304
decisions per engine. The native arm ran first. The [paired command](../../../infra/benchmarks/microduck/README.md#train-the-rough-terrain-teacher-with-rumoca-physics-and-ppo)
used `--through 250 --native-first --reuse-contacts --reset-weights`.
All 19 initial tensors matched. The 18 deployment hashes stayed
unchanged. The native plant performed 24,096 integration ticks, 6,024
refreshes, 6,023 exact contact reuses and 5,985 reset-weight batches.

| Metric | Rumoca dynamics and PPO | Warp and RSL-RL |
|---|---:|---:|
| Decisions per second | 40,618 | 21,039 |
| Training time | 607.48 s | 1,172.81 s |
| First update | 3.57 s | 5.49 s |
| Collection, updates 2–251 | 581.28 s | 1,124.90 s |
| Learner, updates 2–251 | 22.48 s | 42.23 s |
| Sampled peak memory, entire GPU | 10,564 MiB | 21,524 MiB |
| Last update mean reward | 0.09951 | 0.10083 |
| Terminations | 117,533 | 115,372 |
| Five seconds and at least two foot transfers | 126/128 | 128/128 |
| Median support transfers | 21 | 20 |
| Mean speed along command | 0.09762 m/s | 0.09315 m/s |
| Planar velocity RMSE | 0.24129 m/s | 0.24388 m/s |

The ratio was 1.93× overall, 1.94× for warm collection and 1.88×
for warm learning. Device samples include other applications. Both
policies showed alternating support in the held-out Warp evaluation,
but both trailed the 0.305 m/s mean command on moving samples. Replaying
the same Rumoca checkpoint with native dynamics gave 127/128 survivors
with at least two transfers, 21 median transfers, 0.09838 m/s along
command and 0.24154 m/s planar RMSE. Initial observations, actions and
commands matched that checkpoint's Warp evaluation.

The separate four-world, 20-tick test of the 64-thread solver preserved
contact identities. Final relative L2 errors were 3.39e-5 in velocity
and 2.82e-3 in sensors. Four repeated Warp comparisons with bit-identical
model arrays, initial state and inputs gave 3.46e-5 to 3.67e-5 in
velocity. These checks leave the strict 1e-6 gate open.

### Velocity2 with revised contact search

On a second 251-update pair, Warp ran first. The revised native
deployment narrowed the support search for convex meshes, processed
four terrain pairs per warp and read polygon entries on demand. Only
the Rust bridge and the box-mesh and height-field CUDA binaries changed
in the 18-file deployment manifest. Both new contact replays reproduced
all 187 contact records and 13,327 Jacobian entries bit for bit with
reference inputs. The solver and its strict rollout criterion are
unchanged.

| Metric | Rumoca dynamics and PPO | Warp and RSL-RL |
|---|---:|---:|
| Decisions per second | 42,913 | 20,856 |
| Training time | 574.99 s | 1,183.10 s |
| Sample interval around the trainer process | 689.83 s | 1,272.61 s |
| First update | 3.88 s | 5.62 s |
| Collection, updates 2–251 | 548.31 s | 1,133.85 s |
| Learner, updates 2–251 | 22.62 s | 43.39 s |
| Sampled peak memory, entire GPU | 21,334 MiB | 20,753 MiB |
| Last update mean reward | 0.10124 | 0.10196 |
| Terminations | 115,373 | 123,368 |
| Five seconds without a reset | 127/128 | 128/128 |
| Five seconds and at least two foot transfers | 126/128 | 127/128 |
| Median support transfers | 21 | 21 |
| Mean speed along command | 0.08770 m/s | 0.10090 m/s |
| Planar velocity RMSE | 0.24177 m/s | 0.23439 m/s |

Replaying the same native-trained checkpoint with Rumoca dynamics gave
128/128 survivors, 126/128 survivors with at least two transfers and
0.08751 m/s along commands averaging 0.305 m/s. Walking speed on the
common Warp test favored a different learner in each trial. The timing
ratios measure throughput. Time to a matching walking score is still
open.

Training throughput was 2.06×, warm collection 2.07× and warm learning
1.92×. The process-level comparison, with prebuilt binaries and including
environment initialization and shutdown, was 1.84×. A single sample
near the start of learning accounted for the high device-memory peak
in the native run. The timing difference between the two trials reflects
a changed deployment, run order, machine load and sampled trajectories.
Repeat with the same deployment in both orders on a quiet GPU before
making a public performance claim.

### Walking at a constant command

The separate `--straight-walk` evaluation changes only the command in the
frozen-policy test. It sets a 0.25 m/s forward speed on the same rough
terrain with neutral secondary commands. All policies see the same
128 held-out initial worlds at seed 43 for up to 250 decisions. Measure
speed and planar velocity error on valid pre-reset samples and report
how many completed the five seconds with at least two support transfers.

| Frozen policy | Evaluation physics | Forward m/s | Planar RMSE m/s | Completed with transfers |
|---|---|---:|---:|---:|
| Rumoca, update 251 | Rumoca | 0.10670 | 0.19498 | 128/128 |
| Rumoca, update 251 | Warp | 0.10633 | 0.19632 | 127/128 |
| Pollen baseline, update 251 | Rumoca | 0.14672 | 0.16502 | 128/128 |
| Pollen baseline, update 251 | Warp | 0.14750 | 0.16398 | 126/128 |
| Pollen release, update 3,751 | Rumoca | 0.12025 | 0.21357 | 127/128 |
| Pollen release, update 3,751 | Warp | 0.12147 | 0.21121 | 128/128 |

For the two 251-update checkpoints from the revised comparison, changing
the evaluation simulator shifted mean speed by less than 0.001 m/s.
The speed gap between policies was roughly 0.04 m/s. These are aggregate
behavior checks. They cannot establish equal per-tick dynamics or
isolate which differences during training caused the gap. The release
policy serves as a control with a different training budget.

### More PPO updates within the reference training time

A separate repeat trained from the same 19 initial tensors on the
same 18 executable files as the revised run. It used `--through 500`
on 4,096 worlds with the original 10,000-update schedule. Rumoca
completed 49,250,304 decisions in 1,166.76 s, or 42,211 decisions/s.
The checkpoint was readable and its ZIP checksums verified within
1,168.77 s. The training clock for 251 reference updates was
1,183.10 s. This test excludes both processes' initialization costs.
The native 251-update report was at 599.52 s, compared with
574.99 s on the earlier run.

After 12,000 decisions per world the Velocity2 curriculum changes
the action penalty, standing probability, center-of-mass variation
and head commands. The first 501-update test restored 12,024 steps.
Its initial commands differed from those of the 251-update reference.
The native results at this later stage were 0.12939 m/s along mixed
commands and 0.14894 m/s on the 0.25 m/s command.

A second evaluation used `--curriculum-step 6024` for both the native
501-update checkpoint and the 251-update reference. The earlier native
checkpoint already started at 6,024. All trajectories use the held-out
Warp evaluator. The speed and planar RMSE columns are in m/s.

| Checkpoint | Mixed speed | Mixed RMSE | Mixed walks | Straight speed | Straight RMSE | Straight walks |
|---|---:|---:|---:|---:|---:|---:|
| Reference, 251 updates | 0.10313 | 0.23513 | 125/128 | 0.14782 | 0.16363 | 127/128 |
| Rumoca repeat, 251 updates | 0.06299 | 0.24896 | 103/128 | 0.09847 | 0.19892 | 123/128 |
| Rumoca repeat, 501 updates | 0.13513 | 0.22456 | 128/128 | 0.14972 | 0.18350 | 127/128 |

More training improved both speed and error for this native run.
The 501-update policy still missed the 0.25 m/s command and had higher
straight-line velocity error than the baseline. A comparison over a
single seed and sparse checkpoint times cannot establish a general
time to convergence.

## AgiBot SONIC 089 PPO

The [deterministic check](../robot-rl.md#verify-a-large-policy-batch-in-smaller-physics-groups)
uses the velocity task with 24 decisions per update and four 5 ms
physics ticks per decision. Rumoca integrated each batch at full width
for two consecutive updates on the RTX 3090. The saved physics states,
stage outputs, solver diagnostics, actions, rewards, termination flags,
PPO loss metrics, weights, normalizers and Adam state matched exactly.

| Worlds | Worlds per Warp physics graph | World ticks | Worlds with Newton limit flags after updates 1 and 2 |
|---:|---:|---:|---:|
| 1 | 1 | 192 | 0, 0 |
| 32 | 32 and 8 | 6,144 | 0, 0 |
| 512 | 512 and 256 | 98,304 | 15, 22 |
| 8,192 | 256 | 1,572,864 | 238, 302 |

At 32 and 512 worlds, grouped and ungrouped Warp produced identical
bytes in all 175 common files. The 8,192-world deterministic Warp graph
exceeded the reduction workspace limit. Its grouped check used 32 local
contact pools and one full-width learner. All runs had zero terminations.
These checks cover the sampled states and exclude performance and
long-horizon learning claims.

Separate [Nsight traces](../robot-rl.md#check-the-generated-cuda-deployment)
used full-width Warp defaults and Rumoca FP32 atomics. Rumoca now limits
worker counts by the live row budget as well as the captured capacity.
At one world this changed the initial and incremental Hessian grids
from 112 and 56 blocks to 75 and 38, and the transpose from 448 to
288 threads. All 16 tracked stages matched grid dimensions, block
dimensions and dynamic shared memory at both widths. The serial
ordering checks passed on all 192 ticks per run.

| Worlds | Newton iterations, Rumoca / Warp | Ticks with different counts | First difference | Physics kernels, Rumoca / Warp |
|---:|---:|---:|---:|---:|
| 1 | 1,004 / 1,003 | 1 | 56 | 30,316 / 29,359 |
| 8,192 | 1,909 / 1,910 | 5 | 36 | 45,701 / 41,150 |

The full graphs differ. Rumoca issued 15 device copies per physics
tick and Warp issued one. At 8,192 worlds two 128 MiB copies accounted
for 160 ms of the 217 ms of summed native copy time. The convex pair
contact kernel accounted for 28.1% of the summed native physics kernel
time, followed by connect constraints at 9.9% and the cooperative
Newton solve at 9.4%. Overlapping kernels and copies make these sums
unsuitable for estimating end-to-end gains. Compare repeated default-mode
trajectories before timing changes. Keep the earlier
[throughput study](../robot-comparisons.md#paired-review-results-on-the-rtx-3090)
separate from these untimed checks.

## ∇PO

The paired MicroDuck study ran 600 updates at 512 worlds and eight
decisions per update. Rumoca measured 220,416 decisions/s and
NablaEngine 195,193 (1.13×). Both failed all eight disturbed starts.
The following development trials show how much single-run timing varies.
An earlier schedule reached 122,545 against 219,616 (0.56×).
Cooperative assembly, a register-based solve and tiled work
improved Rumoca from 83,108 through 99,994 decisions/s. The Rumoca
compiler took 1.40 s, with an additional 6.59 s for host code and
28.97 s for CUDA compilation. All seven saved Rumoca policies and
evaluation trajectories matched the earlier run byte for byte.
Neither final policy walked successfully on any of the eight disturbed
resets. At the training speed of 0.25 m/s both fell within 37 decisions.

An additional paired pilot using a fused deployment, factor reuse,
ordered gradient assembly and small inlined copies reached 261,333
decisions/s in 9.404 s, against 214,906 in 11.436 s (1.22×). Both
arms used the same 8,500 initial actor words. The seven native policy
checkpoints matched the earlier deployment. Neither survived the 13
tests. A repeat through the study command reached 220,416 decisions/s
against 195,193 (1.13×). Both policies failed on all eight perturbed
resets. Keep this separate from a demonstrated walking policy.

A second diagnostic used 128 worlds and 32 decisions at the same
4,096 transitions per update. Both policies stayed upright on the nominal
command for 250 decisions. Neither alternated foot support. Forward
displacement was −3.0 cm for Rumoca and −2.2 cm for NablaEngine.
Report this separately from the shorter training horizon.

A further 32-decision diagnostic used noise 0.05, target RMS 0.03 and
action bound 1.6 on both sides. The nominal runs lasted all 250 decisions
and traveled 1.15 cm and 1.38 cm, respectively. Neither switched single
support. Six of 13 Rumoca episodes and five of 13 external episodes
completed. This changes several settings together and cannot identify
the contribution of each.

The [warm start experiment](../../../infra/benchmarks/microduck/nablapo/README.md)
initialized both actors from the release walker using 10,240 demonstration
states. The initial policy traveled 0.395 m in five seconds with 18
support switches. At update eight, Rumoca traveled 0.549 m with 22
switches and NablaEngine traveled 0.617 m with 25. By update 25 the
policies fell after 36 and 35 decisions respectively. At update 600
neither alternated support on the nominal command. This is a quality
diagnostic only. Closed-loop first-update action error reached 4.33e-5
against a 1e-6 limit, so exclude this pair from speed results.

Repeating the transfer for training seeds 0, 1 and 2 gave mean nominal
displacements of 0.574 m and 0.599 m at update eight. Both completed
24/24 perturbed episodes with at least two support changes at update
eight and 0/24 at update 25. A second initialization from the 251-update
Rumoca PPO policy yielded 0/24 at both checkpoints on both engines.
In a separate CPU test on the flat BAM dynamics, that PPO actor traveled
0.008 m with zero support changes even before distillation. The Pollen
baseline PPO actor from the same comparison traveled 0.435 m with 41
changes. Distillation gave 0.008 m and 0.376 m with 0 and 35 changes,
respectively. Check the teacher directly before attributing a failed
transfer to the smaller actor.

A separate CPU replay held the policies fixed and drew 64 joint
perturbations of horizontal velocity and body angular rate at seed
201943. Each of the three training seeds saw the same 64 starts.
For the release initialization both engines retained balance on all 192
trials at update eight. Rumoca walked with two or more support changes
in 189/192 and NablaEngine in 192/192, at 0.117 and 0.121 m/s mean
forward speed. Both fell on every trial at update 25. Speeds use zero
for the remainder of an episode after a fall.

The separate flat-task reward can rank a stationary policy above a
walker. Before ∇PO, the distilled 251-update Rumoca teacher had no
support transfers on the median trial. It earned 25.30 on average,
against 24.84 for the distilled release walker. The latter gained 1.24
points for planar speed but lost 1.40 on yaw tracking and another
0.30 on angular motion and action changes. The two policies earned
nearly identical upright scores. This accounting explains the ranking.
It does not by itself explain the later falls. Keep the benchmark
reward unchanged and report walking outcomes alongside it.

On the CPU, changing only the target RMS action step from 0.03 to
0.01 delayed the loss of gait. The smaller step completed five seconds
with alternating support on 32/32 withheld perturbations at update 8,
24/32 at update 25 and 0/32 at update 50. The original setting
completed 0/32 at update 25. Perturbations used seed 20261230 and
varied horizontal speed by up to 0.03 m/s and roll and pitch rates by
up to 0.25 rad/s. No change to the paired GPU settings follows from
this diagnostic.

For A3 Ultra the 2,560-world seed-zero diagnostic ran 600 updates of
64 decisions per world on the retargeted 2 kg level-ground clip. Rumoca
measured 208,393 decisions/s in 471.7 s and NablaEngine 102,934 in 955.0 s
(2.02×). The common evaluator recorded 107/256 and 42/256 complete
pickups and carries, respectively. Neither reached 90% success. Both
had zero full-clip successes at the earlier 100-update checkpoints.

The G1 reference run at 2,560 worlds ran out of device memory while the
display workload was active. At 2,048 worlds the paired seed-zero run
completed 78,643,200 decisions on each engine. Rumoca recorded 182,051
decisions/s in 432.0 s and NablaEngine 96,055 in 818.7 s (1.90×).
The first saved checkpoint above 90% was update 400 for both engines,
after 288.3 s and 548.6 s respectively. Final full-clip success was
256/256 and 255/256, with tracking returns of 0.951 and 0.961.

- [x] Run one 600-update paired diagnostic per robot and inspect the
  policies. Keep the reset and optimizer budgets unchanged across engines.
- [x] Profile the G1 update on the RTX 3090. In four complete updates
  captured with Nsight Systems, actor fitting used 30.0% of kernel time,
  forward physics and recording 23.1%, and reverse physics 12.5%.
- [ ] Validate any alternative schedules at the same world count and
  initial conditions. Record changes in floating-point reduction order.
- [ ] Repeat the selected configurations on a quiet machine, including
  multiple seeds for the carry experiments. Record every failed run.

A fast update with a falling policy is a throughput result only. Keep
speed ratios per task. The carry tasks end with the box still held.

## Carry scheduling checks

The following short probes use the complete 600-update replay allocation
and 16,384-sample fitting batch. The first of nine updates is excluded.
The schedule records input slicing, product caching and 32 task worlds
per block. At 5,120 worlds, replay occupies 3.35 GiB of mapped host
memory. The other probes use device replay. These measurements change
the training batch and have no paired reference or final policy score.

| Robot | Worlds | Calibration decisions/s | Repeat decisions/s | GPU MiB per process |
|---|---:|---:|---:|---:|
| G1 | 2,048 | 187,643 | 186,812 | 10,100 |
| G1 | 2,560 | 211,687 | 211,624 | 12,314 |
| G1 | 4,096 | 244,019 | 242,221 | 18,930 |
| G1 | 5,120 | 262,826 | 267,241 | 19,912 |
| A3 Ultra | 2,560 | 207,114 | 212,234 | 12,314 |
| A3 Ultra | 4,096 | 238,380 | 240,576 | 18,930 |
| A3 Ultra | 5,120 | 258,114 | 262,116 | 19,914 |

With a 22,000 MiB GPU budget, 1,250 MiB reserve and 4,096 MiB host
budget, the scheduler selected 5,120 worlds on both robots. The first
G1 repeat at that size reached 264,550 decisions/s with a different
input width (106 versus 54). Validation rejected the mismatch. The
table includes the next probe with the original schedule. Replayed
metrics matched at all nine updates. Mean absolute percentage errors
on repeated times were 0.72% and 1.65% for G1 and A3. These errors
measure repeatability at previously timed schedules. Unseen schedules
and other devices remain untested here.

Applying the frozen plans for 17 updates yielded 258,079 decisions/s
for G1 and 258,042 for A3 including the first update. This confirms
the selected schedules launch and reproduce the first nine metrics.
Keep these numbers separate from the 600-update comparisons.
