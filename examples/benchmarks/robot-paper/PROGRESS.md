# Robot training checks

These are development checks on a shared RTX 3090. Reserve publication
claims for repeated [paired runs](STUDY.md) on an idle GPU. Report aggregate
control decisions per second including policy updates, first-update latency,
peak device memory, and the elapsed time to the same held-out score. Each
comparison must identify the hardware, task, policy, solver, precision,
number of worlds, seed, number of updates, and evaluation protocol.

| Task | Reference | Check before claiming a faster trained policy |
|---|---|---|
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
The learner's 4.73 s of Modelica compilation was measured separately.
With cooperative height-field traversal and packed convex faces, the
ten-stage compiler total was 7.68 s. A separate cold build with the
local cache enabled took 61.19 s including NVCC. The next build with
the same inputs took 1.52 s and reused all ten Modelica and all ten CUDA
artifacts. All ten cubins matched the cold build byte for byte.

### Velocity2 training and held-out evaluation

Both arms ran 100 updates of 4,096 worlds × 24 decisions, using the
release task and seed 42. All 19 initial tensors matched, including
network parameters and observations. The two learners generated their
own subsequent trajectories. The native plant ran 9,600 integration
ticks and 2,400 refreshes. It reused exact contact data on 2,399 passes.
Pollen's MJLab task still used Warp for initialization, reset-time model
constants and terrain sensing. Both arms used the per-world reset fix.
This diagnostic used the 128-thread Newton implementation. Repeat
the measurements for the new 64-thread version.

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
- [ ] Profile slow stages and test equivalent schedules against the same
  initial conditions. Record any change in floating-point reduction order.
- [ ] Repeat the selected configurations on a quiet machine, including
  multiple seeds for the carry experiments. Record every failed run.

A fast update with a falling policy is a throughput result only. Keep
speed ratios per task. The carry tasks end with the box still held.
