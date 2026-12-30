# Robot training and physics comparisons

Run `cargo xtask verify robot-study --plan` for current coverage. The
[acquisition protocol](robot-training/STUDY.md) describes the paired runs,
the independent evaluation and the evidence returned by the
[RTX 5090 runner](robot-training/RTX-5090.md).

Track MuJoCo Warp and NablaEngine separately. Use the same GPU, task, world
count, time step, solver settings, precision and update schedule within a
row. For rates divide Rumoca by the reference. For times divide reference
latency by Rumoca latency. A value above 1 means higher throughput.
Leave the ratio blank until both sides have run the same workload.

The [paired training protocol](paired-training.md) describes the
multi-seed study, including how to reproduce its timings and compare
live numerical errors with repeat runs.

## Paired review results on the RTX 3090

The [training benchmark and measurements](robot-training/README.md) include two
engine orders per seed and eight seeds per training task. These short
runs on a shared desktop measure throughput. An independent rerun and
a time-to-quality comparison are still needed. The older pilots below
remain available for comparison with earlier builds.

| Training task | Worlds | Reference transitions/s | Rumoca transitions/s | Rumoca / reference |
|---|---:|---:|---:|---:|
| [AgiBot SONIC](robot-training/data/agibot-rates.tsv), MJLab with Warp 4.1 and RSL-RL | 1 | 74.14 | 292.00 | 3.938× |
| AgiBot SONIC, same stack | 8,192 | 73,380 | 81,125 | 1.106× |
| [MicroDuck](robot-training/data/microduck-rates.tsv), shared learner with Warp 4.1 | 1 | 397.54 | 602.63 | 1.516× |
| MicroDuck, same learner | 8,192 | 168,893 | 283,911 | 1.681× |

These results use Warp's default reductions and Rumoca's nondeterministic
mode. The live trajectories differ. Consult the reward and solver checks
in the paper before interpreting the ratios.

The cooperative G1 deployment compares **forward physics only** with
NablaEngine on four 5 ms ticks. Using the same frozen binary for each
corpus, the measured speed ratios were as follows.

| Worlds | Free | S0 | S1 | S2 | S3 |
|---|---:|---:|---:|---:|---:|
| [1](robot-training/data/g1-development-1.tsv) | 1.407× | 1.216× | 1.069× | [1.045×](robot-training/data/g1-validation-1.tsv) | 1.078× |
| [4,096](robot-training/data/g1-development-4096.tsv) | 1.290× | 1.127× | 1.125× | [1.134×](robot-training/data/g1-validation-4096.tsv) | 1.139× |

The free column uses the S0/S1 sessions. Repeating the control with
S2/S3 produced 1.432× and 1.291× respectively. We checked every
per-tick state before and after timing. The older scalar G1 measurements
below used a different work distribution.

## Matched PPO pilot on a GeForce RTX 3090

On December 26, 2026 we ran each arm in a fresh process with the same
GPU, first with Warp first and then with Rumoca first. These are short
throughput measurements on a shared desktop (driver 595.71.05). A world
is one independent environment. Each transition holds one action over four
5 ms physics steps. Rates count completed environment transitions per
wall-clock second, summed over worlds. Both timers include host submission,
rollout, returns, PPO and waiting for the GPU. Compilation, graph capture,
warmup, initial state restore and validation are outside both timers.

| Task | Worlds | Warp first, Warp / Rumoca steps/s | Rumoca first, Warp / Rumoca steps/s | Rumoca speedup by order | Geometric mean |
|---|---:|---:|---:|---:|---:|
| [AgiBot SONIC 089](robot-rl.md#rtx-3090-result-at-8192-worlds) | 1 | 59.39 / 301.86 | 61.45 / 305.12 | 5.083×, 4.965× | 5.024× |
| AgiBot SONIC 089 | 8,192 | 77,996 / 86,125 | 78,170 / 85,859 | 1.104×, 1.098× | 1.101× |
| [MicroDuck flat walking](microduck_training/README.md#compare-one-hosted-walking-ppo-update) | 1 | 400.13 / 637.41 | 400.37 / 561.51 | 1.593×, 1.402× | 1.495× |
| MicroDuck flat walking | 8,192 | 191,842 / 308,119 | 186,367 / 308,199 | 1.606×, 1.654× | 1.630× |

The [five durations per arm and order](results/rtx3090-20261226-matched-ppo.tsv)
include deterministic controls. For each order divide the default Warp
median duration by the nondeterministic Rumoca median duration. The last
column weights the two orders equally in log space. Samples within a
process reuse a seed and starting state. The two orders are descriptive
replications and cannot provide a useful confidence interval. Heavy CPU
use can alter submission latency, especially at one world. The first
one-world AgiBot block had a larger run between its arms. Repeat all
measurements on an idle host before publication. No row estimates time to
learn, peak deployment capacity or a speedup across different robots.

* **AgiBot** uses a custom SONIC 089 walking task, the MJLab Warp 4.1
  compatibility configuration, RSL-RL 5.5.2 and seed 42. Each sample
  includes two successive 24-decision updates with five epochs and four
  minibatches each (40 optimizer steps). Both start with allocated,
  zero-initialized Adam state. On the same recorded observations both
  learner updates match bitwise at 8,192 worlds. The live 8,192-world
  rollouts use different floating-point reduction orders and have no
  bitwise equivalence claim. Some worlds hit the solver iteration limit.
  The last fully checked deterministic physics rollout used 256 worlds.
  Warp's deterministic workspace exceeded its signed indexing limit at
  8,192. Deterministic Rumoca achieved 62,647 and 62,311 steps/s there,
  slower than default Warp.
* **MicroDuck** uses the same 15 BAM actuator models and the same linear
  Gaussian policy and PPO kernels on both engines. Each sample includes
  six decisions, five intermediate force refreshes and five full-batch
  epochs. Both submit 25 graphs at one world and 60 at 8,192. This
  measures the impact of changing the simulator inside a shared learner.
  The released Pollen network and learning schedule are a separate test.
  The ordered pair checks final state and PPO bitwise. The throughput
  modes check for finite, uninterrupted execution. A seed-17 restart
  changed some settled states at 8,192 worlds. We excluded that block,
  restored the same position, velocity, warm start and BAM history
  after settling, then repeated both widths in reverse order. The new
  deterministic Warp recordings match the original 133 files byte for
  byte outside timing. Input hashes must agree across orders.

### Live PPO and repeatability checks

We ran separate numerical diagnostics on the RTX 3090 at both reported
widths. The [live comparisons](results/rtx3090-20261226-live-ppo.tsv)
include both cross-engine pairs and two runs of the same engine from the
same seed. The repeated runs provide a scale for the observed differences.
One seed and two repetitions cannot establish a statistical equivalence
margin or equal learning performance.

At 8,192 worlds the reward differences were as follows. Each AgiBot row
covers 196,608 decisions and each MicroDuck row covers 49,152. No arm
reported a termination during these windows.

| Task and update | RMS difference, pair 1 / pair 2 | RMS difference, Warp repeat | RMS difference, Rumoca repeat | Largest absolute cross-engine difference |
|---|---:|---:|---:|---:|
| AgiBot 1 | 0.001448 / 0.001284 | 0.001493 | 0.001388 | 0.264855 |
| AgiBot 2 | 0.004119 / 0.004110 | 0.004153 | 0.004294 | 0.257787 |
| MicroDuck 1 | 0.00001253 / 0.00001123 | 0.00001228 | 0 | 0.001159 |

For AgiBot, pair 1 uses the saved Rumoca artifacts from the Warp-first
timing and pair 2 uses those from the reverse timing. The untimed replays
checked all 191 local cubin and trace files against each measured build.
The policy signal compiler can change constant addresses between builds,
so the replays reused those two signal binaries and their port layout.
Each reference live capture ran separately. The reducer checked equal
initial network parameters, actions and observations, Gaussian draws
and minibatch permutations. The RMS differences in the updated actor
after update two were 0.0000791 and 0.0000802 across engines and 0.0000815
between Warp runs. Rumoca's deterministic captures repeated bit for bit
at both widths. Default Warp and the faster Rumoca mode both varied at
8,192 worlds. Their respective solver reductions need not sum in the same order.

For MicroDuck, the [repeated paired timings](results/rtx3090-20261226-repeat-duck.tsv)
gave 1.499× at one world and 1.665× at 8,192. Both arms recorded their
last synchronized sample outside the timer. The input receipts cover the
grounded state, reset flags, motor parameters, supply, history, weights,
noise and epoch count. The reducer rejects differences before the first
physics tick. It checks all 14 unused action heads for zero and excludes
them from action and parameter errors. At 8,192 worlds the final velocity
RMS differences were 0.000936 and 0.000866, versus 0.001001 between
Warp runs. The largest difference in pair 2 and in the Warp repeat was
0.125082 at world 1,741, component 20 in both cases. Rumoca's two
recordings agreed exactly, including both Adam moments. This observation
does not guarantee determinism for arbitrary inputs.

All TSV indices are zero based. The peak index is the first maximum of
the absolute difference in the flattened field, in step, world, component
order for time series. A zero maximum uses index zero. The p99 column
uses the nearest rank. For the same checks on new runs, use the
following commands in the CUDA development shell.

```bash
# Collect the default Warp sampling witness separately for each width.
# For each native command add the following options to its original inputs.
agibot_capture=(--mjlab-samples 1 --mjlab-updates 2 --mjlab-live-worlds "$n"
  --mjlab-check-sampling "$warp_capture" --compare-nondeterministic
  --mjlab-record-live "$agi_capture" --mjlab-measured-build "$timed_build")
duck_capture=(--default-warp-control --compare-nondeterministic
  --walking-record-live "$duck_pair")
cargo xtask verify training-drift "$warp_capture" "$agi_capture/nondeterministic" --by-step
cargo xtask verify training-drift "$duck_pair/warp" "$duck_pair/rumoca" --microduck --by-step
```

For a within-engine comparison, pass two captures of the same engine
and reduction mode as the two directories. Keep the original model and
external solver, policy and CUDA libraries fixed. The AgiBot file check
covers artifacts inside the measured build directory only.

### Reproduce and check the pilot

Use `nix develop .#ci-template-cuda` and the linked task instructions.
Run one GPU job at a time. Keep each process's stdout and stderr in one
log. For AgiBot use `--preallocate-adam` in both MJLab runs, the same
recorded inputs in both native runs and `--compare-nondeterministic`.
Record real process start and end times to verify AgiBot acquisition
order. For MicroDuck use `--walking-worlds "$n" --timing-samples 5
--default-warp-control --compare-nondeterministic` and add
`--reuse-physics-graphs` at 8,192. Use a fresh capture directory for
each block and add `--walking-native-first "$first_capture"` to the
second command. Run each pair at both widths.

```bash
cargo xtask verify training-samples "$native_after" --worlds "$n" --matched \
  --mjlab "$mjlab_before" --reverse-log "$native_before" --reverse-mjlab "$mjlab_after"
cargo xtask verify training-samples "$duck_warp_first" --worlds "$n" --matched \
  --reverse-log "$duck_native_first"
```

Before publication, freeze the commits, inputs, hardware configuration,
accuracy criteria and exclusions. Randomly balance the order across
independent seed blocks, record clocks, power and memory on the same
schedule, and report all failures. Use a paired analysis of log duration
ratios with independent blocks as the resampling unit. Report separate
cold compile, steady-state throughput, and time to a shared evaluation
score. Check trajectories and optimizer state on the actual timed widths.

## Earlier pilot with unequal setup costs

The earlier December 26, 2026 PPO results count aggregate environment transitions
per wall-clock second. One transition holds one action across four 5 ms
steps. The timer includes submission, rollout, returns, the learner and
completion on the GPU. Compilation, graph capture, initial state restore,
warmup and validation run outside the timer. The two PPO tasks have
different learners and horizons. Compare rates only within a row.

| Task | Worlds | Reference | Reference steps/s | Rumoca steps/s | Ratio |
|---|---:|---|---:|---:|---:|
| [AgiBot SONIC 089](robot-rl.md#rtx-3090-result-at-8192-worlds), PPO | 1 | MJLab, default Warp 4.1 | 47.18 | 284.44 | 6.029× |
| AgiBot SONIC 089, PPO | 8,192 | MJLab, default Warp 4.1 | 73,064 | 83,262 | 1.140× |
| [MicroDuck flat walking](microduck_training/README.md#compare-one-hosted-walking-ppo-update), hosted PPO | 1 | Default Warp 4.1 | 392.66 | 519.31 | 1.323× |
| MicroDuck flat walking, hosted PPO | 8,192 | Default Warp 4.1 | 179,890 | 310,955 | 1.729× |
| G1 LAFAN1 tracking, first-order | 512 | NablaMimic, NablaEngine | 61,350 | pending | — |
| G1 LAFAN1 tracking, first-order | 2,048 | NablaMimic, NablaEngine | 184,303 | pending | — |

Each PPO cell divides transitions by the median of five warmed durations.
The [elapsed times](results/rtx3090-20261226-ppo.tsv) include acquisition
order, both Rumoca modes and a separate deterministic Warp control where
it fit. The table uses nondeterministic Rumoca and default Warp throughout.
These are timing comparisons. Reduction orders and live states can differ.

* AgiBot uses a custom SONIC 089 task, the MJLab Warp 4.1 compatibility
  configuration, RSL-RL 5.5.2 and seed 42. Each sample runs two consecutive
  24-decision updates, including 40 PPO minibatches. Both use the same
  initial policy, task signals and sampling schedule. Native Adam state
  is preallocated. The reference initializes it on first use. Learner
  checks on recorded observations pass at 8,192. Live trajectory parity at
  that width remains open. The checked MJLab process inspects capacity
  and solver flags on the final step after timing. An earlier process
  without that check measured 42.77 and 69,928 steps/s respectively.
  Those samples are retained separately. The native measurements are
  the same for both comparisons.
* MicroDuck uses the same 15 actuators, BAM servo kernels, linear policy,
  grounded start and seed 17 on both sides. Each sample runs six decisions,
  five intermediate force refreshes and five full-batch PPO epochs.
  Only the ordered comparison checks the final state and learner bitwise.
  The default-mode runs check for finite, uninterrupted execution.
  At one world both submit 25 graphs. At 8,192 the memory-saving reference
  uses 60 and native uses 25. This measures the deployed implementations,
  including their submission costs. It cannot isolate physics kernel speed.
  The released Pollen learner has a different workload.

To reproduce the PPO rows, follow the linked task instructions and keep
stdout and stderr together for each run. For MicroDuck add
`--walking-worlds "$n" --timing-samples 5 --default-warp-control
--compare-nondeterministic` and add `--reuse-physics-graphs` at 8,192.
Use the same width for all logs in each invocation.

```bash
cargo xtask verify training-samples "$native_log" --worlds "$n" --mjlab "$mjlab_log"
cargo xtask verify training-samples "$combined_duck_log" --worlds "$n"
```

### G1 tracking reference only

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

### Upstream forward and reverse baselines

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

The paper's procedure uses MuJoCo and MuJoCo Warp 3.17.0 with warp-lang
1.18.0, 94,687 contacts across the batch and 128 rows per world. Both
corpora had 4,096 finite final velocities and zero reported capacity
overflows. Solver and line-search iteration limits occurred. Five rounds
were retained after JIT compilation. These are descriptive upstream
timings. The stricter replay below found different physical outcomes,
so the table cannot establish comparative speed at a fixed accuracy.

### Matched G1 forward pilot

On the same RTX 3090, the initial Rumoca scalar CUDA deployment takes
substantially longer than NablaEngine's split forward kernels. The
[retained times](results/rtx3090-20261226-paired-g1.tsv) measure one
20 ms held action from identical resident states, four 5 ms steps, up to
ten Newton iterations per step, and a final synchronization per batch of
calls. The rates below count world control steps per second. They exclude
gradient evaluation, rewards, policy evaluation and training updates.

| Worlds | Input | Nabla first, Nabla / Rumoca | Rumoca first, Nabla / Rumoca | Geometric mean, Rumoca / Nabla |
|---:|---|---:|---:|---:|
| 1 | free | 2,944 / 70.68 | 3,651 / 71.07 | 0.021616× |
| 1 | mf_s0 | 2,527 / 34.55 | 2,732 / 34.85 | 0.013208× |
| 1 | mf_s1 | 1,605 / 14.73 | 1,770 / 14.56 | 0.008689× |
| 4,096 | free | 2,326,255 / 138,155 | 2,291,676 / 138,764 | 0.059968× |
| 4,096 | mf_s0 | 1,275,541 / 3,189 | 1,251,233 / 3,359 | 0.002591× |
| 4,096 | mf_s1 | 1,229,357 / 3,208 | 1,241,844 / 3,117 | 0.002560× |

The same binary pair ran on the reserved corpora after validation on
the two development inputs. Neither binary was changed in response to
these results. All intermediate and final trajectory words also agreed
on these inputs. Nabla reported 10 and 25 unconverged ticks respectively
out of 16,384 in each reserved batch, and no singular steps.

| Worlds | Reserved input | Nabla first, Nabla / Rumoca | Rumoca first, Nabla / Rumoca | Geometric mean, Rumoca / Nabla |
|---:|---|---:|---:|---:|
| 1 | mf_s2 | 1,675 / 13.34 | 1,691 / 13.58 | 0.007997× |
| 1 | mf_s3 | 2,286 / 23.76 | 2,139 / 22.26 | 0.010402× |
| 4,096 | mf_s2 | 1,238,101 / 3,256 | 1,218,850 / 3,171 | 0.002616× |
| 4,096 | mf_s3 | 1,241,736 / 3,327 | 1,177,961 / 3,238 | 0.002714× |

Both arms use independent processes, their native host submission APIs
and the paper kit's wall timer protocol. Warm up for at least one second
and five calls. Choose the number of calls per round from the warmup,
targeting 250 ms with a range of 1 to 200. Discard the first round and
retain the next five. The slowest arm often takes over a second for
one call. Count calls when converting each round to seconds per interval.
For each process use the median of its five retained rounds. Both orders
have equal weight in log space. The host was busy, and the one-world
submission times are especially sensitive to load.

The [timed entry](unitree_g1/G1Control.mo) writes final position, velocity,
warm acceleration, iteration count, contact count, constraint count and
a separate status word. Nabla's CUDA kernel also writes these fields.
JAX exposes the three state arrays through `step`. The external adapter
checks the other fields through its untimed `forward` call. Rumoca's
untimed [trace](unitree_g1/G1ConstrainedInterval.mo) provides a separate
four-step replay. The second block starts Rumoca on the first block's
inputs. Its comparison uses the second, freshly measured Nabla results.
The reducer checks process order, GPU and binary identity, reference and
input checksums, support status, and every word of the trace and final
state against that block's reference.

The two development corpora and the free-flight control matched bit for bit,
including all solver counts, on both widths in both orders. On the
4,096-world development batch, separate stage checks matched 49,152
single-step inputs, 223,141 contacts, 7,932,285 active Jacobian entries,
858,981 active rows and both initial Newton updates. A discrepancy in
the second update was confined to reuse of a Cholesky factor. The
reference traverses eight-column blocks in reverse order and the columns
within each block in ascending order. Matching this reduction order
removed the observed drift. This agreement is specific to the measured
binary32 dynamics, inputs, device and toolchain.

The original trace build used 9.204 seconds to emit CUDA and 128.325 seconds
through cubin generation. The final-output build took 12.962 and 126.229
seconds respectively. These are single build measurements on a loaded
host, excluded from forward timing. Each launch maps one robot to one
thread. The final-state kernel reports 255 registers and 94,832 local
bytes per thread. It does not yet distribute a robot's work across lanes.

### G1 forward development measurements

After the original word-for-word match, we changed publication of stable
array results in the CUDA renderer, skipped inactive contact blocks in
Modelica and replaced the inline assembly copy loop with aligned CUDA
copies. We then built both trace and final-state kernels again. We ran
the [same two acquisition orders](results/rtx3090-20261226-revised-g1.tsv)
on development inputs. The trace and final-state checks again matched
bit for bit. These measurements inform development and will need an
independent test on unseen inputs before publication.

| Worlds | Input | Nabla first, Nabla / Rumoca | Rumoca first, Nabla / Rumoca | Geometric mean, Rumoca / Nabla |
|---:|---|---:|---:|---:|
| 1 | free | 3,244 / 70.83 | 3,617 / 71.46 | 0.020769× |
| 1 | mf_s0 | 2,625 / 35.46 | 2,715 / 35.05 | 0.013206× |
| 1 | mf_s1 | 1,665 / 15.34 | 1,743 / 15.04 | 0.008915× |
| 4,096 | free | 2,354,611 / 139,191 | 2,335,339 / 140,352 | 0.059605× |
| 4,096 | mf_s0 | 1,262,700 / 10,086 | 1,269,436 / 10,078 | 0.007964× |
| 4,096 | mf_s1 | 1,252,116 / 9,491 | 1,265,622 / 9,527 | 0.007554× |

The revised control kernel still used 255 registers and 89,552 local
bytes per thread. One separate Nsight Compute run at 4,096 worlds
attributed 29,184 of 100,794 program-counter samples to the array copy
helper. The long scoreboard category accounted for 73,333 samples across
the whole kernel. The categories can overlap, and these counts do not
measure elapsed time. The rates exclude profiling and diagnostic replay.
The trace and control builds used
16.001 and 17.595 seconds to emit CUDA, respectively, and 126.932 and
159.374 seconds through cubin generation on the loaded host.

### G1 Cholesky traversal and Newton residual reuse

We changed the Modelica factorization to visit each row in order,
computed the odd and even partial sums of each dot product in one
loop and reused Newton costs and gradients. Each partial sum keeps
its original contribution order. The same two development
corpora passed the checks on each tick and the final state in both
orders. The [120 retained rounds](results/rtx3090-20261226-cholesky-g1.tsv)
use the preceding timing protocol. Rates count complete 20 ms forward
intervals per second.

| Worlds | Input | Nabla first, Nabla / Rumoca | Rumoca first, Nabla / Rumoca | Geometric mean, Rumoca / Nabla |
|---:|---|---:|---:|---:|
| 1 | free | 3,778 / 97.33 | 3,897 / 96.93 | 0.025314× |
| 1 | mf_s0 | 2,715 / 48.03 | 2,751 / 48.49 | 0.017660× |
| 1 | mf_s1 | 1,774 / 19.44 | 1,769 / 19.30 | 0.010935× |
| 4,096 | free | 2,376,409 / 164,744 | 2,363,507 / 163,167 | 0.069180× |
| 4,096 | mf_s0 | 1,267,980 / 10,364 | 1,262,832 / 10,446 | 0.008222× |
| 4,096 | mf_s1 | 1,253,427 / 9,957 | 1,248,272 / 9,845 | 0.007915× |

The control kernel used 255 registers and 90,080 local bytes per
thread. The trace build took 12.626 seconds through CUDA generation
and 115.208 seconds through the cubin. The control build took 21.854
and 144.087 seconds respectively. These single observations include
host load. Neither build met the ten-second target. We did not
re-evaluate the reserved corpora during this iteration.

### G1 forward replay

Use the [RumPakStd G1 plant](../../modelica/packs/RumPakStd/Entities/UnitreeG1/README.md)
and [Modelica interval](unitree_g1/G1ConstrainedInterval.mo). Supply all
three engines with identical FP32 positions, velocities, warm accelerations,
held targets, friction and torso centre-of-mass offsets. Each interval
consists of four 5 ms steps. The Rust checker verifies the input bytes,
recording hashes and GPU identity. It checks each world at every step
against fixed absolute thresholds of 1e-5 for position, 1e-4 for velocity
and 1e-3 for warm acceleration. Contact, constraint-row and joint-limit
counts must agree. It also reports iteration counts. When both references
are requested, they must agree with each other and with their own diagnostic
replays before a ratio is printed. A comparison with Warp also requires
the same multiset of MJB contact pair IDs in each world at every step.
The order of the contacts is free. The count for each pair matters,
since both endpoints of a capsule can be supported simultaneously.

On December 26 the 4,096-world reference captures exposed a material
difference on the **first step**. After the same input, contact counts
differed in three `mf_s0` worlds and one `mf_s1` world. The table compares
maximum absolute component differences in velocity at the fourth step.
The reference timer measures the upstream forward call. The Rumoca
diagnostic records intermediate states and runs outside any training timer.

| Corpus | Nabla vs Warp | Warp timed vs its diagnostic replay | Rumoca vs Nabla | Rumoca vs Warp |
|---|---:|---:|---:|---:|
| Free flight | 1.85e-6 | 8.05e-7 | 1.15e-6 | 1.84e-6 |
| mf_s0 | 0.454 | 0.000208 | 0.000982 | 0.454 |
| mf_s1 | 0.157 | 0.0147 | 0.0256 | 0.157 |

The table records the first constrained root-frame implementation. The
Nabla forward and taped final states agreed bitwise. Its two contact
corpora reported 18 and 25 unconverged steps out of 16,384 each and
zero and five singular steps respectively. Even in free flight, warm
acceleration can exceed the pairwise tolerance. Retain the failures
and report no three-engine G1 speed ratio. Differences include solver
stopping criteria and line search. A single engine's nondeterministic
replay can also move the contact boundary.

The isolated test starts every step from the Nabla tape. This separates
the local error from its effect on the next contact manifold. A four-step
rollout instead feeds each engine its own preceding state. The tape also records upstream
input and control gradients. The [Modelica policy library](../../modelica/Rumoca/ReinforcementLearning/FirstOrderPolicyOptimization.mo)
accepts explicit pullbacks. Its point example checks the update rule
independently. G1 gradient and training comparisons remain open.

### G1 validation protocol

Develop on the two paper corpora, `mf_s0` and `mf_s1`. Each has 4,096
distinct starting poses. The one-world test uses the first pose in
each corresponding file. The additional `free` case isolates the smooth
dynamics. Freeze the binary before running on `mf_s2` and `mf_s3`
with `--held-out`. The control is the same free-flight case. A change
motivated by the held-out results makes those cases development data for
the next version. Keep the original failure and select fresh validation
inputs before making a generalization claim.

* `--read-stages` calls the pinned, unmodified Nabla split library after
  all timed samples. The CUDA replay must reproduce the JAX states,
  counters and contact identities. The checker hashes its recordings.
* `--smooth-check` compares force, unconstrained acceleration and the
  packed implicit mass factor on all four Nabla pre-step states. It
  compares the available Warp smooth data on the common first input.
* `--contact-check` compares gaps, world points, frames, support columns,
  active Jacobian entries, constraint weights and targets by pair and
  endpoint. It checks original order separately. Contact allocation uses
  atomics in the upstream implementation. The inferred ordering of mixed
  floor and body contacts in a warp is a hypothesis for this device and
  build, with no portability guarantee.
* `--newton-check` checks the direction factors, warm accelerations
  and damped accelerations for the first two Newton updates. The tape
  stores a factor for the active set at the end of a step. Replays
  at budgets zero and one therefore provide the two direction factors.
  When the first iteration converges, the last direction still uses
  the initial factor. Reduced budgets are confined to diagnostics.

### G1 solver and contact sensitivity

Warp 3.17 uploaded a Newton tolerance of 1e-6 and a line-search limit
of 8. Nabla used 1e-8 and up to 40 iterations of its line search.
A separate Warp run requested the latter two values. It verifies the
uploaded values, leaves both engines' stopping criteria unchanged and
preserves the original procedure run. The same numerical thresholds
apply to both captures. The two line searches use different tests.

| Corpus, 4,096 worlds | Warp procedure flags | Warp adjusted flags | Different contact worlds on step one | Peak velocity difference on step four, procedure / adjusted |
|---|---:|---:|---:|---:|
| mf_s0 | 107 | 7 | 3 | 0.454 / 0.454 |
| mf_s1 | 107 | 6 | 1 | 0.157 / 0.157 |

Flags count worlds with a solver or line-search iteration warning in
the captured interval. Differences are against the same Nabla input
corpus and diagnostic trajectory. All worlds remain in the analysis.
At the first step all four membership differences were additional
floor contacts in Warp. An independent MuJoCo FP64 geometry check on
the same input coordinates put the affected endpoints just above the
floor. These values reflect numeric distances in the fixture.
They give no indication of physical measurement accuracy.

| Corpus | World (zero based) | MJB pair | Capsule | Nabla / Warp / CPU points | Nearest endpoint gap (m) |
|---|---:|---:|---|---:|---:|
| mf_s0 | 1139 | 16 | right_foot1 | 1 / 2 / 1 | 3.64e-8 |
| mf_s0 | 1945 | 9 | left_foot5 | 0 / 1 / 0 | 1.61e-8 |
| mf_s0 | 2399 | 17 | right_foot2 | 0 / 1 / 0 | 4.62e-8 |
| mf_s1 | 3642 | 20 | right_foot5 | 0 / 1 / 0 | 1.81e-8 |

The first-step velocity peaks occurred at worlds 1945 and 3642.
Subsequent steps include the effects of earlier differences. The
endpoint check cannot explain every solver discrepancy. An order-
independent list of pair IDs also cannot establish agreement on
contact positions, tangents or forces.

### Reproduce the G1 comparison

The [earlier forward timings](results/rtx3090-20261226-g1.tsv) use a
superseded compliant contact law. They do not measure this solver.

Use the environment below. Set `RUMOCA` to the built CLI and `MSL_ROOT`
to the Modelica Standard Library 4.1.0 source directory. Capture once and
keep the same inputs for every candidate. Each diagnostic failure returns
nonzero. Inspect the individual results before rerunning.

```bash
for n in 1 4096
do
  cargo xtask verify nabla "$ENGINE" "$out/states-$n" --python "$ENGINE_PY" \
    g1 --worlds "$n" --read-stages
  cargo xtask verify nabla "$ENGINE" "$out/warp-$n" --python "$WARP_PY" \
    g1 --worlds "$n" --warp-inputs "$out/states-$n"
  cargo xtask verify nabla "$ENGINE" "$out/adjusted-$n" --python "$WARP_PY" \
    g1 --worlds "$n" --warp-inputs "$out/states-$n" --align-solver-budget
done
cargo xtask verify cuda-g1 "$out/build" "$out/states-1" --check-only \
  --compiler "$RUMOCA" --msl "$MSL_ROOT"
cargo xtask verify cuda-g1 "$out/control" "$out/states-1" --check-only \
  --compiler "$RUMOCA" --msl "$MSL_ROOT" --trace-build "$out/build"
for n in 1 4096
do
  cargo xtask verify g1-pair "$out/pair-$n" --worlds "$n" --output "$out/dev-$n.tsv" \
    acquire --checkout "$ENGINE" --python "$ENGINE_PY" \
    --trace-build "$out/build" --control-build "$out/control"
  cargo xtask verify g1-pair "$out/reserved-$n" --worlds "$n" --output "$out/reserved-$n.tsv" \
    acquire --checkout "$ENGINE" --python "$ENGINE_PY" --held-out \
    --trace-build "$out/build" --control-build "$out/control"
  # Offline reduction on a machine with no GPU
  cargo xtask verify g1-pair "$out/pair-$n" --worlds "$n"
done
# Run the independent Warp discrepancy checks separately. Expect failures
# on the differing contact regimes described above.
cargo xtask verify cuda-g1 "$out/build" "$out/states-1" --check-only \
  --replay --warp-reference "$out/warp-1"
cargo xtask verify cuda-g1 "$out/build" "$out/states-4096" --replay --check-only \
  --warp-reference "$out/warp-4096" --capture "$out/native"
cargo xtask verify cuda-g1 "$out/build" "$out/states-4096" --replay --check-only \
  --warp-reference "$out/adjusted-4096"
cargo xtask verify cuda-g1 "$out/single" "$out/states-4096" --check-only --isolated \
  --compiler "$RUMOCA" --msl "$MSL_ROOT" --capture "$out/isolated" --cuda-stack-bytes 132000
for mode in contact newton
do
  cargo xtask verify cuda-g1 "$out/$mode" "$out/states-4096" --check-only "--$mode-check" \
    --compiler "$RUMOCA" --msl "$MSL_ROOT" --cuda-stack-bytes 132000
done
cargo xtask verify cuda-g1 "$out/smooth" "$out/states-4096" --check-only --smooth-check \
  --compiler "$RUMOCA" --msl "$MSL_ROOT" --warp-reference "$out/warp-4096"
cargo xtask verify nabla "$ENGINE" "$out/holdout" --python "$ENGINE_PY" \
  g1 --worlds 4096 --read-stages --held-out
cargo xtask verify cuda-g1 "$out/build" "$out/holdout" --replay --check-only
```

### MicroDuck reference physics

Use `cargo xtask verify nabla "$ENGINE" "$out/duck" --python "$ENGINE_PY" microduck --worlds 8192`
to check the external BAM actuator against its reference and time one
control interval on the upstream sphere-foot model. On the RTX 3090,
the medians were 0.378 ms for one world with contact and 4.761 ms for
8,192 worlds, of which 8,176 had contact on the last tick. This
[fixture](https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/scripts/robots/microduck/README.md)
uses 14 actuators and four fitted spheres per sole. The hosted PPO
benchmark uses a different 15-actuator plant. A ratio between them
would mix physics, morphology and learner costs.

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

## Before publication

These preliminary processes ran serially on a shared desktop with a
24 GiB RTX 3090, driver 595.71.05, 350 W power limit and Ryzen 9 5950X.
The matched PPO processes produced 592 telemetry readings. One-minute
load ranged from 22.80 to 82.54 on 32 logical CPUs. Peak sampled GPU
temperature was 61 °C and peak sampled GPU memory was 20,387 MiB across
all processes. These readings include setup and can miss allocation
peaks. They do not measure energy per update. The earlier pilot had
557 readings, loads of 38.01 to 66.41, 62 °C and 20,547 MiB.
Submission costs make the single-world rows especially sensitive to host
load. The five samples reuse a process and a seed. Treat their ranges as
descriptive. They cannot establish independent statistical uncertainty.
Only the earlier pilot used fixed order. The checked MJLab reruns followed the
native timings. MicroDuck ran Warp before Rumoca. G1 ran NablaEngine,
Warp and then Rumoca at each width.

1. Freeze engine revisions, compiler options, device, clock and power
   settings, input hashes and tolerances. Rerun the checks on the exact
   binaries used for timing. Retain all capacity failures, solver limits,
   missing gradients, invalid resets and mismatches.
2. Use an idle host. Predefine independent seeds and fresh process blocks.
   Pair the same workloads within each block and counterbalance engine
   order. Record clocks, temperature, peak device memory and host load.
   Collect profiles separately. Measure cold compilation separately.
3. Report per-task paired log throughput ratios with confidence intervals
   resampled across independent blocks. Also report the full latency
   distributions. Retain the matched MicroDuck graph submission counts.
   Test time to a common evaluation score
   over multiple seeds before making learning-efficiency claims.

## What to try in the scheduler

* Weyl Lu, Shaoxiong Yao, Gao Zhu, Weijie Lai and Yubei Chen,
  [NablaEngine, section II-C](https://arxiv.org/pdf/2612.14423#page=3)
  (2026), describe depth-wise tree traversal, one warp per world, shared
  state and register-resident Cholesky factors. The Modelica Newton solver
  reuses a factor while the constraint pieces stay fixed within a solve.
  Assigning lanes to a few independent updates alone leaves the rest of
  the work serial and can increase the time spent moving those values.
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
