# RTX 3090 timing checks

These checks distinguish schedule search, kernel prediction and replay
estimation. A good result on one does not establish the other two.

## Reproduce the checks

From the repository root, use a built Rumoca CLI and a fresh output directory.
The following runs need no GPU. The profiles contain CUDA event timings from
a GeForce RTX 3090 (SM 8.6, driver 595.71.05).

```sh
nix develop .#ci-template-cuda
cargo test --locked -p rumoca-pass-schedule -- --nocapture
profiles=examples/benchmarks/gpu_execution_time/profiles
out=$(mktemp -d)
cargo xtask verify gpu-execution-time target/debug/rumoca "$out/validation" \
    --profile "$profiles/microduck-24-1.txt" \
    --profile "$profiles/microduck-24-2.txt" \
    --profile "$profiles/microduck-24-3.txt" \
    --profile "$profiles/agibot-369.txt" \
    --profile "$profiles/microduck-8192.txt"
```

The command compiles `Rumoca.Hardware.Rtx3090` with the Rust ODE target.
It evaluates the generated code against occupancy, cache, compute and
bandwidth cases. Omitting the profiles runs only those equation checks.
The hardware parameters use [NVIDIA's GA102 specifications](https://www.nvidia.com/content/PDF/nvidia-ampere-ga-102-gpu-architecture-whitepaper-v2.1.pdf)
and [Ampere occupancy limits](https://docs.nvidia.com/cuda/ampere-tuning-guide/).
Treat peak issue rates and DRAM bandwidth as ceilings.

## Kernel prediction

Pass `--calibrate-gradient` on the existing
[AgiBot](../agibot_speed/README.md#standalone-gpu-training) or
[MicroDuck](../microduck_training/README.md#compare-one-hosted-walking-ppo-update)
hosted PPO replay. To extract the final process's sweep when separate
capacity calibration precedes timing, use
`grep '^Gradient profile ' run.log | tail -n 27 > profile.txt`.
Each row gives probe worlds, threads per block and median nanoseconds per
launch. File names describe the enclosing training process. Both robots
load the same gradient kernel. All seven profiles used policy update cubin
SHA-256 `4d56029b6977e1656a7bab26261135591179886c287c25df0f7105aa325e325a`.

Each probe uses isolated deterministic inputs. Eight ordered launches per
graph amortize dispatch and can reuse cached data. After warmup the probe
rotates the three widths across nine trials and checks guards and all 960
gradient outputs bitwise. A preliminary fixed-order sweep produced a 26.86%
worst width penalty. Interleaving prevents one width always running last.

The first file supplies three fit sizes per width. At 64 and 512 worlds,
fit a nonnegative dispatch cost and cached pass time. Use 4,096 worlds to
estimate the streaming cost. The footprint is six FP64 samples of 30 slopes
and 32 features per world. The Modelica model blends from the cached cost
at one L2 capacity to the streaming cost at two. Each lane accumulates six
products per pass. All three grids fit in a single wave even at one block
per SM. This experiment cannot validate predictions for multi-wave kernels.

The six held-out sizes are 256, 369, 1,024, 2,048, 6,144 and 8,192. Across
five sweeps, mean absolute percentage error on 90 timings was 7.86% with
16.64% worst error. Using only device ceilings gave 72.07% mean error.
A single slope gave 15.02%. The three checks per sweep require mean error
at most 15%, worst error at most 30% and time lost from width selection
at most 10%. These are experiment criteria, not hardware guarantees.

The model chose the fastest width on 20 of 30 comparisons. It preferred
128 threads on both largest sizes, where 32 actually won. The worst time
penalty was 6.64%. Time close finalists on the device before changing
defaults. These data cover a single kernel and do not establish accuracy
for contacts, reductions or an unseen device.

### Predict the next run

The verifier also fits a second set of coefficients before each later
profile. It takes the median of the previously seen 64, 512 and 4,096
world probes at each width, fits the equations to those nine measurements,
then scores the next file. No held-out size enters either fit. The first
file supplies calibration only for this comparison.

The following extended check **currently fails the 30% worst-error
criterion**. Both later AgiBot captures are included so that the large
miss remains reproducible. The earlier five-profile check above is still
useful as a regression test.

```sh
cargo xtask verify gpu-execution-time target/debug/rumoca "$out/later" \
    --profile "$profiles/microduck-24-1.txt" \
    --profile "$profiles/microduck-24-2.txt" \
    --profile "$profiles/microduck-24-3.txt" \
    --profile "$profiles/agibot-369.txt" \
    --profile "$profiles/microduck-8192.txt" \
    --profile "$profiles/agibot-369-packed.txt" \
    --profile "$profiles/agibot-369-repeat.txt" \
    --profile "$profiles/agibot-369-replays.txt"
```

| Fit on earlier probes | Mean absolute percentage error | Worst error | Mean width penalty | Worst width penalty |
| --- | ---: | ---: | ---: | ---: |
| First profile, frozen | 7.36% | 31.84% | 1.50% | 6.64% |
| Rolling median | 7.06% | 40.43% | 0.48% | 5.22% |

Both fits faced the same 108 later timings and 36 width decisions.
At 2,048 worlds and 64 threads one capture took 1,138.56 µs. The same
probe in the repeat took 786.43 µs. Keep evaluating the ranking separately
from absolute time. These results do not justify selecting a deployment
automatically.

### Calibrate on one robot and test on another

The verifier reports a geometric mean speed ratio against **each**
fixed block width. For each held-out batch, divide the measured time
at the fixed width by the measured time at the selected width. Each
batch in each test profile has equal weight. Use the first fit for
cross-robot comparisons because the rolling fit includes earlier
profiles from the test robot.

```sh
cargo xtask verify gpu-execution-time target/debug/rumoca "$out/fit-agi" \
    --profile "$profiles/agibot-369.txt" \
    --profile "$profiles/microduck-24-1.txt" \
    --profile "$profiles/microduck-24-2.txt" \
    --profile "$profiles/microduck-24-3.txt" \
    --profile "$profiles/microduck-8192.txt"
cargo xtask verify gpu-execution-time target/debug/rumoca "$out/fit-duck" \
    --profile "$profiles/microduck-8192.txt" \
    --profile "$profiles/agibot-369.txt" \
    --profile "$profiles/agibot-369-packed.txt" \
    --profile "$profiles/agibot-369-repeat.txt"
```

| Calibration | Test | Decisions | Mean time error | Worst time error | Worst width penalty | vs 128 | vs 64 | vs 32 |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| AgiBot | MicroDuck | 24 | 5.46% | 21.63% | 4.10% | 1.3248× | 1.0233× | 0.9924× |
| MicroDuck | AgiBot | 18 | 7.30% | 41.36% | 5.22% | 1.3099× | 1.0264× | 1.0000× |

The second command fails the 30% worst-error check. It predicts
667.67 µs for 2,048 worlds and 64 threads in the packed profile,
where the device measured 1,138.56 µs. Across the two tests, fixing
the width at 32 was as fast or slightly faster than the model's
choices. Keep that control when extending the search. Both robots
use the same linear policy gradient kernel here. These measurements
say nothing about the time to solve a new robot's contact system.

## Whole replay

Pass `--estimate-time` to measure a separate warmed replay with one
pair of CUDA events per graph submission. The scheduler overlaps host
enqueue with device execution on the default stream. Host gaps between
submissions and the final synchronization tail are unmodeled. The table
compares its estimate with the median of five uninstrumented samples,
including six decisions, 24 physics steps per world and five full-batch
PPO epochs. The host restores state before each sample. Final physics and
PPO state are checked outside the timed interval.

| Robot | Worlds | Gradient threads | Replay estimate (ms) | Submit through sync (ms) | Error |
| --- | ---: | ---: | ---: | ---: | ---: |
| AgiBot | 369 | 128 | 429.352 | 433.757 | −1.02% |
| AgiBot | 369 | 32 | 428.077 | 435.483 | −1.70% |
| MicroDuck | 8,192 | 128 | 331.522 | 308.987 | +7.29% |
| MicroDuck | 8,192 | 32 | 305.780 | 303.844 | +0.64% |

Use `--gradient-threads 32`, `64` or `128` to trial a width.
The default stays at 128. Separate five-sample runs are insufficient to
distinguish small speed changes from clock and load variation. This
experiment times native hosted updates, excluding compilation, reference
generation, UI and checkpoint storage.

Repeating the 369-world AgiBot test with 128 gradient threads after
[grouping convex pairs and indexing live contributions](../agibot_speed/README.md#measuring-the-optimized-deterministic-deployment)
gave the following results. The second build changes the Modelica
carry and alignment equations used by the same launch schedule.

| Deployment | Replay estimate (ms) | Median of five (ms) | Error | CPU scheduling (µs) |
| --- | ---: | ---: | ---: | ---: |
| Original | 88.312 | 88.888 | −0.65% | 58.33 |
| `--aligned-bins` | 75.146 | 76.415 | −1.66% | 68.83 |
| `--aligned-bins` and `--compact-inertia` | 72.358 | 65.815 | +9.94% | 62.86 |

All three builds submitted 55 graphs. Each build supplied its own measured
durations, so the error measures replay prediction after calibration.
It does not test whether hardware ceilings can predict the change in
reduction time before compiling the second build.

The [replay series](profiles/agibot-369-replays.txt) stores a build
label, warm schedule prediction and five measured durations in nanoseconds
per row. The first three rows correspond to the table above. The next
four cover the [contact and Newton variants](../../../docs/dev-guide/src/architecture/robot-cuda-deployment-roadmap.md#contact-and-newton-variants).
The verifier divides each previous median by its warm prediction, takes
the median ratio and applies it to the next warm prediction. It adds that
observation only after scoring. Across six later runs this changed mean
absolute percentage error from 4.23% to 4.90%, and worst error from 9.94%
to 11.23%. Leave the original estimate in place. Each prediction still
needs its own warm calibration. A single correction across different
kernel deployments did not generalize here.

With the runtime batch selector and 32 gradient threads, a repeat run
gave the following results. Both MicroDuck batches used the same Rust
executable. Each row uses its own warm calibration.

| Robot | Worlds | Replay estimate (ms) | Median of five (ms) | Policy transitions/s |
| --- | ---: | ---: | ---: | ---: |
| AgiBot | 369 | 424.861 | 422.056 | 5,246 |
| MicroDuck | 24 | 16.153 | 16.466 | 8,745 |
| MicroDuck | 8,192 | 301.753 | 297.559 | 165,184 |

The last run used `--reuse-physics-graphs --default-warp-control`.
The same hosted workload took 3,576.643 ms with deterministic Warp
reductions and 254.757 ms with default reductions. Native throughput
was 12.02× and 0.856× respectively. Only the deterministic reference
checks bitwise agreement. This compares short, synchronized linear-policy
updates and makes no prediction about time to learn a walking policy.

## Assignment search

The Rust tests compare the planner with all 216 assignments of each
six-task graph using synthetic CPU, GPU and copy resources. Seeds 1–64
informed the search design. On seeds 65–576, the 24-evaluation budget
matched 506 of 512 exact minima with a 0.093% mean gap and a 12.245% worst
gap. At 96 evaluations it matched all 512. Each budget separately limits
greedy constructions and complete schedule evaluations. These results
concern fixed task order and independent implementation choices. The
[design discussion](../../../docs/dev-guide/src/architecture/execution-time-model.md)
covers the assumptions behind placement and derivatives.
