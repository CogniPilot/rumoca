# Cross-language benchmarks

## GPU robot training with Rumoca, MuJoCo Warp and NablaEngine

Run the [robot training benchmark](../../examples/benchmarks/robot-training/README.md)
from the repository root on a prepared Linux NVIDIA machine.

```bash
cargo xtask verify robot-bench
```

The command runs PPO and ∇PO (NablaPO) at one world and at batch width,
measures fresh Modelica-to-CUDA source generation separately, and verifies
a ZIP of the results. Use the [same clean commit on each GPU](../../examples/benchmarks/robot-training/RTX-5090.md).
The [protocol](../../examples/benchmarks/robot-training/STUDY.md) specifies
which reference implements each task. Options for the command above include

- `--plan` to list comparisons and omissions without a GPU.
- `--check` to audit the archived development data without a GPU.
- `--smoke` to check installation and execution in 18 short cases. This omits speed ratios.
- `--report 3090.zip 5090.zip` to verify and compare completed runs offline.

### Recorded GPU results on a GeForce RTX 3090

These **development measurements** predate the fixed benchmark.
Rates count aggregate learner decisions per wall-clock second, including
policy updates. A decision can take several physics steps. The ratio divides
Rumoca throughput by reference throughput using unrounded timings.

| PPO task | Worlds | Rumoca decisions/s | Reference decisions/s | Ratio | Reference |
| --- | ---: | ---: | ---: | ---: | --- |
| [Unitree G1, series J](../../examples/benchmarks/robot-training/data/g1-ppo-rates.tsv) | 4,096 | 503,913 | 445,817 | 1.130× | NablaEngine, shared learner |
| [AgiBot A3 Ultra, SONIC](../../examples/benchmarks/robot-training/data/agibot-rates.tsv) | 8,192 | 81,125 | 73,380 | 1.106× | MuJoCo Warp 4.1, mjlab and RSL-RL |
| [MicroDuck, 15-motor flat task](../../examples/benchmarks/robot-training/data/microduck-rates.tsv) | 8,192 | 283,911 | 168,893 | 1.681× | MuJoCo Warp 4.1, shared learner |

The [paired PPO timings](../../examples/benchmarks/paired-training.md) cover
short updates with eight seeds and both execution orders. G1 replay checks
matched through the optimizer update. AgiBot and MicroDuck allow nondeterministic
reductions and their trajectories differ. These timings measure training
throughput. Learning a gait requires a separate evaluation.

| ∇PO task, 600 updates | Worlds | Rumoca decisions/s | NablaEngine decisions/s | Ratio | Success, Rumoca vs reference |
| --- | ---: | ---: | ---: | ---: | --- |
| [G1 box carry](../../examples/benchmarks/robot-training/data/rtx3090/g1-checkpoints.tsv) | 2,048 | 182,051 | 96,055 | 1.895× | 256/256 vs 255/256 |
| [A3 Ultra box carry](../../examples/benchmarks/robot-training/data/rtx3090/agibot-checkpoints.tsv) | 2,560 | 208,393 | 102,934 | 2.025× | 107/256 vs 42/256 |
| [MicroDuck velocity tracking](../../examples/benchmarks/robot-training/PROGRESS.md) | 512 | 220,416 | 195,193 | 1.129× | 0/8 vs 0/8 perturbed starts |

These [exploratory runs](../../examples/benchmarks/robot-training/PROGRESS.md)
used one training seed. Carry success requires completing the 2 kg box
trajectory in a common evaluator. Reset sampling, compilation and checkpoint
schedules differed between trainers. The fixed benchmark matches carry
reset sampling and runs four ∇PO seeds. No single speed ratio applies to
all tasks or predicts time to a successful policy.

### Did MicroDuck learn to walk?

The separate [Pollen Velocity2 walking teacher](microduck/README.md#velocity2-walking-teacher)
uses 14 motors, rough terrain and 4,096 worlds. In a [251-update trial](../../examples/benchmarks/robot-training/PROGRESS.md#velocity2-with-revised-contact-search)
from fresh weights, Rumoca physics and PPO processed 42,913 decisions/s
versus 20,856 with MuJoCo Warp 3.8.1 and RSL-RL. Including process startup
and shutdown with prebuilt binaries reduced the ratio from 2.06× to 1.83×.
In the same five-second mixed-command test, 126/128 and 127/128 trials
completed at least two support transfers. The reference tracked velocity
more accurately. [Straight walking and longer training](../../examples/benchmarks/robot-training/PROGRESS.md#walking-at-a-constant-command)
show why a throughput ratio alone cannot establish time to equal quality.
The experimental ∇PO task above used a different objective and failed to
produce a reliable walker.

## Recorded comparisons

The following studies cover individual kernels, models and CPU simulations. Their timing units and reference implementations differ from GPU training.

| Workload | Rumoca research implementation | Reference | Comparison |
| --- | ---: | ---: | --- |
| TRELLIS.2 output projection, input and weight gradients | 73.80 µs | 79.25 µs, PyTorch explicit gradient | 6.9% lower latency |
| TRELLIS.2 structure transformer, 30-block forward | 230.88 ms | 230.12 ms, compiled PyTorch | 0.3% higher latency |
| TRELLIS.2 structure transformer, forward and latent gradient | 544.03 ms | 527.93 ms, compiled PyTorch | 3.1% higher latency |
| ONR Tumblehome propeller startup, 1.338 s from rest | 39.87 s, GPU lattice solver | 744 s, OpenFOAM on four CPU processes | Different methods and timer scopes. Equal-accuracy performance remains unmeasured. |
| MicroDuck CPU simulation, 64 robots with foot contact on eight cores | 116,238 steps/s | 1,295,379 steps/s, native MuJoCo | Rumoca throughput increased 7.14× from one to eight cores. |

**Neural network timings.** The GPU runs used an RTX 3090 and PyTorch 2.14.1. Values are medians of four process medians per implementation after warmup. The research executor combines Rumoca-compiled Modelica operations with a custom GPU runtime. For the full transformer gradient its velocity and latent gradient differed from eager PyTorch by 0.80% and 1.89–1.92% in relative L2 norm. [Workloads and accuracy checks](neural_networks/README.md) · [Timing samples](neural_networks/trellis2-rtx3090.json)

### Propeller startup

All three recordings cover the same 0.1066 m propeller at 538 rpm and advance ratio 0.8. Each starts from rest and ends at 1.33829 simulated seconds, after 11.5 shaft revolutions including spin-up. The last two columns give thrust and torque coefficients averaged over the final revolution.

| Recorded configuration | Cells | Steps | Wall time | Kₜ | Kq |
| --- | ---: | ---: | ---: | ---: | ---: |
| Modelica-derived lattice solver, RTX 3090 | 589,824 | 8,052 | 39.87 s | 0.3130 | 0.1221 |
| OpenFOAM v2412, four CPU processes | 52,953 | 2,880 | 744 s | 0.4397 | 0.1150 |
| OpenFOAM v2412, one CPU process with RTX 3090 assistance | 52,953 | 2,880 | 2,531 s | 0.4397 | 0.1150 |

The lattice solver uses a blade-normal slip wall. Its timer starts after GPU setup and includes stepping, load readback, and field writes. Both OpenFOAM runs use the transient PIMPLE solver, a moving blade wall, and the k–ω SST turbulence model. Their times are the final solver-log `ClockTime`. The hybrid run offloads the velocity and turbulence linear systems to OpenCL and keeps the GAMG pressure solve on the CPU. Its 2,531 s was the slower of the two recorded OpenFOAM runs. These single-run timings compare the cost of the three setups. A solver speedup at a specified thrust, torque, or wake error would require a matched-accuracy study. [Timer log excerpts](onrt-openfoam-timings.txt) · [Lattice recording](https://github.com/CogniPilot/ocean_web/blob/bed0e6ffe5978ef2b1cfeb8b3d8d192d61407e00/viewer/assets/onrt/startup-rumoca/flow.json) · [CPU recording](https://github.com/CogniPilot/ocean_web/blob/3188f1426d9b6f6ae3695b1a91618db74bc0edca/viewer/assets/onrt/startup-openfoam/flow.json) · [Hybrid recording](https://github.com/CogniPilot/ocean_web/blob/bed0e6ffe5978ef2b1cfeb8b3d8d192d61407e00/viewer/assets/onrt/startup-openfoam/flow.json)

**Propeller accuracy.** A separate wake study compared the final lattice field with a steady OpenFOAM field from an earlier geometry. Two diameters downstream, the 16-cells-per-diameter lattice gave disk-mean axial velocity of 1.104 m/s and signed swirl of −0.418 m/s. OpenFOAM gave 1.105 and −0.232 m/s. Despite the close axial means, the axial velocity RMSE across the disk was 0.126 m/s.

### Collision detection and dynamics

These CPU tests time individual queries or physics steps. They exclude policy learning and use native MuJoCo as the reference.

The native distance benchmark measures one signed-gap query at a time. Across 521 sphere–sphere poses and 521 sphere–box poses, Rumoca 0.11.0 through FMI 3 took 105 and 154 ns/query respectively on one Ryzen 9 5950X core. MuJoCo’s native primitive routines took 25 and 34 ns/query. Both agreed with the analytic gap to within 1.42 × 10⁻¹⁴ m. The Rumoca timing includes FMI argument and result transfer. [Six-engine comparison and fixtures](../modelica_models/tools/collision_bench/README.md) · [Native and FMI call profiles](../modelica_models/tools/collision_bench/PROFILE.md)

The walking benchmark measures how throughput changes with core count. Each of 64 independent MicroDuck robots advances 250 one-millisecond steps with eight moving foot contacts and 20 generalized accelerations per step. The table reports aggregate steps per wall second on the same Ryzen 9 5950X, using the median of five measurements. Each worker integrates complete trajectories. This measures parallelism across robots in separate scenes.

| Articulated walking benchmark | One core | Eight physical cores | Eight-core speedup | Simulation speed per robot on eight cores |
| --- | ---: | ---: | ---: | ---: |
| Rumoca | 16,282 steps/s | 116,238 steps/s | 7.14× | 1.82× real time |
| MuJoCo 4.0.1 with the same compliant foot law | 164,770 steps/s | 1,295,379 steps/s | 7.86× | 20.24× real time |

The full report includes trajectory and contact-force checks, an isolated foot-contact benchmark, and a separate RTX 3090 comparison with Newton. [Ocean Web collision benchmark](https://github.com/CogniPilot/ocean_web/blob/bed0e6ffe5978ef2b1cfeb8b3d8d192d61407e00/COLLISION.md#microduck-walking-contact-and-dry-diver-dynamics-at-64-instances)

## Running benchmarks

Use the [shared benchmark commands and environments](../../examples/benchmarks/README.md#benchmark-commands-and-environments).
The native collision suites have their own Rust xtask workspace. Run their
commands from `infra/modelica_models`.

| Benchmark | Entry point | What it measures |
| --- | --- | --- |
| [GPU robot training](../../examples/benchmarks/robot-training/README.md) | `cargo xtask verify robot-bench` | PPO and ∇PO throughput, checkpoint evaluations and Modelica compilation |
| [ODE solvers](solvers/README.md) | `cargo xtask verify solver-benchmark` | Solver accuracy and runtime against Diffsol and optional OrdinaryDiffEq references |
| [Linear algebra](solvers/README.md#linear-algebra) | `cargo xtask verify solver-benchmark --linear-algebra` | Dense LU and thin SVD against Faer and nalgebra, general sparse LU against Faer |
| [Neural networks](neural_networks/README.md) | `cargo xtask verify neural-benchmark` | Forward output, gradient agreement and synchronized execution time against the fastest validated reference |
| [Estimator replay](estimation/README.md) | `cargo xtask verify estimator-sources` | Pinned PX4 and ArduPilot source acquisition for the native estimator comparison |
| [DE440s ephemerides](ephemeris/README.md) | `cargo xtask verify ephemeris-benchmark` | Kernel index and position and velocity queries against Ephemerides.jl |

Modelica regression models live in [Rumoca.Tests](../../modelica/Rumoca/Tests). Each cross-language benchmark lists its external prerequisites. Put generated data, caches and measurements in a separate work directory.
