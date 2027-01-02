# Rumoca benchmarks

Compare Rumoca with MuJoCo Warp, NablaEngine, PyTorch and other runtimes.
Start with the measurements, then use the linked protocols to check what each
run included and inspect the source data.

| What would you like to check? | Results and reproduction |
| --- | --- |
| Robot training | [PPO and ∇PO results](#recorded-gpu-results-on-a-geforce-rtx-3090) · [Policy quality](#did-microduck-learn-to-walk) · [Run on your GPU](robot-training/RTX-5090.md) |
| Neural networks and physical simulation | [TRELLIS.2, CFD, collisions and walking](#recorded-comparisons) · [Solvers and linear algebra](solvers/README.md) |
| All workloads | [Benchmark commands and environments](#benchmark-commands-and-environments) · [Model and hardware studies](#model-and-hardware-studies) |

## Check a published number

From the repository root with the pinned Rust toolchain, audit the archived
robot training tables on a CPU. This reads saved measurements and does
not run a new training experiment.

```bash
cargo xtask verify robot-bench --check
```

Look for `G1 (J) PPO, 4096 worlds`. The archived rates are about 503,913
and 445,817 decisions per second. Dividing the first by the second gives
1.130×. This ratio concerns throughput on that workload. Check
[policy quality](#did-microduck-learn-to-walk) separately. The archive
check does not measure the speed of your checkout.

## GPU robot training

Run the [robot training benchmark](robot-training/README.md) on a prepared
Linux NVIDIA machine to compare Rumoca with MuJoCo Warp and NablaEngine.

```bash
cargo xtask verify robot-bench
```

The command runs PPO and ∇PO (NablaPO) at one world and at batch width,
measures fresh Modelica-to-CUDA source generation separately, and verifies
a ZIP of the results. Use the [same clean commit on each GPU](robot-training/RTX-5090.md).
The [protocol](robot-training/STUDY.md) specifies
which reference implements each task. Options for the command above include

- `--plan` to list comparisons and omissions without a GPU.
- `--smoke` to check installation and execution in 18 short cases. This omits speed ratios.
- `--report 3090.zip 5090.zip` to verify and compare completed runs offline.

### Recorded GPU results on a GeForce RTX 3090

These **development measurements** predate the fixed benchmark.
Rates count aggregate learner decisions per wall-clock second, including
policy updates. A decision can take several physics steps. The ratio divides
Rumoca throughput by reference throughput using unrounded timings.

| PPO task | Worlds | Rumoca decisions/s | Reference decisions/s | Ratio | Reference |
| --- | ---: | ---: | ---: | ---: | --- |
| [Unitree G1, series J](robot-training/data/g1-ppo-rates.tsv) | 4,096 | 503,913 | 445,817 | 1.130× | NablaEngine, shared learner |
| [AgiBot A3 Ultra, SONIC](robot-training/data/agibot-rates.tsv) | 8,192 | 81,125 | 73,380 | 1.106× | MuJoCo Warp 4.1, mjlab and RSL-RL |
| [MicroDuck, 15-motor flat task](robot-training/data/microduck-rates.tsv) | 8,192 | 283,911 | 168,893 | 1.681× | MuJoCo Warp 4.1, shared learner |

The [paired PPO timings](paired-training.md) cover
short updates with eight seeds and both execution orders. G1 replay checks
matched through the optimizer update. AgiBot and MicroDuck allow nondeterministic
reductions and their trajectories differ. These timings measure training
throughput. Learning a gait requires a separate evaluation.

| ∇PO task, 600 updates | Worlds | Rumoca decisions/s | NablaEngine decisions/s | Ratio | Success, Rumoca vs reference |
| --- | ---: | ---: | ---: | ---: | --- |
| [G1 box carry](robot-training/data/rtx3090/g1-checkpoints.tsv) | 2,048 | 182,051 | 96,055 | 1.895× | 256/256 vs 255/256 |
| [A3 Ultra box carry](robot-training/data/rtx3090/agibot-checkpoints.tsv) | 2,560 | 208,393 | 102,934 | 2.025× | 107/256 vs 42/256 |
| [MicroDuck velocity tracking](robot-training/PROGRESS.md) | 512 | 220,416 | 195,193 | 1.129× | 0/8 vs 0/8 perturbed starts |

These [exploratory runs](robot-training/PROGRESS.md)
used one training seed. Carry success requires completing the 2 kg box
trajectory in a common evaluator. Reset sampling, compilation and checkpoint
schedules differed between trainers. The fixed benchmark matches carry
reset sampling and runs four ∇PO seeds. No single speed ratio applies to
all tasks or predicts time to a successful policy.

### Did MicroDuck learn to walk?

The separate [Pollen Velocity2 walking teacher](microduck/README.md#velocity2-walking-teacher)
uses 14 motors, rough terrain and 4,096 worlds. In a [251-update trial](robot-training/PROGRESS.md#velocity2-with-revised-contact-search)
from fresh weights, Rumoca physics and PPO processed 42,913 decisions/s
versus 20,856 with MuJoCo Warp 3.8.1 and RSL-RL. Including process startup
and shutdown with prebuilt binaries reduced the ratio from 2.06× to 1.83×.
In the same five-second mixed-command test, 126/128 and 127/128 trials
completed at least two support transfers. The reference tracked velocity
more accurately. [Straight walking and longer training](robot-training/PROGRESS.md#walking-at-a-constant-command)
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

The native distance benchmark measures one signed-gap query at a time. Across 521 sphere–sphere poses and 521 sphere–box poses, Rumoca 0.11.0 through FMI 3 took 105 and 154 ns/query respectively on one Ryzen 9 5950X core. MuJoCo’s native primitive routines took 25 and 34 ns/query. Both agreed with the analytic gap to within 1.42 × 10⁻¹⁴ m. The Rumoca timing includes FMI argument and result transfer. [Six-engine comparison and fixtures](../../infra/modelica_models/tools/collision_bench/README.md) · [Native and FMI call profiles](../../infra/modelica_models/tools/collision_bench/PROFILE.md)

The walking benchmark measures how throughput changes with core count. Each of 64 independent MicroDuck robots advances 250 one-millisecond steps with eight moving foot contacts and 20 generalized accelerations per step. The table reports aggregate steps per wall second on the same Ryzen 9 5950X, using the median of five measurements. Each worker integrates complete trajectories. This measures parallelism across robots in separate scenes.

| Articulated walking benchmark | One core | Eight physical cores | Eight-core speedup | Simulation speed per robot on eight cores |
| --- | ---: | ---: | ---: | ---: |
| Rumoca | 16,282 steps/s | 116,238 steps/s | 7.14× | 1.82× real time |
| MuJoCo 4.0.1 with the same compliant foot law | 164,770 steps/s | 1,295,379 steps/s | 7.86× | 20.24× real time |

The full report includes trajectory and contact-force checks, an isolated foot-contact benchmark, and a separate RTX 3090 comparison with Newton. [Ocean Web collision benchmark](https://github.com/CogniPilot/ocean_web/blob/bed0e6ffe5978ef2b1cfeb8b3d8d192d61407e00/COLLISION.md#microduck-walking-contact-and-dry-diver-dynamics-at-64-instances)

## Benchmark commands and environments

Use a Cargo xtask command to run repository benchmarks and report timings and
agreement. Keep Modelica models, fixtures and pinned reference versions
beside the workload. Use Rust for replay orchestration, comparison and
reporting. Use a reference adapter in the language required by the upstream
runtime, such as Python for JAX, CasADi, Sionna RT and MuJoCo Warp or C for
the MuJoCo native SDK.

Use the existing `nix develop .#python` shell for Python-based references.
It provides JAX and CasADi, plus the shared LLVM library Sionna RT uses on
Linux. Install additional upstream packages in a local virtualenv when a
fixture requires them. Other Nix shells provide native tools where needed.

| Benchmark | Entry point | What it measures |
| --- | --- | --- |
| [GPU robot training](robot-training/README.md) | `cargo xtask verify robot-bench` | PPO and ∇PO throughput, checkpoint evaluations and Modelica compilation |
| [ODE solvers](solvers/README.md) | `cargo xtask verify solver-benchmark` | Solver accuracy and runtime against Diffsol and optional OrdinaryDiffEq references |
| [Linear algebra](solvers/README.md#linear-algebra) | `cargo xtask verify solver-benchmark --linear-algebra` | Dense LU and thin SVD against Faer and nalgebra, general sparse LU against Faer |
| [Neural networks](neural_networks/README.md) | `cargo xtask verify neural-benchmark` | Forward output, gradient agreement and synchronized execution time against the fastest validated reference |
| [Estimator replay](estimation/README.md) | `cargo xtask verify estimator-sources` | Pinned PX4 and ArduPilot source acquisition for the native estimator comparison |
| [DE440s ephemerides](ephemeris/README.md) | `cargo xtask verify ephemeris-benchmark` | Kernel index and position and velocity queries against Ephemerides.jl |

Modelica regression models live in [Rumoca.Tests](../../modelica/Rumoca/Tests). Each cross-language benchmark lists its external prerequisites. Put generated data, caches and measurements in a separate work directory.

| Workload | Cargo entry point | Optional Nix environment |
| --- | --- | --- |
| [RF and radar reference](rf-propagation/README.md) | `cargo xtask verify rf-reference TRACE.csv` | `.#modelica` for the OpenModelica trace |
| [Sionna RT reference capture](rf-propagation/rf-reference-v2.2.1/README.md) | `cargo xtask verify python-reference sionna-rt` | `.#python` with the pinned reference packages installed in a local virtualenv |
| JAX Neural ODE reference | `cargo xtask verify python-reference neural-ode-jax -- --platform cpu` | `.#python` |
| [MicroDuck native MuJoCo replay](microduck_cpu/README.md) | `cargo xtask verify microduck-cpu RUMOCA MUJOCO_DIR OUTPUT` | `.#benchmarks` plus the pinned native MuJoCo SDK |
| Hobie 16 physics replay | `cargo xtask verify hobie-replay REPLAY.json --heel SHORE.json` | The Chromium direct-Wasm replay harness records the raw timing and trajectories. Add `--require-target` to require 20× and matching shore contact. |
| [Native collision suites](../../infra/modelica_models/tools/collision_bench/README.md) | `cargo xtask collision distance` and `cargo xtask collision recovery` from `infra/modelica_models` | The benchmark shell in that workspace |
| Template-runtime checks | `cargo xtask verify template-runtimes --backend casadi` or `--backend jax` | `.#python` or the existing CI template shell |
| [MicroDuck CUDA/Warp replay](microduck_gpu/README.md) | `cargo xtask verify microduck-cuda` | `.#ci-template-cuda` plus the pinned Warp environment |

Run with `nix develop .#python --command cargo xtask …` when the reference
needs that shell. Keep environment-specific setup out of the benchmark's
numerical comparison, and keep the same Cargo entry point available with
equivalent dependencies installed outside Nix.

Start with [two PPO walkthroughs on MuJoCo Warp 4.1](robot-rl.md) to compare
Pollen's released MicroDuck checkpoint and the AgiBot SONIC 089 task.

## Model and hardware studies

- [Robot comparisons](robot-comparisons.md) cover the controls and timing boundaries.
  [Paired training](paired-training.md) gives individual measurements.
- [Unitree G1](unitree_g1/README.md), [AgiBot A3 Ultra](agibot_speed/README.md)
  and [humanoid models](humanoid/README.md) include physics and policy studies.
- [GPU execution time](gpu_execution_time/README.md) and [hardware identification](compute_identification/)
  examine the scheduler's predictions.
- [F-16 flight](f16_surrogate/README.md) and [Hobie 16 sailing](hobie_surrogate/README.md)
  compare fitted models with their full simulations.
- [Contact sensitivities](contact_sensitivity/README.md), [CUDA map stages](cuda_map_stages/README.md)
  and [floating geometry](floating_geometry/README.md) test individual operations.

### MicroDuck training

[MicroDuck training benchmark](microduck_training/README.md) runs the pinned
Pollen Robotics PPO tasks and measures cold export, training throughput,
and time to a shared policy score. The [walking teacher](microduck/README.md)
and [∇PO transfer experiment](microduck/nablapo/README.md) describe separate tasks.

### Neural ODE JAX parity

[The comparison script](neural_ode_jax_parity.py) compares [NeuralODEBackprop](../models/NeuralODEBackprop.mo)
with an equivalent JAX implementation. It reports:

- Rumoca front-end compile, Solve IR/runtime prepare, and hot stepping time.
- JAX JIT compile-plus-first-execute and hot execution time.
- Initial and final values of six observables, including loss and RMS error,
  compared with the Rumoca CSV.
- JAX manual backpropagation equations versus `jax.value_and_grad` within
  JAX. The CSV omits internal state gradients, so this does not compare
  Rumoca and JAX gradients directly.

The Python shell provides JAX for CPU runs. Defaults include eight examples
per batch, 30 hidden units and a 0.2 s horizon. The script prints JSON.
Inspect `accuracy.initial_observable_max_abs_error` and
`accuracy.final_observable_max_abs_error` before comparing timings.

```bash
nix develop .#python --command cargo xtask verify python-reference neural-ode-jax -- --platform cpu
```

For GPU runs, use an interpreter with a CUDA-enabled JAX wheel:

```bash
nix develop .#python --command python3 -m venv target/jax-bench-venv
target/jax-bench-venv/bin/python -m pip install "jax[cuda12]" numpy
cargo xtask verify python-reference neural-ode-jax \
  --python target/jax-bench-venv/bin/python -- --platform gpu
```

The JSON report distinguishes Rumoca `compile_seconds`, Rumoca
`prepare_seconds`, and JAX JIT time. Rumoca `ready_seconds` adds compilation and
preparation. JAX `integrate_compile_seconds` includes the first execution
as well as compilation. These intervals cover different work. The
`comparison` block reports their ratio separately from the hot-loop ratio,
the structural preparation fraction and the maximum error across the checks.
