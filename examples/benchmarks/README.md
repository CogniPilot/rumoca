# Benchmark Examples

This directory contains reproducible comparison scripts for the example models.

Use `cargo xtask verify robot-bench --plan` to list the paired training
benchmarks. See the [study protocol](robot-training/STUDY.md) and the
[standalone RTX 5090 instructions](robot-training/RTX-5090.md).

See [robot training and physics comparisons](robot-comparisons.md) for
the MuJoCo Warp and NablaEngine baselines, timing rules and remaining checks.

The [F-16 flight surrogate](f16_surrogate/README.md) compares a fitted
vehicle with the full Modelica model and measures a rendered four-aircraft
match separately from native solver throughput.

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

## MicroDuck training

[MicroDuck training benchmark](microduck_training/README.md) runs the pinned
Pollen Robotics PPO tasks and measures cold export, training throughput,
and time to a shared policy score.

## Neural ODE JAX Parity

`neural_ode_jax_parity.py` compares `examples/models/NeuralODEBackprop.mo`
with an equivalent JAX implementation. It reports:

- Rumoca front-end compile, Solve IR/runtime prepare, and hot stepping time.
- JAX JIT compile-plus-first-execute and hot execution time.
- Initial loss/gradient parity against Rumoca CSV output.
- JAX manual backpropagation equations versus `jax.value_and_grad`.

The existing Python shell provides JAX for CPU runs:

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
`prepare_seconds`, and JAX JIT compile time. For the user's first-run wait,
compare Rumoca `ready_seconds` with JAX `integrate_compile_seconds`. When both
runtimes are enabled, the `comparison` block reports the ready-time ratio,
hot-loop ratio, structural-prepare fraction, and the maximum accuracy error
across the parity checks.
