# Rumoca

<picture>
  <source media="(prefers-color-scheme: light)" srcset="assets/brand/rumoca-logo-color.svg">
  <img src="assets/brand/rumoca-logo-color-dark.svg" alt="Rumoca logo" width="128" height="128" align="right">
</picture>

[![CI](https://github.com/cognipilot/rumoca/actions/workflows/ci.yml/badge.svg)](https://github.com/cognipilot/rumoca/actions/workflows/ci.yml)
[![GitHub Pages](https://img.shields.io/badge/GitHub%20Pages-live-2ea44f?logo=github)](https://cognipilot.github.io/rumoca/)
[![PyPI](https://img.shields.io/pypi/v/rumoca)](https://pypi.org/project/rumoca/)
[![npm](https://img.shields.io/npm/v/@cognipilot/rumoca)](https://www.npmjs.com/package/@cognipilot/rumoca)
[![License](https://img.shields.io/badge/license-Apache--2.0-blue.svg)](LICENSE)

**Rumoca is a Modelica compiler for scientific computing.** Write equations once,
inspect the system the compiler builds, and simulate it. For supported models
you can also compute derivatives and export functions to tools such as JAX
or CasADi. This repository contains the Rust compiler and the
[Rumoca Modelica Library](modelica/README.md).

**[User Guide](https://cognipilot.github.io/rumoca/user-guide/)** · **[Benchmarks](examples/benchmarks/README.md)** · **[Developer Guide](https://cognipilot.github.io/rumoca/dev-guide/)** · **[Try the Playground in your browser](https://cognipilot.github.io/rumoca/)** (no installation required)

## Quick start

Install the `rumoca` CLI from [GitHub Releases](https://github.com/CogniPilot/rumoca/releases)
using the [installation guide](docs/user-guide/src/getting-started/installation.md).
Check `rumoca --version` and start in an empty directory. This example needs
only the CLI. Save the following as `Decay.mo`.

```modelica
model Decay
  parameter Real k(unit="1/s") = 0.5;
  Real x(start=1, fixed=true) "Fraction remaining";
equation
  der(x) = -k*x;
end Decay;
```

`der(x)` is the rate of change of `x` with time. The loss rate is
proportional to the amount left. The same equation models the fraction of
a reactant left in a first-order reaction or, for an object cooling in a room at
constant temperature, the fraction of its initial temperature difference
from the room.

```sh
rumoca compile Decay.mo --emit dae-mo
rumoca sim Decay.mo --t-end 2 --dt 1 -o decay.csv
```

The first command prints the equations. The second writes `time,x` to
`decay.csv` at one-second intervals. For this model, `x(t) = exp(-k*t)`.
Expect about **0.607** at one second and **0.368** at two seconds.
Omit `-o decay.csv` to get a `Decay_results.html` report.

### From a simulation to a gradient

For gradient-based fitting, ask how each prediction changes when you vary
`k`. Use the same file for all three commands.

```sh
rumoca compile Decay.mo --inspect jacobian
rumoca sim Decay.mo --t-end 2 --dt 1 --inspect trajectory-sensitivity --wrt k -o sensitivity.csv
rumoca compile Decay.mo --target jax-ode --output generated
```

The Jacobian shows the local derivative of the **rate** with respect to
`k`, which is `-x` or `-1` initially. The CSV column `d(x)/d(k)` measures
the effect on the **solution** over time. It starts at zero because the
initial fraction is fixed. At two seconds it is about −0.736 seconds,
as predicted by `-t*x(t)`.

The last command writes `generated/Decay_jax_ode.py` and
`generated/Decay_jax_abi.json`. The JSON file describes how to call the
generated function. This example uses `array-v1`. Running the Python module
requires JAX. It evaluates the rate, leaving time integration to your code.
See the [Python API](docs/user-guide/src/tools/python.md) and
[code generation targets](docs/user-guide/src/codegen/targets.md) for supported
equations and calling conventions.

## Why Rumoca Exists

Modelica lets you connect reusable components and write the physical
relationships between their variables. Rumoca resolves these connections
into equations. You can inspect the equations before choosing a numerical
method or a deployment target. [Language support](docs/user-guide/src/language/support-status.md)
and target capabilities both matter when moving a model between tools.

**Deploy a controller to a robot with eFMI.** Rumoca can export a fixed-sample discrete Modelica controller as an eFMI package containing the algorithm and its generated C99 source. You compile that C directly into the robot’s firmware. For example, a motor controller can read an encoder, call the generated step function once per control tick, and send the resulting command to the motor drive. [Try the eFMI export](https://cognipilot.github.io/rumoca/user-guide/codegen/galec-efmi.html) · [eFMI standard](https://efmi-standard.org/)

**[Reproduce the benchmarks](examples/benchmarks/README.md)** · [GPU robot training with MuJoCo Warp and NablaEngine](examples/benchmarks/README.md#gpu-robot-training) · [Neural networks, CFD and collision dynamics](examples/benchmarks/README.md#recorded-comparisons)

### Learning across domains

A shared modeling language makes a new field easier to enter. The user guide lets you start with heat flowing through a solid, then explore how a controller lands a reusable booster. Both examples put the equations beside a simulation you can run. [Heat conduction](https://cognipilot.github.io/rumoca/user-guide/language/arrays-pde.html) · [Booster landing](https://cognipilot.github.io/rumoca/user-guide/simulation/reusable-booster-landing.html)

Ocean Web brings several of these models into one harbor. [Ocean Web source](https://github.com/CogniPilot/ocean_web)

- **Flight control.** Take off from the moving committee boat in first-person view and try the approach in a storm. The RDD2’s onboard camera can pick up the deck’s AprilTags on the return approach. [Fly the RDD2 drone](https://cognipilot.github.io/ocean_web/?control=drone&view=fpv&spawn=committee-pad)
- **Sailing.** Trim the mainsail and jib as you steer a catamaran around the racecourse. [Sail the Hobie 16](https://cognipilot.github.io/ocean_web/?spawn=committee-pad&boat=Hobie16)
- **Fluid dynamics.** Follow streamlines through openings in a shipwreck and inspect velocity on a cross section. [Explore the shipwreck CFD](https://cognipilot.github.io/ocean_web/wreck-volume.html)
- **Policy training.** Train a scuba diver’s swim controller to follow movement commands while maintaining trim. [Train the scuba diver](https://cognipilot.github.io/ocean_web/?training=diver)

**SLAM Lab.** Follow a camera observation from feature matching through Kalman filtering to a map correction, then inspect the path planner and flight controller in the same language. Keeping these algorithms in Modelica lets a robotics team change how they run together without maintaining a separate implementation for each deployment. [Open SLAM Lab](https://cognipilot.github.io/slam_web/) · [SLAM Lab source](https://github.com/CogniPilot/slam_web)

### Heterogeneous computing

Today, developers select a compilation target explicitly. Our goal is to let a robotics team specify its Modelica model and the hardware on board. For a robot with four CPU cores, a GPU, and a neural network accelerator, Rumoca could then choose where perception, estimation, and control run, accounting for the cost of moving data and the deadlines of the control loop.

### Try an event from the repository

From the repository root, run the [bouncing ball](examples/models/Ball.mo).
With SI units, it starts 10 m above the ground with an upward velocity of
1 m/s. At each impact the velocity reverses and retains 80% of its magnitude.

```sh
rumoca compile examples/models/Ball.mo --model Ball --emit dae-json -o Ball.json
rumoca sim examples/models/Ball.mo --model Ball --t-end 3
```

Inspect the event equations in `Ball.json`. The Modelica text target
used for decay does not support events. Open `Ball_results.html` and look
for `v` to jump from negative to positive near 1.53 s. To build the CLI locally, see [contributor setup](CONTRIBUTING.md#setup).

## Rumoca Modelica Library

The [package guide](modelica/Rumoca/README.md#packages) lists all 39 top-level
packages under `Rumoca` in the checkout, including `Tests`. The
[Standard Pack](modelica/packs/RumPakStd/README.md) and
[Cities Pack](modelica/packs/RumPakCities/README.md) are separate libraries
for entities and worlds. They sit alongside `Rumoca` after assembly.

Start with a question and follow the links to the Modelica definitions.

| Question | Packages to explore |
| --- | --- |
| How do I solve a linear system or transform a signal? | [LinearAlgebra](modelica/Rumoca/LinearAlgebra/), [FFT](modelica/Rumoca/FFT/) |
| How can I represent a physical system? | [CFD](modelica/Rumoca/CFD/), [FEA](modelica/Rumoca/FEA/), [RigidBody](modelica/Rumoca/RigidBody/) |
| How do I couple physics and learning? | [NeuralNetworks](modelica/Rumoca/NeuralNetworks/), [Optimization](modelica/Rumoca/Optimization/), [ReinforcementLearning](modelica/Rumoca/ReinforcementLearning/) |

Browse the systems and worlds, inspect their source, or download the library in the [Model Browser](https://cognipilot.github.io/rumoca/library/).

Browse the core library and content packs on `main` or a release tag in the [Modelica reference](https://cognipilot.github.io/rumoca/library/reference.html).

The tag36h11 codebook in `Rumoca.Vision.AprilTags` uses the University of Michigan APRIL Robotics Lab family data under its BSD license. [Codebook and license](modelica/Rumoca/Vision/AprilTags/Tag36h11.mo)

## Working with models

| Task | Where to start |
| --- | --- |
| Check which Modelica language features are supported | [Language support status](docs/user-guide/src/language/support-status.md) |
| Build a simulation from an existing system and world | [Rumoca Library and composition example](modelica/Rumoca/README.md) |
| Run simulations, choose a solver, or configure a scenario | [Simulation guide](docs/user-guide/src/simulation/running.md) and [scenario files](docs/user-guide/src/simulation/scenario-tomls.md) |
| Generate code or export equations | [Targets and templates](docs/user-guide/src/codegen/targets.md) |
| Use the compiler from Python or JavaScript | [Python API](docs/user-guide/src/tools/python.md) and [npm package](https://www.npmjs.com/package/@cognipilot/rumoca) |
| Edit models with language-server support | [Rumoca Modelica for VS Code](https://marketplace.visualstudio.com/items?itemName=JamesGoppert.rumoca-modelica) |
| Run examples that use external Modelica packages | Fetch the pinned libraries with `cargo xtask repo modelica-deps ensure`, then run `cargo xtask verify examples`. See the [dependency manifest](examples/modelica_dependencies.toml). |

## Development

Try Rumoca on a problem you know well. If it gives the wrong answer, takes too long, or can’t solve the model, share the smallest example that shows what happened and what you expected. A short issue is useful on its own. If you find a fix, on your own or with a coding agent, open a pull request with the model as a regression test.

We’re looking for experts in computational fluid dynamics, general relativity, control theory, machine learning, physical AI, and other fields to review the compiler’s numerical methods. A reference solution or benchmark from your field gives us a way to measure whether a change helps.

The [nightly Buildings report](https://cognipilot.github.io/rumoca/library-report/) shows which models compile and simulate in Rumoca and how closely their traces match OpenModelica. You can [run the comparison locally](CONTRIBUTING.md#nightly-library-comparison) for the full library or one example.

The [contributing guidelines](CONTRIBUTING.md) cover setup, verification, and pull requests. The [specification index](spec/README.md) lists the project's design rules. [Report an issue](https://github.com/CogniPilot/rumoca/issues).

For a first build from the repository root, use the [pinned Rust toolchain](rust-toolchain.toml).

```sh
cargo run --locked -p rumoca -- compile examples/models/SympyDecay.mo --model SympyDecay --emit dae-mo
```

The [verification suites](CONTRIBUTING.md#common-commands) have additional
prerequisites. Even `verify quick` runs full Modelica Standard Library parity.

## Citation

If you use Rumoca in your research, please cite the [2026 conference paper](https://modelica.org/events/american2026/files/AmericanModelicaFMI2026_Proceedings_Part1_p1-152.pdf#page=87).

```bibtex
@inproceedings{condie2026rumoca,
  title={{Rumoca}: {Modelica} as a Universal Algebraic Frontend via a {Rust}-Native Compiler},
  author={Condie, Micah K. and Woodbury, Abigaile and Meschede, Thomas and
          Andersson, Joel A. E. and Goppert, James M.},
  booktitle={Proceedings of the American Modelica \& FMI Conference 2026},
  publisher={Modelica Association and Link{\"o}ping University Electronic Press},
  pages={87--98},
  year={2026},
  url={https://modelica.org/events/american2026/files/AmericanModelicaFMI2026_Proceedings_Part1_p1-152.pdf#page=87}
}
```

## License

Rumoca is licensed under the [Apache License 2.0](LICENSE).
Worlds, entities, and shared assets live in the optional [Standard Pack](modelica/packs/RumPakStd/README.md). The small library release includes reusable packages such as `Rumoca.FFT`. The Standard Pack release bundles the pack with its matching library.
Modelica library source and visual-asset attributions are in the [library README](modelica/Rumoca/README.md) and [NOTICE](NOTICE). The [shared audio credits](modelica/packs/RumPakStd/Resources/Audio/README.md) identify the creator, source and license of every recording.

The published `rumoca` and `rumoca-lsp` binaries are statically linked and
embed their Rust dependencies, so they ship under those dependencies' licenses
too. [infra/licenses/THIRD_PARTY_NOTICES.md](infra/licenses/THIRD_PARTY_NOTICES.md)
reproduces every one of those notices and carries the MPL-2.0
source-availability notice for `option-ext`; it also indexes the other
third-party content in this repository (the vendored eFMI and FMI
layered-standard schemas, the bundled `coi-serviceworker.js`, the quoted
specification text, and the external tools the verification rigs invoke
without redistributing). Regenerate it with `cargo xtask licenses`.

Contributions are made under the same Apache License 2.0 and require a
`Signed-off-by` line; see [CONTRIBUTING.md](CONTRIBUTING.md).
