# Rumoca

<img src="assets/brand/rumoca.svg" alt="Rumoca Logo" width="128" align="right">

[![CI](https://github.com/cognipilot/rumoca/actions/workflows/ci.yml/badge.svg)](https://github.com/cognipilot/rumoca/actions/workflows/ci.yml)
[![GitHub Pages](https://img.shields.io/badge/GitHub%20Pages-live-2ea44f?logo=github)](https://cognipilot.github.io/rumoca/)
[![PyPI](https://img.shields.io/pypi/v/rumoca)](https://pypi.org/project/rumoca/)
[![npm](https://img.shields.io/npm/v/@cognipilot/rumoca)](https://www.npmjs.com/package/@cognipilot/rumoca)
[![License](https://img.shields.io/badge/license-Apache--2.0-blue.svg)](LICENSE)

**Rumoca is a Modelica compiler for scientific computing.** In Modelica, you write equations for how the parts of a system interact, whether you’re modeling the joints of a humanoid robot or the forces on a sail. Rumoca works out how to evaluate those equations.

This **monorepo** brings the Rust compiler and the Rumoca Modelica Library of reusable components, systems, and worlds together in one Git repository.

**[User Guide](https://cognipilot.github.io/rumoca/user-guide/)** · **[Developer Guide](https://cognipilot.github.io/rumoca/dev-guide/)** · **[Playground](https://cognipilot.github.io/rumoca/)**

## Why Rumoca Exists

Think of Rumoca as a cookbook for the age of AI. Each recipe captures a way to evaluate a set of equations efficiently. For example, if a matrix has many entries that are always zero, the compiler can skip work. An expert who improves that method can help everyone whose model has the same structure.

Engineers can build on decades of work in the Modelica Standard Library and other libraries, then choose how to use their equations. For example, a robotics team can use CasADi or JAX to differentiate a robot’s dynamics for trajectory optimization, or generate CUDA kernels to evaluate many candidate trajectories in parallel. Rumoca also generates allocation-free Rust for fixed-step simulation and C for embedded controllers. An experimental WebGPU target runs dynamics kernels in the browser. [Code generation targets](docs/user-guide/src/codegen/targets.md)

### Benchmark results

| Recorded workload on an NVIDIA RTX 3090 | Rumoca research implementation | Reference |
| --- | ---: | ---: |
| TRELLIS.2 output projection, both gradients | **73.80 µs** | 79.25 µs, fastest tested PyTorch |
| TRELLIS.2 structure transformer, 30-block forward pass | **230.88 ms** | 230.12 ms, compiled PyTorch |
| Same transformer, forward pass and latent gradient | **544.03 ms** | 527.93 ms, compiled PyTorch |
| ONR Tumblehome propeller, 1.338 s of simulated startup | **39.87 s** | 2,531 s, OpenFOAM |

The TRELLIS.2 research executor took 6.9% less time on the isolated projection and 3.1% more on the full forward and gradient. The propeller timings compare two solver configurations at 538 rpm with different grids and wall treatments. Their speed at equal accuracy remains unmeasured. In a separate wake comparison two diameters downstream, mean axial velocity agreed within 0.001 m/s at 16 cells per diameter, while signed swirl differed by 0.186 m/s. [Measurements, accuracy checks, and run conditions](infra/benchmarks/README.md)

## Quick start

Install the CLI from [GitHub Releases](https://github.com/CogniPilot/rumoca/releases) or follow the [installation guide](https://cognipilot.github.io/rumoca/user-guide/getting-started/installation.html). From the repository root, run the bouncing-ball example with the installed CLI.

```sh
rumoca sim examples/models/Ball.mo --model Ball --t-end 1
```

To run the same example from source, use the toolchain in [rust-toolchain.toml](rust-toolchain.toml). The root Nix flake also provides it through `nix develop`.

```sh
cargo run -p rumoca --release -- sim examples/models/Ball.mo --model Ball --t-end 1
```

## Rumoca Modelica Library

We publish a growing collection of reusable models as the **Rumoca Modelica Library**. Its 24 top-level packages cover domains from fluid dynamics to machine learning and share tools for tasks such as meshing and optimization. You can also combine complete systems and worlds, for example to fly a Sport Cub S2 in the Auckland Twisted Wind Tunnel.

| Area | Packages under `Rumoca` |
| --- | --- |
| Mathematics | `LieGroups`, `LinearAlgebra`, `MathUtilities`, `Optimization`, `Polynomials` |
| Physics and mechanics | `CFD`, `Collision`, `GeneralRelativity`, `Marine`, `Meshing`, `MultiBodyLie`, `RigidBody` |
| Control and navigation | `Avionics`, `Control`, `Estimation`, `Geodesy`, `Planning`, `SLAM` |
| Learning and perception | `NeuralNetworks`, `Vision` |
| Simulation and testing | `Simulation`, `Systems`, `Worlds`, `Tests` |

Browse the systems and worlds, inspect their source, or download the library in the [Model Browser](https://cognipilot.github.io/rumoca/library/). For a description of each package, see the [package guide](modelica/Rumoca/README.md#packages).

## Working with models

| Task | Where to start |
| --- | --- |
| Build a simulation from an existing system and world | [Rumoca Library and composition example](modelica/Rumoca/README.md) |
| Run simulations, choose a solver, or configure a scenario | [Simulation guide](docs/user-guide/src/simulation/running.md) and [scenario files](docs/user-guide/src/simulation/scenario-tomls.md) |
| Generate code or export equations | [Targets and templates](docs/user-guide/src/codegen/targets.md) |
| Use the compiler from Python or JavaScript | [Python API](docs/user-guide/src/tools/python.md) and [npm package](https://www.npmjs.com/package/@cognipilot/rumoca) |
| Edit models with language-server support | [Rumoca Modelica for VS Code](https://marketplace.visualstudio.com/items?itemName=JamesGoppert.rumoca-modelica) |
| Run examples that use external Modelica packages | Fetch the pinned libraries with `cargo xtask repo modelica-deps ensure`, then run `cargo xtask verify examples`. See the [dependency manifest](examples/modelica_dependencies.toml). |

## Development

Try Rumoca on a problem you know well. If it gives the wrong answer, takes too long, or can’t solve the model, share the smallest example that shows what happened and what you expected. A short issue is useful on its own. If you find a fix, on your own or with a coding agent, open a pull request with the model as a regression test.

We’re looking for experts in computational fluid dynamics, general relativity, control theory, machine learning, physical AI, and other fields to review the compiler’s numerical methods. A reference solution or benchmark from your field gives us a way to measure whether a change helps.

The [contributing guidelines](CONTRIBUTING.md) cover setup, verification, and pull requests. The [specification index](spec/README.md) lists the project's design rules. [Report an issue](https://github.com/CogniPilot/rumoca/issues).

```sh
cargo build --workspace
cargo xtask verify quick
```

## Citation

```bibtex
@inproceedings{condie2025rumoca,
  title={Rumoca: Towards a Translator from Modelica to Algebraic Modeling Languages},
  author={Condie, Micah and Woodbury, Abigaile and Goppert, James and Andersson, Joel},
  booktitle={Modelica Conferences},
  pages={1009--1016},
  year={2025}
}
```

## License

Rumoca is licensed under the [Apache License 2.0](LICENSE).
Modelica library source and visual-asset attributions are in the [library README](modelica/Rumoca/README.md) and [NOTICE](NOTICE). The [shared audio credits](modelica/Rumoca/Worlds/Resources/Audio/README.md) identify the creator, source and license of every recording.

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
