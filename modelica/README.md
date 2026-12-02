# modelica/

This directory is a Modelica library root: point `MODELICAPATH` at it. It holds
**libraries only**, two of them, each one root package with one version. The rules
are in `spec/SPEC_0055_NUMERICS_LIBRARY.md`; the architecture gate checks this file.

Imported from CogniPilot/modelica_models at 08c3628 (206 commits) as one commit; the
full history stays in that repository, which is archived read-only, not deleted.

## The libraries

| Library | Holds | May import |
|---|---|---|
| `Numerics` | Run-time numerics: `LinearAlgebra`, `Optimization`, `Polynomials`, `MathUtilities`, `NonlinearEquations`, `DifferentialEquations`; examples and tests in `Numerics.Examples` | nothing outside itself |
| `Robotics` | Everything else: the geometry layer `Geodesy` and `LieGroups`, and `Avionics`, `Collision`, `Control`, `Estimation`, `Marine`, `Meshing`, `MultiBodyLie`, `NeuralNetworks`, `Planning`, `RigidBody`, `SLAM`, `Vehicles`, `Vision`; tests in `Robotics.Tests` | `Numerics` |

`Robotics` is a working name and may change at review.

Inside `Robotics`, `Geodesy` and `LieGroups` import only `Numerics`, and library code
never imports a `Tests` package, and the imports between Robotics packages form no
cycle.

`crates/rumoca/tests/suite_gates/modelica_layering_test.rs` checks these rules on code
(comments and documentation strings are not references).

CI runs both libraries' tests in their own jobs, with rumoca and OpenModelica. The
`Numerics` job blocks a compiler pull request; the `Robotics` job does not.

`Numerics` is embedded in the rumoca binary and its WASM and Python packages.
`Robotics` is not: it is used from this directory on `MODELICAPATH`, and each
release attaches both libraries as a zip.

## What belongs here

- Libraries loaded from `MODELICAPATH`.
- Run-time numerical methods live in `Numerics` and nowhere else; no numerical
  method that lives here has a Rust copy.

## What does not belong here, and where it goes

| Not here | Goes to |
|---|---|
| Test fixtures read by a crate's tests | next to that crate (`crates/<crate>/tests/...`) |
| Demos with scenarios, notebooks or guide pages | `examples/` |
| Anything that transforms a model (differentiation, index reduction, BLT, sparsity analysis) | Rust, in `crates/` |
| Rust code and build tools | `crates/`, `infra/`, `xtask` |
| Library documentation | `docs/modelica/` |

## Rules

- Plain standard Modelica (MLS 3.7): no rumoca-only annotations or extensions.
- Imports follow the table above; a new cycle is never added.

## Adding a package

1. A numerical method goes into `Numerics`; anything else into `Robotics`.
2. Add it with `package.mo` and `package.order`, and tests in its library's
   `Examples` or `Tests`.
3. Open a pull request; CI runs the tests with rumoca and OpenModelica and checks
   the layering.
