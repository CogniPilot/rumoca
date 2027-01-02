# Modelica library conventions

This library follows the conventions used by the Modelica Standard Library
(MSL) while keeping its public mathematical API stable.

## Package storage

- A public class may have its own `<ClassName>.mo` file. This is the normal MSL
  layout for independently useful and documented models, records, and
  functions (for example, the functions in `Modelica.Mechanics.MultiBody.Frames`).
- Closely related small declarations may instead be defined directly in their
  owning `package.mo`. Private helper functions should normally remain in the
  class that owns them rather than becoming public files.
- Do not split or combine files solely to enforce one layout. Choose the
  boundary that makes the public package easiest to navigate; moving a class
  between the two layouts must not change its fully qualified Modelica name.
- Every directory package that has child `.mo` files must have a complete
  `package.order`. Keep related declarations together and put prerequisites
  before the classes that primarily consume them.
- The `within` clause must match the filesystem package path exactly.

## Names and physical quantities

- Use `UpperCamelCase` for packages, models, blocks, connectors, records, and
  types. Use `lowerCamelCase` for functions, components, parameters, and local
  variables. Established Lie-group names such as `exp_map` remain compatible
  API; new aliases should use the project convention rather than multiplying
  spellings opportunistically.
- Public physical signals must declare `unit` attributes and include the frame
  and convention in the name or documentation. Navigation uses world ENU,
  body FLU, scalar-first Hamilton quaternions, and radians.
- Avoid unexplained decimal encodings of mathematical constants. Use symbolic
  expressions such as `armLength / sqrt(2.0)`.

## Interfaces and deployable tasks

- Reusable component boundaries use typed connectors and `connect` equations.
  Direct field equations are appropriate only when mapping between genuinely
  different message shapes.
- Transport schemas do not appear in algorithm packages. Pure-Modelica records
  in `Avionics` are the contract between drivers, estimators, and controllers.
- Every navigation estimator extends `Avionics.PartialNavigationEstimator`.
  Its covariance and internal state remain private; the public estimate and
  status records are algorithm-neutral.
- A deployable task must translate with OpenModelica and export as the actual
  named Rumoca `galec-production` eFMU target. Do not substitute a simpler
  surrogate in the export check.
- Test task behavior first in a deterministic ideal-RTOS Modelica composition,
  then run the same exported task boundary in the Rumoca/target-RTOS harness.

## Documentation and tests

- Start at the [Modelica tooling index](https://github.com/CogniPilot/rumoca/blob/main/infra/modelica_models/tools/README.md) for automation and
  estimator comparison entry points.
- Give each public class a short description. For the reference browser,
  write a `Documentation(info=...)` annotation with an HTML body. Explain
  when to use the class, units, defaults, assumptions and any limits.
  Link related classes with `modelica://`. Escape double quotes inside
  the Modelica string and use HTML entities for literal comparison signs.
  The [reference workflow](../tooling/docs-and-pages.md#modelica-library-reference)
  explains where readers see the result.
- Keep step-by-step workflows in the User Guide and qualification procedures
  and compiler details in the Developer Guide.
- Put temporary notes and reports in ignored `dev/`. Keep temporary builds,
  downloads and caches in a task-specific directory under `/tmp`. Preserve unique
  source and needed results before scratch cleanup.
- Add assertions for mathematical invariants and regression tests for compiler
  boundaries. A Rumoca-only rejection of valid Modelica that OpenModelica
  accepts should be minimized and fixed in Rumoca, not hidden by scalarizing a
  vector or matrix algorithm.

## What belongs in `modelica/`

Keep only `Rumoca/`, `packs/` and `README.md` in the `modelica/` library root.
For packs, first follow the
[assembly instructions](https://github.com/CogniPilot/rumoca/blob/main/modelica/packs/RumPakStd/README.md#build-from-the-checkout).
[SPEC_0055](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0055_NUMERICS_LIBRARY.md)
proposes moving numerical methods into Modelica in stages while keeping
model transformations in Rust (NUM-010 to NUM-012). The existing
[layering tests](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca/tests/suite_gates/modelica_layering_test.rs)
check the directory layout, package descriptions and dependency boundaries.

- The [embedded numerics list](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca-compile/numerics/packages.txt)
  determines which packages the CLI makes available with `--numerics`.
- A numerics package imports only numerics packages, and so do `Geodesy` and
  `LieGroups`; library code never imports `Tests`; the imports between packages form
  no cycle. `modelica/Rumoca/README.md` has one row per package, in the words of its
  `package.mo`.
  `crates/rumoca/tests/suite_gates/modelica_layering_test.rs` checks this on code.
- Plain standard Modelica (MLS 3.7): no rumoca-only annotations or extensions.
- A package comes with `package.mo`, `package.order` and tests (in `Tests`).

| Not here | Goes to |
|---|---|
| Test fixtures read by a crate's tests | next to that crate (`crates/<crate>/tests/...`) |
| Demos with scenarios, notebooks or guide pages | `examples/` |
| Anything that transforms a model (differentiation, index reduction, BLT, sparsity analysis) | Rust, in `crates/` |
| Rust code and build tools | `crates/`, `infra/`, `xtask` |
| Library reference | `Documentation(info=...)` on the public Modelica class |

## Complete systems and visualization

Author complete platforms in `modelica/packs/RumPakStd/Entities/<Platform>/` and worlds in `modelica/packs/RumPakStd/Worlds/`. Keep the plant, controller and platform-specific components together. Put optional model geometry, textures and viewer adapters in `Resources/Visualization/` inside the platform directory. Only Modelica classes and constants belong in `package.order`. The assembled library uses `RumPakStd.Entities.<Platform>` and supports resource URIs such as `modelica://RumPakStd.Entities.Hobie16/Resources/Visualization/hobie-rigged.glb`. Viewer modules are loaded explicitly by the application. Put tests that need an authored world or entity in `modelica/packs/RumPakStd/Tests/`. [Content assembly](https://github.com/CogniPilot/rumoca/blob/main/modelica/packs/RumPakStd/README.md#build-from-the-checkout)

Write descriptions and component comments in Modelica, and use
`annotation(Documentation(info=...))` for examples, assumptions, and links
to related classes. The [Modelica reference](https://cognipilot.github.io/rumoca/library/reference.html)
reads those annotations from the selected Git revision with the Rumoca Wasm
parser. Pages publishes compact source inventories from Git trees for `main`
and release tags that contain the library.
