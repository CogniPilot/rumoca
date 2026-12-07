# `fmi-ls-dae`

## Use case

Use this target for DAE-capable importers, such as optimizers and DAE
integrators, that need the algebraic equations of a model as residuals
instead of the FMU's own algebraic solve. The source FMU is a normal FMI 3
Model Exchange and Co-Simulation component by default; an importer enables
the DAE mode of the FMI layered standard fmi-ls-dae in Configuration Mode.

## Contract

- Input: one checked FMI component together with the DAE mode its lowering
  issued from the same prepared DAE.
- Output: the `fmi3` package plus, under
  `extra/org.fmi-standard.fmi-ls-dae/`, the manifest `fmi-ls-manifest.xml` and
  the pinned schema with its licence in `schema/`. The target renders the
  shared `fmi3` templates; the DAE mode lives in them behind the deployment
  capability `dae_mode` (`fmi3/dae_mode.jinja`), which only this target
  declares, so the `fmi3` output does not change.
- A component without a DAE mode is refused, with the reason, before any
  file is rendered (SPEC_0044 ME-LSD-002).
- The DAE mode is fmi-ls-dae 1.0.0-alpha.1 (semi-explicit index 1): the FMU
  computes `der(x) = f_der(x, a, u, p, t)` and exposes the residuals
  `0 = f_res(x, a, u, p, t)`; the importer sets the algebraic variables `a`.
- Each residual is one checked DAE owner: a continuous equation the
  structural matching assigned to algebraic unknowns. It keeps the owner's
  tensor shape. Equations assigned to state derivatives stay in `f_der`.
- The initialization in DAE mode follows the proposal of fmi-ls-dae #72
  (`providesDAEInitialization`, `InitialAlgebraicVariables`,
  `InitialResidual`): the initial residuals are the residuals and the initial
  equations, the initial algebraic variables are the states with
  `initial = "approx"` and the algebraic variables. In DAE mode the FMU does
  not solve the initialization problem, and `fmi3ExitInitializationMode`
  does not fail because residuals are nonzero.
- Directional and adjoint derivatives: in DAE mode the algebraic variables
  are knowns, so the derivative of a state derivative, residual or initial
  residual is the forward-mode tangent of its explicit program over
  `[solver Y | P | time]`; no tangent passes through an algebraic solve. In
  ODE mode the calls are those of `fmi3`.
- `dependencies` of each residual, initial residual and state derivative
  are the knowns its program reads (states, algebraic variables, inputs,
  parameters, time), resolved by the checked component; a read of a
  calculated parameter lists every parameter. An output that would read a
  solver coordinate no importer sets is refused.
- Parameter-dependent `min`, `max`, `nominal` and `start` follow the
  layered standard prototype `com.yacoda.fmi-ls-param-attr`: an annotation
  on the target variable names its attribute variables, with the stub
  manifest `extra/com.yacoda.fmi-ls-param-attr/fmi-ls-manifest.xml`. An
  attribute that is a parameter names that parameter; an expression of
  parameters becomes a calculated parameter `__min(x)` (etc.) that the FMU
  computes; a constant array with different elements becomes a constant.
  The literals stay, at the parameters' start values. `Start` is given for
  `initial = "approx"` targets only.
- `__dae_mode` is a Boolean structural parameter with variability `fixed`,
  set in Configuration Mode. With it false, the FMU behaves as `fmi3`.

## Unsupported

- Models whose index reduction retains state-manifold rows, models that
  switch between reduced state-selection charts, and continuous equations
  that define both state derivatives and algebraic variables have no DAE
  mode; the target refuses them with the reason.
- Events in DAE mode are outside fmi-ls-dae 1.0.0-alpha.1.
- An attribute expression the Solve compiler cannot lower keeps only its
  literal.

## Verification

- `suite_template_runtime::fmi_ls_dae_execution` builds the packaged
  sources and drives both modes through the FMI 3 C API: the values and the
  directional and adjoint derivatives against the model's exact ones, the
  agreement of the two modes, and the lifecycle of fmi-ls-dae #72.
- `suite_template_runtime::fmi_ls_dae_contract` validates the manifest
  against the pinned schema and the model description against FMI 3.0.2,
  and checks the packaged schema bytes and that ablated manifests are
  invalid (these need `xmllint`).
- `rumoca-sim` `solve_lowering::tests::fmi_dae_mode` covers the checked
  component: owners, unknowns, dependencies, tensor domains, and the
  refusals of a mode that is not the component's own.

## Example

```sh
rumoca compile Plant.mo --model Plant --target fmi-ls-dae --output generated
```
