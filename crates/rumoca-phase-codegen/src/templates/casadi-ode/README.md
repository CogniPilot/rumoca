# `casadi-ode`

## Use case

Use this target to bring an explicit Rumoca ODE into CasADi for nonlinear
optimization, model-predictive control, sensitivity analysis, or symbolic
linearization while retaining Rumoca's checked variable layout.

## Contract

- Readiness 1: CI imports, evaluates, and differentiates the generated module.
- Input: checked Solve IR.
- Algebraic variables: when every algebraic slot has an issued exact
  assignment (`exact_algebraic_assignments`), the function assigns them
  in-function, in checked order, before the derivative rows. Only the state
  slots of the input are read.
- Output for exact-assignment models is a Python module exporting a CasADi
  `rhs(t, x, u, p)` expression.
- For supported single-chart affine projections, the module exports a
  numeric `rhs(t, x, u, p)` and `algebraic_refresh(t, x, u, p)`. They use
  CasADi residual and Jacobian functions with checked numeric solves.
  The algebraic refresh returns the full solver coordinate in Y-slot order.
  The host supplies inputs and parameters for each call.
- Indexed reads and scalar tensor views remain CasADi operations so automatic
  differentiation sees the actual computation.
- The host owns integration and optimization policy.

## Unsupported

Non-affine residual blocks, unsupported refresh schedules, runtime events,
callbacks, and unsupported Solve operations fail rendering. Models using the
numeric affine refresh cannot also request initialization projection, chart
switching, or a retained state manifold. The target does not emit an FMU or
choose an optimizer.

## Verification

- `casadi_ode_target_imports_evaluates_and_differentiates` imports the module,
  evaluates the RHS, and checks a CasADi Jacobian.
- `indexed_python_targets_keep_indexing_inside_symbolic_array_dialects` checks
  symbolic indexed access.
- `explicit_rhs_targets_reject_implicit_algebraic_models` is the negative gate.
- `fmi2_and_fmi3_consume_an_exact_isolable_algebraic_schedule` renders the exact
  algebraic refresh for every scalar ODE target and executes the c-ode one.

## Example

```sh
rumoca compile Plant.mo --model Plant --target casadi-ode --output generated
python generated/Plant_casadi_ode.py
```

### Numerical linear solves

The MX graph checks both full operands before the solve and the full result
before extracting a component. Numeric evaluation through CasADi raises
`RuntimeError` on failure. Nonfinite failures carry `LinearSolve.NonFinite`
and the offending role. Native solver failures keep CasADi's diagnostic.
The guarantee concerns evaluation of the issued graph, including its
serialized form. A downstream transformation that removes assertions
requires its own validation.
