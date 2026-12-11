# `c-ode`

## Use case

Use this target when a C or C++ host already owns integration and needs a small,
portable explicit-ODE derivative kernel. Typical consumers are custom solver
experiments, foreign-function prototypes, and numerical differential tests.

## Contract

- Readiness 2: the emitted C is compiled and numerically executed in CI.
- Input: checked Solve IR.
- Algebraic variables: when every algebraic slot has an issued exact
  assignment (`exact_algebraic_assignments`), the function assigns them
  in-function, in checked order, before the derivative rows. Only the state
  slots of the input are read. For supported single-chart affine and exact
  singleton schedules, the shared projection kernel refreshes solver Y from
  caller Y and P.
- Output: a C header and C11 implementation of `derivative_rhs(t, y, p, out)`,
  `refresh_algebraics(t, y, p)`, which settles the complete algebraic
  coordinate, and `y_slot(name)` / `p_slot(name)`, which return the base slot of
  a named variable, parameter, or input, or -1.
- `init_state(p, y)` can also execute supported checked initialization
  projections. It preserves caller P and commits Y only on success.
- The ABI returns an error for numerical helper failures and writes outputs in
  the checked Solve layout.
- Tensor nodes are scalar views derived by the evaluator; Solve IR remains
  tensor-native.

## Unsupported

This is not an FMI component, an integrator, or an embedded application.
Events, unsupported projection schedules, retained state manifolds,
chart switching, host callbacks and unsupported tensor operations are refused
before files are written.

## Verification

- `backend_template_runtime_regression::c_ode_checked_target_compiles_and_executes`
  compiles and numerically executes the generated C.
- `scalar_plan_template_tests` checks indexed access, sparse outputs, and
  explicit linear-solve failure behavior.
- `explicit_rhs_targets_reject_implicit_algebraic_models` is the negative gate.
- `fmi2_and_fmi3_consume_an_exact_isolable_algebraic_schedule` renders the exact
  algebraic refresh for every scalar ODE target and executes the c-ode one.
- `c_ode_refreshes_algebraics_into_named_slots` reads a refreshed algebraic
  slot by name.

## Example

```sh
rumoca compile Decay.mo --model Decay --target c-ode --output generated
cc -O2 -Wall -Werror -c generated/Decay_ode.c
```
