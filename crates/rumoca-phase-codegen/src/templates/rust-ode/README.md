# `rust-ode`

## Use case

Use this target to embed an explicit Rumoca derivative kernel in an independent
Rust application that owns its solver and allocation policy. It is suitable for
prototyping custom hosts and for cross-language differential tests against the C
kernel.

## Contract

- Readiness 2: CI compiles and numerically executes the generated Rust module.
- Input: checked Solve IR.
- Algebraic variables: when every algebraic slot has an issued exact
  assignment (`exact_algebraic_assignments`), the function assigns them
  in-function, in checked order, before the derivative rows. Only the state
  slots of the input are read.
- Algebraic refresh through functions: an assignment the scalar block cannot
  print (a call with a run-time Integer argument, a loop) takes the shared
  refresh route c-ode takes. The module prints the refresh plan's assignment
  steps, and every typed pure-call owner as a Rust function with loops
  (`typed_owners.rs.jinja`). Registers are values; Solve's
  `print.consumed_registers` and `storage.fusion.last_reads` say which a
  load owns and where a value is moved. Each assigned slot is checked
  finite, as in C. The results are bit-identical to c-ode
  (`rust_ode_typed_refresh`). The gate (`explicit_host::rust_ode`) admits
  assignment steps only. It refuses an algebraic block or a projection step
  (`residual_equations`), an initialization projection, a second chart or a
  state manifold, and a runtime parameter binding update.
- Forks: a fold Solve forks for this target (`[host_forks] min_work` in
  `target.toml`, SPEC_0040 SOLVE-C104) runs its passes on Rayon when the host
  crate enables a `rayon` feature, and in order without it. Its carries take
  the shape Solve's `fork_carries` gives: each pass returns its contiguous
  spans, or the passes share the carries' cells along their checked traces,
  through conditionals and through the folds a pass runs. A proven fold with no
  shape runs in order, with Solve's reason printed beside it. The bits do not
  depend on the thread count.
- Matrix products: a window update `M[w] := M[w] ∓ A * B`
  (`print.window_products`) is one kernel reading its operand windows in
  place. Every product goes through one kernel (4 x 8 register blocks, AVX2
  when the CPU has it) that sums each element in `k` order from +0.0, as
  c-ode does, so the bits agree.
- `refresh_algebraics(time, y, p)` assigns every algebraic slot of `y` in
  place, as `derivative_rhs` does before its rows; on an error `y` is
  unchanged.
- `y_slot(name)` and `p_slot(name)` give the base slot of a variable in `y`
  or of a parameter or input in `p`, as c-ode's do.
- Output: one standalone Rust source module using slice-based state, parameter,
  and output storage.
- Scalar fallback is a generated view of compact tensor nodes, not a second IR.
- Linear-solve helpers report `SolveError` rather than fabricating values. A
  typed function's fault (an index out of range, an integer overflow, an
  input outside its checked domain) is `SolveError::FunctionFault`, and a
  non-finite refresh or state derivative is `SolveError::NonFinite`.

## Numerical library generation

`cargo run -p rumoca-sim --example numerics_codegen -- --check` verifies the
checked-in functions that the solver links. Fixed-size kernels share one
translation unit per collection of Solve programs. The internal
`library_functions.rs.jinja` partial also prints standalone pure functions
with formal input extents. This keeps a single LU procedure for any matrix
size. The assertion model in `Rumoca.Tests.ArrayKernelTests` supplies the
reachable, resolved functions and exercises a concrete DAE and Solve lowering.
The library export uses their checked structured Flat bodies before the call
site specializes the dimensions. It accepts no model equations or events.

Runtime-sized arrays use caller-owned column-major slices. A first assignment
of an input to an equal-shaped buffered output transfers the storage, and
subsequent reads of the original value are refused. Fixed-size vectors pass
by value. A helper may read a whole matrix or column when all occurrences of
each formal axis match the same caller axis. Multiple results bind to distinct
whole destinations. Scalar arguments are captured before any destination is
written. A donated array is reused in place or copied into a separate
destination. Competing reads through overlapping slices are rejected. The
caller may omit by-value results. Shape checks precede the body.
Each one-based index is checked on its own axis. A shape, index or Integer
arithmetic fault returns `None`. Callers must discard partial results.
Numerical acceptance is a separate Modelica output.

An export may name a caller-owned workspace. The renderer gives each
runtime-sized local array a distinct buffer there and resizes it to the
checked shape on entry. Definite assignment still applies to every read,
including after an aborted call or a resize. Nested calls have independent
storage.

`cargo test -p rumoca-sim --example numerics_codegen` checks regeneration
and rejection of unsupported library constructs. The `rumoca-eval-solve`
`linalg::tests` exercise the compiled procedures and their buffer boundaries.

## Unsupported

The module is not a simulator or FMI implementation. It rejects implicit
residual systems, events, initialization, callbacks, and unsupported operations
at render time.

## Verification

- `backend_template_runtime_regression::rust_ode_checked_target_compiles_and_executes`
  compiles and runs the generated module.
- `scalar_plan_template_tests` verifies operation semantics and failure ABI.
- `explicit_rhs_targets_reject_implicit_algebraic_models` proves fail-closed
  residual handling.
- `rust_ode_typed_refresh` renders c-ode and rust-ode for one model whose
  refresh calls a function with a fold that edits its carry in place. It
  compiles both, with `-Werror` and `-Dwarnings`, and checks bit-identical
  results over six cases, three of which fail in both targets (an index
  fault, a non-finite refresh and a non-integral Integer input). The
  function also uses Integer `div`, `mod` and `rem`. It also checks that a
  refresh block is refused. Its fork and product tests build a host crate
  (`tests/fixtures/rust-ode-rayon-host`) in order and on Rayon at 1, 8 and 15
  threads, and compare every slot with c-ode's bits.
- `fmi_parallel_fold` (the Rust row) calls each model's rust-ode module as
  its FMI driver calls the unit, in order and on Rayon, and gets the unit's
  statuses and bits, including a fault in a forked pass and a blocked LU
  whose passes share their cells with a fold each runs.
- `function_fold_workers` states each fork shape Solve issues.
- `explicit_host::tests::rust_ode_admits_assignment_steps_and_refuses_each_other_fact`
  covers the gate.

## Example

```sh
rumoca compile Decay.mo --model Decay --target rust-ode --output generated
rustc --crate-type lib generated/Decay_ode.rs
```
