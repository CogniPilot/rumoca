# Solver benchmarks

Rumoca defines the BDF calculations in `Rumoca.DifferentialEquations`.
The BDF, explicit Runge–Kutta and linearly implicit drivers share the Model Exchange host.
The host supplies derivatives and owns events and output sampling.

## Reproducing the comparison

Run the full work–precision sweep or a single tolerance from the repository root.

```bash
cargo xtask verify solver-benchmark
cargo xtask verify solver-benchmark --repeats 1 --tolerances 1e-6
```

The command builds the Modelica methods, the production BDF driver, and the
standalone reference. The two problems use analytic solutions at the same
six stop times. The JSON report pairs methods at equal requested tolerance.
Check the maximum checkpoint errors alongside the timing ratios. Two methods
can produce different errors at the same tolerance.

## Keeping the reference separate

Only the reference executable under `examples/benchmarks/solvers/diffsol` uses Diffsol.
It has its own Cargo workspace template and lockfile. The first comparison
fetches the pinned Git source and registry packages. Each run extracts a
private snapshot and enables just the dense nalgebra backend. The compiler,
bindings, MSL workers and xtask stay independent of the reference libraries.

For direct matrix comparisons, use
`cargo xtask verify solver-benchmark --linear-algebra`. This selects a separate
locked benchmark under `examples/benchmarks/solvers/linear-algebra` with Faer and
nalgebra. It runs on pull requests and pushes to main and skips the Diffsol
build entirely.

To update the reference, review the
[numerical patch inventory](https://github.com/CogniPilot/diffsol/blob/80ffcb582680128916e8e2deedb3ac8eacfe5e61/RUMOCA_PATCH.md)
and the [maintenance guide](https://github.com/CogniPilot/diffsol/tree/80ffcb582680128916e8e2deedb3ac8eacfe5e61).
Update the pin in `diffsol/Cargo.toml.in`. The pinned revision exposes a
Faer feature but unconditionally imports some types and resolves the crates
even with default features off. The local `optional-faer.patch` makes those
imports and dependencies conditional. Remove the patch once the upstream
nalgebra-only configuration works on its own. Refresh the standalone
lockfile and repeat the sweep. The root lockfile stays unchanged.

## Regenerating Modelica numerical kernels

`Rumoca.DifferentialEquations.BDFStartup` chooses the first grid.
`BDF` owns the nonlinear and error controllers, `DifferenceGrid` updates the
history and `BackwardDifferences` supplies their common formulas. The
Rust driver calls these generated functions between model evaluations.
Checked-in kernels let the compiler build without an older compiler.
Regeneration compiles fixed-width operations through Solve IR and checks
the array procedures against executable models in `Rumoca.Tests`.

```bash
cargo run -p rumoca-sim --no-default-features --features solver-rk45 --example numerics_codegen -- --write
cargo test -p rumoca-sim --example numerics_codegen
cargo test -p rumoca-solver --lib fmi_me::bdf
```

The first command can run with the BDF backend disabled. The second checks
that the generated source matches the Modelica functions byte for byte.
