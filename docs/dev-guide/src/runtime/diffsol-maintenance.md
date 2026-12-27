# Solver benchmarks

Rumoca ships its own BDF integrator in `rumoca-solver-bdf`. The explicit
Runge–Kutta, linearly implicit, and BDF plugins share the Model Exchange host.
The host supplies derivatives and owns events and output sampling.

## Reproducing the comparison

Run the full work–precision sweep or a single tolerance from the repository root.

```bash
cargo xtask verify solver-benchmark
cargo xtask verify solver-benchmark --repeats 1 --tolerances 1e-6
```

The command builds the Modelica methods, the production BDF plugin, and the
standalone reference. The two problems use analytic solutions at the same
six stop times. The JSON report pairs methods at equal requested tolerance.
Check the maximum checkpoint errors alongside the timing ratios. Two methods
can produce different errors at the same tolerance.

## Keeping the reference separate

Only the reference executable under `infra/benchmarks/solvers/diffsol` uses Diffsol.
It has its own Cargo workspace and lockfile. The first comparison requires
the pinned Git source and registry packages. The compiler, bindings, MSL
workers, tests and other xtask commands use the root workspace.

To update the reference, review the
[numerical patch inventory](https://github.com/CogniPilot/diffsol/blob/80ffcb582680128916e8e2deedb3ac8eacfe5e61/RUMOCA_PATCH.md)
and the [maintenance guide](https://github.com/CogniPilot/diffsol/tree/80ffcb582680128916e8e2deedb3ac8eacfe5e61).
Change the revision only in the benchmark manifest, refresh its lockfile
and repeat the sweep. The root lockfile stays unchanged.

## Regenerating Modelica numerical kernels

The formulas live in `Rumoca.DifferentialEquations.BackwardDifferences`.
The checked-in Rust functions let the compiler build without first installing
an older compiler. The regeneration test compiles each fixed-width operation
through Solve IR and the Rust ODE target.

```bash
cargo run -p rumoca-sim --no-default-features --features solver-rk45 --example numerics_codegen -- --write
cargo test -p rumoca-sim --example numerics_codegen
cargo test -p rumoca-solver-bdf
```

The first command can run with the BDF backend disabled. The second checks
that the generated source matches the Modelica functions byte for byte.
